import { useQuery } from '@tanstack/react-query'
import { useId, useLayoutEffect, useRef, useState } from 'react'
import { formatEther, formatUnits, type Hex } from 'viem'
import { useChainId, usePublicClient, useWalletClient } from 'wagmi'
import { PERPS_CHAIN_ID, PERPS_SETTLEMENT_TOKEN_LABEL } from '../contracts/perpsAddresses'
import { PERPS_NETWORK_NAME } from '../contracts/perpsChain'
import { kernelQuoteIsFresh } from '../hooks/usePerpsGasReview'
import { useSwitchToArbitrumSepolia } from '../hooks/useSwitchToArbitrumSepolia'
import { readGasPaymentPreference, useGasPaymentPreference } from '../perps-aa/gasPaymentPreference'
import { KernelObservedPendingError } from '../perps-aa/errors'
import {
  buildKernelEthWithdrawal, confirmKernelEthTopUp, parseKernelEthAmount, readKernelEthFunds,
  sendKernelEthTopUp, verifyKernelEthRecipient, type KernelEthWithdrawalSource,
} from '../perps-aa/kernelEthFunding'
import { isKernelGasModeReady } from '../perps-aa/kernelRpc'
import type { KernelActionQuote } from '../perps-aa/kernelRuntime'
import type { KernelPerpsAaDeploymentManifest } from '../perps-aa/manifest'
import type { KernelPerpsAaSmartAccountRuntime } from '../perps-aa/runtimeContext'
import { getExplorerTxUrl } from '../utils/explorer'
import { unformatQuantityInput } from '../utils/quantityInput'
import { errorField, transactionErrorRecords, transactionFailureCode } from '../utils/transactionFailure'
import { Button, CopyButton, Input, TransactionHashLink } from './ui'

type FundingAction = 'topup' | KernelEthWithdrawalSource

export function KernelEthFunding({ runtime, manifest }: {
  runtime: KernelPerpsAaSmartAccountRuntime
  manifest: KernelPerpsAaDeploymentManifest
}) {
  const scope = runtime.kernel.scope
  const id = useId()
  const client = usePublicClient({ chainId: PERPS_CHAIN_ID })
  const { data: walletClient } = useWalletClient({ chainId: PERPS_CHAIN_ID })
  const isCorrectChain = useChainId() === PERPS_CHAIN_ID
  const { switchToArbitrumSepolia, isSwitching, switchError } = useSwitchToArbitrumSepolia()
  const { mode, revision } = useGasPaymentPreference(runtime.gasPayment.scope)
  const paysEthFromWallet = runtime.gasPayment.paysEthFromWallet === true
  const inFlight = useRef(false)
  const withdrawalRequest = useRef<AbortController>(undefined)
  const [busy, setBusy] = useState(false)
  const [form, setForm] = useState<FundingAction>()
  const [amountText, setAmountText] = useState('')
  const [reviewedWithdrawal, setReviewedWithdrawal] = useState<{ quote: KernelActionQuote; revision: string }>()
  const [topUpHash, setTopUpHash] = useState<Hex>()
  const [notice, setNotice] = useState<{ message: string; error?: boolean }>()
  const balances = useQuery({
    queryKey: ['kernel-eth-funding', scope.deployment, scope.chainId, scope.sender],
    queryFn: () => readKernelEthFunds(runtime, client),
    enabled: Boolean(client),
    retry: false,
    staleTime: 10_000,
    refetchInterval: 10_000,
  })
  const snapshot = balances.data
  const amount = parseKernelEthAmount(amountText)
  const quote = !paysEthFromWallet && mode === 'eth' && reviewedWithdrawal?.revision === revision ? reviewedWithdrawal.quote : undefined
  const withdrawal = form !== undefined && form !== 'topup'
  const readyForWithdrawal = mode === 'eth' && isKernelGasModeReady(runtime.gasPayment.readiness, 'eth', paysEthFromWallet)
  const canContinue = isCorrectChain && !balances.isError

  useLayoutEffect(() => () => {
    withdrawalRequest.current?.abort()
  }, [canContinue, paysEthFromWallet, readyForWithdrawal, revision, runtime.ownerAddress, scope.deployment, scope.sender])

  function isCurrentEthPreference() {
    const current = readGasPaymentPreference(runtime.gasPayment.scope)
    return current.mode === 'eth' && current.revision === revision
  }

  function choose(next?: FundingAction) {
    setForm(next)
    setAmountText('')
    setReviewedWithdrawal(undefined)
    setNotice(undefined)
  }

  async function run(action: () => Promise<void>) {
    if (inFlight.current) return
    inFlight.current = true
    setBusy(true)
    setNotice(undefined)
    try {
      await action()
    } catch (cause) {
      if (cause instanceof KernelObservedPendingError) {
        choose()
        setNotice({ message: cause.message })
      } else {
        setNotice({ message: cause instanceof Error ? cause.message : 'Unable to complete this action.', error: true })
      }
    } finally {
      setBusy(false)
      inFlight.current = false
    }
  }

  function requestTopUp() {
    if (!snapshot || !walletClient || !canContinue || amount === undefined) return
    void run(async () => {
      let hash: Hex
      try {
        hash = await sendKernelEthTopUp(runtime, client, walletClient, amount)
      } catch (cause) {
        const errorNames = Array.from(transactionErrorRecords(cause), record => errorField(record, 'name'))
        if (transactionFailureCode(cause) === 'WALLET_DECLINED' || errorNames.includes('UserRejectedRequestError')) {
          setNotice({ message: 'You declined the ETH transfer in your wallet.' })
          return
        }
        if (errorNames.includes('FeeCapTooLowError')) {
          throw new Error(`${PERPS_NETWORK_NAME} rejected the gas fee cap. Review a fresh ETH transfer.`, { cause })
        }
        throw new Error('The ETH transfer could not be verified. Check your wallet before retrying.', { cause })
      }
      setTopUpHash(hash)
      setForm(undefined)
      let confirmed: Hex
      try {
        confirmed = await confirmKernelEthTopUp(client, hash, runtime.ownerAddress, snapshot.address, amount)
      } catch (cause) {
        throw new Error('Check the ETH transfer in the explorer before retrying.', { cause })
      }
      setTopUpHash(confirmed)
      await balances.refetch()
      setNotice({ message: 'ETH transfer confirmed. Reopen your transaction review for a fresh gas quote.' })
    })
  }

  function requestWithdrawal() {
    if (!snapshot || !withdrawal || !canContinue || !readyForWithdrawal || !isCurrentEthPreference() ||
      amount === undefined || amount > snapshot[form]) return
    void run(async () => {
      const action = buildKernelEthWithdrawal(runtime, form, amount)
      const request = new AbortController()
      withdrawalRequest.current = request
      let reviewed: KernelActionQuote
      try {
        reviewed = quote ?? await runtime.kernel.quoteAction(action, request.signal)
      } catch (cause) {
        if (request.signal.aborted) return
        throw cause
      } finally {
        withdrawalRequest.current = undefined
      }
      if (request.signal.aborted) return
      if (!isCurrentEthPreference() || reviewed.mode !== 'eth' || paysEthFromWallet !== (reviewed.payer === 'wallet')) {
        setReviewedWithdrawal(undefined)
        throw new Error('The gas setting changed. Try the withdrawal again.')
      }
      if (!kernelQuoteIsFresh(reviewed)) {
        setReviewedWithdrawal(undefined)
        throw new Error('The gas quote expired. Try the withdrawal again.')
      }
      if (!paysEthFromWallet && !quote) {
        setReviewedWithdrawal({ quote: reviewed, revision })
        return
      }
      await runtime.kernel.execute({ manifest, runtime, action, ownerAddress: runtime.ownerAddress, kernelQuote: reviewed })
      choose()
      await balances.refetch()
      setNotice({ message: 'ETH withdrawal confirmed.' })
    })
  }

  return (
    <section
      aria-labelledby={`${id}-title`}
      aria-busy={busy}
      className="flex flex-col justify-between space-y-3 border border-brand-border/25 bg-app-bg p-4"
    >
      <div className="space-y-3">
        <div>
          <p className="text-[11px] font-semibold uppercase tracking-[0.12em] text-brand-peach">
            {paysEthFromWallet ? 'Account funds' : 'Gas & margin'}
          </p>
          <h3 id={`${id}-title`} className="mt-0.5 text-sm font-semibold text-content-primary">
            {paysEthFromWallet ? 'Trading Account balances' : 'ETH for gas'}
          </h3>
        </div>
        {snapshot ? (
          <>
            {balances.isError && (
              <p role="status" className="border border-warning/35 bg-warning-bg px-3 py-2 text-xs text-warning">
                Showing the last verified balances. Wait for verification to resume before continuing.
              </p>
            )}
            <dl className="divide-y divide-brand-border/15 border-y border-brand-border/15 text-xs">
              <div className="flex items-baseline justify-between gap-3 py-2">
                <dt className="text-content-secondary">Trading Account ETH</dt>
                <dd className="font-mono font-semibold tabular-nums text-content-primary">
                  {formatEther(snapshot.account)} ETH
                </dd>
              </div>
              {snapshot.entrypoint > 0n && (
                <div className="flex items-baseline justify-between gap-3 py-2">
                  <dt className="text-content-secondary">EntryPoint ETH deposit</dt>
                  <dd className="font-mono font-semibold tabular-nums text-content-primary">
                    {formatEther(snapshot.entrypoint)} ETH
                  </dd>
                </div>
              )}
              <div className="flex items-baseline justify-between gap-3 py-2">
                <dt className="text-content-secondary">Perps margin</dt>
                <dd className="font-mono font-semibold tabular-nums text-content-primary">
                  {snapshot.margin === undefined
                    ? 'Unavailable'
                    : `${formatUnits(snapshot.margin, 6)} ${PERPS_SETTLEMENT_TOKEN_LABEL}`}
                </dd>
              </div>
            </dl>
            {!paysEthFromWallet && (
              <div className="space-y-1.5 border border-brand-border/20 bg-surface-panel/45 p-2.5 text-xs text-content-secondary">
                <div className="flex items-center justify-between gap-2">
                  <span>ETH funding address on {PERPS_NETWORK_NAME}</span>
                  <CopyButton
                    value={snapshot.address}
                    ariaLabel="Copy funding address"
                    size="xs"
                    disabled={busy}
                    onCopy={async () => {
                      let copied = false
                      await run(async () => {
                        const recipient = await verifyKernelEthRecipient(runtime)
                        await navigator.clipboard.writeText(recipient.address)
                        setNotice({ message: 'Funding address copied.' })
                        copied = true
                      })
                      return copied
                    }}
                  />
                </div>
                <p className="break-all font-mono text-[11px] text-content-primary">
                  {snapshot.address}
                </p>
              </div>
            )}
            <div className="flex flex-wrap gap-2">
              {!paysEthFromWallet && (
                <Button size="sm" disabled={busy} onClick={() => { choose('topup') }}>
                  Add ETH
                </Button>
              )}
              {snapshot.account > 0n && (
                <Button size="sm" variant="secondary" disabled={busy} onClick={() => { choose('account') }}>
                  Withdraw ETH
                </Button>
              )}
              {snapshot.entrypoint > 0n && (
                <Button size="sm" variant="secondary" disabled={busy} onClick={() => { choose('entrypoint') }}>
                  Withdraw EntryPoint deposit
                </Button>
              )}
            </div>
            {form !== undefined && (
              <div className="space-y-3 border border-brand-border/25 bg-surface-panel/45 p-3.5">
                <Input
                  label={form === 'topup' ? 'ETH to add' : 'ETH to withdraw'}
                  formatQuantity
                  inputMode="decimal"
                  maxLength={80}
                  value={amountText}
                  disabled={busy}
                  onChange={event => {
                    setAmountText(unformatQuantityInput(event.target.value))
                    setReviewedWithdrawal(undefined)
                    setNotice(undefined)
                  }}
                />
                {form === 'topup' ? (
                  <p className="text-xs leading-5 text-content-secondary">
                    Your Owner Wallet pays for the transfer. The ETH goes to the Trading Account address above.
                  </p>
                ) : (
                  <p className="text-xs leading-5 text-content-secondary">
                    The withdrawal goes to your Owner Wallet.{' '}
                    {mode === 'eth' &&
                      (paysEthFromWallet
                        ? 'Your Owner Wallet pays for gas.'
                        : form === 'entrypoint'
                          ? 'Leave enough in the EntryPoint deposit for the maximum gas charge.'
                          : 'Leave enough ETH for gas if the EntryPoint deposit cannot cover the maximum.')}
                  </p>
                )}
                {quote && amount !== undefined && (
                  <dl className="divide-y divide-brand-border/15 border-y border-brand-border/15 text-xs text-content-secondary">
                    <div className="flex justify-between gap-3 py-1.5">
                      <dt>Withdraw to Owner Wallet</dt>
                      <dd className="font-mono font-semibold tabular-nums text-content-primary">
                        {formatEther(amount)} ETH
                      </dd>
                    </div>
                    <div className="flex flex-wrap justify-between gap-x-3 py-1.5">
                      <dt>Recipient</dt>
                      <dd className="break-all font-mono text-[11px] text-content-primary">
                        {runtime.ownerAddress}
                      </dd>
                    </div>
                    <div className="flex justify-between gap-3 py-1.5">
                      <dt>Network gas</dt>
                      <dd className="font-mono font-semibold tabular-nums text-content-primary">
                        Up to {formatEther(quote.maxNetworkGasWei)} ETH
                      </dd>
                    </div>
                  </dl>
                )}
                {withdrawal && !readyForWithdrawal && (
                  <p role="status" className="border border-warning/35 bg-warning-bg px-3 py-2 text-xs text-warning">
                    {mode === 'sponsored'
                      ? 'Turn off Gas sponsorship in Trading Account activity to withdraw ETH.'
                      : 'ETH payments are currently unavailable.'}
                  </p>
                )}
                {!isCorrectChain && (
                  <div className="space-y-2 border border-warning/35 bg-warning-bg p-3">
                    <p role="status" className="text-xs text-warning">
                      Use {PERPS_NETWORK_NAME} to {form === 'topup' ? 'send' : 'withdraw'} ETH.
                    </p>
                    <Button
                      size="sm"
                      variant="secondary"
                      disabled={busy || isSwitching}
                      onClick={() => {
                        void switchToArbitrumSepolia()
                      }}
                    >
                      Switch to {PERPS_NETWORK_NAME}
                    </Button>
                    {switchError && <p role="alert" className="text-xs text-warning">{switchError}</p>}
                  </div>
                )}
                <div className="flex flex-wrap gap-2">
                  <Button size="sm" variant="secondary" disabled={busy} onClick={() => { choose() }}>
                    Cancel
                  </Button>
                  {form === 'topup' ? (
                    <Button
                      size="sm"
                      disabled={busy || !canContinue || !walletClient || amount === undefined}
                      onClick={requestTopUp}
                    >
                      Send ETH from Owner Wallet
                    </Button>
                  ) : (
                    <Button
                      size="sm"
                      disabled={
                        busy ||
                        !canContinue ||
                        !readyForWithdrawal ||
                        amount === undefined ||
                        amount > snapshot[form]
                      }
                      onClick={requestWithdrawal}
                    >
                      {paysEthFromWallet
                        ? 'Withdraw to Owner Wallet'
                        : quote
                          ? 'Continue to wallet'
                          : 'Review withdrawal'}
                    </Button>
                  )}
                </div>
              </div>
            )}
          </>
        ) : (
          <p role="status" className="text-xs leading-5 text-content-secondary">
            {balances.isError
              ? 'Trading Account ETH balances are temporarily unavailable.'
              : 'Verifying the Trading Account funding address…'}
          </p>
        )}
      </div>
      {(busy || notice !== undefined || topUpHash !== undefined) && (
        <div className="space-y-2 border-t border-brand-border/15 pt-2.5">
          {busy && (
            <p role="status" className="text-xs text-content-secondary">
              Check your wallet if approval is requested.
            </p>
          )}
          {notice && (
            <p
              role={notice.error ? 'alert' : 'status'}
              className={`text-xs leading-5 ${notice.error ? 'text-warning' : 'text-content-secondary'}`}
            >
              {notice.message}
            </p>
          )}
          {topUpHash && (
            <div className="flex flex-wrap items-center gap-1.5 text-xs text-content-secondary">
              <span>ETH transfer:</span>
              <TransactionHashLink
                hash={topUpHash}
                href={getExplorerTxUrl(scope.chainId, topUpHash)}
                size="sm"
                tone="secondary"
                ariaLabel="View ETH transfer on Plether Insights"
              />
            </div>
          )}
        </div>
      )}
    </section>
  )
}
