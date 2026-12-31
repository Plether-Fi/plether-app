import { useMemo, useState } from 'react'
import { formatUnits, type Address } from 'viem'
import { Alert, Button, Input, ModalActions, TokenAmount, TokenLabel } from './ui'
import {
  BRIDGE_DEFAULT_SLIPPAGE_BPS,
  BRIDGE_DESTINATION_CHAIN_ID,
  BRIDGE_MAX_SLIPPAGE_BPS,
  BRIDGE_MIN_SLIPPAGE_BPS,
  BRIDGE_ORIGIN_CHAINS,
  getBridgeChain,
  getBridgeToken,
  isBridgeDepositBuildEnabled,
} from '../bridge/registry'
import { bitpontFundingUrl } from '../bridge/bitpont'
import { BridgeRouteUnavailableError, type BridgeOriginChainId, type BridgeRuntimeConfig } from '../bridge/types'
import {
  DEFAULT_PRICE_IMPACT_THRESHOLDS,
  formatBridgeTokenAmount,
  parseBridgeTokenInput,
  sortBridgeTokensByBalance,
} from '../bridge/validation'
import { useBridgeBalances } from '../hooks/useBridgeBalances'
import type { UseBridgeDepositResult } from '../hooks/useBridgeDeposit'
import { useBridgeQuote } from '../hooks/useBridgeQuote'
import { BridgeNetworkSelect } from './BridgeNetworkSelect'
import { BridgeProgressCard } from './BridgeProgressCard'
import { BridgeQuoteSummary } from './BridgeQuoteSummary'
import { BridgeTokenIcon } from './BridgeTokenIcon'
import { BridgeTokenSelect } from './BridgeTokenSelect'
import { unformatQuantityInput } from '../utils/quantityInput'

export interface BridgeDepositFlowProps {
  ownerAddress?: Address
  tradingAccountAddress?: Address
  connectedChainId?: number
  isConnected: boolean
  ownerArbUsdgBalance?: bigint
  bridgeConfig?: BridgeRuntimeConfig
  usesGaslessMarginDeposit: boolean
  bridgeDeposit: UseBridgeDepositResult
  onConnect: () => void
  onClose: () => void
}

function isNumericInput(value: string): boolean {
  return value === '' || /^\d*(?:\.\d*)?$/.test(value)
}

export function BridgeDepositFlow({
  ownerAddress,
  tradingAccountAddress,
  connectedChainId,
  isConnected,
  ownerArbUsdgBalance,
  bridgeConfig,
  usesGaslessMarginDeposit,
  bridgeDeposit,
  onConnect,
  onClose,
}: BridgeDepositFlowProps) {
  const allowedChains = useMemo(() => {
    const allowedSet = bridgeConfig ? new Set(bridgeConfig.allowedOriginChainIds) : null
    const filtered = allowedSet
      ? BRIDGE_ORIGIN_CHAINS.filter((chain) => allowedSet.has(chain.chainId))
      : BRIDGE_ORIGIN_CHAINS
    return filtered.length > 0 ? filtered : BRIDGE_ORIGIN_CHAINS
  }, [bridgeConfig])

  const defaultChainId: BridgeOriginChainId =
    allowedChains.find((chain) => chain.chainId === connectedChainId)?.chainId ??
    allowedChains[0].chainId

  const [selectedChainId, setSelectedChainId] = useState<BridgeOriginChainId>(defaultChainId)
  const selectedChain = getBridgeChain(selectedChainId) ?? allowedChains[0]
  const [manualTokenSelection, setManualTokenSelection] = useState<{
    chainId: BridgeOriginChainId
    address: Address
  } | null>(null)
  const [amountInput, setAmountInput] = useState('')
  const [highImpactConfirmed, setHighImpactConfirmed] = useState(false)
  const [selectedSlippageBps, setSelectedSlippageBps] = useState<number>(
    () => bridgeConfig?.defaultSlippageBps ?? BRIDGE_DEFAULT_SLIPPAGE_BPS,
  )

  const maxSlippageBps = bridgeConfig?.maxSlippageBps ?? BRIDGE_MAX_SLIPPAGE_BPS
  const slippageBps = Math.min(maxSlippageBps, Math.max(BRIDGE_MIN_SLIPPAGE_BPS, selectedSlippageBps))

  const inProgressView = bridgeDeposit.stage !== 'idle' && (
    bridgeDeposit.pendingRecord !== null ||
    bridgeDeposit.stage === 'switching_origin_chain' ||
    bridgeDeposit.stage === 'checking_allowance' ||
    bridgeDeposit.stage === 'resetting_allowance' ||
    bridgeDeposit.stage === 'approving' ||
    bridgeDeposit.stage === 'signing_bridge' ||
    bridgeDeposit.stage === 'completed'
  )

  const balances = useBridgeBalances({
    chainId: selectedChain.chainId,
    ownerAddress,
    enabled: isConnected && !inProgressView,
  })

  const orderedChainTokens = useMemo(
    () => sortBridgeTokensByBalance(selectedChain.tokens, balances.tokenBalances),
    [selectedChain.tokens, balances.tokenBalances],
  )
  const effectiveTokenAddress =
    manualTokenSelection?.chainId === selectedChain.chainId
      ? manualTokenSelection.address
      : orderedChainTokens[0].address
  const selectedToken = getBridgeToken(selectedChain.chainId, effectiveTokenAddress) ?? orderedChainTokens[0]

  const selectedTokenBalance = balances.getTokenBalance(selectedToken.address)
  const parsedAmount = parseBridgeTokenInput(amountInput, selectedToken.decimals)
  const exceedsBalance = selectedTokenBalance !== undefined && parsedAmount > selectedTokenBalance
  const thresholds = useMemo(() => ({
    warningBps: bridgeConfig?.priceImpactWarningBps ?? DEFAULT_PRICE_IMPACT_THRESHOLDS.warningBps,
    confirmBps: bridgeConfig?.priceImpactConfirmBps ?? DEFAULT_PRICE_IMPACT_THRESHOLDS.confirmBps,
    blockBps: bridgeConfig?.priceImpactBlockBps ?? DEFAULT_PRICE_IMPACT_THRESHOLDS.blockBps,
  }), [bridgeConfig])

  const isAtomicConfigured = Boolean(
    bridgeConfig?.depositMode === 'atomic_margin' && bridgeConfig.depositAdapterAddress,
  )
  const useAtomicQuote = isAtomicConfigured && Boolean(tradingAccountAddress)

  const quoteState = useBridgeQuote({
    enabled:
      isConnected &&
      !inProgressView &&
      parsedAmount > 0n &&
      !exceedsBalance &&
      (!isAtomicConfigured || Boolean(tradingAccountAddress)),
    paused: bridgeDeposit.isBusy,
    fromChainId: selectedChain.chainId,
    fromToken: selectedToken.address,
    fromAmount: parsedAmount,
    fromAddress: ownerAddress,
    beneficiary: useAtomicQuote ? tradingAccountAddress : undefined,
    expectedAdapterAddress: useAtomicQuote ? (bridgeConfig?.depositAdapterAddress ?? undefined) : undefined,
    slippageBps,
    thresholds,
  })

  const handleChainChange = (nextChainId: BridgeOriginChainId) => {
    setSelectedChainId(nextChainId)
    setManualTokenSelection(null)
    setAmountInput('')
    setHighImpactConfirmed(false)
    bridgeDeposit.resetError()
  }

  const handleTokenChange = (nextToken: Address) => {
    setManualTokenSelection({ chainId: selectedChain.chainId, address: nextToken })
    setHighImpactConfirmed(false)
    bridgeDeposit.resetError()
  }

  const handleRecoverPartial = (tokenAddress: Address, amountRaw?: string) => {
    void bridgeDeposit.dismissPending()
    setSelectedChainId(BRIDGE_DESTINATION_CHAIN_ID)
    const arbToken = getBridgeToken(BRIDGE_DESTINATION_CHAIN_ID, tokenAddress)
    if (arbToken) {
      setManualTokenSelection({ chainId: BRIDGE_DESTINATION_CHAIN_ID, address: arbToken.address })
      if (amountRaw && /^[1-9]\d*$/.test(amountRaw)) {
        setAmountInput(formatUnits(BigInt(amountRaw), arbToken.decimals))
      }
    } else {
      setManualTokenSelection(null)
    }
    setHighImpactConfirmed(false)
  }

  if (inProgressView) {
    return (
      <BridgeProgressCard
        stage={bridgeDeposit.stage}
        pendingRecord={bridgeDeposit.pendingRecord}
        status={bridgeDeposit.status}
        depositableAmount={bridgeDeposit.depositableAmount}
        creditedAmount={bridgeDeposit.creditedAmount}
        error={bridgeDeposit.error}
        connectedChainId={connectedChainId}
        usesGaslessMarginDeposit={usesGaslessMarginDeposit}
        onCompleteMarginDeposit={() => {
          void bridgeDeposit.completeMarginDeposit()
        }}
        onRecoverPartialToken={handleRecoverPartial}
        onDismiss={() => {
          void bridgeDeposit.dismissPending()
        }}
        onCloseModal={onClose}
      />
    )
  }

  const isSameChainSwap = Boolean(selectedChain.isSameChainSwap)
  const isAtomicActive = quoteState.quote?.depositMode === 'atomic_margin' || useAtomicQuote
  const isBlockedByImpact = quoteState.priceImpact?.level === 'blocked'
  const needsImpactConfirm = quoteState.priceImpact?.level === 'confirm' && !highImpactConfirmed
  const hasZeroOriginGas = balances.nativeBalance !== undefined && balances.nativeBalance === 0n
  const fundingUrl =
    isConnected && ownerAddress && parsedAmount > 0n && !balances.isLoading &&
    selectedTokenBalance !== undefined && !exceedsBalance &&
    balances.nativeBalance !== undefined && !hasZeroOriginGas &&
    !bridgeDeposit.isBusy && !bridgeDeposit.pendingRecord && !bridgeDeposit.error && !isBlockedByImpact &&
    !quoteState.quote && !quoteState.isDebouncing && !quoteState.isFetching && !quoteState.isLoading &&
    quoteState.error instanceof BridgeRouteUnavailableError && isBridgeDepositBuildEnabled()
      ? bitpontFundingUrl(bridgeConfig, selectedChain.chainId, selectedToken.address)
      : undefined

  const canSubmit = Boolean(
    isConnected &&
    ownerAddress &&
    parsedAmount > 0n &&
    !exceedsBalance &&
    !hasZeroOriginGas &&
    quoteState.quote &&
    !quoteState.isStale &&
    !quoteState.isDebouncing &&
    !isBlockedByImpact &&
    !needsImpactConfirm &&
    !bridgeDeposit.isBusy,
  )

  const ctaLabel = !isConnected
    ? 'Connect wallet'
    : isSameChainSwap
      ? isAtomicActive
        ? 'Swap & deposit'
        : `Swap ${selectedToken.symbol}`
      : isAtomicActive
        ? 'Bridge & deposit'
        : `Bridge ${selectedToken.symbol}`

  return (
    <div className="space-y-4">
      <p className="text-sm leading-6 text-content-secondary">
        {isSameChainSwap
          ? isAtomicActive
            ? 'Swap an Arbitrum stablecoin and deposit USDG straight into your Margin Account in one transaction.'
            : 'Swap an Arbitrum stablecoin into USDG in your Owner Wallet, then deposit it into your Margin Account.'
          : isAtomicActive
            ? 'Bridge any supported EVM stablecoin straight into your Arbitrum Margin Account in one click — no Arbitrum ETH required.'
            : 'Bridge any supported EVM stablecoin to Arbitrum One USDG in your Owner Wallet, then deposit into your Margin Account with zero Arbitrum ETH.'}
      </p>

      <div className="grid grid-cols-1 gap-3 sm:grid-cols-2">
        <BridgeNetworkSelect
          chains={allowedChains}
          value={selectedChain.chainId}
          disabled={bridgeDeposit.isBusy}
          onChange={handleChainChange}
        />
        <BridgeTokenSelect
          tokens={selectedChain.tokens}
          value={selectedToken.address}
          balances={balances.tokenBalances}
          disabled={bridgeDeposit.isBusy}
          onChange={handleTokenChange}
        />
      </div>

      <div className="space-y-2">
        <Input
          label="Amount"
          formatQuantity
          value={amountInput}
          disabled={bridgeDeposit.isBusy}
          onChange={(event) => {
            const nextValue = unformatQuantityInput(event.target.value)
            if (isNumericInput(nextValue)) {
              if (nextValue.length > 0 && manualTokenSelection?.chainId !== selectedChain.chainId) {
                setManualTokenSelection({ chainId: selectedChain.chainId, address: selectedToken.address })
              }
              setAmountInput(nextValue)
              setHighImpactConfirmed(false)
              bridgeDeposit.resetError()
            }
          }}
          rightElement={
            <span className="inline-flex items-center gap-1.5">
              <BridgeTokenIcon symbol={selectedToken.symbol} size={18} />
              <TokenLabel token={selectedToken.symbol} />
            </span>
          }
        />
        <div className="flex items-center justify-between gap-2 text-xs text-content-secondary">
          <label className="inline-flex items-center gap-1.5">
            <span>Max slippage</span>
            <select
              aria-label="Max bridge slippage"
              value={slippageBps}
              disabled={bridgeDeposit.isBusy}
              onChange={(event) => {
                setSelectedSlippageBps(Number(event.target.value))
                setHighImpactConfirmed(false)
              }}
              className="border border-brand-border/25 bg-app-bg px-2 py-0.5 text-xs font-medium text-content-primary focus:border-brand-peach focus:outline-none"
            >
              {[10, 25, 50].filter((bps) => bps <= maxSlippageBps).map((bps) => (
                <option key={bps} value={bps} className="bg-app-bg">
                  {(bps / 100).toFixed(2)}%
                </option>
              ))}
            </select>
          </label>
          <button
            type="button"
            disabled={!selectedTokenBalance || selectedTokenBalance === 0n || bridgeDeposit.isBusy}
            className="group cursor-pointer inline-flex shrink-0 items-center gap-1 font-semibold text-content-secondary transition-colors enabled:hover:text-brand-peach disabled:cursor-not-allowed disabled:opacity-50"
            onClick={() => {
              if (!selectedTokenBalance || selectedTokenBalance === 0n) return
              setAmountInput(formatUnits(selectedTokenBalance, selectedToken.decimals))
              setHighImpactConfirmed(false)
              bridgeDeposit.resetError()
            }}
          >
            <span className="button-underline-label">Max:</span>
            <TokenAmount
              token={selectedToken.symbol}
              amount={formatBridgeTokenAmount(selectedTokenBalance, selectedToken.decimals)}
              amountClassName="button-underline-label"
            />
          </button>
        </div>
      </div>

      {exceedsBalance ? (
        <Alert variant="error" hideIcon>
          Amount exceeds your {selectedChain.shortName} {selectedToken.symbol} balance.
        </Alert>
      ) : null}

      {isConnected && parsedAmount > 0n && hasZeroOriginGas ? (
        <Alert variant="error" hideIcon>
          You need {selectedChain.nativeSymbol} on {selectedChain.name} to cover origin network gas.
        </Alert>
      ) : null}

      <BridgeQuoteSummary
        quote={quoteState.quote}
        isAtomicMode={isAtomicActive}
        priceImpact={quoteState.priceImpact}
        isLoading={quoteState.isLoading || quoteState.isDebouncing}
        isFetching={quoteState.isFetching}
        isStale={quoteState.isStale}
        highImpactConfirmed={highImpactConfirmed}
        onHighImpactConfirmedChange={setHighImpactConfirmed}
        onRefresh={quoteState.refetch}
      />

      {quoteState.error && !exceedsBalance ? (
        <Alert variant="error" hideIcon>
          {quoteState.error.message}
        </Alert>
      ) : null}

      {bridgeDeposit.error ? (
        <Alert variant="error" hideIcon>
          {bridgeDeposit.error}
        </Alert>
      ) : null}

      {fundingUrl ? (
        <aside className="space-y-1 text-sm text-content-secondary">
          <p>External service. Bitpont can earn fees on eligible routes. Review a fresh quote and total costs.</p>
          <a className="text-brand-peach underline" href={fundingUrl} target="_blank" rel="noopener noreferrer">
            {isSameChainSwap ? 'Swap' : 'Bridge'} {selectedChain.chainId === 56 ? 'Binance-Peg USDC' : 'USDC'} to Arbitrum USDG on Bitpont ↗
          </a>
          <p>
            Receive USDG in your Owner Wallet, then return to recheck your balance and deposit it into margin separately.
          </p>
        </aside>
      ) : null}

      <ModalActions
        secondary={
          <Button type="button" variant="secondary" disabled={bridgeDeposit.isBusy} onClick={onClose}>
            Cancel
          </Button>
        }
        primary={
          <Button
            type="button"
            variant="accent"
            disabled={isConnected ? !canSubmit : false}
            isLoading={bridgeDeposit.isBusy}
            onClick={() => {
              if (!isConnected) {
                onConnect()
                return
              }
              if (!quoteState.quote) return
              setHighImpactConfirmed(false)
              void bridgeDeposit.executeBridge({
                quote: quoteState.quote,
                token: selectedToken,
                preBridgeArbUsdgBalance: ownerArbUsdgBalance ?? 0n,
              })
            }}
          >
            {ctaLabel}
          </Button>
        }
      />
    </div>
  )
}
