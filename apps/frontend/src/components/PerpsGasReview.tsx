import { formatEther } from 'viem'
import type { PerpsGasReviewView } from '../hooks/usePerpsGasReview'
import type { KernelActionQuote } from '../perps-aa/kernelRuntime'
import { findKernelGasFundingError } from '../perps-aa/kernelRpc'
import { Button, ModalActions } from './ui'

export function PerpsGasReview({ gas, quote, error, showSettings = true, showAvailabilityNotice = true, onOpenSettings }: {
  gas: PerpsGasReviewView
  quote?: KernelActionQuote
  error?: unknown
  showSettings?: boolean
  showAvailabilityNotice?: boolean
  onOpenSettings?: () => void
}) {
  if (!gas) return null
  const mode = quote?.mode ?? gas.preference.mode
  const payFromWallet = mode === 'eth' && (quote ? quote.payer === 'wallet' : gas.paysEthFromWallet)
  const fundingError = mode === 'eth' && !payFromWallet ? findKernelGasFundingError(error) : undefined
  const funding = fundingError?.funding
  return (
    <div className="space-y-2 text-sm text-content-secondary">
      <dl className="space-y-1">
        <div className="flex justify-between gap-3">
          <dt>Network gas</dt>
          <dd className="text-right font-semibold text-content-primary">{mode === 'sponsored' ? 'Sponsored by Plether' : payFromWallet ? 'Pay from wallet' : 'Pay with ETH'}</dd>
        </div>
        {mode === 'eth' && quote && !funding ? (
          <div className="flex justify-between gap-3">
            <dt>Maximum network gas</dt>
            <dd className="text-right font-semibold text-content-primary">{formatEther(quote.maxNetworkGasWei)} ETH</dd>
          </div>
        ) : null}
        {funding && (
          <>
            <div className="flex justify-between gap-3">
              <dt>Estimated maximum network gas</dt>
              <dd className="text-right font-semibold text-content-primary">{formatEther(funding.maxNetworkGasWei)} ETH</dd>
            </div>
            <div className="flex justify-between gap-3">
              <dt>Trading Account ETH</dt>
              <dd>{formatEther(funding.balanceWei)} ETH</dd>
            </div>
            {funding.entryPointDepositWei > 0n && (
              <div className="flex justify-between gap-3">
                <dt>EntryPoint ETH deposit</dt>
                <dd>{formatEther(funding.entryPointDepositWei)} ETH</dd>
              </div>
            )}
          </>
        )}
      </dl>
      {mode === 'eth' && quote && !funding ? <p className="text-xs text-content-secondary">Upper bound; actual Arbitrum gas paid is usually much lower.</p> : null}
      {payFromWallet && quote && <p>Sign the Trading Account action, then confirm the gas payment in your Owner Wallet.</p>}
      {funding && <p role="status">Add at least {formatEther(funding.shortfallWei)} ETH, then review a fresh gas quote.</p>}
      {showAvailabilityNotice && !gas.available ? <p role="status">{mode === 'sponsored' ? 'Gas sponsorship is currently unavailable.' : 'Paying gas with ETH is currently unavailable.'}</p> : null}
      {showSettings && fundingError ? (
        <button type="button" className="inline-flex items-center text-sm font-semibold text-brand-peach underline underline-offset-4 transition-colors hover:text-content-primary" onClick={onOpenSettings ?? gas.openActivity}>
          Add ETH
        </button>
      ) : null}
    </div>
  )
}

export function KernelGasApprovalButtons({ confirm, cancel, disabled = false }: { confirm: () => void; cancel: () => void; disabled?: boolean }) {
  return (
    <ModalActions
      secondary={<Button type="button" variant="secondary" onClick={cancel}>Cancel gas review</Button>}
      primary={<Button type="button" variant="accent" disabled={disabled} onClick={confirm}>Continue to wallet</Button>}
    />
  )
}
