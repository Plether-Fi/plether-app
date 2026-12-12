import { Alert, Badge, Spinner, TokenAmount } from './ui'
import { BRIDGE_DESTINATION_CHAIN_ID, BRIDGE_DESTINATION_USDG_DECIMALS } from '../bridge/registry'
import type { BridgePriceImpactAssessment, BridgeQuote } from '../bridge/types'
import { formatBridgeDuration, formatBridgeTokenAmount } from '../bridge/validation'
import { BridgeNetworkIcon } from './BridgeNetworkIcon'
import { BridgeTokenIcon } from './BridgeTokenIcon'

export interface BridgeQuoteSummaryProps {
  quote?: BridgeQuote
  isAtomicMode?: boolean
  priceImpact: BridgePriceImpactAssessment | null
  isLoading: boolean
  isFetching: boolean
  isStale: boolean
  highImpactConfirmed: boolean
  onHighImpactConfirmedChange: (confirmed: boolean) => void
  onRefresh: () => void
}

function formatImpactPercent(impactBps: number): string {
  return `${(impactBps / 100).toFixed(2)}%`
}

function formatUsdCost(value: string): string {
  const numeric = Number(value)
  if (!Number.isFinite(numeric) || numeric <= 0) return '0.00'
  if (numeric < 0.01) return '<0.01'
  return numeric.toFixed(2)
}

export function BridgeQuoteSummary({
  quote,
  isAtomicMode = false,
  priceImpact,
  isLoading,
  isFetching,
  isStale,
  highImpactConfirmed,
  onHighImpactConfirmedChange,
  onRefresh,
}: BridgeQuoteSummaryProps) {
  if (isLoading) {
    return (
      <div className="flex min-h-[184px] items-center justify-center gap-2.5 border border-brand-border/20 bg-app-bg p-4 text-sm text-content-secondary">
        <Spinner size="sm" />
        <span>Finding best route to Arbitrum USDG...</span>
      </div>
    )
  }

  if (!quote) {
    return (
      <div className="min-h-[184px] border border-brand-border/20 bg-app-bg p-4">
        <div className="mb-3 flex items-center justify-between gap-2 border-b border-brand-border/15 pb-2.5">
          <span className="text-xs font-medium uppercase tracking-wider text-content-secondary">Route</span>
          <span className="text-xs text-content-secondary">Enter an amount to preview</span>
        </div>

        <div className="space-y-2 text-sm">
          <div className="flex items-center justify-between gap-3">
            <span className="text-content-secondary">Estimated received</span>
            <span className="inline-flex items-center gap-1.5 font-mono text-xs text-content-secondary">
              <BridgeTokenIcon symbol="USDG" size={16} />
              <span>--</span>
            </span>
          </div>
          <div className="flex items-center justify-between gap-3">
            <span className="text-content-secondary">Minimum received</span>
            <span className="inline-flex items-center gap-1.5 font-mono text-xs text-content-secondary">
              <BridgeTokenIcon symbol="USDG" size={16} />
              <span>--</span>
            </span>
          </div>
          <div className="flex items-center justify-between gap-3">
            <span className="text-content-secondary">Destination</span>
            <span className="inline-flex items-center gap-1.5 text-xs text-content-secondary">
              <BridgeNetworkIcon chainId={BRIDGE_DESTINATION_CHAIN_ID} size={15} />
              <span>
                {isAtomicMode
                  ? 'Arbitrum One · Margin Account (1-click)'
                  : 'Arbitrum One · Owner Wallet → Margin'}
              </span>
            </span>
          </div>
          <div className="flex items-center justify-between gap-3">
            <span className="text-content-secondary">Est. network &amp; route cost</span>
            <span className="font-mono text-xs text-content-secondary">--</span>
          </div>
        </div>
      </div>
    )
  }

  const expectedUsdg = formatBridgeTokenAmount(BigInt(quote.toAmount), BRIDGE_DESTINATION_USDG_DECIMALS)
  const minUsdg = formatBridgeTokenAmount(BigInt(quote.toAmountMin), BRIDGE_DESTINATION_USDG_DECIMALS)
  const totalFeeUsd = Number(quote.feeCostsUsd) + Number(quote.gasCostsUsd)

  return (
    <div className="space-y-3">
      <div className="border border-brand-border/20 bg-app-bg p-4">
        <div className="mb-3 flex items-center justify-between gap-2 border-b border-brand-border/15 pb-2.5">
          <div className="flex items-center gap-2">
            <span className="text-xs font-medium uppercase tracking-wider text-content-secondary">Route</span>
            <Badge variant="default" size="sm">{quote.toolName}</Badge>
          </div>
          <div className="flex items-center gap-2">
            {isFetching ? <Spinner size="sm" /> : null}
            {isStale ? (
              <button
                type="button"
                onClick={onRefresh}
                className="cursor-pointer text-xs font-semibold text-brand-peach underline underline-offset-4 hover:text-content-primary"
              >
                Quote expired — Refresh
              </button>
            ) : (
              <span className="text-xs text-content-secondary">
                Est. {formatBridgeDuration(quote.executionDurationSeconds)}
              </span>
            )}
          </div>
        </div>

        <div className="space-y-2 text-sm">
          <div className="flex items-center justify-between gap-3">
            <span className="text-content-secondary">Estimated received</span>
            <span className="inline-flex items-center gap-1.5 font-semibold text-content-primary">
              <BridgeTokenIcon symbol="USDG" size={16} />
              <TokenAmount token="USDG" amount={expectedUsdg} />
            </span>
          </div>
          <div className="flex items-center justify-between gap-3">
            <span className="text-content-secondary">Minimum received</span>
            <span className="inline-flex items-center gap-1.5 text-content-primary">
              <BridgeTokenIcon symbol="USDG" size={16} />
              <TokenAmount token="USDG" amount={minUsdg} />
            </span>
          </div>
          <div className="flex items-center justify-between gap-3">
            <span className="text-content-secondary">Destination</span>
            <span className="inline-flex items-center gap-1.5 text-xs text-content-primary">
              <BridgeNetworkIcon chainId={BRIDGE_DESTINATION_CHAIN_ID} size={15} />
              <span>
                {quote.depositMode === 'atomic_margin'
                  ? 'Arbitrum One · Margin Account (1-click)'
                  : 'Arbitrum One · Owner Wallet → Margin'}
              </span>
            </span>
          </div>
          <div className="flex items-center justify-between gap-3">
            <span className="text-content-secondary">Est. network & route cost</span>
            <span className="text-xs text-content-secondary">
              ~{formatUsdCost(totalFeeUsd.toFixed(6))} USD equivalent
            </span>
          </div>
          {priceImpact?.impactBps !== null && priceImpact?.impactBps !== undefined && priceImpact.impactBps > 0 ? (
            <div className="flex items-center justify-between gap-3">
              <span className="text-content-secondary">Price impact</span>
              <span
                className={
                  priceImpact.level === 'blocked' || priceImpact.level === 'confirm'
                    ? 'font-semibold text-brand-orange'
                    : priceImpact.level === 'warning'
                      ? 'font-medium text-brand-yellow'
                      : 'text-content-secondary'
                }
              >
                {formatImpactPercent(priceImpact.impactBps)}
              </span>
            </div>
          ) : null}
        </div>
      </div>

      {priceImpact?.level === 'warning' && priceImpact.impactBps !== null ? (
        <Alert variant="warning" hideIcon>
          Price impact is {formatImpactPercent(priceImpact.impactBps)} due to Arbitrum USDG pool depth. Review minimum received before continuing.
        </Alert>
      ) : null}

      {priceImpact?.level === 'confirm' && priceImpact.impactBps !== null ? (
        <Alert variant="warning" hideIcon>
          <p>
            High price impact ({formatImpactPercent(priceImpact.impactBps)}). Consider splitting into smaller deposits or bridging native USDG.
          </p>
          <label className="mt-2.5 flex cursor-pointer items-center gap-2 text-xs font-medium text-content-primary">
            <input
              type="checkbox"
              checked={highImpactConfirmed}
              onChange={(event) => {
                onHighImpactConfirmedChange(event.target.checked)
              }}
              className="h-4 w-4 accent-brand-orange"
            />
            <span>I accept the {formatImpactPercent(priceImpact.impactBps)} price impact and minimum received amount</span>
          </label>
        </Alert>
      ) : null}

      {priceImpact?.level === 'blocked' && priceImpact.impactBps !== null ? (
        <Alert variant="error" hideIcon>
          Price impact ({formatImpactPercent(priceImpact.impactBps)}) exceeds the 2.00% safety limit. Lower the amount or use another stablecoin.
        </Alert>
      ) : null}
    </div>
  )
}
