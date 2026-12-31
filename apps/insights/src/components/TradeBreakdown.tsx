import { useMessages } from '../i18n/analytics'
import { MOCK_USDC } from '../competitionRules'
import type { WalletActivity } from '../api/types'
import { deriveTradeBreakdown, type TradeBreakdown } from '../utils/tradeBreakdown'

function BreakdownWaterfall({ breakdown }: { breakdown: TradeBreakdown }) {
  const i18n = useMessages()
  const nonZeroLines = breakdown.lines.filter((line) => line.value !== 0n)
  if (nonZeroLines.length === 0 && breakdown.actual === 0n) return null

  const steps: {
    label: string
    value: bigint
    from: number
    to: number
    isTotal: boolean
  }[] = []

  let running = 0
  for (const line of nonZeroLines) {
    const delta = Number(line.value) / 1_000_000
    const next = running + delta
    steps.push({
      label: i18n.t(`analytics.tradeShort.${line.kind}`),
      value: line.value,
      from: running,
      to: next,
      isTotal: false,
    })
    running = next
  }

  const actualNum = Number(breakdown.actual) / 1_000_000
  steps.push({
    label: i18n.t('analytics.actualChange'),
    value: breakdown.actual,
    from: 0,
    to: actualNum,
    isTotal: true,
  })

  let minVal = 0
  let maxVal = 0
  for (const step of steps) {
    minVal = Math.min(minVal, step.from, step.to)
    maxVal = Math.max(maxVal, step.from, step.to)
  }
  const span = Math.max(maxVal - minVal, 1e-6)
  const toPct = (v: number) => ((v - minVal) / span) * 100
  const zeroPct = toPct(0)

  return (
    <div
      aria-label={i18n.t('analytics.executionReconciliationWaterfall')}
      className="mb-5 border border-brand-border/20 bg-app-bg/55 p-4"
    >
      <div className="mb-3 flex flex-wrap items-center justify-between gap-2 text-xs font-semibold uppercase tracking-kicker text-content-tertiary">
        <span>{i18n.t('analytics.accountChangeBridge')}</span>
        <span className="font-mono font-normal normal-case tracking-normal">
          {i18n.t('analytics.period0BaselineNet')}
        </span>
      </div>
      <div className="space-y-2">
        {steps.map((step) => {
          const left = Math.min(toPct(step.from), toPct(step.to))
          const rawWidth = Math.abs(toPct(step.to) - toPct(step.from))
          const width = Math.max(rawWidth, 0.9)
          const positive = step.value > 0n
          const negative = step.value < 0n
          const barClass = step.isTotal
            ? positive
              ? 'bg-positive'
              : negative
                ? 'bg-brand-orange'
                : 'bg-content-tertiary'
            : positive
              ? 'bg-positive/75'
              : 'bg-brand-orange/75'
          return (
            <div
              key={`${step.label}-${step.isTotal ? 'total' : 'step'}`}
              className={`grid grid-cols-2 items-center gap-x-3 gap-y-1 text-xs xs:grid-cols-breakdown ${
                step.isTotal ? 'border-t border-brand-border/25 pt-2 font-semibold' : ''
              }`}
            >
              <span
                className={`wrap-anywhere ${
                  step.isTotal ? 'text-content-primary' : 'text-content-secondary'
                }`}
                title={step.label}
              >
                {step.label}
              </span>
              <div className="relative order-last col-span-full h-4 bg-surface-panel/70 xs:order-none xs:col-auto">
                <span
                  aria-hidden="true"
                  className="pointer-events-none absolute inset-y-0 w-px bg-brand-peach/35"
                  style={{ left: `${zeroPct.toFixed(2)}%` }}
                />
                <span
                  aria-hidden="true"
                  className={`absolute top-0.5 bottom-0.5 ${barClass}`}
                  style={{
                    left: `${Math.min(left, 99.1).toFixed(2)}%`,
                    width: `${Math.min(width, 100 - Math.min(left, 99.1)).toFixed(2)}%`,
                  }}
                />
              </div>
              <span
                className={`text-right font-mono tabular-nums ${
                  positive
                    ? 'text-positive'
                    : negative
                      ? 'text-brand-orange'
                      : 'text-content-secondary'
                }`}
              >
                {i18n.fmt.formatTradeAssets(step.value, true, false, '')}
              </span>
            </div>
          )
        })}
      </div>
    </div>
  )
}

export function ExactUsdgAmount({
  value,
  signed = false,
  tone = 'default',
  assetKind,
}: {
  value: bigint
  signed?: boolean
  tone?: 'default' | 'total'
  assetKind?: 'mock'
}) {
  const i18n = useMessages()
  const { primary, subCents, unit } = i18n.fmt.receiptParts(
    value,
    signed,
    assetKind === 'mock' ? MOCK_USDC : i18n.assetSymbol,
  )
  const isZero = value === 0n
  const primaryTone =
    tone === 'total'
      ? value < 0n
        ? 'text-brand-orange'
        : value > 0n
          ? 'text-positive'
          : 'text-content-primary'
      : isZero
        ? 'text-content-tertiary'
        : value > 0n && signed
          ? 'text-positive'
          : 'text-content-primary'

  return (
    <span dir="ltr" className={`whitespace-nowrap font-mono tabular-nums ${primaryTone}`}>
      <span>{primary}</span>
      {subCents ? <span className="text-xs text-content-tertiary">{subCents}</span> : null}
      {unit ? <span className="text-xs font-normal text-content-tertiary">{unit}</span> : null}
    </span>
  )
}

export function TradeFee({ item, assetKind }: { item: WalletActivity; assetKind?: 'mock' }) {
  const i18n = useMessages()
  const breakdown = deriveTradeBreakdown(item.execution, item.type)
  return (
    <>
      {breakdown
        ? i18n.fmt.formatTradeAssets(
            breakdown.fee,
            false,
            false,
            assetKind === 'mock' ? MOCK_USDC : i18n.assetSymbol,
          )
        : '—'}
    </>
  )
}

export function TradeVpi({ item, assetKind }: { item: WalletActivity; assetKind?: 'mock' }) {
  const i18n = useMessages()
  const breakdown = deriveTradeBreakdown(item.execution, item.type)
  const value = breakdown?.vpi
  if (value === undefined) return <>—</>
  return (
    <span className={value < 0n ? 'text-positive' : value > 0n ? 'text-brand-orange' : 'text-content-primary'}>
      {value < 0n ? i18n.t('analytics.rebate') : value > 0n ? i18n.t('analytics.charge') : ''}
      {i18n.fmt.formatTradeAssets(
        value < 0n ? -value : value,
        false,
        false,
        assetKind === 'mock' ? MOCK_USDC : i18n.assetSymbol,
      )}
    </span>
  )
}

export function TradeNotice({ item }: { item: WalletActivity }) {
  const i18n = useMessages()
  const breakdown = deriveTradeBreakdown(item.execution, item.type)
  return (
    <p className="mt-1 text-xs font-normal text-content-secondary">
      {breakdown?.notice
        ? i18n.t(`analytics.notice.${breakdown.notice}`)
        : breakdown
          ? null
          : i18n.t('analytics.breakdownUnavailable')}
    </p>
  )
}

export function TradeBreakdownDetails({ item, assetKind }: { item: WalletActivity; assetKind?: 'mock' }) {
  const i18n = useMessages()
  const breakdown = deriveTradeBreakdown(item.execution, item.type)
  const unitName = assetKind === 'mock' ? MOCK_USDC : i18n.assetSymbol
  if (!breakdown) {
    return (
      <p className="text-content-secondary">
        {i18n.t('analytics.breakdownUnavailableACompleteUnambiguousExecution')}
      </p>
    )
  }
  return (
    <div className="text-sm">
      <BreakdownWaterfall breakdown={breakdown} />
      <dl className="divide-y divide-brand-border/15">
        {breakdown.lines.map((line) => (
          <div key={line.kind} className="flex items-baseline justify-between gap-2 sm:gap-6 py-2.5">
            <dt className={line.value === 0n ? 'text-content-tertiary' : 'text-content-secondary'}>
              {i18n.t(`analytics.trade.${line.kind}`)}
            </dt>
            <dd className="text-right">
              <ExactUsdgAmount value={line.value} signed assetKind={assetKind} />
            </dd>
          </div>
        ))}
        <div className="flex items-baseline justify-between gap-2 sm:gap-6 border-t border-brand-border/35 pt-3 pb-1 font-semibold">
          <dt className="text-content-primary">{i18n.t('analytics.actualAccountChange')}</dt>
          <dd className="text-right text-base">
            <ExactUsdgAmount value={breakdown.actual} signed tone="total" assetKind={assetKind} />
          </dd>
        </div>
        {breakdown.claimChange !== 0n ? (
          <>
            <div className="flex items-baseline justify-between gap-2 sm:gap-6 py-1.5 text-xs text-content-secondary">
              <dt>{i18n.t('analytics.balanceChange', { unitName })}</dt>
              <dd>
                <ExactUsdgAmount value={breakdown.settlementChange} signed assetKind={assetKind} />
              </dd>
            </div>
            <div className="flex items-baseline justify-between gap-2 sm:gap-6 py-1.5 text-xs text-content-secondary">
              <dt>{i18n.t('analytics.traderClaimChange')}</dt>
              <dd>
                <ExactUsdgAmount value={breakdown.claimChange} signed assetKind={assetKind} />
              </dd>
            </div>
          </>
        ) : null}
      </dl>
      {breakdown.effectiveFee !== null ? (
        <p className="mt-3 text-xs text-content-secondary">
          {i18n.t('analytics.feeAfterWaiverAlreadyIncludedAbove', {
            effectiveFee: i18n.fmt.formatTradeAssets(
              breakdown.effectiveFee,
              false,
              true,
              assetKind === 'mock' ? MOCK_USDC : i18n.assetSymbol,
            ),
          })}
        </p>
      ) : null}
      {breakdown.netRebate !== null ? (
        <p className="mt-3 text-xs text-content-secondary">
          {i18n.t('analytics.netRebatePaidThisSubtotalIs', {
            netRebate: i18n.fmt.formatTradeAssets(
              breakdown.netRebate,
              false,
              true,
              assetKind === 'mock' ? MOCK_USDC : i18n.assetSymbol,
            ),
          })}
        </p>
      ) : null}
      {breakdown.evidencePending ? (
        <p className="mt-3 text-xs text-content-secondary">
          {i18n.t('analytics.settlementExplanationsPendingReceiptAmountsAnd')}
        </p>
      ) : null}
      {breakdown.unexplained !== 0n ? (
        <p className="mt-3 text-xs text-content-secondary">
          {i18n.t('analytics.otherSettlementAdjustmentIsTheRemaining')}
        </p>
      ) : null}
      {breakdown.notice === 'waiver' ? (
        <p className="mt-3 text-xs text-content-secondary">
          {i18n.t('analytics.theContractWaivedChargesThatSettlement')}
        </p>
      ) : null}
      {breakdown.notice === 'netRebate' ? (
        <p className="mt-3 text-xs text-content-secondary">{i18n.t('analytics.theProtocolFeeReducesTheGross')}</p>
      ) : null}
      <p className="mt-3 text-xs leading-5 text-content-tertiary">
        {i18n.t('analytics.actualAccountChangeIncludesBalanceAnd', {
          unitName,
          state: item.type.toLowerCase() === 'open' ? i18n.t('analytics.thisChangeCoversTheOpeningOr') : '',
        })}
      </p>
    </div>
  )
}
