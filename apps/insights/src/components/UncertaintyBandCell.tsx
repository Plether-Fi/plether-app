import { useMessages } from '../i18n/oracle'

interface UncertaintyBandCellProps {
  confidenceBps: number | null | undefined
  /** Weighted contribution of this feed to aggregate basket uncertainty, in bps. */
  basketImpactBps?: number | null
  /** Aggregate basket confidence ratio cap (basketMaxConfidenceRatioBps), used as reference scale. */
  basketCapBps: number
  /** Whether the aggregate basket exceeded the on-chain basket cap. */
  basketExceeded?: boolean
}

export function UncertaintyBandCell({
  confidenceBps,
  basketImpactBps,
  basketCapBps,
  basketExceeded = false,
}: UncertaintyBandCellProps) {
  const i18n = useMessages()
  if (confidenceBps == null || !Number.isFinite(confidenceBps)) {
    return (
      <div className="font-mono text-xs tabular-nums">
        <div className="text-content-tertiary">—</div>
      </div>
    )
  }

  const clampedBps = Math.max(0, confidenceBps)
  const refRatio = basketCapBps > 0 ? clampedBps / basketCapBps : 0
  const hasImpact = basketImpactBps != null && Number.isFinite(basketImpactBps)
  const impactCapExceeded =
    basketExceeded || (hasImpact && basketCapBps > 0 && basketImpactBps > basketCapBps)
  const isFeedWide = !impactCapExceeded && refRatio >= 0.7
  const bandWidthPct = Math.min(100, Math.max(refRatio * 100, 6))
  const formattedBps = i18n.t('oracle.clampedbpsBps', { clampedBps: i18n.fmt.decimal(clampedBps, 1) })
  const formattedImpact = hasImpact ? i18n.fmt.formatBasketImpactBps(basketImpactBps) : null

  const valueColorClass = impactCapExceeded
    ? 'font-semibold text-negative'
    : isFeedWide
      ? 'font-semibold text-warning'
      : 'font-semibold text-content-primary'

  const bandColorClass = impactCapExceeded ? 'bg-negative' : isFeedWide ? 'bg-warning' : 'bg-neutral-info'

  const trackBorderClass = impactCapExceeded ? 'border-negative/60' : 'border-brand-border/35'

  const sublineColorClass = impactCapExceeded ? 'text-negative' : 'text-content-tertiary'

  const meterLabel = formattedImpact
    ? i18n.t('oracle.feedUncertaintyWeightedImpactTowardBps', {
        formattedBps,
        formattedImpact,
        basketCapBps: i18n.fmt.number(basketCapBps),
      })
    : i18n.t('oracle.feedUncertaintyScaledAgainstBpsBasket', { formattedBps, basketCapBps: i18n.fmt.number(basketCapBps) })

  return (
    <div className="font-mono text-xs tabular-nums">
      <div className="flex items-center gap-2">
        <span className={`min-w-rate whitespace-nowrap ${valueColorClass}`}>{formattedBps}</span>
        {basketCapBps > 0 ? (
          <div
            role="meter"
            aria-label={meterLabel}
            aria-valuemin={0}
            aria-valuemax={basketCapBps}
            aria-valuenow={Number(clampedBps.toFixed(2))}
            title={meterLabel}
            className={`relative flex h-2.5 w-16 shrink-0 items-center border-x bg-brand-border/15 ${trackBorderClass}`}
          >
            <div
              data-testid="uncertainty-band-fill"
              className={`h-1.5 ${bandColorClass}`}
              style={{
                position: 'absolute',
                left: '50%',
                transform: 'translateX(-50%)',
                width: `${String(bandWidthPct)}%`,
              }}
            />
            <span
              aria-hidden="true"
              className="pointer-events-none absolute top-0 bottom-0 left-1/2 w-px -translate-x-1/2 bg-content-primary/65"
            />
          </div>
        ) : null}
      </div>
      {formattedImpact ? (
        <div className={`mt-0.5 whitespace-nowrap text-xs ${sublineColorClass}`}>
          {i18n.t('oracle.basketFormattedimpact', { formattedImpact })}
        </div>
      ) : null}
    </div>
  )
}
