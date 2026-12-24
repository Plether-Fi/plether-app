import { formatUnsignedPct } from './math.ts'
import type { MacroIndicativeLeverageScale } from './types.ts'

export interface LeverageScaleStripProps {
  scale: MacroIndicativeLeverageScale
  compact?: boolean
}

export function LeverageScaleStrip({ scale, compact = false }: LeverageScaleStripProps) {
  const directionLabel =
    scale.favorableDirection === 'long_usd'
      ? 'Long USD direction'
      : scale.favorableDirection === 'short_usd'
        ? 'Short USD direction'
        : scale.favorableDirection === 'flat'
          ? 'Flat print'
          : 'Awaiting finalized move'

  return (
    <section
      aria-label={`Indicative gross leverage sensitivity for +${scale.horizon}`}
      className="border border-brand-border/25 bg-app-bg/50"
    >
      <div className="flex flex-wrap items-center justify-between gap-2 border-b border-brand-border/20 px-4 py-2.5">
        <div className="flex flex-wrap items-center gap-2">
          <span className="font-mono text-[11px] font-semibold uppercase tracking-[0.12em] text-brand-peach">
            Indicative Gross Sensitivity · +{scale.horizon}
          </span>
          <span className="font-mono text-[11px] text-content-tertiary">
            ({directionLabel}
            {scale.referenceDisplayClose != null && scale.notionalScaleFactor != null
              ? ` · D₀ ${scale.referenceDisplayClose.toFixed(4)}, ×${scale.notionalScaleFactor.toFixed(2)} raw notional`
              : ''}
            )
          </span>
        </div>
        <span className="font-mono text-xs text-content-secondary">
          {scale.adverseExcursionLabel}:{' '}
          <strong className="tabular-nums text-content-primary">
            {scale.adverseExcursionPct != null
              ? formatUnsignedPct(scale.adverseExcursionPct)
              : 'Unavailable'}
          </strong>
        </span>
      </div>

      <div className={`grid grid-cols-1 divide-y divide-brand-border/15 sm:grid-cols-3 sm:divide-x sm:divide-y-0 ${compact ? 'text-xs' : 'text-sm'}`}>
        {scale.tiers.map((tier) => (
          <div key={tier.leverage} className="px-4 py-3">
            <div className="flex items-baseline justify-between gap-2">
              <span className="font-mono text-xs font-bold text-brand-peach">
                {String(tier.leverage)}× gross sensitivity
              </span>
              <span className="font-mono text-[11px] text-content-tertiary">
                raw notional
              </span>
            </div>
            <div className="mt-1.5 flex items-baseline justify-between gap-2">
              <span className="text-xs text-content-tertiary">Gross move on margin</span>
              <span className="font-mono text-base font-bold tabular-nums text-content-primary">
                {tier.indicativeGrossMovePct != null
                  ? `${tier.indicativeGrossMovePct.toFixed(1)}%`
                  : '—'}
              </span>
            </div>
            {scale.adverseExcursionPct != null ? (
              <p className="mt-1 font-mono text-[11px] text-content-tertiary">
                vs. {formatUnsignedPct(scale.adverseExcursionPct)} first-5m adverse move
              </p>
            ) : null}
          </div>
        ))}
      </div>

      <p className="border-t border-brand-border/15 px-4 py-2 text-[11px] leading-4 text-content-tertiary">
        {scale.disclosure}
      </p>
    </section>
  )
}
