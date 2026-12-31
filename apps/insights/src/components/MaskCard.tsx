import type { DecodedMask, LpSettlementObservation } from '../api/liquidity'
import { useMessages } from '../i18n/liquidity'
import { maskLabels } from '../i18n/liquidity/masks'
import { StatusPill } from './StatusPill'

export function MaskCard({
  kind,
  title,
  description,
  mask,
  severity,
}: {
  kind: keyof LpSettlementObservation['masks']
  title: string
  description: string
  mask: DecodedMask
  severity: 'warning' | 'blocked'
}) {
  const i18n = useMessages()
  const active = mask.activeBits.length > 0
  return (
    <div className="min-w-0 border border-brand-border/20 bg-app-bg/55 p-4 wrap-anywhere">
      <div className="flex flex-wrap items-start justify-between gap-2">
        <h3 className="text-sm font-semibold text-content-primary">{title}</h3>
        <StatusPill
          className="shrink-0"
          tone={active ? (severity === 'warning' ? 'degraded' : 'blocked') : 'ready'}
          label={active ? i18n.t('liquidity.active', { count: String(mask.activeBits.length) }) : i18n.t('liquidity.clean')}
        />
      </div>
      <p className="mt-1.5 text-xs leading-5 text-content-secondary">{description}</p>
      <div className="mt-3 space-y-2 border-t border-brand-border/15 pt-2.5 font-mono text-xs">
        <div className="flex flex-wrap items-center justify-between gap-2">
          <span className="text-content-tertiary">{i18n.t('liquidity.rawRaw', { raw: mask.raw })}</span>
          {active ? (
            <span className="text-brand-peach">
              {i18n.t('liquidity.bits', {
                activeBits: mask.activeBits.map((bit) => `#${String(bit)}`).join(', '),
              })}
            </span>
          ) : (
            <span className="text-positive">{i18n.t('liquidity.period0ActiveBits')}</span>
          )}
        </div>
        {active ? (
          <div className="flex flex-wrap gap-1.5">
            {maskLabels(i18n, kind, mask).map((label, index) => (
              <span
                key={mask.activeBits[index]}
                className={`border px-1.5 py-0.5 text-2xs font-semibold ${
                  severity === 'warning'
                    ? 'border-brand-yellow/40 bg-brand-yellow/10 text-brand-yellow'
                    : 'border-brand-orange/40 bg-brand-orange/10 text-brand-orange'
                }`}
              >
                {label}
              </span>
            ))}
          </div>
        ) : null}
      </div>
    </div>
  )
}
