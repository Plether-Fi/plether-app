import { useMessages } from '../i18n/analytics'
import { StatusPill, type StatusTone } from './StatusPill'

// The page observation can differ from the protocol head in the footer.
// Keep it visible on healthy pages, reserving the full alert for exceptions.
export function DataFreshnessBanner({
  networkName,
  isTestnet,
  releaseVersion,
  blockNumber,
  observedAt,
  tone,
  statusLabel,
  note,
  detailed = false,
  loading = false,
}: {
  networkName: string
  isTestnet?: boolean
  releaseVersion?: string | null
  blockNumber?: string | number | null
  observedAt?: string | null
  tone: StatusTone
  statusLabel: string
  note?: string | null
  detailed?: boolean
  loading?: boolean
}) {
  const i18n = useMessages()
  if (loading) {
    // Reserve the observation area without displaying unconfirmed data.
    if (detailed) {
      return (
        <div role="status" className="space-y-3 border border-brand-border/30 px-4 py-2.5">
          <span className="sr-only">{statusLabel}</span>
          <div className="skeleton h-6 w-2/3" />
          <div className="skeleton h-4 w-1/3" />
        </div>
      )
    }
    return (
      <div role="status" className="skeleton h-4 w-40">
        <span className="sr-only">{statusLabel}</span>
      </div>
    )
  }

  const formattedBlock =
    blockNumber != null && /^\d+$/.test(String(blockNumber)) ? i18n.fmt.number(BigInt(blockNumber)) : null

  if (!detailed && (tone === 'live' || tone === 'ready')) {
    return (
      <div className="flex flex-wrap items-baseline gap-x-4 gap-y-1 font-mono text-xs tabular-nums text-content-tertiary">
        <span>
          {networkName}
          {isTestnet ? i18n.t('analytics.testnet') : ''}
        </span>
        {releaseVersion ? (
          <span className="text-neutral-info">{i18n.t('analytics.coreReleaseversion', { releaseVersion })}</span>
        ) : null}
        {formattedBlock ? <span>{i18n.t('analytics.blockFormattedblock', { formattedBlock })}</span> : null}
        {observedAt ? (
          <span>{i18n.t('analytics.observed', { observedAt: i18n.fmt.formatUtc(observedAt) })}</span>
        ) : null}
      </div>
    )
  }

  const surfaceClass =
    tone === 'blocked'
      ? 'border-negative/45 bg-negative/5'
      : tone === 'degraded' || tone === 'stale'
        ? 'border-warning/40 bg-warning/5'
        : 'border-brand-border/30 bg-app-bg'

  return (
    <div
      className={`flex gap-3 border px-4 py-2.5 text-xs text-content-secondary ${surfaceClass} ${detailed ? 'flex-col items-start' : 'flex-wrap items-center justify-between'}`}
    >
      <div className="flex min-w-0 flex-wrap items-center gap-x-3 gap-y-1.5">
        <StatusPill tone={tone} label={statusLabel} />
        <span className="font-mono font-medium text-content-primary">
          {networkName}
          {isTestnet ? i18n.t('analytics.testnet') : ''}
        </span>
        {releaseVersion ? (
          <>
            <span className="hidden text-content-tertiary sm:inline" aria-hidden="true">
              ·
            </span>
            <span className="font-mono text-neutral-info">
              {i18n.t('analytics.coreReleaseversion', { releaseVersion })}
            </span>
          </>
        ) : null}
        {note ? (
          <>
            <span className="hidden text-content-tertiary sm:inline" aria-hidden="true">
              ·
            </span>
            <span className="text-content-secondary">{note}</span>
          </>
        ) : null}
      </div>
      {formattedBlock || observedAt ? (
        <div className="flex flex-wrap items-center gap-x-4 gap-y-1 font-mono text-content-tertiary">
          {formattedBlock ? <span>{i18n.t('analytics.blockFormattedblock', { formattedBlock })}</span> : null}
          {observedAt ? (
            <span>{i18n.t('analytics.observed', { observedAt: i18n.fmt.formatUtc(observedAt) })}</span>
          ) : null}
        </div>
      ) : null}
    </div>
  )
}
