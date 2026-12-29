export type StatusTone = 'ready' | 'degraded' | 'blocked' | 'info' | 'unknown' | 'live' | 'stale'

const TONE_STYLES: Record<StatusTone, { container: string; dot: string }> = {
  ready: {
    container: 'border-positive/35 bg-positive/10 text-positive',
    dot: 'bg-positive',
  },
  live: {
    container: 'border-positive/35 bg-positive/10 text-positive',
    dot: 'bg-positive',
  },
  degraded: {
    container: 'border-warning/40 bg-warning/10 text-warning',
    dot: 'bg-warning',
  },
  stale: {
    container: 'border-warning/40 bg-warning/10 text-warning',
    dot: 'bg-warning',
  },
  blocked: {
    container: 'border-negative/45 bg-negative/10 text-negative',
    dot: 'bg-negative',
  },
  info: {
    container: 'border-neutral-info/30 bg-neutral-info/10 text-neutral-info',
    dot: 'bg-neutral-info',
  },
  unknown: {
    container: 'border-brand-border/35 bg-surface-raised/60 text-content-secondary',
    dot: 'bg-content-tertiary',
  },
}

export function StatusPill({
  tone,
  label,
  title,
  className = '',
}: {
  tone: StatusTone
  label: string
  title?: string
  className?: string
}) {
  const styles = TONE_STYLES[tone]
  return (
    <span
      title={title}
      className={`inline-flex max-w-full items-center gap-1.5 wrap-break-word in-[table]:whitespace-nowrap border px-2.5 py-1 text-xs font-semibold ${styles.container} ${className}`}
    >
      <span className={`h-1.5 w-1.5 shrink-0 rounded-full ${styles.dot}`} aria-hidden="true" />
      {label}
    </span>
  )
}
