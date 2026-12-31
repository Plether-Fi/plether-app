import type { ReactNode } from 'react'
import { useContainerWidth } from '../hooks/useContainerWidth'
import { useMessages } from '../i18n/analytics'
import { chartTextColumns } from '../utils/chartText'

interface TimingTick {
  key: string
  label: string
  pos: number
  color?: string
}

// Keep the marker and all thresholds on the time scale. Stagger long labels
// below it instead of shifting a percentile toward a different observation.
export function TimingGauge({
  callout, pin, pinColor, ticks, children,
}: {
  callout: string
  pin: number
  pinColor: string
  ticks: TimingTick[]
  children: ReactNode
}) {
  const { t } = useMessages()
  const [trackRef, width] = useContainerWidth(640)
  // The axis uses the same 10px monospaced text as the chart gutters.
  const center = (pos: number, half: number) => Math.max(half, Math.min(width - half, (width * pos) / 100))
  const rows: { end: number; labels: (TimingTick & { x: number })[] }[] = []
  for (const tick of [{ key: 'zero', label: t('analytics.period0s'), pos: 0 }, ...ticks]) {
    const half = chartTextColumns(tick.label) * 6.5 / 2
    const x = center(tick.pos, half)
    let row = rows.find(row => row.end + 6 <= x - half)
    if (!row) {
      row = { end: 0, labels: [] }
      rows.push(row)
    }
    row.labels.push({ ...tick, x })
    row.end = x + half
  }

  return (
    <div ref={trackRef} dir="ltr" className="relative pt-5">
      <div
        className="pointer-events-none absolute top-0 -translate-x-1/2 whitespace-nowrap font-mono text-2xs font-semibold"
        style={{ left: center(pin, chartTextColumns(callout) * 6.5 / 2 + 8) }}
      >
        <span className="border border-brand-border/40 bg-app-bg px-1.5 py-0.5 text-content-primary">{callout}</span>
      </div>
      <div className="relative h-2.5 w-full overflow-hidden border border-brand-border/25 bg-app-bg">
        {children}
      </div>
      <div
        aria-hidden="true"
        className={`absolute top-pin-offset size-pin -translate-x-1/2 rounded-full border-2 border-app-bg shadow ${pinColor}`}
        style={{ left: `${pin.toFixed(2)}%` }}
      />
      <div data-timing-axis className="mt-1.5 font-mono text-2xs tabular-nums text-content-tertiary">
        {rows.map(({ labels }) => (
          <div className="relative h-4" key={labels[0].key}>
            {labels.map(tick => (
              <span
                key={tick.key}
                className={`absolute -translate-x-1/2 whitespace-nowrap ${tick.color ?? ''}`}
                style={{ left: tick.x }}
              >
                {tick.label}
              </span>
            ))}
          </div>
        ))}
      </div>
    </div>
  )
}
