import { useState } from 'react'
import type { OracleHealthBucket, OracleSliceStatus } from '../api'
import { Panel } from './ui'
import { IntervalTimeline } from './IntervalTimeline'
import { SlidingGroup } from './SlidingGroup'

type OracleWindowId = '1h' | '24h'

function formatUtcHm(iso: string): string {
  const d = new Date(iso)
  if (Number.isNaN(d.getTime())) return iso
  const hh = String(d.getUTCHours()).padStart(2, '0')
  const mm = String(d.getUTCMinutes()).padStart(2, '0')
  return `${hh}:${mm}`
}

function sliceColorClass(status: OracleSliceStatus): string {
  switch (status) {
    case 'healthy':
      return 'bg-positive'
    case 'rejected':
      return 'bg-negative'
    case 'stale':
    case 'degraded':
      return 'bg-warning'
    default:
      return 'bg-neutral-info/70'
  }
}

function sliceLabel(status: OracleSliceStatus): string {
  switch (status) {
    case 'healthy':
      return 'Healthy'
    case 'rejected':
      return 'Rejected'
    case 'stale':
      return 'Stale (FX closed)'
    case 'degraded':
      return 'Near limit'
    default:
      return 'No updates'
  }
}

function describeSlice(bucket: OracleHealthBucket) {
  const range = `${formatUtcHm(bucket.bucketStart)}–${formatUtcHm(bucket.bucketEnd)} UTC`
  return `${range} · ${sliceLabel(bucket.status)} · ${String(bucket.admittedCount)} admitted · ${String(bucket.rejectedCount)} rejected · ${String(bucket.staleCount)} stale`
}

function sliceBadgeToneClass(status: OracleSliceStatus): string {
  switch (status) {
    case 'healthy':
      return 'text-positive'
    case 'rejected':
      return 'text-negative'
    case 'stale':
    case 'degraded':
      return 'text-warning'
    default:
      return 'text-content-tertiary'
  }
}

export function OracleHealthBlocks({
  window1h,
  window24h,
  divergenceLimitSeconds,
}: {
  window1h: OracleHealthBucket[]
  window24h: OracleHealthBucket[]
  divergenceLimitSeconds: number
}) {
  const [activeWindow, setActiveWindow] = useState<OracleWindowId>('24h')
  const [selectedIdx, setSelectedIdx] = useState<number | null>(null)

  const timeline = activeWindow === '1h' ? window1h : window24h
  const sliceMinutes = activeWindow === '1h' ? 2 : 30
  const fallbackIndex = (() => {
    for (let i = timeline.length - 1; i >= 0; i -= 1) {
      const b = timeline[i]
      if (b.rejectedCount > 0 || b.admittedCount > 0 || b.staleCount > 0) return i
    }
    return timeline.length > 0 ? timeline.length - 1 : -1
  })()
  const activeIdx =
    selectedIdx !== null && selectedIdx >= 0 && selectedIdx < timeline.length
      ? selectedIdx
      : fallbackIndex
  const activeSlice = activeIdx >= 0 ? timeline[activeIdx] : null

  const counts = timeline.reduce(
    (acc, item) => {
      if (item.status === 'healthy') acc.healthy += 1
      else if (item.status === 'rejected') acc.rejected += 1
      else if (item.status === 'stale' || item.status === 'degraded') acc.warn += 1
      else acc.idle += 1
      return acc
    },
    { healthy: 0, warn: 0, rejected: 0, idle: 0 },
  )

  const firstStart = timeline[0]?.bucketStart
  const midStart = timeline[Math.floor(timeline.length / 2)]?.bucketStart
  const lastEnd = timeline[timeline.length - 1]?.bucketEnd

  return (
    <Panel className="p-5 sm:p-6">
      <div className="flex flex-wrap items-start justify-between gap-3">
        <div>
          <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
            Oracle Update Health Timeline
          </p>
          <p className="mt-1 text-xs text-content-secondary">
            Chronological {String(sliceMinutes)}-minute UTC slices across admitted Pyth FX updates,
            near-limit spread warnings, stale market-closed polls, and rejected payloads.
          </p>
        </div>
        <SlidingGroup className="flex items-center gap-1" role="group" aria-label="Oracle timeline window">
          {(['1h', '24h'] as const).map((win) => (
            <button
              key={win}
              type="button"
              aria-pressed={activeWindow === win}
              onClick={() => {
                setActiveWindow(win)
                setSelectedIdx(null)
              }}
              className={`min-h-touch min-w-touch cursor-pointer border px-2.5 py-1 font-mono text-xs font-semibold transition-colors lg:min-h-control lg:min-w-control ${
                activeWindow === win
                  ? 'border-transparent text-brand-peach'
                  : 'border-brand-border/30 text-content-secondary hover:border-brand-peach/50 hover:text-content-primary'
              }`}
            >
              {win}
            </button>
          ))}
        </SlidingGroup>
      </div>

      {timeline.length > 0 ? (
        <>
          <div className="mt-4">
            <IntervalTimeline
              label={`Oracle health ${activeWindow} slices`}
              intervals={timeline}
              index={activeIdx}
              onSelect={setSelectedIdx}
              onClear={() => { setSelectedIdx(null) }}
              inspectOnHover
              describe={describeSlice}
              color={(bucket) => sliceColorClass(bucket.status)}
            />
          </div>

          <div className="mt-1.5 flex items-center justify-between font-mono text-2xs text-content-tertiary">
            <span>{firstStart ? `${formatUtcHm(firstStart)} UTC` : ''}</span>
            <span>{midStart ? `${formatUtcHm(midStart)} UTC` : ''}</span>
            <span>{lastEnd ? `${formatUtcHm(lastEnd)} UTC (Now)` : ''}</span>
          </div>

          <div className="mt-3 flex flex-wrap items-center gap-x-4 gap-y-1.5 text-xs text-content-secondary">
            <span className="inline-flex items-center gap-1.5">
              <span aria-hidden="true" className="h-2.5 w-2.5 bg-positive" />
              Healthy ({counts.healthy})
            </span>
            <span className="inline-flex items-center gap-1.5">
              <span aria-hidden="true" className="h-2.5 w-2.5 bg-warning" />
              Near limit / Stale ({counts.warn})
            </span>
            <span className="inline-flex items-center gap-1.5">
              <span aria-hidden="true" className="h-2.5 w-2.5 bg-negative" />
              Rejected ({counts.rejected})
            </span>
            <span className="inline-flex items-center gap-1.5">
              <span aria-hidden="true" className="h-2.5 w-2.5 bg-neutral-info/70" />
              Idle ({counts.idle})
            </span>
          </div>

          {activeSlice ? (
            <div className="mt-4 flex flex-wrap items-center justify-between gap-3 border-t border-brand-border/20 pt-3 font-mono text-xs">
              <div className="flex flex-wrap items-center gap-2">
                <span className="font-semibold text-content-primary">
                  {formatUtcHm(activeSlice.bucketStart)}–{formatUtcHm(activeSlice.bucketEnd)} UTC
                </span>
                <span className={`font-semibold ${sliceBadgeToneClass(activeSlice.status)}`}>
                  · {sliceLabel(activeSlice.status)}
                </span>
              </div>
              <div className="flex flex-wrap items-center gap-x-4 gap-y-1 text-content-secondary tabular-nums">
                <span>
                  Admitted:{' '}
                  <strong className="text-content-primary">
                    {activeSlice.admittedCount.toLocaleString('en-US')}
                  </strong>
                  {activeSlice.revealCount > 0 ? ` (${String(activeSlice.revealCount)} reveal)` : ''}
                </span>
                <span>
                  Rejected:{' '}
                  <strong
                    className={
                      activeSlice.rejectedCount > 0 ? 'text-negative' : 'text-content-primary'
                    }
                  >
                    {activeSlice.rejectedCount.toLocaleString('en-US')}
                  </strong>
                </span>
                {activeSlice.staleCount > 0 ? (
                  <span>
                    Stale polls:{' '}
                    <strong className="text-warning">
                      {activeSlice.staleCount.toLocaleString('en-US')}
                    </strong>
                  </span>
                ) : null}
                <span>
                  Max spread:{' '}
                  <strong className="text-content-primary">
                    {activeSlice.maxSpreadSeconds != null
                      ? `${String(activeSlice.maxSpreadSeconds)}s / ${String(divergenceLimitSeconds)}s`
                      : '—'}
                  </strong>
                </span>
                <span>
                  Max lag:{' '}
                  <strong className="text-content-primary">
                    {activeSlice.maxLagSeconds != null ? `${String(activeSlice.maxLagSeconds)}s` : '—'}
                  </strong>
                </span>
              </div>
            </div>
          ) : null}
        </>
      ) : (
        <p className="mt-4 text-xs text-content-tertiary">
          No chronological oracle slices available for this window yet.
        </p>
      )}
    </Panel>
  )
}
