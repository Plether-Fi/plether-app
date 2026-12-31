import { type Messages, useMessages } from '../i18n/oracle'
import { useState } from 'react'
import type { OracleHealthBucket, OracleSliceStatus } from '../api'
import { Panel } from './ui'
import { IntervalTimeline } from './IntervalTimeline'
import { SlidingGroup } from './SlidingGroup'

type OracleWindowId = '1h' | '24h'

function formatUtcHm(i18n: Messages, iso: string): string {
  const d = new Date(iso)
  if (Number.isNaN(d.getTime())) return iso
  return i18n.fmt.date(d, { hour: '2-digit', minute: '2-digit' })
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

function sliceLabel(i18n: Messages, status: OracleSliceStatus): string {
  switch (status) {
    case 'healthy':
      return i18n.t('analytics.healthy')
    case 'rejected':
      return i18n.t('oracle.rejected')
    case 'stale':
      return i18n.t('oracle.staleFxClosed')
    case 'degraded':
      return i18n.t('oracle.nearLimit')
    default:
      return i18n.t('oracle.noUpdates')
  }
}

function describeSlice(i18n: Messages, bucket: OracleHealthBucket) {
  const range = i18n.t('oracle.bucketstartBucketendUtc', {
    bucketStart: formatUtcHm(i18n, bucket.bucketStart),
    bucketEnd: formatUtcHm(i18n, bucket.bucketEnd),
  })
  return i18n.t('oracle.admittedRejectedStale', {
    range,
    sliceLabel: sliceLabel(i18n, bucket.status),
    admittedCount: i18n.fmt.number(bucket.admittedCount),
    rejectedCount: i18n.fmt.number(bucket.rejectedCount),
    staleCount: i18n.fmt.number(bucket.staleCount),
  })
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
  const i18n = useMessages()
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
            {i18n.t('oracle.oracleUpdateHealthTimeline')}
          </p>
          <p className="mt-1 text-xs text-content-secondary">
            {i18n.t('oracle.chronologicalMinuteUtcSlicesAcrossAdmitted', { sliceMinutes: i18n.fmt.number(sliceMinutes) })}
          </p>
        </div>
        <SlidingGroup
          className="flex items-center gap-1"
          role="group"
          aria-label={i18n.t('oracle.oracleTimelineWindow')}
        >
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
              {i18n.window(win)}
            </button>
          ))}
        </SlidingGroup>
      </div>

      {timeline.length > 0 ? (
        <>
          <div className="mt-4">
            <IntervalTimeline
              label={i18n.t('oracle.oracleHealthSlices', { activeWindow: i18n.window(activeWindow) })}
              intervals={timeline}
              index={activeIdx}
              onSelect={setSelectedIdx}
              onClear={() => {
                setSelectedIdx(null)
              }}
              inspectOnHover
              describe={(bucket) => describeSlice(i18n, bucket)}
              color={(bucket) => sliceColorClass(bucket.status)}
            />
          </div>

          <div className="mt-1.5 flex items-center justify-between font-mono text-2xs text-content-tertiary">
            <span>{firstStart ? `${formatUtcHm(i18n, firstStart)} UTC` : ''}</span>
            <span>{midStart ? `${formatUtcHm(i18n, midStart)} UTC` : ''}</span>
            <span>{lastEnd ? i18n.t('oracle.utcNow', { lastEnd: formatUtcHm(i18n, lastEnd) }) : ''}</span>
          </div>

          <div className="mt-3 flex flex-wrap items-center gap-x-4 gap-y-1.5 text-xs text-content-secondary">
            <span className="inline-flex items-center gap-1.5">
              <span aria-hidden="true" className="h-2.5 w-2.5 bg-positive" />
              {i18n.t('oracle.healthy', { healthy: counts.healthy })}
            </span>
            <span className="inline-flex items-center gap-1.5">
              <span aria-hidden="true" className="h-2.5 w-2.5 bg-warning" />
              {i18n.t('oracle.nearLimitStale', { warn: counts.warn })}
            </span>
            <span className="inline-flex items-center gap-1.5">
              <span aria-hidden="true" className="h-2.5 w-2.5 bg-negative" />
              {i18n.t('oracle.rejectedRejected', { rejected: counts.rejected })}
            </span>
            <span className="inline-flex items-center gap-1.5">
              <span aria-hidden="true" className="h-2.5 w-2.5 bg-neutral-info/70" />
              {i18n.t('oracle.idle', { idle: counts.idle })}
            </span>
          </div>

          {activeSlice ? (
            <div className="mt-4 flex flex-wrap items-center justify-between gap-3 border-t border-brand-border/20 pt-3 font-mono text-xs">
              <div className="flex flex-wrap items-center gap-2">
                <span className="font-semibold text-content-primary">
                  {formatUtcHm(i18n, activeSlice.bucketStart)}–{formatUtcHm(i18n, activeSlice.bucketEnd)} UTC
                </span>
                <span className={`font-semibold ${sliceBadgeToneClass(activeSlice.status)}`}>
                  · {sliceLabel(i18n, activeSlice.status)}
                </span>
              </div>
              <div className="flex flex-wrap items-center gap-x-4 gap-y-1 text-content-secondary tabular-nums">
                <span>
                  {i18n.rich('oracle.admittedStrongState', {
                    strong: (
                      <strong className="text-content-primary">{i18n.fmt.number(activeSlice.admittedCount)}</strong>
                    ),
                    state:
                      activeSlice.revealCount > 0
                        ? i18n.t('oracle.reveal', { revealCount: i18n.fmt.number(activeSlice.revealCount) })
                        : '',
                  })}
                </span>
                <span>
                  {i18n.t('oracle.rejected2')}
                  <strong className={activeSlice.rejectedCount > 0 ? 'text-negative' : 'text-content-primary'}>
                    {i18n.fmt.number(activeSlice.rejectedCount)}
                  </strong>
                </span>
                {activeSlice.staleCount > 0 ? (
                  <span>
                    {i18n.t('oracle.stalePolls')}
                    <strong className="text-warning">{i18n.fmt.number(activeSlice.staleCount)}</strong>
                  </span>
                ) : null}
                <span>
                  {i18n.t('oracle.maxSpread')}
                  <strong className="text-content-primary">
                    {activeSlice.maxSpreadSeconds != null
                      ? i18n.t('oracle.maxspreadsecondsSDivergencelimitsecondsS', {
                          maxSpreadSeconds: i18n.fmt.number(activeSlice.maxSpreadSeconds),
                          divergenceLimitSeconds: i18n.fmt.number(divergenceLimitSeconds),
                        })
                      : '—'}
                  </strong>
                </span>
                <span>
                  {i18n.t('oracle.maxLag')}
                  <strong className="text-content-primary">
                    {activeSlice.maxLagSeconds != null
                      ? i18n.t('analytics.unit.seconds', { value: i18n.fmt.number(activeSlice.maxLagSeconds) })
                      : '—'}
                  </strong>
                </span>
              </div>
            </div>
          ) : null}
        </>
      ) : (
        <p className="mt-4 text-xs text-content-tertiary">
          {i18n.t('oracle.noChronologicalOracleSlicesAvailableFor')}
        </p>
      )}
    </Panel>
  )
}
