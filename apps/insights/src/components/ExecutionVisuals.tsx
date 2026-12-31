import { type Messages, useMessages } from '../i18n/execution'
import { useState } from 'react'
import { type LatencyDistribution, type OrderReliabilityBucket, type OrderReliabilityCohort } from '../api'
import { EmptyState, Panel } from './ui'
import { IntervalTimeline } from './IntervalTimeline'
import { SlidingGroup } from './SlidingGroup'

function cohortTitle(i18n: Messages, seconds: number): string {
  if (seconds === 3600) return i18n.t('execution.period1Hour')
  if (seconds === 86400) return i18n.t('execution.period24Hours')
  return i18n.t('analytics.unit.seconds', { value: i18n.fmt.number(seconds) })
}

function cohortStartLabel(i18n: Messages, seconds: number): string {
  if (seconds === 3600) return i18n.t('execution.period1hAgo')
  if (seconds === 86400) return i18n.t('execution.period24hAgo')
  return i18n.t('execution.secondsS', { seconds: i18n.fmt.number(seconds) })
}

function bucketWidthLabel(i18n: Messages, windowSeconds: number, count: number): string {
  if (count <= 0) return ''
  const secs = Math.round(windowSeconds / count)
  if (secs >= 3600 && secs % 3600 === 0) return i18n.t('execution.hBlock', { secs: i18n.fmt.number(secs / 3600) })
  if (secs >= 60 && secs % 60 === 0) return i18n.t('execution.mBlock', { secs: i18n.fmt.number(secs / 60) })
  return i18n.t('execution.sBlock', { secs: i18n.fmt.number(secs) })
}

function formatUtcRange(i18n: Messages, startIso: string, endIso: string): string {
  const fmt = (iso: string) => {
    const d = new Date(iso)
    if (Number.isNaN(d.getTime())) return iso
    return i18n.fmt.date(d, { hour: '2-digit', minute: '2-digit' })
  }
  return i18n.t('execution.fmtFmt2Utc', { fmt: fmt(startIso), fmt2: fmt(endIso) })
}

function pctOf(value: number, total: number): number {
  if (total <= 0 || value <= 0) return 0
  return Math.min(100, (value / total) * 100)
}

type OutcomeKind = 'executed' | 'pending' | 'expired' | 'failed' | 'empty'

function classifyBucket(bucket: OrderReliabilityBucket): OutcomeKind {
  if (bucket.totalOrders <= 0) return 'empty'
  if (bucket.otherFailedOrders > 0) return 'failed'
  if (bucket.expiredOrders > 0) return 'expired'
  if (bucket.pendingOrders > 0 && bucket.executedOrders === 0) return 'pending'
  return 'executed'
}

function bucketTooltip(i18n: Messages, bucket: OrderReliabilityBucket): string {
  const range = formatUtcRange(i18n, bucket.bucketStart, bucket.bucketEnd)
  if (bucket.totalOrders <= 0) {
    return i18n.t('execution.noCommittedOrders', { range })
  }
  const parts = [
    i18n.t('execution.orders', { totalOrders: bucket.totalOrders }),
    i18n.t('execution.exec', { executedOrders: i18n.fmt.number(bucket.executedOrders) }),
  ]
  if (bucket.expiredOrders > 0)
    parts.push(i18n.t('execution.expiredordersExp', { expiredOrders: i18n.fmt.number(bucket.expiredOrders) }))
  if (bucket.otherFailedOrders > 0)
    parts.push(
      i18n.t('execution.fail', {
        otherFailedOrders: i18n.fmt.number(bucket.otherFailedOrders),
      }),
    )
  if (bucket.pendingOrders > 0)
    parts.push(i18n.t('execution.pending', { pendingOrders: i18n.fmt.number(bucket.pendingOrders) }))
  return `${range} · ${parts.join(' · ')}`
}

function outcomeBlockClass(kind: OutcomeKind): string {
  switch (kind) {
    case 'executed':
      return 'bg-positive/85 hover:bg-positive'
    case 'pending':
      return 'bg-brand-peach/65 hover:bg-brand-peach'
    case 'expired':
      return 'bg-brand-yellow/90 hover:bg-brand-yellow'
    case 'failed':
      return 'bg-brand-orange hover:bg-brand-orange/90'
    case 'empty':
      return 'bg-neutral-info/70 hover:bg-neutral-info'
  }
}

export function OrderOutcomeProportionCard({ cohort }: { cohort: OrderReliabilityCohort }) {
  const i18n = useMessages()
  const [selectedIndex, setSelectedIndex] = useState<number | null>(null)
  const total = cohort.totalOrders
  const timeline = cohort.timeline && cohort.timeline.length > 0 ? cohort.timeline : null
  const selectedBucket =
    timeline && selectedIndex != null && selectedIndex >= 0 && selectedIndex < timeline.length
      ? timeline[selectedIndex]
      : null

  const execPct = pctOf(cohort.executedOrders, total)
  const expPct = pctOf(cohort.expiredOrders, total)
  const failPct = pctOf(cohort.otherFailedOrders, total)
  const pendPct = pctOf(cohort.pendingOrders, total)

  return (
    <div className="space-y-2.5 border border-brand-border/20 bg-app-bg p-4">
      <div className="flex flex-wrap items-baseline justify-between gap-2">
        <div className="flex items-baseline gap-2">
          <span className="text-xs font-semibold uppercase tracking-kicker text-content-secondary">
            {cohortTitle(i18n, cohort.windowSeconds)}
          </span>
          <span className="font-mono text-base font-semibold tabular-nums text-content-primary">
            {i18n.fmt.formatRateBps(cohort.fillRateBps)}
          </span>
          <span className="text-xs text-content-tertiary">{i18n.t('execution.filled')}</span>
        </div>
        <span className="font-mono text-xs tabular-nums text-content-tertiary">
          {i18n.t('execution.orderCount', { total })}
        </span>
      </div>

      {timeline ? (
        <div className="space-y-1.5">
          <IntervalTimeline
            label={i18n.t('execution.orderTimeline', { cohortTitle: cohortTitle(i18n, cohort.windowSeconds) })}
            intervals={timeline}
            index={selectedIndex ?? timeline.length - 1}
            onSelect={setSelectedIndex}
            onClear={() => {
              setSelectedIndex(null)
            }}
            describe={(bucket) => bucketTooltip(i18n, bucket)}
            color={(bucket) => outcomeBlockClass(classifyBucket(bucket))}
          />
          <div className="flex items-center justify-between font-mono text-2xs text-content-tertiary">
            <span>{cohortStartLabel(i18n, cohort.windowSeconds)}</span>
            <span>{bucketWidthLabel(i18n, cohort.windowSeconds, timeline.length)}</span>
            <span>{i18n.t('execution.now')}</span>
          </div>
          {selectedBucket ? (
            <div className="flex flex-wrap items-center justify-between gap-2 border border-brand-border/25 bg-surface-panel/60 px-2.5 py-1.5 font-mono text-xs">
              <span className="text-content-primary">{bucketTooltip(i18n, selectedBucket)}</span>
              <button
                type="button"
                onClick={() => {
                  setSelectedIndex(null)
                }}
                className="min-h-touch min-w-touch text-xs text-interactive hover:underline lg:min-h-control"
              >
                {i18n.t('analytics.clear')}
              </button>
            </div>
          ) : null}
        </div>
      ) : (
        <div className="space-y-1.5">
          <div
            className="flex h-3 w-full overflow-hidden bg-surface-panel"
            role="img"
            aria-label={i18n.t('execution.orderOutcomesExecutedExpiredFailed', {
              cohortTitle: cohortTitle(i18n, cohort.windowSeconds),
              executedOrders: i18n.fmt.number(cohort.executedOrders),
              expiredOrders: i18n.fmt.number(cohort.expiredOrders),
              otherFailedOrders: i18n.fmt.number(cohort.otherFailedOrders),
            })}
          >
            {total > 0 ? (
              <>
                {execPct > 0 ? (
                  <div
                    className="h-full bg-positive transition-all"
                    style={{ width: `${execPct.toFixed(2)}%` }}
                    title={i18n.t('execution.executed', {
                      executedOrders: i18n.fmt.number(cohort.executedOrders),
                      execPct: i18n.fmt.percent(execPct, 2),
                    })}
                  />
                ) : null}
                {pendPct > 0 ? (
                  <div
                    className="h-full bg-brand-peach/70 transition-all"
                    style={{ width: `${pendPct.toFixed(2)}%` }}
                    title={i18n.t('execution.pendingPendingordersPendpct', {
                      pendingOrders: i18n.fmt.number(cohort.pendingOrders),
                      pendPct: i18n.fmt.percent(pendPct, 2),
                    })}
                  />
                ) : null}
                {expPct > 0 ? (
                  <div
                    className="h-full bg-brand-yellow transition-all"
                    style={{ width: `${Math.max(expPct, 0.75).toFixed(2)}%` }}
                    title={i18n.t('execution.expiredR2ExpiredordersExppct', {
                      expiredOrders: i18n.fmt.number(cohort.expiredOrders),
                      expPct: i18n.fmt.percent(expPct, 2),
                    })}
                  />
                ) : null}
                {failPct > 0 ? (
                  <div
                    className="h-full bg-brand-orange transition-all"
                    style={{ width: `${Math.max(failPct, 0.75).toFixed(2)}%` }}
                    title={i18n.t('execution.failed', {
                      otherFailedOrders: i18n.fmt.number(cohort.otherFailedOrders),
                      failPct: i18n.fmt.percent(failPct, 2),
                    })}
                  />
                ) : null}
              </>
            ) : null}
          </div>
          <p className="font-mono text-2xs text-content-tertiary">
            {i18n.t('execution.chronologicalPerWindowBlocksActivateAfter')}
          </p>
        </div>
      )}

      <div className="flex flex-wrap items-center justify-between gap-x-4 gap-y-1 font-mono text-xs tabular-nums">
        <div className="flex flex-wrap items-center gap-x-3 gap-y-1">
          <span className="inline-flex items-center gap-1.5 text-content-secondary">
            <span className="h-1.5 w-1.5 rounded-full bg-positive" aria-hidden="true" />
            <span className={cohort.executedOrders > 0 ? 'text-positive' : 'text-content-tertiary'}>
              {i18n.fmt.number(cohort.executedOrders)}
            </span>
            <span className="text-content-tertiary">{i18n.t('execution.exec2')}</span>
          </span>
          <span className="inline-flex items-center gap-1.5 text-content-secondary">
            <span className="h-1.5 w-1.5 rounded-full bg-brand-yellow" aria-hidden="true" />
            <span className={cohort.expiredOrders > 0 ? 'text-brand-yellow' : 'text-content-tertiary'}>
              {i18n.fmt.number(cohort.expiredOrders)}
            </span>
            <span className="text-content-tertiary">{i18n.t('execution.exp')}</span>
          </span>
          <span className="inline-flex items-center gap-1.5 text-content-secondary">
            <span className="h-1.5 w-1.5 rounded-full bg-brand-orange" aria-hidden="true" />
            <span className={cohort.otherFailedOrders > 0 ? 'text-brand-orange' : 'text-content-tertiary'}>
              {i18n.fmt.number(cohort.otherFailedOrders)}
            </span>
            <span className="text-content-tertiary">{i18n.t('execution.fail2')}</span>
          </span>
          {cohort.pendingOrders > 0 ? (
            <span className="inline-flex items-center gap-1.5 text-content-secondary">
              <span className="h-1.5 w-1.5 rounded-full bg-brand-peach/70" aria-hidden="true" />
              <span className="text-brand-peach">{i18n.fmt.number(cohort.pendingOrders)}</span>
              <span className="text-content-tertiary">{i18n.t('execution.pend')}</span>
            </span>
          ) : null}
        </div>
        <span className="text-content-tertiary">
          {i18n.t('execution.acctsAffected', {
            affectedAccounts: cohort.affectedAccounts,
            activeAccounts: cohort.activeAccounts,
          })}
        </span>
      </div>
    </div>
  )
}

function posPct(value: number | null, maxVal: number): number | null {
  if (value == null || !Number.isFinite(value) || maxVal <= 0) return null
  return Math.max(0, Math.min(100, (value / maxVal) * 100))
}

function formatLatencyVal(i18n: Messages, value: number | null, unit: string): string {
  if (value == null || !Number.isFinite(value)) return '—'
  return `${i18n.fmt.number(value)}${unit}`
}

export function ExecutionLatencyWhisker({
  seconds,
  blocks,
}: {
  seconds: LatencyDistribution
  blocks: LatencyDistribution
}) {
  const i18n = useMessages()
  const [mode, setMode] = useState<'seconds' | 'blocks'>('seconds')
  const dist = mode === 'seconds' ? seconds : blocks
  const unit = mode === 'seconds' ? i18n.t('execution.secondsUnit') : i18n.t('execution.blk')
  const hasSamples =
    dist.sampleCount > 0 && (dist.max != null || dist.p99 != null || dist.p95 != null || dist.p50 != null)

  const scaleMax = Math.max(dist.max ?? 0, dist.p99 ?? 0, dist.p95 ?? 0, dist.p50 ?? 0, 1)

  const p50Pos = posPct(dist.p50, scaleMax)
  const p95Pos = posPct(dist.p95, scaleMax)
  const p99Pos = posPct(dist.p99, scaleMax)
  const maxPos = posPct(dist.max, scaleMax)

  return (
    <Panel className="flex flex-col justify-between p-5">
      <div>
        <div className="flex flex-wrap items-start justify-between gap-3">
          <div>
            <h3 className="text-base font-semibold">{i18n.t('execution.latencyDistributionWhisker')}</h3>
            <p className="mt-0.5 text-xs text-content-tertiary">
              {i18n.t('execution.commitToExecutionMedianVsTail', { sampleCount: dist.sampleCount })}
            </p>
          </div>
          <SlidingGroup
            role="group"
            aria-label={i18n.t('execution.latencyUnit')}
            indicatorClassName="selected-control"
            className="inline-flex border border-brand-border/30 bg-app-bg p-0.5 text-xs font-semibold"
          >
            <button
              type="button"
              aria-pressed={mode === 'seconds'}
              onClick={() => { setMode('seconds') }}
              className={`min-h-touch px-2.5 py-1 transition-colors lg:min-h-control ${
                mode === 'seconds'
                  ? 'text-brand-peach'
                  : 'text-content-secondary hover:text-content-primary'
              }`}
            >
              {i18n.t('execution.seconds')}
            </button>
            <button
              type="button"
              aria-pressed={mode === 'blocks'}
              onClick={() => { setMode('blocks') }}
              className={`min-h-touch px-2.5 py-1 transition-colors lg:min-h-control ${
                mode === 'blocks'
                  ? 'text-brand-peach'
                  : 'text-content-secondary hover:text-content-primary'
              }`}
            >
              {i18n.t('execution.blocks')}
            </button>
          </SlidingGroup>
        </div>

        {hasSamples ? (
          <div className="mt-5 space-y-4">
            <div className="border border-brand-border/20 bg-app-bg px-4 py-4">
              <div
                className="relative flex h-6 items-center"
                role="img"
                aria-label={i18n.t('execution.executionLatencyWhiskerP50P95P99', {
                  mode,
                  p50: formatLatencyVal(i18n, dist.p50, unit),
                  p95: formatLatencyVal(i18n, dist.p95, unit),
                  p99: formatLatencyVal(i18n, dist.p99, unit),
                  max: formatLatencyVal(i18n, dist.max, unit),
                })}
              >
                {/* Full whisker rail from 0 to max */}
                <div className="h-0.5 w-full bg-brand-border/25" />

                {/* 0 -> p50 core median band */}
                {p50Pos != null ? (
                  <div
                    className="absolute left-0 h-2 bg-chart-blue/35"
                    style={{ width: `${String(p50Pos)}%` }}
                  />
                ) : null}

                {/* p50 -> p95 interquartile/tail band */}
                {p50Pos != null && p95Pos != null && p95Pos >= p50Pos ? (
                  <div
                    className="absolute h-2 bg-chart-violet/50"
                    style={{
                      left: `${String(p50Pos)}%`,
                      width: `${String(Math.max(1, p95Pos - p50Pos))}%`,
                    }}
                  />
                ) : null}

                {/* p95 -> p99 tail whisker */}
                {p95Pos != null && p99Pos != null && p99Pos >= p95Pos ? (
                  <div
                    className="absolute h-1 bg-chart-gold/75"
                    style={{
                      left: `${String(p95Pos)}%`,
                      width: `${String(Math.max(0.5, p99Pos - p95Pos))}%`,
                    }}
                  />
                ) : null}

                {/* p99 -> max extreme tail whisker */}
                {p99Pos != null && maxPos != null && maxPos >= p99Pos ? (
                  <div
                    className="absolute h-0.5 bg-chart-amber/85"
                    style={{
                      left: `${String(p99Pos)}%`,
                      width: `${String(Math.max(0.5, maxPos - p99Pos))}%`,
                    }}
                  />
                ) : null}

                {/* Start cap at 0 */}
                <span className="absolute left-0 h-3 w-0.5 bg-brand-border/45" aria-hidden="true" />

                {/* p50 median dot */}
                {p50Pos != null ? (
                  <span
                    className="absolute h-3 w-3 -translate-x-1/2 rounded-full border border-app-bg bg-chart-blue"
                    style={{ left: `${String(p50Pos)}%` }}
                    title={i18n.t('execution.p50Median', { p50: formatLatencyVal(i18n, dist.p50, unit) })}
                  />
                ) : null}

                {/* p95 dot */}
                {p95Pos != null ? (
                  <span
                    className="absolute h-2.5 w-2.5 -translate-x-1/2 rounded-full border border-app-bg bg-chart-violet"
                    style={{ left: `${String(p95Pos)}%` }}
                    title={i18n.t('execution.p95P95', { p95: formatLatencyVal(i18n, dist.p95, unit) })}
                  />
                ) : null}

                {/* p99 tick */}
                {p99Pos != null ? (
                  <span
                    className="absolute h-4 w-0.5 -translate-x-1/2 bg-chart-gold"
                    style={{ left: `${String(p99Pos)}%` }}
                    title={i18n.t('execution.p99P99', { p99: formatLatencyVal(i18n, dist.p99, unit) })}
                  />
                ) : null}

                {/* max end-cap */}
                {maxPos != null ? (
                  <span
                    className="absolute h-4 w-0.5 -translate-x-1/2 bg-chart-amber"
                    style={{ left: `${String(maxPos)}%` }}
                    title={i18n.t('execution.maxMax', { max: formatLatencyVal(i18n, dist.max, unit) })}
                  />
                ) : null}
              </div>

              <div className="mt-2 flex items-center justify-between font-mono text-2xs tabular-nums text-content-tertiary">
                <span>0{unit}</span>
                <span>
                  {i18n.t('execution.maxMax2', { max: formatLatencyVal(i18n, dist.max ?? scaleMax, unit) })}
                </span>
              </div>
            </div>

            <div className="grid grid-cols-2 gap-2.5 sm:grid-cols-4">
              <div className="border border-brand-border/20 bg-app-bg px-3 py-2.5">
                <div className="flex items-center gap-1.5 text-xs text-content-tertiary">
                  <span className="h-2 w-2 rounded-full bg-chart-blue" aria-hidden="true" />
                  <span>{i18n.t('execution.p50Median2')}</span>
                </div>
                <p className="mt-1 font-mono text-sm font-semibold tabular-nums text-chart-blue">
                  {formatLatencyVal(i18n, dist.p50, unit)}
                </p>
              </div>
              <div className="border border-brand-border/20 bg-app-bg px-3 py-2.5">
                <div className="flex items-center gap-1.5 text-xs text-content-tertiary">
                  <span className="h-2 w-2 rounded-full bg-chart-violet" aria-hidden="true" />
                  <span>{i18n.t('execution.p95')}</span>
                </div>
                <p className="mt-1 font-mono text-sm font-semibold tabular-nums text-chart-violet">
                  {formatLatencyVal(i18n, dist.p95, unit)}
                </p>
              </div>
              <div className="border border-brand-border/20 bg-app-bg px-3 py-2.5">
                <div className="flex items-center gap-1.5 text-xs text-content-tertiary">
                  <span className="h-2 w-0.5 bg-chart-gold" aria-hidden="true" />
                  <span>{i18n.t('execution.p99')}</span>
                </div>
                <p className="mt-1 font-mono text-sm font-semibold tabular-nums text-chart-gold">
                  {formatLatencyVal(i18n, dist.p99, unit)}
                </p>
              </div>
              <div className="border border-brand-border/20 bg-app-bg px-3 py-2.5">
                <div className="flex items-center gap-1.5 text-xs text-content-tertiary">
                  <span className="h-2 w-0.5 bg-chart-amber" aria-hidden="true" />
                  <span>{i18n.t('analytics.max')}</span>
                </div>
                <p className="mt-1 font-mono text-sm font-semibold tabular-nums text-chart-amber">
                  {formatLatencyVal(i18n, dist.max, unit)}
                </p>
              </div>
            </div>
          </div>
        ) : (
          <EmptyState
            title={i18n.t('execution.latencyDistributionUnavailable')}
            message={i18n.t('execution.commitToExecutionLatencyPercentilesWill')}
          />
        )}
      </div>
    </Panel>
  )
}
