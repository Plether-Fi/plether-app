import { TimingGauge } from './TimingGauge'
import { type Messages, useMessages } from '../i18n/transaction'
import { useState } from 'react'
import {
  isConcreteOracleUpdateId,
  type FinalizedOrderRecord,
  type ProtocolLatencyBenchmark,
  type TransactionBatchSummary,
} from '../api'
import { arbiscanLinkKey } from '../utils/chain'
import { shortAddress } from '../utils/format'
import { ArbiscanButton, CopyButton } from './ActionButtons'
import { OraclePriceLink } from './OraclePriceLink'
import { StatusPill, type StatusTone } from './StatusPill'
import { Panel } from './ui'
import { SlidingGroup } from './SlidingGroup'

export interface OrderTimingTimelineProps {
  finalizedOrders: FinalizedOrderRecord[]
  activeOrderId?: string | null
  batchSummary?: TransactionBatchSummary | null
  latencyBenchmark?: ProtocolLatencyBenchmark | null
  fallbackFinalizedAt?: string | null
  fallbackFinalizedBlock?: string | null
  txHash?: string | null
  chainId?: number | null
  excludeExternalKeys?: ReadonlySet<string>
}

function parseUnixSeconds(iso: string | null | undefined): number | null {
  if (!iso) return null
  const ms = Date.parse(iso)
  return Number.isFinite(ms) ? Math.floor(ms / 1000) : null
}

function formatSignedDelta(i18n: Messages, seconds: number | null | undefined): string {
  if (seconds == null || !Number.isFinite(seconds)) return '—'
  if (seconds === 0) return i18n.t('analytics.period0s')
  return seconds > 0
    ? i18n.t('analytics.secondsS', { seconds: i18n.fmt.number(seconds) })
    : i18n.t('analytics.unit.seconds', { value: i18n.fmt.number(seconds) })
}

function formatBlock(i18n: Messages, block: string | null | undefined): string | null {
  if (!block || !/^\d+$/.test(block)) return null
  return `#${i18n.fmt.number(BigInt(block))}`
}

const ARBITRUM_BLOCK_MS = 250

function formatArbitrumBlockEstimateMs(i18n: Messages, blocks: number | null | undefined): string | null {
  if (blocks == null || !Number.isFinite(blocks) || blocks < 0) return null
  return i18n.t('transaction.blocksMs', {
    blocks: i18n.fmt.number(Math.round(blocks * ARBITRUM_BLOCK_MS)),
  })
}

function percentileSummary(
  i18n: Messages,
  percentile: number | null | undefined,
  latencySeconds: number | null | undefined,
  benchmark: ProtocolLatencyBenchmark | null | undefined,
): { tone: StatusTone; label: string; context: string | null } {
  if (percentile != null) {
    const fasterThan = Math.max(0, Math.min(99, 100 - percentile))
    if (percentile <= 25) {
      return {
        tone: 'live',
        label: i18n.t('transaction.pTopQuartile', { percentile: i18n.fmt.number(percentile) }),
        context: i18n.t('transaction.fasterThanOfRecentOrders', { fasterThan: i18n.fmt.number(fasterThan) }),
      }
    }
    if (percentile <= 60) {
      return {
        tone: 'live',
        label: i18n.t('transaction.pTypical', { percentile: i18n.fmt.number(percentile) }),
        context:
          benchmark?.p50Seconds != null
            ? i18n.t('transaction.atProtocolMedianP50S', { p50Seconds: i18n.fmt.number(benchmark.p50Seconds) })
            : i18n.t('transaction.fasterThanOfRecentOrders', { fasterThan: i18n.fmt.number(fasterThan) }),
      }
    }
    if (percentile <= 90) {
      return {
        tone: 'ready',
        label: i18n.t('transaction.pAboveMedian', { percentile: i18n.fmt.number(percentile) }),
        context:
          benchmark?.p50Seconds != null && latencySeconds != null
            ? i18n.t('transaction.sVsP50S', {
                max: i18n.fmt.number(Math.max(0, latencySeconds - benchmark.p50Seconds)),
                p50Seconds: i18n.fmt.number(benchmark.p50Seconds),
              })
            : i18n.t('transaction.slowerThanOfRecentOrders', { percentile: i18n.fmt.number(percentile) }),
      }
    }
    if (percentile <= 95) {
      return {
        tone: 'degraded',
        label: i18n.t('transaction.pNearP95', { percentile: i18n.fmt.number(percentile) }),
        context:
          benchmark?.p95Seconds != null
            ? i18n.t('transaction.approachingProtocolP95S', { p95Seconds: i18n.fmt.number(benchmark.p95Seconds) })
            : i18n.t('transaction.upperDecileLatency'),
      }
    }
    return {
      tone: 'blocked',
      label: i18n.t('transaction.pSlowTailP95', { percentile: i18n.fmt.number(percentile) }),
      context:
        benchmark?.p95Seconds != null
          ? i18n.t('transaction.aboveProtocolP95S', { p95Seconds: i18n.fmt.number(benchmark.p95Seconds) })
          : i18n.t('transaction.tailExecutionLatency'),
    }
  }

  if (latencySeconds != null && benchmark?.p50Seconds != null) {
    if (latencySeconds <= benchmark.p50Seconds) {
      return {
        tone: 'live',
        label: i18n.t('transaction.p50S', { p50Seconds: i18n.fmt.number(benchmark.p50Seconds) }),
        context: i18n.t('transaction.atOrFasterThanProtocolMedian'),
      }
    }
    if (benchmark.p95Seconds != null && latencySeconds > benchmark.p95Seconds) {
      return {
        tone: 'blocked',
        label: i18n.t('transaction.p95S', { p95Seconds: i18n.fmt.number(benchmark.p95Seconds) }),
        context: i18n.t('transaction.tailExecutionLatency'),
      }
    }
    return {
      tone: 'ready',
      label: i18n.t('transaction.sTotal', { latencySeconds: i18n.fmt.number(latencySeconds) }),
      context: i18n.t('transaction.protocolP50S', { p50Seconds: i18n.fmt.number(benchmark.p50Seconds) }),
    }
  }

  return {
    tone: 'unknown',
    label:
      latencySeconds != null
        ? i18n.t('transaction.sTotal', { latencySeconds: i18n.fmt.number(latencySeconds) })
        : i18n.t('transaction.timingRecorded'),
    context: null,
  }
}

function resolveExecutionWindowLimit(order: FinalizedOrderRecord): number | null {
  const check = order.orderProtections?.executionChecks.find(
    (item) => item.key === 'execution_window',
  )
  if (!check?.limitValue || !/^\d+$/.test(check.limitValue)) return null
  const parsed = Number(check.limitValue)
  return Number.isFinite(parsed) && parsed > 0 ? parsed : null
}

function LatencyDistributionGauge({
  orderLatency,
  percentile,
  benchmark,
}: {
  orderLatency: number
  percentile: number | null
  benchmark: ProtocolLatencyBenchmark
}) {
  const i18n = useMessages()
  const p50 = benchmark.p50Seconds
  const p95 = benchmark.p95Seconds
  const p99 = benchmark.p99Seconds
  const maxRef = Math.max(p99 ?? 0, p95 ?? 0, p50 ?? 0, orderLatency, 4)
  const scaleMax = Math.ceil(maxRef * 1.12)
  const pctPos = (seconds: number): number =>
    Math.max(1.5, Math.min(98.5, (seconds / scaleMax) * 100))

  const p50Pos = p50 != null ? pctPos(p50) : null
  const p95Pos = p95 != null ? pctPos(p95) : null
  const p99Pos = p99 != null ? pctPos(p99) : null
  const orderPos = pctPos(orderLatency)

  const pinColor =
    percentile != null && percentile > 95
      ? 'bg-brand-orange'
      : percentile != null && percentile > 85
        ? 'bg-brand-yellow'
        : 'bg-positive'

  const ticks = [
    ...(p50 != null
      ? [{ key: 'p50', label: i18n.t('transaction.p50P50S', { p50: i18n.fmt.number(p50) }), pos: pctPos(p50) }]
      : []),
    ...(p95 != null && p95 !== p50
      ? [{ key: 'p95', label: i18n.t('transaction.p95P95S', { p95: i18n.fmt.number(p95) }), pos: pctPos(p95) }]
      : []),
    ...(p99 != null && p99 !== p95 && p99 !== p50
      ? [{ key: 'p99', label: i18n.t('transaction.p99S', { p99: i18n.fmt.number(p99) }), pos: pctPos(p99) }]
      : []),
  ]

  const callout = i18n.t('transaction.orderlatencySState', {
    orderLatency: i18n.fmt.number(orderLatency),
    state: percentile != null ? i18n.t('transaction.pPercentile2', { percentile: i18n.fmt.number(percentile) }) : '',
  })

  return (
    <div className="space-y-2.5 border-t border-brand-border/20 pt-4">
      <div className="flex flex-wrap items-baseline justify-between gap-2">
        <p className="font-mono text-xs font-semibold uppercase tracking-label text-content-secondary">
          {i18n.t('transaction.protocolLatencyPositionExecutedOrders', {
            windowLabel: i18n.window(benchmark.windowLabel),
            sampleCount: benchmark.sampleCount,
          })}
        </p>
        <p className="font-mono text-xs tabular-nums text-content-primary">
          {i18n.rich('transaction.thisOrder', {
            value: (
              <span className="font-semibold">
                {i18n.t('analytics.unit.seconds', { value: i18n.fmt.number(orderLatency) })}
              </span>
            ),
            state:
              percentile != null ? (
                <span className="text-brand-peach">
                  {i18n.t('transaction.pPercentile', { percentile: i18n.fmt.number(percentile) })}
                </span>
              ) : null,
          })}
        </p>
      </div>

      <TimingGauge callout={callout} pin={orderPos} pinColor={pinColor} ticks={ticks}>
        {p50Pos != null ? (
          <div
            className="absolute inset-y-0 left-0 bg-positive/25"
            style={{ width: `${p50Pos.toFixed(2)}%` }}
          />
        ) : null}
        {p50Pos != null && p95Pos != null && p95Pos > p50Pos ? (
          <div
            className="absolute inset-y-0 bg-brand-peach/20"
            style={{
              left: `${p50Pos.toFixed(2)}%`,
              width: `${(p95Pos - p50Pos).toFixed(2)}%`,
            }}
          />
        ) : null}
        {p95Pos != null && p99Pos != null && p99Pos > p95Pos ? (
          <div
            className="absolute inset-y-0 bg-brand-orange/25"
            style={{
              left: `${p95Pos.toFixed(2)}%`,
              width: `${(p99Pos - p95Pos).toFixed(2)}%`,
            }}
          />
        ) : null}

        {/* Benchmark vertical hairline ticks */}
        {ticks.map((tick) => (
          <div
            key={tick.key}
            className="absolute inset-y-0 w-px bg-content-tertiary/70"
            style={{ left: `${tick.pos.toFixed(2)}%` }}
          />
        ))}
      </TimingGauge>

      {/* Benchmark percentile breakdown strip */}
      <div className="flex flex-wrap items-center justify-between gap-2 font-mono text-xs text-content-tertiary">
        <div className="flex flex-wrap items-center gap-x-3 gap-y-1 tabular-nums">
          {benchmark.minSeconds != null ? (
            <span>{i18n.t('transaction.minS', { minSeconds: i18n.fmt.number(benchmark.minSeconds) })}</span>
          ) : null}
          {benchmark.p25Seconds != null ? (
            <span>{i18n.t('transaction.p25S', { p25Seconds: i18n.fmt.number(benchmark.p25Seconds) })}</span>
          ) : null}
          {benchmark.p50Seconds != null ? (
            <span className="text-content-secondary">
              {i18n.t('transaction.p50P50secondsS', { p50Seconds: i18n.fmt.number(benchmark.p50Seconds) })}
            </span>
          ) : null}
          {benchmark.p75Seconds != null ? (
            <span>{i18n.t('transaction.p75S', { p75Seconds: i18n.fmt.number(benchmark.p75Seconds) })}</span>
          ) : null}
          {benchmark.p95Seconds != null ? (
            <span className="text-brand-yellow">
              {i18n.t('transaction.p95P95secondsS', { p95Seconds: i18n.fmt.number(benchmark.p95Seconds) })}
            </span>
          ) : null}
          {benchmark.p99Seconds != null ? (
            <span className="text-brand-orange">
              {i18n.t('transaction.p99P99secondsS', { p99Seconds: i18n.fmt.number(benchmark.p99Seconds) })}
            </span>
          ) : null}
        </div>
        {benchmark.p50CommitToOracleSeconds != null || benchmark.p50OracleToFinalizeSeconds != null ? (
          <span className="tabular-nums">
            {i18n.t('transaction.medianSplitCommitOracleOracleFinalize', {
              p50CommitToOracleSeconds: formatSignedDelta(i18n, benchmark.p50CommitToOracleSeconds),
              p50OracleToFinalizeSeconds: formatSignedDelta(i18n, benchmark.p50OracleToFinalizeSeconds),
            })}
          </span>
        ) : null}
      </div>
    </div>
  )
}

export function OrderTimingTimelinePanel({
  finalizedOrders,
  activeOrderId,
  batchSummary,
  latencyBenchmark,
  fallbackFinalizedAt,
  fallbackFinalizedBlock,
  txHash,
  chainId,
  excludeExternalKeys,
}: OrderTimingTimelineProps) {
  const i18n = useMessages()
  const [manualOrderId, setManualOrderId] = useState<string | null>(null)

  if (finalizedOrders.length === 0) return null

  const selectedOrder =
    (activeOrderId ? finalizedOrders.find((o) => o.orderId === activeOrderId) : null) ??
    (manualOrderId ? finalizedOrders.find((o) => o.orderId === manualOrderId) : null) ??
    finalizedOrders[0]

  const commitAt = selectedOrder.commitAt
  const commitBlock = selectedOrder.commitBlock
  const commitTxHash = selectedOrder.commitTxHash
  const finalizedAt = selectedOrder.finalizedAt ?? fallbackFinalizedAt ?? null
  const finalizedBlock = selectedOrder.finalizedBlock ?? fallbackFinalizedBlock ?? null
  const oracleMin = selectedOrder.oracleMinPublishTime ?? batchSummary?.oracleMinPublishTime ?? null
  const oracleMax = selectedOrder.oracleMaxPublishTime ?? batchSummary?.oracleMaxPublishTime ?? null

  const commitSec = parseUnixSeconds(commitAt)
  const oracleMinSec = parseUnixSeconds(oracleMin)
  const oracleMaxSec = parseUnixSeconds(oracleMax)
  const finalizedSec = parseUnixSeconds(finalizedAt)

  const oracleSpreadSeconds =
    selectedOrder.oracleSpreadSeconds ??
    (oracleMinSec != null && oracleMaxSec != null
      ? Math.max(0, oracleMaxSec - oracleMinSec)
      : batchSummary?.oracleSpreadSeconds ?? null)

  const commitToOracleSeconds =
    selectedOrder.commitToOracleMaxSeconds ??
    (oracleMaxSec != null && commitSec != null ? oracleMaxSec - commitSec : null)

  const oracleToFinalizeSeconds =
    selectedOrder.oracleToFinalizeSeconds ??
    (finalizedSec != null && oracleMaxSec != null ? finalizedSec - oracleMaxSec : null)

  const totalLatencySeconds =
    selectedOrder.latencySeconds ??
    (finalizedSec != null && commitSec != null ? Math.max(0, finalizedSec - commitSec) : null)

  const totalLatencyBlocks = selectedOrder.latencyBlocks
  const estimatedBlockMs = formatArbitrumBlockEstimateMs(i18n, totalLatencyBlocks)
  const executionWindowLimit = resolveExecutionWindowLimit(selectedOrder)
  const windowUsedPct =
    executionWindowLimit != null && totalLatencySeconds != null
      ? Math.min(100, (totalLatencySeconds / executionWindowLimit) * 100)
      : null

  const percentile = selectedOrder.latencyPercentile ?? null
  const pctBadge = percentileSummary(i18n, percentile, totalLatencySeconds, latencyBenchmark)

  const oraclePrice = selectedOrder.oraclePrice ?? batchSummary?.oraclePrice ?? null
  const oracleUpdateId = selectedOrder.oracleUpdateId ?? batchSummary?.oracleUpdateId ?? null
  const oracleFrozen = selectedOrder.oracleFrozen ?? batchSummary?.oracleFrozen ?? false

  const commitExternalKey =
    commitTxHash != null ? arbiscanLinkKey('tx', commitTxHash, chainId) : null
  const showCommitArb =
    commitTxHash != null &&
    commitExternalKey != null &&
    !(excludeExternalKeys?.has(commitExternalKey) ?? false)

  // Phase bar proportions when both positive segments are known
  const positiveCommitToOracle =
    commitToOracleSeconds != null ? Math.max(0, commitToOracleSeconds) : null
  const positiveOracleToFinalize =
    oracleToFinalizeSeconds != null ? Math.max(0, oracleToFinalizeSeconds) : null
  const phaseSum =
    positiveCommitToOracle != null && positiveOracleToFinalize != null
      ? positiveCommitToOracle + positiveOracleToFinalize
      : 0
  const commitToOracleSharePct =
    phaseSum > 0 && positiveCommitToOracle != null
      ? (positiveCommitToOracle / phaseSum) * 100
      : null
  const oracleToFinalizeSharePct =
    phaseSum > 0 && positiveOracleToFinalize != null
      ? (positiveOracleToFinalize / phaseSum) * 100
      : null

  const oraclePublishedBeforeCommit =
    commitToOracleSeconds != null && commitToOracleSeconds < 0

  return (
    <section aria-labelledby="order-timing-title">
      <Panel className="space-y-5 p-4 sm:p-6">
        {/* Header */}
        <div className="flex flex-wrap items-start justify-between gap-3">
          <div className="space-y-1">
            <div className="flex flex-wrap items-center gap-2">
              <p className="font-mono text-xs font-semibold uppercase tracking-kicker text-brand-detail">
                {i18n.t('transaction.orderExecutionTiming')}
              </p>
              <span className="border border-brand-border/35 bg-app-bg px-2 py-0.5 font-mono text-xs text-content-secondary">
                {i18n.t('transaction.order', { orderId: selectedOrder.orderId })}
              </span>
              {selectedOrder.side ? (
                <span
                  className={`font-mono text-xs font-semibold uppercase ${
                    selectedOrder.side === 'long'
                      ? 'text-chart-blue'
                      : selectedOrder.side === 'short'
                        ? 'text-chart-violet'
                        : 'text-content-tertiary'
                  }`}
                >
                  {i18n.code(selectedOrder.side)}
                </span>
              ) : null}
            </div>
            <h2 id="order-timing-title" className="text-base font-semibold text-content-primary">
              {i18n.t('transaction.commitOraclePublishFinalizeTimeline')}
            </h2>
            {pctBadge.context ? <p className="text-xs text-content-secondary">{pctBadge.context}</p> : null}
          </div>

          <div className="flex flex-wrap items-center gap-2">
            {totalLatencySeconds != null ? (
              <span
                className="border border-brand-border/35 bg-app-bg px-2.5 py-1 font-mono text-xs font-semibold tabular-nums text-content-primary"
                title={
                  estimatedBlockMs && totalLatencyBlocks != null
                    ? i18n.t('transaction.onChainBlockTimestampHas1s', {
                        estimatedBlockMs,
                        totalLatencyBlocks: i18n.fmt.number(totalLatencyBlocks),
                      })
                    : undefined
                }
              >
                {i18n.rich('transaction.totalLatency', {
                  seconds: i18n.fmt.number(totalLatencySeconds),
                  blocks:
                    totalLatencyBlocks != null
                      ? i18n.t('transaction.totallatencyblocksBlk', {
                          totalLatencyBlocks: i18n.fmt.number(totalLatencyBlocks),
                        })
                      : '',
                  estimate: estimatedBlockMs ? (
                    <span className="font-normal text-content-secondary">
                      {i18n.t('transaction.estimatedblockmsEst', { estimatedBlockMs })}
                    </span>
                  ) : null,
                })}
              </span>
            ) : null}
            <StatusPill tone={pctBadge.tone} label={pctBadge.label} />
          </div>
        </div>

        {/* Batch order selector pills (only when multiple orders exist and caller did not lock activeOrderId) */}
        {finalizedOrders.length > 1 && !activeOrderId ? (
          <SlidingGroup
            className="flex flex-wrap items-center gap-1.5"
            role="group"
            aria-label={i18n.t('transaction.selectOrderTiming')}
          >
            <span className="mr-1 font-mono text-xs text-content-tertiary">
              {i18n.t('transaction.inspectOrder')}
            </span>
            {finalizedOrders.slice(0, 12).map((order) => {
              const active = order.orderId === selectedOrder.orderId
              return (
                <button
                  key={order.orderId}
                  type="button"
                  aria-pressed={active}
                  onClick={() => {
                    setManualOrderId(order.orderId)
                  }}
                  className={`cursor-pointer border px-2 py-0.5 font-mono text-xs font-semibold transition-colors ${
                    active
                      ? 'border-transparent text-brand-peach'
                      : 'border-brand-border/35 text-content-secondary hover:border-brand-peach/50 hover:text-content-primary'
                  }`}
                >
                  #{order.orderId}
                  {order.latencySeconds != null
                    ? i18n.t('transaction.latencysecondsS', { latencySeconds: i18n.fmt.number(order.latencySeconds) })
                    : ''}
                </button>
              )
            })}
          </SlidingGroup>
        ) : null}

        {/* 3-Stage Connected Timeline */}
        <div className="grid gap-3 lg:grid-cols-[minmax(0,1fr)_auto_minmax(0,1fr)_auto_minmax(0,1fr)] lg:items-stretch">
          {/* Stage 1: Committed */}
          <div className="flex min-w-0 flex-col justify-between border border-brand-border/25 bg-app-bg/60 p-4 lg:p-3 xl:p-4">
            <div>
              <div className="flex items-center gap-2">
                <span className="inline-flex h-5 w-5 shrink-0 items-center justify-center border border-brand-peach/50 bg-brand-peach/15 font-mono text-2xs font-bold text-brand-peach">
                  1
                </span>
                <p className="font-mono text-xs font-semibold uppercase tracking-label text-content-secondary">
                  {i18n.t('transaction.orderCommitted2')}
                </p>
              </div>
              <p className="mt-2 font-mono text-xs font-semibold tabular-nums text-content-primary">
                {commitAt ? i18n.fmt.formatUtcWithSeconds(commitAt) : i18n.t('analytics.notRecorded')}
              </p>
            </div>
            <div className="mt-2.5 space-y-1 border-t border-brand-border/15 pt-2 font-mono text-xs text-content-tertiary">
              <div className="flex flex-wrap items-center justify-between gap-x-2 gap-y-1">
                <span>{i18n.t('analytics.block2')}</span>
                <span className="whitespace-nowrap tabular-nums text-content-secondary">
                  {formatBlock(i18n, commitBlock) ?? '—'}
                </span>
              </div>
              {commitTxHash ? (
                <div className="flex flex-wrap items-center justify-between gap-x-2 gap-y-1">
                  <span className="whitespace-nowrap">{i18n.t('analytics.tx')}</span>
                  <div className="inline-flex items-center gap-1 whitespace-nowrap">
                    <span className="text-brand-peach" title={commitTxHash}>
                      {shortAddress(commitTxHash)}
                    </span>
                    <CopyButton value={commitTxHash} />
                    {showCommitArb ? (
                      <ArbiscanButton kind="tx" value={commitTxHash} chainId={chainId} />
                    ) : null}
                  </div>
                </div>
              ) : null}
            </div>
          </div>

          {/* Connector 1 → 2 */}
          <div className="flex flex-row items-center justify-center gap-2 lg:w-20 lg:flex-col lg:wrap-anywhere xl:w-auto xl:px-1">
            <span className="hidden h-px w-4 bg-brand-border/40 lg:block" aria-hidden="true" />
            <div className="flex flex-col items-center text-center">
              <span
                className={`border px-2 py-0.5 font-mono text-xs font-semibold tabular-nums ${
                  oraclePublishedBeforeCommit
                    ? 'border-positive/40 bg-positive/10 text-positive'
                    : 'border-brand-border/40 bg-app-bg text-content-primary'
                }`}
              >
                {formatSignedDelta(i18n, commitToOracleSeconds)}
              </span>
              <span className="mt-1 font-mono text-2xs uppercase tracking-label text-content-tertiary">
                {oraclePublishedBeforeCommit
                  ? i18n.t('transaction.preCommitFeed')
                  : i18n.t('transaction.commitOracle')}
              </span>
              {latencyBenchmark?.p50CommitToOracleSeconds != null ? (
                <span className="whitespace-nowrap font-mono text-2xs tabular-nums text-content-tertiary">
                  {i18n.t('transaction.p50P50committooracleseconds', {
                    p50CommitToOracleSeconds: formatSignedDelta(i18n, latencyBenchmark.p50CommitToOracleSeconds),
                  })}
                </span>
              ) : null}
            </div>
            <span className="hidden h-px w-4 bg-brand-border/40 lg:block" aria-hidden="true" />
          </div>

          {/* Stage 2: Oracle Published */}
          <div className="flex min-w-0 flex-col justify-between border border-brand-border/25 bg-app-bg/60 p-4 lg:p-3 xl:p-4">
            <div>
              <div className="flex flex-wrap items-center justify-between gap-x-2 gap-y-1">
                <div className="flex min-w-0 items-center gap-2">
                  <span className="inline-flex h-5 w-5 shrink-0 items-center justify-center border border-brand-yellow/50 bg-brand-yellow/15 font-mono text-2xs font-bold text-brand-yellow">
                    2
                  </span>
                  <p className="font-mono text-xs font-semibold uppercase tracking-label text-content-secondary">
                    {i18n.t('transaction.oraclePublished')}
                  </p>
                </div>
                <span
                  className={`shrink-0 whitespace-nowrap border px-1.5 py-0.5 font-mono text-2xs uppercase ${
                    oracleFrozen
                      ? 'border-brand-orange/40 bg-brand-orange/10 text-brand-orange'
                      : 'border-positive/40 bg-positive/10 text-positive'
                  }`}
                >
                  {oracleFrozen ? i18n.t('analytics.frozen') : i18n.t('analytics.live')}
                </span>
              </div>
              <p className="mt-2 font-mono text-xs font-semibold tabular-nums text-content-primary">
                {oracleMax
                  ? oracleMin && oracleMin !== oracleMax
                    ? i18n.t('analytics.oracleminOraclemaxUtc', {
                        oracleMin: i18n.fmt.formatTimeSecondsUtc(oracleMin),
                        oracleMax: i18n.fmt.formatTimeSecondsUtc(oracleMax),
                      })
                    : i18n.fmt.formatUtcWithSeconds(oracleMax)
                  : i18n.t('analytics.notRecorded')}
              </p>
            </div>
            <div className="mt-2.5 space-y-1 border-t border-brand-border/15 pt-2 font-mono text-xs text-content-tertiary">
              <div className="flex flex-wrap items-center justify-between gap-x-2 gap-y-1">
                <span className="whitespace-nowrap">{i18n.t('analytics.period6FeedSpread')}</span>
                <span className="whitespace-nowrap tabular-nums text-content-secondary">
                  {oracleSpreadSeconds != null
                    ? i18n.t('analytics.unit.seconds', { value: i18n.fmt.number(oracleSpreadSeconds) })
                    : '—'}
                </span>
              </div>
              <div className="flex flex-wrap items-center justify-between gap-x-2 gap-y-1">
                <span className="whitespace-nowrap">{i18n.t('transaction.oracleMark')}</span>
                <span className="whitespace-nowrap tabular-nums">
                  {oraclePrice ? (
                    <OraclePriceLink updateId={oracleUpdateId} className="font-semibold">
                      {i18n.fmt.formatPrice(oraclePrice)} PLXY
                      {isConcreteOracleUpdateId(oracleUpdateId) ? ' →' : ''}
                    </OraclePriceLink>
                  ) : (
                    <span className="text-content-secondary">—</span>
                  )}
                </span>
              </div>
            </div>
          </div>

          {/* Connector 2 → 3 */}
          <div className="flex flex-row items-center justify-center gap-2 lg:w-20 lg:flex-col lg:wrap-anywhere xl:w-auto xl:px-1">
            <span className="hidden h-px w-4 bg-brand-border/40 lg:block" aria-hidden="true" />
            <div className="flex flex-col items-center text-center">
              <span className="border border-brand-border/40 bg-app-bg px-2 py-0.5 font-mono text-xs font-semibold tabular-nums text-content-primary">
                {formatSignedDelta(i18n, oracleToFinalizeSeconds)}
              </span>
              <span className="mt-1 font-mono text-2xs uppercase tracking-label text-content-tertiary">
                {i18n.t('transaction.oracleFinalize')}
              </span>
              {latencyBenchmark?.p50OracleToFinalizeSeconds != null ? (
                <span className="whitespace-nowrap font-mono text-2xs tabular-nums text-content-tertiary">
                  {i18n.t('transaction.p50P50oracletofinalizeseconds', {
                    p50OracleToFinalizeSeconds: formatSignedDelta(
                      i18n,
                      latencyBenchmark.p50OracleToFinalizeSeconds,
                    ),
                  })}
                </span>
              ) : null}
            </div>
            <span className="hidden h-px w-4 bg-brand-border/40 lg:block" aria-hidden="true" />
          </div>

          {/* Stage 3: Finalized */}
          <div className="flex min-w-0 flex-col justify-between border border-brand-border/25 bg-app-bg/60 p-4 lg:p-3 xl:p-4">
            <div>
              <div className="flex flex-wrap items-center justify-between gap-x-2 gap-y-1">
                <div className="flex min-w-0 items-center gap-2">
                  <span className="inline-flex h-5 w-5 shrink-0 items-center justify-center border border-positive/50 bg-positive/15 font-mono text-2xs font-bold text-positive">
                    3
                  </span>
                  <p className="font-mono text-xs font-semibold uppercase tracking-label text-content-secondary">
                    {i18n.t('transaction.orderFinalized')}
                  </p>
                </div>
                <span className="shrink-0 whitespace-nowrap font-mono text-2xs uppercase text-content-tertiary">
                  {i18n.code(selectedOrder.terminalStatus)}
                </span>
              </div>
              <p className="mt-2 font-mono text-xs font-semibold tabular-nums text-content-primary">
                {finalizedAt ? i18n.fmt.formatUtcWithSeconds(finalizedAt) : i18n.t('analytics.notRecorded')}
              </p>
            </div>
            <div className="mt-2.5 space-y-1 border-t border-brand-border/15 pt-2 font-mono text-xs text-content-tertiary">
              <div className="flex flex-wrap items-center justify-between gap-x-2 gap-y-1">
                <span>{i18n.t('analytics.block2')}</span>
                <span className="whitespace-nowrap tabular-nums text-content-secondary">
                  {formatBlock(i18n, finalizedBlock) ?? '—'}
                  {totalLatencyBlocks != null ? ` (+${i18n.fmt.number(totalLatencyBlocks)})` : ''}
                </span>
              </div>
              {estimatedBlockMs ? (
                <div
                  className="flex flex-wrap items-baseline justify-between gap-x-2 gap-y-1"
                  title={i18n.t('transaction.estimatedFromArbitrumS250msBlock')}
                >
                  <span className="whitespace-nowrap">{i18n.t('transaction.cadenceEst')}</span>
                  <span className="text-right tabular-nums text-content-secondary">
                    {i18n.t('transaction.250msBlk', { estimatedBlockMs })}
                  </span>
                </div>
              ) : null}
              <div className="flex flex-wrap items-center justify-between gap-x-2 gap-y-1">
                <span className="whitespace-nowrap">
                  {executionWindowLimit != null ? i18n.t('analytics.window') : i18n.t('analytics.tx')}
                </span>
                <span className="whitespace-nowrap tabular-nums text-content-secondary">
                  {executionWindowLimit != null && totalLatencySeconds != null && windowUsedPct != null
                    ? i18n.t('transaction.sS', {
                        totalLatencySeconds: i18n.fmt.number(totalLatencySeconds),
                        executionWindowLimit: i18n.fmt.number(executionWindowLimit),
                        windowUsedPct: i18n.fmt.percent(windowUsedPct, 1),
                      })
                    : txHash
                      ? shortAddress(txHash)
                      : '—'}
                </span>
              </div>
            </div>
          </div>
        </div>

        {/* Phase Breakdown Bar */}
        {commitToOracleSharePct != null && oracleToFinalizeSharePct != null ? (
          <div className="space-y-1.5">
            <div className="flex flex-wrap items-center justify-between gap-2 font-mono text-xs">
              <div className="flex flex-wrap items-center gap-4">
                <span className="text-brand-yellow">
                  {i18n.t('transaction.commitOracleCommittooraclesecondsCommittooraclesharepct', {
                    commitToOracleSeconds: formatSignedDelta(i18n, commitToOracleSeconds),
                    commitToOracleSharePct: i18n.fmt.percent(commitToOracleSharePct, 0),
                  })}
                </span>
                <span className="text-positive">
                  {i18n.t('transaction.oracleFinalizeOracletofinalizesecondsOracletofinalizesharepct', {
                    oracleToFinalizeSeconds: formatSignedDelta(i18n, oracleToFinalizeSeconds),
                    oracleToFinalizeSharePct: i18n.fmt.percent(oracleToFinalizeSharePct, 0),
                  })}
                </span>
              </div>
              {oraclePublishedBeforeCommit ? (
                <span className="text-content-tertiary">
                  {i18n.t('transaction.pythQuoteAlreadyPublishedBeforeCommit')}
                </span>
              ) : null}
            </div>
            <div className="flex h-2 w-full overflow-hidden bg-app-bg">
              {commitToOracleSharePct > 0 ? (
                <div
                  className="bg-brand-yellow/80"
                  style={{ width: `${commitToOracleSharePct.toFixed(2)}%` }}
                />
              ) : null}
              {oracleToFinalizeSharePct > 0 ? (
                <div
                  className="bg-positive/80"
                  style={{ width: `${oracleToFinalizeSharePct.toFixed(2)}%` }}
                />
              ) : null}
            </div>
          </div>
        ) : null}

        {/* Protocol Latency Percentile Gauge */}
        {latencyBenchmark && totalLatencySeconds != null ? (
          <LatencyDistributionGauge
            orderLatency={totalLatencySeconds}
            percentile={percentile}
            benchmark={latencyBenchmark}
          />
        ) : null}
      </Panel>
    </section>
  )
}
