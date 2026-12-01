import { Link } from 'react-router-dom'
import {
  formatDurationCompact,
  isConcreteOracleUpdateId,
  type LiquidationForensics,
} from '../api'
import {
  formatPrice,
  formatTimeSecondsUtc,
  formatUtcWithSeconds,
  shortAddress,
} from '../utils/format'
import { CopyButton } from './ActionButtons'
import { OraclePriceLink } from './OraclePriceLink'
import { StatusPill, type StatusTone } from './StatusPill'
import { Panel } from './ui'

export interface LiquidationTimingTimelineProps {
  liquidation: LiquidationForensics
  side?: 'long' | 'short' | 'unknown' | null
  executionPrice?: string | null
  oracleUpdateId?: string | null
  oracleFrozen?: boolean | null
  occurredAt: string
  blockNumber: string
  executorAddress?: string | null
}

function formatBlock(block: string | null | undefined): string | null {
  if (!block || !/^\d+$/.test(block)) return null
  return `#${Number(block).toLocaleString('en-US')}`
}

function formatSignedDelta(seconds: number | null | undefined): string {
  if (seconds == null || !Number.isFinite(seconds)) return '—'
  if (seconds === 0) return '0s'
  return seconds > 0 ? `+${String(seconds)}s` : `${String(seconds)}s`
}

function formatSignedBps(bps: number | null | undefined): string {
  if (bps == null || !Number.isFinite(bps)) return '—'
  const sign = bps > 0 ? '+' : ''
  return `${sign}${bps.toFixed(1)} bps`
}

function parseUnixSeconds(iso: string | null | undefined): number | null {
  if (!iso) return null
  const ms = Date.parse(iso)
  return Number.isFinite(ms) ? Math.floor(ms / 1000) : null
}

function formatLeverage(levX100: number | null | undefined): string | null {
  if (levX100 == null || !Number.isFinite(levX100) || levX100 <= 0) return null
  const value = levX100 / 100
  return `${value >= 100 ? value.toFixed(1) : value.toFixed(2)}×`
}

function stalenessSummary(
  lagSeconds: number | null | undefined,
  limitSeconds: number | null | undefined,
  budgetUsedBps: number | null | undefined,
  breachToLiquidationSeconds: number | null | undefined,
  breachingUpdatesCount: number | null | undefined,
): { tone: StatusTone; label: string; context: string | null } {
  const breachPrefix =
    breachToLiquidationSeconds != null
      ? breachingUpdatesCount === 1
        ? `Liquidated on the first breaching oracle update (${String(breachToLiquidationSeconds)}s total reaction)`
        : breachingUpdatesCount != null && breachingUpdatesCount > 1
          ? `Position remained liquidatable across ${String(breachingUpdatesCount)} oracle updates (${String(breachToLiquidationSeconds)}s from first breach to confirmation)`
          : `${String(breachToLiquidationSeconds)}s from first liquidatable oracle mark to on-chain confirmation`
      : null

  if (lagSeconds != null && limitSeconds != null && limitSeconds > 0) {
    const usedPct =
      budgetUsedBps != null ? budgetUsedBps / 100 : Math.max(0, (lagSeconds / limitSeconds) * 100)
    const headroom = limitSeconds - lagSeconds
    const capContext = `Execution quote settled ${String(lagSeconds)}s before block (${String(Math.max(0, headroom))}s headroom under ${String(limitSeconds)}s staleness cap)`
    const fullContext = breachPrefix ? `${breachPrefix} · ${capContext}` : capContext

    if (lagSeconds <= limitSeconds * 0.5) {
      return {
        tone: 'live',
        label: `Fast · ${usedPct.toFixed(0)}% of ${String(limitSeconds)}s cap`,
        context: fullContext,
      }
    }
    if (lagSeconds <= limitSeconds * 0.8) {
      return {
        tone: 'ready',
        label: `Within cap · ${usedPct.toFixed(0)}% of ${String(limitSeconds)}s`,
        context: fullContext,
      }
    }
    if (lagSeconds <= limitSeconds) {
      return {
        tone: 'degraded',
        label: `Near cutoff · ${usedPct.toFixed(0)}% of ${String(limitSeconds)}s`,
        context: fullContext,
      }
    }
    return {
      tone: 'blocked',
      label: `${String(lagSeconds)}s lag (> ${String(limitSeconds)}s cap)`,
      context: `Observed timestamp delta exceeded the current ${String(limitSeconds)}s liquidation staleness policy`,
    }
  }
  if (lagSeconds != null) {
    return {
      tone: 'ready',
      label: `${String(lagSeconds)}s oracle lag`,
      context:
        breachPrefix ??
        `Oracle quote published ${String(lagSeconds)}s prior to liquidation block confirmation`,
    }
  }
  return {
    tone: 'unknown',
    label: 'Permissionless execution',
    context:
      breachPrefix ??
      'Keeper submitted verified Pyth mark directly to CfdEngine without a user order commit',
  }
}

function StalenessBudgetGauge({
  lagSeconds,
  limitSeconds,
  budgetUsedBps,
  adverseConfidenceBps,
  adverseConfidenceMultiplierBps,
}: {
  lagSeconds: number
  limitSeconds: number
  budgetUsedBps: number | null
  adverseConfidenceBps: number | null
  adverseConfidenceMultiplierBps: number | null
}) {
  const usedPct =
    budgetUsedBps != null ? budgetUsedBps / 100 : Math.max(0, (lagSeconds / limitSeconds) * 100)
  const scaleMax = Math.max(limitSeconds, lagSeconds)
  const pctPos = (seconds: number): number =>
    Math.max(1.5, Math.min(98.5, (Math.max(0, seconds) / scaleMax) * 100))

  const pinPos = pctPos(lagSeconds)
  const halfPos = pctPos(limitSeconds * 0.5)
  const warnPos = pctPos(limitSeconds * 0.8)
  const capPos = pctPos(limitSeconds)
  const headroom = limitSeconds - lagSeconds

  const pinBg =
    usedPct > 85 ? 'bg-brand-orange' : usedPct > 60 ? 'bg-brand-yellow' : 'bg-positive'

  return (
    <div className="space-y-2.5 border-t border-brand-border/20 pt-4">
      <div className="flex flex-wrap items-baseline justify-between gap-2">
        <p className="font-mono text-[11px] font-semibold uppercase tracking-[0.1em] text-content-secondary">
          Liquidation Oracle Staleness Budget (PletherOracle Cap: {String(limitSeconds)}s)
        </p>
        <p className="font-mono text-xs tabular-nums text-content-primary">
          Oracle → Liquidate: <span className="font-semibold">{String(lagSeconds)}s</span>
          <span className="text-brand-peach"> ({usedPct.toFixed(1)}% of limit)</span>
        </p>
      </div>

      <div className="relative pb-6 pt-5">
        <div
          className="pointer-events-none absolute top-0 -translate-x-1/2 whitespace-nowrap font-mono text-[10px] font-semibold"
          style={{ left: `${Math.max(10, Math.min(90, pinPos)).toFixed(2)}%` }}
        >
          <span className="border border-brand-border/40 bg-app-bg px-1.5 py-0.5 text-content-primary">
            {String(lagSeconds)}s · {usedPct.toFixed(1)}%
          </span>
        </div>

        <div className="relative h-2.5 w-full overflow-hidden border border-brand-border/25 bg-app-bg">
          <div
            className="absolute inset-y-0 left-0 bg-positive/25"
            style={{ width: `${halfPos.toFixed(2)}%` }}
          />
          <div
            className="absolute inset-y-0 bg-brand-yellow/20"
            style={{
              left: `${halfPos.toFixed(2)}%`,
              width: `${Math.max(0, warnPos - halfPos).toFixed(2)}%`,
            }}
          />
          <div
            className="absolute inset-y-0 bg-brand-orange/25"
            style={{
              left: `${warnPos.toFixed(2)}%`,
              width: `${Math.max(0, capPos - warnPos).toFixed(2)}%`,
            }}
          />
          <div
            className="absolute inset-y-0 w-px bg-content-tertiary/60"
            style={{ left: `${halfPos.toFixed(2)}%` }}
          />
          <div
            className="absolute inset-y-0 w-px bg-brand-yellow/70"
            style={{ left: `${warnPos.toFixed(2)}%` }}
          />
        </div>

        <div
          aria-hidden="true"
          className={`absolute top-[18px] h-3.5 w-3.5 -translate-x-1/2 rounded-full border-2 border-app-bg shadow ${pinBg}`}
          style={{ left: `${pinPos.toFixed(2)}%` }}
        />

        <div className="relative mt-1.5 h-4 font-mono text-[10px] text-content-tertiary">
          <span className="absolute left-0">0s</span>
          <span
            className="absolute -translate-x-1/2 whitespace-nowrap tabular-nums"
            style={{ left: `${halfPos.toFixed(2)}%` }}
          >
            {Math.round(limitSeconds * 0.5)}s
          </span>
          <span
            className="absolute -translate-x-1/2 whitespace-nowrap tabular-nums text-brand-yellow"
            style={{ left: `${warnPos.toFixed(2)}%` }}
          >
            {Math.round(limitSeconds * 0.8)}s
          </span>
          <span className="absolute right-0 whitespace-nowrap tabular-nums text-brand-orange">
            Cap {String(limitSeconds)}s
          </span>
        </div>
      </div>

      <div className="flex flex-wrap items-center justify-between gap-2 font-mono text-[11px] text-content-tertiary">
        <span className="tabular-nums">
          {headroom >= 0
            ? `${String(headroom)}s headroom before PletherOracle__StalePrice rejection`
            : `Exceeded current ${String(limitSeconds)}s staleness ceiling by ${String(Math.abs(headroom))}s`}
        </span>
        {adverseConfidenceBps != null ? (
          <span className="tabular-nums text-content-secondary">
            Adverse confidence shift: {adverseConfidenceBps.toFixed(2)} bps
            {adverseConfidenceMultiplierBps != null
              ? ` (${(adverseConfidenceMultiplierBps / 10000).toFixed(2)}× mult)`
              : ''}
          </span>
        ) : null}
      </div>
    </div>
  )
}

export function LiquidationTimingTimelinePanel({
  liquidation,
  side,
  executionPrice,
  oracleUpdateId,
  oracleFrozen = false,
  occurredAt,
  blockNumber,
  executorAddress,
}: LiquidationTimingTimelineProps) {
  const { timing, position, feeShare, batch } = liquidation
  const effectiveOracleId = timing.oracleUpdateId ?? oracleUpdateId ?? null
  const effectiveKeeper = feeShare.keeperAddress ?? executorAddress ?? null
  const lagSeconds = timing.oracleToLiquidationSeconds
  const stalenessLimit = timing.liquidationStalenessLimitSeconds

  const hasFirstBreach =
    timing.firstBreachMaxPublishTime != null || timing.firstBreachOracleUpdateId != null
  const breachToExecSecs = timing.breachToExecutionOracleSeconds ?? null
  const breachToLiqSecs = timing.breachToLiquidationSeconds ?? null
  const breachCount = timing.breachingUpdatesCount ?? null
  const isSameBreachUpdate =
    hasFirstBreach &&
    ((timing.firstBreachOracleUpdateId != null &&
      effectiveOracleId != null &&
      timing.firstBreachOracleUpdateId === effectiveOracleId) ||
      breachToExecSecs === 0)

  const badge = stalenessSummary(
    lagSeconds,
    stalenessLimit,
    timing.stalenessBudgetUsedBps,
    breachToLiqSecs,
    breachCount,
  )

  const oracleMin = timing.oracleMinPublishTime
  const oracleMax = timing.oracleMaxPublishTime
  const breachMin = timing.firstBreachMinPublishTime ?? null
  const breachMax = timing.firstBreachMaxPublishTime ?? null
  const entryLeverageLabel = formatLeverage(position.entryLeverageX100)

  const breachUnix = parseUnixSeconds(breachMax)
  const priorSolventUnix = parseUnixSeconds(timing.priorSolventMaxPublishTime)
  const priorSolventDeltaSec =
    breachUnix != null && priorSolventUnix != null && breachUnix >= priorSolventUnix
      ? breachUnix - priorSolventUnix
      : null

  // Phase bar: prefer Breach -> Exec vs Exec -> On-chain when breach preceded execution mark;
  // otherwise show Publish -> Relay ingest vs Relay ingest -> Block inclusion.
  const showReactionSplit =
    hasFirstBreach && breachToExecSecs != null && breachToExecSecs > 0 && lagSeconds != null
  const reactionSum = showReactionSplit ? breachToExecSecs + Math.max(0, lagSeconds) : 0
  const breachToExecPct =
    showReactionSplit && reactionSum > 0 ? (breachToExecSecs / reactionSum) * 100 : null
  const execToLiqPct =
    showReactionSplit && reactionSum > 0 ? (Math.max(0, lagSeconds) / reactionSum) * 100 : null

  const pubToFetch = timing.publishToFetchSeconds
  const fetchToLiq = timing.fetchToLiquidationSeconds
  const subPhaseSum =
    !showReactionSplit && pubToFetch != null && fetchToLiq != null
      ? Math.max(0, pubToFetch) + Math.max(0, fetchToLiq)
      : 0
  const pubToFetchPct =
    subPhaseSum > 0 && pubToFetch != null ? (Math.max(0, pubToFetch) / subPhaseSum) * 100 : null
  const fetchToLiqPct =
    subPhaseSum > 0 && fetchToLiq != null ? (Math.max(0, fetchToLiq) / subPhaseSum) * 100 : null

  const lagBadgeTone =
    lagSeconds == null || stalenessLimit == null || stalenessLimit <= 0
      ? 'border-brand-border/40 bg-app-bg text-content-primary'
      : lagSeconds <= stalenessLimit * 0.5
        ? 'border-positive/40 bg-positive/10 text-positive'
        : lagSeconds <= stalenessLimit * 0.8
          ? 'border-brand-yellow/45 bg-brand-yellow/10 text-brand-yellow'
          : 'border-brand-orange/45 bg-brand-orange/15 text-brand-orange'

  const breachConnectorTone = isSameBreachUpdate
    ? 'border-positive/40 bg-positive/10 text-positive'
    : breachToExecSecs != null && breachToExecSecs > 15
      ? 'border-brand-yellow/45 bg-brand-yellow/10 text-brand-yellow'
      : 'border-brand-border/40 bg-app-bg text-content-primary'

  return (
    <section aria-labelledby="liquidation-timing-title">
      <Panel className="space-y-5 p-4 sm:p-6">
        {/* Header */}
        <div className="flex flex-wrap items-start justify-between gap-3">
          <div className="space-y-1">
            <div className="flex flex-wrap items-center gap-2">
              <p className="font-mono text-xs font-semibold uppercase tracking-[0.14em] text-brand-peach">
                Liquidation Execution Timing
              </p>
              <span className="border border-brand-border/35 bg-app-bg px-2 py-0.5 font-mono text-[11px] text-content-secondary">
                {batch?.isBatch
                  ? `Batch #${String((batch.batchIndex ?? 0) + 1)} of ${String(batch.totalItems)}`
                  : 'Permissionless'}
              </span>
              {side ? (
                <span
                  className={`font-mono text-[11px] font-semibold uppercase ${
                    side === 'long'
                      ? 'text-positive'
                      : side === 'short'
                        ? 'text-brand-orange'
                        : 'text-content-tertiary'
                  }`}
                >
                  {side}
                </span>
              ) : null}
              {breachCount != null && breachCount > 0 ? (
                <span
                  className={`border px-1.5 py-0.5 font-mono text-[10px] font-semibold uppercase ${
                    breachCount === 1
                      ? 'border-positive/40 bg-positive/10 text-positive'
                      : 'border-brand-yellow/45 bg-brand-yellow/10 text-brand-yellow'
                  }`}
                >
                  {breachCount === 1
                    ? '1st breach tick'
                    : `${String(breachCount)} breach ticks`}
                </span>
              ) : null}
            </div>
            <h2
              id="liquidation-timing-title"
              className="text-base font-semibold text-content-primary"
            >
              {hasFirstBreach
                ? 'First Breach Mark → Execution Mark → Liquidated On-Chain'
                : 'Position Opened → Oracle Mark Published → Liquidated On-Chain'}
            </h2>
            {badge.context ? (
              <p className="text-xs text-content-secondary">{badge.context}</p>
            ) : null}
          </div>

          <div className="flex flex-wrap items-center gap-2">
            {breachToLiqSecs != null ? (
              <span className="border border-brand-border/35 bg-app-bg px-2.5 py-1 font-mono text-xs font-semibold tabular-nums text-content-primary">
                Reaction {formatDurationCompact(breachToLiqSecs)}
                {breachToExecSecs != null ? (
                  <span className="font-normal text-content-secondary">
                    {' '}
                    · {isSameBreachUpdate ? 'same tick' : `+${String(breachToExecSecs)}s to mark`}
                  </span>
                ) : null}
              </span>
            ) : timing.holdDurationSeconds != null ? (
              <span className="border border-brand-border/35 bg-app-bg px-2.5 py-1 font-mono text-xs font-semibold tabular-nums text-content-primary">
                Held {formatDurationCompact(timing.holdDurationSeconds)}
                {timing.holdBlocks != null ? (
                  <span className="font-normal text-content-secondary">
                    {' '}
                    · +{timing.holdBlocks.toLocaleString('en-US')} blk
                  </span>
                ) : null}
              </span>
            ) : null}
            <StatusPill tone={badge.tone} label={badge.label} />
          </div>
        </div>

        {/* 3-Stage Connected Timeline */}
        <div className="grid gap-3 lg:grid-cols-[minmax(0,1fr)_auto_minmax(0,1fr)_auto_minmax(0,1fr)] lg:items-stretch">
          {/* Stage 1: Became Liquidatable (First Breach Oracle Update) — falls back to Position Opened */}
          {hasFirstBreach ? (
            <div className="flex min-w-0 flex-col justify-between border border-brand-peach/35 bg-app-bg/60 p-3.5">
              <div>
                <div className="flex items-center justify-between gap-2">
                  <div className="flex min-w-0 items-center gap-2">
                    <span className="inline-flex h-5 w-5 shrink-0 items-center justify-center border border-brand-peach/50 bg-brand-peach/15 font-mono text-[10px] font-bold text-brand-peach">
                      1
                    </span>
                    <p className="truncate font-mono text-[11px] font-semibold uppercase tracking-[0.08em] text-content-secondary">
                      Became Liquidatable
                    </p>
                  </div>
                  <span className="shrink-0 whitespace-nowrap border border-brand-peach/40 bg-brand-peach/10 px-1.5 py-0.5 font-mono text-[10px] uppercase text-brand-peach">
                    {timing.firstBreachTriggerKind === 'adverse_confidence'
                      ? 'Adverse conf.'
                      : '1st breach'}
                  </span>
                </div>
                <p className="mt-2 whitespace-nowrap font-mono text-[11px] font-semibold tabular-nums text-content-primary">
                  {breachMax
                    ? breachMin && breachMin !== breachMax
                      ? `${formatTimeSecondsUtc(breachMin)} → ${formatTimeSecondsUtc(breachMax)} UTC`
                      : formatUtcWithSeconds(breachMax)
                    : 'Not recorded'}
                </p>
              </div>
              <div className="mt-2.5 space-y-1 border-t border-brand-border/15 pt-2 font-mono text-[11px] text-content-tertiary">
                <div className="flex items-center justify-between gap-2">
                  <span className="whitespace-nowrap">Breach mark</span>
                  <span className="whitespace-nowrap tabular-nums">
                    {timing.firstBreachBasketPrice ? (
                      <OraclePriceLink
                        updateId={timing.firstBreachOracleUpdateId}
                        className="font-semibold"
                      >
                        {formatPrice(timing.firstBreachBasketPrice)} plDXY
                        {isConcreteOracleUpdateId(timing.firstBreachOracleUpdateId) ? ' →' : ''}
                      </OraclePriceLink>
                    ) : (
                      <span className="text-content-secondary">—</span>
                    )}
                  </span>
                </div>
                <div className="flex items-center justify-between gap-2">
                  <span className="whitespace-nowrap">Liq. threshold</span>
                  <span className="whitespace-nowrap tabular-nums text-content-secondary">
                    {position.liquidationThresholdPrice
                      ? `${formatPrice(position.liquidationThresholdPrice)} plDXY`
                      : '—'}
                  </span>
                </div>
                {timing.priorSolventBasketPrice ? (
                  <div className="flex items-center justify-between gap-2">
                    <span className="whitespace-nowrap">Prior solvent</span>
                    <span className="whitespace-nowrap tabular-nums">
                      <OraclePriceLink
                        updateId={timing.priorSolventOracleUpdateId}
                        className="text-positive"
                      >
                        {formatPrice(timing.priorSolventBasketPrice)}
                        {priorSolventDeltaSec != null
                          ? ` (-${String(priorSolventDeltaSec)}s)`
                          : ''}
                      </OraclePriceLink>
                    </span>
                  </div>
                ) : null}
              </div>
            </div>
          ) : (
            <div className="flex min-w-0 flex-col justify-between border border-brand-border/25 bg-app-bg/60 p-3.5">
              <div>
                <div className="flex items-center justify-between gap-2">
                  <div className="flex min-w-0 items-center gap-2">
                    <span className="inline-flex h-5 w-5 shrink-0 items-center justify-center border border-brand-peach/50 bg-brand-peach/15 font-mono text-[10px] font-bold text-brand-peach">
                      1
                    </span>
                    <p className="truncate font-mono text-[11px] font-semibold uppercase tracking-[0.08em] text-content-secondary">
                      Position Opened
                    </p>
                  </div>
                  {entryLeverageLabel ? (
                    <span className="shrink-0 whitespace-nowrap border border-brand-border/35 bg-app-bg px-1.5 py-0.5 font-mono text-[10px] tabular-nums text-content-secondary">
                      {entryLeverageLabel}
                    </span>
                  ) : null}
                </div>
                <p className="mt-2 whitespace-nowrap font-mono text-[11px] font-semibold tabular-nums text-content-primary">
                  {timing.positionOpenedAt
                    ? formatUtcWithSeconds(timing.positionOpenedAt)
                    : 'Open not indexed'}
                </p>
              </div>
              <div className="mt-2.5 space-y-1 border-t border-brand-border/15 pt-2 font-mono text-[11px] text-content-tertiary">
                <div className="flex items-center justify-between gap-2">
                  <span>Block</span>
                  <span className="whitespace-nowrap tabular-nums text-content-secondary">
                    {formatBlock(timing.positionOpenBlock) ?? '—'}
                  </span>
                </div>
                <div className="flex items-center justify-between gap-2">
                  <span className="whitespace-nowrap">Entry mark</span>
                  <span className="whitespace-nowrap tabular-nums text-content-secondary">
                    {position.entryPrice ? `${formatPrice(position.entryPrice)} plDXY` : '—'}
                  </span>
                </div>
                {timing.positionOpenTxHash ? (
                  <div className="flex items-center justify-between gap-2">
                    <span className="whitespace-nowrap">Origin</span>
                    <div className="inline-flex items-center gap-1 whitespace-nowrap">
                      <Link
                        to={`/tx/${timing.positionOpenTxHash.toLowerCase()}`}
                        className="text-brand-peach hover:underline"
                        title={timing.positionOpenTxHash}
                      >
                        {timing.positionOpenOrderId
                          ? `Order #${timing.positionOpenOrderId}`
                          : shortAddress(timing.positionOpenTxHash)}
                      </Link>
                      <CopyButton value={timing.positionOpenTxHash} />
                    </div>
                  </div>
                ) : null}
              </div>
            </div>
          )}

          {/* Connector 1 → 2 */}
          <div className="flex flex-row items-center justify-center gap-2 lg:flex-col lg:px-1">
            <span className="hidden h-px w-4 bg-brand-border/40 lg:block" aria-hidden="true" />
            {hasFirstBreach ? (
              <div className="flex flex-col items-center text-center">
                <span
                  className={`border px-2 py-0.5 font-mono text-xs font-semibold tabular-nums ${breachConnectorTone}`}
                >
                  {isSameBreachUpdate ? '0s' : formatSignedDelta(breachToExecSecs)}
                </span>
                <span className="mt-1 whitespace-nowrap font-mono text-[10px] uppercase tracking-[0.06em] text-content-tertiary">
                  {isSameBreachUpdate ? 'Same update' : 'Breach → Exec'}
                </span>
                {breachCount != null && breachCount > 0 ? (
                  <span className="whitespace-nowrap font-mono text-[10px] tabular-nums text-content-tertiary">
                    {breachCount === 1
                      ? '1st breach tick'
                      : `${String(breachCount)} breach ticks`}
                  </span>
                ) : null}
              </div>
            ) : (
              <div className="flex flex-col items-center text-center">
                <span className="border border-brand-border/40 bg-app-bg px-2 py-0.5 font-mono text-xs font-semibold tabular-nums text-content-primary">
                  {timing.holdDurationSeconds != null
                    ? formatDurationCompact(timing.holdDurationSeconds)
                    : '—'}
                </span>
                <span className="mt-1 whitespace-nowrap font-mono text-[10px] uppercase tracking-[0.06em] text-content-tertiary">
                  Position Held
                </span>
                {timing.holdBlocks != null ? (
                  <span className="whitespace-nowrap font-mono text-[10px] tabular-nums text-content-tertiary">
                    +{timing.holdBlocks.toLocaleString('en-US')} blk
                  </span>
                ) : null}
              </div>
            )}
            <span className="hidden h-px w-4 bg-brand-border/40 lg:block" aria-hidden="true" />
          </div>

          {/* Stage 2: Execution Mark Published */}
          <div className="flex min-w-0 flex-col justify-between border border-brand-border/25 bg-app-bg/60 p-3.5">
            <div>
              <div className="flex items-center justify-between gap-2">
                <div className="flex min-w-0 items-center gap-2">
                  <span className="inline-flex h-5 w-5 shrink-0 items-center justify-center border border-brand-yellow/50 bg-brand-yellow/15 font-mono text-[10px] font-bold text-brand-yellow">
                    2
                  </span>
                  <p className="truncate font-mono text-[11px] font-semibold uppercase tracking-[0.08em] text-content-secondary">
                    {hasFirstBreach ? 'Execution Mark Published' : 'Oracle Mark Published'}
                  </p>
                </div>
                <span
                  className={`shrink-0 whitespace-nowrap border px-1.5 py-0.5 font-mono text-[10px] uppercase ${
                    oracleFrozen
                      ? 'border-brand-orange/40 bg-brand-orange/10 text-brand-orange'
                      : 'border-positive/40 bg-positive/10 text-positive'
                  }`}
                >
                  {oracleFrozen ? 'Frozen' : 'Live'}
                </span>
              </div>
              <p className="mt-2 whitespace-nowrap font-mono text-[11px] font-semibold tabular-nums text-content-primary">
                {oracleMax
                  ? oracleMin && oracleMin !== oracleMax
                    ? `${formatTimeSecondsUtc(oracleMin)} → ${formatTimeSecondsUtc(oracleMax)} UTC`
                    : formatUtcWithSeconds(oracleMax)
                  : 'Not recorded'}
              </p>
            </div>
            <div className="mt-2.5 space-y-1 border-t border-brand-border/15 pt-2 font-mono text-[11px] text-content-tertiary">
              <div className="flex items-center justify-between gap-2">
                <span className="whitespace-nowrap">6-feed spread</span>
                <span className="whitespace-nowrap tabular-nums text-content-secondary">
                  {timing.oracleSpreadSeconds != null
                    ? `${String(timing.oracleSpreadSeconds)}s`
                    : '—'}
                </span>
              </div>
              <div className="flex items-center justify-between gap-2">
                <span className="whitespace-nowrap">Basket mark</span>
                <span className="whitespace-nowrap tabular-nums">
                  {timing.oracleBasketPrice ? (
                    <OraclePriceLink updateId={effectiveOracleId} className="font-semibold">
                      {formatPrice(timing.oracleBasketPrice)} plDXY
                      {isConcreteOracleUpdateId(effectiveOracleId) ? ' →' : ''}
                    </OraclePriceLink>
                  ) : (
                    <span className="text-content-secondary">—</span>
                  )}
                </span>
              </div>
              {timing.adverseConfidenceBps != null ? (
                <div className="flex items-center justify-between gap-2">
                  <span className="whitespace-nowrap">Adverse conf.</span>
                  <span className="whitespace-nowrap tabular-nums text-content-secondary">
                    {timing.adverseConfidenceBps.toFixed(2)} bps
                  </span>
                </div>
              ) : null}
            </div>
          </div>

          {/* Connector 2 → 3 */}
          <div className="flex flex-row items-center justify-center gap-2 lg:flex-col lg:px-1">
            <span className="hidden h-px w-4 bg-brand-border/40 lg:block" aria-hidden="true" />
            <div className="flex flex-col items-center text-center">
              <span
                className={`border px-2 py-0.5 font-mono text-xs font-semibold tabular-nums ${lagBadgeTone}`}
              >
                {formatSignedDelta(lagSeconds)}
              </span>
              <span className="mt-1 whitespace-nowrap font-mono text-[10px] uppercase tracking-[0.06em] text-content-tertiary">
                Oracle → Liquidate
              </span>
              {stalenessLimit != null ? (
                <span className="whitespace-nowrap font-mono text-[10px] tabular-nums text-content-tertiary">
                  Cap {String(stalenessLimit)}s
                </span>
              ) : null}
            </div>
            <span className="hidden h-px w-4 bg-brand-border/40 lg:block" aria-hidden="true" />
          </div>

          {/* Stage 3: Liquidated On-Chain */}
          <div className="flex min-w-0 flex-col justify-between border border-brand-orange/30 bg-brand-orange/5 p-3.5">
            <div>
              <div className="flex items-center justify-between gap-2">
                <div className="flex min-w-0 items-center gap-2">
                  <span className="inline-flex h-5 w-5 shrink-0 items-center justify-center border border-brand-orange/55 bg-brand-orange/20 font-mono text-[10px] font-bold text-brand-orange">
                    3
                  </span>
                  <p className="truncate font-mono text-[11px] font-semibold uppercase tracking-[0.08em] text-content-secondary">
                    Liquidated On-Chain
                  </p>
                </div>
                <span className="shrink-0 whitespace-nowrap font-mono text-[10px] uppercase text-brand-orange">
                  {batch?.result ?? 'Liquidated'}
                </span>
              </div>
              <p className="mt-2 whitespace-nowrap font-mono text-[11px] font-semibold tabular-nums text-content-primary">
                {formatUtcWithSeconds(occurredAt)}
              </p>
            </div>
            <div className="mt-2.5 space-y-1 border-t border-brand-border/15 pt-2 font-mono text-[11px] text-content-tertiary">
              <div className="flex items-center justify-between gap-2">
                <span>Block</span>
                <span className="whitespace-nowrap tabular-nums text-content-secondary">
                  {formatBlock(blockNumber) ?? '—'}
                </span>
              </div>
              <div className="flex items-center justify-between gap-2">
                <span className="whitespace-nowrap">Keeper</span>
                <span className="whitespace-nowrap tabular-nums">
                  {effectiveKeeper ? (
                    <Link
                      to={`/keepers/${effectiveKeeper.toLowerCase()}`}
                      className="text-brand-peach hover:underline"
                    >
                      {shortAddress(effectiveKeeper)}
                    </Link>
                  ) : (
                    <span className="text-content-secondary">—</span>
                  )}
                </span>
              </div>
              <div className="flex items-center justify-between gap-2">
                <span className="whitespace-nowrap">Liq. mark</span>
                <span className="whitespace-nowrap tabular-nums text-content-secondary">
                  {executionPrice ? formatPrice(executionPrice) : '—'}
                  {position.priceMoveBps != null ? (
                    <span
                      className={`ml-1 ${
                        position.priceMoveBps < 0 ? 'text-brand-orange' : 'text-positive'
                      }`}
                    >
                      ({formatSignedBps(position.priceMoveBps)})
                    </span>
                  ) : null}
                </span>
              </div>
            </div>
          </div>
        </div>

        {/* Reaction Split Bar (Breach -> Exec vs Exec -> On-chain, or Publish -> Relay -> Block when same update) */}
        {breachToExecPct != null && execToLiqPct != null ? (
          <div className="space-y-1.5">
            <div className="flex flex-wrap items-center justify-between gap-2 font-mono text-[11px]">
              <div className="flex flex-wrap items-center gap-4">
                <span className="text-brand-yellow">
                  First breach → Execution mark: {formatSignedDelta(breachToExecSecs)} (
                  {breachToExecPct.toFixed(0)}%)
                </span>
                <span className="text-brand-orange">
                  Execution mark → On-chain: {formatSignedDelta(lagSeconds)} (
                  {execToLiqPct.toFixed(0)}%)
                </span>
              </div>
              {breachToLiqSecs != null ? (
                <span className="text-content-tertiary">
                  Total reaction: {String(breachToLiqSecs)}s
                </span>
              ) : null}
            </div>
            <div className="flex h-2 w-full overflow-hidden bg-app-bg">
              {breachToExecPct > 0 ? (
                <div
                  className="bg-brand-yellow/80"
                  style={{ width: `${breachToExecPct.toFixed(2)}%` }}
                />
              ) : null}
              {execToLiqPct > 0 ? (
                <div
                  className="bg-brand-orange/80"
                  style={{ width: `${execToLiqPct.toFixed(2)}%` }}
                />
              ) : null}
            </div>
          </div>
        ) : pubToFetchPct != null && fetchToLiqPct != null ? (
          <div className="space-y-1.5">
            <div className="flex flex-wrap items-center justify-between gap-2 font-mono text-[11px]">
              <div className="flex flex-wrap items-center gap-4">
                <span className="text-brand-yellow">
                  Publish → Relay ingest: {formatSignedDelta(pubToFetch)} (
                  {pubToFetchPct.toFixed(0)}%)
                </span>
                <span className="text-brand-peach">
                  Relay ingest → Block inclusion: {formatSignedDelta(fetchToLiq)} (
                  {fetchToLiqPct.toFixed(0)}%)
                </span>
              </div>
              <span className="text-content-tertiary">
                {isSameBreachUpdate
                  ? 'Liquidated on the first breaching oracle update'
                  : '1s on-chain timestamp resolution'}
              </span>
            </div>
            <div className="flex h-2 w-full overflow-hidden bg-app-bg">
              {pubToFetchPct > 0 ? (
                <div
                  className="bg-brand-yellow/80"
                  style={{ width: `${pubToFetchPct.toFixed(2)}%` }}
                />
              ) : null}
              {fetchToLiqPct > 0 ? (
                <div
                  className="bg-brand-peach/80"
                  style={{ width: `${fetchToLiqPct.toFixed(2)}%` }}
                />
              ) : null}
            </div>
          </div>
        ) : null}

        {/* Staleness Budget Gauge */}
        {lagSeconds != null && stalenessLimit != null && stalenessLimit > 0 ? (
          <StalenessBudgetGauge
            lagSeconds={lagSeconds}
            limitSeconds={stalenessLimit}
            budgetUsedBps={timing.stalenessBudgetUsedBps}
            adverseConfidenceBps={timing.adverseConfidenceBps}
            adverseConfidenceMultiplierBps={timing.adverseConfidenceMultiplierBps}
          />
        ) : null}
      </Panel>
    </section>
  )
}
