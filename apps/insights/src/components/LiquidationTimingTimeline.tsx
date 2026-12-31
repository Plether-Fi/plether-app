import { TimingGauge } from './TimingGauge'
import { type Messages, useMessages } from '../i18n/liquidation'
import { Link } from 'react-router-dom'
import { isConcreteOracleUpdateId, type LiquidationForensics } from '../api'
import { shortAddress } from '../utils/format'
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

function formatBlock(i18n: Messages, block: string | null | undefined): string | null {
  if (!block || !/^\d+$/.test(block)) return null
  return `#${i18n.fmt.number(BigInt(block))}`
}

function formatSignedDelta(i18n: Messages, seconds: number | null | undefined): string {
  if (seconds == null || !Number.isFinite(seconds)) return '—'
  if (seconds === 0) return i18n.t('analytics.period0s')
  return seconds > 0
    ? i18n.t('analytics.secondsS', { seconds: i18n.fmt.number(seconds) })
    : i18n.t('analytics.unit.seconds', { value: i18n.fmt.number(seconds) })
}

function formatSignedBps(i18n: Messages, bps: number | null | undefined): string {
  if (bps == null || !Number.isFinite(bps)) return '—'
  const sign = bps > 0 ? '+' : ''
  return i18n.t('analytics.signBpsBps', { sign, bps: i18n.fmt.decimal(bps, 1) })
}

function parseUnixSeconds(iso: string | null | undefined): number | null {
  if (!iso) return null
  const ms = Date.parse(iso)
  return Number.isFinite(ms) ? Math.floor(ms / 1000) : null
}

function formatLeverage(i18n: Messages, levX100: number | null | undefined): string | null {
  if (levX100 == null || !Number.isFinite(levX100) || levX100 <= 0) return null
  const value = levX100 / 100
  return `${value >= 100 ? i18n.fmt.decimal(value, 1) : i18n.fmt.decimal(value, 2)}×`
}

function stalenessSummary(
  i18n: Messages,
  lagSeconds: number | null | undefined,
  limitSeconds: number | null | undefined,
  budgetUsedBps: number | null | undefined,
  breachToLiquidationSeconds: number | null | undefined,
  breachingUpdatesCount: number | null | undefined,
): { tone: StatusTone; label: string; context: string | null } {
  const breachPrefix =
    breachToLiquidationSeconds != null
      ? breachingUpdatesCount === 1
        ? i18n.t('liquidation.liquidatedOnTheFirstBreachingOracle', {
            breachToLiquidationSeconds: i18n.fmt.number(breachToLiquidationSeconds),
          })
        : breachingUpdatesCount != null && breachingUpdatesCount > 1
          ? i18n.t('liquidation.positionRemainedLiquidatableAcrossOracleUpdates', {
              breachingUpdatesCount: i18n.fmt.number(breachingUpdatesCount),
              breachToLiquidationSeconds: i18n.fmt.number(breachToLiquidationSeconds),
            })
          : i18n.t('liquidation.sFromFirstLiquidatableOracleMark', {
              breachToLiquidationSeconds: i18n.fmt.number(breachToLiquidationSeconds),
            })
      : null

  if (lagSeconds != null && limitSeconds != null && limitSeconds > 0) {
    const usedPct = budgetUsedBps != null ? budgetUsedBps / 100 : Math.max(0, (lagSeconds / limitSeconds) * 100)
    const headroom = limitSeconds - lagSeconds
    const capContext = i18n.t('liquidation.executionQuoteSettledSBeforeBlock', {
      lagSeconds: i18n.fmt.number(lagSeconds),
      max: i18n.fmt.number(Math.max(0, headroom)),
      limitSeconds: i18n.fmt.number(limitSeconds),
    })
    const fullContext = breachPrefix ? `${breachPrefix} · ${capContext}` : capContext

    if (lagSeconds <= limitSeconds * 0.5) {
      return {
        tone: 'live',
        label: i18n.t('liquidation.fastOfSCap', {
          usedPct: i18n.fmt.percent(usedPct, 0),
          limitSeconds: i18n.fmt.number(limitSeconds),
        }),
        context: fullContext,
      }
    }
    if (lagSeconds <= limitSeconds * 0.8) {
      return {
        tone: 'ready',
        label: i18n.t('liquidation.withinCapOfS', {
          usedPct: i18n.fmt.percent(usedPct, 0),
          limitSeconds: i18n.fmt.number(limitSeconds),
        }),
        context: fullContext,
      }
    }
    if (lagSeconds <= limitSeconds) {
      return {
        tone: 'degraded',
        label: i18n.t('liquidation.nearCutoffOfS', {
          usedPct: i18n.fmt.percent(usedPct, 0),
          limitSeconds: i18n.fmt.number(limitSeconds),
        }),
        context: fullContext,
      }
    }
    return {
      tone: 'blocked',
      label: i18n.t('liquidation.sLagSCap', {
        lagSeconds: i18n.fmt.number(lagSeconds),
        limitSeconds: i18n.fmt.number(limitSeconds),
      }),
      context: i18n.t('liquidation.observedTimestampDeltaExceededTheCurrent', {
        limitSeconds: i18n.fmt.number(limitSeconds),
      }),
    }
  }
  if (lagSeconds != null) {
    return {
      tone: 'ready',
      label: i18n.t('liquidation.sOracleLag', { lagSeconds: i18n.fmt.number(lagSeconds) }),
      context:
        breachPrefix ?? i18n.t('liquidation.oracleQuotePublishedSPriorTo', { lagSeconds: i18n.fmt.number(lagSeconds) }),
    }
  }
  return {
    tone: 'unknown',
    label: i18n.t('liquidation.permissionlessExecution'),
    context: breachPrefix ?? i18n.t('liquidation.keeperSubmittedVerifiedPythMarkDirectly'),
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
  const i18n = useMessages()
  const usedPct = budgetUsedBps != null ? budgetUsedBps / 100 : Math.max(0, (lagSeconds / limitSeconds) * 100)
  const scaleMax = Math.max(limitSeconds, lagSeconds)
  const pctPos = (seconds: number): number => Math.max(1.5, Math.min(98.5, (Math.max(0, seconds) / scaleMax) * 100))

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
        <p className="font-mono text-xs font-semibold uppercase tracking-label text-content-secondary">
          {i18n.t('liquidation.liquidationOracleStalenessBudgetPletheroracleCap', {
            limitSeconds: i18n.fmt.number(limitSeconds),
          })}
        </p>
        <p className="font-mono text-xs tabular-nums text-content-primary">
          {i18n.t('liquidation.oracleLiquidate')}
          <span className="font-semibold">{i18n.t('analytics.unit.seconds', { value: i18n.fmt.number(lagSeconds) })}</span>
          <span className="text-brand-peach">
            {i18n.t('liquidation.ofLimit', { usedPct: i18n.fmt.percent(usedPct, 1) })}
          </span>
        </p>
      </div>

      <TimingGauge
        callout={i18n.t('liquidation.lagsecondsSUsedpct', {
          lagSeconds: i18n.fmt.number(lagSeconds),
          usedPct: i18n.fmt.percent(usedPct, 1),
        })}
        pin={pinPos}
        pinColor={pinBg}
        ticks={[
          { key: 'half', pos: halfPos, label: i18n.fmt.unit('seconds', Math.round(limitSeconds * 0.5)) },
          {
            key: 'warning', pos: warnPos, color: 'text-brand-yellow',
            label: i18n.fmt.unit('seconds', Math.round(limitSeconds * 0.8)),
          },
          {
            key: 'cap', pos: capPos, color: 'text-brand-orange',
            label: i18n.t('liquidation.capS', { limitSeconds: i18n.fmt.number(limitSeconds) }),
          },
        ]}
      >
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
      </TimingGauge>

      <div className="flex flex-wrap items-center justify-between gap-2 font-mono text-xs text-content-tertiary">
        <span className="tabular-nums">
          {headroom >= 0
            ? i18n.t('liquidation.sHeadroomBeforePletheroracleStalepriceRejection', { headroom: i18n.fmt.number(headroom) })
            : i18n.t('liquidation.exceededCurrentSStalenessCeilingBy', {
                limitSeconds: i18n.fmt.number(limitSeconds),
                headroom: i18n.fmt.number(Math.abs(headroom)),
              })}
        </span>
        {adverseConfidenceBps != null ? (
          <span className="tabular-nums text-content-secondary">
            {i18n.t('liquidation.adverseConfidenceShiftBps', {
              adverseConfidenceBps: i18n.fmt.decimal(adverseConfidenceBps, 2),
              state:
                adverseConfidenceMultiplierBps != null
                  ? i18n.t('liquidation.mult', {
                      adverseConfidenceMultiplierBps: i18n.fmt.decimal(adverseConfidenceMultiplierBps / 10000, 2),
                    })
                  : '',
            })}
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
  const i18n = useMessages()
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
    i18n,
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
  const entryLeverageLabel = formatLeverage(i18n, position.entryLeverageX100)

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
              <p className="font-mono text-xs font-semibold uppercase tracking-kicker text-brand-detail">
                {i18n.t('liquidation.liquidationExecutionTiming')}
              </p>
              <span className="border border-brand-border/35 bg-app-bg px-2 py-0.5 font-mono text-xs text-content-secondary">
                {batch?.isBatch
                  ? i18n.t('liquidation.batchOf', {
                      batchIndex: i18n.fmt.number((batch.batchIndex ?? 0) + 1),
                      totalItems: i18n.fmt.number(batch.totalItems),
                    })
                  : i18n.t('analytics.permissionless')}
              </span>
              {side ? (
                <span
                  className={`font-mono text-xs font-semibold uppercase ${
                    side === 'long'
                      ? 'text-chart-blue'
                      : side === 'short'
                        ? 'text-chart-violet'
                        : 'text-content-tertiary'
                  }`}
                >
                  {i18n.code(side)}
                </span>
              ) : null}
              {breachCount != null && breachCount > 0 ? (
                <span
                  className={`border px-1.5 py-0.5 font-mono text-2xs font-semibold uppercase ${
                    breachCount === 1
                      ? 'border-positive/40 bg-positive/10 text-positive'
                      : 'border-brand-yellow/45 bg-brand-yellow/10 text-brand-yellow'
                  }`}
                >
                  {breachCount === 1
                    ? i18n.t('liquidation.period1stBreachTick')
                    : i18n.t('liquidation.breachTicks', { breachCount: breachCount })}
                </span>
              ) : null}
            </div>
            <h2 id="liquidation-timing-title" className="text-base font-semibold text-content-primary">
              {hasFirstBreach
                ? i18n.t('liquidation.firstBreachMarkExecutionMarkLiquidated')
                : i18n.t('liquidation.positionOpenedOracleMarkPublishedLiquidated')}
            </h2>
            {badge.context ? <p className="text-xs text-content-secondary">{badge.context}</p> : null}
          </div>

          <div className="flex flex-wrap items-center gap-2">
            {breachToLiqSecs != null ? (
              <span className="border border-brand-border/35 bg-app-bg px-2.5 py-1 font-mono text-xs font-semibold tabular-nums text-content-primary">
                {i18n.rich('liquidation.reaction', {
                  breachToLiqSecs: i18n.fmt.formatDurationCompact(breachToLiqSecs),
                  state:
                    breachToExecSecs != null ? (
                      <span className="font-normal text-content-secondary">
                        {' '}
                        ·{' '}
                        {isSameBreachUpdate
                          ? i18n.t('liquidation.sameTick')
                          : i18n.t('liquidation.sToMark', { breachToExecSecs: i18n.fmt.number(breachToExecSecs) })}
                      </span>
                    ) : null,
                })}
              </span>
            ) : timing.holdDurationSeconds != null ? (
              <span className="border border-brand-border/35 bg-app-bg px-2.5 py-1 font-mono text-xs font-semibold tabular-nums text-content-primary">
                {i18n.rich('liquidation.held', {
                  holdDurationSeconds: i18n.fmt.formatDurationCompact(timing.holdDurationSeconds),
                  state:
                    timing.holdBlocks != null ? (
                      <span className="font-normal text-content-secondary">
                        {i18n.t('liquidation.holdblocksBlk', { holdBlocks: i18n.fmt.number(timing.holdBlocks) })}
                      </span>
                    ) : null,
                })}
              </span>
            ) : null}
            <StatusPill tone={badge.tone} label={badge.label} />
          </div>
        </div>

        {/* 3-Stage Connected Timeline */}
        <div className="grid gap-3 xl:grid-cols-[minmax(0,1fr)_auto_minmax(0,1fr)_auto_minmax(0,1fr)] xl:items-stretch">
          {/* Stage 1: Became Liquidatable (First Breach Oracle Update) — falls back to Position Opened */}
          {hasFirstBreach ? (
            <div className="flex min-w-0 flex-col justify-between border border-brand-peach/35 bg-app-bg/60 p-4">
              <div>
                <div className="flex flex-wrap items-center justify-between gap-x-2 gap-y-1">
                  <div className="flex min-w-0 items-center gap-2">
                    <span className="inline-flex h-5 w-5 shrink-0 items-center justify-center border border-brand-peach/50 bg-brand-peach/15 font-mono text-2xs font-bold text-brand-peach">
                      1
                    </span>
                    <p className="wrap-anywhere font-mono text-xs font-semibold uppercase tracking-label text-content-secondary">
                      {i18n.t('liquidation.becameLiquidatable')}
                    </p>
                  </div>
                  <span className="shrink-0 whitespace-nowrap border border-brand-peach/40 bg-brand-peach/10 px-1.5 py-0.5 font-mono text-2xs uppercase text-brand-peach">
                    {timing.firstBreachTriggerKind === 'adverse_confidence'
                      ? i18n.t('liquidation.adverseConf')
                      : i18n.t('liquidation.period1stBreach')}
                  </span>
                </div>
                <p className="mt-2 font-mono text-xs font-semibold tabular-nums text-content-primary">
                  {breachMax
                    ? breachMin && breachMin !== breachMax
                      ? i18n.t('liquidation.breachminBreachmaxUtc', {
                          breachMin: i18n.fmt.formatTimeSecondsUtc(breachMin),
                          breachMax: i18n.fmt.formatTimeSecondsUtc(breachMax),
                        })
                      : i18n.fmt.formatUtcWithSeconds(breachMax)
                    : i18n.t('analytics.notRecorded')}
                </p>
              </div>
              <div className="mt-2.5 space-y-1 border-t border-brand-border/15 pt-2 font-mono text-xs text-content-tertiary">
                <div className="flex flex-wrap items-center justify-between gap-x-2 gap-y-1">
                  <span className="whitespace-nowrap">{i18n.t('liquidation.breachMark')}</span>
                  <span className="whitespace-nowrap tabular-nums">
                    {timing.firstBreachBasketPrice ? (
                      <OraclePriceLink updateId={timing.firstBreachOracleUpdateId} className="font-semibold">
                        {i18n.fmt.formatPrice(timing.firstBreachBasketPrice)} PLXY
                        {isConcreteOracleUpdateId(timing.firstBreachOracleUpdateId) ? ' →' : ''}
                      </OraclePriceLink>
                    ) : (
                      <span className="text-content-secondary">—</span>
                    )}
                  </span>
                </div>
                <div className="flex flex-wrap items-center justify-between gap-x-2 gap-y-1">
                  <span className="whitespace-nowrap">{i18n.t('liquidation.liqThreshold')}</span>
                  <span className="whitespace-nowrap tabular-nums text-content-secondary">
                    {position.liquidationThresholdPrice
                      ? `${i18n.fmt.formatPrice(position.liquidationThresholdPrice)} PLXY`
                      : '—'}
                  </span>
                </div>
                {timing.priorSolventBasketPrice ? (
                  <div className="flex flex-wrap items-center justify-between gap-x-2 gap-y-1">
                    <span className="whitespace-nowrap">{i18n.t('liquidation.priorSolvent')}</span>
                    <span className="whitespace-nowrap tabular-nums">
                      <OraclePriceLink updateId={timing.priorSolventOracleUpdateId} className="text-positive">
                        {i18n.fmt.formatPrice(timing.priorSolventBasketPrice)}
                        {priorSolventDeltaSec != null
                          ? i18n.t('liquidation.priorsolventdeltasecS', {
                              priorSolventDeltaSec: i18n.fmt.number(priorSolventDeltaSec),
                            })
                          : ''}
                      </OraclePriceLink>
                    </span>
                  </div>
                ) : null}
              </div>
            </div>
          ) : (
            <div className="flex min-w-0 flex-col justify-between border border-brand-border/25 bg-app-bg/60 p-4">
              <div>
                <div className="flex flex-wrap items-center justify-between gap-x-2 gap-y-1">
                  <div className="flex min-w-0 items-center gap-2">
                    <span className="inline-flex h-5 w-5 shrink-0 items-center justify-center border border-brand-peach/50 bg-brand-peach/15 font-mono text-2xs font-bold text-brand-peach">
                      1
                    </span>
                    <p className="wrap-anywhere font-mono text-xs font-semibold uppercase tracking-label text-content-secondary">
                      {i18n.t('liquidation.positionOpened')}
                    </p>
                  </div>
                  {entryLeverageLabel ? (
                    <span className="shrink-0 whitespace-nowrap border border-brand-border/35 bg-app-bg px-1.5 py-0.5 font-mono text-2xs tabular-nums text-content-secondary">
                      {entryLeverageLabel}
                    </span>
                  ) : null}
                </div>
                <p className="mt-2 font-mono text-xs font-semibold tabular-nums text-content-primary">
                  {timing.positionOpenedAt
                    ? i18n.fmt.formatUtcWithSeconds(timing.positionOpenedAt)
                    : i18n.t('liquidation.openNotIndexed')}
                </p>
              </div>
              <div className="mt-2.5 space-y-1 border-t border-brand-border/15 pt-2 font-mono text-xs text-content-tertiary">
                <div className="flex flex-wrap items-center justify-between gap-x-2 gap-y-1">
                  <span>{i18n.t('analytics.block2')}</span>
                  <span className="whitespace-nowrap tabular-nums text-content-secondary">
                    {formatBlock(i18n, timing.positionOpenBlock) ?? '—'}
                  </span>
                </div>
                <div className="flex flex-wrap items-center justify-between gap-x-2 gap-y-1">
                  <span className="whitespace-nowrap">{i18n.t('liquidation.entryMark')}</span>
                  <span className="whitespace-nowrap tabular-nums text-content-secondary">
                    {position.entryPrice ? `${i18n.fmt.formatPrice(position.entryPrice)} PLXY` : '—'}
                  </span>
                </div>
                {timing.positionOpenTxHash ? (
                  <div className="flex flex-wrap items-center justify-between gap-x-2 gap-y-1">
                    <span className="whitespace-nowrap">{i18n.t('liquidation.origin')}</span>
                    <div className="inline-flex items-center gap-1 whitespace-nowrap">
                      <Link
                        to={`/tx/${timing.positionOpenTxHash.toLowerCase()}`}
                        className="text-brand-peach hover:underline"
                        title={timing.positionOpenTxHash}
                      >
                        {timing.positionOpenOrderId
                          ? i18n.t('analytics.orderPositionopenorderid', {
                              positionOpenOrderId: timing.positionOpenOrderId,
                            })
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
          <div className="flex flex-row items-center justify-center gap-2 xl:flex-col xl:px-1">
            <span className="hidden h-px w-4 bg-brand-border/40 xl:block" aria-hidden="true" />
            {hasFirstBreach ? (
              <div className="flex flex-col items-center text-center">
                <span
                  className={`border px-2 py-0.5 font-mono text-xs font-semibold tabular-nums ${breachConnectorTone}`}
                >
                  {isSameBreachUpdate ? i18n.t('analytics.period0s') : formatSignedDelta(i18n, breachToExecSecs)}
                </span>
                <span className="mt-1 whitespace-nowrap font-mono text-2xs uppercase tracking-label text-content-tertiary">
                  {isSameBreachUpdate ? i18n.t('liquidation.sameUpdate') : i18n.t('liquidation.breachExec')}
                </span>
                {breachCount != null && breachCount > 0 ? (
                  <span className="whitespace-nowrap font-mono text-2xs tabular-nums text-content-tertiary">
                    {breachCount === 1
                      ? i18n.t('liquidation.period1stBreachTick')
                      : i18n.t('liquidation.breachTicks', { breachCount: breachCount })}
                  </span>
                ) : null}
              </div>
            ) : (
              <div className="flex flex-col items-center text-center">
                <span className="border border-brand-border/40 bg-app-bg px-2 py-0.5 font-mono text-xs font-semibold tabular-nums text-content-primary">
                  {timing.holdDurationSeconds != null
                    ? i18n.fmt.formatDurationCompact(timing.holdDurationSeconds)
                    : '—'}
                </span>
                <span className="mt-1 whitespace-nowrap font-mono text-2xs uppercase tracking-label text-content-tertiary">
                  {i18n.t('liquidation.positionHeld')}
                </span>
                {timing.holdBlocks != null ? (
                  <span className="whitespace-nowrap font-mono text-2xs tabular-nums text-content-tertiary">
                    {i18n.t('liquidation.holdblocksBlk2', { holdBlocks: i18n.fmt.number(timing.holdBlocks) })}
                  </span>
                ) : null}
              </div>
            )}
            <span className="hidden h-px w-4 bg-brand-border/40 xl:block" aria-hidden="true" />
          </div>

          {/* Stage 2: Execution Mark Published */}
          <div className="flex min-w-0 flex-col justify-between border border-brand-border/25 bg-app-bg/60 p-4">
            <div>
              <div className="flex flex-wrap items-center justify-between gap-x-2 gap-y-1">
                <div className="flex min-w-0 items-center gap-2">
                  <span className="inline-flex h-5 w-5 shrink-0 items-center justify-center border border-brand-yellow/50 bg-brand-yellow/15 font-mono text-2xs font-bold text-brand-yellow">
                    2
                  </span>
                  <p className="wrap-anywhere font-mono text-xs font-semibold uppercase tracking-label text-content-secondary">
                    {hasFirstBreach
                      ? i18n.t('liquidation.executionMarkPublished')
                      : i18n.t('liquidation.oracleMarkPublished')}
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
                  {timing.oracleSpreadSeconds != null
                    ? i18n.t('analytics.unit.seconds', { value: i18n.fmt.number(timing.oracleSpreadSeconds) })
                    : '—'}
                </span>
              </div>
              <div className="flex flex-wrap items-center justify-between gap-x-2 gap-y-1">
                <span className="whitespace-nowrap">{i18n.t('liquidation.basketMark')}</span>
                <span className="whitespace-nowrap tabular-nums">
                  {timing.oracleBasketPrice ? (
                    <OraclePriceLink updateId={effectiveOracleId} className="font-semibold">
                      {i18n.fmt.formatPrice(timing.oracleBasketPrice)} PLXY
                      {isConcreteOracleUpdateId(effectiveOracleId) ? ' →' : ''}
                    </OraclePriceLink>
                  ) : (
                    <span className="text-content-secondary">—</span>
                  )}
                </span>
              </div>
              {timing.adverseConfidenceBps != null ? (
                <div className="flex flex-wrap items-center justify-between gap-x-2 gap-y-1">
                  <span className="whitespace-nowrap">{i18n.t('liquidation.adverseConf')}</span>
                  <span className="whitespace-nowrap tabular-nums text-content-secondary">
                    {i18n.t('liquidation.adverseconfidencebpsBps', {
                      adverseConfidenceBps: i18n.fmt.decimal(timing.adverseConfidenceBps, 2),
                    })}
                  </span>
                </div>
              ) : null}
            </div>
          </div>

          {/* Connector 2 → 3 */}
          <div className="flex flex-row items-center justify-center gap-2 xl:flex-col xl:px-1">
            <span className="hidden h-px w-4 bg-brand-border/40 xl:block" aria-hidden="true" />
            <div className="flex flex-col items-center text-center">
              <span className={`border px-2 py-0.5 font-mono text-xs font-semibold tabular-nums ${lagBadgeTone}`}>
                {formatSignedDelta(i18n, lagSeconds)}
              </span>
              <span className="mt-1 whitespace-nowrap font-mono text-2xs uppercase tracking-label text-content-tertiary">
                {i18n.t('liquidation.oracleLiquidate2')}
              </span>
              {stalenessLimit != null ? (
                <span className="whitespace-nowrap font-mono text-2xs tabular-nums text-content-tertiary">
                  {i18n.t('liquidation.capStalenesslimitS', { stalenessLimit: i18n.fmt.number(stalenessLimit) })}
                </span>
              ) : null}
            </div>
            <span className="hidden h-px w-4 bg-brand-border/40 xl:block" aria-hidden="true" />
          </div>

          {/* Stage 3: Liquidated On-Chain */}
          <div className="flex min-w-0 flex-col justify-between border border-brand-orange/30 bg-brand-orange/5 p-4">
            <div>
              <div className="flex flex-wrap items-center justify-between gap-x-2 gap-y-1">
                <div className="flex min-w-0 items-center gap-2">
                  <span className="inline-flex h-5 w-5 shrink-0 items-center justify-center border border-brand-orange/55 bg-brand-orange/20 font-mono text-2xs font-bold text-brand-orange">
                    3
                  </span>
                  <p className="wrap-anywhere font-mono text-xs font-semibold uppercase tracking-label text-content-secondary">
                    {i18n.t('liquidation.liquidatedOnChain')}
                  </p>
                </div>
                <span className="shrink-0 whitespace-nowrap font-mono text-2xs uppercase text-brand-orange">
                  {batch?.result ? i18n.code(batch.result) : i18n.t('analytics.liquidated')}
                </span>
              </div>
              <p className="mt-2 font-mono text-xs font-semibold tabular-nums text-content-primary">
                {i18n.fmt.formatUtcWithSeconds(occurredAt)}
              </p>
            </div>
            <div className="mt-2.5 space-y-1 border-t border-brand-border/15 pt-2 font-mono text-xs text-content-tertiary">
              <div className="flex flex-wrap items-center justify-between gap-x-2 gap-y-1">
                <span>{i18n.t('analytics.block2')}</span>
                <span className="whitespace-nowrap tabular-nums text-content-secondary">
                  {formatBlock(i18n, blockNumber) ?? '—'}
                </span>
              </div>
              <div className="flex flex-wrap items-center justify-between gap-x-2 gap-y-1">
                <span className="whitespace-nowrap">{i18n.t('analytics.keeper')}</span>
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
              <div className="flex flex-wrap items-center justify-between gap-x-2 gap-y-1">
                <span className="whitespace-nowrap">{i18n.t('liquidation.liqMark')}</span>
                <span className="whitespace-nowrap tabular-nums text-content-secondary">
                  {executionPrice ? i18n.fmt.formatPrice(executionPrice) : '—'}
                  {position.priceMoveBps != null ? (
                    <span className={`ml-1 ${position.priceMoveBps < 0 ? 'text-brand-orange' : 'text-positive'}`}>
                      ({formatSignedBps(i18n, position.priceMoveBps)})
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
            <div className="flex flex-wrap items-center justify-between gap-2 font-mono text-xs">
              <div className="flex flex-wrap items-center gap-4">
                <span className="text-brand-yellow">
                  {i18n.t('liquidation.firstBreachExecutionMark', {
                    breachToExecSecs: formatSignedDelta(i18n, breachToExecSecs),
                    breachToExecPct: i18n.fmt.percent(breachToExecPct, 0),
                  })}
                </span>
                <span className="text-brand-orange">
                  {i18n.t('liquidation.executionMarkOnChain', {
                    lagSeconds: formatSignedDelta(i18n, lagSeconds),
                    execToLiqPct: i18n.fmt.percent(execToLiqPct, 0),
                  })}
                </span>
              </div>
              {breachToLiqSecs != null ? (
                <span className="text-content-tertiary">
                  {i18n.t('liquidation.totalReactionS', { breachToLiqSecs: i18n.fmt.number(breachToLiqSecs) })}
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
            <div className="flex flex-wrap items-center justify-between gap-2 font-mono text-xs">
              <div className="flex flex-wrap items-center gap-4">
                <span className="text-brand-yellow">
                  {i18n.t('liquidation.publishRelayIngest', {
                    pubToFetch: formatSignedDelta(i18n, pubToFetch),
                    pubToFetchPct: i18n.fmt.percent(pubToFetchPct, 0),
                  })}
                </span>
                <span className="text-brand-peach">
                  {i18n.t('liquidation.relayIngestBlockInclusion', {
                    fetchToLiq: formatSignedDelta(i18n, fetchToLiq),
                    fetchToLiqPct: i18n.fmt.percent(fetchToLiqPct, 0),
                  })}
                </span>
              </div>
              <span className="text-content-tertiary">
                {isSameBreachUpdate
                  ? i18n.t('liquidation.liquidatedOnTheFirstBreachingOracleUpdate')
                  : i18n.t('liquidation.period1sOnChainTimestampResolution')}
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
