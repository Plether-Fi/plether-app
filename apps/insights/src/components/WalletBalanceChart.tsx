import { ChartAmountTick } from './ChartAmountTick'
import { type Messages, useMessages } from '../i18n/wallet'
import { useId, useMemo, useState } from 'react'
import {
  buildCumulativePnlSeries,
  sliceBalanceHistory,
  type AccountActivityRecord,
  type BalanceHistoryPoint,
  type BalanceTimeframe,
} from '../api/wallets'
import { chartInspection } from './chartInspection'
import { useContainerWidth } from '../hooks/useContainerWidth'
import { ChartTimeAxis } from './ChartTimeAxis'
import { EmptyState, LoadingState, Panel, Pnl } from './ui'
import { SlidingGroup } from './SlidingGroup'

interface WalletBalanceChartProps {
  points: BalanceHistoryPoint[]
  activity?: AccountActivityRecord[]
  observedAt?: string | null
  releaseVersion?: string | null
  loading?: boolean
  awaitingDeploy?: boolean
}

type ChartMode = 'balance' | 'pnl'

function getTimeframes(i18n: Messages): { id: BalanceTimeframe; label: string }[] {
  return [
    { id: '7d', label: i18n.t('analytics.period7d') },
    { id: '30d', label: i18n.t('analytics.period30d') },
    { id: '90d', label: i18n.t('wallet.period90d') },
    { id: 'all', label: i18n.t('wallet.all') },
  ]
}

const DEFAULT_CHART_WIDTH = 1120
const CHART_HEIGHT = 276
const PAD_LEFT = 12
const PAD_RIGHT = 88
const PAD_TOP = 18
const PAD_BOTTOM = 34

function parseAssetUnits(raw: string): number {
  const numeric = Number(raw)
  return Number.isFinite(numeric) ? numeric / 1_000_000 : 0
}

function formatDeltaSummary(
  i18n: Messages,
  startAssets: bigint,
  endAssets: bigint,
): {
  deltaText: string
  pctText: string | null
  positive: boolean
  negative: boolean
} {
  const delta = endAssets - startAssets
  const deltaText = i18n.fmt.formatSignedAssets(delta.toString())
  let pctText: string | null = null
  if (startAssets > 0n) {
    const pct = (Number(delta) / Number(startAssets)) * 100
    if (Number.isFinite(pct)) {
      pctText = `${pct >= 0 ? '+' : ''}${i18n.fmt.percent(pct, 2)}`
    }
  }
  return {
    deltaText,
    pctText,
    positive: delta > 0n,
    negative: delta < 0n,
  }
}

function buildStepAfterPath(coords: { x: number; y: number }[]): string {
  if (coords.length === 0) return ''
  let path = `M${coords[0].x.toFixed(2)},${coords[0].y.toFixed(2)}`
  for (let i = 1; i < coords.length; i += 1) {
    path += ` H${coords[i].x.toFixed(2)} V${coords[i].y.toFixed(2)}`
  }
  return path
}

const balanceStroke = 'var(--color-chart-accent)'

function markerFill(pt: BalanceHistoryPoint): string {
  if (pt.eventType === 'Deposit') return 'var(--color-chart-blue)'
  if (pt.eventType === 'Withdraw') return 'var(--color-chart-violet)'
  if (pt.eventType === 'Liquidated') return 'var(--color-negative)'
  return balanceStroke
}

// Each dot represents one fill. Only the line encodes cumulative P&L.
function fillColor(trade: number) {
  if (trade === 0) return 'var(--color-neutral-info)'
  return trade > 0 ? 'var(--color-positive-dark)' : 'var(--color-negative)'
}

export function WalletBalanceChart({
  points,
  activity = [],
  observedAt,
  releaseVersion,
  loading = false,
  awaitingDeploy = false,
}: WalletBalanceChartProps) {
  const i18n = useMessages()
  const [mode, setMode] = useState<ChartMode>('balance')
  const [timeframe, setTimeframe] = useState<BalanceTimeframe>('30d')
  const [hoveredIndex, setHoveredIndex] = useState<number | null>(null)
  const gradientId = useId().replace(/:/g, '')
  const [chartBoxRef, measuredWidth] = useContainerWidth(DEFAULT_CHART_WIDTH)
  const chartWidth = Math.max(260, measuredWidth)

  const nowUnix = useMemo(() => {
    if (observedAt) {
      const parsed = Date.parse(observedAt)
      if (Number.isFinite(parsed)) return Math.floor(parsed / 1000)
    }
    return undefined
  }, [observedAt])

  const balanceSeries = useMemo(
    () => sliceBalanceHistory(points, timeframe, nowUnix),
    [points, timeframe, nowUnix],
  )

  const pnlSeries = useMemo(
    () => buildCumulativePnlSeries(activity, timeframe, nowUnix),
    [activity, timeframe, nowUnix],
  )

  const balanceGeometry = useMemo(() => {
    if (balanceSeries.length === 0) return null
    const values = balanceSeries.map((pt) => parseAssetUnits(pt.balanceAssets))
    const rawMin = Math.min(...values)
    const rawMax = Math.max(...values)
    const span = rawMax - rawMin
    const yPad = span === 0 ? Math.max(rawMax * 0.08, 10) : span * 0.1
    const minVal = Math.max(0, rawMin - yPad)
    const maxVal = rawMax + yPad
    const rangeVal = Math.max(maxVal - minVal, 1)

    const minTs = balanceSeries[0].timestamp
    const maxTs = balanceSeries[balanceSeries.length - 1].timestamp
    const tsSpan = maxTs - minTs

    const plotW = chartWidth - PAD_LEFT - PAD_RIGHT
    const plotH = CHART_HEIGHT - PAD_TOP - PAD_BOTTOM

    const coords = balanceSeries.map((pt, idx) => {
      const val = values[idx]
      const xRatio = tsSpan === 0 ? 0.5 : (pt.timestamp - minTs) / tsSpan
      const x = PAD_LEFT + xRatio * plotW
      const y = PAD_TOP + (1 - (val - minVal) / rangeVal) * plotH
      const prevAssets = idx > 0 ? BigInt(balanceSeries[idx - 1].balanceAssets) : null
      const stepDeltaAssets =
        prevAssets !== null ? (BigInt(pt.balanceAssets) - prevAssets).toString() : null
      return { x, y, pt, val, stepDeltaAssets }
    })

    const linePath = buildStepAfterPath(coords)
    const baselineY = PAD_TOP + plotH
    const areaPath =
      coords.length >= 2
        ? `${linePath} L${coords[coords.length - 1].x.toFixed(2)},${baselineY.toFixed(2)} L${coords[0].x.toFixed(2)},${baselineY.toFixed(2)} Z`
        : ''

    const startRefY = coords[0].y

    const yTicks = [0, 0.25, 0.5, 0.75, 1].map((t) => {
      const val = minVal + (1 - t) * rangeVal
      const y = PAD_TOP + t * plotH
      return { y, rawAssets: String(Math.round(val * 1_000_000)) }
    })

    const startBig = BigInt(balanceSeries[0].balanceAssets)
    const endBig = BigInt(balanceSeries[balanceSeries.length - 1].balanceAssets)
    const minBig = balanceSeries.reduce(
      (acc, pt) => (BigInt(pt.balanceAssets) < acc ? BigInt(pt.balanceAssets) : acc),
      startBig,
    )
    const maxBig = balanceSeries.reduce(
      (acc, pt) => (BigInt(pt.balanceAssets) > acc ? BigInt(pt.balanceAssets) : acc),
      startBig,
    )

    return {
      coords,
      linePath,
      areaPath,
      startRefY,
      yTicks,
      minTs,
      maxTs,
      plotRight: chartWidth - PAD_RIGHT,
      plotBottom: PAD_TOP + plotH,
      delta: formatDeltaSummary(i18n, startBig, endBig),
      startAssets: balanceSeries[0].balanceAssets,
      endAssets: balanceSeries[balanceSeries.length - 1].balanceAssets,
      minAssets: minBig.toString(),
      maxAssets: maxBig.toString(),
    }
  }, [i18n, balanceSeries, chartWidth])

  const pnlGeometry = useMemo(() => {
    if (pnlSeries.points.length === 0) return null
    const cumValues = pnlSeries.points.map((pt) => parseAssetUnits(pt.cumulativePnlAssets))
    const tradeValues = pnlSeries.points.map((pt) => parseAssetUnits(pt.tradePnlAssets))
    const rawMin = Math.min(0, ...cumValues)
    const rawMax = Math.max(0, ...cumValues)
    const span = rawMax - rawMin
    const yPad = span === 0 ? Math.max(Math.abs(rawMax) * 0.15, 25) : span * 0.14
    const minVal = rawMin - yPad
    const maxVal = rawMax + yPad
    const rangeVal = Math.max(maxVal - minVal, 1)

    const minTs = pnlSeries.points[0].timestamp
    const maxTs = pnlSeries.points[pnlSeries.points.length - 1].timestamp
    const tsSpan = maxTs - minTs

    const plotW = chartWidth - PAD_LEFT - PAD_RIGHT
    const plotH = CHART_HEIGHT - PAD_TOP - PAD_BOTTOM
    const zeroY = PAD_TOP + (1 - (0 - minVal) / rangeVal) * plotH
    const maxAbsTrade = Math.max(...tradeValues.map((v) => Math.abs(v)), 1)
    const maxBarHeight = plotH * 0.34

    const coords = pnlSeries.points.map((pt, idx) => {
      const cumVal = cumValues[idx]
      const tradeVal = tradeValues[idx]
      const xRatio = tsSpan === 0 ? 0.5 : (pt.timestamp - minTs) / tsSpan
      const x = PAD_LEFT + xRatio * plotW
      const y = PAD_TOP + (1 - (cumVal - minVal) / rangeVal) * plotH
      const rawBarH = (Math.abs(tradeVal) / maxAbsTrade) * maxBarHeight
      const barH = tradeVal === 0 ? 0 : Math.max(rawBarH, 4)
      const barY = tradeVal >= 0 ? Math.max(PAD_TOP, zeroY - barH) : zeroY
      const clampedBarH =
        tradeVal >= 0 ? zeroY - barY : Math.min(PAD_TOP + plotH - zeroY, barH)
      return { x, y, pt, cumVal, tradeVal, barY, barH: clampedBarH }
    })

    const linePath = buildStepAfterPath(coords)
    const areaPath =
      coords.length >= 2
        ? `${linePath} L${coords[coords.length - 1].x.toFixed(2)},${zeroY.toFixed(2)} L${coords[0].x.toFixed(2)},${zeroY.toFixed(2)} Z`
        : ''

    const yTicks = [0, 0.25, 0.5, 0.75, 1].map((t) => {
      const val = minVal + (1 - t) * rangeVal
      const y = PAD_TOP + t * plotH
      return { y, rawAssets: String(Math.round(val * 1_000_000)) }
    })

    const totalBig = BigInt(pnlSeries.totalPnlAssets)
    const totalDecided = pnlSeries.wins + pnlSeries.losses
    const winRatePct = totalDecided > 0 ? i18n.fmt.percent((pnlSeries.wins / totalDecided) * 100, 1) : null

    return {
      coords,
      linePath,
      areaPath,
      zeroY,
      yTicks,
      minTs,
      maxTs,
      plotRight: chartWidth - PAD_RIGHT,
      plotBottom: PAD_TOP + plotH,
      positive: totalBig > 0n,
      negative: totalBig < 0n,
      winRatePct,
    }
  }, [i18n, pnlSeries, chartWidth])

  const count = (mode === 'balance' ? balanceGeometry : pnlGeometry)?.coords.length ?? 0
  const inspecting = hoveredIndex !== null && hoveredIndex < count
  const index = inspecting ? hoveredIndex : count - 1
  const balancePoint = mode === 'balance' ? balanceGeometry?.coords[index] : null
  const pnlPoint = mode === 'pnl' ? pnlGeometry?.coords[index] : null
  const activeBalancePoint = inspecting ? balancePoint : null
  const activePnlPoint = inspecting ? pnlPoint : null

  const hasPnlOption = activity.length > 0 || pnlSeries.points.length > 0

  return (
    <Panel className="overflow-hidden">
      <div className="flex flex-col justify-between gap-3 border-b border-brand-border/15 px-4 py-4 sm:px-5 lg:flex-row lg:items-center">
        <div>
          <div className="flex flex-wrap items-center gap-2.5">
            <h2 className="text-base font-semibold">
              {mode === 'balance' ? i18n.t('wallet.walletBalanceHistory') : i18n.t('wallet.cumulativeRealizedPnl')}
            </h2>
            {mode === 'balance' && balanceGeometry ? (
              <span
                className={`font-mono text-xs font-semibold tabular-nums ${
                  balanceGeometry.delta.positive
                    ? 'text-positive'
                    : balanceGeometry.delta.negative
                      ? 'text-brand-orange'
                      : 'text-content-secondary'
                }`}
              >
                {balanceGeometry.delta.deltaText}
                {balanceGeometry.delta.pctText ? ` (${balanceGeometry.delta.pctText})` : ''}
              </span>
            ) : null}
            {mode === 'pnl' && pnlGeometry ? (
              <span
                className={`font-mono text-xs font-semibold tabular-nums ${
                  pnlGeometry.positive
                    ? 'text-positive'
                    : pnlGeometry.negative
                      ? 'text-brand-orange'
                      : 'text-content-secondary'
                }`}
              >
                {i18n.fmt.formatSignedAssets(pnlSeries.totalPnlAssets)}
              </span>
            ) : null}
          </div>

          <p className="mt-0.5 text-xs text-content-tertiary">
            {mode === 'balance' ? (
              activeBalancePoint ? (
                <>
                  <span className="font-mono text-content-primary">
                    {i18n.fmt.formatAssets(activeBalancePoint.pt.balanceAssets)}
                  </span>
                  {activeBalancePoint.stepDeltaAssets && activeBalancePoint.stepDeltaAssets !== '0' ? (
                    <span
                      className={`font-mono ${
                        activeBalancePoint.stepDeltaAssets.startsWith('-')
                          ? 'text-brand-orange'
                          : 'text-positive'
                      }`}
                    >
                      {' '}
                      ({i18n.fmt.formatSignedAssets(activeBalancePoint.stepDeltaAssets)})
                    </span>
                  ) : null}
                  {activeBalancePoint.pt.netEquityAssets && activeBalancePoint.pt.netEquityAssets !== '0' ? (
                    <span>
                      {i18n.t('wallet.netEquity')}
                      <span className="font-mono text-content-primary">
                        {i18n.fmt.formatAssets(activeBalancePoint.pt.netEquityAssets)}
                      </span>
                    </span>
                  ) : null}
                  <span>
                    {' '}
                    · {i18n.activity(activeBalancePoint.pt.eventType)} ·{' '}
                    {i18n.fmt.formatUtc(activeBalancePoint.pt.occurredAt)}
                  </span>
                </>
              ) : balanceGeometry ? (
                <>
                  {i18n.rich('wallet.startLatestRange', {
                    value: (
                      <span className="font-mono text-content-secondary">
                        {i18n.fmt.formatCompactAssets(balanceGeometry.startAssets)}
                      </span>
                    ),
                    value2: (
                      <span className="font-mono text-content-primary">
                        {i18n.fmt.formatCompactAssets(balanceGeometry.endAssets)}
                      </span>
                    ),
                    value3: (
                      <span className="font-mono text-content-secondary">
                        {i18n.fmt.formatCompactAssets(balanceGeometry.minAssets)} –{' '}
                        {i18n.fmt.formatCompactAssets(balanceGeometry.maxAssets)}
                      </span>
                    ),
                  })}
                  <span className="font-mono text-content-secondary">
                    {i18n.t('wallet.countPts', { count: balanceGeometry.coords.length })}
                  </span>
                </>
              ) : (
                i18n.t('wallet.canonicalSettlementTraderClaimBalanceOver')
              )
            ) : activePnlPoint ? (
              <>
                {i18n.rich('wallet.cumFill', {
                  value: (
                    <span className="font-mono text-content-primary">
                      {i18n.fmt.formatSignedAssets(activePnlPoint.pt.cumulativePnlAssets)}
                    </span>
                  ),
                })}
                <Pnl value={activePnlPoint.pt.tradePnlAssets} className="font-mono" /> ·{' '}
                {i18n.activity(activePnlPoint.pt.activityType)}
                {activePnlPoint.pt.side ? ` ${i18n.code(activePnlPoint.pt.side.toUpperCase())}` : ''} ·{' '}
                {i18n.fmt.formatUtc(activePnlPoint.pt.occurredAt)}
              </>
            ) : pnlGeometry ? (
              <>
                {i18n.rich('wallet.winRate', {
                  value: (
                    <span className="font-mono text-content-primary">
                      {i18n.t('wallet.wL', {
                        wins: pnlSeries.wins,
                        losses: pnlSeries.losses,
                        state: pnlGeometry.winRatePct ? ` (${pnlGeometry.winRatePct})` : '',
                      })}
                    </span>
                  ),
                  state: pnlSeries.bestPnlAssets ? (
                    <>
                      {i18n.t('wallet.best')}
                      <Pnl value={pnlSeries.bestPnlAssets} className="font-mono" />
                    </>
                  ) : null,
                  state2: pnlSeries.worstPnlAssets ? (
                    <>
                      {i18n.t('wallet.worst')}
                      <Pnl value={pnlSeries.worstPnlAssets} className="font-mono" />
                    </>
                  ) : null,
                })}
                <span className="font-mono text-content-secondary">
                  {i18n.t('wallet.closes', { count: pnlSeries.points.length })}
                </span>
              </>
            ) : (
              i18n.t('wallet.directionalRealizedPnlAcrossClosedPositions')
            )}
          </p>
        </div>

        <div className="flex flex-wrap items-center gap-2">
          {hasPnlOption ? (
            <SlidingGroup
              indicatorClassName="bg-surface-raised"
              role="group"
              aria-label={i18n.t('wallet.chartMetricMode')}
              className="inline-flex max-w-full border border-brand-border/30 bg-app-bg p-0.5"
            >
              <button
                type="button"
                aria-pressed={mode === 'balance'}
                onClick={() => {
                  setMode('balance')
                  setHoveredIndex(null)
                }}
                className={`min-h-touch cursor-pointer px-2.5 py-1 text-xs lg:min-h-control font-semibold transition-colors ${
                  mode === 'balance'
                    ? 'text-content-primary'
                    : 'text-content-secondary hover:text-content-primary'
                }`}
              >
                {i18n.t('wallet.balance')}
              </button>
              <button
                type="button"
                aria-pressed={mode === 'pnl'}
                onClick={() => {
                  setMode('pnl')
                  setHoveredIndex(null)
                }}
                className={`min-h-touch cursor-pointer px-2.5 py-1 text-xs lg:min-h-control font-semibold transition-colors ${
                  mode === 'pnl'
                    ? 'text-content-primary'
                    : 'text-content-secondary hover:text-content-primary'
                }`}
              >
                {i18n.t('wallet.cumulativePnl')}
              </button>
            </SlidingGroup>
          ) : null}

          <SlidingGroup
            indicatorClassName="selected-control"
            role="group"
            aria-label={i18n.t('wallet.balanceChartTimeframe')}
            className="inline-flex max-w-full border border-brand-border/30 bg-app-bg p-0.5"
          >
            {getTimeframes(i18n).map((tf) => {
              const active = timeframe === tf.id
              return (
                <button
                  key={tf.id}
                  type="button"
                  aria-pressed={active}
                  onClick={() => {
                    setTimeframe(tf.id)
                    setHoveredIndex(null)
                  }}
                  className={`min-h-touch min-w-touch cursor-pointer px-2 py-1 font-mono xs:px-3 lg:min-h-control lg:min-w-control text-xs font-semibold transition-colors ${
                    active
                      ? 'text-brand-peach'
                      : 'text-content-secondary hover:text-content-primary'
                  }`}
                >
                  {tf.label}
                </button>
              )
            })}
          </SlidingGroup>
        </div>
      </div>

      {loading ? (
        <div className="p-5">
          <LoadingState rows={3} />
        </div>
      ) : mode === 'balance' ? (
        balanceGeometry && balancePoint ? (
          <div ref={chartBoxRef} className="px-4 pb-3 pt-4 sm:px-5">
            <svg
              viewBox={`0 0 ${String(chartWidth)} ${String(CHART_HEIGHT)}`}
              style={{ height: `${String(CHART_HEIGHT)}px` }}
              aria-label={i18n.t('wallet.walletBalanceChartOver', { timeframe: i18n.window(timeframe) })}
              className="block w-full cursor-crosshair touch-pan-y touch-pinch-zoom select-none overflow-visible"
              {...chartInspection({
                count,
                index,
                width: chartWidth,
                select: setHoveredIndex,
                xAt: (i) => balanceGeometry.coords[i].x,
                valueText: i18n.t('wallet.occurredatEventtypeBalanceBalanceassets', {
                  occurredAt: i18n.fmt.formatUtc(balancePoint.pt.occurredAt),
                  eventType: i18n.activity(balancePoint.pt.eventType),
                  balanceAssets: i18n.fmt.formatAssets(balancePoint.pt.balanceAssets),
                }),
              })}
            >
              <defs>
                <linearGradient id={gradientId} x1="0" y1="0" x2="0" y2="1">
                  <stop offset="0%" stopColor={balanceStroke} stopOpacity="0.24" />
                  <stop offset="100%" stopColor={balanceStroke} stopOpacity="0.01" />
                </linearGradient>
              </defs>

              <ChartTimeAxis
                start={balanceGeometry.minTs}
                end={balanceGeometry.maxTs}
                left={PAD_LEFT}
                right={balanceGeometry.plotRight}
                top={PAD_TOP}
                bottom={balanceGeometry.plotBottom}
              />

              {balanceGeometry.yTicks.map((tick, idx) => (
                <g key={`hy-${String(idx)}`}>
                  <line
                    x1={PAD_LEFT}
                    x2={balanceGeometry.plotRight}
                    y1={tick.y}
                    y2={tick.y}
                    stroke="currentColor"
                    strokeOpacity={idx === 0 || idx === balanceGeometry.yTicks.length - 1 ? '0.14' : '0.09'}
                    strokeDasharray={idx === balanceGeometry.yTicks.length - 1 ? undefined : '3 4'}
                  />
                  <ChartAmountTick x={balanceGeometry.plotRight + 8} y={tick.y} raw={tick.rawAssets} />
                </g>
              ))}

              {balanceGeometry.coords.length >= 2 ? (
                <line
                  x1={PAD_LEFT}
                  x2={balanceGeometry.plotRight}
                  y1={balanceGeometry.startRefY}
                  y2={balanceGeometry.startRefY}
                  stroke="var(--color-chart-accent)"
                  strokeOpacity="0.3"
                  strokeDasharray="4 4"
                />
              ) : null}

              {balanceGeometry.areaPath ? (
                <path d={balanceGeometry.areaPath} fill={`url(#${gradientId})`} />
              ) : null}

              {balanceGeometry.coords.length >= 2 ? (
                <path
                  d={balanceGeometry.linePath}
                  fill="none"
                  stroke={balanceStroke}
                  strokeWidth="2.2"
                  strokeLinejoin="round"
                  strokeLinecap="round"
                />
              ) : null}

              {balanceGeometry.coords.length <= 60
                ? balanceGeometry.coords.map((c, idx) => {
                    if (index === idx) return null
                    return (
                      <circle
                        key={`pt-${String(idx)}`}
                        cx={c.x}
                        cy={c.y}
                        r={2.8}
                        fill={markerFill(c.pt)}
                        fillOpacity={0.85}
                        stroke="var(--color-app-bg)"
                        strokeWidth="1.2"
                      />
                    )
                  })
                : null}

              {activeBalancePoint ? (
                <g>
                  <line
                    x1={activeBalancePoint.x}
                    x2={activeBalancePoint.x}
                    y1={PAD_TOP}
                    y2={balanceGeometry.plotBottom}
                    stroke={markerFill(balancePoint.pt)}
                    strokeOpacity="0.45"
                    strokeDasharray="2 3"
                  />
                  <line
                    x1={PAD_LEFT}
                    x2={balanceGeometry.plotRight}
                    y1={activeBalancePoint.y}
                    y2={activeBalancePoint.y}
                    stroke={markerFill(balancePoint.pt)}
                    strokeOpacity="0.3"
                    strokeDasharray="2 3"
                  />
                </g>
              ) : null}
              <circle
                cx={balancePoint.x}
                cy={balancePoint.y}
                r={inspecting ? 8 : 7}
                fill={markerFill(balancePoint.pt)}
                fillOpacity="0.2"
              />
              <circle
                cx={balancePoint.x}
                cy={balancePoint.y}
                r={inspecting ? 4.5 : 3.8}
                fill={markerFill(balancePoint.pt)}
                stroke="var(--color-app-bg)"
                strokeWidth={inspecting ? 2 : 1.6}
              />
            </svg>
            <p className="mt-1 text-xs text-content-tertiary">
              {i18n.t('wallet.settlementTraderClaimBalanceReconstructedFrom', {
                releaseVersion: releaseVersion ?? i18n.t('wallet.v200'),
              })}
            </p>
          </div>
        ) : (
          <EmptyState
            title={
              awaitingDeploy
                ? i18n.t('wallet.walletBalanceHistoryAwaitingStage3')
                : i18n.t('wallet.noBalanceHistoryYet')
            }
            message={
              awaitingDeploy
                ? i18n.t('wallet.balanceHistoryWillPopulateOnceThe')
                : i18n.t('wallet.depositsWithdrawalsAndExecutedTradeReceipts')
            }
          />
        )
      ) : pnlGeometry && pnlPoint ? (
        <div ref={chartBoxRef} className="px-4 pb-3 pt-4 sm:px-5">
          <svg
            viewBox={`0 0 ${String(chartWidth)} ${String(CHART_HEIGHT)}`}
            style={{ height: `${String(CHART_HEIGHT)}px` }}
            aria-label={i18n.t('wallet.cumulativeRealizedPnlChartOver', { timeframe: i18n.window(timeframe) })}
            className="block w-full cursor-crosshair touch-pan-y touch-pinch-zoom select-none overflow-visible"
            {...chartInspection({
              count,
              index,
              width: chartWidth,
              select: setHoveredIndex,
              xAt: (i) => pnlGeometry.coords[i].x,
              valueText: i18n.t('wallet.fillCumulative', {
                occurredAt: i18n.fmt.formatUtc(pnlPoint.pt.occurredAt),
                tradePnlAssets: i18n.fmt.formatSignedAssets(pnlPoint.pt.tradePnlAssets),
                cumulativePnlAssets: i18n.fmt.formatSignedAssets(pnlPoint.pt.cumulativePnlAssets),
              }),
            })}
          >
            <defs>
              {(() => {
                const plotH = CHART_HEIGHT - PAD_TOP - PAD_BOTTOM
                const splitPct = Math.max(
                  0,
                  Math.min(100, ((pnlGeometry.zeroY - PAD_TOP) / plotH) * 100),
                )
                return (
                  <>
                    <linearGradient
                      id={`${gradientId}-pnl-stroke`}
                      gradientUnits="userSpaceOnUse"
                      x1="0"
                      y1={PAD_TOP}
                      x2="0"
                      y2={PAD_TOP + plotH}
                    >
                      <stop offset="0%" stopColor="var(--color-positive-dark)" />
                      <stop offset={`${splitPct.toFixed(3)}%`} stopColor="var(--color-positive-dark)" />
                      <stop offset={`${splitPct.toFixed(3)}%`} stopColor="var(--color-brand-orange)" />
                      <stop offset="100%" stopColor="var(--color-brand-orange)" />
                    </linearGradient>
                    <linearGradient
                      id={gradientId}
                      gradientUnits="userSpaceOnUse"
                      x1="0"
                      y1={PAD_TOP}
                      x2="0"
                      y2={PAD_TOP + plotH}
                    >
                      <stop offset="0%" stopColor="var(--color-positive-dark)" stopOpacity="0.22" />
                      <stop offset={`${splitPct.toFixed(3)}%`} stopColor="var(--color-positive-dark)" stopOpacity="0.02" />
                      <stop offset={`${splitPct.toFixed(3)}%`} stopColor="var(--color-brand-orange)" stopOpacity="0.02" />
                      <stop offset="100%" stopColor="var(--color-brand-orange)" stopOpacity="0.22" />
                    </linearGradient>
                  </>
                )
              })()}
            </defs>

            <ChartTimeAxis
              start={pnlGeometry.minTs}
              end={pnlGeometry.maxTs}
              left={PAD_LEFT}
              right={pnlGeometry.plotRight}
              top={PAD_TOP}
              bottom={pnlGeometry.plotBottom}
            />

            {pnlGeometry.yTicks.map((tick, idx) => (
              <g key={`phy-${String(idx)}`}>
                <line
                  x1={PAD_LEFT}
                  x2={pnlGeometry.plotRight}
                  y1={tick.y}
                  y2={tick.y}
                  stroke="currentColor"
                  strokeOpacity={idx === 0 || idx === pnlGeometry.yTicks.length - 1 ? '0.14' : '0.08'}
                  strokeDasharray={idx === pnlGeometry.yTicks.length - 1 ? undefined : '3 4'}
                />
                <ChartAmountTick x={pnlGeometry.plotRight + 8} y={tick.y} raw={tick.rawAssets} />
              </g>
            ))}

            <line
              x1={PAD_LEFT}
              x2={pnlGeometry.plotRight}
              y1={pnlGeometry.zeroY}
              y2={pnlGeometry.zeroY}
              stroke="var(--color-chart-accent)"
              strokeOpacity="0.38"
              strokeDasharray="4 4"
            />

            {pnlGeometry.coords.map((c, idx) => {
              if (c.barH <= 0) return null
              const barColor = fillColor(c.tradeVal)
              const isHovered = hoveredIndex === idx
              return (
                <rect
                  key={`bar-${c.pt.id}`}
                  x={c.x - 4}
                  y={c.barY}
                  width={8}
                  height={c.barH}
                  fill={barColor}
                  fillOpacity={isHovered ? 1 : 0.8}
                />
              )
            })}

            {pnlGeometry.areaPath ? (
              <path d={pnlGeometry.areaPath} fill={`url(#${gradientId})`} />
            ) : null}

            {pnlGeometry.coords.length >= 2 ? (
              <path
                d={pnlGeometry.linePath}
                fill="none"
                stroke={`url(#${gradientId}-pnl-stroke)`}
                strokeWidth="2.2"
                strokeLinejoin="round"
                strokeLinecap="round"
              />
            ) : null}

            {pnlGeometry.coords.map((c, idx) => {
              if (index === idx) return null
              return (
                <circle
                  key={`ppt-${c.pt.id}`}
                  cx={c.x}
                  cy={c.y}
                  r={3}
                  fill={fillColor(c.tradeVal)}
                  stroke="var(--color-app-bg)"
                  strokeWidth="1.2"
                />
              )
            })}

            {activePnlPoint ? (
              <g>
                <line
                  x1={activePnlPoint.x}
                  x2={activePnlPoint.x}
                  y1={PAD_TOP}
                  y2={pnlGeometry.plotBottom}
                  stroke={fillColor(pnlPoint.tradeVal)}
                  strokeOpacity="0.45"
                  strokeDasharray="2 3"
                />
                <line
                  x1={PAD_LEFT}
                  x2={pnlGeometry.plotRight}
                  y1={activePnlPoint.y}
                  y2={activePnlPoint.y}
                  stroke={fillColor(pnlPoint.tradeVal)}
                  strokeOpacity="0.3"
                  strokeDasharray="2 3"
                />
              </g>
            ) : null}
            <circle
              cx={pnlPoint.x}
              cy={pnlPoint.y}
              r={inspecting ? 8 : 7}
              fill={fillColor(pnlPoint.tradeVal)}
              fillOpacity="0.2"
            />
            <circle
              cx={pnlPoint.x}
              cy={pnlPoint.y}
              r={inspecting ? 4.5 : 3.8}
              fill={fillColor(pnlPoint.tradeVal)}
              stroke="var(--color-app-bg)"
              strokeWidth={inspecting ? 2 : 1.6}
            />
          </svg>
          <p className="mt-1 text-xs text-content-tertiary">
            {i18n.t('wallet.theLineShowsCumulativeDirectionalRealized')}
          </p>
        </div>
      ) : (
        <EmptyState
          title={i18n.t('wallet.noClosedTradesInThisWindow')}
          message={i18n.t('wallet.switchToAWiderTimeframe90d')}
        />
      )}
    </Panel>
  )
}
