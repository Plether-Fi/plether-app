import { useId, useMemo, useState, type ReactNode } from 'react'
import {
  formatSharePriceWad,
  type LiquidityAttributionRange,
  type LiquidityAttributionResponse,
} from '../api/liquidity'
import type {
  AccountVaultBalance,
  AccountVaultRequestEvent,
} from '../api/wallets'
import { useContainerWidth } from '../hooks/useContainerWidth'
import { formatAssets, formatCompactAssets, formatUtc } from '../utils/format'
import { buildLpPositionValueSeries, type LpPositionValuePoint } from '../utils/lpPositionValue'
import { ChartTimeAxis } from './ChartTimeAxis'
import { EmptyState, LoadingState, Panel } from './ui'
import { SlidingGroup } from './SlidingGroup'

export interface LpPositionValueChartProps {
  balances: AccountVaultBalance[]
  requestEvents?: AccountVaultRequestEvent[]
  attribution: LiquidityAttributionResponse | undefined
  range: LiquidityAttributionRange
  onRangeChange: (next: LiquidityAttributionRange) => void
  assetSymbol?: string
  loading?: boolean
  fetching?: boolean
  error?: boolean
}

type ChartMode = 'value' | 'price'
type MultiTranchePriceScale = 'return' | 'price'

const RANGES: readonly { id: LiquidityAttributionRange; label: string }[] = [
  { id: '7d', label: '7D' },
  { id: '30d', label: '30D' },
  { id: '90d', label: '90D' },
]

const DEFAULT_CHART_WIDTH = 1120
const CHART_HEIGHT = 264
const PAD_LEFT = 12
const PAD_RIGHT = 92
const PAD_TOP = 18
const PAD_BOTTOM = 34

const SELECTED_CONTROL = 'selected-control shadow-[inset_0_-2px_0_currentColor]'
const SENIOR_COLOR = 'var(--color-chart-gold)'
const JUNIOR_COLOR = 'var(--color-chart-accent)'
const DEPOSIT_MARKER_COLOR = 'var(--color-chart-gold)'
const REDEEM_MARKER_COLOR = 'var(--color-brand-orange)'

function parseAssetUnits(raw: string): number {
  const num = Number(raw)
  return Number.isFinite(num) ? num / 1_000_000 : 0
}

function parseSharePriceWad(raw: string): number {
  const num = Number(raw)
  return Number.isFinite(num) ? num / 1e18 : 0
}

function formatSignedPercent(pct: number): string {
  return `${pct >= 0 ? '+' : ''}${pct.toFixed(2)}%`
}

function formatDeltaSummary(
  startAssets: bigint,
  endAssets: bigint,
): {
  deltaText: string
  pctText: string | null
  positive: boolean
  negative: boolean
} {
  const delta = endAssets - startAssets
  const sign = delta > 0n ? '+' : ''
  const deltaText = `${sign}${formatAssets(delta.toString())}`
  let pctText: string | null = null
  if (startAssets > 0n) {
    const pct = (Number(delta) / Number(startAssets)) * 100
    if (Number.isFinite(pct)) {
      pctText = formatSignedPercent(pct)
    }
  }
  return {
    deltaText,
    pctText,
    positive: delta > 0n,
    negative: delta < 0n,
  }
}

function formatPriceDelta(
  startWad: string,
  endWad: string,
): {
  pctText: string | null
  positive: boolean
  negative: boolean
} {
  const start = parseSharePriceWad(startWad)
  const end = parseSharePriceWad(endWad)
  if (!Number.isFinite(start) || !Number.isFinite(end) || start <= 0) {
    return { pctText: null, positive: false, negative: false }
  }
  const pct = ((end - start) / start) * 100
  return {
    pctText: formatSignedPercent(pct),
    positive: end > start,
    negative: end < start,
  }
}

function buildLinePath(coords: readonly { x: number; y: number }[]): string {
  if (coords.length === 0) return ''
  let path = `M${coords[0].x.toFixed(2)},${coords[0].y.toFixed(2)}`
  for (let i = 1; i < coords.length; i += 1) {
    path += ` L${coords[i].x.toFixed(2)},${coords[i].y.toFixed(2)}`
  }
  return path
}

function isRedeemEvent(eventName: string): boolean {
  const lower = eventName.toLowerCase()
  return lower.includes('redeem') || lower.includes('withdraw')
}

function SummaryMetric({ label, className = 'text-content-secondary', children }: {
  label: string
  className?: string
  children: ReactNode
}) {
  return (
    <span className="flex flex-wrap items-baseline justify-between gap-x-1">
      {label} <span className={`font-mono ${className}`}>{children}</span>
    </span>
  )
}

function SnapshotDetails({ point }: { point: LpPositionValuePoint }) {
  return (
    <span className="flex flex-wrap justify-between gap-x-2 max-sm:text-[11px] max-sm:leading-4">
      <span>Block {Number(point.blockNumber).toLocaleString('en-US')}</span>{' '}
      <span>{formatUtc(new Date(point.timestamp * 1000).toISOString())}</span>
    </span>
  )
}

export function LpPositionValueChart({
  balances,
  requestEvents = [],
  attribution,
  range,
  onRangeChange,
  assetSymbol = 'USDG',
  loading = false,
  fetching = false,
  error = false,
}: LpPositionValueChartProps) {
  const [mode, setMode] = useState<ChartMode>('value')
  const [priceScale, setPriceScale] = useState<MultiTranchePriceScale>('return')
  const [hoveredIndex, setHoveredIndex] = useState<number | null>(null)
  const gradientId = useId().replace(/:/g, '')
  const [chartBoxRef, measuredWidth] = useContainerWidth(DEFAULT_CHART_WIDTH)
  const chartWidth = Math.max(260, measuredWidth)

  const series = useMemo(
    () => buildLpPositionValueSeries(balances, attribution),
    [balances, attribution],
  )

  const isMultiTranche = series.hasSenior && series.hasJunior
  const useReturnScale = isMultiTranche && priceScale === 'return'

  const valueGeometry = useMemo(() => {
    const pts = series.points
    if (pts.length === 0) return null

    const totalValues = pts.map((pt) => parseAssetUnits(pt.totalAssets))
    const seniorValues = isMultiTranche
      ? pts.map((pt) => (pt.seniorAssets ? parseAssetUnits(pt.seniorAssets) : 0))
      : []

    const rawMin = Math.min(...totalValues)
    const rawMax = Math.max(...totalValues)
    const span = rawMax - rawMin
    // Stacked area charts anchor at 0 so band heights stay strictly proportional to USDG share.
    const minVal = isMultiTranche ? 0 : Math.max(0, rawMin - (span === 0 ? Math.max(rawMax * 0.02, 10) : span * 0.14))
    const maxVal = isMultiTranche
      ? Math.max(rawMax * 1.12, 10)
      : rawMax + (span === 0 ? Math.max(rawMax * 0.02, 10) : span * 0.14)
    const rangeVal = Math.max(maxVal - minVal, 1e-6)

    const minTs = pts[0].timestamp
    const maxTs = pts[pts.length - 1].timestamp
    const tsSpan = Math.max(maxTs - minTs, 1)

    const plotW = chartWidth - PAD_LEFT - PAD_RIGHT
    const plotH = CHART_HEIGHT - PAD_TOP - PAD_BOTTOM
    const baselineY = PAD_TOP + plotH
    const yAt = (val: number) => PAD_TOP + (1 - (val - minVal) / rangeVal) * plotH

    const coords = pts.map((pt, idx) => {
      const val = totalValues[idx]
      const xRatio = pts.length === 1 ? 0.5 : (pt.timestamp - minTs) / tsSpan
      const x = PAD_LEFT + xRatio * plotW
      const y = yAt(val)
      const seniorY = isMultiTranche ? yAt(seniorValues[idx]) : null
      return { x, y, seniorY, pt, val }
    })

    const linePath = buildLinePath(coords)
    const areaPath =
      !isMultiTranche && coords.length >= 2
        ? `${linePath} L${coords[coords.length - 1].x.toFixed(2)},${baselineY.toFixed(2)} L${coords[0].x.toFixed(2)},${baselineY.toFixed(2)} Z`
        : ''

    // Stacked band paths when both Senior (bottom) and Junior (top) are held
    let seniorLinePath = ''
    let seniorAreaPath = ''
    let juniorBandPath = ''
    if (isMultiTranche && coords.length >= 2) {
      const seniorTop = coords.map((c) => ({ x: c.x, y: c.seniorY ?? baselineY }))
      seniorLinePath = buildLinePath(seniorTop)
      seniorAreaPath = `${seniorLinePath} L${seniorTop[seniorTop.length - 1].x.toFixed(2)},${baselineY.toFixed(2)} L${seniorTop[0].x.toFixed(2)},${baselineY.toFixed(2)} Z`
      // Junior band sits directly on top of Senior: trace total top left->right, then Senior top right->left
      let reverseSenior = ''
      for (let i = seniorTop.length - 1; i >= 0; i -= 1) {
        reverseSenior += ` L${seniorTop[i].x.toFixed(2)},${seniorTop[i].y.toFixed(2)}`
      }
      juniorBandPath = `${linePath}${reverseSenior} Z`
    }

    const yTicks = [0, 0.25, 0.5, 0.75, 1].map((t) => {
      const val = minVal + (1 - t) * rangeVal
      const y = PAD_TOP + t * plotH
      return { y, rawAssets: String(Math.round(val * 1_000_000)) }
    })

    const startBig = BigInt(pts[0].totalAssets)
    const endBig = BigInt(pts[pts.length - 1].totalAssets)
    const minBig = pts.reduce(
      (acc, pt) => (BigInt(pt.totalAssets) < acc ? BigInt(pt.totalAssets) : acc),
      startBig,
    )
    const maxBig = pts.reduce(
      (acc, pt) => (BigInt(pt.totalAssets) > acc ? BigInt(pt.totalAssets) : acc),
      startBig,
    )

    const latestPt = pts[pts.length - 1]
    const latestTotalNum = parseAssetUnits(latestPt.totalAssets)
    const latestSeniorAssets = latestPt.seniorAssets
    const latestJuniorAssets = latestPt.juniorAssets
    const seniorSharePct =
      isMultiTranche && latestSeniorAssets && latestTotalNum > 0
        ? (parseAssetUnits(latestSeniorAssets) / latestTotalNum) * 100
        : null
    const juniorSharePct =
      isMultiTranche && latestJuniorAssets && latestTotalNum > 0
        ? (parseAssetUnits(latestJuniorAssets) / latestTotalNum) * 100
        : null

    // Map wallet LP request events inside the window onto nearest snapshot markers
    const eventMarkers: {
      key: string
      pointIdx: number
      x: number
      y: number
      isRedeem: boolean
      eventName: string
      requestId: string
    }[] = []
    const eventsByPointIdx = new Map<
      number,
      { eventName: string; requestId: string; isRedeem: boolean }[]
    >()
    if (pts.length >= 2 && requestEvents.length > 0) {
      for (const ev of requestEvents) {
        const tsMs = Date.parse(ev.occurredAt)
        if (!Number.isFinite(tsMs)) continue
        const evTs = Math.floor(tsMs / 1000)
        if (evTs < minTs || evTs > maxTs) continue
        let closestIdx = 0
        let closestDiff = Infinity
        for (let i = 0; i < pts.length; i += 1) {
          const diff = Math.abs(pts[i].timestamp - evTs)
          if (diff < closestDiff) {
            closestDiff = diff
            closestIdx = i
          }
        }
        const redeem = isRedeemEvent(ev.eventName)
        eventMarkers.push({
          key: `${ev.txHash}-${ev.requestId}-${ev.eventName}`,
          pointIdx: closestIdx,
          x: coords[closestIdx].x,
          y: coords[closestIdx].y,
          isRedeem: redeem,
          eventName: ev.eventName,
          requestId: ev.requestId,
        })
        const bucket = eventsByPointIdx.get(closestIdx) ?? []
        bucket.push({
          eventName: ev.eventName,
          requestId: ev.requestId,
          isRedeem: redeem,
        })
        eventsByPointIdx.set(closestIdx, bucket)
      }
    }

    const hasDepositMarkers = eventMarkers.some((m) => !m.isRedeem)
    const hasRedeemMarkers = eventMarkers.some((m) => m.isRedeem)

    return {
      coords,
      linePath,
      areaPath,
      seniorLinePath,
      seniorAreaPath,
      juniorBandPath,
      startRefY: coords[0].y,
      yTicks,
      minTs,
      maxTs,
      plotRight: chartWidth - PAD_RIGHT,
      plotBottom: baselineY,
      delta: formatDeltaSummary(startBig, endBig),
      startAssets: pts[0].totalAssets,
      endAssets: pts[pts.length - 1].totalAssets,
      minAssets: minBig.toString(),
      maxAssets: maxBig.toString(),
      latestSeniorAssets,
      latestJuniorAssets,
      seniorSharePct,
      juniorSharePct,
      eventMarkers,
      eventsByPointIdx,
      hasDepositMarkers,
      hasRedeemMarkers,
    }
  }, [series.points, isMultiTranche, requestEvents, chartWidth])

  const priceGeometry = useMemo(() => {
    const pts = series.points
    if (pts.length === 0) return null

    const seniorPrices = series.hasSenior
      ? pts.map((pt) => (pt.seniorSharePriceWad ? parseSharePriceWad(pt.seniorSharePriceWad) : null))
      : []
    const juniorPrices = series.hasJunior
      ? pts.map((pt) => (pt.juniorSharePriceWad ? parseSharePriceWad(pt.juniorSharePriceWad) : null))
      : []

    const seniorBase = seniorPrices.find((v): v is number => v !== null && v > 0) ?? null
    const juniorBase = juniorPrices.find((v): v is number => v !== null && v > 0) ?? null

    const seniorPctReturns = seniorPrices.map((v) =>
      v !== null && seniorBase !== null ? ((v - seniorBase) / seniorBase) * 100 : null,
    )
    const juniorPctReturns = juniorPrices.map((v) =>
      v !== null && juniorBase !== null ? ((v - juniorBase) / juniorBase) * 100 : null,
    )

    const seniorPlotVals = useReturnScale ? seniorPctReturns : seniorPrices
    const juniorPlotVals = useReturnScale ? juniorPctReturns : juniorPrices

    const allFinite = [...seniorPlotVals, ...juniorPlotVals].filter(
      (v): v is number => v !== null && Number.isFinite(v),
    )
    if (allFinite.length === 0) return null

    const rawMin = useReturnScale ? Math.min(0, ...allFinite) : Math.min(...allFinite)
    const rawMax = useReturnScale ? Math.max(0, ...allFinite) : Math.max(...allFinite)
    const span = rawMax - rawMin
    const yPad = useReturnScale
      ? span === 0
        ? 0.5
        : span * 0.16
      : span === 0
        ? Math.max(rawMax * 0.01, 0.005)
        : span * 0.14
    const minVal = useReturnScale ? rawMin - yPad : Math.max(0, rawMin - yPad)
    const maxVal = rawMax + yPad
    const rangeVal = Math.max(maxVal - minVal, 1e-6)

    const minTs = pts[0].timestamp
    const maxTs = pts[pts.length - 1].timestamp
    const tsSpan = Math.max(maxTs - minTs, 1)

    const plotW = chartWidth - PAD_LEFT - PAD_RIGHT
    const plotH = CHART_HEIGHT - PAD_TOP - PAD_BOTTOM
    const baselineY = PAD_TOP + plotH

    const xAt = (idx: number) =>
      PAD_LEFT + (pts.length === 1 ? 0.5 : (pts[idx].timestamp - minTs) / tsSpan) * plotW
    const yAt = (val: number) => PAD_TOP + (1 - (val - minVal) / rangeVal) * plotH

    const coords = pts.map((pt, idx) => {
      const x = xAt(idx)
      const srVal = seniorPlotVals[idx] ?? null
      const jrVal = juniorPlotVals[idx] ?? null
      return {
        x,
        pt,
        seniorY: srVal !== null ? yAt(srVal) : null,
        juniorY: jrVal !== null ? yAt(jrVal) : null,
        seniorPct: seniorPctReturns[idx] ?? null,
        juniorPct: juniorPctReturns[idx] ?? null,
      }
    })

    const seniorCoords = coords
      .filter((c): c is typeof c & { seniorY: number } => c.seniorY !== null)
      .map((c) => ({ x: c.x, y: c.seniorY }))
    const juniorCoords = coords
      .filter((c): c is typeof c & { juniorY: number } => c.juniorY !== null)
      .map((c) => ({ x: c.x, y: c.juniorY }))

    const seniorLinePath = buildLinePath(seniorCoords)
    const juniorLinePath = buildLinePath(juniorCoords)
    const singleCoords =
      series.hasSenior && !series.hasJunior
        ? seniorCoords
        : !series.hasSenior && series.hasJunior
          ? juniorCoords
          : []
    const singleAreaPath =
      singleCoords.length >= 2
        ? `${buildLinePath(singleCoords)} L${singleCoords[singleCoords.length - 1].x.toFixed(2)},${baselineY.toFixed(2)} L${singleCoords[0].x.toFixed(2)},${baselineY.toFixed(2)} Z`
        : ''

    const yTicks = [0, 0.25, 0.5, 0.75, 1].map((t) => {
      const val = minVal + (1 - t) * rangeVal
      const y = PAD_TOP + t * plotH
      return {
        y,
        label: useReturnScale ? formatSignedPercent(val) : val.toFixed(4),
      }
    })

    const first = pts[0]
    const last = pts[pts.length - 1]
    const primaryStartWad = series.hasJunior
      ? first.juniorSharePriceWad
      : first.seniorSharePriceWad
    const primaryEndWad = series.hasJunior ? last.juniorSharePriceWad : last.seniorSharePriceWad
    const primaryDelta =
      primaryStartWad && primaryEndWad ? formatPriceDelta(primaryStartWad, primaryEndWad) : null

    const seniorEndPct = seniorPctReturns[seniorPctReturns.length - 1] ?? null
    const juniorEndPct = juniorPctReturns[juniorPctReturns.length - 1] ?? null

    return {
      coords,
      seniorLinePath,
      juniorLinePath,
      singleAreaPath,
      zeroY: useReturnScale ? yAt(0) : null,
      yTicks,
      minTs,
      maxTs,
      plotRight: chartWidth - PAD_RIGHT,
      plotBottom: baselineY,
      primaryDelta,
      seniorEndPct,
      juniorEndPct,
    }
  }, [series, useReturnScale, chartWidth])

  const activeCoords = mode === 'value' ? (valueGeometry?.coords ?? []) : (priceGeometry?.coords ?? [])
  const safeHoverIdx =
    hoveredIndex !== null && hoveredIndex >= 0 && hoveredIndex < activeCoords.length
      ? hoveredIndex
      : null
  const activeValuePoint =
    mode === 'value' && safeHoverIdx !== null && valueGeometry
      ? valueGeometry.coords[safeHoverIdx]
      : null
  const activePricePoint =
    mode === 'price' && safeHoverIdx !== null && priceGeometry
      ? priceGeometry.coords[safeHoverIdx]
      : null

  // Find wallet LP events near the hovered snapshot (±1 point for effortless scrubbing)
  const hoveredEvents = useMemo(() => {
    if (safeHoverIdx === null || !valueGeometry) return []
    const exact = valueGeometry.eventsByPointIdx.get(safeHoverIdx)
    if (exact && exact.length > 0) return exact
    for (const offset of [-1, 1]) {
      const nearby = valueGeometry.eventsByPointIdx.get(safeHoverIdx + offset)
      if (nearby && nearby.length > 0) return nearby
    }
    return []
  }, [safeHoverIdx, valueGeometry])

  const firstEvent = hoveredEvents.at(0)
  const eventLabel = firstEvent
    ? `${firstEvent.eventName} #${firstEvent.requestId}${hoveredEvents.length > 1 ? ` +${String(hoveredEvents.length - 1)}` : ''}`
    : null

  if (!series.hasSenior && !series.hasJunior) {
    return null
  }

  const valueStrokeColor = valueGeometry?.delta.negative
    ? 'var(--color-brand-orange)'
    : valueGeometry?.delta.positive
      ? 'var(--color-positive-dark)'
      : 'var(--color-chart-accent)'

  const handlePointerMove = (event: React.PointerEvent<SVGSVGElement>) => {
    if (activeCoords.length === 0) return
    const rect = event.currentTarget.getBoundingClientRect()
    if (rect.width <= 0) return
    const relX = ((event.clientX - rect.left) / rect.width) * chartWidth
    let closestIdx = 0
    let closestDist = Infinity
    for (let i = 0; i < activeCoords.length; i += 1) {
      const dist = Math.abs(activeCoords[i].x - relX)
      if (dist < closestDist) {
        closestDist = dist
        closestIdx = i
      }
    }
    setHoveredIndex(closestIdx)
  }

  const singleTrancheLabel = isMultiTranche
    ? 'Senior + Junior'
    : series.hasSenior
      ? 'Senior Vault'
      : 'Junior Vault'
  const rangeLabel = range.toUpperCase()

  return (
    <Panel className="overflow-hidden">
      <div className="flex flex-col justify-between gap-3 border-b border-brand-border/15 px-4 py-4 sm:px-5 lg:flex-row lg:items-center">
        <div className="@container min-w-0 flex-1">
          <div className="flex flex-wrap items-center gap-x-2.5 gap-y-1">
            <h3 className="text-base font-semibold">
              {mode === 'value'
                ? 'Attributed LP shares value'
                : useReturnScale
                  ? `${singleTrancheLabel} share return`
                  : `${singleTrancheLabel} share price`}
            </h3>
            {mode === 'value' && valueGeometry ? (
              <span
                title={`Hypothetical change if current attributed shares were held across the full ${rangeLabel} window`}
                className="inline-flex flex-wrap items-baseline gap-x-1.5 font-mono text-xs tabular-nums"
              >
                <span
                  className={`font-semibold ${
                    valueGeometry.delta.positive
                      ? 'text-positive'
                      : valueGeometry.delta.negative
                        ? 'text-brand-orange'
                        : 'text-content-secondary'
                  }`}
                >
                  {valueGeometry.delta.deltaText}
                  {valueGeometry.delta.pctText ? ` (${valueGeometry.delta.pctText})` : ''}
                </span>
                <span className="whitespace-nowrap text-[11px] text-content-tertiary">
                  if held {rangeLabel}
                </span>
              </span>
            ) : null}
            {mode === 'price' && priceGeometry?.primaryDelta?.pctText && !isMultiTranche ? (
              <span
                className={`font-mono text-xs font-semibold tabular-nums ${
                  priceGeometry.primaryDelta.positive
                    ? 'text-positive'
                    : priceGeometry.primaryDelta.negative
                      ? 'text-brand-orange'
                      : 'text-content-secondary'
                }`}
              >
                {priceGeometry.primaryDelta.pctText} ({rangeLabel})
              </span>
            ) : null}
            {fetching && !loading ? (
              <span className="font-mono text-[11px] text-content-tertiary">Updating…</span>
            ) : null}
          </div>

          {/* Reserve the readout rows so inspecting a snapshot doesn't move the plot. */}
          <p
            className={`mt-2 grid content-start gap-x-4 gap-y-1 text-xs text-content-tertiary
              sm:mt-1 sm:flex sm:min-h-9 sm:flex-wrap sm:items-baseline @3xl:min-h-4
              ${mode === 'value' ? 'max-sm:min-h-19' : ''}`}
          >
            {mode === 'value' ? (
              activeValuePoint ? (
                <>
                  <SummaryMetric label="Value" className="text-content-primary">
                    ≈ {formatAssets(activeValuePoint.pt.totalAssets)}
                  </SummaryMetric>
                  {isMultiTranche ? (
                    <>
                      <SummaryMetric label="Senior" className="text-chart-gold">
                        {formatCompactAssets(activeValuePoint.pt.seniorAssets)}
                      </SummaryMetric>
                      <SummaryMetric label="Junior" className="text-chart-accent">
                        {formatCompactAssets(activeValuePoint.pt.juniorAssets)}
                      </SummaryMetric>
                    </>
                  ) : (
                    <SummaryMetric label="Price">
                      {formatSharePriceWad(
                        series.hasJunior
                          ? activeValuePoint.pt.juniorSharePriceWad
                          : activeValuePoint.pt.seniorSharePriceWad,
                        assetSymbol,
                      )}
                    </SummaryMetric>
                  )}
                  <SnapshotDetails point={activeValuePoint.pt} />
                </>
              ) : valueGeometry ? (
                isMultiTranche ? (
                  <>
                    <SummaryMetric label="Latest" className="text-content-primary">
                      ≈ {formatAssets(valueGeometry.endAssets)}
                    </SummaryMetric>
                    <SummaryMetric label="Senior" className="text-chart-gold">
                      {formatCompactAssets(valueGeometry.latestSeniorAssets)}
                      {valueGeometry.seniorSharePct !== null
                        ? ` (${valueGeometry.seniorSharePct.toFixed(1)}%)`
                        : ''}
                    </SummaryMetric>
                    <SummaryMetric label="Junior" className="text-chart-accent">
                      {formatCompactAssets(valueGeometry.latestJuniorAssets)}
                      {valueGeometry.juniorSharePct !== null
                        ? ` (${valueGeometry.juniorSharePct.toFixed(1)}%)`
                        : ''}
                    </SummaryMetric>
                    <span className="font-mono text-content-secondary">
                      {valueGeometry.coords.length} snapshots
                    </span>
                  </>
                ) : (
                  <>
                    <SummaryMetric label="Start">
                      {formatAssets(valueGeometry.startAssets)}
                    </SummaryMetric>
                    <SummaryMetric label="Latest" className="text-content-primary">
                      ≈ {formatAssets(valueGeometry.endAssets)}
                    </SummaryMetric>
                    <SummaryMetric label="Range">
                      {formatCompactAssets(valueGeometry.minAssets)} –{' '}
                      {formatCompactAssets(valueGeometry.maxAssets)}
                    </SummaryMetric>
                    <span className="font-mono text-content-secondary">
                      {valueGeometry.coords.length} snapshots
                    </span>
                  </>
                )
              ) : (
                'Mark-to-market value of current attributed shares across hourly vault snapshots'
              )
            ) : activePricePoint ? (
              <>
                {series.hasSenior && activePricePoint.pt.seniorSharePriceWad ? (
                  <SummaryMetric label="Senior" className="text-chart-gold">
                    {useReturnScale && activePricePoint.seniorPct !== null
                      ? `${formatSignedPercent(activePricePoint.seniorPct)} (${formatSharePriceWad(activePricePoint.pt.seniorSharePriceWad, assetSymbol)})`
                      : formatSharePriceWad(activePricePoint.pt.seniorSharePriceWad, assetSymbol)}
                  </SummaryMetric>
                ) : null}
                {series.hasJunior && activePricePoint.pt.juniorSharePriceWad ? (
                  <SummaryMetric label="Junior" className="text-chart-accent">
                    {useReturnScale && activePricePoint.juniorPct !== null
                      ? `${formatSignedPercent(activePricePoint.juniorPct)} (${formatSharePriceWad(activePricePoint.pt.juniorSharePriceWad, assetSymbol)})`
                      : formatSharePriceWad(activePricePoint.pt.juniorSharePriceWad, assetSymbol)}
                  </SummaryMetric>
                ) : null}
                <SnapshotDetails point={activePricePoint.pt} />
              </>
            ) : priceGeometry ? (
              <>
                {series.hasSenior && series.points[series.points.length - 1]?.seniorSharePriceWad ? (
                  <SummaryMetric label="Senior" className="text-chart-gold">
                    {formatSharePriceWad(
                      series.points[series.points.length - 1].seniorSharePriceWad,
                      assetSymbol,
                    )}
                    {priceGeometry.seniorEndPct !== null
                      ? ` (${formatSignedPercent(priceGeometry.seniorEndPct)})`
                      : ''}
                  </SummaryMetric>
                ) : null}
                {series.hasJunior && series.points[series.points.length - 1]?.juniorSharePriceWad ? (
                  <SummaryMetric label="Junior" className="text-chart-accent">
                    {formatSharePriceWad(
                      series.points[series.points.length - 1].juniorSharePriceWad,
                      assetSymbol,
                    )}
                    {priceGeometry.juniorEndPct !== null
                      ? ` (${formatSignedPercent(priceGeometry.juniorEndPct)})`
                      : ''}
                  </SummaryMetric>
                ) : null}
                <span className="font-mono text-content-secondary">
                  {priceGeometry.coords.length} hourly snapshots
                </span>
              </>
            ) : (
              'Hourly canonical convertToAssets share price'
            )}
          </p>
        </div>

        <div className="grid shrink-0 gap-2 sm:flex sm:flex-wrap sm:items-center">
          <SlidingGroup
            indicatorClassName={SELECTED_CONTROL}
            role="group"
            aria-label="LP chart mode"
            className="grid grid-cols-2 border border-brand-border/30 bg-app-bg p-0.5 sm:inline-flex"
          >
            <button
              type="button"
              aria-pressed={mode === 'value'}
              onClick={() => {
                setMode('value')
                setHoveredIndex(null)
              }}
              className={`cursor-pointer px-2.5 py-1 max-sm:min-h-9 text-xs font-semibold transition-colors ${
                mode === 'value'
                  ? 'text-brand-peach'
                  : 'text-content-secondary hover:text-content-primary'
              }`}
            >
              Position Value
            </button>
            <button
              type="button"
              aria-pressed={mode === 'price'}
              onClick={() => {
                setMode('price')
                setHoveredIndex(null)
              }}
              className={`cursor-pointer px-2.5 py-1 max-sm:min-h-9 text-xs font-semibold transition-colors ${
                mode === 'price'
                  ? 'text-brand-peach'
                  : 'text-content-secondary hover:text-content-primary'
              }`}
            >
              Share Price
            </button>
          </SlidingGroup>

          <SlidingGroup
            indicatorClassName={SELECTED_CONTROL}
            role="group"
            aria-label="LP chart timeframe"
            className="grid grid-cols-3 border border-brand-border/30 bg-app-bg p-0.5 sm:inline-flex"
          >
            {RANGES.map((item) => {
              const active = range === item.id
              return (
                <button
                  key={item.id}
                  type="button"
                  aria-pressed={active}
                  onClick={() => {
                    onRangeChange(item.id)
                    setHoveredIndex(null)
                  }}
                  className={`cursor-pointer px-3 py-1 max-sm:min-h-9 font-mono text-xs font-semibold transition-colors ${
                    active
                      ? 'text-brand-peach'
                      : 'text-content-secondary hover:text-content-primary'
                  }`}
                >
                  {item.label}
                </button>
              )
            })}
          </SlidingGroup>
        </div>
      </div>

      {loading && !attribution ? (
        <div className="p-5">
          <LoadingState rows={3} />
        </div>
      ) : error && !attribution ? (
        <EmptyState
          title="LP value history unavailable"
          message="Hourly vault share price snapshots could not be loaded right now."
        />
      ) : mode === 'value' && valueGeometry && valueGeometry.coords.length > 0 ? (
        <div ref={chartBoxRef} className="px-4 pb-3 pt-4 sm:px-5">
          <svg
            viewBox={`0 0 ${String(chartWidth)} ${String(CHART_HEIGHT)}`}
            style={{ height: `${String(CHART_HEIGHT)}px` }}
            role="img"
            aria-label={`Attributed LP shares value chart over ${range}`}
            className="block w-full select-none overflow-visible"
            onPointerMove={handlePointerMove}
            onPointerLeave={() => {
              setHoveredIndex(null)
            }}
          >
            <defs>
              <linearGradient id={gradientId} x1="0" y1="0" x2="0" y2="1">
                <stop offset="0%" stopColor={valueStrokeColor} stopOpacity="0.24" />
                <stop offset="100%" stopColor={valueStrokeColor} stopOpacity="0.01" />
              </linearGradient>
              <linearGradient id={`${gradientId}-senior`} x1="0" y1="0" x2="0" y2="1">
                <stop offset="0%" stopColor={SENIOR_COLOR} stopOpacity="0.30" />
                <stop offset="100%" stopColor={SENIOR_COLOR} stopOpacity="0.08" />
              </linearGradient>
              <linearGradient id={`${gradientId}-junior`} x1="0" y1="0" x2="0" y2="1">
                <stop offset="0%" stopColor={JUNIOR_COLOR} stopOpacity="0.34" />
                <stop offset="100%" stopColor={JUNIOR_COLOR} stopOpacity="0.12" />
              </linearGradient>
            </defs>

            <ChartTimeAxis
              start={valueGeometry.minTs}
              end={valueGeometry.maxTs}
              left={PAD_LEFT}
              right={valueGeometry.plotRight}
              top={PAD_TOP}
              bottom={valueGeometry.plotBottom}
            />

            {valueGeometry.yTicks.map((tick, idx) => (
              <g key={`hy-${String(idx)}`}>
                <line
                  x1={PAD_LEFT}
                  x2={valueGeometry.plotRight}
                  y1={tick.y}
                  y2={tick.y}
                  stroke="currentColor"
                  strokeOpacity={idx === 0 || idx === valueGeometry.yTicks.length - 1 ? '0.14' : '0.09'}
                  strokeDasharray={idx === valueGeometry.yTicks.length - 1 ? undefined : '3 4'}
                />
                <text
                  x={valueGeometry.plotRight + 10}
                  y={tick.y + 3.5}
                  textAnchor="start"
                  className="fill-content-tertiary font-mono text-[11px]"
                >
                  {formatCompactAssets(tick.rawAssets)}
                </text>
              </g>
            ))}

            {!isMultiTranche && valueGeometry.coords.length >= 2 ? (
              <line
                x1={PAD_LEFT}
                x2={valueGeometry.plotRight}
                y1={valueGeometry.startRefY}
                y2={valueGeometry.startRefY}
                stroke="var(--color-chart-accent)"
                strokeOpacity="0.3"
                strokeDasharray="4 4"
              />
            ) : null}

            {isMultiTranche ? (
              <>
                {valueGeometry.seniorAreaPath ? (
                  <path
                    data-testid="stacked-senior-area"
                    d={valueGeometry.seniorAreaPath}
                    fill={`url(#${gradientId}-senior)`}
                  />
                ) : null}
                {valueGeometry.juniorBandPath ? (
                  <path
                    data-testid="stacked-junior-area"
                    d={valueGeometry.juniorBandPath}
                    fill={`url(#${gradientId}-junior)`}
                  />
                ) : null}
                {valueGeometry.seniorLinePath ? (
                  <path
                    d={valueGeometry.seniorLinePath}
                    fill="none"
                    stroke={SENIOR_COLOR}
                    strokeWidth="1.8"
                    strokeLinejoin="round"
                    strokeLinecap="round"
                  />
                ) : null}
                {valueGeometry.coords.length >= 2 ? (
                  <path
                    d={valueGeometry.linePath}
                    fill="none"
                    stroke={JUNIOR_COLOR}
                    strokeWidth="2.2"
                    strokeLinejoin="round"
                    strokeLinecap="round"
                  />
                ) : null}
              </>
            ) : (
              <>
                {valueGeometry.areaPath ? (
                  <path d={valueGeometry.areaPath} fill={`url(#${gradientId})`} />
                ) : null}

                {valueGeometry.coords.length >= 2 ? (
                  <path
                    d={valueGeometry.linePath}
                    fill="none"
                    stroke={valueStrokeColor}
                    strokeWidth="2.2"
                    strokeLinejoin="round"
                    strokeLinecap="round"
                  />
                ) : null}
              </>
            )}

            {valueGeometry.eventMarkers.map((ev) => {
              const markerColor = ev.isRedeem ? REDEEM_MARKER_COLOR : DEPOSIT_MARKER_COLOR
              const d = 4.6
              const diamond = `${ev.x.toFixed(2)},${(ev.y - d).toFixed(2)} ${(ev.x + d).toFixed(2)},${ev.y.toFixed(2)} ${ev.x.toFixed(2)},${(ev.y + d).toFixed(2)} ${(ev.x - d).toFixed(2)},${ev.y.toFixed(2)}`
              return (
                <g key={ev.key}>
                  <line
                    x1={ev.x}
                    x2={ev.x}
                    y1={ev.y + d}
                    y2={valueGeometry.plotBottom}
                    stroke={markerColor}
                    strokeOpacity="0.35"
                    strokeDasharray="2 2"
                  />
                  <polygon
                    points={diamond}
                    fill="var(--color-app-bg)"
                    stroke={markerColor}
                    strokeWidth="1.8"
                  >
                    <title>{`${ev.eventName} #${ev.requestId}`}</title>
                  </polygon>
                </g>
              )
            })}

            {activeValuePoint ? (
              <g>
                <line
                  x1={activeValuePoint.x}
                  x2={activeValuePoint.x}
                  y1={PAD_TOP}
                  y2={valueGeometry.plotBottom}
                  stroke={isMultiTranche ? JUNIOR_COLOR : valueStrokeColor}
                  strokeOpacity="0.45"
                  strokeDasharray="2 3"
                />
                <line
                  x1={PAD_LEFT}
                  x2={valueGeometry.plotRight}
                  y1={activeValuePoint.y}
                  y2={activeValuePoint.y}
                  stroke={isMultiTranche ? JUNIOR_COLOR : valueStrokeColor}
                  strokeOpacity="0.3"
                  strokeDasharray="2 3"
                />
                {isMultiTranche && activeValuePoint.seniorY !== null ? (
                  <circle
                    cx={activeValuePoint.x}
                    cy={activeValuePoint.seniorY}
                    r="4"
                    fill={SENIOR_COLOR}
                    stroke="var(--color-app-bg)"
                    strokeWidth="1.8"
                  />
                ) : null}
                <circle
                  cx={activeValuePoint.x}
                  cy={activeValuePoint.y}
                  r="8"
                  fill={isMultiTranche ? JUNIOR_COLOR : valueStrokeColor}
                  fillOpacity="0.2"
                />
                <circle
                  cx={activeValuePoint.x}
                  cy={activeValuePoint.y}
                  r="4.5"
                  fill={isMultiTranche ? JUNIOR_COLOR : valueStrokeColor}
                  stroke="var(--color-app-bg)"
                  strokeWidth="2"
                />
              </g>
            ) : (
              <g>
                {isMultiTranche &&
                valueGeometry.coords[valueGeometry.coords.length - 1].seniorY !== null ? (
                  <circle
                    cx={valueGeometry.coords[valueGeometry.coords.length - 1].x}
                    cy={valueGeometry.coords[valueGeometry.coords.length - 1].seniorY ?? 0}
                    r="3.4"
                    fill={SENIOR_COLOR}
                    stroke="var(--color-app-bg)"
                    strokeWidth="1.5"
                  />
                ) : null}
                <circle
                  cx={valueGeometry.coords[valueGeometry.coords.length - 1].x}
                  cy={valueGeometry.coords[valueGeometry.coords.length - 1].y}
                  r="7"
                  fill={isMultiTranche ? JUNIOR_COLOR : valueStrokeColor}
                  fillOpacity="0.2"
                />
                <circle
                  cx={valueGeometry.coords[valueGeometry.coords.length - 1].x}
                  cy={valueGeometry.coords[valueGeometry.coords.length - 1].y}
                  r="3.8"
                  fill={isMultiTranche ? JUNIOR_COLOR : valueStrokeColor}
                  stroke="var(--color-app-bg)"
                  strokeWidth="1.6"
                />
              </g>
            )}
          </svg>

          <div className="mt-3 flex flex-wrap items-center justify-between gap-2 text-[11px] text-content-tertiary">
            <span>
              Mark-to-market value of current attributed shares ({singleTrancheLabel}) priced at each
              hourly <code className="font-mono">convertToAssets</code> snapshot (not historical
              realized PnL; excludes exit fees).
            </span>
            {isMultiTranche || valueGeometry.hasDepositMarkers || valueGeometry.hasRedeemMarkers ? (
              <span className="inline-flex flex-wrap items-center gap-3 font-mono">
                {isMultiTranche ? (
                  <>
                    <span className="inline-flex items-center gap-1.5 text-chart-gold">
                      <span
                        aria-hidden="true"
                        className="inline-block h-2.5 w-2.5 border border-chart-gold bg-chart-gold/25"
                      />
                      Senior
                      {valueGeometry.seniorSharePct !== null
                        ? ` (${valueGeometry.seniorSharePct.toFixed(1)}%)`
                        : ''}
                    </span>
                    <span className="inline-flex items-center gap-1.5 text-chart-accent">
                      <span
                        aria-hidden="true"
                        className="inline-block h-2.5 w-2.5 border border-chart-accent bg-chart-accent/25"
                      />
                      Junior
                      {valueGeometry.juniorSharePct !== null
                        ? ` (${valueGeometry.juniorSharePct.toFixed(1)}%)`
                        : ''}
                    </span>
                  </>
                ) : null}
                {valueGeometry.hasDepositMarkers ? (
                  <span className="inline-flex items-center gap-1.5 text-chart-gold">
                    <span
                      aria-hidden="true"
                      className="inline-block h-2 w-2 rotate-45 border border-chart-gold bg-app-bg"
                    />
                    {firstEvent && !firstEvent.isRedeem ? eventLabel : 'Deposit event'}
                  </span>
                ) : null}
                {valueGeometry.hasRedeemMarkers ? (
                  <span className="inline-flex items-center gap-1.5 text-brand-orange">
                    <span
                      aria-hidden="true"
                      className="inline-block h-2 w-2 rotate-45 border border-brand-orange bg-app-bg"
                    />
                    {firstEvent?.isRedeem ? eventLabel : 'Redeem event'}
                  </span>
                ) : null}
              </span>
            ) : null}
          </div>
        </div>
      ) : mode === 'price' && priceGeometry && priceGeometry.coords.length > 0 ? (
        <div ref={chartBoxRef} className="px-4 pb-3 pt-4 sm:px-5">
          <svg
            viewBox={`0 0 ${String(chartWidth)} ${String(CHART_HEIGHT)}`}
            style={{ height: `${String(CHART_HEIGHT)}px` }}
            role="img"
            aria-label={`${singleTrancheLabel} ${useReturnScale ? 'share return' : 'share price'} chart over ${range}`}
            className="block w-full select-none overflow-visible"
            onPointerMove={handlePointerMove}
            onPointerLeave={() => {
              setHoveredIndex(null)
            }}
          >
            <defs>
              <linearGradient id={`${gradientId}-price`} x1="0" y1="0" x2="0" y2="1">
                <stop
                  offset="0%"
                  stopColor={series.hasSenior && !series.hasJunior ? SENIOR_COLOR : JUNIOR_COLOR}
                  stopOpacity="0.22"
                />
                <stop
                  offset="100%"
                  stopColor={series.hasSenior && !series.hasJunior ? SENIOR_COLOR : JUNIOR_COLOR}
                  stopOpacity="0.01"
                />
              </linearGradient>
            </defs>

            <ChartTimeAxis
              start={priceGeometry.minTs}
              end={priceGeometry.maxTs}
              left={PAD_LEFT}
              right={priceGeometry.plotRight}
              top={PAD_TOP}
              bottom={priceGeometry.plotBottom}
            />

            {priceGeometry.yTicks.map((tick, idx) => (
              <g key={`phy-${String(idx)}`}>
                <line
                  x1={PAD_LEFT}
                  x2={priceGeometry.plotRight}
                  y1={tick.y}
                  y2={tick.y}
                  stroke="currentColor"
                  strokeOpacity={idx === 0 || idx === priceGeometry.yTicks.length - 1 ? '0.14' : '0.09'}
                  strokeDasharray={idx === priceGeometry.yTicks.length - 1 ? undefined : '3 4'}
                />
                <text
                  x={priceGeometry.plotRight + 10}
                  y={tick.y + 3.5}
                  textAnchor="start"
                  className="fill-content-tertiary font-mono text-[11px]"
                >
                  {tick.label}
                </text>
              </g>
            ))}

            {priceGeometry.zeroY !== null ? (
              <line
                x1={PAD_LEFT}
                x2={priceGeometry.plotRight}
                y1={priceGeometry.zeroY}
                y2={priceGeometry.zeroY}
                stroke="var(--color-chart-accent)"
                strokeOpacity="0.35"
                strokeDasharray="4 4"
              />
            ) : null}

            {priceGeometry.singleAreaPath ? (
              <path d={priceGeometry.singleAreaPath} fill={`url(#${gradientId}-price)`} />
            ) : null}

            {series.hasSenior && priceGeometry.seniorLinePath ? (
              <path
                d={priceGeometry.seniorLinePath}
                fill="none"
                stroke={SENIOR_COLOR}
                strokeWidth="2.2"
                strokeLinejoin="round"
                strokeLinecap="round"
              />
            ) : null}

            {series.hasJunior && priceGeometry.juniorLinePath ? (
              <path
                d={priceGeometry.juniorLinePath}
                fill="none"
                stroke={JUNIOR_COLOR}
                strokeWidth="2.2"
                strokeLinejoin="round"
                strokeLinecap="round"
              />
            ) : null}

            {activePricePoint ? (
              <g>
                <line
                  x1={activePricePoint.x}
                  x2={activePricePoint.x}
                  y1={PAD_TOP}
                  y2={priceGeometry.plotBottom}
                  stroke="var(--color-chart-accent)"
                  strokeOpacity="0.45"
                  strokeDasharray="2 3"
                />
                {activePricePoint.seniorY !== null ? (
                  <circle
                    cx={activePricePoint.x}
                    cy={activePricePoint.seniorY}
                    r="4.5"
                    fill={SENIOR_COLOR}
                    stroke="var(--color-app-bg)"
                    strokeWidth="2"
                  />
                ) : null}
                {activePricePoint.juniorY !== null ? (
                  <circle
                    cx={activePricePoint.x}
                    cy={activePricePoint.juniorY}
                    r="4.5"
                    fill={JUNIOR_COLOR}
                    stroke="var(--color-app-bg)"
                    strokeWidth="2"
                  />
                ) : null}
              </g>
            ) : null}
          </svg>

          <div className="mt-3 flex flex-wrap items-center justify-between gap-2 text-[11px] text-content-tertiary">
            <span>
              {useReturnScale
                ? `Indexed percentage change from ${rangeLabel} window start (canonical convertToAssets).`
                : `Hourly canonical convertToAssets share price in ${assetSymbol}/share.`}
            </span>
            {isMultiTranche ? (
              <div className="flex flex-wrap items-center gap-3">
                <span className="inline-flex items-center gap-3 font-mono">
                  <span className="inline-flex items-center gap-1.5 text-chart-gold">
                    <span className="inline-block h-0.5 w-3 bg-chart-gold" />
                    Senior
                  </span>
                  <span className="inline-flex items-center gap-1.5 text-chart-accent">
                    <span className="inline-block h-0.5 w-3 bg-chart-accent" />
                    Junior
                  </span>
                </span>
                <SlidingGroup
                  indicatorClassName={SELECTED_CONTROL}
                  role="group"
                  aria-label="Share price Y-axis scale"
                  className="inline-flex border border-brand-border/30 bg-app-bg p-0.5 font-mono text-[11px]"
                >
                  <button
                    type="button"
                    aria-pressed={priceScale === 'return'}
                    onClick={() => {
                      setPriceScale('return')
                    }}
                    className={`cursor-pointer px-2 py-0.5 max-sm:min-h-9 font-semibold transition-colors ${
                      priceScale === 'return'
                        ? 'text-brand-peach'
                        : 'text-content-secondary hover:text-content-primary'
                    }`}
                  >
                    % Return
                  </button>
                  <button
                    type="button"
                    aria-pressed={priceScale === 'price'}
                    onClick={() => {
                      setPriceScale('price')
                    }}
                    className={`cursor-pointer px-2 py-0.5 max-sm:min-h-9 font-semibold transition-colors ${
                      priceScale === 'price'
                        ? 'text-brand-peach'
                        : 'text-content-secondary hover:text-content-primary'
                    }`}
                  >
                    {assetSymbol}
                  </button>
                </SlidingGroup>
              </div>
            ) : null}
          </div>
        </div>
      ) : (
        <EmptyState
          title="Awaiting hourly vault snapshots"
          message="Vault share price history will populate once hourly snapshots are indexed for this deployment."
        />
      )}
    </Panel>
  )
}
