import { useMessages } from '../i18n/position'
import { useId, useMemo, useState } from 'react'
import {
  rawToDisplayPrice,
  type PositionLifecycleDetail,
  type PositionPricePoint,
  type PositionProtectionEvent,
  type PositionStepEvent,
} from '../api/positions'
import { chartInspection } from './chartInspection'
import { useContainerWidth } from '../hooks/useContainerWidth'
import { ChartTimeAxis } from './ChartTimeAxis'
import { EmptyState, Panel, Pnl } from './ui'
import { SlidingGroup } from './SlidingGroup'
import { ThresholdGradient } from './ThresholdGradient'

interface PositionLifecycleChartProps {
  position: PositionLifecycleDetail
  priceSeries: PositionPricePoint[]
  events: PositionStepEvent[]
  protections: PositionProtectionEvent[]
}

type LifecycleChartMode = 'price' | 'pnl' | 'leverage'

const DEFAULT_WIDTH = 1040
const HEIGHT = 260
const PAD_LEFT = 12
const PAD_RIGHT = 74
const PAD_TOP = 18
const PAD_BOTTOM = 34

function parseUsdg(raw: string): number {
  const n = Number(raw)
  return Number.isFinite(n) ? n / 1_000_000 : 0
}

const eventKeys = {
  open: { label: 'position.openScaleIn', color: 'var(--color-chart-violet)' },
  margin: { label: 'analytics.addMargin', color: 'var(--color-chart-gold)' },
  close: { label: 'position.partialClose2', color: 'var(--color-chart-accent)' },
  liquidation: { label: 'analytics.liquidated', color: 'var(--color-negative)' },
} as const

function eventKey(action: string) {
  if (action === 'Open' || action === 'Scale-in') return eventKeys.open
  if (action === 'Add margin') return eventKeys.margin
  if (action === 'Liquidated') return eventKeys.liquidation
  return eventKeys.close
}

function extractProtectionLevels(protections: PositionProtectionEvent[]): {
  tpPrice: number | null
  slPrice: number | null
} {
  let tpPrice: number | null = null
  let slPrice: number | null = null
  for (const ev of protections) {
    const snap = ev.snapshot
    const triggerRaw =
      typeof snap.triggerPrice === 'string'
        ? snap.triggerPrice
        : typeof snap.triggerPrice === 'number'
          ? String(snap.triggerPrice)
          : null
    const display = rawToDisplayPrice(triggerRaw)
    if (display == null) continue
    const kind = typeof snap.kind === 'string' ? snap.kind.toLowerCase() : ''
    if (kind.includes('profit') || kind === 'tp' || kind === '0') {
      tpPrice = display
    } else if (kind.includes('loss') || kind === 'sl' || kind === '1') {
      slPrice = display
    }
  }
  return { tpPrice, slPrice }
}

export function PositionLifecycleChart({
  position,
  priceSeries,
  events,
  protections,
}: PositionLifecycleChartProps) {
  const i18n = useMessages()
  const [mode, setMode] = useState<LifecycleChartMode>('price')
  const [hoveredIdx, setHoveredIdx] = useState<number | null>(null)
  const [chartBoxRef, chartWidth] = useContainerWidth(DEFAULT_WIDTH)
  const gradBaseId = useId().replace(/:/g, '')

  const plotW = chartWidth - PAD_LEFT - PAD_RIGHT
  const plotH = HEIGHT - PAD_TOP - PAD_BOTTOM

  const series = useMemo(() => {
    if (priceSeries.length > 0) return priceSeries
    // Fallback to fill events if candle series is empty
    return events
      .filter((ev) => ev.price != null)
      .map((ev) => ({
        timestamp: ev.timestamp,
        occurredAt: ev.occurredAt,
        rawPrice: ev.price ?? position.entryPrice,
        rawHigh: ev.price ?? position.entryPrice,
        rawLow: ev.price ?? position.entryPrice,
        unrealizedPnlAssets: ev.pnlAssets ?? '0',
        positionSize: ev.resultingSize,
        leverageX100: ev.resultingLeverageX100,
        liquidationPrice: ev.resultingLiquidationPrice ?? position.liquidationPrice,
        distanceToLiquidationBps: null,
      }))
  }, [priceSeries, events, position])

  const entryDisplay = rawToDisplayPrice(position.entryPrice)
  const liqDisplay = rawToDisplayPrice(position.liquidationPrice)
  const mfeDisplay = rawToDisplayPrice(position.mfePrice)
  const maeDisplay = rawToDisplayPrice(position.maePrice)
  const { tpPrice, slPrice } = useMemo(
    () => extractProtectionLevels(protections),
    [protections],
  )

  const chart = useMemo(() => {
    if (series.length === 0) return null
    const minTs = series[0].timestamp
    const maxTs = series[series.length - 1].timestamp
    const spanTs = Math.max(1, maxTs - minTs)

    const xOf = (ts: number) =>
      series.length === 1
        ? PAD_LEFT + plotW / 2
        : PAD_LEFT + Math.max(0, Math.min(1, (ts - minTs) / spanTs)) * plotW

    if (mode === 'price') {
      const prices = series.map((pt) => rawToDisplayPrice(pt.rawPrice) ?? entryDisplay ?? 1)
      const highs = series.map((pt) => rawToDisplayPrice(pt.rawLow) ?? rawToDisplayPrice(pt.rawPrice) ?? 1)
      const lows = series.map((pt) => rawToDisplayPrice(pt.rawHigh) ?? rawToDisplayPrice(pt.rawPrice) ?? 1)
      const coreValues = [
        ...prices,
        ...highs,
        ...lows,
        ...(entryDisplay != null ? [entryDisplay] : []),
        ...(mfeDisplay != null ? [mfeDisplay] : []),
        ...(maeDisplay != null ? [maeDisplay] : []),
      ]
      let minP = Math.min(...coreValues)
      let maxP = Math.max(...coreValues)
      const baseSpan = Math.max(maxP - minP, 0.002)

      // Include TP/SL/Liq lines on chart only if reasonably near price action (keeps curve readable!)
      const liqPlotVal =
        liqDisplay != null &&
        liqDisplay >= minP - baseSpan * 1.1 &&
        liqDisplay <= maxP + baseSpan * 1.1
          ? liqDisplay
          : null
      const tpPlotVal =
        tpPrice != null && tpPrice >= minP - baseSpan * 1.1 && tpPrice <= maxP + baseSpan * 1.1
          ? tpPrice
          : null
      const slPlotVal =
        slPrice != null && slPrice >= minP - baseSpan * 1.1 && slPrice <= maxP + baseSpan * 1.1
          ? slPrice
          : null

      if (liqPlotVal != null) {
        minP = Math.min(minP, liqPlotVal)
        maxP = Math.max(maxP, liqPlotVal)
      }
      if (tpPlotVal != null) {
        minP = Math.min(minP, tpPlotVal)
        maxP = Math.max(maxP, tpPlotVal)
      }
      if (slPlotVal != null) {
        minP = Math.min(minP, slPlotVal)
        maxP = Math.max(maxP, slPlotVal)
      }

      const span = Math.max(maxP - minP, 0.002)
      const padMin = minP - span * 0.14
      const padMax = maxP + span * 0.14
      const yOf = (p: number) => PAD_TOP + plotH - ((p - padMin) / (padMax - padMin)) * plotH

      const coords = series.map((pt, i) => ({
        x: xOf(pt.timestamp),
        y: yOf(prices[i]),
        yHigh: yOf(highs[i]),
        yLow: yOf(lows[i]),
        pt,
      }))

      const linePath = coords
        .map((c, i) => `${i === 0 ? 'M' : 'L'}${c.x.toFixed(1)},${c.y.toFixed(1)}`)
        .join(' ')

      const bandPath =
        coords.length > 1
          ? [
              ...coords.map((c, i) => `${i === 0 ? 'M' : 'L'}${c.x.toFixed(1)},${c.yHigh.toFixed(1)}`),
              ...coords
                .slice()
                .reverse()
                .map((c) => `L${c.x.toFixed(1)},${c.yLow.toFixed(1)}`),
              'Z',
            ].join(' ')
          : ''

      const eventDots = events
        .map((ev) => {
          let disp = rawToDisplayPrice(ev.price)
          if (disp == null && series.length > 0) {
            // Place price-less events (e.g. Add margin) on the live mark curve at their timestamp
            let nearest = series[0]
            let bestDiff = Math.abs(nearest.timestamp - ev.timestamp)
            for (const pt of series) {
              const diff = Math.abs(pt.timestamp - ev.timestamp)
              if (diff < bestDiff) {
                bestDiff = diff
                nearest = pt
              }
            }
            disp = rawToDisplayPrice(nearest.rawPrice)
          }
          const finalDisp = disp ?? entryDisplay
          if (finalDisp == null) return null
          return {
            ev,
            x: xOf(ev.timestamp),
            y: yOf(finalDisp),
            key: eventKey(ev.action),
          }
        })
        .filter((d): d is NonNullable<typeof d> => d !== null)

      const refLines: { y: number; label: string; color: string; dashed?: boolean }[] = []
      if (entryDisplay != null) {
        refLines.push({
          y: yOf(entryDisplay),
          label: i18n.t('position.entry', { entryDisplay: i18n.fmt.decimal(entryDisplay, 4) }),
          color: 'var(--color-chart-accent)',
          dashed: true,
        })
      }
      if (liqPlotVal != null) {
        refLines.push({
          y: yOf(liqPlotVal),
          label: i18n.t('position.liqLiqplotval', { liqPlotVal: i18n.fmt.decimal(liqPlotVal, 4) }),
          color: 'var(--color-brand-orange)',
          dashed: true,
        })
      }
      if (tpPlotVal != null) {
        refLines.push({
          y: yOf(tpPlotVal),
          label: i18n.t('position.tpTpplotval', { tpPlotVal: i18n.fmt.decimal(tpPlotVal, 4) }),
          color: 'var(--color-positive-dark)',
          dashed: true,
        })
      }
      if (slPlotVal != null) {
        refLines.push({
          y: yOf(slPlotVal),
          label: i18n.t('position.slSlplotval', { slPlotVal: i18n.fmt.decimal(slPlotVal, 4) }),
          color: 'var(--color-chart-gold)',
          dashed: true,
        })
      }

      const yTicks = [0, 0.5, 1].map((frac) => {
        const val = padMin + (padMax - padMin) * frac
        return { y: yOf(val), label: i18n.fmt.decimal(val, 4) }
      })

      const entryY = entryDisplay != null ? yOf(entryDisplay) : null
      const areaPath =
        entryY != null && coords.length > 1
          ? [
              `M${coords[0].x.toFixed(1)},${entryY.toFixed(1)}`,
              ...coords.map((c) => `L${c.x.toFixed(1)},${c.y.toFixed(1)}`),
              `L${coords[coords.length - 1].x.toFixed(1)},${entryY.toFixed(1)}`,
              'Z',
            ].join(' ')
          : ''

      return {
        coords,
        linePath,
        areaPath,
        bandPath,
        eventDots,
        refLines,
        yTicks,
        zeroY: null as number | null,
        splitBaselineY: entryY,
      }
    }

    if (mode === 'pnl') {
      const vals = series.map((pt) => parseUsdg(pt.unrealizedPnlAssets))
      const minV = Math.min(...vals, 0)
      const maxV = Math.max(...vals, 0)
      const span = Math.max(maxV - minV, 10)
      const padMin = minV - span * 0.14
      const padMax = maxV + span * 0.14
      const yOf = (v: number) => PAD_TOP + plotH - ((v - padMin) / (padMax - padMin)) * plotH
      const zeroY = yOf(0)

      const coords = series.map((pt, i) => ({
        x: xOf(pt.timestamp),
        y: yOf(vals[i]),
        yHigh: yOf(vals[i]),
        yLow: yOf(vals[i]),
        pt,
      }))
      const linePath = coords
        .map((c, i) => `${i === 0 ? 'M' : 'L'}${c.x.toFixed(1)},${c.y.toFixed(1)}`)
        .join(' ')
      const areaPath =
        coords.length > 1
          ? [
              `M${coords[0].x.toFixed(1)},${zeroY.toFixed(1)}`,
              ...coords.map((c) => `L${c.x.toFixed(1)},${c.y.toFixed(1)}`),
              `L${coords[coords.length - 1].x.toFixed(1)},${zeroY.toFixed(1)}`,
              'Z',
            ].join(' ')
          : ''

      const yTicks = [padMax, 0, padMin].map((v) => ({
        y: yOf(v),
        label: `${v > 0 ? '+' : ''}${i18n.fmt.decimal(v, 0)}`,
      }))

      return {
        coords,
        linePath,
        areaPath,
        bandPath: '',
        eventDots: [],
        refLines: [],
        yTicks,
        zeroY,
        splitBaselineY: zeroY,
      }
    }

    // Leverage mode
    const vals = series.map((pt) => pt.leverageX100 / 100)
    const maxLev = Math.max(...vals, 5)
    const ceiling = Math.ceil((maxLev * 1.15) / 5) * 5
    const yOf = (v: number) => PAD_TOP + plotH - (v / Math.max(ceiling, 1)) * plotH

    const coords = series.map((pt, i) => ({
      x: xOf(pt.timestamp),
      y: yOf(vals[i]),
      yHigh: yOf(vals[i]),
      yLow: yOf(vals[i]),
      pt,
    }))
    let linePath = `M${coords[0].x.toFixed(1)},${coords[0].y.toFixed(1)}`
    for (let i = 1; i < coords.length; i += 1) {
      linePath += ` H${coords[i].x.toFixed(1)} V${coords[i].y.toFixed(1)}`
    }
    const yTicks = [ceiling, ceiling / 2, 0].map((v) => ({
      y: yOf(v),
      label: `${i18n.fmt.decimal(v, 0)}×`,
    }))

    return {
      coords,
      linePath,
      areaPath: '',
      bandPath: '',
      eventDots: [],
      refLines: [],
      yTicks,
      zeroY: yOf(0),
      splitBaselineY: null as number | null,
    }
  }, [i18n, series, events, mode, entryDisplay, liqDisplay, mfeDisplay, maeDisplay, tpPrice, slPrice, plotW, plotH])

  const activeIdx =
    hoveredIdx !== null && hoveredIdx >= 0 && hoveredIdx < series.length ? hoveredIdx : series.length - 1
  const activePt = series.at(activeIdx)
  const activeLiqBuf = i18n.fmt.classifyLiquidationBuffer(activePt?.distanceToLiquidationBps)

  return (
    <Panel className="p-4 sm:p-6">
      <div className="flex flex-col justify-between gap-3 lg:flex-row lg:items-start">
        <div>
          <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
            {i18n.t('position.positionPricePathRiskTrajectory')}
          </p>
          <p className="mt-1 text-xs text-content-tertiary">
            {mode === 'price'
              ? i18n.t('position.realIndexedPlxyOracleMarkCurve')
              : mode === 'pnl'
                ? i18n.t('position.markToMarketUnrealizedPnlProgression', { assetSymbol: i18n.assetSymbol })
                : i18n.t('position.effectivePositionLeverageAcrossScaleIns')}
          </p>
        </div>

        <SlidingGroup
          className="flex max-w-full flex-wrap items-stretch gap-1 lg:shrink-0"
          role="group"
          aria-label={i18n.t('position.positionChartView')}
        >
          {(
            [
              ['price', i18n.t('position.priceLevels')],
              ['pnl', i18n.t('position.unrealizedView')],
              ['leverage', i18n.t('analytics.leverageAxis')],
            ] as const
          ).map(([id, label]) => (
            <button
              key={id}
              type="button"
              aria-pressed={mode === id}
              onClick={() => {
                setMode(id)
                setHoveredIdx(null)
              }}
              className={`min-h-touch min-w-0 flex-auto wrap-anywhere border px-3 py-1.5 text-xs font-semibold transition-colors lg:min-h-control ${
                mode === id
                  ? 'border-transparent text-brand-peach'
                  : 'border-brand-border/35 text-content-secondary hover:border-brand-peach/60 hover:text-content-primary'
              }`}
            >
              {label}
            </button>
          ))}
        </SlidingGroup>
      </div>

      {!chart || !activePt ? (
        <div className="mt-4">
          <EmptyState
            title={i18n.t('position.pricePathUnavailable')}
            message={i18n.t('position.noHistoricalBasketOracleObservationsOverlapped')}
          />
        </div>
      ) : (
        <div className="mt-4 space-y-3">
          {/* Calm single-line readout bar */}
          <div className="flex flex-wrap items-center justify-between gap-3 border border-brand-border/20 bg-app-bg px-4 py-2 text-xs">
            <span className="font-mono text-content-tertiary">{i18n.fmt.formatUtc(activePt.occurredAt)}</span>
            <div className="flex flex-wrap items-center gap-x-4 gap-y-1.5 font-mono tabular-nums">
              <span>
                <span className="text-content-tertiary">{i18n.t('analytics.mark')}</span>
                <span className="font-semibold text-content-primary">
                  {i18n.fmt.formatPrice(activePt.rawPrice)}
                </span>
              </span>
              <span>
                <span className="text-content-tertiary">{i18n.t('analytics.upnl')}</span>
                <Pnl value={activePt.unrealizedPnlAssets} className="font-semibold" />
              </span>
              <span>
                <span className="text-content-tertiary">{i18n.t('position.lev')}</span>
                <span className="font-semibold text-chart-accent">
                  {i18n.fmt.formatLeverageX100(activePt.leverageX100)}
                </span>
              </span>
              <span>
                <span className="text-content-tertiary">{i18n.t('position.liqBuf')}</span>
                <span className="text-content-primary">{activeLiqBuf.text}</span>
              </span>
            </div>
          </div>

          <div ref={chartBoxRef} className="w-full border border-brand-border/20 bg-app-bg p-2">
            {(() => {
              const splitY = chart.splitBaselineY
              const hasSplit = splitY != null && (mode === 'pnl' || mode === 'price')

              const strokeGradId = `${gradBaseId}-stroke`
              const fillGradId = `${gradBaseId}-fill`
              const activePnl = parseUsdg(activePt.unrealizedPnlAssets)
              const activeDotColor =
                mode === 'leverage' || activePnl === 0
                  ? 'var(--color-chart-accent)'
                  : activePnl < 0 ? 'var(--color-negative)' : 'var(--color-positive-dark)'

              return (
                <svg
                  viewBox={`0 0 ${String(chartWidth)} ${String(HEIGHT)}`}
                  style={{ height: `${String(HEIGHT)}px` }}
                  className="block w-full cursor-crosshair touch-pan-y touch-pinch-zoom select-none overflow-visible"
                  aria-label={i18n.t('position.positionTrajectoryChart', { mode: i18n.code(mode) })}
                  {...chartInspection({
                    count: series.length,
                    index: activeIdx,
                    width: chartWidth,
                    select: setHoveredIdx,
                    xAt: (i) => chart.coords[i].x,
                    valueText: i18n.t('position.markUnrealizedPLLeverage', {
                      occurredAt: i18n.fmt.formatUtc(activePt.occurredAt),
                      rawPrice: i18n.fmt.formatPrice(activePt.rawPrice),
                      unrealizedPnlAssets: i18n.fmt.formatSignedAssets(activePt.unrealizedPnlAssets),
                      leverageX100: i18n.fmt.formatLeverageX100(activePt.leverageX100),
                    }),
                  })}
                >
                  {hasSplit && (
                    <ThresholdGradient id={gradBaseId} top={PAD_TOP} bottom={PAD_TOP + plotH} baseline={splitY}
                      inverted={mode === 'price' && position.side === 'short'} />
                  )}

                  <ChartTimeAxis
                    start={chart.coords[0].pt.timestamp}
                    end={chart.coords[chart.coords.length - 1].pt.timestamp}
                    left={PAD_LEFT}
                    right={PAD_LEFT + plotW}
                    top={PAD_TOP}
                    bottom={PAD_TOP + plotH}
                  />
                  {/* Subtle Y gridlines */}
                  {chart.yTicks.map((tick, i) => (
                    <g key={`yt-${String(i)}`}>
                      <line
                        x1={PAD_LEFT}
                        y1={tick.y}
                        x2={chartWidth - PAD_RIGHT}
                        y2={tick.y}
                        stroke="currentColor"
                        className="text-brand-border/20"
                        strokeWidth={1}
                      />
                      <text
                        x={chartWidth - PAD_RIGHT + 8}
                        y={tick.y + 3}
                        className="fill-content-tertiary font-mono text-2xs"
                      >
                        {tick.label}
                      </text>
                    </g>
                  ))}

                  {/* Zero line in PnL mode */}
                  {chart.zeroY != null ? (
                    <line
                      x1={PAD_LEFT}
                      y1={chart.zeroY}
                      x2={chartWidth - PAD_RIGHT}
                      y2={chart.zeroY}
                      stroke="var(--color-content-tertiary)"
                      strokeOpacity={0.45}
                      strokeDasharray="4 4"
                    />
                  ) : null}

                  {/* Reference price levels (Entry / Liq / TP / SL) */}
                  {chart.refLines.map((rl) => (
                    <line
                      key={rl.label}
                      x1={PAD_LEFT}
                      y1={rl.y}
                      x2={chartWidth - PAD_RIGHT}
                      y2={rl.y}
                      stroke={rl.color}
                      strokeOpacity={0.65}
                      strokeDasharray={rl.dashed ? '5 4' : undefined}
                      strokeWidth={1.25}
                    />
                  ))}

                  {/* High/Low candle band */}
                  {chart.bandPath ? (
                    <path d={chart.bandPath} fill="var(--color-chart-accent)" fillOpacity={0.09} />
                  ) : null}

                  {/* Translucent split green / orange area to baseline */}
                  {hasSplit && chart.areaPath ? (
                    <path d={chart.areaPath} fill={`url(#${fillGradId})`} />
                  ) : null}

                  {/* Primary line: split green above profit threshold / brand orange below */}
                  <path
                    d={chart.linePath}
                    fill="none"
                    stroke={hasSplit ? `url(#${strokeGradId})` : 'var(--color-chart-accent)'}
                    strokeWidth={2}
                    strokeLinejoin="round"
                  />

                  {/* Event markers (Open / Scale-in / Margin + / Partial Close / Close / Liq) */}
                  {chart.eventDots.map((dot) => (
                    <g key={dot.ev.id}>
                      <circle
                        cx={dot.x}
                        cy={dot.y}
                        r={5.5}
                        fill={dot.key.color}
                        stroke="var(--color-app-bg)"
                        strokeWidth={1.75}
                      >
                        <title>
                          {`${i18n.activity(dot.ev.action)} @ ${i18n.fmt.formatPrice(dot.ev.price)} (${i18n.fmt.formatUtc(dot.ev.occurredAt)})`}
                        </title>
                      </circle>
                    </g>
                  ))}

                  {/* Active crosshair */}
                  {chart.coords[activeIdx] ? (
                    <g>
                      <line
                        x1={chart.coords[activeIdx].x}
                        y1={PAD_TOP}
                        x2={chart.coords[activeIdx].x}
                        y2={PAD_TOP + plotH}
                        stroke="var(--color-chart-accent)"
                        strokeOpacity={0.45}
                        strokeDasharray="3 3"
                      />
                      <circle
                        cx={chart.coords[activeIdx].x}
                        cy={chart.coords[activeIdx].y}
                        r={4.5}
                        fill={activeDotColor}
                        stroke="var(--color-app-bg)"
                        strokeWidth={1.5}
                      />
                    </g>
                  ) : null}
                </svg>
              )
            })()}
          </div>

          {chart.refLines.length > 0 ? (
            <div className="flex flex-wrap gap-x-4 gap-y-1.5 font-mono text-xs">
              {chart.refLines.map((level) => (
                <span key={level.label} className="inline-flex items-center gap-1.5" style={{ color: level.color }}>
                  <span className="w-4 border-t border-dashed" />
                  {level.label}
                </span>
              ))}
            </div>
          ) : null}
          <div className="flex flex-wrap items-center justify-between gap-2 text-xs text-content-tertiary">
            {chart.eventDots.length > 0 && (
              <div className="flex flex-wrap items-center gap-x-4 gap-y-1.5">
                {Object.values(eventKeys)
                  .filter((key) => chart.eventDots.some((dot) => dot.key === key))
                  .map((key) => (
                    <span key={key.label} className="inline-flex items-center gap-1.5">
                      <span
                        className="inline-block h-2.5 w-2.5 rounded-full"
                        style={{ backgroundColor: key.color }}
                      />
                      {i18n.t(key.label)}
                    </span>
                  ))}
              </div>
            )}
            <span className="font-mono">
              {i18n.t('position.peakNotional', {
                peakNotionalAssets: i18n.fmt.formatCompactAssets(position.peakNotionalAssets),
              })}
            </span>
          </div>
        </div>
      )}
    </Panel>
  )
}
