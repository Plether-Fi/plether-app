import { useContainerWidth } from '../hooks/useContainerWidth'
import { chartInspection } from './chartInspection'
import { type Messages, useMessages } from '../i18n/liquidity'
import { useId, useMemo, useState } from 'react'
import { InsightsApiError } from '../api/client'
import type { LiquiditySolvencyResponse } from '../api/liquidity'
import type { MarketFadRiskResponse } from '../api/positions'
import { buildLpPayoffCurve, type PayoffCurvePoint, type PayoffRangeId } from '../utils/lpPayoffCurve'
import { EmptyState, ErrorState, LoadingState, Panel } from './ui'
import { SlidingGroup } from './SlidingGroup'

export interface PoolPayoffCurveSectionProps {
  solvency: LiquiditySolvencyResponse | undefined
  fadRisk: MarketFadRiskResponse | undefined
  isLoading: boolean
  isError: boolean
  error?: Error | null
  onRetry?: () => void
}

function getRangeOptions(i18n: Messages): readonly { id: PayoffRangeId; label: string }[] {
  return [
    { id: '2pct', label: '±' + i18n.fmt.percent(2, 0) },
    { id: '5pct', label: '±' + i18n.fmt.percent(5, 0) },
    { id: '15pct', label: '±' + i18n.fmt.percent(15, 0) },
    { id: 'full', label: i18n.t('liquidity.full') },
  ]
}

function getShockPresets(i18n: Messages): readonly { pct: number; label: string }[] {
  return [
    { pct: -5, label: i18n.fmt.percent(-5, 0, true) },
    { pct: -2, label: i18n.fmt.percent(-2, 0, true) },
    { pct: 0, label: i18n.t('analytics.live') },
    { pct: 2, label: i18n.fmt.percent(2, 0, true) },
    { pct: 5, label: i18n.fmt.percent(5, 0, true) },
  ]
}

function formatDisplayMark(i18n: Messages, price: number): string {
  return i18n.fmt.decimal(price, 4)
}

function formatShockPct(i18n: Messages, pct: number): string {
  if (Math.abs(pct) < 0.005) return i18n.t('analytics.live')
  const sign = pct > 0 ? '+' : ''
  return `${sign}${i18n.fmt.percent(pct, 2)}`
}

function formatMultiple(i18n: Messages, mult: number | null): string {
  if (mult == null || !Number.isFinite(mult)) return '∞'
  if (mult >= 100) return `${i18n.fmt.decimal(mult, 0)}×`
  return `${i18n.fmt.decimal(mult, 2)}×`
}

function formatAxisUsdg(i18n: Messages, rawAssets: number): string {
  const usdg = rawAssets / 1e6
  if (!Number.isFinite(usdg)) return '0'
  const abs = Math.abs(usdg)
  if (abs < 0.5) return '0'
  const sign = usdg > 0 ? '+' : '−'
  if (abs >= 1_000_000) return i18n.t('analytics.signAbsM', { sign, abs: i18n.fmt.decimal(abs / 1_000_000, 1) })
  if (abs >= 1_000) return i18n.t('analytics.signAbsK', { sign, abs: i18n.fmt.decimal(abs / 1_000, 1) })
  return `${sign}${i18n.fmt.number(Math.round(abs))}`
}

function nearestPointByShock(
  points: readonly PayoffCurvePoint[],
  targetShockPct: number,
): number {
  let bestIdx = 0
  let bestDiff = Infinity
  for (let i = 0; i < points.length; i += 1) {
    const diff = Math.abs(points[i].shockPct - targetShockPct)
    if (diff < bestDiff) {
      bestDiff = diff
      bestIdx = i
    }
  }
  return bestIdx
}

export function PoolPayoffCurveSection({
  solvency,
  fadRisk,
  isLoading,
  isError,
  error,
  onRetry,
}: PoolPayoffCurveSectionProps) {
  const i18n = useMessages()
  const headingId = useId()
  const [chartRef, width] = useContainerWidth(920)
  const [range, setRange] = useState<PayoffRangeId>('5pct')
  const [selection, setSelection] = useState<
    { kind: 'index'; index: number } | { kind: 'shock'; pct: number } | null
  >(null)
  const [showPostFad, setShowPostFad] = useState(false)

  const awaitingDeploy = error instanceof InsightsApiError && error.status === 404

  const curve = useMemo(() => {
    if (!solvency || !fadRisk) return null
    const liveMarkRaw = solvency.solvency.markPrice ?? fadRisk.markPrice
    const poolTotalAssets = solvency.solvency.poolTotalAssets ?? '0'
    const capRaw = solvency.custodyAudit?.navBookParity.bookCapPrice ?? '200000000'
    return buildLpPayoffCurve({
      positions: fadRisk.positions,
      liveMarkRaw,
      poolTotalAssets,
      capRaw,
      range,
    })
  }, [solvency, fadRisk, range])

  if (awaitingDeploy || (!isLoading && !isError && (!solvency || !fadRisk))) return null

  const selectedIndex =
    curve && selection
      ? selection.kind === 'index'
        ? selection.index
        : nearestPointByShock(curve.points, selection.pct)
      : null

  const activePoint: PayoffCurvePoint | null = curve
    ? selectedIndex != null && selectedIndex >= 0 && selectedIndex < curve.points.length
      ? curve.points[selectedIndex]
      : curve.livePoint
    : null

  const activePostFadPoint: PayoffCurvePoint | null = curve
    ? selectedIndex != null && selectedIndex >= 0 && selectedIndex < curve.postFadPoints.length
      ? curve.postFadPoints[selectedIndex]
      : curve.postFadLivePoint
    : null

  // SVG chart geometry
  const height = width < 480 ? 224 : 276
  const padRight = 24
  const padTop = 26
  const padBottom = 48
  const innerH = height - padTop - padBottom

  const minDisplay = curve ? curve.points[0].displayPrice : 0
  const maxDisplay = curve ? curve.points[curve.points.length - 1].displayPrice : 2
  const displaySpan = Math.max(maxDisplay - minDisplay, 1e-6)

  const postFadMinY =
    showPostFad && curve
      ? Math.min(0, ...curve.postFadPoints.map((pt) => pt.lpDeltaAssets))
      : 0
  const postFadMaxY =
    showPostFad && curve
      ? Math.max(0, ...curve.postFadPoints.map((pt) => pt.lpDeltaAssets))
      : 0
  const rawMinY = curve ? Math.min(0, curve.minLpDeltaAssets, postFadMinY) : -1
  const rawMaxY = curve ? Math.max(0, curve.maxLpDeltaAssets, postFadMaxY) : 1
  const ySpan = Math.max(rawMaxY - rawMinY, 1_000_000)
  const yMin = rawMinY - ySpan * 0.14
  const yMax = rawMaxY + ySpan * 0.14

  const yTicks = [0, 0.25, 0.5, 0.75, 1].map((frac) => {
    const value = yMin + (yMax - yMin) * frac
    return { value, label: formatAxisUsdg(i18n, value) }
  })
  const padLeft = 14 + Math.max(...yTicks.map((tick) => Array.from(tick.label).length)) * 7
  const innerW = width - padLeft - padRight
  const xTicks = innerW >= 320 ? [0, 0.25, 0.5, 0.75, 1] : innerW >= 150 ? [0, 0.5, 1] : [0, 1]
  const xForDisplay = (d: number) => padLeft + ((d - minDisplay) / displaySpan) * innerW
  const yForAssets = (a: number) => padTop + (1 - (a - yMin) / (yMax - yMin)) * innerH
  const zeroY = yForAssets(0)

  const linePath = curve
    ? curve.points
        .map(
          (pt, i) =>
            `${i === 0 ? 'M' : 'L'}${xForDisplay(pt.displayPrice).toFixed(1)},${yForAssets(pt.lpDeltaAssets).toFixed(1)}`,
        )
        .join(' ')
    : ''

  const postFadLinePath =
    showPostFad && curve
      ? curve.postFadPoints
          .map(
            (pt, i) =>
              `${i === 0 ? 'M' : 'L'}${xForDisplay(pt.displayPrice).toFixed(1)},${yForAssets(pt.lpDeltaAssets).toFixed(1)}`,
          )
          .join(' ')
      : ''

  const areaPath =
    curve && curve.points.length > 1
      ? `${linePath} L${xForDisplay(curve.points[curve.points.length - 1].displayPrice).toFixed(1)},${zeroY.toFixed(1)} L${xForDisplay(curve.points[0].displayPrice).toFixed(1)},${zeroY.toFixed(1)} Z`
      : ''

  const handleShockPreset = (pct: number) => {
    if (!curve) return
    if (Math.abs(pct) > 2 && range === '2pct') {
      setRange('5pct')
    }
    if (pct === 0) {
      setSelection(null)
      return
    }
    setSelection({ kind: 'shock', pct })
  }

  const onChainMaxLiabRaw = solvency?.solvency.maxDirectionalLiabilityAssets ?? null

  return (
    <section aria-labelledby={headingId} className="space-y-4">
      <div className="flex flex-wrap items-end justify-between gap-3">
        <div>
          <p className="font-mono text-xs font-semibold uppercase tracking-kicker text-brand-detail">
            {i18n.t('liquidity.lpStressTest')}
          </p>
          <h2 id={headingId} className="mt-1 text-xl font-semibold">
            {i18n.t('liquidity.lpPayoffSolvencyCurve')}
          </h2>
          <p className="mt-1 text-xs text-content-tertiary">
            {i18n.rich('liquidity.lpPoolPnlIfOpenPositions', {
              code: <code className="font-mono text-xs">PLXY</code>,
            })}
          </p>
        </div>

        {curve && curve.positionCount > 0 ? (
          <div className="flex flex-wrap items-center gap-2">
            <button
              type="button"
              onClick={() => {
                setShowPostFad((prev) => !prev)
              }}
              aria-pressed={showPostFad}
              className={`action-target gap-1.5 border px-2.5 py-1.5 font-mono text-xs transition-colors ${
                showPostFad
                  ? 'border-chart-violet/60 bg-chart-violet/15 font-semibold text-chart-violet'
                  : 'border-brand-border/30 bg-surface-panel text-content-secondary hover:border-chart-violet/40 hover:text-content-primary'
              }`}
            >
              <span
                className="inline-block h-0.5 w-3 border-t-2 border-dashed border-chart-violet"
                aria-hidden="true"
              />
              {i18n.rich('liquidity.postFad', {
                state:
                  curve.sweptAtFadCount > 0 ? (
                    <span className="text-2xs">
                      {i18n.t('liquidity.swept', { sweptAtFadCount: i18n.fmt.number(curve.sweptAtFadCount) })}
                    </span>
                  ) : null,
              })}
            </button>
            <SlidingGroup
              indicatorClassName="bg-brand-peach/20"
              className="inline-flex border border-brand-border/30 bg-surface-panel p-0.5 font-mono text-xs"
              role="group"
              aria-label={i18n.t('liquidity.payoffCurvePriceRange')}
            >
              {getRangeOptions(i18n).map((opt) => (
                <button
                  key={opt.id}
                  type="button"
                  onClick={() => {
                    setRange(opt.id)
                    setSelection(null)
                  }}
                  aria-pressed={range === opt.id}
                  className={`px-2.5 py-1 transition-colors ${
                    range === opt.id
                      ? 'font-semibold text-brand-peach'
                      : 'text-content-secondary hover:text-content-primary'
                  }`}
                >
                  {opt.label}
                </button>
              ))}
            </SlidingGroup>
          </div>
        ) : null}
      </div>

      {isLoading ? (
        <Panel>
          <LoadingState rows={4} />
        </Panel>
      ) : isError ? (
        <ErrorState
          title={i18n.t('liquidity.lpPayoffCurveUnavailable')}
          message={i18n.error(error, i18n.t('liquidity.liveOpenPositionExposureCouldNot'))}
          onRetry={onRetry}
        />
      ) : !curve || !activePoint ? (
        <Panel className="p-6">
          <EmptyState
            title={i18n.t('liquidity.livePayoffCurveUnavailable')}
            message={i18n.t('liquidity.waitingForLiveSolvencyAndOpen')}
          />
        </Panel>
      ) : curve.positionCount === 0 ? (
        <Panel className="p-6">
          <EmptyState
            title={i18n.t('liquidity.lpPayoffUnavailable')}
            message={i18n.t('liquidity.theFadScanReturnedNoPositions')}
          />
        </Panel>
      ) : (
        <Panel className="overflow-hidden">
          {/* Band 1: Unified Scenario Readout + Shock Presets */}
          <div className="flex flex-wrap items-center justify-between gap-4 border-b border-brand-border/20 bg-app-bg/45 px-5 py-3">
            <div className="space-y-1">
              <div className="flex flex-wrap items-baseline gap-x-4 gap-y-1 font-mono tabular-nums">
                <span className="inline-flex items-baseline gap-1.5">
                  <span className="text-xs uppercase tracking-wider text-content-tertiary">PLXY</span>
                  <strong className="text-base font-bold text-content-primary">
                    {formatDisplayMark(i18n, activePoint.displayPrice)}
                  </strong>
                  <span
                    className={`text-xs font-semibold ${
                      activePoint.isLiveMark
                        ? 'text-brand-peach'
                        : activePoint.shockPct > 0
                          ? 'text-positive'
                          : 'text-brand-orange'
                    }`}
                  >
                    {formatShockPct(i18n, activePoint.shockPct)}
                  </span>
                </span>

                <span className="text-content-tertiary" aria-hidden="true">
                  →
                </span>

                <span className="inline-flex items-baseline gap-1.5">
                  <span className="text-xs uppercase tracking-wider text-content-tertiary">
                    {i18n.t('liquidity.lpPnl')}
                  </span>
                  <strong
                    className={`text-base font-bold ${
                      activePoint.lpDeltaAssets > 0
                        ? 'text-positive'
                        : activePoint.lpDeltaAssets < 0
                          ? 'text-brand-orange'
                          : 'text-content-primary'
                    }`}
                  >
                    {i18n.fmt.formatSignedAssets(String(Math.round(activePoint.lpDeltaAssets)))}
                  </strong>
                </span>

                <span className="text-xs text-content-secondary">
                  <strong
                    className={
                      activePoint.solvencyMultiple != null && activePoint.solvencyMultiple < 1.2
                        ? 'text-brand-orange'
                        : 'text-positive'
                    }
                  >
                    {formatMultiple(i18n, activePoint.solvencyMultiple)}
                  </strong>
                  {i18n.t('liquidity.solvency')}
                </span>

                <span className="text-xs text-content-tertiary">
                  {i18n.t('liquidity.liquidatedcountPositioncountLiqState', {
                    liquidatedCount: i18n.fmt.number(activePoint.liquidatedCount),
                    positionCount: i18n.fmt.number(curve.positionCount),
                    state:
                      activePoint.cappedCount > 0
                        ? i18n.t('liquidity.capped', { cappedCount: i18n.fmt.number(activePoint.cappedCount) })
                        : '',
                  })}
                </span>
              </div>

              {showPostFad && activePostFadPoint ? (
                <div className="flex flex-wrap items-baseline gap-x-3 gap-y-0.5 font-mono text-xs tabular-nums text-chart-violet">
                  <span>
                    {i18n.t('liquidity.postFadSurviving', { survivingFadCount: i18n.fmt.number(curve.survivingFadCount) })}
                  </span>
                  <strong>
                    {i18n.fmt.formatSignedAssets(String(Math.round(activePostFadPoint.lpDeltaAssets)))}
                  </strong>
                  <span className="opacity-85">
                    {i18n.t('liquidity.solvencymultipleSolvency', {
                      solvencyMultiple: formatMultiple(i18n, activePostFadPoint.solvencyMultiple),
                    })}
                  </span>
                </div>
              ) : null}
            </div>

            <SlidingGroup
              role="group"
              aria-label={i18n.t('liquidity.shockPresets')}
              indicatorClassName="border border-brand-peach/50 bg-brand-peach/15"
              className="flex flex-wrap items-center gap-1 font-mono text-xs"
            >
              {getShockPresets(i18n).map((preset) => {
                const isActive =
                  preset.pct === 0 ? activePoint.isLiveMark : Math.abs(activePoint.shockPct - preset.pct) < 0.35
                return (
                  <button
                    key={preset.pct}
                    aria-pressed={isActive}
                    type="button"
                    onClick={() => {
                      handleShockPreset(preset.pct)
                    }}
                    className={`border px-2 py-0.5 text-xs transition-colors ${
                      isActive
                        ? 'border-transparent font-semibold text-brand-peach'
                        : 'border-brand-border/25 text-content-secondary hover:text-content-primary'
                    }`}
                  >
                    {preset.label}
                  </button>
                )
              })}
            </SlidingGroup>
          </div>

          {/* Band 2: Clean SVG Payoff Chart */}
          <div ref={chartRef} className="px-4 pb-2 pt-3 sm:px-5">
            <svg
              viewBox={`0 0 ${String(width)} ${String(height)}`}
              className="h-auto w-full cursor-crosshair touch-pan-y touch-pinch-zoom select-none"
              aria-label={i18n.t('liquidity.lpTerminalPayoffCurveAcrossOpen', {
                positionCount: curve.positionCount,
              })}
              {...chartInspection({
                count: curve.points.length,
                index: curve.points.indexOf(activePoint),
                width,
                xAt: (i) => xForDisplay(curve.points[i].displayPrice),
                select: (index) => {
                  setSelection(index == null ? null : { kind: 'index', index })
                },
                valueText: i18n.t('liquidity.payoffReadout', {
                  mark: formatDisplayMark(i18n, activePoint.displayPrice),
                  change: formatShockPct(i18n, activePoint.shockPct),
                  pnl: i18n.fmt.formatSignedAssets(String(Math.round(activePoint.lpDeltaAssets))),
                  multiple: formatMultiple(i18n, activePoint.solvencyMultiple),
                  count: i18n.fmt.number(activePoint.liquidatedCount),
                  total: i18n.fmt.number(curve.positionCount),
                }),
              })}
            >
              <defs>
                <clipPath id={`${headingId}-pos`}>
                  <rect x={padLeft} y={padTop} width={innerW} height={Math.max(0, zeroY - padTop)} />
                </clipPath>
                <clipPath id={`${headingId}-neg`}>
                  <rect
                    x={padLeft}
                    y={zeroY}
                    width={innerW}
                    height={Math.max(0, padTop + innerH - zeroY)}
                  />
                </clipPath>
                <linearGradient id={`${headingId}-pos-grad`} x1="0" y1="0" x2="0" y2="1">
                  <stop offset="0%" stopColor="var(--color-positive)" stopOpacity="0.28" />
                  <stop offset="100%" stopColor="var(--color-positive)" stopOpacity="0.03" />
                </linearGradient>
                <linearGradient id={`${headingId}-neg-grad`} x1="0" y1="0" x2="0" y2="1">
                  <stop offset="0%" stopColor="var(--color-brand-orange)" stopOpacity="0.05" />
                  <stop offset="100%" stopColor="var(--color-brand-orange)" stopOpacity="0.30" />
                </linearGradient>
              </defs>

              {/* Horizontal grid lines */}
              {yTicks.map(({ value, label }) => {
                const y = yForAssets(value)
                return (
                  <g key={value}>
                    <line
                      x1={padLeft}
                      x2={width - padRight}
                      y1={y}
                      y2={y}
                      stroke="var(--color-chart-accent)"
                      strokeOpacity="0.11"
                      strokeWidth="1"
                    />
                    <text
                      x={padLeft - 10}
                      y={y + 4}
                      textAnchor="end"
                      fill="var(--color-content-tertiary)"
                      fontSize="11"
                      fontFamily="ui-monospace, SFMono-Regular, Menlo, monospace"
                    >
                      {label}
                    </text>
                  </g>
                )
              })}

              {/* Zero baseline */}
              <line
                x1={padLeft}
                x2={width - padRight}
                y1={zeroY}
                y2={zeroY}
                stroke="var(--color-chart-accent)"
                strokeOpacity="0.35"
                strokeWidth="1.2"
              />

              {/* Positive (green) and Negative (Plether orange) shaded areas */}
              <path
                d={areaPath}
                fill={`url(#${headingId}-pos-grad)`}
                clipPath={`url(#${headingId}-pos)`}
              />
              <path
                d={areaPath}
                fill={`url(#${headingId}-neg-grad)`}
                clipPath={`url(#${headingId}-neg)`}
              />

              {/* Live payoff curve */}
              <path
                d={linePath}
                fill="none"
                stroke="var(--color-positive)"
                strokeWidth="2.4"
                clipPath={`url(#${headingId}-pos)`}
              />
              <path
                d={linePath}
                fill="none"
                stroke="var(--color-brand-orange)"
                strokeWidth="2.4"
                clipPath={`url(#${headingId}-neg)`}
              />

              {/* Optional Post-FAD overlay dashed curve */}
              {showPostFad && postFadLinePath ? (
                <path
                  d={postFadLinePath}
                  fill="none"
                  stroke="var(--color-chart-violet)"
                  strokeWidth="2.2"
                  strokeDasharray="6 4"
                  data-testid="post-fad-curve-path"
                />
              ) : null}

              {/* Live oracle mark vertical guide */}
              <line
                x1={xForDisplay(curve.liveMarkDisplay)}
                x2={xForDisplay(curve.liveMarkDisplay)}
                y1={padTop}
                y2={padTop + innerH}
                stroke="var(--color-chart-accent)"
                strokeOpacity="0.6"
                strokeWidth="1.2"
                strokeDasharray="4 4"
              />
              <text
                x={xForDisplay(curve.liveMarkDisplay)}
                y={padTop - 8}
                textAnchor="middle"
                fill="var(--color-chart-accent)"
                fontSize="10"
                fontWeight="700"
                fontFamily="ui-monospace, SFMono-Regular, Menlo, monospace"
              >
                {i18n.t('liquidity.live', { liveMarkDisplay: formatDisplayMark(i18n, curve.liveMarkDisplay) })}
              </text>

              {/* Kink dots where positions liquidate or cap */}
              {curve.points
                .filter((pt) => pt.isKink)
                .slice(0, 24)
                .map((pt) => (
                  <circle
                    key={`kink-${String(pt.rawPrice)}`}
                    cx={xForDisplay(pt.displayPrice)}
                    cy={yForAssets(pt.lpDeltaAssets)}
                    r="3"
                    fill="var(--color-chart-gold)"
                    fillOpacity="0.85"
                  >
                    <title>
                      {i18n.t('liquidity.liquidationCapKinkAt', {
                        displayPrice: formatDisplayMark(i18n, pt.displayPrice),
                      })}
                    </title>
                  </circle>
                ))}

              {/* Active cursor crosshair + dots */}
              <line
                x1={xForDisplay(activePoint.displayPrice)}
                x2={xForDisplay(activePoint.displayPrice)}
                y1={padTop}
                y2={padTop + innerH}
                stroke="var(--color-content-primary)"
                strokeOpacity="0.4"
                strokeWidth="1"
              />
              <circle
                cx={xForDisplay(activePoint.displayPrice)}
                cy={yForAssets(activePoint.lpDeltaAssets)}
                r="5.5"
                fill={activePoint.lpDeltaAssets >= 0 ? 'var(--color-positive)' : 'var(--color-brand-orange)'}
                stroke="var(--color-app-bg)"
                strokeWidth="2"
              />
              {showPostFad && activePostFadPoint ? (
                <circle
                  cx={xForDisplay(activePostFadPoint.displayPrice)}
                  cy={yForAssets(activePostFadPoint.lpDeltaAssets)}
                  r="4.5"
                  fill="var(--color-chart-violet)"
                  stroke="var(--color-app-bg)"
                  strokeWidth="2"
                />
              ) : null}

              {/* X-axis tick labels */}
              {xTicks.map((frac) => {
                const d = minDisplay + displaySpan * frac
                const x = xForDisplay(d)
                return (
                  <text
                    key={`x-${String(frac)}`}
                    x={x}
                    y={height - 22}
                    textAnchor={frac === 0 ? 'start' : frac === 1 ? 'end' : 'middle'}
                    fill="var(--color-content-tertiary)"
                    fontSize="11"
                    fontFamily="ui-monospace, SFMono-Regular, Menlo, monospace"
                  >
                    {formatDisplayMark(i18n, d)}
                  </text>
                )
              })}
              <text
                x={width / 2}
                y={height - 5}
                textAnchor="middle"
                fill="var(--color-content-tertiary)"
                fontSize="10"
                fontFamily="ui-monospace, SFMono-Regular, Menlo, monospace"
              >
                {i18n.t('liquidity.plxyDropsPlxyRises')}
              </text>
            </svg>
          </div>

          {/* Band 3: Compact Legend + Worst-Case Anchor */}
          <div className="flex flex-wrap items-center justify-between gap-3 border-t border-brand-border/20 bg-app-bg/30 px-5 py-2.5 font-mono text-xs text-content-tertiary tabular-nums">
            <div className="flex flex-wrap items-center gap-3">
              <span className="inline-flex items-center gap-1.5">
                <span className="inline-block h-0.5 w-3 bg-positive" aria-hidden="true" />
                {i18n.t('liquidity.lpProfit')}
              </span>
              <span className="inline-flex items-center gap-1.5">
                <span className="inline-block h-0.5 w-3 bg-brand-orange" aria-hidden="true" />
                {i18n.t('liquidity.lpLoss')}
              </span>
              <span className="inline-flex items-center gap-1.5">
                <span className="inline-block h-2 w-2 rounded-full bg-brand-yellow" aria-hidden="true" />
                {i18n.t('liquidity.liqCapKink')}
              </span>
              {showPostFad ? (
                <span className="inline-flex items-center gap-1.5 text-chart-violet">
                  <span
                    className="inline-block h-0.5 w-3 border-t-2 border-dashed border-chart-violet"
                    aria-hidden="true"
                  />
                  {i18n.t('liquidity.postFad2')}
                </span>
              ) : null}
            </div>

            <div className="flex flex-wrap items-center gap-4">
              <span>
                {i18n.t('liquidity.rangeWorst')}
                <strong className={curve.worstCasePoint.lpDeltaAssets < 0 ? 'text-brand-orange' : 'text-positive'}>
                  {i18n.fmt.formatSignedAssets(String(Math.round(curve.worstCasePoint.lpDeltaAssets)))}
                </strong>
              </span>
              {onChainMaxLiabRaw != null ? (
                <span>
                  {i18n.rich('liquidity.bookCapLiab', {
                    strong: (
                      <strong className="text-content-primary">
                        {i18n.fmt.formatCompactAssets(onChainMaxLiabRaw)}
                      </strong>
                    ),
                  })}
                </span>
              ) : null}
            </div>
          </div>
        </Panel>
      )}
    </section>
  )
}
