import { useId, useMemo, useState } from 'react'
import { InsightsApiError } from '../api/client'
import type { LiquiditySolvencyResponse } from '../api/liquidity'
import type { MarketFadRiskResponse } from '../api/positions'
import { formatCompactAssets, formatSignedAssets } from '../utils/format'
import {
  buildLpPayoffCurve,
  type PayoffCurvePoint,
  type PayoffRangeId,
} from '../utils/lpPayoffCurve'
import { StatusPill } from './StatusPill'
import { EmptyState, ErrorState, LoadingState, Panel } from './ui'

export interface PoolPayoffCurveSectionProps {
  solvency: LiquiditySolvencyResponse | undefined
  fadRisk: MarketFadRiskResponse | undefined
  isLoading: boolean
  isError: boolean
  error?: Error | null
  onRetry?: () => void
}

const RANGE_OPTIONS: readonly { id: PayoffRangeId; label: string }[] = [
  { id: '2pct', label: '±2%' },
  { id: '5pct', label: '±5%' },
  { id: '15pct', label: '±15%' },
  { id: 'full', label: 'Full Cap' },
]

const SHOCK_PRESETS: readonly { pct: number; label: string }[] = [
  { pct: -5, label: '-5%' },
  { pct: -2, label: '-2%' },
  { pct: 0, label: 'Live' },
  { pct: 2, label: '+2%' },
  { pct: 5, label: '+5%' },
]

function formatDisplayMark(price: number): string {
  return price.toFixed(4)
}

function formatShockPct(pct: number): string {
  if (Math.abs(pct) < 0.005) return 'Live mark'
  const sign = pct > 0 ? '+' : ''
  return `${sign}${pct.toFixed(2)}%`
}

function formatMultiple(mult: number | null): string {
  if (mult == null || !Number.isFinite(mult)) return '∞'
  if (mult >= 100) return `${mult.toFixed(0)}×`
  return `${mult.toFixed(2)}×`
}

function formatAxisUsdg(rawAssets: number): string {
  const usdg = rawAssets / 1e6
  if (!Number.isFinite(usdg)) return '0'
  const abs = Math.abs(usdg)
  if (abs < 0.5) return '0'
  const sign = usdg > 0 ? '+' : '−'
  if (abs >= 1_000_000) return `${sign}${(abs / 1_000_000).toFixed(1)}M`
  if (abs >= 1_000) return `${sign}${(abs / 1_000).toFixed(1)}K`
  return `${sign}${Math.round(abs).toLocaleString('en-US')}`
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
  const headingId = useId()
  const [range, setRange] = useState<PayoffRangeId>('5pct')
  const [selectedIndex, setSelectedIndex] = useState<number | null>(null)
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
  const width = 920
  const height = 312
  const padLeft = 88
  const padRight = 24
  const padTop = 28
  const padBottom = 56
  const innerW = width - padLeft - padRight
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
  const ySpan = Math.max(rawMaxY - rawMinY, 1_000_000) // at least 1 USDG span
  const yMin = rawMinY - ySpan * 0.14
  const yMax = rawMaxY + ySpan * 0.14

  const xForDisplay = (d: number) => padLeft + ((d - minDisplay) / displaySpan) * innerW
  const yForAssets = (a: number) => padTop + (1 - (a - yMin) / (yMax - yMin)) * innerH
  const zeroY = yForAssets(0)

  const linePath = curve
    ? curve.points
        .map((pt, i) => `${i === 0 ? 'M' : 'L'}${xForDisplay(pt.displayPrice).toFixed(1)},${yForAssets(pt.lpDeltaAssets).toFixed(1)}`)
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

  const handlePointerSelect = (clientX: number, svgRect: DOMRect) => {
    if (!curve || svgRect.width <= 0) return
    const relX = ((clientX - svgRect.left) / svgRect.width) * width
    const clampedX = Math.max(padLeft, Math.min(width - padRight, relX))
    const targetDisplay = minDisplay + ((clampedX - padLeft) / innerW) * displaySpan
    let bestIdx = 0
    let bestDiff = Infinity
    for (let i = 0; i < curve.points.length; i += 1) {
      const diff = Math.abs(curve.points[i].displayPrice - targetDisplay)
      if (diff < bestDiff) {
        bestDiff = diff
        bestIdx = i
      }
    }
    setSelectedIndex(bestIdx)
  }

  const handleShockPreset = (pct: number) => {
    if (!curve) return
    if (Math.abs(pct) > 2 && range === '2pct') {
      setRange('5pct')
    }
    if (pct === 0) {
      setSelectedIndex(null)
      return
    }
    const idx = nearestPointByShock(curve.points, pct)
    setSelectedIndex(idx)
  }

  const onChainLpDeltaRaw = solvency?.solvency.terminalLpPriceDeltaAssets ?? null
  const onChainMaxLiabRaw = solvency?.solvency.maxDirectionalLiabilityAssets ?? null

  return (
    <section aria-labelledby={headingId} className="space-y-4">
      <div className="flex flex-wrap items-end justify-between gap-3">
        <div>
          <p className="font-mono text-[11px] font-semibold uppercase tracking-[0.16em] text-brand-peach">
            Bounded Terminal Payoff · Stress Test
          </p>
          <h2 id={headingId} className="mt-1 text-xl font-semibold">
            LP Payoff &amp; Solvency Curve
          </h2>
          <p className="mt-1 text-xs text-content-tertiary">
            Simulated portfolio-wide LP terminal PnL across hypothetical{' '}
            <code className="font-mono text-[11px]">plDXY</code> marks — bounded by trader
            collateral liquidations on one side and{' '}
            <code className="font-mono text-[11px]">maxProfitAssets</code> caps on the other.
          </p>
        </div>

        <div className="flex flex-wrap items-center gap-2">
          {curve && curve.positionCount > 0 ? (
            <button
              type="button"
              onClick={() => {
                setShowPostFad((prev) => !prev)
              }}
              aria-pressed={showPostFad}
              className={`inline-flex items-center gap-1.5 border px-2.5 py-1.5 font-mono text-xs transition-colors ${
                showPostFad
                  ? 'border-[#c4b5fd]/60 bg-[#c4b5fd]/15 font-semibold text-[#c4b5fd]'
                  : 'border-brand-border/30 bg-surface-panel text-content-secondary hover:border-[#c4b5fd]/40 hover:text-content-primary'
              }`}
            >
              <span
                className="inline-block h-0.5 w-3 border-t-2 border-dashed border-[#c4b5fd]"
                aria-hidden="true"
              />
              Post-FAD overlay
              {curve.sweptAtFadCount > 0 ? (
                <span className="text-[10px] opacity-80">
                  ({String(curve.sweptAtFadCount)} swept)
                </span>
              ) : null}
            </button>
          ) : null}

          <div
            className="inline-flex border border-brand-border/30 bg-surface-panel p-0.5 font-mono text-xs"
            role="group"
            aria-label="Payoff curve price range"
          >
            {RANGE_OPTIONS.map((opt) => (
              <button
                key={opt.id}
                type="button"
                onClick={() => {
                  setRange(opt.id)
                  setSelectedIndex(null)
                }}
                aria-pressed={range === opt.id}
                className={`px-2.5 py-1 transition-colors ${
                  range === opt.id
                    ? 'bg-brand-peach/20 font-semibold text-brand-peach'
                    : 'text-content-secondary hover:text-content-primary'
                }`}
              >
                {opt.label}
              </button>
            ))}
          </div>
        </div>
      </div>

      {isLoading ? (
        <Panel>
          <LoadingState rows={4} />
        </Panel>
      ) : isError ? (
        <ErrorState
          title="LP payoff curve unavailable"
          message={error?.message ?? 'Live open-position exposure could not be loaded.'}
          onRetry={onRetry}
        />
      ) : !curve || !activePoint ? (
        <Panel className="p-6">
          <EmptyState
            title="Live payoff curve unavailable"
            message="Waiting for live solvency and open-position exposure snapshots."
          />
        </Panel>
      ) : curve.positionCount === 0 ? (
        <Panel className="p-6">
          <EmptyState
            title="No open positions — flat LP exposure"
            message="When traders hold open plDXY positions, this chart plots the exact bounded LP payoff and liquidation kinks across mark prices."
          />
        </Panel>
      ) : (
        <Panel className="overflow-hidden">
          {/* Scenario Readout Header Strip */}
          <div className="grid gap-4 border-b border-brand-border/20 bg-app-bg/45 px-5 py-4 sm:grid-cols-2 lg:grid-cols-4">
            <div>
              <p className="font-mono text-[10px] uppercase tracking-wider text-content-tertiary">
                Simulated plDXY Mark
              </p>
              <div className="mt-1 flex items-baseline gap-2 font-mono tabular-nums">
                <span className="text-lg font-bold text-content-primary">
                  {formatDisplayMark(activePoint.displayPrice)}
                </span>
                <span
                  className={`text-xs font-semibold ${
                    activePoint.isLiveMark
                      ? 'text-brand-peach'
                      : activePoint.shockPct > 0
                        ? 'text-positive'
                        : 'text-brand-orange'
                  }`}
                >
                  {formatShockPct(activePoint.shockPct)}
                </span>
              </div>
            </div>

            <div>
              <p className="font-mono text-[10px] uppercase tracking-wider text-content-tertiary">
                LP Terminal Price Delta
              </p>
              <p
                className={`mt-1 font-mono text-lg font-bold tabular-nums ${
                  activePoint.lpDeltaAssets > 0
                    ? 'text-positive'
                    : activePoint.lpDeltaAssets < 0
                      ? 'text-brand-orange'
                      : 'text-content-primary'
                }`}
              >
                {formatSignedAssets(String(Math.round(activePoint.lpDeltaAssets)))}
              </p>
              {showPostFad && activePostFadPoint ? (
                <p className="mt-0.5 font-mono text-[11px] tabular-nums text-[#c4b5fd]">
                  Post-FAD: {formatSignedAssets(String(Math.round(activePostFadPoint.lpDeltaAssets)))}
                </p>
              ) : null}
            </div>

            <div>
              <p className="font-mono text-[10px] uppercase tracking-wider text-content-tertiary">
                Scenario Solvency &amp; Pool
              </p>
              <div className="mt-1 flex items-baseline gap-2 font-mono tabular-nums">
                <span
                  className={`text-lg font-bold ${
                    activePoint.solvencyMultiple != null && activePoint.solvencyMultiple < 1.2
                      ? 'text-brand-orange'
                      : 'text-positive'
                  }`}
                >
                  {formatMultiple(activePoint.solvencyMultiple)}
                </span>
                <span className="text-xs text-content-secondary">
                  {formatCompactAssets(String(Math.round(activePoint.projectedPoolAssets)))} pool
                </span>
              </div>
              {showPostFad && activePostFadPoint ? (
                <p className="mt-0.5 font-mono text-[11px] tabular-nums text-[#c4b5fd]">
                  Post-FAD: {formatMultiple(activePostFadPoint.solvencyMultiple)} ·{' '}
                  {String(curve.survivingFadCount)} surviving
                </p>
              ) : null}
            </div>

            <div>
              <p className="font-mono text-[10px] uppercase tracking-wider text-content-tertiary">
                Position Boundaries Hit
              </p>
              <div className="mt-1 flex flex-wrap items-center gap-2 font-mono text-xs tabular-nums">
                <span className="border border-brand-border/25 bg-surface-panel px-2 py-0.5 text-content-primary">
                  {String(activePoint.liquidatedCount)}/{String(curve.positionCount)} liq
                </span>
                <span className="border border-brand-border/25 bg-surface-panel px-2 py-0.5 text-content-secondary">
                  {String(activePoint.cappedCount)} capped
                </span>
              </div>
            </div>
          </div>

          {/* Plain-English Scenario Takeaway + Legend */}
          <div className="flex flex-wrap items-center justify-between gap-3 border-b border-brand-border/15 bg-app-bg/25 px-5 py-2.5 text-xs">
            <p className="text-content-secondary">
              {activePoint.isLiveMark ? (
                <>
                  At live mark{' '}
                  <strong className="font-mono text-content-primary">
                    {formatDisplayMark(activePoint.displayPrice)}
                  </strong>
                  , open positions ({String(curve.longCount)}L / {String(curve.shortCount)}S) put
                  the LP pool at{' '}
                  <strong
                    className={`font-mono ${
                      activePoint.lpDeltaAssets >= 0 ? 'text-positive' : 'text-brand-orange'
                    }`}
                  >
                    {formatSignedAssets(String(Math.round(activePoint.lpDeltaAssets)))}
                  </strong>{' '}
                  unrealized delta.
                </>
              ) : (
                <>
                  If <code className="font-mono text-[11px]">plDXY</code>{' '}
                  {activePoint.shockPct > 0 ? 'rises' : 'drops'}{' '}
                  <strong className="font-mono text-content-primary">
                    {formatShockPct(activePoint.shockPct)}
                  </strong>{' '}
                  to{' '}
                  <strong className="font-mono text-content-primary">
                    {formatDisplayMark(activePoint.displayPrice)}
                  </strong>
                  ,{' '}
                  {activePoint.lpDeltaAssets >= 0 ? (
                    <>
                      traders lose net and the LP pool gains{' '}
                      <strong className="font-mono text-positive">
                        {formatSignedAssets(String(Math.round(activePoint.lpDeltaAssets)))}
                      </strong>
                    </>
                  ) : (
                    <>
                      traders profit net and the LP pool owes{' '}
                      <strong className="font-mono text-brand-orange">
                        {formatCompactAssets(String(Math.round(activePoint.netLiabilityAssets)))}
                      </strong>
                    </>
                  )}{' '}
                  ({String(activePoint.liquidatedCount)} of {String(curve.positionCount)} positions
                  liquidated ·{' '}
                  <strong className="font-mono text-content-primary">
                    {formatMultiple(activePoint.solvencyMultiple)}
                  </strong>{' '}
                  solvency).
                </>
              )}
              {showPostFad && activePostFadPoint ? (
                <span className="ml-1.5 text-[#c4b5fd]">
                  After FAD sweep ({String(curve.sweptAtFadCount)} swept), remaining{' '}
                  {String(curve.survivingFadCount)} positions put LP delta at{' '}
                  <strong className="font-mono">
                    {formatSignedAssets(String(Math.round(activePostFadPoint.lpDeltaAssets)))}
                  </strong>{' '}
                  ({formatMultiple(activePostFadPoint.solvencyMultiple)} solvency).
                </span>
              ) : null}
            </p>
            <div className="flex flex-wrap items-center gap-3 font-mono text-[11px] text-content-tertiary">
              <span className="inline-flex items-center gap-1.5">
                <span className="inline-block h-0.5 w-3 bg-positive" aria-hidden="true" />
                LP Profit
              </span>
              <span className="inline-flex items-center gap-1.5">
                <span className="inline-block h-0.5 w-3 bg-brand-orange" aria-hidden="true" />
                LP Loss
              </span>
              {showPostFad ? (
                <span className="inline-flex items-center gap-1.5 text-[#c4b5fd]">
                  <span
                    className="inline-block h-0.5 w-3 border-t-2 border-dashed border-[#c4b5fd]"
                    aria-hidden="true"
                  />
                  Post-FAD ({String(curve.survivingFadCount)} open)
                </span>
              ) : null}
              <span className="inline-flex items-center gap-1.5">
                <span
                  className="inline-block h-2 w-2 rounded-full bg-brand-yellow"
                  aria-hidden="true"
                />
                Liq / Cap Kink
              </span>
              <span className="inline-flex items-center gap-1.5">
                <span
                  className="inline-block h-3 w-0 border-l border-dashed border-brand-peach"
                  aria-hidden="true"
                />
                Live Mark
              </span>
            </div>
          </div>

          {/* Interactive SVG Payoff Chart */}
          <div className="px-4 pb-3 pt-4 sm:px-5">
            <svg
              viewBox={`0 0 ${String(width)} ${String(height)}`}
              className="h-auto w-full select-none"
              role="img"
              aria-label={`LP terminal payoff curve across ${String(curve.positionCount)} open positions`}
              onPointerMove={(event) => {
                handlePointerSelect(event.clientX, event.currentTarget.getBoundingClientRect())
              }}
              onClick={(event) => {
                handlePointerSelect(event.clientX, event.currentTarget.getBoundingClientRect())
              }}
              onPointerLeave={() => {
                setSelectedIndex(null)
              }}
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
                  <stop offset="0%" stopColor="#00ff99" stopOpacity="0.30" />
                  <stop offset="100%" stopColor="#00ff99" stopOpacity="0.03" />
                </linearGradient>
                <linearGradient id={`${headingId}-neg-grad`} x1="0" y1="0" x2="0" y2="1">
                  <stop offset="0%" stopColor="#ff572d" stopOpacity="0.05" />
                  <stop offset="100%" stopColor="#ff572d" stopOpacity="0.32" />
                </linearGradient>
              </defs>

              {/* Horizontal grid lines */}
              {[0, 0.25, 0.5, 0.75, 1].map((frac) => {
                const val = yMin + (yMax - yMin) * frac
                const y = yForAssets(val)
                return (
                  <g key={frac}>
                    <line
                      x1={padLeft}
                      x2={width - padRight}
                      y1={y}
                      y2={y}
                      stroke="#ffab96"
                      strokeOpacity="0.12"
                      strokeWidth="1"
                    />
                    <text
                      x={padLeft - 10}
                      y={y + 4}
                      textAnchor="end"
                      fill="#9a8690"
                      fontSize="11"
                      fontFamily="ui-monospace, SFMono-Regular, Menlo, monospace"
                    >
                      {formatAxisUsdg(val)}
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
                stroke="#ffab96"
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

              {/* Payoff curve stroke */}
              <path
                d={linePath}
                fill="none"
                stroke="#00ff99"
                strokeWidth="2.4"
                clipPath={`url(#${headingId}-pos)`}
              />
              <path
                d={linePath}
                fill="none"
                stroke="#ff572d"
                strokeWidth="2.4"
                clipPath={`url(#${headingId}-neg)`}
              />

              {/* Optional Post-FAD overlay dashed curve */}
              {showPostFad && postFadLinePath ? (
                <path
                  d={postFadLinePath}
                  fill="none"
                  stroke="#c4b5fd"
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
                stroke="#ffab96"
                strokeOpacity="0.65"
                strokeWidth="1.2"
                strokeDasharray="4 4"
              />
              <text
                x={xForDisplay(curve.liveMarkDisplay)}
                y={padTop - 8}
                textAnchor="middle"
                fill="#ffab96"
                fontSize="10"
                fontWeight="700"
                fontFamily="ui-monospace, SFMono-Regular, Menlo, monospace"
              >
                LIVE {formatDisplayMark(curve.liveMarkDisplay)}
              </text>

              {/* Subtle kink dots where positions liquidate or cap */}
              {curve.points
                .filter((pt) => pt.isKink)
                .slice(0, 24)
                .map((pt) => (
                  <circle
                    key={`kink-${String(pt.rawPrice)}`}
                    cx={xForDisplay(pt.displayPrice)}
                    cy={yForAssets(pt.lpDeltaAssets)}
                    r="3"
                    fill="#f2cf71"
                    fillOpacity="0.85"
                  />
                ))}

              {/* Active cursor crosshair + dot */}
              <line
                x1={xForDisplay(activePoint.displayPrice)}
                x2={xForDisplay(activePoint.displayPrice)}
                y1={padTop}
                y2={padTop + innerH}
                stroke="#fff5f9"
                strokeOpacity="0.45"
                strokeWidth="1"
              />
              <circle
                cx={xForDisplay(activePoint.displayPrice)}
                cy={yForAssets(activePoint.lpDeltaAssets)}
                r="5.5"
                fill={activePoint.lpDeltaAssets >= 0 ? '#00ff99' : '#ff572d'}
                stroke="#1c0d14"
                strokeWidth="2"
              />
              {showPostFad && activePostFadPoint ? (
                <circle
                  cx={xForDisplay(activePostFadPoint.displayPrice)}
                  cy={yForAssets(activePostFadPoint.lpDeltaAssets)}
                  r="4.5"
                  fill="#c4b5fd"
                  stroke="#1c0d14"
                  strokeWidth="2"
                />
              ) : null}

              {/* Y-axis semantic region labels */}
              <text
                x={padLeft + 8}
                y={padTop + 12}
                fill="#00ff99"
                fillOpacity="0.85"
                fontSize="10"
                fontWeight="600"
                fontFamily="ui-monospace, SFMono-Regular, Menlo, monospace"
              >
                ▲ LP PROFIT (+USDG)
              </text>
              <text
                x={padLeft + 8}
                y={padTop + innerH - 6}
                fill="#ff572d"
                fillOpacity="0.85"
                fontSize="10"
                fontWeight="600"
                fontFamily="ui-monospace, SFMono-Regular, Menlo, monospace"
              >
                ▼ LP LOSS (−USDG)
              </text>

              {/* X-axis tick labels */}
              {[0, 0.25, 0.5, 0.75, 1].map((frac) => {
                const d = minDisplay + displaySpan * frac
                const x = xForDisplay(d)
                return (
                  <text
                    key={`x-${String(frac)}`}
                    x={x}
                    y={height - 26}
                    textAnchor={frac === 0 ? 'start' : frac === 1 ? 'end' : 'middle'}
                    fill="#9a8690"
                    fontSize="11"
                    fontFamily="ui-monospace, SFMono-Regular, Menlo, monospace"
                  >
                    {formatDisplayMark(d)}
                  </text>
                )
              })}
              <text
                x={padLeft + innerW / 2}
                y={height - 8}
                textAnchor="middle"
                fill="#9a8690"
                fontSize="10"
                fontFamily="ui-monospace, SFMono-Regular, Menlo, monospace"
              >
                ← plDXY drops · Hypothetical plDXY Mark · plDXY rises →
              </text>
            </svg>
          </div>

          {/* Preset Shock Pills & On-Chain Reconciliation Footer */}
          <div className="flex flex-wrap items-center justify-between gap-3 border-t border-brand-border/20 bg-app-bg/35 px-5 py-3 font-mono text-xs">
            <div className="flex flex-wrap items-center gap-1.5">
              <span className="mr-1 text-[11px] text-content-tertiary">Shock presets:</span>
              {SHOCK_PRESETS.map((preset) => {
                const isActive =
                  preset.pct === 0
                    ? activePoint.isLiveMark
                    : Math.abs(activePoint.shockPct - preset.pct) < 0.35
                return (
                  <button
                    key={preset.label}
                    type="button"
                    onClick={() => {
                      handleShockPreset(preset.pct)
                    }}
                    className={`border px-2 py-0.5 text-[11px] transition-colors ${
                      isActive
                        ? 'border-brand-peach/50 bg-brand-peach/15 font-semibold text-brand-peach'
                        : 'border-brand-border/25 bg-surface-panel text-content-secondary hover:text-content-primary'
                    }`}
                  >
                    {preset.label}
                  </button>
                )
              })}
            </div>

            <div className="flex flex-wrap items-center gap-3 text-[11px] text-content-tertiary tabular-nums">
              <span>
                Range worst:{' '}
                <strong
                  className={
                    curve.worstCasePoint.lpDeltaAssets < 0
                      ? 'text-brand-orange'
                      : 'text-positive'
                  }
                >
                  {formatSignedAssets(String(Math.round(curve.worstCasePoint.lpDeltaAssets)))}
                </strong>{' '}
                @ {formatDisplayMark(curve.worstCasePoint.displayPrice)}
              </span>
              {onChainLpDeltaRaw != null ? (
                <span>
                  On-chain NAV delta:{' '}
                  <strong className="text-content-primary">
                    {formatSignedAssets(onChainLpDeltaRaw)}
                  </strong>
                </span>
              ) : null}
              {onChainMaxLiabRaw != null ? (
                <span>
                  Book max liab:{' '}
                  <strong className="text-brand-peach">
                    {formatCompactAssets(onChainMaxLiabRaw)}
                  </strong>
                </span>
              ) : null}
              <StatusPill
                tone="live"
                label={`${String(curve.longCount)}L / ${String(curve.shortCount)}S`}
              />
            </div>
          </div>
        </Panel>
      )}
    </section>
  )
}
