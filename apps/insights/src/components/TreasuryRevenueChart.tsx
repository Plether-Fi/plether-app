import { chartInspection } from './chartInspection'
import { type Messages, useMessages } from '../i18n/treasury'
import { useState } from 'react'
import type { DailyRevenuePoint } from '../api/treasury'
import { useContainerWidth } from '../hooks/useContainerWidth'
import { SlidingGroup } from './SlidingGroup'

export interface TreasuryRevenueChartProps {
  series: DailyRevenuePoint[]
}

function toNumericUsdg(raw: string): number {
  const parsed = Number(raw)
  return Number.isFinite(parsed) && parsed > 0 ? parsed / 1_000_000 : 0
}

function shortDayLabel(i18n: Messages, isoDay: string): string {
  const date = new Date(isoDay + 'T00:00:00Z')
  return Number.isNaN(date.getTime()) ? isoDay : i18n.fmt.date(date, { day: 'numeric', month: 'short' }, 'en-US')
}

export function TreasuryRevenueChart({ series }: TreasuryRevenueChartProps) {
  const i18n = useMessages()
  const [range, setRange] = useState<'7d' | '30d'>('30d')
  const [hoveredIdx, setHoveredIdx] = useState<number | null>(null)
  const [chartBoxRef, measuredWidth] = useContainerWidth(760)
  const width = Math.max(240, measuredWidth)

  const visible = range === '7d' ? series.slice(-7) : series
  const activeIdx =
    hoveredIdx !== null && hoveredIdx >= 0 && hoveredIdx < visible.length ? hoveredIdx : visible.length - 1
  const activePoint = visible.at(activeIdx)

  const day = activePoint ? new Date(activePoint.dayUtc + 'T00:00:00Z') : null
  const activeDay =
    day && Number.isFinite(day.getTime()) && i18n.locale !== 'en'
      ? i18n.fmt.date(day, { day: 'numeric', month: 'short', year: 'numeric' })
      : activePoint?.dayUtc
  const peak = visible.reduce((highest, point) => {
    const fee = /^\d+$/.test(point.executionFeeAssets) ? BigInt(point.executionFeeAssets) : 0n
    return fee > highest ? fee : highest
  }, 0n)
  const dailyValues = visible.map((p) => toNumericUsdg(p.executionFeeAssets))
  const cumValues = visible.map((p) => toNumericUsdg(p.cumulativeExecutionFeeAssets))
  const maxDaily = Math.max(...dailyValues, 0.01)
  const minCum = cumValues.length > 0 ? Math.min(...cumValues) : 0
  const maxCum = Math.max(...cumValues, minCum + 0.01)
  const cumSpan = Math.max(maxCum - minCum, 0.01)

  const height = 210
  const padLeft = 10
  const padRight = 10
  const padTop = 18
  const padBottom = 26
  const plotW = width - padLeft - padRight
  const plotH = height - padTop - padBottom

  const barStep = visible.length > 0 ? plotW / visible.length : plotW
  const barWidth = Math.max(4, Math.min(34, barStep * 0.64))

  const cumCoords = visible.map((p, idx) => {
    const x = padLeft + idx * barStep + barStep / 2
    const val = toNumericUsdg(p.cumulativeExecutionFeeAssets)
    const y = padTop + plotH - ((val - minCum) / cumSpan) * (plotH * 0.88)
    return { x, y }
  })
  const polylinePoints = cumCoords.map((c) => `${c.x.toFixed(1)},${c.y.toFixed(1)}`).join(' ')

  return (
    <div className="space-y-4">
      <div className="flex flex-wrap items-center justify-between gap-3">
        <div>
          <h2 className="text-base font-semibold text-content-primary">
            {i18n.t('treasury.dailyProtocolExecutionFeesCumulativeCurve')}
          </h2>
          <p className="mt-0.5 text-xs text-content-tertiary">
            {i18n.t('treasury.utcDailyAssessedExecutionFeesBars')}
          </p>
        </div>

        <SlidingGroup
          className="flex items-center gap-1"
          role="group"
          aria-label={i18n.t('treasury.revenueChartWindow')}
        >
          {(['7d', '30d'] as const).map((opt) => (
            <button
              key={opt}
              type="button"
              onClick={() => {
                setRange(opt)
                setHoveredIdx(null)
              }}
              aria-pressed={range === opt}
              className={`min-h-touch lg:min-h-control border px-2.5 py-1 font-mono text-xs font-semibold transition-colors ${
                range === opt
                  ? 'border-transparent text-brand-peach'
                  : 'border-brand-border/35 text-content-secondary hover:border-brand-peach/60 hover:text-content-primary'
              }`}
            >
              {i18n.window(opt)}
            </button>
          ))}
        </SlidingGroup>
      </div>

      {!activePoint ? (
        <div className="border border-brand-border/20 bg-app-bg px-4 py-10 text-center text-xs text-content-tertiary">
          {i18n.t('treasury.noDailyFeeHistoryIndexedYet')}
        </div>
      ) : (
        <>
          <div ref={chartBoxRef} className="w-full border border-brand-border/20 bg-app-bg p-3">
            <svg
              viewBox={`0 0 ${String(width)} ${String(height)}`}
              style={{ height: `${String(height)}px` }}
              className="block w-full cursor-crosshair touch-pan-y touch-pinch-zoom select-none overflow-visible"
              aria-label={i18n.t('treasury.dailyProtocolExecutionFeesOverThe', { range: i18n.window(range) })}
              {...chartInspection({
                count: visible.length,
                index: activeIdx,
                width,
                xAt: (i) => cumCoords[i].x,
                select: setHoveredIdx,
                valueText: i18n.t('treasury.readout', {
                  day: activeDay,
                  fees: i18n.fmt.formatAssets(activePoint.executionFeeAssets),
                  total: i18n.fmt.formatAssets(activePoint.cumulativeExecutionFeeAssets),
                  volume: i18n.fmt.formatAssets(activePoint.volumeAssets),
                  assistance: i18n.fmt.formatAssets(activePoint.closeAssistanceAssets),
                  gas: i18n.fmt.formatSponsoredEthWei(activePoint.sponsoredGasWei, 5),
                }),
              })}
            >
              {/* Subtle horizontal grid lines */}
              {[0, 0.25, 0.5, 0.75, 1].map((frac) => {
                const y = padTop + plotH * (1 - frac)
                return (
                  <line
                    key={frac}
                    x1={padLeft}
                    y1={y}
                    x2={width - padRight}
                    y2={y}
                    stroke="color-mix(in srgb, var(--color-content-primary) 6%, transparent)"
                    strokeWidth="1"
                  />
                )
              })}

              {/* Daily fee bars */}
              {visible.map((point, idx) => {
                const val = dailyValues[idx] ?? 0
                const barH = val > 0 ? Math.max(3, (val / maxDaily) * (plotH * 0.85)) : 1
                const x = padLeft + idx * barStep + (barStep - barWidth) / 2
                const y = padTop + plotH - barH
                const isSelected = idx === activeIdx
                return (
                  <g key={point.dayUtc}>
                    <rect
                      x={padLeft + idx * barStep}
                      y={padTop}
                      width={barStep}
                      height={plotH}
                      fill="transparent"
                    />
                    <rect
                      x={x}
                      y={y}
                      width={barWidth}
                      height={barH}
                      rx={1}
                      fill={
                        isSelected
                          ? 'var(--color-chart-blue)'
                          : val > 0
                            ? 'color-mix(in srgb, var(--color-chart-blue) 80%, transparent)'
                            : 'color-mix(in srgb, var(--color-content-primary) 8%, transparent)'
                      }
                    />
                  </g>
                )
              })}

              {/* Cumulative revenue polyline */}
              {cumCoords.length > 1 ? (
                <polyline
                  fill="none"
                  stroke="var(--color-chart-amber)"
                  strokeWidth="2"
                  strokeLinejoin="round"
                  points={polylinePoints}
                />
              ) : null}

              {/* Active point dot on cumulative line */}
              {cumCoords[activeIdx] ? (
                <circle
                  cx={cumCoords[activeIdx].x}
                  cy={cumCoords[activeIdx].y}
                  r={4}
                  fill="var(--color-chart-amber)"
                  stroke="var(--color-app-bg)"
                  strokeWidth="2"
                />
              ) : null}

              {/* X-axis edge and midpoint labels */}
              {[0, Math.floor((visible.length - 1) / 2), visible.length - 1]
                .filter((i, pos, arr) => arr.indexOf(i) === pos && i >= 0 && i < visible.length)
                .map((idx) => {
                  const pt = visible[idx]
                  const cx = padLeft + idx * barStep + barStep / 2
                  const anchor = idx === 0 ? 'start' : idx === visible.length - 1 ? 'end' : 'middle'
                  return (
                    <text
                      key={pt.dayUtc}
                      x={idx === 0 ? padLeft : idx === visible.length - 1 ? width - padRight : cx}
                      y={height - 6}
                      textAnchor={anchor}
                      fill="var(--color-content-tertiary)"
                      fontSize="10"
                      fontFamily="ui-monospace, SFMono-Regular, Menlo, monospace"
                    >
                      {shortDayLabel(i18n, pt.dayUtc)}
                    </text>
                  )
                })}
            </svg>

            <div className="mt-2 flex flex-wrap items-center justify-between gap-2 border-t border-brand-border/15 pt-2.5 text-xs text-content-tertiary">
              <div className="flex flex-wrap items-center gap-4">
                <span className="inline-flex items-center gap-1.5">
                  <span className="inline-block h-2.5 w-2.5 bg-chart-blue/80" />
                  {i18n.t('treasury.dailyExecutionFeesUsdg', { assetSymbol: i18n.assetSymbol })}
                </span>
                <span className="inline-flex items-center gap-1.5">
                  <span className="inline-block h-0.5 w-4 bg-chart-amber" />
                  {i18n.t('treasury.cumulativeFeesUsdg', { assetSymbol: i18n.assetSymbol })}
                </span>
              </div>
              <span className="font-mono">
                {i18n.t('treasury.peakDay', {
                  maxDaily: i18n.fmt.formatAssets(peak.toString()),
                })}
              </span>
            </div>
          </div>

          <div className="grid grid-cols-2 gap-2 border border-brand-border/20 bg-app-bg p-3 font-mono text-xs sm:grid-cols-3 lg:grid-cols-6">
            <div>
              <span className="block text-2xs uppercase tracking-wider text-content-tertiary">
                {i18n.t('treasury.utcDay')}
              </span>
              <span className="font-semibold text-content-primary">{activeDay}</span>
            </div>
            <div>
              <span className="block text-2xs uppercase tracking-wider text-content-tertiary">
                {i18n.t('treasury.dailyFees')}
              </span>
              <span className="font-semibold text-chart-blue">
                {i18n.fmt.formatAssets(activePoint.executionFeeAssets)}
              </span>
            </div>
            <div>
              <span className="block text-2xs uppercase tracking-wider text-content-tertiary">
                {i18n.t('treasury.cumulative')}
              </span>
              <span className="text-chart-amber">
                {i18n.fmt.formatAssets(activePoint.cumulativeExecutionFeeAssets)}
              </span>
            </div>
            <div>
              <span className="block text-2xs uppercase tracking-wider text-content-tertiary">
                {i18n.t('treasury.volumeFills', {
                  executedOrders: activePoint.executedOrders,
                })}
              </span>
              <span className="text-content-secondary">{i18n.fmt.formatAssets(activePoint.volumeAssets)}</span>
            </div>
            <div>
              <span className="block text-2xs uppercase tracking-wider text-content-tertiary">
                {i18n.t('treasury.closeAssist')}
              </span>
              <span className="text-content-secondary">
                {i18n.fmt.formatAssets(activePoint.closeAssistanceAssets)}
              </span>
            </div>
            <div>
              <span className="block text-2xs uppercase tracking-wider text-content-tertiary">
                {i18n.t('treasury.gasSubsidized')}
              </span>
              <span className="text-content-secondary">
                {i18n.fmt.formatSponsoredEthWei(activePoint.sponsoredGasWei, 5)}
              </span>
            </div>
          </div>
        </>
      )}
    </div>
  )
}
