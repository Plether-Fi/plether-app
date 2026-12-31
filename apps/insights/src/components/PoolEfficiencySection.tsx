import { type Messages, useMessages } from '../i18n/liquidity'
import { useMemo, useState } from 'react'
import { InsightsApiError } from '../api/client'
import { type LiquidityEfficiencyResponse, type PoolEfficiencyBucket } from '../api/liquidity'
import { chartInspection } from './chartInspection'
import { useContainerWidth } from '../hooks/useContainerWidth'
import { EmptyState, ErrorState, LoadingState, Panel } from './ui'
import { SlidingGroup } from './SlidingGroup'

type EfficiencyWindow = '7d' | '30d'

function parseAssetsNum(raw: string | null | undefined): number {
  if (!raw || !/^-?\d+$/.test(raw)) return 0
  const n = Number(raw) / 1_000_000
  return Number.isFinite(n) ? n : 0
}

function formatCompactDollars(i18n: Messages, dollars: number): string {
  const abs = Math.abs(dollars)
  const sign = dollars < 0 ? '−' : ''
  if (abs >= 1_000_000_000)
    return i18n.t('liquidity.signAbsB', { sign, abs: i18n.fmt.decimal(abs / 1_000_000_000, 2) })
  if (abs >= 1_000_000) return i18n.t('analytics.signAbsM', { sign, abs: i18n.fmt.decimal(abs / 1_000_000, 2) })
  if (abs >= 1_000) return i18n.t('analytics.signAbsK', { sign, abs: i18n.fmt.decimal(abs / 1_000, 1) })
  return `${sign}${i18n.fmt.decimal(abs, 0)}`
}

function formatBucketLabel(i18n: Messages, iso: string, window: EfficiencyWindow): string {
  const date = new Date(iso)
  if (Number.isNaN(date.getTime())) return iso
  const day = i18n.fmt.date(date, { day: '2-digit', month: 'short' })
  if (window !== '7d') return day
  date.setUTCMinutes(0)
  return day + ' ' + i18n.fmt.date(date, { hour: '2-digit', minute: '2-digit' })
}

// Leave space for the actual localized units, including nonbreaking spaces.
function axisGutter(max: number, label: (n: number) => string) {
  return 12 + Math.max(...[0, max / 2, max].map((value) => Array.from(label(value)).length)) * 6.5
}

function BucketTicks({
  buckets,
  field,
  window,
  left,
  right,
  y,
}: {
  buckets: PoolEfficiencyBucket[]
  field: 'bucketStart' | 'bucketEnd'
  window: EfficiencyWindow
  left: number
  right: number
  y: number
}) {
  const i18n = useMessages()
  if (!buckets.length) return null
  const last = buckets.length - 1
  const indices = [0, Math.floor(last / 2), last]
  const labels = indices.map((i) => formatBucketLabel(i18n, buckets[i][field], window))
  const width = right - left
  const length = Math.max(...labels.map((label) => Array.from(label).length)) * 6.5
  const stacked = window === '7d' && width < 2 * length + 8
  const ticks = last === 0 ? [0] : last > 1 && width >= 3 * length + 24 ? [0, 1, 2] : [0, 2]
  return (
    <g fill="var(--color-content-tertiary)">
      {ticks.map((index) => {
        const x = last === 0 ? (left + right) / 2 : left + (width * indices[index]) / last
        const anchor = last === 0 || index === 1 ? 'middle' : index === 0 ? 'start' : 'end'
        const date = new Date(buckets[indices[index]][field])
        return (
          <text key={index} x={x} y={stacked ? y - 11 : y} textAnchor={anchor}>
            {stacked ? i18n.fmt.date(date, { day: '2-digit', month: 'short' }) : labels[index]}
            {stacked && (
              <tspan x={x} dy="11">
                {i18n.fmt.date(date, { hour: '2-digit', minute: '2-digit' })}
              </tspan>
            )}
          </text>
        )
      })}
    </g>
  )
}

function TurnoverVolumeChart({
  buckets,
  window,
  avgTurnoverX100,
}: {
  buckets: PoolEfficiencyBucket[]
  window: EfficiencyWindow
  avgTurnoverX100: number | null
}) {
  const i18n = useMessages()
  const [hoveredIdx, setHoveredIdx] = useState<number | null>(null)

  const [chartRef, W] = useContainerWidth(600)
  const chart = useMemo(() => {
    const H = 224
    const padT = 18
    const padB = 33
    const plotH = H - padT - padB

    const volumes = buckets.map((b) => parseAssetsNum(b.volumeAssets))
    const turnovers = buckets.map((b) =>
      b.annualizedTurnoverDailyX100 != null ? b.annualizedTurnoverDailyX100 / 100 : null,
    )
    const maxVol = Math.max(1, ...volumes)
    const validTurnovers = turnovers.filter((v): v is number => v != null)
    const avgTurn = avgTurnoverX100 != null ? avgTurnoverX100 / 100 : null
    const maxTurn = Math.max(1, ...validTurnovers, avgTurn ?? 0) * 1.12

    const padL = Math.max(
      40,
      axisGutter(maxTurn, (n) => i18n.fmt.decimal(n, maxTurn >= 20 ? 0 : 1) + '×'),
    )
    const padR = Math.max(
      50,
      axisGutter(maxVol, (n) => formatCompactDollars(i18n, n)),
    )
    const plotW = W - padL - padR
    const count = Math.max(1, buckets.length)
    const stepX = plotW / count
    const barW = Math.max(3, Math.min(18, stepX * 0.56))

    const points = buckets.map((b, i) => {
      const cx = padL + stepX * i + stepX / 2
      const vol = volumes[i]
      const barH = (vol / maxVol) * plotH
      const barY = padT + plotH - barH
      const turn = turnovers[i]
      const turnY = turn != null ? padT + plotH - (turn / maxTurn) * plotH : null
      return { cx, barX: cx - barW / 2, barY, barH, turn, turnY, bucket: b }
    })

    const linePts = points.filter((p): p is typeof p & { turnY: number } => p.turnY != null)
    const linePath = linePts
      .map((p, idx) => `${idx === 0 ? 'M' : 'L'}${p.cx.toFixed(1)},${p.turnY.toFixed(1)}`)
      .join(' ')
    const areaPath =
      linePts.length >= 2
        ? `${linePath} L${linePts[linePts.length - 1].cx.toFixed(1)},${String(padT + plotH)} L${linePts[0].cx.toFixed(1)},${String(padT + plotH)} Z`
        : ''
    const avgY = avgTurn != null ? padT + plotH - (avgTurn / maxTurn) * plotH : null

    return {
      W,
      H,
      padL,
      padR,
      padT,
      padB,
      plotW,
      plotH,
      barW,
      maxVol,
      maxTurn,
      points,
      linePath,
      areaPath,
      avgY,
      avgTurn,
    }
  }, [buckets, avgTurnoverX100, W, i18n])

  const activeIdx = hoveredIdx != null && hoveredIdx < buckets.length ? hoveredIdx : buckets.length - 1
  const active = buckets.at(activeIdx)
  const activePt = chart.points.at(activeIdx)

  return (
    <Panel className="flex flex-col p-4 sm:p-5">
      <div>
        <h3 className="text-sm font-semibold text-content-primary">
          {i18n.t('liquidity.poolTurnoverVolPoolVolume')}
        </h3>
        <p className="mt-0.5 text-xs text-content-tertiary">
          {window === '7d'
            ? i18n.t('liquidity.period6hTradedVolumeBarsAnnualizedDaily')
            : i18n.t('liquidity.dailyTradedVolumeBarsDailyVolume')}
        </p>
        <div className="mt-2 flex flex-wrap items-center gap-x-3 gap-y-1 font-mono text-2xs text-content-tertiary">
          <span className="inline-flex items-center gap-1">
            <span className="h-2 w-2 bg-chart-blue" />
            {i18n.t('liquidity.turnoverD')}
          </span>
          <span className="inline-flex items-center gap-1">
            <span className="h-2 w-2 bg-chart-accent/80" />
            {i18n.t('liquidity.volume')}
          </span>
          <span className="inline-flex items-center gap-1">
            <span className="h-0.5 w-3 border-t border-dashed border-chart-slate" />
            {chart.avgTurn == null
              ? i18n.t('liquidity.periodAvg')
              : i18n.t('liquidity.periodAverage', {
                  average: i18n.fmt.decimal(chart.avgTurn, chart.avgTurn >= 100 ? 1 : 2),
                })}
          </span>
        </div>
      </div>

      {active ? (
        <div className="mt-3 flex flex-wrap items-center justify-between gap-x-3 gap-y-1 border border-brand-border/20 bg-app-bg/60 px-3 py-2 font-mono text-xs tabular-nums">
          <span className="whitespace-nowrap text-content-tertiary">
            {formatBucketLabel(i18n, active.bucketStart, window)} UTC
          </span>
          <div className="flex flex-wrap items-center gap-x-2.5 gap-y-0.5 whitespace-nowrap">
            <span className="font-semibold text-chart-blue">
              {i18n.t('liquidity.annualizedturnoverdailyx100D', {
                annualizedTurnoverDailyX100: i18n.fmt.formatTurnoverX100(active.annualizedTurnoverDailyX100),
              })}
            </span>
            <span className="text-chart-accent">
              {i18n.t('liquidity.volVolumeassets', {
                volumeAssets: i18n.fmt.formatCompactAssets(active.volumeAssets),
              })}
            </span>
            <span className="text-content-secondary">
              {i18n.t('liquidity.pool', {
                state: active.poolTvlAssets ? i18n.fmt.formatCompactAssets(active.poolTvlAssets) : '—',
              })}
            </span>
            {active.takeRateBpsX100 != null ? (
              <span className="text-content-secondary">
                {i18n.t('liquidity.takeRate', {
                  takeRateBpsX100: i18n.fmt.formatTakeRateBpsX100(active.takeRateBpsX100),
                })}
              </span>
            ) : null}
          </div>
        </div>
      ) : null}

      <div ref={chartRef} className="mt-auto pt-3">
        <svg
          viewBox={`0 0 ${String(chart.W)} ${String(chart.H)}`}
          className="h-auto w-full cursor-crosshair touch-pan-y touch-pinch-zoom select-none font-mono text-2xs"
          aria-label={i18n.t('liquidity.poolTurnoverMultipleAndTradedVolume')}
          {...chartInspection({
            count: buckets.length,
            index: activeIdx,
            width: chart.W,
            select: setHoveredIdx,
            xAt: (i) => chart.points[i].cx,
            valueText: active
              ? i18n.t('liquidity.utcTurnoverPerDayVolume', {
                  bucketStart: formatBucketLabel(i18n, active.bucketStart, window),
                  annualizedTurnoverDailyX100: i18n.fmt.formatTurnoverX100(active.annualizedTurnoverDailyX100),
                  volumeAssets: i18n.fmt.formatCompactAssets(active.volumeAssets),
                })
              : '',
          })}
        >
          <defs>
            <linearGradient id="turnover-area-grad" x1="0" y1="0" x2="0" y2="1">
              <stop offset="0%" stopColor="var(--color-chart-blue)" stopOpacity="0.22" />
              <stop offset="100%" stopColor="var(--color-chart-blue)" stopOpacity="0.01" />
            </linearGradient>
          </defs>

          {/* Horizontal gridlines + Y labels */}
          {[0, 0.5, 1].map((frac) => {
            const y = chart.padT + chart.plotH * (1 - frac)
            const turnLbl = `${i18n.fmt.decimal(chart.maxTurn * frac, chart.maxTurn >= 20 ? 0 : 1)}×`
            const volLbl = formatCompactDollars(i18n, chart.maxVol * frac)
            return (
              <g key={frac}>
                <line
                  x1={chart.padL}
                  y1={y}
                  x2={chart.W - chart.padR}
                  y2={y}
                  stroke="var(--color-chart-accent)"
                  strokeOpacity={frac === 0 ? 0.22 : 0.1}
                  strokeWidth="1"
                />
                <text
                  x={chart.padL - 8}
                  y={y + 3.5}
                  textAnchor="end"
                  fill="var(--color-chart-blue)"
                >
                  {turnLbl}
                </text>
                <text
                  x={chart.W - chart.padR + 8}
                  y={y + 3.5}
                  textAnchor="start"
                  fill="var(--color-chart-accent)"
                >
                  {volLbl}
                </text>
              </g>
            )
          })}

          {/* Average turnover reference line */}
          {chart.avgY != null && chart.avgTurn != null ? (
            <g>
              <line
                x1={chart.padL}
                y1={chart.avgY}
                x2={chart.W - chart.padR}
                y2={chart.avgY}
                stroke="var(--color-chart-slate)"
                strokeWidth="1"
                strokeDasharray="4 4"
              />
            </g>
          ) : null}

          {/* Volume bars */}
          {chart.points.map((pt, i) => (
            <rect
              key={pt.bucket.bucketStart}
              x={pt.barX}
              y={pt.barY}
              width={chart.barW}
              height={Math.max(0, pt.barH)}
              fill="var(--color-chart-accent)"
              fillOpacity={i === activeIdx ? 1 : 0.8}
            />
          ))}

          {/* Turnover area + line */}
          {chart.areaPath ? <path d={chart.areaPath} fill="url(#turnover-area-grad)" /> : null}
          {chart.linePath ? (
            <path
              d={chart.linePath}
              fill="none"
              stroke="var(--color-chart-blue)"
              strokeWidth="2.2"
              strokeLinejoin="round"
              strokeLinecap="round"
            />
          ) : null}

          {/* Active hover crosshair & point */}
          {activePt ? (
            <g>
              <line
                x1={activePt.cx}
                y1={chart.padT}
                x2={activePt.cx}
                y2={chart.padT + chart.plotH}
                stroke="var(--color-content-primary)"
                strokeOpacity="0.25"
                strokeWidth="1"
                strokeDasharray="2 2"
              />
              {activePt.turnY != null ? (
                <>
                  <circle cx={activePt.cx} cy={activePt.turnY} r="6" fill="var(--color-chart-blue)" fillOpacity="0.24" />
                  <circle cx={activePt.cx} cy={activePt.turnY} r="3.2" fill="var(--color-chart-blue)" />
                </>
              ) : null}
            </g>
          ) : null}

          <BucketTicks
            buckets={buckets}
            field="bucketStart"
            window={window}
            left={chart.padL}
            right={chart.W - chart.padR}
            y={chart.H - 8}
          />
        </svg>
      </div>
    </Panel>
  )
}

function OpenInterestSkewChart({ buckets, window }: { buckets: PoolEfficiencyBucket[]; window: EfficiencyWindow }) {
  const i18n = useMessages()
  const [hoveredIdx, setHoveredIdx] = useState<number | null>(null)

  const [chartRef, W] = useContainerWidth(600)
  const chart = useMemo(() => {
    const H = 224
    const padR = 18
    const padT = 18
    const padB = 33
    const plotH = H - padT - padB

    const parsed = buckets.map((b) => {
      const longOi = parseAssetsNum(b.longOiAssets)
      const shortOi = parseAssetsNum(b.shortOiAssets)
      const grossOi = longOi + shortOi
      const netSkewSigned = parseAssetsNum(b.netSkewAssets)
      const absSkew = Math.abs(netSkewSigned)
      const poolTvl = b.poolTvlAssets ? parseAssetsNum(b.poolTvlAssets) : null
      const juniorTvl = b.juniorTvlAssets ? parseAssetsNum(b.juniorTvlAssets) : null
      return { b, longOi, shortOi, grossOi, netSkewSigned, absSkew, poolTvl, juniorTvl }
    })

    const maxY = Math.max(1, ...parsed.map((p) => Math.max(p.grossOi, p.poolTvl ?? 0, p.absSkew))) * 1.12

    const padL = Math.max(
      50,
      axisGutter(maxY, (n) => formatCompactDollars(i18n, n)),
    )
    const plotW = W - padL - padR
    const count = Math.max(1, parsed.length)
    const xFor = (i: number) => (count === 1 ? padL + plotW / 2 : padL + (i / (count - 1)) * plotW)
    const yFor = (val: number) => padT + plotH - (val / maxY) * plotH
    const baseY = padT + plotH

    const pts = parsed.map((p, i) => ({
      ...p,
      x: xFor(i),
      longY: yFor(p.longOi),
      grossY: yFor(p.grossOi),
      skewY: yFor(p.absSkew),
      poolY: p.poolTvl != null ? yFor(p.poolTvl) : null,
      juniorY: p.juniorTvl != null ? yFor(p.juniorTvl) : null,
    }))

    const buildLine = (coords: { x: number; y: number }[]) =>
      coords.map((c, idx) => `${idx === 0 ? 'M' : 'L'}${c.x.toFixed(1)},${c.y.toFixed(1)}`).join(' ')

    const longAreaPath =
      pts.length >= 2
        ? `${buildLine(pts.map((p) => ({ x: p.x, y: p.longY })))} L${pts[pts.length - 1].x.toFixed(1)},${String(baseY)} L${pts[0].x.toFixed(1)},${String(baseY)} Z`
        : ''
    const shortAreaPath =
      pts.length >= 2
        ? `${buildLine(pts.map((p) => ({ x: p.x, y: p.grossY })))} ${[...pts]
            .reverse()
            .map((p) => `L${p.x.toFixed(1)},${p.longY.toFixed(1)}`)
            .join(' ')} Z`
        : ''
    const grossLinePath = buildLine(pts.map((p) => ({ x: p.x, y: p.grossY })))
    const skewLinePath = buildLine(pts.map((p) => ({ x: p.x, y: p.skewY })))
    const poolLinePts = pts
      .filter((p): p is typeof p & { poolY: number } => p.poolY != null)
      .map((p) => ({ x: p.x, y: p.poolY }))
    const poolLinePath = buildLine(poolLinePts)
    const juniorLinePts = pts
      .filter((p): p is typeof p & { juniorY: number } => p.juniorY != null)
      .map((p) => ({ x: p.x, y: p.juniorY }))
    const juniorLinePath = buildLine(juniorLinePts)

    return {
      W,
      H,
      padL,
      padR,
      padT,
      padB,
      plotW,
      plotH,
      maxY,
      pts,
      longAreaPath,
      shortAreaPath,
      grossLinePath,
      skewLinePath,
      poolLinePath,
      poolLinePts,
      juniorLinePath,
      juniorLinePts,
    }
  }, [buckets, W, i18n])

  const activeIdx = hoveredIdx != null && hoveredIdx < buckets.length ? hoveredIdx : buckets.length - 1
  const active = buckets.at(activeIdx)
  const activePt = chart.pts.at(activeIdx)

  return (
    <Panel className="flex flex-col p-4 sm:p-5">
      <div>
        <h3 className="text-sm font-semibold text-content-primary">
          {i18n.t('liquidity.openInterestHousepoolSkew')}
        </h3>
        <p className="mt-0.5 text-xs text-content-tertiary">{i18n.t('liquidity.stackedLongShortOiVsHousepool')}</p>
        <div className="mt-2 flex flex-wrap items-center gap-x-3 gap-y-1 font-mono text-2xs text-content-tertiary">
          <span className="inline-flex items-center gap-1">
            <span className="h-2 w-2 bg-chart-blue/80" />
            {i18n.t('liquidity.long')}
          </span>
          <span className="inline-flex items-center gap-1">
            <span className="h-2 w-2 bg-chart-violet/80" />
            {i18n.t('liquidity.short')}
          </span>
          <span className="inline-flex items-center gap-1">
            <span className="h-0.5 w-3 bg-chart-gold" />
            {i18n.t('liquidity.netSkew')}
          </span>
          <span className="inline-flex items-center gap-1">
            <span className="h-0.5 w-3 border-t border-dashed border-chart-accent" />
            {i18n.t('liquidity.poolTvl')}
          </span>
        </div>
      </div>

      {active ? (
        <div className="mt-3 flex flex-wrap items-center justify-between gap-x-3 gap-y-1 border border-brand-border/20 bg-app-bg/60 px-3 py-2 font-mono text-xs tabular-nums">
          <span className="whitespace-nowrap text-content-tertiary">
            {formatBucketLabel(i18n, active.bucketEnd, window)} UTC
          </span>
          <div className="flex flex-wrap items-center gap-x-2.5 gap-y-0.5 whitespace-nowrap">
            <span className="text-chart-blue">
              {i18n.t('liquidity.lLongoiassets', {
                longOiAssets: i18n.fmt.formatCompactAssets(active.longOiAssets, ''),
              })}
            </span>
            <span className="text-chart-violet">
              {i18n.t('liquidity.sShortoiassets', {
                shortOiAssets: i18n.fmt.formatCompactAssets(active.shortOiAssets, ''),
              })}
            </span>
            <span className="font-semibold text-chart-gold">
              {i18n.t('liquidity.skew', {
                netSkewAssets: i18n.fmt.formatSignedAssets(active.netSkewAssets, ''),
              })}
            </span>
            {active.grossOiToPoolBps != null ? (
              <span className="text-content-secondary">
                {i18n.t('liquidity.oiPool', {
                  grossOiToPoolBps: i18n.fmt.formatPoolBpsPercent(active.grossOiToPoolBps),
                })}
              </span>
            ) : null}
          </div>
        </div>
      ) : null}

      <div ref={chartRef} className="mt-auto pt-3">
        <svg
          viewBox={`0 0 ${String(chart.W)} ${String(chart.H)}`}
          className="h-auto w-full cursor-crosshair touch-pan-y touch-pinch-zoom select-none font-mono text-2xs"
          aria-label={i18n.t('liquidity.openInterestAndHousepoolSkewOver')}
          {...chartInspection({
            count: buckets.length,
            index: activeIdx,
            width: chart.W,
            select: setHoveredIdx,
            xAt: (i) => chart.pts[i].x,
            valueText: active
              ? i18n.t('liquidity.utcLongShortSkew', {
                  bucketEnd: formatBucketLabel(i18n, active.bucketEnd, window),
                  longOiAssets: i18n.fmt.formatCompactAssets(active.longOiAssets),
                  shortOiAssets: i18n.fmt.formatCompactAssets(active.shortOiAssets),
                  netSkewAssets: i18n.fmt.formatSignedAssets(active.netSkewAssets),
                })
              : '',
          })}
        >
          {/* Horizontal gridlines + Y labels */}
          {[0, 0.5, 1].map((frac) => {
            const y = chart.padT + chart.plotH * (1 - frac)
            return (
              <g key={frac}>
                <line
                  x1={chart.padL}
                  y1={y}
                  x2={chart.W - chart.padR}
                  y2={y}
                  stroke="var(--color-chart-accent)"
                  strokeOpacity={frac === 0 ? 0.22 : 0.1}
                  strokeWidth="1"
                />
                <text x={chart.padL - 8} y={y + 3.5} textAnchor="end" fill="var(--color-content-tertiary)">
                  {formatCompactDollars(i18n, chart.maxY * frac)}
                </text>
              </g>
            )
          })}

          {/* Stacked Long + Short OI areas */}
          {chart.longAreaPath ? (
            <path d={chart.longAreaPath} fill="var(--color-chart-blue)" fillOpacity="0.22" />
          ) : null}
          {chart.shortAreaPath ? (
            <path d={chart.shortAreaPath} fill="var(--color-chart-violet)" fillOpacity="0.24" />
          ) : null}
          {chart.grossLinePath ? (
            <path
              d={chart.grossLinePath}
              fill="none"
              stroke="var(--color-content-primary)"
              strokeOpacity="0.45"
              strokeWidth="1.2"
            />
          ) : null}

          {/* Junior TVL subtle dotted reference */}
          {chart.juniorLinePath ? (
            <path
              d={chart.juniorLinePath}
              fill="none"
              stroke="var(--color-content-tertiary)"
              strokeOpacity="0.5"
              strokeWidth="1"
              strokeDasharray="2 3"
            />
          ) : null}

          {/* HousePool TVL dashed capacity line */}
          {chart.poolLinePath ? (
            <g>
              <path
                d={chart.poolLinePath}
                fill="none"
                stroke="var(--color-chart-accent)"
                strokeOpacity="0.8"
                strokeWidth="1.5"
                strokeDasharray="5 4"
              />
              {chart.poolLinePts.length > 0 ? (
                <text
                  x={chart.padL + 4}
                  y={Math.max(chart.padT + 10, chart.poolLinePts[0].y - 5)}
                  fill="var(--color-chart-accent)"
                >
                  {i18n.t('liquidity.poolTvl2')}
                </text>
              ) : null}
            </g>
          ) : null}

          {/* |Net Skew| line */}
          {chart.skewLinePath ? (
            <path
              d={chart.skewLinePath}
              fill="none"
              stroke="var(--color-chart-gold)"
              strokeWidth="2.1"
              strokeLinejoin="round"
              strokeLinecap="round"
            />
          ) : null}

          {/* Active hover crosshair & dots */}
          {activePt ? (
            <g>
              <line
                x1={activePt.x}
                y1={chart.padT}
                x2={activePt.x}
                y2={chart.padT + chart.plotH}
                stroke="var(--color-content-primary)"
                strokeOpacity="0.25"
                strokeWidth="1"
                strokeDasharray="2 2"
              />
              <circle cx={activePt.x} cy={activePt.grossY} r="3" fill="var(--color-content-primary)" />
              <circle
                cx={activePt.x}
                cy={activePt.skewY}
                r="5.5"
                fill="var(--color-chart-gold)"
                fillOpacity="0.25"
              />
              <circle cx={activePt.x} cy={activePt.skewY} r="3" fill="var(--color-chart-gold)" />
            </g>
          ) : null}

          <BucketTicks
            buckets={buckets}
            field="bucketEnd"
            window={window}
            left={chart.padL}
            right={chart.W - chart.padR}
            y={chart.H - 8}
          />
        </svg>
      </div>
    </Panel>
  )
}

export interface PoolEfficiencySectionProps {
  data: LiquidityEfficiencyResponse | undefined
  isLoading: boolean
  isError: boolean
  error: Error | null
  onRetry?: () => void
}

export function PoolEfficiencySection({ data, isLoading, isError, error, onRetry }: PoolEfficiencySectionProps) {
  const i18n = useMessages()
  const [window, setWindow] = useState<EfficiencyWindow>('7d')

  const endpointMissing = error instanceof InsightsApiError && error.status === 404
  const summary = data?.summary ?? null
  const activeSeries = data ? (window === '7d' ? data.series7d : data.series30d) : []
  const avgTurnoverX100 =
    window === '7d' ? (summary?.turnover7dAvgDailyX100 ?? null) : (summary?.turnover30dAvgDailyX100 ?? null)

  const netSkewSigned = summary ? BigInt(summary.currentNetSkewAssets) : 0n
  const netSkewDirection =
    netSkewSigned > 0n
      ? i18n.t('liquidity.netLong')
      : netSkewSigned < 0n
        ? i18n.t('liquidity.netShort')
        : i18n.t('analytics.bias.balanced')
  const juniorBufferTone =
    summary?.netSkewToJuniorBps != null && summary.netSkewToJuniorBps >= 10000
      ? 'text-brand-orange'
      : summary?.netSkewToJuniorBps != null && summary.netSkewToJuniorBps >= 7500
        ? 'text-brand-yellow'
        : 'text-content-primary'

  return (
    <section aria-labelledby="pool-efficiency-title" id="pool-efficiency" className="space-y-4">
      <div className="flex flex-wrap items-end justify-between gap-3">
        <div>
          <h2 id="pool-efficiency-title" className="text-xl font-semibold">
            {i18n.t('liquidity.poolCapitalEfficiencyOpenInterest')}
          </h2>
          <p className="mt-1 text-xs text-content-tertiary">
            {i18n.t('liquidity.tradedNotionalTurnoverAgainstHousepoolTvl')}
          </p>
        </div>

        <div className="flex flex-wrap items-center gap-3">
          {summary?.poolTvlAssets ? (
            <span className="font-mono text-xs text-content-secondary">
              {i18n.rich('liquidity.poolTvlStrongState', {
                strong: (
                  <strong className="text-content-primary">
                    {i18n.fmt.formatCompactAssets(summary.poolTvlAssets)}
                  </strong>
                ),
                state:
                  summary.seniorTvlAssets && summary.juniorTvlAssets
                    ? i18n.t('liquidity.srJr', {
                        seniorTvlAssets: i18n.fmt.formatCompactAssets(summary.seniorTvlAssets, ''),
                        juniorTvlAssets: i18n.fmt.formatCompactAssets(summary.juniorTvlAssets, ''),
                      })
                    : '',
              })}
            </span>
          ) : null}

          <SlidingGroup
            indicatorClassName="selected-control"
            role="group"
            aria-label={i18n.t('liquidity.capitalEfficiencyChartTimeframe')}
            className="inline-flex border border-brand-border/35 bg-app-bg p-0.5 font-mono text-xs"
          >
            <button
              type="button"
              onClick={() => {
                setWindow('7d')
              }}
              aria-pressed={window === '7d'}
              className={`min-h-touch min-w-touch cursor-pointer px-2.5 py-1 font-semibold transition-colors lg:min-h-control lg:min-w-control ${
                window === '7d'
                  ? 'text-brand-peach'
                  : 'text-content-secondary hover:text-content-primary'
              }`}
            >
              {i18n.t('analytics.period7d')}
            </button>
            <button
              type="button"
              onClick={() => {
                setWindow('30d')
              }}
              aria-pressed={window === '30d'}
              className={`min-h-touch min-w-touch cursor-pointer px-2.5 py-1 font-semibold transition-colors lg:min-h-control lg:min-w-control ${
                window === '30d'
                  ? 'text-brand-peach'
                  : 'text-content-secondary hover:text-content-primary'
              }`}
            >
              {i18n.t('analytics.period30d')}
            </button>
          </SlidingGroup>
        </div>
      </div>

      {isLoading ? (
        <Panel>
          <LoadingState rows={4} />
        </Panel>
      ) : endpointMissing ? (
        <div
          role="status"
          className="border border-brand-border/30 bg-surface-panel px-4 py-3 text-xs text-content-secondary"
        >
          {i18n.rich('liquidity.poolCapitalEfficiencyOiHistoryWill', {
            code: <code className="font-mono">{'/api/insights/v1/liquidity/efficiency'}</code>,
          })}
        </div>
      ) : isError && !data ? (
        <ErrorState
          title={i18n.t('liquidity.poolCapitalEfficiencyUnavailable')}
          message={i18n.error(error, i18n.t('liquidity.couldNotLoadPoolEfficiencyTelemetry'))}
          onRetry={onRetry}
        />
      ) : !summary ? (
        <Panel>
          <EmptyState
            title={i18n.t('liquidity.noPoolEfficiencyHistoryYet')}
            message={i18n.t('liquidity.volumeToPoolTurnoverAndOpen')}
          />
        </Panel>
      ) : (
        <div className="space-y-4">
          {/* Unified Hairline Efficiency & Risk Strip */}
          <Panel>
            <dl className="grid grid-cols-1 divide-y divide-brand-border/15 sm:grid-cols-2 lg:grid-cols-5 lg:divide-x lg:divide-y-0">
              <div className="px-4 py-3">
                <dt className="text-xs font-semibold uppercase tracking-label text-brand-detail">
                  {i18n.t('liquidity.period24hPoolTurnover')}
                </dt>
                <dd className="mt-1 font-mono text-2xl font-bold tabular-nums text-chart-blue">
                  {i18n.fmt.formatTurnoverX100(summary.turnover24hX100)}
                </dd>
                <dd className="mt-1 font-mono text-xs tabular-nums text-content-tertiary">
                  {i18n.t('liquidity.period7dAvg30d', {
                    turnover7dAvgDailyX100: i18n.fmt.formatTurnoverX100(summary.turnover7dAvgDailyX100),
                    turnover30dAvgDailyX100: i18n.fmt.formatTurnoverX100(summary.turnover30dAvgDailyX100),
                  })}
                </dd>
              </div>

              <div className="px-4 py-3">
                <dt className="text-xs font-semibold uppercase tracking-label text-content-tertiary">
                  {i18n.t('liquidity.grossOiPool')}
                </dt>
                <dd className="mt-1 font-mono text-2xl font-bold tabular-nums text-content-primary">
                  {i18n.fmt.formatPoolBpsPercent(summary.grossOiToPoolBps)}
                </dd>
                <dd className="mt-1 font-mono text-xs tabular-nums text-content-tertiary">
                  {i18n.t('liquidity.open', {
                    currentGrossOiAssets: i18n.fmt.formatCompactAssets(summary.currentGrossOiAssets),
                  })}
                </dd>
              </div>

              <div className="px-4 py-3">
                <dt className="text-xs font-semibold uppercase tracking-label text-content-tertiary">
                  {i18n.t('liquidity.netSkewPool')}
                </dt>
                <dd
                  className={`mt-1 font-mono text-2xl font-bold tabular-nums ${
                    netSkewSigned > 0n
                      ? 'text-chart-blue'
                      : netSkewSigned < 0n
                        ? 'text-chart-violet'
                        : 'text-content-primary'
                  }`}
                >
                  {i18n.fmt.formatPoolBpsPercent(summary.netSkewToPoolBps)}
                </dd>
                <dd className="mt-1 font-mono text-xs tabular-nums text-content-tertiary">
                  {i18n.fmt.formatSignedAssets(summary.currentNetSkewAssets)} ({netSkewDirection})
                </dd>
              </div>

              <div className="px-4 py-3">
                <dt className="text-xs font-semibold uppercase tracking-label text-content-tertiary">
                  {i18n.t('liquidity.juniorSkewBuffer')}
                </dt>
                <dd className={`mt-1 font-mono text-2xl font-bold tabular-nums ${juniorBufferTone}`}>
                  {i18n.fmt.formatPoolBpsPercent(summary.netSkewToJuniorBps)}
                </dd>
                <dd className="mt-1 font-mono text-xs tabular-nums text-content-tertiary">
                  {i18n.t('liquidity.netSkewVs', {
                    state: summary.juniorTvlAssets
                      ? i18n.fmt.formatCompactAssets(summary.juniorTvlAssets)
                      : i18n.t('analytics.junior'),
                  })}
                </dd>
              </div>

              <div className="px-4 py-3">
                <dt className="text-xs font-semibold uppercase tracking-label text-content-tertiary">
                  {i18n.t('liquidity.period7dLpFeeVelocity')}
                </dt>
                <dd className="mt-1 font-mono text-2xl font-bold tabular-nums text-brand-peach">
                  {summary.annualizedFeeYield7dBps != null
                    ? i18n.fmt.percent(summary.annualizedFeeYield7dBps / 100, 1)
                    : '—'}
                </dd>
                <dd className="mt-1 font-mono text-xs tabular-nums text-content-tertiary">
                  {i18n.t('liquidity.aprTakeRate', {
                    effectiveTakeRate7dBpsX100: i18n.fmt.formatTakeRateBpsX100(summary.effectiveTakeRate7dBpsX100),
                  })}
                </dd>
              </div>
            </dl>
          </Panel>

          {/* Paired Time-Series Charts */}
          {activeSeries.length > 0 ? (
            <div key={window} className="grid gap-4 lg:grid-cols-2">
              <TurnoverVolumeChart
                buckets={activeSeries}
                window={window}
                avgTurnoverX100={avgTurnoverX100}
              />
              <OpenInterestSkewChart buckets={activeSeries} window={window} />
            </div>
          ) : null}
        </div>
      )}
    </section>
  )
}
