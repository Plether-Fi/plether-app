import { type Messages, useMessages } from '../i18n/wallet'
import { useMemo, useState } from 'react'
import { type ExposureTimelinePoint } from '../api/positions'
import { chartInspection } from './chartInspection'
import { useContainerWidth } from '../hooks/useContainerWidth'
import { ChartTimeAxis } from './ChartTimeAxis'
import { EmptyState, Panel } from './ui'
import { SlidingGroup } from './SlidingGroup'

interface WalletExposureChartProps {
  points: ExposureTimelinePoint[]
  releaseVersion?: string | null
}

type ExposureChartMode = 'notional' | 'leverage'

const DEFAULT_WIDTH = 1040
const HEIGHT = 236
const PAD_LEFT = 12
const PAD_RIGHT = 98
const PAD_TOP = 18
const PAD_BOTTOM = 34

function parseAssetNum(raw: string): number {
  const n = Number(raw)
  return Number.isFinite(n) ? n / 1_000_000 : 0
}

function formatAxisNotional(i18n: Messages, value: number): string {
  const abs = Math.abs(value)
  const sign = value > 0 ? '+' : value < 0 ? '-' : ''
  if (abs >= 1_000_000) return i18n.t('analytics.signAbsM', { sign, abs: i18n.fmt.decimal(abs / 1_000_000, 1) })
  if (abs >= 1_000) return i18n.t('analytics.signAbsK', { sign, abs: i18n.fmt.decimal(abs / 1_000, 1) })
  return `${sign}${i18n.fmt.decimal(abs, 0)}`
}

export function WalletExposureChart({ points, releaseVersion }: WalletExposureChartProps) {
  const i18n = useMessages()
  const [mode, setMode] = useState<ExposureChartMode>('notional')
  const [hoveredIdx, setHoveredIdx] = useState<number | null>(null)
  const [chartBoxRef, chartWidth] = useContainerWidth(DEFAULT_WIDTH)

  const plotW = chartWidth - PAD_LEFT - PAD_RIGHT
  const plotH = HEIGHT - PAD_TOP - PAD_BOTTOM

  const chart = useMemo(() => {
    if (points.length === 0) return null
    const minTs = points[0].timestamp
    const maxTs = points[points.length - 1].timestamp
    const spanTs = Math.max(1, maxTs - minTs)

    const xOf = (ts: number, idx: number) =>
      points.length === 1
        ? PAD_LEFT + plotW / 2
        : PAD_LEFT + (minTs === maxTs ? idx / (points.length - 1) : (ts - minTs) / spanTs) * plotW

    if (mode === 'notional') {
      const vals = points.map((p) => parseAssetNum(p.signedNotionalAssets))
      const maxAbs = Math.max(...vals.map((v) => Math.abs(v)), 100)
      const paddedMax = maxAbs * 1.15
      const zeroY = PAD_TOP + plotH / 2
      const yOf = (val: number) => zeroY - (val / paddedMax) * (plotH / 2)

      const coords = points.map((p, i) => ({
        x: xOf(p.timestamp, i),
        y: yOf(vals[i]),
        val: vals[i],
        pt: p,
      }))

      // Build step-after line & split chart-blue/negative fills cleanly
      let linePath = `M${coords[0].x.toFixed(1)},${coords[0].y.toFixed(1)}`
      for (let i = 1; i < coords.length; i += 1) {
        linePath += ` H${coords[i].x.toFixed(1)} V${coords[i].y.toFixed(1)}`
      }

      const posSegments: string[] = []
      const negSegments: string[] = []
      for (let i = 0; i < coords.length - 1; i += 1) {
        const a = coords[i]
        const b = coords[i + 1]
        if (a.val > 0) {
          posSegments.push(
            `M${a.x.toFixed(1)},${zeroY.toFixed(1)} V${a.y.toFixed(1)} H${b.x.toFixed(1)} V${zeroY.toFixed(1)} Z`,
          )
        } else if (a.val < 0) {
          negSegments.push(
            `M${a.x.toFixed(1)},${zeroY.toFixed(1)} V${a.y.toFixed(1)} H${b.x.toFixed(1)} V${zeroY.toFixed(1)} Z`,
          )
        }
      }

      return {
        kind: 'notional' as const,
        coords,
        linePath,
        posSegments,
        negSegments,
        zeroY,
        yTicks: [
          {
            y: yOf(paddedMax * 0.85),
            label: i18n.t('wallet.paddedmaxL', { paddedMax: formatAxisNotional(i18n, paddedMax * 0.85) }),
          },
          { y: zeroY, baseline: true, label: i18n.t('wallet.flat0') },
          {
            y: yOf(-paddedMax * 0.85),
            label: i18n.t('wallet.axisnotionalS', { axisNotional: formatAxisNotional(i18n, -paddedMax * 0.85) }),
          },
        ],
      }
    }

    // Leverage mode
    const vals = points.map((p) => p.leverageX100 / 100)
    const maxLev = Math.max(...vals, 5)
    const ceiling = Math.ceil((maxLev * 1.15) / 5) * 5
    const yOf = (val: number) => PAD_TOP + plotH - (val / Math.max(ceiling, 1)) * plotH

    const coords = points.map((p, i) => ({
      x: xOf(p.timestamp, i),
      y: yOf(vals[i]),
      val: vals[i],
      pt: p,
    }))

    let linePath = `M${coords[0].x.toFixed(1)},${coords[0].y.toFixed(1)}`
    for (let i = 1; i < coords.length; i += 1) {
      linePath += ` H${coords[i].x.toFixed(1)} V${coords[i].y.toFixed(1)}`
    }
    const baseLineY = PAD_TOP + plotH
    const areaPath =
      `${linePath} L${coords[coords.length - 1].x.toFixed(1)},${baseLineY.toFixed(1)} L${coords[0].x.toFixed(1)},${baseLineY.toFixed(1)} Z`

    return {
      kind: 'leverage' as const,
      coords,
      linePath,
      areaPath,
      zeroY: baseLineY,
      yTicks: [
        { y: yOf(ceiling), label: `${String(ceiling)}×` },
        { y: yOf(ceiling / 2), label: `${i18n.fmt.decimal(ceiling / 2, 0)}×` },
        { y: baseLineY, label: '0×' },
      ],
    }
  }, [i18n, points, mode, plotW, plotH])

  const activeIdx =
    hoveredIdx !== null && hoveredIdx >= 0 && hoveredIdx < points.length ? hoveredIdx : points.length - 1
  const activePt = points.at(activeIdx)
  const notional =
    activePt?.side === 'flat'
      ? i18n.t('wallet.period000Usdg', { assetSymbol: i18n.assetSymbol })
      : i18n.fmt.formatCompactAssets(activePt?.absNotionalAssets)
  const leverage = activePt?.side === 'flat' ? '0×' : i18n.fmt.formatLeverageX100(activePt?.leverageX100)

  return (
    <Panel className="p-4 sm:p-6">
      <div className="flex flex-col justify-between gap-3 sm:flex-row sm:items-start">
        <div>
          <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
            {i18n.t('wallet.marketExposureLeverageOverTime')}
          </p>
          <p className="mt-1 text-xs text-content-tertiary">
            {mode === 'notional'
              ? i18n.t('wallet.signedPlxyPerpNotionalExposureAbove', {
                  releaseVersion: releaseVersion ?? i18n.t('wallet.current'),
                })
              : i18n.t('wallet.effectivePositionLeverageNotionalLockedMargin')}
          </p>
        </div>

        <SlidingGroup
          className="flex items-stretch gap-1 sm:shrink-0"
          role="group"
          aria-label={i18n.t('wallet.exposureChartMode')}
        >
          {(
            [
              ['notional', i18n.t('wallet.exposureAxis', { assetSymbol: i18n.assetSymbol })],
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
              className={`min-h-touch border px-3 py-1.5 text-xs font-semibold transition-colors lg:min-h-control ${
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
            title={i18n.t('wallet.noExposureHistoryYet')}
            message={i18n.t('wallet.thisTradingAccountHasNotOpened')}
          />
        </div>
      ) : (
        <div className="mt-4 space-y-3">
          {/* Calm single-line telemetry readout */}
          <div className="flex flex-wrap items-center justify-between gap-3 border border-brand-border/20 bg-app-bg px-4 py-2 text-xs">
            <div className="flex flex-wrap items-center gap-3">
              <span className="font-mono text-content-tertiary">{i18n.fmt.formatUtc(activePt.occurredAt)}</span>
              <span
                className={`border px-1.5 py-0.5 font-mono text-xs font-semibold uppercase ${
                  activePt.side === 'long'
                    ? 'border-chart-blue/40 bg-chart-blue/10 text-chart-blue'
                    : activePt.side === 'short'
                      ? 'border-chart-violet/40 bg-chart-violet/10 text-chart-violet'
                      : 'border-brand-border/30 bg-surface-panel text-content-tertiary'
                }`}
              >
                {i18n.code(activePt.side)}
              </span>
              <span className="text-content-secondary">{i18n.activity(activePt.eventType)}</span>
            </div>
            <div className="flex flex-wrap items-center gap-x-4 gap-y-1.5 font-mono tabular-nums">
              <span>
                <span className="text-content-tertiary">{i18n.t('wallet.notional')}</span>
                <span className="font-semibold text-content-primary">{notional}</span>
              </span>
              <span>
                <span className="text-content-tertiary">{i18n.t('wallet.leverage')}</span>
                <span className="font-semibold text-chart-accent">{leverage}</span>
              </span>
              <span>
                <span className="text-content-tertiary">{i18n.t('wallet.margin')}</span>
                <span className="text-content-primary">{i18n.fmt.formatCompactAssets(activePt.marginAssets)}</span>
              </span>
            </div>
          </div>

          <div ref={chartBoxRef} className="w-full border border-brand-border/20 bg-app-bg p-2">
            <svg
              viewBox={`0 0 ${String(chartWidth)} ${String(HEIGHT)}`}
              style={{ height: `${String(HEIGHT)}px` }}
              className="block w-full cursor-crosshair touch-pan-y touch-pinch-zoom select-none overflow-visible"
              aria-label={
                mode === 'notional'
                  ? i18n.t('wallet.walletSignedNotionalExposureOverTime')
                  : i18n.t('wallet.walletEffectiveLeverageOverTime')
              }
              {...chartInspection({
                count: points.length,
                index: activeIdx,
                width: chartWidth,
                select: setHoveredIdx,
                xAt: (i) => chart.coords[i].x,
                valueText: i18n.t('wallet.notionalLeverage', {
                  occurredAt: i18n.fmt.formatUtc(activePt.occurredAt),
                  side: i18n.code(activePt.side),
                  notional,
                  leverage,
                }),
              })}
            >
              <ChartTimeAxis
                start={chart.coords[0].pt.timestamp}
                end={chart.coords[chart.coords.length - 1].pt.timestamp}
                left={PAD_LEFT}
                right={PAD_LEFT + plotW}
                top={PAD_TOP}
                bottom={PAD_TOP + plotH}
              />
              {/* Grid lines & right axis labels */}
              {chart.yTicks.map((tick) => (
                <g key={tick.label}>
                  <line
                    x1={PAD_LEFT}
                    y1={tick.y}
                    x2={chartWidth - PAD_RIGHT}
                    y2={tick.y}
                    stroke="currentColor"
                    className={'baseline' in tick ? 'text-brand-border/50' : 'text-brand-border/20'}
                    strokeDasharray={'baseline' in tick ? '4 4' : undefined}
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

              {/* Shaded exposure fills */}
              {chart.kind === 'notional' ? (
                <>
                  {chart.posSegments.map((d, idx) => (
                    <path key={`p-${String(idx)}`} d={d} fill="var(--color-chart-blue)" fillOpacity={0.22} />
                  ))}
                  {chart.negSegments.map((d, idx) => (
                    <path key={`n-${String(idx)}`} d={d} fill="var(--color-chart-violet)" fillOpacity={0.22} />
                  ))}
                </>
              ) : (
                <path d={chart.areaPath} fill="var(--color-chart-accent)" fillOpacity={0.18} />
              )}

              {/* Step line */}
              <path
                d={chart.linePath}
                fill="none"
                stroke={mode === 'notional' ? 'var(--color-content-primary)' : 'var(--color-chart-accent)'}
                strokeWidth={2}
                strokeLinejoin="round"
              />

              {/* Event dots */}
              {chart.coords.map((c, idx) => {
                const isSelected = idx === activeIdx
                const fill =
                  mode === 'leverage'
                    ? 'var(--color-chart-accent)'
                    : c.pt.side === 'long'
                      ? 'var(--color-chart-blue)'
                      : c.pt.side === 'short'
                        ? 'var(--color-chart-violet)'
                        : 'var(--color-content-tertiary)'
                return (
                  <g key={`${String(c.pt.timestamp)}-${String(idx)}`}>
                    {isSelected ? (
                      <line
                        x1={c.x}
                        y1={PAD_TOP}
                        x2={c.x}
                        y2={PAD_TOP + plotH}
                        stroke="var(--color-chart-accent)"
                        strokeOpacity={0.45}
                        strokeDasharray="3 3"
                      />
                    ) : null}
                    <circle
                      cx={c.x}
                      cy={c.y}
                      r={isSelected ? 4.5 : 2.5}
                      fill={fill}
                      stroke="var(--color-app-bg)"
                      strokeWidth={1.25}
                    />
                  </g>
                )
              })}
            </svg>
          </div>
        </div>
      )}
    </Panel>
  )
}
