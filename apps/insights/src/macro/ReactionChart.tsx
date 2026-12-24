import { useCallback, useMemo, useState } from 'react'
import { useContainerWidth } from '../hooks/useContainerWidth'
import { formatUtc } from '../utils/format'
import { formatSignedPct } from './math.ts'
import type {
  MacroDisplayPoint,
  MacroEventMarker,
  MacroPointwiseBandPoint,
  MacroSeriesReleaseRow,
} from './types.ts'

export interface ReactionChartProps {
  mode: 'relative' | 'raw_plxy'
  activePoints?: readonly MacroDisplayPoint[]
  activeLabel?: string
  peers?: readonly MacroSeriesReleaseRow[]
  pointwiseBand?: readonly MacroPointwiseBandPoint[] | null
  isolatedPeerSlug?: string | null
  onClearIsolation?: () => void
  maxOffset?: 15 | 60 | 90
  markers?: readonly MacroEventMarker[]
  hideReleaseMarker?: boolean
  height?: number
}

interface SegmentPoint {
  x: number
  y: number
  offset: number
}

function formatUtcClockShort(iso: string | null): string {
  if (!iso) return ''
  const d = new Date(iso)
  if (Number.isNaN(d.getTime())) return ''
  const hh = String(d.getUTCHours()).padStart(2, '0')
  const mm = String(d.getUTCMinutes()).padStart(2, '0')
  return `${hh}:${mm}`
}

function markerColorHex(kind: MacroEventMarker['kind']): string {
  if (kind === 'press_conference') return '#6ee7ff'
  if (kind === 'overlap') return '#f7d977'
  return '#ffab96'
}

function buildSegmentedPath(points: readonly SegmentPoint[]): string {
  if (points.length === 0) return ''
  const parts: string[] = []
  let prevOffset: number | null = null
  for (const pt of points) {
    if (prevOffset === null || pt.offset - prevOffset > 1.15) {
      parts.push(`M${pt.x.toFixed(1)},${pt.y.toFixed(1)}`)
    } else {
      parts.push(`L${pt.x.toFixed(1)},${pt.y.toFixed(1)}`)
    }
    prevOffset = pt.offset
  }
  return parts.join(' ')
}

export function ReactionChart({
  mode,
  activePoints = [],
  activeLabel = 'Current release',
  peers = [],
  pointwiseBand = null,
  isolatedPeerSlug = null,
  onClearIsolation,
  maxOffset = 60,
  markers = [],
  hideReleaseMarker = false,
  height = 290,
}: ReactionChartProps) {
  const [containerRef, containerWidth] = useContainerWidth(720)
  const [hoverIdx, setHoverIdx] = useState<number | null>(null)

  const width = Math.max(280, containerWidth)
  const padLeft = 58
  const padRight = 18
  const padTop = 20
  const padBottom = 32
  const plotW = Math.max(160, width - padLeft - padRight)
  const plotH = Math.max(120, height - padTop - padBottom)

  const isSessionRawMode =
    hideReleaseMarker ||
    (mode === 'raw_plxy' &&
      activePoints.length > 0 &&
      !activePoints.some((pt) => pt.offsetMinutes < 0) &&
      (activePoints.at(-1)?.offsetMinutes ?? 0) > 15)

  const minOffset = isSessionRawMode ? 0 : -15
  const effectiveMaxOffset = isSessionRawMode
    ? Math.max(activePoints.at(-1)?.offsetMinutes ?? 60, 1)
    : maxOffset
  const spanOffset = Math.max(effectiveMaxOffset - minOffset, 1)

  const filteredActive = useMemo(
    () =>
      activePoints.filter(
        (pt) => pt.offsetMinutes >= minOffset && pt.offsetMinutes <= effectiveMaxOffset,
      ),
    [activePoints, effectiveMaxOffset, minOffset],
  )

  const finalizedActive = useMemo(
    () => filteredActive.filter((pt) => !pt.provisional),
    [filteredActive],
  )
  const provisionalPoint = useMemo(
    () => filteredActive.find((pt) => pt.provisional) ?? null,
    [filteredActive],
  )

  const visiblePeers = useMemo(() => {
    const withPoints = peers.filter((p) => p.overlayPoints.length >= 2)
    if (isolatedPeerSlug) {
      return withPoints.filter((p) => p.slug === isolatedPeerSlug)
    }
    return withPoints
  }, [isolatedPeerSlug, peers])

  const yDomain = useMemo(() => {
    const values: number[] = []
    if (mode === 'raw_plxy') {
      for (const pt of filteredActive) {
        if (Number.isFinite(pt.displayClose)) values.push(pt.displayClose)
      }
      if (values.length === 0) return { min: 0.99, max: 1.01 }
      const lo = Math.min(...values)
      const hi = Math.max(...values)
      const span = Math.max(hi - lo, 0.001)
      return { min: lo - span * 0.18, max: hi + span * 0.18 }
    }

    values.push(0)
    for (const pt of filteredActive) {
      if (pt.returnPct != null && Number.isFinite(pt.returnPct)) values.push(pt.returnPct)
    }
    for (const peer of visiblePeers) {
      for (const pt of peer.overlayPoints) {
        if (
          pt.offsetMinutes <= effectiveMaxOffset &&
          pt.returnPct != null &&
          Number.isFinite(pt.returnPct)
        ) {
          values.push(pt.returnPct)
        }
      }
    }
    if (pointwiseBand && !isolatedPeerSlug) {
      for (const pt of pointwiseBand) {
        if (pt.offsetMinutes <= effectiveMaxOffset) {
          values.push(pt.p25Pct, pt.p75Pct, pt.medianPct)
        }
      }
    }
    const lo = Math.min(...values)
    const hi = Math.max(...values)
    const span = Math.max(hi - lo, 0.1)
    return { min: lo - span * 0.14, max: hi + span * 0.14 }
  }, [effectiveMaxOffset, filteredActive, isolatedPeerSlug, mode, pointwiseBand, visiblePeers])

  const toX = useCallback(
    (offset: number): number => padLeft + ((offset - minOffset) / spanOffset) * plotW,
    [minOffset, padLeft, plotW, spanOffset],
  )
  const toY = useCallback(
    (val: number): number =>
      padTop + (1 - (val - yDomain.min) / Math.max(yDomain.max - yDomain.min, 1e-9)) * plotH,
    [padTop, plotH, yDomain.max, yDomain.min],
  )

  const hasRenderableData =
    filteredActive.length > 0 ||
    (mode === 'relative' && (visiblePeers.length > 0 || (pointwiseBand?.length ?? 0) > 0))

  const interactivePoints = useMemo(() => {
    if (filteredActive.length > 0) {
      return filteredActive.map((pt) => ({
        offsetMinutes: pt.offsetMinutes,
        utcIso: pt.utcEndIso,
        displayClose: pt.displayClose,
        returnPct: pt.returnPct,
        quality: pt.quality,
        provisional: pt.provisional,
        x: toX(pt.offsetMinutes),
        y: toY(mode === 'raw_plxy' ? pt.displayClose : (pt.returnPct ?? 0)),
      }))
    }
    const isoPeer = isolatedPeerSlug
      ? visiblePeers.find((p) => p.slug === isolatedPeerSlug)
      : visiblePeers.at(0)
    if (!isoPeer || mode !== 'relative') return []
    const tMs = isoPeer.effectiveAt ? Date.parse(isoPeer.effectiveAt) : Number.NaN
    return isoPeer.overlayPoints
      .filter(
        (pt): pt is { offsetMinutes: number; returnPct: number } =>
          pt.offsetMinutes <= effectiveMaxOffset && pt.returnPct != null,
      )
      .map((pt) => ({
        offsetMinutes: pt.offsetMinutes,
        utcIso: Number.isFinite(tMs) ? new Date(tMs + pt.offsetMinutes * 60_000).toISOString() : null,
        displayClose: null as number | null,
        returnPct: pt.returnPct,
        quality: isoPeer.quality,
        provisional: false,
        x: toX(pt.offsetMinutes),
        y: toY(pt.returnPct),
      }))
  }, [effectiveMaxOffset, filteredActive, isolatedPeerSlug, mode, toX, toY, visiblePeers])

  const activeTip =
    hoverIdx !== null && hoverIdx >= 0 && hoverIdx < interactivePoints.length
      ? interactivePoints[hoverIdx]
      : null

  const xTicks = useMemo(() => {
    if (isSessionRawMode) {
      const steps = 4
      const ticks: { offset: number; label: string }[] = []
      const firstPt = filteredActive.at(0)
      const lastPt = filteredActive.at(-1)
      const startSec = firstPt?.timestamp ?? null
      for (let i = 0; i <= steps; i += 1) {
        const off = Math.round((effectiveMaxOffset * i) / steps)
        const matching = filteredActive.find((p) => p.offsetMinutes === off)
        const iso =
          matching?.utcEndIso ??
          (startSec != null
            ? new Date((startSec + off * 60) * 1000).toISOString()
            : lastPt?.utcEndIso ?? null)
        const clock = formatUtcClockShort(iso)
        ticks.push({
          offset: off,
          label: clock ? (i === steps ? `${clock} UTC` : clock) : `+${String(off)}m`,
        })
      }
      return ticks
    }

    const offsets =
      effectiveMaxOffset === 15
        ? [-15, -5, 0, 5, 10, 15]
        : effectiveMaxOffset === 90
          ? [-15, 0, 15, 30, 45, 60, 75, 90]
          : [-15, 0, 15, 30, 45, 60]
    return offsets.map((tick) => ({
      offset: tick,
      label: tick === 0 ? '0m' : tick > 0 ? `+${String(tick)}m` : `−${String(Math.abs(tick))}m`,
    }))
  }, [effectiveMaxOffset, filteredActive, isSessionRawMode])

  const secondaryMarkers = useMemo(
    () =>
      isSessionRawMode
        ? []
        : markers.filter(
            (m) =>
              m.offsetMinutes >= minOffset &&
              m.offsetMinutes <= effectiveMaxOffset &&
              m.offsetMinutes !== 0,
          ),
    [effectiveMaxOffset, isSessionRawMode, markers, minOffset],
  )

  const yTicks = [yDomain.max, (yDomain.max + yDomain.min) / 2, yDomain.min]

  const activeLinePath = useMemo(() => {
    const segs: SegmentPoint[] = []
    for (const pt of finalizedActive) {
      const val = mode === 'raw_plxy' ? pt.displayClose : pt.returnPct
      if (val == null || !Number.isFinite(val)) continue
      segs.push({ x: toX(pt.offsetMinutes), y: toY(val), offset: pt.offsetMinutes })
    }
    return buildSegmentedPath(segs)
  }, [finalizedActive, mode, toX, toY])

  const provisionalSegment = useMemo(() => {
    if (!provisionalPoint) return null
    const val = mode === 'raw_plxy' ? provisionalPoint.displayClose : provisionalPoint.returnPct
    if (val == null || !Number.isFinite(val)) return null
    const endX = toX(provisionalPoint.offsetMinutes)
    const endY = toY(val)
    const prev = finalizedActive.at(-1)
    if (!prev) return { x1: endX, y1: endY, x2: endX, y2: endY }
    const prevVal = mode === 'raw_plxy' ? prev.displayClose : prev.returnPct
    if (prevVal == null || !Number.isFinite(prevVal) || provisionalPoint.offsetMinutes - prev.offsetMinutes > 1.5) {
      return { x1: endX, y1: endY, x2: endX, y2: endY }
    }
    return {
      x1: toX(prev.offsetMinutes),
      y1: toY(prevVal),
      x2: endX,
      y2: endY,
    }
  }, [finalizedActive, mode, provisionalPoint, toX, toY])

  const activeStrokeColor = useMemo(() => {
    if (mode === 'raw_plxy') return '#ffab96'
    const last = finalizedActive.at(-1)
    if (last?.returnPct == null) return '#ffab96'
    if (last.returnPct > 0) return '#00ff99'
    if (last.returnPct < 0) return '#ff572d'
    return '#f7d977'
  }, [finalizedActive, mode])

  function handlePointerMove(clientX: number, rect: DOMRect) {
    if (interactivePoints.length === 0) return
    const localX = clientX - rect.left
    let nearest = 0
    let bestDist = Infinity
    for (let i = 0; i < interactivePoints.length; i += 1) {
      const dist = Math.abs(interactivePoints[i].x - localX)
      if (dist < bestDist) {
        bestDist = dist
        nearest = i
      }
    }
    setHoverIdx(nearest)
  }

  return (
    <div ref={containerRef} className="w-full min-w-0 space-y-2">
      {isolatedPeerSlug ? (
        <div className="flex flex-wrap items-center justify-between gap-2 border border-brand-peach/40 bg-brand-orange/10 px-3 py-1.5 text-xs">
          <span className="font-mono text-brand-peach">
            Isolating release: <strong>{isolatedPeerSlug}</strong>
          </span>
          {onClearIsolation ? (
            <button
              type="button"
              onClick={onClearIsolation}
              className="border border-brand-peach/50 bg-app-bg px-2 py-0.5 font-mono text-[11px] font-semibold text-brand-peach hover:bg-brand-peach hover:text-app-bg"
            >
              Show all paths
            </button>
          ) : null}
        </div>
      ) : null}

      {!hasRenderableData ? (
        <div className="flex h-48 items-center justify-center border border-brand-border/20 bg-app-bg/50 px-4 text-center text-sm text-content-secondary">
          No PLXY minute candles are available for this chart view yet.
        </div>
      ) : (
        <div className="relative border border-brand-border/20 bg-app-bg/55">
          <svg
            role="img"
            aria-label={
              isSessionRawMode
                ? `${activeLabel} absolute PLXY session chart`
                : mode === 'raw_plxy'
                  ? `${activeLabel} pre-release absolute PLXY price chart`
                  : `${activeLabel} release-relative PLXY return chart from minus 15m to plus ${String(effectiveMaxOffset)}m`
            }
            width={width}
            height={height}
            viewBox={`0 0 ${String(width)} ${String(height)}`}
            className="block w-full select-none touch-pan-y"
            tabIndex={0}
            onMouseMove={(e) => {
              handlePointerMove(e.clientX, e.currentTarget.getBoundingClientRect())
            }}
            onMouseLeave={() => {
              setHoverIdx(null)
            }}
            onTouchMove={(e) => {
              const touch = e.touches.item(0)
              if (touch) {
                handlePointerMove(touch.clientX, e.currentTarget.getBoundingClientRect())
              }
            }}
            onKeyDown={(e) => {
              if (interactivePoints.length === 0) return
              if (e.key === 'ArrowRight') {
                e.preventDefault()
                setHoverIdx((prev) =>
                  prev === null ? 0 : Math.min(interactivePoints.length - 1, prev + 1),
                )
              } else if (e.key === 'ArrowLeft') {
                e.preventDefault()
                setHoverIdx((prev) =>
                  prev === null ? interactivePoints.length - 1 : Math.max(0, prev - 1),
                )
              } else if (e.key === 'Escape') {
                setHoverIdx(null)
              }
            }}
          >
            {/* Horizontal gridlines and Y axis labels */}
            {yTicks.map((val, idx) => {
              const y = toY(val)
              const label =
                mode === 'raw_plxy' ? val.toFixed(4) : formatSignedPct(val, 2)
              return (
                <g key={idx}>
                  <line
                    x1={padLeft}
                    y1={y}
                    x2={padLeft + plotW}
                    y2={y}
                    stroke="#ffab96"
                    strokeOpacity={0.12}
                    strokeWidth={1}
                  />
                  <text
                    x={padLeft - 8}
                    y={y + 4}
                    textAnchor="end"
                    fill="#aa98a0"
                    fontSize={10}
                    fontFamily="ui-monospace, SFMono-Regular, Menlo, monospace"
                  >
                    {label}
                  </text>
                </g>
              )
            })}

            {/* Visible zero reference line in relative mode */}
            {mode === 'relative' ? (
              <line
                x1={padLeft}
                y1={toY(0)}
                x2={padLeft + plotW}
                y2={toY(0)}
                stroke="#ffab96"
                strokeOpacity={0.4}
                strokeWidth={1}
                strokeDasharray="4 4"
              />
            ) : null}

            {/* Vertical release instant T marker (omitted for unscheduled day-only raw sessions) */}
            {!isSessionRawMode ? (
              <g data-marker-kind="statement">
                <line
                  x1={toX(0)}
                  y1={padTop}
                  x2={toX(0)}
                  y2={padTop + plotH}
                  stroke="#f7d977"
                  strokeOpacity={0.75}
                  strokeWidth={1.3}
                  strokeDasharray="3 3"
                />
                <text
                  x={toX(0) + 5}
                  y={padTop + 12}
                  fill="#f7d977"
                  fontSize={10}
                  fontWeight={700}
                  fontFamily="ui-monospace, SFMono-Regular, Menlo, monospace"
                >
                  T (0m)
                </text>
              </g>
            ) : null}

            {/* Secondary event markers (e.g. +30m Press Conference for FOMC/ECB) */}
            {secondaryMarkers.map((marker) => {
              const mx = toX(marker.offsetMinutes)
              const stroke = markerColorHex(marker.kind)
              const alignRight = mx > padLeft + plotW - 110
              return (
                <g
                  key={`${marker.kind}-${String(marker.offsetMinutes)}`}
                  data-marker-kind={marker.kind}
                  data-marker-offset={String(marker.offsetMinutes)}
                >
                  <line
                    x1={mx}
                    y1={padTop}
                    x2={mx}
                    y2={padTop + plotH}
                    stroke={stroke}
                    strokeOpacity={0.72}
                    strokeWidth={1.3}
                    strokeDasharray="4 3"
                  />
                  <text
                    x={alignRight ? mx - 5 : mx + 5}
                    y={padTop + 12}
                    textAnchor={alignRight ? 'end' : 'start'}
                    fill={stroke}
                    fontSize={10}
                    fontWeight={700}
                    fontFamily="ui-monospace, SFMono-Regular, Menlo, monospace"
                  >
                    {marker.label}
                  </text>
                </g>
              )
            })}

            {/* Pointwise 25th-75th IQR band & median when >= 6 complete comparable paths */}
            {mode === 'relative' && pointwiseBand && pointwiseBand.length >= 2 && !isolatedPeerSlug ? (() => {
              const subset = pointwiseBand.filter((pt) => pt.offsetMinutes <= effectiveMaxOffset)
              if (subset.length < 2) return null
              const upper = subset.map((pt) => `${toX(pt.offsetMinutes).toFixed(1)},${toY(pt.p75Pct).toFixed(1)}`)
              const lower = [...subset].reverse().map((pt) => `${toX(pt.offsetMinutes).toFixed(1)},${toY(pt.p25Pct).toFixed(1)}`)
              const poly = `M${upper.join(' L')} L${lower.join(' L')} Z`
              const medPath = subset
                .map((pt, idx) => `${idx === 0 ? 'M' : 'L'}${toX(pt.offsetMinutes).toFixed(1)},${toY(pt.medianPct).toFixed(1)}`)
                .join(' ')
              return (
                <g data-layer="pointwise-band">
                  <path d={poly} fill="#ffab96" fillOpacity={0.14} />
                  <path d={medPath} fill="none" stroke="#ffab96" strokeOpacity={0.65} strokeWidth={1.6} strokeDasharray="5 3" />
                </g>
              )
            })() : null}

            {/* Muted peer paths (or highlighted isolated peer) */}
            {mode === 'relative'
              ? visiblePeers.map((peer) => {
                  const isIso = isolatedPeerSlug === peer.slug
                  const segs: SegmentPoint[] = []
                  for (const pt of peer.overlayPoints) {
                    if (pt.offsetMinutes > effectiveMaxOffset || pt.returnPct == null) continue
                    segs.push({
                      x: toX(pt.offsetMinutes),
                      y: toY(pt.returnPct),
                      offset: pt.offsetMinutes,
                    })
                  }
                  const d = buildSegmentedPath(segs)
                  if (!d) return null
                  return (
                    <path
                      key={peer.slug}
                      data-peer-slug={peer.slug}
                      d={d}
                      fill="none"
                      stroke={isIso ? '#ffab96' : '#d8cbd0'}
                      strokeOpacity={isIso ? 0.95 : 0.34}
                      strokeWidth={isIso ? 2.4 : 1.3}
                      strokeLinejoin="round"
                      strokeLinecap="round"
                    />
                  )
                })
              : null}

            {/* Active release finalized path */}
            {activeLinePath ? (
              <path
                data-layer="active-path"
                d={activeLinePath}
                fill="none"
                stroke={activeStrokeColor}
                strokeWidth={2.6}
                strokeLinejoin="round"
                strokeLinecap="round"
              />
            ) : null}

            {/* Provisional in-progress minute dashed segment */}
            {provisionalSegment ? (
              <g data-layer="provisional-segment">
                <line
                  x1={provisionalSegment.x1}
                  y1={provisionalSegment.y1}
                  x2={provisionalSegment.x2}
                  y2={provisionalSegment.y2}
                  stroke={activeStrokeColor}
                  strokeWidth={2.2}
                  strokeDasharray="4 4"
                />
                <circle
                  cx={provisionalSegment.x2}
                  cy={provisionalSegment.y2}
                  r={4}
                  fill="#250917"
                  stroke={activeStrokeColor}
                  strokeWidth={2}
                />
              </g>
            ) : null}

            {/* Active hover / keyboard focus crosshair */}
            {activeTip ? (
              <g data-layer="cursor">
                <line
                  x1={activeTip.x}
                  y1={padTop}
                  x2={activeTip.x}
                  y2={padTop + plotH}
                  stroke="#fff5f9"
                  strokeOpacity={0.35}
                  strokeWidth={1}
                />
                <circle
                  cx={activeTip.x}
                  cy={activeTip.y}
                  r={4.5}
                  fill={activeStrokeColor}
                  stroke="#250917"
                  strokeWidth={1.5}
                />
              </g>
            ) : null}

            {/* X axis offset or UTC clock labels */}
            {xTicks.map((tick) => (
              <text
                key={`${String(tick.offset)}-${tick.label}`}
                x={toX(tick.offset)}
                y={height - 10}
                textAnchor={
                  tick.offset === minOffset
                    ? 'start'
                    : tick.offset === effectiveMaxOffset
                      ? 'end'
                      : 'middle'
                }
                fill={!isSessionRawMode && tick.offset === 0 ? '#f7d977' : '#aa98a0'}
                fontSize={10}
                fontFamily="ui-monospace, SFMono-Regular, Menlo, monospace"
              >
                {tick.label}
              </text>
            ))}
          </svg>

          {/* Accessible status/tooltip strip */}
          <div
            className="flex flex-wrap items-center justify-between gap-x-4 gap-y-1 border-t border-brand-border/15 bg-surface-panel/70 px-3.5 py-2 font-mono text-[11px]"
            aria-live="off"
          >
            {activeTip ? (
              <>
                <span className="text-content-primary">
                  {isSessionRawMode ? (
                    <strong>{activeTip.utcIso ? formatUtc(activeTip.utcIso) : 'Session minute'}</strong>
                  ) : (
                    <>
                      Offset{' '}
                      <strong>
                        {activeTip.offsetMinutes > 0
                          ? `+${activeTip.offsetMinutes.toFixed(activeTip.provisional ? 1 : 0)}m`
                          : `${activeTip.offsetMinutes.toFixed(activeTip.provisional ? 1 : 0)}m`}
                      </strong>
                      {activeTip.utcIso ? ` · ${formatUtc(activeTip.utcIso)}` : ''}
                    </>
                  )}
                </span>
                <span className="flex flex-wrap items-center gap-3">
                  {activeTip.displayClose != null ? (
                    <span className="text-content-secondary">
                      PLXY <strong className="text-content-primary">{activeTip.displayClose.toFixed(4)}</strong>
                    </span>
                  ) : null}
                  {activeTip.returnPct != null ? (
                    <span
                      className={
                        activeTip.returnPct > 0
                          ? 'font-semibold text-positive'
                          : activeTip.returnPct < 0
                            ? 'font-semibold text-brand-orange'
                            : 'text-content-primary'
                      }
                    >
                      {formatSignedPct(activeTip.returnPct)}
                    </span>
                  ) : null}
                  <span className="text-content-tertiary">
                    {activeTip.provisional ? 'In-progress minute' : activeTip.quality}
                  </span>
                </span>
              </>
            ) : (
              <span className="text-content-tertiary">
                Hover, tap, or use left/right arrow keys on the chart to inspect minute closes.
                {provisionalPoint ? ' Dashed tip marks the mutable in-progress minute.' : ''}
              </span>
            )}
          </div>
        </div>
      )}
    </div>
  )
}
