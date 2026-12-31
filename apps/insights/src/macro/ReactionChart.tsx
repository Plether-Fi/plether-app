import { useMessages } from '../i18n/macro'
import { useCallback, useId, useMemo, useState } from 'react'
import { ThresholdGradient } from '../components/ThresholdGradient'
import { useContainerWidth } from '../hooks/useContainerWidth'
import { percentScale, timelineTicks } from './desk/chartScale'
import { returnColor, tone } from './desk/format'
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
  sessionReleaseOffset?: number
  primaryMarker?: 'decision' | 'press_conference'
  height?: number
  compact?: boolean
}

interface SegmentPoint {
  x: number
  y: number
  offset: number
}

function markerColor(kind: MacroEventMarker['kind']): string {
  if (kind === 'press_conference') return 'var(--color-chart-blue, #6ee7ff)'
  if (kind === 'overlap') return 'var(--color-chart-violet)'
  return 'var(--color-brand-peach, #ffab96)'
}

function buildSegmentedPath(points: readonly SegmentPoint[], baseline?: number): string {
  if (points.length === 0) return ''
  const parts: string[] = []
  let prev: SegmentPoint | undefined
  const zero = baseline?.toFixed(1)
  for (const pt of points) {
    const gap = !prev || pt.offset - prev.offset > 1.15
    // Close the fill at each gap. Missing minutes must stay blank.
    if (gap && zero != null) {
      if (prev) parts.push(`L${prev.x.toFixed(1)},${zero} Z`)
      parts.push(`M${pt.x.toFixed(1)},${zero}`)
    }
    parts.push(`${gap && zero == null ? 'M' : 'L'}${pt.x.toFixed(1)},${pt.y.toFixed(1)}`)
    prev = pt
  }
  if (zero != null && prev) parts.push(`L${prev.x.toFixed(1)},${zero} Z`)
  return parts.join(' ')
}

export function ReactionChart({
  mode,
  activePoints = [],
  activeLabel: customActiveLabel,
  peers = [],
  pointwiseBand = null,
  isolatedPeerSlug = null,
  onClearIsolation,
  maxOffset = 60,
  markers = [],
  hideReleaseMarker = false,
  sessionReleaseOffset,
  primaryMarker,
  height = 290,
  compact = false,
}: ReactionChartProps) {
  const i18n = useMessages()
  const activeLabel = customActiveLabel ?? i18n.t('macro.currentRelease')
  const [containerRef, containerWidth] = useContainerWidth(720)
  const gradient = useId()
  const [hoverIdx, setHoverIdx] = useState<number | null>(null)

  const width = Math.max(compact ? 232 : 280, containerWidth)
  const narrow = compact && width < 450
  // Compact charts use the desk's 12px monospace labels, including signs.
  const padLeft = compact && mode === 'raw_plxy' ? 68 : 58
  const padRight = compact ? 8 : 18
  const stagger = narrow && markers.some(marker => marker.kind === 'press_conference')
  const overlap = markers.some(marker => marker.kind === 'overlap')
  const padTop = compact ? (overlap ? 42 : 32) + (stagger ? 16 : 0) : 20
  const padBottom = 32
  const plotW = Math.max(160, width - padLeft - padRight)
  const plotH = Math.max(120, height - padTop - padBottom)

  const isSessionRawMode =
    hideReleaseMarker ||
    (mode === 'raw_plxy' &&
      activePoints.length > 0 &&
      !activePoints.some(pt => pt.offsetMinutes < 0) &&
      (activePoints.at(-1)?.offsetMinutes ?? 0) > 15)

  const minOffset = isSessionRawMode ? 0 : -15
  const effectiveMaxOffset = isSessionRawMode ? Math.max(activePoints.at(-1)?.offsetMinutes ?? 60, 1) : maxOffset
  const spanOffset = Math.max(effectiveMaxOffset - minOffset, 1)
  const releaseOffset = isSessionRawMode ? sessionReleaseOffset : 0

  const filteredActive = useMemo(
    () => activePoints.filter(pt => pt.offsetMinutes >= minOffset && pt.offsetMinutes <= effectiveMaxOffset),
    [activePoints, effectiveMaxOffset, minOffset],
  )

  const finalizedActive = useMemo(() => filteredActive.filter(pt => !pt.provisional), [filteredActive])
  const provisionalPoint = useMemo(() => filteredActive.find(pt => pt.provisional) ?? null, [filteredActive])

  const visiblePeers = useMemo(() => {
    const withPoints = peers.filter(p => p.overlayPoints.length >= 2)
    if (isolatedPeerSlug) {
      return withPoints.filter(p => p.slug === isolatedPeerSlug)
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
        if (pt.offsetMinutes <= effectiveMaxOffset && pt.returnPct != null && Number.isFinite(pt.returnPct)) {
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

  const axis = useMemo(
    () => (compact && mode === 'relative' ? percentScale([yDomain.min, yDomain.max], narrow) : null),
    [compact, mode, narrow, yDomain],
  )
  const minY = axis?.low ?? yDomain.min
  const maxY = axis?.high ?? yDomain.max
  const toX = useCallback(
    (offset: number): number => padLeft + ((offset - minOffset) / spanOffset) * plotW,
    [minOffset, padLeft, plotW, spanOffset],
  )
  const toY = useCallback(
    (val: number): number => padTop + (1 - (val - minY) / Math.max(maxY - minY, 1e-9)) * plotH,
    [padTop, plotH, maxY, minY],
  )

  const hasRenderableData =
    filteredActive.length > 0 || (mode === 'relative' && (visiblePeers.length > 0 || (pointwiseBand?.length ?? 0) > 0))

  const interactivePoints = useMemo(() => {
    if (filteredActive.length > 0) {
      return filteredActive.map(pt => ({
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
    const isoPeer = isolatedPeerSlug ? visiblePeers.find(p => p.slug === isolatedPeerSlug) : visiblePeers.at(0)
    if (!isoPeer || mode !== 'relative') return []
    const tMs = isoPeer.effectiveAt ? Date.parse(isoPeer.effectiveAt) : Number.NaN
    return isoPeer.overlayPoints
      .filter(
        (pt): pt is { offsetMinutes: number; returnPct: number } =>
          pt.offsetMinutes <= effectiveMaxOffset && pt.returnPct != null,
      )
      .map(pt => ({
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
    hoverIdx !== null && hoverIdx >= 0 && hoverIdx < interactivePoints.length ? interactivePoints[hoverIdx] : null

  const xTicks = useMemo(() => {
    if (isSessionRawMode) {
      const steps = narrow ? 2 : 4
      const ticks: { offset: number; label: string }[] = []
      const firstPt = filteredActive.at(0)
      const lastPt = filteredActive.at(-1)
      const startSec = firstPt?.timestamp ?? null
      for (let i = 0; i <= steps; i += 1) {
        const off = Math.round((effectiveMaxOffset * i) / steps)
        const matching = filteredActive.find(p => p.offsetMinutes === off)
        const iso =
          matching?.utcEndIso ??
          (startSec != null ? new Date((startSec + off * 60) * 1000).toISOString() : (lastPt?.utcEndIso ?? null))
        const clock = iso && Number.isFinite(Date.parse(iso)) ? i18n.timeLabel(iso) : ''
        ticks.push({
          offset: off,
          label: clock
            ? i === steps
              ? i18n.t('macro.clockUtc', { clock })
              : clock
            : i18n.minute(off, i18n.t('macro.period0m')),
        })
      }
      return timelineTicks(ticks, toX, minOffset, effectiveMaxOffset)
    }

    const offsets =
      narrow && effectiveMaxOffset > 15
        ? effectiveMaxOffset === 90
          ? [0, 30, 60, 90]
          : [0, 15, 30, 45, 60]
        : effectiveMaxOffset === 15
          ? [-15, -5, 0, 5, 10, 15]
          : effectiveMaxOffset === 90
            ? [-15, 0, 15, 30, 45, 60, 75, 90]
            : [-15, 0, 15, 30, 45, 60]
    return timelineTicks(
      offsets.map(offset => ({
        offset,
        label: i18n.minute(offset, i18n.t('macro.period0m')),
      })),
      toX,
      minOffset,
      effectiveMaxOffset,
    )
  }, [i18n, effectiveMaxOffset, filteredActive, isSessionRawMode, minOffset, narrow, toX])

  const secondaryMarkers = useMemo(
    () =>
      isSessionRawMode
        ? []
        : markers.filter(m => m.offsetMinutes >= minOffset && m.offsetMinutes <= effectiveMaxOffset && m.offsetMinutes !== 0),
    [effectiveMaxOffset, isSessionRawMode, markers, minOffset],
  )

  const yTicks = axis?.ticks ?? [yDomain.max, (yDomain.max + yDomain.min) / 2, yDomain.min]

  const { activeLinePath, area } = useMemo(() => {
    const segs: SegmentPoint[] = []
    for (const pt of finalizedActive) {
      const val = mode === 'raw_plxy' ? pt.displayClose : pt.returnPct
      if (val == null || !Number.isFinite(val)) continue
      segs.push({ x: toX(pt.offsetMinutes), y: toY(val), offset: pt.offsetMinutes })
    }
    return {
      activeLinePath: buildSegmentedPath(segs),
      area: mode === 'relative' ? buildSegmentedPath(segs, toY(0)) : '',
    }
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

  const absolute = 'var(--color-brand-peach)'
  const activeStrokeColor = mode === 'relative' ? 'url(#' + gradient + '-stroke)' : absolute
  const dot = (value?: number | null) => (mode === 'relative' && value != null ? returnColor(value) : absolute)
  const singlePeer = !filteredActive.length && visiblePeers.length === 1

  function handlePointerMove(clientX: number, rect: DOMRect) {
    if (interactivePoints.length === 0) return
    const localX = ((clientX - rect.left) * width) / rect.width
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

  const isolated = visiblePeers.find(peer => peer.slug === isolatedPeerSlug)
  const match =
    isolated && activeTip && !activeTip.provisional
      ? isolated.overlayPoints.find(pt => pt.offsetMinutes === activeTip.offsetMinutes)
      : null
  const peerName = isolated?.effectiveAt ? i18n.dateLabel(isolated.effectiveAt, true) : isolatedPeerSlug

  return (
    <div ref={containerRef} className="w-full min-w-0 space-y-2">
      {compact && isolatedPeerSlug ? (
        <div className="md-between md-comparison-label">
          <span>
            {i18n.t('macro.comparingWith')}
            <b>{peerName}</b>
          </span>
          <button type="button" className="action-target md-link" onClick={onClearIsolation}>
            {i18n.t('macro.clearComparison')}
          </button>
        </div>
      ) : isolatedPeerSlug ? (
        <div className="flex flex-wrap items-center justify-between gap-2 border border-interactive/40 bg-interactive/10 px-3 py-1.5 text-xs">
          <span className="font-mono text-interactive">
            {i18n.t('macro.isolatingRelease')}
            <strong>{isolatedPeerSlug}</strong>
          </span>
          {onClearIsolation ? (
            <button
              type="button"
              onClick={onClearIsolation}
              className="action-target border border-brand-peach/50 bg-app-bg px-2 py-0.5 font-mono text-xs font-semibold text-interactive hover:bg-brand-peach hover:text-app-bg"
            >
              {i18n.t('macro.showAllPaths')}
            </button>
          ) : null}
        </div>
      ) : null}

      {!hasRenderableData ? (
        <div className="flex h-48 items-center justify-center border border-brand-border/20 bg-app-bg/50 px-4 text-center text-sm text-content-secondary">
          {i18n.t('macro.noPlxyMinuteCandlesAreAvailable')}
        </div>
      ) : (
        <div className={compact ? 'md-active-plot' : 'relative border border-brand-border/20 bg-app-bg/55'}>
          <svg
            role="img"
            aria-label={
              isSessionRawMode
                ? i18n.t('macro.absolutePlxySessionChart', { activeLabel })
                : mode === 'raw_plxy'
                  ? i18n.t('macro.priceChart', { label: activeLabel })
                  : i18n.t('macro.returnChart', { label: activeLabel, end: i18n.number(effectiveMaxOffset) })
            }
            width={width}
            height={height}
            viewBox={`0 0 ${String(width)} ${String(height)}`}
            className="block w-full select-none touch-pan-y"
            tabIndex={0}
            onMouseMove={e => {
              handlePointerMove(e.clientX, e.currentTarget.getBoundingClientRect())
            }}
            onMouseLeave={() => {
              setHoverIdx(null)
            }}
            onBlur={() => {
              setHoverIdx(null)
            }}
            onPointerDown={e => {
              handlePointerMove(e.clientX, e.currentTarget.getBoundingClientRect())
            }}
            onTouchMove={e => {
              const touch = e.touches.item(0)
              if (touch) {
                handlePointerMove(touch.clientX, e.currentTarget.getBoundingClientRect())
              }
            }}
            onKeyDown={e => {
              if (interactivePoints.length === 0) return
              if (e.key === 'ArrowRight') {
                e.preventDefault()
                setHoverIdx(prev => (prev === null ? 0 : Math.min(interactivePoints.length - 1, prev + 1)))
              } else if (e.key === 'ArrowLeft') {
                e.preventDefault()
                setHoverIdx(prev => (prev === null ? interactivePoints.length - 1 : Math.max(0, prev - 1)))
              } else if (e.key === 'Escape') {
                setHoverIdx(null)
              }
            }}
          >
            {mode === 'relative' && <ThresholdGradient id={gradient} top={padTop} bottom={padTop + plotH} baseline={toY(0)} />}
            {/* Horizontal gridlines and Y axis labels */}
            {yTicks.map((val, idx) => {
              const y = toY(val)
              const label =
                mode === 'raw_plxy'
                  ? i18n.decimal(val, 4)
                  : axis
                    ? i18n.percent(val, axis.digits, true)
                    : i18n.signedPct(val, 2)
              return (
                <g key={idx}>
                  <line
                    x1={padLeft}
                    y1={y}
                    x2={padLeft + plotW}
                    y2={y}
                    stroke="var(--color-brand-peach, #ffab96)"
                    strokeOpacity={0.12}
                    strokeWidth={1}
                  />
                  <text
                    x={padLeft - 8}
                    y={y + 4}
                    textAnchor="end"
                    fill="var(--color-content-tertiary, #aa98a0)"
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
                stroke="var(--color-brand-peach, #ffab96)"
                strokeOpacity={0.4}
                strokeWidth={1}
                strokeDasharray="4 4"
              />
            ) : null}

            {/* Vertical release instant T marker (omitted for unscheduled day-only raw sessions) */}
            {releaseOffset != null ? (
              <g data-marker-kind={primaryMarker === 'press_conference' ? 'press_conference' : 'statement'}>
                <line
                  x1={toX(releaseOffset)}
                  y1={padTop}
                  x2={toX(releaseOffset)}
                  y2={padTop + plotH}
                  stroke="var(--color-brand-yellow, #f7d977)"
                  strokeOpacity={0.75}
                  strokeWidth={1.3}
                  strokeDasharray="3 3"
                />
                <text
                  x={toX(releaseOffset) + 5}
                  y={compact ? 17 : padTop + 12}
                  fill="var(--color-brand-yellow, #f7d977)"
                  fontSize={10}
                  fontWeight={700}
                  fontFamily="ui-monospace, SFMono-Regular, Menlo, monospace"
                >
                  {primaryMarker === 'press_conference'
                    ? i18n.t('macro.option.conference')
                    : primaryMarker === 'decision'
                      ? i18n.t('macro.decision')
                      : compact
                        ? i18n.t('macro.marker.release')
                        : i18n.t('macro.t0m')}
                </text>
              </g>
            ) : null}

            {/* Secondary event markers (e.g. +30m Press Conference for FOMC/ECB) */}
            {secondaryMarkers.map(marker => {
              const mx = toX(marker.offsetMinutes)
              const stroke = markerColor(marker.kind)
              const alignRight = mx > padLeft + plotW - (narrow ? 58 : 110)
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
                    strokeOpacity={marker.kind === 'overlap' ? 1 : 0.72}
                    strokeWidth={1.3}
                    strokeDasharray="4 3"
                  />
                  <text
                    x={alignRight ? mx - 5 : mx + 5}
                    y={compact ? (marker.kind === 'overlap' ? 32 : 17) + (stagger ? 16 : 0) : padTop + 12}
                    textAnchor={alignRight ? 'end' : 'start'}
                    fill={stroke}
                    fontSize={10}
                    fontWeight={700}
                    fontFamily="ui-monospace, SFMono-Regular, Menlo, monospace"
                  >
                    {marker.kind === 'press_conference'
                      ? narrow
                        ? i18n.t('macro.presser')
                        : i18n.t('macro.marker.press', { minute: i18n.minute(marker.offsetMinutes) })
                      : marker.kind === 'statement'
                        ? i18n.t('macro.option.statement')
                        : marker.label}
                  </text>
                </g>
              )
            })}

            {/* Pointwise 25th-75th IQR band & median when >= 6 complete comparable paths */}
            {mode === 'relative' && pointwiseBand && pointwiseBand.length >= 2 && !isolatedPeerSlug
              ? (() => {
                  const subset = pointwiseBand.filter(pt => pt.offsetMinutes <= effectiveMaxOffset)
                  if (subset.length < 2) return null
                  const upper = subset.map(pt => `${toX(pt.offsetMinutes).toFixed(1)},${toY(pt.p75Pct).toFixed(1)}`)
                  const lower = [...subset]
                    .reverse()
                    .map(pt => `${toX(pt.offsetMinutes).toFixed(1)},${toY(pt.p25Pct).toFixed(1)}`)
                  const poly = `M${upper.join(' L')} L${lower.join(' L')} Z`
                  const medPath = subset
                    .map(
                      (pt, idx) =>
                        `${idx === 0 ? 'M' : 'L'}${toX(pt.offsetMinutes).toFixed(1)},${toY(pt.medianPct).toFixed(1)}`,
                    )
                    .join(' ')
                  return (
                    <g data-layer="pointwise-band">
                      <path d={poly} fill="var(--color-brand-peach, #ffab96)" fillOpacity={0.14} />
                      <path
                        d={medPath}
                        fill="none"
                        stroke="var(--color-brand-peach, #ffab96)"
                        strokeOpacity={0.65}
                        strokeWidth={1.6}
                        strokeDasharray="5 3"
                      />
                    </g>
                  )
                })()
              : null}

            {/* Muted peer paths (or highlighted isolated peer) */}
            {mode === 'relative'
              ? visiblePeers.map(peer => {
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
                      stroke={
                        singlePeer ? activeStrokeColor : isIso ? 'var(--color-chart-blue)' : 'var(--color-content-tertiary)'
                      }
                      strokeOpacity={isIso || singlePeer ? 0.95 : 0.34}
                      strokeWidth={isIso || singlePeer ? 2.4 : 1.3}
                      strokeLinejoin="round"
                      strokeLinecap="round"
                    />
                  )
                })
              : null}

            {/* Active release finalized path */}
            {area && !pointwiseBand?.length && <path d={area} fill={'url(#' + gradient + '-fill)'} />}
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
                  fill="var(--color-surface-canvas, #250917)"
                  stroke={dot(provisionalPoint?.returnPct)}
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
                  stroke="var(--color-content-primary, #fff5f9)"
                  strokeOpacity={0.35}
                  strokeWidth={1}
                />
                <circle
                  cx={activeTip.x}
                  cy={activeTip.y}
                  r={4.5}
                  fill={dot(activeTip.returnPct)}
                  stroke="var(--color-surface-canvas, #250917)"
                  strokeWidth={1.5}
                />
              </g>
            ) : null}

            {/* X axis offset or UTC clock labels */}
            {xTicks.map(tick => (
              <text
                key={`${String(tick.offset)}-${tick.label}`}
                x={toX(tick.offset)}
                y={height - 10}
                textAnchor={tick.offset === minOffset ? 'start' : tick.offset === effectiveMaxOffset ? 'end' : 'middle'}
                fill={
                  !isSessionRawMode && tick.offset === 0
                    ? 'var(--color-brand-yellow, #f7d977)'
                    : 'var(--color-content-tertiary, #aa98a0)'
                }
                fontSize={10}
                fontFamily="ui-monospace, SFMono-Regular, Menlo, monospace"
              >
                {tick.label}
              </text>
            ))}
          </svg>

          {compact ? (
            <div className="md-readout" role="status">
              {activeTip ? (
                <>
                  <span>
                    {activeTip.utcIso && i18n.t('macro.utcisoUtc', { utcIso: i18n.timeLabel(activeTip.utcIso) })}
                    {!isSessionRawMode && ' · ' + i18n.minute(Number(activeTip.offsetMinutes.toFixed(1)))}
                  </span>
                  <span>PLXY {activeTip.displayClose == null ? '—' : i18n.decimal(activeTip.displayClose, 4)}</span>
                  {mode === 'relative' && activeTip.returnPct != null && (
                    <b className={tone(activeTip.returnPct)}>{i18n.percent(activeTip.returnPct, 3, true)}</b>
                  )}
                  {match?.returnPct != null && (
                    <span className="md-peer-value">
                      {peerName} · {i18n.percent(match.returnPct, 3, true)}
                    </span>
                  )}
                  {activeTip.provisional && <span>{i18n.t('macro.inProgress')}</span>}
                </>
              ) : (
                <span>
                  {i18n.t('macro.dragOrUseArrowKeysTo', {
                    provisionalPoint: provisionalPoint && i18n.t('macro.dashedSegmentInProgress'),
                  })}
                </span>
              )}
            </div>
          ) : (
            <div
              className="flex flex-wrap items-center justify-between gap-x-4 gap-y-1 border-t border-brand-border/15 bg-surface-panel/70 px-3 py-2 font-mono text-xs"
              aria-live="off"
            >
              {activeTip ? (
                <>
                  <span className="text-content-primary">
                    {isSessionRawMode ? (
                      <strong>{activeTip.utcIso ? i18n.fmt.formatUtc(activeTip.utcIso) : i18n.t('macro.sessionMinute')}</strong>
                    ) : (
                      <>
                        {i18n.rich('macro.offset', {
                          strong: (
                            <strong>
                              {i18n.t('macro.units.minute', {
                                value:
                                  (activeTip.offsetMinutes > 0 ? '+' : '') +
                                  i18n.decimal(activeTip.offsetMinutes, activeTip.provisional ? 1 : 0),
                              })}
                            </strong>
                          ),
                          state: activeTip.utcIso ? ` · ${i18n.fmt.formatUtc(activeTip.utcIso)}` : '',
                        })}
                      </>
                    )}
                  </span>
                  <span className="flex flex-wrap items-center gap-3">
                    {activeTip.displayClose != null ? (
                      <span className="text-content-secondary">
                        PLXY <strong className="text-content-primary">{i18n.decimal(activeTip.displayClose, 4)}</strong>
                      </span>
                    ) : null}
                    {activeTip.returnPct != null ? (
                      <span
                        className={
                          activeTip.returnPct > 0
                            ? 'font-semibold text-positive'
                            : activeTip.returnPct < 0
                              ? 'font-semibold text-negative'
                              : 'text-content-primary'
                        }
                      >
                        {i18n.signedPct(activeTip.returnPct)}
                      </span>
                    ) : null}
                    <span className="text-content-tertiary">
                      {activeTip.provisional ? i18n.t('macro.inProgressMinute') : activeTip.quality}
                    </span>
                  </span>
                </>
              ) : (
                <span className="text-content-tertiary">
                  {i18n.t('macro.hoverTapOrUseLeftRight', {
                    state: provisionalPoint ? i18n.t('macro.dashedTipMarksTheMutableIn') : '',
                  })}
                </span>
              )}
            </div>
          )}
        </div>
      )}
    </div>
  )
}
