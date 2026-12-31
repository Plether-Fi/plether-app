import { useMessages } from '../../i18n/macro'
import { useId, useRef, useState } from 'react'
import { ThresholdGradient } from '../../components/ThresholdGradient'
import { useContainerSize } from '../../hooks/useContainerWidth'
import { adverse, move, type ReleasePath, type RiskSettings, type TimeWindow } from './analysis'
import { pathColor, returnColor } from './format'
import { Move } from './Controls'
import { percentScale, timelineTicks } from './chartScale'

// Spread just the labels, leaving each endpoint at its measured price.
function placeLabels(ys: number[], bottom: number) {
  const sorted = ys.map((y, index) => ({ index, y })).sort((a, b) => a.y - b.y)
  for (let i = 1; i < sorted.length; i++) sorted[i].y = Math.max(sorted[i].y, sorted[i - 1].y + 17)
  let bound = bottom
  for (let i = sorted.length - 1; i >= 0; i--) {
    sorted[i].y = Math.min(sorted[i].y, bound)
    bound = sorted[i].y - 17
  }
  return sorted.sort((a, b) => a.index - b.index)
}

function timeTicks(first: number, end: number) {
  const span = end - first
  const interval = span <= 6 ? 1 : span <= 30 ? 5 : 15
  const candidates = [Math.max(0, first)]
  for (let t = interval; t < end; t += interval) if (t > first) candidates.push(t)
  return [...candidates, end]
}

interface PathsChartProps extends TimeWindow {
  paths: ReleasePath[]
  rebase: boolean
  presser: boolean
  risk?: RiskSettings
  highlight?: string
  palette?: ReleasePath[]
  onStart?: (value: number) => void
}

export function PathsChart({ paths, start, end, rebase, presser, risk, highlight, palette, onStart }: PathsChartProps) {
  const i18n = useMessages()
  const [ref, width, height] = useContainerSize(760, 240)
  const gradient = useId()
  const single = paths.length === 1
  const [hover, setHover] = useState<number | null>(null)
  const touch = useRef<{ x: number; time: number; moved: boolean } | null>(null)
  const compact = width < 450
  const base = rebase || risk ? start : 0
  const first = base || -Math.min(...paths.map(p => p.before.length))
  const cursor = hover != null && hover >= first && hover <= end ? hover : null
  const years = new Set(paths.map(p => p.date.slice(0, 4)))
  const dates = paths.map(p => i18n.dateLabel(p.date, years.size > 1))
  const colors = paths.map((path, i) => pathColor(palette ? palette.indexOf(path) : i))
  const dot = (index: number, value: number) => (single ? returnColor(value) : colors[index])
  const values = paths.map(p => Array.from({ length: end - first + 1 }, (_, i) => move(p, base, first + i)))
  // Match the top-to-bottom order at the crosshair. The source index keeps
  // each date's color and breaks ties in the table's newest-first order.
  const tooltipRows =
    cursor == null
      ? []
      : values
          .map((row, index) => ({ index, value: row[cursor - first] }))
          .sort((a, b) => b.value - a.value || a.index - b.index)
  const limit = risk ? (risk.side === 'long' ? -risk.limit : risk.limit) : 0
  const axis = percentScale([limit, ...values.flat()], compact)
  const labels = paths.length <= (compact ? 5 : 11) && width >= 294
  const left = Math.max(compact ? 48 : 55, ...axis.ticks.map(value => i18n.percent(value, axis.digits, true).length * 7 + 7))
  const right = width - (labels ? (years.size > 1 ? 93 : paths.length === 1 ? 72 : 60) : 12)
  const top = 29
  const bottom = height - 27
  const x = (t: number) => left + ((t - first) / (end - first)) * (right - left)
  const y = (v: number) => top + ((axis.high - v) / (axis.high - axis.low)) * (bottom - top)
  const ends = placeLabels(
    values.map(row => y(row[end - first])),
    bottom + 3,
  )
  const startLabel = Math.max(left + 29, Math.min(right - 31, x(start)))
  const tooltipWidth = Math.min(width, years.size > 1 ? 204 : 168)
  const cursorX = cursor == null ? 0 : x(cursor)
  const tooltipLeft =
    cursorX < width / 2 ? Math.min(width - tooltipWidth, cursorX + 12) : Math.max(0, cursorX - tooltipWidth - 12)
  const tickAt = (svg: SVGSVGElement, clientX: number) => {
    const rect = svg.getBoundingClientRect()
    const offset = ((clientX - rect.left) * width) / rect.width
    if (offset < left || offset > right) return null
    return Math.round(first + ((offset - left) * (end - first)) / (right - left))
  }
  const ticks = timelineTicks(
    timeTicks(first, end).map(offset => ({
      offset,
      label: i18n.minute(offset, i18n.t('macro.print')),
    })),
    x,
    undefined,
    labels ? undefined : end,
  )
  const cue = i18n.t('macro.plxyPercentageChangeSinceThroughFor', {
    minute: i18n.minute(base, i18n.t('macro.thePreClose')),
    minute2: i18n.minute(end),
    count: paths.length,
  })
  return (
    <div ref={ref} className="md-chart" style={{ height: compact ? 208 : 240 }}>
      <svg
        viewBox={'0 0 ' + String(width) + ' ' + String(height)}
        width="100%"
        height={height}
        role="img"
        aria-label={cue}
        tabIndex={0}
        aria-description={i18n.t(onStart ? 'macro.useTheArrowKeysToInspectMinuteCloses' : 'macro.bea.inspect')}
        onBlur={() => {
          setHover(null)
        }}
        onKeyDown={event => {
          if (event.key === 'Escape') setHover(null)
          if (event.key === 'ArrowRight' || event.key === 'ArrowLeft') {
            event.preventDefault()
            const step = event.key === 'ArrowRight' ? 1 : -1
            setHover(Math.max(first, Math.min(end, (cursor ?? start) + step)))
          }
          if (event.key === 'Home' || event.key === 'End') {
            event.preventDefault()
            setHover(event.key === 'Home' ? first : end)
          }
          if (onStart && event.key === 'Enter' && cursor != null && cursor < end) {
            onStart(Math.max(cursor, 0))
            setHover(null)
          }
        }}
        onPointerDown={event => {
          touch.current = event.pointerType === 'touch' ? { x: event.clientX, time: event.timeStamp, moved: false } : null
          if (touch.current) setHover(tickAt(event.currentTarget, event.clientX))
        }}
        onPointerMove={event => {
          if (touch.current && Math.abs(event.clientX - touch.current.x) > 5) touch.current.moved = true
          setHover(tickAt(event.currentTarget, event.clientX))
        }}
        onPointerLeave={event => {
          if (onStart || event.pointerType !== 'touch') setHover(null)
        }}
        onPointerCancel={() => {
          touch.current = null
          setHover(null)
        }}
        onPointerUp={event => {
          if (!touch.current) return
          if (event.timeStamp - touch.current.time > 400) touch.current.moved = true
          if (onStart) setHover(null)
        }}
        onClick={event => {
          if (!onStart || touch.current?.moved) return
          const t = tickAt(event.currentTarget, event.clientX)
          if (t != null && t < end) {
            setHover(null)
            onStart(Math.max(0, t))
          }
        }}
      >
        {single && <ThresholdGradient id={gradient} top={top} bottom={bottom} baseline={y(0)} />}
        {(!single || start > base) && (
          <rect
            x={x(start)}
            width={right - x(start)}
            y={top - 5}
            height={bottom - top + 9}
            fill="var(--md-accent)"
            opacity=".05"
          />
        )}
        {axis.ticks.map(value => (
          <g key={value}>
            <line
              x1={left}
              x2={right}
              y1={y(value)}
              y2={y(value)}
              stroke={value ? 'var(--md-rule)' : 'var(--md-muted)'}
              strokeDasharray={value ? undefined : '4 4'}
            />
            <text x={left - 7} y={y(value) + 4} textAnchor="end">
              {value ? i18n.percent(value, axis.digits, true) : i18n.pct(0, 0)}
            </text>
          </g>
        ))}
        {ticks.map(({ offset: t, label }) => (
          <g key={t}>
            {t !== start && (
              <line
                x1={x(t)}
                x2={x(t)}
                y1={top - 4}
                y2={bottom + 4}
                stroke={t === 0 ? 'currentColor' : 'var(--md-rule)'}
                strokeDasharray="3 5"
              />
            )}
            <text x={x(t)} y={height - 5} textAnchor={t === end && !labels ? 'end' : 'middle'}>
              {label}
            </text>
          </g>
        ))}
        {presser && first <= 30 && end >= 30 && (
          <g fill="var(--color-chart-blue)">
            <line x1={x(30)} x2={x(30)} y1={top - 4} y2={bottom + 4} stroke="var(--color-chart-blue)" strokeDasharray="3 4" />
            {Math.abs(x(30) - startLabel) > 85 && (
              <text x={x(30)} y={16} textAnchor={x(30) > right - 35 ? 'end' : 'middle'}>
                {i18n.t('macro.presser')}
              </text>
            )}
          </g>
        )}
        <line x1={x(start)} x2={x(start)} y1={top - 7} y2={bottom + 5} stroke="var(--md-accent)" strokeDasharray="4 3" />
        <text x={startLabel} y={16} fill="var(--md-accent)" textAnchor="middle">
          {start ? i18n.t('macro.startMinute2', { minute: i18n.minute(start) }) : i18n.t('macro.start')}
        </text>
        {risk && (
          <line
            x1={x(start)}
            x2={right}
            y1={y(limit)}
            y2={y(limit)}
            stroke="var(--md-loss)"
            strokeDasharray="5 4"
            strokeWidth="1.5"
          />
        )}
        {paths.map((path, i) => {
          const line = values[i].map((value, j) => x(first + j).toFixed(2) + ',' + y(value).toFixed(2))
          const visible = line.slice(start - first).join(' ')
          const final = values[i][end - first]
          const color = dot(i, final)
          const stroke = single ? 'url(#' + gradient + '-stroke)' : color
          const active = highlight === path.row.slug
          const hit = risk ? adverse(path, risk, risk.side, risk.limit).firstHit : null
          return (
            <g key={path.row.slug} opacity={!highlight || active ? 1 : 0.16} stroke={color} fill={color}>
              {single && (
                <polygon
                  points={`${String(x(start))},${String(y(0))} ${visible} ${String(right)},${String(y(0))}`}
                  stroke="none"
                  fill={'url(#' + gradient + '-fill)'}
                />
              )}
              {first < start && (
                <polyline points={line.slice(0, start - first + 1).join(' ')} stroke={stroke} opacity=".46" strokeWidth="1.5" />
              )}
              <polyline points={visible} stroke={stroke} strokeWidth={active || single ? 2.5 : paths.length > 5 ? 1.55 : 2} />
              <circle
                cx={x(start)}
                cy={y(values[i][start - first])}
                fill={dot(i, values[i][start - first])}
                r={paths.length > 5 ? 2.5 : 3.5}
              />
              <circle cx={right} cy={y(final)} r="3.5" />
              {labels && (
                <>
                  <line x1={right + 3} y1={y(final)} x2={right + 11} y2={ends[i].y} strokeWidth=".85" />
                  <text x={width - 1} y={ends[i].y + 4} textAnchor="end" stroke="none">
                    {single ? i18n.percent(final, 3, true) : dates[i]}
                  </text>
                </>
              )}
              {hit != null && <circle cx={x(hit)} cy={y(values[i][hit - first])} r="4.5" fill="var(--md-loss)" />}
            </g>
          )
        })}
        {cursor != null && (
          <g pointerEvents="none">
            <line x1={x(cursor)} x2={x(cursor)} y1={top - 4} y2={bottom} stroke="currentColor" strokeDasharray="2 3" />
            {values.map((row, i) => (
              <circle key={i} cx={x(cursor)} cy={y(row[cursor - first])} fill={dot(i, row[cursor - first])} r="3.5" />
            ))}
          </g>
        )}
      </svg>
      {cursor != null && (
        <div className="md-tooltip" role="status" style={{ left: tooltipLeft, width: tooltipWidth }}>
          <b>{i18n.minute(cursor, i18n.t('macro.preClose'))}</b>
          {tooltipRows.map(({ index, value }) => (
            <div key={paths[index].row.slug}>
              <span>
                <i className="md-dot" style={{ backgroundColor: dot(index, value) }} />
                {dates[index]}
              </span>
              <Move value={value} />
            </div>
          ))}
        </div>
      )}
    </div>
  )
}
