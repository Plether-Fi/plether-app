import { useRef, useState } from 'react'
import { useContainerWidth } from '../../hooks/useContainerWidth'
import { adverse, move, type ReleasePath, type RiskSettings, type TimeWindow } from './analysis'
import { dateLabel, minute, pathColor, percent } from './format'
import { Move } from './Controls'

function scale(values: number[], compact: boolean) {
  const min = Math.min(0, ...values)
  const max = Math.max(0, ...values)
  const raw = Math.max(0.002, max - min) / (compact ? 3.5 : 4.7)
  const unit = 10 ** Math.floor(Math.log10(raw))
  const step = ([1, 1.5, 2, 2.5, 3, 4, 5, 6, 8, 10].find(n => n * unit >= raw) ?? 10) * unit
  const low = Math.min(min - step * 0.17, -step * 0.26)
  const high = Math.max(max + step * 0.17, step * 0.26)
  const ticks = []
  for (let i = Math.ceil(low / step); i <= Math.floor(high / step); i++) ticks.push(i * step)
  return { low, high, ticks, digits: step < 0.01 ? 3 : 2 }
}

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

function timeTicks(first: number, end: number, width: number) {
  const span = end - first
  const interval = span <= 6 ? 1 : span <= 30 ? 5 : 15
  const candidates = [Math.max(0, first)]
  for (let t = interval; t < end; t += interval) if (t > first) candidates.push(t)
  const visible: number[] = []
  for (const t of candidates) {
    const gap = Math.min(t - (visible.at(-1) ?? -Infinity), end - t)
    if (gap * width / span >= 41) visible.push(t)
  }
  return [...visible, end]
}

interface PathsChartProps extends TimeWindow {
  paths: ReleasePath[]
  rebase: boolean
  presser: boolean
  risk?: RiskSettings
  highlight?: string
  onStart: (value: number) => void
}

export function PathsChart({ paths, start, end, rebase, presser, risk, highlight, onStart }: PathsChartProps) {
  const [ref, width] = useContainerWidth(760)
  const [hover, setHover] = useState<number | null>(null)
  const touch = useRef<{ x: number; time: number; moved: boolean } | null>(null)
  const compact = width < 450
  const height = compact ? 208 : 240
  const base = rebase || risk ? start : 0
  const first = base || -Math.min(...paths.map(p => p.before.length))
  const cursor = hover != null && hover >= first && hover <= end ? hover : null
  const years = new Set(paths.map(p => p.date.slice(0, 4)))
  const dates = paths.map(p => dateLabel(p.date, years.size > 1))
  const values = paths.map(p => Array.from({ length: end - first + 1 }, (_, i) => move(p, base, first + i)))
  // Match the top-to-bottom order at the crosshair. The source index keeps
  // each date's color and breaks ties in the table's newest-first order.
  const tooltipRows = cursor == null ? [] : values
    .map((row, index) => ({ index, value: row[cursor - first] }))
    .sort((a, b) => b.value - a.value || a.index - b.index)
  const limit = risk ? (risk.side === 'long' ? -risk.limit : risk.limit) : 0
  const axis = scale([limit, ...values.flat()], compact)
  const labels = paths.length <= (compact ? 5 : 11) && width >= 294
  const left = (compact ? 48 : 55) + (axis.digits === 3 ? 7 : 0)
  const right = width - (labels ? (years.size > 1 ? 93 : paths.length === 1 ? 72 : 60) : 12)
  const top = 29
  const bottom = height - 27
  const x = (t: number) => left + (t - first) / (end - first) * (right - left)
  const y = (v: number) => top + (axis.high - v) / (axis.high - axis.low) * (bottom - top)
  const ends = placeLabels(values.map(row => y(row[end - first])), bottom + 3)
  const startLabel = Math.max(left + 29, Math.min(right - 31, x(start)))
  const tooltipWidth = Math.min(width, years.size > 1 ? 204 : 168)
  const cursorX = cursor == null ? 0 : x(cursor)
  const tooltipLeft = cursorX < width / 2
    ? Math.min(width - tooltipWidth, cursorX + 12)
    : Math.max(0, cursorX - tooltipWidth - 12)
  const tickAt = (svg: SVGSVGElement, clientX: number) => {
    const rect = svg.getBoundingClientRect()
    const offset = (clientX - rect.left) * width / rect.width
    if (offset < left || offset > right) return null
    return Math.round(first + (offset - left) * (end - first) / (right - left))
  }
  const cue = 'PLXY percentage change since ' + minute(base, 'the pre-release close') + ' through ' +
    minute(end) + ' for ' + String(paths.length) + ' release' + (paths.length === 1 ? '' : 's')
  return (
    <div ref={ref} className="md-chart">
      <svg viewBox={'0 0 ' + String(width) + ' ' + String(height)} width="100%" height={height} role="img"
        aria-label={cue}
        onPointerDown={event => {
          touch.current = event.pointerType === 'touch' ? { x: event.clientX, time: event.timeStamp, moved: false } : null
          if (touch.current) setHover(tickAt(event.currentTarget, event.clientX))
        }}
        onPointerMove={event => {
          if (touch.current && Math.abs(event.clientX - touch.current.x) > 5) touch.current.moved = true
          setHover(tickAt(event.currentTarget, event.clientX))
        }}
        onPointerLeave={() => { setHover(null); }}
        onPointerCancel={() => {
          touch.current = null
          setHover(null)
        }}
        onPointerUp={event => {
          if (!touch.current) return
          if (event.timeStamp - touch.current.time > 400) touch.current.moved = true
          setHover(null)
        }}
        onClick={event => {
          if (touch.current?.moved) return
          const t = tickAt(event.currentTarget, event.clientX)
          if (t != null && t < end) {
            setHover(null)
            onStart(Math.max(0, t))
          }
        }}>
        <rect x={x(start)} width={right - x(start)} y={top - 5} height={bottom - top + 9} fill="var(--md-accent)" opacity=".05" />
        {axis.ticks.map(value => (
          <g key={value}>
            <line x1={left} x2={right} y1={y(value)} y2={y(value)}
              stroke={value ? 'var(--md-rule)' : 'var(--md-muted)'} strokeDasharray={value ? undefined : '4 4'} />
            <text x={left - 7} y={y(value) + 4} textAnchor="end">{value ? percent(value, axis.digits, true) : '0%'}</text>
          </g>
        ))}
        {timeTicks(first, end, right - left).map(t => (
          <g key={t}>
            {t !== start && (
              <line x1={x(t)} x2={x(t)} y1={top - 4} y2={bottom + 4} stroke={t === 0 ? 'currentColor' : 'var(--md-rule)'} strokeDasharray="3 5" />
            )}
            <text x={x(t)} y={height - 5} textAnchor={t === end && !labels ? 'end' : 'middle'}>{minute(t, 'Print')}</text>
          </g>
        ))}
        {presser && first <= 30 && end >= 30 && (
          <g fill="var(--color-chart-blue)">
            <line x1={x(30)} x2={x(30)} y1={top - 4} y2={bottom + 4} stroke="var(--color-chart-blue)" strokeDasharray="3 4" />
            {Math.abs(x(30) - startLabel) > 85 && (
              <text x={x(30)} y={16} textAnchor={x(30) > right - 35 ? 'end' : 'middle'}>Presser</text>
            )}
          </g>
        )}
        <line x1={x(start)} x2={x(start)} y1={top - 7} y2={bottom + 5} stroke="var(--md-accent)" strokeDasharray="4 3" />
        <text x={startLabel} y={16} fill="var(--md-accent)" textAnchor="middle">Start {minute(start)}</text>
        {risk && (
          <line x1={x(start)} x2={right} y1={y(limit)} y2={y(limit)}
            stroke="var(--md-loss)" strokeDasharray="5 4" strokeWidth="1.5" />
        )}
        {paths.map((path, i) => {
          const color = pathColor(i)
          const line = values[i].map((value, j) => x(first + j).toFixed(2) + ',' + y(value).toFixed(2))
          const final = values[i][end - first]
          const active = highlight === path.row.slug
          const hit = risk ? adverse(path, risk, risk.side, risk.limit).firstHit : null
          return (
            <g key={path.row.slug} opacity={!highlight || active ? 1 : 0.16} stroke={color} fill={color}>
              {first < start && (
                <polyline points={line.slice(0, start - first + 1).join(' ')} opacity=".46" strokeWidth="1.5" />
              )}
              <polyline points={line.slice(start - first).join(' ')} strokeWidth={active || paths.length === 1 ? 2.5 : paths.length > 5 ? 1.55 : 2} />
              <circle cx={x(start)} cy={y(values[i][start - first])} r={paths.length > 5 ? 2.5 : 3.5} />
              <circle cx={right} cy={y(final)} r="3.5" />
              {labels && (
                <>
                  <line x1={right + 3} y1={y(final)} x2={right + 11} y2={ends[i].y} strokeWidth=".85" />
                  <text x={width - 1} y={ends[i].y + 4} textAnchor="end" stroke="none">
                    {paths.length === 1 ? percent(final, 3, true) : dates[i]}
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
            {values.map((row, i) => <circle key={i} cx={x(cursor)} cy={y(row[cursor - first])} fill={pathColor(i)} r="3.5" />)}
          </g>
        )}
      </svg>
      {cursor != null && (
        <div className="md-tooltip" aria-hidden="true" style={{ left: tooltipLeft, width: tooltipWidth }}>
          <b>{minute(cursor, 'Pre-release close')}</b>
          {tooltipRows.map(({ index, value }) => (
            <div key={paths[index].row.slug}>
              <span><i className="md-dot" style={{ backgroundColor: pathColor(index) }} />{dates[index]}</span>
              <Move value={value} />
            </div>
          ))}
        </div>
      )}
    </div>
  )
}
