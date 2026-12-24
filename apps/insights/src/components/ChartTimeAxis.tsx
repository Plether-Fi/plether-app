import { memo } from 'react'

interface ChartTimeAxisProps {
  start: number
  end: number
  left: number
  right: number
  top: number
  bottom: number
}

const utcDate = new Intl.DateTimeFormat('en-US', {
  month: 'short',
  day: 'numeric',
  timeZone: 'UTC',
})

/** The grid and its labels share the same positions, even as the plot resizes. */
export const ChartTimeAxis = memo(function ChartTimeAxis({
  start,
  end,
  left,
  right,
  top,
  bottom,
}: ChartTimeAxisProps) {
  const width = right - left
  const span = end - start
  const showTime = span <= 7 * 86_400
  const showSeconds = span > 0 && span < 4 * 60
  // Edge labels extend inwards by a full label, their neighbours by half.
  // Allow for "Sep 30" or "23:59:59" at 11px monospace, plus a gutter.
  const minStep = showSeconds ? 96 : 76
  const intervals = width >= 4 * minStep ? 4 : width >= 2 * minStep ? 2 : 1
  // Don't interpolate multiple ticks onto the same second in short trade histories.
  const divisions = Math.min(intervals, span)
  const stacked = showTime && width < (showSeconds ? 720 : 600)
  const labelY = bottom + (stacked ? 16 : 23)

  return (
    <g className="fill-content-tertiary font-mono text-[11px]">
      {Array.from({ length: divisions + 1 }, (_, index) => {
        const ratio = divisions === 0 ? 0.5 : index / divisions
        const x = left + ratio * width
        const date = new Date((start + Math.round(ratio * span)) * 1000)
        const day = utcDate.format(date)
        const time = showTime ? date.toISOString().slice(11, showSeconds ? 19 : 16) : ''
        return (
          <g key={date.getTime()}>
            <line x1={x} x2={x} y1={top} y2={bottom} stroke="currentColor" strokeOpacity="0.06" />
            <text
              x={x}
              y={labelY}
              aria-label={showTime ? `${day}, ${time} UTC` : day}
              textAnchor={ratio === 0 ? 'start' : ratio === 1 ? 'end' : 'middle'}
            >
              {day}
              {stacked ? <tspan x={x} dy="13">{time}</tspan> : time && `, ${time}`}
            </text>
          </g>
        )
      })}
      {showTime && <text x={right + 10} y={labelY + (stacked ? 13 : 0)}>UTC</text>}
    </g>
  )
})
