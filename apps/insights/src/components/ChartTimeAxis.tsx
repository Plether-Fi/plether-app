import { useMessages } from '../i18n/analytics'
import { chartTextColumns } from '../utils/chartText'
import { memo } from 'react'

interface ChartTimeAxisProps {
  start: number
  end: number
  left: number
  right: number
  top: number
  bottom: number
}

/** The grid and its labels share the same positions, even as the plot resizes. */
export const ChartTimeAxis = memo(function ChartTimeAxis({
  start,
  end,
  left,
  right,
  top,
  bottom,
}: ChartTimeAxisProps) {
  const i18n = useMessages()
  const width = right - left
  const span = end - start
  const showTime = span <= 7 * 86_400
  const showSeconds = span > 0 && span < 4 * 60
  // The endpoint labels face inwards. Reserve a full endpoint plus half
  // its neighbour and a gutter, using the actual localized month lengths.
  const dayLabel = (date: Date) => i18n.fmt.date(date, { month: 'short', day: 'numeric' }, 'en-US')
  const candidates = Array.from({ length: 5 }, (_, i) => new Date((start + Math.round((i * span) / 4)) * 1000))
  const dayWidth = Math.max(...candidates.map((date) => chartTextColumns(dayLabel(date)))) * 7.25
  const timeWidth = showTime ? (showSeconds ? 8 : 5) * 7.25 : 0
  const step = (labelWidth: number) => Math.ceil(labelWidth * 1.5 + 10)
  const minStep = step(Math.max(dayWidth, timeWidth))
  const intervals = width >= 4 * minStep ? 4 : width >= 2 * minStep ? 2 : 1
  const divisions = Math.min(intervals, span)
  const stacked = showTime && width < 4 * step(dayWidth + 14.5 + timeWidth)
  const labelY = bottom + (stacked ? 16 : 23)

  return (
    <g direction="ltr" className="fill-content-tertiary font-mono text-xs">
      {Array.from({ length: divisions + 1 }, (_, index) => {
        const ratio = divisions === 0 ? 0.5 : index / divisions
        const x = left + ratio * width
        const date = new Date((start + Math.round(ratio * span)) * 1000)
        const day = dayLabel(date)
        const time = showTime
          ? i18n.fmt.date(date, {
              hourCycle: 'h23',
              hour: '2-digit',
              minute: '2-digit',
              second: showSeconds ? '2-digit' : undefined,
            })
          : ''
        return (
          <g key={date.getTime()}>
            <line x1={x} x2={x} y1={top} y2={bottom} stroke="currentColor" strokeOpacity="0.06" />
            <text
              x={x}
              y={labelY}
              aria-label={showTime ? i18n.t('analytics.dayTimeUtc', { day, time }) : day}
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
