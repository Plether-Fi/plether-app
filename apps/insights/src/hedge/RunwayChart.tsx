import { useId, useState, type KeyboardEvent, type PointerEvent } from 'react'
import { useContainerWidth } from '../hooks/useContainerWidth'
import { Comparison } from './Comparison'
import { metricAmount, number, prettyDate, unit, type Metric } from './format'
import type { HistoryResult } from './simulation'

function grid(values: number[]) {
  const low = Math.min(...values)
  const high = Math.max(...values)
  const padding = Math.max((high - low) * 0.08, high * 0.00005, 0.000001)
  const roughStep = (high - low + padding * 2) / 5
  const power = 10 ** Math.floor(Math.log10(roughStep))
  const step = ([1, 2, 2.5, 5, 10].find(n => n * power >= roughStep) ?? 10) * power
  const bottom = Math.max(0, Math.floor((low - padding) / step) * step)
  const count = Math.ceil((high + padding - bottom) / step)
  const ticks = Array.from({ length: count + 1 }, (_, i) => bottom + step * i)
  const divisor = high > 1e9 ? 1e9 : high > 1e6 ? 1e6 : high > 10000 ? 1e3 : 1
  const decimals = Math.max(0, Math.ceil(Math.log10(divisor / step)) + (step / power === 2.5 ? 1 : 0))
  const suffix = divisor === 1e9 ? 'B' : divisor === 1e6 ? 'M' : divisor === 1e3 ? 'k' : ''
  const labels = ticks.map(tick => number(tick / divisor, decimals) + suffix)
  return { bottom, height: count * step, ticks, labels }
}

const shortDate = new Intl.DateTimeFormat('en-GB', { day: 'numeric', month: 'short', timeZone: 'UTC' })
const month = new Intl.DateTimeFormat('en-GB', { month: 'short', year: 'numeric', timeZone: 'UTC' })

export function RunwayChart({ result, metric }: { result: HistoryResult; metric: Metric }) {
  const { points, hedge, breach } = result
  const [ref, measured] = useContainerWidth(720)
  const [cursor, setCursor] = useState<number | null>(null)
  const gradient = useId()
  const last = points.length - 1
  const index = Math.min(last, cursor ?? last)
  const point = points[index]
  const axis = grid(points.flatMap(p => p.hedged ? [p.hedged[metric], p.plain[metric]] : [p.plain[metric]]))
  const width = Math.max(190, measured)
  const height = width < 440 ? 214 : 246
  const left = Math.max(...axis.labels.map(l => l.length)) * 7 + 9
  const right = width - 7
  const top = 14
  const bottom = height - 31
  const span = points[last].days || 1
  const x = (days: number) => left + days / span * (right - left)
  const y = (value: number) => bottom - (value - axis.bottom) / axis.height * (bottom - top)
  const xy = (days: number, value: number) => x(days).toFixed(2) + ',' + y(value).toFixed(2)
  const plain = points.map(p => xy(p.days, p.plain[metric]))
  const covered = points.flatMap(p => p.hedged ? [xy(p.days, p.hedged[metric])] : [])
  const divisions = Math.min(last, Math.max(1, Math.floor((right - left) / 106)))
  const ticks = Array.from({ length: divisions + 1 }, (_, i) => points[Math.round(last * i / divisions)])
  const currentX = x(point.days)
  const dateX = Math.min(right - 50, Math.max(left + 50, currentX))
  const formatDate = span > 120 ? month : shortDate
  const suffix = unit(hedge, metric)
  const announce = prettyDate(point.market.date) + ', ' + (point.hedged
    ? metricAmount(point.hedged[metric], metric) + ' ' + suffix + ' with hedge'
    : 'hedge stopped') + ', ' + metricAmount(point.plain[metric], metric) + ' ' + suffix + ' without hedge'

  function select(e: PointerEvent<HTMLDivElement>) {
    const pixel = e.clientX - e.currentTarget.getBoundingClientRect().left
    const days = (pixel - left) * span / (right - left)
    let nearest = 0
    for (let i = 1; i < points.length; i++) {
      if (Math.abs(points[i].days - days) < Math.abs(points[nearest].days - days)) nearest = i
    }
    setCursor(nearest)
  }

  function onKey(e: KeyboardEvent<HTMLDivElement>) {
    const keys: Record<string, number> = {
      ArrowLeft: index - 1, ArrowDown: index - 1, ArrowRight: index + 1, ArrowUp: index + 1,
      PageDown: index - 10, PageUp: index + 10, Home: 0, End: last, Escape: last,
    }
    if (!Object.hasOwn(keys, e.key)) return
    e.preventDefault()
    setCursor(Math.max(0, Math.min(last, keys[e.key])))
  }

  return (
    <>
      <Comparison hedge={hedge} point={point} metric={metric} />
      <div ref={ref} role="slider" tabIndex={0} aria-label="Inspect historical comparison"
        aria-valuemin={0} aria-valuemax={last} aria-valuenow={index} aria-valuetext={announce}
        className="lab-plot"
        onPointerMove={select} onPointerDown={select} onKeyDown={onKey}
        onPointerLeave={e => { if (e.pointerType === 'mouse') setCursor(null); }}>
        <svg viewBox={`0 0 ${String(width)} ${String(height)}`} width="100%" aria-hidden="true">
          <defs>
            <linearGradient id={gradient} x1="0" x2="0" y1="0" y2="1">
              <stop stopColor="var(--color-chart-blue)" stopOpacity="0.13" />
              <stop offset="1" stopColor="var(--color-chart-blue)" stopOpacity="0.005" />
            </linearGradient>
          </defs>
          {axis.ticks.map((tick, i) => (
            <g key={i}>
              <text x={left - 9} y={y(tick) + 4} textAnchor="end">{axis.labels[i]}</text>
              <line x1={left} x2={right} y1={y(tick)} y2={y(tick)} stroke="currentColor" opacity={0.19} strokeDasharray="3 4" />
            </g>
          ))}
          {index === last && ticks.map((tick, i) => (
            <text key={tick.market.date} x={x(tick.days)} y={height - 6}
              textAnchor={i === 0 ? 'start' : i === divisions ? 'end' : 'middle'}>
              {formatDate.format(new Date(tick.market.date))}
            </text>
          ))}
          {covered.length > 1 && (
            <polygon points={covered.join(' ') + ' ' + plain.slice(0, covered.length).reverse().join(' ')}
              fill={'url(#' + gradient + ')'} />
          )}
          <polyline points={plain.join(' ')} fill="none" stroke="var(--lab-plain)" strokeWidth={1.8} strokeDasharray="5 3" strokeLinejoin="round" />
          <polyline points={covered.join(' ')} fill="none" stroke="var(--color-chart-blue)" strokeWidth={2.2} strokeLinejoin="round" />
          {breach && (
            <line x1={x(breach.days)} x2={x(breach.days)} y1={top} y2={bottom} stroke="var(--color-brand-orange)" strokeWidth={2} strokeDasharray="4 3" />
          )}
          {index !== last && (
            <g>
              <line x1={currentX} x2={currentX} y1={top} y2={bottom} stroke="currentColor" opacity={0.8} />
              <rect x={dateX - 49} y={bottom + 7} width="98" height="23" fill="var(--color-surface-raised)" />
              <text x={dateX} y={height - 8} textAnchor="middle" color="var(--color-content-primary)">{prettyDate(point.market.date)}</text>
            </g>
          )}
          <circle cx={currentX} cy={y(point.plain[metric])} r={4.5} fill="var(--lab-plain)" stroke="var(--color-surface-panel)" strokeWidth="1.5" />
          {point.hedged && <circle cx={currentX} cy={y(point.hedged[metric])} r={4.5} fill="var(--color-chart-blue)" stroke="var(--color-surface-panel)" strokeWidth="1.5" />}
        </svg>
      </div>
      <div className="mt-2 flex flex-wrap items-center justify-between gap-2 text-xs text-content-secondary">
        <span>{prettyDate(hedge.start.date)} – {prettyDate(points[last].market.date)}</span>
        {index === last
          ? <span>{points.length} daily observations</span>
          : <button type="button" className="text-brand-peach" onClick={() => { setCursor(null); }}>
              Back to period end
            </button>}
      </div>
    </>
  )
}
