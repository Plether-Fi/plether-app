import { useRef } from 'react'
import { useNavigate } from 'react-router-dom'
import { chartInspection } from '../../components/chartInspection'
import { useContainerWidth } from '../../hooks/useContainerWidth'
import { formatScaledValue } from '../math'
import { percentScale } from './chartScale'
import { dateLabel, percent, returnColor, timeLabel } from './format'
import { horizonLabel, reaction, releaseLink, type Study } from './series'

const labels = {
  cpi: 'CPI · m/m', ppi: 'PPI · m/m', pce: 'PCE prices · m/m', gdp: 'Real GDP · annualized', nfp: 'Payroll change',
  fomc: 'Fed upper bound', ecb: 'ECB deposit rate', boj: 'BoJ policy rate',
}

function economicAxis(values: number[], rates: boolean) {
  const bounds = rates && values.length ? values : [...values, 0]
  const minimum = Math.min(...bounds)
  const maximum = Math.max(...bounds)
  const interval = Math.max(1, (maximum - minimum) / 4)
  const magnitude = 10 ** Math.floor(Math.log10(interval))
  const steps = rates ? [5, 10, 25, 50, 100, 200, 500] : [1, 2, 2.5, 5, 10].map(n => n * magnitude)
  const step = steps.find(n => n >= interval && Number.isInteger(n)) ?? Math.ceil(interval)
  const ticks = []
  for (let t = Math.ceil(minimum / step) * step; t <= maximum; t += step) ticks.push(t)
  const margin = minimum === maximum ? (rates ? 25 : 1) : step * 0.35
  return { low: minimum - margin, high: maximum + margin, ticks }
}

function line(values: (number | null)[], x: (i: number) => number, y: (v: number) => number) {
  return values.map((value, i) => value == null ? '' :
    (values[i - 1] == null ? 'M' : 'L') + String(x(i)) + ' ' + String(y(value))).join(' ')
}

interface ChartProps {
  study: Study
  index: number
  select: (index: number | null) => void
}

export function SeriesChart({ study, index, select }: ChartProps) {
  const { items, end, catalyst } = study
  const [ref, width] = useContainerWidth(720)
  const navigate = useNavigate()
  const touch = useRef(false)
  const current = items[index]
  const compact = width < 500
  const actual = items.map(item => item.actual)
  const forecast = items.map(item => item.forecast)
  const data = [...actual, ...forecast].filter(v => v != null)
  const forecasts = forecast.some(v => v != null)
  const prints = actual.some(v => v != null)
  const values = items.map(item => reaction(item, end))
  const moves = values.filter(v => v != null)
  const upper = economicAxis(data, catalyst.category === 'central_bank')
  const lower = percentScale(moves, true)
  const left = (compact ? 48 : 60) + (lower.digits === 3 ? 7 : 0)
  const right = width - 2
  const step = (right - left) / items.length
  const x = (i: number) => left + step * (i + 0.5)
  const plot = compact ? 106 : 132
  const start = 10
  const second = start + plot + (compact ? 54 : 62)
  const bottom = second + plot
  const height = bottom + 32
  const y = (v: number) => start + plot * (upper.high - v) / (upper.high - upper.low)
  const price = (v: number) => second + plot * (lower.high - v) / (lower.high - lower.low)
  const zero = price(0)
  const bar = Math.max(2, Math.min(42, step * 0.48))
  const period = end === 'Conference' && compact ? '+60m' : horizonLabel(end)
  const session = current.row.context?.session
  const basis = end === 'Tokyo' ? session && timeLabel(session.firstClose) + '–' + timeLabel(session.lastClose) + ' UTC'
    : end === 'Conference' ? 'From presser start' : 'From pre-release close'
  const details = [dateLabel(current.date, true), ...(current.row.gdpEstimate ?
    [current.row.referencePeriod + ' ' + current.row.gdpEstimate + ' estimate'] : []), 'Actual ' + (current.row.firstActualText ?? 'unavailable'),
    'Forecast ' + (current.forecast != null ? current.row.consensusText ?? '' : 'unavailable'),
    'PLXY ' + horizonLabel(end) + ' ' + (values[index] == null ? 'unavailable' : percent(values[index], 3, true))]
  const inspect = chartInspection({ count: items.length, index, width, xAt: x, select, valueText: details.join(', ') })
  const replay = () => { void navigate(releaseLink(current, end)); }
  const years = items[0].date.slice(0, 4) !== items[items.length - 1].date.slice(0, 4)
  // Two reports can land in the same calendar month after a delay.
  const repeatedMonth = items.some((item, i) => i > 0 && item.date.slice(0, 7) === items[i - 1].date.slice(0, 7))
  const showDay = !years && (step > 52 || repeatedMonth)
  const labelStep = Math.ceil((years ? 54 : showDay ? step > 52 ? 48 : 60 : 30) / step)
  const last = items.length - 1
  return (
    <div className="series-timeline" ref={ref}>
      <div className="md-between series-key">
        <h2>{labels[catalyst.key]}</h2>
        <div>
          {prints && <span><i className="series-print" />Actual</span>}
          {forecasts && <span><i className="series-forecast" />Forecast</span>}
        </div>
      </div>
      <svg {...inspect} className="series-plot" width="100%" viewBox={`0 0 ${String(width)} ${String(height)}`}
        aria-label="Release timeline" aria-description="Use the arrow keys to inspect releases. Enter opens the release. Escape returns to the latest release."
        onBlur={() => { touch.current = false }}
        onPointerDown={event => {
          touch.current = event.pointerType === 'touch'
          inspect.onPointerDown(event)
        }}
        onKeyDown={event => {
          if (event.key === 'Enter') replay()
          else inspect.onKeyDown(event)
        }}
        onClick={() => { if (!touch.current) replay() }}>
        <g aria-hidden="true">
          {[start, second].map(top => (
            <g key={top}>
              <rect x={x(index) - step / 2} width={step} y={top} height={plot} fill="var(--md-fill)" />
              {items.map(({ row }, i) => <line key={row.slug} x1={x(i)} x2={x(i)} y1={top} y2={top + plot}
                stroke={index === i ? 'var(--md-outline)' : 'var(--md-rule)'} strokeDasharray="3 5" />)}
            </g>
          ))}
          {data.length ? upper.ticks.map(t => (
            <g key={t} transform={`translate(0 ${String(y(t))})`}>
              <line x1={left} x2={right} stroke={t === 0 ? 'var(--md-outline)' : 'var(--md-rule)'} />
              <text x={left - 7} y={4} textAnchor="end">{formatScaledValue(t, catalyst)?.replace(/^\+/, '')}</text>
            </g>
          )) : <text x={width / 2} y={plot / 2} textAnchor="middle">No reported values</text>}
          <path d={line(actual, x, y)} className="series-line" />
          <path d={line(forecast, x, y)} className="series-line series-dashed" />
          {items.map(({ row }, i) => (
            <g key={row.slug}>
              {forecast[i] != null && <circle cx={x(i)} cy={y(forecast[i])} r={i === index ? 7 : 5.5} className="series-forecast" />}
              {actual[i] != null && <circle cx={x(i)} cy={y(actual[i])} r={i === index ? 4.5 : 3.25} className="series-print" />}
            </g>
          ))}
          <text x={0} y={second - 22} className="series-name">PLXY · {period}</text>
          {basis && <text x={width} y={second - 22} textAnchor="end" className="series-basis">{basis}</text>}
          {moves.length ? lower.ticks.map(t => (
            <g key={t} transform={`translate(0 ${String(price(t))})`}>
              <line x1={left} x2={right} stroke={t === 0 ? 'var(--md-muted)' : 'var(--md-rule)'} />
              <text x={left - 7} y={4} textAnchor="end">{t === 0 ? '0%' : percent(t, lower.digits, true)}</text>
            </g>
          )) : <text x={width / 2} y={second + plot / 2} textAnchor="middle">No complete price windows</text>}
          {items.map(({ row, date }, i) => {
            const v = values[i]
            const color = v == null ? undefined : returnColor(v)
            const month = dateLabel(date).split(' ')[1].slice(0, 3)
            const label = years ? month + ' ’' + date.slice(2, 4) : showDay ? dateLabel(date) : month
            const show = i === last || (i % labelStep === 0 && last - i >= labelStep)
            return (
              <g key={row.slug}>
                {v == null ? moves.length > 0 && <text x={x(i)} y={zero - 6} textAnchor="middle">—</text> : (
                  <rect x={x(i) - bar / 2} width={bar} y={v > 0 ? Math.min(price(v), zero - 2) : zero}
                    height={Math.max(2, Math.abs(price(v) - zero))} fill={color} />
                )}
                {show && <text x={x(i)} y={bottom + 21} textAnchor={step < (showDay ? 52 : 30) && i === last ? 'end' : 'middle'}
                  className={index === i ? 'series-current' : undefined}>{label}</text>}
              </g>
            )
          })}
        </g>
      </svg>
    </div>
  )
}
