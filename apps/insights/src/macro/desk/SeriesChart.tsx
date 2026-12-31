import { type Messages, useMessages } from '../../i18n/macro'
import { useRef } from 'react'
import { useNavigate } from 'react-router-dom'
import { chartInspection } from '../../components/chartInspection'
import { useContainerWidth } from '../../hooks/useContainerWidth'
import { chartTextColumns } from '../../utils/chartText'
import { percentScale } from './chartScale'
import { returnColor } from './format'
import { horizonLabel, reaction, releaseLink, type Study } from './series'

function getLabels(i18n: Messages) {
  return {
    cpi: i18n.t('macro.cpiMM'),
    ppi: i18n.t('macro.ppiMM'),
    pce: i18n.t('macro.bea.pcePriceMonth'),
    gdp: i18n.t('macro.bea.realGdpAnn'),
    nfp: i18n.t('macro.payrollChange'),
    fomc: i18n.t('macro.fedUpperBound'),
    ecb: i18n.t('macro.ecbDepositRate'),
    boj: i18n.t('macro.bojPolicyRate'),
  }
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
  const i18n = useMessages()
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
  const axisLabels = [
    ...upper.ticks.map(t => i18n.scaled(t, catalyst, { signed: false }) ?? ''),
    ...lower.ticks.map(t => i18n.percent(t, lower.digits, true)),
  ]
  const left = Math.max(compact ? 48 : 60, ...axisLabels.map(label => chartTextColumns(label) * 7 + 10))
  const right = width - 2
  const step = (right - left) / items.length
  const x = (i: number) => left + step * (i + 0.5)
  const plot = compact ? 106 : 132
  const start = 10
  const period = end === 'Conference' && compact ? i18n.t('macro.60m') : horizonLabel(end, i18n)
  const session = current.row.context?.session
  const basis =
    end === 'Tokyo'
      ? session &&
        i18n.t('macro.timelabelTimelabel2Utc', {
          timeLabel: i18n.timeLabel(session.firstClose),
          timeLabel2: i18n.timeLabel(session.lastClose),
        })
      : end === 'Conference'
        ? i18n.t('macro.fromPresserStart')
        : i18n.t('macro.fromPreReleaseClose')
  const priceTitle = i18n.t('macro.plxyPeriod', { period })
  const stack = basis && (chartTextColumns(priceTitle) + chartTextColumns(basis)) * 7 + 24 > width
  const second = start + plot + (compact ? 54 : 62) + (stack ? 20 : 0)
  const bottom = second + plot
  const height = bottom + 32
  const y = (v: number) => start + (plot * (upper.high - v)) / (upper.high - upper.low)
  const price = (v: number) => second + (plot * (lower.high - v)) / (lower.high - lower.low)
  const zero = price(0)
  const bar = Math.max(2, Math.min(42, step * 0.48))
  const details = [
    i18n.dateLabel(current.date, true),
    ...(current.row.gdpEstimate ? [
      i18n.period(current.row.referencePeriod) + ' · ' + i18n.t(`macro.bea.estimate.${current.row.gdpEstimate}`),
    ] : []),
    i18n.t('macro.actualActual', {
      actual: i18n.scaled(current.actual, catalyst) ?? i18n.t('macro.unavailable2'),
    }),
    i18n.t('macro.forecastState', {
      state: current.forecast != null ? (i18n.scaled(current.forecast, catalyst) ?? '') : i18n.t('macro.unavailable2'),
    }),
    i18n.t('macro.plxyHorizonlabelState', {
      horizonLabel: horizonLabel(end, i18n),
      state: values[index] == null ? i18n.t('macro.unavailable2') : i18n.percent(values[index], 3, true),
    }),
  ]
  const inspect = chartInspection({ count: items.length, index, width, xAt: x, select, valueText: details.join(', ') })
  const replay = () => {
    void navigate(releaseLink(current, end))
  }
  const years = items[0].date.slice(0, 4) !== items[items.length - 1].date.slice(0, 4)
  // Two reports can land in the same calendar month after a delay.
  const repeatedMonth = items.some((item, i) => i > 0 && item.date.slice(0, 7) === items[i - 1].date.slice(0, 7))
  const showDay = !years && (step > 52 || repeatedMonth)
  const dates = items.map(({ date }) => {
    if (showDay) return i18n.dateLabel(date)
    if (years && (i18n.locale === 'zh-CN' || i18n.locale === 'ja-JP' || i18n.locale === 'ko-KR')) {
      return i18n.fmt.date(new Date(date), { year: '2-digit', month: 'short' })
    }
    const month = i18n.dayMonth(date).month
    return years ? month + ' ’' + i18n.fmt.date(new Date(date), { year: '2-digit' }) : month
  })
  const labelWidth = Math.max(...dates.map(label => chartTextColumns(label) * 7)) + 10
  const labelStep = Math.ceil(labelWidth / step)
  const last = items.length - 1
  return (
    <div className="series-timeline" ref={ref}>
      <div className="md-between series-key">
        <h2>{getLabels(i18n)[catalyst.key]}</h2>
        <div>
          {prints && (
            <span>
              <i className="series-print" />
              {i18n.t('macro.actual')}
            </span>
          )}
          {forecasts && (
            <span>
              <i className="series-forecast" />
              {i18n.t('macro.forecast')}
            </span>
          )}
        </div>
      </div>
      <svg
        {...inspect}
        className="series-plot"
        width="100%"
        viewBox={`0 0 ${String(width)} ${String(height)}`}
        aria-label={i18n.t('macro.releaseTimeline')}
        aria-description={i18n.t('macro.useTheArrowKeysToInspectReleasesEnter')}
        onBlur={() => {
          touch.current = false
        }}
        onPointerDown={event => {
          touch.current = event.pointerType === 'touch'
          inspect.onPointerDown(event)
        }}
        onKeyDown={event => {
          if (event.key === 'Enter') replay()
          else inspect.onKeyDown(event)
        }}
        onClick={() => {
          if (!touch.current) replay()
        }}
      >
        <g aria-hidden="true">
          {[start, second].map(top => (
            <g key={top}>
              <rect x={x(index) - step / 2} width={step} y={top} height={plot} fill="var(--md-fill)" />
              {items.map(({ row }, i) => (
                <line
                  key={row.slug}
                  x1={x(i)}
                  x2={x(i)}
                  y1={top}
                  y2={top + plot}
                  stroke={index === i ? 'var(--md-outline)' : 'var(--md-rule)'}
                  strokeDasharray="3 5"
                />
              ))}
            </g>
          ))}
          {data.length ? (
            upper.ticks.map(t => (
              <g key={t} transform={`translate(0 ${String(y(t))})`}>
                <line x1={left} x2={right} stroke={t === 0 ? 'var(--md-outline)' : 'var(--md-rule)'} />
                <text x={left - 7} y={4} textAnchor="end">
                  {i18n.scaled(t, catalyst, { signed: false })}
                </text>
              </g>
            ))
          ) : (
            <text x={width / 2} y={plot / 2} textAnchor="middle">
              {i18n.t('macro.noReportedValues')}
            </text>
          )}
          <path d={line(actual, x, y)} className="series-line" />
          <path d={line(forecast, x, y)} className="series-line series-dashed" />
          {items.map(({ row }, i) => (
            <g key={row.slug}>
              {forecast[i] != null && (
                <circle cx={x(i)} cy={y(forecast[i])} r={i === index ? 7 : 5.5} className="series-forecast" />
              )}
              {actual[i] != null && (
                <circle cx={x(i)} cy={y(actual[i])} r={i === index ? 4.5 : 3.25} className="series-print" />
              )}
            </g>
          ))}
          <text x={0} y={second - (stack ? 42 : 22)} className="series-name">
            {priceTitle}
          </text>
          {basis && (
            <text x={stack ? 0 : width} y={second - 22} textAnchor={stack ? 'start' : 'end'} className="series-basis">
              {basis}
            </text>
          )}
          {moves.length ? (
            lower.ticks.map(t => (
              <g key={t} transform={`translate(0 ${String(price(t))})`}>
                <line x1={left} x2={right} stroke={t === 0 ? 'var(--md-muted)' : 'var(--md-rule)'} />
                <text x={left - 7} y={4} textAnchor="end">
                  {t === 0 ? i18n.pct(0, 0) : i18n.percent(t, lower.digits, true)}
                </text>
              </g>
            ))
          ) : (
            <text x={width / 2} y={second + plot / 2} textAnchor="middle">
              {i18n.t('macro.noCompletePriceWindows')}
            </text>
          )}
          {items.map(({ row }, i) => {
            const v = values[i]
            const color = v == null ? undefined : returnColor(v)
            const label = dates[i]
            const show = i === last || (i % labelStep === 0 && last - i >= labelStep)
            return (
              <g key={row.slug}>
                {v == null ? (
                  moves.length > 0 && (
                    <text x={x(i)} y={zero - 6} textAnchor="middle">
                      —
                    </text>
                  )
                ) : (
                  <rect
                    x={x(i) - bar / 2}
                    width={bar}
                    y={v > 0 ? Math.min(price(v), zero - 2) : zero}
                    height={Math.max(2, Math.abs(price(v) - zero))}
                    fill={color}
                  />
                )}
                {show && (
                  <text
                    x={x(i)}
                    y={bottom + 21}
                    textAnchor={step < labelWidth && i === last ? 'end' : 'middle'}
                    className={index === i ? 'series-current' : undefined}
                  >
                    {label}
                  </text>
                )}
              </g>
            )
          })}
        </g>
      </svg>
    </div>
  )
}
