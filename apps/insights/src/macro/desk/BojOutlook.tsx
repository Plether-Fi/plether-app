import { type Messages, useMessages } from '../../i18n/macro'
import { useState } from 'react'
import { useSearchParams } from 'react-router-dom'
import { chartInspection } from '../../components/chartInspection'
import { useContainerWidth } from '../../hooks/useContainerWidth'
import { bojMeasures, type BojMeasure, type BojProjections, type BojValue } from '../boj'
import { Choice } from './Controls'
import { changeParams } from './selection'
import { Source } from './StatementComparison'

type Edition = BojProjections
const measures = Object.keys(bojMeasures) as BojMeasure[]

function label(i18n: Messages, value?: BojValue) {
  if (!value) return '—'
  return 'actual' in value ? i18n.t('macro.forecastrateActual', { forecastRate: i18n.forecastRate(value.actual) }) : i18n.forecastRate(value.median)
}

function band(i18n: Messages, value?: BojValue) {
  if (!value || 'actual' in value) return null
  return i18n.forecastRate(value.low) + '–' + i18n.forecastRate(value.high)
}

function change(i18n: Messages, before?: BojValue, after?: BojValue) {
  if (!before || !after || 'actual' in before || 'actual' in after) return null
  return i18n.forecastChange(before.median, after.median)
}

function OutlookChart({
  releases,
  years,
  metric,
  year,
}: {
  releases: Edition[]
  years: string[]
  metric: BojMeasure
  year: string
}) {
  const i18n = useMessages()
  const [ref, width] = useContainerWidth(640)
  const [picked, setPicked] = useState<number | null>(null)
  const index = picked != null && years[picked] ? picked : years.indexOf(year)
  const series = releases.map((r, i) => ({
    date: i18n.dateLabel(r.publishedAt, true),
    color: 'fed-series-' + String(i % 4),
    values: years.map(y => r.horizons[y]?.[metric]),
  }))
  const values = series.flatMap(s => s.values.flatMap(v => (!v ? [] : 'actual' in v ? [v.actual] : [v.low, v.high])))
  const high = Math.max(...values)
  const low = Math.min(...values)
  const step = [1, 2, 5, 10, 20, 50, 100, 200].find(n => (high - low) / n <= 4) ?? 500
  const bottom = 212
  const max = Math.ceil((high + 1) / step) * step
  const min = Math.floor((low - 1) / step) * step
  const ticks = Array.from({ length: 1 + (max - min) / step }, (_, i) => min + i * step)
  const y = (v: number) => bottom - ((v - min) / (max - min)) * (bottom - 12)
  const left = 8 + Math.max(...ticks.map(t => i18n.forecastRate(t).length)) * 8
  const size = (width - left) / years.length
  const x = (i: number) => left + size * (i + 0.5)
  const slot = Math.min(42, (size * 0.86) / releases.length)
  const radius = Math.min(5, slot * 0.34)
  const readout = series.map(s => {
    const value = s.values[index]
    const range = band(i18n, value)
    return s.date + ' · ' + label(i18n, value) + (range ? ' (' + range + ')' : '')
  })
  const inspect = chartInspection({
    count: years.length,
    index,
    width,
    xAt: x,
    select: setPicked,
    valueText: ['FY' + years[index], ...readout].join(', '),
  })
  return (
    <div className="boj-plot" ref={ref}>
      <svg
        {...inspect}
        viewBox={'0 0 ' + String(width) + ' ' + String(bottom + 28)}
        aria-label={i18n.t('macro.byFiscalYear', { label: i18n.t(`macro.bojMeasures.${metric}`) })}
        aria-description={i18n.t('macro.useTheArrowKeysToInspect')}
      >
        <g aria-hidden="true">
          <rect x={x(index) - size / 2} width={size} height={bottom} fill="var(--md-fill)" />
          {ticks.map(v => (
            <g key={v}>
              <text x={left - 6} y={y(v) + 4} textAnchor="end" fill="var(--md-muted)">
                {i18n.forecastRate(v)}
              </text>
              <line x1={left} x2={width} y1={y(v)} y2={y(v)} stroke={v === 0 ? 'var(--md-muted)' : 'var(--md-rule)'} />
            </g>
          ))}
          {years.map((key, i) => (
            <g key={key} data-year={key}>
              {series.map((s, j) => {
                const value = s.values[i]
                if (!value) return null
                const center = x(i) + slot * (j - (series.length - 1) / 2)
                if ('actual' in value)
                  return (
                    <rect
                      key={s.date}
                      className={s.color}
                      data-actual={value.actual}
                      x={center - radius}
                      y={y(value.actual) - radius}
                      width={2 * radius}
                      height={2 * radius}
                      fill="currentColor"
                    />
                  )
                return (
                  <g key={s.date} className={s.color} stroke="currentColor" strokeWidth={2}>
                    <line x1={center} x2={center} y1={y(value.low)} y2={y(value.high)} />
                    {[value.low, value.high].map((v, k) => (
                      <line key={k} x1={center - radius} x2={center + radius} y1={y(v)} y2={y(v)} />
                    ))}
                    <circle
                      data-median={value.median}
                      cx={center}
                      cy={y(value.median)}
                      r={radius}
                      fill="currentColor"
                      stroke="none"
                    />
                  </g>
                )
              })}
              <text x={x(i)} y={bottom + 20} textAnchor="middle" fill={i === index ? 'var(--md-accent)' : 'var(--md-sub)'}>
                {i18n.t('macro.fyKey', { key })}
              </text>
            </g>
          ))}
        </g>
      </svg>
      <div className="fed-readout">
        <b>{i18n.t('macro.fyYears', { years: years[index] })}</b>
        {series.map((s, i) => (
          <span key={s.date} className={s.color}>
            {readout[i]}
          </span>
        ))}
      </div>
      <p className="md-note">
        {i18n.t('macro.dotsShowMediansLinesShowThe', {
          some: series.some(s => s.values.some(v => v && 'actual' in v)) && i18n.t('macro.squaresShowActuals'),
        })}
      </p>
    </div>
  )
}

function OutlookTable({
  releases,
  year,
  metric,
  history,
}: {
  releases: Edition[]
  year: string
  metric: BojMeasure
  history: boolean
}) {
  const i18n = useMessages()
  if (history)
    return (
      <table className="fed-table fed-rates boj-forecasts">
        <caption className="sr-only">
          {i18n.t('macro.forFyByOutlook', { label: i18n.t(`macro.bojMeasures.${metric}`), year })}
        </caption>
        <thead>
          <tr>
            <th scope="col">{i18n.t('macro.outlook')}</th>
            <th scope="col">{i18n.t('macro.fyYear', { year })}</th>
            <th scope="col">{i18n.t('macro.change')}</th>
          </tr>
        </thead>
        <tbody>
          {releases.map((r, i) => {
            const value = r.horizons[year]?.[metric]
            return (
              <tr key={r.publishedAt}>
                <th scope="row">
                  <Source url={r.sourceUrl}>{i18n.dateLabel(r.publishedAt, true)}</Source>
                </th>
                <td className="md-mono">
                  {label(i18n, value)}
                  <small>{band(i18n, value)}</small>
                </td>
                <td className="md-mono">{change(i18n, releases[i - 1]?.horizons[year]?.[metric], value) ?? '—'}</td>
              </tr>
            )
          })}
        </tbody>
      </table>
    )
  return (
    <table className="fed-table ecb-baselines boj-forecasts">
      <caption className="sr-only">{i18n.t('macro.bojMediansAndMajorityRangesFor', { year })}</caption>
      <thead>
        <tr>
          <th scope="col">{i18n.t('macro.fyYear', { year })}</th>
          {releases.map(r => (
            <th scope="col" key={r.publishedAt}>
              {i18n.dateLabel(r.publishedAt, true)}
            </th>
          ))}
        </tr>
      </thead>
      <tbody>
        {measures.map(id => (
          <tr key={id} data-selected={metric === id}>
            <th scope="row">{i18n.t(`macro.bojMeasures.${id}`)}</th>
            {releases.map((r, i) => {
              const value = r.horizons[year]?.[id]
              const delta = change(i18n, releases[i - 1]?.horizons[year]?.[id], value)
              return (
                <td key={r.publishedAt} className="md-mono">
                  {label(i18n, value)}
                  <small>{band(i18n, value)}</small>
                  {delta && <small>{delta}</small>}
                </td>
              )
            })}
          </tr>
        ))}
      </tbody>
    </table>
  )
}

export function BojOutlook({ releases, history }: { releases: Edition[]; history: boolean }) {
  const i18n = useMessages()
  const [params, setParams] = useSearchParams()
  const years = [...new Set(releases.flatMap(r => Object.keys(r.horizons)))].sort()
  const latest = releases.reduce((date, r) => (r.publishedAt > date ? r.publishedAt : date), releases[0].publishedAt)
  const year = years.find(y => y === params.get('year')) ?? latest.slice(0, 4)
  const metric = measures.find(m => m === params.get('metric')) ?? 'cpi'
  return (
    <>
      <div className="md-between report-history-options">
        <h3>{i18n.t('macro.outlookForGrowthAndPrices')}</h3>
        <div className="ecb-options">
          <Choice
            label={i18n.t('macro.projectionMeasure')}
            value={metric}
            onChange={value => {
              setParams(changeParams(params, { metric: value }), { replace: true })
            }}
          >
            {measures.map(id => (
              <option key={id} value={id}>
                {i18n.t(`macro.bojMeasures.${id}`)}
              </option>
            ))}
          </Choice>
          <Choice
            label={i18n.t('macro.projectionYear')}
            value={year}
            onChange={value => {
              setParams(changeParams(params, { year: value }), { replace: true })
            }}
          >
            {years.map(y => (
              <option key={y} value={y}>
                {i18n.t('macro.fyValue', { value: y })}
              </option>
            ))}
          </Choice>
        </div>
      </div>
      <p className="md-note">{i18n.t('macro.yearOverYearChangeForFiscal')}</p>
      <div className="ecb-forecast">
        <OutlookChart key={year + metric} releases={releases} years={years} year={year} metric={metric} />
        <div>
          <OutlookTable releases={releases} history={history} year={year} metric={metric} />
          <ul className="ecb-rounds">
            {releases.map(r => (
              <li key={r.publishedAt}>
                <Source url={r.sourceUrl + '#page=' + String(r.tablePage)}>
                  {i18n.t('macro.bankSViewP', {
                    dateLabel: i18n.dateLabel(r.publishedAt, true),
                    tablePage: r.tablePage,
                  })}
                </Source>
                <span>
                  {i18n.t('macro.growthRiskPriceRisk', {
                    growthRisk: i18n.t(`macro.bojRisk.${r.growthRisk}`),
                    priceRisk: i18n.t(`macro.bojRisk.${r.priceRisk}`),
                  })}
                </span>
                {r.fullReport && (
                  <Source url={r.fullReport.sourceUrl}>
                    {i18n.t('macro.fullReport', { dateLabel: i18n.dateLabel(r.fullReport.publishedAt, true) })}
                  </Source>
                )}
              </li>
            ))}
          </ul>
        </div>
      </div>
    </>
  )
}
