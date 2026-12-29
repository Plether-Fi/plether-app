import { useSearchParams } from 'react-router-dom'
import { outlookMeasures, type EconomicMeasure, type OutlookMeasure, type SepHorizon, type SepRelease } from '../fomc'
import { Choice, Segments } from './Controls'
import { dotLevel } from './fedFormat'
import { forecastChange, forecastRate } from './policyFormat'
import { dateLabel } from './format'
import { changeParams } from './selection'
import { RatePath, SepDotPlot } from './SepDotPlot'

const measures = Object.keys(outlookMeasures) as OutlookMeasure[]
const economic = measures.filter(m => m !== 'funds')
const yearName = (year: string) => year === 'longer' ? 'Longer run' : year
const interval = (low: number, high: number) => ((low / 10).toFixed(1) + '–' + (high / 10).toFixed(1)).replaceAll('-', '−')

interface Edition {
  label: string
  horizon?: SepHorizon
  color: string
}

function ProjectionBands({ editions, metrics, history, byYear = false }: {
  editions: Edition[]
  metrics: OutlookMeasure[]
  history: boolean
  byYear?: boolean
}) {
  return (
    <table className="fed-table fed-bands">
      <caption className="sr-only">Summary of Economic Projections · Table 1</caption>
      <thead><tr>
        <th scope="col">{byYear ? 'Horizon' : 'Release'}</th><th scope="col">Median</th><th scope="col">Central tendency</th><th scope="col">Full range</th>
      </tr></thead>
      {metrics.map(m => (
        <tbody key={m}>
          <tr><th colSpan={4} scope="rowgroup">{outlookMeasures[m]} · %</th></tr>
          {editions.map(({ horizon, label, color }, i) => {
            const band = horizon?.[m]
            const prior = editions[i - 1]?.horizon?.[m]
            return (
              <tr key={label}>
                <th scope="row"><span className={horizon ? color : ''}>{label}</span></th>
                {band ? <>
                  <td className="md-mono">{forecastRate(band[0])}
                    {!byYear && i > 0 && prior && <small>{forecastChange(prior[0], band[0])}</small>}</td>
                  <td className="md-mono">{interval(band[1], band[2])}</td>
                  <td className="md-mono">{interval(band[3], band[4])}</td>
                </> : <td colSpan={3}>No projection</td>}
              </tr>
            )
          })}
        </tbody>
      ))}
      <tfoot><tr><td colSpan={4}>Central tendency excludes the three highest and three lowest forecasts.
        {!byYear && editions.length > 1 && (history ? ' Changes compare medians with the previous selected SEP.' :
          ' Changes are the second median minus the first, in percentage points (pp).')}</td></tr></tfoot>
    </table>
  )
}

function DistributionTable({ editions, measure }: { editions: Edition[]; measure: OutlookMeasure }) {
  const columns = editions.map(({ label, horizon, color }) => {
    const rows = measure === 'funds' ? horizon?.dots : horizon?.distribution[measure]
    return { label, color, values: rows && new Map(rows) }
  })
  const bins = [...new Set(columns.flatMap(({ values }) => values ? [...values.keys()] : []))].sort((a, b) => b - a)
  const rates = measure === 'funds'
  return (
    <div className="fed-counts">
      <table className="fed-table">
        <caption className="sr-only">{outlookMeasures[measure]} · Participant counts</caption>
        <thead><tr>
          <th scope="col">{rates ? 'Midpoint' : 'Range · %'}</th>
          {columns.map(col => <th key={col.label} scope="col">
            <span className={col.values ? col.color : ''}>{col.label}</span>
          </th>)}
        </tr></thead>
        <tbody>
          {bins.map(bin => <tr key={bin}>
            <th scope="row" className="md-mono">{rates ? dotLevel(bin) : interval(bin, bin + 1)}</th>
            {columns.map(col => <td key={col.label} className="md-mono">{col.values ? col.values.get(bin) ?? 0 : '—'}</td>)}
          </tr>)}
        </tbody>
        <tfoot><tr><th scope="row">Total</th>
          {columns.map(col => <td key={col.label} className="md-mono">
            {col.values ? [...col.values.values()].reduce((a, b) => a + b, 0) : '—'}
          </td>)}
        </tr></tfoot>
      </table>
    </div>
  )
}

export function SepComparison({ releases, dots, history }: { releases: SepRelease[]; dots: boolean; history: boolean }) {
  const [params, setParams] = useSearchParams()
  const years = [...new Set(releases.flatMap(r => Object.keys(r.horizons)))].sort()
  const latest = releases.map(r => r.publishedAt).sort().at(-1) ?? ''
  const defaultYear = Number(latest.slice(0, 4)) + (latest.slice(5, 7) === '12' ? 1 : 0)
  const year = years.find(y => y === params.get('year')) ?? String(defaultYear)
  const byYear = dots && params.get('plot') === 'path'
  const selected = releases.find(r => r.publishedAt.slice(0, 10) === params.get('sep')) ??
    releases.find(r => r.publishedAt === latest) ?? releases[0]
  const colorAt = (index: number) => 'fed-series-' + String(index % 4)
  const color = colorAt(releases.indexOf(selected))
  const choices = economic.filter(id => id !== 'core' || year !== 'longer')
  const measure: EconomicMeasure = choices.find(id => id === params.get('metric')) ?? 'gdp'
  const editions: Edition[] = byYear ? Object.entries(selected.horizons).map(([key, horizon]) => ({
    label: yearName(key), horizon, color,
  })) : releases.map(({ publishedAt, horizons }, index) => ({
    label: dateLabel(publishedAt, true), horizon: horizons[year], color: colorAt(index),
  }))
  const missing = editions.filter(e => !e.horizon)
  const panels = editions.flatMap(e => e.horizon ? [{ ...e, horizon: e.horizon }] : [])
  return (
    <>
      <div className="md-between report-history-options">
        <h3>{dots ? byYear ? 'Fed funds rate path' : year === 'longer' ? 'Longer-run Fed funds rate' : 'Year-end Fed funds midpoint' : 'Economic projections'}</h3>
        {dots && <Segments label="Dot plot view" options={['Same year', 'All years']} value={byYear ? 'All years' : 'Same year'}
          onChange={value => {
            setParams(changeParams(params, { plot: value === 'All years' ? 'path' : null }), { replace: true })
          }} />}
        {byYear ? <Choice label="Projection release" value={selected.publishedAt.slice(0, 10)}
          onChange={value => { setParams(changeParams(params, { sep: value }), { replace: true }) }}>
          {releases.map(r => <option key={r.publishedAt} value={r.publishedAt.slice(0, 10)}>{dateLabel(r.publishedAt, true)}</option>)}
        </Choice> : <Choice label="Projection horizon" value={year}
          onChange={value => { setParams(changeParams(params, { year: value }), { replace: true }) }}>
          {years.map(y => <option key={y} value={y}>{yearName(y)}</option>)}
        </Choice>}
      </div>
      {missing.map(e => <p key={e.label} className="md-note">
        The {e.label} SEP has no {yearName(year).toLowerCase()} projections. A dash means unavailable.
      </p>)}
      {dots ? (
        <>
          <p className="md-note">Each dot represents one participant, including nonvoters. The Fed publishes the median rounded to one decimal.
            These estimates are individual judgments, separate from policy votes.</p>
          <div className={'fed-distribution' + (byYear ? ' fed-path' : '')}>
            {byYear ? <RatePath key={selected.publishedAt} release={selected} color={color} year={year} />
              : <SepDotPlot panels={panels} year={yearName(year)} />}
            <DistributionTable editions={editions} measure="funds" />
            <ProjectionBands editions={editions} metrics={['funds']} history={history} byYear={byYear} />
          </div>
        </>
      ) : (
        <>
          <p className="md-note">{year === 'longer' ? 'The Fed does not publish longer-run core PCE projections.' :
            'GDP growth and inflation compare fourth quarters. Unemployment is a fourth-quarter average. Rates are year-end midpoints.'}</p>
          <ProjectionBands editions={editions} metrics={['funds', ...choices]} history={history} />
          <div className="md-between report-history-options">
            <h3>Participants by forecast range</h3>
            <Choice label="Projection distribution" value={measure}
              onChange={value => { setParams(changeParams(params, { metric: value }), { replace: true }) }}>
              {choices.map(id => <option key={id} value={id}>{outlookMeasures[id]}</option>)}
            </Choice>
          </div>
          <DistributionTable editions={editions} measure={measure} />
        </>
      )}
      <div className="fed-sources">
        <span>Summary of Economic Projections (SEP)</span>
        {releases.map((r, i) => (!byYear || r === selected) && <a key={r.publishedAt} className={'md-link ' + (byYear || editions[i].horizon ? colorAt(i) : '')}
          href={r.sourceUrl} target="_blank" rel="noopener noreferrer">{dateLabel(r.publishedAt, true)} ↗</a>)}
      </div>
    </>
  )
}
