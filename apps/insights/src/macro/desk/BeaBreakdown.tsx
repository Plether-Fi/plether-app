import { Link, useSearchParams } from 'react-router-dom'
import {
  beaWorkbooks, estimates, estimateNames, isBeaReport, monthlyMeasures, quarterlyMeasures,
  type BeaReport, type JointRelease,
} from '../bea'
import { formatReferencePeriod } from '../math'
import { formatUtc } from '../../utils/format'
import type { MacroSeriesReleaseRow } from '../types'
import { MonthlyHistory } from './MonthlyHistory'
import { beaLabel, beaRows, gdpViews, pceHistory, pceViews, type BeaView } from './beaRows'
import { Choice, Segments } from './Controls'
import { dateLabel } from './format'
import { flatten, reportNumber } from './reportRows'
import { MeasureTable, ValueCell } from './ReportTable'
import { changeParams } from './selection'
import { Source } from './StatementComparison'

interface Edition { report: BeaReport; companion?: JointRelease }
const keyOf = (view: BeaView) => view === 'Growth & prices' ? 'growth' : view.toLowerCase()

function Sources({ report: r, companion }: Edition) {
  const prior = r.kind === 'gdp' ? r.previousEstimate : r.previousRelease
  return (
    <div>
      <p>{beaLabel(r)} · Published {formatUtc(r.publishedAt)} · Verified {formatUtc(r.verifiedAt)}</p>
      <div className="report-citations">
        <Source url={r.sourceUrl}>BEA release</Source>
        {prior && <Source url={prior.sourceUrl}>Prior edition · {dateLabel(prior.publishedAt, true)}</Source>}
        {beaWorkbooks(r, companion).map(({ label, url }) => <Source key={url} url={url}>{label} · XLSX</Source>)}
      </div>
    </div>
  )
}

function Estimates({ releases, metric }: { releases: MacroSeriesReleaseRow[]; metric: string }) {
  const key = Object.keys(quarterlyMeasures).find(k => k === metric) as keyof typeof quarterlyMeasures | undefined ?? 'headline'
  const periods = [...new Set(releases.map(row => row.referencePeriod))].reverse()
  return <>
    <table className="report-table report-revisions">
      <caption className="sr-only">{quarterlyMeasures[key]} by quarter and estimate</caption>
      <thead><tr><th scope="col">Quarter</th>{estimates.map(id => <th scope="col" key={id}>{estimateNames[id]}</th>)}</tr></thead>
      <tbody>{periods.map(period => (
        <tr key={period} data-depth="0">
          <th scope="row">{formatReferencePeriod(period)}</th>
          {estimates.map(id => {
            const row = releases.find(r => r.referencePeriod === period && r.gdpEstimate === id)
            const r = row?.context?.report
            return <td key={id}>{row && r?.kind === 'gdp' ?
              <Link className="md-link" to={'/macro/' + row.slug + '?breakdown=revisions'}
                aria-label={beaLabel(r) + ' · ' + reportNumber(r[key], 'rate')}>{reportNumber(r[key], 'rate')}</Link> : '—'}</td>
          })}
        </tr>
      ))}</tbody>
    </table>
    <p className="report-explainer">Annualized quarter-on-quarter growth. Select a figure for the release that announced it.
      A dash marks an unavailable or filtered estimate.</p>
  </>
}

function PceRevisions({ releases, editions, metric }: {
  releases: MacroSeriesReleaseRow[]
  editions: MacroSeriesReleaseRow[]
  metric: string
}) {
  const key = Object.keys(monthlyMeasures).find(k => k === metric) as keyof typeof monthlyMeasures | undefined ?? 'headline'
  const rows = releases.slice().reverse().map(release => ({ release, prints: pceHistory(release, editions, key) }))
  const initial = key === 'headline' || key === 'core' ? 'prices&metric=rate' : 'households'
  return <>
    <MonthlyHistory rows={rows} id={key} agency="BEA" label={monthlyMeasures[key]} initial={initial} />
    <p className="report-explainer">Open a month to see the figures published in up to three later editions,
      including those outside the filter. A dash means no later figure is available in this archive.</p>
  </>
}

function History({ releases, view, metric }: { releases: MacroSeriesReleaseRow[]; view: BeaView; metric: string }) {
  const [params, setParams] = useSearchParams()
  const entries = releases.slice().reverse().map(row => {
    const r = row.context?.report
    return { row, rows: isBeaReport(r) ? flatten(beaRows(r, view, metric)) : [] }
  })
  const options = entries.find(entry => entry.rows.length)?.rows
  const selected = options?.find(r => r.id === params.get('history')) ?? options?.at(0)
  if (!selected || !options) return null
  const data = entries.map(({ row, rows }) => ({ row, field: rows.find(r => r.id === selected.id) }))
  const scale = Math.max(1, ...data.map(({ field }) => typeof field?.value === 'number' ? Math.abs(field.value) : 0))
  const query = new URLSearchParams({ breakdown: keyOf(view), metric })
  return <>
    <div className="md-between report-history-options">
      <Choice label="Historical measure" value={selected.id} onChange={history => {
        setParams(changeParams(params, { history }), { replace: true })
      }}>
        {options.map(r => <option key={r.id} value={r.id}>{r.label}</option>)}
      </Choice>
      <span className="md-label">{data.filter(d => typeof d.field?.value === 'number').length} of {data.length} releases</span>
    </div>
    <table className="report-table report-history">
      <caption className="sr-only">{selected.label} by release</caption>
      <thead><tr><th scope="col">Release</th><th scope="col">Headline</th><th scope="col">{selected.label}</th></tr></thead>
      <tbody>{data.map(({ row, field }) => (
        <tr key={row.slug} data-depth="0">
          <th scope="row"><Link className="md-link" to={'/macro/' + row.slug + '?' + query.toString()}>
            {formatReferencePeriod(row.referencePeriod, 'short')}{row.gdpEstimate && ' · ' + estimateNames[row.gdpEstimate]}
          </Link></th>
          <td>{row.firstActualText ?? '—'}</td>
          {field ? <ValueCell row={{ ...field, bar: true }} scale={scale} /> : <td>—</td>}
        </tr>
      ))}</tbody>
    </table>
    <p className="report-explainer">Select a release to see its original sources. Each row uses only that edition.</p>
  </>
}

export function BeaBreakdown({ editions, history, monthlyEditions }: {
  editions: Edition[]
  history?: MacroSeriesReleaseRow[]
  monthlyEditions?: MacroSeriesReleaseRow[]
}) {
  const [params, setParams] = useSearchParams()
  if (!editions.length) return null
  const first = editions[0].report
  const second = !history && editions[1]?.report
  const gdp = first.kind === 'gdp'
  const views: readonly BeaView[] = gdp ? gdpViews : pceViews
  const view = views.find(v => keyOf(v) === params.get('breakdown')) ?? views[0]
  const revisions = view === 'Revisions'
  const measures = gdp ? quarterlyMeasures : monthlyMeasures
  const metric = revisions ? Object.keys(measures).find(k => k === params.get('metric')) ?? 'headline' :
    view === 'Prices' && params.get('metric') === 'rate' ? 'rate' : 'effect'
  const choose = (v: BeaView, field: string | null = null) => {
    setParams(changeParams(params, { breakdown: keyOf(v), metric: field, history: history ? 'all' : null }), { replace: true })
  }
  const advance = !history && !second && first.kind === 'gdp' && first.estimate === 'advance'
  return (
    <div className="report-detail">
      <div className="md-between report-controls">
        <Segments label="Report breakdown" options={views} value={view} onChange={v => { choose(v) }} />
        {view === 'Prices' && <Segments label="PCE measure" options={['Effect', 'Rate']}
          value={metric === 'rate' ? 'Rate' : 'Effect'} onChange={v => { choose(view, v.toLowerCase()) }} />}
        {revisions && (!gdp || history) && <Choice label="Revision measure" value={metric} onChange={v => { choose(view, v) }}>
          {Object.entries(measures).map(([id, name]) => <option value={id} key={id}>{name}</option>)}
        </Choice>}
      </div>
      <p className="report-explainer">
        {revisions ? gdp ? 'Each revision compares estimates for the same quarter. An advance estimate has no prior estimate.' :
          'Changes to the preceding three months since the previous edition. The saving rate is a share of disposable income.' :
          view === 'Prices' ? (metric === 'rate' ? 'Each category’s monthly price change.' :
            'Contributions to monthly PCE inflation in percentage points (pp). Goods and services sum to the headline before rounding.') :
          view === 'Spending' ? 'Monthly changes in inflation-adjusted consumer spending by category.' :
          view === 'Households' ? 'Monthly changes. The saving rate is a share of disposable income.' :
          view === 'Growth & prices' ? 'Annualized quarterly rates. Private demand combines consumer spending and private fixed investment.' :
            'Contributions to annualized real GDP growth in percentage points (pp). Imports already carry their subtraction sign. Totals can differ slightly due to rounding.'}
        {(view === 'Prices' || view === 'Spending') && ' Energy, housing and services excluding both are overlapping detail.'}
        {revisions && gdp && !history && ' Changes in sector contributions are in percentage points.'}
      </p>
      {history ? (gdp && revisions ? <Estimates releases={history} metric={metric} /> :
        revisions && monthlyEditions ? <PceRevisions releases={history} editions={monthlyEditions} metric={metric} /> :
          <History releases={history} view={view} metric={metric} />) :
        !(advance && revisions) && <MeasureTable key={view} view={view} revisions={revisions} estimate={gdp}
          initial={gdp ? ['consumption', 'investment', 'trade'] : ['goods', 'services']}
          first={beaLabel(first)} data={beaRows(first, view, metric)}
          second={second ? beaLabel(second) : undefined} other={second ? beaRows(second, view, metric) : undefined} />}
      {!history && <div className="report-context">
        {editions.map(e => <Sources key={e.report.publishedAt} {...e} />)}
      </div>}
    </div>
  )
}
