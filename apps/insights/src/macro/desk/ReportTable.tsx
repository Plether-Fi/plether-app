import { useState } from 'react'
import { Link, useSearchParams } from 'react-router-dom'
import { formatReferencePeriod } from '../math'
import { revisionSeries, type RevisionId } from '../ppi'
import type { MacroSeriesReleaseRow } from '../types'
import { Choice } from './Controls'
import { MonthlyHistory } from './MonthlyHistory'
import { ppiHistory } from './ppiRows'
import { flatten, mainRows, reportFacts, reportNumber, reportRows, revisionText, type ReportField, type ReportData, type ReportRow, type ReportView } from './reportRows'
import { changeParams } from './selection'

export function EffectBar({ value, scale }: { value: number; scale: number }) {
  // The text is the accessible readout. Both dates share one zero and one scale.
  return <span className="report-bar" aria-hidden="true">
    {value !== 0 && <i style={{ width: String(Math.abs(value) / scale * 50) + '%', [value < 0 ? 'right' : 'left']: '50%' }} />}
  </span>
}

export function ValueCell({ row, scale }: { row: ReportRow; scale: number }) {
  return (
    <td>
      <span className="report-number">
        {row.bar && typeof row.value === 'number' && <EffectBar value={row.value} scale={scale} />}
        <span>
          {(row.detail ?? row.adjustment) && <small>{row.detail ?? row.adjustment}</small>}
          {row.value === 'first_published' ? 'First' : reportNumber(row.value, row.unit)}
        </span>
      </span>
      {row.revision && <small className="report-vintage">
        <span>{formatReferencePeriod(row.revision.period, 'short')}</span>{' '}<span>{revisionText(row.revision)}</span>
      </small>}
    </td>
  )
}

function historyRows(report: ReportData, view: ReportView, field: ReportField) {
  const rows = flatten(reportRows(report, view, field))
  if (report.kind === 'nfp' && view === 'Industries') {
    // Include the two private subtotals. Government is already a top-level row.
    return [reportFacts(report)[0], ...mainRows(report).slice(0, 2), ...rows]
  }
  return rows
}

export function ReportHistory({ report, releases, view, field, viewKey, ppiEditions }: {
  report: ReportData
  releases: MacroSeriesReleaseRow[]
  view: ReportView
  field: ReportField
  viewKey: string
  ppiEditions?: MacroSeriesReleaseRow[]
}) {
  const [params, setParams] = useSearchParams()
  const options = historyRows(report, view, field)
  const selection = options.find(row => row.id === params.get('history'))
  const revisions = report.kind === 'ppi' && view === 'Revisions' && ppiEditions
  const ordered = releases.slice().reverse()
  const chooser = (
    <Choice label="Historical measure" value={selection?.id ?? (revisions ? 'all' : options[0].id)} onChange={id => {
      setParams(changeParams(params, { history: id }), { replace: true })
    }}>
      {revisions && <option value="all">First to latest</option>}
      {options.map(row => <option key={row.id} value={row.id}>{row.label}</option>)}
    </Choice>
  )
  if (revisions && !selection) {
    const id = field as RevisionId
    const rows = ordered.map(release => ({ release, prints: ppiHistory(release, revisions, id) }))
    return <>
      <div className="md-between report-history-options">
        {chooser}
        <span className="md-label" aria-live="polite">{rows.filter(row => row.prints.length > 1).length} of {rows.length} months with a later estimate</span>
      </div>
      <MonthlyHistory rows={rows} id={id.toLowerCase()} label={revisionSeries[id][1]} agency="BLS" initial="final-demand" />
      <p className="report-explainer">Open a month to see each publication and its change from the preceding edition.
        Latest uses all later reports in the archive, including dates outside the filter. A dash means no later estimate is available.</p>
    </>
  }
  const selected = selection ?? options[0]
  const linkQuery = new URLSearchParams({ breakdown: view === 'Trend' ? 'components' : viewKey })
  if (report.kind === 'ppi') linkQuery.set('metric', field.toLowerCase())
  const observations = ordered.map(release => {
    const source = release.context?.report
    const row = source?.kind === report.kind ? historyRows({ ...source, jobsDay: release.context?.jobsDay, indexes: report.indexes }, view, field)
      .find(row => row.id === selected.id && row.unit === selected.unit) : undefined
    return { release, row }
  })
  const scale = Math.max(1, ...observations.map(({ row }) => typeof row?.value === 'number' ? Math.abs(row.value) : 0))
  const count = observations.filter(({ row }) => typeof row?.value === 'number').length
  return (
    <>
      <div className="md-between report-history-options">
        {chooser}
        <span className="md-label" aria-live="polite">{count} of {observations.length} months {view === 'Trend' ? 'available' :
          selected.revision ? 'comparable' : 'reported'}</span>
      </div>
      <table className="report-table report-history">
        <caption className="sr-only">{selected.label} by report month</caption>
        <thead>
          <tr>
            <th scope="col">Month</th>
            <th scope="col">{report.kind.toUpperCase()}{report.kind === 'ppi' && ' · m/m'}</th>
            <th scope="col">{selected.label}{selected.price && ' · ' + field}</th>
          </tr>
        </thead>
        <tbody>
          {observations.map(({ release, row }) => (
            <tr key={release.slug} data-depth="0">
              <th scope="row">
                <Link className="md-link" to={'/macro/' + release.slug + '?' + linkQuery.toString()}>
                  {formatReferencePeriod(release.referencePeriod, 'short')}
                </Link>
              </th>
              <td>{release.firstActualText ?? '—'}</td>
              {row ? <ValueCell row={{ ...row, bar: true }} scale={scale} /> : <td>—</td>}
            </tr>
          ))}
        </tbody>
      </table>
      {revisions && <p className="report-explainer">Each row shows the revision announced in that report month. Select a month for the two dated BLS tables.</p>}
      {observations.some(({ row }) => row?.value === 'not_stated') && <p className="report-explainer">— BLS gave the hourly change in cents only.</p>}
      {observations.some(({ row }) => row?.value === 'missing_base') && <p className="report-explainer">— The prior year’s base month is missing.</p>}
      {view !== 'Trend' && observations.some(({ row }) => row?.value === 'unavailable') &&
        <p className="report-explainer">— No figure was available in the original release.</p>}
    </>
  )
}

export function ReportTable({ report, compare, view, field }: {
  report: ReportData
  compare?: ReportData
  view: ReportView
  field: ReportField
}) {
  return <MeasureTable view={view} initial={view === 'Components' ? ['energy', 'core', 'services'] :
    view === 'Final demand' ? ['goods', 'services'] : view === 'Products' ? ['energy', 'trade'] : []}
    first={formatReferencePeriod(report.referencePeriod, 'short')} data={reportRows(report, view, field)}
    second={compare && formatReferencePeriod(compare.referencePeriod, 'short')}
    other={compare && reportRows(compare, view, field)} revisions={report.kind === 'ppi' && view === 'Revisions'}
    sort={view === 'Industries' || view === 'Spending'} />
}

export function MeasureTable({ data, first, second, other = [], view, initial, revisions, sort, estimate }: {
  data: ReportRow[]
  first: string
  second?: string
  other?: ReportRow[]
  view: string
  initial?: string[]
  revisions?: boolean
  sort?: boolean
  estimate?: boolean
}) {
  const [expanded, setExpanded] = useState(() => new Set(initial))
  const compare = !!second
  const singleRevision = revisions && !compare
  const byId = new Map(flatten(other).map(row => [row.id, row]))
  // PPI may have older changes from the annual seasonal adjustment.
  const rows = data.filter((row, i) =>
    !revisions || estimate === true || i < 4 || row.value !== 0 || (byId.get(row.id)?.value ?? 0) !== 0)
  const size = (n: ReportRow['value'] | undefined) => typeof n === 'number' ? Math.abs(n) : 0
  const magnitude = (row: ReportRow) => Math.max(size(row.value), size(byId.get(row.id)?.value))
  if (sort) rows.sort((a, b) => magnitude(b) - magnitude(a))
  const all = flatten(rows)
  const parents = all.filter(row => row.children).map(row => row.id)
  const showAll = parents.every(key => expanded.has(key))
  const visible = flatten(rows, expanded)
  const scale = Math.max(1, ...all.filter(row => row.bar).map(magnitude))
  const singlePrice = !compare && !!rows[0].price
  const toggle = (id: string) => {
    const next = new Set(expanded)
    if (next.has(id)) next.delete(id)
    else next.add(id)
    setExpanded(next)
  }
  return (
    <table className={'report-table' + (compare ? ' report-pair' : singlePrice ? ' report-price' : singleRevision ? ' report-revisions' : '')}>
      <caption className="sr-only">{view} · {first}{compare && ' and ' + second}</caption>
      <thead>
        <tr>
          <th scope="col">
            {parents.length ? (
              <>
                <span className="sr-only">{view}</span>
                <button type="button" className="md-link" onClick={() => { setExpanded(new Set(showAll ? [] : parents)) }}>
                  {showAll ? 'Collapse all' : 'Expand all'}
                </button>
              </>
            ) : revisions && !estimate ? singleRevision ? 'Month' : 'Earlier month' : view === 'Spending' ? 'Category' : 'Measure'}
          </th>
          {singlePrice && <><th className="report-weight" scope="col">Prior weight</th><th scope="col">m/m</th></>}
          {singleRevision && <><th scope="col">Previous</th><th scope="col">Now</th></>}
          <th scope="col">{compare ? first : singlePrice ? 'Effect' : singleRevision ? 'Revision' : 'Value'}</th>
          {compare && <><th scope="col">{second}</th><th scope="col" title="Second release minus first">B − A</th></>}
        </tr>
      </thead>
      <tbody>
        {visible.map(item => {
          const second = byId.get(item.id)
          const difference = second?.unit === item.unit && item.adjustment === second.adjustment &&
            typeof item.value === 'number' && typeof second.value === 'number'
            ? second.value - item.value : null
          return (
            <tr key={item.id} data-depth={item.depth} data-measure={item.id}>
              <th scope="row">
                {item.children ? (
                  <button type="button" aria-expanded={expanded.has(item.id)} onClick={() => { toggle(item.id) }}>
                    <i className="md-chevron" />{item.label}
                  </button>
                ) : <span>{singleRevision && !estimate && item.revision ? formatReferencePeriod(item.revision.period, 'short') : item.label}</span>}
                {singlePrice && item.price && <small>Weight {reportNumber(item.price.weight, 'weight')}</small>}
              </th>
              {singlePrice && item.price && (
                <>
                  <td className="report-weight">{reportNumber(item.price.weight, 'weight')}</td>
                  <td>{reportNumber(item.price.monthly, 'rate')}</td>
                </>
              )}
              {singleRevision && (item.revision ? <>
                <td>{item.revision.was === null ? '—' : reportNumber(item.revision.was, item.revision.unit ?? 'rate')}</td>
                <td>{reportNumber(item.revision.now, item.revision.unit ?? 'rate')}</td>
              </> : <><td>—</td><td>—</td></>)}
              <ValueCell row={singleRevision ? { ...item, revision: undefined } : item} scale={scale} />
              {compare && <>
                {second ? <ValueCell row={second} scale={scale} /> : <td>—</td>}
                <td>{difference == null ? '—' : reportNumber(difference, item.unit, true)}</td>
              </>}
            </tr>
          )
        })}
      </tbody>
    </table>
  )
}
