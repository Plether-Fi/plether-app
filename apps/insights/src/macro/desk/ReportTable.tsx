import { type Messages, useMessages } from '../../i18n/macro'
import { useState } from 'react'
import { Link, useSearchParams } from 'react-router-dom'
import type { RevisionId } from '../ppi'
import type { MacroSeriesReleaseRow } from '../types'
import type { BeaView } from './beaRows'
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
  const i18n = useMessages()
  return (
    <td>
      <span className="report-number">
        {row.bar && typeof row.value === 'number' && <EffectBar value={row.value} scale={scale} />}
        <span>
          {(row.detail ?? row.adjustment) && <small>{row.detail ?? row.adjustment}</small>}
          {row.value === 'first_published' ? i18n.t('macro.first2') : reportNumber(row.value, row.unit, undefined, i18n)}
        </span>
      </span>
      {row.revision && <small className="report-vintage">
        <span>{i18n.period(row.revision.period, 'short')}</span>{' '}<span>{revisionText(row.revision, i18n)}</span>
      </small>}
    </td>
  )
}

function historyRows(i18n: Messages, report: ReportData, view: ReportView, field: ReportField) {
  const rows = flatten(reportRows(report, view, field, i18n))
  if (report.kind === 'nfp' && view === 'industries') {
    // Include the two private subtotals. Government is already a top-level row.
    return [reportFacts(report, i18n)[0], ...mainRows(report, i18n).slice(0, 2), ...rows]
  }
  return rows
}

export function ReportHistory({
  report,
  releases,
  view,
  field,
  ppiEditions,
}: {
  report: ReportData
  releases: MacroSeriesReleaseRow[]
  view: ReportView
  field: ReportField
  ppiEditions?: MacroSeriesReleaseRow[]
}) {
  const i18n = useMessages()
  const [params, setParams] = useSearchParams()
  const options = historyRows(i18n, report, view, field)
  const selection = options.find(row => row.id === params.get('history'))
  const revisions = report.kind === 'ppi' && view === 'revisions' && ppiEditions
  const ordered = releases.slice().reverse()
  const chooser = (
    <Choice
      label={i18n.t('macro.historicalMeasure')}
      value={selection?.id ?? (revisions ? 'all' : options[0].id)}
      onChange={id => {
        setParams(changeParams(params, { history: id }), { replace: true })
      }}
    >
      {revisions && <option value="all">{i18n.t('macro.firstToLatest')}</option>}
      {options.map(row => (
        <option key={row.id} value={row.id}>
          {row.label}
        </option>
      ))}
    </Choice>
  )
  if (revisions && !selection) {
    const id = field as RevisionId
    const rows = ordered.map(release => ({ release, prints: ppiHistory(release, revisions, id) }))
    return (
      <>
        <div className="md-between report-history-options">
          {chooser}
          <span className="md-label" aria-live="polite">
            {i18n.t('macro.ofMonthsWithALaterEstimate', {
              count: i18n.number(rows.filter(row => row.prints.length > 1).length),
              total: i18n.number(rows.length),
            })}
          </span>
        </div>
        <MonthlyHistory rows={rows} id={id.toLowerCase()} label={i18n.t(`macro.demand.${id}`)} agency="BLS" initial="final-demand" />
        <p className="report-explainer">{i18n.t('macro.openAMonthToSeeEach')}</p>
      </>
    )
  }
  const selected = selection ?? options[0]
  const linkQuery = new URLSearchParams({ breakdown: view === 'trend' ? 'components' : view })
  if (report.kind === 'ppi') linkQuery.set('metric', field.toLowerCase())
  const observations = ordered.map(release => {
    const source = release.context?.report
    const row =
      source?.kind === report.kind
        ? historyRows(i18n, { ...source, jobsDay: release.context?.jobsDay, indexes: report.indexes }, view, field).find(
            row => row.id === selected.id && row.unit === selected.unit,
          )
        : undefined
    return { release, row }
  })
  const scale = Math.max(1, ...observations.map(({ row }) => (typeof row?.value === 'number' ? Math.abs(row.value) : 0)))
  const count = observations.filter(({ row }) => typeof row?.value === 'number').length
  return (
    <>
      <div className="md-between report-history-options">
        {chooser}
        <span className="md-label" aria-live="polite">
          {i18n.t('macro.ofMonths', {
            count: i18n.number(count),
            total: i18n.number(observations.length),
            state:
              view === 'trend'
                ? i18n.t('macro.available')
                : selected.revision
                  ? i18n.t('macro.comparable')
                  : i18n.t('macro.reported'),
          })}
        </span>
      </div>
      <table className="report-table report-history">
        <caption className="sr-only">{i18n.t('macro.byReportMonth', { label: selected.label })}</caption>
        <thead>
          <tr>
            <th scope="col">{i18n.t('macro.month')}</th>
            <th scope="col">
              {report.kind.toUpperCase()}
              {report.kind === 'ppi' && i18n.t('macro.mM2')}
            </th>
            <th scope="col">
              {selected.label}
              {selected.price && (field === 'effect' || field === 'rate' || field === 'weight') && ' · ' + i18n.option(field)}
            </th>
          </tr>
        </thead>
        <tbody>
          {observations.map(({ release, row }) => (
            <tr key={release.slug} data-depth="0">
              <th scope="row">
                <Link className="md-link" to={'/macro/' + release.slug + '?' + linkQuery.toString()}>
                  {i18n.period(release.referencePeriod, 'short')}
                </Link>
              </th>
              <td>{i18n.releaseValue(release) ?? '—'}</td>
              {row ? <ValueCell row={{ ...row, bar: true }} scale={scale} /> : <td>—</td>}
            </tr>
          ))}
        </tbody>
      </table>
      {revisions && <p className="report-explainer">{i18n.t('macro.eachRowShowsTheRevisionAnnounced')}</p>}
      {observations.some(({ row }) => row?.value === 'not_stated') && (
        <p className="report-explainer">{i18n.t('macro.blsGaveTheHourlyChangeIn')}</p>
      )}
      {observations.some(({ row }) => row?.value === 'missing_base') && (
        <p className="report-explainer">{i18n.t('macro.thePriorYearSBaseMonth')}</p>
      )}
      {view !== 'trend' && observations.some(({ row }) => row?.value === 'unavailable') && (
        <p className="report-explainer">{i18n.t('macro.noFigureWasAvailableInThe')}</p>
      )}
    </>
  )
}

export function ReportTable({
  report,
  compare,
  view,
  field,
}: {
  report: ReportData
  compare?: ReportData
  view: ReportView
  field: ReportField
}) {
  const i18n = useMessages()
  return (
    <MeasureTable
      view={view}
      initial={view === 'components' ? ['energy', 'core', 'services'] :
        view === 'final-demand' ? ['goods', 'services'] : view === 'products' ? ['energy', 'trade'] : []}
      first={i18n.period(report.referencePeriod, 'short')}
      data={reportRows(report, view, field, i18n)}
      second={compare && i18n.period(compare.referencePeriod, 'short')}
      other={compare && reportRows(compare, view, field, i18n)}
      revisions={report.kind === 'ppi' && view === 'revisions'}
      sort={view === 'industries' || view === 'spending'}
    />
  )
}

export function MeasureTable({ data, first, second, other = [], view, initial, revisions, sort, estimate }: {
  data: ReportRow[]
  first: string
  second?: string
  other?: ReportRow[]
  view: ReportView | BeaView
  initial?: string[]
  revisions?: boolean
  sort?: boolean
  estimate?: boolean
}) {
  const i18n = useMessages()
  const [expanded, setExpanded] = useState(() => new Set(initial))
  const compare = !!second
  const singleRevision = revisions && !compare
  const byId = new Map(flatten(other).map(row => [row.id, row]))
  // Keep the normal revision window plus every older change in either
  // vintage, including the annual seasonal adjustment recalculation.
  const rows = data.filter(
    (row, i) => !revisions || estimate === true || i < 4 || row.value !== 0 || (byId.get(row.id)?.value ?? 0) !== 0,
  )
  const size = (n: ReportRow['value'] | undefined) => (typeof n === 'number' ? Math.abs(n) : 0)
  const magnitude = (row: ReportRow) => Math.max(size(row.value), size(byId.get(row.id)?.value))
  if (sort) rows.sort((a, b) => magnitude(b) - magnitude(a))
  const all = flatten(rows)
  const parents = all.filter(row => row.children).map(row => row.id)
  const showAll = parents.every(key => expanded.has(key))
  const visible = flatten(rows, expanded)
  const scale = Math.max(1, ...all.filter(row => row.bar).map(magnitude))
  const singlePrice = !compare && !!rows[0]?.price
  const toggle = (id: string) => {
    const next = new Set(expanded)
    if (next.has(id)) next.delete(id)
    else next.add(id)
    setExpanded(next)
  }
  return (
    <table
      className={
        'report-table' + (compare ? ' report-pair' : singlePrice ? ' report-price' : singleRevision ? ' report-revisions' : '')
      }
    >
      <caption className="sr-only">
        {i18n.option(view)} · {first}
        {compare && i18n.t('macro.andMonth', { month: second })}
      </caption>
      <thead>
        <tr>
          <th scope="col">
            {parents.length ? (
              <>
                <span className="sr-only">{i18n.option(view)}</span>
                <button
                  type="button"
                  className="md-link"
                  onClick={() => {
                    setExpanded(new Set(showAll ? [] : parents))
                  }}
                >
                  {showAll ? i18n.t('macro.collapseAll') : i18n.t('macro.expandAll')}
                </button>
              </>
            ) : revisions && !estimate ? (
              singleRevision ? (
                i18n.t('macro.month')
              ) : (
                i18n.t('macro.earlierMonth')
              )
            ) : view === 'spending' ? (
              i18n.t('macro.category')
            ) : (
              i18n.t('macro.measure')
            )}
          </th>
          {singlePrice && (
            <>
              <th className="report-weight" scope="col">
                {i18n.t('macro.priorWeight')}
              </th>
              <th scope="col">{i18n.t('macro.mM')}</th>
            </>
          )}
          {singleRevision && (
            <>
              <th scope="col">{i18n.t('macro.previous')}</th>
              <th scope="col">{i18n.t('macro.now')}</th>
            </>
          )}
          <th scope="col">
            {compare
              ? first
              : singlePrice
                ? i18n.t('macro.option.effect')
                : singleRevision
                  ? i18n.t('macro.revision2')
                  : i18n.t('macro.value')}
          </th>
          {compare && (
            <>
              <th scope="col">{second}</th>
              <th scope="col" title={i18n.t('macro.secondReleaseMinusFirst')}>
                {i18n.t('macro.bA')}
              </th>
            </>
          )}
        </tr>
      </thead>
      <tbody>
        {visible.map(item => {
          const second = byId.get(item.id)
          const difference =
            second?.unit === item.unit &&
            item.adjustment === second.adjustment &&
            typeof item.value === 'number' &&
            typeof second.value === 'number'
              ? second.value - item.value
              : null
          return (
            <tr key={item.id} data-depth={item.depth} data-measure={item.id}>
              <th scope="row">
                {item.children ? (
                  <button
                    type="button"
                    aria-expanded={expanded.has(item.id)}
                    onClick={() => {
                      toggle(item.id)
                    }}
                  >
                    <i className="md-chevron" />
                    {item.label}
                  </button>
                ) : (
                  <span>{singleRevision && !estimate && item.revision ? i18n.period(item.revision.period, 'short') : item.label}</span>
                )}
                {singlePrice && item.price && (
                  <small>
                    {i18n.t('macro.weight', { reportNumber: reportNumber(item.price.weight, 'weight', undefined, i18n) })}
                  </small>
                )}
              </th>
              {singlePrice && item.price && (
                <>
                  <td className="report-weight">{reportNumber(item.price.weight, 'weight', undefined, i18n)}</td>
                  <td>{reportNumber(item.price.monthly, 'rate', undefined, i18n)}</td>
                </>
              )}
              {singleRevision && (item.revision ? (
                <>
                  <td>{item.revision.was === null ? '—' : reportNumber(item.revision.was, item.revision.unit ?? 'rate', undefined, i18n)}</td>
                  <td>{reportNumber(item.revision.now, item.revision.unit ?? 'rate', undefined, i18n)}</td>
                </>
              ) : <><td>—</td><td>—</td></>)}
              <ValueCell row={singleRevision ? { ...item, revision: undefined } : item} scale={scale} />
              {compare && (
                <>
                  {second ? <ValueCell row={second} scale={scale} /> : <td>—</td>}
                  <td>{difference == null ? '—' : reportNumber(difference, item.unit, true, i18n)}</td>
                </>
              )}
            </tr>
          )
        })}
      </tbody>
    </table>
  )
}
