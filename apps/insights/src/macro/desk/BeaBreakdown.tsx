import { useMessages } from '../../i18n/macro'
import { Link, useSearchParams } from 'react-router-dom'
import {
  beaWorkbooks, estimates, isBeaReport, monthlyMeasures, quarterlyMeasures,
  type BeaReport, type JointRelease,
} from '../bea'
import type { MacroSeriesReleaseRow } from '../types'
import { MonthlyHistory } from './MonthlyHistory'
import { beaLabel, beaMeasure, beaRows, gdpViews, pceHistory, pceViews, type BeaView } from './beaRows'
import { Choice, Segments } from './Controls'
import { flatten, reportNumber } from './reportRows'
import { MeasureTable, ValueCell } from './ReportTable'
import { changeParams } from './selection'
import { Source } from './StatementComparison'

interface Edition { report: BeaReport; companion?: JointRelease }

function Sources({ report: r, companion }: Edition) {
  const i18n = useMessages()
  const prior = r.kind === 'gdp' ? r.previousEstimate : r.previousRelease
  return (
    <div>
      <p>{beaLabel(r, i18n)} · {i18n.t('macro.publishedVerified', {
        publishedAt: i18n.fmt.formatUtc(r.publishedAt), verifiedAt: i18n.fmt.formatUtc(r.verifiedAt),
      })}</p>
      <div className="report-citations">
        <Source url={r.sourceUrl}>{i18n.t('macro.bea.release')}</Source>
        {prior && <Source url={prior.sourceUrl}>{i18n.t('macro.bea.priorEdition')} · {i18n.dateLabel(prior.publishedAt, true)}</Source>}
        {beaWorkbooks(r, companion).map(({ section, url }) => (
          <Source key={url} url={url}>{i18n.t(section === 1 ? 'macro.bea.gdpTables' : 'macro.bea.pceTables') + ' · XLSX'}</Source>
        ))}
      </div>
    </div>
  )
}

function Estimates({ releases, metric }: { releases: MacroSeriesReleaseRow[]; metric: string }) {
  const i18n = useMessages()
  const key = Object.keys(quarterlyMeasures).find(k => k === metric) as keyof typeof quarterlyMeasures | undefined ?? 'headline'
  const periods = [...new Set(releases.map(row => row.referencePeriod))].reverse()
  return <>
    <table className="report-table report-revisions">
      <caption className="sr-only">{i18n.t('macro.bea.byQuarter', { measure: beaMeasure('gdp', key, i18n) })}</caption>
      <thead><tr><th scope="col">{i18n.t('macro.bea.quarter')}</th>{estimates.map(id => <th scope="col" key={id}>{i18n.t(`macro.scenario.${id}`)}</th>)}</tr></thead>
      <tbody>{periods.map(period => (
        <tr key={period} data-depth="0">
          <th scope="row">{i18n.period(period)}</th>
          {estimates.map(id => {
            const row = releases.find(r => r.referencePeriod === period && r.gdpEstimate === id)
            const r = row?.context?.report
            return <td key={id}>{row && r?.kind === 'gdp' ?
              <Link className="md-link" to={'/macro/' + row.slug + '?breakdown=revisions'}
                aria-label={beaLabel(r, i18n) + ' · ' + reportNumber(r[key], 'rate', undefined, i18n)}>{reportNumber(r[key], 'rate', undefined, i18n)}</Link> : '—'}</td>
          })}
        </tr>
      ))}</tbody>
    </table>
    <p className="report-explainer">{i18n.t('macro.bea.estimatesHelp')}</p>
  </>
}

function PceRevisions({ releases, editions, metric }: {
  releases: MacroSeriesReleaseRow[]
  editions: MacroSeriesReleaseRow[]
  metric: string
}) {
  const i18n = useMessages()
  const key = Object.keys(monthlyMeasures).find(k => k === metric) as keyof typeof monthlyMeasures | undefined ?? 'headline'
  const rows = releases.slice().reverse().map(release => ({ release, prints: pceHistory(release, editions, key) }))
  const initial = key === 'headline' || key === 'core' ? 'prices&metric=rate' : 'households'
  return <>
    <MonthlyHistory rows={rows} id={key} agency="BEA" label={beaMeasure('pce', key, i18n)} initial={initial} />
    <p className="report-explainer">{i18n.t('macro.bea.historyHelp')}</p>
  </>
}

function History({ releases, view, metric }: { releases: MacroSeriesReleaseRow[]; view: BeaView; metric: string }) {
  const i18n = useMessages()
  const [params, setParams] = useSearchParams()
  const entries = releases.slice().reverse().map(row => {
    const r = row.context?.report
    return { row, rows: isBeaReport(r) ? flatten(beaRows(r, view, metric, i18n)) : [] }
  })
  const options = entries.find(entry => entry.rows.length)?.rows
  const selected = options?.find(r => r.id === params.get('history')) ?? options?.at(0)
  if (!selected || !options) return null
  const data = entries.map(({ row, rows }) => ({ row, field: rows.find(r => r.id === selected.id) }))
  const scale = Math.max(1, ...data.map(({ field }) => typeof field?.value === 'number' ? Math.abs(field.value) : 0))
  const query = new URLSearchParams({ breakdown: view, metric })
  return <>
    <div className="md-between report-history-options">
      <Choice label={i18n.t('macro.historicalMeasure')} value={selected.id} onChange={history => {
        setParams(changeParams(params, { history }), { replace: true })
      }}>
        {options.map(r => <option key={r.id} value={r.id}>{r.label}</option>)}
      </Choice>
      <span className="md-label">{i18n.t('macro.bea.coverage', {
        count: i18n.number(data.filter(d => typeof d.field?.value === 'number').length), total: i18n.number(data.length),
      })}</span>
    </div>
    <table className="report-table report-history">
      <caption className="sr-only">{i18n.t('macro.bea.byRelease', { label: selected.label })}</caption>
      <thead><tr><th scope="col">{i18n.t('macro.marker.release')}</th><th scope="col">{i18n.t('macro.bea.headline')}</th><th scope="col">{selected.label}</th></tr></thead>
      <tbody>{data.map(({ row, field }) => (
        <tr key={row.slug} data-depth="0">
          <th scope="row"><Link className="md-link" to={'/macro/' + row.slug + '?' + query.toString()}>
            {i18n.period(row.referencePeriod, 'short')}{row.gdpEstimate && ' · ' + i18n.t(`macro.scenario.${row.gdpEstimate}`)}
          </Link></th>
          <td>{i18n.releaseValue(row) ?? '—'}</td>
          {field ? <ValueCell row={{ ...field, bar: true }} scale={scale} /> : <td>—</td>}
        </tr>
      ))}</tbody>
    </table>
    <p className="report-explainer">{i18n.t('macro.bea.releaseHelp')}</p>
  </>
}

export function BeaBreakdown({ editions, history, monthlyEditions }: {
  editions: Edition[]
  history?: MacroSeriesReleaseRow[]
  monthlyEditions?: MacroSeriesReleaseRow[]
}) {
  const i18n = useMessages()
  const [params, setParams] = useSearchParams()
  if (!editions.length) return null
  const first = editions[0].report
  const second = !history && editions[1]?.report
  const gdp = first.kind === 'gdp'
  const views: readonly BeaView[] = gdp ? gdpViews : pceViews
  const view = views.find(v => v === params.get('breakdown')) ?? views[0]
  const revisions = view === 'revisions'
  const measures = gdp ? quarterlyMeasures : monthlyMeasures
  const ids = Object.keys(measures) as (keyof typeof quarterlyMeasures | keyof typeof monthlyMeasures)[]
  const metric = revisions ? ids.find(k => k === params.get('metric')) ?? 'headline' :
    view === 'prices' && params.get('metric') === 'rate' ? 'rate' : 'effect'
  const choose = (v: BeaView, field: string | null = null) => {
    setParams(changeParams(params, { breakdown: v, metric: field, history: history ? 'all' : null }), { replace: true })
  }
  const advance = !history && !second && first.kind === 'gdp' && first.estimate === 'advance'
  return (
    <div className="report-detail">
      <div className="md-between report-controls">
        <Segments label={i18n.t('macro.reportBreakdown')} options={views} value={view} onChange={v => { choose(v) }} />
        {view === 'prices' && <Segments label={i18n.t('macro.bea.pceMeasure')} options={['effect', 'rate']}
          value={metric === 'rate' ? 'rate' : 'effect'} onChange={v => { choose(view, v) }} />}
        {revisions && (!gdp || history) && <Choice label={i18n.t('macro.bea.revisionMeasure')} value={metric} onChange={v => { choose(view, v) }}>
          {ids.map(id => <option value={id} key={id}>{beaMeasure(first.kind, id, i18n)}</option>)}
        </Choice>}
      </div>
      <p className="report-explainer">
        {i18n.t(revisions ? gdp ? 'macro.bea.gdpRevisionHelp' : 'macro.bea.pceRevisionHelp' :
          view === 'prices' ? metric === 'rate' ? 'macro.bea.priceRateHelp' : 'macro.bea.priceEffectHelp' :
          view === 'spending' ? 'macro.bea.spendingHelp' :
          view === 'households' ? 'macro.bea.householdsHelp' :
          view === 'growth' ? 'macro.bea.growthHelp' : 'macro.bea.contributionHelp')}
        {(view === 'prices' || view === 'spending') && ' ' + i18n.t('macro.bea.overlapHelp')}
        {revisions && gdp && !history && ' ' + i18n.t('macro.bea.revisionUnit')}
      </p>
      {history ? (gdp && revisions ? <Estimates releases={history} metric={metric} /> :
        revisions && monthlyEditions ? <PceRevisions releases={history} editions={monthlyEditions} metric={metric} /> :
          <History releases={history} view={view} metric={metric} />) :
        !(advance && revisions) && <MeasureTable key={view} view={view} revisions={revisions} estimate={gdp}
          initial={gdp ? ['consumption', 'investment', 'trade'] : ['goods', 'services']}
          first={beaLabel(first, i18n)} data={beaRows(first, view, metric, i18n)}
          second={second ? beaLabel(second, i18n) : undefined} other={second ? beaRows(second, view, metric, i18n) : undefined} />}
      {!history && <div className="report-context">
        {editions.map(e => <Sources key={e.report.publishedAt} {...e} />)}
      </div>}
    </div>
  )
}
