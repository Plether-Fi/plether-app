import { Link, useSearchParams } from 'react-router-dom'
import { formatUtc } from '../../utils/format'
import { bojVote, type BojPrior, type BojReport } from '../boj'
import type { MacroEventSnapshot } from '../types'
import type { MacroEventViewModel } from '../viewModel'
import { BojBreakdown, LastOutlook } from './BojBreakdown'
import { dateLabel } from './format'
import { forecastChange, forecastRate, policyRate } from './policyFormat'
import { ReleaseSummary } from './ReportSummary'
import { changeParams } from './selection'
import { Source } from './StatementComparison'

function OutlookSummary({ report, prior }: { report: BojReport; prior?: BojPrior }) {
  const projection = report.projections ?? prior?.projections
  const year = report.referencePeriod.slice(0, 4)
  const values = projection?.horizons[year]
  if (!projection || !values) return <p className="md-note">No Outlook available.</p>
  const earlier = report.projections && prior?.projections
  const before = earlier?.horizons[year]
  const labels = { cpi: 'CPI ex fresh food', exEnergy: 'CPI ex fresh food & energy', gdp: 'Real GDP' }
  return (
    <div className="report-mix ecb-outlook boj-summary">
      <h3>FY{year} medians · {report.projections ? 'New' : 'Last'} Outlook · {dateLabel(projection.publishedAt, true)}</h3>
      <dl>
        {(['cpi', 'exEnergy', 'gdp'] as const).map(key => {
          const value = values[key]
          const old = before?.[key]
          if ('actual' in value) return null
          return <div key={key}><dt>{labels[key]}</dt><dd>{forecastRate(value.median)}
            {old && 'median' in old && <span>{forecastChange(old.median, value.median)}</span>}</dd></div>
        })}
      </dl>
      {before && <p>Change from {dateLabel(earlier.publishedAt, true)} in percentage points</p>}
      {!report.projections && <p>No new projections at this meeting.</p>}
    </div>
  )
}

export function InsideBoj({ snapshot, vm }: { snapshot: MacroEventSnapshot; vm: MacroEventViewModel }) {
  const [params, setParams] = useSearchParams()
  const { event, bojPrior: prior, previousEventSlug: previous } = snapshot
  const report = event.values.report
  if (vm.phase === 'upcoming' || vm.phase === 'live_waiting') {
    return (
      <div className="report-preview">
        <span>Watch the overnight call rate and the vote. {event.projectionsScheduled === true
          ? 'New Outlook expected.' : event.projectionsScheduled === false && 'No new Outlook scheduled.'}</span>
        <LastOutlook prior={prior} />
      </div>
    )
  }
  if (report?.kind !== 'boj' || !vm.firstActualText) {
    if (!vm.firstActualText || event.values.secondaryContext.length) return null
    return <p className="report-preview" role="status">Decision details {event.liveEnabled && vm.isLiveWindow ? 'pending' : 'unavailable'}
      {' '}· Checked {formatUtc(event.checkedAt)}</p>
  }
  const expanded = params.has('breakdown')
  const view = params.get('breakdown') ?? 'rates'
  const forecast = view === 'projections'
  const compareWith = forecast ? report.projections && prior?.projectionSlug : previous
  const comparison = compareWith && new URLSearchParams({ a: compareWith, b: event.slug, breakdown: view })
  for (const key of ['year', 'metric', 'changes', 'topic', 'member']) {
    const value = params.get(key)
    if (comparison && value) comparison.set(key, value)
  }
  const show = (name: string | null) => { setParams(changeParams(params, { breakdown: name }), { replace: true }) }
  return (
    <section className="report-inside" aria-label="Inside the decision">
      <div className="report-summary">
        <div className="report-lead">
          <h2>Inside the decision <span>{report.effectiveOn === report.previous.effectiveOn ? 'In effect since' : 'Effective'} {dateLabel(report.effectiveOn, true)}</span></h2>
          <ReleaseSummary snapshot={snapshot} fallback={report.takeaway} />
          <dl className="report-facts">
            <div><dt>Overnight target</dt><dd>{policyRate(report.headline)}</dd></div>
            <div><dt>Deposit rate</dt><dd>{policyRate(report.deposit)}</dd></div>
            <div><dt>Basic loan rate</dt><dd>{policyRate(report.lending)}</dd></div>
            <div><dt>Policy vote</dt><dd>{bojVote(report)}</dd></div>
          </dl>
        </div>
        <OutlookSummary report={report} prior={prior} />
      </div>
      <div className="report-actions">
        <button type="button" className="md-link" aria-expanded={expanded} onClick={() => { show(expanded ? null : view) }}>
          {expanded ? 'Hide breakdown' : 'Show breakdown'}<i className="md-chevron" /></button>
        {!expanded && <>
          <button type="button" className="md-link" onClick={() => { show('votes') }}>View votes</button>
          {report.projections ? <button className="md-link" type="button" onClick={() => { show('projections') }}>
            View projections</button> : <LastOutlook prior={prior} />}
        </>}
        {comparison ? <Link className="md-link" to={'/macro/boj?' + comparison.toString() + '#decision'}>
          {forecast ? 'Compare previous Outlook' : 'Compare previous'} →
        </Link> : <Link className="md-link" to={'/macro/boj?history=all&breakdown=' + encodeURIComponent(view) + '#decision'}>
          All meetings →
        </Link>}
        <Source url={report.sourceUrl}>BoJ decision</Source>
      </div>
      {expanded && <BojBreakdown meetings={[report]} prior={prior} />}
    </section>
  )
}
