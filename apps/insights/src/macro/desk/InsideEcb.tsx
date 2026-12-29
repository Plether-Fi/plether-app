import { Link, useSearchParams } from 'react-router-dom'
import { formatUtc } from '../../utils/format'
import { scenarioMeasures, type EcbPrior, type EcbReport } from '../ecb'
import type { MacroEventSnapshot } from '../types'
import type { MacroEventViewModel } from '../viewModel'
import { EcbBreakdown, PriorForecast } from './EcbBreakdown'
import { dateLabel } from './format'
import { forecastChange, forecastRate, policyRate, rateChange } from './policyFormat'
import { ReleaseSummary } from './ReportSummary'
import { changeParams } from './selection'
import { Source } from './StatementComparison'

function Outlook({ report, prior }: { report: EcbReport; prior?: EcbPrior }) {
  const projection = report.projections ?? prior?.projections
  if (!projection) return <p className="md-note">No new staff projections.</p>
  const year = String(Number(report.referencePeriod.slice(0, 4)) + 1)
  const values = projection.horizons[year]
  if (!values) return <PriorForecast prior={prior} />
  const earlier = report.projections && prior?.projections
  const before = earlier?.horizons[year]
  const labels = { hicp: 'HICP inflation', core: 'Core HICP', gdp: 'GDP growth' }
  return (
    <div className="report-mix ecb-outlook">
      <h3>{year} outlook · {report.projections ? 'New' : 'Last'} projections · {dateLabel(projection.releasedOn, true)}</h3>
      <dl>
        {scenarioMeasures.map(id => (
          <div key={id}><dt>{labels[id]}</dt>
            <dd>{forecastRate(values[id])}{before && <span>{forecastChange(before[id], values[id])}</span>}</dd>
          </div>
        ))}
      </dl>
      {before && <p>Change from {dateLabel(earlier.releasedOn, true)} in percentage points</p>}
    </div>
  )
}

export function InsideEcb({ snapshot, vm }: { snapshot: MacroEventSnapshot; vm: MacroEventViewModel }) {
  const [params, setParams] = useSearchParams()
  const { event, ecbPrior: prior, previousEventSlug: previous } = snapshot
  const report = event.values.report
  if (vm.phase === 'upcoming' || vm.phase === 'live_waiting') {
    return (
      <div className="report-preview">
        <span>Watch all three rates and the press conference 30 minutes later. {event.projectionsScheduled === true
          ? 'New staff projections expected.' : event.projectionsScheduled === false && 'No new projections scheduled.'}</span>
        <PriorForecast prior={prior} />
      </div>
    )
  }
  if (report?.kind !== 'ecb' || !vm.firstActualText) {
    if (!vm.firstActualText || event.values.secondaryContext.length) return null
    return <p className="report-preview" role="status">Decision details {event.liveEnabled && vm.isLiveWindow ? 'pending' : 'unavailable'}
      {' '}· Checked {formatUtc(event.checkedAt)}</p>
  }

  const expanded = params.has('breakdown')
  const view = params.get('breakdown') ?? 'rates'
  const forecast = view === 'projections' || view === 'scenarios'
  const compareWith = forecast ? report.projections && prior?.projectionSlug : previous
  const comparison = compareWith && new URLSearchParams({ a: compareWith, b: event.slug, breakdown: view })
  for (const key of ['year', 'metric', 'changes', 'topic']) {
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
            <div><dt>Deposit facility</dt><dd>{policyRate(report.headline)}</dd></div>
            <div><dt>Main refinancing</dt><dd>{policyRate(report.refinancing)}</dd></div>
            <div><dt>Marginal lending</dt><dd>{policyRate(report.lending)}</dd></div>
            <div><dt>Deposit change</dt><dd>{rateChange(report.headline - report.previous.headline)}</dd></div>
          </dl>
        </div>
        <Outlook report={report} prior={prior} />
      </div>
      <div className="report-actions">
        <button type="button" className="md-link" aria-expanded={expanded} onClick={() => { show(expanded ? null : view) }}>
          {expanded ? 'Hide breakdown' : 'Show breakdown'}<i className="md-chevron" /></button>
        {!expanded && (report.projections ? <button className="md-link" type="button" onClick={() => { show('projections') }}>
          View projections</button> : <PriorForecast prior={prior} />)}
        {comparison ? <Link className="md-link" to={'/macro/ecb?' + comparison.toString() + '#decision'}>
          {forecast ? 'Compare previous projections' : 'Compare previous'} →
        </Link> : <Link className="md-link" to={'/macro/ecb?history=all&breakdown=' + encodeURIComponent(view) + '#decision'}>
          All meetings →
        </Link>}
        <Source url={report.sourceUrl}>ECB decision</Source>
      </div>
      {expanded && <EcbBreakdown meetings={[report]} prior={prior} />}
    </section>
  )
}
