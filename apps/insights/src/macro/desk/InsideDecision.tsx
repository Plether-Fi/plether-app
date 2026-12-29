import { Link, useSearchParams } from 'react-router-dom'
import { formatUtc } from '../../utils/format'
import type { MacroEventSnapshot } from '../types'
import type { MacroEventViewModel } from '../viewModel'
import { DecisionBreakdown, PriorProjections } from './DecisionBreakdown'
import { asDecision, target, voteTally } from './fedFormat'
import { rateChange } from './policyFormat'
import { dateLabel } from './format'
import { ReleaseSummary } from './ReportSummary'
import { changeParams } from './selection'

export function InsideDecision({ snapshot, vm }: { snapshot: MacroEventSnapshot; vm: MacroEventViewModel }) {
  const [params, setParams] = useSearchParams()
  const { event, fomcPrior: prior, previousEventSlug: previous } = snapshot
  const report = asDecision(event.values.report)
  if (vm.phase === 'upcoming' || vm.phase === 'live_waiting') {
    return (
      <div className="report-preview">
        <span>Watch the vote and policy guidance. {event.projectionsScheduled === true ? 'New projections scheduled.' :
          event.projectionsScheduled === false && 'No new projections scheduled.'}</span>
        <PriorProjections prior={prior} />
      </div>
    )
  }
  if (!report || !vm.firstActualText) {
    if (!vm.firstActualText || event.values.secondaryContext.length) return null
    return <p className="report-preview" role="status">Decision details {event.liveEnabled && vm.isLiveWindow ? 'pending' : 'unavailable'}
      {' '}· Checked {formatUtc(event.checkedAt)}</p>
  }

  const expanded = params.has('breakdown')
  const view = params.get('breakdown') ?? 'decision'
  const projections = view === 'dots' || view === 'projections'
  const compareWith = projections && report.projections ? prior?.projectionSlug : previous
  const comparison = compareWith && new URLSearchParams({ a: compareWith, b: event.slug, breakdown: view })
  for (const key of ['year', 'metric', 'changes', 'plot', 'sep']) {
    const value = params.get(key)
    if (comparison && value) comparison.set(key, value)
  }
  const dissenters = report.vote.dissenters
  const guidance = dissenters.filter(d => d.reason === 'guidance').length
  const support = report.vote.inFavor
  return (
    <section className="report-inside" aria-label="Inside the decision">
      <div className="report-summary">
        <div className="report-lead">
          <h2>Inside the decision <span>Effective {dateLabel(report.implementation.effectiveOn, true)}</span></h2>
          <ReleaseSummary snapshot={snapshot} fallback={report.takeaway} />
          <dl className="report-facts">
            <div><dt>Target range</dt><dd>{target(report)}</dd></div>
            <div><dt>Change</dt><dd>{rateChange(report.headline - report.previousUpper)}</dd></div>
            <div><dt>FOMC vote</dt><dd>{voteTally(report)}</dd></div>
            <div><dt>New projections</dt><dd>{report.projections ? 'Yes' : 'No'}</dd></div>
          </dl>
        </div>
        <div className="fed-ballot">
          <h3>Policy vote</h3>
          <div className="fed-seats" aria-hidden="true">
            {Array.from({ length: support }, (_, i) => <i key={i} />)}
            {dissenters.map(d => <i key={d.name} data-reason={d.reason} />)}
          </div>
          <ul>
            <li><i />{support} in favor</li>
            {dissenters.length > guidance && <li><i data-reason="rate" />{dissenters.length - guidance} wanted a different rate</li>}
            {guidance > 0 && <li><i data-reason="guidance" />{guidance} opposed guidance</li>}
          </ul>
        </div>
      </div>
      <div className="report-actions">
        <button type="button" className="md-link" aria-expanded={expanded} onClick={() => {
          setParams(changeParams(params, { breakdown: expanded ? null : view }), { replace: true })
        }}>{expanded ? 'Hide breakdown' : 'Show breakdown'}<i className="md-chevron" /></button>
        {!expanded && report.projections && <button className="md-link" type="button" onClick={() => {
          setParams(changeParams(params, { breakdown: 'dots' }), { replace: true })
        }}>View dot plot</button>}
        {comparison && <Link className="md-link" to={'/macro/fomc?' + comparison.toString() + '#compare'}>
          {projections && report.projections ? 'Compare previous SEP' : 'Compare previous'} →
        </Link>}
        <a className="md-link" href={report.sourceUrl} target="_blank" rel="noopener noreferrer">Fed statement ↗</a>
      </div>
      {expanded && <DecisionBreakdown meetings={[{ report, slug: event.slug }]} prior={prior} />}
    </section>
  )
}
