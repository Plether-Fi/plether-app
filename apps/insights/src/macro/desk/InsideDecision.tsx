import { useMessages } from '../../i18n/macro'
import { Link, useSearchParams } from 'react-router-dom'
import type { MacroEventSnapshot } from '../types'
import type { MacroEventViewModel } from '../viewModel'
import { DecisionBreakdown, PriorProjections } from './DecisionBreakdown'
import { asDecision, target, voteTally } from './fedFormat'
import { ReleaseSummary } from './ReportSummary'
import { changeParams } from './selection'

export function InsideDecision({ snapshot, vm }: { snapshot: MacroEventSnapshot; vm: MacroEventViewModel }) {
  const i18n = useMessages()
  const [params, setParams] = useSearchParams()
  const { event, fomcPrior: prior, previousEventSlug: previous } = snapshot
  const report = asDecision(event.values.report)
  if (vm.phase === 'upcoming' || vm.phase === 'live_waiting') {
    return (
      <div className="report-preview">
        <span>
          {i18n.t('macro.watchTheVoteAndPolicyGuidance', {
            state:
              event.projectionsScheduled === true
                ? i18n.t('macro.newProjectionsScheduled')
                : event.projectionsScheduled === false && i18n.t('macro.noNewProjectionsScheduled'),
          })}
        </span>
        <PriorProjections prior={prior} />
      </div>
    )
  }
  if (!report || !vm.firstActualText) {
    if (!vm.firstActualText || event.values.secondaryContext.length) return null
    return (
      <p className="report-preview" role="status">
        {i18n.t('macro.decisionDetailsChecked', {
          state: event.liveEnabled && vm.isLiveWindow ? i18n.t('macro.pending2') : i18n.t('macro.unavailable2'),
          checkedAt: i18n.fmt.formatUtc(event.checkedAt),
        })}
      </p>
    )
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
    <section className="report-inside" aria-label={i18n.t('macro.insideTheDecision')}>
      <div className="report-summary">
        <div className="report-lead">
          <h2>
            {i18n.rich('macro.insideTheDecisionValue', {
              value: (
                <span>
                  {i18n.t('macro.effectiveDatelabel', {
                    dateLabel: i18n.dateLabel(report.implementation.effectiveOn, true),
                  })}
                </span>
              ),
            })}
          </h2>
          <ReleaseSummary snapshot={snapshot} fallback={report.takeaway} />
          <dl className="report-facts">
            <div>
              <dt>{i18n.t('macro.targetRange')}</dt>
              <dd>{target(report, undefined, i18n)}</dd>
            </div>
            <div>
              <dt>{i18n.t('macro.change')}</dt>
              <dd>{i18n.rateChange(report.headline - report.previousUpper)}</dd>
            </div>
            <div>
              <dt>{i18n.t('macro.fomcVote')}</dt>
              <dd>{voteTally(report, i18n)}</dd>
            </div>
            <div>
              <dt>{i18n.t('macro.newProjections')}</dt>
              <dd>{report.projections ? i18n.t('macro.yes') : i18n.t('macro.no')}</dd>
            </div>
          </dl>
        </div>
        <div className="fed-ballot">
          <h3>{i18n.t('macro.policyVote')}</h3>
          <div className="fed-seats" aria-hidden="true">
            {Array.from({ length: support }, (_, i) => (
              <i key={i} />
            ))}
            {dissenters.map(d => (
              <i key={d.name} data-reason={d.reason} />
            ))}
          </div>
          <ul>
            <li>
              <i />
              {i18n.t('macro.inFavor', { support })}
            </li>
            {dissenters.length > guidance && (
              <li>
                <i data-reason="rate" />
                {i18n.t('macro.wantedADifferentRate', { count: dissenters.length - guidance })}
              </li>
            )}
            {guidance > 0 && (
              <li>
                <i data-reason="guidance" />
                {i18n.t('macro.guidanceOpposedGuidance', { guidance })}
              </li>
            )}
          </ul>
        </div>
      </div>
      <div className="report-actions">
        <button
          type="button"
          className="md-link"
          aria-expanded={expanded}
          onClick={() => {
            setParams(changeParams(params, { breakdown: expanded ? null : view }), { replace: true })
          }}
        >
          {expanded ? i18n.t('macro.hideBreakdown') : i18n.t('macro.showBreakdown')}
          <i className="md-chevron" />
        </button>
        {!expanded && report.projections && (
          <button
            className="md-link"
            type="button"
            onClick={() => {
              setParams(changeParams(params, { breakdown: 'dots' }), { replace: true })
            }}
          >
            {i18n.t('macro.viewDotPlot')}
          </button>
        )}
        {comparison && (
          <Link className="md-link" to={'/macro/fomc?' + comparison.toString() + '#compare'}>
            {projections && report.projections ? i18n.t('macro.comparePreviousSep') : i18n.t('macro.comparePrevious')} →
          </Link>
        )}
        <a className="md-link" href={report.sourceUrl} target="_blank" rel="noopener noreferrer">
          {i18n.t('macro.fedStatement')}
        </a>
      </div>
      {expanded && <DecisionBreakdown meetings={[{ report, slug: event.slug }]} prior={prior} />}
    </section>
  )
}
