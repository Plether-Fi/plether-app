import { useMessages } from '../../i18n/macro'
import { Link, useSearchParams } from 'react-router-dom'
import { bojVote, type BojPrior, type BojReport } from '../boj'
import type { MacroEventSnapshot } from '../types'
import type { MacroEventViewModel } from '../viewModel'
import { BojBreakdown, LastOutlook } from './BojBreakdown'
import { ReleaseSummary } from './ReportSummary'
import { changeParams } from './selection'
import { Source } from './StatementComparison'

function OutlookSummary({ report, prior }: { report: BojReport; prior?: BojPrior }) {
  const i18n = useMessages()
  const projection = report.projections ?? prior?.projections
  const year = report.referencePeriod.slice(0, 4)
  const values = projection?.horizons[year]
  if (!projection || !values) return <p className="md-note">{i18n.t('macro.noOutlookAvailable')}</p>
  const earlier = report.projections && prior?.projections
  const before = earlier?.horizons[year]
  const labels = {
    cpi: i18n.t('macro.cpiExFreshFood'),
    exEnergy: i18n.t('macro.cpiExFreshFoodEnergy'),
    gdp: i18n.t('macro.realGdp'),
  }
  return (
    <div className="report-mix ecb-outlook boj-summary">
      <h3>
        {i18n.t('macro.fyMediansOutlook', {
          year,
          state: report.projections ? i18n.t('macro.new') : i18n.t('macro.last'),
          dateLabel: i18n.dateLabel(projection.publishedAt, true),
        })}
      </h3>
      <dl>
        {(['cpi', 'exEnergy', 'gdp'] as const).map(key => {
          const value = values[key]
          const old = before?.[key]
          if ('actual' in value) return null
          return (
            <div key={key}>
              <dt>{labels[key]}</dt>
              <dd>
                {i18n.forecastRate(value.median)}
                {old && 'median' in old && <span>{i18n.forecastChange(old.median, value.median)}</span>}
              </dd>
            </div>
          )
        })}
      </dl>
      {before && (
        <p>{i18n.t('macro.changeFromInPercentagePoints', { dateLabel: i18n.dateLabel(earlier.publishedAt, true) })}</p>
      )}
      {!report.projections && <p>{i18n.t('macro.noNewProjectionsAtThisMeeting')}</p>}
    </div>
  )
}

export function InsideBoj({ snapshot, vm }: { snapshot: MacroEventSnapshot; vm: MacroEventViewModel }) {
  const i18n = useMessages()
  const [params, setParams] = useSearchParams()
  const { event, bojPrior: prior, previousEventSlug: previous } = snapshot
  const report = event.values.report
  if (vm.phase === 'upcoming' || vm.phase === 'live_waiting') {
    return (
      <div className="report-preview">
        <span>
          {i18n.t('macro.watchTheOvernightCallRateAnd', {
            state:
              event.projectionsScheduled === true
                ? i18n.t('macro.newOutlookExpected')
                : event.projectionsScheduled === false && i18n.t('macro.noNewOutlookScheduled'),
          })}
        </span>
        <LastOutlook prior={prior} />
      </div>
    )
  }
  if (report?.kind !== 'boj' || !vm.firstActualText) {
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
  const view = params.get('breakdown') ?? 'rates'
  const forecast = view === 'projections'
  const compareWith = forecast ? report.projections && prior?.projectionSlug : previous
  const comparison = compareWith && new URLSearchParams({ a: compareWith, b: event.slug, breakdown: view })
  for (const key of ['year', 'metric', 'changes', 'topic', 'member']) {
    const value = params.get(key)
    if (comparison && value) comparison.set(key, value)
  }
  const show = (name: string | null) => {
    setParams(changeParams(params, { breakdown: name }), { replace: true })
  }
  return (
    <section className="report-inside" aria-label={i18n.t('macro.insideTheDecision')}>
      <div className="report-summary">
        <div className="report-lead">
          <h2>
            {i18n.rich('macro.insideTheDecisionValue', {
              value: (
                <span>
                  {report.effectiveOn === report.previous.effectiveOn
                    ? <>{i18n.t('macro.inEffectSince')} {i18n.dateLabel(report.effectiveOn, true)}</>
                    : i18n.t('macro.effectiveDatelabel', { dateLabel: i18n.dateLabel(report.effectiveOn, true) })}
                </span>
              ),
            })}
          </h2>
          <ReleaseSummary snapshot={snapshot} fallback={report.takeaway} />
          <dl className="report-facts">
            <div>
              <dt>{i18n.t('macro.overnightTarget')}</dt>
              <dd>{i18n.policyRate(report.headline)}</dd>
            </div>
            <div>
              <dt>{i18n.t('macro.depositRate')}</dt>
              <dd>{i18n.policyRate(report.deposit)}</dd>
            </div>
            <div>
              <dt>{i18n.t('macro.basicLoanRate')}</dt>
              <dd>{i18n.policyRate(report.lending)}</dd>
            </div>
            <div>
              <dt>{i18n.t('macro.policyVote')}</dt>
              <dd>{bojVote(report)}</dd>
            </div>
          </dl>
        </div>
        <OutlookSummary report={report} prior={prior} />
      </div>
      <div className="report-actions">
        <button
          type="button"
          className="md-link"
          aria-expanded={expanded}
          onClick={() => {
            show(expanded ? null : view)
          }}
        >
          {expanded ? i18n.t('macro.hideBreakdown') : i18n.t('macro.showBreakdown')}
          <i className="md-chevron" />
        </button>
        {!expanded && (
          <>
            <button
              type="button"
              className="md-link"
              onClick={() => {
                show('votes')
              }}
            >
              {i18n.t('macro.viewVotes')}
            </button>
            {report.projections ? (
              <button
                className="md-link"
                type="button"
                onClick={() => {
                  show('projections')
                }}
              >
                {i18n.t('macro.viewProjections')}
              </button>
            ) : (
              <LastOutlook prior={prior} />
            )}
          </>
        )}
        {comparison ? (
          <Link className="md-link" to={'/macro/boj?' + comparison.toString() + '#decision'}>
            {forecast ? i18n.t('macro.comparePreviousOutlook') : i18n.t('macro.comparePrevious')} →
          </Link>
        ) : (
          <Link className="md-link" to={'/macro/boj?history=all&breakdown=' + encodeURIComponent(view) + '#decision'}>
            {i18n.t('macro.allMeetings2')}
          </Link>
        )}
        <Source url={report.sourceUrl}>{i18n.t('macro.bojDecision')}</Source>
      </div>
      {expanded && <BojBreakdown meetings={[report]} prior={prior} />}
    </section>
  )
}
