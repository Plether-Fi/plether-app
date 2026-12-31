import { useMessages } from '../../i18n/macro'
import { Link, useSearchParams } from 'react-router-dom'
import { scenarioMeasures, type EcbPrior, type EcbReport } from '../ecb'
import type { MacroEventSnapshot } from '../types'
import type { MacroEventViewModel } from '../viewModel'
import { EcbBreakdown, PriorForecast } from './EcbBreakdown'
import { ReleaseSummary } from './ReportSummary'
import { changeParams } from './selection'
import { Source } from './StatementComparison'

function Outlook({ report, prior }: { report: EcbReport; prior?: EcbPrior }) {
  const i18n = useMessages()
  const projection = report.projections ?? prior?.projections
  if (!projection) return <p className="md-note">{i18n.t('macro.noNewStaffProjections')}</p>
  const year = String(Number(report.referencePeriod.slice(0, 4)) + 1)
  const values = projection.horizons[year]
  if (!values) return <PriorForecast prior={prior} />
  const earlier = report.projections && prior?.projections
  const before = earlier?.horizons[year]
  const labels = { hicp: i18n.t('macro.hicpInflation'), core: i18n.t('macro.coreHicp'), gdp: i18n.t('macro.gdpGrowth') }
  return (
    <div className="report-mix ecb-outlook">
      <h3>{i18n.t('macro.outlookProjections', {
        year,
        state: report.projections ? i18n.t('macro.new') : i18n.t('macro.last'),
        dateLabel: i18n.dateLabel(projection.releasedOn, true),
      })}</h3>
      <dl>
        {scenarioMeasures.map(id => (
          <div key={id}><dt>{labels[id]}</dt>
            <dd>{i18n.forecastRate(values[id])}{before && <span>{i18n.forecastChange(before[id], values[id])}</span>}</dd>
          </div>
        ))}
      </dl>
      {before && <p>{i18n.t('macro.changeFromInPercentagePoints', { dateLabel: i18n.dateLabel(earlier.releasedOn, true) })}</p>}
    </div>
  )
}

export function InsideEcb({ snapshot, vm }: { snapshot: MacroEventSnapshot; vm: MacroEventViewModel }) {
  const i18n = useMessages()
  const [params, setParams] = useSearchParams()
  const { event, ecbPrior: prior, previousEventSlug: previous } = snapshot
  const report = event.values.report
  if (vm.phase === 'upcoming' || vm.phase === 'live_waiting') {
    return (
      <div className="report-preview">
        <span>
          {i18n.t('macro.watchAllThreeRatesAndThe', {
            state:
              event.projectionsScheduled === true
                ? i18n.t('macro.newStaffProjectionsExpected')
                : event.projectionsScheduled === false && i18n.t('macro.noNewProjectionsScheduled'),
          })}
        </span>
        <PriorForecast prior={prior} />
      </div>
    )
  }
  if (report?.kind !== 'ecb' || !vm.firstActualText) {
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
  const forecast = view === 'projections' || view === 'scenarios'
  const compareWith = forecast ? report.projections && prior?.projectionSlug : previous
  const comparison = compareWith && new URLSearchParams({ a: compareWith, b: event.slug, breakdown: view })
  for (const key of ['year', 'metric', 'changes', 'topic']) {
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
              <dt>{i18n.t('macro.depositFacility')}</dt>
              <dd>{i18n.policyRate(report.headline)}</dd>
            </div>
            <div>
              <dt>{i18n.t('macro.mainRefinancing')}</dt>
              <dd>{i18n.policyRate(report.refinancing)}</dd>
            </div>
            <div>
              <dt>{i18n.t('macro.marginalLending')}</dt>
              <dd>{i18n.policyRate(report.lending)}</dd>
            </div>
            <div>
              <dt>{i18n.t('macro.depositChange')}</dt>
              <dd>{i18n.rateChange(report.headline - report.previous.headline)}</dd>
            </div>
          </dl>
        </div>
        <Outlook report={report} prior={prior} />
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
        {!expanded &&
          (report.projections ? (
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
            <PriorForecast prior={prior} />
          ))}
        {comparison ? (
          <Link className="md-link" to={'/macro/ecb?' + comparison.toString() + '#decision'}>
            {forecast ? i18n.t('macro.comparePreviousProjections') : i18n.t('macro.comparePrevious')} →
          </Link>
        ) : (
          <Link className="md-link" to={'/macro/ecb?history=all&breakdown=' + encodeURIComponent(view) + '#decision'}>
            {i18n.t('macro.allMeetings2')}
          </Link>
        )}
        <Source url={report.sourceUrl}>{i18n.t('macro.ecbDecision')}</Source>
      </div>
      {expanded && <EcbBreakdown meetings={[report]} prior={prior} />}
    </section>
  )
}
