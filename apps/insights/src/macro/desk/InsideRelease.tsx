import { useMessages } from '../../i18n/macro'
import { Link, useSearchParams } from 'react-router-dom'
import { isBlsReport, priorMonth } from '../report'
import type { MacroEventSnapshot } from '../types'
import type { MacroEventViewModel } from '../viewModel'
import { InsideBea } from './InsideBea'
import { InsideBoj } from './InsideBoj'
import { InsideEcb } from './InsideEcb'
import { InsideDecision } from './InsideDecision'
import { ReportBreakdown } from './ReportBreakdown'
import { EffectBar } from './ReportTable'
import { mainRows, reportFacts, reportNumber, reportSummary, revisionText } from './reportRows'
import { ReleaseSummary } from './ReportSummary'
import { changeParams } from './selection'

export function InsideRelease({ snapshot, vm }: { snapshot: MacroEventSnapshot; vm: MacroEventViewModel }) {
  const i18n = useMessages()
  const [params, setParams] = useSearchParams()
  const { event, previousEventSlug: previous, cpiAtRelease: cpi } = snapshot
  const { report, firstActual } = event.values
  const payroll = event.catalyst === 'nfp'
  const producer = event.catalyst === 'ppi'
  if (event.schedulingStatus === 'cancelled' || event.schedulingStatus === 'delayed') return null
  if (event.catalyst === 'pce' || event.catalyst === 'gdp') return <InsideBea snapshot={snapshot} vm={vm} />
  if (event.catalyst === 'fomc') return <InsideDecision snapshot={snapshot} vm={vm} />
  if (event.catalyst === 'ecb') return <InsideEcb snapshot={snapshot} vm={vm} />
  if (event.catalyst === 'boj') return <InsideBoj snapshot={snapshot} vm={vm} />
  if (!payroll && !producer && event.catalyst !== 'cpi') return null

  if (!isBlsReport(report) || !firstActual || !vm.firstActualText || vm.phase === 'upcoming' || vm.phase === 'live_waiting') {
    if (event.values.secondaryContext.length) return null
    if (vm.phase === 'upcoming' || vm.phase === 'live_waiting') {
      return (
        <div className="report-preview">
          <span>
            {payroll
              ? i18n.t('macro.watchPrivateHiringPayAndPrior')
              : producer
                ? i18n.t('macro.watchGoodsPricesTradeMarginsAnd')
                : i18n.t('macro.watchCoreInflationShelterAndEnergy')}
          </span>
          {previous && (
            <Link className="md-link" to={'/macro/' + previous}>
              {i18n.t('macro.previousReport')}
            </Link>
          )}
        </div>
      )
    }
    return (
      firstActual && (
        <p className="report-preview" role="status">
          {i18n.t('macro.checked', {
            state: payroll
              ? i18n.t('macro.industryDetail')
              : producer
                ? i18n.t('macro.ppiBreakdown')
                : i18n.t('macro.cpiBreakdown'),
            state2: event.liveEnabled && vm.isLiveWindow ? i18n.t('macro.pending2') : i18n.t('macro.unavailable2'),
            checkedAt: i18n.fmt.formatUtc(event.checkedAt),
          })}
        </p>
      )
    )
  }
  const expanded = params.has('breakdown')
  const view = params.get('breakdown') ?? (payroll ? 'industries' : producer ? 'final-demand' : 'components')
  const rows = mainRows(report, i18n)
  const facts = reportFacts(report, i18n)
  const revision = facts.find(row => row.revision)?.revision
  const scale = Math.max(1, ...rows.map(row => Math.abs(Number(row.value))))
  const comparison = previous && new URLSearchParams({ a: previous, b: event.slug, breakdown: view })
  const metric = params.get('metric')
  if (producer && comparison && metric) comparison.set('metric', metric)
  return (
    <section className="report-inside" aria-label={i18n.t('macro.insideTheRelease')}>
      <div className="report-summary">
        <div className="report-lead">
          <h2>
            {i18n.rich('macro.insideTheReleaseValue', {
              value: <span>{i18n.t('macro.firstReport', { period: i18n.period(report.referencePeriod) })}</span>,
            })}
          </h2>
          <ReleaseSummary snapshot={snapshot} fallback={reportSummary(report, i18n)} />
          <dl className="report-facts">
            {facts.map(row => (
              <div key={row.id}>
                <dt>{row.revision?.was === null ? i18n.t('macro.priorMonthFirstPrint') : row.label}</dt>
                <dd>
                  {row.revision?.was === null
                    ? reportNumber(row.revision.now, 'rate', undefined, i18n)
                    : reportNumber(row.value, row.unit, undefined, i18n)}
                </dd>
              </div>
            ))}
          </dl>
          {revision && (
            <p className="md-label">
              {i18n.period(revision.period, 'short')} · {revisionText(revision, i18n)}
              {cpi && (
                <>
                  {i18n.t('macro.latestCpiAtRelease', {
                    period: i18n.period(cpi.referencePeriod, 'short'),
                    reportNumber: reportNumber(cpi.monthly, 'rate', undefined, i18n),
                    referencePeriod:
                      cpi.referencePeriod < report.referencePeriod &&
                      i18n.t('macro.cpiPending', { period: i18n.period(report.referencePeriod, 'short') }),
                  })}
                </>
              )}
            </p>
          )}
          {report.kind === 'cpi' && (report.annual === 'missing_base' || report.coreAnnual === 'missing_base') && (
            <p className="md-label">
              {i18n.t('macro.blsLacksTheBaseForAnnual', {
                period: i18n.period(priorMonth(report.referencePeriod, 12)),
              })}
            </p>
          )}
        </div>
        <div className="report-mix">
          <h3>
            {payroll
              ? i18n.t('macro.monthlyJobsThousands')
              : producer
                ? i18n.t('macro.monthlyChangeBySector')
                : i18n.t('macro.effectOnCpiPercentagePoints')}
          </h3>
          <dl>
            {rows.map(row => (
              <div key={row.id}>
                <dt>{row.label}</dt>
                <dd>
                  <EffectBar value={Number(row.value)} scale={scale} />
                  {reportNumber(row.value, row.unit, undefined, i18n)}
                </dd>
              </div>
            ))}
          </dl>
        </div>
      </div>
      <div className="report-actions">
        <button
          type="button"
          className="md-link"
          aria-expanded={expanded}
          onClick={() => {
            setParams(changeParams(params, { breakdown: expanded ? null : view, metric: null }), { replace: true })
          }}
        >
          {expanded ? i18n.t('macro.hideBreakdown') : i18n.t('macro.showBreakdown')}
          <i className="md-chevron" />
        </button>
        {comparison && (
          <Link className="md-link" to={'/macro/' + report.kind + '?' + comparison.toString() + '#compare'}>
            {i18n.t('macro.comparePrevious2')}
          </Link>
        )}
        <a className="md-link" href={report.sourceUrl} target="_blank" rel="noopener noreferrer">
          {i18n.t('macro.blsRelease')}
        </a>
      </div>
      {expanded && <ReportBreakdown report={{ ...report, jobsDay: snapshot.jobsDay, cpiAtRelease: cpi }} />}
    </section>
  )
}
