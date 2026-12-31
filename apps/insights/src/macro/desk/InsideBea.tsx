import { Link, useSearchParams } from 'react-router-dom'
import { useMessages } from '../../i18n/macro'
import { isBeaReport, type JointRelease } from '../bea'
import type { MacroEventSnapshot } from '../types'
import type { MacroEventViewModel } from '../viewModel'
import { BeaBreakdown } from './BeaBreakdown'
import { beaDrivers, beaFacts, beaLabel } from './beaRows'
import { reportNumber } from './reportRows'
import { ReleaseSummary } from './ReportSummary'
import { EffectBar } from './ReportTable'
import { changeParams } from './selection'

export function CompanionLink({ other }: { other: JointRelease }) {
  const i18n = useMessages()
  const gdp = other.catalyst === 'gdp'
  const title = gdp ? i18n.t('macro.gdp') + ' · ' + i18n.t(`macro.scenario.${other.estimate}`) : i18n.t('macro.bea.pcePrices')
  return <Link className="md-link" to={'/macro/' + other.slug}>
    {title} · {i18n.period(other.referencePeriod, 'short')}
    {other.actual != null && ' · ' + reportNumber(other.actual, 'rate', undefined, i18n) +
      ' ' + i18n.t(gdp ? 'macro.bea.ann' : 'macro.mM')} →
  </Link>
}

export function InsideBea({ snapshot, vm }: { snapshot: MacroEventSnapshot; vm: MacroEventViewModel }) {
  const i18n = useMessages()
  const [params, setParams] = useSearchParams()
  const { event, companion, previousEventSlug: previous } = snapshot
  const report = event.values.report
  const upcoming = vm.phase === 'upcoming' || vm.phase === 'live_waiting'
  const gdp = event.catalyst === 'gdp'
  const joint = companion && (
    <div className="report-preview">
      <span>{i18n.t(upcoming ? 'macro.bea.scheduled' : companion.actual != null && event.values.firstActual ?
        'macro.bea.together' : 'macro.bea.sameTime')}
        {(upcoming || vm.metrics) && ' · ' + i18n.t('macro.bea.oneWindow')}</span>
      <CompanionLink other={companion} />
    </div>
  )
  if (!isBeaReport(report) || !event.values.firstActual || upcoming) {
    return <>
      {joint}
      <div className="report-preview">
        {upcoming ? <span>{i18n.t(gdp ? 'macro.bea.watchGdp' : 'macro.bea.watchPce')}</span> :
          <span role="status">{i18n.t('macro.checked', {
            state: i18n.t('macro.bea.breakdown'),
            state2: i18n.t(event.liveEnabled && vm.isLiveWindow ? 'macro.pending2' : 'macro.unavailable2'),
            checkedAt: i18n.fmt.formatUtc(event.checkedAt),
          })}</span>}
        {previous && <Link className="md-link" to={'/macro/' + previous}>{i18n.t('macro.previousReport')}</Link>}
      </div>
    </>
  }
  const expanded = params.has('breakdown')
  const view = params.get('breakdown') ?? (gdp ? 'contributions' : 'prices')
  const compare = previous && new URLSearchParams({ a: previous, b: event.slug, breakdown: view })
  if (compare && params.has('metric')) compare.set('metric', params.get('metric') ?? '')
  const rows = beaDrivers(report, i18n)
  const scale = Math.max(1, ...rows.map(row => Math.abs(Number(row.value))))
  const prior = report.kind === 'pce' ? report.revisions[0] : null
  const rate = (n: number) => reportNumber(n, 'rate', undefined, i18n)
  const fallback = i18n.t(report.kind === 'gdp' ? 'macro.bea.gdpSummary' : 'macro.bea.pceSummary', {
    value: rate(report.headline), detail: rate(report.kind === 'gdp' ? report.demand : report.core),
  })
  const label = beaLabel(report, i18n)
  return <>
    {joint}
    <section className="report-inside" aria-label={i18n.t('macro.insideTheRelease')}>
      <div className="report-summary">
        <div className="report-lead">
          <h2>{i18n.rich('macro.insideTheReleaseValue', {
            value: <span>{gdp ? label + ' · ' + i18n.t('macro.bea.annualized') : i18n.t('macro.firstReport', { period: label })}</span>,
          })}</h2>
          <ReleaseSummary snapshot={snapshot} fallback={fallback} />
          <dl className="report-facts">
            {beaFacts(report, i18n).map(row => <div key={row.id}><dt>{row.label}</dt><dd>{reportNumber(row.value, row.unit, undefined, i18n)}</dd></div>)}
          </dl>
          <p className="md-label">
            {prior ? <>
              {i18n.t('macro.bea.monthRevisions', { period: i18n.period(prior.period, 'short') })} · {i18n.t('macro.bea.pcePrices')}{' '}
              {rate(prior.before.headline)} → {rate(prior.after.headline)} · {i18n.t('macro.bea.realSpending')}{' '}
              {rate(prior.before.realSpending)} → {rate(prior.after.realSpending)}</> :
              report.kind === 'gdp' && (report.previousEstimate ?
                <>{i18n.t(`macro.scenario.${report.previousEstimate.estimate}`)} → {i18n.t(`macro.scenario.${report.estimate}`)}
                  {' · '}{i18n.t('macro.gdp')} {rate(report.previousEstimate.headline)} → {rate(report.headline)}
                  {' · '}{i18n.t('macro.bea.privateDemand')} {rate(report.previousEstimate.demand)} → {rate(report.demand)}</> :
                i18n.t('macro.bea.firstQuarter'))}
          </p>
        </div>
        <div className="report-mix">
          <h3>{i18n.t(gdp ? 'macro.bea.gdpPoints' : 'macro.bea.pcePoints')}</h3>
          <dl>{rows.map(row => <div key={row.id}>
            <dt>{row.label}</dt>
            <dd><EffectBar value={Number(row.value)} scale={scale} />{reportNumber(row.value, row.unit, undefined, i18n)}</dd>
          </div>)}</dl>
        </div>
      </div>
      <div className="report-actions">
        <button type="button" className="md-link" aria-expanded={expanded} onClick={() => {
          setParams(changeParams(params, { breakdown: expanded ? null : view, metric: null }), { replace: true })
        }}>{i18n.t(expanded ? 'macro.hideBreakdown' : 'macro.showBreakdown')}<i className="md-chevron" /></button>
        {compare && <Link className="md-link" to={'/macro/' + report.kind + '?' + compare.toString() + '#compare'}>
          {i18n.t(report.kind === 'gdp' && report.previousEstimate ? 'macro.bea.compareEstimates' : 'macro.comparePrevious')} →
        </Link>}
        <a className="md-link" href={report.sourceUrl} target="_blank" rel="noopener noreferrer">{i18n.t('macro.bea.release')} ↗</a>
      </div>
      {expanded && <BeaBreakdown editions={[{ report, companion }]} />}
    </section>
  </>
}
