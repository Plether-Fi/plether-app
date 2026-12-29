import { Link, useSearchParams } from 'react-router-dom'
import { formatUtc } from '../../utils/format'
import { estimateNames, isBeaReport, type JointRelease } from '../bea'
import { formatReferencePeriod } from '../math'
import type { MacroEventSnapshot } from '../types'
import type { MacroEventViewModel } from '../viewModel'
import { BeaBreakdown } from './BeaBreakdown'
import { beaDrivers, beaFacts, beaLabel } from './beaRows'
import { reportNumber } from './reportRows'
import { ReleaseSummary } from './ReportSummary'
import { EffectBar } from './ReportTable'
import { changeParams } from './selection'

export function CompanionLink({ other }: { other: JointRelease }) {
  const title = other.catalyst === 'gdp' ? 'GDP · ' + estimateNames[other.estimate] : 'PCE prices'
  return <Link className="md-link" to={'/macro/' + other.slug}>
    {title} · {formatReferencePeriod(other.referencePeriod, 'short')}
    {other.actual != null && ' · ' + reportNumber(other.actual, 'rate') + (other.catalyst === 'gdp' ? ' ann.' : ' m/m')} →
  </Link>
}

export function InsideBea({ snapshot, vm }: { snapshot: MacroEventSnapshot; vm: MacroEventViewModel }) {
  const [params, setParams] = useSearchParams()
  const { event, companion, previousEventSlug: previous } = snapshot
  const report = event.values.report
  const upcoming = vm.phase === 'upcoming' || vm.phase === 'live_waiting'
  const gdp = event.catalyst === 'gdp'
  const joint = companion && (
    <div className="report-preview">
      <span>{upcoming ? 'Scheduled together' : companion.actual != null && event.values.firstActual ? 'Released together' : 'Same release time'}
        {(upcoming || vm.metrics) && ' · One PLXY window covers both reports.'}</span>
      <CompanionLink other={companion} />
    </div>
  )
  if (!isBeaReport(report) || !event.values.firstActual || upcoming) {
    return <>
      {joint}
      <div className="report-preview">
        {upcoming ? <span>{gdp ? 'Watch consumer spending, inventories, trade and private demand.' :
          'Watch core inflation, real spending and revisions to prior months.'}</span> :
          <span role="status">Breakdown {event.liveEnabled && vm.isLiveWindow ? 'pending' : 'unavailable'} · Checked {formatUtc(event.checkedAt)}</span>}
        {previous && <Link className="md-link" to={'/macro/' + previous}>Previous report →</Link>}
      </div>
    </>
  }
  const expanded = params.has('breakdown')
  const view = params.get('breakdown') ?? (gdp ? 'contributions' : 'prices')
  const compare = previous && new URLSearchParams({ a: previous, b: event.slug, breakdown: view })
  if (compare && params.has('metric')) compare.set('metric', params.get('metric') ?? '')
  const rows = beaDrivers(report)
  const scale = Math.max(1, ...rows.map(row => Math.abs(Number(row.value))))
  const prior = report.kind === 'pce' ? report.revisions[0] : null
  const fallback = report.kind === 'gdp' ?
    'Real GDP grew at an annualized rate of ' + reportNumber(report.headline, 'rate') +
    '. Private domestic demand grew at ' + reportNumber(report.demand, 'rate') + '.' :
    'Monthly PCE inflation was ' + reportNumber(report.headline, 'rate') +
    '. Excluding food and energy, prices changed by ' + reportNumber(report.core, 'rate') + '.'
  return <>
    {joint}
    <section className="report-inside" aria-label="Inside the release">
      <div className="report-summary">
        <div className="report-lead">
          <h2>Inside the release <span>{beaLabel(report)} · {gdp ? 'Annualized' : 'First report'}</span></h2>
          <ReleaseSummary snapshot={snapshot} fallback={fallback} />
          <dl className="report-facts">
            {beaFacts(report).map(row => <div key={row.id}><dt>{row.label}</dt><dd>{reportNumber(row.value, row.unit)}</dd></div>)}
          </dl>
          <p className="md-label">
            {prior ? <>{formatReferencePeriod(prior.period, 'short')} revisions · PCE prices{' '}
              {reportNumber(prior.before.headline, 'rate')} → {reportNumber(prior.after.headline, 'rate')} · Real spending{' '}
              {reportNumber(prior.before.realSpending, 'rate')} → {reportNumber(prior.after.realSpending, 'rate')}</> :
              report.kind === 'gdp' && (report.previousEstimate ?
                estimateNames[report.previousEstimate.estimate] + ' → ' + estimateNames[report.estimate] + ' · GDP ' +
                  reportNumber(report.previousEstimate.headline, 'rate') + ' → ' + reportNumber(report.headline, 'rate') +
                  ' · Private demand ' + reportNumber(report.previousEstimate.demand, 'rate') + ' → ' + reportNumber(report.demand, 'rate') :
                'First estimate for this quarter. Private demand combines consumer spending and fixed investment.')}
          </p>
        </div>
        <div className="report-mix">
          <h3>{gdp ? 'Real GDP growth' : 'PCE inflation'} · percentage points</h3>
          <dl>{rows.map(row => <div key={row.id}>
            <dt>{row.label}</dt>
            <dd><EffectBar value={Number(row.value)} scale={scale} />{reportNumber(row.value, row.unit)}</dd>
          </div>)}</dl>
        </div>
      </div>
      <div className="report-actions">
        <button type="button" className="md-link" aria-expanded={expanded} onClick={() => {
          setParams(changeParams(params, { breakdown: expanded ? null : view, metric: null }), { replace: true })
        }}>{expanded ? 'Hide breakdown' : 'Show breakdown'}<i className="md-chevron" /></button>
        {compare && <Link className="md-link" to={'/macro/' + report.kind + '?' + compare.toString() + '#compare'}>
          {gdp && report.kind === 'gdp' && report.previousEstimate ? 'Compare estimates' : 'Compare previous'} →
        </Link>}
        <a className="md-link" href={report.sourceUrl} target="_blank" rel="noopener noreferrer">BEA release ↗</a>
      </div>
      {expanded && <BeaBreakdown editions={[{ report, companion }]} />}
    </section>
  </>
}
