import { Link, useSearchParams } from 'react-router-dom'
import { formatUtc } from '../../utils/format'
import { formatReferencePeriod } from '../math'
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
          <span>{payroll ? 'Watch private hiring, pay and prior revisions.' :
            producer ? 'Watch goods prices, trade margins and revisions to prior months.' :
              'Watch core inflation, shelter and energy. BLS releases Real Earnings alongside CPI.'}</span>
          {previous && <Link className="md-link" to={'/macro/' + previous}>Previous report →</Link>}
        </div>
      )
    }
    return firstActual && (
      <p className="report-preview" role="status">
        {payroll ? 'Industry detail' : producer ? 'PPI breakdown' : 'CPI breakdown'} {event.liveEnabled && vm.isLiveWindow ? 'pending' : 'unavailable'} · Checked {formatUtc(event.checkedAt)}
      </p>
    )
  }
  const expanded = params.has('breakdown')
  const view = params.get('breakdown') ?? (payroll ? 'industries' : producer ? 'final-demand' : 'components')
  const rows = mainRows(report)
  const facts = reportFacts(report)
  const revision = facts.find(row => row.revision)?.revision
  const scale = Math.max(1, ...rows.map(row => Math.abs(Number(row.value))))
  const comparison = previous && new URLSearchParams({ a: previous, b: event.slug, breakdown: view })
  const metric = params.get('metric')
  if (producer && comparison && metric) comparison.set('metric', metric)
  return (
    <section className="report-inside" aria-label="Inside the release">
      <div className="report-summary">
        <div className="report-lead">
          <h2>Inside the release <span>{formatReferencePeriod(report.referencePeriod)} · First report</span></h2>
          <ReleaseSummary snapshot={snapshot} fallback={reportSummary(report)} />
          <dl className="report-facts">
            {facts.map(row => (
              <div key={row.id}>
                <dt>{row.revision?.was === null ? 'Prior month · first print' : row.label}</dt>
                <dd>{row.revision?.was === null ? reportNumber(row.revision.now, 'rate') : reportNumber(row.value, row.unit)}</dd>
              </div>
            ))}
          </dl>
          {revision && <p className="md-label">
            {formatReferencePeriod(revision.period, 'short')} · {revisionText(revision)}
            {cpi && <> · Latest CPI at release · {formatReferencePeriod(cpi.referencePeriod, 'short')} {reportNumber(cpi.monthly, 'rate')}
              {cpi.referencePeriod < report.referencePeriod && ' · ' + formatReferencePeriod(report.referencePeriod, 'short') + ' CPI pending'}</>}
          </p>}
          {report.kind === 'cpi' && (report.annual === 'missing_base' || report.coreAnnual === 'missing_base') &&
            <p className="md-label">BLS lacks the {formatReferencePeriod(priorMonth(report.referencePeriod, 12))} base for annual comparisons.</p>}
        </div>
        <div className="report-mix">
          <h3>{payroll ? 'Monthly jobs · thousands' : producer ? 'Monthly change by sector · %' : 'Effect on CPI · percentage points'}</h3>
          <dl>
            {rows.map(row => (
              <div key={row.id}>
                <dt>{row.label}</dt>
                <dd><EffectBar value={Number(row.value)} scale={scale} />{reportNumber(row.value, row.unit)}</dd>
              </div>
            ))}
          </dl>
        </div>
      </div>
      <div className="report-actions">
        <button type="button" className="md-link" aria-expanded={expanded} onClick={() => {
          setParams(changeParams(params, { breakdown: expanded ? null : view, metric: null }), { replace: true })
        }}>{expanded ? 'Hide breakdown' : 'Show breakdown'}<i className="md-chevron" /></button>
        {comparison && <Link className="md-link" to={'/macro/' + report.kind + '?' + comparison.toString() + '#compare'}>Compare previous →</Link>}
        <a className="md-link" href={report.sourceUrl} target="_blank" rel="noopener noreferrer">BLS release ↗</a>
      </div>
      {expanded && <ReportBreakdown report={{ ...report, jobsDay: snapshot.jobsDay, cpiAtRelease: cpi }} />}
    </section>
  )
}
