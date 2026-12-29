import { Link, useSearchParams } from 'react-router-dom'
import { formatUtc } from '../../utils/format'
import { formatReferencePeriod } from '../math'
import { revisionSeries, type RevisionId } from '../ppi'
import { industryRounding, priorMonth, type BlsReport } from '../report'
import type { MacroSeriesReleaseRow } from '../types'
import { Choice, Segments } from './Controls'
import { ppiFields, ppiViews } from './ppiRows'
import { ReportHistory, ReportTable } from './ReportTable'
import { breadthText, cpiViews, payrollViews, priceFields, reportNumber, type ReportData, type ReportField, type ReportView } from './reportRows'
import { changeParams } from './selection'
import './report.css'

const descriptions: Record<ReportView, string> = {
  Industries: 'Monthly change in thousands of jobs. The 14 industries are ranked by size of change. Indented rows are already included in their parents.',
  Revisions: 'BLS revises the two preceding months. The combined revision is separate from the new jobs figure. The three-month average uses the two revised estimates.',
  'Pay & hours': 'Private nonfarm employees. Earnings are in current dollars. The mix of jobs and the length of the workweek can both affect pay.',
  Households: 'The household survey counts people. Changes in employment and involuntary part-time work are in thousands. U-6 includes marginally attached and involuntary part-time workers.',
  Components: 'Food, energy and core cover the whole index. Each indented category is included in its parent. BLS rounds and adjusts series separately, so components may not add up exactly.',
  Spending: 'Eight spending groups describe the same basket another way. Counts use the reported monthly rates and give each group equal weight.',
  'Real pay': 'Jobs day shows nominal pay as first reported. BLS publishes Real Earnings with CPI, using CPI-U for all private employees and CPI-W for production and nonsupervisory workers. Rounding and revisions can affect the comparison.',
  Trend: 'Annualized rates compound the change between seasonally adjusted index levels over three or six months. A dash means the series lacks a complete window. The index base is 1982–84 = 100.',
  'Final demand': 'Goods, services and construction make up final demand. The exclusion indexes overlap those sectors. Each rate measures a change in its own index. Adding rates or multiplying them by December weights does not give a published contribution.',
  Products: 'Selected products sit inside their parent categories. Trade margins measure the difference between selling and acquisition prices. Fuel retail margins can rise when gasoline prices fall.',
  'Service watch': 'Some producer prices inform BEA estimates of personal consumption expenditures (PCE). Coverage, weights and timing differ. These eight series alone cannot predict PCE inflation.',
  Inputs: 'Intermediate demand tracks purchases used in production. Each group has a separate index. These purchases are outside the final demand total.',
}
const sources: Record<Exclude<ReportView, 'Trend'>, string> = {
  Industries: 'Summary B and Table B-1', Revisions: 'Revision note and Summary B',
  'Pay & hours': 'Summary B and Tables B-2 to B-4 and B-8', Households: 'Summary A and Tables A-1, A-8 and A-15',
  Components: 'Tables 1 and 6', Spending: 'Table 6', 'Real pay': 'Real Earnings, Tables A-1 and A-2',
  'Final demand': 'Tables A and 1', Products: 'Tables 1 and 2', 'Service watch': 'Table 2', Inputs: 'Tables B, C and 1',
}
const viewKeys: Record<ReportView, string> = {
  Industries: 'industries', Revisions: 'revisions', 'Pay & hours': 'pay-hours', Households: 'households',
  Components: 'components', Spending: 'spending', 'Real pay': 'real-pay', Trend: 'trend',
  'Final demand': 'final-demand', Products: 'products', 'Service watch': 'services', Inputs: 'inputs',
}

function ReportContext({ report: r, view, pair }: { report: ReportData; view: Exclude<ReportView, 'Trend'>; pair: boolean }) {
  const period = formatReferencePeriod(r.referencePeriod, 'short')
  const annualGap = r.kind === 'cpi' && (view === 'Real pay' ? r.realEarnings?.annual === 'missing_base' :
    r.annual === 'missing_base' || r.coreAnnual === 'missing_base')
  const real = view === 'Real pay' && r.kind === 'cpi'
  const source = real ? r.realEarnings?.sourceUrl : r.sourceUrl
  return (
    <div>
      {pair && <strong>{period}</strong>}
      {annualGap && <p>Annual comparison unavailable. BLS lacks the {formatReferencePeriod(priorMonth(r.referencePeriod, 12))} base.</p>}
      {view === 'Components' && r.kind === 'cpi' && Object.values(r.components).some(c => c.monthly === 'unavailable') &&
        <p>— BLS did not publish a monthly rate for every category. The reported effects remain available.</p>}
      {view === 'Pay & hours' && r.kind === 'nfp' && r.pay.monthly === 'not_stated' &&
        <p>— BLS reported the hourly change in cents only.</p>}
      {view === 'Industries' && r.kind === 'nfp' && industryRounding(r) !== 0 &&
        <p>Rounding difference between total jobs and the 14 industry rows · {reportNumber(industryRounding(r), 'jobs')}</p>}
      {r.note && !real && <p>{r.note}</p>}
      {r.kind === 'ppi' && view === 'Final demand' && <>
        {pair && <p>{r.drivers}</p>}
        {r.cpiAtRelease && <p><Link className="md-link" to={'/macro/' + r.cpiAtRelease.slug}>
          Latest CPI at release · {formatUtc(r.cpiAtRelease.publishedAt)} →
        </Link></p>}
      </>}
      {r.kind === 'ppi' && view === 'Revisions' && <p>
        <a className="md-link" href={r.previousRelease.sourceUrl} target="_blank" rel="noopener noreferrer">
          Previous Table A · {formatUtc(r.previousRelease.publishedAt)} ↗
        </a>
      </p>}
      {real && (r.jobsDay ? (
        <>
          {r.jobsDay.monthly === 'not_stated' && <p>— BLS reported the hourly change in cents only.</p>}
          <p><Link className="md-link" to={'/macro/' + r.jobsDay.slug + '?breakdown=pay-hours'}>
            Payrolls · {formatUtc(r.jobsDay.publishedAt)} →
          </Link></p>
        </>
      ) : <p>Earlier payroll details unavailable.</p>)}
      {source ? (
        <a className="md-link" href={source} target="_blank" rel="noopener noreferrer">
          BLS · {r.kind === 'ppi' && view === 'Revisions' ? 'New Table A' : sources[view]} ↗
        </a>
      ) : <p>Real Earnings unavailable for this release.</p>}
      <p>Published {formatUtc(r.publishedAt)} · Verified {formatUtc(r.verifiedAt)}</p>
    </div>
  )
}

function viewFact(r: BlsReport, view: ReportView) {
  if (view === 'Industries' && r.kind === 'nfp') {
    return 'Private diffusion ' + reportNumber(r.privateDiffusion, 'index') + ' · Manufacturing ' +
      reportNumber(r.manufacturingDiffusion, 'index') + ' · 3-month average ' + reportNumber(r.threeMonthAverage, 'jobs')
  }
  if (r.kind === 'ppi' && view === 'Final demand') return 'Relative importance as of ' + formatReferencePeriod(r.weightsAsOf, 'short')
  const weights = 'Weights from ' + formatReferencePeriod(priorMonth(r.referencePeriod), 'short')
  if (view === 'Spending' && r.kind === 'cpi') return breadthText(r) + ' · ' + weights
  if (view === 'Components') return weights
  return null
}

function producerCaption(view: ReportView, field: ReportField) {
  if (view === 'Revisions') return 'Monthly revisions · percentage points'
  if (field === 'Weight') return 'Relative importance · % of final demand'
  if (field === 'Annual') return '12-month change · unadjusted'
  return view === 'Products' || view === 'Service watch' ? 'Monthly change · SA or NSA as published' :
    'Monthly change · seasonally adjusted'
}

function ProducerControls({ view, field, update }: {
  view: ReportView
  field: ReportField
  update: (view: ReportView, metric: string) => void
}) {
  if (view === 'Revisions') return (
    <Choice label="Revision series" value={field} onChange={value => { update(view, value) }}>
      {Object.entries(revisionSeries).map(([id, [, label]]) => <option key={id} value={id}>{label}</option>)}
    </Choice>
  )
  return <Segments label="PPI measure" options={ppiFields(view)} value={field} onChange={value => { update(view, value) }} />
}

export function ReportBreakdown({ report, compare, history, ppiEditions }: {
  report: ReportData
  compare?: ReportData
  history?: MacroSeriesReleaseRow[]
  ppiEditions?: MacroSeriesReleaseRow[]
}) {
  const [params, setParams] = useSearchParams()
  const series = !!compare || !!history
  const payroll = report.kind === 'nfp'
  const producer = report.kind === 'ppi'
  const views: readonly ReportView[] = payroll ? payrollViews : producer ? ppiViews :
    report.indexes && series ? [...cpiViews, 'Trend'] : cpiViews
  const view = views.find(option => viewKeys[option] === params.get('breakdown')) ?? views[0]
  const fields: readonly ReportField[] = producer ? ppiFields(view) : priceFields
  const field = fields.find(option => option.toLowerCase() === params.get('metric')?.toLowerCase()) ?? fields[0]
  const prices = view === 'Components' || view === 'Spending'
  const revisions = producer && view === 'Revisions'
  const update = (breakdown: ReportView, metric: string) => {
    const options: readonly string[] = producer ? ppiFields(breakdown) : priceFields
    const keepMetric = producer || (series && (breakdown === 'Components' || breakdown === 'Spending'))
    setParams(changeParams(params, {
      breakdown: viewKeys[breakdown], metric: keepMetric && options.includes(metric) && metric !== options[0] ? metric.toLowerCase() : null,
      history: history && view !== breakdown ? 'all' : params.get('history'),
    }), { replace: true })
  }
  return (
    <div className="report-detail">
      <div className="md-between report-controls">
        <Segments label="Report breakdown" options={views} value={view} onChange={value => { update(value, field) }} />
        {producer && <ProducerControls view={view} field={field} update={update} />}
        {series && prices && <Segments label="CPI measure" options={priceFields} value={field}
          onChange={value => { update(view, value) }} />}
      </div>
      {!history && (!producer || field === 'Weight') && viewFact(report, view) && <div className="report-highlights">
        {[report, compare].map(r => r && (
          <p key={r.referencePeriod}>{compare && <b>{formatReferencePeriod(r.referencePeriod, 'short')} · </b>}{viewFact(r, view)}</p>
        ))}
      </div>}
      <div className="report-caption">
        <h3>{revisions ? revisionSeries[field as RevisionId][1] : view === 'Service watch' ? 'Service watchlist' :
          prices && series ? field === 'Weight' ? 'Prior weight' : field === 'Rate' ? 'Monthly change' : 'Effect on all items' : view}</h3>
        <span>{producer ? producerCaption(view, field) :
          view === 'Trend' && report.indexes ? 'Index data as of ' + formatUtc(report.indexes.asOf) + ' · May include revisions' :
          prices ? 'Monthly rates seasonally adjusted unless marked NSA' : 'Seasonally adjusted'}</span>
        {compare && !history && <span>B − A is the second value minus the first</span>}
      </div>
      {history ? (
        <ReportHistory report={report} releases={history} view={view} field={field} viewKey={viewKeys[view]} ppiEditions={ppiEditions} />
      ) : <ReportTable key={view} report={report} compare={compare} view={view} field={compare || producer ? field : 'Effect'} />}
      <p className="report-explainer">{revisions ? history ?
        'The first print stays fixed. Later reports can revise up to four months, with older changes possible when BLS updates seasonal factors.' :
        'Each revision compares the previous edition with this release. BLS normally revises four months. The table also includes older changes within the preceding year. A first publication has no revision.' :
        history && view === 'Industries' ? 'Monthly changes in thousands of jobs.' :
        history && prices ? 'Each month uses the category as published in that release.' : descriptions[view]}{' '}
        {producer && (view === 'Products' || view === 'Service watch') && field === 'Monthly' &&
          'SA means seasonally adjusted. NSA means unadjusted. Differences are omitted when the adjustment changes.'}
        {view === 'Service watch' && <> <a className="md-link" href="https://www.bea.gov/resources/methodologies/nipa-handbook/pdf/chapter-05.pdf"
          target="_blank" rel="noopener noreferrer">BEA price sources ↗</a></>}
        {!history && view === 'Industries' && 'Diffusion above 50 means more industries expanded than contracted. Unchanged industries count half.'}
        {prices && 'Rates measure each category’s own monthly change. Effects are percentage points (pp) of all-items CPI. NSA means the rate has no seasonal adjustment.'}
      </p>
      {view === 'Trend' ? (
        <div className="report-context">
          <div>
            <a className="md-link" href="https://fred.stlouisfed.org/data/CPIAUCSL" target="_blank" rel="noopener noreferrer">BLS via FRED · All items ↗</a>
            <p>Verified {report.indexes && formatUtc(report.indexes.verifiedAt)}</p>
          </div>
          <div>
            <a className="md-link" href="https://fred.stlouisfed.org/data/CPILFESL" target="_blank" rel="noopener noreferrer">BLS via FRED · Core ↗</a>
            <p>Source links show the latest index data.</p>
          </div>
        </div>
      ) : history ? !revisions && (
        <p className="report-explainer">First estimates for each report month. Select a month to see the dated BLS tables.
          A dash marks an unavailable figure. {prices && 'Weights refer to the preceding month.'}
          {producer && field === 'Weight' && 'Each weight is from December of the previous year, as printed in that release.'}</p>
      ) : <div className="report-context">
        <ReportContext report={report} view={view} pair={!!compare} />
        {compare && <ReportContext report={compare} view={view} pair />}
      </div>}
    </div>
  )
}
