import { Link, useSearchParams } from 'react-router-dom'
import { formatUtc } from '../../utils/format'
import { ecbRatesUrl, ecbTopics, type EcbPrior, type EcbReport } from '../ecb'
import { formatReferencePeriod } from '../math'
import { Segments } from './Controls'
import { EcbProjections } from './EcbProjections'
import { dateLabel } from './format'
import { forecastRate, policyRate, rateChange } from './policyFormat'
import { changeParams } from './selection'
import { Source, StatementComparison } from './StatementComparison'
import './report.css'
import './fomc.css'
import './ecb.css'

const views = ['Rates', 'Statement', 'Projections', 'Scenarios', 'Briefing'] as const
const rates = ['headline', 'refinancing', 'lending'] as const

export function PriorForecast({ prior }: { prior?: EcbPrior }) {
  if (!prior?.projections) return null
  const label = 'Last projections · ' + dateLabel(prior.projections.releasedOn, true)
  return prior.projectionSlug ? (
    <Link className="md-link" to={'/macro/' + prior.projectionSlug + '?breakdown=projections'}>{label} →</Link>
  ) : <Source url={prior.projections.sourceUrl}>{label}</Source>
}

function Rates({ meetings, single }: { meetings: EcbReport[]; single: boolean }) {
  const rows: (EcbReport | EcbReport['previous'])[] = single ? [meetings[0].previous, ...meetings] : meetings
  return (
    <>
      <div className="report-caption"><h3>Key policy rates</h3><span>Changes from each preceding decision</span>
        <span><Source url={ecbRatesUrl}>Rate history</Source></span>
      </div>
      <table className="fed-table ecb-rates">
        <caption className="sr-only">ECB policy rates and effective dates</caption>
        <thead><tr><th scope="col">Decision<small>Effective</small></th><th scope="col">Deposit</th>
          <th scope="col">MRO</th><th scope="col">Lending</th></tr></thead>
        <tbody>
          {rows.map(r => <tr key={r.publishedAt}>
            <th scope="row"><Source url={r.sourceUrl}>{dateLabel(r.publishedAt, true)}</Source>
              <small>{dateLabel(r.effectiveOn, true)}</small></th>
            {rates.map(key => <td key={key} className="md-mono">{policyRate(r[key])}
              {'previous' in r && <small>{rateChange(r[key] - r.previous[key])}</small>}</td>)}
          </tr>)}
        </tbody>
      </table>
      <div className="report-context">
        <div>
          <strong>Deposit facility</strong>
          <p>Banks earn this rate on overnight deposits. It steers short-term rates and is the basis for the forecast surprise.</p>
        </div>
        <div>
          <strong>Borrowing above the deposit rate</strong>
          <p>Main refinancing operations (MRO) provide weekly funding. The marginal lending facility provides overnight credit.</p>
          {meetings.length <= 2 && meetings.map(r => <p key={r.publishedAt}>{dateLabel(r.publishedAt, true)} · Weekly{' '}
            {r.refinancing - r.headline} bp · Overnight {r.lending - r.headline} bp</p>)}
        </div>
      </div>
      <p className="report-explainer">The date below each decision is when the rates took effect. A hold keeps the previous effective date.
        {' '}One basis point (bp) is 0.01 percentage points.</p>
    </>
  )
}

function Briefing({ meetings }: { meetings: EcbReport[] }) {
  return (
    <>
      <div className="report-caption"><h3>Credit conditions</h3><span>As reported at the press conference</span></div>
      <table className="fed-table ecb-credit">
        <caption className="sr-only">Loan rates and annual lending growth by conference</caption>
        <thead><tr><th scope="col">Briefing</th><th scope="col">Measure</th><th scope="col">Firms</th><th scope="col">Mortgages</th></tr></thead>
        {meetings.map(r => {
          const qa = r.briefing
          return <tbody key={r.publishedAt}>
            {qa ? <>
              <tr><th scope="rowgroup" rowSpan={2}><Source url={qa.sourceUrl}>{dateLabel(qa.startsAt, true)}</Source></th>
                <th scope="row">New loans<small>{formatReferencePeriod(qa.ratesMonth, 'short')}</small></th>
                <td className="md-mono">{forecastRate(qa.firmRate)}</td><td className="md-mono">{forecastRate(qa.mortgageRate)}</td></tr>
              <tr><th scope="row">Growth y/y<small>{formatReferencePeriod(qa.growthMonth, 'short')}</small></th>
                <td className="md-mono">{forecastRate(qa.firmGrowth)}</td><td className="md-mono">{forecastRate(qa.mortgageGrowth)}</td></tr>
            </> : <tr><th scope="row">{dateLabel(r.publishedAt, true)}</th><td colSpan={3}>Briefing unavailable</td></tr>}
          </tbody>
        })}
      </table>
      <p className="report-explainer">New loans show the average borrowing rate. Growth compares outstanding lending with a year earlier.
        Loan volumes and rates can refer to different months.</p>
      <div className="report-caption ecb-notes"><h3>Press conference and later account</h3></div>
      <p className="md-note">The briefing started 30 minutes after the decision. Support describes what the President disclosed.
        The later account summarises the discussion and was unavailable at the decision.</p>
      {meetings.map(r => (
        <div className="report-context fed-pair" key={r.publishedAt}>
          <div>
            <strong>Briefing · {dateLabel(r.publishedAt, true)}</strong>
            {r.briefing ? <>
              <p>{r.briefing.support ? 'Council support · ' + r.briefing.support : 'No level of support specified.'}</p>
              <p>{r.briefing.note}</p>
              <Source url={r.briefing.sourceUrl}>Q&amp;A · {formatUtc(r.briefing.startsAt)}</Source>
            </> : <p>Briefing unavailable in this snapshot.</p>}
          </div>
          <div>
            <strong>Meeting account{r.account && ' · ' + dateLabel(r.account.releasedOn, true)}</strong>
            {r.account ? <>
              <p>{r.account.note}</p>
              <Source url={r.account.sourceUrl}>Read account</Source>
            </> : <p>No account in this snapshot.</p>}
            <p>Verified {formatUtc(r.verifiedAt)}</p>
          </div>
        </div>
      ))}
    </>
  )
}

export function EcbBreakdown({ meetings, prior, history = false, total = 1 }: {
  meetings: EcbReport[]
  prior?: EcbPrior
  history?: boolean
  total?: number
}) {
  const [params, setParams] = useSearchParams()
  const view = views.find(name => name.toLowerCase() === params.get('breakdown')) ?? 'Rates'
  const projections = meetings.flatMap(r => r.projections ? [r.projections] : [])
  const missing = meetings.filter(r => !r.projections)
  if (projections.length && prior?.projections) projections.unshift(prior.projections)
  return (
    <div className="report-detail fed-detail ecb-detail">
      <div className="md-between report-controls">
        <Segments label="Decision breakdown" options={views} value={view} onChange={value => {
          setParams(changeParams(params, { breakdown: value.toLowerCase() }), { replace: true })
        }} />
        {meetings.length !== total && <span className="md-label">{meetings.length} of {total} decisions available</span>}
      </div>
      {view === 'Rates' && <Rates meetings={meetings} single={!history && total === 1} />}
      {view === 'Statement' && <StatementComparison statements={meetings} prior={prior?.statement}
        history={history} labels={ecbTopics} defaultTopic="inflation" />}
      {view === 'Briefing' && <Briefing meetings={meetings} />}
      {(view === 'Projections' || view === 'Scenarios') && <>
        {missing.length > 0 && (
          <div className="fed-missing">
            <p>No new projections {history ? 'at ' + String(missing.length) + ' of ' + String(meetings.length) + ' meetings' :
              'on ' + missing.map(r => dateLabel(r.publishedAt, true)).join(' or ')}.</p>
            <PriorForecast prior={prior} />
            {!prior?.projections && (!history || !projections.length) && <Link className="md-link"
              to={'/macro/ecb?meeting=projections&breakdown=' + view.toLowerCase() + '&history=all#decision'}>Meetings with projections →</Link>}
          </div>
        )}
        {projections.length > 0 && <EcbProjections releases={projections} history={history} scenarios={view === 'Scenarios'} />}
      </>}
    </div>
  )
}
