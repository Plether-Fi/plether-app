import { Link, useSearchParams } from 'react-router-dom'
import { formatUtc } from '../../utils/format'
import { bojTopics, tokyoDate, type BojPrior, type BojReport } from '../boj'
import { formatReferencePeriod } from '../math'
import { BojOutlook } from './BojOutlook'
import { BojVotes } from './BojVotes'
import { Segments } from './Controls'
import { dateLabel, timeLabel } from './format'
import { policyRate, rateChange } from './policyFormat'
import { changeParams } from './selection'
import { Source, StatementComparison } from './StatementComparison'
import './report.css'
import './fomc.css'
import './ecb.css'
import './boj.css'

const views = ['Rates', 'Votes', 'Statement', 'Projections', 'Records'] as const
const rates = ['headline', 'deposit', 'lending'] as const
const tokyoTime = new Intl.DateTimeFormat('en-GB', { timeZone: 'Asia/Tokyo', timeStyle: 'short' })

export function LastOutlook({ prior }: { prior?: BojPrior }) {
  if (!prior?.projections) return null
  const label = 'Last Outlook · ' + dateLabel(prior.projections.publishedAt, true)
  return prior.projectionSlug ? (
    <Link className="md-link" to={'/macro/' + prior.projectionSlug + '?breakdown=projections'}>{label} →</Link>
  ) : <Source url={prior.projections.sourceUrl}>{label}</Source>
}

function Rates({ meetings, single }: { meetings: BojReport[]; single: boolean }) {
  const rows: (BojReport | BojReport['previous'])[] = single ? [meetings[0].previous, ...meetings] : meetings
  return (
    <>
      <div className="report-caption"><h3>Policy rates</h3><span>Changes from each preceding decision</span></div>
      <table className="fed-table ecb-rates">
        <caption className="sr-only">BoJ rates and effective dates</caption>
        <thead><tr><th scope="col">Decision<small>Effective</small></th><th scope="col">Target</th>
          <th scope="col">Deposit</th><th scope="col">Loan</th></tr></thead>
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
        <div><strong>Overnight target</strong>
          <p>The Bank aims to keep the uncollateralized overnight call rate around this level. A hold keeps the previous effective date.</p></div>
        <div><strong>Deposit and loan rates</strong>
          <p>The deposit rate applies to eligible balances beyond required reserves. The basic loan rate applies to borrowing under the complementary lending facility.</p></div>
      </div>
      <div className="report-caption"><h3>Bond purchases and fund sales</h3><span>Approximate plans in ¥ billion</span></div>
      <table className="fed-table ecb-rates boj-operations">
        <caption className="sr-only">Planned monthly Japanese government bond purchases and annual fund sales</caption>
        <thead><tr><th scope="col">Decision</th><th scope="col">JGB<small>Monthly</small></th>
          <th scope="col">ETF<small>Annual</small></th><th scope="col">J-REIT<small>Annual</small></th></tr></thead>
        <tbody>{meetings.map(({ publishedAt, operations: op }) => (
          <tr key={publishedAt}>
            <th scope="row">{dateLabel(publishedAt, true)}</th>
            <td className="md-mono">{op.monthlyJgb.toLocaleString('en-US')}
              <small>{op.quarterlyReduction ? '−' + String(op.quarterlyReduction) : 'Unchanged'}</small></td>
            <td className="md-mono">{op.annualEtf}</td>
            <td className="md-mono">{op.annualReit}</td>
          </tr>
        ))}</tbody>
      </table>
      <p className="report-explainer">JGB figures show planned monthly purchases of Japanese government bonds and the change from the previous quarter.
        Annual sales of exchange-traded funds and real estate investment trusts use book value.</p>
      <ol className="fed-chronology boj-log">{meetings.map(({ operations: op, publishedAt }, i) => {
        const earlier = i > 0 ? meetings[i - 1].operations : undefined
        if (earlier?.planUrl === op.planUrl && earlier.quarterlyReduction === op.quarterlyReduction && earlier.salesUrl === op.salesUrl) return null
        return <li key={publishedAt}>
          <div>{dateLabel(publishedAt, true)}</div>
          <div><p><Source url={op.planUrl}>Bond plan</Source> · {op.plan}</p>
            <p><Source url={op.salesUrl}>Fund sales</Source>{op.nextEtf && <>
              {' '}· ETF sales rise to about ¥{op.nextEtf.annual}bn per year from {formatReferencePeriod(op.nextEtf.from)}.</>}</p></div>
        </li>
      })}</ol>
    </>
  )
}

function Records({ meetings }: { meetings: BojReport[] }) {
  return (
    <>
      <div className="report-caption"><h3>Decision and meeting records</h3><span>Tokyo time (JST) · UTC +9</span></div>
      <p className="md-note">Only the decision and any new Bank’s View were available at the announcement.
        The transcript, anonymous opinions and minutes appeared later. Notes summarize individual views.</p>
      <ol className="fed-chronology boj-log">
        {meetings.map(({ publishedAt, sourceUrl, releasePage, conference, opinions, minutes, verifiedAt }) => (
          <li key={publishedAt}>
            <div><strong>{dateLabel(publishedAt, true)}</strong>
              <p>{tokyoTime.format(new Date(publishedAt))} JST · {timeLabel(publishedAt)} UTC</p>
              <Source url={sourceUrl + '#page=' + String(releasePage)}>Release time · p. {releasePage}</Source></div>
            <div>
              {conference ? <p><Source url={conference.sourceUrl}>Transcript (JA) · {dateLabel(conference.transcriptOn, true)}</Source>
                {' '}· {conference.speaker} spoke at {tokyoTime.format(new Date(conference.startsAt))} JST for about {conference.duration} minutes.</p>
                : <p>No press transcript in this snapshot.</p>}
              {opinions ? <p><Source url={opinions.sourceUrl}>Summary of Opinions · {dateLabel(tokyoDate(opinions.publishedAt), true)}</Source>
                {' '}· {opinions.note}</p> : <p>No Summary of Opinions in this snapshot.</p>}
              {minutes ? <p><Source url={minutes.sourceUrl}>Minutes · {dateLabel(tokyoDate(minutes.publishedAt), true)}</Source>
                {' '}· {minutes.note}</p> : <p>No minutes in this snapshot.</p>}
              <small>Verified {formatUtc(verifiedAt)}</small>
            </div>
          </li>
        ))}
      </ol>
    </>
  )
}

export function BojBreakdown({ meetings, prior, history = false, total = 1 }: {
  meetings: BojReport[]
  prior?: BojPrior
  history?: boolean
  total?: number
}) {
  const [params, setParams] = useSearchParams()
  const view = views.find(name => name.toLowerCase() === params.get('breakdown')) ?? 'Rates'
  const projections = meetings.flatMap(r => r.projections ? [r.projections] : [])
  const missing = meetings.filter(r => !r.projections)
  const viewsAtDecision = prior?.projections && prior.projections.publishedAt === prior.statement?.publishedAt
    ? [prior.projections, ...projections] : projections
  const releases = prior?.projections && projections.length ? [prior.projections, ...projections] : projections
  return (
    <div className="report-detail fed-detail boj-detail">
      <div className="md-between report-controls">
        <Segments label="Decision breakdown" options={views} value={view} onChange={value => {
          setParams(changeParams(params, { breakdown: value.toLowerCase() }), { replace: true })
        }} />
        {meetings.length !== total && <span className="md-label">{meetings.length} of {total} decisions available</span>}
      </div>
      {view === 'Rates' && <Rates meetings={meetings} single={!history && total === 1} />}
      {view === 'Votes' && <BojVotes meetings={meetings} />}
      {view === 'Records' && <Records meetings={meetings} />}
      {view === 'Statement' && <>
        {viewsAtDecision.length > 0 && <div className="fed-sources"><span>Includes the same-day Bank’s View</span>
          {viewsAtDecision.map(p => <Source key={p.publishedAt} url={p.sourceUrl}>{dateLabel(p.publishedAt, true)}</Source>)}
        </div>}
        <StatementComparison statements={meetings} prior={prior?.statement} history={history} labels={bojTopics} defaultTopic="guidance" />
      </>}
      {view === 'Projections' && <>
        {missing.length > 0 && (
          <div className="fed-missing">
            <p>No new Outlook {history ? 'at ' + String(missing.length) + ' of ' + String(meetings.length) + ' meetings' :
              'on ' + missing.map(r => dateLabel(r.publishedAt, true)).join(' or ')}.</p>
            <LastOutlook prior={prior} />
            {!prior?.projections && (!history || !projections.length) && <Link className="md-link"
              to="/macro/boj?meeting=projections&breakdown=projections&history=all#decision">Meetings with projections →</Link>}
          </div>
        )}
        {releases.length > 0 && <BojOutlook releases={releases} history={history} />}
      </>}
    </div>
  )
}
