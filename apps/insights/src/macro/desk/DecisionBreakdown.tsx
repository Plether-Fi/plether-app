import { Link, useSearchParams } from 'react-router-dom'
import { formatUtc } from '../../utils/format'
import { statementTopics, type FomcPrior, type FomcReport } from '../fomc'
import { Segments } from './Controls'
import { dissentGroups, preference, target, voteTally, type Meeting } from './fedFormat'
import { policyRate, rateChange } from './policyFormat'
import { dateLabel } from './format'
import { changeParams } from './selection'
import { Source, StatementComparison } from './StatementComparison'
import { SepComparison } from './SepComparison'
import './report.css'
import './fomc.css'

const views = ['Decision', 'Votes', 'Statement', 'Dot plot', 'Projections'] as const
const viewKey = (name: typeof views[number]) => name === 'Dot plot' ? 'dots' : name.toLowerCase()

export function PriorProjections({ prior }: { prior?: FomcPrior }) {
  if (!prior?.projections) return null
  const label = 'Last projections · ' + dateLabel(prior.projections.publishedAt, true)
  return prior.projectionSlug ? (
    <Link className="md-link" to={'/macro/' + prior.projectionSlug + '?breakdown=dots'}>{label} →</Link>
  ) : <Source url={prior.projections.sourceUrl}>{label}</Source>
}

const rates: [string, (r: FomcReport) => string][] = [
  ['Previous range', r => target(r, true)],
  ['New range', r => target(r)],
  ['Change', r => rateChange(r.headline - r.previousUpper)],
  ['Effective', r => dateLabel(r.implementation.effectiveOn, true)],
  ['Interest on reserves', r => policyRate(r.implementation.reserveInterest)],
  ['Standing repo', r => policyRate(r.implementation.standingRepo)],
  ['Overnight reverse repo', r => policyRate(r.implementation.reverseRepo)],
  ['Reverse repo limit per counterparty', r => '$' + String(r.implementation.reverseRepoLimitBn) + 'bn'],
  ['Primary credit', r => policyRate(r.implementation.primaryCredit)],
]

function Operations({ meetings }: { meetings: Meeting[] }) {
  return (
    <div className={meetings.length === 1 ? 'fed-single' : ''}>
      <div className="report-caption"><h3>Target and administered rates</h3><span>Forecasts use the upper bound</span></div>
      <table className="fed-table fed-rates">
        <caption className="sr-only">FOMC targets and implementation rates</caption>
        <thead><tr><th scope="col">Rate or term</th>{meetings.map(({ report: r }) =>
          <th key={r.publishedAt} scope="col">{dateLabel(r.publishedAt, true)}</th>)}</tr></thead>
        <tbody>
          {rates.map(([label, read]) => <tr key={label}>
            <th scope="row">{label}</th>
            {meetings.map(({ report: r }) => <td key={r.publishedAt} className="md-mono">{read(r)}</td>)}
          </tr>)}
        </tbody>
      </table>
      <div className="report-context fed-pair">
        {meetings.map(({ report: { publishedAt, implementation: ops, conference: qa, verifiedAt } }) => (
          <div key={publishedAt}>
            <strong>{dateLabel(publishedAt, true)} · Balance sheet</strong>
            <p>{ops.purchases} {ops.reinvestment}</p>
            <p>Separate Board votes · Interest on reserves {ops.reserveVote} · Primary credit {ops.creditVote}</p>
            <Source url={ops.sourceUrl}>Implementation note</Source>
            {qa && <>
              <strong>Later Q&amp;A · {qa.speaker}</strong>
              <p>{qa.note}</p>
              <Source url={qa.sourceUrl + '#page=' + String(qa.page)}>
                {qa.preliminary ? 'Preliminary transcript' : 'Transcript'} · p. {qa.page}
              </Source>
            </>}
            <p>Decision {formatUtc(publishedAt)} · Verified {formatUtc(verifiedAt)}</p>
          </div>
        ))}
      </div>
      <p className="report-explainer">The Board votes on interest on reserves and primary credit separately from the FOMC.
        Conference notes summarize the session. They do not identify a minute or explain a particular PLXY move.</p>
    </div>
  )
}

function Dissents({ report }: { report: FomcReport }) {
  if (!report.vote.dissenters.length) return <>Unanimous</>
  return <>{dissentGroups(report).map(([label, names]) =>
    <p key={label}><b>{label}</b> · {names.join(', ')}</p>)}</>
}

function DecisionHistory({ meetings, votes }: { meetings: Meeting[]; votes: boolean }) {
  return (
    <>
      <div className="report-caption">
        <h3>{votes ? 'Dissents by preference' : 'Decisions by meeting'}</h3>
        <span>{votes ? 'Preferred change from the prior range' : 'Open a date for operations and Q&A'}</span>
      </div>
      <table className="fed-table fed-log">
        <caption className="sr-only">Meeting history</caption>
        <thead><tr>
          <th scope="col">Meeting</th><th scope="col">{votes ? 'Vote' : 'Target'}</th>
          <th scope="col">{votes ? 'Who disagreed' : 'Decision'}</th>
        </tr></thead>
        <tbody>{meetings.map(({ slug, report: r }) => (
          <tr key={slug}>
            <th scope="row"><Link className="md-link" to={'/macro/' + slug + '?breakdown=' + (votes ? 'votes' : 'decision')}>
              {dateLabel(r.publishedAt, true)}</Link></th>
            <td className="md-mono">{votes ? voteTally(r) : target(r)}<small>{rateChange(r.headline - r.previousUpper)}</small></td>
            <td>{votes ? <Dissents report={r} /> : r.takeaway}</td>
          </tr>
        ))}</tbody>
      </table>
    </>
  )
}

function memberVote(r: FomcReport, name: string) {
  const d = r.vote.dissenters.find(d => d.name === name)
  if (d) return <b>{preference(d)}</b>
  const voters = r.vote.supporters ?? r.minutes?.supporters
  if (!voters) return 'Unnamed'
  return voters.includes(name) ? 'For' : 'No vote'
}

function Votes({ meetings }: { meetings: Meeting[] }) {
  const names = new Set(meetings.flatMap(({ report: r }) => [
    ...r.vote.supporters ?? r.minutes?.supporters ?? [], ...r.vote.dissenters.map(d => d.name),
  ]))
  return (
    <div className={meetings.length === 1 && names.size ? 'fed-single' : ''}>
      <div className="report-caption">
        <h3>Policy votes</h3><span>For – against · Preferred changes use the pre-meeting range</span>
      </div>
      <div className="report-context fed-pair">
        {meetings.map(({ report: r }) => (
          <div key={r.publishedAt}>
            <strong>{dateLabel(r.publishedAt, true)} · {voteTally(r)} · {rateChange(r.headline - r.previousUpper)}</strong>
            <div><Dissents report={r} /></div>
            <Source url={r.sourceUrl}>Policy statement</Source>
            {r.minutes && <div><Source url={r.minutes.sourceUrl}>Later minutes · {dateLabel(r.minutes.releasedOn, true)}</Source></div>}
            <p>{r.vote.supporters ? 'The statement named the voters.' : r.minutes ?
              'Names of supporting voters come from the later minutes.' : 'The statement did not name supporters. No minutes in this snapshot.'}</p>
          </div>
        ))}
      </div>
      {names.size > 0 && <table className="fed-table fed-voters">
        <caption className="sr-only">Policy vote by member</caption>
        <thead><tr><th scope="col">Member</th>
          {meetings.map(({ report: r }) => <th key={r.publishedAt} scope="col">{dateLabel(r.publishedAt, true)}</th>)}
        </tr></thead>
        <tbody>{[...names].map(name => (
          <tr key={name}>
            <th scope="row">{name}</th>
            {meetings.map(({ report: r }) => <td key={r.publishedAt}>{memberVote(r, name)}</td>)}
          </tr>
        ))}</tbody>
      </table>}
      <p className="report-explainer">A vote against the statement can reflect disagreement over guidance even when the member supported the rate decision.
        {meetings.length > 1 && ' “No vote” means the member was absent from a complete roll call. “Unnamed” means individual votes are unavailable.'}</p>
    </div>
  )
}

export function DecisionBreakdown({ meetings, prior, history = false, total = 1 }: {
  meetings: Meeting[]
  prior?: FomcPrior
  history?: boolean
  total?: number
}) {
  const [params, setParams] = useSearchParams()
  const view = views.find(name => viewKey(name) === params.get('breakdown')) ?? 'Decision'
  const releases = meetings.flatMap(({ report }) => report.projections ? [report.projections] : [])
  if (releases.length && prior?.projections) releases.unshift(prior.projections)
  const noSep = meetings.filter(({ report }) => !report.projections)
  return (
    <div className="report-detail fed-detail">
      <div className="md-between report-controls">
        <Segments label="Decision breakdown" options={views} value={view} onChange={value => {
          setParams(changeParams(params, { breakdown: viewKey(value) }), { replace: true })
        }} />
        {meetings.length !== total && <span className="md-label">{meetings.length} of {total} decisions available</span>}
      </div>
      {view === 'Decision' || view === 'Votes' ? history ?
        <DecisionHistory meetings={meetings} votes={view === 'Votes'} /> :
        view === 'Votes' ? <Votes meetings={meetings} /> : <Operations meetings={meetings} /> :
        view === 'Statement' ? <StatementComparison statements={meetings.map(m => m.report)}
          prior={prior?.statement} history={history} labels={statementTopics} defaultTopic="guidance" /> : <>
          {noSep.length > 0 && (
            <div className="fed-missing">
              <p>No new projections {history ? 'at ' + String(noSep.length) + ' of ' + String(meetings.length) + ' meetings' :
                'on ' + noSep.map(({ report: r }) => dateLabel(r.publishedAt, true)).join(' or ')}.</p>
              <PriorProjections prior={prior} />
              {!prior?.projections && (!history || !releases.length) && <Link className="md-link"
                to={'/macro/fomc?meeting=sep&breakdown=' + viewKey(view) + '&history=all#decision'}>Meetings with projections →</Link>}
            </div>
          )}
          {releases.length > 0 && <SepComparison releases={releases} dots={view === 'Dot plot'} history={history} />}
        </>}
    </div>
  )
}
