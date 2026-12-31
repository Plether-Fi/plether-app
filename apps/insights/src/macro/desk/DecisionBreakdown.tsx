import { type Messages, useMessages } from '../../i18n/macro'
import { Link, useSearchParams } from 'react-router-dom'
import { type FomcPrior, type FomcReport } from '../fomc'
import { Segments } from './Controls'
import { dissentGroups, preference, target, voteTally, type Meeting } from './fedFormat'
import { changeParams } from './selection'
import { Source, StatementComparison } from './StatementComparison'
import { SepComparison } from './SepComparison'
import './report.css'
import './fomc.css'

const views = ['decision', 'votes', 'statement', 'dots', 'projections'] as const

export function PriorProjections({ prior }: { prior?: FomcPrior }) {
  const i18n = useMessages()
  if (!prior?.projections) return null
  const label = i18n.t('macro.lastProjections', {
    dateLabel: i18n.dateLabel(prior.projections.publishedAt, true),
  })
  return prior.projectionSlug ? (
    <Link className="md-link" to={'/macro/' + prior.projectionSlug + '?breakdown=dots'}>{label} →</Link>
  ) : <Source url={prior.projections.sourceUrl}>{label}</Source>
}

function getRates(i18n: Messages): [string, (r: FomcReport) => string][] {
  return [
    [i18n.t('macro.rate.previous'), r => target(r, true, i18n)],
    [i18n.t('macro.rate.new'), r => target(r, undefined, i18n)],
    [i18n.t('macro.change'), r => i18n.rateChange(r.headline - r.previousUpper)],
    [i18n.t('macro.effective'), r => i18n.dateLabel(r.implementation.effectiveOn, true)],
    [i18n.t('macro.rate.reserves'), r => i18n.policyRate(r.implementation.reserveInterest)],
    [i18n.t('macro.rate.standing'), r => i18n.policyRate(r.implementation.standingRepo)],
    [i18n.t('macro.rate.overnight'), r => i18n.policyRate(r.implementation.reverseRepo)],
    [
      i18n.t('macro.rate.limit'),
      r =>
        i18n.t('macro.reverserepolimitbnBn', {
          reverseRepoLimitBn: i18n.number(r.implementation.reverseRepoLimitBn),
        }),
    ],
    [i18n.t('macro.rate.credit'), r => i18n.policyRate(r.implementation.primaryCredit)],
  ]
}

function Operations({ meetings }: { meetings: Meeting[] }) {
  const i18n = useMessages()
  return (
    <div className={meetings.length === 1 ? 'fed-single' : ''}>
      <div className="report-caption">
        <h3>{i18n.t('macro.targetAndAdministeredRates')}</h3>
        <span>{i18n.t('macro.forecastsUseTheUpperBound')}</span>
      </div>
      <table className="fed-table fed-rates">
        <caption className="sr-only">{i18n.t('macro.fomcTargetsAndImplementationRates')}</caption>
        <thead>
          <tr>
            <th scope="col">{i18n.t('macro.rateOrTerm')}</th>
            {meetings.map(({ report: r }) => (
              <th key={r.publishedAt} scope="col">
                {i18n.dateLabel(r.publishedAt, true)}
              </th>
            ))}
          </tr>
        </thead>
        <tbody>
          {getRates(i18n).map(([label, read]) => (
            <tr key={label}>
              <th scope="row">{label}</th>
              {meetings.map(({ report: r }) => (
                <td key={r.publishedAt} className="md-mono">
                  {read(r)}
                </td>
              ))}
            </tr>
          ))}
        </tbody>
      </table>
      <div className="report-context fed-pair">
        {meetings.map(({ report: { publishedAt, implementation: ops, conference: qa, verifiedAt } }) => (
          <div key={publishedAt}>
            <strong>{i18n.t('macro.balanceSheet', { dateLabel: i18n.dateLabel(publishedAt, true) })}</strong>
            <p lang="en" dir="ltr">
              {ops.purchases} {ops.reinvestment}
            </p>
            <p>
              {i18n.t('macro.separateBoardVotesInterestOnReserves', {
                reserveVote: ops.reserveVote,
                creditVote: ops.creditVote,
              })}
            </p>
            <Source url={ops.sourceUrl}>{i18n.t('macro.implementationNote')}</Source>
            {qa && (
              <>
                <strong>{i18n.t('macro.laterQA', { speaker: qa.speaker })}</strong>
                <p lang="en" dir="ltr">
                  {qa.note}
                </p>
                <Source url={qa.sourceUrl + '#page=' + String(qa.page)}>
                  {i18n.t('macro.statePPage', {
                    state: qa.preliminary ? i18n.t('macro.preliminaryTranscript') : i18n.t('macro.transcript'),
                    page: qa.page,
                  })}
                </Source>
              </>
            )}
            <p>
              {i18n.t('macro.decisionVerified', {
                publishedAt: i18n.fmt.formatUtc(publishedAt),
                verifiedAt: i18n.fmt.formatUtc(verifiedAt),
              })}
            </p>
          </div>
        ))}
      </div>
      <p className="report-explainer">{i18n.t('macro.theBoardVotesOnInterestOn')}</p>
    </div>
  )
}

function Dissents({ report }: { report: FomcReport }) {
  const i18n = useMessages()
  if (!report.vote.dissenters.length) return <>{i18n.t('macro.unanimous')}</>
  return <>{dissentGroups(report, i18n).map(([label, names]) =>
    <p key={label}><b>{label}</b> · {names.join(', ')}</p>)}</>
}

function DecisionHistory({ meetings, votes }: { meetings: Meeting[]; votes: boolean }) {
  const i18n = useMessages()
  return (
    <>
      <div className="report-caption">
        <h3>{votes ? i18n.t('macro.dissentsByPreference') : i18n.t('macro.decisionsByMeeting')}</h3>
        <span>{votes ? i18n.t('macro.preferredChangeFromThePriorRange') : i18n.t('macro.openADateForOperationsAnd')}</span>
      </div>
      <table className="fed-table fed-log">
        <caption className="sr-only">{i18n.t('macro.meetingHistory')}</caption>
        <thead>
          <tr>
            <th scope="col">{i18n.t('macro.meeting')}</th>
            <th scope="col">{votes ? i18n.t('macro.vote') : i18n.t('macro.target')}</th>
            <th scope="col">{votes ? i18n.t('macro.whoDisagreed') : i18n.t('macro.decision')}</th>
          </tr>
        </thead>
        <tbody>
          {meetings.map(({ slug, report: r }) => (
            <tr key={slug}>
              <th scope="row">
                <Link className="md-link" to={'/macro/' + slug + '?breakdown=' + (votes ? 'votes' : 'decision')}>
                  {i18n.dateLabel(r.publishedAt, true)}
                </Link>
              </th>
              <td className="md-mono">
                {votes ? voteTally(r, i18n) : target(r, undefined, i18n)}
                <small>{i18n.rateChange(r.headline - r.previousUpper)}</small>
              </td>
              <td>
                {votes ? (
                  <Dissents report={r} />
                ) : (
                  <span lang="en" dir="ltr">
                    {r.takeaway}
                  </span>
                )}
              </td>
            </tr>
          ))}
        </tbody>
      </table>
    </>
  )
}

function memberVote(i18n: Messages, r: FomcReport, name: string) {
  const d = r.vote.dissenters.find(d => d.name === name)
  if (d) return <b>{preference(d, i18n)}</b>
  const voters = r.vote.supporters ?? r.minutes?.supporters
  if (!voters) return i18n.t('macro.unnamed')
  return voters.includes(name) ? i18n.t('macro.for') : i18n.t('macro.noVote')
}

function Votes({ meetings }: { meetings: Meeting[] }) {
  const i18n = useMessages()
  const names = new Set(
    meetings.flatMap(({ report: r }) => [
      ...(r.vote.supporters ?? r.minutes?.supporters ?? []),
      ...r.vote.dissenters.map(d => d.name),
    ]),
  )
  return (
    <div className={meetings.length === 1 && names.size ? 'fed-single' : ''}>
      <div className="report-caption">
        <h3>{i18n.t('macro.policyVotes')}</h3>
        <span>{i18n.t('macro.forAgainstPreferredChangesUseThe')}</span>
      </div>
      <div className="report-context fed-pair">
        {meetings.map(({ report: r }) => (
          <div key={r.publishedAt}>
            <strong>
              {i18n.dateLabel(r.publishedAt, true)} · {voteTally(r, i18n)} · {i18n.rateChange(r.headline - r.previousUpper)}
            </strong>
            <div>
              <Dissents report={r} />
            </div>
            <Source url={r.sourceUrl}>{i18n.t('macro.policyStatement')}</Source>
            {r.minutes && (
              <div>
                <Source url={r.minutes.sourceUrl}>
                  {i18n.t('macro.laterMinutes', { dateLabel: i18n.dateLabel(r.minutes.releasedOn, true) })}
                </Source>
              </div>
            )}
            <p>
              {r.vote.supporters
                ? i18n.t('macro.theStatementNamedTheVoters')
                : r.minutes
                  ? i18n.t('macro.namesOfSupportingVotersComeFrom')
                  : i18n.t('macro.theStatementDidNotNameSupporters')}
            </p>
          </div>
        ))}
      </div>
      {names.size > 0 && (
        <table className="fed-table fed-voters">
          <caption className="sr-only">{i18n.t('macro.policyVoteByMember')}</caption>
          <thead>
            <tr>
              <th scope="col">{i18n.t('macro.member')}</th>
              {meetings.map(({ report: r }) => (
                <th key={r.publishedAt} scope="col">
                  {i18n.dateLabel(r.publishedAt, true)}
                </th>
              ))}
            </tr>
          </thead>
          <tbody>
            {[...names].map(name => (
              <tr key={name}>
                <th scope="row">{name}</th>
                {meetings.map(({ report: r }) => (
                  <td key={r.publishedAt}>{memberVote(i18n, r, name)}</td>
                ))}
              </tr>
            ))}
          </tbody>
        </table>
      )}
      <p className="report-explainer">
        {i18n.t('macro.aVoteAgainstTheStatementCan', { note: meetings.length > 1 && i18n.t('macro.noVoteMeansTheMemberWas') })}
      </p>
    </div>
  )
}

export function DecisionBreakdown({
  meetings,
  prior,
  history = false,
  total = 1,
}: {
  meetings: Meeting[]
  prior?: FomcPrior
  history?: boolean
  total?: number
}) {
  const i18n = useMessages()
  const [params, setParams] = useSearchParams()
  const view = views.find(name => name === params.get('breakdown')) ?? 'decision'
  const releases = meetings.flatMap(({ report }) => (report.projections ? [report.projections] : []))
  if (releases.length && prior?.projections) releases.unshift(prior.projections)
  const noSep = meetings.filter(({ report }) => !report.projections)
  return (
    <div className="report-detail fed-detail">
      <div className="md-between report-controls">
        <Segments
          label={i18n.t('macro.decisionBreakdown')}
          options={views}
          value={view}
          onChange={value => {
            setParams(changeParams(params, { breakdown: value }), { replace: true })
          }}
        />
        {meetings.length !== total && (
          <span className="md-label">{i18n.t('macro.ofDecisionsAvailable', { count: meetings.length, total })}</span>
        )}
      </div>
      {view === 'decision' || view === 'votes' ? (
        history ? (
          <DecisionHistory meetings={meetings} votes={view === 'votes'} />
        ) : view === 'votes' ? (
          <Votes meetings={meetings} />
        ) : (
          <Operations meetings={meetings} />
        )
      ) : view === 'statement' ? (
        <StatementComparison
          statements={meetings.map(m => m.report)}
          prior={prior?.statement}
          history={history}
          labels={i18n.statementTopics}
          defaultTopic="guidance"
        />
      ) : (
        <>
          {noSep.length > 0 && (
            <div className="fed-missing">
              <p>
                {i18n.t('macro.noNewProjections', {
                  state: history
                    ? i18n.t('macro.atOfMeetings', {
                        count: i18n.number(noSep.length),
                        total: i18n.number(meetings.length),
                      })
                    : i18n.t('macro.onNosep', {
                        noSep: i18n.fmt.or(noSep.map(({ report: r }) => i18n.dateLabel(r.publishedAt, true))),
                      }),
                })}
              </p>
              <PriorProjections prior={prior} />
              {!prior?.projections && (!history || !releases.length) && (
                <Link className="md-link" to={'/macro/fomc?meeting=sep&breakdown=' + view + '&history=all#decision'}>
                  {i18n.t('macro.meetingsWithProjections')}
                </Link>
              )}
            </div>
          )}
          {releases.length > 0 && <SepComparison releases={releases} dots={view === 'dots'} history={history} />}
        </>
      )}
    </div>
  )
}
