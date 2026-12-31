import { type Messages, useMessages } from '../../i18n/macro'
import { useSearchParams } from 'react-router-dom'
import { bojVote, type BojReport } from '../boj'
import { Choice } from './Controls'
import { changeParams } from './selection'
import { Source } from './StatementComparison'

function position(i18n: Messages, r: BojReport, name: string) {
  if (r.vote.for.includes(name)) return i18n.t('macro.for')
  if (r.vote.absent.includes(name)) return i18n.t('macro.absent')
  const other = r.vote.against.find(d => d.member === name)
  return other ? i18n.t('macro.against', { policyRate: i18n.policyRate(other.preferred) }) : i18n.t('macro.offBoard')
}

function VoteNote({ report: r, member }: { report: BojReport; member: string }) {
  const i18n = useMessages()
  const {
    vote,
    operations: { motion },
  } = r
  const changes = vote.against.filter(d => !member || d.member === member)
  const participants = vote.for.length + vote.against.length
  const participated = vote.for.includes(member) || changes.length > 0
  return (
    <li>
      <div>
        <Source url={r.sourceUrl}>{i18n.dateLabel(r.publishedAt, true)}</Source>
        <p>
          {i18n.t('macro.bojvoteForPolicyrate', {
            bojVote: bojVote(r),
            policyRate: i18n.policyRate(r.headline),
          })}
        </p>
        <div className="fed-ballot boj-ballot" aria-hidden="true">
          <div className="fed-seats">
            {vote.for.map(name => (
              <i key={name} />
            ))}
            {vote.against.map(d => (
              <i key={d.member} data-reason="rate" />
            ))}
            {vote.absent.map(name => (
              <i key={name} data-reason="absent" />
            ))}
          </div>
        </div>
      </div>
      <div>
        {member && (
          <strong>
            {member} · {position(i18n, r, member)}
          </strong>
        )}
        {!member && (
          <>
            <p>
              <b>{i18n.t('macro.for')}</b> · {vote.for.join(', ')}
            </p>
            {vote.absent.length > 0 && (
              <p>
                <b>{i18n.t('macro.absent')}</b> · {vote.absent.join(', ')}
              </p>
            )}
          </>
        )}
        {changes.map(d => (
          <p key={d.member}>
            {!member && (
              <>
                <b>{d.member}</b>
                {i18n.t('macro.preferred', { policyRate: i18n.policyRate(d.preferred) })}
              </>
            )}
            <span lang="en" dir="ltr">
              {d.reason}
            </span>
          </p>
        ))}
        {!member && r.wording && (
          <p>
            <b>{i18n.t('macro.wordingObjections')}</b> ·{' '}
            <span lang="en" dir="ltr">
              {r.wording}
            </span>
          </p>
        )}
        {motion && (!member || participated) && (
          <p>
            <Source url={motion.sourceUrl}>
              <span lang="en" dir="ltr">
                {motion.title}
              </span>
            </Source>
            {i18n.rich('macro.inASeparateVote', {
              member: member && <b> · {motion.against.includes(member) ? i18n.t('macro.against2') : i18n.t('macro.for')}</b>,
              participants: participants - motion.against.length,
              count: motion.against.length,
              note:
                i18n.locale === 'en' ? (
                  motion.note
                ) : (
                  <span lang="en" dir="ltr">
                    {motion.note}
                  </span>
                ),
            })}
          </p>
        )}
      </div>
    </li>
  )
}

export function BojVotes({ meetings }: { meetings: BojReport[] }) {
  const i18n = useMessages()
  const [params, setParams] = useSearchParams()
  const members = [
    ...new Set(meetings.flatMap(({ vote }) => [...vote.for, ...vote.against.map(d => d.member), ...vote.absent])),
  ].sort()
  const member = members.find(name => name === params.get('member')) ?? ''
  return (
    <>
      <div className="md-between report-history-options">
        <h3>{i18n.t('macro.policyBoardVotes')}</h3>
        <Choice
          label={i18n.t('macro.boardMember')}
          value={member}
          onChange={value => {
            setParams(changeParams(params, { member: value || null }), { replace: true })
          }}
        >
          <option value="">{i18n.t('macro.allMembers')}</option>
          {members.map(name => (
            <option key={name}>{name}</option>
          ))}
        </Choice>
      </div>
      <p className="md-note">{i18n.t('macro.votesAreForAndAgainstThe')}</p>
      <div className="fed-ballot boj-ballot">
        <ul>
          <li>
            <i />
            {i18n.t('macro.for')}
          </li>
          <li>
            <i data-reason="rate" />
            {i18n.t('macro.against2')}
          </li>
          <li>
            <i data-reason="absent" />
            {i18n.t('macro.absent')}
          </li>
        </ul>
      </div>
      {meetings.length === 2 && !member && (
        <table className="fed-table fed-voters boj-voters">
          <caption className="sr-only">{i18n.t('macro.memberPositionsAcrossTwoDecisions')}</caption>
          <thead>
            <tr>
              <th scope="col">{i18n.t('macro.member')}</th>
              {meetings.map(r => (
                <th key={r.publishedAt} scope="col">
                  {i18n.dateLabel(r.publishedAt, true)}
                  <small>{i18n.policyRate(r.headline)}</small>
                </th>
              ))}
            </tr>
          </thead>
          <tbody>
            {members.map(name => {
              const values = meetings.map(r => position(i18n, r, name))
              return (
                <tr key={name}>
                  <th scope="row">{name}</th>
                  {values.map((value, i) => (
                    <td key={meetings[i].publishedAt}>{value}</td>
                  ))}
                </tr>
              )
            })}
          </tbody>
        </table>
      )}
      <ol className="fed-chronology boj-log">
        {meetings.map(r => (
          <VoteNote key={r.publishedAt} report={r} member={member} />
        ))}
      </ol>
    </>
  )
}
