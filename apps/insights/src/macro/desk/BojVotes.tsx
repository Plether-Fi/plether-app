import { useSearchParams } from 'react-router-dom'
import { bojVote, type BojReport } from '../boj'
import { Choice } from './Controls'
import { dateLabel } from './format'
import { policyRate } from './policyFormat'
import { changeParams } from './selection'
import { Source } from './StatementComparison'

function position(r: BojReport, name: string) {
  if (r.vote.for.includes(name)) return 'For'
  if (r.vote.absent.includes(name)) return 'Absent'
  const other = r.vote.against.find(d => d.member === name)
  return other ? 'Against · ' + policyRate(other.preferred) : 'Off Board'
}

function VoteNote({ report: r, member }: { report: BojReport; member: string }) {
  const { vote, operations: { motion } } = r
  const changes = vote.against.filter(d => !member || d.member === member)
  const participants = vote.for.length + vote.against.length
  const participated = vote.for.includes(member) || changes.length > 0
  return (
    <li>
      <div>
        <Source url={r.sourceUrl}>{dateLabel(r.publishedAt, true)}</Source>
        <p>{bojVote(r)} for {policyRate(r.headline)}</p>
        <div className="fed-ballot boj-ballot" aria-hidden="true">
          <div className="fed-seats">
            {vote.for.map(name => <i key={name} />)}
            {vote.against.map(d => <i key={d.member} data-reason="rate" />)}
            {vote.absent.map(name => <i key={name} data-reason="absent" />)}
          </div>
        </div>
      </div>
      <div>
        {member && <strong>{member} · {position(r, member)}</strong>}
        {!member && <>
          <p><b>For</b> · {vote.for.join(', ')}</p>
          {vote.absent.length > 0 && <p><b>Absent</b> · {vote.absent.join(', ')}</p>}
        </>}
        {changes.map(d => <p key={d.member}>{!member && <><b>{d.member}</b> preferred {policyRate(d.preferred)}. </>}{d.reason}</p>)}
        {!member && r.wording && <p><b>Wording objections</b> · {r.wording}</p>}
        {motion && (!member || participated) && <p><Source url={motion.sourceUrl}>{motion.title}</Source>
          {member && <b> · {motion.against.includes(member) ? 'Against' : 'For'}</b>}
          {' '}· {participants - motion.against.length}–{motion.against.length} in a separate vote. {motion.note}</p>}
      </div>
    </li>
  )
}

export function BojVotes({ meetings }: { meetings: BojReport[] }) {
  const [params, setParams] = useSearchParams()
  const members = [...new Set(meetings.flatMap(({ vote }) =>
    [...vote.for, ...vote.against.map(d => d.member), ...vote.absent]))].sort()
  const member = members.find(name => name === params.get('member')) ?? ''
  return (
    <>
      <div className="md-between report-history-options">
        <h3>Policy Board votes</h3>
        <Choice label="Board member" value={member}
          onChange={value => { setParams(changeParams(params, { member: value || null }), { replace: true }) }}>
          <option value="">All members</option>
          {members.map(name => <option key={name}>{name}</option>)}
        </Choice>
      </div>
      <p className="md-note">Votes are for and against the overnight target. The rate beside a dissent is the member’s preference.
        {' '}An absence counts separately. Names appear family name first.</p>
      <div className="fed-ballot boj-ballot">
        <ul><li><i />For</li><li><i data-reason="rate" />Against</li><li><i data-reason="absent" />Absent</li></ul>
      </div>
      {meetings.length === 2 && !member && <table className="fed-table fed-voters boj-voters">
        <caption className="sr-only">Member positions across two decisions</caption>
        <thead><tr><th scope="col">Member</th>{meetings.map(r => <th key={r.publishedAt} scope="col">
          {dateLabel(r.publishedAt, true)}<small>{policyRate(r.headline)}</small></th>)}</tr></thead>
        <tbody>{members.map(name => {
          const values = meetings.map(r => position(r, name))
          return <tr key={name}><th scope="row">{name}</th>
            {values.map((value, i) => <td key={meetings[i].publishedAt}>{value}</td>)}</tr>
        })}</tbody>
      </table>}
      <ol className="fed-chronology boj-log">
        {meetings.map(r => <VoteNote key={r.publishedAt} report={r} member={member} />)}
      </ol>
    </>
  )
}
