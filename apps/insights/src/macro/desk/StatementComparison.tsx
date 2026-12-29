import type { ReactNode } from 'react'
import { useSearchParams } from 'react-router-dom'
import { Choice, Segments } from './Controls'
import { dateLabel } from './format'
import { changeParams } from './selection'

export function Source({ url, children }: { url: string; children: ReactNode }) {
  return <a className="md-link" href={url} target="_blank" rel="noopener noreferrer">{children} ↗</a>
}

interface Statement<T extends string> { publishedAt: string; sourceUrl: string; topics: Record<T, string> }

export function StatementComparison<T extends string>({ statements, prior, history, labels, defaultTopic }: {
  statements: Statement<T>[]
  prior?: Statement<T>
  history: boolean
  labels: Record<T, string>
  defaultTopic: T
}) {
  const topics = Object.keys(labels) as T[]
  const [params, setParams] = useSearchParams()
  const topic = topics.find(id => id === params.get('topic')) ?? defaultTopic
  const onlyChanges = params.get('changes') === 'only'
  const pair = prior ? [prior, ...statements] : statements
  const first = pair[0]
  const changed = topics.filter(id => pair.length > 1 && first.topics[id] !== pair[1].topics[id])
  return (
    <>
      <div className="md-between report-history-options">
        <h3>{history ? 'Statement history' : 'Statement changes'}</h3>
        {history ? (
          <Choice label="Statement topic" value={topic}
            onChange={value => { setParams(changeParams(params, { topic: value }), { replace: true }) }}>
            {topics.map(id => <option key={id} value={id}>{labels[id]}</option>)}
          </Choice>
        ) : pair.length > 1 && <Segments label="Statement coverage" options={['All topics', 'Changes only']}
          value={onlyChanges ? 'Changes only' : 'All topics'} onChange={value => {
            setParams(changeParams(params, { changes: value === 'Changes only' ? 'only' : null }), { replace: true })
          }} />}
      </div>
      <p className="md-note">{history ? 'Changes compare consecutive statements available in this selection.' :
        pair.length > 1 ? String(changed.length) + ' of ' + String(topics.length) + ' topics changed in the reviewed summaries.' : 'Earlier statement unavailable.'}
        {' '}Labels compare summary wording. Follow the dates for the original statements.</p>
      {history ? (
        <ol className="fed-chronology">
          {statements.map((r, i) => <li key={r.publishedAt}>
            <Source url={r.sourceUrl}>{dateLabel(r.publishedAt, true)}</Source>
            <p>{r.topics[topic]} {i > 0 && statements[i - 1].topics[topic] === r.topics[topic] && <small>Unchanged</small>}</p>
          </li>)}
        </ol>
      ) : (
        <div className="fed-statements">
          <div className="fed-topic fed-dates">
            <h4>Topic</h4>
            {pair.map(r => <Source key={r.publishedAt} url={r.sourceUrl}>{dateLabel(r.publishedAt, true)}</Source>)}
          </div>
          {topics.filter(id => !onlyChanges || pair.length === 1 || changed.includes(id)).map(id => (
            <div key={id} className="fed-topic">
              <h4>{labels[id]}{pair.length > 1 && <small>{changed.includes(id) ? 'Changed' : 'Unchanged'}</small>}</h4>
              {pair.map(r => <p key={r.publishedAt}>{r.topics[id]}</p>)}
            </div>
          ))}
        </div>
      )}
    </>
  )
}
