import { SourceLanguage } from '../SourceLanguage'
import { useMessages } from '../../i18n/macro'
import type { ReactNode } from 'react'
import { useSearchParams } from 'react-router-dom'
import { Choice, Segments } from './Controls'
import { changeParams } from './selection'

export function Source({ url, children }: { url: string; children: ReactNode }) {
  return <a className="md-link" href={url} target="_blank" rel="noopener noreferrer">{children} ↗</a>
}

interface Statement<T extends string> { publishedAt: string; sourceUrl: string; topics: Record<T, string> }

export function StatementComparison<T extends string>({
  statements,
  prior,
  history,
  labels,
  defaultTopic,
}: {
  statements: Statement<T>[]
  prior?: Statement<T>
  history: boolean
  labels: Record<T, string>
  defaultTopic: T
}) {
  const i18n = useMessages()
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
        <h3>{history ? i18n.t('macro.statementHistory') : i18n.t('macro.statementChanges')}</h3>
        {history ? (
          <Choice
            label={i18n.t('macro.statementTopic')}
            value={topic}
            onChange={value => {
              setParams(changeParams(params, { topic: value }), { replace: true })
            }}
          >
            {topics.map(id => (
              <option key={id} value={id}>
                {labels[id]}
              </option>
            ))}
          </Choice>
        ) : (
          pair.length > 1 && (
            <Segments
              label={i18n.t('macro.statementCoverage')}
              options={['All topics', 'Changes only']}
              value={onlyChanges ? 'Changes only' : 'All topics'}
              onChange={value => {
                setParams(changeParams(params, { changes: value === 'Changes only' ? 'only' : null }), { replace: true })
              }}
            />
          )
        )}
      </div>
      <SourceLanguage />
      <p className="md-note">
        {i18n.t('macro.labelsCompareSummaryWordingFollowThe', {
          state: history
            ? i18n.t('macro.changesCompareConsecutiveStatementsAvailableIn')
            : pair.length > 1
              ? i18n.t('macro.ofTopicsChangedInTheReviewed', {
                  count: i18n.number(changed.length),
                  total: i18n.number(topics.length),
                })
              : i18n.t('macro.earlierStatementUnavailable'),
        })}
      </p>
      {history ? (
        <ol className="fed-chronology">
          {statements.map((r, i) => (
            <li key={r.publishedAt}>
              <Source url={r.sourceUrl}>{i18n.dateLabel(r.publishedAt, true)}</Source>
              <p>
                <span lang="en" dir="ltr">
                  {r.topics[topic]}
                </span>{' '}
                {i > 0 && statements[i - 1].topics[topic] === r.topics[topic] && <small>{i18n.t('macro.unchanged')}</small>}
              </p>
            </li>
          ))}
        </ol>
      ) : (
        <div className="fed-statements">
          <div className="fed-topic fed-dates">
            <h4>{i18n.t('macro.topic')}</h4>
            {pair.map(r => (
              <Source key={r.publishedAt} url={r.sourceUrl}>
                {i18n.dateLabel(r.publishedAt, true)}
              </Source>
            ))}
          </div>
          {topics
            .filter(id => !onlyChanges || pair.length === 1 || changed.includes(id))
            .map(id => (
              <div key={id} className="fed-topic">
                <h4>
                  {labels[id]}
                  {pair.length > 1 && (
                    <small>{changed.includes(id) ? i18n.t('macro.changed') : i18n.t('macro.unchanged')}</small>
                  )}
                </h4>
                {pair.map(r => (
                  <p key={r.publishedAt}>
                    <span lang="en" dir="ltr">
                      {r.topics[id]}
                    </span>
                  </p>
                ))}
              </div>
            ))}
        </div>
      )}
    </>
  )
}
