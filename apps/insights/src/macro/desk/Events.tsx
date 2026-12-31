import { useMessages } from '../../i18n/macro'
import { Link, useSearchParams } from 'react-router-dom'
import { EmptyState } from '../../components/ui'
import type { MacroManifest, MacroManifestEventSummary } from '../types'
import type { Calendar, CalendarEntry } from './calendar'
import { EventHeading, EventStudy } from './EventStudy'
import { eventTime } from './format'
import { ReleaseRail } from './ReleaseRail'

function SessionStudy({ entry, offset, live, sessions }: {
  entry: CalendarEntry
  offset: number
  live: boolean
  sessions: MacroManifestEventSummary[]
}) {
  const i18n = useMessages()
  const { next } = entry
  const presser = next?.pressConferenceWindow
  return (
    <div className="md-study md-session">
      <EventHeading entry={entry} offset={offset} live={live} />
      <div className="md-session-time">
        <h2>{next?.sessionWindow ? i18n.tokyoSession(next.sessionWindow) : i18n.t('macro.decisionWindow')}</h2>
        <p>{i18n.t('macro.thereIsNoVerifiedDecisionMinute')}</p>
        {presser && <p>{i18n.rich('macro.pressConferenceValue', { value: <b>{i18n.timeLabel(presser.scheduledAt)} UTC</b> })}</p>}
      </div>
      <h2>{i18n.t('macro.sessionReplays')}</h2>
      {sessions.length === 0 && <p className="md-note">{i18n.t('macro.noArchivedSessionsYet')}</p>}
      {sessions.map(event => (
        <Link key={event.slug} to={'/macro/' + event.slug} className="md-session-row">
          <span>{i18n.dateLabel(eventTime(event), true)}</span>
          <span className="md-extra">{i18n.scheduleLabel(event)} UTC</span>
          <span className="md-mono">{i18n.manifestValue(event.valuesSummary.firstActualText, event.catalyst) ?? '—'}</span>
          <span className="md-accent">{i18n.t('macro.replay2')}</span>
        </Link>
      ))}
    </div>
  )
}

export function Events({ manifest, calendar, offset }: { manifest: MacroManifest; calendar: Calendar; offset: number }) {
  const i18n = useMessages()
  const [params] = useSearchParams()
  const key = params.get('series') ?? calendar.primary?.event.catalyst
  const entry = calendar.entries.find(item => item.catalyst.key === key) ?? calendar.entries.at(0)
  if (!entry)
    return <EmptyState title={i18n.t('macro.noPublishedSeries')} message={i18n.t('macro.checkBackWhenTheNextSchedule')} />

  const { catalyst, next } = entry
  const primary = calendar.primary
  const live = !!next && (calendar.live === next || calendar.live?.companion?.slug === next.slug)
  const history = manifest.events.filter(event => event.catalyst === catalyst.key && event.activeWindowRevision != null)
  const sessionOnly =
    ((!!next?.sessionWindow && !next.effectiveAt) || (!next && history.length > 0)) &&
    history.every(event => event.timingPrecision === 'day_only')
  const replay =
    params.get('replay') ??
    (!params.has('series') &&
    primary?.kind === 'replay' &&
    primary.event.activeWindowRevision != null &&
    primary.event.return15mPct != null
      ? primary.event.slug
      : undefined)
  const coverage = manifest.coverageSummary[catalyst.key]
  return (
    <div className="md-events">
      <ReleaseRail calendar={calendar} selected={catalyst.key} replay={replay} />
      <section className="md-main" aria-label={i18n.t('macro.eventStudy')}>
        {sessionOnly ? (
          <SessionStudy
            entry={entry}
            live={live}
            offset={offset}
            sessions={history.sort((a, b) => Date.parse(eventTime(b)) - Date.parse(eventTime(a)))}
          />
        ) : (
          <EventStudy
            key={catalyst.key}
            entry={entry}
            manifest={manifest}
            offset={offset}
            live={live}
            requestedReplay={replay}
          />
        )}
        <div className="md-sources">
          <div className="md-between">
            {next && (
              <Link className="md-link action-target" to={'/macro/' + next.slug}>
                {live ? i18n.t('macro.followLive') : i18n.t('macro.eventPlaybook')}
              </Link>
            )}
            <Link className="md-link action-target" to={'/macro/' + catalyst.key}>
              {i18n.t('macro.fullSeriesHistory')}
            </Link>
          </div>
          {coverage && (
            <details>
              <summary>{i18n.t('macro.dataCoverage')}</summary>
              <p>
                {i18n.t('macro.releasesInventoried', {
                  total: coverage.total,
                  state: sessionOnly
                    ? i18n.t('macro.countSessionReplays', { count: history.length })
                    : i18n.t('macro.pricedClassifiedSurprises', {
                        price: i18n.number(coverage.price),
                        surprise: i18n.number(coverage.surprise),
                      }),
                })}
              </p>
            </details>
          )}
        </div>
      </section>
    </div>
  )
}
