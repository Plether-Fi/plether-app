import { Link, useSearchParams } from 'react-router-dom'
import { EmptyState } from '../../components/ui'
import type { MacroManifest, MacroManifestEventSummary } from '../types'
import type { Calendar, CalendarEntry } from './calendar'
import { EventHeading, EventStudy } from './EventStudy'
import { dateLabel, eventTime, scheduleLabel, timeLabel } from './format'
import { ReleaseRail } from './ReleaseRail'

function SessionStudy({ entry, offset, live, sessions }: {
  entry: CalendarEntry
  offset: number
  live: boolean
  sessions: MacroManifestEventSummary[]
}) {
  const { next } = entry
  const presser = next?.pressConferenceWindow
  return (
    <div className="md-study md-session">
      <EventHeading entry={entry} offset={offset} live={live} />
      <div className="md-session-time">
        <h2>{next?.sessionWindow?.label ?? 'Decision window'}</h2>
        <p>There is no verified decision minute. Compare the absolute PLXY session with the separately timed press conference.</p>
        {presser && <p>Press conference · <b>{timeLabel(presser.scheduledAt)} UTC</b></p>}
      </div>
      <h2>Session replays</h2>
      {sessions.length === 0 && <p className="md-note">No archived sessions yet.</p>}
      {sessions.map(event => (
        <Link key={event.slug} to={'/macro/' + event.slug} className="md-session-row">
          <span>{dateLabel(eventTime(event), true)}</span>
          <span className="md-extra">{scheduleLabel(event)} UTC</span>
          <span className="md-mono">{event.valuesSummary.firstActualText ?? '—'}</span>
          <span className="md-accent">Replay →</span>
        </Link>
      ))}
    </div>
  )
}

export function Events({ manifest, calendar, offset }: {
  manifest: MacroManifest
  calendar: Calendar
  offset: number
}) {
  const [params] = useSearchParams()
  const key = params.get('series') ?? calendar.primary?.event.catalyst
  const entry = calendar.entries.find(item => item.catalyst.key === key) ?? calendar.entries.at(0)
  if (!entry) return <EmptyState title="No published series" message="Check back when the next schedule is published." />

  const { catalyst, next } = entry
  const primary = calendar.primary
  const live = !!next && calendar.live === next
  const history = manifest.events.filter(event => event.catalyst === catalyst.key && event.activeWindowRevision != null)
  const sessionOnly = !!next?.sessionWindow && !next.effectiveAt ||
    (!next && history.length > 0 && history.every(event => event.timingPrecision === 'day_only'))
  const replay = params.get('replay') ?? (!params.has('series') && primary?.kind === 'replay' &&
    primary.event.activeWindowRevision != null && primary.event.return15mPct != null ? primary.event.slug : undefined)
  const brief = catalyst.eventBrief
  const coverage = manifest.coverageSummary[catalyst.key]
  return (
    <div className="md-events">
      <ReleaseRail calendar={calendar} selected={catalyst.key} replay={replay} />
      <section className="md-main" aria-label="Event study">
        {sessionOnly ? (
          <SessionStudy entry={entry} live={live} offset={offset}
            sessions={history.sort((a, b) => Date.parse(eventTime(b)) - Date.parse(eventTime(a)))} />
        ) : (
          <EventStudy key={catalyst.key} entry={entry} manifest={manifest} offset={offset} live={live} requestedReplay={replay} />
        )}
        <div className="md-sources">
          <div className="md-between">
            {next && <Link className="md-link" to={'/macro/' + next.slug}>{live ? 'Follow live →' : 'Event playbook →'}</Link>}
            <Link className="md-link" to={'/macro/' + catalyst.key}>Full series history →</Link>
          </div>
          <details>
            <summary>About {catalyst.shortTitle}</summary>
            <p>{brief?.whatItMeasures ?? catalyst.seriesDefinition}</p>
            {brief && <p>{brief.whyItMovesUsd} {brief.whipsawDrivers}</p>}
            {coverage && (
              <p>{coverage.total} releases inventoried · {sessionOnly ? String(history.length) + ' session replays'
                : String(coverage.price) + ' priced · ' + String(coverage.surprise) + ' classified surprises'}</p>
            )}
          </details>
        </div>
      </section>
    </div>
  )
}
