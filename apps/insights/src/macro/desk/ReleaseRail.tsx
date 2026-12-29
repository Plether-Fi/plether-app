import { useRef, useState } from 'react'
import { Link, useNavigate } from 'react-router-dom'
import { trackInteraction } from '../../analytics/client'
import type { MacroCatalystKey, MacroHubSparklinePoint } from '../types'
import { estimateNames } from '../bea'
import type { Calendar } from './calendar'
import { Choice, Move } from './Controls'
import { dateLabel, eventTime, scheduleLabel, shortTitle, symbol, tone } from './format'
import { seriesLink } from './selection'

const monthLabel = new Intl.DateTimeFormat('en-GB', { timeZone: 'UTC', month: 'long', year: 'numeric' })

function Sparkline({ points }: { points: MacroHubSparklinePoint[] }) {
  const first = points.filter(p => p.offsetMinutes >= 0 && p.offsetMinutes <= 15)
  if (first.length < 2) return null
  const prices = first.map(p => p.returnPct)
  const min = Math.min(...prices)
  const span = Math.max(...prices) - min || 1
  const coords = first.map(p => [1 + (p.offsetMinutes / 15) * 40, 19 - 16 * (p.returnPct - min) / span].join(','))
  return (
    <svg aria-hidden="true" viewBox="0 0 42 22" width="42" height="22">
      <polyline fill="none" stroke="currentColor" strokeWidth="1.5" strokeLinejoin="round" points={coords.join(' ')} />
    </svg>
  )
}

function CalendarDialog({ calendar }: { calendar: Calendar }) {
  const dialog = useRef<HTMLDialogElement>(null)
  const [sortByMove, setSortByMove] = useState(false)
  const dates = calendar.upcoming.filter(event => event.companion?.catalyst !== 'pce' ||
    !calendar.upcoming.some(other => other.slug === event.companion?.slug))
  const series = [...calendar.entries]
  if (sortByMove) series.sort((a, b) => (b.summary?.medianAbs15mPct ?? -1) - (a.summary?.medianAbs15mPct ?? -1))
  return (
    <>
      <button type="button" className="md-calendar-link md-link" onClick={() => {
        dialog.current?.showModal()
        trackInteraction('dialog', 'macro_calendar')
      }}>
        <svg aria-hidden="true" viewBox="0 0 20 20" fill="none" stroke="currentColor" strokeWidth="1.5">
          <path d="M3 5h14v12H3zM6 2v6m8-6v6M3 10h14" />
        </svg>
        <span>Full calendar</span>
      </button>
      <dialog ref={dialog} className="md-calendar" aria-labelledby="md-calendar-title">
        <header className="md-between">
          <h2 id="md-calendar-title">Release calendar · UTC</h2>
          <button type="button" className="md-btn" onClick={() => dialog.current?.close()}>Close</button>
        </header>
        {dates.length === 0 && <p>No upcoming releases scheduled.</p>}
        {dates.map((event, index) => {
          const iso = eventTime(event)
          const gdp = event.companion?.catalyst === 'gdp' &&
            calendar.upcoming.some(other => other.slug === event.companion?.slug) ? event.companion : null
          const catalyst = series.find(item => item.catalyst.key === event.catalyst)?.catalyst
          const firstInMonth = index === 0 || eventTime(dates[index - 1]).slice(0, 7) !== iso.slice(0, 7)
          return (
            <div key={event.slug}>
              {firstInMonth && <h3>{monthLabel.format(new Date(iso))}</h3>}
              {gdp ? <div className="md-calendar-item">
                <span>{dateLabel(iso)}</span>
                <span className="bea-date">
                  <Link className="md-link" to={'/macro/' + event.slug} onClick={() => dialog.current?.close()}>PCE</Link>
                  +
                  <Link className="md-link" to={'/macro/' + gdp.slug} onClick={() => dialog.current?.close()}>GDP · {estimateNames[gdp.estimate]}</Link>
                </span>
                <span className="md-mono">{scheduleLabel(event)}</span>
              </div> : <Link to={'/macro/' + event.slug} className="md-calendar-item" onClick={() => dialog.current?.close()}>
                <span>{dateLabel(iso)}</span>
                <span>{catalyst?.shortTitle ?? symbol(event.catalyst)}
                  {!event.effectiveAt && event.sessionWindow && <small>Tokyo window</small>}
                  {!!event.overlappingReleases?.length && <small>Overlap</small>}
                </span>
                <span className="md-mono">{scheduleLabel(event)}</span>
              </Link>}
            </div>
          )
        })}
        <div className="md-between">
          <h3>Series history</h3>
          <button className="md-link action-target" type="button" aria-pressed={sortByMove} onClick={() => { setSortByMove(!sortByMove); }}>
            {sortByMove ? 'Sort by date' : 'Sort by median 15m move'}
          </button>
        </div>
        {series.map(({ catalyst, summary }) => (
          <Link className="md-calendar-item" key={catalyst.key} to={'/macro/' + catalyst.key} onClick={() => dialog.current?.close()}>
            <span>{catalyst.currency}</span>
            <span>{catalyst.shortTitle}</span>
            <span className="md-mono">{summary?.medianAbs15mPct == null ? '—' : summary.medianAbs15mPct.toFixed(3) + '%'}</span>
          </Link>
        ))}
      </dialog>
    </>
  )
}

export function ReleaseRail({ calendar, selected, replay }: {
  calendar: Calendar
  selected: MacroCatalystKey
  replay?: string
}) {
  const navigate = useNavigate()
  const { entries, recent, live } = calendar
  const current = seriesLink(selected, replay)
  const first = entries.find(item => item.next)?.next
  const years = new Set(entries.flatMap(({ next }) => next ? [eventTime(next).slice(0, 4)] : []))
  return (
    <aside className="md-rail" aria-label="Release calendar">
      <div className="md-rail-mobile">
        <Choice label="Pick a release" value={current} onChange={to => {
          const series = entries.find(item => seriesLink(item.catalyst.key) === to)
          if (series) trackInteraction('filter', `macro_${series.catalyst.key}`)
          else trackInteraction('replay', 'macro_release')
          void navigate(to)
        }}>
          <optgroup label="Events">
            {entries.map(({ catalyst, next }) => (
              <option key={catalyst.key} value={seriesLink(catalyst.key)}>
                {shortTitle(catalyst)}{next ? ' · ' + dateLabel(eventTime(next), true) : ''}
              </option>
            ))}
          </optgroup>
          {!!recent.length && (
            <optgroup label="Recent replays">
              {replay && !recent.some(item => item.slug === replay) && (
                <option value={current}>{symbol(selected)} · {replay.slice(-10)}</option>
              )}
              {recent.map(({ catalyst, slug, date, joint }) => (
                <option key={slug} value={seriesLink(catalyst.key, slug)}>
                  {joint ? 'PCE + GDP' : symbol(catalyst.key)} · {dateLabel(date, true)}
                </option>
              ))}
            </optgroup>
          )}
        </Choice>
      </div>
      <div className="md-rail-list">
        <h2>{live ? 'Live & upcoming' : first ? 'Upcoming' : 'Events'}
          <span>{years.size === 1 && Array.from(years)[0] + ' · '}UTC</span>
        </h2>
        {entries.map(({ catalyst, next }) => {
          const active = selected === catalyst.key && !replay
          const [day, month] = next ? dateLabel(eventTime(next)).split(' ') : ['—', '']
          return (
            <Link key={catalyst.key} to={seriesLink(catalyst.key)} className="md-upcoming" aria-current={active ? 'true' : undefined}
              onClick={() => { if (!active) trackInteraction('filter', `macro_${catalyst.key}`) }}>
              <span className="md-date">{day.padStart(2, '0')}<small>{month}</small></span>
              <span>
                <strong>{shortTitle(catalyst)}</strong>
                <span className="md-rail-sub">
                  {next && (next === live || live?.companion?.slug === next.slug) && <b className="md-up">Live · </b>}
                  {next ? scheduleLabel(next) : 'Unscheduled'} · {catalyst.currency}
                </span>
              </span>
              {active && <span aria-hidden="true" className="md-chevron" />}
            </Link>
          )
        })}
      </div>
      <CalendarDialog calendar={calendar} />
      {recent.length > 0 && (
        <div className="md-rail-list md-recent">
          <h2>Recent replays <span>PLXY · 15m</span></h2>
          {recent.map(({ catalyst, slug, date, change, points, joint }) => (
            <Link key={slug} className="md-between" to={seriesLink(catalyst.key, slug)} aria-current={replay === slug ? 'true' : undefined}
              onClick={() => { if (replay !== slug) trackInteraction('replay', 'macro_release') }}>
              <span>
                <strong>{joint ? 'PCE + GDP' : symbol(catalyst.key)}</strong>
                <span className="md-rail-sub">{dateLabel(date)}</span>
              </span>
              <span className={'md-spark ' + tone(change)}>
                <Sparkline points={points} />
                <Move value={change} digits={Math.abs(change) < 0.005 ? 3 : 2} />
              </span>
            </Link>
          ))}
        </div>
      )}
    </aside>
  )
}
