import { useMessages } from '../../i18n/macro'
import { useRef, useState } from 'react'
import { Link, useNavigate } from 'react-router-dom'
import { trackInteraction } from '../../analytics/client'
import type { MacroCatalystKey, MacroHubSparklinePoint } from '../types'
import type { Calendar } from './calendar'
import { Choice, Move } from './Controls'
import { eventTime, symbol, tone } from './format'
import { seriesLink } from './selection'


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
  const i18n = useMessages()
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
        <span>{i18n.t('macro.fullCalendar')}</span>
      </button>
      <dialog ref={dialog} className="md-calendar" aria-labelledby="md-calendar-title">
        <header className="md-between">
          <h2 id="md-calendar-title">{i18n.t('macro.releaseCalendarUtc')}</h2>
          <button type="button" className="md-btn" onClick={() => dialog.current?.close()}>{i18n.t('macro.close')}</button>
        </header>
        {dates.length === 0 && <p>{i18n.t('macro.noUpcomingReleasesScheduled')}</p>}
        {dates.map((event, index) => {
          const iso = eventTime(event)
          const gdp = event.companion?.catalyst === 'gdp' &&
            calendar.upcoming.some(other => other.slug === event.companion?.slug) ? event.companion : null
          const firstInMonth = index === 0 || eventTime(dates[index - 1]).slice(0, 7) !== iso.slice(0, 7)
          return (
            <div key={event.slug}>
              {firstInMonth && <h3>{i18n.fmt.date(new Date(iso), { month: 'long', year: 'numeric' })}</h3>}
              {gdp ? <div className="md-calendar-item">
                <span>{i18n.dateLabel(iso)}</span>
                <span className="bea-date">
                  <Link className="md-link" to={'/macro/' + event.slug} onClick={() => dialog.current?.close()}>{symbol('pce')}</Link>
                  +
                  <Link className="md-link" to={'/macro/' + gdp.slug} onClick={() => dialog.current?.close()}>
                    {i18n.t('macro.gdp')} · {i18n.t(`macro.scenario.${gdp.estimate}`)}
                  </Link>
                </span>
                <span className="md-mono">{i18n.scheduleLabel(event)}</span>
              </div> : <Link to={'/macro/' + event.slug} className="md-calendar-item" onClick={() => dialog.current?.close()}>
                <span>{i18n.dateLabel(iso)}</span>
                <span>{i18n.t(`macro.short.${event.catalyst}`)}
                  {!event.effectiveAt && event.sessionWindow && <small>{i18n.t('macro.tokyoWindow')}</small>}
                  {!!event.overlappingReleases?.length && <small>{i18n.t('macro.overlap2')}</small>}
                </span>
                <span className="md-mono">{i18n.scheduleLabel(event)}</span>
              </Link>}
            </div>
          )
        })}
        <div className="md-between">
          <h3>{i18n.t('macro.seriesHistory')}</h3>
          <button className="md-link action-target" type="button" aria-pressed={sortByMove} onClick={() => { setSortByMove(!sortByMove); }}>
            {sortByMove ? i18n.t('macro.sortByDate') : i18n.t('macro.sortByMedian15mMove')}
          </button>
        </div>
        {series.map(({ catalyst, summary }) => (
          <Link className="md-calendar-item" key={catalyst.key} to={'/macro/' + catalyst.key} onClick={() => dialog.current?.close()}>
            <span>{catalyst.currency}</span>
            <span>{i18n.t(`macro.title.${catalyst.key}`)}</span>
            <span className="md-mono">{summary?.medianAbs15mPct == null ? '—' : i18n.percent(summary.medianAbs15mPct)}</span>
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
  const i18n = useMessages()
  const navigate = useNavigate()
  const { entries, recent, live } = calendar
  const current = seriesLink(selected, replay)
  const first = entries.find(item => item.next)?.next
  const years = new Set(entries.flatMap(({ next }) => next ? [eventTime(next).slice(0, 4)] : []))
  return (
    <aside className="md-rail" aria-label={i18n.t('macro.releaseCalendar')}>
      <div className="md-rail-mobile">
        <Choice label={i18n.t('macro.pickARelease')} value={current} onChange={to => {
          const series = entries.find(item => seriesLink(item.catalyst.key) === to)
          if (series) trackInteraction('filter', `macro_${series.catalyst.key}`)
          else trackInteraction('replay', 'macro_release')
          void navigate(to)
        }}>
          <optgroup label={i18n.t('macro.events2')}>
            {entries.map(({ catalyst, next }) => {
              const date = next ? ' · ' + i18n.dateLabel(eventTime(next), true) : ''
              return (
                <option key={catalyst.key} value={seriesLink(catalyst.key)} aria-label={i18n.shortTitle(catalyst) + date}>
                  {symbol(catalyst.key)}{date}
                </option>
              )
            })}
          </optgroup>
          {!!recent.length && (
            <optgroup label={i18n.t('macro.recentReplays')}>
              {replay && !recent.some(item => item.slug === replay) && (
                <option value={current}>{symbol(selected)} · {i18n.fmt.calendarDay(replay.slice(-10))}</option>
              )}
              {recent.map(({ catalyst, slug, date, joint }) => (
                <option key={slug} value={seriesLink(catalyst.key, slug)}>
                  {joint ? i18n.t('macro.bea.pair') : symbol(catalyst.key)} · {i18n.dateLabel(date, true)}
                </option>
              ))}
            </optgroup>
          )}
        </Choice>
      </div>
      <div className="md-rail-list">
        <h2>{live ? i18n.t('macro.liveUpcoming') : first ? i18n.t('macro.upcoming') : i18n.t('macro.events2')}
          <span>{years.size === 1 && Array.from(years)[0] + ' · '}UTC</span>
        </h2>
        {entries.map(({ catalyst, next }) => {
          const active = selected === catalyst.key && !replay
          const { day, month } = next ? i18n.dayMonth(eventTime(next)) : { day: '—', month: '' }
          return (
            <Link key={catalyst.key} to={seriesLink(catalyst.key)} className="md-upcoming" aria-current={active ? 'true' : undefined}
              onClick={() => { if (!active) trackInteraction('filter', `macro_${catalyst.key}`) }}>
              <span className="md-date">{day}<small>{month}</small></span>
              <span>
                <strong>{i18n.shortTitle(catalyst)}</strong>
                <span className="md-rail-sub">
                  {next && (next === live || live?.companion?.slug === next.slug) && <b className="md-up">{i18n.t('macro.live2')}</b>}
                  {next ? i18n.scheduleLabel(next) : i18n.t('macro.unscheduled')} · {catalyst.currency}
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
          <h2>{i18n.t('macro.recentReplays2')}<span>{i18n.t('macro.plxy15m')}</span></h2>
          {recent.map(({ catalyst, slug, date, change, points, joint }) => (
            <Link key={slug} className="md-between" to={seriesLink(catalyst.key, slug)} aria-current={replay === slug ? 'true' : undefined}
              onClick={() => { if (replay !== slug) trackInteraction('replay', 'macro_release') }}>
              <span>
                <strong>{joint ? i18n.t('macro.bea.pair') : symbol(catalyst.key)}</strong>
                <span className="md-rail-sub">{i18n.dateLabel(date)}</span>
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
