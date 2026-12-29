import { selectPrimaryMacroEvent } from '../../api/macro'
import type { MacroManifest, MacroManifestEventSummary } from '../types'
import { eventTime } from './format'

function timestamp(event: MacroManifestEventSummary) {
  return Date.parse(eventTime(event))
}

export function buildCalendar(manifest: MacroManifest, now: number) {
  const primary = selectPrimaryMacroEvent(manifest, now)
  const upcoming = manifest.events
    .filter(event => (event.schedulingStatus === 'scheduled' || event.schedulingStatus === 'rescheduled') && timestamp(event) > now)
    .sort((a, b) => timestamp(a) - timestamp(b))
  const live = primary?.kind === 'live' ? primary.event : undefined
  const entries = manifest.catalysts.map(catalyst => {
    const companion = live?.companion?.catalyst === catalyst.key
      ? manifest.events.find(e => e.slug === live.companion?.slug) : undefined
    const next = live?.catalyst === catalyst.key ? live : companion ?? upcoming.find(event => event.catalyst === catalyst.key)
    const summary = manifest.hubSummaries[catalyst.key]
    return { catalyst, next, summary }
  }).sort((a, b) => (a.next ? timestamp(a.next) : Infinity) - (b.next ? timestamp(b.next) : Infinity))
  const recent = entries.flatMap(({ catalyst, summary }) => {
    const latest = summary?.latestReplay
    if (!latest?.effectiveAt || latest.return15mPct == null) return []
    const other = manifest.events.find(e => e.slug === latest.slug)?.companion
    const joint = other && manifest.hubSummaries[other.catalyst]?.latestReplay?.slug === other.slug
    if (joint && catalyst.key === 'gdp') return []
    return [{ catalyst, joint, slug: latest.slug, date: latest.effectiveAt, change: latest.return15mPct, points: latest.sparklinePoints }]
  }).sort((a, b) => Date.parse(b.date) - Date.parse(a.date))
  return { entries, recent, upcoming, primary, live }
}

export type Calendar = ReturnType<typeof buildCalendar>
export type CalendarEntry = Calendar['entries'][number]
