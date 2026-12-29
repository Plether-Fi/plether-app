import type { MacroCatalyst, MacroCatalystKey, MacroManifestEventSummary } from '../types'

const date = new Intl.DateTimeFormat('en-GB', { timeZone: 'UTC', day: 'numeric', month: 'short' })
const fullDate = new Intl.DateTimeFormat('en-GB', { timeZone: 'UTC', day: 'numeric', month: 'short', year: 'numeric' })
const time = new Intl.DateTimeFormat('en-GB', { timeZone: 'UTC', hour: '2-digit', minute: '2-digit' })

export function dateLabel(iso: string, year = false) {
  return (year ? fullDate : date).format(new Date(iso))
}

export function timeLabel(iso: string) {
  return time.format(new Date(iso))
}

export function eventTime(event: MacroManifestEventSummary) {
  return event.effectiveAt ?? event.sessionWindow?.startAt ?? event.originalScheduledAt
}

export function scheduleLabel(event: MacroManifestEventSummary) {
  if (event.effectiveAt) return timeLabel(event.effectiveAt)
  const session = event.sessionWindow
  return session ? timeLabel(session.startAt) + '–' + timeLabel(session.endAt) : 'Time pending'
}

export function symbol(key: MacroCatalystKey) {
  return key === 'boj' ? 'BoJ' : key.toUpperCase()
}

export function shortTitle(catalyst: MacroCatalyst) {
  return catalyst.shortTitle.replace(' (NFP)', '').replace('FOMC Rate Decision', 'Fed decision').replace(' Rate Decision', ' decision')
}

export function eventTitle(catalyst: MacroCatalyst) {
  return catalyst.title.replace(/ \([A-Z]+\)$/, '').replace(' & Press Conference', '')
}

export function minute(t: number, origin = 'Pre') {
  return t === 0 ? origin : (t < 0 ? '−' : '+') + String(Math.abs(t)) + 'm'
}

export function basisPoints(value: number) {
  const size = Math.abs(value)
  const sign = value > 0 ? '+' : value < 0 ? '−' : ''
  return sign + (size > 0 && size < 0.005 ? '<0.01' : size.toFixed(2))
}

export function percent(n: number, digits = 3, signed = false) {
  const sign = !signed || n === 0 ? '' : n < 0 ? '−' : '+'
  const value = Math.abs(n)
  const unit = 10 ** -digits
  return sign + (value > 0 && value < unit / 2 ? '<' + unit.toFixed(digits) : value.toFixed(digits)) + '%'
}

export function tone(n: number) {
  return n > 0 ? 'md-up' : n < 0 ? 'md-down' : 'md-muted'
}

export function returnColor(value: number) {
  return value > 0 ? 'var(--color-positive-dark)' : value < 0 ? 'var(--color-brand-orange)' : 'var(--color-content-tertiary)'
}

export function pathColor(index: number) {
  return 'var(--md-path-' + String(index % 9) + ')'
}
