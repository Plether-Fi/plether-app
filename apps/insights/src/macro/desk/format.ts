import type { MacroCatalystKey, MacroManifestEventSummary } from '../types'

export function eventTime(event: MacroManifestEventSummary) {
  return event.effectiveAt ?? event.sessionWindow?.startAt ?? event.originalScheduledAt
}

export function symbol(key: MacroCatalystKey) {
  return key === 'boj' ? 'BoJ' : key.toUpperCase()
}

export { percent } from '../percent'

export function tone(n: number) {
  return n > 0 ? 'md-up' : n < 0 ? 'md-down' : 'md-muted'
}

export function returnColor(value: number) {
  return value > 0 ? 'var(--color-positive-dark)' : value < 0 ? 'var(--color-brand-orange)' : 'var(--color-content-tertiary)'
}

export function pathColor(index: number) {
  return 'var(--md-path-' + String(index % 9) + ')'
}
