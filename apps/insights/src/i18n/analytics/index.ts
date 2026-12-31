import { analyticsBundle } from './bundle'

export const { useMessages, englishMessages } = /* @__PURE__ */ analyticsBundle({})
export type Messages = typeof englishMessages

export function shortHash(hash: string | null | undefined, i18n: Messages = englishMessages): string {
  if (!hash || hash === '0x') return hash === '0x' ? i18n.t('analytics.emptyHash') : i18n.t('analytics.unit.unavailable')
  const trimmed = hash.trim()
  if (trimmed.length <= 16) return trimmed
  return `${trimmed.slice(0, 8)}…${trimmed.slice(-6)}`
}
