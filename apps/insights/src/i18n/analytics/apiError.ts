import { InsightsApiError } from '../../api/client'
import type { Translate } from '..'
import type messages from './en.json'

// Keep service or provider prose out of the UI, including on an English fallback.
export function apiError(t: Translate<keyof typeof messages>, error: unknown, fallback?: string) {
  if (error instanceof InsightsApiError) {
    const { code, status, retryAfterSeconds } = error
    if (code === 'RATE_LIMITED' || status === 429) {
      return retryAfterSeconds != null && retryAfterSeconds > 0
        ? t('analytics.error.retry', { seconds: retryAfterSeconds })
        : t('analytics.error.rate')
    }
    if (code === 'INVALID_ADDRESS') return t('analytics.error.address')
    if (code === 'INVALID_AMOUNT') return t('analytics.error.amount')
    if (code === 'INVALID_SIDE') return t('analytics.error.side')
    if (code === 'RPC_ERROR') return t('analytics.error.rpc')
    if (code === 'NETWORK_ERROR' || status === 0) return t('analytics.error.network')
    if (code === 'FORBIDDEN' || status === 403) return t('analytics.error.forbidden')
    if (code === 'UPGRADE_REQUIRED' || status === 426) return t('analytics.error.upgrade')
    if (code === 'NOT_FOUND' || status === 404) return t('analytics.error.notFound')
  }
  return fallback ?? t('analytics.error.failed')
}
