import { InsightsApiError } from '../../api/client'
import { WalletChangedError, walletRequestRejected } from '../../wallet/errors'
import { analyticsBundle } from '../analytics/bundle'
import messages from './en.json'

export const { useMessages } = /* @__PURE__ */ analyticsBundle(messages)

interface CodeFailure {
  id: Extract<keyof typeof messages, `referrals.error.${string}`>
    | 'analytics.error.address' | 'analytics.error.retry' | 'analytics.error.rate'
  seconds?: number
}

export function codeFailure(error: unknown): CodeFailure {
  if (error instanceof WalletChangedError) return { id: 'referrals.error.changed' }
  if (error instanceof InsightsApiError) {
    const { code, status, retryAfterSeconds } = error
    if (status === 429 || code === 'RATE_LIMITED') {
      return retryAfterSeconds != null && retryAfterSeconds > 0
        ? { id: 'analytics.error.retry', seconds: retryAfterSeconds }
        : { id: 'analytics.error.rate' }
    }
    switch (code) {
      case 'INVALID_ADDRESS': return { id: 'analytics.error.address' }
      case 'INVALID_SIGNATURE': return { id: 'referrals.error.invalid' }
      case 'REFERRAL_TIER_REQUIRED': return { id: 'referrals.error.tier' }
      case 'UNSUPPORTED_WALLET': return { id: 'referrals.error.unsupported' }
      case 'VERIFICATION_UNAVAILABLE': return { id: 'referrals.error.verify' }
      case 'INVALID_CONTENT_TYPE': case 'INVALID_REQUEST': return { id: 'referrals.error.request' }
    }
    if (status >= 500) return { id: 'referrals.error.unavailable' }
  }
  return { id: walletRequestRejected(error) ? 'referrals.error.rejected' : 'referrals.error.failed' }
}
