import type { Locale, Translate } from '..'
import type messages from './en.json'

type Translator = Translate<keyof typeof messages>

// Normalize only at the display boundary. Filters, event types, and links keep
// their original wire values. Unknown codes remain inspectable verbatim.
const labels = {
  active: 'analytics.active',
  'add margin': 'analytics.addMargin',
  add_margin: 'analytics.addMargin',
  admitted: 'analytics.status.admitted',
  all: 'analytics.all',
  armed: 'analytics.status.armed',
  available: 'analytics.status.available',
  modifying: 'analytics.status.modifying',
  blocked: 'analytics.status.blocked',
  broadcast: 'analytics.status.broadcast',
  canary: 'analytics.status.canary',
  cancelled: 'analytics.cancelled',
  'cleaned up expired order': 'analytics.status.cleanedUpExpiredOrder',
  closed: 'analytics.status.closed',
  completed: 'analytics.status.completed',
  confirmed: 'analytics.status.confirmed',
  confirmed_revert: 'analytics.status.confirmedRevert',
  confirmed_success: 'analytics.status.confirmedSuccess',
  confirming: 'analytics.status.confirming',
  degraded: 'analytics.degraded',
  deposit: 'analytics.status.deposit',
  disabled: 'analytics.status.disabled',
  down: 'analytics.status.down',
  enabled: 'analytics.status.enabled',
  executed: 'analytics.executed',
  execution: 'analytics.execution',
  expired: 'analytics.expired',
  expired_order_cleanup: 'analytics.status.expiredOrderCleanup',
  fad_runway: 'analytics.status.fadRunway',
  failed: 'analytics.status.failed',
  faulted: 'analytics.status.faulted',
  flat: 'analytics.flat',
  frozen: 'analytics.frozen',
  global: 'analytics.status.global',
  healthy: 'analytics.healthy',
  idle: 'analytics.status.idle',
  impaired: 'analytics.status.impaired',
  in_progress: 'analytics.status.inProgress',
  included: 'analytics.status.included',
  indexing: 'analytics.status.indexing',
  issuing: 'analytics.status.issuing',
  junior: 'analytics.junior',
  latched: 'analytics.latched',
  leverage: 'analytics.status.leverage',
  liquidatable_now: 'analytics.liquidatableNow',
  liquidated: 'analytics.liquidated',
  liquidation: 'analytics.liquidation',
  liquidity: 'analytics.liquidity',
  live: 'analytics.live',
  manual_review: 'analytics.status.manualReview',
  nonce_consumed: 'analytics.status.nonceConsumed',
  none: 'analytics.none',
  not_configured: 'analytics.notConfigured',
  not_set: 'analytics.notSet',
  observed_reverted: 'analytics.status.observedReverted',
  observed_succeeded: 'analytics.status.observedSucceeded',
  open: 'analytics.open',
  opened: 'analytics.status.opened',
  oracle: 'analytics.oracle',
  'partial close': 'analytics.status.partialClose',
  partial_close: 'analytics.status.partialClose',
  passed: 'analytics.status.passed',
  paused: 'analytics.paused',
  running: 'analytics.status.running',
  stopped: 'analytics.status.stopped',
  stopping: 'analytics.status.stopping',
  terminated: 'analytics.status.terminated',
  pending: 'analytics.pending',
  pending_open: 'analytics.status.pendingopen',
  pendingopen: 'analytics.status.pendingopen',
  pnl: 'analytics.status.pnl',
  price: 'analytics.price',
  ready: 'analytics.ready',
  reduced: 'analytics.status.reduced',
  rejected: 'analytics.status.rejected',
  replaced: 'analytics.status.replaced',
  reverted: 'analytics.reverted',
  'scale-in': 'analytics.status.scaleIn',
  scale_in: 'analytics.status.scaleIn',
  scheduled_closure: 'analytics.status.scheduledClosure',
  senior: 'analytics.senior',
  settled: 'analytics.settled',
  skipped_solvent: 'analytics.status.skippedsolvent',
  skippedsolvent: 'analytics.status.skippedsolvent',
  sponsored: 'analytics.status.sponsored',
  sponsorship: 'analytics.status.sponsorship',
  sponsorship_expired: 'analytics.status.sponsorshipExpired',
  stale: 'analytics.stale',
  stoploss: 'analytics.status.stoploss',
  succeeded: 'analytics.succeeded',
  takeprofit: 'analytics.status.takeprofit',
  transfer: 'analytics.status.transfer',
  triggered: 'analytics.triggered',
  unavailable: 'analytics.unit.unavailable',
  unknown: 'analytics.unknown',
  unverified: 'analytics.unverified',
  verified: 'analytics.verified',
  warning: 'analytics.status.warning',
  withdraw: 'analytics.status.withdraw',
} as const satisfies Record<string, keyof typeof messages>

export function codeLabel(t: Translator, locale: Locale, value: string) {
  if (locale === 'en') return value
  const key = value.toLowerCase()
  if (key === 'long' || key === 'short') return t('analytics.positionDirection', { side: key })
  return Object.hasOwn(labels, key) ? t(labels[key as keyof typeof labels]) : value
}

// A fill describes a trade event. "Open" can also be the position's status
// and "Close" is the dismiss action on a dialog, with different translations.
export function activityLabel(t: Translator, locale: Locale, value: string) {
  if (locale === 'en') return value
  switch (value.toLowerCase()) {
    case 'open': return t('analytics.activity.open')
    case 'close': return t('analytics.activity.close')
    case 'latest mark': return t('analytics.activity.latestMark')
    case 'market snapshot': return t('analytics.activity.marketSnapshot')
    case 'carried': return t('analytics.activity.carried')
    default: return codeLabel(t, locale, value)
  }
}

export function windowLabel(t: Translator, locale: Locale, value: string) {
  if (locale === 'en') return value
  const period = /^(\d+)([hd])$/i.exec(value)
  if (!period) return codeLabel(t, locale, value)
  return t(period[2].toLowerCase() === 'h' ? 'analytics.unit.hours' : 'analytics.unit.days', { value: period[1] })
}
