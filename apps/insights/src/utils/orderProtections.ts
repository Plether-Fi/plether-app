import type { OrderProtectionCheck } from '../api/execution'
import { englishMessages, type Messages } from '../i18n/analytics'
import { type AccountProtectionSnapshot } from '../api'
import type { StatusTone } from '../components/StatusPill'

const PROTECTION_STATUS_CODES: Record<string, string> = {
  '0': 'None',
  '1': 'PendingOpen',
  '2': 'Armed',
  '3': 'Triggered',
  '4': 'Executed',
  '5': 'Failed',
  '6': 'Cancelled',
  '7': 'Liquidated',
  '8': 'Latched',
}

const TRIGGERED_LEG_CODES: Record<string, string> = {
  '0': 'None',
  '1': 'TakeProfit',
  '2': 'StopLoss',
}

function readRawField(item: AccountProtectionSnapshot, keys: string[]): string | null {
  for (const key of keys) {
    const value = item[key]
    if (typeof value === 'string' && value.trim().length > 0) return value.trim()
    if (typeof value === 'number' && Number.isFinite(value)) return String(value)
  }
  return null
}

function nonZero(value: string | null): string | null {
  if (!value || value === '0') return null
  return value
}

export interface NormalizedAccountProtection {
  protectionId: string
  parentOrderId: string | null
  linkedOrderId: string | null
  status: string
  triggeredLeg: string | null
  takeProfitTriggerPrice: string | null
  stopLossTriggerPrice: string | null
  triggerMarkPrice: string | null
  triggerBountyAssets: string | null
  armedBlock: string | null
  updatedBlock: string | null
}

export function normalizeAccountProtection(
  item: AccountProtectionSnapshot,
  fallbackId = '—',
): NormalizedAccountProtection {
  const rawStatus = readRawField(item, ['statusName', 'status', 'state'])
  const status = rawStatus ? (PROTECTION_STATUS_CODES[rawStatus] ?? rawStatus) : 'Unknown'
  const rawLeg = readRawField(item, ['triggeredLegName', 'triggeredLeg'])
  const mappedLeg = rawLeg ? (TRIGGERED_LEG_CODES[rawLeg] ?? rawLeg) : null
  const legacyKind = readRawField(item, ['kind', 'protectionType', 'triggerKind'])
  const legacyPrice = nonZero(readRawField(item, ['triggerPrice', 'price']))

  let takeProfitTriggerPrice = nonZero(
    readRawField(item, ['takeProfitTriggerPrice', 'takeProfitPrice']),
  )
  let stopLossTriggerPrice = nonZero(readRawField(item, ['stopLossTriggerPrice', 'stopLossPrice']))

  if (!takeProfitTriggerPrice && legacyKind?.toLowerCase() === 'takeprofit') {
    takeProfitTriggerPrice = legacyPrice
  }
  if (!stopLossTriggerPrice && legacyKind?.toLowerCase() === 'stoploss') {
    stopLossTriggerPrice = legacyPrice
  }

  const triggeredLeg = mappedLeg && mappedLeg !== 'None' ? mappedLeg : null

  return {
    protectionId: readRawField(item, ['protectionId', 'id']) ?? fallbackId,
    parentOrderId: nonZero(readRawField(item, ['parentOrderId'])),
    linkedOrderId: nonZero(readRawField(item, ['linkedOrderId'])),
    status,
    triggeredLeg,
    takeProfitTriggerPrice,
    stopLossTriggerPrice,
    triggerMarkPrice: nonZero(readRawField(item, ['triggerMarkPrice'])),
    triggerBountyAssets: nonZero(readRawField(item, ['triggerBountyAssets'])),
    armedBlock: nonZero(readRawField(item, ['armedBlock'])),
    updatedBlock: nonZero(readRawField(item, ['updatedBlock', 'blockNumber'])),
  }
}

export function protectionLifecycleTone(status: string | null | undefined): StatusTone {
  const lower = (status ?? '').toLowerCase()
  if (lower === 'armed' || lower === 'active' || lower === 'pendingopen') return 'live'
  if (lower === 'executed' || lower === 'triggered') return 'ready'
  if (lower === 'latched' || lower === 'failed') return 'degraded'
  if (lower === 'liquidated') return 'blocked'
  return 'unknown'
}

export function isActivePositionProtectionStatus(status: string): boolean {
  const lower = status.toLowerCase()
  return (
    lower === 'armed' ||
    lower === 'active' ||
    lower === 'pendingopen' ||
    lower === 'triggered' ||
    lower === 'latched'
  )
}

function formatLeverageBps(i18n: Messages, raw: string): string {
  const num = Number(raw)
  if (!Number.isFinite(num)) return raw
  return `${i18n.fmt.decimal(num / 10_000, 2)}x`
}

function shortHash(hash: string): string {
  if (hash.length <= 18) return hash
  return `${hash.slice(0, 10)}…${hash.slice(-6)}`
}

export function formatCheckValue(value: string | null, unit: string, i18n = englishMessages): string {
  if (value == null) return '—'
  switch (unit) {
    case 'seconds':
      return /^\d+$/.test(value) ? i18n.t('analytics.unit.seconds', { value: i18n.fmt.number(BigInt(value)) }) : value
    case 'price':
      return i18n.fmt.formatPrice(value)
    case 'usdg':
      return i18n.fmt.formatCompactAssets(value)
    case 'size':
      return i18n.fmt.formatPlxyQuantity(value)
    case 'bps':
      return formatLeverageBps(i18n, value)
    case 'mode': {
      if (i18n.locale === 'en') return value
      if (value === 'All regimes') return i18n.t('analytics.check.modes')
      if (value.endsWith(' only')) return i18n.t('analytics.check.only', { mode: i18n.code(value.slice(0, -5)) })
      return value.split(' + ').map(i18n.code).join(' + ')
    }
    case 'hash':
      return shortHash(value)
    default:
      return value
  }
}

const checkLabels = {
  execution_window: 'analytics.check.execution_window',
  execution_mode: 'analytics.check.execution_mode',
  config_hash: 'analytics.check.config_hash',
  price_limit: 'analytics.check.price_limit',
  max_execution_bounty: 'analytics.check.max_execution_bounty',
  max_execution_notional: 'analytics.check.max_execution_notional',
  max_gross_debit: 'analytics.check.max_gross_debit',
  max_action_charge: 'analytics.check.max_action_charge',
  max_explicit_fees: 'analytics.check.max_explicit_fees',
  max_post_position_size: 'analytics.check.max_post_position_size',
  min_post_balance: 'analytics.check.min_post_balance',
  min_post_equity: 'analytics.check.min_post_equity',
  max_post_leverage: 'analytics.check.max_post_leverage',
} as const

// The service also sends a prewritten English summary. Reconstruct known
// checks from their typed values so the compact tooltip and full row agree.
export function protectionCopy(check: OrderProtectionCheck, i18n: Messages) {
  const { key, status, limitValue, actualValue, unit } = check
  if (i18n.locale === 'en' || !Object.hasOwn(checkLabels, key)) return check
  const { t } = i18n
  const label = t(checkLabels[key as keyof typeof checkLabels])
  const limit = formatCheckValue(limitValue, unit, i18n)
  const actual = formatCheckValue(actualValue, unit, i18n)
  function detail() {
    switch (key) {
      case 'execution_window':
        if (status === 'failed') return t('analytics.check.expired', { limit })
        if (status !== 'passed') return t('analytics.check.window', { limit })
        return actualValue == null ? t('analytics.check.within', { limit }) : t('analytics.check.filled', { actual, limit })
      case 'execution_mode':
        if (status === 'failed') return t(actualValue == null ? 'analytics.check.disallowed' : 'analytics.check.invalidMode', {
          mode: actual, allowed: limit,
        })
        return t(status === 'passed' && actualValue != null ? 'analytics.check.fillMode' : 'analytics.check.allowed', {
          mode: actual, allowed: limit,
        })
      case 'config_hash':
        if (status === 'not_set') return t('analytics.check.notPinned')
        if (status === 'unavailable') return t('analytics.unit.unavailable')
        return t(status === 'failed' ? 'analytics.check.mismatch' : 'analytics.check.matched', { hash: limit })
      case 'price_limit':
        if (status === 'not_set') return t('analytics.check.slippage')
        if (status === 'unavailable') return t('analytics.check.priceCommitted')
        return t(status === 'failed' ? 'analytics.check.limitFailed' : 'analytics.check.limitPassed')
      default:
        if (status === 'not_set') return t('analytics.unbounded')
        if (key.startsWith('min_')) {
          if (status === 'unavailable') return t('analytics.check.floor')
          return t(status === 'failed' ? 'analytics.check.missed' : 'analytics.check.above')
        }
        if (status === 'unavailable') return t('analytics.check.ceiling')
        return t(status === 'failed' ? 'analytics.check.exceeded' : 'analytics.check.below')
    }
  }
  return { label, detail: detail() }
}
