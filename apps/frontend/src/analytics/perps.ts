import { getInsightsAttribution } from './attribution'
import {
  captureAnalyticsEvent,
  captureFrontendLog,
  type AnalyticsProperties,
  type AnalyticsPropertyValue,
} from './client'
import { getReportedTransactionFailure, getTransactionFailureCode } from './transactionErrors'

export type PerpsDirection = 'long' | 'short'
export type PerpsConnectedState = 'connected' | 'disconnected'
export type PerpsChainState = 'correct_chain' | 'wrong_chain' | 'unknown'
export type PerpsCloseReason = 'backdrop' | 'close_button' | 'escape' | 'state_change' | 'browser_back'
export type PerpsOrderLifecycleEvent =
  | 'commit_started'
  | 'commit_pending'
  | 'commit_succeeded'
  | 'commit_failed'
  | 'reveal_started'
  | 'reveal_succeeded'
  | 'reveal_failed'
  | 'executed'
  | 'failed'
export type PerpsMarginLifecycleEvent =
  | 'deposit_opened'
  | 'deposit_submitted'
  | 'deposit_succeeded'
  | 'deposit_failed'
  | 'withdraw_opened'
  | 'withdraw_submitted'
  | 'withdraw_succeeded'
  | 'withdraw_failed'
export type PerpsSponsoredOperationStatus =
  | 'resume-started'
  | 'signature-declined'
  | 'preparation-pending'
  | 'sponsorship-refused'
  | 'preflight_failed'
  | 'building'
  | 'requesting-stub'
  | 'estimating'
  | 'requesting-sponsorship'
  | 'awaiting-signature'
  | 'journaling'
  | 'submitting'
  | 'confirming'
  | 'confirmed'
  | 'failed'
  | 'cancelled'
  | 'execution-reverted'
  | 'dropped'
  | 'replaced'
  | 'expired'
  | 'receipt-timeout'
  | 'signed-not-submitted'
  | 'submission-unknown'

export type PerpsAnalyticsProperties = AnalyticsProperties

export function trackPerpsKernelOutcome(input: {
  mode: 'eth' | 'sponsored'
  outcome: 'quote_ready' | 'quote_failed' | 'submission_unknown' | 'included' | 'execution_reverted'
    | 'nonce_consumed' | 'sponsorship_expired' | 'cancelled'
  maximum?: bigint
  actual?: bigint
  error?: unknown
  contractError?: string
  revertSelector?: string
  onchainIncluded?: boolean
  revertSource?: string
}): void {
  const reason = input.error instanceof Error && 'reason' in input.error ? input.error.reason : undefined
  const reasons = ['INSUFFICIENT_GAS_ETH', 'PAYMENT_MODE_UNAVAILABLE', 'SPONSORSHIP_INELIGIBLE',
    'SPONSORSHIP_BUDGET_UNAVAILABLE', 'SPONSORSHIP_RECONCILIATION_UNAVAILABLE', 'PAYMASTER_UNDERFUNDED',
    'PAYMASTER_PAUSED', 'BUNDLER_UNAVAILABLE', 'RATE_LIMITED', 'SIMULATION_FAILED']
  const category = typeof reason === 'string' && reasons.includes(reason) ? reason : undefined
  const errorContractName = input.contractError ?? (input.error instanceof Error && 'contractError' in input.error && typeof input.error.contractError === 'string'
    ? input.error.contractError : undefined)
  const errorRevertSelector = input.revertSelector ?? (input.error instanceof Error && 'revertSelector' in input.error && typeof input.error.revertSelector === 'string'
    ? input.error.revertSelector : undefined)
  const { actual, maximum } = input
  const usage = actual === undefined || maximum === undefined || maximum <= 0n ? undefined
    : actual > maximum ? 'above_maximum' : actual * 2n < maximum ? 'below_half' : 'half_to_maximum'
  captureAnalyticsEvent('perps kernel operation', compactProperties({
    surface: 'perps', account_mode: 'kernel', gas_payment_mode: input.mode,
    lifecycle_state: input.outcome, reason_code: errorContractName ?? category, gas_estimate_usage: usage,
    contract_error: errorContractName, revert_selector: errorRevertSelector,
    onchain_included: input.onchainIncluded, revert_source: input.revertSource,
  }))
}

function compactProperties(properties: PerpsAnalyticsProperties = {}): PerpsAnalyticsProperties {
  return Object.fromEntries(
    Object.entries(properties).filter(([, value]) => value !== undefined && value !== null)
  )
}

function failureLogLevel(properties?: PerpsAnalyticsProperties): 'warn' | 'error' {
  return properties?.error_category === 'user_rejected' || properties?.error_code === 'WALLET_DECLINED'
    ? 'warn'
    : 'error'
}

function failedOrderOperation(event: PerpsOrderLifecycleEvent): string | undefined {
  if (event === 'commit_failed') return 'order_commit'
  if (event === 'reveal_failed') return 'order_reveal'
  if (event === 'failed') return 'order_lifecycle'
  return undefined
}

function failedMarginOperation(event: PerpsMarginLifecycleEvent): string | undefined {
  if (event === 'deposit_failed') return 'margin_deposit'
  if (event === 'withdraw_failed') return 'margin_withdraw'
  return undefined
}

export function trackPerpsPageViewed(properties?: PerpsAnalyticsProperties): void {
  const attribution = getInsightsAttribution()
  captureAnalyticsEvent('perps page viewed', compactProperties({
    surface: 'perps',
    ...(attribution ?? {}),
    ...properties,
  }))
}

export function trackVaultsEvent(event: 'page viewed' | 'deposit queued'): void {
  captureAnalyticsEvent(`vaults ${event}`, {
    surface: 'vaults',
    ...getInsightsAttribution(),
  })
}

export function trackPerpsButtonClicked(
  buttonId: string,
  properties?: PerpsAnalyticsProperties
): void {
  captureAnalyticsEvent('perps button clicked', compactProperties({
    surface: 'perps',
    button_id: buttonId,
    ...properties,
  }))
}

export function trackPerpsModalOpened(
  modalId: string,
  properties?: PerpsAnalyticsProperties
): void {
  captureAnalyticsEvent('perps modal opened', compactProperties({
    surface: 'perps',
    modal_id: modalId,
    ...properties,
  }))
}

export function trackPerpsModalClosed(
  modalId: string,
  properties?: PerpsAnalyticsProperties
): void {
  captureAnalyticsEvent('perps modal closed', compactProperties({
    surface: 'perps',
    modal_id: modalId,
    ...properties,
  }))
}

export function trackPerpsOrderLifecycle(
  event: PerpsOrderLifecycleEvent,
  properties?: PerpsAnalyticsProperties
): void {
  const attribution =
    event === 'commit_started' || event === 'executed'
      ? getInsightsAttribution()
      : null
  const compacted = compactProperties({
    surface: 'perps',
    ...(attribution ?? {}),
    ...properties,
  })
  captureAnalyticsEvent(`perps order ${event}`, compacted)

  const operation = failedOrderOperation(event)
  if (operation) {
    captureFrontendLog(failureLogLevel(properties), 'perps order lifecycle failed', {
      ...compacted,
      component: 'perps_trade_ticket',
      operation,
      outcome: 'failure',
    })
  }
}

export function trackPerpsMarginLifecycle(
  event: PerpsMarginLifecycleEvent,
  properties?: PerpsAnalyticsProperties
): void {
  const compacted = compactProperties({
    surface: 'perps',
    ...(event === 'deposit_succeeded' ? getInsightsAttribution() : null),
    ...properties,
  })
  captureAnalyticsEvent(`perps margin ${event}`, compacted)

  const operation = failedMarginOperation(event)
  if (operation) {
    captureFrontendLog(failureLogLevel(properties), 'perps margin lifecycle failed', {
      ...compacted,
      component: 'perps_trade_ticket',
      operation,
      outcome: 'failure',
    })
  }
}

export function trackPerpsValidationBlocked(
  reason: string,
  properties?: PerpsAnalyticsProperties
): void {
  captureAnalyticsEvent('perps validation blocked', compactProperties({
    surface: 'perps',
    validation_reason: reason,
    ...properties,
  }))
}

export function trackPerpsValidationState(
  reason: string,
  properties?: PerpsAnalyticsProperties
): void {
  captureAnalyticsEvent('perps validation state', compactProperties({
    surface: 'perps',
    validation_reason: reason,
    ...properties,
  }))
}

export function trackPerpsSponsoredOperation(
  status: PerpsSponsoredOperationStatus,
  properties?: PerpsAnalyticsProperties
): void {
  captureAnalyticsEvent('perps sponsored operation', compactProperties({
    surface: 'perps',
    sponsorship_status: status,
    ...properties,
  }))
  if (['failed', 'execution-reverted', 'dropped', 'replaced', 'expired', 'receipt-timeout', 'signed-not-submitted', 'submission-unknown', 'preflight_failed'].includes(status)) {
    const expected = properties?.error_category === 'user_rejected' || status === 'expired'
      || status === 'preflight_failed' || status === 'replaced'
      || ['DEADLINE_TOO_CLOSE', 'POLICY_DENIED', 'ACCOUNT_DEPLOYMENT_PENDING', 'SPONSOR_BUDGET_EXCEEDED', 'PAYMASTER_PAUSED', 'RATE_LIMITED'].includes(String(properties?.reason_code))
    captureFrontendLog(expected ? 'warn' : 'error', 'Sponsored operation did not complete', {
      ...compactProperties(properties), component: 'sponsored_operation', stage: status, outcome: ['receipt-timeout', 'submission-unknown'].includes(status) ? 'unknown' : status === 'signed-not-submitted' ? 'not_submitted' : expected ? 'rejected' : 'failure',
    })
  }
}

export function perpsConnectedState(isConnected: boolean): PerpsConnectedState {
  return isConnected ? 'connected' : 'disconnected'
}

export function perpsChainState(isConnected: boolean, isCorrectChain: boolean): PerpsChainState {
  if (!isConnected) return 'unknown'
  return isCorrectChain ? 'correct_chain' : 'wrong_chain'
}

export function perpsSizeBucket(value: number): AnalyticsPropertyValue {
  if (!Number.isFinite(value) || value <= 0) return 'zero'
  if (value < 100) return 'lt_100'
  if (value < 1_000) return '100_999'
  if (value < 10_000) return '1k_10k'
  if (value < 100_000) return '10k_100k'
  return 'gte_100k'
}

const ORACLE_ERROR_CODES = new Set([
  'CfdEngine__MarkPriceStale',
  'CfdEngine__MarkPriceOutOfOrder',
  'OrderRouter__MarkPriceOutOfOrder',
  'OrderRouter__ProtectionMarkTooStale',
  'OrderRouter__ConditionalTriggerFrozen',
])

const INSUFFICIENT_BALANCE_CODES = new Set([
  'INSUFFICIENT_FUNDS',
  'INSUFFICIENT_GAS_ETH',
  'INSUFFICIENT_FREE_EQUITY',
  'MarginClearinghouse__InsufficientBalance',
  'MarginClearinghouse__InsufficientFreeEquity',
  'MarginClearinghouse__InsufficientAssetsForSettlement',
  'OrderRouter__InsufficientFreeEquity',
])

const TIMEOUT_OR_EXPIRED_CODES = new Set([
  'REQUEST_TIMEOUT',
  'RECEIPT_TIMEOUT',
  'SPONSOR_REQUEST_TIMEOUT',
  'OPERATION_EXPIRED',
  'DEADLINE_TOO_CLOSE',
  'INVALID_ORDER_DEADLINE',
  'OrderRouter__InvalidExecutionWindow',
  'OrderRouter__InvalidSubmitBy',
])

const NETWORK_OR_CHAIN_CODES = new Set([
  'NETWORK_ERROR',
  'WALLET_DISCONNECTED',
  'FEE_CAP_TOO_LOW',
  'REQUEST_ABORTED',
  'BUNDLER_UNAVAILABLE',
])

const CONTRACT_REVERT_CODES = new Set([
  'CONTRACT_REVERTED',
  'USER_OPERATION_REVERTED',
  'SIMULATION_FAILED',
  'MUST_CLOSE_OPPOSING',
  'EnforcedPause',
  'arithmetic_panic',
  'solidity_panic',
])

const SPONSORSHIP_OR_SERVICE_CODES = new Set([
  'FUNDING_STEP_FAILED',
  'FUNDING_RECOVERY_REQUIRED',
  'FUNDING_PENDING',
  'RATE_LIMITED',
  'SPONSOR_BUDGET_EXCEEDED',
  'SPONSORSHIP_BUDGET_UNAVAILABLE',
  'SPONSORSHIP_INELIGIBLE',
  'PAYMENT_MODE_UNAVAILABLE',
  'PAYMASTER_UNDERFUNDED',
  'SPONSOR_UNAVAILABLE',
  'PAYMASTER_PAUSED',
  'RECONCILIATION_STALE',
  'POLICY_DENIED',
  'EXECUTION_GAS_CAP_EXCEEDED',
  'ACCOUNT_NOT_TRUSTED',
  'ACCOUNT_DEPLOYMENT_PENDING',
  'PREPARATION_UNUSABLE',
  'REVIEW_CHANGED',
  'PREPARED_PAYLOAD_CHANGED',
  'OPERATION_STORE_UNAVAILABLE',
  'SECURITY_ATTESTATION_UNAVAILABLE',
  'SUBMISSION_PAUSED',
  'SPONSORSHIP_NOT_AUTHORIZED',
  'DATABASE_UNAVAILABLE',
  'SUBMISSION_OUTCOME_UNKNOWN',
  'SUBMISSION_HASH_MISMATCH',
  'READINESS_UNAVAILABLE',
  'OPEN_EXECUTION_UNAVAILABLE',
  'PROTECTION_TRIGGER_UNAVAILABLE',
  'LANE_BUSY',
  'TRADING_ACCOUNT_UNAVAILABLE',
  'MANIFEST_NOT_CONFIGURED',
  'MANIFEST_UNAVAILABLE',
  'MANIFEST_MISMATCH',
  'IDENTITY_NOT_READY',
  'SPONSORSHIP_DISABLED',
  'RUNTIME_UNAVAILABLE',
  'OWNER_AUTHORIZATION_UNAVAILABLE',
  'OWNER_AUTHORIZATION_FAILED',
  'ACTION_BUILD_FAILED',
  'BROWSER_COORDINATION_UNAVAILABLE',
  'OPERATION_DROPPED',
  'OPERATION_REPLACED',
])

export function perpsErrorCategoryForCode(code: string): string | undefined {
  if (code === 'WALLET_DECLINED') return 'user_rejected'
  if (code === 'CfdOrderPolicyEvaluator__SlippageToleranceTooTight') return 'slippage'
  if (code === 'INVALID_AMOUNT') return 'validation'
  if (INSUFFICIENT_BALANCE_CODES.has(code)) return 'insufficient_balance'
  if (TIMEOUT_OR_EXPIRED_CODES.has(code)) return 'timeout_or_expired'
  if (NETWORK_OR_CHAIN_CODES.has(code)) return 'network_or_chain'
  if (code.startsWith('PletherOracle__') || ORACLE_ERROR_CODES.has(code)) return 'oracle'
  if (CONTRACT_REVERT_CODES.has(code) || code.includes('__')) return 'contract_revert'
  if (SPONSORSHIP_OR_SERVICE_CODES.has(code)) return 'sponsorship_or_service'
  return undefined
}

export function perpsErrorCategory(error: unknown): string {
  const code = getTransactionFailureCode(error)
  const structured = perpsErrorCategoryForCode(code)
  if (structured) return structured

  const message = error instanceof Error ? error.message : String(error)
  const normalized = message.toLowerCase()
  if (
    normalized.startsWith('signature declined.') ||
    normalized.includes('user rejected') ||
    normalized.includes('user denied') ||
    normalized.includes('rejected in wallet') ||
    normalized.includes('declined the request in your wallet')
  ) {
    return 'user_rejected'
  }
  if (normalized.includes('slippage')) return 'slippage'
  if (normalized.includes('network') || normalized.includes('chain')) return 'network_or_chain'
  if (normalized.includes('allowance') || normalized.includes('approve')) return 'allowance'
  if (normalized.includes('insufficient') || normalized.includes('exceeds')) return 'insufficient_balance'
  if (normalized.includes('pyth') || normalized.includes('hermes') || normalized.includes('price')) return 'oracle'
  if (normalized.includes('timeout') || normalized.includes('expired')) return 'timeout_or_expired'
  if (normalized.includes('reverted') || normalized.includes('contract rejected') || normalized.includes('engine rejected')) {
    return 'contract_revert'
  }
  return 'unknown'
}

export function perpsErrorProperties(error: unknown): PerpsAnalyticsProperties {
  const reported = getReportedTransactionFailure(error)
  const code = getTransactionFailureCode(error)
  return compactProperties({
    error_category: perpsErrorCategory(error),
    error_code: code !== 'UNKNOWN' ? code : undefined,
    support_reference: reported?.supportReference,
    contract_error: reported?.contractError,
    revert_selector: reported?.revertSelector,
    onchain_included: reported?.onchainIncluded,
    revert_source: reported?.revertSource,
  })
}

/** Recovery telemetry is deliberately bounded and excludes wallet proofs/tokens. */
export function trackPerpsPreparationRecovery(input: {
  attemptId: string
  outcome: 'waiting' | 'ready' | 'check-unavailable' | 'verified' | 'retired' | 'unresolved' | 'ambiguous' | 'missing'
    | 'verification-failed' | 'status-failed' | 'resume-failed' | 'discard-failed'
  reason?: string
  durationMs?: number
}): void {
  captureAnalyticsEvent('perps preparation recovery', compactProperties({
    attempt_id: /^[0-9a-f-]{36}$/i.test(input.attemptId) ? input.attemptId : undefined,
    outcome: input.outcome,
    reason_code: input.reason && /^[A-Z_]{1,64}$/.test(input.reason) ? input.reason : undefined,
    confirmation_duration_ms: typeof input.durationMs === 'number' && Number.isFinite(input.durationMs)
      ? Math.min(604_800_000, Math.max(0, Math.floor(input.durationMs))) : undefined,
  }))
}

export type PerpsBridgeEventName =
  | 'tab_opened'
  | 'quote_loaded'
  | 'submitted'
  | 'settled'
  | 'failed'
  | 'atomic_deposited'
  | 'handoff_deposited'
  | 'deposit_address_created'
  | 'deposit_address_settled'

export function trackPerpsBridgeEvent(
  event: PerpsBridgeEventName,
  properties: PerpsAnalyticsProperties = {},
): void {
  captureAnalyticsEvent(`perps bridge ${event}`, compactProperties({
    surface: 'perps',
    ...(event === 'atomic_deposited' || event === 'handoff_deposited' ? getInsightsAttribution() : null),
    ...properties,
  }))
}
