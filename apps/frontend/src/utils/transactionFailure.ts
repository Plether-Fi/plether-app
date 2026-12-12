/** Keep the legacy gateway reason compatible with the readiness/diagnostic code. */
export function normalizeTransactionFailureCode(code: string): string {
  return code === 'RECONCILER_STALE' ? 'RECONCILIATION_STALE' : code
}

/** Public failure copy and bounded inspection of error envelopes, never request payloads. */
export const TRANSACTION_FAILURE_MESSAGES: Record<string, string> = {
  FUNDING_STEP_FAILED: 'Plether could not complete this funding step. Retry to resume the same allocation.',
  FUNDING_RECOVERY_REQUIRED: 'Your funding needs a recovery check. Contact support with your funding reference.',
  FUNDING_PENDING: 'Funding is still processing in the background. Use Check funding to check the same allocation.',
  DEADLINE_TOO_CLOSE: 'Approval finished too close to the submission deadline. This request was not sent. Review the order again. If an earlier attempt is still pending, check Trading Account activity first.',
  INVALID_ORDER_DEADLINE: 'The order deadline is invalid. Refresh the order and review it again.',
  WALLET_DECLINED: 'You declined the request in your wallet. Review the transaction again when you are ready.',
  WALLET_DISCONNECTED: 'The wallet disconnected. Reconnect it and check account activity before trying again.',
  NETWORK_ERROR: 'The connection failed. Check account activity to see whether the transaction was received before trying again.',
  REQUEST_TIMEOUT: 'The request timed out. Check account activity before retrying; it may still be processing.',
  RECEIPT_TIMEOUT: 'Confirmation is taking longer than expected. Check account activity before submitting another transaction.',
  REQUEST_ABORTED: 'The request was interrupted. Check account activity before trying again.',
  FEE_CAP_TOO_LOW: 'Gas price was below the current base fee. Retry for a fresh gas quote.',
  INSUFFICIENT_FUNDS: 'There are not enough funds for this transaction. Check your token balance and the network gas balance.',
  INSUFFICIENT_GAS_ETH: 'The Trading Account needs more ETH to cover network gas. Add ETH or open Gas settings to check sponsorship.',
  INSUFFICIENT_FREE_EQUITY: 'Not enough available trading collateral. Reduce the order size or add collateral.',
  MUST_CLOSE_OPPOSING: 'Close your existing position before opening one in the opposite direction.',
  RATE_LIMITED: 'Too many requests are in progress. Wait a moment, check account activity, and try again.',
  SPONSOR_BUDGET_EXCEEDED: 'Sponsored gas capacity is temporarily unavailable. Try again later.',
  SPONSORSHIP_BUDGET_UNAVAILABLE: 'Sponsored gas capacity is temporarily unavailable. Open Gas settings to check ETH payment.',
  SPONSORSHIP_INELIGIBLE: 'This Trading Account is outside the current sponsorship cohort. Open Gas settings to check ETH payment.',
  PAYMENT_MODE_UNAVAILABLE: 'The selected gas payment mode is unavailable. Open Gas settings to check the other mode.',
  PAYMASTER_UNDERFUNDED: 'The sponsor has insufficient gas funds. Open Gas settings to check ETH payment.',
  SPONSOR_UNAVAILABLE: 'Gas sponsorship is temporarily unavailable. Check account activity before trying again.',
  SPONSOR_REQUEST_TIMEOUT: 'Gas sponsorship timed out. Check account activity before preparing another transaction.',
  PAYMASTER_PAUSED: 'Gas sponsorship is temporarily paused. Try again when service resumes.',
  RECONCILIATION_STALE: 'Gas sponsorship is temporarily unavailable while accounting catches up. Check Trading Account activity before retrying.',
  POLICY_DENIED: 'This action is not eligible for sponsored gas. Review the action or contact support with your support reference.',
  SIMULATION_FAILED: 'The transaction could not pass the checks before submission. Refresh account state and review the action.',
  EXECUTION_GAS_CAP_EXCEEDED: 'This action exceeds the sponsored gas limit. Reduce its size or contact support.',
  ACCOUNT_NOT_TRUSTED: 'Your Trading Account could not be verified. Refresh the app and check account activity.',
  ACCOUNT_DEPLOYMENT_PENDING: 'Your Trading Account is still being activated. Wait for confirmation before trying again.',
  PREPARATION_UNUSABLE: 'This transaction preparation is no longer valid. Check account activity, then review a fresh transaction.',
  REVIEW_CHANGED: 'The order details changed during approval. Review the latest order before trying again.',
  PREPARED_PAYLOAD_CHANGED: 'The prepared transaction changed. Check account activity and review a fresh transaction.',
  OPERATION_STORE_UNAVAILABLE: 'The app could not save transaction recovery information. Keep this tab open and check account activity before retrying.',
  SECURITY_ATTESTATION_UNAVAILABLE: 'Transaction verification is temporarily unavailable. Check account activity and try again later.',
  SUBMISSION_PAUSED: 'Transaction submission is temporarily paused. Check account activity and try again later.',
  SPONSORSHIP_NOT_AUTHORIZED: 'The gas authorization could not be verified. Check account activity before preparing another transaction.',
  DATABASE_UNAVAILABLE: 'The transaction service is temporarily unavailable. Check account activity before trying again.',
  BUNDLER_UNAVAILABLE: 'The transaction relay is unavailable. Check account activity before retrying; your request may still be processing.',
  SUBMISSION_OUTCOME_UNKNOWN: 'We could not confirm whether this transaction was received. Check account activity before trying again.',
  SUBMISSION_HASH_MISMATCH: 'The transaction response could not be verified. Check account activity before trying again.',
  USER_OPERATION_REVERTED: 'The transaction was included onchain but could not complete. Refresh account state and review the action.',
  OUT_OF_GAS_OR_EMPTY_REVERT: 'The transaction ran out of gas onchain before completing. Check account activity and review a fresh action.',
  CONTRACT_REVERTED: 'The contract rejected this transaction. Refresh account state and review the action before trying again.',
  READINESS_UNAVAILABLE: 'Trading readiness could not be checked. Refresh the app and try again later.',
  OPEN_EXECUTION_UNAVAILABLE: 'Opening positions is currently unavailable. Refresh market status before trying again.',
  PROTECTION_TRIGGER_UNAVAILABLE: 'TP/SL execution is currently unavailable. Refresh your position and check its protection status.',
  LANE_BUSY: 'Another Trading Account action is still in progress. Check account activity before starting a new one.',
  TRADING_ACCOUNT_UNAVAILABLE: 'Your Trading Account is unavailable. Reconnect your wallet and refresh account state.',
  INVALID_AMOUNT: 'Enter an amount greater than zero and within the available balance.',
  MANIFEST_NOT_CONFIGURED: 'Trading is not configured for this network. Check the selected network or contact support.',
  MANIFEST_UNAVAILABLE: 'The trading configuration could not be loaded. Refresh and try again later.',
  MANIFEST_MISMATCH: 'The trading configuration changed. Refresh the app before reviewing another action.',
  IDENTITY_NOT_READY: 'Your wallet connection is not ready. Reconnect the wallet before trying again.',
  SPONSORSHIP_DISABLED: 'Sponsored transactions are currently disabled. Try again when service resumes.',
  RUNTIME_UNAVAILABLE: 'The wallet service is not ready. Reconnect your wallet and refresh the app.',
  OWNER_AUTHORIZATION_UNAVAILABLE: 'Atomic wallet authorization is unavailable for this token configuration. Transfer USDG to your Trading Account, then deposit it into your Margin Account.',
  OWNER_AUTHORIZATION_FAILED: 'Wallet authorization failed. Reconnect the owner wallet and review the request.',
  ACTION_BUILD_FAILED: 'The app could not prepare this action. Refresh account state and review it again.',
  BROWSER_COORDINATION_UNAVAILABLE: 'The app could not coordinate this action across browser tabs. Check account activity before retrying.',
  OPERATION_EXPIRED: 'This transaction preparation expired. Check account activity before reviewing a fresh action.',
  OPERATION_DROPPED: 'The transaction relay stopped tracking this request. Check account activity before trying again.',
  OPERATION_REPLACED: 'Another request replaced this transaction. Check account activity for its outcome.',
  UNKNOWN: 'We could not determine why this transaction failed. Check account activity before retrying, or contact support with your support reference.',
}

export function errorField(value: object, key: string): unknown {
  try { return (value as Record<string, unknown>)[key] } catch { return undefined }
}

export function* transactionErrorRecords(error: unknown): Generator<object> {
  const seen = new Set<object>()
  function* visit(value: unknown, depth: number): Generator<object> {
    if (!value || typeof value !== 'object' || depth > 7 || seen.has(value) || seen.size >= 64) return
    seen.add(value)
    yield value
    for (const key of ['cause', 'error', 'data', 'originalError']) yield* visit(errorField(value, key), depth + 1)
    const details = errorField(value, 'details')
    if (typeof details === 'string' && details.length <= 16_384) {
      try { yield* visit(JSON.parse(details) as unknown, depth + 1) } catch { /* Not a JSON response. */ }
    }
  }
  yield* visit(error, 0)
}

const rejectedFeeCapMessage = /(?:max fee per gas|fee cap) less than (?:the )?block base fee/i

export function isTransactionFeeCapRejected(error: unknown): boolean {
  // Viem also maps "transaction is outdated" to FeeCapTooLowError. Require
  // the actual base-fee rejection text to distinguish it from nonce errors.
  if (typeof error === 'string') return rejectedFeeCapMessage.test(error)
  for (const record of transactionErrorRecords(error)) {
    for (const field of ['message', 'details']) {
      const message = errorField(record, field)
      if (typeof message === 'string' && rejectedFeeCapMessage.test(message)) return true
    }
  }
  return false
}

export type TransportOrRpcFailureCode =
  | 'WALLET_DECLINED'
  | 'WALLET_DISCONNECTED'
  | 'RATE_LIMITED'
  | 'REQUEST_TIMEOUT'
  | 'REQUEST_ABORTED'
  | 'NETWORK_ERROR'

export function classifyTransportOrRpcError(error: unknown): TransportOrRpcFailureCode | undefined {
  let fallback: 'REQUEST_TIMEOUT' | 'REQUEST_ABORTED' | 'NETWORK_ERROR' | undefined
  for (const record of transactionErrorRecords(error)) {
    const code = errorField(record, 'code')
    const httpStatus = errorField(record, 'status')
    const name = errorField(record, '_tag') ?? errorField(record, 'name')
    if (code === 4001 || code === 'ACTION_REJECTED' || name === 'UserRejectedError' || name === 'UserRejectedRequestError') return 'WALLET_DECLINED'
    if (code === 4900 || code === 4901) return 'WALLET_DISCONNECTED'
    if (code === -32005 || httpStatus === 429 || name === 'LimitExceededRpcError') return 'RATE_LIMITED'
    if (name === 'TimeoutError' || httpStatus === 504) {
      if (fallback === undefined || fallback === 'NETWORK_ERROR') fallback = 'REQUEST_TIMEOUT'
    } else if (name === 'AbortError') {
      if (fallback === undefined || fallback === 'NETWORK_ERROR') fallback = 'REQUEST_ABORTED'
    } else if (
      name === 'NetworkError' ||
      name === 'ResourceUnavailableRpcError' ||
      code === -32002 ||
      (typeof httpStatus === 'number' && httpStatus >= 500) ||
      (name === 'HttpRequestError' && (typeof httpStatus !== 'number' || httpStatus >= 500))
    ) {
      fallback ??= 'NETWORK_ERROR'
    }
  }
  return fallback
}

export function transactionFailureCode(error: unknown): string {
  if (isTransactionFeeCapRejected(error)) return 'FEE_CAP_TOO_LOW'
  let fallback = 'UNKNOWN'
  for (const record of transactionErrorRecords(error)) {
    const rawReason = errorField(record, 'diagnosticCode') ?? errorField(record, 'reason')
    const reason = typeof rawReason === 'string' ? normalizeTransactionFailureCode(rawReason) : rawReason
    if (typeof reason === 'string' && Object.hasOwn(TRANSACTION_FAILURE_MESSAGES, reason) && reason !== 'UNKNOWN') {
      if (reason !== 'SUBMISSION_OUTCOME_UNKNOWN') return reason
      fallback = reason
    }
    const code = errorField(record, 'code')
    const name = errorField(record, '_tag') ?? errorField(record, 'name')
    if (code === 4001 || code === 'ACTION_REJECTED' || name === 'UserRejectedError' || name === 'UserRejectedRequestError') return 'WALLET_DECLINED'
    if (code === 4900 || code === 4901) return 'WALLET_DISCONNECTED'
    if (name === 'InsufficientFundsError') return 'INSUFFICIENT_FUNDS'
    if (name === 'PerpsOrderFundingShortfallError') return 'INSUFFICIENT_FREE_EQUITY'
    if (name === 'PerpsOrderPositionConflictError') return 'MUST_CLOSE_OPPOSING'
    if (name === 'ContractRevertError' || name === 'TransactionRevertError' || errorField(record, 'terminalStatus') === 'execution-reverted') fallback = 'CONTRACT_REVERTED'
    const status = errorField(record, 'terminalStatus')
    if (status === 'receipt-timeout') fallback = 'RECEIPT_TIMEOUT'
    if (status === 'signature-declined') return 'WALLET_DECLINED'
    if (status === 'expired') fallback = 'OPERATION_EXPIRED'
    if (status === 'dropped') fallback = 'OPERATION_DROPPED'
    if (status === 'replaced') fallback = 'OPERATION_REPLACED'
    if (status === 'submission-unknown' || status === 'signed-not-submitted') fallback = 'SUBMISSION_OUTCOME_UNKNOWN'
  }
  if (fallback === 'UNKNOWN' || fallback === 'SUBMISSION_OUTCOME_UNKNOWN') {
    const transportCode = classifyTransportOrRpcError(error)
    if (transportCode) return transportCode
  }
  if (fallback !== 'UNKNOWN') return fallback
  const texts: string[] = []
  if (typeof error === 'string') {
    texts.push(error)
  } else {
    for (const record of transactionErrorRecords(error)) {
      for (const field of ['details', 'shortMessage', 'message']) {
        const value = errorField(record, field)
        if (typeof value === 'string' && value) texts.push(value)
      }
    }
  }
  // Only output a closed classification; the provider's text never becomes telemetry.
  // Test patterns across all records in specificity order so a generic outer wrapper
  // never overrides a more specific inner cause.
  const anyMatches = (pattern: RegExp) => texts.some(text => pattern.test(text))
  if (anyMatches(/user (?:rejected|denied|cancelled|canceled|disapproved|declined|refused)|disapproved requested|rejected by (?:the )?user|cancell?ed by (?:the )?user|signature (?:request was )?(?:declined|rejected)|declined the request in your wallet|rejected in wallet|transaction was rejected|action_rejected|wallet (?:transaction was )?(?:declined|rejected)/i)) return 'WALLET_DECLINED'
  if (anyMatches(/rpc rate limit|rate limit exceeded|too many requests/i)) return 'RATE_LIMITED'
  if (anyMatches(/insufficient (funds|token|balance)|not enough.*(funds|balance|gas)/i)) return 'INSUFFICIENT_FUNDS'
  if (anyMatches(/timeout|timed out/i)) return 'REQUEST_TIMEOUT'
  if (anyMatches(/network|failed to fetch|http request failed|rpc unavailable/i)) return 'NETWORK_ERROR'
  if (anyMatches(/intrinsic gas too low|gas required exceeds allowance/i)) return 'SIMULATION_FAILED'
  if (anyMatches(/\bout of gas\b/i)) return 'OUT_OF_GAS_OR_EMPTY_REVERT'
  if (anyMatches(/revert|contract rejected|engine rejected/i)) return 'CONTRACT_REVERTED'
  return fallback
}

/** Keep useful application copy, but never print a provider diagnostic dump. */
export function readableTransactionMessage(message: string | undefined): string {
  if (!message || /^(unknown error|transaction failed|unknown reason|an unknown rpc error occurred\.?)$/i.test(message.trim()) || message.length > 600 || /\S{120}/.test(message)
    || /current account state:|request arguments:|request body:|raw call arguments:|contract call:|\bviem@|https?:\/\/|\b0x[\da-f]{40,}|\b(signature|calldata|paymasterData)\s*[:=]/i.test(message)) {
    return TRANSACTION_FAILURE_MESSAGES.UNKNOWN
  }
  return message
}
