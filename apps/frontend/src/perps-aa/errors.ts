import type { Hex } from 'viem'
import { normalizeTransactionFailureCode, transactionFailureCode, TRANSACTION_FAILURE_MESSAGES } from '../utils/transactionFailure'
import type { UserOpRevertSource } from './userOpRevert'

export type StableSponsorReason =
  | 'RESTART_ESTIMATION'
  | 'RATE_LIMITED'
  | 'SPONSOR_BUDGET_EXCEEDED'
  | 'SIMULATION_FAILED'
  | 'MUST_CLOSE_OPPOSING'
  | 'INSUFFICIENT_FREE_EQUITY'
  | 'INVALID_ORDER_DEADLINE'
  | 'SPONSOR_UNAVAILABLE'
  | 'POLICY_DENIED'
  | 'PAYMASTER_PAUSED'
  | 'ACCOUNT_NOT_TRUSTED'
  | 'ACCOUNT_DEPLOYMENT_PENDING'
  | 'UNKNOWN'
  | (string & {})

export type StablePreflightReason =
  | 'TRADING_ACCOUNT_UNAVAILABLE'
  | 'INVALID_AMOUNT'
  | 'MANIFEST_NOT_CONFIGURED'
  | 'IDENTITY_NOT_READY'
  | 'MANIFEST_UNAVAILABLE'
  | 'MANIFEST_MISMATCH'
  | 'SPONSORSHIP_DISABLED'
  | 'RUNTIME_UNAVAILABLE'
  | 'OWNER_AUTHORIZATION_UNAVAILABLE'
  | 'OWNER_AUTHORIZATION_FAILED'
  | 'ACTION_BUILD_FAILED'
  | 'OPERATION_STORE_UNAVAILABLE'
  | 'LANE_BUSY'
  | 'BROWSER_COORDINATION_UNAVAILABLE'
  | 'ACCOUNT_NOT_TRUSTED'
  | 'UNKNOWN'

export type UserOperationTerminalStatus =
  | 'execution-reverted'
  | 'dropped'
  | 'replaced'
  | 'expired'
  | 'receipt-timeout'
  | 'signed-not-submitted'
  | 'submission-unknown'

export class SponsoredPreflightError extends Error {
  readonly reason: StablePreflightReason
  override readonly cause: unknown

  constructor(input: {
    reason: StablePreflightReason
    message: string
    cause?: unknown
  }) {
    super(input.message)
    this.name = 'SponsoredPreflightError'
    this.reason = input.reason
    this.cause = input.cause
  }
}

export class SponsorRequestError extends Error {
  readonly reason: StableSponsorReason
  readonly retryable: boolean
  readonly callIndex?: number
  readonly rpcCode?: number
  override readonly cause: unknown

  constructor(input: {
    reason: StableSponsorReason
    message: string
    retryable: boolean
    callIndex?: number
    rpcCode?: number
    cause?: unknown
  }) {
    super(input.message)
    this.name = 'SponsorRequestError'
    this.reason = normalizeTransactionFailureCode(input.reason)
    this.retryable = input.retryable
    this.callIndex = input.callIndex
    this.rpcCode = input.rpcCode
    this.cause = input.cause
  }
}

export class BundlerRequestError extends Error {
  readonly reason?: string
  readonly retryable: boolean
  readonly terminalStatus?: UserOperationTerminalStatus
  readonly replacementUserOperationHash?: string
  readonly data?: Hex
  readonly revertData?: Hex
  readonly revertSelector?: Hex
  readonly revertSource?: UserOpRevertSource | 'simulation'
  readonly contractError?: string
  readonly transactionHash?: Hex
  readonly userOperationHash?: Hex
  readonly onchainIncluded?: boolean
  readonly isOutOfGasLikely?: boolean
  readonly failedOpReason?: string
  override readonly cause: unknown

  constructor(input: {
    message: string
    retryable: boolean
    reason?: string
    terminalStatus?: UserOperationTerminalStatus
    replacementUserOperationHash?: string
    revertData?: Hex
    revertSelector?: Hex
    revertSource?: UserOpRevertSource | 'simulation'
    contractError?: string
    transactionHash?: Hex
    userOperationHash?: Hex
    onchainIncluded?: boolean
    isOutOfGasLikely?: boolean
    failedOpReason?: string
    cause?: unknown
  }) {
    super(input.message)
    this.name = 'BundlerRequestError'
    this.reason = input.reason
    this.retryable = input.retryable
    this.terminalStatus = input.terminalStatus
    this.replacementUserOperationHash = input.replacementUserOperationHash
    this.data = input.revertData
    this.revertData = input.revertData
    this.revertSelector = input.revertSelector
    this.revertSource = input.revertSource
    this.contractError = input.contractError
    this.transactionHash = input.transactionHash
    this.userOperationHash = input.userOperationHash
    this.onchainIncluded = input.onchainIncluded
    this.isOutOfGasLikely = input.isOutOfGasLikely
    this.failedOpReason = input.failedOpReason
    this.cause = input.cause
  }
}

/** The journal will continue watching an included Kernel operation for confirmation. */
export class KernelObservedPendingError extends Error {
  constructor() {
    super('The Trading Account operation was included and is awaiting confirmation. Follow its progress in Activity.')
    this.name = 'KernelObservedPendingError'
  }
}

export class UnsupportedKernelOwnerError extends Error {
  constructor() {
    super('Connect an externally owned wallet (smart-contract wallets are not supported) to use this Trading Account.')
    this.name = 'UnsupportedKernelOwnerError'
  }
}

function causeOf(value: unknown): unknown {
  if (!value || typeof value !== 'object') return undefined
  return (value as { cause?: unknown }).cause
}

function recordOf(value: unknown): Record<string, unknown> | undefined {
  return value && typeof value === 'object'
    ? value as Record<string, unknown>
    : undefined
}

function sponsorMetadata(error: unknown): {
  reason?: StableSponsorReason
  retryable?: boolean
  callIndex?: number
  rpcCode?: number
} {
  let current = error
  const seen = new Set<object>()
  let reason: StableSponsorReason | undefined
  let retryable: boolean | undefined
  let callIndex: number | undefined
  let rpcCode: number | undefined

  for (let depth = 0; depth < 8 && current !== undefined; depth += 1) {
    const record = recordOf(current)
    if (!record || seen.has(record)) break
    seen.add(record)
    const data = recordOf(record.data)
    const currentReason = data?.reason ?? record.reason
    const currentRetryable = data?.retryable ?? record.retryable
    const currentCallIndex = data?.callIndex ?? record.callIndex
    const currentRpcCode = record.code ?? record.rpcCode
    if (reason === undefined && typeof currentReason === 'string') {
      reason = normalizeTransactionFailureCode(currentReason)
    }
    if (retryable === undefined && typeof currentRetryable === 'boolean') {
      retryable = currentRetryable
    }
    if (callIndex === undefined && typeof currentCallIndex === 'number') {
      callIndex = currentCallIndex
    }
    if (rpcCode === undefined && typeof currentRpcCode === 'number') {
      rpcCode = currentRpcCode
    }
    current = record.cause
  }
  return {
    ...(reason !== undefined ? { reason } : {}),
    ...(retryable !== undefined ? { retryable } : {}),
    ...(callIndex !== undefined ? { callIndex } : {}),
    ...(rpcCode !== undefined ? { rpcCode } : {}),
  }
}

export function isRecoveryPending(error: unknown): boolean {
  return sponsorMetadata(error).reason === 'RECOVERY_PENDING'
}

export function isRecoveryUnauthorized(error: unknown): boolean {
  return sponsorMetadata(error).reason === 'RECOVERY_HASH_NOT_AUTHORIZED'
}

/** Preserve only stable gateway codes, never provider messages or payloads. */
export function submissionFailureReason(error: unknown): string {
  const reason = sponsorMetadata(error).reason ?? transactionFailureCode(error)
  return reason && [
    'SECURITY_ATTESTATION_UNAVAILABLE', 'SUBMISSION_PAUSED',
    'SPONSORSHIP_NOT_AUTHORIZED', 'DATABASE_UNAVAILABLE',
    'BUNDLER_UNAVAILABLE', 'SIMULATION_FAILED', 'POLICY_DENIED',
    'RATE_LIMITED', 'INVALID_ORDER_DEADLINE', 'DEADLINE_TOO_CLOSE', 'PAYMASTER_PAUSED',
  ].includes(reason) ? reason : 'SUBMISSION_OUTCOME_UNKNOWN'
}

function walkCauses<T>(
  error: unknown,
  predicate: (value: unknown) => value is T
): T | undefined {
  let current = error
  const seen = new Set<object>()

  for (let depth = 0; depth < 8 && current !== undefined; depth += 1) {
    if (predicate(current)) return current
    if (!current || typeof current !== 'object' || seen.has(current)) return undefined
    seen.add(current)
    current = causeOf(current)
  }

  return undefined
}

export function asSponsorRequestError(error: unknown): SponsorRequestError {
  if (error instanceof SponsorRequestError) return error
  const metadata = sponsorMetadata(error)
  const timedOut = walkCauses(error, (value): value is { name: 'TimeoutError' } => recordOf(value)?.name === 'TimeoutError')

  return new SponsorRequestError({
    reason: metadata.reason ?? (timedOut ? 'SPONSOR_REQUEST_TIMEOUT' : 'UNKNOWN'),
    message: error instanceof Error ? error.message : String(error),
    retryable: metadata.retryable ?? false,
    callIndex: metadata.callIndex,
    rpcCode: metadata.rpcCode,
    cause: error,
  })
}

export function findSponsorRequestError(error: unknown): SponsorRequestError | undefined {
  return walkCauses(
    error,
    (value): value is SponsorRequestError => value instanceof SponsorRequestError
  )
}

/** Only explicit denials prove that this request refused sponsorship. A lost
 * response may still have produced an authorization on the backend. */
export function isDefinitiveSponsorshipRefusal(reason?: string): boolean {
  return reason !== undefined && [
    'RESTART_ESTIMATION', 'RATE_LIMITED', 'SPONSOR_BUDGET_EXCEEDED',
    'SIMULATION_FAILED', 'POLICY_DENIED', 'PAYMASTER_PAUSED',
    'INSUFFICIENT_FREE_EQUITY', 'INVALID_ORDER_DEADLINE', 'MUST_CLOSE_OPPOSING',
    'ACCOUNT_NOT_TRUSTED', 'EXECUTION_GAS_CAP_EXCEEDED',
  ].includes(reason)
}

export function findSponsoredPreflightError(
  error: unknown
): SponsoredPreflightError | undefined {
  return walkCauses(
    error,
    (value): value is SponsoredPreflightError =>
      value instanceof SponsoredPreflightError
  )
}

export function findBundlerRequestError(error: unknown): BundlerRequestError | undefined {
  return walkCauses(
    error,
    (value): value is BundlerRequestError => value instanceof BundlerRequestError
  )
}

export function isExplicitSignatureRejection(error: unknown): boolean {
  const seen = new Set<unknown>()
  for (let current = error; current && typeof current === 'object' && !seen.has(current);) {
    seen.add(current)
    const value = current as { code?: unknown; cause?: unknown }
    if (value.code === 4001) return true
    current = value.cause
  }
  return false
}

export function sponsorReasonMessage(error: SponsorRequestError): string {
  switch (error.reason) {
    case 'CLOSE_ASSISTANCE_UNRESOLVED_OR_ALREADY_COMMITTED':
    case 'ASSISTANCE_RESERVATION_PENDING':
    case 'SAFE_EXPIRY_WAIT':
      return 'Waiting for sponsorship reservation to clear. Authorization expiry and safe reconciliation are separate; check Trading Account activity for updates.'
    case 'INTENT_ALREADY_COMMITTED':
      return 'This order intent was already committed. Check order activity before reviewing a new action.'
    case 'PREPARATION_UNUSABLE':
      return 'The original preparation can no longer be signed. Check recovery and review a new transaction when available.'
    case 'SPONSOR_REQUEST_TIMEOUT':
      return 'The sponsorship response timed out. Check saved transaction recovery before preparing another action.'
    case 'RESTART_ESTIMATION':
      return 'The gas estimate changed. Plether is preparing a fresh sponsored transaction.'
    case 'RATE_LIMITED':
      return 'Too many sponsored requests are in progress. Wait a moment and retry.'
    case 'SPONSOR_BUDGET_EXCEEDED':
      return 'Sponsored gas capacity is temporarily unavailable. Retry later or contact support.'
    case 'SIMULATION_FAILED':
      return 'The transaction was rejected during simulation. Refresh account state and review the action before trying again.'
    case 'MUST_CLOSE_OPPOSING':
      return 'Close your existing position before opening one in the opposite direction. Refresh account state and review the action. Your action was not sent.'
    case 'INSUFFICIENT_FREE_EQUITY':
      return 'Not enough available trading collateral. Reduce the order size or add collateral. Your action was not sent.'
    case 'INVALID_ORDER_DEADLINE':
      return 'The order deadline is invalid. Refresh the order and review it again. Your action was not sent.'
    case 'PAYMASTER_PAUSED':
      return 'Plether gas sponsorship is temporarily paused.'
    case 'POLICY_DENIED':
      return 'This action is not eligible for sponsored network gas.'
    case 'EXECUTION_GAS_CAP_EXCEEDED':
      return 'This action exceeds the sponsored execution-gas limit. Your action was not sent.'
    case 'ACCOUNT_NOT_TRUSTED':
      return 'The configured Trading Account could not be verified.'
    case 'ACCOUNT_DEPLOYMENT_PENDING':
      return 'Your Trading Account deployment is awaiting safe confirmation. This can take several minutes. Wait before retrying; this action has not been sent.'
    case 'SPONSOR_UNAVAILABLE':
      return TRANSACTION_FAILURE_MESSAGES.SPONSOR_UNAVAILABLE
    default:
      return Object.hasOwn(TRANSACTION_FAILURE_MESSAGES, error.reason)
        ? TRANSACTION_FAILURE_MESSAGES[error.reason]
        : TRANSACTION_FAILURE_MESSAGES.SUBMISSION_OUTCOME_UNKNOWN
  }
}
