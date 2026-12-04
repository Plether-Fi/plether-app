import { captureAnalyticsEvent, captureFrontendLog } from './client'
import { BUILD_COMMIT } from '../config/buildInfo'
import { decodePerpsErrorDetails, getPerpsContractErrorCode } from '../utils/perpsErrors'
import { errorField, TRANSACTION_FAILURE_MESSAGES, readableTransactionMessage, transactionErrorRecords, transactionFailureCode } from '../utils/transactionFailure'

export interface TransactionFailureContext {
  surface: 'perps' | 'wallet' | 'vault'
  action: string
  stage?: string
  attemptId?: string
}
export interface TransactionFailure {
  supportReference: string
  errorCode: string
  message: string
  contractError?: string
  revertSelector?: string
  onchainIncluded?: boolean
  revertSource?: string
}
const references = new WeakMap<object, TransactionFailure>()
const emitted = new Set<string>()
const referenceCodes = new Map<string, string>()
export const isTransactionReference = (value: string | undefined): value is string =>
  value !== undefined && /^(?:tx-)?[0-9a-f]{8}-[0-9a-f]{4}-4[0-9a-f]{3}-[89ab][0-9a-f]{3}-[0-9a-f]{12}$/i.test(value)

export function getReportedTransactionFailure(error: unknown): TransactionFailure | undefined {
  for (const record of transactionErrorRecords(error)) {
    const existing = references.get(record)
    if (existing) return existing
  }
  return undefined
}

export function getTransactionFailureCode(error: unknown): string {
  const existing = getReportedTransactionFailure(error)
  if (existing && existing.errorCode !== 'UNKNOWN') return existing.errorCode
  const diagnostics = extractRevertDiagnostics([...transactionErrorRecords(error)], error)
  return diagnostics.contractError
    ?? (diagnostics.isOutOfGasLikely ? 'OUT_OF_GAS_OR_EMPTY_REVERT' : undefined)
    ?? transactionFailureCode(error)
}

function extractRevertDiagnostics(records: readonly object[], error: unknown): {
  contractError?: string
  revertSelector?: string
  onchainIncluded?: boolean
  revertSource?: string
  isOutOfGasLikely?: boolean
} {
  const decoded = decodePerpsErrorDetails(error)
  let contractError = getPerpsContractErrorCode(error)
  let revertSelector: string | undefined = decoded.selector
  let onchainIncluded: boolean | undefined
  let revertSource: string | undefined
  let isOutOfGasLikely: boolean | undefined

  for (const record of records) {
    if (!contractError) {
      const value = errorField(record, 'contractError')
      if (typeof value === 'string' && /^[A-Za-z][A-Za-z0-9_]{1,95}$/.test(value)) contractError = value
    }
    if (!revertSelector) {
      const value = errorField(record, 'revertSelector')
      if (typeof value === 'string' && /^0x[0-9a-fA-F]{8}$/.test(value)) revertSelector = value.toLowerCase()
    }
    if (onchainIncluded === undefined) {
      const value = errorField(record, 'onchainIncluded')
      if (typeof value === 'boolean') onchainIncluded = value
    }
    if (!revertSource) {
      const value = errorField(record, 'revertSource')
      if (typeof value === 'string' && ['simulation', 'user_op', 'post_op', 'outer_tx', 'direct_tx', 'unknown'].includes(value)) {
        revertSource = value
      }
    }
    if (isOutOfGasLikely === undefined && errorField(record, 'isOutOfGasLikely') === true) {
      isOutOfGasLikely = true
    }
  }
  return { contractError, revertSelector, onchainIncluded, revertSource, isOutOfGasLikely }
}

export function reportTransactionFailure(error: unknown, message: string | undefined, context: TransactionFailureContext): TransactionFailure {
  const records = [...transactionErrorRecords(error)]
  const existing = records.map(record => references.get(record)).find(value => value !== undefined)
  const reference = existing?.supportReference ?? (isTransactionReference(context.attemptId) ? context.attemptId : `tx-${crypto.randomUUID()}`)
  const existingCode = existing?.errorCode && existing.errorCode !== 'UNKNOWN' ? existing.errorCode : undefined
  const diagnostics = extractRevertDiagnostics(records, error)
  const classifiedCode = existingCode
    ?? diagnostics.contractError
    ?? (diagnostics.isOutOfGasLikely ? 'OUT_OF_GAS_OR_EMPTY_REVERT' : undefined)
    ?? transactionFailureCode(error)
  const code = classifiedCode === 'UNKNOWN' ? referenceCodes.get(reference) ?? classifiedCode : classifiedCode
  referenceCodes.set(reference, code)
  const oldestReference = referenceCodes.keys().next().value
  if (referenceCodes.size > 1000 && oldestReference !== undefined) referenceCodes.delete(oldestReference)
  const safeMessage = readableTransactionMessage(message?.replace(/\s*Support reference: (?:tx-)?[0-9a-f-]{36}/gi, '').replace(/\s*Transaction: 0x[0-9a-f]{64}/gi, ''))
  const failure: TransactionFailure = {
    supportReference: reference,
    errorCode: code,
    message: (safeMessage === TRANSACTION_FAILURE_MESSAGES.UNKNOWN || ['NETWORK_ERROR', 'RATE_LIMITED', 'REQUEST_TIMEOUT', 'RECEIPT_TIMEOUT', 'WALLET_DECLINED', 'WALLET_DISCONNECTED'].includes(code)) ? TRANSACTION_FAILURE_MESSAGES[code] ?? safeMessage : safeMessage,
    ...(diagnostics.contractError ?? existing?.contractError ? { contractError: diagnostics.contractError ?? existing?.contractError } : {}),
    ...(diagnostics.revertSelector ?? existing?.revertSelector ? { revertSelector: diagnostics.revertSelector ?? existing?.revertSelector } : {}),
    ...((diagnostics.onchainIncluded ?? existing?.onchainIncluded) !== undefined ? { onchainIncluded: diagnostics.onchainIncluded ?? existing?.onchainIncluded } : {}),
    ...(diagnostics.revertSource ?? existing?.revertSource ? { revertSource: diagnostics.revertSource ?? existing?.revertSource } : {}),
  }
  for (const record of records) references.set(record, failure)
  const eventKey = `${reference}:${failure.errorCode}`
  if (!emitted.has(eventKey)) {
    emitted.add(eventKey)
    const oldest = emitted.values().next().value
    if (emitted.size > 1000 && oldest !== undefined) emitted.delete(oldest)
    const properties = {
      surface: context.surface, action_kind: context.action, stage: context.stage ?? 'transaction',
      support_reference: reference, attempt_id: reference.startsWith('tx-') ? undefined : reference,
      reason_code: failure.errorCode, error_code: failure.errorCode, build_commit: BUILD_COMMIT,
      ...(failure.contractError ? { contract_error: failure.contractError } : {}),
      ...(failure.revertSelector ? { revert_selector: failure.revertSelector } : {}),
      ...(failure.onchainIncluded !== undefined ? { onchain_included: failure.onchainIncluded } : {}),
      ...(failure.revertSource ? { revert_source: failure.revertSource } : {}),
    }
    try {
      captureAnalyticsEvent('transaction failed', properties)
      captureFrontendLog(failure.errorCode === 'WALLET_DECLINED' ? 'warn' : 'error', 'Transaction failed', properties)
    } catch { /* Diagnostics must never interfere with recovery or error presentation. */ }
  }
  return failure
}

export function reportedTransactionError(error: unknown, message: string, context: TransactionFailureContext): Error {
  const failure = reportTransactionFailure(error, message, context)
  // Blockchain references stay local; PostHog receives only the random support ID.
  let hash: string | undefined
  for (const record of transactionErrorRecords(error)) {
    const value = errorField(record, 'transactionHash')
    if (typeof value === 'string' && /^0x[\da-f]{64}$/i.test(value)) { hash = value; break }
    const text = errorField(record, 'message')
    if (typeof text === 'string') hash ??= /(?:Failed tx|Failed transaction|Transaction hash): (0x[\da-f]{64})\b/i.exec(text)?.[1]
  }
  const wrapped = new Error(`${failure.message}${hash ? `\nTransaction: ${hash}` : ''}\n\nSupport reference: ${failure.supportReference}`, { cause: error })
  references.set(wrapped, failure)
  return wrapped
}
