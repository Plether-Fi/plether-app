import { decodeErrorResult, type Hex } from 'viem'
import {
  classifyTransportOrRpcError,
  errorField,
  readableTransactionMessage,
  TRANSACTION_FAILURE_MESSAGES,
  transactionErrorRecords,
  transactionFailureCode,
} from './transactionFailure'
import { TaggedError, matchErrorPartial } from 'better-result'

const ERROR_SELECTORS: Record<string, string> = {
  // ERC4626 errors
  '0x284ff667': 'Exceeds maximum mint amount',
  '0x79012fb2': 'Exceeds maximum deposit amount',
  '0xb94abeec': 'Exceeds maximum redeem amount - position may be locked or insufficient liquidity',
  '0xfe9cceec': 'Exceeds maximum withdraw amount',

  // Plether tranche vault & house pool errors
  '0x01840768': 'The pool cannot cover unassigned LP assets right now. Try again after the next settlement.',
  '0x053347a4': 'Vault shares are still in the one-hour deposit cooldown',
  '0x0b08f6ec': 'Deposit exceeds the current vault deposit limit',
  '0x15fb1002': 'Vault deposits are currently unavailable',
  '0x1ac3a5cc': 'Cannot deposit for an existing holder from a different wallet',
  '0x470a09ff': 'Withdraw at least 1 USDG, or withdraw your full remaining balance',
  '0x54de5ac1': 'This deposit exceeds the vault share supply limit. Try a smaller amount.',
  '0x5616d460': 'This tranche is terminally wiped and cannot accept deposits',
  '0xadb193ba': 'Withdrawal exceeds the current vault withdrawal limit',
  '0xd88a5404': 'Deposit at least 1 USDG',
  '0xf563b79c': 'Vault trading lifecycle is not active',
  '0xf5afaf53': 'Senior impairment currently blocks tranche deposits',

  // ERC20 errors
  '0x94280d62': 'Invalid spender address',
  '0x96c6fd1e': 'Invalid sender address',
  '0xe450d38c': 'Insufficient token balance',
  '0xe602df05': 'Invalid approver address',
  '0xec442f05': 'Invalid receiver address',
  '0xfb8f41b2': 'Insufficient token allowance',

  // ERC2612 errors
  '0x4b800e46': 'Invalid permit signer',
  '0x62791302': 'Permit signature expired',
  '0x752d88c0': 'Invalid account nonce',

  // Signature errors
  '0xd78bce0c': 'Invalid signature S value',
  '0xf645eedf': 'Invalid ECDSA signature',
  '0xfce698f7': 'Invalid signature length',

  // Common errors
  '0x118cdaa7': 'Not authorized - caller is not owner',
  '0x1e4fbdf7': 'Invalid owner address',
  '0x305a27a9': 'String too long',
  '0x3ee5aeb5': 'Reentrancy detected',
  '0x5274afe7': 'Token transfer failed',
  '0x7b63ec3e': 'Invalid address (zero)',
  '0x8dfc202b': 'Contract should be paused',
  '0xb3512b0c': 'Invalid short string',
  '0xd93c0665': 'Contract is paused',
}

function decodeErrorSelector(data: string): string | null {
  if (!data || data.length < 10) return null
  const selector = data.slice(0, 10).toLowerCase()
  if (ERROR_SELECTORS[selector]) return ERROR_SELECTORS[selector]
  if (/^0x(?:[0-9a-fA-F]{2}){4,}$/.test(data)) {
    try {
      const decoded = decodeErrorResult({ abi: [], data: data as Hex })
      const decodedArgs = decoded.args as readonly unknown[] | undefined
      if (decoded.errorName === 'Error' && typeof decodedArgs?.[0] === 'string' && decodedArgs[0].trim()) {
        return readableTransactionMessage(decodedArgs[0].trim())
      }
      if (decoded.errorName === 'Panic') {
        return decodedArgs?.[0] === 17n
          ? 'The contract encountered an arithmetic error. Refresh and try again.'
          : 'The contract encountered an internal error. Refresh and try again.'
      }
    } catch {
      // Unknown custom selector.
    }
  }
  return null
}

export function decodeContractError(error: unknown): string {
  if (!error) return 'Unknown error'

  let errorStr: string
  if (typeof error === 'string') {
    errorStr = error
  } else if (error instanceof Error) {
    errorStr = error.message
  } else if (typeof error === 'object') {
    const errObj = error as Record<string, unknown>
    if (typeof errObj.message === 'string') {
      errorStr = errObj.message
    } else if (typeof errObj.shortMessage === 'string') {
      errorStr = errObj.shortMessage
    } else {
      errorStr = 'Unknown error'
    }
  } else {
    // eslint-disable-next-line @typescript-eslint/no-base-to-string -- primitives stringify safely
    errorStr = String(error)
  }

  const selectorMatch = /0x[a-fA-F0-9]{8}/.exec(errorStr)
  if (selectorMatch) {
    const decoded = ERROR_SELECTORS[selectorMatch[0].toLowerCase()]
    if (decoded) return decoded
  }

  return errorStr.length > 100 ? errorStr.slice(0, 100) + '...' : errorStr
}

export class UserRejectedError extends TaggedError('UserRejectedError')<{
  message: string
}>() {
  constructor() {
    super({ message: 'Transaction rejected by user' })
  }
}

export class InsufficientFundsError extends TaggedError('InsufficientFundsError')<{
  type: 'gas' | 'token' | 'allowance'
  message: string
}>() {
  constructor(args: { type: 'gas' | 'token' | 'allowance' }) {
    const messages = {
      gas: 'Insufficient funds for gas',
      token: 'Insufficient token balance',
      allowance: 'Insufficient token allowance',
    }
    super({ type: args.type, message: messages[args.type] })
  }
}

export class ContractRevertError extends TaggedError('ContractRevertError')<{
  reason: string
  message: string
  rawData?: string
}>() {
  constructor(args: { reason?: string; rawData?: string }) {
    const reason = args.reason ?? 'Unknown reason'
    super({ reason, message: readableTransactionMessage(reason), rawData: args.rawData })
  }
}

export class NetworkError extends TaggedError('NetworkError')<{
  message: string
  cause?: unknown
}>() {
  constructor(args?: { cause?: unknown }) {
    super({ message: 'Network error - please try again', cause: args?.cause })
  }
}

export class TimeoutError extends TaggedError('TimeoutError')<{
  message: string
}>() {
  constructor() {
    super({ message: 'Transaction timed out' })
  }
}

export class UnknownTransactionError extends TaggedError('UnknownTransactionError')<{
  message: string
  cause: unknown
}>() {
  constructor(args: { cause: unknown }) {
    const msg = extractMessage(args.cause)
    super({ message: msg, cause: args.cause })
  }
}

export type TransactionError =
  | UserRejectedError
  | InsufficientFundsError
  | ContractRevertError
  | NetworkError
  | TimeoutError
  | UnknownTransactionError

function extractMessage(error: unknown): string {
  if (!error) return 'Transaction failed'

  const errorObj = error as {
    shortMessage?: string
    message?: string
    cause?: { shortMessage?: string; message?: string }
  }

  let msg = 'Transaction failed'
  if (errorObj.shortMessage) msg = errorObj.shortMessage
  else if (errorObj.cause?.shortMessage) msg = errorObj.cause.shortMessage
  else if (errorObj.message) msg = errorObj.message
  else if (typeof error === 'string') msg = error

  return readableTransactionMessage(msg)
}

const USER_REJECTION_PATTERNS = [
  'user rejected',
  'user denied',
  'user cancelled',
  'user canceled',
  'user disapproved',
  'user declined',
  'user refused',
  'disapproved requested',
  'rejected the request',
  'rejected by user',
  'rejected by the user',
  'cancelled by user',
  'canceled by user',
  'request rejected',
  'transaction was rejected',
  'signature request was rejected',
  'action_rejected',
  'userrejectedrequesterror',
]

function isUserRejection(message: string): boolean {
  const lower = message.toLowerCase()
  return USER_REJECTION_PATTERNS.some((pattern) => lower.includes(pattern))
}

function collectErrorTexts(error: unknown): string[] {
  if (typeof error === 'string') return [error]
  const texts: string[] = []
  for (const record of transactionErrorRecords(error)) {
    for (const field of ['shortMessage', 'details', 'message']) {
      const value = errorField(record, field)
      if (typeof value === 'string' && value.trim().length > 0) {
        texts.push(value)
      }
    }
  }
  return texts
}

function hasWalletRejectionSignal(error: unknown, texts: readonly string[]): boolean {
  for (const record of transactionErrorRecords(error)) {
    const code = errorField(record, 'code')
    const name = errorField(record, '_tag') ?? errorField(record, 'name')
    if (
      code === 4001 ||
      code === 'ACTION_REJECTED' ||
      name === 'UserRejectedError' ||
      name === 'UserRejectedRequestError'
    ) {
      return true
    }
  }
  return texts.some(isUserRejection)
}

function extractErrorData(error: unknown): string | null {
  if (!error || typeof error !== 'object') return null

  const err = error as Record<string, unknown>

  // Try common viem error data locations
  const cause = err.cause as Record<string, unknown> | undefined
  const nestedCause = cause?.cause as Record<string, unknown> | undefined
  const errorObj = err.error as Record<string, unknown> | undefined
  const candidates = [
    err.data,
    err.raw,
    cause?.data,
    cause?.raw,
    cause?.cause,
    nestedCause?.data,
    nestedCause?.raw,
    err.error,
    errorObj?.data,
  ]

  for (const candidate of candidates) {
    if (typeof candidate === 'string' && candidate.startsWith('0x')) {
      return candidate
    }
  }

  // Check for nested error.data structure
  if (err.cause && typeof err.cause === 'object') {
    const cause = err.cause as Record<string, unknown>
    if (cause.error && typeof cause.error === 'object') {
      const innerError = cause.error as Record<string, unknown>
      if (typeof innerError.data === 'string') {
        return innerError.data
      }
    }
  }

  return null
}

export function parseTransactionError(error: unknown): TransactionError {
  if (!error) return new UnknownTransactionError({ cause: error })

  const errorObj = error as {
    shortMessage?: string
    message?: string
    cause?: { shortMessage?: string; message?: string }
  }

  const message =
    errorObj.shortMessage ??
    errorObj.cause?.shortMessage ??
    errorObj.message ??
    (typeof error === 'string' ? error : '')

  const errorTexts = collectErrorTexts(error)
  const combinedLower = errorTexts.join('\n').toLowerCase()

  if (hasWalletRejectionSignal(error, errorTexts)) {
    return new UserRejectedError()
  }

  if (combinedLower.includes('insufficient funds')) {
    return new InsufficientFundsError({ type: 'gas' })
  }

  if (combinedLower.includes('insufficient allowance') || combinedLower.includes('erc20: insufficient allowance')) {
    return new InsufficientFundsError({ type: 'allowance' })
  }

  if (
    combinedLower.includes('transfer amount exceeds balance') ||
    combinedLower.includes('erc20: transfer amount exceeds balance')
  ) {
    return new InsufficientFundsError({ type: 'token' })
  }

  // Try to decode custom error selector from revert data
  const errorData = extractErrorData(error)
  if (errorData) {
    const decodedError = decodeErrorSelector(errorData)
    if (decodedError) {
      return new ContractRevertError({ reason: decodedError, rawData: errorData })
    }
    // Unknown selector - show full error data
    const selector = errorData.slice(0, 10)
    return new ContractRevertError({
      reason: `The contract rejected this transaction with an unrecognized error (${selector}). Refresh account state before trying again.`,
      rawData: errorData
    })
  }

  const revertMatch = /execution reverted: (.+?)(?:\n|$|")/i.exec(message)
  if (revertMatch) {
    return new ContractRevertError({ reason: revertMatch[1].trim() })
  }

  if (message.includes('execution reverted')) {
    return new ContractRevertError({ reason: 'Transaction reverted' })
  }

  const lowerMessage = message.toLowerCase()

  if (lowerMessage.includes('transaction receipt') && lowerMessage.includes('could not be found')) {
    return new TimeoutError()
  }

  if (lowerMessage.includes('network') || lowerMessage.includes('disconnected')) {
    return new NetworkError({ cause: error })
  }

  if (lowerMessage.includes('timeout') || lowerMessage.includes('timed out')) {
    return new TimeoutError()
  }

  return new UnknownTransactionError({ cause: error })
}

export function getErrorMessage(error: TransactionError): string {
  return matchErrorPartial(
    error,
    {
      UserRejectedError: (e) => e.message,
      InsufficientFundsError: (e) => e.message,
      ContractRevertError: (e) => e.message,
      NetworkError: (e) => e.message,
      TimeoutError: (e) => e.message,
    },
    (e) => e.message
  )
}

const EXPLICIT_NETWORK_FAILURE_PATTERN =
  /\b(?:network error|network request failed|failed to fetch|http request failed|rpc unavailable|err_network|econnrefused|enotfound)\b/i

/**
 * Formats wallet and RPC errors into concise user-facing copy while stripping
 * raw viem/RPC diagnostic dumps (calldata, request arguments, doc links).
 */
export function formatReadableWalletError(error: unknown, fallback: string): string {
  const transportCode = classifyTransportOrRpcError(error)
  const failureCode = transactionFailureCode(error)
  const parsed = parseTransactionError(error)

  if (failureCode === 'WALLET_DECLINED' || parsed._tag === 'UserRejectedError') {
    return 'Request rejected in your wallet.'
  }
  if (parsed._tag === 'InsufficientFundsError') {
    if (parsed.type === 'gas') return 'Insufficient native gas balance on the selected network to submit this transaction.'
    if (parsed.type === 'token') return 'Insufficient token balance for this transaction.'
    return 'Insufficient token allowance. Approve the token and try again.'
  }
  if (failureCode === 'WALLET_DISCONNECTED') {
    return 'Your wallet disconnected. Reconnect and try again.'
  }
  if (failureCode === 'FEE_CAP_TOO_LOW') {
    return TRANSACTION_FAILURE_MESSAGES.FEE_CAP_TOO_LOW
  }
  if (failureCode === 'RATE_LIMITED') {
    return 'Network RPC is busy right now. Wait a moment and try again.'
  }
  if (parsed._tag === 'TimeoutError' || failureCode === 'REQUEST_TIMEOUT' || failureCode === 'RECEIPT_TIMEOUT') {
    return 'Transaction confirmation timed out. Check your wallet activity before retrying.'
  }
  if (
    transportCode === 'NETWORK_ERROR' ||
    collectErrorTexts(error).some((text) => EXPLICIT_NETWORK_FAILURE_PATTERN.test(text))
  ) {
    return 'Network error. Check your connection and try again.'
  }
  if (parsed._tag === 'ContractRevertError') {
    return parsed.message !== TRANSACTION_FAILURE_MESSAGES.UNKNOWN ? parsed.message : fallback
  }

  if (error instanceof Error && error.message.trim().length > 0) {
    const cleaned = readableTransactionMessage(error.message.trim())
    if (cleaned !== TRANSACTION_FAILURE_MESSAGES.UNKNOWN) return cleaned
  }
  if (
    parsed._tag !== 'NetworkError' &&
    parsed.message &&
    parsed.message !== TRANSACTION_FAILURE_MESSAGES.UNKNOWN
  ) {
    return parsed.message
  }
  return fallback
}
