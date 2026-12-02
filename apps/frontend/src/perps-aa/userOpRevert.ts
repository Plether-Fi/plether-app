import {
  decodeErrorResult,
  isAddressEqual,
  parseAbi,
  parseAbiItem,
  parseEventLogs,
  type Hex,
  type PublicClient,
  type TransactionReceipt,
} from 'viem'
import type { UserOperationReceipt } from 'viem/account-abstraction'

const userOpRevertReasonEvent = parseAbiItem(
  'event UserOperationRevertReason(bytes32 indexed userOpHash, address indexed sender, uint256 nonce, bytes revertReason)'
)
const postOpRevertReasonEvent = parseAbiItem(
  'event PostOpRevertReason(bytes32 indexed userOpHash, address indexed sender, uint256 nonce, bytes revertReason)'
)
const entryPointErrorsAbi = parseAbi([
  'error FailedOp(uint256 opIndex, string reason)',
  'error FailedOpWithRevert(uint256 opIndex, string reason, bytes inner)',
])

export type UserOpRevertSource = 'user_op' | 'post_op' | 'outer_tx'

export interface ExtractedUserOpRevert {
  readonly source: UserOpRevertSource
  readonly revertData?: Hex
  readonly revertSelector?: Hex
  readonly isEmptyRevert: boolean
  readonly isOutOfGasLikely: boolean
  readonly failedOpReason?: string
}

function isHexRevertData(value: unknown): value is Hex {
  return typeof value === 'string' && /^0x(?:[0-9a-fA-F]{2}){4,}$/.test(value)
}

function selectorOf(data: Hex): Hex {
  return data.slice(0, 10).toLowerCase() as Hex
}

function extractRawHexFromError(error: unknown): Hex | undefined {
  const seen = new Set<object>()
  const visit = (value: unknown, depth: number): Hex | undefined => {
    if (isHexRevertData(value)) return value
    if (!value || typeof value !== 'object' || depth >= 8 || seen.has(value)) return undefined
    seen.add(value)
    const record = value as Record<string, unknown>
    for (const key of ['raw', 'data']) {
      const candidate = record[key]
      if (isHexRevertData(candidate)) return candidate
    }
    for (const key of ['cause', 'error', 'originalError', 'data']) {
      const nested = visit(record[key], depth + 1)
      if (nested) return nested
    }
    return undefined
  }
  return visit(error, 0)
}

function buildExtractedRevert(
  source: UserOpRevertSource,
  rawRevert: Hex | undefined,
  options?: { isOutOfGasLikely?: boolean; failedOpReason?: string },
): ExtractedUserOpRevert {
  if (rawRevert && isHexRevertData(rawRevert)) {
    const normalized = rawRevert.toLowerCase() as Hex
    return {
      source,
      revertData: normalized,
      revertSelector: selectorOf(normalized),
      isEmptyRevert: false,
      isOutOfGasLikely: false,
      ...(options?.failedOpReason ? { failedOpReason: options.failedOpReason } : {}),
    }
  }
  return {
    source,
    isEmptyRevert: true,
    isOutOfGasLikely: options?.isOutOfGasLikely ?? false,
    ...(options?.failedOpReason ? { failedOpReason: options.failedOpReason } : {}),
  }
}

/**
 * Extract the EntryPoint v0.9 revert payload from a reverted UserOperation receipt.
 * Checks `UserOperationRevertReason` first, then `PostOpRevertReason`, matching the
 * operation's entryPoint, userOpHash, sender, and nonce.
 */
export function extractUserOpRevert(
  receipt: Partial<UserOperationReceipt<'0.9'>> | undefined,
  options?: { callGasLimit?: bigint },
): ExtractedUserOpRevert | undefined {
  if (!receipt || receipt.success === true) return undefined
  const logs = Array.isArray(receipt.logs) && receipt.logs.length > 0
    ? receipt.logs
    : Array.isArray(receipt.receipt?.logs)
      ? receipt.receipt.logs
      : []

  const isOutOfGasLikely =
    options?.callGasLimit !== undefined &&
    options.callGasLimit > 0n &&
    typeof receipt.actualGasUsed === 'bigint' &&
    receipt.actualGasUsed >= options.callGasLimit

  const matchesOp = (log: { address: string; args: { userOpHash?: string; sender?: string; nonce?: bigint } }) => {
    if (receipt.entryPoint && !isAddressEqual(log.address as `0x${string}`, receipt.entryPoint)) return false
    if (receipt.userOpHash && log.args.userOpHash?.toLowerCase() !== receipt.userOpHash.toLowerCase()) return false
    if (receipt.sender && log.args.sender && !isAddressEqual(log.args.sender as `0x${string}`, receipt.sender)) return false
    if (receipt.nonce !== undefined && log.args.nonce !== undefined && log.args.nonce !== receipt.nonce) return false
    return true
  }

  if (logs.length > 0) {
    try {
      const userOpReverts = parseEventLogs({
        abi: [userOpRevertReasonEvent],
        logs,
      }).filter(matchesOp)
      if (userOpReverts.length > 0) {
        const revertReason = userOpReverts[0].args.revertReason
        return buildExtractedRevert('user_op', revertReason, { isOutOfGasLikely })
      }
    } catch {
      // Malformed log entries must not interrupt error handling.
    }

    try {
      const postOpReverts = parseEventLogs({
        abi: [postOpRevertReasonEvent],
        logs,
      }).filter(matchesOp)
      if (postOpReverts.length > 0) {
        const revertReason = postOpReverts[0].args.revertReason
        return buildExtractedRevert('post_op', revertReason, { isOutOfGasLikely })
      }
    } catch {
      // Malformed log entries must not interrupt error handling.
    }
  }

  return buildExtractedRevert('user_op', undefined, { isOutOfGasLikely })
}

/**
 * Best-effort replay of a reverted outer wallet `handleOps` transaction to recover
 * EntryPoint `FailedOp` / `FailedOpWithRevert` or inner custom error bytes.
 */
export async function extractOuterTxRevert(
  publicClient: PublicClient,
  outerReceipt: TransactionReceipt | undefined,
): Promise<ExtractedUserOpRevert | undefined> {
  if (!outerReceipt || outerReceipt.status === 'success') return undefined
  try {
    const tx = await publicClient.getTransaction({ hash: outerReceipt.transactionHash })
    if (!tx.to) return buildExtractedRevert('outer_tx', undefined)
    try {
      await publicClient.call({
        to: tx.to,
        data: tx.input,
        account: tx.from,
        value: tx.value,
        blockNumber: outerReceipt.blockNumber,
      })
      return buildExtractedRevert('outer_tx', undefined)
    } catch (callError) {
      const raw = extractRawHexFromError(callError)
      if (!raw) return buildExtractedRevert('outer_tx', undefined)
      try {
        const decoded = decodeErrorResult({ abi: entryPointErrorsAbi, data: raw })
        if (decoded.errorName === 'FailedOpWithRevert') {
          const [, reason, inner] = decoded.args
          return buildExtractedRevert('outer_tx', isHexRevertData(inner) ? inner : raw, {
            failedOpReason: reason,
          })
        }
        const [, reason] = decoded.args
        return buildExtractedRevert('outer_tx', raw, { failedOpReason: reason })
      } catch {
        // Not a FailedOp wrapper; preserve the raw custom revert bytes directly.
      }
      return buildExtractedRevert('outer_tx', raw)
    }
  } catch {
    return buildExtractedRevert('outer_tx', undefined)
  }
}
