import { isAddressEqual, parseAbiItem, parseEventLogs, toEventSelector, type PublicClient } from 'viem'
import { entryPoint09Abi, type UserOperationReceipt } from 'viem/account-abstraction'
import type { KernelOperationAttempt } from './kernelOperationJournal'

const operationEvent = parseAbiItem('event UserOperationEvent(bytes32 indexed userOpHash, address indexed sender, address indexed paymaster, uint256 nonce, bool success, uint256 actualGasCost, uint256 actualGasUsed)')
const operationTopic = toEventSelector(operationEvent)
const executionTopic = toEventSelector('BeforeExecution()')

export type KernelBundledInclusionReader = (attempt: KernelOperationAttempt) => Promise<UserOperationReceipt<'0.9'> | undefined>

const MAX_LOG_RANGE_BLOCKS = 1_000n
const MAX_INCLUSION_SCAN_CHUNKS = 6
// One 1,000-block window spans ~4 minutes on Arbitrum Sepolia (~250ms blocks).
const SINGLE_CHUNK_ATTEMPT_MAX_AGE_MS = 180_000

export async function readKernelBundledInclusion(client: PublicClient, attempt: KernelOperationAttempt) {
  const { prepared, expectedPaymaster: paymaster } = attempt
  const { entryPoint, userOperationHash: userOpHash, operation: { sender, nonce } } = prepared
  const head = await client.getBlockNumber()
  const attemptAgeMs = typeof attempt.createdAt === 'number' ? Date.now() - attempt.createdAt : undefined
  const maxChunks =
    attemptAgeMs !== undefined && attemptAgeMs >= 0 && attemptAgeMs < SINGLE_CHUNK_ATTEMPT_MAX_AGE_MS
      ? 1
      : MAX_INCLUSION_SCAN_CHUNKS
  // The public Sepolia RPC serves at most 1,000 blocks per log request (~4 min on Arbitrum Sepolia).
  // Scan backwards in bounded 1,000-block chunks so confirmed ops remain discoverable after Alto's
  // 60s receipt cache expires, while stopping on the first chunk for fresh pending operations.
  let locator: Awaited<ReturnType<typeof client.getLogs<typeof operationEvent, undefined, true>>>[number] | undefined
  for (let chunk = 0; chunk < maxChunks; chunk += 1) {
    const toBlock = head - BigInt(chunk) * MAX_LOG_RANGE_BLOCKS
    if (toBlock < 0n) break
    // Keep the latest window fast. An older inclusion would have consumed
    // this root nonce even if execution reverted. Recheck on every poll so a
    // reorg can change the answer, and keep scanning if the read fails.
    if (chunk === 1) {
      const liveNonce = await client.readContract({
        address: entryPoint, abi: entryPoint09Abi, functionName: 'getNonce',
        args: [sender, 0n], blockNumber: head,
      }).catch(() => undefined)
      if (liveNonce !== undefined && liveNonce <= nonce) return undefined
    }
    const fromBlock = toBlock >= MAX_LOG_RANGE_BLOCKS ? toBlock - (MAX_LOG_RANGE_BLOCKS - 1n) : 0n
    const candidates = await client.getLogs({
      address: entryPoint,
      event: operationEvent,
      args: { userOpHash, sender, paymaster },
      fromBlock,
      toBlock,
      strict: true,
    })
    const matches = candidates.filter(log => !log.removed && log.args.nonce === nonce)
    if (matches.length > 1) return undefined
    if (matches.length === 1) {
      locator = matches[0]
      break
    }
    if (fromBlock === 0n) break
  }
  if (!locator) return undefined
  const [receipt, block] = await Promise.all([
    client.getTransactionReceipt({ hash: locator.transactionHash }),
    client.getBlock({ blockNumber: locator.blockNumber }),
  ])
  if (block.number !== locator.blockNumber || block.hash !== locator.blockHash ||
      receipt.transactionHash !== locator.transactionHash || receipt.blockHash !== block.hash ||
      receipt.blockNumber !== block.number || receipt.status !== 'success') return undefined
  const events = parseEventLogs({ abi: [operationEvent], logs: receipt.logs }).filter(log =>
    isAddressEqual(log.address, entryPoint) && log.args.userOpHash.toLowerCase() === userOpHash.toLowerCase())
  if (events.length !== 1) return undefined
  const event = events[0]
  if (event.logIndex !== locator.logIndex || event.args.nonce !== nonce ||
      !isAddressEqual(event.args.sender, sender) || !isAddressEqual(event.args.paymaster, paymaster)) return undefined
  const boundary = receipt.logs.filter(log => log.logIndex < event.logIndex && isAddressEqual(log.address, entryPoint) &&
    (log.topics[0] === operationTopic || log.topics[0] === executionTopic)).at(-1)
  if (!boundary) return undefined
  const logs = receipt.logs.filter(log => log.logIndex > boundary.logIndex && log.logIndex <= event.logIndex)
  if (logs.some(log => log.removed || log.blockHash !== block.hash || log.blockNumber !== block.number ||
      log.transactionHash !== receipt.transactionHash)) return undefined
  return { entryPoint, sender, paymaster, nonce, userOpHash, receipt, logs,
    actualGasCost: event.args.actualGasCost, actualGasUsed: event.args.actualGasUsed, success: event.args.success }
}
