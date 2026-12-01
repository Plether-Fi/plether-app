import {
  createPublicClient,
  decodeEventLog,
  decodeFunctionResult,
  encodeFunctionData,
  http,
  type Abi,
  type Address,
  type Hex,
  type PublicClient,
} from 'viem'
import { arbitrum, arbitrumSepolia } from 'viem/chains'
import { ARBITRUM_ONE_CHAIN_ID } from '../utils/chain'
import {
  decodeRevertError,
  type AbiFunctionDescriptor,
  type DecodedRevertInfo,
} from './abiUtils'

const DEFAULT_ARBITRUM_SEPOLIA_RPC = 'https://sepolia-rollup.arbitrum.io/rpc'
const DEFAULT_ARBITRUM_ONE_RPC = 'https://arb1.arbitrum.io/rpc'

export const MAX_RPC_LOG_SCAN_BLOCKS = 50_000
export const DEFAULT_RPC_LOG_SCAN_BLOCKS = 10_000

function optionalEnv(value: unknown): string | undefined {
  return typeof value === 'string' && value.trim().length > 0 ? value.trim() : undefined
}

export function resolvePublicRpcUrl(chainId: number): string {
  if (chainId === ARBITRUM_ONE_CHAIN_ID) {
    return optionalEnv(import.meta.env.VITE_ARBITRUM_ONE_RPC_URL) ?? DEFAULT_ARBITRUM_ONE_RPC
  }
  return optionalEnv(import.meta.env.VITE_ARBITRUM_SEPOLIA_RPC_URL) ?? DEFAULT_ARBITRUM_SEPOLIA_RPC
}

const clientCache = new Map<number, PublicClient>()

export function getContractPublicClient(chainId: number): PublicClient {
  const existing = clientCache.get(chainId)
  if (existing) return existing

  const rpcUrl = resolvePublicRpcUrl(chainId)
  const chain =
    chainId === ARBITRUM_ONE_CHAIN_ID
      ? { ...arbitrum, rpcUrls: { default: { http: [rpcUrl] } } }
      : { ...arbitrumSepolia, rpcUrls: { default: { http: [rpcUrl] } } }

  const client = createPublicClient({
    chain,
    transport: http(rpcUrl, { timeout: 15_000 }),
  })
  clientCache.set(chainId, client)
  return client
}

export type ZeroArgReadResult =
  | { status: 'success'; value: unknown }
  | { status: 'error'; error: DecodedRevertInfo }

export async function readZeroArgFunctions(
  client: PublicClient,
  address: Address,
  abi: Abi,
  readFunctions: readonly AbiFunctionDescriptor[],
  options?: { blockNumber?: bigint; errorAbis?: readonly Abi[] },
): Promise<Record<string, ZeroArgReadResult>> {
  const zeroArgFns = readFunctions.filter((fn) => fn.isZeroArg && fn.outputs.length > 0)
  if (zeroArgFns.length === 0) return {}

  const errorAbis = options?.errorAbis ? [abi, ...options.errorAbis] : [abi]
  const results: Record<string, ZeroArgReadResult> = {}

  try {
    const multicallResults = await client.multicall({
      contracts: zeroArgFns.map((fn) => ({
        address,
        abi: [fn.item] as Abi,
        functionName: fn.name,
        args: [],
      })),
      allowFailure: true,
      blockNumber: options?.blockNumber,
    })

    zeroArgFns.forEach((fn, idx) => {
      const entry = multicallResults[idx]
      if (entry.status === 'success') {
        results[fn.id] = { status: 'success', value: entry.result }
      } else {
        results[fn.id] = {
          status: 'error',
          error: decodeRevertError(entry.error, errorAbis),
        }
      }
    })
    return results
  } catch {
    // Fallback to individual readContract calls when Multicall3 is unavailable.
    const settled = await Promise.allSettled(
      zeroArgFns.map((fn) =>
        client.readContract({
          address,
          abi: [fn.item] as Abi,
          functionName: fn.name,
          args: [],
          blockNumber: options?.blockNumber,
        }),
      ),
    )

    zeroArgFns.forEach((fn, idx) => {
      const entry = settled[idx]
      if (entry.status === 'fulfilled') {
        results[fn.id] = { status: 'success', value: entry.value }
      } else {
        results[fn.id] = {
          status: 'error',
          error: decodeRevertError(entry.reason, errorAbis),
        }
      }
    })
    return results
  }
}

export type ContractCallExecutionResult =
  | {
      ok: true
      calldata: Hex
      rawReturnData: Hex
      decoded: unknown
      estimatedGas?: bigint | null
      elapsedMs: number
    }
  | {
      ok: false
      calldata: Hex
      revert: DecodedRevertInfo
      elapsedMs: number
    }

export async function callContractRead(
  client: PublicClient,
  address: Address,
  abi: Abi,
  fn: AbiFunctionDescriptor,
  args: readonly unknown[],
  options?: {
    account?: Address
    blockNumber?: bigint
    errorAbis?: readonly Abi[]
  },
): Promise<ContractCallExecutionResult> {
  const startedAt = performance.now()
  const calldata = encodeFunctionData({
    abi: [fn.item],
    functionName: fn.name,
    args,
  })
  const errorAbis = options?.errorAbis ? [abi, ...options.errorAbis] : [abi]

  try {
    const response = await client.call({
      to: address,
      data: calldata,
      account: options?.account,
      blockNumber: options?.blockNumber,
    })
    const rawReturnData: Hex = response.data ?? '0x'
    const decoded =
      fn.outputs.length > 0 && rawReturnData !== '0x'
        ? decodeFunctionResult({
            abi: [fn.item],
            functionName: fn.name,
            data: rawReturnData,
          })
        : undefined
    return {
      ok: true,
      calldata,
      rawReturnData,
      decoded,
      elapsedMs: Math.max(1, Math.round(performance.now() - startedAt)),
    }
  } catch (err) {
    return {
      ok: false,
      calldata,
      revert: decodeRevertError(err, errorAbis),
      elapsedMs: Math.max(1, Math.round(performance.now() - startedAt)),
    }
  }
}

/**
 * Dry-run simulation of a state-changing contract method using eth_call +
 * best-effort eth_estimateGas. Never signs or broadcasts a transaction.
 */
export async function simulateContractWrite(
  client: PublicClient,
  address: Address,
  abi: Abi,
  fn: AbiFunctionDescriptor,
  args: readonly unknown[],
  options?: {
    account?: Address
    valueWei?: bigint
    blockNumber?: bigint
    errorAbis?: readonly Abi[]
  },
): Promise<ContractCallExecutionResult> {
  const startedAt = performance.now()
  const calldata = encodeFunctionData({
    abi: [fn.item],
    functionName: fn.name,
    args,
  })
  const errorAbis = options?.errorAbis ? [abi, ...options.errorAbis] : [abi]

  try {
    const response = await client.call({
      to: address,
      data: calldata,
      account: options?.account,
      value: options?.valueWei,
      blockNumber: options?.blockNumber,
    })
    const rawReturnData: Hex = response.data ?? '0x'
    const decoded =
      fn.outputs.length > 0 && rawReturnData !== '0x'
        ? decodeFunctionResult({
            abi: [fn.item],
            functionName: fn.name,
            data: rawReturnData,
          })
        : undefined

    let estimatedGas: bigint | null = null
    try {
      estimatedGas = await client.estimateGas({
        to: address,
        data: calldata,
        account: options?.account,
        value: options?.valueWei,
      })
    } catch {
      estimatedGas = null
    }

    return {
      ok: true,
      calldata,
      rawReturnData,
      decoded,
      estimatedGas,
      elapsedMs: Math.max(1, Math.round(performance.now() - startedAt)),
    }
  } catch (err) {
    return {
      ok: false,
      calldata,
      revert: decodeRevertError(err, errorAbis),
      elapsedMs: Math.max(1, Math.round(performance.now() - startedAt)),
    }
  }
}

export interface DecodedRpcLog {
  id: string
  txHash: Hex
  blockNumber: bigint
  logIndex: number
  eventName: string
  decodedArgs: Record<string, unknown> | null
  topics: readonly Hex[]
  data: Hex
}

export interface RpcLogScanResult {
  fromBlock: bigint
  toBlock: bigint
  latestBlock: bigint
  logs: DecodedRpcLog[]
}

export async function scanContractLogs(
  client: PublicClient,
  address: Address,
  abi: Abi,
  options?: {
    eventName?: string
    blockSpan?: number
    toBlock?: bigint
  },
): Promise<RpcLogScanResult> {
  const latestBlock = await client.getBlockNumber()
  const toBlock =
    options?.toBlock != null && options.toBlock <= latestBlock ? options.toBlock : latestBlock
  const rawSpan = options?.blockSpan ?? DEFAULT_RPC_LOG_SCAN_BLOCKS
  const clampedSpan = Math.min(Math.max(1, Math.floor(rawSpan)), MAX_RPC_LOG_SCAN_BLOCKS)
  const spanBig = BigInt(clampedSpan)
  const fromBlock = toBlock > spanBig ? toBlock - spanBig : 0n

  const matchingEvent =
    options?.eventName
      ? abi.find((item) => item.type === 'event' && item.name === options.eventName)
      : undefined

  const rawLogs =
    matchingEvent?.type === 'event'
      ? await client.getLogs({
          address,
          fromBlock,
          toBlock,
          event: matchingEvent,
        })
      : await client.getLogs({
          address,
          fromBlock,
          toBlock,
        })

  const decodedLogs: DecodedRpcLog[] = rawLogs.map((log) => {
    const txHash: Hex = log.transactionHash
    const blockNumber = log.blockNumber
    const logIndex = log.logIndex
    let eventName = log.topics[0] ? `${log.topics[0].slice(0, 10)}…` : 'AnonymousLog'
    let decodedArgs: Record<string, unknown> | null = null

    if (abi.length > 0 && log.topics.length > 0) {
      try {
        const decoded = decodeEventLog({
          abi,
          data: log.data,
          topics: log.topics,
          strict: false,
        }) as { eventName?: string; args?: unknown }
        if (decoded.eventName) {
          eventName = decoded.eventName
        }
        if (decoded.args && typeof decoded.args === 'object') {
          if (Array.isArray(decoded.args)) {
            decodedArgs = Object.fromEntries(
              decoded.args.map((val, argIdx) => [`arg${String(argIdx)}`, val]),
            )
          } else {
            decodedArgs = decoded.args as Record<string, unknown>
          }
        }
      } catch {
        // Keep raw topics/data if event isn't in the current ABI subset
      }
    }

    return {
      id: `${txHash}:${String(logIndex)}`,
      txHash,
      blockNumber,
      logIndex,
      eventName,
      decodedArgs,
      topics: log.topics,
      data: log.data,
    }
  })

  decodedLogs.sort((a, b) => {
    if (a.blockNumber !== b.blockNumber) return a.blockNumber > b.blockNumber ? -1 : 1
    return b.logIndex - a.logIndex
  })

  return {
    fromBlock,
    toBlock,
    latestBlock,
    logs: decodedLogs,
  }
}

export async function readContractEthBalance(
  client: PublicClient,
  address: Address,
): Promise<bigint> {
  return client.getBalance({ address })
}
