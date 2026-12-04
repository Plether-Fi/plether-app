import { useCallback, useEffect, useMemo, useState } from 'react'
import { Result } from 'better-result'
import { zeroAddress, type Address } from 'viem'
import { useReadContracts } from 'wagmi'
import { perpsApi } from '../api/client'
import { PERPS_PUBLIC_LENS_ABI } from '../contracts/abis'
import {
  PERPS_ARBITRUM_SEPOLIA,
  PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
  PERPS_ARBITRUM_SEPOLIA_DEPLOYMENT_BLOCK,
} from '../contracts/perpsAddresses'

const NEARBY_EPOCH_LOOKBACK = 4n

export interface VaultDepositRequest {
  requestId: bigint
  targetTimestamp: number
  activationTimestamp?: number
  cooldownEndsAt?: bigint
  directRedeemableShares: bigint
  pendingAssets: bigint
  pendingSharesEstimate: bigint
  claimableAssets: bigint
  claimableShares: bigint
  refundableAssets: bigint
  matured: boolean
}

export interface VaultRedeemRequest {
  requestId: bigint
  targetTimestamp: number
  pendingShares: bigint
  pendingAssetsEstimate: bigint
  claimableShares: bigint
  claimableAssets: bigint
  refundableShares: bigint
  refundPending: boolean
  matured: boolean
}

interface UseVaultRequestsOptions {
  controller?: Address
  isSenior: boolean
  currentEpoch?: bigint
}

function tupleValue(value: unknown, index: number, key: string): unknown {
  if (value && typeof value === 'object' && key in value) {
    return (value as Record<string, unknown>)[key]
  }
  return Array.isArray(value) ? value[index] : undefined
}

function asBigInt(value: unknown): bigint {
  return typeof value === 'bigint' ? value : 0n
}

function asBoolean(value: unknown): boolean {
  return typeof value === 'boolean' ? value : false
}

function cacheKey(controller: Address, isSenior: boolean): string {
  const vault = isSenior ? PERPS_ARBITRUM_SEPOLIA.seniorVault : PERPS_ARBITRUM_SEPOLIA.juniorVault
  return [
    'plether:vault-request-epochs',
    String(PERPS_ARBITRUM_SEPOLIA_CHAIN_ID),
    PERPS_ARBITRUM_SEPOLIA.perpsPublicLens.toLowerCase(),
    vault.toLowerCase(),
    controller.toLowerCase(),
  ].join(':')
}

function readCachedRequestIds(controller: Address, isSenior: boolean): bigint[] {
  if (typeof window === 'undefined') return []
  try {
    const parsed = JSON.parse(window.localStorage.getItem(cacheKey(controller, isSenior)) ?? '[]') as unknown
    if (!Array.isArray(parsed)) return []
    return parsed
      .filter((value): value is string => typeof value === 'string' && /^\d+$/.test(value))
      .map(BigInt)
  } catch {
    return []
  }
}

function writeCachedRequestIds(controller: Address, isSenior: boolean, requestIds: bigint[]) {
  if (typeof window === 'undefined') return
  try {
    const uniqueIds = [...new Set(requestIds.map(String))]
    window.localStorage.setItem(cacheKey(controller, isSenior), JSON.stringify(uniqueIds))
  } catch {
    // Direct lens reads remain authoritative when local persistence is unavailable.
  }
}

async function discoverRequestIds(
  controller: Address,
  isSenior: boolean,
  signal: AbortSignal
): Promise<{ requestIds: bigint[]; stale: boolean }> {
  const requestIds: bigint[] = []
  const seenCursors = new Set<string>()
  let stale = false
  let cursor: string | undefined
  do {
    const result = await perpsApi.getPerpsVaultRequestIds(
      isSenior ? 'senior' : 'junior',
      controller,
      cursor,
      250,
      signal,
    )
    if (Result.isError(result)) throw result.error
    const page = result.value.data
    if (
      page.tranche !== (isSenior ? 'senior' : 'junior')
      || page.account.toLowerCase() !== controller.toLowerCase()
      || !Number.isSafeInteger(page.confirmedThroughBlock)
      || page.confirmedThroughBlock < PERPS_ARBITRUM_SEPOLIA_DEPLOYMENT_BLOCK
      || typeof page.stale !== 'boolean'
      || (page.nextCursor !== null && !/^\d+$/.test(page.nextCursor))
      || page.requestIds.length > 250
    ) {
      throw new Error('Vault-request discovery returned inconsistent coverage.')
    }
    let previousId: bigint | undefined
    for (const value of page.requestIds) {
      if (!/^\d+$/.test(value)) throw new Error('Vault-request discovery returned an invalid request ID.')
      const requestId = BigInt(value)
      if (
        (previousId !== undefined && requestId >= previousId)
        || (cursor !== undefined && requestId >= BigInt(cursor))
      ) {
        throw new Error('Vault-request discovery returned out-of-order request IDs.')
      }
      requestIds.push(requestId)
      previousId = requestId
    }
    if (
      page.nextCursor !== null
      && (
        page.requestIds.length === 0
        || page.nextCursor !== page.requestIds.at(-1)
        || seenCursors.has(page.nextCursor)
      )
    ) {
      throw new Error('Vault-request discovery returned an invalid pagination cursor.')
    }
    stale ||= page.stale
    if (page.nextCursor !== null) seenCursors.add(page.nextCursor)
    cursor = page.nextCursor ?? undefined
  } while (cursor !== undefined)
  return { requestIds, stale }
}

export function useVaultRequests({
  controller,
  isSenior,
  currentEpoch,
}: UseVaultRequestsOptions) {
  const scopeKey = controller ? `${controller.toLowerCase()}:${String(isSenior)}` : undefined
  const [discoveryNonce, setDiscoveryNonce] = useState(0)
  const [discoveryState, setDiscoveryState] = useState<{
    scopeKey?: string
    nonce: number
    eventRequestIds: bigint[]
    cachedRequestIds: bigint[]
    status: 'success' | 'error'
    stale: boolean
  } | undefined>(undefined)

  const initialCachedRequestIds = useMemo(
    () => (controller ? readCachedRequestIds(controller, isSenior) : []),
    [controller, isSenior]
  )

  useEffect(() => {
    if (!controller || !scopeKey) return
    const abortController = new AbortController()

    void discoverRequestIds(controller, isSenior, abortController.signal)
      .then(({ requestIds, stale }) => {
        const merged = [...new Set([...readCachedRequestIds(controller, isSenior), ...requestIds].map(String))].map(BigInt)
        writeCachedRequestIds(controller, isSenior, merged)
        setDiscoveryState({
          scopeKey,
          nonce: discoveryNonce,
          eventRequestIds: requestIds,
          cachedRequestIds: merged,
          status: 'success',
          stale,
        })
      })
      .catch((error: unknown) => {
        if (error instanceof DOMException && error.name === 'AbortError') return
        setDiscoveryState((current) => ({
          scopeKey,
          nonce: discoveryNonce,
          eventRequestIds: current?.scopeKey === scopeKey ? current.eventRequestIds : [],
          cachedRequestIds: current?.scopeKey === scopeKey ? current.cachedRequestIds : readCachedRequestIds(controller, isSenior),
          status: 'error',
          stale: current?.scopeKey === scopeKey ? current.stale : false,
        }))
      })

    return () => {
      abortController.abort()
    }
  }, [controller, discoveryNonce, isSenior, scopeKey])

  const hasCurrentScope = scopeKey !== undefined && discoveryState?.scopeKey === scopeKey
  const hasCurrentRun = hasCurrentScope && discoveryState.nonce === discoveryNonce
  const cachedRequestIds = hasCurrentScope ? discoveryState.cachedRequestIds : initialCachedRequestIds
  const eventRequestIds = useMemo(
    () => (hasCurrentScope ? discoveryState.eventRequestIds : []),
    [discoveryState, hasCurrentScope]
  )
  const discoveryStatus: 'idle' | 'loading' | 'success' | 'error' = !controller
    ? 'idle'
    : hasCurrentRun
      ? discoveryState.status
      : 'loading'
  const discoveryStale = hasCurrentScope ? discoveryState.stale : false

  const requestIds = useMemo(() => {
    const ids = new Set([...cachedRequestIds, ...eventRequestIds].map(String))
    if (currentEpoch !== undefined) {
      const firstNearbyEpoch = currentEpoch > NEARBY_EPOCH_LOOKBACK
        ? currentEpoch - NEARBY_EPOCH_LOOKBACK
        : 0n
      for (let requestId = firstNearbyEpoch; requestId <= currentEpoch + 2n; requestId += 1n) {
        ids.add(String(requestId))
      }
    }
    return [...ids].map(BigInt).sort((left, right) => left > right ? -1 : left < right ? 1 : 0)
  }, [cachedRequestIds, currentEpoch, eventRequestIds])

  const readController = controller ?? zeroAddress
  const contracts = useMemo(() => [
    ...requestIds.map((requestId) => ({
      chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
      address: PERPS_ARBITRUM_SEPOLIA.perpsPublicLens,
      abi: PERPS_PUBLIC_LENS_ABI,
      functionName: 'getLpRequestState' as const,
      args: [isSenior, requestId, readController] as const,
    })),
    ...requestIds.map((requestId) => ({
      chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
      address: PERPS_ARBITRUM_SEPOLIA.perpsPublicLens,
      abi: PERPS_PUBLIC_LENS_ABI,
      functionName: 'getLpDepositCooldownState' as const,
      args: [isSenior, requestId, readController] as const,
    })),
  ], [isSenior, readController, requestIds])

  const { data, isLoading, refetch } = useReadContracts({
    contracts,
    allowFailure: false,
    query: {
      enabled: Boolean(controller) && contracts.length > 0,
      refetchInterval: 60_000,
      staleTime: 15_000,
    },
  })

  const { depositRequests, redeemRequests } = useMemo(() => {
    const deposits: VaultDepositRequest[] = []
    const redeems: VaultRedeemRequest[] = []

    requestIds.forEach((requestId, index) => {
      const result = data?.[index]
      if (result === undefined) return
      const cooldownResult = data?.[requestIds.length + index]
      const pendingDepositAssets = asBigInt(tupleValue(result, 3, 'pendingDepositAssets'))
      const pendingDepositSharesEstimate = asBigInt(tupleValue(result, 4, 'pendingDepositSharesEstimate'))
      const claimableDepositAssets = asBigInt(tupleValue(result, 5, 'claimableDepositAssets'))
      const claimableDepositShares = asBigInt(tupleValue(result, 6, 'claimableDepositShares'))
      const pendingRedeemShares = asBigInt(tupleValue(result, 7, 'pendingRedeemShares'))
      const pendingRedeemAssetsEstimate = asBigInt(tupleValue(result, 8, 'pendingRedeemAssetsEstimate'))
      const claimableRedeemShares = asBigInt(tupleValue(result, 9, 'claimableRedeemShares'))
      const claimableRedeemAssets = asBigInt(tupleValue(result, 10, 'claimableRedeemAssets'))
      const refundableDepositAssets = asBigInt(tupleValue(result, 11, 'refundableDepositAssets'))
      const refundableRedeemShares = asBigInt(tupleValue(result, 12, 'refundableRedeemShares'))
      const redeemRefundPending = asBoolean(tupleValue(result, 13, 'redeemRefundPending'))
      const activationTime = asBigInt(tupleValue(cooldownResult, 3, 'activationTime'))
      const cooldownEnd = asBigInt(tupleValue(cooldownResult, 4, 'cooldownEnd'))
      const directRedeemableShares = asBigInt(tupleValue(
        cooldownResult,
        6,
        'directRedeemableShares',
      ))
      const matured = currentEpoch !== undefined && currentEpoch >= requestId
      const targetTimestamp = Number(requestId * 3_600n)

      if (
        pendingDepositAssets > 0n
        || claimableDepositAssets > 0n
        || claimableDepositShares > 0n
        || refundableDepositAssets > 0n
      ) {
        deposits.push({
          requestId,
          targetTimestamp,
          activationTimestamp: activationTime > 0n ? Number(activationTime) : undefined,
          cooldownEndsAt: cooldownEnd > 0n ? cooldownEnd : undefined,
          directRedeemableShares,
          pendingAssets: pendingDepositAssets,
          pendingSharesEstimate: pendingDepositSharesEstimate,
          claimableAssets: claimableDepositAssets,
          claimableShares: claimableDepositShares,
          refundableAssets: refundableDepositAssets,
          matured,
        })
      }

      if (
        pendingRedeemShares > 0n
        || claimableRedeemShares > 0n
        || claimableRedeemAssets > 0n
        || refundableRedeemShares > 0n
        || redeemRefundPending
      ) {
        redeems.push({
          requestId,
          targetTimestamp,
          pendingShares: pendingRedeemShares,
          pendingAssetsEstimate: pendingRedeemAssetsEstimate,
          claimableShares: claimableRedeemShares,
          claimableAssets: claimableRedeemAssets,
          refundableShares: refundableRedeemShares,
          refundPending: redeemRefundPending,
          matured,
        })
      }
    })

    return { depositRequests: deposits, redeemRequests: redeems }
  }, [currentEpoch, data, requestIds])

  useEffect(() => {
    if (!controller) return
    const activeIds = [
      ...depositRequests.map(({ requestId }) => requestId),
      ...redeemRequests.map(({ requestId }) => requestId),
    ]
    if (
      discoveryStatus === 'success'
      && !discoveryStale
      && data !== undefined
      && data.length >= requestIds.length
    ) {
      // Prune settled/claimed request IDs once authoritative on-chain lens reads complete
      // so repeat visits do not poll dead epochs indefinitely.
      writeCachedRequestIds(controller, isSenior, activeIds)
      return
    }
    if (activeIds.length === 0) return
    writeCachedRequestIds(controller, isSenior, [...cachedRequestIds, ...eventRequestIds, ...activeIds])
  }, [cachedRequestIds, controller, data, depositRequests, discoveryStale, discoveryStatus, eventRequestIds, isSenior, redeemRequests, requestIds.length])

  const refresh = useCallback(() => {
    setDiscoveryNonce((value) => value + 1)
    void refetch()
  }, [refetch])

  return useMemo(() => ({
    depositRequests,
    redeemRequests,
    isLoading: Boolean(controller) && (isLoading || discoveryStatus === 'loading'),
    discoveryError: discoveryStatus === 'error',
    discoveryStale,
    refresh,
  }), [controller, depositRequests, discoveryStale, discoveryStatus, isLoading, redeemRequests, refresh])
}
