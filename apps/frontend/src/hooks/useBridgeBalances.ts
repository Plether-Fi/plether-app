import { useCallback, useMemo } from 'react'
import type { Address } from 'viem'
import { useBalance, useReadContracts } from 'wagmi'
import { getBridgeChain } from '../bridge/registry'
import type { BridgeOriginChainId } from '../bridge/types'
import { ERC20_ABI } from '../contracts/abis'

export interface UseBridgeBalancesResult {
  tokenBalances: ReadonlyMap<string, bigint>
  getTokenBalance: (tokenAddress: Address) => bigint | undefined
  nativeBalance: bigint | undefined
  isLoading: boolean
  refetch: () => void
}

export function useBridgeBalances({
  chainId,
  ownerAddress,
  enabled = true,
}: {
  chainId: BridgeOriginChainId
  ownerAddress?: Address
  enabled?: boolean
}): UseBridgeBalancesResult {
  const chain = getBridgeChain(chainId)
  const isQueryEnabled = Boolean(enabled && ownerAddress && chain)

  const contracts = useMemo(() => {
    if (!ownerAddress || !chain) return []
    return chain.tokens.map((token) => ({
      address: token.address,
      abi: ERC20_ABI,
      functionName: 'balanceOf' as const,
      args: [ownerAddress] as const,
      chainId,
    }))
  }, [chain, chainId, ownerAddress])

  const tokenQuery = useReadContracts({
    contracts,
    query: {
      enabled: isQueryEnabled && contracts.length > 0,
      staleTime: 15_000,
      refetchOnWindowFocus: false,
    },
  })

  const nativeQuery = useBalance({
    address: ownerAddress,
    chainId,
    query: {
      enabled: isQueryEnabled,
      staleTime: 15_000,
      refetchOnWindowFocus: false,
    },
  })

  const tokenBalances = useMemo(() => {
    const map = new Map<string, bigint>()
    if (!chain || !tokenQuery.data) return map
    chain.tokens.forEach((token, index) => {
      const entry = tokenQuery.data.at(index)
      if (entry?.status === 'success' && typeof entry.result === 'bigint') {
        map.set(token.address.toLowerCase(), entry.result)
      }
    })
    return map
  }, [chain, tokenQuery.data])

  const getTokenBalance = useCallback(
    (tokenAddress: Address): bigint | undefined => tokenBalances.get(tokenAddress.toLowerCase()),
    [tokenBalances],
  )

  const refetch = useCallback(() => {
    void tokenQuery.refetch()
    void nativeQuery.refetch()
  }, [nativeQuery, tokenQuery])

  return {
    tokenBalances,
    getTokenBalance,
    nativeBalance: nativeQuery.data?.value,
    isLoading: isQueryEnabled && (tokenQuery.isLoading || nativeQuery.isLoading),
    refetch,
  }
}
