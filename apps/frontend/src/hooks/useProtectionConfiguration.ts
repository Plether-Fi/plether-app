import { useMemo } from 'react'
import { useReadContracts } from 'wagmi'
import { PERPS_ARBITRUM_SEPOLIA, PERPS_ARBITRUM_SEPOLIA_CHAIN_ID, PERPS_RELEASE_IS_DEPLOYED } from '../contracts/perpsAddresses'
import { PROTECTION_CONFIG_ABI, PROTECTION_RELEASE_ENABLED } from '../contracts/positionProtection'

const PROTECTION_CONFIG_STALE_TIME_MS = 5 * 60_000
const PROTECTION_CONFIG_CONTRACTS = [
  {
    chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
    address: PERPS_ARBITRUM_SEPOLIA.orderRouter,
    abi: PROTECTION_CONFIG_ABI,
    functionName: 'positionProtectionTriggerBountyAssets',
  },
] as const

export interface ProtectionConfiguration { enabled: boolean; triggerBountyAssets?: bigint; executionBountyAssets?: bigint }
export function useProtectionConfiguration(): ProtectionConfiguration {
  const { data } = useReadContracts({
    contracts: PROTECTION_CONFIG_CONTRACTS,
    query: {
      enabled: PROTECTION_RELEASE_ENABLED && PERPS_RELEASE_IS_DEPLOYED,
      staleTime: PROTECTION_CONFIG_STALE_TIME_MS,
      gcTime: Number.POSITIVE_INFINITY,
    },
  })
  const triggerBountyAssets = data?.[0]?.result
  return useMemo(() => {
    const executionBountyAssets = 0n
    // Current closes require no execution bounty; only the trigger reward is reserved.
    return {
      enabled: PROTECTION_RELEASE_ENABLED && PERPS_RELEASE_IS_DEPLOYED && typeof triggerBountyAssets === 'bigint',
      triggerBountyAssets,
      executionBountyAssets,
    }
  }, [triggerBountyAssets])
}
