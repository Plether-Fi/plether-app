import { useOverview } from '../api/infra'
import { useInsightsStatus } from '../api/queries'
import { resolvePerpsChain } from '../utils/chain'

export function useProtocolContext() {
  const statusQuery = useInsightsStatus()
  // Competition checkpoints can predate today's protocol observations by months.
  const overview = useOverview({ refreshMs: 60_000 }).data
  const network = overview?.network
  const chainId = network?.chainId ?? statusQuery.data?.chainId ?? null
  const chain = resolvePerpsChain(chainId)

  return {
    chainId,
    chain,
    releaseVersion: network?.releaseVersion ?? null,
    blockNumber: overview?.headBlock ?? null,
    observedAt: overview?.observedAt ?? null,
  }
}
