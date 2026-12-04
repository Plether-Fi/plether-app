import type { Address, ContractFunctionReturnType, PublicClient } from 'viem'
import { PERPS_CFD_ENGINE_LENS_ABI } from './abis'
import { PERPS_ARBITRUM_SEPOLIA } from './perpsAddresses'
import { PERPS_MAX_OPEN_QUOTER_ABI, PERPS_MAX_OPEN_QUOTER_BYTECODE } from './generated/perpsMaxOpenQuoter'

export type PerpsOpenMarginPreview = ContractFunctionReturnType<typeof PERPS_CFD_ENGINE_LENS_ABI, 'view', 'previewOpen'>

// Include canonical lens errors so planner failures retain their original diagnostics.
const abi = [
  ...PERPS_MAX_OPEN_QUOTER_ABI,
  ...PERPS_CFD_ENGINE_LENS_ABI.filter(item => item.type === 'error'),
] as const

// Omit gas on read-only deployless eth_calls so Arbitrum Nitro skips L1 poster
// calldata gas charging (gasForL1) and enforces its own node rpc.gascap.

export function openPreviewLeverageBps(preview: PerpsOpenMarginPreview, price: bigint): bigint | undefined {
  if (!preview.valid || preview.postEquityAssets <= 0n) return undefined
  const notional = preview.postSize * price / 10n ** 20n
  return (notional * 10_000n + preview.postEquityAssets - 1n) / preview.postEquityAssets
}

/** Find a funded margin for an exact size using canonical reserve, fee, carry,
 * claim, position, and Core v2.1.0 standalone open-order funding accounting
 * inside one atomic deployless eth_call. The upper budget is never exceeded
 * and every returned margin is rechecked. */
export async function quotePerpsOpenMargin(
  client: Pick<PublicClient, 'readContract'>,
  input: {
    account: Address
    side: number
    sizeDelta: bigint
    marginBudget: bigint
    oraclePrice: bigint
    selectedMaxLeverageBps: number
    includeCommitToleranceBand?: boolean
    blockNumber?: bigint
    signal?: AbortSignal
  }
): Promise<PerpsOpenMarginPreview> {
  input.signal?.throwIfAborted()
  if (!Number.isSafeInteger(input.selectedMaxLeverageBps) || input.selectedMaxLeverageBps <= 0) {
    throw new Error('Selected maximum leverage is invalid')
  }
  if (input.marginBudget < 0n || input.sizeDelta <= 0n || input.oraclePrice <= 0n || ![0, 1].includes(input.side)) {
    throw new Error('Opening margin inputs are invalid')
  }
  const preview = await client.readContract({
    code: PERPS_MAX_OPEN_QUOTER_BYTECODE,
    abi,
    functionName: 'quoteOpenMargin',
    args: [
      PERPS_ARBITRUM_SEPOLIA.cfdEngineLens,
      PERPS_ARBITRUM_SEPOLIA.cfdEngine,
      input.account,
      input.side,
      input.sizeDelta,
      input.marginBudget,
      input.oraclePrice,
      BigInt(input.selectedMaxLeverageBps),
      Boolean(input.includeCommitToleranceBand),
    ],
    blockNumber: input.blockNumber,
  })
  input.signal?.throwIfAborted()
  return preview
}
