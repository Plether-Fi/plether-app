import {
  encodeAbiParameters,
  keccak256,
  toHex,
  type Address,
  type ContractFunctionReturnType,
  type PublicClient,
  type StateOverride,
} from 'viem'
import { PERPS_CFD_ENGINE_LENS_ABI } from './abis'
import { PERPS_ARBITRUM_SEPOLIA } from './perpsAddresses'
import { PERPS_MAX_OPEN_QUOTER_ABI, PERPS_MAX_OPEN_QUOTER_BYTECODE } from './generated/perpsMaxOpenQuoter'

export type PerpsOpenMarginPreview = ContractFunctionReturnType<typeof PERPS_CFD_ENGINE_LENS_ABI, 'view', 'previewOpen'>

// MarginClearinghouse.balanceAssets(address => uint256) lives at storage slot 2
// on both Arbitrum Sepolia (Core v2.2.0) and Arbitrum One (Core v2.3.0).
const CLEARINGHOUSE_BALANCE_ASSETS_SLOT = 2n
const MIN_SIMULATED_CLEARINGHOUSE_BALANCE = 1_000_000_000_000_000n

// Include canonical lens errors so planner failures retain their original diagnostics.
const abi = [
  ...PERPS_MAX_OPEN_QUOTER_ABI,
  ...PERPS_CFD_ENGINE_LENS_ABI.filter(item => item.type === 'error'),
] as const

// Omit gas on read-only deployless eth_calls so Arbitrum Nitro skips L1 poster
// calldata gas charging (gasForL1) and enforces its own node rpc.gascap.

function clearinghouseFundedStateOverride(account: Address, marginBudget: bigint): StateOverride {
  const balanceSlot = keccak256(
    encodeAbiParameters(
      [{ type: 'address' }, { type: 'uint256' }],
      [account, CLEARINGHOUSE_BALANCE_ASSETS_SLOT]
    )
  )
  const syntheticBalance = marginBudget * 2n > MIN_SIMULATED_CLEARINGHOUSE_BALANCE
    ? marginBudget * 2n
    : MIN_SIMULATED_CLEARINGHOUSE_BALANCE
  return [{
    address: PERPS_ARBITRUM_SEPOLIA.marginClearinghouse,
    stateDiff: [{ slot: balanceSlot, value: toHex(syntheticBalance, { size: 32 }) }],
  }]
}

export function openPreviewLeverageBps(preview: PerpsOpenMarginPreview, price: bigint): bigint | undefined {
  if (!preview.valid || preview.postEquityAssets <= 0n) return undefined
  const notional = preview.postSize * price / 10n ** 20n
  return (notional * 10_000n + preview.postEquityAssets - 1n) / preview.postEquityAssets
}

/** Find a funded margin for an exact size using canonical reserve, fee, carry,
 * claim, position, and Core v2.1.0 standalone open-order funding accounting
 * inside one atomic deployless eth_call. The upper budget is never exceeded
 * and every returned margin is rechecked.
 *
 * When `simulateFundedBalance` is true (read-only exploration while disconnected
 * or with a zero-balance account), applies an eth_call stateOverride on
 * `MarginClearinghouse.balanceAssets[account]` so `CfdEngineLens.previewOpen`
 * evaluates liquidation price, VPI, and fees as if the trader had deposited
 * sufficient margin, falling back gracefully if an RPC rejects state overrides. */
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
    simulateFundedBalance?: boolean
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
  const baseRequest = {
    code: PERPS_MAX_OPEN_QUOTER_BYTECODE,
    abi,
    functionName: 'quoteOpenMargin' as const,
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
    ] as const,
    blockNumber: input.blockNumber,
  }
  let preview: PerpsOpenMarginPreview
  if (input.simulateFundedBalance) {
    try {
      preview = await client.readContract({
        ...baseRequest,
        stateOverride: clearinghouseFundedStateOverride(input.account, input.marginBudget),
      })
    } catch (error) {
      if (input.signal?.aborted) throw error
      preview = await client.readContract(baseRequest)
    }
  } else {
    preview = await client.readContract(baseRequest)
  }
  input.signal?.throwIfAborted()
  return preview
}
