import { describe, expect, it, vi } from 'vitest'
import { createPublicClient, custom, encodeAbiParameters, encodeFunctionData, encodeFunctionResult, keccak256, zeroAddress, type Hex, type PublicClient } from 'viem'
import { PERPS_MAX_OPEN_QUOTER_ABI, PERPS_MAX_OPEN_QUOTER_BYTECODE } from '../generated/perpsMaxOpenQuoter'
import { PERPS_ARBITRUM_SEPOLIA } from '../perpsAddresses'
import { openPreviewLeverageBps, quotePerpsOpenMargin, type PerpsOpenMarginPreview } from '../perpsOpenMargin'

const input = {
  account: '0x00000000000000000000000000000000000000a1' as const,
  side: 0, sizeDelta: 1_000n * 10n ** 18n, marginBudget: 500_000_000n,
  oraclePrice: 100_000_000n, selectedMaxLeverageBps: 100_000,
}

const previewFixture: PerpsOpenMarginPreview = {
  valid: true, invalidReason: 0, failureCategory: 0, executionPrice: 100_000_000n,
  sizeDelta: input.sizeDelta, notionalAssets: 1_000_000_000n, marginDeltaAssets: 110_500_000n,
  vpiAssets: 0n, executionFeeAssets: 500_000n, tradeCostAssets: 500_000n,
  poolRebatePayoutAssets: 0n, pendingCarryAssets: 0n, initialMarginRequirementAssets: 20_000_000n,
  maintenanceMarginAssets: 10_000_000n, postSize: input.sizeDelta, postMarginAssets: 100_000_000n,
  postEntryPrice: 100_000_000n, postVpiAccrued: 0n, postUnrealizedPnlAssets: 0n,
  postEquityAssets: 100_000_000n, postHealthBps: 100_000n, postLiquidatable: false,
  hasLiquidationPrice: true, liquidationPrice: 91_000_000n,
}

function rpcClient(result: Hex) {
  const request = vi.fn(async () => result)
  return { client: createPublicClient({ transport: custom({ request }, { retryCount: 0 }) }), request }
}

describe('single-RPC funded opening margin', () => {
  it('executes the margin search in one deployless eth_call without a block preflight', async () => {
    const { client, request } = rpcClient(encodeFunctionResult({
      abi: PERPS_MAX_OPEN_QUOTER_ABI, functionName: 'quoteOpenMargin', result: previewFixture,
    }))
    const preview = await quotePerpsOpenMargin(client, input)
    expect(preview).toEqual(previewFixture)
    expect(openPreviewLeverageBps(preview, preview.executionPrice)).toBe(100_000n)
    expect(request).toHaveBeenCalledOnce()
    const call = request.mock.calls[0]![0] as unknown as { method: string; params: [{ to?: string; data: Hex; gas?: Hex }, string] }
    expect(call.method).toBe('eth_call')
    expect(call.params[0].to).toBeUndefined()
    expect(call.params[0].gas).toBeUndefined()
    expect(call.params[1]).toBe('latest')
    expect(call.params[0].data).toContain(PERPS_MAX_OPEN_QUOTER_BYTECODE.slice(2))
    expect(call.params[0].data).toContain(encodeFunctionData({
      abi: PERPS_MAX_OPEN_QUOTER_ABI,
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
        false,
      ],
    }).slice(2))
  })

  it('forwards includeCommitToleranceBand when requested', async () => {
    const { client, request } = rpcClient(encodeFunctionResult({
      abi: PERPS_MAX_OPEN_QUOTER_ABI, functionName: 'quoteOpenMargin', result: previewFixture,
    }))
    await quotePerpsOpenMargin(client, { ...input, includeCommitToleranceBand: true })
    expect(request).toHaveBeenCalledOnce()
    const call = request.mock.calls[0]![0] as unknown as { method: string; params: [{ data: Hex }, string] }
    expect(call.params[0].data).toContain(encodeFunctionData({
      abi: PERPS_MAX_OPEN_QUOTER_ABI,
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
        true,
      ],
    }).slice(2))
  })

  it('pins the eth_call to blockNumber when supplied', async () => {
    const { client, request } = rpcClient(encodeFunctionResult({
      abi: PERPS_MAX_OPEN_QUOTER_ABI, functionName: 'quoteOpenMargin', result: previewFixture,
    }))
    await quotePerpsOpenMargin(client, { ...input, blockNumber: 123n })
    expect(request).toHaveBeenCalledOnce()
    const call = request.mock.calls[0]![0] as unknown as { method: string; params: [{ gas?: Hex }, string] }
    expect(call.method).toBe('eth_call')
    expect(call.params[0].gas).toBeUndefined()
    expect(call.params[1]).toBe('0x7b')
  })

  it.each([0, -1, NaN, Infinity, 1.5, Number.MAX_SAFE_INTEGER + 1])('rejects invalid leverage %s before making a request', async selectedMaxLeverageBps => {
    const { client, request } = rpcClient('0x')
    await expect(quotePerpsOpenMargin(client, { ...input, selectedMaxLeverageBps })).rejects.toThrow('Selected maximum leverage is invalid')
    expect(request).not.toHaveBeenCalled()
  })

  it('rejects invalid margin, size, oracle price, or side before making a request', async () => {
    const { client, request } = rpcClient('0x')
    await expect(quotePerpsOpenMargin(client, { ...input, marginBudget: -1n })).rejects.toThrow('Opening margin inputs are invalid')
    await expect(quotePerpsOpenMargin(client, { ...input, sizeDelta: 0n })).rejects.toThrow('Opening margin inputs are invalid')
    await expect(quotePerpsOpenMargin(client, { ...input, oraclePrice: 0n })).rejects.toThrow('Opening margin inputs are invalid')
    await expect(quotePerpsOpenMargin(client, { ...input, side: 2 })).rejects.toThrow('Opening margin inputs are invalid')
    expect(request).not.toHaveBeenCalled()
  })

  it('propagates RPC failures and cancellation without an approximate margin', async () => {
    const error = new Error('RPC unavailable')
    const readContract = vi.fn().mockRejectedValueOnce(error)
    const client = { readContract } as unknown as PublicClient
    await expect(quotePerpsOpenMargin(client, input)).rejects.toBe(error)
    const controller = new AbortController()
    controller.abort()
    await expect(quotePerpsOpenMargin(client, { ...input, signal: controller.signal })).rejects.toMatchObject({ name: 'AbortError' })
    expect(readContract).toHaveBeenCalledOnce()
  })

  it('applies a clearinghouse balanceAssets slot-2 stateOverride when simulateFundedBalance is enabled and falls back if RPC rejects it', async () => {
    const encoded = encodeFunctionResult({
      abi: PERPS_MAX_OPEN_QUOTER_ABI, functionName: 'quoteOpenMargin', result: previewFixture,
    })
    const { client, request } = rpcClient(encoded)
    const preview = await quotePerpsOpenMargin(client, {
      ...input,
      account: zeroAddress,
      simulateFundedBalance: true,
    })
    expect(preview).toEqual(previewFixture)
    expect(request).toHaveBeenCalledOnce()
    const call = request.mock.calls[0]![0] as unknown as {
      method: string
      params: [unknown, string, Record<string, { stateDiff?: Record<string, Hex> }>]
    }
    const expectedSlot = keccak256(
      encodeAbiParameters([{ type: 'address' }, { type: 'uint256' }], [zeroAddress, 2n])
    )
    const override = call.params[2]?.[PERPS_ARBITRUM_SEPOLIA.marginClearinghouse.toLowerCase()]
      ?? call.params[2]?.[PERPS_ARBITRUM_SEPOLIA.marginClearinghouse]
    expect(override?.stateDiff?.[expectedSlot]).toBeDefined()

    const fallbackRequest = vi.fn()
      .mockRejectedValueOnce(new Error('state override not supported'))
      .mockResolvedValueOnce(encoded)
    const fallbackClient = createPublicClient({
      transport: custom({ request: fallbackRequest }, { retryCount: 0 }),
    })
    const fallbackPreview = await quotePerpsOpenMargin(fallbackClient, {
      ...input,
      account: zeroAddress,
      simulateFundedBalance: true,
    })
    expect(fallbackPreview).toEqual(previewFixture)
    expect(fallbackRequest).toHaveBeenCalledTimes(2)
    expect((fallbackRequest.mock.calls[1]![0] as { params: unknown[] }).params[2]).toBeUndefined()
  })

  it('computes ceiling leverage bps from postSize and postEquityAssets', () => {
    expect(openPreviewLeverageBps(previewFixture, 100_000_000n)).toBe(100_000n)
    expect(openPreviewLeverageBps({ ...previewFixture, postEquityAssets: 99_999_999n }, 100_000_000n)).toBe(100_001n)
    expect(openPreviewLeverageBps({ ...previewFixture, valid: false }, 100_000_000n)).toBeUndefined()
    expect(openPreviewLeverageBps({ ...previewFixture, postEquityAssets: 0n }, 100_000_000n)).toBeUndefined()
  })
})
