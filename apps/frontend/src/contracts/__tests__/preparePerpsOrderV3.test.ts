vi.mock('../perpsAddresses', async () => (await import('../../test/perpsReleaseFixture')).fixturePerpsAddresses)
import { describe, expect, it, vi } from 'vitest'
import { createPublicClient, custom, decodeAbiParameters, encodeAbiParameters, encodeErrorResult, toHex, zeroAddress, type Address, type Hex, type PublicClient } from 'viem'
import rawManifest from './fixtures/perps-canonical-aa.json'
import type { PerpsAaDeploymentManifest } from '../../perps-aa/manifest'
import {
  PERPS_ORDER_REVIEW_HELPER_ABI,
  PERPS_ORDER_REVIEW_HELPER_BYTECODE,
  PERPS_ORDER_REVIEW_HELPER_OUTPUT_ABI,
} from '../generated/perpsOrderReviewHelper'
import { relaxedWebPerpsExecutionBounds, type PerpsExecutionAssessment } from '../perpsOrderV3'
import { PerpsOrderFundingShortfallError, PerpsOrderReviewError, preparePerpsOrderV3, reviewPerpsOrderV3 } from '../preparePerpsOrderV3'
import { getPreparationFailureProperties } from '../../utils/perpsPreparationDiagnostics'
import { relaxedProtectionCloseLimits } from '../positionProtection'
import { PERPS_ARBITRUM_SEPOLIA } from '../perpsAddresses'

const manifest = { ...rawManifest, orderInterfaceVersion: 3 } as unknown as PerpsAaDeploymentManifest
const account = '0x00000000000000000000000000000000000000A1' as Address
const configHash = `0x${'11'.repeat(32)}` as Hex
const block = {
  number: 302_300_000n,
  timestamp: 2_000_000_000n,
  hash: `0x${'22'.repeat(32)}` as Hex,
}

const emptyClose = {
  postFreeSettlementAssets: 0n,
  safeMarginReleaseAssets: 0n,
  actionChargeFromReleasedMarginAssets: 0n,
  netReleasedMarginAssets: 0n,
  priceLossAssets: 0n,
  pricePnlClaimConsumedAssets: 0n,
  pricePnlPledgeConsumedAssets: 0n,
  priceLossWrittenOffAssets: 0n,
  actionChargeWithheldAssets: 0n,
  actionChargeWaivedAssets: 0n,
}

function makeAssessment(overrides: Partial<PerpsExecutionAssessment> = {}) {
  return {
    mode: 1,
    executionNotionalAssets: 5_000_000_000n,
    grossAccountDebitAssets: 10_000n,
    actionChargeAssessedAssets: 0n,
    actionChargeCollectedAssets: 0n,
    explicitFeesAssets: 0n,
    preSettlementBalanceAssets: 2_000_000_000n,
    postSettlementBalanceAssets: 1_998_490_000n,
    realizedPnlAssets: 0n,
    vpiAssets: 0n,
    carryAssets: 0n,
    executionFeeAssets: 0n,
    frozenSpreadAssets: 0n,
    preTraderClaimAssets: 0n,
    postTraderClaimAssets: 0n,
    postPositionSize: 50n * 10n ** 20n,
    postPositionMarginAssets: 1_001_500_000n,
    postPositionEquityAssets: 1_001_000_000n,
    postLeverageBps: 50_000n,
    close: emptyClose,
    ...overrides,
  }
}

function makeReviewOutput(overrides: Partial<{
  reviewedSizeDelta: bigint
  reviewedMarginDelta: bigint
  executionBountyAssets: bigint
  commitmentCarryAssets: bigint
  freeBuyingPowerAssets: bigint
  protectionTriggerBountyAssets: bigint
  cancelProtectionId: bigint
  cancelProtectionTriggerBountyAssets: bigint
  cancelProtectionTakeProfitTriggerPrice: bigint
  cancelProtectionStopLossTriggerPrice: bigint
  executionMode: number
  targetPrice: bigint
  finalAssessments: ReturnType<typeof makeAssessment>[]
}> = {}) {
  const bounty = overrides.executionBountyAssets ?? 200_000n
  const mode = (overrides.executionMode ?? 1) as 1 | 2 | 3
  return {
    reviewedBlockNumber: block.number,
    reviewedBlockTimestamp: block.timestamp,
    executionWindowSeconds: 60,
    expectedConfigHash: configHash,
    lastMarkPrice: 100_000_000n,
    capPrice: 200_000_000n,
    currentPrice: 100_000_000n,
    targetPrice: overrides.targetPrice ?? 100_100_000n,
    freeBuyingPowerAssets: overrides.freeBuyingPowerAssets ?? 10_000_000_000n,
    protectionTriggerBountyAssets: overrides.protectionTriggerBountyAssets ?? 0n,
    cancelProtectionId: overrides.cancelProtectionId ?? 0n,
    cancelProtectionTriggerBountyAssets: overrides.cancelProtectionTriggerBountyAssets ?? 0n,
    cancelProtectionTakeProfitTriggerPrice: overrides.cancelProtectionTakeProfitTriggerPrice ?? 0n,
    cancelProtectionStopLossTriggerPrice: overrides.cancelProtectionStopLossTriggerPrice ?? 0n,
    reviewedSizeDelta: overrides.reviewedSizeDelta ?? 50n * 10n ** 20n,
    reviewedMarginDelta: overrides.reviewedMarginDelta ?? 1_001_500_000n,
    executionBountyAssets: bounty,
    commitmentCarryAssets: overrides.commitmentCarryAssets ?? 0n,
    executionMode: mode,
    bounds: relaxedWebPerpsExecutionBounds({
      submitBy: block.timestamp + 120n,
      executionWindowSeconds: 60,
      expectedConfigHash: configHash,
      executionBountyAssets: bounty,
      executionMode: mode,
    }),
    finalAssessments: overrides.finalAssessments ?? [makeAssessment(), makeAssessment(), makeAssessment()],
  }
}

function encodeReviewOutput(output: ReturnType<typeof makeReviewOutput>): Hex {
  return encodeAbiParameters(PERPS_ORDER_REVIEW_HELPER_OUTPUT_ABI, [output])
}

function mockClient(output = makeReviewOutput()) {
  const getBlock = vi.fn(async () => block)
  const call = vi.fn(async () => ({ data: encodeReviewOutput(output) }))
  const simulateContract = vi.fn(async () => ({ request: {} }))
  const client = { getBlock, call, simulateContract } as unknown as PublicClient
  return { client, getBlock, call, simulateContract }
}

describe('single-RPC preparePerpsOrderV3', () => {
  const openInput = {
    account,
    direction: 'short' as const,
    side: 1,
    sizeDelta: 50n * 10n ** 20n,
    marginDelta: 1_000_000_000n,
    slippagePercent: 0.1,
    isClose: false,
    selectedMaxLeverageBps: 50_000,
    clientOrderId: `0x${'33'.repeat(32)}` as Hex,
  }

  it('executes bindings, context, margin search, and policy assessments in one deployless eth_call', async () => {
    const output = makeReviewOutput({ reviewedMarginDelta: 2_201_500_000n })
    const request = vi.fn(async ({ method }: { method: string }) => {
      if (method === 'eth_call') {
        return encodeReviewOutput(output)
      }
      throw new Error(`Unexpected RPC ${method}`)
    })
    const rpc = createPublicClient({ transport: custom({ request }, { retryCount: 0 }) })
    const simulateContract = vi.fn(async () => ({ request: {} }))
    const client = {
      getBlock: vi.fn(async () => block),
      call: rpc.call,
      simulateContract,
    } as unknown as PublicClient

    const prepared = await preparePerpsOrderV3(client, manifest, openInput)

    expect(prepared.request.marginDelta).toBe(2_201_500_000n)
    expect(prepared.reviewedBlockHash).toBe(block.hash)
    expect(prepared.protection.submitBy).toBe(block.timestamp + 120n)
    expect(prepared.request.bounds.executionWindowSeconds).toBe(60)
    expect(prepared.request.bounds.maxExecutionNotionalAssets).toBe((1n << 256n) - 1n)
    expect(request).toHaveBeenCalledOnce()
    const call = request.mock.calls[0]![0] as unknown as { method: string; params: [{ to?: string; data: Hex; gas?: Hex }, string] }
    expect(call.method).toBe('eth_call')
    expect(call.params[0].to).toBeUndefined()
    expect(call.params[0].gas).toBeUndefined()
    expect(call.params[1]).toBe(toHex(block.number))
    expect(call.params[0].data).toContain(PERPS_ORDER_REVIEW_HELPER_BYTECODE.slice(2))
    expect(simulateContract).toHaveBeenCalledExactlyOnceWith(expect.objectContaining({
      functionName: 'commitOrder',
      args: [prepared.request],
      blockNumber: block.number,
    }))
    expect(simulateContract.mock.calls[0]?.[0]).not.toHaveProperty('gas')
  })

  it('reuses a caller-supplied pinnedBlock without calling getBlock and can skip commit simulation', async () => {
    const { client, getBlock, call, simulateContract } = mockClient()
    const prepared = await preparePerpsOrderV3(client, manifest, {
      ...openInput,
      pinnedBlock: block,
      skipCommitSimulation: true,
    })
    expect(getBlock).not.toHaveBeenCalled()
    expect(call).toHaveBeenCalledOnce()
    expect(call).toHaveBeenCalledWith(expect.objectContaining({
      data: expect.stringContaining(PERPS_ORDER_REVIEW_HELPER_BYTECODE.slice(2)),
      blockNumber: block.number,
    }))
    expect(call.mock.calls[0]?.[0]).not.toHaveProperty('gas')
    expect(simulateContract).not.toHaveBeenCalled()
    expect(prepared.reviewedBlockNumber).toBe(block.number)
  })

  it('reviews TP/SL trigger reward, simulates commitOpenOrderWithProtection, and detects funding shortfall', async () => {
    const params = { takeProfitTriggerPrice: 110_000_000n, stopLossTriggerPrice: 90_000_000n, closeLimits: relaxedProtectionCloseLimits() }
    const output = makeReviewOutput({ protectionTriggerBountyAssets: 200_000n, freeBuyingPowerAssets: 10_000_000_000n })
    const { client, simulateContract } = mockClient(output)

    const prepared = await preparePerpsOrderV3(client, manifest, { ...openInput, positionProtection: params })
    expect(prepared.positionProtection).toMatchObject({ book: manifest.positionProtectionBook, triggerBountyAssets: 200_000n, executionBountyAssets: 0n })
    expect(prepared.reviewSummary?.requiredFundingAssets).toBe(1_001_500_000n + 202_000n + 200_000n)
    expect(simulateContract).toHaveBeenCalledWith(expect.objectContaining({
      address: manifest.positionProtectionBook,
      functionName: 'commitOpenOrderWithProtection',
      args: [prepared.request, params],
      blockNumber: block.number,
    }))

    const shortOutput = makeReviewOutput({
      protectionTriggerBountyAssets: 200_000n,
      freeBuyingPowerAssets: 1_001_500_000n + 202_000n + 200_000n - 1n,
    })
    const shortClient = mockClient(shortOutput)
    const err = await preparePerpsOrderV3(shortClient.client, manifest, { ...openInput, positionProtection: params }).catch((e: unknown) => e)
    expect(err).toBeInstanceOf(PerpsOrderFundingShortfallError)
    expect((err as PerpsOrderFundingShortfallError).shortfallAssets).toBe(1n)
    expect(shortClient.simulateContract).not.toHaveBeenCalled()
  })

  it('reviews close orders with commitment carry outside free-settlement funding gate and frozen mode bits', async () => {
    const closeAssessment = makeAssessment({
      mode: 3,
      realizedPnlAssets: -1_000_000n,
      vpiAssets: -50_000n,
      postTraderClaimAssets: 7_000_000n,
      postPositionSize: 0n,
      postPositionEquityAssets: 0n,
      postLeverageBps: 0n,
    })
    const output = makeReviewOutput({
      reviewedMarginDelta: 0n,
      executionBountyAssets: 0n,
      commitmentCarryAssets: 1_250_000n,
      freeBuyingPowerAssets: 0n,
      executionMode: 3,
      finalAssessments: [closeAssessment, closeAssessment, closeAssessment],
    })
    const { client, call, simulateContract } = mockClient(output)

    const prepared = await preparePerpsOrderV3(client, manifest, {
      ...openInput,
      marginDelta: 0n,
      isClose: true,
      selectedMaxLeverageBps: 0,
    })

    const callArg = call.mock.calls[0]![0] as unknown as { data: Hex }
    const ctorArgsHex = `0x${callArg.data.slice(PERPS_ORDER_REVIEW_HELPER_BYTECODE.length)}` as Hex
    const [cfgArg] = decodeAbiParameters(PERPS_ORDER_REVIEW_HELPER_ABI[0].inputs, ctorArgsHex)
    expect(cfgArg.closePreview).not.toBe(zeroAddress)
    expect(prepared.request.bounds.allowedExecutionModes).toBe(4)
    expect(prepared.reviewSummary).toMatchObject({
      commitmentCarryAssets: 1_250_000n,
      executionBountyAssets: 0n,
      requiredFundingAssets: 0n,
      availableFundingAssets: 0n,
    })
    expect(simulateContract).toHaveBeenCalledOnce()
  })

  it('prepares and simulates an atomic cancelPositionProtectionAndCommitClose for a full close with armed TP/SL', async () => {
    const closeAssessment = makeAssessment({
      postPositionSize: 0n,
      postPositionEquityAssets: 0n,
      postLeverageBps: 0n,
    })
    const output = makeReviewOutput({
      reviewedMarginDelta: 0n,
      executionBountyAssets: 0n,
      cancelProtectionId: 7n,
      cancelProtectionTriggerBountyAssets: 250_000n,
      cancelProtectionTakeProfitTriggerPrice: 90_000_000n,
      cancelProtectionStopLossTriggerPrice: 110_000_000n,
      finalAssessments: [closeAssessment, closeAssessment, closeAssessment],
    })
    const { client, call, simulateContract } = mockClient(output)

    const prepared = await preparePerpsOrderV3(client, manifest, {
      account,
      direction: 'long',
      side: 0,
      sizeDelta: 50n * 10n ** 20n,
      marginDelta: 0n,
      slippagePercent: 0.1,
      isClose: true,
      selectedMaxLeverageBps: 50_000,
      clientOrderId: `0x${'44'.repeat(32)}` as Hex,
    })

    const callArg = call.mock.calls[0]![0] as unknown as { data: Hex }
    const ctorArgsHex = `0x${callArg.data.slice(PERPS_ORDER_REVIEW_HELPER_BYTECODE.length)}` as Hex
    const [cfgArg] = decodeAbiParameters(PERPS_ORDER_REVIEW_HELPER_ABI[0].inputs, ctorArgsHex)
    expect(cfgArg.protectionBookCodeHash).not.toBe(`0x${'00'.repeat(32)}`)
    expect(prepared.cancelPositionProtection).toEqual({
      book: manifest.positionProtectionBook,
      protectionId: 7n,
      triggerBountyAssets: 250_000n,
      takeProfitTriggerPrice: 90_000_000n,
      stopLossTriggerPrice: 110_000_000n,
    })
    expect(simulateContract).toHaveBeenCalledExactlyOnceWith(expect.objectContaining({
      address: manifest.positionProtectionBook,
      functionName: 'cancelPositionProtectionAndCommitClose',
      args: [7n, prepared.request],
      blockNumber: block.number,
    }))
    expect(simulateContract.mock.calls[0]?.[0]).not.toHaveProperty('gas')
  })

  it('maps deployless helper revert errors back to canonical domain errors and diagnostic stages', async () => {
    const revertClient = (data: Hex) => {
      const request = vi.fn(async () => { throw { code: 3, message: 'execution reverted', data } })
      const rpc = createPublicClient({ transport: custom({ request }, { retryCount: 0 }) })
      return { getBlock: vi.fn(async () => block), call: rpc.call, simulateContract: vi.fn() } as unknown as PublicClient
    }

    const posErr = await preparePerpsOrderV3(
      revertClient(encodeErrorResult({ abi: PERPS_ORDER_REVIEW_HELPER_ABI, errorName: 'ReviewHelper__PositionConflict' })),
      manifest, openInput,
    ).catch((e: unknown) => e)
    expect(posErr).toMatchObject({ name: 'PerpsOrderPositionConflictError', message: expect.stringMatching(/opposing/i) })
    expect(getPreparationFailureProperties(posErr)).toEqual({ stage: 'preflight', contract_function: 'getPosition', error_code: 'MUST_CLOSE_OPPOSING' })

    const bindErr = await preparePerpsOrderV3(
      revertClient(encodeErrorResult({
        abi: PERPS_ORDER_REVIEW_HELPER_ABI,
        errorName: 'ReviewHelper__BindingMismatch',
        args: [1, manifest.cfdEngine, PERPS_ARBITRUM_SEPOLIA.orderRouter],
      })),
      manifest, openInput,
    ).catch((e: unknown) => e)
    expect((bindErr as Error).message).toMatch(/Router Engine binding mismatch/)
    expect(getPreparationFailureProperties(bindErr)).toMatchObject({ stage: 'deployment_verification' })

    const replayErr = await preparePerpsOrderV3(
      revertClient(encodeErrorResult({ abi: PERPS_ORDER_REVIEW_HELPER_ABI, errorName: 'ReviewHelper__CloseReplayExists', args: [42n] })),
      manifest, { ...openInput, isClose: true, marginDelta: 0n },
    ).catch((e: unknown) => e)
    expect((replayErr as Error).message).toContain('Close order #42 already exists')

    const carryErr = await preparePerpsOrderV3(
      revertClient(encodeErrorResult({ abi: PERPS_ORDER_REVIEW_HELPER_ABI, errorName: 'ReviewHelper__CloseReviewChanged' })),
      manifest, { ...openInput, isClose: true, marginDelta: 0n },
    ).catch((e: unknown) => e)
    expect((carryErr as Error).message).toContain('Close review changed')
    expect(getPreparationFailureProperties(carryErr)).toMatchObject({ stage: 'order_assessment', contract_function: 'previewClose' })

    const triggeredErr = await preparePerpsOrderV3(
      revertClient(encodeErrorResult({ abi: PERPS_ORDER_REVIEW_HELPER_ABI, errorName: 'ReviewHelper__ActiveProtectionTriggered', args: [7n] })),
      manifest, { ...openInput, isClose: true, marginDelta: 0n },
    ).catch((e: unknown) => e)
    expect((triggeredErr as Error).message).toContain('has already triggered a close')

    const pendingProtErr = await preparePerpsOrderV3(
      revertClient(encodeErrorResult({ abi: PERPS_ORDER_REVIEW_HELPER_ABI, errorName: 'ReviewHelper__ActiveProtectionPendingOrders', args: [7n] })),
      manifest, { ...openInput, isClose: true, marginDelta: 0n },
    ).catch((e: unknown) => e)
    expect((pendingProtErr as Error).message).toContain('Wait for pending orders to finish')

    const partialProtErr = await preparePerpsOrderV3(
      revertClient(encodeErrorResult({ abi: PERPS_ORDER_REVIEW_HELPER_ABI, errorName: 'ReviewHelper__ActiveProtectionRequiresFullClose', args: [7n] })),
      manifest, { ...openInput, isClose: true, marginDelta: 0n },
    ).catch((e: unknown) => e)
    expect((partialProtErr as Error).message).toContain('Close the full position to remove TP/SL in one transaction')

    const noPosErr = await preparePerpsOrderV3(
      revertClient(encodeErrorResult({ abi: PERPS_ORDER_REVIEW_HELPER_ABI, errorName: 'ReviewHelper__CloseNoOpenPosition' })),
      manifest, { ...openInput, isClose: true, marginDelta: 0n },
    ).catch((e: unknown) => e)
    expect((noPosErr as Error).message).toContain('There is no open position')

    const sideErr = await preparePerpsOrderV3(
      revertClient(encodeErrorResult({ abi: PERPS_ORDER_REVIEW_HELPER_ABI, errorName: 'ReviewHelper__CloseSideMismatch' })),
      manifest, { ...openInput, isClose: true, marginDelta: 0n },
    ).catch((e: unknown) => e)
    expect((sideErr as Error).message).toContain('does not match your current position')
  })

  it('retains PerpsOrderReviewError with worst leverage and rejects invalid assessment conditions', async () => {
    const overLev = mockClient(makeReviewOutput({
      finalAssessments: [makeAssessment({ postLeverageBps: 49_700n }), makeAssessment({ postLeverageBps: 50_001n })],
    }))
    const err = await preparePerpsOrderV3(overLev.client, manifest, openInput).catch((e: unknown) => e)
    expect(err).toBeInstanceOf(PerpsOrderReviewError)
    expect(err).toMatchObject({
      message: 'Highest reviewed leverage is 5.0001x, above your selected 5x limit.',
      reviewSummary: {
        worstPostLeverageBps: 50_001n,
        reviewedBlockNumber: block.number,
        reviewedBlockHash: block.hash,
        currentAssessment: { postLeverageBps: 49_700n },
      },
    })
    expect(overLev.simulateContract).not.toHaveBeenCalled()

    const negEq = mockClient(makeReviewOutput({
      finalAssessments: [makeAssessment({ postPositionEquityAssets: -1n })],
    }))
    await expect(reviewPerpsOrderV3(negEq.client, manifest, { ...openInput, isClose: true, marginDelta: 0n }))
      .rejects.toThrow('negative position equity')

    const modeDrift = mockClient(makeReviewOutput({
      finalAssessments: [makeAssessment({ mode: 1 }), makeAssessment({ mode: 2 })],
    }))
    await expect(reviewPerpsOrderV3(modeDrift.client, manifest, { ...openInput, isClose: true, marginDelta: 0n }))
      .rejects.toThrow('execution regime changed')
  })

  it('omits gas on commit simulation eth_call at the reviewed block and respects abort signals', async () => {
    const request = vi.fn<(...args: unknown[]) => Promise<Hex>>(async () => toHex(1n, { size: 32 }))
    const rpc = createPublicClient({ transport: custom({ request }) })
    const { client } = mockClient()

    await preparePerpsOrderV3({ ...client, simulateContract: rpc.simulateContract }, manifest, openInput)
    expect(request).toHaveBeenCalledOnce()
    const call = request.mock.calls[0]?.[0] as { method: string; params: [{ to?: string; gas?: Hex }, string] }
    expect(call).toMatchObject({
      method: 'eth_call',
      params: [expect.objectContaining({ to: manifest.orderRouter }), toHex(block.number)],
    })
    // Omitting gas lets Arbitrum Nitro skip L1 poster calldata gas charging (gasForL1).
    expect(call.params[0].gas).toBeUndefined()

    const controller = new AbortController()
    controller.abort()
    await expect(preparePerpsOrderV3(client, manifest, { ...openInput, signal: controller.signal }))
      .rejects.toMatchObject({ name: 'AbortError' })
  })

  it('seeds the deadline clock from the verified block timestamp during gateway-offline fallback', async () => {
    const { client } = mockClient()
    deadlineClockMocks.refreshDeadlineClock.mockRejectedValueOnce(new Error('Server time is unavailable.'))
    await expect(preparePerpsOrderV3(client, manifest, openInput)).rejects.toThrow('Server time is unavailable.')

    deadlineClockMocks.observeOnchainBlockClock.mockClear()
    deadlineClockMocks.refreshDeadlineClock.mockRejectedValueOnce(new Error('Server time is unavailable.'))
    const offlineManifest: PerpsAaDeploymentManifest = {
      ...manifest,
      sponsorshipEnabled: false,
      kernel: { ...manifest.kernel, gatewayUnavailable: true, readiness: { eth: false, sponsored: false, wallet: true } },
    }
    const reviewed = await preparePerpsOrderV3(client, offlineManifest, openInput)
    expect(reviewed.reviewSummary.reviewedBlockNumber).toBe(block.number)
    expect(deadlineClockMocks.observeOnchainBlockClock).toHaveBeenCalledWith(block.timestamp)
  })
})

const deadlineClockMocks = vi.hoisted(() => ({
  refreshDeadlineClock: vi.fn(async () => ({ now: () => Date.now() })),
  observeOnchainBlockClock: vi.fn((ts: bigint) => ({ now: () => Number(ts) * 1_000 })),
}))

vi.mock('../../perps-aa/deadlineClock', () => ({
  deadlineNow: () => Date.now(),
  refreshDeadlineClock: deadlineClockMocks.refreshDeadlineClock,
  observeDeadlineResponse: () => {},
  observeOnchainBlockClock: deadlineClockMocks.observeOnchainBlockClock,
}))
