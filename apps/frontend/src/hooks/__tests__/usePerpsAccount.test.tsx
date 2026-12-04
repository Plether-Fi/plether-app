import { act, renderHook } from '@testing-library/react'
import { beforeEach, describe, expect, it, vi } from 'vitest'
import { usePerpsAccount } from '../usePerpsAccount'

const ACCOUNT = '0x5a71a4094Ec81165Ada48AA4c27dA48ec27E0d6B'

type ContractResult =
  | { status: 'success'; result: unknown }
  | { status: 'failure'; error: Error; result?: undefined }

const mocks = vi.hoisted(() => ({
  invalidated: false,
  invalidateSnapshot: vi.fn(),
  dynamicError: undefined as Error | undefined,
  account: '0x5a71a4094Ec81165Ada48AA4c27dA48ec27E0d6B',
  primaryData: [] as ContractResult[],
  configurationData: [] as ContractResult[],
  immutableData: [] as ContractResult[],
  riskParamsData: [] as ContractResult[],
  pendingDetailsLoading: false,
  timingData: undefined as ContractResult[] | undefined,
  refetchDynamic: vi.fn(),
  refetchConfiguration: vi.fn(),
  refetchRiskParams: vi.fn(),
  refetchImmutable: vi.fn(),
  useReadContracts: vi.fn(),
}))

vi.mock('../usePerpsSnapshotInvalidated', () => ({ usePerpsSnapshotInvalidated: () => mocks.invalidated, useInvalidatePerpsSnapshot: () => mocks.invalidateSnapshot }))

vi.mock('wagmi', () => ({
  useReadContracts: mocks.useReadContracts,
}))

vi.mock('../../perps-aa', () => ({
  usePerpsIdentity: () => ({
    status: 'ready',
    ownerAddress: ACCOUNT,
    accountAddress: mocks.account,
    chainId: 421614,
    isAaManifestConfigured: true,
    sponsorshipEnabled: true,
    manifest: { orderLifecycleBook: '0x1111111111111111111111111111111111111111' },
    identity: null,
    proposedIdentity: null,
    changedIdentityFields: [],
    error: null,
    confirmIdentityAfterContinuityCheck: () => false,
    reloadIdentity: () => undefined,
  }),
}))

function success(result: unknown): ContractResult {
  return { status: 'success', result }
}

function failure(message: string): ContractResult {
  return { status: 'failure', error: new Error(message) }
}

function primaryData({
  hasOpenPosition = true,
  positionResult = success({
    exists: true,
    side: 0,
    size: 2_000_000_000_000_000_000_000n,
    entryPrice: 97_500_000n,
    marginAssets: 400_000_000n,
    unrealizedPnlAssets: 25_000_000n,
    maintenanceMarginAssets: 100_000_000n,
    liquidatable: false,
  }),
  enginePositionResult = failure('engine position unavailable'),
}: {
  hasOpenPosition?: boolean
  positionResult?: ContractResult
  enginePositionResult?: ContractResult
} = {}): ContractResult[] {
  return [
    success({
      equityAssets: 2_000_000_000n,
      withdrawableAssets: 1_500_000_000n,
      pendingOrderMarginAssets: 0n,
      pendingExecutionBountyAssets: 200_000n,
      hasOpenPosition,
      liquidatable: false,
    }),
    positionResult,
    success([{
      orderId: 42n,
      side: 0,
      sizeDelta: 500_000_000_000_000_000_000n,
      marginDeltaAssets: 0n,
      acceptablePrice: 98_000_000n,
      isReduceOnly: true,
      status: 0,
    }]),
    success(5_000_000_000n),
    success(5_000_000_000n),
    success(5_000_000_000n),
    success(1_500_000_000n),
    failure('ledger snapshot unavailable'),
    success(false),
    enginePositionResult,
    success({ active: false }),
  ]
}

// Arbitrum Sepolia block 306432516: the reported 192,000 PLXY position.
function screenshotData(): ContractResult[] {
  const data = primaryData({
    positionResult: success({
      exists: true,
      side: 0,
      size: 192_000n * 10n ** 18n,
      entryPrice: 99_223_895n,
      marginAssets: 38_373_563_531n,
      unrealizedPnlAssets: -317_528_915n,
      maintenanceMarginAssets: 190_826_610n,
      liquidatable: false,
    }),
    enginePositionResult: success([
      192_000n * 10n ** 18n, 38_373_563_531n, 99_223_895n,
      190_509_879_085n, 0, 1_788_797_525n, 25_857_538n,
    ]),
  })
  data[7] = success({
    liquidationReachableSettlementAssets: 99_872_022_645n,
    unrealizedPnlAssets: -317_528_915n,
    netEquityAssets: 38_056_034_616n,
  })
  data.push(
    success([152_136_315_554n, 5_287_315_765_581n, 1_788_797_525n]),
    success(0n),
    success([0n, 0n, 10n, 30n, 200n, 500n]),
    success(5_307_409_569_752n),
  )
  return data
}

function riskData(side = 0): ContractResult[] {
  const data = screenshotData()
  data[0] = success({ hasOpenPosition: true, equityAssets: 250_000_000n, withdrawableAssets: 750_000_000n, liquidatable: false })
  data[1] = success({ exists: true, side, size: 10_000n * 10n ** 18n, entryPrice: 100_000_000n,
    marginAssets: 250_000_000n, unrealizedPnlAssets: 0n, maintenanceMarginAssets: 10_000_000n, liquidatable: false })
  data[7] = success({ settlementBalanceAssets: 1_000_000_000n, freeSettlementAssets: 750_000_000n,
    traderClaimBalanceAssets: 0n, netEquityAssets: 250_000_000n, liquidationReachableSettlementAssets: 1_000_000_000n })
  data[9] = success({ side, vpiAccrued: 0n })
  data[11] = success({ maxProfitAssets: 0n, lastCarryIndex: 0n })
  data[12] = success(0n)
  data[15] = success(10_000_000_000n)
  data[16] = success(100_000_000n)
  data[17] = success(0n)
  data[18] = success([0n, 0n])
  return data
}

describe('usePerpsAccount', () => {
  beforeEach(() => {
    vi.clearAllMocks()
    mocks.invalidated = false
    mocks.dynamicError = undefined
    mocks.account = ACCOUNT
    mocks.primaryData = primaryData()
    mocks.configurationData = [
      success(1_000_000n),
      success(10n),
      success(300n),
    ]
    mocks.immutableData = [failure('cap price unavailable')]
    mocks.riskParamsData = [failure('risk params unavailable'), success(15n)]
    mocks.timingData = undefined
    mocks.pendingDetailsLoading = true
    mocks.useReadContracts.mockImplementation((parameters: {
      contracts?: { functionName?: string }[]
    }) => {
      const firstFunctionName = parameters.contracts?.[0]?.functionName

      if (firstFunctionName === 'getTraderAccount') {
        return {
          data: mocks.primaryData,
          isLoading: false,
          error: mocks.dynamicError,
          refetch: mocks.refetchDynamic,
        }
      }

      if (firstFunctionName === 'riskParams') {
        return {
          data: mocks.riskParamsData,
          isLoading: false,
          error: undefined,
          refetch: mocks.refetchRiskParams,
        }
      }

      if (firstFunctionName === 'minOpenNotionalAssets') {
        return {
          data: mocks.configurationData,
          isLoading: false,
          error: undefined,
          refetch: mocks.refetchConfiguration,
        }
      }

      if (firstFunctionName === 'orderTiming') {
        return {
          data: mocks.timingData,
          isLoading: mocks.timingData === undefined && mocks.pendingDetailsLoading,
          error: undefined,
          refetch: vi.fn(),
        }
      }

      if (firstFunctionName === 'CAP_PRICE') {
        return {
          data: mocks.immutableData,
          isLoading: false,
          error: undefined,
          refetch: mocks.refetchImmutable,
        }
      }

      return {
        data: undefined,
        isLoading: mocks.pendingDetailsLoading,
        error: undefined,
        refetch: vi.fn(),
      }
    })
  })

  it('uses the committed deadline even when submitBy and the configured maximum differ', () => {
    mocks.timingData = [success({ submitBy: 1120n, executionWindowSeconds: 60, commitTimestamp: 1100n, executionDeadline: 1160n })]
    const { result } = renderHook(() => usePerpsAccount(98_000_000n))
    expect(result.current.pendingOrders[0].expiryTime).toBe(1160n)
  })

  it('treats an unknown zero timing record as unavailable', () => {
    mocks.timingData = [success({ submitBy: 0n, executionWindowSeconds: 0, commitTimestamp: 0n, executionDeadline: 0n })]
    const { result } = renderHook(() => usePerpsAccount(98_000_000n))
    expect(result.current.pendingOrders[0].expiryTime).toBeUndefined()
  })

  it('does not invent a deadline when canonical timing is unavailable', () => {
    const { result } = renderHook(() => usePerpsAccount(98_000_000n))
    expect(result.current.pendingOrders[0].expiryTime).toBeUndefined()
  })

  it('polls dynamic account state but refreshes timelocked config only on lifecycle boundaries', async () => {
    const { result } = renderHook(() => usePerpsAccount(98_000_000n))
    const calls = mocks.useReadContracts.mock.calls.map(([parameters]) => parameters)
    const dynamicCall = calls.find((call) => call.contracts?.[0]?.functionName === 'getTraderAccount')
    const riskParamsCall = calls.find((call) => call.contracts?.[0]?.functionName === 'riskParams')
    const configurationCall = calls.find((call) => call.contracts?.[0]?.functionName === 'minOpenNotionalAssets')
    const immutableCall = calls.find((call) => call.contracts?.[0]?.functionName === 'CAP_PRICE')

    expect(dynamicCall?.contracts.map((contract: { functionName: string }) => contract.functionName)).toEqual([
      'getTraderAccount',
      'getPosition',
      'getPendingOrders',
      'balanceOf',
      'balanceOf',
      'allowance',
      'getFreeBuyingPowerAssets',
      'getAccountLedgerSnapshot',
      'isFadWindow',
      'positions',
      'getActivePositionProtection',
      'positionCarryState',
      'unsettledCarryAssets',
      'riskParams',
      'currentCarryIndex',
      'positionEntryCostAssetAtoms',
      'lastMarkPrice',
      'vpiRebateReserveAssets',
      'protectedTopUps',
    ])
    expect(dynamicCall?.batchSize).toBe(0)
    expect(dynamicCall?.query).toMatchObject({ refetchInterval: 2_000 })
    expect(riskParamsCall?.contracts.map((contract: { functionName: string }) => contract.functionName)).toEqual([
      'riskParams',
      'executionFeeBps',
      'minOpenSlippageToleranceBps',
    ])
    expect(riskParamsCall?.query).toMatchObject({
      staleTime: 300_000,
      gcTime: Number.POSITIVE_INFINITY,
      refetchOnWindowFocus: true,
      refetchOnReconnect: true,
    })
    expect(riskParamsCall?.query).not.toHaveProperty('refetchInterval')
    expect(configurationCall?.contracts.map((contract: { functionName: string }) => contract.functionName)).toEqual([
      'minOpenNotionalAssets',
      'maxPendingOrders',
      'maxExecutionWindowSeconds',
    ])
    expect(configurationCall?.query).toMatchObject({
      staleTime: 300_000,
      gcTime: Number.POSITIVE_INFINITY,
      refetchOnWindowFocus: true,
      refetchOnReconnect: true,
    })
    expect(configurationCall?.query).not.toHaveProperty('refetchInterval')
    expect(immutableCall?.query).toMatchObject({
      staleTime: Number.POSITIVE_INFINITY,
      gcTime: Number.POSITIVE_INFINITY,
      refetchOnWindowFocus: false,
      refetchOnReconnect: false,
    })
    expect(result.current.maxPendingOrders).toBe(10n)
    expect(result.current.maxExecutionWindowSeconds).toBe(300n)

    await act(async () => {
      await result.current.refetchDynamic()
    })

    expect(mocks.invalidateSnapshot).toHaveBeenCalledOnce()
    expect(mocks.refetchDynamic).toHaveBeenCalledOnce()
    expect(mocks.refetchRiskParams).not.toHaveBeenCalled()
    expect(mocks.refetchConfiguration).not.toHaveBeenCalled()

    await act(async () => {
      await result.current.refetch()
    })

    expect(mocks.refetchDynamic).toHaveBeenCalledTimes(2)
    expect(mocks.refetchRiskParams).toHaveBeenCalledOnce()
    expect(mocks.refetchConfiguration).toHaveBeenCalledOnce()
    expect(mocks.refetchImmutable).not.toHaveBeenCalled()
  })

  it('shows actual indexed carry instead of the screenshot’s 61,498.46 USDC of collateral', () => {
    mocks.primaryData = screenshotData()

    const { result } = renderHook(() => usePerpsAccount(98_000_000n))

    expect(result.current.position?.pendingCarryAssets).toBe(3_056n)
  })

  it('adds checkpointed unpaid carry and uses object-shaped getter results', () => {
    mocks.primaryData = screenshotData()
    mocks.primaryData[9] = success({ side: 0, vpiAccrued: -40_000_000n })
    mocks.primaryData[11] = success({ maxProfitAssets: 152_136_315_554n, lastCarryIndex: 5_287_315_765_581n })
    mocks.primaryData[12] = success(7_000_000n)
    mocks.primaryData[13] = success({ baseCarryBps: 500n })

    const { result } = renderHook(() => usePerpsAccount(98_000_000n))

    expect(result.current.position?.pendingCarryAssets).toBe(7_003_056n)
  })

  it.each([11, 12, 14])(
    'leaves carry unavailable when required dynamic read %i fails', (index) => {
      mocks.primaryData = screenshotData()
      const { result, rerender } = renderHook(() => usePerpsAccount(98_000_000n))
      expect(result.current.position?.pendingCarryAssets).toBe(3_056n)

      mocks.primaryData = screenshotData()
      mocks.primaryData[index] = failure('carry input unavailable')
      rerender()

      expect(result.current.position?.pendingCarryAssets).toBeUndefined()
    }
  )

  it('does not depend on the collateral snapshot or cached risk configuration for carry', () => {
    mocks.primaryData = screenshotData()
    mocks.primaryData[7] = failure('ledger unavailable')
    mocks.riskParamsData = [success({ baseCarryBps: 9_000n }), success(15n)]

    const { result } = renderHook(() => usePerpsAccount(98_000_000n))

    expect(result.current.position?.pendingCarryAssets).toBe(3_056n)
    expect(result.current.position?.carryAccrual).toEqual({
      basePendingCarryAssets: 3_056n,
      maxProfitAssets: 152_136_315_554n,
      baseCarryBps: 500n,
      lastCarryIndex: 5_287_315_765_581n,
      unsettledCarryAssets: 0n,
      anchorTimeMs: undefined,
    })
  })

  it('omits live carry accrual metadata when dynamic riskParams fails without hiding pendingCarryAssets', () => {
    mocks.primaryData = screenshotData()
    mocks.primaryData[13] = failure('riskParams unavailable')

    const { result } = renderHook(() => usePerpsAccount(98_000_000n))

    expect(result.current.position?.pendingCarryAssets).toBe(3_056n)
    expect(result.current.position?.carryAccrual).toBeUndefined()
  })

  it('keeps position data visible while pending-order details load', () => {
    const { result } = renderHook(() => usePerpsAccount(98_000_000n))

    expect(result.current.isLoading).toBe(false)
    expect(result.current.isPendingOrderDetailsLoading).toBe(true)
    expect(result.current.position).toEqual(expect.objectContaining({
      exists: true,
      size: 2_000_000_000_000_000_000_000n,
      marginAssets: 400_000_000n,
    }))
  })

  it('exposes the engine position signed VPI balance', () => {
    mocks.primaryData = primaryData({
      enginePositionResult: success({
        size: 2_000_000_000_000_000_000_000n,
        margin: 400_000_000n,
        entryPrice: 97_500_000n,
        maxProfitAssets: 1_000_000_000n,
        side: 0,
        lastUpdateTime: 1_700_000_000n,
        vpiAccrued: -40_000_000n,
      }),
    })

    const { result } = renderHook(() => usePerpsAccount(98_000_000n))

    expect(result.current.position?.vpiAccrued).toBe(-40_000_000n)
  })

  it('retains the last valid position across a transient getPosition subcall failure', () => {
    const { result, rerender } = renderHook(() => usePerpsAccount(98_000_000n))

    expect(result.current.position?.size).toBe(2_000_000_000_000_000_000_000n)

    act(() => {
      mocks.primaryData = primaryData({
        positionResult: success({
          exists: true,
          side: 0,
          size: 1_250_000_000_000_000_000_000n,
          entryPrice: 97_500_000n,
          marginAssets: 250_000_000n,
          unrealizedPnlAssets: 15_000_000n,
          maintenanceMarginAssets: 62_500_000n,
          liquidatable: false,
        }),
      })
      rerender()
    })

    expect(result.current.position?.size).toBe(1_250_000_000_000_000_000_000n)
    const reducedPositionNotional = result.current.display.positionNotional

    act(() => {
      mocks.primaryData = primaryData({
        positionResult: failure('getPosition temporarily failed'),
      })
      rerender()
    })

    expect(result.current.hasOpenPosition).toBe(true)
    expect(result.current.position).toEqual(expect.objectContaining({
      exists: true,
      size: 1_250_000_000_000_000_000_000n,
      marginAssets: 250_000_000n,
    }))
    expect(result.current.display.positionNotional).toBe(reducedPositionNotional)
  })

  it('does not retain an old position when the account view confirms it is closed', () => {
    const { result, rerender } = renderHook(() => usePerpsAccount(98_000_000n))

    expect(result.current.position?.exists).toBe(true)

    act(() => {
      mocks.primaryData = primaryData({
        hasOpenPosition: false,
        positionResult: failure('getPosition temporarily failed'),
      })
      rerender()
    })

    expect(result.current.hasOpenPosition).toBe(false)
    expect(result.current.position).toBeUndefined()
  })
  it.each([[0, 102_397_603n], [1, 97_597_597n]])('uses canonical price collateral for side %s', (side, price) => {
    mocks.primaryData = riskData(Number(side))
    mocks.immutableData = [success(200_000_000n)]
    const { result } = renderHook(() => usePerpsAccount(150_000_000n))
    expect(result.current.position?.liquidationThreshold).toEqual({ status: 'boundary', price })
    expect(result.current.position?.estimatedNotionalAssets).toBe(10_000_000_000n)
    expect(result.current.position?.displayDxyPrice).toBe(100_000_000n)
    expect(result.current.positionEquityAssets).toBe(250_000_000n)
    expect(result.current.settlementBalanceAssets).toBe(1_000_000_000n)
    expect(result.current.snapshotStatus).toBe('ready')
  })

  it('reduces price backing for carry even with abundant free funds and backed VPI', () => {
    mocks.primaryData = riskData()
    mocks.immutableData = [success(200_000_000n)]
    mocks.primaryData[7] = success({ settlementBalanceAssets: 2_000_000_000n, freeSettlementAssets: 1_750_000_000n,
      traderClaimBalanceAssets: 0n, netEquityAssets: 230_000_000n })
    mocks.primaryData[12] = success(20_000_000n)
    mocks.primaryData[9] = success({ side: 0n, vpiAccrued: -10_000_000n })
    mocks.primaryData[17] = success(10_000_000n)
    const { result } = renderHook(() => usePerpsAccount())
    expect(result.current.position?.liquidationPrice).toBe(102_197_803n)
    expect(result.current.position?.uncoveredCarryAssets).toBe(0n)
    expect(result.current.position?.vpiReserveUnderfunded).toBe(false)
  })

  it('preserves signed equity and reports non-price liquidation reasons separately', () => {
    mocks.primaryData = riskData()
    mocks.immutableData = [success(200_000_000n)]
    mocks.primaryData[7] = success({ settlementBalanceAssets: 250_000_000n, freeSettlementAssets: 0n,
      traderClaimBalanceAssets: 0n, netEquityAssets: -5n })
    mocks.primaryData[0] = success({ hasOpenPosition: true, equityAssets: 0n, liquidatable: true })
    mocks.primaryData[12] = success(250_000_007n)
    mocks.primaryData[9] = success({ side: 0n, vpiAccrued: -10n })
    const { result } = renderHook(() => usePerpsAccount())
    expect(result.current.positionEquityAssets).toBe(-5n)
    expect(result.current.liquidatable).toBe(true)
    expect(result.current.position?.uncoveredCarryAssets).toBe(7n)
    expect(result.current.position?.vpiReserveUnderfunded).toBe(true)
  })

  it('applies released protected top-ups before reporting uncovered carry', () => {
    mocks.primaryData = riskData()
    mocks.immutableData = [success(200_000_000n)]
    mocks.primaryData[7] = success({ settlementBalanceAssets: 250_000_000n, freeSettlementAssets: 0n,
      traderClaimBalanceAssets: 0n, netEquityAssets: 100_000_000n })
    mocks.primaryData[12] = success(250_000_007n)
    mocks.primaryData[18] = success([0n, 5n])
    const { result } = renderHook(() => usePerpsAccount())
    expect(result.current.position?.uncoveredCarryAssets).toBe(2n)
  })

  it('exposes only free USDG remaining after carry consumes position margin', () => {
    mocks.primaryData = riskData()
    mocks.primaryData[12] = success(250_000_001n)
    const { result } = renderHook(() => usePerpsAccount())
    expect(result.current.freeSettlementAssets).toBe(750_000_000n)
    expect(result.current.carryProjection).toEqual({ positionMarginAssets: 0n, freeSettlementAssets: 749_999_999n, uncoveredCarryAssets: 0n })
  })

  it.each([1, 7, 12])('withholds funding projection when required position, balance or carry read %i fails', index => {
    mocks.primaryData = riskData()
    const { result, rerender } = renderHook(() => usePerpsAccount())
    expect(result.current.carryProjection?.freeSettlementAssets).toBe(750_000_000n)
    mocks.primaryData = [...mocks.primaryData]
    mocks.primaryData[index] = failure('temporarily unavailable')
    rerender()
    expect(result.current.carryProjection).toBeUndefined()
  })

  it.each([0, 1, 7, 8, 9, 11, 12, 13, 14, 15, 16, 17, 18])('does not present missing read %i as no liquidation risk', index => {
    mocks.primaryData = riskData()
    mocks.immutableData = [success(200_000_000n)]
    const { result, rerender } = renderHook(() => usePerpsAccount())
    expect(result.current.position?.liquidationPrice).toBeDefined()
    mocks.primaryData = [...mocks.primaryData]
    mocks.primaryData[index] = failure('temporarily unavailable')
    rerender()
    expect(result.current.snapshotStatus).toBe('unavailable')
    expect(result.current.position?.liquidationThreshold).toEqual({ status: 'unavailable' })
    expect(result.current.position?.liquidationPrice).toBeUndefined()
  })

  it('treats a missing engine mark sentinel as unavailable, without excluding zero price boundaries', () => {
    mocks.primaryData = riskData()
    mocks.immutableData = [success(200_000_000n)]
    mocks.primaryData[16] = success(0n)
    const { result } = renderHook(() => usePerpsAccount())
    expect(result.current.snapshotStatus).toBe('unavailable')
    expect(result.current.position?.liquidationThreshold).toEqual({ status: 'unavailable' })
    expect(result.current.positionEquityAssets).toBeUndefined()
  })

  it.each(['invalidated', 'failed'] as const)('hides cached thresholds during %s refreshes and restores them after success', state => {
    mocks.primaryData = riskData()
    mocks.immutableData = [success(200_000_000n)]
    const { result, rerender } = renderHook(() => usePerpsAccount())
    if (state === 'invalidated') mocks.invalidated = true
    else mocks.dynamicError = new Error('RPC unavailable')
    rerender()
    expect(result.current.position?.liquidationPrice).toBeUndefined()
    expect(result.current.position?.riskStatus).toBe('unavailable')
    expect(result.current.display.availableToTrade).toBe('--')
    expect(result.current.carryProjection).toBeUndefined()
    mocks.invalidated = false
    mocks.dynamicError = undefined
    rerender()
    expect(result.current.position?.liquidationPrice).toBe(102_397_603n)
    expect(result.current.carryProjection?.freeSettlementAssets).toBe(750_000_000n)
  })

  it('uses current FAD risk parameters despite stale cached configuration', () => {
    mocks.primaryData = riskData()
    mocks.immutableData = [success(200_000_000n)]
    mocks.primaryData[8] = success(true)
    mocks.riskParamsData = [success({ maintMarginBps: 999n, fadMarginBps: 999n })]
    const { result } = renderHook(() => usePerpsAccount())
    // Fresh dynamic fadMarginBps is 200 bps (2.00%), giving 100.490197 vs maintenance 102.397603 and stale 999 bps < 100.
    expect(result.current.position?.liquidationPrice).toBe(100_490_197n)
  })

  it('does not retain another account’s cached position', () => {
    mocks.primaryData = riskData()
    mocks.immutableData = [success(200_000_000n)]
    const { result, rerender } = renderHook(() => usePerpsAccount())
    mocks.account = '0x2222222222222222222222222222222222222222'
    mocks.primaryData = []
    rerender()
    expect(result.current.position).toBeUndefined()
  })

})
