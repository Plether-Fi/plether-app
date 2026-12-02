import { fireEvent, render, screen, waitFor } from '@testing-library/react'
import { beforeEach, describe, expect, it, vi } from 'vitest'
import { reportedTransactionError } from '../../analytics/transactionErrors'

vi.mock('../../hooks/usePerpsOpenMargin', () => ({
  usePerpsOpenMargin: () => ({ preview: undefined, error: undefined, isPending: false }),
}))

vi.mock('../../hooks/usePerpsMaxOpenQuote', () => ({
  usePerpsMaxOpenQuote: () => ({ quote: undefined, marginDelta: undefined, isPending: false, isFetching: false }),
}))

vi.mock('../../perps-aa', async (importOriginal) => {
  const actual = await importOriginal<typeof import('../../perps-aa')>()
  const address = '0x5a71a4094Ec81165Ada48AA4c27dA48ec27E0d6B'
  return {
    ...actual,
    usePerpsIdentity: () => ({
      status: 'ready',
      ownerAddress: address,
      accountAddress: address,
      chainId: 421614,
      isAaManifestConfigured: false,
      sponsorshipEnabled: false,
      manifest: null,
      identity: null,
      proposedIdentity: null,
      changedIdentityFields: [],
      error: null,
      confirmIdentityAfterContinuityCheck: () => false,
      reloadIdentity: () => undefined,
    }),
  }
})
import { PerpsTradeTicket } from '../PerpsTradeTicket'

let mockIsConnected = true
let mockChainId = 421614
let mockKernelOperationPending = false

vi.mock('../../perps-aa/useKernelAttempts', () => ({
  useKernelAttempts: () => ({
    attempts: mockKernelOperationPending ? [{ id: 'pending-op' }] : [],
  }),
}))

vi.mock('../../perps-aa/kernelOperationJournal', () => ({
  kernelAttemptBlocksFollowUp: () => mockKernelOperationPending,
}))

const analyticsMocks = vi.hoisted(() => ({
  trackPerpsButtonClicked: vi.fn(),
  trackPerpsMarginLifecycle: vi.fn(),
  trackPerpsModalClosed: vi.fn(),
  trackPerpsModalOpened: vi.fn(),
  trackPerpsOrderLifecycle: vi.fn(),
  trackPerpsValidationBlocked: vi.fn(),
  trackPerpsValidationState: vi.fn(),
}))

const tradingMocks = vi.hoisted(() => ({
  prepareOrder: vi.fn(),
  commitOrder: vi.fn(),
  cleanupExpiredOrder: vi.fn(),
  depositMargin: vi.fn(),
  executeOrder: vi.fn(),
  switchToArbitrumSepolia: vi.fn(),
  waitForPerpsOrderTerminal: vi.fn(),
  withdrawMargin: vi.fn(),
}))

vi.mock('../../wallet/useWalletActions', () => ({
  useWalletActions: () => ({ connect: vi.fn(), ready: true, configured: true }),
}))

vi.mock('wagmi', () => ({
  http: vi.fn(() => ({})),
  useAccount: () => ({
    address: '0x5a71a4094Ec81165Ada48AA4c27dA48ec27E0d6B',
    isConnected: mockIsConnected,
  }),
  useChainId: () => mockChainId,
  useReadContracts: () => ({
    data: [{
      status: 'success',
      result: {
        valid: true,
        invalidReason: 0,
        failureCategory: 0,
        executionPrice: 99_000_000n,
        sizeDelta: 100_000_000n,
        notionalAssets: 100_000_000n,
        marginDeltaAssets: 20_000_000n,
        vpiAssets: 0n,
        executionFeeAssets: 40_000n,
        initialMarginRequirementAssets: 20_000_000n,
        maintenanceMarginAssets: 5_000_000n,
        postSize: 100_000_000n,
        postMarginAssets: 20_000_000n,
        postEntryPrice: 99_000_000n,
        postVpiAccrued: 0n,
        postUnrealizedPnlAssets: 0n,
        postEquityAssets: 20_000_000n,
        postHealthBps: 4000n,
        postLiquidatable: false,
        hasLiquidationPrice: true,
        liquidationPrice: 94_000_000n,
      },
    }],
    isFetching: false,
    isLoading: false,
  }),
}))

vi.mock('../../hooks', () => ({
  usePerpsTrading: () => ({
    prepareOrder: tradingMocks.prepareOrder,
    cleanupExpiredOrder: tradingMocks.cleanupExpiredOrder,
    commitOrder: tradingMocks.commitOrder,
    depositMargin: tradingMocks.depositMargin,
    executeOrder: tradingMocks.executeOrder,
    withdrawMargin: tradingMocks.withdrawMargin,
  }),
  useSwitchToArbitrumSepolia: () => ({
    switchToArbitrumSepolia: tradingMocks.switchToArbitrumSepolia,
    switchError: null,
  }),
  waitForPerpsOrderTerminal: tradingMocks.waitForPerpsOrderTerminal,
}))

vi.mock('../../analytics/perps', async (importOriginal) => {
  const actual = await importOriginal<typeof import('../../analytics/perps')>()
  return {
    ...actual,
    perpsSizeBucket: () => '100_999',
    trackPerpsButtonClicked: analyticsMocks.trackPerpsButtonClicked,
    trackPerpsMarginLifecycle: analyticsMocks.trackPerpsMarginLifecycle,
    trackPerpsModalClosed: analyticsMocks.trackPerpsModalClosed,
    trackPerpsModalOpened: analyticsMocks.trackPerpsModalOpened,
    trackPerpsOrderLifecycle: analyticsMocks.trackPerpsOrderLifecycle,
    trackPerpsValidationBlocked: analyticsMocks.trackPerpsValidationBlocked,
    trackPerpsValidationState: analyticsMocks.trackPerpsValidationState,
  }
})

function renderTicket(overrides: Partial<Parameters<typeof PerpsTradeTicket>[0]> = {}) {
  return render(
    <PerpsTradeTicket
      initialOrderQuantity="200"
      oraclePriceRaw={99_000_000n}
      oraclePublishTime={1_700_000_000}
      availableToTradeRaw={1_000_000_000n}
      marginAllowanceAssets={1_000_000_000n}
      marketPhase="open"
      {...overrides}
    />
  )
}

function expectSafeTicketProperties(properties: Record<string, unknown>, extraKeys: string[] = []) {
  const allowedKeys = new Set([
    'surface', 'market_phase', 'lifecycle_state', 'direction', 'reduce_only',
    'connected_state', 'chain_state', 'size_bucket', ...extraKeys,
  ])
  expect(Object.keys(properties).filter((key) => !allowedKeys.has(key))).toEqual([])
}

describe('Perps analytics', () => {
  beforeEach(() => {
    mockIsConnected = true
    mockChainId = 421614
    mockKernelOperationPending = false
    Object.values(analyticsMocks).forEach((mock) => { mock.mockReset() })
    Object.values(tradingMocks).forEach((mock) => { mock.mockReset() })
    tradingMocks.prepareOrder.mockResolvedValue({
      account: '0x5a71a4094Ec81165Ada48AA4c27dA48ec27E0d6B',
      manifestVersion: 'perps-aa-arbitrum-sepolia-v2',
      orderRouter: '0x1111111111111111111111111111111111111111',
      orderLifecycleBook: '0x2222222222222222222222222222222222222222',
      request: {
        clientOrderId: `0x${'12'.repeat(32)}`,
        side: 0,
        sizeDelta: 100_000_000n,
        marginDelta: 20_000_000n,
        targetPrice: 99_099_000n,
        isClose: false,
        bounds: {
          submitBy: BigInt(Math.floor(Date.now() / 1_000) + 300), executionWindowSeconds: 60,
          allowedExecutionModes: 1,
          expectedConfigHash: `0x${'34'.repeat(32)}`,
          maxExecutionBountyAssets: 10_000n,
          maxExecutionNotionalAssets: 100_000_000n,
          maxGrossAccountDebitAssets: 120_010_000n,
          maxActionChargeAssets: 1_000_000n,
          maxExplicitFeesAssets: 1_000_000n,
          maxPostPositionSize: 100_000_000n,
          minPostSettlementBalanceAssets: 800_000_000n,
          minPostPositionEquityAssets: 20_000_000n,
          maxPostLeverageBps: 50_000,
        },
      },
      executionBountyAssets: 10_000n,
      reviewedBlockNumber: 123n,
      reviewedBlockHash: `0x${'56'.repeat(32)}`,
      reviewedPrice: 99_000_000n,
      protection: {
        submitBy: BigInt(Math.floor(Date.now() / 1_000) + 300), executionWindowSeconds: 60,
        executionMode: 1,
        executionBountyAssets: 10_000n,
      },
    })
  })

  it('tracks review modal opens with safe properties', async () => {
    renderTicket()

    fireEvent.click(screen.getByRole('button', { name: 'Review Long' }))

    expect(analyticsMocks.trackPerpsButtonClicked).toHaveBeenCalledWith('review_trade', expect.objectContaining({
      chain_state: 'correct_chain',
      connected_state: 'connected',
      direction: 'long',
      size_bucket: '100_999',
    }))
    await waitFor(() => {
      expect(analyticsMocks.trackPerpsModalOpened).toHaveBeenCalledWith('trade_review', expect.any(Object))
    })
    for (const [event, properties] of analyticsMocks.trackPerpsModalOpened.mock.calls) {
      if (event === 'trade_review') expectSafeTicketProperties(properties)
    }
    for (const [event, properties] of analyticsMocks.trackPerpsButtonClicked.mock.calls) {
      if (event === 'review_trade') expectSafeTicketProperties(properties)
    }
  })

  it('tracks margin modal and margin lifecycle events', async () => {
    renderTicket()

    fireEvent.click(screen.getByRole('button', { name: 'Deposit' }))

    expect(analyticsMocks.trackPerpsMarginLifecycle).toHaveBeenCalledWith('deposit_opened', expect.objectContaining({
      direction: 'long',
      size_bucket: '100_999',
    }))
    await waitFor(() => {
      expect(analyticsMocks.trackPerpsModalOpened).toHaveBeenCalledWith('deposit_margin', expect.objectContaining({
        chain_state: 'correct_chain',
      }))
    })
  })

  it('tracks commit failures with structured error metadata and without hashes or order ids', async () => {
    const reverted = reportedTransactionError(
      { terminalStatus: 'execution-reverted', transactionHash: `0x${'11'.repeat(32)}` },
      'The contract rejected this transaction. Refresh account state and review the action before trying again.',
      { surface: 'perps', action: 'commit', stage: 'submission' }
    )
    tradingMocks.commitOrder.mockRejectedValue(reverted)
    renderTicket({
      enableLiveTrading: true,
      initialReviewOpen: true,
    })

    await waitFor(() => {
      expect(screen.getByRole('button', { name: 'Confirm Commit' })).toBeEnabled()
    })
    fireEvent.click(screen.getByRole('button', { name: 'Confirm Commit' }))

    await waitFor(() => {
      expect(analyticsMocks.trackPerpsOrderLifecycle).toHaveBeenCalledWith('commit_failed', expect.objectContaining({
        chain_state: 'correct_chain',
        error_category: 'contract_revert',
        error_code: 'CONTRACT_REVERTED',
        support_reference: expect.stringMatching(/^tx-[\da-f-]{36}$/),
      }))
    })
    for (const [event, properties] of analyticsMocks.trackPerpsOrderLifecycle.mock.calls) {
      if (event === 'commit_failed') expectSafeTicketProperties(properties, ['error_category', 'error_code', 'support_reference'])
    }
    expect(JSON.stringify(analyticsMocks.trackPerpsOrderLifecycle.mock.calls)).not.toContain('11'.repeat(32))
  })

  it('tracks passive validation state separately from blocked user actions and deduplicates repeated renders', async () => {
    const { rerender } = renderTicket({
      enableLiveTrading: true,
      oraclePriceRaw: undefined,
    })

    await waitFor(() => {
      expect(analyticsMocks.trackPerpsValidationState).toHaveBeenCalledWith('oracle_unavailable', expect.objectContaining({
        chain_state: 'correct_chain',
      }))
    })
    expect(analyticsMocks.trackPerpsValidationState).toHaveBeenCalledTimes(1)
    expect(analyticsMocks.trackPerpsValidationBlocked).not.toHaveBeenCalled()
    expect(analyticsMocks.trackPerpsValidationState).not.toHaveBeenCalledWith(
      expect.stringContaining('plDXY'),
      expect.anything()
    )

    rerender(
      <PerpsTradeTicket
        enableLiveTrading
        initialOrderQuantity="300"
        oraclePriceRaw={undefined}
        oraclePublishTime={1_700_000_000}
        availableToTradeRaw={1_000_000_000n}
        marginAllowanceAssets={1_000_000_000n}
        marketPhase="open"
      />
    )
    expect(analyticsMocks.trackPerpsValidationState).toHaveBeenCalledTimes(1)
    expect(analyticsMocks.trackPerpsValidationBlocked).not.toHaveBeenCalled()
  })

  it('classifies pending Trading Account operations instead of emitting unknown', async () => {
    mockKernelOperationPending = true
    renderTicket({
      enableLiveTrading: true,
    })

    await waitFor(() => {
      expect(analyticsMocks.trackPerpsValidationState).toHaveBeenCalledWith('trading_account_operation_pending', expect.objectContaining({
        chain_state: 'correct_chain',
      }))
    })
    expect(analyticsMocks.trackPerpsValidationState).not.toHaveBeenCalledWith('unknown', expect.anything())
    expect(analyticsMocks.trackPerpsValidationBlocked).not.toHaveBeenCalled()
  })
})

vi.mock('../../perps-aa/deadlineClock', () => ({ deadlineNow: () => Date.now(), refreshDeadlineClock: async () => ({ now: () => Date.now() }), observeDeadlineResponse: () => {} }))
