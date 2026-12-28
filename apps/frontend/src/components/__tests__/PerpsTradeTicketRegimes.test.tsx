import { act, fireEvent, render, screen, waitFor, within } from '@testing-library/react'
import { beforeEach, describe, expect, it, vi } from 'vitest'
import { entryPoint09Address } from 'viem/account-abstraction'
import { PerpsTradeTicket } from '../PerpsTradeTicket'
import * as bridgeConfigHook from '../../hooks/useBridgeConfig'
import type { BridgeRuntimeConfig } from '../../bridge/types'
import { usePerpsUiStore } from '../../stores/perpsUiStore'
import { DOCS_LINKS } from '../../config/docs'
import type { ReadinessSnapshot } from '../../perps-aa/readiness'
import { observeDeadlineResponse } from '../../perps-aa/deadlineClock'
import { writeGasPaymentPreference } from '../../perps-aa/gasPaymentPreference'
import type { KernelActionQuote } from '../../perps-aa/kernelRuntime'
import { PerpsAaRuntimeContext, type KernelPerpsAaSmartAccountRuntime } from '../../perps-aa/runtimeContext'

const readinessFixture = vi.hoisted(() => ({ snapshot: undefined as ReadinessSnapshot | undefined }))
const depositImports = vi.hoisted(() => ({ bridge: vi.fn(), transfer: vi.fn() }))
vi.mock('../PerpsBridgeDepositTab', () => {
  depositImports.bridge()
  return { PerpsBridgeDepositTab: () => <div>Bridge funding form</div> }
})
vi.mock('../PerpsDepositAddressTab', () => {
  depositImports.transfer()
  return { PerpsDepositAddressTab: () => <div>Transfer funding form</div> }
})

vi.mock('../../perps-aa/readiness', async importOriginal => ({
  ...await importOriginal<typeof import('../../perps-aa/readiness')>(),
  useTradingReadiness: () => readinessFixture.snapshot,
}))

vi.mock('../../hooks/usePerpsOpenMargin', () => ({
  usePerpsOpenMargin: () => ({ preview: undefined, error: undefined, isPending: false }),
}))

vi.mock('../../hooks/usePerpsMaxOpenQuote', () => ({
  usePerpsMaxOpenQuote: () => ({ quote: undefined, marginDelta: undefined, isPending: false, isFetching: false }),
}))

let mockReadContractsData: readonly {
  status: 'failure' | 'success'
  result?: unknown
}[] | undefined

// These presentation tests supply a completed commitment-aware review. The
// engine-lens tuple remains a separate source for instantaneous risk fields.
vi.mock('../../hooks/usePerpsOrderPreparation', async importOriginal => {
  const actual = await importOriginal<typeof import('../../hooks/usePerpsOrderPreparation')>()
  const { prepared } = await import('../../test/fixtures/preparedOrder')
  return { ...actual, usePerpsOrderPreparation: () => {
    const tuple = mockReadContractsData?.[0]?.result as readonly unknown[] | undefined
    const result = prepared()
    result.reviewSummary = {
      requiredMarginAssets: 0n, executionBountyAssets: 200_000n,
      commitmentCarryAssets: 10_000n, requiredFundingAssets: 200_000n, availableFundingAssets: 1_000_000n,
      worstPostLeverageBps: 50_000n, reviewedBlockNumber: 1n, reviewedBlockHash: '0x12', reviewedPrice: 100_000_000n,
      currentAssessment: {
        mode: 1, executionNotionalAssets: 500_000_000n, grossAccountDebitAssets: 200_000n,
        actionChargeAssessedAssets: 0n, actionChargeCollectedAssets: 0n, explicitFeesAssets: 0n,
        preSettlementBalanceAssets: 500_000_000n, postSettlementBalanceAssets: 499_800_000n,
        realizedPnlAssets: 0n, vpiAssets: tuple?.[5] as bigint ?? 0n, carryAssets: 0n,
        executionFeeAssets: 0n, frozenSpreadAssets: tuple?.[21] as bigint ?? 0n,
        preTraderClaimAssets: 0n, postTraderClaimAssets: 0n, postPositionSize: 500n * 10n ** 18n,
        postPositionMarginAssets: 250_000_000n, postPositionEquityAssets: 250_000_000n, postLeverageBps: 50_000n,
      },
    }
    return { matches: true, status: 'ready', result, retry: vi.fn() }
  } }
})

const perpsTradingMocks = vi.hoisted(() => ({
  cleanupExpiredOrder: vi.fn(),
  commitOrder: vi.fn(),
  depositMargin: vi.fn(),
  executeOrder: vi.fn(),
  withdrawMargin: vi.fn(),
}))
const identityFixture = vi.hoisted(() => ({ isAaManifestConfigured: false }))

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
      isAaManifestConfigured: identityFixture.isAaManifestConfigured,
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

vi.mock('../../wallet/useWalletActions', () => ({
  useWalletActions: () => ({ connect: vi.fn(), ready: true, configured: true }),
}))

vi.mock('wagmi', () => ({
  http: vi.fn(() => ({})),
  useAccount: () => ({
    address: '0x5a71a4094Ec81165Ada48AA4c27dA48ec27E0d6B',
    isConnected: true,
  }),
  useChainId: () => 421614,
  useReadContracts: () => ({
    data: mockReadContractsData,
    isFetching: false,
    isLoading: false,
  }),
  useSimulateContract: () => ({
    error: null,
    isFetching: false,
    isLoading: false,
  }),
  useSwitchChain: () => ({
    switchChain: vi.fn(),
  }),
}))

vi.mock('../../hooks', () => ({
  usePerpsTrading: () => perpsTradingMocks,
  useSwitchToArbitrumSepolia: () => ({
    switchToArbitrumSepolia: vi.fn(),
    isSwitching: false,
    switchError: null,
    clearSwitchError: vi.fn(),
  }),
  waitForPerpsOrderTerminal: vi.fn(),
}))

const latestBasket = {
  timestamp: 1_700_000_000,
  basketPrice: '100000000',
  components: [{
    symbol: 'EUR/USD',
    feedSymbol: 'EUR/USD',
    feedId: '0xfeed',
    price: '100000000',
    rawPrice: '100000000',
    confidence: '10000',
    exponent: -8,
    publishTime: 1_700_000_000,
    inverted: false,
    weightBps: 10_000,
    basePrice: '100000000',
  }],
  generatedAt: 1_700_000_001,
  source: 'database' as const,
}

const currentPosition = {
  exists: true,
  side: 0,
  direction: 'long' as const,
  size: 1_000n * 10n ** 18n,
  entryPrice: 100_000_000n,
  marginAssets: 500_000_000n,
  unrealizedPnlAssets: 0n,
  maintenanceMarginAssets: 10_000_000n,
  liquidatable: false,
  estimatedNotionalAssets: 1_000_000_000n,
  entryNotionalAssets: 1_000_000_000n,
  dxyExposureAssets: 1_000_000_000n,
  vpiAccrued: 60_000_000n,
}

function closePreviewTuple({
  vpiDeltaAssets = -1_000_000n,
  frozenSpreadAssets = 0n,
  frozenSpreadPaidAssets = 0n,
  frozenSpreadWaivedAssets = 0n,
}: {
  vpiDeltaAssets?: bigint
  frozenSpreadAssets?: bigint
  frozenSpreadPaidAssets?: bigint
  frozenSpreadWaivedAssets?: bigint
} = {}) {
  return [
    true,
    0,
    100_000_000n,
    500n * 10n ** 18n,
    0n,
    vpiDeltaAssets,
    0n,
    40_000n,
    0n,
    0n,
    0n,
    0n,
    0n,
    0n,
    0n,
    500n * 10n ** 18n,
    250_000_000n,
    false,
    false,
    1_000_000_000n,
    500_000_000n,
    frozenSpreadAssets,
    frozenSpreadPaidAssets,
    frozenSpreadWaivedAssets,
  ] as const
}

function closeTicket({
  enableLiveTrading = true,
  lifecycleState = 'preview',
  marketPhase,
  oraclePriceRaw = 100_000_000n,
  oracleFrozen,
  finalVpiAssets,
  positionVpiAccrued = 60_000_000n,
  showCurrentPosition = true,
  size = '500',
  isFullClose = true,
}: {
  enableLiveTrading?: boolean
  lifecycleState?: 'executed' | 'preview'
  marketPhase: 'close-only' | 'open'
  oraclePriceRaw?: bigint
  oracleFrozen: boolean
  finalVpiAssets?: bigint
  positionVpiAccrued?: bigint
  showCurrentPosition?: boolean
  size?: string
  isFullClose?: boolean
}) {
  return (
    <PerpsTradeTicket
      enableLiveTrading={enableLiveTrading}
      initialReviewOpen
      initialLifecycleState={lifecycleState}
      initialDirection="short"
      initialReduceOnly
      initialOrderQuantity={size}
      initialOrderId={42n}
      initialCommittedSizeDelta={500n * 10n ** 18n}
      initialCommittedDirection={lifecycleState === 'executed' ? 'long' : undefined}
      initialCommittedIsFullClose={lifecycleState === 'executed' ? isFullClose : undefined}
      initialCommittedPositionVpiAccrued={
        lifecycleState === 'executed' ? positionVpiAccrued : undefined
      }
      initialFinalExecutionPrice={
        lifecycleState === 'executed' ? 100_000_000n : undefined
      }
      initialFinalExecutionOraclePrice={
        lifecycleState === 'executed' ? oraclePriceRaw : undefined
      }
      initialFinalExecutionOracleFrozen={
        lifecycleState === 'executed' ? oracleFrozen : undefined
      }
      initialFinalExecutionEconomicsVersion={
        lifecycleState === 'executed' ? 1 : undefined
      }
      initialFinalVpiAssets={
        lifecycleState === 'executed' ? finalVpiAssets : undefined
      }
      oraclePriceRaw={oraclePriceRaw}
      oraclePriceDisplay="1.0000"
      latestBasket={latestBasket}
      adverseConfidenceMultiplierBps="10000"
      oracleFrozen={oracleFrozen}
      availableToTradeRaw={1_000_000_000n}
      currentPosition={showCurrentPosition
        ? { ...currentPosition, vpiAccrued: positionVpiAccrued }
        : undefined}
      marketPhase={marketPhase}
    />
  )
}

function renderCloseTicket(
  input: Parameters<typeof closeTicket>[0]
) {
  return render(closeTicket(input))
}

function commitPreviewQueries() {
  const preview = screen.getByText('Commit Preview').parentElement
  expect(preview).not.toBeNull()
  return within(preview!)
}

describe('perps ticket oracle regime matrix', () => {
  it('keeps new-order TP/SL optional and preserves inputs while toggled off', () => {
    render(<PerpsTradeTicket currentPositionAmount="0" oraclePriceRaw={100_000_000n} protectionCapPrice={200_000_000n}
      protectionConfiguration={{ enabled: true, triggerBountyAssets: 200_000n, executionBountyAssets: 200_000n }} />)
    expect(screen.queryByLabelText('Take profit (USDG)')).not.toBeInTheDocument()
    const toggle = screen.getByRole('checkbox', { name: 'Take profit / stop loss' })
    fireEvent.click(toggle)
    fireEvent.change(screen.getByLabelText('Take profit (USDG)'), { target: { value: '1.1' } })
    fireEvent.click(toggle)
    expect(screen.queryByLabelText('Take profit (USDG)')).not.toBeInTheDocument()
    fireEvent.click(toggle)
    expect(screen.getByLabelText('Take profit (USDG)')).toHaveValue('1.1')
    expect(screen.getByLabelText('Take profit (USDG)')).toHaveAttribute('aria-invalid', 'false')
  })

  it('keeps attached TP/SL visible but disabled on an existing position', () => {
    render(<PerpsTradeTicket currentPosition={currentPosition} protectionCapPrice={200_000_000n} protectionConfiguration={{ enabled: true }} />)
    const toggle = screen.getByRole('checkbox', { name: 'Take profit / stop loss' })
    expect(toggle).toBeDisabled()
    expect(toggle.closest('label')).toHaveClass('opacity-50', 'cursor-not-allowed')
    expect(screen.queryByText('Manage protection for your existing position in the TP/SL tab.')).not.toBeInTheDocument()
    fireEvent.focus(screen.getByRole('button', { name: 'Take profit / stop loss unavailable info' }))
    expect(screen.getByRole('tooltip')).toHaveTextContent('Manage protection for your existing position in the TP/SL tab.')
  })

  it('disables attached TP/SL when active protection loads', () => {
    vi.useFakeTimers()
    try {
      render(<PerpsTradeTicket activePositionProtectionId={42n} protectionConfiguration={{ enabled: true }} />)
      const toggle = screen.getByRole('checkbox', { name: 'Take profit / stop loss' })
      expect(toggle).toBeDisabled()
      expect(screen.queryByText('Manage your active protection in the TP/SL tab.')).not.toBeInTheDocument()
      fireEvent.mouseEnter(screen.getByRole('button', { name: 'Take profit / stop loss unavailable info' }).parentElement!)
      act(() => {
        vi.advanceTimersByTime(300)
      })
      expect(screen.getByRole('tooltip')).toHaveTextContent('Manage your active protection in the TP/SL tab.')
    } finally {
      vi.useRealTimers()
    }
  })

  it('hides TP/SL only while reduce only is selected and preserves the draft', () => {
    render(<PerpsTradeTicket oraclePriceRaw={100_000_000n} protectionCapPrice={200_000_000n} protectionConfiguration={{ enabled: true }} />)
    fireEvent.click(screen.getByRole('checkbox', { name: 'Take profit / stop loss' }))
    fireEvent.change(screen.getByLabelText('Take profit (USDG)'), { target: { value: '1.1' } })
    fireEvent.click(screen.getByRole('checkbox', { name: 'Reduce only' }))
    expect(screen.queryByRole('checkbox', { name: 'Take profit / stop loss' })).not.toBeInTheDocument()
    expect(screen.queryByLabelText('Take profit (USDG)')).not.toBeInTheDocument()
    fireEvent.click(screen.getByRole('checkbox', { name: 'Reduce only' }))
    expect(screen.getByRole('checkbox', { name: 'Take profit / stop loss' })).toBeChecked()
    expect(screen.getByLabelText('Take profit (USDG)')).toHaveValue('1.1')
  })

  it('restores the disabled checkbox when reduce only is cleared on an existing position', () => {
    render(<PerpsTradeTicket currentPosition={currentPosition} initialReduceOnly protectionConfiguration={{ enabled: true }} />)
    expect(screen.queryByRole('checkbox', { name: 'Take profit / stop loss' })).not.toBeInTheDocument()
    fireEvent.click(screen.getByRole('checkbox', { name: 'Reduce only' }))
    expect(screen.getByRole('checkbox', { name: 'Take profit / stop loss' })).toBeDisabled()
  })

  it('keeps the checkbox stable when a position loads and hides stale attachment inputs', () => {
    const props = { oraclePriceRaw: 100_000_000n, protectionCapPrice: 200_000_000n, protectionConfiguration: { enabled: true } }
    const view = render(<PerpsTradeTicket {...props} />)
    const toggle = screen.getByRole('checkbox', { name: 'Take profit / stop loss' })
    fireEvent.click(toggle)
    fireEvent.change(screen.getByLabelText('Take profit (USDG)'), { target: { value: '1.1' } })
    view.rerender(<PerpsTradeTicket {...props} currentPosition={currentPosition} />)
    expect(screen.getByRole('checkbox', { name: 'Take profit / stop loss' })).toBe(toggle)
    expect(toggle).toBeDisabled()
    expect(toggle).not.toBeChecked()
    expect(screen.queryByLabelText('Take profit (USDG)')).not.toBeInTheDocument()
    view.rerender(<PerpsTradeTicket {...props} />)
    expect(toggle).toBeEnabled()
    expect(screen.getByLabelText('Take profit (USDG)')).toHaveValue('1.1')
  })

  beforeEach(() => {
    readinessFixture.snapshot = undefined
    identityFixture.isAaManifestConfigured = false
    usePerpsUiStore.setState({ activityRequest: null })
    mockReadContractsData = [{
      status: 'success',
      result: closePreviewTuple(),
    }]
  })

  it('waits for the default deposit method and only imports each form when selected', async () => {
    const config = vi.spyOn(bridgeConfigHook, 'useBridgeConfig').mockReturnValue({
      buildEnabled: true, isEnabled: false, isLoading: true, config: undefined,
    })
    try {
      const ticket = () => <PerpsTradeTicket enableLiveTrading autoDepositOnConnect settlementBalanceAssetsRaw={0n} />
      const view = render(ticket())
      expect(screen.queryByRole('dialog')).not.toBeInTheDocument()
      expect(depositImports.bridge).not.toHaveBeenCalled()
      expect(depositImports.transfer).not.toHaveBeenCalled()

      config.mockReturnValue({
        buildEnabled: true, isEnabled: true, isLoading: false,
        config: { enabled: true, depositAddressEnabled: true } as BridgeRuntimeConfig,
      })
      view.rerender(ticket())
      expect(await screen.findByText('Bridge funding form')).toBeInTheDocument()
      expect(depositImports.bridge).toHaveBeenCalledTimes(1)
      expect(depositImports.transfer).not.toHaveBeenCalled()

      fireEvent.click(screen.getByRole('tab', { name: 'Transfer / CEX' }))
      expect(await screen.findByText('Transfer funding form')).toBeInTheDocument()
      expect(depositImports.transfer).toHaveBeenCalledTimes(1)
      expect(screen.queryByText('Bridge funding form')).not.toBeInTheDocument()
    } finally {
      config.mockRestore()
    }
  })

  it('shows a pause before entering an amount and disables review and deposit, then clears it on recovery', () => {
    identityFixture.isAaManifestConfigured = true
    const checks = [{ component: 'sponsorship', status: 'blocked' as const, reason: 'PAYMASTER_PAUSED' }]
    readinessFixture.snapshot = {
      version: 1, enforcementEnabled: false, observedAt: Date.now(), expiresAt: Date.now() + 15_000,
      actions: { open: checks, close: checks, deposit: checks, protection: checks },
    }
    const view = render(<PerpsTradeTicket enableLiveTrading />)
    expect(screen.getByText(/Gas sponsorship is temporarily paused/)).toBeInTheDocument()
    expect(screen.getByRole('button', { name: 'Review Long' })).toBeDisabled()
    fireEvent.click(screen.getByRole('button', { name: 'Deposit' }))
    const dialog = screen.getByRole('dialog')
    expect(within(dialog).getByText(/Gas sponsorship is temporarily paused/)).toBeInTheDocument()
    expect(within(dialog).getByRole('button', { name: 'Deposit' })).toBeDisabled()
    readinessFixture.snapshot = undefined
    view.rerender(<PerpsTradeTicket enableLiveTrading />)
    expect(screen.queryByText(/Gas sponsorship is temporarily paused/)).not.toBeInTheDocument()
    expect(perpsTradingMocks.depositMargin).not.toHaveBeenCalled()
  })

  function kernelRuntime(paysEthFromWallet = false): KernelPerpsAaSmartAccountRuntime {
    const ownerAddress = '0x5a71a4094Ec81165Ada48AA4c27dA48ec27E0d6B'
    const scope: KernelPerpsAaSmartAccountRuntime['kernel']['scope'] = {
      deployment: 'kernel-test', chainId: 421614, entryPoint: entryPoint09Address, sender: ownerAddress,
    }
    return {
      chainId: scope.chainId, ownerAddress, factoryAddress: ownerAddress, accountVersion: 'kernel-v4-uups', accountIndex: '0',
      smartAccount: { accountAddress: scope.sender, entryPoint: scope.entryPoint },
      gasPayment: { scope: { ...scope, ownerAddress }, paysEthFromWallet, readiness: { sponsored: true, eth: true } },
      kernel: { scope, verifyAccount: vi.fn(), quoteAction: vi.fn(), execute: vi.fn(), quoteCancellation: vi.fn(), signPrepared: vi.fn() },
    }
  }

  it('submits Deposit and Withdraw Margin in one click without Gas settings or Continue to wallet', async () => {
    identityFixture.isAaManifestConfigured = true
    const runtime = kernelRuntime()
    const now = Date.now()
    observeDeadlineResponse(new Response(null, { headers: { Date: new Date(now).toUTCString() } }), performance.now())
    const quote: KernelActionQuote = { mode: 'sponsored', maxNetworkGasWei: 15n, expiresAt: Math.floor(now / 1_000) + 60 }
    const continueToWallet = vi.fn()
    perpsTradingMocks.depositMargin.mockImplementationOnce(async (
      amount, _allowance, _source, approve: (quote: KernelActionQuote) => Promise<void>,
    ) => {
      await approve(quote)
      continueToWallet('deposit', amount)
    })
    perpsTradingMocks.withdrawMargin.mockImplementationOnce(async (
      amount, approve: (quote: KernelActionQuote) => Promise<void>,
    ) => {
      await approve(quote)
      continueToWallet('withdraw', amount)
    })
    render(
      <PerpsAaRuntimeContext value={runtime}>
        <PerpsTradeTicket enableLiveTrading walletAssetsRaw={2_000_000n} withdrawableAssetsRaw={2_000_000n} />
      </PerpsAaRuntimeContext>
    )

    fireEvent.click(screen.getByRole('button', { name: 'Deposit' }))
    let dialog = within(screen.getByRole('dialog'))
    expect(dialog.queryByRole('button', { name: 'Gas settings' })).not.toBeInTheDocument()
    fireEvent.change(dialog.getByRole('textbox', { name: 'Amount' }), { target: { value: '1' } })
    expect(dialog.queryByRole('button', { name: 'Review network gas' })).not.toBeInTheDocument()
    fireEvent.click(dialog.getByRole('button', { name: 'Deposit' }))
    await waitFor(() => expect(continueToWallet).toHaveBeenCalledWith('deposit', 1_000_000n))
    expect(screen.queryByRole('button', { name: 'Continue to wallet' })).not.toBeInTheDocument()
    expect(screen.queryByRole('button', { name: 'Cancel gas review' })).not.toBeInTheDocument()
    expect(await dialog.findByText('Margin Account funded')).toBeVisible()
    fireEvent.click(dialog.getByRole('button', { name: 'Start trading' }))

    fireEvent.click(screen.getByRole('button', { name: 'Withdraw' }))
    dialog = within(screen.getByRole('dialog'))
    expect(dialog.queryByRole('button', { name: 'Gas settings' })).not.toBeInTheDocument()
    fireEvent.change(dialog.getByRole('textbox', { name: 'Amount' }), { target: { value: '1' } })
    expect(dialog.queryByRole('button', { name: 'Review network gas' })).not.toBeInTheDocument()
    fireEvent.click(dialog.getByRole('button', { name: 'Withdraw' }))
    await waitFor(() => expect(continueToWallet).toHaveBeenCalledWith('withdraw', 1_000_000n))
    expect(screen.queryByRole('button', { name: 'Continue to wallet' })).not.toBeInTheDocument()
    expect(screen.queryByRole('button', { name: 'Cancel gas review' })).not.toBeInTheDocument()
  })

  it('cancels a one-click Margin deposit without opening the wallet if trading pauses before approval', async () => {
    identityFixture.isAaManifestConfigured = true
    const runtime = kernelRuntime()
    const now = Date.now()
    observeDeadlineResponse(new Response(null, { headers: { Date: new Date(now).toUTCString() } }), performance.now())
    const quote: KernelActionQuote = { mode: 'sponsored', maxNetworkGasWei: 15n, expiresAt: Math.floor(now / 1_000) + 60 }
    const continueToWallet = vi.fn()
    const quoteDeferred = Promise.withResolvers<KernelActionQuote>()
    perpsTradingMocks.depositMargin
      .mockImplementationOnce(async (
        _amount, _allowance, _source, approve: (quote: KernelActionQuote) => Promise<void>,
      ) => {
        await approve(await quoteDeferred.promise)
        continueToWallet()
      })
      .mockImplementationOnce(async (
        _amount, _allowance, _source, approve: (quote: KernelActionQuote) => Promise<void>,
      ) => {
        await approve(quote)
        continueToWallet()
      })
    const ticket = () => (
      <PerpsAaRuntimeContext value={runtime}>
        <PerpsTradeTicket enableLiveTrading walletAssetsRaw={1_000_000n} />
      </PerpsAaRuntimeContext>
    )
    const view = render(ticket())
    fireEvent.click(screen.getByRole('button', { name: 'Deposit' }))
    const dialog = within(screen.getByRole('dialog'))
    fireEvent.change(dialog.getByRole('textbox', { name: 'Amount' }), { target: { value: '1' } })
    fireEvent.click(dialog.getByRole('button', { name: 'Deposit' }))

    const checks = [{ component: 'bundler', status: 'blocked' as const, reason: 'BUNDLER_UNAVAILABLE' }]
    readinessFixture.snapshot = {
      version: 1, enforcementEnabled: true, observedAt: now, expiresAt: now + 15_000,
      actions: { open: checks, close: checks, deposit: checks, protection: checks },
    }
    view.rerender(ticket())
    expect(dialog.getByText('Transaction submission could not be verified.')).toBeVisible()
    await act(async () => {
      quoteDeferred.resolve(quote)
      await Promise.resolve()
    })
    expect(continueToWallet).not.toHaveBeenCalled()
    expect(dialog.getByRole('button', { name: 'Deposit' })).toBeDisabled()

    readinessFixture.snapshot = undefined
    view.rerender(ticket())
    const depositButton = dialog.getByRole('button', { name: 'Deposit' })
    expect(depositButton).toBeEnabled()
    fireEvent.click(depositButton)
    await waitFor(() => expect(continueToWallet).toHaveBeenCalledOnce())
  })

  it('goes directly to wallet approval from Withdraw Margin in Pay from wallet mode', async () => {
    identityFixture.isAaManifestConfigured = true
    const runtime = kernelRuntime(true)
    writeGasPaymentPreference(runtime.gasPayment.scope, 'eth')
    const now = Date.now()
    observeDeadlineResponse(new Response(null, { headers: { Date: new Date(now).toUTCString() } }), performance.now())
    const quote: KernelActionQuote = { mode: 'eth', payer: 'wallet', maxNetworkGasWei: 15n, expiresAt: Math.floor(now / 1_000) + 60 }
    const continueToWallet = vi.fn()
    perpsTradingMocks.withdrawMargin.mockImplementationOnce(async (amount, approve: (quote: KernelActionQuote) => Promise<void>) => {
      await approve(quote)
      continueToWallet(amount)
    })
    render(<PerpsAaRuntimeContext value={runtime}>
      <PerpsTradeTicket enableLiveTrading withdrawableAssetsRaw={2_000_000n} />
    </PerpsAaRuntimeContext>)
    fireEvent.click(screen.getByRole('button', { name: 'Withdraw' }))
    const dialog = within(screen.getByRole('dialog'))
    fireEvent.change(dialog.getByRole('textbox', { name: 'Amount' }), { target: { value: '1' } })
    fireEvent.click(dialog.getByRole('button', { name: 'Withdraw' }))

    await waitFor(() => expect(continueToWallet).toHaveBeenCalledExactlyOnceWith(1_000_000n))
    expect(dialog.queryByRole('button', { name: 'Continue to wallet' })).not.toBeInTheDocument()
    act(() => { writeGasPaymentPreference(runtime.gasPayment.scope, 'sponsored') })
  })

  it('shows order quantity instead of contract notional in the commit preview', () => {
    renderCloseTicket({
      marketPhase: 'open',
      oracleFrozen: false,
    })

    const preview = commitPreviewQueries()
    const orderQuantity = preview.getByText('Order quantity')
    const exposure = preview.getByText('Order exposure')
    expect(orderQuantity).toBeInTheDocument()
    expect(orderQuantity.compareDocumentPosition(exposure) & Node.DOCUMENT_POSITION_FOLLOWING).toBeTruthy()
    const orderQuantityRow = orderQuantity.parentElement?.parentElement
    expect(orderQuantityRow).not.toBeNull()
    expect(within(orderQuantityRow!).getByText('500')).toBeInTheDocument()
    expect(within(orderQuantityRow!).getByText('PLXY')).toBeInTheDocument()
    expect(preview.queryByText('Contract notional')).not.toBeInTheDocument()
  })

  it.each([
    ['live', 'open'],
    ['FAD-only', 'close-only'],
  ] as const)('retains adverse confidence for a %s close', (_regime, marketPhase) => {
    renderCloseTicket({
      marketPhase,
      oracleFrozen: false,
    })

    const preview = commitPreviewQueries()
    expect(preview.getByText('~0.0100%')).toBeInTheDocument()
    expect(preview.getByText('0.25%')).toBeInTheDocument()
    expect(preview.queryByText('Waived')).not.toBeInTheDocument()
    expect(preview.queryByText('Estimated frozen close spread')).not.toBeInTheDocument()

    const oracleConfidenceLabel = preview.getByText('Adverse oracle confidence spread')
    expect(oracleConfidenceLabel).toHaveClass('overflow-hidden', 'text-ellipsis', 'whitespace-nowrap')
    expect(oracleConfidenceLabel).toHaveAttribute('title', 'Adverse oracle confidence spread')

    fireEvent.focus(preview.getByLabelText('Adverse oracle confidence spread info'))
    expect(screen.getByRole('tooltip')).toHaveTextContent(
      'It applies to opens and to close/reduce execution in live and FAD-only regimes.'
    )
    expect(screen.getByRole('link', { name: `Read: ${DOCS_LINKS.oracleConfidence.title}` }))
      .toHaveAttribute('href', DOCS_LINKS.oracleConfidence.href)
  })

  it.each([
    {
      caseName: 'net-paid balance',
      positionVpiAccrued: 60_000_000n,
      positionBalance: 'Net paid 60.0 USDG',
    },
    {
      caseName: 'existing provisional credit',
      positionVpiAccrued: -40_000_000n,
      positionBalance: 'Provisional credit 40.0 USDG',
    },
  ])('shows the position VPI balance for a $caseName', ({
    positionVpiAccrued,
    positionBalance,
  }) => {
    renderCloseTicket({
      marketPhase: 'open',
      oracleFrozen: false,
      positionVpiAccrued,
    })

    const preview = commitPreviewQueries()
    expect(preview.getByLabelText(positionBalance)).toBeInTheDocument()
    expect(preview.queryByText('VPI allocated to reduction')).not.toBeInTheDocument()
    expect(preview.queryByText('Maximum eligible VPI credit')).not.toBeInTheDocument()

    const positionVpiLabel = preview.getByText('Position VPI balance')
    const positionVpiRow = positionVpiLabel.closest('div')
    expect(positionVpiRow).toHaveClass('flex-nowrap')
    expect(positionVpiLabel).toHaveClass('overflow-hidden', 'text-ellipsis', 'whitespace-nowrap')
    expect(positionVpiLabel).toHaveAttribute('title', 'Position VPI balance')
    expect(positionVpiRow?.querySelector('dd')).toHaveClass('whitespace-nowrap')

    const positionVpiInfo = preview.getByLabelText('Position VPI balance info')
    fireEvent.focus(positionVpiInfo)
    expect(screen.getByRole('tooltip')).toHaveTextContent(
      'A provisional credit has already been added to your USDG balance, remains excluded from risk equity'
    )
  })

  it.each([
    ['charge', 1_250_000n, 'Pay 1.3 USDG'],
    ['credit', -1_250_000n, 'Credit 1.3 USDG'],
    ['zero adjustment', 0n, 'No VPI'],
  ] as const)('shows an estimated close VPI %s as an account action', (_case, vpiDeltaAssets, expected) => {
    mockReadContractsData = [{
      status: 'success',
      result: closePreviewTuple({ vpiDeltaAssets }),
    }]

    renderCloseTicket({
      marketPhase: 'open',
      oracleFrozen: false,
    })

    expect(screen.getAllByText('VPI')).toHaveLength(2)
    const preview = commitPreviewQueries()
    const vpiRow = preview.getByText('VPI').closest('div')
    if (vpiDeltaAssets === 0n) {
      expect(vpiRow?.querySelector('dd')).toHaveTextContent(expected)
    } else {
      expect(within(vpiRow!).getByLabelText(expected)).toBeInTheDocument()
    }

    fireEvent.focus(preview.getByLabelText('VPI info'))
    expect(screen.getByRole('tooltip')).toHaveTextContent(
      'positive VPI is paid from the Margin Account and negative VPI is credited to the Margin Account in USDG'
    )
    expect(screen.getByRole('tooltip')).toHaveTextContent(
      'not sent directly to the owner wallet'
    )
  })

  it('keeps close intent after a full-close refresh removes the live position', () => {
    const input = {
      enableLiveTrading: false,
      marketPhase: 'open' as const,
      oracleFrozen: false,
      size: '1000',
    }
    const { rerender } = renderCloseTicket(input)

    fireEvent.click(screen.getByRole('button', { name: 'Confirm commit' }))
    rerender(closeTicket({ ...input, showCurrentPosition: false }))
    fireEvent.click(screen.getByRole('button', { name: 'Transaction confirmed' }))
    fireEvent.click(screen.getByRole('button', { name: 'Auto finalized' }))

    const finalResult = screen.getByText('Final Result').parentElement
    expect(finalResult).not.toBeNull()
    expect(screen.getByRole('button', { name: 'Replay celebration confetti' }))
      .toHaveTextContent('Long PLXY Perp position closed')
    expect(within(finalResult!).getByText('Order quantity')).toBeInTheDocument()
    expect(within(finalResult!).getByText('Closed position value')).toBeInTheDocument()
    expect(within(finalResult!).queryByText('Margin posted')).not.toBeInTheDocument()
    expect(within(finalResult!).queryByText('Position fully closed')).not.toBeInTheDocument()
    expect(within(finalResult!).queryByText('Detailed close accounting unavailable')).not.toBeInTheDocument()
    expect(
      within(finalResult!).getByRole('link', { name: 'View closed position details on Plether Insights' })
    ).toHaveAttribute(
      'href',
      'https://insights.plether.com/wallets/0x5a71a4094ec81165ada48aa4c27da48ec27e0d6b/positions/42'
    )
  })

  it('explains the dollar-oriented direction controls', () => {
    renderCloseTicket({
      marketPhase: 'open',
      oracleFrozen: false,
    })

    fireEvent.focus(screen.getByLabelText('Direction info'))

    expect(screen.getByRole('tooltip')).toHaveTextContent(
      'LONG USD benefits when the displayed price rises; SHORT USD benefits when it falls.'
    )
    expect(screen.getByRole('tooltip')).toHaveClass(
      'w-[320px]',
      'max-w-[calc(100vw-2rem)]',
      'whitespace-normal'
    )
    expect(screen.getByRole('link', { name: `Read: ${DOCS_LINKS.direction.title}` }))
      .toHaveAttribute('href', DOCS_LINKS.direction.href)
  })

  it.each([
    {
      label: 'Maintenance margin',
      message: 'At or below this amount, the entire position can be liquidated.',
      docsLink: DOCS_LINKS.maintenanceMargin,
    },
    {
      label: 'Execution limit',
      message: 'It does not limit VPI, fees, carry, execution rewards, or a frozen-close spread.',
      docsLink: DOCS_LINKS.executionLimit,
    },
    {
      label: 'Estimated execution reward',
      message: 'It can still be paid if the order fails or expires.',
      docsLink: DOCS_LINKS.executionReward,
    },
  ])('explains $label in the commit preview', ({ label, message, docsLink }) => {
    renderCloseTicket({
      marketPhase: 'open',
      oracleFrozen: false,
    })

    const preview = commitPreviewQueries()
    fireEvent.focus(preview.getByLabelText(`${label} info`))

    expect(screen.getByRole('tooltip')).toHaveTextContent(message)
    expect(screen.getByRole('link', { name: `Read: ${docsLink.title}` }))
      .toHaveAttribute('href', docsLink.href)
  })

  it('explains the cost of manual finalization when that action becomes available', () => {
    render(
      <PerpsTradeTicket
        initialLifecycleState="selfExecuteAvailable"
        initialReviewOpen
        initialDirection="long"
        initialOrderQuantity="1 000"
        initialOrderId={42n}
      />
    )

    fireEvent.focus(screen.getByLabelText('Manual finalization info'))

    expect(screen.getByRole('tooltip')).toHaveTextContent(
      'Unless marked Sponsored, manual finalization requires ETH for network gas and the Pyth update fee.'
    )
    expect(screen.getByRole('link', { name: `Read: ${DOCS_LINKS.manualFinalization.title}` }))
      .toHaveAttribute('href', DOCS_LINKS.manualFinalization.href)
  })

  it('waives adverse confidence and shows the lens frozen spread for an oracle-frozen close', () => {
    mockReadContractsData = [{
      status: 'success',
      result: closePreviewTuple({
        frozenSpreadAssets: 12_345_678n,
        frozenSpreadPaidAssets: 10_000_000n,
        frozenSpreadWaivedAssets: 2_345_678n,
      }),
    }]

    renderCloseTicket({
      marketPhase: 'close-only',
      oracleFrozen: true,
    })

    const preview = commitPreviewQueries()
    expect(preview.queryByText('Adverse oracle confidence spread')).not.toBeInTheDocument()
    expect(preview.queryByText('Waived')).not.toBeInTheDocument()
    expect(preview.queryByText('~0.0100%')).not.toBeInTheDocument()
    expect(preview.getByText('Estimated frozen close spread')).toBeInTheDocument()
    expect(preview.getByText('12.3')).toBeInTheDocument()
    expect(preview.getByText('Exact')).toBeInTheDocument()
    expect(preview.queryByRole('button', { name: /Max slippage/ })).not.toBeInTheDocument()

    fireEvent.focus(preview.getByLabelText('Estimated frozen close spread info'))
    const tooltip = screen.getByRole('tooltip')
    expect(tooltip).toHaveTextContent('use this fixed LP-owned spread instead of the adverse-confidence price shift')
    expect(tooltip).toHaveTextContent('protect LPs from price uncertainty')
    expect(tooltip).toHaveTextContent('Wait until the market reopens to avoid this spread')
    expect(tooltip).not.toHaveTextContent('full close')
    expect(tooltip).not.toHaveTextContent('separate')
    expect(screen.getByRole('link', { name: `Read: ${DOCS_LINKS.frozenCloseSpread.title}` }))
      .toHaveAttribute('href', DOCS_LINKS.frozenCloseSpread.href)
    expect(tooltip).not.toHaveTextContent('12.3')
    expect(tooltip).not.toHaveTextContent('10.0')
    expect(tooltip).not.toHaveTextContent('2.3')
  })

  it('switches an already-mounted close to Exact when the oracle becomes frozen', () => {
    const liveInput = {
      marketPhase: 'close-only' as const,
      oracleFrozen: false,
    }
    const { rerender } = renderCloseTicket(liveInput)
    let preview = commitPreviewQueries()

    fireEvent.click(screen.getByRole('button', { name: /Max slippage/, hidden: true }))
    fireEvent.click(screen.getByRole('button', { name: '0.25%', hidden: true }))
    expect(preview.getByText('0.25%')).toBeInTheDocument()

    rerender(closeTicket({
      ...liveInput,
      oracleFrozen: true,
    }))
    preview = commitPreviewQueries()

    expect(preview.getByText('Exact')).toBeInTheDocument()
    expect(preview.queryByText('0.25%')).not.toBeInTheDocument()
    expect(preview.queryByRole('button', { name: /Max slippage/, hidden: true })).not.toBeInTheDocument()

    rerender(closeTicket(liveInput))
    preview = commitPreviewQueries()

    expect(preview.getByText('0.25%')).toBeInTheDocument()
    expect(screen.getByRole('button', { name: /Max slippage/, hidden: true })).toBeInTheDocument()
  })

  it('links to closed position details on Plether Insights instead of rendering inline close accounting', () => {
    renderCloseTicket({
      lifecycleState: 'executed',
      marketPhase: 'open',
      oracleFrozen: false,
      finalVpiAssets: -12_345_678n,
    })

    const finalResult = screen.getByText('Final Result').parentElement
    expect(finalResult).not.toBeNull()
    expect(screen.getByRole('button', { name: 'Replay celebration confetti' }))
      .toHaveTextContent('Long PLXY Perp position closed at 1.0000 USDG')
    expect(within(finalResult!).getByText('Position side')).toBeInTheDocument()
    expect(within(finalResult!).getByText('Long PLXY Perp')).toBeInTheDocument()
    expect(within(finalResult!).getByText('Order quantity')).toBeInTheDocument()
    expect(within(finalResult!).getByText('Closed position value')).toBeInTheDocument()
    expect(within(finalResult!).queryByText('Margin posted')).not.toBeInTheDocument()
    expect(within(finalResult!).queryByTestId('close-reconciliation-summary')).not.toBeInTheDocument()
    expect(within(finalResult!).queryByTestId('close-reconciliation')).not.toBeInTheDocument()
    expect(within(finalResult!).queryByText('Position fully closed')).not.toBeInTheDocument()
    expect(within(finalResult!).queryByText('This close')).not.toBeInTheDocument()
    expect(within(finalResult!).queryByText('Detailed close accounting unavailable')).not.toBeInTheDocument()

    const insightsLink = within(finalResult!).getByRole('link', {
      name: 'View closed position details on Plether Insights',
    })
    expect(insightsLink).toHaveTextContent('View closed position on Insights')
    expect(insightsLink).toHaveAttribute(
      'href',
      'https://insights.plether.com/wallets/0x5a71a4094ec81165ada48aa4c27da48ec27e0d6b/positions/42'
    )
    expect(insightsLink).toHaveAttribute('target', '_blank')
    expect(insightsLink).toHaveAttribute('rel', 'noopener')
  })

  it('links to position details on Plether Insights for a partial close without inline close accounting', () => {
    renderCloseTicket({
      lifecycleState: 'executed',
      marketPhase: 'close-only',
      oracleFrozen: true,
      isFullClose: false,
    })

    const finalResult = screen.getByText('Final Result').parentElement
    expect(finalResult).not.toBeNull()
    expect(within(finalResult!).getByText('Reduced position value')).toBeInTheDocument()
    expect(within(finalResult!).queryByText('Position partially closed')).not.toBeInTheDocument()
    expect(within(finalResult!).queryByTestId('close-reconciliation-summary')).not.toBeInTheDocument()
    expect(within(finalResult!).queryByTestId('close-reconciliation')).not.toBeInTheDocument()

    const insightsLink = within(finalResult!).getByRole('link', {
      name: 'View position details on Plether Insights',
    })
    expect(insightsLink).toHaveTextContent('View position details on Insights')
    expect(insightsLink).toHaveAttribute(
      'href',
      'https://insights.plether.com/wallets/0x5a71a4094ec81165ada48aa4c27da48ec27e0d6b/positions/42'
    )
  })

  it('keeps the committed slippage and execution limit when the live regime changes', () => {
    const frozenInput = {
      enableLiveTrading: false,
      marketPhase: 'close-only' as const,
      oracleFrozen: true,
      oraclePriceRaw: 100_000_000n,
    }
    const { rerender } = renderCloseTicket(frozenInput)

    fireEvent.click(screen.getByRole('button', { name: 'Confirm commit' }))

    const dialog = screen.getByRole('dialog')
    expect(within(dialog).getByText('Waiting for wallet confirmation')).toBeInTheDocument()
    expect(within(dialog).getByText('Exact')).toBeInTheDocument()
    const committedLimit = within(dialog).getByText('Execution limit')
      .closest('div')?.querySelector('dd')?.textContent
    expect(committedLimit).toBeTruthy()

    rerender(closeTicket({
      ...frozenInput,
      marketPhase: 'open',
      oracleFrozen: false,
      oraclePriceRaw: 110_000_000n,
    }))

    expect(within(dialog).getByText('Exact')).toBeInTheDocument()
    expect(within(dialog).queryByText('0.25%')).not.toBeInTheDocument()
    expect(
      within(dialog).getByText('Execution limit')
        .closest('div')?.querySelector('dd')?.textContent
    ).toBe(committedLimit)
  })

  it('animates the sliding direction indicator when switching between Long and Short', () => {
    const { container } = render(
      <PerpsTradeTicket
        enableLiveTrading={false}
        initialDirection="long"
        oraclePriceRaw={100_000_000n}
      />
    )

    const longButton = screen.getByRole('button', { name: 'Long PLXY Perp', pressed: true })
    const shortButton = screen.getByRole('button', { name: 'Short PLXY Perp', pressed: false })
    const indicator = container.querySelector('[data-perps-direction-indicator]')

    expect(indicator).not.toBeNull()
    expect(indicator).toHaveAttribute('aria-hidden', 'true')
    expect(indicator).toHaveAttribute('data-perps-direction-indicator', 'long')
    expect(indicator).toHaveClass('perps-direction-indicator', 'perps-direction-indicator-long')
    expect(screen.getAllByText('Long PLXY Perp')).toHaveLength(1)
    expect(screen.getAllByText('Short PLXY Perp')).toHaveLength(1)

    fireEvent.click(shortButton)

    expect(longButton).toHaveAttribute('aria-pressed', 'false')
    expect(shortButton).toHaveAttribute('aria-pressed', 'true')
    expect(indicator).toHaveAttribute('data-perps-direction-indicator', 'short')
    expect(indicator).toHaveClass('perps-direction-indicator-short')
    expect(indicator).not.toHaveClass('perps-direction-indicator-long')

    fireEvent.click(longButton)

    expect(longButton).toHaveAttribute('aria-pressed', 'true')
    expect(shortButton).toHaveAttribute('aria-pressed', 'false')
    expect(indicator).toHaveAttribute('data-perps-direction-indicator', 'long')
    expect(indicator).toHaveClass('perps-direction-indicator-long')
  })

  it('describes the preview price freshness to keyboard users', () => {
    render(<PerpsTradeTicket enableLiveTrading={false} oracleFreshness="fresh" oracleFreshnessTooltip="updated 10s ago" />)
    fireEvent.focus(screen.getByRole('img', { name: 'PLXY Perp price fresh' }))
    expect(screen.getByRole('tooltip')).toHaveTextContent('updated 10s ago')
  })

  it('animates the preview container height and sliding slippage preset indicator', () => {
    vi.useFakeTimers()
    const rectSpy = vi.spyOn(HTMLElement.prototype, 'getBoundingClientRect').mockImplementation(function (this: HTMLElement) {
      if (this.parentElement?.id === 'perps-preview-details') {
        const hasSlippageGroup = Boolean(this.querySelector('[aria-label="Max slippage presets"]'))
        const hasMaintenanceRow = this.textContent?.includes('Maintenance margin') ?? false
        const height = 180 + (hasSlippageGroup ? 44 : 0) + (hasMaintenanceRow ? 72 : 0)
        return { left: 0, top: 0, width: 320, height, right: 320, bottom: height, x: 0, y: 0, toJSON: () => ({}) } as DOMRect
      }
      return { left: 0, top: 0, width: 0, height: 0, right: 0, bottom: 0, x: 0, y: 0, toJSON: () => ({}) } as DOMRect
    })

    try {
      const { container } = render(
        <PerpsTradeTicket
          enableLiveTrading={false}
          initialDirection="long"
          oraclePriceRaw={100_000_000n}
        />
      )

      const previewDetails = container.querySelector('#perps-preview-details') as HTMLElement | null
      expect(previewDetails).not.toBeNull()
      expect(previewDetails).toHaveClass('perps-preview-shell')
      expect(previewDetails?.style.height).toBe('')

      const slippageToggle = screen.getByRole('button', { name: /Max slippage/ })
      expect(slippageToggle).toHaveAttribute('aria-expanded', 'false')
      expect(slippageToggle).toHaveAccessibleDescription('0.25%')
      expect(slippageToggle.closest('dt')?.nextElementSibling?.tagName).toBe('DD')

      fireEvent.click(slippageToggle)
      expect(slippageToggle).toHaveAttribute('aria-expanded', 'true')
      expect(previewDetails?.style.height).toBe('224px')
      expect(previewDetails?.style.overflow).toBe('hidden')

      const presetsGroup = screen.getByRole('group', { name: 'Max slippage presets' })
      expect(presetsGroup.closest('dd')).toBeInTheDocument()
      const presetButtons = within(presetsGroup).getAllByRole('button')
      expect(presetButtons.map((button) => button.textContent)).toEqual(['0.25%', '0.5%', '1%'])
      expect(within(presetsGroup).queryByRole('button', { name: 'Infinity' })).not.toBeInTheDocument()

      const indicator = container.querySelector('[data-slippage-preset-indicator]') as HTMLElement | null
      expect(indicator).not.toBeNull()
      expect(indicator).toHaveAttribute('aria-hidden', 'true')
      expect(indicator).toHaveAttribute('data-slippage-preset-indicator', '0.25')
      expect(indicator?.style.width).toBe(`${String(100 / presetButtons.length)}%`)
      expect(indicator?.style.transform).toBe('translate3d(0%, 0, 0)')

      const targetIndex = presetButtons.length - 1
      fireEvent.click(presetButtons[targetIndex])
      expect(presetButtons[targetIndex]).toHaveAttribute('aria-pressed', 'true')
      expect(presetButtons[targetIndex]).toHaveClass('text-app-bg')
      expect(slippageToggle).toHaveAccessibleDescription('1%')
      expect(indicator?.style.transform).toBe(`translate3d(${String(targetIndex * 100)}%, 0, 0)`)

      vi.advanceTimersByTime(300)
      expect(previewDetails?.style.height).toBe('')
      expect(previewDetails?.style.overflow).toBe('')

      fireEvent.click(screen.getByRole('button', { name: 'Show more...' }))
      expect(previewDetails?.style.height).toBe('296px')
      expect(previewDetails?.style.overflow).toBe('hidden')

      vi.advanceTimersByTime(300)
      expect(previewDetails?.style.height).toBe('')
      expect(previewDetails?.style.overflow).toBe('')
    } finally {
      rectSpy.mockRestore()
      vi.useRealTimers()
    }
  })
})
