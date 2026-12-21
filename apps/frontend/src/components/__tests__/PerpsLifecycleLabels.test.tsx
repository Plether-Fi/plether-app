import { useState } from 'react'
import { HttpRequestError } from 'viem'
import { getPerpsErrorMessage } from '../../utils/perpsErrors'
import { formatQuantityInput } from '../../utils/quantityInput'
import { act, fireEvent, render, screen, waitFor, within } from '@testing-library/react'
import { beforeEach, describe, expect, it, vi } from 'vitest'

const identityMocks = vi.hoisted(() => ({
  isAaManifestConfigured: false,
  settlementTokenSupportsEip3009: false,
  settlementTokenEip712Name: null as string | null,
  settlementTokenEip712Version: null as string | null,
  paysEthFromWallet: false,
  accountAddress: '0x5a71a4094Ec81165Ada48AA4c27dA48ec27E0d6B',
}))

const maxQuoteMocks = vi.hoisted(() => ({
  value: {} as Record<string, unknown>,
}))
vi.mock('../../hooks/usePerpsOpenMargin', () => ({
  usePerpsOpenMargin: () => ({ preview: undefined, error: undefined, isPending: false }),
}))

vi.mock('../../hooks/usePerpsMaxOpenQuote', () => ({
  usePerpsMaxOpenQuote: () => maxQuoteMocks.value,
}))

const wagmiMocks = vi.hoisted(() => ({
  readContractsData: undefined as readonly unknown[] | undefined,
}))

const walletMocks = vi.hoisted(() => ({ modalOpen: false }))
const deploymentMocks = vi.hoisted(() => ({ sepolia: true }))
vi.mock('../../utils/deployment', () => ({ isSepoliaDeployment: () => deploymentMocks.sepolia }))

vi.mock('../../perps-aa', async () => {
  const {
    BundlerRequestError,
    findBundlerRequestError,
  } = await import('../../perps-aa/errors')
  const address = '0x5a71a4094Ec81165Ada48AA4c27dA48ec27E0d6B'
  return {
    BundlerRequestError,
    findBundlerRequestError,
    usePerpsIdentity: () => ({
      status: 'ready',
      ownerAddress: address,
      accountAddress: identityMocks.accountAddress,
      chainId: 421614,
      isAaManifestConfigured: identityMocks.isAaManifestConfigured,
      sponsorshipEnabled: identityMocks.isAaManifestConfigured,
      manifest: identityMocks.isAaManifestConfigured
        ? {
            smartAccountMode: 'kernel',
            kernel: { protectionCommitsEnabled: !identityMocks.paysEthFromWallet },
            settlementTokenSupportsEip3009: identityMocks.settlementTokenSupportsEip3009,
            settlementTokenEip712Name: identityMocks.settlementTokenEip712Name,
            settlementTokenEip712Version: identityMocks.settlementTokenEip712Version,
            userOperationExplorerUrlTemplate:
              'https://arbitrum-sepolia.blockscout.com/op/{userOperationHash}',
          }
        : null,
      identity: null,
      proposedIdentity: null,
      changedIdentityFields: [],
      error: null,
      confirmIdentityAfterContinuityCheck: () => false,
      reloadIdentity: () => undefined,
    }),
  }
})
vi.mock('../../hooks/usePerpsGasReview', async importOriginal => ({
  ...await importOriginal<typeof import('../../hooks/usePerpsGasReview')>(),
  usePerpsGasReview: () => identityMocks.paysEthFromWallet
    ? { paysEthFromWallet: true, available: true, preference: { mode: 'eth', revision: 'test' } }
    : undefined,
}))
import { OpenOrderStatus, PerpsAccountPanel } from '../PerpsAccountPanel'
import { replaceTextNodes } from '../../test/replaceTextNodes'
import { PerpsTradeTicket } from '../PerpsTradeTicket'
import { BundlerRequestError } from '../../perps-aa'
import { PerpsOrderFundingShortfallError, PerpsOrderReviewError } from '../../contracts/preparePerpsOrderV3'
import type { PerpsExecutionAssessment, PreparedPerpsOrderV3 } from '../../contracts/perpsOrderV3'
import type { PerpsOrderHistoryRow, PerpsOrderReceiptEconomics } from '../../hooks/usePerpsHistory'
import { PERPS_ARBITRUM_SEPOLIA } from '../../contracts/perpsAddresses'
import { KeeperExecutionReorgedError } from '../../utils/keeperExecutionCanonicality'
import { useSettingsStore } from '../../stores/settingsStore'

const V2_ACCOUNT = '0x5a71a4094Ec81165Ada48AA4c27dA48ec27E0d6B' as const

it('updates a translated order countdown through expiry without removing foreign text nodes', () => {
  const view = render(<OpenOrderStatus secondsToExpiry={60} />)
  replaceTextNodes(view.container)
  view.rerender(<OpenOrderStatus secondsToExpiry={30} />)
  expect(screen.getByText('Expires in 30s')).toBeVisible()
  replaceTextNodes(view.container)
  view.rerender(<OpenOrderStatus secondsToExpiry={0} />)
  expect(screen.getByText('Expired')).toBeVisible()
  expect(screen.queryByText(/Expires in/)).not.toBeInTheDocument()
})
const V2_CLIENT_ORDER_ID = `0x${'12'.repeat(32)}` as `0x${string}`
const V2_RECEIPT_HASH = `0x${'34'.repeat(32)}` as `0x${string}`

function closeReceiptEconomics({
  realizedPnlAssets,
  vpiAssets,
  carryAssets,
  executionFeeAssets,
  preSettlementBalanceAssets,
  postSettlementBalanceAssets,
}: {
  realizedPnlAssets: bigint
  vpiAssets: bigint
  carryAssets: bigint
  executionFeeAssets: bigint
  preSettlementBalanceAssets: bigint
  postSettlementBalanceAssets: bigint
}): PerpsOrderReceiptEconomics {
  const netChargeAssets = carryAssets + vpiAssets + executionFeeAssets
  const actionChargeAssessedAssets = netChargeAssets > 0n ? netChargeAssets : 0n
  const toCollectAssets = actionChargeAssessedAssets - (realizedPnlAssets > 0n ? realizedPnlAssets : 0n)
  const actionChargeCollectedAssets = toCollectAssets > 0n ? toCollectAssets : 0n
  return {
    executionNotionalAssets: '100000000000',
    executionBountyAssets: '0',
    realizedPnlAssets: realizedPnlAssets.toString(),
    vpiAssets: vpiAssets.toString(),
    carryAssets: carryAssets.toString(),
    executionFeeAssets: executionFeeAssets.toString(),
    frozenSpreadAssets: '0',
    actionChargeAssessedAssets: actionChargeAssessedAssets.toString(),
    actionChargeCollectedAssets: actionChargeCollectedAssets.toString(),
    grossAccountDebitAssets: (actionChargeCollectedAssets + (realizedPnlAssets < 0n ? -realizedPnlAssets : 0n)).toString(),
    preSettlementBalanceAssets: preSettlementBalanceAssets.toString(),
    postSettlementBalanceAssets: postSettlementBalanceAssets.toString(),
    preTraderClaimBalanceAssets: '0',
    postTraderClaimBalanceAssets: '0',
    postPositionSize: '0',
    postPositionMarginAssets: '0',
    postPositionEquityAssets: '0',
    postLeverageBps: '0',
  }
}

vi.mock('../../wallet/useWalletActions', () => ({
  useWalletActions: () => ({ connect: vi.fn(), ready: true, configured: true, modalOpen: walletMocks.modalOpen }),
}))

let mockIsConnected = false
const perpsTradingMocks = vi.hoisted(() => ({
  fundTradingAccount: vi.fn(),
  depositMarginFromOwnerWallet: vi.fn(),
  depositMargin: vi.fn(),
  withdrawMargin: vi.fn(),
  addPositionMargin: vi.fn(),
  prepareOrder: vi.fn(),
  commitOrder: vi.fn(),
  readOrderLifecycleOutcome: vi.fn(),
  executeOrder: vi.fn(),
  cleanupExpiredOrder: vi.fn(),
  waitForPerpsOrderTerminal: vi.fn(),
}))

vi.mock('wagmi', () => ({
  http: vi.fn(() => ({})),
  useAccount: () => ({
    address: '0x5a71a4094Ec81165Ada48AA4c27dA48ec27E0d6B',
    isConnected: mockIsConnected,
  }),
  useChainId: () => 421614,
  useReadContracts: () => ({
    data: wagmiMocks.readContractsData,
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
  usePerpsTrading: () => ({
    fundTradingAccount: perpsTradingMocks.fundTradingAccount,
    depositMarginFromOwnerWallet: perpsTradingMocks.depositMarginFromOwnerWallet,
    depositMargin: perpsTradingMocks.depositMargin,
    withdrawMargin: perpsTradingMocks.withdrawMargin,
    addPositionMargin: perpsTradingMocks.addPositionMargin,
    prepareOrder: perpsTradingMocks.prepareOrder,
    commitOrder: perpsTradingMocks.commitOrder,
    readOrderLifecycleOutcome: perpsTradingMocks.readOrderLifecycleOutcome,
    executeOrder: perpsTradingMocks.executeOrder,
    cleanupExpiredOrder: perpsTradingMocks.cleanupExpiredOrder,
  }),
  useSwitchToArbitrumSepolia: () => ({
    switchToArbitrumSepolia: vi.fn(),
    isSwitching: false,
    switchError: null,
    clearSwitchError: vi.fn(),
  }),
  waitForPerpsOrderTerminal: perpsTradingMocks.waitForPerpsOrderTerminal,
}))

describe('perps lifecycle labels', () => {
  beforeEach(() => {
    walletMocks.modalOpen = false
    deploymentMocks.sepolia = true
    maxQuoteMocks.value = {
      quote: { maxSizeDelta: 400n * 10n ** 18n, preview: { valid: true } },
      marginDelta: 99_800_000n,
      isPending: false, isFetching: false,
    }
    globalThis.localStorage.clear()
    mockIsConnected = false
    identityMocks.isAaManifestConfigured = false
    identityMocks.settlementTokenSupportsEip3009 = false
    identityMocks.settlementTokenEip712Name = null
    identityMocks.settlementTokenEip712Version = null
    identityMocks.paysEthFromWallet = false
    identityMocks.accountAddress = V2_ACCOUNT
    wagmiMocks.readContractsData = undefined
    vi.useRealTimers()
    Object.values(perpsTradingMocks).forEach((mock) => {
      mock.mockReset()
    })
    perpsTradingMocks.readOrderLifecycleOutcome.mockResolvedValue(undefined)
    perpsTradingMocks.prepareOrder.mockResolvedValue({
      account: '0x5a71a4094Ec81165Ada48AA4c27dA48ec27E0d6B',
      manifestVersion: 'perps-aa-arbitrum-sepolia-v2',
      orderRouter: '0x1111111111111111111111111111111111111111',
      orderLifecycleBook: '0x2222222222222222222222222222222222222222',
      request: {
        clientOrderId: `0x${'12'.repeat(32)}`,
        side: 0,
        sizeDelta: 100_000_000n,
        marginDelta: 20_000_000n,
        targetPrice: 100_100_000n,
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
      reviewedPrice: 100_000_000n,
      protection: {
        submitBy: BigInt(Math.floor(Date.now() / 1_000) + 300), executionWindowSeconds: 60,
        executionMode: 1,
        executionBountyAssets: 10_000n,
      },
    })
  })

  it('keeps reviewed execution terms and submits the same order after market polling updates', async () => {
    mockIsConnected = true
    identityMocks.isAaManifestConfigured = true
    wagmiMocks.readContractsData = [{ status: 'success', result: { valid: true } }]
    const original = await perpsTradingMocks.prepareOrder() as PreparedPerpsOrderV2
    perpsTradingMocks.prepareOrder.mockClear()
    perpsTradingMocks.commitOrder.mockReturnValue(new Promise(() => {}))
    const publishTime = Math.floor(Date.now() / 1_000)
    const view = render(
      <PerpsTradeTicket enableLiveTrading initialReviewOpen initialOrderQuantity="100"
        oraclePriceRaw={100_000_000n} oraclePublishTime={publishTime}
        availableToTradeRaw={1_000_000_000n} />
    )
    await waitFor(() => expect(screen.getByRole('button', { name: 'Confirm commit' })).toBeEnabled())
    expect(perpsTradingMocks.prepareOrder).toHaveBeenCalledOnce()
    view.rerender(
      <PerpsTradeTicket enableLiveTrading initialReviewOpen initialOrderQuantity="100"
        oraclePriceRaw={100_005_000n} oraclePublishTime={publishTime + 2}
        availableToTradeRaw={999_999_000n} />
    )
    expect(screen.getByRole('button', { name: 'Confirm commit' })).toBeEnabled()
    expect(screen.queryByText('Order updated. Review the changes before confirming.')).not.toBeInTheDocument()
    expect(perpsTradingMocks.prepareOrder).toHaveBeenCalledOnce()
    fireEvent.click(screen.getByRole('button', { name: 'Confirm commit' }))
    expect(perpsTradingMocks.commitOrder).toHaveBeenCalledOnce()
    expect(perpsTradingMocks.commitOrder.mock.calls[0][0].preparedOrder).toBe(original)
  })

  it('makes the activity check conditional after a gateway deadline refusal', async () => {
    mockIsConnected = true
    identityMocks.isAaManifestConfigured = true
    wagmiMocks.readContractsData = [{ status: 'success', result: { valid: true } }]
    const error = new HttpRequestError({
      url: '/api/perps/v1/aa/rpc', status: 400,
      body: { signature: 'private-signature', callData: '0xdeadbeef' },
      details: JSON.stringify({ code: -32001, data: { reason: 'DEADLINE_TOO_CLOSE', retryable: false } }),
    })
    // usePerpsTrading formats the gateway error before passing it to the dialog.
    perpsTradingMocks.commitOrder.mockRejectedValue(new Error(getPerpsErrorMessage(error, 'commit'), { cause: error }))
    render(<PerpsTradeTicket enableLiveTrading initialReviewOpen initialOrderQuantity="100"
      oraclePriceRaw={100_000_000n} oraclePublishTime={Math.floor(Date.now() / 1_000)}
      availableToTradeRaw={1_000_000_000n} />)
    await waitFor(() => expect(screen.getByRole('button', { name: 'Confirm commit' })).toBeEnabled())
    fireEvent.click(screen.getByRole('button', { name: 'Confirm commit' }))
    await screen.findByText(/Approval finished too close/)
    expect(screen.getByText(/If an earlier attempt is still pending, check Trading Account activity first/)).toBeInTheDocument()
    expect(screen.queryByText(/private-signature|0xdeadbeef|HTTP request failed/)).not.toBeInTheDocument()
  })

  it(
    'Review again prepares a new deadline and client order ID after a failed commit', async () => {
      mockIsConnected = true
      identityMocks.isAaManifestConfigured = true
      wagmiMocks.readContractsData = [{ status: 'success', result: { valid: true } }]
      const original = await perpsTradingMocks.prepareOrder() as PreparedPerpsOrderV3
      const freshDeadline = original.protection.submitBy + 300n
      const fresh: PreparedPerpsOrderV3 = {
        ...original,
        request: {
          ...original.request,
          clientOrderId: `0x${'ab'.repeat(32)}`,
          bounds: { ...original.request.bounds, submitBy: freshDeadline },
        },
        protection: { ...original.protection, submitBy: freshDeadline },
      }
      perpsTradingMocks.prepareOrder.mockReset()
        .mockResolvedValueOnce(original).mockResolvedValue(fresh)
      perpsTradingMocks.commitOrder.mockRejectedValueOnce(new Error('The reviewed order deadline expired.'))
        .mockReturnValue(new Promise(() => {}))
      render(
        <PerpsTradeTicket enableLiveTrading initialReviewOpen initialOrderQuantity="100"
          oraclePriceRaw={100_000_000n} oraclePublishTime={Math.floor(Date.now() / 1_000)}
          availableToTradeRaw={1_000_000_000n} />
      )
      await waitFor(() => expect(screen.getByRole('button', { name: 'Confirm commit' })).toBeEnabled())
      fireEvent.click(screen.getByRole('button', { name: 'Confirm commit' }))
      await screen.findByText('Commit transaction failed')
      expect(screen.getByRole('button', { name: 'Close' })).toBeEnabled()
      fireEvent.click(screen.getByRole('button', { name: 'Review again' }))
      await waitFor(() => {
        expect(perpsTradingMocks.prepareOrder).toHaveBeenCalledTimes(2)
        expect(screen.getByRole('button', { name: 'Confirm commit' })).toBeEnabled()
      })
      expect(perpsTradingMocks.commitOrder).toHaveBeenCalledOnce()
      expect(screen.queryByText('The reviewed order deadline expired.')).not.toBeInTheDocument()
      fireEvent.click(screen.getByRole('button', { name: 'Confirm commit' }))
      expect(perpsTradingMocks.commitOrder).toHaveBeenCalledTimes(2)
      expect(perpsTradingMocks.commitOrder.mock.calls[1][0].preparedOrder).toMatchObject({
        request: { clientOrderId: fresh.request.clientOrderId, bounds: { submitBy: freshDeadline } },
        protection: { submitBy: freshDeadline },
      })
    }
  )

  it('allows confirmation after the provisional review deadline passes', async () => {
    mockIsConnected = true
    identityMocks.isAaManifestConfigured = true
    wagmiMocks.readContractsData = [{ status: 'success', result: { valid: true } }]
    const fresh = await perpsTradingMocks.prepareOrder() as PreparedPerpsOrderV3
    const expired = {
      ...fresh,
      request: { ...fresh.request, bounds: { ...fresh.request.bounds, submitBy: 1n } },
      protection: { ...fresh.protection, submitBy: 1n },
    }
    perpsTradingMocks.prepareOrder.mockReset().mockResolvedValue(expired)
    perpsTradingMocks.commitOrder.mockImplementation(() => new Promise(() => {}))
    render(
      <PerpsTradeTicket enableLiveTrading initialReviewOpen initialOrderQuantity="100"
        oraclePriceRaw={100_000_000n} oraclePublishTime={Math.floor(Date.now() / 1_000)}
        availableToTradeRaw={1_000_000_000n} />
    )
    await waitFor(() => expect(screen.getByRole('button', { name: 'Confirm commit' })).toBeEnabled())
    expect(screen.queryByText(/This quote is no longer valid/)).not.toBeInTheDocument()
    expect(screen.queryByRole('button', { name: 'Refresh review' })).not.toBeInTheDocument()
    fireEvent.click(screen.getByRole('button', { name: 'Confirm commit' }))
    await waitFor(() => expect(perpsTradingMocks.commitOrder).toHaveBeenCalledWith(expect.objectContaining({ preparedOrder: expired })))
    expect(perpsTradingMocks.prepareOrder).toHaveBeenCalledTimes(1)
  })

  it.each([
    { label: 'partial close', quantity: 100n, isClose: true, reward: 0n, display: '0.0 USDG' },
    { label: 'full close', quantity: 1_000n, isClose: true, reward: 0n, display: '0.0 USDG' },
    { label: 'opening order', quantity: 100n, isClose: false, reward: 500_000n, display: '0.5 USDG' },
  ])('keeps the reviewed execution reward through the $label lifecycle', async ({ quantity, isClose, reward, display }) => {
    mockIsConnected = true
    identityMocks.isAaManifestConfigured = true
    wagmiMocks.readContractsData = [{ status: 'success', result: { valid: true } }]
    const reviewed = await perpsTradingMocks.prepareOrder() as PreparedPerpsOrderV3
    const postSize = isClose ? (1_000n - quantity) * 10n ** 18n : quantity * 10n ** 18n
    reviewed.request = {
      ...reviewed.request, sizeDelta: quantity * 10n ** 18n, isClose,
      marginDelta: isClose ? 0n : reviewed.request.marginDelta,
      bounds: { ...reviewed.request.bounds, maxExecutionBountyAssets: reward },
    }
    reviewed.executionBountyAssets = reward
    reviewed.protection.executionBountyAssets = reward
    reviewed.reviewSummary = {
      executionBountyAssets: reward, requiredMarginAssets: reviewed.request.marginDelta,
      requiredFundingAssets: reviewed.request.marginDelta + reward, availableFundingAssets: 1_000_000_000n,
      commitmentCarryAssets: 0n, worstPostLeverageBps: 50_000n,
      reviewedBlockNumber: reviewed.reviewedBlockNumber, reviewedBlockHash: reviewed.reviewedBlockHash,
      reviewedPrice: reviewed.reviewedPrice,
      currentAssessment: {
        mode: 1, executionNotionalAssets: quantity * 1_000_000n, grossAccountDebitAssets: reward,
        actionChargeAssessedAssets: 0n, actionChargeCollectedAssets: 0n, explicitFeesAssets: 0n,
        preSettlementBalanceAssets: 1_000_000_000n, postSettlementBalanceAssets: 1_000_000_000n - reward,
        realizedPnlAssets: 0n, vpiAssets: 0n, carryAssets: 0n, executionFeeAssets: 0n, frozenSpreadAssets: 0n,
        preTraderClaimAssets: 0n, postTraderClaimAssets: 0n, postPositionSize: postSize,
        postPositionMarginAssets: 500_000_000n, postPositionEquityAssets: 500_000_000n, postLeverageBps: 50_000n,
      },
    }
    perpsTradingMocks.prepareOrder.mockClear().mockResolvedValue(reviewed)
    perpsTradingMocks.commitOrder.mockReturnValue(new Promise(() => {}))
    perpsTradingMocks.waitForPerpsOrderTerminal.mockReturnValue(new Promise(() => {}))
    const props = {
      enableLiveTrading: true, initialReviewOpen: true,
      initialDirection: isClose ? 'short' as const : 'long' as const,
      initialOrderQuantity: quantity.toString(),
      oraclePriceRaw: 100_000_000n, oraclePublishTime: Math.floor(Date.now() / 1_000),
      availableToTradeRaw: 1_000_000_000n,
      currentPosition: isClose ? {
        exists: true, side: 0, direction: 'long' as const, size: 1_000n * 10n ** 18n,
        entryPrice: 100_000_000n, marginAssets: 500_000_000n, unrealizedPnlAssets: 0n,
        maintenanceMarginAssets: 10_000_000n, liquidatable: false,
      } : undefined,
    }
    const view = render(<PerpsTradeTicket {...props} />)
    const expectReward = () => {
      const row = within(screen.getByRole('dialog')).getByText('Estimated execution reward').closest('div')
      expect(row?.textContent?.replace(/\s/g, '')).toContain(display.replace(/\s/g, ''))
    }
    await waitFor(() => expect(screen.getByRole('button', { name: 'Confirm commit' })).toBeEnabled())
    expectReward()
    fireEvent.click(screen.getByRole('button', { name: 'Confirm commit' }))
    expect(screen.getByText('Preparing sponsored transaction')).toBeInTheDocument()
    expect(screen.getByRole('textbox', { name: 'Order quantity', hidden: true })).toHaveValue(formatQuantityInput(quantity.toString()))
    expectReward()
    const commitInput = perpsTradingMocks.commitOrder.mock.calls[0][0]
    act(() => commitInput.onStatus('awaiting-signature'))
    expectReward()
    await act(async () => {
      commitInput.onIncluded({ account: V2_ACCOUNT, clientOrderId: reviewed.request.clientOrderId,
        hash: `0x${'ab'.repeat(32)}`, orderId: 42n })
    })
    expect(screen.getByText('Settlement Details')).toBeInTheDocument()
    expect(screen.getByRole('textbox', { name: 'Order quantity', hidden: true })).toHaveValue('0')
    expect(commitInput.sizeDelta).toBe(quantity * 10n ** 18n)
    expectReward()
    // Account polling can clear a closed position before its result is shown.
    view.rerender(<PerpsTradeTicket {...props} currentPosition={undefined} oraclePriceRaw={110_000_000n} />)
    expectReward()
    expect(screen.getByRole('textbox', { name: 'Order quantity', hidden: true })).toHaveValue('0')
  })

  async function startDelayedSponsoredCommit() {
    mockIsConnected = true
    identityMocks.isAaManifestConfigured = true
    wagmiMocks.readContractsData = [{
      status: 'success',
      result: { valid: true },
    }]
    perpsTradingMocks.commitOrder.mockReturnValue(new Promise<never>(() => undefined))

    render(
      <PerpsTradeTicket
        enableLiveTrading
        initialReviewOpen
        initialOrderQuantity="100"
        oraclePriceRaw={100_000_000n}
        oraclePublishTime={Math.floor(Date.now() / 1_000)}
        availableToTradeRaw={1_000_000_000n}
      />
    )

    await act(async () => undefined)
    expect(screen.getByRole('button', { name: 'Confirm commit' })).toBeEnabled()
    fireEvent.click(screen.getByRole('button', { name: 'Confirm commit' }))
    expect(perpsTradingMocks.commitOrder).toHaveBeenCalledOnce()

    const commitInput = perpsTradingMocks.commitOrder.mock.calls[0]?.[0] as {
      onStatus?: (
        status: 'awaiting-signature' | 'submitting' | 'confirming'
      ) => void
    } | undefined
    if (!commitInput?.onStatus) {
      throw new Error('Expected commitOrder to receive an onStatus callback')
    }
    return commitInput.onStatus
  }

  it.each(['User rejected signature', 'Commit transaction failed'])('keeps the entered quantity when committing fails: %s', async message => {
    mockIsConnected = true
    identityMocks.isAaManifestConfigured = true
    wagmiMocks.readContractsData = [{ status: 'success', result: { valid: true } }]
    perpsTradingMocks.commitOrder.mockRejectedValue(new Error(message))
    render(<PerpsTradeTicket enableLiveTrading initialReviewOpen initialOrderQuantity="100"
      oraclePriceRaw={100_000_000n} oraclePublishTime={Math.floor(Date.now() / 1_000)}
      availableToTradeRaw={1_000_000_000n} />)
    await waitFor(() => expect(screen.getByRole('button', { name: 'Confirm commit' })).toBeEnabled())
    fireEvent.click(screen.getByRole('button', { name: 'Confirm commit' }))
    await screen.findAllByText('Commit transaction failed')
    expect(screen.getByRole('textbox', { name: 'Order quantity', hidden: true })).toHaveValue('100')
    fireEvent.keyDown(document, { key: 'Escape' })
    expect(screen.getByRole('textbox', { name: 'Order quantity' })).toHaveValue('100')
  })

  it.each([
    { nextQuantity: '100', expected: '0' },
    { nextQuantity: '200', expected: '200' },
  ])('handles inclusion after closing review with quantity $nextQuantity', async ({ nextQuantity, expected }) => {
    await startDelayedSponsoredCommit()
    const commitInput = perpsTradingMocks.commitOrder.mock.calls[0][0]
    fireEvent.keyDown(document, { key: 'Escape' })
    expect(screen.queryByRole('dialog')).not.toBeInTheDocument()
    expect(screen.getByRole('textbox', { name: 'Order quantity' })).toHaveValue('100')
    if (nextQuantity !== '100') {
      fireEvent.change(screen.getByRole('textbox', { name: 'Order quantity' }), { target: { value: nextQuantity } })
    }
    await act(async () => {
      commitInput.onIncluded({ account: V2_ACCOUNT, clientOrderId: V2_CLIENT_ORDER_ID,
        hash: V2_RECEIPT_HASH, orderId: 42n })
    })
    expect(screen.getByRole('textbox', { name: 'Order quantity' })).toHaveValue(expected)
    expect(screen.queryByRole('dialog')).not.toBeInTheDocument()
  })

  it('clears the delayed wallet warning when the signed operation starts submitting', async () => {
    vi.useFakeTimers()
    const onStatus = await startDelayedSponsoredCommit()

    act(() => onStatus('awaiting-signature'))
    expect(screen.getByText('Waiting for wallet confirmation')).toBeInTheDocument()

    await act(async () => {
      vi.advanceTimersByTime(14_999)
    })
    expect(screen.queryByText(/No wallet response yet/)).not.toBeInTheDocument()

    await act(async () => {
      vi.advanceTimersByTime(1)
    })
    expect(screen.getByText(/No wallet response yet/)).toBeInTheDocument()

    await act(async () => {
      onStatus('submitting')
    })
    await act(async () => {
      vi.advanceTimersByTime(0)
    })
    expect(screen.getByText('Submitting sponsored transaction')).toBeInTheDocument()
    expect(screen.queryByText(/No wallet response yet/)).not.toBeInTheDocument()

    await act(async () => {
      vi.advanceTimersByTime(15_000)
    })
    expect(screen.queryByText(/No wallet response yet/)).not.toBeInTheDocument()

    await act(async () => {
      onStatus('confirming')
    })
    await act(async () => {
      vi.advanceTimersByTime(0)
    })
    expect(screen.getByText('Waiting for on-chain confirmation')).toBeInTheDocument()

    await act(async () => {
      vi.advanceTimersByTime(15_000)
    })
    expect(screen.queryByText(/No wallet response yet/)).not.toBeInTheDocument()
  })

  it('cancels the wallet warning timer when signing finishes before the threshold', async () => {
    vi.useFakeTimers()
    const onStatus = await startDelayedSponsoredCommit()

    act(() => onStatus('awaiting-signature'))
    await act(async () => {
      vi.advanceTimersByTime(10_000)
    })

    act(() => onStatus('submitting'))
    await act(async () => {
      vi.advanceTimersByTime(30_000)
    })

    expect(screen.getByText('Submitting sponsored transaction')).toBeInTheDocument()
    expect(screen.queryByText(/No wallet response yet/)).not.toBeInTheDocument()
  })

  it('keeps indexed inclusion through a safe timeout and revokes it if the row disappears', async () => {
    mockIsConnected = true
    identityMocks.isAaManifestConfigured = true
    wagmiMocks.readContractsData = [{
      status: 'success',
      result: { valid: true },
    }]
    perpsTradingMocks.waitForPerpsOrderTerminal.mockReturnValue(
      new Promise(() => {})
    )

    let rejectSafeConfirmation: (error: Error) => void = () => {}
    perpsTradingMocks.commitOrder.mockReturnValue(new Promise((_, reject) => {
      rejectSafeConfirmation = reject
    }))
    const onAccountRefresh = vi.fn()
    const baseProps = {
      enableLiveTrading: true,
      initialReviewOpen: true,
      initialOrderQuantity: '100',
      oraclePriceRaw: 100_000_000n,
      oraclePublishTime: Math.floor(Date.now() / 1_000),
      availableToTradeRaw: 1_000_000_000n,
      onAccountRefresh,
    }
    const terminalOrder = {
      orderId: 9177n,
      time: '30 Jul, 19:05',
      market: 'PLXY Perp',
      side: 'Long',
      type: 'Open',
      price: '1.0000',
      size: '100',
      status: 'Executed' as const,
      account:
        '0x5a71a4094Ec81165Ada48AA4c27dA48ec27E0d6B' as const,
      clientOrderId: `0x${'12'.repeat(32)}` as `0x${string}`,
      commitTxHash:
        '0xf4a07414941a4d90b5be13743db20f451e58fcf27ceaba670eac26e5d0b4822e' as const,
      revealTxHash:
        '0x77f23300000000000000000000000000000000000000000000000000000067d1' as const,
      receiptHash:
        '0x88f23300000000000000000000000000000000000000000000000000000067d1' as const,
      executionPriceRaw: 100_000_000n,
      executionEconomicsVersion: 2,
    }

    const { rerender } = render(
      <PerpsTradeTicket {...baseProps} orderHistory={[]} />
    )

    await waitFor(() => {
      expect(screen.getByRole('button', { name: 'Confirm commit' })).toBeEnabled()
    })
    fireEvent.click(screen.getByRole('button', { name: 'Confirm commit' }))
    const commitInput = perpsTradingMocks.commitOrder.mock.calls[0]?.[0] as {
      onStatus?: (
        status: 'awaiting-signature' | 'confirming'
      ) => void
      onIncluded?: (result: {
        account: string
        clientOrderId: string
        hash: `0x${string}`
        orderId: bigint
      }) => void
    } | undefined
    expect(commitInput?.onStatus).toBeTypeOf('function')
    expect(commitInput?.onIncluded).toBeTypeOf('function')

    await act(async () => {
      commitInput?.onStatus?.('awaiting-signature')
      commitInput?.onStatus?.('confirming')
    })
    expect(
      screen.getByText('Waiting for on-chain confirmation')
    ).toBeInTheDocument()

    await act(async () => {
      commitInput?.onIncluded?.({
        account: '0x5a71a4094Ec81165Ada48AA4c27dA48ec27E0d6B',
        clientOrderId: `0x${'12'.repeat(32)}`,
        hash: terminalOrder.commitTxHash,
        orderId: terminalOrder.orderId,
      })
    })

    expect(
      screen.queryByText('Waiting for on-chain confirmation')
    ).not.toBeInTheDocument()
    expect(
      screen.getByText('Waiting for verified market data')
    ).toBeInTheDocument()
    expect(perpsTradingMocks.waitForPerpsOrderTerminal).toHaveBeenCalledWith(
      expect.objectContaining({ orderId: terminalOrder.orderId })
    )

    rerender(
      <PerpsTradeTicket
        {...baseProps}
        orderHistory={[terminalOrder]}
      />
    )
    await waitFor(() => {
      expect(screen.getByText('Final Result')).toBeInTheDocument()
    })

    await act(async () => {
      rejectSafeConfirmation(
        new Error(
          'Timed out reconciling the locally persisted UserOperation hash with Pimlico',
          {
            cause: new BundlerRequestError({
              message:
                'Timed out reconciling the locally persisted UserOperation hash with Pimlico',
              retryable: false,
              terminalStatus: 'receipt-timeout',
            }),
          }
        )
      )
    })

    expect(screen.getByText('Final Result')).toBeInTheDocument()
    expect(screen.queryByText('Commit transaction failed')).not.toBeInTheDocument()
    expect(onAccountRefresh).toHaveBeenCalledTimes(2)

    rerender(
      <PerpsTradeTicket
        {...baseProps}
        orderHistory={[]}
      />
    )
    await waitFor(() => {
      expect(screen.getByText('Commit transaction failed')).toBeInTheDocument()
    })
    expect(
      screen.getByText(
        'Timed out reconciling the locally persisted UserOperation hash with Pimlico'
      )
    ).toBeInTheDocument()
    expect(screen.queryByText('Final Result')).not.toBeInTheDocument()
  })

  it('does not suppress a safe-head timeout after indexed evidence disappears', async () => {
    mockIsConnected = true
    identityMocks.isAaManifestConfigured = true
    wagmiMocks.readContractsData = [{
      status: 'success',
      result: { valid: true },
    }]
    perpsTradingMocks.waitForPerpsOrderTerminal.mockReturnValue(
      new Promise(() => {})
    )

    let rejectSafeConfirmation: (error: Error) => void = () => {}
    perpsTradingMocks.commitOrder.mockReturnValue(new Promise((_, reject) => {
      rejectSafeConfirmation = reject
    }))
    const baseProps = {
      enableLiveTrading: true,
      initialReviewOpen: true,
      initialOrderQuantity: '100',
      oraclePriceRaw: 100_000_000n,
      oraclePublishTime: Math.floor(Date.now() / 1_000),
      availableToTradeRaw: 1_000_000_000n,
    }
    const indexedOrder = {
      orderId: 9177n,
      time: '30 Jul, 19:05',
      market: 'PLXY Perp',
      side: 'Long',
      type: 'Open',
      price: '1.0000',
      size: '100',
      status: 'Committed' as const,
      account: V2_ACCOUNT,
      clientOrderId: V2_CLIENT_ORDER_ID,
      commitTxHash:
        '0xf4a07414941a4d90b5be13743db20f451e58fcf27ceaba670eac26e5d0b4822e' as const,
    }

    const { rerender } = render(
      <PerpsTradeTicket {...baseProps} orderHistory={[]} />
    )

    await waitFor(() => {
      expect(screen.getByRole('button', { name: 'Confirm commit' })).toBeEnabled()
    })
    fireEvent.click(screen.getByRole('button', { name: 'Confirm commit' }))
    const commitInput = perpsTradingMocks.commitOrder.mock.calls[0]?.[0] as {
      onIncluded?: (result: {
        account: string
        clientOrderId: string
        hash: `0x${string}`
        orderId: bigint
      }) => void
    } | undefined

    await act(async () => {
      commitInput?.onIncluded?.({
        account: '0x5a71a4094Ec81165Ada48AA4c27dA48ec27E0d6B',
        clientOrderId: `0x${'12'.repeat(32)}`,
        hash: indexedOrder.commitTxHash,
        orderId: indexedOrder.orderId,
      })
    })
    expect(
      screen.getByText('Waiting for verified market data')
    ).toBeInTheDocument()

    rerender(
      <PerpsTradeTicket {...baseProps} orderHistory={[indexedOrder]} />
    )
    rerender(
      <PerpsTradeTicket {...baseProps} orderHistory={[]} />
    )

    await act(async () => {
      rejectSafeConfirmation(
        new Error(
          'Timed out reconciling the locally persisted UserOperation hash with Pimlico',
          {
            cause: new BundlerRequestError({
              message:
                'Timed out reconciling the locally persisted UserOperation hash with Pimlico',
              retryable: false,
              terminalStatus: 'receipt-timeout',
            }),
          }
        )
      )
    })

    expect(screen.getByText('Commit transaction failed')).toBeInTheDocument()
    expect(
      screen.getByText(
        'Timed out reconciling the locally persisted UserOperation hash with Pimlico'
      )
    ).toBeInTheDocument()
    expect(
      screen.queryByText('Waiting for verified market data')
    ).not.toBeInTheDocument()
  })

  it('lets an authoritative safe-head revert override optimistic inclusion', async () => {
    mockIsConnected = true
    identityMocks.isAaManifestConfigured = true
    wagmiMocks.readContractsData = [{
      status: 'success',
      result: { valid: true },
    }]
    perpsTradingMocks.waitForPerpsOrderTerminal.mockReturnValue(
      new Promise(() => {})
    )

    let rejectSafeConfirmation: (error: Error) => void = () => {}
    perpsTradingMocks.commitOrder.mockReturnValue(new Promise((_, reject) => {
      rejectSafeConfirmation = reject
    }))

    render(
      <PerpsTradeTicket
        enableLiveTrading
        initialReviewOpen
        initialOrderQuantity="100"
        oraclePriceRaw={100_000_000n}
        oraclePublishTime={Math.floor(Date.now() / 1_000)}
        availableToTradeRaw={1_000_000_000n}
      />
    )

    await waitFor(() => {
      expect(screen.getByRole('button', { name: 'Confirm commit' })).toBeEnabled()
    })
    fireEvent.click(screen.getByRole('button', { name: 'Confirm commit' }))
    const commitInput = perpsTradingMocks.commitOrder.mock.calls[0]?.[0] as {
      onStatus?: (
        status: 'awaiting-signature' | 'confirming'
      ) => void
      onIncluded?: (result: {
        account: string
        clientOrderId: string
        hash: `0x${string}`
        orderId: bigint
      }) => void
    } | undefined

    await act(async () => {
      commitInput?.onStatus?.('awaiting-signature')
      commitInput?.onStatus?.('confirming')
      commitInput?.onIncluded?.({
        account: '0x5a71a4094Ec81165Ada48AA4c27dA48ec27E0d6B',
        clientOrderId: `0x${'12'.repeat(32)}`,
        hash:
          '0xf4a07414941a4d90b5be13743db20f451e58fcf27ceaba670eac26e5d0b4822e',
        orderId: 9177n,
      })
    })
    expect(
      screen.getByText('Waiting for verified market data')
    ).toBeInTheDocument()

    await act(async () => {
      rejectSafeConfirmation(
        new Error('UserOperation reverted at the safe head', {
          cause: new BundlerRequestError({
            message: 'UserOperation reverted at the safe head',
            retryable: false,
            terminalStatus: 'execution-reverted',
          }),
        })
      )
    })

    expect(screen.getByText('Commit transaction failed')).toBeInTheDocument()
    expect(
      screen.getByText('UserOperation reverted at the safe head')
    ).toBeInTheDocument()
    expect(
      screen.queryByText('Waiting for verified market data')
    ).not.toBeInTheDocument()
  })

  it('distinguishes PLXY Perp exposure from order quantity and execution notional', () => {
    render(
      <>
        <PerpsTradeTicket
          initialLifecycleState="executed"
          initialReviewOpen
          initialDirection="long"
          initialOrderQuantity="2 000"
        />
        <PerpsAccountPanel
          isConnected
          position={{
            exists: true,
            side: 0,
            direction: 'long',
            size: 2_000n * 10n ** 18n,
            entryPrice: 98300000n,
            marginAssets: 400000000n,
            unrealizedPnlAssets: -250000n,
            maintenanceMarginAssets: 0n,
            liquidatable: false,
            estimatedNotionalAssets: 1999920000n,
            entryNotionalAssets: 2000000000n,
            dxyExposureAssets: 2069380000n,
            pendingCarryAssets: 1250000n,
          }}
        />
      </>
    )

    expect(screen.getAllByText('PLXY Perp exposure').length).toBeGreaterThan(0)
    expect(screen.queryByText('Contract notional')).not.toBeInTheDocument()
    expect(screen.getAllByText('Order quantity').length).toBeGreaterThan(0)
    expect(screen.getByText('Trade executed at 1.0089 USDG')).toBeInTheDocument()
    const initialConfetti = document.querySelector('[data-finalization-confetti]')
    expect(initialConfetti).toHaveAttribute('aria-hidden', 'true')

    const celebrationCard = screen.getByRole('button', { name: 'Replay celebration confetti' })
    vi.spyOn(celebrationCard, 'getBoundingClientRect').mockReturnValue({
      bottom: 218,
      height: 208,
      left: 20,
      right: 420,
      top: 10,
      width: 400,
      x: 20,
      y: 10,
      toJSON: () => ({}),
    })

    fireEvent.click(celebrationCard, { clientX: 140, clientY: 90, detail: 1 })

    const replayedConfetti = document.querySelector('[data-finalization-confetti]')
    expect(replayedConfetti).toHaveAttribute('aria-hidden', 'true')
    expect(replayedConfetti).not.toBe(initialConfetti)
    expect(document.querySelector('[data-confetti-origin]')).toHaveStyle({ left: '120px', top: '80px' })

    fireEvent.click(celebrationCard, { clientX: 360, clientY: 210, detail: 1 })

    expect(document.querySelector('[data-confetti-origin]')).toHaveStyle({
      left: '340px',
      top: '200px',
      transform: 'rotate(180deg)',
    })
    const finalResult = screen.getByText('Final Result').closest('div')?.parentElement
    expect(finalResult).toBeInTheDocument()
    const finalResultQueries = within(finalResult!)
    expect(finalResultQueries.getByText('Order quantity')).toBeInTheDocument()
    expect(finalResultQueries.getByText('Execution PLXY Perp exposure')).toBeInTheDocument()
    expect(finalResultQueries.getByText('Order quantity')).toBeInTheDocument()
    expect(finalResultQueries.getByText('Margin posted')).toBeInTheDocument()
    expect(finalResultQueries.getByText('Protocol execution fee')).toBeInTheDocument()
    expect(finalResultQueries.getByText('Execution reward')).toBeInTheDocument()
    expect(finalResultQueries.getByText('Execution PLXY Perp exposure is the committed Order quantity valued at the final displayed price.')).toBeInTheDocument()
    expect(finalResultQueries.queryByText('Estimated protocol execution fee')).not.toBeInTheDocument()
    expect(finalResultQueries.queryByText('Estimated execution reward')).not.toBeInTheDocument()

    const positionExposureCard = screen.getAllByText('PLXY Perp exposure').find((label) =>
      label.parentElement?.classList.contains('uppercase')
    )?.closest('div')?.parentElement
    expect(positionExposureCard).toBeDefined()
    expect(positionExposureCard).toHaveTextContent('2 000')
    expect(positionExposureCard).toHaveTextContent('PLXY')
    expect(screen.getByText('Entry price')).toBeInTheDocument()
    expect(screen.getByText('Position margin')).toBeInTheDocument()
    expect(screen.getByText('1.0170')).toBeInTheDocument()
    expect(screen.queryByText('0.9830')).not.toBeInTheDocument()
    expect(screen.getAllByText('Unrealized PnL').length).toBeGreaterThan(0)
    expect(screen.getByText('Cost of carry')).toBeInTheDocument()
    expect(screen.getByText('1.25')).toBeInTheDocument()
  })

  it.each([
    ['long', true, false], ['short', true, false],
    ['long', false, false], ['short', false, false],
    ['long', true, true], ['short', true, true],
  ] as const)('keeps the submitted %s side after reduction (reduce-only=%s, full=%s)', async (positionDirection, reduceOnly, fullClose) => {
    mockIsConnected = true
    identityMocks.isAaManifestConfigured = true
    wagmiMocks.readContractsData = [{ status: 'success', result: {
      valid: true, executionPrice: 100_000_000n,
      remainingSize: fullClose ? 0n : 100n * 10n ** 18n, remainingMargin: 20_000_000n,
    } }]
    const original = await perpsTradingMocks.prepareOrder() as PreparedPerpsOrderV3
    const prepared = { ...original, request: { ...original.request,
      side: positionDirection === 'long' ? 0 as const : 1 as const,
      isClose: true, marginDelta: 0n, sizeDelta: 100n * 10n ** 18n,
    } }
    perpsTradingMocks.prepareOrder.mockReset().mockResolvedValue(prepared)
    perpsTradingMocks.commitOrder.mockResolvedValue({ account: V2_ACCOUNT, clientOrderId: V2_CLIENT_ORDER_ID, orderId: 90n })
    perpsTradingMocks.waitForPerpsOrderTerminal.mockResolvedValue({ timedOut: false, order: {
      orderId: 90n, account: V2_ACCOUNT, clientOrderId: V2_CLIENT_ORDER_ID,
      time: '12:00', market: 'PLXY Perp', side: '', type: 'Close', size: '100', price: '1',
      status: 'Executed', executionPriceRaw: 100_000_000n,
      receiptHash: V2_RECEIPT_HASH, receiptEconomics: { postPositionSize: fullClose ? '0' : '100000000000000000000' },
      executionEconomicsVersion: 2,
    } })
    const props = {
      enableLiveTrading: true, initialReviewOpen: true, initialReduceOnly: reduceOnly,
      initialDirection: reduceOnly ? positionDirection : positionDirection === 'long' ? 'short' as const : 'long' as const,
      initialOrderQuantity: '100', oraclePriceRaw: 100_000_000n,
      oraclePublishTime: Math.floor(Date.now() / 1_000), availableToTradeRaw: 100_000_000n,
      minOpenNotionalAssets: 0n, minNewPositionNotionalAssets: 0n,
    }
    const { rerender } = render(<PerpsTradeTicket {...props} currentPosition={{
      exists: true, side: prepared.request.side, direction: positionDirection,
      size: (fullClose ? 100n : 200n) * 10n ** 18n, entryPrice: 100_000_000n,
      marginAssets: 40_000_000n, estimatedNotionalAssets: 200_000_000n,
      unrealizedPnlAssets: 0n, maintenanceMarginAssets: 0n, liquidatable: false,
    }} />)
    await waitFor(() => expect(screen.getByRole('button', { name: 'Confirm commit' })).toBeEnabled())
    fireEvent.click(screen.getByRole('button', { name: 'Confirm commit' }))
    await screen.findByText('Final Result')
    // The account refresh can remove the closed position; the result must retain its side.
    rerender(<PerpsTradeTicket {...props} currentPosition={undefined} oraclePriceRaw={101_000_000n} />)
    const sideLabel = positionDirection === 'long' ? 'Long PLXY Perp' : 'Short PLXY Perp'
    expect(screen.getByText(`${sideLabel} position ${fullClose ? 'closed' : 'reduced'} at 1.0000 USDG`)).toBeInTheDocument()
    expect(within(screen.getByRole('dialog')).getByText('Position side').closest('div')).toHaveTextContent(sideLabel)
  })

  it('shows the submitted margin buffer after prices and the ticket leverage change', async () => {
    mockIsConnected = true
    identityMocks.isAaManifestConfigured = true
    wagmiMocks.readContractsData = [{ status: 'success', result: { valid: true } }]
    const original = await perpsTradingMocks.prepareOrder() as PreparedPerpsOrderV3
    const prepared = { ...original, request: { ...original.request,
      marginDelta: 2_129_400_000n, sizeDelta: 10_000n * 10n ** 18n,
    } }
    perpsTradingMocks.prepareOrder.mockReset().mockResolvedValue(prepared)
    perpsTradingMocks.commitOrder.mockResolvedValue({ account: V2_ACCOUNT, clientOrderId: V2_CLIENT_ORDER_ID, orderId: 91n })
    perpsTradingMocks.waitForPerpsOrderTerminal.mockResolvedValue({ timedOut: false, order: {
      orderId: 91n, account: V2_ACCOUNT, clientOrderId: V2_CLIENT_ORDER_ID,
      time: '12:00', market: 'PLXY Perp', side: 'Long', type: 'Open', size: '10 000', price: '1',
      status: 'Executed', executionPriceRaw: 100_000_000n,
      receiptHash: V2_RECEIPT_HASH, executionEconomicsVersion: 2,
    } })
    const props = { enableLiveTrading: true, initialReviewOpen: true, initialOrderQuantity: '10000',
      oraclePriceRaw: 100_000_000n, oraclePublishTime: Math.floor(Date.now() / 1_000),
      availableToTradeRaw: 100_000_000_000n,
    }
    const { rerender } = render(<PerpsTradeTicket {...props} />)
    await waitFor(() => expect(screen.getByRole('button', { name: 'Confirm commit' })).toBeEnabled())
    fireEvent.click(screen.getByRole('button', { name: 'Confirm commit' }))
    await screen.findByText('Final Result')
    rerender(<PerpsTradeTicket {...props} oraclePriceRaw={105_000_000n} />)
    fireEvent.change(screen.getByLabelText('Leverage'), { target: { value: '10' } })
    fireEvent.blur(screen.getByLabelText('Leverage'))
    expect(within(screen.getByRole('dialog')).getByText('Margin posted').closest('div')).toHaveTextContent('2 129.4USDG')
    expect(perpsTradingMocks.commitOrder).toHaveBeenCalledWith(expect.objectContaining({ preparedOrder: prepared }))
  })

  it('uses terminal post-position evidence instead of committed full-close intent', () => {
    render(
      <PerpsTradeTicket
        initialLifecycleState="executed"
        initialReviewOpen
        initialDirection="short"
        initialReduceOnly
        initialOrderQuantity="1 014.2"
        initialOrderId={81n}
        initialCommittedIsFullClose
        initialCommittedSizeDelta={1_000n * 10n ** 18n}
        initialFinalExecutionPrice={98_300_000n}
        orderHistory={[{
          orderId: 81n,
          time: '31 Aug, 00:15',
          market: 'PLXY Perp',
          side: 'Long',
          type: 'Close',
          price: '1.0170',
          size: '1 000',
          status: 'Executed',
          account: V2_ACCOUNT,
          clientOrderId: V2_CLIENT_ORDER_ID,
          receiptHash: V2_RECEIPT_HASH,
          receiptEconomics: {
            postPositionSize: (100n * 10n ** 18n).toString(),
          },
          executionEconomicsVersion: 2,
        }]}
      />
    )

    expect(screen.getByText(/Long PLXY Perp position reduced at/)).toBeInTheDocument()
    expect(screen.queryByText(/Long PLXY Perp position closed at/)).not.toBeInTheDocument()
    expect(screen.getByText('Reduced position value')).toBeInTheDocument()
  })

  it('uses zero terminal post-position evidence to identify an actual full close', () => {
    render(
      <PerpsTradeTicket
        initialLifecycleState="executed"
        initialReviewOpen
        initialDirection="short"
        initialReduceOnly
        initialOrderQuantity="1 014.2"
        initialOrderId={82n}
        initialCommittedIsFullClose={false}
        initialCommittedSizeDelta={1_000n * 10n ** 18n}
        initialFinalExecutionPrice={98_300_000n}
        orderHistory={[{
          orderId: 82n,
          time: '31 Aug, 00:16',
          market: 'PLXY Perp',
          side: 'Long',
          type: 'Close',
          price: '1.0170',
          size: '1 000',
          status: 'Executed',
          account: V2_ACCOUNT,
          clientOrderId: V2_CLIENT_ORDER_ID,
          receiptHash: V2_RECEIPT_HASH,
          receiptEconomics: {
            postPositionSize: '0',
          },
          executionEconomicsVersion: 2,
        }]}
      />
    )

    expect(screen.getByText(/Long PLXY Perp position closed at/)).toBeInTheDocument()
    expect(screen.queryByText(/Long PLXY Perp position reduced at/)).not.toBeInTheDocument()
    expect(screen.getByText('Closed position value')).toBeInTheDocument()
  })

  it('resets the review modal lifecycle when it closes', () => {
    render(
      <PerpsTradeTicket
        initialLifecycleState="executed"
        initialReviewOpen
        initialDirection="long"
        initialOrderQuantity="2 000"
      />
    )

    expect(screen.getByText('Final Result')).toBeInTheDocument()

    fireEvent.keyDown(document, { key: 'Escape' })
    fireEvent.click(screen.getByRole('button', { name: 'Review Long' }))

    expect(screen.getByText('Commit Preview')).toBeInTheDocument()
    expect(screen.queryByText('Final Result')).not.toBeInTheDocument()
    expect(document.querySelector('[data-finalization-confetti]')).not.toBeInTheDocument()
  })

  it('keeps the leverage field and slider in sync', () => {
    render(<PerpsTradeTicket />)

    const leverageInput = screen.getByRole('spinbutton', { name: 'Leverage' })
    const leverageSlider = screen.getByRole('slider', { name: 'Leverage slider' })

    expect(leverageInput).toHaveValue(10)
    expect((leverageSlider as HTMLInputElement).value).toBe('10')

    fireEvent.change(leverageInput, { target: { value: '12' } })

    expect(leverageInput).toHaveValue(12)
    expect((leverageSlider as HTMLInputElement).value).toBe('12')

    fireEvent.change(leverageInput, { target: { value: '99' } })
    fireEvent.blur(leverageInput)

    expect(leverageInput).toHaveValue(50)
    expect((leverageSlider as HTMLInputElement).value).toBe('50')
  })

  it('keeps advanced preview rows behind a show-more control', () => {
    render(<PerpsTradeTicket />)

    const previewPanel = screen.getByText('Preview').parentElement
    expect(previewPanel).not.toBeNull()
    const preview = within(previewPanel!)

    expect(preview.getByText('Required margin')).toBeInTheDocument()
    expect(preview.getByText('Execution limit')).toBeInTheDocument()
    expect(preview.getByText('Liquidation price')).toBeInTheDocument()
    expect(preview.getByText('Estimated fee')).toBeInTheDocument()
    expect(preview.queryByText('Contract notional')).not.toBeInTheDocument()
    expect(preview.queryByText('Order quantity')).not.toBeInTheDocument()
    expect(preview.queryByText('Maintenance margin')).not.toBeInTheDocument()
    expect(preview.queryByText('Estimated execution reward')).not.toBeInTheDocument()

    const showMoreButton = preview.getByRole('button', { name: 'Show more...' })
    expect(showMoreButton).toHaveAttribute('aria-expanded', 'false')
    fireEvent.click(showMoreButton)

    expect(preview.queryByText('Contract notional')).not.toBeInTheDocument()
    expect(preview.queryByText('Order quantity')).not.toBeInTheDocument()
    expect(preview.getByText('Maintenance margin')).toBeInTheDocument()
    expect(preview.getByText('Estimated execution reward')).toBeInTheDocument()
    expect(preview.getByRole('button', { name: 'Show less' }))
      .toHaveAttribute('aria-expanded', 'true')
  })

  it('does not repeat the execution reward in execution protections', async () => {
    const reviewed = await perpsTradingMocks.prepareOrder()
    reviewed.request.bounds.maxExecutionBountyAssets = 120_252n
    perpsTradingMocks.prepareOrder.mockResolvedValue(reviewed)
    mockIsConnected = true
    identityMocks.isAaManifestConfigured = true
    wagmiMocks.readContractsData = [{
      status: 'success',
      result: { valid: true },
    }]

    render(
      <PerpsTradeTicket
        enableLiveTrading
        initialReviewOpen
        initialOrderQuantity="100"
        oraclePriceRaw={100_000_000n}
        oraclePublishTime={Math.floor(Date.now() / 1_000)}
        availableToTradeRaw={1_000_000_000n}
      />
    )

    await waitFor(() => {
      expect(screen.getByRole('button', { name: 'Confirm commit' })).toBeEnabled()
    })

    const dialog = screen.getByRole('dialog')
    expect(within(dialog).getByText('Estimated execution reward')).toBeInTheDocument()
    const protections = within(dialog).getByText('Execution protections').closest('details')
    expect(protections).not.toBeNull()
    expect(within(protections!).getByText('Pinned regime')).toBeInTheDocument()
    expect(within(protections!).getByText('Maximum execution reward')).toBeInTheDocument()
    expect(within(protections!).getByText('0.120252 USDG')).toBeInTheDocument()
    expect(within(protections!).queryByText('Execution reward')).not.toBeInTheDocument()
  })

  it('renders a unified deduplicated history tab with filters, relative timestamps, and Insights handoff', () => {
    const nowSeconds = Math.floor(Date.now() / 1000)
    render(
      <PerpsAccountPanel
        isConnected
        orderHistory={[
          {
            orderId: 30n,
            time: '10 Jun, 14:05',
            timestampSeconds: nowSeconds - 180,
            market: 'PLXY Perp',
            side: 'Long',
            type: 'Open',
            price: '1.0170',
            size: '1 999.67',
            status: 'Executed',
            account: V2_ACCOUNT,
            clientOrderId: V2_CLIENT_ORDER_ID,
            receiptHash: V2_RECEIPT_HASH,
            executionEconomicsVersion: 2,
            commitTxHash: '0x9d4b00000000000000000000000000000000f953',
            revealTxHash: '0x6c0d00000000000000000000000000000000b7d3',
          },
          {
            orderId: 31n,
            time: '10 Jun, 14:07',
            timestampSeconds: nowSeconds - 120,
            market: 'PLXY Perp',
            side: 'Long',
            type: 'Commit',
            price: 'Not executed',
            size: 'Not executed',
            status: 'Failed: Slippage exceeded',
            account: V2_ACCOUNT,
            clientOrderId: `0x${'13'.repeat(32)}`,
            receiptHash: `0x${'35'.repeat(32)}`,
            commitTxHash: '0x9d4b00000000000000000000000000000000f954',
            revealTxHash: '0x6c0d00000000000000000000000000000000b7d4',
            terminalReason: 'Slippage',
          },
        ]}
        tradeHistory={[
          {
            time: '10 Jun, 14:06',
            timestampSeconds: nowSeconds - 180,
            market: 'PLXY Perp',
            side: 'Open Long',
            price: '1.0170',
            size: '1 999.67',
            txHash: '0x6c0d00000000000000000000000000000000b7d3',
          },
          {
            time: '10 Jun, 13:55',
            timestampSeconds: nowSeconds - 900,
            market: 'Margin Account',
            side: 'Deposit',
            price: '--',
            size: '500',
            txHash: '0x5e7100000000000000000000000000000000d005',
          },
          {
            time: '10 Jun, 13:58',
            timestampSeconds: nowSeconds - 600,
            market: 'PLXY Perp',
            side: 'Add margin',
            price: '--',
            size: '25',
            txHash: '0xadad000000000000000000000000000000000add',
          },
          {
            time: '10 Jun, 13:40',
            timestampSeconds: nowSeconds - 1800,
            market: 'PLXY Perp',
            side: 'Liquidated Long',
            price: '1.0300',
            size: '1 000',
            pnl: 'Liquidation reward 0.2',
            txHash: '0x1d1000000000000000000000000000000000001d0',
          },
        ]}
      />
    )

    expect(screen.queryByRole('button', { name: 'Order History' })).not.toBeInTheDocument()
    expect(screen.queryByRole('button', { name: 'Transaction History' })).not.toBeInTheDocument()

    fireEvent.click(screen.getByRole('button', { name: 'History' }))
    expect(screen.getByText('#30')).toBeInTheDocument()
    expect(screen.getAllByText('1 999.67')).toHaveLength(1)
    expect(screen.getByText('Executed')).toBeInTheDocument()
    expect(screen.getByText('Failed: Slippage exceeded')).toBeInTheDocument()
    expect(screen.getByText('Deposit')).toBeInTheDocument()
    expect(screen.getByText('Add margin')).toBeInTheDocument()
    expect(screen.getByText('Liquidated')).toBeInTheDocument()
    expect(screen.getByText('Liquidation reward 0.2')).toBeInTheDocument()
    expect(screen.getByText('3m ago')).toBeInTheDocument()
    expect(screen.queryByText('Market')).not.toBeInTheDocument()
    expect(screen.getByRole('link', { name: 'Open full history on Plether Insights' })).toHaveAttribute(
      'href',
      `https://insights.plether.com/wallets/${V2_ACCOUNT.toLowerCase()}?tab=trades`
    )

    fireEvent.click(screen.getByRole('button', { name: /Failed/ }))
    expect(screen.getByText('Failed: Slippage exceeded')).toBeInTheDocument()
    expect(screen.queryByText('Deposit')).not.toBeInTheDocument()
    expect(screen.queryByText('#30')).not.toBeInTheDocument()

    fireEvent.click(screen.getByRole('button', { name: /Transfers/ }))
    expect(screen.getByText('Deposit')).toBeInTheDocument()
    expect(screen.getByText('Add margin')).toBeInTheDocument()
    expect(screen.queryByText('Failed: Slippage exceeded')).not.toBeInTheDocument()
    expect(screen.getByRole('link', { name: 'Open full history on Plether Insights' })).toHaveAttribute(
      'href',
      `https://insights.plether.com/wallets/${V2_ACCOUNT.toLowerCase()}?tab=events`
    )
  })

  it('links history rows directly to Plether Insights without a close breakdown modal', () => {
    const revealTxHash = '0x7500000000000000000000000000000000000000000000000000000000000001' as const

    render(
      <PerpsAccountPanel
        initialTab="history"
        isConnected
        tradeHistory={[{
          orderId: 75n,
          activityType: 'Close',
          time: '15:22',
          market: 'PLXY Perp',
          side: 'Close Long',
          price: '1.0412',
          size: '650',
          pnl: '+30',
          txHash: revealTxHash,
        }]}
      />
    )

    expect(screen.queryByRole('button', { name: 'View breakdown' })).not.toBeInTheDocument()
    expect(screen.queryByText('Details')).not.toBeInTheDocument()
    const txLink = screen.getByRole('link', { name: 'Open transaction on Plether Insights' })
    expect(txLink).toHaveAttribute('href', `https://insights.plether.com/tx/${revealTxHash}`)
    expect(txLink).toHaveTextContent('0x7500…0001')
    expect(screen.getByRole('button', { name: 'Copy tx hash' })).toBeInTheDocument()
  })

  it('fills current position and max with the exact PLXY order quantity', () => {
    render(
      <PerpsTradeTicket
        initialDirection="short"
        currentPosition={{
          exists: true,
          side: 0,
          direction: 'long',
          size: 1_500n * 10n ** 18n,
          entryPrice: 98300000n,
          marginAssets: 300000000n,
          unrealizedPnlAssets: 0n,
          maintenanceMarginAssets: 0n,
          liquidatable: false,
          estimatedNotionalAssets: 1499470000n,
          entryNotionalAssets: 1500000000n,
          dxyExposureAssets: 1553249999n,
        }}
      />
    )

    const currentPositionButton = screen.getByRole('button', { name: /Current Position/ })
    expect(currentPositionButton).toHaveTextContent('1 500')
    expect(currentPositionButton).toHaveTextContent('PLXY')

    fireEvent.click(screen.getByRole('button', { name: 'Max' }))

    expect(screen.getByRole('textbox')).toHaveValue('1 500')

    fireEvent.change(screen.getByRole('textbox'), { target: { value: '0' } })
    fireEvent.click(currentPositionButton)

    expect(screen.getByRole('textbox')).toHaveValue('1 500')
  })

  it('fills an opening Max from the lens quote', () => {
    mockIsConnected = true
    maxQuoteMocks.value = { ...maxQuoteMocks.value,
      quote: { maxSizeDelta: 700n * 10n ** 18n, preview: { valid: true } },
    }
    render(
      <PerpsTradeTicket
        enableLiveTrading
        initialOrderQuantity="0"
        oraclePriceRaw={100_000_000n}
        oraclePublishTime={Math.floor(Date.now() / 1_000)}
        availableToTradeRaw={100_000_000n}
        longOpenCapacityAssets={1_000_000_000n}
        minOpenNotionalAssets={100_000_000n}
        minNewPositionNotionalAssets={100_000_000n}
      />
    )

    fireEvent.click(screen.getByRole('button', { name: 'Max' }))

    expect(screen.getByRole('textbox', { name: 'Order quantity' })).toHaveValue('700')
    expect(screen.queryByText(/calculating executable max/i)).not.toBeInTheDocument()
  })

  it.each([
    ['loading', { quote: undefined, marginDelta: undefined, isPending: true }, 'Max'],
    ['failed', { quote: undefined, error: new Error('RPC unavailable') }, 'Max'],
    ['zero capacity', { quote: { maxSizeDelta: 0n, preview: { valid: false, invalidReason: 9 }, limitingReason: 9 } }, 'Max'],
  ])('disables Max when its quote is %s without using the old client estimate', (_state, value, label) => {
    mockIsConnected = true
    maxQuoteMocks.value = { ...maxQuoteMocks.value, ...value }
    render(<PerpsTradeTicket enableLiveTrading initialOrderQuantity="0"
      oraclePriceRaw={100_000_000n} oraclePublishTime={Math.floor(Date.now() / 1_000)}
      availableToTradeRaw={100_000_000n} />)
    expect(screen.getByRole('button', { name: label })).toBeDisabled()
    expect(screen.getByRole('textbox', { name: 'Order quantity' })).toHaveValue('0')
    if (_state === 'failed') expect(screen.getByText(/Maximum size quote failed/)).toBeInTheDocument()
  })

  it('keeps the zero-capacity message while refreshing the maximum', () => {
    mockIsConnected = true
    maxQuoteMocks.value = { ...maxQuoteMocks.value, quote: undefined, isFetching: true, isPending: true,
      displayQuote: { maxSizeDelta: 0n, preview: { valid: true } } }
    render(<PerpsTradeTicket enableLiveTrading initialOrderQuantity="0"
      oraclePriceRaw={100_000_000n} oraclePublishTime={Math.floor(Date.now() / 1_000)}
      availableToTradeRaw={100_000_000n} />)
    expect(screen.getByText('Available margin cannot fund an opening order at the selected leverage.')).toBeInTheDocument()
    expect(screen.getByRole('button', { name: 'Max' })).toBeDisabled()
  })

  it('reviews and commits the refreshed lens maximum after validating its funded preview', async () => {
    mockIsConnected = true
    identityMocks.isAaManifestConfigured = true
    wagmiMocks.readContractsData = [{ status: 'success', result: { valid: true } }]
    const base = await perpsTradingMocks.prepareOrder() as PreparedPerpsOrderV3
    const prepared = { ...base, request: { ...base.request, sizeDelta: 300n * 10n ** 18n, marginDelta: 65_000_000n } }
    let resolveReview!: (order: PreparedPerpsOrderV3) => void
    perpsTradingMocks.prepareOrder.mockReset().mockReturnValue(new Promise<PreparedPerpsOrderV3>((resolve) => { resolveReview = resolve }))
    perpsTradingMocks.commitOrder.mockReturnValue(new Promise(() => {}))
    render(<PerpsTradeTicket
      enableLiveTrading initialOrderQuantity="0"
      oraclePriceRaw={100_000_000n} oraclePublishTime={Math.floor(Date.now() / 1_000)}
      availableToTradeRaw={100_000_000n} longOpenCapacityAssets={1_000_000_000n}
      minOpenNotionalAssets={100_000_000n} minNewPositionNotionalAssets={100_000_000n}
    />)

    fireEvent.click(screen.getByRole('button', { name: 'Max' }))
    expect(screen.getByRole('textbox', { name: 'Order quantity' })).toHaveValue('400')
    await waitFor(() => expect(screen.getByRole('button', { name: 'Review Long' })).toBeEnabled())
    fireEvent.click(screen.getByRole('button', { name: 'Review Long' }))
    await waitFor(() => expect(perpsTradingMocks.prepareOrder).toHaveBeenCalledOnce())
    expect(perpsTradingMocks.prepareOrder).toHaveBeenCalledWith(expect.objectContaining({
      sizeDelta: 400n * 10n ** 18n, maxSize: true,
    }))
    const dialog = screen.getByRole('dialog')
    expect(within(dialog).getByRole('button', { name: 'Checking order…' })).toBeDisabled()
    await act(async () => resolveReview(prepared))
    expect(screen.getByRole('textbox', { name: 'Order quantity', hidden: true })).toHaveValue('300')
    expect(within(dialog).getByText(/Max adjusted from 400 to 300 PLXY/)).toBeInTheDocument()
    expect(within(dialog).getByRole('button', { name: 'Confirm commit' })).toBeEnabled()
    fireEvent.click(within(dialog).getByRole('button', { name: 'Confirm commit' }))
    expect(perpsTradingMocks.commitOrder).toHaveBeenCalledWith(expect.objectContaining({
      sizeDelta: 300n * 10n ** 18n, preparedOrder: prepared,
    }))
    const commitInput = perpsTradingMocks.commitOrder.mock.calls[0][0]
    const included = { account: V2_ACCOUNT, clientOrderId: prepared.request.clientOrderId,
      hash: V2_RECEIPT_HASH, orderId: 42n }
    await act(async () => { commitInput.onIncluded(included) })
    expect(screen.getByRole('textbox', { name: 'Order quantity', hidden: true })).toHaveValue('0')
    expect(screen.getByRole('button', { name: 'Max', hidden: true })).toHaveAttribute('aria-pressed', 'false')
    fireEvent.keyDown(document, { key: 'Escape' })
    expect(screen.getByRole('textbox', { name: 'Order quantity' })).toHaveValue('0')
    expect(screen.getByRole('button', { name: 'Review Long' })).toBeDisabled()
    fireEvent.change(screen.getByRole('textbox', { name: 'Order quantity' }), { target: { value: '200' } })
    await act(async () => { commitInput.onIncluded(included) })
    expect(screen.getByRole('textbox', { name: 'Order quantity' })).toHaveValue('200')
  })

  it('clears Max intent when the quantity is edited manually', async () => {
    mockIsConnected = true
    identityMocks.isAaManifestConfigured = true
    wagmiMocks.readContractsData = [{ status: 'success', result: { valid: true } }]
    render(<PerpsTradeTicket
      enableLiveTrading initialOrderQuantity="0"
      oraclePriceRaw={100_000_000n} oraclePublishTime={Math.floor(Date.now() / 1_000)}
      availableToTradeRaw={100_000_000n} longOpenCapacityAssets={1_000_000_000n}
    />)
    fireEvent.click(screen.getByRole('button', { name: 'Max' }))
    fireEvent.change(screen.getByRole('textbox', { name: 'Order quantity' }), { target: { value: '300' } })
    await waitFor(() => expect(screen.getByRole('button', { name: 'Review Long' })).toBeEnabled())
    await waitFor(() => expect(screen.getByRole('button', { name: 'Review Long' })).toBeEnabled())
    fireEvent.click(screen.getByRole('button', { name: 'Review Long' }))
    await waitFor(() => expect(perpsTradingMocks.prepareOrder).toHaveBeenCalledWith(expect.objectContaining({
      sizeDelta: 300n * 10n ** 18n, maxSize: undefined,
    })))
    expect(screen.getByRole('textbox', { name: 'Order quantity', hidden: true })).toHaveValue('300')
  })

  it('ignores a Max result delivered after the review is cancelled', async () => {
    mockIsConnected = true
    identityMocks.isAaManifestConfigured = true
    wagmiMocks.readContractsData = [{ status: 'success', result: { valid: true } }]
    const prepared = await perpsTradingMocks.prepareOrder() as PreparedPerpsOrderV3
    let resolveReview!: (order: PreparedPerpsOrderV3) => void
    perpsTradingMocks.prepareOrder.mockReset().mockReturnValue(new Promise<PreparedPerpsOrderV3>((resolve) => { resolveReview = resolve }))
    render(<PerpsTradeTicket
      enableLiveTrading initialOrderQuantity="0"
      oraclePriceRaw={100_000_000n} oraclePublishTime={Math.floor(Date.now() / 1_000)}
      availableToTradeRaw={100_000_000n} longOpenCapacityAssets={1_000_000_000n}
    />)
    fireEvent.click(screen.getByRole('button', { name: 'Max' }))
    await waitFor(() => expect(screen.getByRole('button', { name: 'Review Long' })).toBeEnabled())
    fireEvent.click(screen.getByRole('button', { name: 'Review Long' }))
    await waitFor(() => expect(perpsTradingMocks.prepareOrder).toHaveBeenCalledOnce())
    fireEvent.click(within(screen.getByRole('dialog')).getByRole('button', { name: 'Cancel' }))
    expect(perpsTradingMocks.prepareOrder.mock.calls[0][0].signal.aborted).toBe(true)
    await act(async () => resolveReview(prepared))
    expect(screen.getByRole('textbox', { name: 'Order quantity' })).toHaveValue('400')
  })

  it('shows protected margin and exact shortfall without enabling confirmation', async () => {
    mockIsConnected = true
    identityMocks.isAaManifestConfigured = true
    wagmiMocks.readContractsData = [{
      status: 'success',
      result: { valid: true },
    }]
    const reviewSummary = {
      requiredMarginAssets: 30_000_000n,
      executionBountyAssets: 10_000n,
      requiredFundingAssets: 30_010_000n,
      availableFundingAssets: 20_020_000n,
      worstPostLeverageBps: 50_000n,
      reviewedBlockNumber: 123n,
      reviewedBlockHash: `0x${'56'.repeat(32)}` as `0x${string}`,
      reviewedPrice: 100_000_000n,
      currentAssessment: {
        executionFeeAssets: 40_000n,
        vpiAssets: 1_000_000n,
      } as PerpsExecutionAssessment,
    }
    const reviewedPreparedOrder = {
      account: V2_ACCOUNT,
      manifestVersion: 'perps-aa-arbitrum-sepolia-v2',
      orderRouter: '0x1111111111111111111111111111111111111111',
      orderLifecycleBook: '0x2222222222222222222222222222222222222222',
      request: {
        clientOrderId: V2_CLIENT_ORDER_ID,
        side: 0,
        sizeDelta: 100n * 10n ** 18n,
        marginDelta: 30_000_000n,
        targetPrice: 100_100_000n,
        isClose: false,
        bounds: {
          submitBy: BigInt(Math.floor(Date.now() / 1_000) + 60), executionWindowSeconds: 60,
          allowedExecutionModes: 1,
          expectedConfigHash: `0x${'34'.repeat(32)}`,
          maxExecutionBountyAssets: 10_000n,
          maxExecutionNotionalAssets: (1n << 256n) - 1n,
          maxGrossAccountDebitAssets: (1n << 256n) - 1n,
          maxActionChargeAssets: (1n << 256n) - 1n,
          maxExplicitFeesAssets: (1n << 256n) - 1n,
          maxPostPositionSize: (1n << 256n) - 1n,
          minPostSettlementBalanceAssets: 0n,
          minPostPositionEquityAssets: 0n,
          maxPostLeverageBps: 0xffff_ffff,
        },
      },
      executionBountyAssets: 10_000n,
      reviewedBlockNumber: 123n,
      reviewedBlockHash: `0x${'56'.repeat(32)}`,
      reviewedPrice: 100_000_000n,
      protection: {
        submitBy: BigInt(Math.floor(Date.now() / 1_000) + 60), executionWindowSeconds: 60,
        executionMode: 1,
        executionBountyAssets: 10_000n,
      },
      reviewSummary,
    } satisfies PreparedPerpsOrderV3
    perpsTradingMocks.prepareOrder.mockRejectedValueOnce(
      new PerpsOrderFundingShortfallError(
        { preparedOrder: reviewedPreparedOrder, reviewSummary },
        9_990_000n
      )
    )

    render(
      <PerpsTradeTicket
        enableLiveTrading
        initialReviewOpen
        initialOrderQuantity="100"
        oraclePriceRaw={100_000_000n}
        oraclePublishTime={Math.floor(Date.now() / 1_000)}
        availableToTradeRaw={20_020_000n}
      />
    )

    const dialog = screen.getByRole('dialog')
    await waitFor(() => {
      expect(within(dialog).getByText(/Deposit 9.99 USDG more or reduce the order/)).toBeInTheDocument()
    })
    expect(within(dialog).getByText('Required margin').closest('div')).toHaveTextContent('30.0USDG')
    expect(within(dialog).queryByText('Total funding required')).not.toBeInTheDocument()
    expect(within(dialog).queryByText('Available account funding')).not.toBeInTheDocument()
    expect(within(dialog).getByText('Highest reviewed leverage').closest('div')).toHaveTextContent('5x')
    expect(within(dialog).getByRole('button', { name: 'Confirm commit' })).toBeDisabled()
  })

  it('shows the exact rejected review leverage and a blocking reason beside confirmation', async () => {
    mockIsConnected = true
    identityMocks.isAaManifestConfigured = true
    wagmiMocks.readContractsData = [{ status: 'success', result: {
      valid: true, executionPrice: 100_000_000n,
      postSize: 100n * 10n ** 18n, postMarginAssets: 20_120_724n,
    } }]
    const error = new PerpsOrderReviewError({
      requiredMarginAssets: 20_000_000n, executionBountyAssets: 10_000n,
      requiredFundingAssets: 20_010_000n, availableFundingAssets: 100_000_000n,
      worstPostLeverageBps: 50_001n, reviewedBlockNumber: 123n,
      reviewedBlockHash: `0x${'56'.repeat(32)}`, reviewedPrice: 100_000_000n,
      currentAssessment: { postLeverageBps: 49_700n } as PerpsExecutionAssessment,
    }, new Error('Highest reviewed leverage is 5.0001x, above your selected 5x limit.'))
    perpsTradingMocks.prepareOrder.mockRejectedValue(error)
    render(<PerpsTradeTicket enableLiveTrading initialReviewOpen initialOrderQuantity="100"
      oraclePriceRaw={100_000_000n} oraclePublishTime={Math.floor(Date.now() / 1_000)}
      availableToTradeRaw={100_000_000n} />)
    const dialog = screen.getByRole('dialog')
    await waitFor(() => {
      expect(within(dialog).getByText('Highest reviewed leverage').closest('div')).toHaveTextContent('5.0001x')
    })
    const errors = within(dialog).getAllByText(error.message)
    expect(errors.some(element => element.closest('details') === null)).toBe(true)
    expect(within(dialog).getByRole('button', { name: 'Confirm commit' })).toBeDisabled()
  })

  it.each(['reduce-only', 'opposite direction', 'full close'])(
    'replaces opening controls with remaining leverage for %s', async (kind) => {
      mockIsConnected = true
      identityMocks.isAaManifestConfigured = true
      const fullClose = kind === 'full close'
      wagmiMocks.readContractsData = [{ status: 'success', result: {
        valid: true, invalidReason: 0, executionPrice: 100_000_000n,
        remainingSize: fullClose ? 0n : 100n * 10n ** 18n,
        remainingMargin: fullClose ? 0n : 20_120_724n,
      } }]
      const original = await perpsTradingMocks.prepareOrder() as PreparedPerpsOrderV3
      const reviewSummary = {
        commitmentCarryAssets: 1_250_000n,
        requiredMarginAssets: 0n, executionBountyAssets: 200_000n,
        requiredFundingAssets: 200_000n, availableFundingAssets: 100_000_000n,
        worstPostLeverageBps: fullClose ? 0n : 50_300n,
        reviewedBlockNumber: 123n, reviewedBlockHash: original.reviewedBlockHash,
        reviewedPrice: 100_000_000n,
        currentAssessment: {
          executionFeeAssets: 0n, frozenSpreadAssets: 0n, postSettlementBalanceAssets: 12_345_000n, postTraderClaimAssets: 2_000_000n,
          postPositionSize: fullClose ? 0n : 100n * 10n ** 18n,
          postLeverageBps: fullClose ? 0n : 49_700n,
        } as PerpsExecutionAssessment,
      }
      perpsTradingMocks.prepareOrder.mockReset().mockResolvedValue({
        ...original, reviewSummary,
        request: { ...original.request, isClose: true, marginDelta: 0n, sizeDelta: 100n * 10n ** 18n },
      })
      render(<PerpsTradeTicket enableLiveTrading initialReviewOpen initialOrderQuantity="100"
        initialReduceOnly={kind === 'reduce-only'} initialDirection={kind === 'reduce-only' ? 'long' : 'short'}
        initialLeverage={5} oraclePriceRaw={100_000_000n}
        oraclePublishTime={Math.floor(Date.now() / 1_000)} availableToTradeRaw={100_000_000n}
        minOpenNotionalAssets={0n} minNewPositionNotionalAssets={0n}
        currentPosition={{ exists: true, side: 0, direction: 'long',
          size: (fullClose ? 100n : 200n) * 10n ** 18n, entryPrice: 100_000_000n,
          marginAssets: 40_000_000n, estimatedNotionalAssets: 200_000_000n,
          unrealizedPnlAssets: 0n, maintenanceMarginAssets: 0n, liquidatable: false,
        }} />)
      expect(screen.queryByLabelText('Leverage')).not.toBeInTheDocument()
      expect(screen.queryByLabelText(/Intraday leverage/)).not.toBeInTheDocument()
      expect(screen.getByText('Current leverage').closest('div')).toHaveTextContent('5x')
      const dialog = screen.getByRole('dialog')
      await waitFor(() => {
        expect(within(dialog).getByText('Estimated remaining leverage').closest('div'))
          .toHaveTextContent(fullClose ? 'Position closed' : '5.03x')
      })
      expect(within(dialog).getByRole('button', { name: 'Confirm commit' })).toBeEnabled()
      expect(perpsTradingMocks.prepareOrder).toHaveBeenCalledWith(expect.objectContaining({ isClose: true, marginAssets: 0n }))
      expect(within(dialog).getByText('Commitment carry').closest('div')).toHaveTextContent('1.25USDG')
      expect(within(dialog).queryByText(/Carry collected when the order is committed/)).not.toBeInTheDocument()
      expect(within(dialog).getByText('USDG after execution').closest('div')).toHaveTextContent('12.3USDG')
      expect(within(dialog).getByText('Estimated fee').closest('div')).toHaveTextContent('0.0USDG')
    }
  )

  it('opens Deposit after an empty account connects and Privy closes, without reopening after Cancel', () => {
    walletMocks.modalOpen = true
    const view = render(<PerpsTradeTicket enableLiveTrading autoDepositOnConnect />)
    expect(screen.queryByText('Deposit margin')).not.toBeInTheDocument()
    view.rerender(<PerpsTradeTicket enableLiveTrading autoDepositOnConnect settlementBalanceAssetsRaw={0n} />)
    expect(screen.queryByText('Deposit margin')).not.toBeInTheDocument()
    walletMocks.modalOpen = false
    view.rerender(<PerpsTradeTicket enableLiveTrading autoDepositOnConnect settlementBalanceAssetsRaw={0n} />)
    expect(screen.getByText('Deposit margin')).toBeInTheDocument()
    fireEvent.click(within(screen.getByRole('dialog')).getByRole('button', { name: 'Cancel' }))
    view.rerender(<PerpsTradeTicket enableLiveTrading autoDepositOnConnect settlementBalanceAssetsRaw={0n} />)
    expect(screen.queryByRole('dialog', { name: 'Deposit margin' })).not.toBeInTheDocument()
    expect(perpsTradingMocks.depositMargin).not.toHaveBeenCalled()
    expect(perpsTradingMocks.fundTradingAccount).not.toHaveBeenCalled()
  })

  it('does not prompt a funded account even when available buying power is zero', () => {
    render(<PerpsTradeTicket enableLiveTrading autoDepositOnConnect
      availableToTradeRaw={0n} settlementBalanceAssetsRaw={1n} />)
    expect(screen.queryByText('Deposit margin')).not.toBeInTheDocument()
  })

  it('offers mock USDG from the Sepolia deposit modal and switches to the existing funding flow', () => {
    useSettingsStore.setState({ sepoliaWelcomeDismissed: true })
    render(<PerpsTradeTicket enableLiveTrading autoDepositOnConnect settlementBalanceAssetsRaw={0n} />)
    const notice = screen.getByRole('complementary', { name: 'Sepolia test funds' })
    expect(notice).toHaveClass('text-app-bg', 'bg-brand-yellow')
    expect(notice).toHaveTextContent('Test funds have no real value.')
    fireEvent.click(within(notice).getByRole('button', { name: 'Get mock USDG' }))
    expect(screen.queryByRole('dialog', { name: 'Deposit margin' })).not.toBeInTheDocument()
    expect(useSettingsStore.getState().sepoliaWelcomeDismissed).toBe(false)
    expect(perpsTradingMocks.depositMargin).not.toHaveBeenCalled()
    expect(perpsTradingMocks.fundTradingAccount).not.toHaveBeenCalled()
  })

  it('does not offer mock USDG in the mainnet deposit modal', () => {
    deploymentMocks.sepolia = false
    render(<PerpsTradeTicket enableLiveTrading autoDepositOnConnect settlementBalanceAssetsRaw={0n} />)
    expect(screen.getByText('Deposit margin')).toBeInTheDocument()
    expect(screen.queryByRole('button', { name: 'Get mock USDG' })).not.toBeInTheDocument()
  })

  it('does not offer mock USDG in the withdraw modal', () => {
    render(<PerpsTradeTicket enableLiveTrading withdrawableAssetsRaw={1_000_000n} />)
    fireEvent.click(screen.getByRole('button', { name: 'Withdraw' }))
    expect(screen.getByText('Withdraw margin')).toBeInTheDocument()
    expect(screen.queryByRole('button', { name: 'Get mock USDG' })).not.toBeInTheDocument()
  })

  it('keeps free-margin deposits separate from live position margin and leverage', () => {
    mockIsConnected = true

    render(
      <PerpsTradeTicket
        enableLiveTrading
        oraclePriceRaw={100_000_000n}
        walletAssetsRaw={1000000000n}
        settlementBalanceAssetsRaw={1000000000n}
        currentPosition={{
          exists: true,
          side: 0,
          direction: 'long',
          size: 2_000n * 10n ** 18n,
          entryPrice: 100_000_000n,
          marginAssets: 400000000n,
          unrealizedPnlAssets: 0n,
          maintenanceMarginAssets: 0n,
          liquidatable: false,
          estimatedNotionalAssets: 2000000000n,
          entryNotionalAssets: 2000000000n,
          dxyExposureAssets: 2000000000n,
        }}
      />
    )

    fireEvent.click(screen.getByRole('button', { name: 'Deposit' }))

    expect(screen.getByText('Deposit margin')).toBeInTheDocument()
    expect(screen.getByText('Position margin')).toBeInTheDocument()
    expect(screen.getByText(/Deposit and withdraw change free margin only/i)).toBeInTheDocument()
    expect(screen.queryByText('Current leverage')).not.toBeInTheDocument()
    const positionMarginRow = within(screen.getByRole('dialog')).getByText('Position margin').closest('div')!
    expect(within(positionMarginRow).getByText('400')).toBeVisible()

    fireEvent.change(screen.getByDisplayValue(''), { target: { value: '500' } })

    expect(within(positionMarginRow).getByText('400')).toBeVisible()
    expect(within(positionMarginRow).queryByText('900')).not.toBeInTheDocument()
    expect(screen.queryByText('Resulting leverage')).not.toBeInTheDocument()
    expect(screen.queryByText('2.22x')).not.toBeInTheDocument()
    expect(perpsTradingMocks.depositMargin).not.toHaveBeenCalled()
    expect(perpsTradingMocks.addPositionMargin).not.toHaveBeenCalled()
  })

  it.each([
    { action: 'withdraw', label: 'Withdraw', raw: 200_056_366_789n, input: '200056.366789' },
    { action: 'deposit', label: 'Deposit', raw: 200_056_366_789n, input: '200056.366789' },
    { action: 'withdraw', label: 'Withdraw', raw: 1n, input: '0.000001' },
    { action: 'deposit', label: 'Deposit', raw: 1n, input: '0.000001' },
  ])('uses the exact $input USDG balance for $action Max', async ({ action, label, raw, input }) => {
    mockIsConnected = true
    identityMocks.isAaManifestConfigured = true
    render(
      <PerpsTradeTicket enableLiveTrading withdrawableAssetsRaw={raw}
        ownerWalletAssetsRaw={0n} tradingAccountAssetsRaw={raw} />
    )
    fireEvent.click(screen.getByRole('button', { name: label }))
    const dialog = screen.getByRole('dialog')
    fireEvent.click(within(dialog).getByRole('button', { name: /Max:/ }))
    const amountInput = within(dialog).getByRole('textbox', { name: 'Amount' })
    expect(amountInput).toHaveValue(input)
    fireEvent.blur(amountInput)
    expect(amountInput).toHaveValue(formatQuantityInput(input))
    fireEvent.focus(amountInput)
    expect(amountInput).toHaveValue(input)
    expect(within(dialog).queryByText(/Amount exceeds/)).not.toBeInTheDocument()
    expect(within(dialog).getByRole('button', { name: label })).toBeEnabled()
    fireEvent.click(within(dialog).getByRole('button', { name: label }))
    await waitFor(() => {
      if (action === 'withdraw') expect(perpsTradingMocks.withdrawMargin).toHaveBeenCalledWith(raw)
      else expect(perpsTradingMocks.depositMargin).toHaveBeenCalledWith(raw, undefined, 'account')
    })
    expect(perpsTradingMocks.fundTradingAccount).not.toHaveBeenCalled()
  })

  it('combines owner and Trading Account USDG in the supported deposit flow', () => {
    mockIsConnected = true
    identityMocks.isAaManifestConfigured = true

    render(
      <PerpsTradeTicket
        enableLiveTrading
        availableToTradeRaw={0n}
        availableToTradeAmount="0"
        ownerWalletAssetsRaw={100000000000n}
        tradingAccountAssetsRaw={100000000000n}
      />
    )

    fireEvent.click(screen.getByRole('button', { name: 'Deposit' }))

    const dialog = screen.getByRole('dialog')
    expect(within(dialog).getByText('Available to deposit')).toBeInTheDocument()
    expect(within(dialog).getByText('Available to trade')).toBeInTheDocument()
    expect(within(dialog).getByText('Owner Wallet USDG')).toBeInTheDocument()
    expect(within(dialog).queryByText('Trading Account balance')).not.toBeInTheDocument()
    expect(within(dialog).getByText('Trading Account USDG')).toBeInTheDocument()
    expect(within(dialog).getByRole('button', { name: /Max:/ })).toHaveTextContent('200 000')
  })

  it.each(['Owner Wallet', 'Trading Account'] as const)('uses the selected %s source on the wallet-paid deposit', async source => {
    mockIsConnected = true
    identityMocks.isAaManifestConfigured = true
    identityMocks.paysEthFromWallet = true
    perpsTradingMocks.depositMarginFromOwnerWallet.mockResolvedValue('0xownerdeposit')
    perpsTradingMocks.depositMargin.mockResolvedValue('0xaccountdeposit')
    render(<PerpsTradeTicket enableLiveTrading availableToTradeRaw={0n}
      ownerWalletAssetsRaw={10_000_000n} tradingAccountAssetsRaw={2_000_000n} />)
    fireEvent.click(screen.getByRole('button', { name: 'Deposit' }))
    const dialog = within(screen.getByRole('dialog'))
    expect(dialog.getByRole('radio', { name: 'Owner Wallet' })).toBeChecked()
    if (source === 'Trading Account') fireEvent.click(dialog.getByRole('radio', { name: source }))
    fireEvent.change(dialog.getByRole('textbox', { name: 'Amount' }), { target: { value: '1' } })
    expect(dialog.queryByRole('button', { name: 'Transfer & deposit' })).not.toBeInTheDocument()
    fireEvent.click(dialog.getByRole('button', { name: 'Deposit' }))
    if (source === 'Owner Wallet') {
      await waitFor(() => expect(perpsTradingMocks.depositMarginFromOwnerWallet).toHaveBeenCalledWith(1_000_000n, expect.any(Function)))
      expect(perpsTradingMocks.depositMargin).not.toHaveBeenCalled()
    } else {
      await waitFor(() => expect(perpsTradingMocks.depositMargin).toHaveBeenCalledWith(1_000_000n, undefined, 'account', expect.any(Function)))
      expect(perpsTradingMocks.depositMarginFromOwnerWallet).not.toHaveBeenCalled()
    }
    expect(perpsTradingMocks.fundTradingAccount).not.toHaveBeenCalled()
  })

  it.each(['Owner Wallet', 'Trading Account'] as const)('supports EIP-3009 owner authorization and Trading Account deposits when EIP-712 domain is pinned (%s)', async source => {
    mockIsConnected = true
    identityMocks.isAaManifestConfigured = true
    identityMocks.settlementTokenSupportsEip3009 = true
    identityMocks.settlementTokenEip712Name = 'Global Dollar'
    identityMocks.settlementTokenEip712Version = '1'
    perpsTradingMocks.depositMargin.mockResolvedValue('0xdeposit')
    render(<PerpsTradeTicket enableLiveTrading availableToTradeRaw={0n}
      ownerWalletAssetsRaw={10_000_000n} tradingAccountAssetsRaw={2_000_000n} />)
    fireEvent.click(screen.getByRole('button', { name: 'Deposit' }))
    const dialog = within(screen.getByRole('dialog'))
    expect(dialog.getByRole('radio', { name: 'Owner Wallet' })).toBeChecked()
    if (source === 'Trading Account') fireEvent.click(dialog.getByRole('radio', { name: source }))
    fireEvent.change(dialog.getByRole('textbox', { name: 'Amount' }), { target: { value: '1' } })
    fireEvent.click(dialog.getByRole('button', { name: 'Deposit' }))
    await waitFor(() => expect(perpsTradingMocks.depositMargin).toHaveBeenCalledWith(
      1_000_000n,
      undefined,
      source === 'Owner Wallet' ? 'owner' : 'account',
    ))
    expect(perpsTradingMocks.fundTradingAccount).not.toHaveBeenCalled()
    expect(await dialog.findByText('Margin Account funded')).toBeVisible()
    expect(dialog.getByText(/1 USDG has been deposited into your Plether Margin Account/i)).toBeVisible()
    expect(dialog.getByText('Arbitrum transaction')).toBeVisible()
    fireEvent.click(dialog.getByRole('button', { name: 'Start trading' }))
    expect(screen.queryByRole('dialog')).not.toBeInTheDocument()
  })

  it('falls back to Trading Account transfer flow if EIP-3009 flag is set without EIP-712 domain metadata', async () => {
    mockIsConnected = true
    identityMocks.isAaManifestConfigured = true
    identityMocks.settlementTokenSupportsEip3009 = true
    identityMocks.settlementTokenEip712Name = null
    identityMocks.settlementTokenEip712Version = null
    perpsTradingMocks.fundTradingAccount.mockResolvedValue('0xtransfer')
    perpsTradingMocks.depositMargin.mockResolvedValue('0xdeposit')
    render(<PerpsTradeTicket enableLiveTrading availableToTradeRaw={0n}
      ownerWalletAssetsRaw={10_000_000n} tradingAccountAssetsRaw={0n} />)
    fireEvent.click(screen.getByRole('button', { name: 'Deposit' }))
    const dialog = within(screen.getByRole('dialog'))
    fireEvent.change(dialog.getByRole('textbox', { name: 'Amount' }), { target: { value: '1' } })
    fireEvent.click(dialog.getByRole('button', { name: 'Transfer & deposit' }))
    await waitFor(() => {
      expect(perpsTradingMocks.fundTradingAccount).toHaveBeenCalledWith(1_000_000n)
      expect(perpsTradingMocks.depositMargin).toHaveBeenCalledWith(1_000_000n, undefined, 'account')
    })
  })

  it('uses direct Owner Wallet depositFor in Pay-from-wallet mode even when EIP-3009 is pinned', async () => {
    mockIsConnected = true
    identityMocks.isAaManifestConfigured = true
    identityMocks.paysEthFromWallet = true
    identityMocks.settlementTokenSupportsEip3009 = true
    identityMocks.settlementTokenEip712Name = 'Global Dollar'
    identityMocks.settlementTokenEip712Version = '1'
    perpsTradingMocks.depositMarginFromOwnerWallet.mockResolvedValue('0xownerdeposit')
    render(<PerpsTradeTicket enableLiveTrading availableToTradeRaw={0n}
      ownerWalletAssetsRaw={10_000_000n} tradingAccountAssetsRaw={0n} />)
    fireEvent.click(screen.getByRole('button', { name: 'Deposit' }))
    const dialog = within(screen.getByRole('dialog'))
    fireEvent.change(dialog.getByRole('textbox', { name: 'Amount' }), { target: { value: '1' } })
    fireEvent.click(dialog.getByRole('button', { name: 'Deposit' }))
    await waitFor(() => expect(perpsTradingMocks.depositMarginFromOwnerWallet).toHaveBeenCalledWith(1_000_000n, expect.any(Function)))
    expect(perpsTradingMocks.depositMargin).not.toHaveBeenCalled()
  })

  it('defaults deposit source to Trading Account when Owner Wallet balance is zero and Trading Account holds USDG', async () => {
    mockIsConnected = true
    identityMocks.isAaManifestConfigured = true
    identityMocks.settlementTokenSupportsEip3009 = true
    identityMocks.settlementTokenEip712Name = 'Global Dollar'
    identityMocks.settlementTokenEip712Version = '1'
    perpsTradingMocks.depositMargin.mockResolvedValue('0xdeposit')
    render(<PerpsTradeTicket enableLiveTrading availableToTradeRaw={0n}
      ownerWalletAssetsRaw={0n} tradingAccountAssetsRaw={2_000_000n} />)
    fireEvent.click(screen.getByRole('button', { name: 'Deposit' }))
    const dialog = within(screen.getByRole('dialog'))
    expect(dialog.getByRole('radio', { name: 'Trading Account' })).toBeChecked()
    fireEvent.change(dialog.getByRole('textbox', { name: 'Amount' }), { target: { value: '1' } })
    fireEvent.click(dialog.getByRole('button', { name: 'Deposit' }))
    await waitFor(() => expect(perpsTradingMocks.depositMargin).toHaveBeenCalledWith(1_000_000n, undefined, 'account'))
  })

  it('transfers only the Trading Account shortfall before depositing margin', async () => {
    mockIsConnected = true
    identityMocks.isAaManifestConfigured = true
    perpsTradingMocks.fundTradingAccount.mockResolvedValue('0xtransfer')
    perpsTradingMocks.depositMargin.mockResolvedValue('0xdeposit')

    render(
      <PerpsTradeTicket
        enableLiveTrading
        availableToTradeRaw={0n}
        availableToTradeAmount="0"
        ownerWalletAssetsRaw={100000000000n}
        tradingAccountAssetsRaw={25000000000n}
      />
    )

    fireEvent.click(screen.getByRole('button', { name: 'Deposit' }))
    const dialog = screen.getByRole('dialog')
    fireEvent.change(within(dialog).getByRole('textbox'), {
      target: { value: '50 000' },
    })

    const fundingNotice = within(dialog).getByText(/requires ETH for network gas/i)
    expect(fundingNotice.parentElement).toHaveTextContent('Transfer')
    expect(fundingNotice.parentElement).toHaveTextContent('25 000')
    expect(fundingNotice.parentElement).toHaveTextContent('from Owner Wallet')
    fireEvent.click(within(dialog).getByRole('button', { name: 'Transfer & deposit' }))

    await waitFor(() => {
      expect(perpsTradingMocks.fundTradingAccount).toHaveBeenCalledWith(25000000000n)
      expect(perpsTradingMocks.depositMargin).toHaveBeenCalledWith(
        50000000000n,
        undefined,
        'account'
      )
    })
  })

  it('does not transfer twice when the sponsored deposit needs a retry', async () => {
    mockIsConnected = true
    identityMocks.isAaManifestConfigured = true
    perpsTradingMocks.fundTradingAccount.mockResolvedValue('0xtransfer')
    perpsTradingMocks.depositMargin
      .mockRejectedValueOnce(new Error('Sponsorship is temporarily unavailable.'))
      .mockResolvedValueOnce('0xdeposit')

    render(
      <PerpsTradeTicket
        enableLiveTrading
        availableToTradeRaw={0n}
        availableToTradeAmount="0"
        ownerWalletAssetsRaw={50000000000n}
        tradingAccountAssetsRaw={0n}
      />
    )

    fireEvent.click(screen.getByRole('button', { name: 'Deposit' }))
    const dialog = screen.getByRole('dialog')
    fireEvent.change(within(dialog).getByRole('textbox'), {
      target: { value: '50 000' },
    })
    fireEvent.click(within(dialog).getByRole('button', { name: 'Transfer & deposit' }))

    expect(await within(dialog).findByText(/The transfer succeeded, but the Margin Account deposit failed/))
      .toBeInTheDocument()
    fireEvent.click(within(dialog).getByRole('button', { name: 'Deposit' }))

    await waitFor(() => {
      expect(perpsTradingMocks.depositMargin).toHaveBeenCalledTimes(2)
    })
    expect(perpsTradingMocks.fundTradingAccount).toHaveBeenCalledTimes(1)
  })

  it('uses the engine new-position minimum when opening from zero', () => {
    mockIsConnected = true

    render(
      <PerpsTradeTicket
        enableLiveTrading
        initialDirection="long"
        initialOrderQuantity="100"
        oraclePriceRaw={98434897n}
        oraclePublishTime={1781267148}
        minOpenNotionalAssets={100000000n}
        minNewPositionNotionalAssets={1000000000n}
      />
    )

    expect(screen.getByText('Minimum new position is 1 100 PLXY (1 117.22 USDG).')).toBeInTheDocument()
    expect(screen.getByRole('button', { name: 'Review Long' })).toBeDisabled()
  })

  it('explains skew-limited capacity and directs a new trader to the opposing side', () => {
    mockIsConnected = true

    render(
      <PerpsTradeTicket
        enableLiveTrading
        initialDirection="long"
        initialOrderQuantity="1 000"
        oraclePriceRaw={100_000_000n}
        oraclePublishTime={1_781_267_148}
        longOpenCapacityAssets={0n}
        shortOpenCapacityAssets={2_000_000_000n}
        minOpenNotionalAssets={100_000_000n}
        minNewPositionNotionalAssets={1_000_000_000n}
      />
    )

    expect(screen.getByText(
      'Long PLXY Perp positions are temporarily unavailable because there is not enough remaining Long capacity to fit the minimum position size of 1 000 USDG. Opening more Long exposure would worsen the market imbalance. You can open a Short PLXY Perp position instead, which helps rebalance the market.'
    )).toBeInTheDocument()
    expect(screen.getByRole('button', { name: 'Review Long' })).toBeDisabled()
  })

  it('tells a trader with an existing position to close it before switching sides', () => {
    mockIsConnected = true

    render(
      <PerpsTradeTicket
        enableLiveTrading
        initialDirection="long"
        initialOrderQuantity="100"
        oraclePriceRaw={100_000_000n}
        oraclePublishTime={1_781_267_148}
        longOpenCapacityAssets={0n}
        shortOpenCapacityAssets={2_000_000_000n}
        minOpenNotionalAssets={100_000_000n}
        minNewPositionNotionalAssets={1_000_000_000n}
        currentPosition={{
          exists: true,
          side: 0,
          direction: 'long',
          size: 1_000_000_000_000_000_000_000n,
          entryPrice: 100_000_000n,
          marginAssets: 100_000_000n,
          unrealizedPnlAssets: 0n,
          maintenanceMarginAssets: 10_000_000n,
          liquidatable: false,
          estimatedNotionalAssets: 1_000_000_000n,
          dxyExposureAssets: 1_000_000_000n,
        }}
      />
    )

    expect(screen.getByText(
      'Long PLXY Perp positions are temporarily unavailable because there is not enough remaining Long capacity to fit the minimum increase size of 100 USDG. Opening more Long exposure would worsen the market imbalance. You can reduce or close your current Long position. After closing it, you can open a Short PLXY Perp position, which helps rebalance the market.'
    )).toBeInTheDocument()
    expect(screen.getByRole('button', { name: 'Review Long' })).toBeDisabled()
  })

  it('explains when a pending full close already reserves the position', () => {
    mockIsConnected = true
    const fullPositionSize = 1526359014354277024332n

    render(
      <PerpsTradeTicket
        enableLiveTrading
        initialDirection="short"
        initialOrderQuantity="1 553.25"
        oraclePriceRaw={98240000n}
        oraclePublishTime={1781118120}
        currentPosition={{
          exists: true,
          side: 0,
          direction: 'long',
          size: fullPositionSize,
          entryPrice: 98309486n,
          marginAssets: 299399778n,
          unrealizedPnlAssets: 1083653n,
          maintenanceMarginAssets: 14994720n,
          liquidatable: false,
          estimatedNotionalAssets: 1499470000n,
          entryNotionalAssets: 1500556701n,
          dxyExposureAssets: 1553250000n,
        }}
        pendingOrders={[
          {
            orderId: 33n,
            side: 0,
            direction: 'long',
            sizeDelta: fullPositionSize,
            marginDeltaAssets: 0n,
            acceptablePrice: 98336728n,
            isReduceOnly: true,
            status: 1,
            expiryTime: BigInt(Math.floor(Date.now() / 1000) + 120),
          },
        ]}
        pendingOrderCount={1}
      />
    )

    expect(screen.getByText(/Order #33 is already closing the full current position/)).toBeInTheDocument()
    expect(screen.getByRole('button', { name: 'Review Reduce' })).toBeDisabled()
    expect(screen.getByRole('button', { name: 'Max' })).toBeDisabled()
    expect(screen.getByRole('button', { name: 'Max' })).toHaveTextContent('Max')

    fireEvent.change(screen.getByRole('textbox'), { target: { value: '0' } })
    fireEvent.click(screen.getByRole('button', { name: /Current Position/ }))
    expect(screen.getByRole('textbox')).toHaveValue('0')
  })

  it('does not blame pending orders when a manual reduce exceeds the latest exposure', () => {
    render(
      <PerpsTradeTicket
        enableLiveTrading
        initialDirection="long"
        initialReduceOnly
        initialOrderQuantity="2 100"
        oraclePriceRaw={98_300_000n}
        oraclePublishTime={1_784_705_538}
        currentPosition={{
          exists: true,
          side: 0,
          direction: 'long',
          size: 2_000n * 10n ** 18n,
          entryPrice: 98_300_000n,
          marginAssets: 400_000_000n,
          unrealizedPnlAssets: 48_250_000n,
          maintenanceMarginAssets: 20_000_000n,
          liquidatable: false,
          estimatedNotionalAssets: 1_966_000_000n,
          entryNotionalAssets: 1_966_000_000n,
          dxyExposureAssets: 2_034_000_000n,
        }}
      />
    )

    expect(screen.getByText('Only 2 000 PLXY is available to reduce.')).toBeInTheDocument()
    expect(screen.queryByText(/already reserved by pending close orders/)).not.toBeInTheDocument()
    expect(screen.getByRole('button', { name: 'Review Reduce' })).toBeDisabled()
  })

  it('keeps a near-max reduction partial until Max selects the exact full close', () => {
    const positionSize = 5_000n * 10n ** 18n
    const positionExposureAssets = 5_071_000_000n

    render(
      <PerpsTradeTicket
        initialDirection="long"
        initialReduceOnly
        initialOrderQuantity="4900"
        oraclePriceRaw={98_580_000n}
        currentPosition={{
          exists: true,
          side: 0,
          direction: 'long',
          size: positionSize,
          entryPrice: 98_580_000n,
          marginAssets: 1_000_000_000n,
          unrealizedPnlAssets: 0n,
          maintenanceMarginAssets: 50_000_000n,
          liquidatable: false,
          estimatedNotionalAssets: 4_929_000_000n,
          entryNotionalAssets: 4_929_000_000n,
          dxyExposureAssets: positionExposureAssets,
        }}
      />
    )

    expect(screen.getByRole('button', { name: 'Review Reduce' })).toBeEnabled()

    fireEvent.click(screen.getByRole('button', { name: 'Max' }))

    expect(screen.getByRole('textbox', { name: 'Order quantity' }))
      .toHaveValue('5 000')
    expect(screen.getByRole('button', { name: 'Review Close' })).toBeEnabled()
  })

  it('blocks a floored reduction below the partial minimum but exempts an exact full close', async () => {
    mockIsConnected = true
    wagmiMocks.readContractsData = [{
      status: 'success',
      result: {
        valid: true,
        invalidReason: 0,
        executionPrice: 98_580_000n,
        sizeDelta: 900n * 10n ** 18n,
        remainingSize: 4_100n * 10n ** 18n,
        remainingMargin: 800_000_000n,
      },
    }]

    render(
      <PerpsTradeTicket
        enableLiveTrading
        initialDirection="long"
        initialReduceOnly
        initialOrderQuantity="1000"
        oraclePriceRaw={98_580_000n}
        oraclePublishTime={1_700_000_000}
        minNewPositionNotionalAssets={1_000_000_000n}
        currentPosition={{
          exists: true,
          side: 0,
          direction: 'long',
          size: 5_000n * 10n ** 18n,
          entryPrice: 98_580_000n,
          marginAssets: 1_000_000_000n,
          unrealizedPnlAssets: 0n,
          maintenanceMarginAssets: 50_000_000n,
          liquidatable: false,
          estimatedNotionalAssets: 4_929_000_000n,
          entryNotionalAssets: 4_929_000_000n,
          dxyExposureAssets: 5_071_000_000n,
        }}
      />
    )

    expect(screen.getByText(
      'Minimum partial reduction is 1 115.62 USDG. Use Max to close the full position.'
    )).toBeInTheDocument()
    expect(screen.getByRole('button', { name: 'Review Reduce' })).toBeDisabled()

    fireEvent.click(screen.getByRole('button', { name: 'Max' }))

    expect(screen.queryByText(/Minimum partial reduction/)).not.toBeInTheDocument()
    await waitFor(() => {
      expect(screen.getByRole('button', { name: 'Review Close' })).toBeEnabled()
    })
  })

  it('does not treat a sub-minimum projected residual behind a pending order as a guaranteed full close', () => {
    mockIsConnected = true
    wagmiMocks.readContractsData = [{
      status: 'success',
      result: {
        valid: true,
        invalidReason: 0,
        executionPrice: 98_580_000n,
        sizeDelta: 800n * 10n ** 18n,
        remainingSize: 1_200n * 10n ** 18n,
        remainingMargin: 400_000_000n,
      },
    }]

    render(
      <PerpsTradeTicket
        enableLiveTrading
        initialDirection="long"
        initialReduceOnly
        initialOrderQuantity="0"
        oraclePriceRaw={98_580_000n}
        oraclePublishTime={1_700_000_000}
        minNewPositionNotionalAssets={1_000_000_000n}
        currentPosition={{
          exists: true,
          side: 0,
          direction: 'long',
          size: 2_000n * 10n ** 18n,
          entryPrice: 98_580_000n,
          marginAssets: 400_000_000n,
          unrealizedPnlAssets: 0n,
          maintenanceMarginAssets: 20_000_000n,
          liquidatable: false,
          estimatedNotionalAssets: 1_971_600_000n,
          entryNotionalAssets: 1_971_600_000n,
          dxyExposureAssets: 2_028_400_000n,
        }}
        pendingOrders={[{
          orderId: 77n,
          side: 0,
          direction: 'long',
          sizeDelta: 1_200n * 10n ** 18n,
          marginDeltaAssets: 0n,
          acceptablePrice: 98_580_000n,
          isReduceOnly: true,
          status: 1,
        }]}
        pendingOrderCount={1}
      />
    )

    fireEvent.click(screen.getByRole('button', { name: 'Max' }))

    expect(screen.getByRole('textbox', { name: 'Order quantity' }))
      .toHaveValue('800')
    expect(screen.getByText(
      'Minimum partial reduction is 1 115.62 USDG. Finalize or clean up earlier pending orders before closing a smaller projected remainder.'
    )).toBeInTheDocument()
    expect(screen.getByRole('button', { name: 'Review Reduce' })).toBeDisabled()
    expect(screen.queryByRole('button', { name: 'Review Close' })).not.toBeInTheDocument()
  })

  it('allows a profitable full close with no free buying power when the close preview is valid', () => {
    mockIsConnected = true
    wagmiMocks.readContractsData = [{
      status: 'success',
      result: {
        valid: true,
        invalidReason: 0,
        executionPrice: 97_190_495n,
        sizeDelta: 3_389_329_558_583_534_648_693_500n,
        realizedPnlAssets: 5_751_556_687n,
        executionFeeAssets: 200_000n,
        remainingSize: 0n,
        remainingMargin: 0n,
      },
    }]
    render(
      <PerpsTradeTicket
        enableLiveTrading
        initialDirection="short"
        initialOrderQuantity="3 389 329.5585835346486935"
        oraclePriceRaw={97_190_495n}
        oraclePublishTime={1_784_656_207}
        availableToTradeRaw={0n}
        availableToTradeAmount="0"
        currentPosition={{
          exists: true,
          side: 0,
          direction: 'long',
          size: 3_389_329_558_583_534_648_693_500n,
          entryPrice: 97_360_191n,
          marginAssets: 99_884_165_044n,
          unrealizedPnlAssets: 5_751_556_687n,
          maintenanceMarginAssets: 9_882_318_525n,
          liquidatable: false,
          estimatedNotionalAssets: 3_294_106_175_168n,
          entryNotionalAssets: 3_299_857_731_856n,
          dxyExposureAssets: 3_484_552_941_998n,
        }}
      />
    )

    expect(screen.queryByText('Deposit 0.2 USDG more before committing this order.')).not.toBeInTheDocument()
    expect(screen.getByRole('button', { name: 'Review Close' })).toBeEnabled()
  })

  it('requires confirmation before enabling intraday leverage', async () => {
    render(
      <PerpsTradeTicket
        initialOrderQuantity="1 000"
        maintenanceMarginBps={10n}
        fadMarginBps={200n}
        initialMarginBps={30n}
        executionFeeBps={4n}
      />
    )

    const intradayCheckbox = screen.getByLabelText('Intraday leverage (up to 333x)')

    expect(intradayCheckbox).not.toBeChecked()
    expect(screen.getByText('50x')).toBeInTheDocument()

    fireEvent.click(intradayCheckbox)

    expect(intradayCheckbox).not.toBeChecked()
    expect(screen.getByText('Enable intraday leverage?')).toBeInTheDocument()
    expect(screen.getByText('Max leverage')).toBeInTheDocument()
    expect(screen.getByText('Maintenance at close-only')).toBeInTheDocument()
    expect(screen.getByText('Current order impact')).toBeInTheDocument()
    expect(screen.getByText('Contract notional')).toBeInTheDocument()
    expect(screen.getByText('Base equity (50x → 333x)')).toBeInTheDocument()
    expect(screen.getByText('Maintenance (live → close-only)')).toBeInTheDocument()
    expect(screen.getByText(/When scheduled close-only \(FAD\) begins, maintenance margin increases/i)).toBeInTheDocument()
    expect(screen.getAllByText('333x').length).toBeGreaterThan(0)
    const formulaDisclosure = screen.getByText('Formula & parameters').closest('details')!
    expect(formulaDisclosure).not.toHaveAttribute('open')

    fireEvent.click(screen.getByText('Formula & parameters'))

    expect(formulaDisclosure).toHaveAttribute('open')
    expect(screen.getByText('Maintenance boundary (not an entry cap)')).toBeInTheDocument()
    expect(screen.getByText('Initial-margin boundary')).toBeInTheDocument()
    expect(screen.getByText('Estimated intraday entry cap')).toBeInTheDocument()
    expect(screen.getByText('1000x')).toBeInTheDocument()
    expect(screen.getAllByText('333x').length).toBeGreaterThan(1)
    expect(screen.getByText('floor(10 000 / max(10, 30))')).toBeInTheDocument()

    fireEvent.click(screen.getByRole('button', { name: 'Enable intraday leverage' }))

    expect(intradayCheckbox).toBeChecked()
    expect(screen.queryByRole('dialog', { name: 'Enable intraday leverage?' })).not.toBeInTheDocument()
    await waitFor(() => {
      expect(screen.queryByText('Enable intraday leverage?')).not.toBeInTheDocument()
    })
    expect(screen.getByText('333x')).toBeInTheDocument()
    expect(screen.getByLabelText('Leverage slider')).toHaveAttribute('max', '333')
  })

  it('opens the edit position margin modal from the leverage pencil', () => {
    render(
      <PerpsAccountPanel
        isConnected
        freeBuyingPowerAssets={250000000n}
        position={{
          exists: true,
          side: 0,
          direction: 'long',
          size: 0n,
          entryPrice: 101240000n,
          marginAssets: 400000000n,
          unrealizedPnlAssets: 0n,
          maintenanceMarginAssets: 0n,
          liquidatable: false,
          estimatedNotionalAssets: 2000000000n,
          entryNotionalAssets: 2000000000n,
          dxyExposureAssets: 2096930000n,
          pendingCarryAssets: 0n,
        }}
      />
    )

    fireEvent.click(screen.getByRole('button', { name: 'Edit position margin' }))

    expect(screen.getByRole('heading', { name: 'Edit position margin' })).toBeInTheDocument()
    expect(screen.getByText(/This moves free USDG into position margin/)).toBeInTheDocument()
    expect(screen.getByText(/Direct margin removal is not supported/i)).toBeInTheDocument()
    expect(screen.queryByText(/by the current contracts/i)).not.toBeInTheDocument()
    expect(screen.getByText('Current position margin')).toBeInTheDocument()
    expect(screen.getByText('Resulting leverage')).toBeInTheDocument()

    fireEvent.click(screen.getByRole('button', { name: /Max:/ }))

    expect(screen.getByRole('textbox')).toHaveValue('250')
    expect(screen.getByText('3.08x')).toBeInTheDocument()
  })

  it('opens a reduce-only full-close review from the position panel', async () => {
    const position = {
      exists: true,
      side: 0,
      direction: 'long' as const,
      size: 2_000n * 10n ** 18n,
      entryPrice: 98_300_000n,
      marginAssets: 400_000_000n,
      unrealizedPnlAssets: 48_250_000n,
      maintenanceMarginAssets: 20_000_000n,
      liquidatable: false,
      estimatedNotionalAssets: 2_000_000_000n,
      entryNotionalAssets: 2_000_000_000n,
      dxyExposureAssets: 2_034_000_000n,
      displayDxyPrice: 101_700_000n,
      pendingCarryAssets: 1_250_000n,
    }

    function ClosePositionFlow() {
      const [requestId, setRequestId] = useState(0)

      return (
        <>
          <PerpsAccountPanel
            isConnected
            position={position}
            onClosePosition={() => {
              setRequestId((currentRequestId) => currentRequestId + 1)
            }}
          />
          <PerpsTradeTicket
            closePositionRequestId={requestId}
            currentPosition={position}
            oraclePriceRaw={98_300_000n}
          />
        </>
      )
    }

    render(<ClosePositionFlow />)

    fireEvent.click(screen.getByRole('button', { name: 'Close position' }))

    await waitFor(() => {
      expect(screen.getByRole('dialog')).toBeInTheDocument()
    })
    expect(screen.getByRole('checkbox', { name: 'Reduce only', hidden: true })).toBeChecked()
    expect(screen.getByRole('dialog')).toHaveTextContent('You are closing your Long PLXY Perp position.')
  })

  it('keeps a position-panel full close valid when the oracle price refreshes', async () => {
    mockIsConnected = true
    const positionSize = 2_000n * 10n ** 18n
    const positionSizeToAssetsScale = 10n ** 20n
    const priceCap = 200_000_000n

    const reviewed = await perpsTradingMocks.prepareOrder() as PreparedPerpsOrderV3
    perpsTradingMocks.prepareOrder.mockReset().mockResolvedValue({
      ...reviewed, request: { ...reviewed.request, sizeDelta: positionSize, isClose: true, marginDelta: 0n },
    })

    wagmiMocks.readContractsData = [{
      status: 'success',
      result: {
        valid: true,
        invalidReason: 0,
        executionPrice: 98_300_000n,
        sizeDelta: positionSize,
        realizedPnlAssets: 48_250_000n,
        executionFeeAssets: 200_000n,
        remainingSize: 0n,
        remainingMargin: 0n,
      },
    }]
    perpsTradingMocks.commitOrder.mockResolvedValue({
      hash: '0xc105e00000000000000000000000000000000000000000000000000000000000',
      orderId: 42n,
    })

    function FullCloseWithOracleRefresh() {
      const [requestId, setRequestId] = useState(0)
      const [oraclePrice, setOraclePrice] = useState(98_300_000n)
      const dxyExposureAssets = (positionSize * (priceCap - oraclePrice)) / positionSizeToAssetsScale
      const position = {
        exists: true,
        side: 0,
        direction: 'long' as const,
        size: positionSize,
        entryPrice: 98_300_000n,
        marginAssets: 400_000_000n,
        unrealizedPnlAssets: 48_250_000n,
        maintenanceMarginAssets: 20_000_000n,
        liquidatable: false,
        estimatedNotionalAssets: (positionSize * oraclePrice) / positionSizeToAssetsScale,
        entryNotionalAssets: 1_966_000_000n,
        dxyExposureAssets,
        displayDxyPrice: priceCap - oraclePrice,
        pendingCarryAssets: 1_250_000n,
      }

      return (
        <>
          <button type="button" onClick={() => setOraclePrice(98_400_000n)}>
            Refresh oracle price
          </button>
          <PerpsAccountPanel
            isConnected
            position={position}
            onClosePosition={() => setRequestId((currentRequestId) => currentRequestId + 1)}
          />
          <PerpsTradeTicket
            enableLiveTrading
            closePositionRequestId={requestId}
            currentPosition={position}
            oraclePriceRaw={oraclePrice}
            oraclePublishTime={1_784_705_538}
            availableToTradeRaw={0n}
            availableToTradeAmount="0"
          />
        </>
      )
    }

    render(<FullCloseWithOracleRefresh />)

    fireEvent.click(screen.getByRole('button', { name: 'Close position' }))

    await waitFor(() => {
      expect(screen.getByRole('dialog')).toBeInTheDocument()
    })
    expect(screen.getByRole('textbox', { hidden: true })).toHaveValue('2 000')
    expect(screen.getByRole('button', { name: 'Review Close', hidden: true })).toBeEnabled()

    fireEvent.click(screen.getByRole('button', { name: 'Refresh oracle price', hidden: true }))

    await waitFor(() => {
      expect(screen.getByRole('textbox', { hidden: true })).toHaveValue('2 000')
    })
    expect(screen.queryByText(/already reserved by pending close orders/)).not.toBeInTheDocument()
    expect(screen.getByRole('button', { name: 'Review Close', hidden: true })).toBeEnabled()
    await waitFor(() => {
      expect(screen.getByRole('button', { name: 'Confirm commit' })).toBeEnabled()
    })

    fireEvent.click(screen.getByRole('button', { name: 'Confirm commit' }))

    await waitFor(() => {
      expect(perpsTradingMocks.commitOrder).toHaveBeenCalledOnce()
    })
    expect(perpsTradingMocks.commitOrder.mock.calls[0]?.[0]).toMatchObject({
      direction: 'long',
      sizeDelta: positionSize,
      isClose: true,
    })
  })

  it('enables one-sweep close position when TP/SL is armed and blocks it once triggered or latched', async () => {
    mockIsConnected = true
    const positionSize = 2_000n * 10n ** 18n
    const priceCap = 200_000_000n
    const oraclePrice = 98_300_000n
    const position = {
      exists: true,
      side: 0,
      direction: 'long' as const,
      size: positionSize,
      entryPrice: oraclePrice,
      marginAssets: 400_000_000n,
      unrealizedPnlAssets: 48_250_000n,
      maintenanceMarginAssets: 20_000_000n,
      liquidatable: false,
      estimatedNotionalAssets: (positionSize * oraclePrice) / 10n ** 20n,
      entryNotionalAssets: 1_966_000_000n,
      dxyExposureAssets: (positionSize * (priceCap - oraclePrice)) / 10n ** 20n,
      displayDxyPrice: priceCap - oraclePrice,
      pendingCarryAssets: 1_250_000n,
    }
    const armedProtection = {
      protectionId: 7n,
      parentOrderId: 12n,
      linkedOrderId: 0n,
      account: '0x1111111111111111111111111111111111111111' as const,
      side: 0,
      size: positionSize,
      takeProfitTriggerPrice: 90_000_000n,
      stopLossTriggerPrice: 110_000_000n,
      triggerBountyAssets: 250_000n,
      armedAt: 1_700_000_000n,
      armedBlock: 100n,
      triggerMarkPrice: 0n,
      triggerPublishTime: 0n,
      triggeredLeg: 0,
      status: 2,
    }

    const reviewed = await perpsTradingMocks.prepareOrder() as PreparedPerpsOrderV3
    perpsTradingMocks.prepareOrder.mockReset().mockResolvedValue({
      ...reviewed,
      request: { ...reviewed.request, sizeDelta: positionSize, isClose: true, marginDelta: 0n },
      cancelPositionProtection: {
        book: '0x0000000000000000000000000000000000000019' as const,
        protectionId: 7n,
        triggerBountyAssets: 250_000n,
        takeProfitTriggerPrice: 90_000_000n,
        stopLossTriggerPrice: 110_000_000n,
      },
    })
    wagmiMocks.readContractsData = [{
      status: 'success',
      result: {
        valid: true,
        invalidReason: 0,
        executionPrice: oraclePrice,
        sizeDelta: positionSize,
        realizedPnlAssets: 48_250_000n,
        executionFeeAssets: 200_000n,
        remainingSize: 0n,
        remainingMargin: 0n,
      },
    }]
    perpsTradingMocks.commitOrder.mockResolvedValue({
      hash: '0xc105e00000000000000000000000000000000000000000000000000000000000',
      orderId: 42n,
      cancelledProtectionId: 7n,
    })

    function ArmedCloseFlow({ status }: { status: number }) {
      const [requestId, setRequestId] = useState(0)
      const protection = { ...armedProtection, status }
      return (
        <>
          <PerpsAccountPanel
            isConnected
            position={position}
            positionProtection={protection}
            protectionCapPrice={priceCap}
            protectionContent={<div>TP/SL panel</div>}
            onClosePosition={() => setRequestId((currentRequestId) => currentRequestId + 1)}
          />
          <PerpsTradeTicket
            enableLiveTrading
            closePositionRequestId={requestId}
            currentPosition={position}
            activePositionProtectionId={protection.protectionId}
            activePositionProtection={protection}
            protectionCapPrice={priceCap}
            oraclePriceRaw={oraclePrice}
            oraclePublishTime={1_784_705_538}
            availableToTradeRaw={0n}
            availableToTradeAmount="0"
          />
        </>
      )
    }

    const view = render(<ArmedCloseFlow status={2} />)
    expect(screen.getByRole('button', { name: 'Close position' })).toBeEnabled()
    expect(screen.getByText('Closing the full position removes active TP/SL automatically.')).toBeInTheDocument()

    fireEvent.click(screen.getByRole('button', { name: 'Close position' }))

    await waitFor(() => {
      expect(screen.getByRole('dialog')).toBeInTheDocument()
    })
    expect(screen.getByRole('dialog')).toHaveTextContent('Active TP/SL will be removed')
    expect(screen.getByRole('dialog')).toHaveTextContent('cancels TP/SL #7 and commits your full close in one transaction')
    await waitFor(() => {
      expect(screen.getByRole('button', { name: 'Confirm commit' })).toBeEnabled()
    })

    fireEvent.click(screen.getByRole('button', { name: 'Confirm commit' }))

    await waitFor(() => {
      expect(perpsTradingMocks.commitOrder).toHaveBeenCalledOnce()
    })
    expect(perpsTradingMocks.prepareOrder).toHaveBeenCalledWith(expect.objectContaining({
      isClose: true,
      sizeDelta: positionSize,
      cancelProtectionId: 7n,
    }))

    // Once triggered or latched, manual close is disabled again.
    view.rerender(<ArmedCloseFlow status={3} />)
    expect(screen.getByRole('button', { name: 'Close position', hidden: true })).toBeDisabled()
    view.rerender(<ArmedCloseFlow status={8} />)
    expect(screen.getByRole('button', { name: 'Close position', hidden: true })).toBeDisabled()
  })

  it('uses the short accent color for a short current-position badge', () => {
    render(
      <PerpsAccountPanel
        isConnected
        position={{
          exists: true,
          side: 1,
          direction: 'short',
          size: 0n,
          entryPrice: 101240000n,
          marginAssets: 400000000n,
          unrealizedPnlAssets: 0n,
          maintenanceMarginAssets: 0n,
          liquidatable: false,
          estimatedNotionalAssets: 2000000000n,
          entryNotionalAssets: 2000000000n,
          dxyExposureAssets: 2096930000n,
          pendingCarryAssets: 0n,
        }}
      />
    )

    expect(screen.getByText('Short')).toHaveClass('text-brand-orange')
    expect(screen.getByText('Short')).not.toHaveClass('text-positive')
  })

  it('does not show position margin edit when there is no connected live position', () => {
    render(<PerpsAccountPanel isConnected={false} />)

    expect(screen.queryByRole('button', { name: 'Edit position margin' })).not.toBeInTheDocument()
  })

  it('labels initial position loading without reporting that position data is absent', () => {
    render(<PerpsAccountPanel isConnected isLoading />)

    expect(screen.getByText('Loading position data...')).toBeInTheDocument()
    expect(screen.queryByText('No position data')).not.toBeInTheDocument()
  })

  it('reports when history becomes active and inactive', () => {
    const onActiveTabChange = vi.fn()
    render(<PerpsAccountPanel onActiveTabChange={onActiveTabChange} />)

    expect(onActiveTabChange).toHaveBeenLastCalledWith('position')
    expect(onActiveTabChange).toHaveBeenCalledTimes(1)

    fireEvent.click(screen.getByRole('button', { name: 'History' }))
    expect(onActiveTabChange).toHaveBeenLastCalledWith('history')
    expect(onActiveTabChange).toHaveBeenCalledTimes(2)

    fireEvent.click(screen.getByRole('button', { name: 'Open Orders' }))
    expect(onActiveTabChange).toHaveBeenLastCalledWith('openOrders')
    expect(onActiveTabChange).toHaveBeenCalledTimes(3)
  })

  it('animates the sliding underline indicator and directional content transition when switching account tabs', () => {
    let indicatorFlushCount = 0
    const rectSpy = vi.spyOn(HTMLElement.prototype, 'getBoundingClientRect').mockImplementation(function (this: HTMLElement) {
      if (this.hasAttribute('data-account-tab-indicator')) {
        indicatorFlushCount += 1
      }
      if (this.tagName === 'BUTTON') {
        if (this.textContent === 'Position') {
          return { left: 16, width: 84, right: 100, top: 0, bottom: 44, height: 44, x: 16, y: 0, toJSON: () => ({}) } as DOMRect
        }
        if (this.textContent === 'Open Orders') {
          return { left: 104, width: 118, right: 222, top: 0, bottom: 44, height: 44, x: 104, y: 0, toJSON: () => ({}) } as DOMRect
        }
        if (this.textContent === 'History') {
          return { left: 226, width: 78, right: 304, top: 0, bottom: 44, height: 44, x: 226, y: 0, toJSON: () => ({}) } as DOMRect
        }
      }
      if (this.className.includes('overflow-x-auto')) {
        return { left: 16, width: 600, right: 616, top: 0, bottom: 44, height: 44, x: 16, y: 0, toJSON: () => ({}) } as DOMRect
      }
      return { left: 0, width: 0, right: 0, top: 0, bottom: 0, height: 0, x: 0, y: 0, toJSON: () => ({}) } as DOMRect
    })

    const observedTargets: Element[] = []
    class ImmediateResizeObserver {
      private callback: ResizeObserverCallback
      constructor(callback: ResizeObserverCallback) {
        this.callback = callback
      }
      observe(target: Element) {
        observedTargets.push(target)
        this.callback([], this as unknown as ResizeObserver)
      }
      unobserve() {}
      disconnect() {}
    }
    vi.stubGlobal('ResizeObserver', ImmediateResizeObserver)

    try {
      const { container } = render(<PerpsAccountPanel />)

      const indicator = container.querySelector('[data-account-tab-indicator]') as HTMLElement | null
      expect(indicator).not.toBeNull()
      expect(indicator).toHaveAttribute('aria-hidden', 'true')
      expect(indicator).toHaveAttribute('data-account-tab-indicator', 'position')
      expect(indicator?.style.transform).toBe('translate3d(0px, 0, 0)')
      expect(indicator?.style.width).toBe('84px')

      const tabList = indicator!.parentElement!
      const tabListObserveCount = () => observedTargets.filter((target) => target === tabList).length
      const observeCallsAfterMount = tabListObserveCount()
      const flushesAfterMount = indicatorFlushCount

      let content = container.querySelector('[data-account-tab-content]')
      expect(content).toHaveAttribute('data-account-tab-content', 'position')
      expect(content).not.toHaveClass('account-tab-content-enter-forward', 'account-tab-content-enter-backward')

      fireEvent.click(screen.getByRole('button', { name: 'Open Orders' }))
      expect(tabListObserveCount()).toBe(observeCallsAfterMount)
      expect(indicatorFlushCount).toBe(flushesAfterMount)
      expect(indicator?.style.transition).toBe('')
      expect(indicator).toHaveAttribute('data-account-tab-indicator', 'openOrders')
      expect(indicator?.style.transform).toBe('translate3d(88px, 0, 0)')
      expect(indicator?.style.width).toBe('118px')
      content = container.querySelector('[data-account-tab-content]')
      expect(content).toHaveAttribute('data-account-tab-content', 'openOrders')
      expect(content).toHaveClass('account-tab-content-enter-forward')

      fireEvent.click(screen.getByRole('button', { name: 'History' }))
      expect(tabListObserveCount()).toBe(observeCallsAfterMount)
      expect(indicatorFlushCount).toBe(flushesAfterMount)
      expect(indicator?.style.transition).toBe('')
      expect(indicator).toHaveAttribute('data-account-tab-indicator', 'history')
      expect(indicator?.style.transform).toBe('translate3d(210px, 0, 0)')
      expect(indicator?.style.width).toBe('78px')
      content = container.querySelector('[data-account-tab-content]')
      expect(content).toHaveAttribute('data-account-tab-content', 'history')
      expect(content).toHaveClass('account-tab-content-enter-forward')

      fireEvent.click(screen.getByRole('button', { name: 'Position' }))
      expect(tabListObserveCount()).toBe(observeCallsAfterMount)
      expect(indicatorFlushCount).toBe(flushesAfterMount)
      expect(indicator?.style.transition).toBe('')
      expect(indicator).toHaveAttribute('data-account-tab-indicator', 'position')
      expect(indicator?.style.transform).toBe('translate3d(0px, 0, 0)')
      expect(indicator?.style.width).toBe('84px')
      content = container.querySelector('[data-account-tab-content]')
      expect(content).toHaveAttribute('data-account-tab-content', 'position')
      expect(content).toHaveClass('account-tab-content-enter-backward')
    } finally {
      vi.unstubAllGlobals()
      rectSpy.mockRestore()
    }
  })

  it('animates the sliding pill indicator across History filter options without resetting transitions', () => {
    let filterFlushCount = 0
    const rectSpy = vi.spyOn(HTMLElement.prototype, 'getBoundingClientRect').mockImplementation(function (this: HTMLElement) {
      if (this.hasAttribute('data-history-filter-indicator')) {
        filterFlushCount += 1
      }
      if (this.getAttribute('aria-label') === 'Filter history') {
        return { left: 20, top: 100, width: 320, height: 26, right: 340, bottom: 126, x: 20, y: 100, toJSON: () => ({}) } as DOMRect
      }
      if (this.tagName === 'BUTTON') {
        if (this.textContent?.startsWith('All')) {
          return { left: 20, top: 100, width: 38, height: 26, right: 58, bottom: 126, x: 20, y: 100, toJSON: () => ({}) } as DOMRect
        }
        if (this.textContent?.startsWith('Trades')) {
          return { left: 64, top: 100, width: 72, height: 26, right: 136, bottom: 126, x: 64, y: 100, toJSON: () => ({}) } as DOMRect
        }
        if (this.textContent?.startsWith('Failed')) {
          return { left: 142, top: 100, width: 68, height: 26, right: 210, bottom: 126, x: 142, y: 100, toJSON: () => ({}) } as DOMRect
        }
        if (this.textContent?.startsWith('Transfers')) {
          return { left: 216, top: 100, width: 84, height: 26, right: 300, bottom: 126, x: 216, y: 100, toJSON: () => ({}) } as DOMRect
        }
      }
      return { left: 0, top: 0, width: 0, height: 0, right: 0, bottom: 0, x: 0, y: 0, toJSON: () => ({}) } as DOMRect
    })

    const observeCount = vi.fn()
    class ImmediateResizeObserver {
      private callback: ResizeObserverCallback
      constructor(callback: ResizeObserverCallback) {
        this.callback = callback
      }
      observe() {
        observeCount()
        this.callback([], this as unknown as ResizeObserver)
      }
      unobserve() {}
      disconnect() {}
    }
    vi.stubGlobal('ResizeObserver', ImmediateResizeObserver)

    try {
      const { container } = render(<PerpsAccountPanel initialTab="history" />)
      const indicator = container.querySelector('[data-history-filter-indicator]') as HTMLElement | null
      expect(indicator).not.toBeNull()
      expect(indicator).toHaveAttribute('aria-hidden', 'true')
      expect(indicator).toHaveAttribute('data-history-filter-indicator', 'all')
      expect(indicator?.style.transform).toBe('translate3d(0px, 0px, 0)')
      expect(indicator?.style.width).toBe('38px')
      expect(indicator?.style.height).toBe('26px')

      const observeCallsAfterMount = observeCount.mock.calls.length
      const flushesAfterMount = filterFlushCount

      fireEvent.click(screen.getByRole('button', { name: /^Trades$/ }))
      expect(observeCount.mock.calls.length).toBe(observeCallsAfterMount)
      expect(filterFlushCount).toBe(flushesAfterMount)
      expect(indicator?.style.transition).toBe('')
      expect(indicator).toHaveAttribute('data-history-filter-indicator', 'trades')
      expect(indicator?.style.transform).toBe('translate3d(44px, 0px, 0)')
      expect(indicator?.style.width).toBe('72px')

      fireEvent.click(screen.getByRole('button', { name: /^Transfers$/ }))
      expect(observeCount.mock.calls.length).toBe(observeCallsAfterMount)
      expect(filterFlushCount).toBe(flushesAfterMount)
      expect(indicator?.style.transition).toBe('')
      expect(indicator).toHaveAttribute('data-history-filter-indicator', 'transfers')
      expect(indicator?.style.transform).toBe('translate3d(196px, 0px, 0)')
      expect(indicator?.style.width).toBe('84px')

      expect(screen.getByRole('button', { name: /^Failed$/ })).toBeInTheDocument()

      fireEvent.click(screen.getByRole('button', { name: /^All$/ }))
      expect(observeCount.mock.calls.length).toBe(observeCallsAfterMount)
      expect(filterFlushCount).toBe(flushesAfterMount)
      expect(indicator?.style.transition).toBe('')
      expect(indicator).toHaveAttribute('data-history-filter-indicator', 'all')
      expect(indicator?.style.transform).toBe('translate3d(0px, 0px, 0)')
      expect(indicator?.style.width).toBe('38px')
    } finally {
      vi.unstubAllGlobals()
      rectSpy.mockRestore()
    }
  })

  it('hides manual finalization during the automatic finalization grace period', async () => {
    vi.useFakeTimers()
    const onAccountRefresh = vi.fn()

    render(
      <PerpsTradeTicket
        enableLiveTrading
        initialLifecycleState="revealPending"
        initialReviewOpen
        onAccountRefresh={onAccountRefresh}
      />
    )

    expect(screen.getByText('Waiting for verified market data')).toBeInTheDocument()
    expect(screen.queryByRole('button', { name: 'Finalize trade' })).not.toBeInTheDocument()
    expect(screen.getByRole('progressbar', { name: 'Price finalization progress' })).toBeInTheDocument()
    expect(screen.queryByText(/This panel will show the confirmation automatically/i)).not.toBeInTheDocument()

    await act(async () => {
      vi.advanceTimersByTime(19_000)
    })

    expect(screen.queryByRole('button', { name: 'Finalize trade' })).not.toBeInTheDocument()
    expect(screen.getByRole('progressbar', { name: 'Price finalization progress' })).toHaveAttribute('aria-valuenow', '95')
    expect(onAccountRefresh).not.toHaveBeenCalled()

    await act(async () => {
      vi.advanceTimersByTime(1_000)
    })

    expect(screen.getByRole('button', { name: 'Finalize trade' })).toBeInTheDocument()
  })

  it('keeps manual finalization disabled for sponsored Trading Accounts', async () => {
    vi.useFakeTimers()
    identityMocks.isAaManifestConfigured = true

    render(
      <PerpsTradeTicket
        initialLifecycleState="revealPending"
        initialReviewOpen
        showFinalizationProgress
      />
    )

    expect(
      screen.getByText('Waiting for verified market data')
    ).toBeInTheDocument()

    await act(async () => {
      vi.advanceTimersByTime(21_000)
    })

    expect(
      screen.queryByRole('button', { name: 'Finalize trade' })
    ).not.toBeInTheDocument()
    expect(
      screen.getByRole('progressbar', {
        name: 'Price finalization progress',
      })
    ).toHaveAttribute('aria-valuenow', '100')
  })

  it('shows the 20-second finalization progress circle in story mode without backend waiting', async () => {
    vi.useFakeTimers()
    const randomSpy = vi.spyOn(Math, 'random').mockReturnValue(0.7)

    try {
      render(
        <PerpsTradeTicket
          initialLifecycleState="revealPending"
          initialReviewOpen
          initialOrderId={62n}
          showFinalizationProgress
        />
      )

      expect(screen.getByText('Waiting for verified market data')).toBeInTheDocument()
      expect(screen.queryByText('Finalizing execution price')).not.toBeInTheDocument()
      expect(screen.getByText('Using signed oracle data for the order window before settling the trade.')).toBeInTheDocument()
      expect(screen.getByRole('progressbar', { name: 'Price finalization progress' })).toHaveAttribute('aria-valuenow', '0')
      expect(screen.getByText('Available in 20s')).toBeInTheDocument()
      expect(screen.queryByRole('button', { name: 'Show manual option' })).not.toBeInTheDocument()
      expect(perpsTradingMocks.waitForPerpsOrderTerminal).not.toHaveBeenCalled()

      await act(async () => {
        vi.advanceTimersByTime(4_000)
      })
      await act(async () => {
        vi.advanceTimersByTime(1_380)
      })

      expect(screen.getByText('Verifying solvency after execution')).toBeInTheDocument()
      expect(screen.getByText('Checking the account remains properly collateralized after settlement.')).toBeInTheDocument()

      await act(async () => {
        vi.advanceTimersByTime(4_620)
      })

      expect(screen.getByRole('progressbar', { name: 'Price finalization progress' })).toHaveAttribute('aria-valuenow', '50')
    } finally {
      randomSpy.mockRestore()
    }
  })

  it('shows the execution confirmation if automatic finalization settles before the manual option is available', async () => {
    mockIsConnected = true
    perpsTradingMocks.waitForPerpsOrderTerminal.mockResolvedValue({
      timedOut: false,
      order: {
        orderId: 58n,
        time: '22 Jun, 12:02',
        market: 'PLXY Perp',
        side: 'Long',
        type: 'Open',
        price: '0.9733',
        size: '1 000',
        status: 'Executed',
        account: V2_ACCOUNT,
        clientOrderId: V2_CLIENT_ORDER_ID,
        receiptHash: V2_RECEIPT_HASH,
        commitTxHash: '0x46cb000000000000000000000000000000001cbb',
        revealTxHash: '0x6c0d00000000000000000000000000000000b7d3',
        executionPriceRaw: 97_330_315n,
        executionEconomicsVersion: 2,
      },
    })

    const baseProps = {
      enableLiveTrading: true,
      initialLifecycleState: 'revealPending' as const,
      initialReviewOpen: true,
      initialDirection: 'long' as const,
      initialOrderQuantity: '1 000',
      initialOrderId: 58n,
      oraclePriceRaw: 97_330_315n,
      oraclePublishTime: Math.floor(Date.now() / 1000),
      availableToTradeRaw: 2_000_000_000n,
      walletAssetsRaw: 2_000_000_000n,
      settlementBalanceAssetsRaw: 2_000_000_000n,
      withdrawableAssetsRaw: 2_000_000_000n,
      minOpenNotionalAssets: 100_000_000n,
      minNewPositionNotionalAssets: 100_000_000n,
    }

    render(<PerpsTradeTicket {...baseProps} />)

    expect(screen.getByText('Waiting for verified market data')).toBeInTheDocument()
    expect(screen.queryByRole('button', { name: 'Finalize trade' })).not.toBeInTheDocument()

    await waitFor(() => {
      expect(screen.getByText('Final Result')).toBeInTheDocument()
    })
    const finalResult = screen.getByText('Final Result').closest('div')?.parentElement
    expect(finalResult).toBeInTheDocument()
    expect(within(finalResult!).getByText('0x6c0d…b7d3')).toBeInTheDocument()
    expect(screen.queryByRole('button', { name: 'Finalize trade' })).not.toBeInTheDocument()
  })

  it('publishes verified execution while account positions refresh independently', async () => {
    mockIsConnected = true
    let resolveAccountRefresh = () => {}
    const accountRefreshGate = new Promise<void>((resolve) => {
      resolveAccountRefresh = resolve
    })
    const onAccountRefresh = vi.fn(async () => {
      await accountRefreshGate
    })
    perpsTradingMocks.waitForPerpsOrderTerminal.mockResolvedValue({
      timedOut: false,
      order: {
        orderId: 59n,
        time: '22 Jun, 12:02',
        market: 'PLXY Perp',
        side: 'Long',
        type: 'Open',
        price: '0.9733',
        size: '1 000',
        status: 'Executed',
        account: V2_ACCOUNT,
        clientOrderId: V2_CLIENT_ORDER_ID,
        receiptHash: V2_RECEIPT_HASH,
        commitTxHash: '0x46cb000000000000000000000000000000001cbb',
        revealTxHash: '0x6c0d00000000000000000000000000000000b7d3',
        executionPriceRaw: 97_330_315n,
        executionOracleFrozen: false,
        oracleDerivationVersion: 1,
        executionEconomicsVersion: 2,
      },
    })

    function PositionRefreshHarness() {
      const [position, setPosition] = useState('No position')

      return (
        <>
          <output aria-label="Current position">{position}</output>
          <PerpsTradeTicket
            enableLiveTrading
            initialLifecycleState="revealPending"
            initialReviewOpen
            initialDirection="long"
            initialOrderQuantity="1 000"
            initialOrderId={59n}
            oraclePriceRaw={97_330_315n}
            oraclePublishTime={Math.floor(Date.now() / 1000)}
            availableToTradeRaw={2_000_000_000n}
            walletAssetsRaw={2_000_000_000n}
            settlementBalanceAssetsRaw={2_000_000_000n}
            withdrawableAssetsRaw={2_000_000_000n}
            minOpenNotionalAssets={100_000_000n}
            minNewPositionNotionalAssets={100_000_000n}
            onAccountRefresh={async () => {
              await onAccountRefresh()
              setPosition('1 000 USDG')
            }}
          />
        </>
      )
    }

    render(<PositionRefreshHarness />)

    await waitFor(() => {
      expect(onAccountRefresh).toHaveBeenCalledOnce()
    })
    expect(screen.getByLabelText('Current position')).toHaveTextContent('No position')
    expect(screen.getByText('Final Result')).toBeInTheDocument()

    await act(async () => {
      resolveAccountRefresh()
    })

    await waitFor(() => {
      expect(screen.getByLabelText('Current position')).toHaveTextContent('1 000 USDG')
      expect(screen.getByText('Final Result')).toBeInTheDocument()
    })
  })

  it('keeps settlement hashes compact and links both hashes to Plether Insights', () => {
    mockIsConnected = true
    identityMocks.isAaManifestConfigured = true
    perpsTradingMocks.waitForPerpsOrderTerminal.mockReturnValue(new Promise(() => {}))

    const userOperationHash =
      '0x13a03bd38e5603cf4be51d9adf9c5fc25b4ba529c60da857615b36b8393cc92b'
    const commitTxHash =
      '0xd7f7a49e3fc3e9286b84b8fbcb02763f00b7ab7867338ceec6f5f4bce44e1507'

    render(
      <PerpsTradeTicket
        enableLiveTrading
        initialLifecycleState="revealPending"
        initialReviewOpen
        initialOrderId={52n}
        initialCommitTxHash={commitTxHash}
        initialUserOperationHash={userOperationHash}
      />
    )

    const dialog = screen.getByRole('dialog')
    const abbreviatedHash = `${userOperationHash.slice(0, 6)}…${userOperationHash.slice(-4)}`
    const userOpLink = within(dialog).getByRole('link', {
      name: 'Open UserOperation on Plether Insights',
    })

    expect(userOpLink).toHaveTextContent(abbreviatedHash)
    expect(userOpLink).toHaveClass('truncate')
    expect(userOpLink).toHaveAttribute('title', `Open ${userOperationHash} on Plether Insights`)
    expect(within(dialog).queryByText(userOperationHash)).not.toBeInTheDocument()
    expect(userOpLink).toHaveAttribute(
      'href',
      `https://insights.plether.com/sponsored?op=${userOperationHash}`
    )
    const txLink = within(dialog).getByRole('link', {
      name: 'Open tx on Plether Insights',
    })
    expect(txLink).toHaveAttribute(
      'href',
      `https://insights.plether.com/tx/${commitTxHash}`
    )
    expect(txLink).toHaveTextContent(`${commitTxHash.slice(0, 6)}…${commitTxHash.slice(-4)}`)
    expect(within(dialog).getByRole('button', { name: 'Copy tx hash' })).toBeInTheDocument()
    expect(within(dialog).getByRole('button', { name: 'Copy UserOperation hash' })).toBeInTheDocument()
    expect(within(dialog).queryByText('Insights')).not.toBeInTheDocument()
  })

  it('preserves lagging committed history and rewinds only after an indexed reorg proof', async () => {
    mockIsConnected = true
    perpsTradingMocks.waitForPerpsOrderTerminal.mockReturnValue(new Promise(() => {}))
    const onAccountRefresh = vi.fn()
    const terminalOrder = {
      orderId: 72n,
      time: '23 Jun, 11:14',
      market: 'PLXY Perp',
      side: 'Long',
      type: 'Open',
      price: '1.0286',
      size: '1 000',
      status: 'Executed' as const,
      account: '0x5a71a4094Ec81165Ada48AA4c27dA48ec27E0d6B' as const,
      clientOrderId: `0x${'12'.repeat(32)}` as `0x${string}`,
      commitTxHash: '0x971c00000000000000000000000000000000eeab',
      revealTxHash: '0xec0c00000000000000000000000000000000d745',
      receiptHash: `0x${'34'.repeat(32)}` as `0x${string}`,
      terminalBlockNumberRaw: 190_002_345n,
      executionPriceRaw: 97_138_163n,
      executionOraclePriceRaw: 97_330_315n,
      executionMode: 'Live',
      oracleDerivationVersion: 1,
      vpiAssetsRaw: 12_345_678n,
      executionEconomicsVersion: 2,
    }
    const baseProps = {
      enableLiveTrading: true,
      initialLifecycleState: 'revealPending' as const,
      initialReviewOpen: true,
      initialDirection: 'long' as const,
      initialOrderQuantity: '1 000',
      initialOrderId: 72n,
      oraclePriceRaw: 97_330_315n,
      oraclePublishTime: Math.floor(Date.now() / 1000),
      availableToTradeRaw: 2_000_000_000n,
      walletAssetsRaw: 2_000_000_000n,
      settlementBalanceAssetsRaw: 2_000_000_000n,
      withdrawableAssetsRaw: 2_000_000_000n,
      minOpenNotionalAssets: 100_000_000n,
      minNewPositionNotionalAssets: 100_000_000n,
      onAccountRefresh,
    }

    const { rerender } = render(<PerpsTradeTicket {...baseProps} orderHistory={[]} />)

    expect(screen.getByText('Waiting for verified market data')).toBeInTheDocument()

    rerender(
      <PerpsTradeTicket
        {...baseProps}
        orderHistory={[terminalOrder]}
      />
    )

    await waitFor(() => {
      expect(screen.getByText('Final Result')).toBeInTheDocument()
    })
    const finalResult = screen.getByText('Final Result').closest('div')?.parentElement
    expect(finalResult).toBeInTheDocument()
    expect(within(finalResult!).getByText('0xec0c…d745')).toBeInTheDocument()
    expect(within(finalResult!).getByText('VPI')).toBeInTheDocument()
    expect(within(finalResult!).getByText('12.3')).toBeInTheDocument()
    const oracleSpreadRow = within(finalResult!).getByText('Oracle confidence spread').closest('div')
    expect(oracleSpreadRow?.querySelector('dd')).toHaveTextContent('~0.1974%')
    expect(onAccountRefresh).toHaveBeenCalledTimes(1)

    rerender(
      <PerpsTradeTicket
        {...baseProps}
        oraclePriceRaw={98_000_000n}
        orderHistory={[{ ...terminalOrder }]}
      />
    )

    await act(async () => {})
    expect(oracleSpreadRow?.querySelector('dd')).toHaveTextContent('~0.1974%')
    expect(onAccountRefresh).toHaveBeenCalledTimes(1)
    expect(perpsTradingMocks.waitForPerpsOrderTerminal).toHaveBeenCalledTimes(1)

    rerender(
      <PerpsTradeTicket
        {...baseProps}
        orderHistory={[{
          ...terminalOrder,
          status: 'Committed',
          revealTxHash: undefined,
          terminalBlockNumberRaw: undefined,
          terminalBlockHash: undefined,
          executionPriceRaw: undefined,
          executionOraclePriceRaw: undefined,
          executionOracleFrozen: undefined,
          oracleDerivationVersion: undefined,
          vpiAssetsRaw: undefined,
          executionEconomicsVersion: undefined,
        }]}
      />
    )

    await waitFor(() => {
      expect(screen.getByText('Final Result')).toBeInTheDocument()
      expect(within(finalResult!).getByText('12.3')).toBeInTheDocument()
      expect(oracleSpreadRow?.querySelector('dd')).toHaveTextContent('~0.1974%')
      expect(perpsTradingMocks.waitForPerpsOrderTerminal).toHaveBeenCalledTimes(2)
    })
    expect(onAccountRefresh).toHaveBeenCalledTimes(1)

    rerender(
      <PerpsTradeTicket
        {...baseProps}
        ordersIndexedThroughBlockRaw={190_002_345n}
        orderHistory={[]}
      />
    )

    await act(async () => {})
    expect(screen.getByText('Final Result')).toBeInTheDocument()
    expect(within(finalResult!).getByText('12.3')).toBeInTheDocument()
    const waitCallsBeforeReorgProof =
      perpsTradingMocks.waitForPerpsOrderTerminal.mock.calls.length
    perpsTradingMocks.waitForPerpsOrderTerminal.mockResolvedValue({
      timedOut: false,
      order: terminalOrder,
    })

    rerender(
      <PerpsTradeTicket
        {...baseProps}
        ordersIndexedThroughBlockRaw={190_002_345n}
        orderHistory={[{
          ...terminalOrder,
          status: 'Committed',
          revealTxHash: undefined,
          terminalBlockNumberRaw: undefined,
          terminalBlockHash: undefined,
          executionPriceRaw: undefined,
          executionOraclePriceRaw: undefined,
          executionOracleFrozen: undefined,
          oracleDerivationVersion: undefined,
          vpiAssetsRaw: undefined,
          executionEconomicsVersion: undefined,
        }]}
      />
    )

    await waitFor(() => {
      expect(screen.queryByText('Final Result')).not.toBeInTheDocument()
      expect(screen.getByText('Waiting for verified market data')).toBeInTheDocument()
      expect(
        perpsTradingMocks.waitForPerpsOrderTerminal.mock.calls.length
      ).toBeGreaterThan(waitCallsBeforeReorgProof)
    })

    await act(async () => {})
    expect(screen.queryByText('Final Result')).not.toBeInTheDocument()

    rerender(
      <PerpsTradeTicket
        {...baseProps}
        ordersIndexedThroughBlockRaw={190_002_346n}
        orderHistory={[{
          ...terminalOrder,
          terminalBlockHash:
            '0xbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb',
        }]}
      />
    )

    await waitFor(() => {
      expect(screen.getByText('Final Result')).toBeInTheDocument()
      expect(screen.getByText('12.3')).toBeInTheDocument()
    })
  })

  it('polls and hydrates exact execution evidence after the terminal response', async () => {
    mockIsConnected = true
    const terminalOrder = {
      orderId: 73n,
      time: '30 Jul, 20:57',
      market: 'PLXY Perp',
      side: 'Short',
      type: 'Close',
      price: '0.9839',
      size: '100 000',
      status: 'Executed' as const,
      account: V2_ACCOUNT,
      clientOrderId: V2_CLIENT_ORDER_ID,
      commitTxHash: '0x54237f181c19e86acfd661fd217e219fd6570227dc5f0b9815589a9d278f6104' as const,
      revealTxHash: '0xebbbf75e5b32d516e9e0398d9a7b1647a1dcf434b385c0e90b123b815957eaed' as const,
      terminalBlockNumberRaw: 190_002_346n,
      terminalBlockHash: '0xaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa' as const,
      executionPriceRaw: 98_391_251n,
      executionMode: 'Live',
      receiptHash: V2_RECEIPT_HASH,
      receiptEconomics: closeReceiptEconomics({
        realizedPnlAssets: 200_000_000n,
        vpiAssets: 182_822_887n,
        carryAssets: 10_000_000n,
        executionFeeAssets: 1_000_000n,
        preSettlementBalanceAssets: 1_000_000_000n,
        postSettlementBalanceAssets: 1_006_177_113n,
      }),
      vpiAssetsRaw: 182_822_887n,
      executionEconomicsVersion: 2,
    }
    perpsTradingMocks.waitForPerpsOrderTerminal
      .mockResolvedValueOnce({
        timedOut: false,
        order: terminalOrder,
      })
      .mockResolvedValue({
        timedOut: false,
        order: {
          ...terminalOrder,
          executionOraclePriceRaw: 98_391_482n,
          executionOracleFrozen: false,
          oracleDerivationVersion: 1,
        },
      })
    const onAccountRefresh = vi.fn()
    const baseProps = {
      enableLiveTrading: true,
      initialLifecycleState: 'revealPending' as const,
      initialReviewOpen: true,
      initialDirection: 'short' as const,
      initialOrderQuantity: '100 000',
      initialOrderId: 73n,
      oraclePriceRaw: 98_391_482n,
      oraclePublishTime: Math.floor(Date.now() / 1000),
      availableToTradeRaw: 200_000_000_000n,
      walletAssetsRaw: 2_000_000_000n,
      settlementBalanceAssetsRaw: 200_000_000_000n,
      withdrawableAssetsRaw: 2_000_000_000n,
      minOpenNotionalAssets: 100_000_000n,
      minNewPositionNotionalAssets: 100_000_000n,
      onAccountRefresh,
    }

    const { rerender } = render(
      <PerpsTradeTicket {...baseProps} orderHistory={[]} />
    )

    await waitFor(() => {
      expect(screen.getByText('Final Result')).toBeInTheDocument()
    })
    const finalResult = screen.getByText('Final Result').closest('div')?.parentElement
    expect(finalResult).toBeInTheDocument()
    const insightsLink = within(finalResult!).getByRole('link', {
      name: 'View closed position details on Plether Insights',
    })
    expect(insightsLink).toHaveAttribute(
      'href',
      `https://insights.plether.com/wallets/${V2_ACCOUNT.toLowerCase()}/positions/73`
    )
    expect(within(finalResult!).queryByText('VPI charge')).not.toBeInTheDocument()
    expect(onAccountRefresh).toHaveBeenCalledTimes(1)

    await waitFor(() => {
      expect(perpsTradingMocks.waitForPerpsOrderTerminal).toHaveBeenCalledTimes(2)
    }, { timeout: 4_000 })
    expect(onAccountRefresh).toHaveBeenCalledTimes(1)

    expect(within(finalResult!).queryByText('Oracle confidence spread')).not.toBeInTheDocument()
    perpsTradingMocks.waitForPerpsOrderTerminal.mockReturnValue(
      new Promise(() => {})
    )
    rerender(
      <PerpsTradeTicket
        {...baseProps}
        orderHistory={[{
          ...terminalOrder,
          terminalBlockHash: '0xbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb',
          executionPriceRaw: 98_400_000n,
          executionOraclePriceRaw: undefined,
          executionOracleFrozen: false,
          oracleDerivationVersion: 1,
          vpiAssetsRaw: undefined,
          executionEconomicsVersion: 2,
        }]}
      />
    )

    await waitFor(() => {
      expect(onAccountRefresh).toHaveBeenCalledTimes(2)
    })
    expect(
      within(finalResult!).getByRole('link', {
        name: 'View closed position details on Plether Insights',
      })
    ).toHaveAttribute(
      'href',
      `https://insights.plether.com/wallets/${V2_ACCOUNT.toLowerCase()}/positions/73`
    )
  })

  it('keeps the execution-evidence deadline bounded across history rerenders', async () => {
    vi.useFakeTimers()
    vi.setSystemTime(new Date('2026-07-30T20:00:00Z'))
    mockIsConnected = true
    perpsTradingMocks.waitForPerpsOrderTerminal.mockReturnValue(
      new Promise(() => {})
    )
    const onAccountRefresh = vi.fn()
    const terminalOrder = {
      orderId: 74n,
      time: '30 Jul, 22:00',
      market: 'PLXY Perp',
      side: 'Long',
      type: 'Open',
      price: '0.9839',
      size: '1 000',
      status: 'Executed' as const,
      account: V2_ACCOUNT,
      clientOrderId: V2_CLIENT_ORDER_ID,
      commitTxHash:
        '0x1111111111111111111111111111111111111111111111111111111111111111' as const,
      revealTxHash:
        '0x2222222222222222222222222222222222222222222222222222222222222222' as const,
      terminalBlockNumberRaw: 190_002_347n,
      terminalBlockHash:
        '0xaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa' as const,
      executionPriceRaw: 98_391_251n,
    }
    const baseProps = {
      enableLiveTrading: true,
      initialLifecycleState: 'revealPending' as const,
      initialReviewOpen: true,
      initialOrderId: 74n,
      initialOrderQuantity: '1 000',
      oraclePriceRaw: 98_391_482n,
      availableToTradeRaw: 2_000_000_000n,
      walletAssetsRaw: 2_000_000_000n,
      settlementBalanceAssetsRaw: 2_000_000_000n,
      withdrawableAssetsRaw: 2_000_000_000n,
      minOpenNotionalAssets: 100_000_000n,
      minNewPositionNotionalAssets: 100_000_000n,
      onAccountRefresh,
    }
    const { rerender } = render(
      <PerpsTradeTicket {...baseProps} orderHistory={[terminalOrder]} />
    )

    await act(async () => {
      vi.advanceTimersByTime(0)
    })
    expect(screen.getByText('Final Result')).toBeInTheDocument()
    expect(perpsTradingMocks.waitForPerpsOrderTerminal).toHaveBeenCalledTimes(1)

    await act(async () => {
      vi.advanceTimersByTime(30_000)
    })
    rerender(
      <PerpsTradeTicket
        {...baseProps}
        orderHistory={[{ ...terminalOrder }]}
      />
    )
    await act(async () => {
      vi.advanceTimersByTime(0)
    })
    expect(perpsTradingMocks.waitForPerpsOrderTerminal).toHaveBeenCalledTimes(2)

    await act(async () => {
      vi.advanceTimersByTime(30_000)
    })
    const callsAtDeadline =
      perpsTradingMocks.waitForPerpsOrderTerminal.mock.calls.length
    rerender(
      <PerpsTradeTicket
        {...baseProps}
        orderHistory={[{ ...terminalOrder }]}
      />
    )
    await act(async () => {
      vi.advanceTimersByTime(0)
    })

    expect(
      perpsTradingMocks.waitForPerpsOrderTerminal.mock.calls.length
    ).toBe(callsAtDeadline)
  })

  it('keeps waiting for indexed lifecycle finalization after the first wait times out', async () => {
    mockIsConnected = true
    perpsTradingMocks.waitForPerpsOrderTerminal
      .mockResolvedValueOnce({ timedOut: true, order: undefined })
      .mockResolvedValueOnce({
        timedOut: false,
        order: {
          orderId: 72n,
          time: '23 Jun, 11:14',
          market: 'PLXY Perp',
          side: 'Long',
          type: 'Open',
          price: '1.0286',
          size: '1 000',
          status: 'Executed',
          account: V2_ACCOUNT,
          clientOrderId: V2_CLIENT_ORDER_ID,
          receiptHash: V2_RECEIPT_HASH,
          commitTxHash: '0x971c00000000000000000000000000000000eeab',
          revealTxHash: '0xec0c00000000000000000000000000000000d745',
          executionPriceRaw: 97_138_163n,
          executionEconomicsVersion: 2,
        },
      })

    render(
      <PerpsTradeTicket
        enableLiveTrading
        initialLifecycleState="revealPending"
        initialReviewOpen
        initialDirection="long"
        initialOrderQuantity="1 000"
        initialOrderId={72n}
        oraclePriceRaw={97_330_315n}
        oraclePublishTime={Math.floor(Date.now() / 1000)}
        availableToTradeRaw={2_000_000_000n}
        walletAssetsRaw={2_000_000_000n}
        settlementBalanceAssetsRaw={2_000_000_000n}
        withdrawableAssetsRaw={2_000_000_000n}
        minOpenNotionalAssets={100_000_000n}
        minNewPositionNotionalAssets={100_000_000n}
      />
    )

    await waitFor(() => {
      expect(perpsTradingMocks.waitForPerpsOrderTerminal).toHaveBeenCalledTimes(2)
    }, { timeout: 4_000 })

    await waitFor(() => {
      expect(screen.getByText('Final Result')).toBeInTheDocument()
    })
  })

  it('stops waiting if the order leaves pending state without executing', async () => {
    mockIsConnected = true
    perpsTradingMocks.waitForPerpsOrderTerminal.mockResolvedValue({
      timedOut: false,
      order: {
        orderId: 60n,
        time: '22 Jun, 12:03',
        market: 'PLXY Perp',
        side: 'Long',
        type: 'Cleanup',
        price: '--',
        size: '--',
        status: 'Expired / Cleaned up',
        account: V2_ACCOUNT,
        clientOrderId: V2_CLIENT_ORDER_ID,
        receiptHash: V2_RECEIPT_HASH,
        commitTxHash: '0x46cb000000000000000000000000000000001cbb',
        revealTxHash: '0x6c0d00000000000000000000000000000000b7d3',
        terminalReason: 'Expired',
      },
    })

    render(
      <PerpsTradeTicket
        enableLiveTrading
        initialLifecycleState="revealPending"
        initialReviewOpen
        initialDirection="long"
        initialOrderQuantity="1 000"
        initialOrderId={60n}
        oraclePriceRaw={97_330_315n}
        oraclePublishTime={Math.floor(Date.now() / 1000)}
        availableToTradeRaw={2_000_000_000n}
        walletAssetsRaw={2_000_000_000n}
        settlementBalanceAssetsRaw={2_000_000_000n}
        withdrawableAssetsRaw={2_000_000_000n}
        minOpenNotionalAssets={100_000_000n}
        minNewPositionNotionalAssets={100_000_000n}
      />
    )

    expect(screen.getByText('Waiting for verified market data')).toBeInTheDocument()

    await waitFor(() => {
      expect(screen.getByText('Order failed')).toBeInTheDocument()
    })

    expect(screen.getByText(/The order expired before execution/i)).toBeInTheDocument()
    expect(screen.getAllByText('Unavailable').length).toBeGreaterThan(0)
    expect(screen.queryByRole('button', { name: 'Retry finalizing' })).not.toBeInTheDocument()
    expect(screen.getByRole('button', { name: 'Back to preview' })).toBeInTheDocument()
  })

  it('shows precise failed execution prices and receipt charges without using a fresh quote as the committed limit', async () => {
    mockIsConnected = true
    perpsTradingMocks.waitForPerpsOrderTerminal.mockResolvedValue({
      timedOut: false,
      order: {
        orderId: 10725n,
        time: '21 Sep, 09:16',
        market: 'PLXY Perp',
        side: 'Long',
        type: 'Order',
        price: '1.0206',
        size: '--',
        status: 'Failed',
        account: V2_ACCOUNT,
        clientOrderId: V2_CLIENT_ORDER_ID,
        terminalReason: 'Slippage',
        executionPriceRaw: 97_936_552n,
        receiptEconomics: { executionBountyAssets: '200000', executionFeeAssets: '0' },
        revealTxHash: `0x${'ab'.repeat(32)}`,
      },
    })

    render(
      <PerpsTradeTicket
        enableLiveTrading
        initialLifecycleState="revealPending"
        initialReviewOpen
        initialDirection="long"
        initialOrderQuantity="1 000"
        initialOrderId={10725n}
        oraclePriceRaw={97_330_315n}
        oraclePublishTime={Math.floor(Date.now() / 1000)}
        availableToTradeRaw={2_000_000_000n}
      />
    )

    await waitFor(() => expect(screen.getByText('Order failed')).toBeInTheDocument())
    expect(screen.getByText(/Your price protection prevented the trade/)).toBeInTheDocument()
    expect(screen.getByText('1.02063448')).toBeInTheDocument()
    expect(screen.getByText('Maximum acceptable price').closest('div')).toHaveTextContent('Not available')
    expect(screen.getByText('Execution reward charged').closest('div')).toHaveTextContent('0.2 USDG')
    expect(screen.getByText('Trading execution fee charged').closest('div')).toHaveTextContent('0 USDG')
    expect(screen.getByText('Finalization tx').closest('div')?.querySelector('a')).toHaveAttribute(
      'href', `https://insights.plether.com/tx/0x${'ab'.repeat(32)}`,
    )
    expect(screen.getByText(/cannot be retried or finalized manually/)).toBeInTheDocument()
    expect(screen.queryByRole('button', { name: 'Retry finalizing' })).not.toBeInTheDocument()
  })

  describe('execution progress before indexed settlement', () => {
    const commitTxHash = `0x${'78'.repeat(32)}` as const
    const transactionHash = `0x${'ab'.repeat(32)}` as const
    const transactionBlockHash = `0x${'cd'.repeat(32)}` as const
    const committed: PerpsOrderHistoryRow = {
      orderId: 12n, time: '--', market: 'PLXY Perp', side: 'Long', type: 'Open',
      price: '--', size: '1 000', status: 'Committed', account: V2_ACCOUNT,
      clientOrderId: V2_CLIENT_ORDER_ID, commitTxHash,
    }
    const execution = {
      state: 'submitted' as const, orderId: 12n, orderRouter: PERPS_ARBITRUM_SEPOLIA.orderRouter,
      account: V2_ACCOUNT, clientOrderId: V2_CLIENT_ORDER_ID, commitTxHash,
      transactionHash, requiredConfirmations: 1,
    }
    const outcome = {
      orderId: 12n, account: V2_ACCOUNT, clientOrderId: V2_CLIENT_ORDER_ID,
      status: 2 as const, terminalReason: 0 as const, executionMode: 1 as const,
      terminalBlock: 11_604_786n, terminalTime: 1_788_167_807n,
      executionPrice: 98_750_341n, failedConstraint: 0 as const, receiptHash: V2_RECEIPT_HASH,
      transactionHash, transactionBlockNumber: 303_662_120n, transactionBlockHash,
    }
    const props = {
      enableLiveTrading: true, initialLifecycleState: 'revealPending' as const,
      initialReviewOpen: true, initialDirection: 'long' as const, initialOrderQuantity: '1 000',
      initialOrderId: 12n, initialCommitTxHash: commitTxHash, orderHistory: [committed],
      ordersIndexedThroughBlockRaw: 303_662_119n, oraclePriceRaw: 98_750_339n,
      oraclePublishTime: Math.floor(Date.now() / 1_000), availableToTradeRaw: 15_000_000_000n,
    }
    function queueProgress(patch: Record<string, unknown> = {}) {
      perpsTradingMocks.waitForPerpsOrderTerminal
        .mockResolvedValueOnce({ timedOut: false, order: committed, execution: { ...execution, ...patch }, executionVersion: 'submitted:1' })
        .mockReturnValue(new Promise(() => {}))
    }
    beforeEach(() => { mockIsConnected = true })

    it('shows a transaction as pending and immediately reconnects with its cursor', async () => {
      queueProgress()
      render(<PerpsTradeTicket {...props} />)
      await screen.findByText('Execution submitted')
      expect(screen.getByText('Waiting for confirmation. Your order is still pending.')).toBeVisible()
      expect(screen.getByText('Execution tx').closest('div')?.querySelector('a')).toHaveAttribute(
        'href', `https://insights.plether.com/tx/${transactionHash}`,
      )
      expect(screen.queryByText('Final Result')).not.toBeInTheDocument()
      expect(perpsTradingMocks.waitForPerpsOrderTerminal).toHaveBeenNthCalledWith(2, expect.objectContaining({ afterExecution: 'submitted:1' }))
      expect(perpsTradingMocks.readOrderLifecycleOutcome).toHaveBeenCalledWith(12n, execution)
    })

    it.each([
      { account: `0x${'90'.repeat(20)}` }, { clientOrderId: `0x${'90'.repeat(32)}` },
      { orderId: 13n }, { orderRouter: `0x${'90'.repeat(20)}` }, { commitTxHash: `0x${'90'.repeat(32)}` },
    ])('ignores progress for another committed identity', async (patch) => {
      queueProgress(patch)
      render(<PerpsTradeTicket {...props} />)
      await waitFor(() => expect(perpsTradingMocks.waitForPerpsOrderTerminal).toHaveBeenCalledTimes(2))
      expect(screen.queryByText('Execution submitted')).not.toBeInTheDocument()
      expect(perpsTradingMocks.readOrderLifecycleOutcome.mock.calls.some(call => call[1] !== undefined)).toBe(false)
    })

    it('polls candidate confirmation independently of the held long poll and never overlaps checks', async () => {
      vi.useFakeTimers()
      let finishVerification: (value: unknown) => void = () => {}
      perpsTradingMocks.readOrderLifecycleOutcome.mockImplementation((_id, candidate) => candidate
        ? new Promise(resolve => { finishVerification = resolve }) : Promise.resolve(undefined))
      queueProgress()
      const view = render(<PerpsTradeTicket {...props} />)
      await act(async () => { await Promise.resolve() })
      const targetedCalls = () => perpsTradingMocks.readOrderLifecycleOutcome.mock.calls.filter(call => call[1] !== undefined)
      expect(targetedCalls()).toHaveLength(1)
      await act(async () => { await vi.advanceTimersByTimeAsync(3_000) })
      expect(targetedCalls()).toHaveLength(1)
      await act(async () => { finishVerification(undefined) })
      await act(async () => { await vi.advanceTimersByTimeAsync(500) })
      expect(targetedCalls()).toHaveLength(2)
      const signal = perpsTradingMocks.waitForPerpsOrderTerminal.mock.calls.at(-1)?.[0].signal as AbortSignal
      view.unmount()
      expect(signal.aborted).toBe(true)
      await act(async () => { finishVerification(outcome); await vi.advanceTimersByTimeAsync(5_000) })
      expect(targetedCalls()).toHaveLength(2)
    })

    it('publishes verified success without waiting for positions or indexed economics', async () => {
      const refresh = vi.fn(() => new Promise<void>(() => {}))
      perpsTradingMocks.readOrderLifecycleOutcome.mockImplementation(async (_id, candidate) => candidate ? outcome : undefined)
      queueProgress()
      render(<PerpsTradeTicket {...props} onAccountRefresh={refresh} />)
      await screen.findByText('Final Result')
      expect(refresh).toHaveBeenCalled()
      expect(screen.queryByText('Execution submitted')).not.toBeInTheDocument()
      expect(screen.getByText('Reveal tx').closest('div')?.querySelector('a')).toHaveAttribute(
        'href', `https://insights.plether.com/tx/${transactionHash}`,
      )
      expect(screen.getAllByText('Unavailable').length).toBeGreaterThan(0)
    })

    it('ignores an in-flight receipt result after the active trading account changes', async () => {
      let finishVerification: (value: unknown) => void = () => {}
      perpsTradingMocks.readOrderLifecycleOutcome.mockImplementation((_id, candidate) => candidate
        ? new Promise(resolve => { finishVerification = resolve }) : Promise.resolve(undefined))
      queueProgress()
      const view = render(<PerpsTradeTicket {...props} />)
      await screen.findByText('Execution submitted')
      const signal = perpsTradingMocks.waitForPerpsOrderTerminal.mock.calls.at(-1)?.[0].signal as AbortSignal
      identityMocks.accountAddress = `0x${'90'.repeat(20)}`
      view.rerender(<PerpsTradeTicket {...props} />)
      await act(async () => { finishVerification(outcome) })
      expect(perpsTradingMocks.waitForPerpsOrderTerminal).toHaveBeenLastCalledWith(expect.objectContaining({ accountAddress: identityMocks.accountAddress }))
      expect(signal.aborted).toBe(true)
      expect(screen.queryByText('Execution tx')).not.toBeInTheDocument()
      expect(screen.queryByText('Final Result')).not.toBeInTheDocument()
    })

    it('retains verified success during an RPC outage and retracts it on a proven reorg', async () => {
      vi.useFakeTimers()
      let reorg = false
      let outage = false
      perpsTradingMocks.readOrderLifecycleOutcome.mockImplementation(async (_id, candidate) => {
        if (!candidate) return undefined
        if (reorg) throw new KeeperExecutionReorgedError(transactionHash)
        if (outage) throw new Error('RPC unavailable')
        return outcome
      })
      queueProgress()
      const view = render(<PerpsTradeTicket {...props} />)
      await act(async () => { await Promise.resolve() })
      expect(screen.getByText('Final Result')).toBeInTheDocument()
      outage = true
      await act(async () => { await vi.advanceTimersByTimeAsync(500) })
      expect(screen.getByText('Final Result')).toBeInTheDocument()
      expect(perpsTradingMocks.readOrderLifecycleOutcome).toHaveBeenLastCalledWith(12n, expect.objectContaining({
        observedInclusion: { blockNumber: outcome.transactionBlockNumber, blockHash: transactionBlockHash },
      }))
      reorg = true
      await act(async () => { await vi.advanceTimersByTimeAsync(500) })
      expect(screen.queryByText('Final Result')).not.toBeInTheDocument()
      expect(screen.queryByText('Execution submitted')).not.toBeInTheDocument()
      expect(screen.queryByText('Finalization tx')).not.toBeInTheDocument()
      expect(screen.getByText('Waiting for verified market data')).toBeInTheDocument()
      const staleTerminal: PerpsOrderHistoryRow = { ...committed, status: 'Executed',
        revealTxHash: transactionHash, receiptHash: V2_RECEIPT_HASH,
        terminalBlockNumberRaw: outcome.transactionBlockNumber, terminalBlockHash: transactionBlockHash,
        executionPriceRaw: outcome.executionPrice,
      }
      view.rerender(<PerpsTradeTicket {...props} orderHistory={[staleTerminal]} />)
      expect(screen.queryByText('Final Result')).not.toBeInTheDocument()
      view.unmount()
    })

    it('stops targeted receipt checking when canonical history takes over', async () => {
      vi.useFakeTimers()
      perpsTradingMocks.readOrderLifecycleOutcome.mockImplementation(async (_id, candidate) => candidate ? outcome : undefined)
      queueProgress()
      const view = render(<PerpsTradeTicket {...props} />)
      await act(async () => { await Promise.resolve() })
      expect(screen.getByText('Final Result')).toBeInTheDocument()
      const terminal: PerpsOrderHistoryRow = { ...committed, status: 'Executed',
        receiptHash: V2_RECEIPT_HASH, revealTxHash: transactionHash,
        terminalBlockNumberRaw: outcome.transactionBlockNumber, terminalBlockHash: transactionBlockHash,
        executionPriceRaw: outcome.executionPrice, executionEconomicsVersion: 2,
        executionMode: 'Normal', vpiAssetsRaw: 0n,
      }
      view.rerender(<PerpsTradeTicket {...props} orderHistory={[terminal]} ordersIndexedThroughBlockRaw={outcome.transactionBlockNumber} />)
      const calls = perpsTradingMocks.readOrderLifecycleOutcome.mock.calls.length
      await act(async () => { await vi.advanceTimersByTimeAsync(10_000) })
      expect(perpsTradingMocks.readOrderLifecycleOutcome).toHaveBeenCalledTimes(calls)
      expect(screen.getByText('Final Result')).toBeInTheDocument()
      view.unmount()
    })
  })

  it('shows a direct lifecycle constraint failure while indexed history is behind', async () => {
    mockIsConnected = true
    perpsTradingMocks.readOrderLifecycleOutcome.mockResolvedValue({
      orderId: 12n,
      account: V2_ACCOUNT,
      clientOrderId: V2_CLIENT_ORDER_ID,
      status: 3,
      terminalReason: 8,
      executionMode: 1,
      terminalBlock: 11_604_786n,
      terminalTime: 1_788_167_807n,
      executionPrice: 98_750_341n,
      failedConstraint: 2,
      receiptHash: V2_RECEIPT_HASH,
    })

    render(
      <PerpsTradeTicket
        enableLiveTrading
        initialLifecycleState="revealPending"
        initialReviewOpen
        initialDirection="long"
        initialOrderQuantity="5 000"
        initialOrderId={12n}
        initialCommitTxHash="0xd184242bd9852d24639e40d83bf0fdb3b79e12e2adcf03c26fa51c62b7be285c"
        oraclePriceRaw={98_750_339n}
        oraclePublishTime={Math.floor(Date.now() / 1_000)}
        availableToTradeRaw={15_000_000_000n}
        orderHistory={[]}
        ordersIndexedThroughBlockRaw={303_662_124n}
      />
    )

    await waitFor(() => {
      expect(screen.getByText('Order failed')).toBeInTheDocument()
    })
    expect(screen.getByText(/The execution result did not satisfy a financial limit/i))
      .toBeInTheDocument()
    expect(screen.getByText(/^Execution notional$/i))
      .toBeInTheDocument()
    expect(screen.queryByText('Keeper processing')).not.toBeInTheDocument()
  })

  it('waits for indexed terminal order confirmation after manual finalization submits', async () => {
    mockIsConnected = true
    let resolveWait: (value: {
      timedOut: boolean
      order?: {
        orderId: bigint
        time: string
        market: string
        side: string
        type: string
        price: string
        size: string
        status: string
        account: `0x${string}`
        clientOrderId: `0x${string}`
        commitTxHash: `0x${string}`
        receiptHash?: `0x${string}`
        revealTxHash?: `0x${string}`
        executionPriceRaw?: bigint
        executionEconomicsVersion?: number
      }
    }) => void = () => {}
    perpsTradingMocks.waitForPerpsOrderTerminal.mockReturnValue(
      new Promise((resolve) => {
        resolveWait = resolve
      })
    )
    perpsTradingMocks.executeOrder.mockResolvedValue({
      hash: '0x9e1f00000000000000000000000000000000cafe',
      executionPrice: 97_330_315n,
    })

    render(
      <PerpsTradeTicket
        enableLiveTrading
        initialLifecycleState="selfExecuteAvailable"
        initialReviewOpen
        initialDirection="long"
        initialOrderQuantity="1 000"
        initialOrderId={63n}
        initialCommitTxHash="0x46cb000000000000000000000000000000001cbb"
        oraclePriceRaw={97_330_315n}
        oraclePublishTime={Math.floor(Date.now() / 1000)}
        availableToTradeRaw={2_000_000_000n}
        walletAssetsRaw={2_000_000_000n}
        settlementBalanceAssetsRaw={2_000_000_000n}
        withdrawableAssetsRaw={2_000_000_000n}
        minOpenNotionalAssets={100_000_000n}
        minNewPositionNotionalAssets={100_000_000n}
      />
    )

    fireEvent.click(screen.getByRole('button', { name: 'Finalize trade' }))

    await waitFor(() => {
      expect(perpsTradingMocks.executeOrder).toHaveBeenCalledWith(63n)
    })
    expect(screen.getByText('Finalizing trade')).toBeInTheDocument()
    expect(screen.queryByText('Final Result')).not.toBeInTheDocument()

    await act(async () => {
      resolveWait({
        timedOut: false,
        order: {
          orderId: 63n,
          time: '22 Jun, 12:05',
          market: 'PLXY Perp',
          side: 'Long',
          type: 'Open',
          price: '0.9733',
          size: '1 000',
          status: 'Executed',
          account: V2_ACCOUNT,
          clientOrderId: V2_CLIENT_ORDER_ID,
          receiptHash: V2_RECEIPT_HASH,
          commitTxHash: '0x46cb000000000000000000000000000000001cbb',
          revealTxHash: '0x9e1f00000000000000000000000000000000cafe',
          executionPriceRaw: 97_330_315n,
          executionEconomicsVersion: 2,
        },
      })
    })

    await waitFor(() => {
      expect(screen.getByText('Final Result')).toBeInTheDocument()
    })
  })
  it('shows exact risk thresholds, unavailable reads, and non-price liquidation separately', () => {
    const position = { exists: true, side: 0, direction: 'long' as const, size: 10_000n * 10n ** 18n,
      entryPrice: 100_000_000n, marginAssets: 250_000_000n, unrealizedPnlAssets: 0n, maintenanceMarginAssets: 10_000_000n,
      liquidatable: false, riskStatus: 'ready' as const, liquidationPrice: 102_397_603n,
      liquidationThreshold: { status: 'boundary' as const, price: 102_397_603n }, pendingCarryAssets: 20_000_000n }
    const close = vi.fn()
    const { rerender } = render(<PerpsAccountPanel isConnected position={position} freeBuyingPowerAssets={750_000_000n} onClosePosition={close} />)
    expect(screen.getByTitle('Exact liquidation threshold: 0.97602397')).toHaveTextContent('0.9760')
    fireEvent.click(screen.getByRole('button', { name: 'Edit position margin' }))
    fireEvent.click(screen.getByRole('button', { name: /Max:/ }))
    expect(screen.getByRole('textbox')).toHaveValue('750')
    fireEvent.click(screen.getByRole('button', { name: 'Cancel' }))
    rerender(<PerpsAccountPanel isConnected position={{ ...position, riskStatus: 'unavailable', liquidationPrice: undefined, liquidationThreshold: { status: 'unavailable' } }} onClosePosition={close} />)
    expect(screen.queryByText('Not in range')).not.toBeInTheDocument()
    expect(screen.getByRole('status')).toHaveTextContent('Account risk unavailable')
    fireEvent.click(screen.getByRole('button', { name: 'Close position' }))
    expect(close).toHaveBeenCalledOnce()
    rerender(<PerpsAccountPanel isConnected position={{ ...position, liquidatable: true, liquidationPrice: undefined, liquidationThreshold: { status: 'out-of-range' }, uncoveredCarryAssets: 1n, vpiReserveUnderfunded: true }} />)
    expect(screen.getByText('Not in range')).toBeVisible()
    expect(screen.getByRole('alert')).toHaveTextContent('Liquidatable')
    expect(screen.getByRole('alert')).toHaveTextContent('does not cover accrued carry')
    expect(screen.getByRole('alert')).toHaveTextContent('VPI reserve is insufficient')
  })

  it('separates settlement from signed position equity and hides equity when flat', () => {
    const position = { exists: true, side: 0, direction: 'long' as const, size: 10_000n * 10n ** 18n,
      entryPrice: 100_000_000n, marginAssets: 250_000_000n, unrealizedPnlAssets: -255_000_000n,
      maintenanceMarginAssets: 10_000_000n, liquidatable: true }
    const { rerender } = render(<PerpsTradeTicket settlementBalanceAssetsRaw={1_000_000_000n} positionEquityAssetsRaw={-5_000_000n} currentPosition={position} />)
    expect(screen.queryByText('Portfolio value')).not.toBeInTheDocument()
    expect(screen.getByText('USDG balance').parentElement).toHaveTextContent('1 000')
    expect(screen.getByText('Position equity').parentElement).toHaveTextContent('-5')
    rerender(<PerpsTradeTicket settlementBalanceAssetsRaw={1_000_000_000n} />)
    expect(screen.queryByText('Position equity')).not.toBeInTheDocument()
    expect(screen.getByText('USDG balance')).toBeVisible()
  })

  it('highlights intraday leverage and near-FAD positions with countdown and margin shortfall actions', () => {
    const basePosition = {
      exists: true,
      side: 0,
      direction: 'long' as const,
      size: 100_000n * 10n ** 18n,
      entryPrice: 100_000_000n,
      marginAssets: 920_000_000n,
      estimatedNotionalAssets: 100_000_000_000n,
      unrealizedPnlAssets: 0n,
      maintenanceMarginAssets: 100_000_000n,
      liquidatable: false,
      riskStatus: 'ready' as const,
      pendingCarryAssets: 0n,
    }
    const { rerender } = render(
      <PerpsAccountPanel
        isConnected
        position={basePosition}
        equityAssets={920_000_000n}
        freeBuyingPowerAssets={5_000_000_000n}
        fadMarginBps={200n}
        marketPhase="open"
        marketCurrentDuration="2h 18m"
      />
    )

    expect(screen.getByText('Intraday leverage')).toBeInTheDocument()
    const insightsLink = screen.getByRole('link', { name: 'Inspect position on Plether Insights' })
    expect(insightsLink).toHaveAttribute(
      'href',
      `https://insights.plether.com/wallets/${identityMocks.accountAddress.toLowerCase()}?tab=exposure`
    )
    const alert = screen.getByRole('alert')

    rerender(
      <PerpsAccountPanel
        isConnected
        position={basePosition}
        equityAssets={920_000_000n}
        freeBuyingPowerAssets={5_000_000_000n}
        fadMarginBps={200n}
        marketPhase="open"
        marketCurrentDuration="2h 18m"
        orderHistory={[
          {
            orderId: 42n,
            time: '12:00',
            market: 'PLXY Perp',
            side: 'Long',
            type: 'Open',
            price: '1.0000',
            size: '100 000',
            status: 'Executed',
            account: identityMocks.accountAddress,
            clientOrderId: `0x${'11'.repeat(32)}`,
          },
          {
            orderId: 40n,
            time: '11:00',
            market: 'PLXY Perp',
            side: 'Short',
            type: 'Close',
            price: '1.0000',
            size: '50 000',
            status: 'Executed',
            account: identityMocks.accountAddress,
            clientOrderId: `0x${'10'.repeat(32)}`,
            receiptEconomics: { postPositionSize: '0' },
          },
        ]}
      />
    )
    expect(screen.getByRole('link', { name: 'Inspect position on Plether Insights' })).toHaveAttribute(
      'href',
      `https://insights.plether.com/wallets/${identityMocks.accountAddress.toLowerCase()}/positions/42`
    )
    expect(alert).toHaveTextContent('Intraday leverage active — liquidatable at close-only')
    expect(alert).toHaveTextContent('Close-only (FAD) in')
    expect(alert).toHaveTextContent('2h 18m')
    expect(alert).toHaveTextContent('2%')

    fireEvent.click(within(alert).getByRole('button', { name: 'Add margin' }))
    expect(screen.getByRole('heading', { name: 'Edit position margin' })).toBeInTheDocument()
    fireEvent.click(screen.getByRole('button', { name: /Cover close-only:/ }))
    expect(screen.getByRole('textbox')).toHaveValue('1 080.000001')
    fireEvent.focus(screen.getByRole('textbox'))
    expect(screen.getByRole('textbox')).toHaveValue('1080.000001')
    fireEvent.blur(screen.getByRole('textbox'))
    expect(screen.getByRole('textbox')).toHaveValue('1 080.000001')
    fireEvent.click(screen.getByRole('button', { name: 'Cancel' }))

    rerender(
      <PerpsAccountPanel
        isConnected
        position={{ ...basePosition, marginAssets: 2_450_000_000n }}
        equityAssets={2_450_000_000n}
        freeBuyingPowerAssets={5_000_000_000n}
        fadMarginBps={200n}
        marketPhase="open"
        marketCurrentDuration="2h 18m"
      />
    )
    expect(screen.queryByRole('alert')).not.toBeInTheDocument()
    expect(screen.getByText('Near close-only limit')).toBeInTheDocument()
    const status = screen.getByRole('status')
    expect(status).toHaveTextContent('Approaching close-only (FAD) margin limit')
    expect(status).toHaveTextContent('Close-only in')
    expect(status).toHaveTextContent('2h 18m')
    expect(status).toHaveTextContent('0.45% of notional')

    rerender(
      <PerpsAccountPanel
        isConnected
        position={{ ...basePosition, marginAssets: 10_000_000_000n }}
        equityAssets={10_000_000_000n}
        freeBuyingPowerAssets={5_000_000_000n}
        fadMarginBps={200n}
        marketPhase="open"
        marketCurrentDuration="2h 18m"
      />
    )
    expect(screen.queryByRole('alert')).not.toBeInTheDocument()
    expect(screen.queryByRole('status')).not.toBeInTheDocument()
    expect(screen.queryByText('Intraday leverage')).not.toBeInTheDocument()
    expect(screen.queryByText('Near close-only limit')).not.toBeInTheDocument()
  })

  it('shows an error with retry instead of No current position when account reads fail', () => {
    const onAccountRefresh = vi.fn()
    const { rerender } = render(
      <PerpsAccountPanel
        isConnected
        position={undefined}
        accountError={new Error('out of gas')}
        accountStatus="unavailable"
        onAccountRefresh={onAccountRefresh}
      />
    )
    expect(screen.getByText('Could not load position data from the network.')).toBeVisible()
    expect(screen.queryByText('No current position')).not.toBeInTheDocument()
    fireEvent.click(screen.getByRole('button', { name: 'Retry' }))
    expect(onAccountRefresh).toHaveBeenCalledOnce()

    rerender(
      <PerpsAccountPanel
        isConnected
        position={undefined}
        accountStatus="unavailable"
        onAccountRefresh={onAccountRefresh}
      />
    )
    expect(screen.getByText('Could not load position data from the network.')).toBeVisible()
    expect(screen.queryByText('No current position')).not.toBeInTheDocument()

    rerender(
      <PerpsAccountPanel
        isConnected
        position={{
          exists: false,
          side: 0,
          direction: 'long',
          size: 0n,
          entryPrice: 0n,
          marginAssets: 0n,
          unrealizedPnlAssets: 0n,
          maintenanceMarginAssets: 0n,
          liquidatable: false,
        }}
        accountStatus="ready"
        onAccountRefresh={onAccountRefresh}
      />
    )
    expect(screen.getByText('No current position')).toBeVisible()

    rerender(
      <PerpsAccountPanel
        isConnected
        position={{
          exists: true,
          side: 0,
          direction: 'long',
          size: 10_000n * 10n ** 18n,
          entryPrice: 100_000_000n,
          marginAssets: 250_000_000n,
          unrealizedPnlAssets: 0n,
          maintenanceMarginAssets: 10_000_000n,
          liquidatable: false,
        }}
        accountError={new Error('transient refresh error')}
        accountStatus="unavailable"
        onAccountRefresh={onAccountRefresh}
      />
    )
    expect(screen.getByText('PLXY Perp')).toBeVisible()
    expect(screen.getByText('Long')).toBeVisible()
    expect(screen.queryByText('Could not load position data from the network.')).not.toBeInTheDocument()
  })

  it('shows an error on open orders and margin account when account reads fail', () => {
    const onAccountRefresh = vi.fn()
    render(
      <PerpsAccountPanel
        initialTab="openOrders"
        isConnected
        pendingOrders={[]}
        accountError={new Error('out of gas')}
        onAccountRefresh={onAccountRefresh}
      />
    )
    expect(screen.getByText('Could not load open orders from the network.')).toBeVisible()
    expect(screen.queryByText('No open orders')).not.toBeInTheDocument()

    const onTicketRefresh = vi.fn()
    render(
      <PerpsTradeTicket
        enableLiveTrading
        accountError={new Error('out of gas')}
        settlementBalanceAssetsRaw={undefined}
        onAccountRefresh={onTicketRefresh}
      />
    )
    expect(screen.getByText('Could not load account balances from the network.')).toBeVisible()
    fireEvent.click(screen.getAllByRole('button', { name: 'Retry' })[1])
    expect(onTicketRefresh).toHaveBeenCalledOnce()
  })

  it('disables claim settlement and explains pending-order blocking while orders are pending', () => {
    const pendingOrder = {
      orderId: 9n,
      side: 0,
      direction: 'long' as const,
      sizeDelta: 100n * 10n ** 18n,
      marginDeltaAssets: 10_000_000n,
      acceptablePrice: 100_000_000n,
      isReduceOnly: false,
      status: 0,
      estimatedNotionalAssets: 100_000_000n,
    }
    const { rerender } = render(
      <PerpsAccountPanel
        isConnected
        traderClaimBalanceAssets={50_000_000n}
        pendingOrders={[pendingOrder]}
      />
    )
    expect(screen.getByText('Wait for pending orders to finish before settling your claim.')).toBeVisible()
    expect(screen.getByRole('button', { name: 'Settle Claim' })).toBeDisabled()

    rerender(
      <PerpsAccountPanel
        isConnected
        traderClaimBalanceAssets={50_000_000n}
        pendingOrders={[]}
      />
    )
    expect(screen.getByRole('button', { name: 'Settle Claim' })).toBeEnabled()
  })

  it('clears Reduce only when an open position closes to flat and normalizes leading zeros in order quantity', () => {
    mockIsConnected = true
    const openPosition = {
      exists: true,
      direction: 'long' as const,
      size: 1_200n * 10n ** 18n,
      entryPrice: 100_000_000n,
      marginAssets: 225_000_000n,
      estimatedNotionalAssets: 1_200_000_000n,
      dxyExposureAssets: 1_200_000_000n,
      unrealizedPnlAssets: 0n,
      liquidationPrice: 88_000_000n,
      leverageBps: 50_000,
    }
    const { rerender } = render(
      <PerpsTradeTicket
        enableLiveTrading
        currentPosition={openPosition}
        closePositionRequestId={1}
      />
    )
    expect(screen.getByLabelText('Reduce only')).toBeChecked()

    rerender(
      <PerpsTradeTicket
        enableLiveTrading
        currentPosition={undefined}
        closePositionRequestId={1}
      />
    )
    expect(screen.getByLabelText('Reduce only')).not.toBeChecked()

    const quantityInput = screen.getByLabelText('Order quantity')
    fireEvent.focus(quantityInput)
    fireEvent.change(quantityInput, { target: { value: '01200' } })
    expect(quantityInput).toHaveValue('1200')
    fireEvent.blur(quantityInput)
    expect(quantityInput).toHaveValue('1 200')
  })

  it('links ETH-paid UserOperations in the commit modal to the trading account insights page and avoids -0.0 VPI', () => {
    identityMocks.isAaManifestConfigured = true
    identityMocks.paysEthFromWallet = true
    const sampleOpHash = `0x${'ab'.repeat(32)}`
    const { unmount } = render(
      <PerpsTradeTicket
        enableLiveTrading
        initialReviewOpen
        initialLifecycleState="commitPending"
        initialUserOperationHash={sampleOpHash}
      />
    )
    const insightsLink = screen.getByRole('link', { name: 'Open UserOperation on Plether Insights' })
    expect(insightsLink).toHaveAttribute(
      'href',
      `https://insights.plether.com/trading-accounts/${V2_ACCOUNT.toLowerCase()}?op=${sampleOpHash}#operations`
    )
    unmount()

    render(
      <PerpsTradeTicket
        enableLiveTrading
        initialReviewOpen
        initialLifecycleState="executed"
        initialFinalExecutionPrice={100_000_000n}
        initialFinalExecutionEconomicsVersion={1}
        initialFinalVpiAssets={-1n}
      />
    )
    expect(screen.queryByText(/-0\.0/)).not.toBeInTheDocument()
  })

})

vi.mock('../../perps-aa/deadlineClock', () => ({ deadlineNow: () => Date.now(), refreshDeadlineClock: async () => ({ now: () => Date.now() }), observeDeadlineResponse: () => {} }))
