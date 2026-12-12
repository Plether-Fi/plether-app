import { accountPositionFixture } from './perpsAccountFixtures'
import { useState } from 'react'
import type { Meta, StoryObj } from '@storybook/react-vite'
import { expect, userEvent, waitFor, within } from 'storybook/test'
import { PerpsAccountPanel } from '../components/PerpsAccountPanel'
import { PerpsTradeTicket } from '../components/PerpsTradeTicket'
import {
  PerpsIdentityContext,
  type PerpsIdentityContextValue,
} from '../perps-aa'
import type {
  PerpsOrderHistoryRow,
  PerpsPendingOrder,
  PerpsTradeHistoryRow,
} from '../hooks'

const ASSETS = 1_000_000n
const NOW_SECONDS = Math.floor(Date.now() / 1_000)
const STORY_ADDRESS = '0x5a71a4094Ec81165Ada48AA4c27dA48ec27E0d6B'

const STORY_IDENTITY: PerpsIdentityContextValue = {
  status: 'ready',
  ownerAddress: STORY_ADDRESS,
  accountAddress: STORY_ADDRESS,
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
}

const connectedPosition = accountPositionFixture()

const largeConnectedPosition = accountPositionFixture({ size: 4_000_000n * 10n ** 18n, entryCostAssetAtoms: 3_875_200_000_000n, positionMarginAssets: 800_000_000_000n }, 95_651_300n)

const pendingOrders = [
  {
    orderId: 72n,
    side: 0,
    direction: 'long',
    sizeDelta: 500n * 10n ** 18n,
    marginDeltaAssets: 100n * ASSETS,
    acceptablePrice: 102_400_000n,
    isReduceOnly: false,
    status: 1,
    estimatedNotionalAssets: 520n * ASSETS,
    commitTime: BigInt(NOW_SECONDS - 42),
    expiryTime: BigInt(NOW_SECONDS + 2_958),
  },
  {
    orderId: 71n,
    side: 0,
    direction: 'long',
    sizeDelta: 250n * 10n ** 18n,
    marginDeltaAssets: 0n,
    acceptablePrice: 99_100_000n,
    isReduceOnly: true,
    status: 1,
    estimatedNotionalAssets: 255n * ASSETS,
    commitTime: BigInt(NOW_SECONDS - 3_700),
    expiryTime: BigInt(NOW_SECONDS - 100),
  },
] satisfies PerpsPendingOrder[]

const failedOrderHistory = [
  {
    orderId: 69n,
    time: '14:31',
    timestampSeconds: NOW_SECONDS - 180,
    market: 'PLXY Perp',
    side: 'Long',
    type: 'Open',
    price: 'Not executed',
    size: '1 250',
    status: 'Failed: Slippage',
    account: STORY_ADDRESS,
    clientOrderId: `0x${'69'.repeat(32)}`,
    terminalReason: 'Slippage',
    commitTxHash: '0x69f100000000000000000000000000000000000000000000000000000000a801',
    revealTxHash: '0x69f100000000000000000000000000000000000000000000000000000000a802',
  },
  {
    orderId: 68n,
    time: '13:04',
    timestampSeconds: NOW_SECONDS - 5_200,
    market: 'PLXY Perp',
    side: 'Short',
    type: 'Close',
    price: 'Not executed',
    size: '600',
    status: 'Expired',
    account: STORY_ADDRESS,
    clientOrderId: `0x${'68'.repeat(32)}`,
    terminalReason: 'Expired',
    commitTxHash: '0x68d0000000000000000000000000000000000000000000000000000000004e01',
  },
] satisfies PerpsOrderHistoryRow[]

const closeTradeHistory = [
  {
    orderId: 75n,
    activityType: 'Close',
    time: '15:22',
    timestampSeconds: NOW_SECONDS - 420,
    market: 'PLXY Perp',
    side: 'Close Long',
    price: '1.0412',
    size: '650',
    pnl: '+75.40',
    txHash: '0x75c4000000000000000000000000000000000000000000000000000000001032',
  },
] satisfies PerpsTradeHistoryRow[]

const closeOrderHistory = [{
  orderId: 75n,
  time: '15:22',
  timestampSeconds: NOW_SECONDS - 420,
  market: 'PLXY Perp',
  side: 'Long',
  type: 'Close',
  price: '1.0412',
  size: '650',
  status: 'Executed',
  account: STORY_ADDRESS,
  clientOrderId: `0x${'75'.repeat(32)}`,
  commitTxHash: '0x7400000000000000000000000000000000000000000000000000000000000001',
  revealTxHash: closeTradeHistory[0].txHash,
  receiptHash: `0x${'76'.repeat(32)}`,
  activitySizeDeltaRaw: 650n * 10n ** 18n,
  receiptEconomics: {
    executionNotionalAssets: (650n * ASSETS).toString(),
    executionBountyAssets: '0',
    realizedPnlAssets: '75400000',
    vpiAssets: '2000000',
    carryAssets: '4000000',
    executionFeeAssets: '1000000',
    frozenSpreadAssets: '0',
    actionChargeAssessedAssets: '6000000',
    actionChargeCollectedAssets: '6000000',
    grossAccountDebitAssets: '7000000',
    preSettlementBalanceAssets: (1_000n * ASSETS).toString(),
    postSettlementBalanceAssets: '1068400000',
    preTraderClaimBalanceAssets: '0',
    postTraderClaimBalanceAssets: '0',
    postPositionSize: '0',
    postPositionMarginAssets: '0',
    postPositionEquityAssets: '0',
    postLeverageBps: '0',
  },
}] satisfies PerpsOrderHistoryRow[]

const unifiedOrderHistory = [
  ...closeOrderHistory,
  {
    orderId: 74n,
    time: '14:50',
    timestampSeconds: NOW_SECONDS - 2_100,
    market: 'PLXY Perp',
    side: 'Short',
    type: 'Close',
    price: '1.0195',
    size: '1 200',
    status: 'Executed',
    account: STORY_ADDRESS,
    clientOrderId: `0x${'74'.repeat(32)}`,
    commitTxHash: '0x74b2000000000000000000000000000000000000000000000000000000009c11',
    revealTxHash: '0x74b2000000000000000000000000000000000000000000000000000000009c12',
  },
  ...failedOrderHistory,
  {
    orderId: 67n,
    time: '11:20',
    timestampSeconds: NOW_SECONDS - 14_400,
    market: 'PLXY Perp',
    side: 'Long',
    type: 'Open',
    price: '1.0085',
    size: '2 500',
    status: 'Executed',
    account: STORY_ADDRESS,
    clientOrderId: `0x${'67'.repeat(32)}`,
    commitTxHash: '0x67a9000000000000000000000000000000000000000000000000000000003b01',
    revealTxHash: '0x67a9000000000000000000000000000000000000000000000000000000003b02',
  },
] satisfies PerpsOrderHistoryRow[]

const unifiedTradeHistory = [
  ...closeTradeHistory,
  {
    orderId: 74n,
    activityType: 'Close',
    time: '14:50',
    timestampSeconds: NOW_SECONDS - 2_100,
    market: 'PLXY Perp',
    side: 'Close Short',
    price: '1.0195',
    size: '1 200',
    pnl: '-18.60',
    txHash: '0x74b2000000000000000000000000000000000000000000000000000000009c12',
  },
  {
    activityType: 'Add margin',
    time: '13:40',
    timestampSeconds: NOW_SECONDS - 3_600,
    market: 'PLXY Perp',
    side: 'Add margin',
    price: '--',
    size: '250',
    txHash: '0x69c800000000000000000000000000000000000000000000000000000000f499',
  },
  {
    orderId: 67n,
    activityType: 'Open',
    time: '11:20',
    timestampSeconds: NOW_SECONDS - 14_400,
    market: 'PLXY Perp',
    side: 'Open Long',
    price: '1.0085',
    size: '2 500',
    txHash: '0x67a9000000000000000000000000000000000000000000000000000000003b02',
  },
  {
    activityType: 'Deposit',
    time: '10:05',
    timestampSeconds: NOW_SECONDS - 90_000,
    market: 'Margin Account',
    side: 'Deposit',
    price: '--',
    size: '5 000',
    txHash: '0x66e3000000000000000000000000000000000000000000000000000000007f01',
  },
] satisfies PerpsTradeHistoryRow[]

const meta: Meta<typeof PerpsAccountPanel> = {
  title: 'Perps/Account Panel',
  component: PerpsAccountPanel,
  tags: ['autodocs'],
  parameters: {
    layout: 'fullscreen',
  },
  decorators: [
    (Story) => (
      <PerpsIdentityContext.Provider value={STORY_IDENTITY}>
        <Story />
      </PerpsIdentityContext.Provider>
    ),
  ],
}

export default meta
type Story = StoryObj<typeof meta>

export const Default: Story = {
  render: () => (
    <div className="min-h-screen bg-app-bg p-4 md:p-8">
      <div className="mx-auto max-w-5xl">
        <PerpsAccountPanel />
      </div>
    </div>
  ),
}

export const TabSwitchAnimation: Story = {
  name: 'Tabs · Smooth Switch',
  render: () => (
    <div className="min-h-screen bg-app-bg p-4 md:p-8">
      <div className="mx-auto max-w-5xl">
        <PerpsAccountPanel
          isConnected
          equityAssets={448_250_000n}
          freeBuyingPowerAssets={848_250_000n}
          position={connectedPosition}
          pendingOrders={pendingOrders}
          orderHistory={unifiedOrderHistory}
          tradeHistory={unifiedTradeHistory}
          onClosePosition={() => undefined}
        />
      </div>
    </div>
  ),
  play: async ({ canvasElement }) => {
    const canvas = within(canvasElement)
    const positionTab = canvas.getByRole('button', { name: 'Position' })
    const openOrdersTab = canvas.getByRole('button', { name: 'Open Orders' })
    const historyTab = canvas.getByRole('button', { name: 'History' })
    const indicator = canvasElement.querySelector('[data-account-tab-indicator]') as HTMLElement | null

    if (!indicator) throw new Error('Account tab indicator not found')

    const expectAlignedWith = (tabButton: HTMLElement) => {
      const indicatorRect = indicator.getBoundingClientRect()
      const tabRect = tabButton.getBoundingClientRect()
      expect(Math.abs(indicatorRect.left - tabRect.left)).toBeLessThan(1.5)
      expect(Math.abs(indicatorRect.width - tabRect.width)).toBeLessThan(1.5)
    }

    await waitFor(() => {
      expectAlignedWith(positionTab)
    })

    await userEvent.click(openOrdersTab)
    expect(openOrdersTab).toHaveAttribute('aria-pressed', 'true')
    await waitFor(() => {
      expectAlignedWith(openOrdersTab)
    })

    await userEvent.click(historyTab)
    expect(historyTab).toHaveAttribute('aria-pressed', 'true')
    await waitFor(() => {
      expectAlignedWith(historyTab)
    })

    await userEvent.click(positionTab)
    expect(positionTab).toHaveAttribute('aria-pressed', 'true')
    await waitFor(() => {
      expectAlignedWith(positionTab)
    })
  },
}

export const ConnectedPosition: Story = {
  render: () => (
    <div className="min-h-screen bg-app-bg p-4 md:p-8">
      <div className="mx-auto max-w-5xl">
        <PerpsAccountPanel
          isConnected
          equityAssets={448_250_000n}
          freeBuyingPowerAssets={848_250_000n}
          position={connectedPosition}
          onClosePosition={() => undefined}
        />
      </div>
    </div>
  ),
}

export const LargeConnectedPosition: Story = {
  render: () => (
    <div className="min-h-screen bg-app-bg p-4 md:p-8">
      <div className="mx-auto max-w-5xl">
        <PerpsAccountPanel
          isConnected
          equityAssets={largeConnectedPosition.positionEquityAssets}
          freeBuyingPowerAssets={248_250n * ASSETS}
          position={largeConnectedPosition}
          onClosePosition={() => undefined}
        />
      </div>
    </div>
  ),
}

function ClosePositionFlowStory() {
  const [closePositionRequestId, setClosePositionRequestId] = useState(0)

  return (
    <div className="min-h-screen bg-app-bg p-4 md:p-8">
      <div className="mx-auto grid max-w-6xl gap-6 lg:grid-cols-[minmax(0,1fr)_320px]">
        <PerpsAccountPanel
          isConnected
          equityAssets={448_250_000n}
          freeBuyingPowerAssets={848_250_000n}
          position={connectedPosition}
          onClosePosition={() => {
            setClosePositionRequestId((requestId) => requestId + 1)
          }}
        />
        <PerpsTradeTicket
          closePositionRequestId={closePositionRequestId}
          currentPosition={connectedPosition}
          oraclePriceRaw={96_531_000n}
        />
      </div>
    </div>
  )
}

export const ClosePositionFlow: Story = {
  render: () => <ClosePositionFlowStory />,
}

export const EditPositionMargin: Story = {
  render: () => (
    <div className="min-h-screen bg-app-bg p-4 md:p-8">
      <div className="mx-auto max-w-5xl">
        <PerpsAccountPanel
          initialPositionMarginModalOpen
          isConnected
          equityAssets={448_250_000n}
          freeBuyingPowerAssets={848_250_000n}
          position={connectedPosition}
        />
      </div>
    </div>
  ),
}

export const OpenOrdersPending: Story = {
  render: () => (
    <div className="min-h-screen bg-app-bg p-4 md:p-8">
      <div className="mx-auto max-w-6xl">
        <PerpsAccountPanel initialTab="openOrders" isConnected pendingOrders={[pendingOrders[0]]} />
      </div>
    </div>
  ),
}

export const OpenOrdersPendingAndExpired: Story = {
  render: () => (
    <div className="min-h-screen bg-app-bg p-4 md:p-8">
      <div className="mx-auto max-w-6xl">
        <PerpsAccountPanel initialTab="openOrders" isConnected pendingOrders={pendingOrders} />
      </div>
    </div>
  ),
}

export const UnifiedHistory: Story = {
  render: () => (
    <div className="min-h-screen bg-app-bg p-4 md:p-8">
      <div className="mx-auto max-w-6xl">
        <PerpsAccountPanel
          initialTab="history"
          isConnected
          orderHistory={unifiedOrderHistory}
          tradeHistory={unifiedTradeHistory}
        />
      </div>
    </div>
  ),
}

export const OrderHistoryFailures: Story = {
  render: () => (
    <div className="min-h-screen bg-app-bg p-4 md:p-8">
      <div className="mx-auto max-w-6xl">
        <PerpsAccountPanel
          initialTab="history"
          initialHistoryFilter="failed"
          isConnected
          orderHistory={failedOrderHistory}
        />
      </div>
    </div>
  ),
}

export const TransactionHistoryCloseResult: Story = {
  render: () => (
    <div className="min-h-screen bg-app-bg p-4 md:p-8">
      <div className="mx-auto max-w-6xl">
        <PerpsAccountPanel
          initialTab="history"
          isConnected
          orderHistory={closeOrderHistory}
          tradeHistory={closeTradeHistory}
        />
      </div>
    </div>
  ),
}

export const UnrealizedPnlTooltip: Story = {
  render: ConnectedPosition.render,
  play: async ({ canvasElement }) => {
    const canvas = within(canvasElement)
    await userEvent.hover(canvas.getByLabelText('Unrealized PnL details'))
  },
}


export const LiquidationRegression: Story = {
  render: () => <div className="min-h-screen bg-app-bg p-8"><PerpsAccountPanel isConnected
    equityAssets={250_000_000n} freeBuyingPowerAssets={750_000_000n}
    position={accountPositionFixture({ size: 10_000n * 10n ** 18n, entryCostAssetAtoms: 10_000_000_000n, positionMarginAssets: 250_000_000n }, 100_000_000n)} /></div>,
}
export const UnavailableRisk: Story = {
  render: () => <div className="min-h-screen bg-app-bg p-8"><PerpsAccountPanel isConnected
    position={{ ...connectedPosition, riskStatus: 'unavailable', liquidationPrice: undefined, liquidationThreshold: { status: 'unavailable' }, pendingCarryAssets: undefined }} /></div>,
}
export const LiquidatableCarry: Story = {
  render: () => <div className="min-h-screen bg-app-bg p-8"><PerpsAccountPanel isConnected
    position={{ ...accountPositionFixture({ positionMarginAssets: 10_000_000_000n }), liquidatable: true, uncoveredCarryAssets: 1_250_000n }} /></div>,
}

export const LiveAnimatedCarry: Story = {
  render: () => (
    <div className="min-h-screen bg-app-bg p-4 md:p-8">
      <div className="mx-auto max-w-5xl">
        <PerpsAccountPanel
          isConnected
          equityAssets={largeConnectedPosition.positionEquityAssets}
          freeBuyingPowerAssets={248_250n * ASSETS}
          position={{
            ...largeConnectedPosition,
            pendingCarryAssets: 73_730_000n,
            carryAccrual: {
              basePendingCarryAssets: 73_730_000n,
              maxProfitAssets: 4_000_000_000_000n,
              baseCarryBps: 500n,
              lastCarryIndex: 5_287_315_765_581n,
              unsettledCarryAssets: 0n,
            },
          }}
          onClosePosition={() => undefined}
        />
      </div>
    </div>
  ),
}

const intradayLeveragePosition = accountPositionFixture(
  {
    size: 100_000n * 10n ** 18n,
    entryCostAssetAtoms: 100_000n * ASSETS,
    positionMarginAssets: 920n * ASSETS,
  },
  100_000_000n
)

const nearCloseOnlyPosition = accountPositionFixture(
  {
    size: 100_000n * 10n ** 18n,
    entryCostAssetAtoms: 100_000n * ASSETS,
    positionMarginAssets: 2_450n * ASSETS,
  },
  100_000_000n
)

export const IntradayLeveragePosition: Story = {
  render: () => (
    <div className="min-h-screen bg-app-bg p-4 md:p-8">
      <div className="mx-auto max-w-5xl">
        <PerpsAccountPanel
          isConnected
          equityAssets={920n * ASSETS}
          freeBuyingPowerAssets={5_000n * ASSETS}
          fadMarginBps={200n}
          marketPhase="open"
          marketCurrentDuration="2h 18m"
          position={intradayLeveragePosition}
          onClosePosition={() => undefined}
        />
      </div>
    </div>
  ),
}

export const NearCloseOnlyLimitPosition: Story = {
  render: () => (
    <div className="min-h-screen bg-app-bg p-4 md:p-8">
      <div className="mx-auto max-w-5xl">
        <PerpsAccountPanel
          isConnected
          equityAssets={2_450n * ASSETS}
          freeBuyingPowerAssets={5_000n * ASSETS}
          fadMarginBps={200n}
          marketPhase="open"
          marketCurrentDuration="2h 18m"
          position={nearCloseOnlyPosition}
          onClosePosition={() => undefined}
        />
      </div>
    </div>
  ),
}

export const FadRiskComparison: Story = {
  render: () => (
    <div className="min-h-screen bg-app-bg p-4 md:p-8">
      <div className="mx-auto max-w-5xl space-y-6">
        <PerpsAccountPanel
          isConnected
          equityAssets={920n * ASSETS}
          freeBuyingPowerAssets={5_000n * ASSETS}
          fadMarginBps={200n}
          marketPhase="open"
          marketCurrentDuration="2h 18m"
          position={intradayLeveragePosition}
          onClosePosition={() => undefined}
        />
        <PerpsAccountPanel
          isConnected
          equityAssets={2_450n * ASSETS}
          freeBuyingPowerAssets={5_000n * ASSETS}
          fadMarginBps={200n}
          marketPhase="open"
          marketCurrentDuration="2h 18m"
          position={nearCloseOnlyPosition}
          onClosePosition={() => undefined}
        />
      </div>
    </div>
  ),
}
