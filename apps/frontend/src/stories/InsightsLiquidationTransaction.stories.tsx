import type { Meta, StoryObj } from '@storybook/react-vite'
import { QueryClient, QueryClientProvider } from '@tanstack/react-query'
import { useMemo } from 'react'
import { MemoryRouter, Route, Routes } from 'react-router-dom'
import type { TransactionDetailsResponse } from '../../../insights/src/api/execution'
import type { WalletExposureResponse } from '../../../insights/src/api/positions'
import { TransactionPage } from '../../../insights/src/pages/TransactionPage'
import './InsightsPositionBreakdown.css'

const SEPOLIA_TX_HASH = '0x8ebdb2ef6eeea9585ee053df49c4580247c503a2e4f69af66625d52554f04617'
const SEPOLIA_OPEN_TX_HASH = '0xe143be025bd3c363a456a4712a1962087be6b791e4b7969719248bc1e1e451e0'
const TRADER_ADDR = '0xc0234eb75d698b63a4a104ba5ab44a4a7f791ba6'
const KEEPER_ADDR = '0x0bb6cd5d34be1629c85c138fafd5294b75d4eb67'
const HOUSE_POOL_ADDR = '0x23735f88637cbf329ca1c4f49b96953d25a24b4a'
const TREASURY_ADDR = '0x5a71a4094ec81165ada48aa4c27da48ec27e0d6b'
const CLEARINGHOUSE_ADDR = '0x11bef9bab445c0e1f5b0280ee7e20498e3fc9d63'
const ENGINE_ADDR = '0xa3c43242f4e0a7c9a21bd7de48376d2f0779caa6'
const ROUTER_ADDR = '0xb4c7548ba764e22107964637e31558af724c1c3e'
const USDG_ADDR = '0x66705f56f2c88c9474d021d9c6afe134205a63ce'

const SEPOLIA_LIQUIDATION_TX: TransactionDetailsResponse = {
  network: {
    chainId: 421614,
    releaseVersion: 'v2.1.0',
    settlementAssetSymbol: 'USDG',
  },
  txHash: SEPOLIA_TX_HASH,
  txKind: 'liquidation',
  blockNumber: '334145757',
  occurredAt: '2026-12-01T10:06:02Z',
  executorAddress: KEEPER_ADDR,
  batchSummary: null,
  liquidationBatch: {
    totalItems: 1,
    liquidatedCount: 1,
    skippedSolventCount: 0,
    skippedNoPositionCount: 0,
    failedCount: 0,
    totalKeeperBountyAssets: '9205359898',
    items: [
      {
        index: 0,
        account: TRADER_ADDR,
        result: 'Liquidated',
        keeperBountyAssets: '9205359898',
      },
    ],
  },
  finalizedOrders: [],
  protocolEvents: [
    {
      logIndex: 3,
      contractAddress: CLEARINGHOUSE_ADDR,
      eventName: 'MarginUnlocked',
      account: TRADER_ADDR,
      orderId: null,
      side: null,
      data: { bucket: 'ActivePositionMargin', bucketId: 0, amountAssets: '1957160628' },
    },
    {
      logIndex: 5,
      contractAddress: CLEARINGHOUSE_ADDR,
      eventName: 'AssetSeized',
      account: TRADER_ADDR,
      orderId: null,
      side: null,
      data: { amountAssets: '1957160628', recipient: ENGINE_ADDR, asset: USDG_ADDR },
    },
    {
      logIndex: 7,
      contractAddress: HOUSE_POOL_ADDR,
      eventName: 'ClaimantInflowAccounted',
      account: null,
      orderId: null,
      side: null,
      data: { caller: ENGINE_ADDR, kind: 0, cashMode: 0, amountAssets: '1957160628' },
    },
    {
      logIndex: 8,
      contractAddress: ENGINE_ADDR,
      eventName: 'CarryRealized',
      account: TRADER_ADDR,
      orderId: null,
      side: null,
      data: {
        realizedCarryAssets: '1957160628',
        freeSettlementConsumedAssets: '0',
        marginConsumedAssets: '1957160628',
        remainingUnsettledCarryAssets: '0',
      },
    },
    {
      logIndex: 9,
      contractAddress: CLEARINGHOUSE_ADDR,
      eventName: 'MarginUnlocked',
      account: TRADER_ADDR,
      orderId: null,
      side: null,
      data: { bucket: 'LiquidationReserve', bucketId: 3, amountAssets: '18410719797' },
    },
    {
      logIndex: 10,
      contractAddress: CLEARINGHOUSE_ADDR,
      eventName: 'MarginUnlocked',
      account: TRADER_ADDR,
      orderId: null,
      side: null,
      data: { bucket: 'ActivePositionMargin', bucketId: 0, amountAssets: '64979400612' },
    },
    {
      logIndex: 12,
      contractAddress: CLEARINGHOUSE_ADDR,
      eventName: 'AssetSeized',
      account: TRADER_ADDR,
      orderId: null,
      side: null,
      data: { amountAssets: '56371423649', recipient: HOUSE_POOL_ADDR, asset: USDG_ADDR },
    },
    {
      logIndex: 13,
      contractAddress: CLEARINGHOUSE_ADDR,
      eventName: 'ReservedSettlementTransferred',
      account: TRADER_ADDR,
      orderId: null,
      side: null,
      data: { amountAssets: '9205359898', recipient: KEEPER_ADDR },
    },
    {
      logIndex: 14,
      contractAddress: HOUSE_POOL_ADDR,
      eventName: 'ClaimantInflowAccounted',
      account: null,
      orderId: null,
      side: null,
      data: {
        caller: '0x0f5256ace909f20bc8c29ab7bff33eda45088c3c',
        kind: 0,
        cashMode: 0,
        amountAssets: '56371423649',
      },
    },
    {
      logIndex: 15,
      contractAddress: ENGINE_ADDR,
      eventName: 'PositionLiquidated',
      account: TRADER_ADDR,
      orderId: null,
      side: 'long',
      data: {
        size: '19550700000000000000000000',
        price: '94410358',
        keeperBountyAssets: '9205359898',
      },
    },
    {
      logIndex: 17,
      contractAddress: ROUTER_ADDR,
      eventName: 'LiquidationBatchItem',
      account: TRADER_ADDR,
      orderId: null,
      side: null,
      data: { index: 0, result: 'Liquidated', keeperBountyAssets: '9205359898' },
    },
  ],
  lpSettlement: null,
  sponsoredOperation: null,
  events: [
    {
      id: `${SEPOLIA_TX_HASH}:15`,
      activityType: 'Liquidated',
      account: TRADER_ADDR,
      orderId: null,
      side: 'long',
      price: '94410358',
      oracleUpdateId: '2068119',
      sizeDelta: '19550700000000000000000000',
      amountAssets: '9205359898',
      pnlAssets: null,
      vpiAssets: null,
      frozenCloseSpreadAssets: null,
      oracleFrozen: false,
      latencySeconds: null,
      keeperBountyAssets: '9205359898',
      liquidation: {
        timing: {
          positionOpenedAt: '2026-11-30T15:28:33Z',
          positionOpenBlock: '333933827',
          positionOpenTxHash: SEPOLIA_OPEN_TX_HASH,
          positionOpenOrderId: '14',
          holdDurationSeconds: 67049,
          holdBlocks: 211930,
          firstBreachOracleUpdateId: '2068119',
          firstBreachMinPublishTime: '2026-12-01T10:05:58Z',
          firstBreachMaxPublishTime: '2026-12-01T10:05:58Z',
          firstBreachBasketPrice: '94409640',
          firstBreachTriggerKind: 'basket_mark',
          breachToExecutionOracleSeconds: 0,
          breachToLiquidationSeconds: 4,
          breachingUpdatesCount: 1,
          priorSolventOracleUpdateId: '2068118',
          priorSolventMaxPublishTime: '2026-12-01T10:05:53Z',
          priorSolventBasketPrice: '94405077',
          oracleUpdateId: '2068119',
          oracleMinPublishTime: '2026-12-01T10:05:58Z',
          oracleMaxPublishTime: '2026-12-01T10:05:58Z',
          oracleFetchedAt: '2026-12-01T10:05:59Z',
          oracleSpreadSeconds: 0,
          oracleBasketPrice: '94409640',
          oracleToLiquidationSeconds: 4,
          publishToFetchSeconds: 1,
          fetchToLiquidationSeconds: 3,
          liquidationStalenessLimitSeconds: 15,
          stalenessBudgetUsedBps: 2667,
          adverseConfidenceDeltaRaw: '718',
          adverseConfidenceBps: 0.07,
          adverseConfidenceMultiplierBps: 2500,
        },
        position: {
          entryPrice: '94169108',
          entryNotionalAssets: '18410719797756',
          liquidationNotionalAssets: '18457885861506',
          liquidationThresholdPrice: '94407065',
          entryMarginAssets: '99935519574',
          entryLeverageX100: 18422,
          priceMoveBps: -22.8,
          maintenanceMarginBps: 10,
          maintenanceMarginAssets: '18457885861',
          preLiquidationEquityAssets: '17813336862',
          maintenanceShortfallAssets: '644548999',
          scaleInCount: 0,
          partialCloseCount: 0,
          marginAddCount: 0,
        },
        feeShare: {
          source: 'receipt_verified',
          totalChargeAssets: '18410719797',
          effectiveChargeBps: 9.97,
          keeperBountyAssets: '9205359898',
          lpFeeShareAssets: '9205359899',
          protocolTreasuryFeeAssets: '0',
          keeperShareBps: 5000,
          lpShareBps: 5000,
          protocolShareBps: 0,
          keeperAddress: KEEPER_ADDR,
          protocolTreasuryAddress: TREASURY_ADDR,
          housePoolAddress: HOUSE_POOL_ADDR,
          policyLiquidationChargeBps: 10,
          policyMinimumChargeAssets: '1000000',
          policyKeeperShareBps: 5000,
          policyProtocolShareBps: 0,
          policyLpShareBps: 5000,
        },
        settlement: {
          receiptAvailable: true,
          activeMarginUnlockedAssets: '66936561240',
          liquidationReserveUnlockedAssets: '18410719797',
          otherLockedMarginUnlockedAssets: '0',
          totalMarginUnlockedAssets: '85347281037',
          carryRealizedAssets: '1957160628',
          carryFromFreeBalanceAssets: '0',
          carryFromMarginAssets: '1957160628',
          remainingUnsettledCarryAssets: '0',
          directionalPnlAssets: '-47166063750',
          housePoolTotalInflowAssets: '56371423649',
          vpiOrOtherClawbackAssets: '0',
          badDebtAssets: '0',
          totalDebitedAssets: '67533944175',
          netAccountChangeAssets: '-67533944175',
          returnedToFreeBalanceAssets: '17813336862',
          freeBalanceSeizedAssets: '0',
        },
        batch: {
          isBatch: true,
          batchIndex: 0,
          totalItems: 1,
          liquidatedCount: 1,
          skippedSolventCount: 0,
          skippedNoPositionCount: 0,
          failedCount: 0,
          result: 'Liquidated',
        },
      },
      txHash: SEPOLIA_TX_HASH,
      blockNumber: '334145757',
      occurredAt: '2026-12-01T10:06:02Z',
    },
  ],
}

const MATCHED_WALLET_EXPOSURE: WalletExposureResponse = {
  network: {
    chainId: 421614,
    releaseVersion: 'v2.1.0',
    settlementAssetSymbol: 'USDG',
  },
  account: TRADER_ADDR,
  observedAt: '2026-12-01T10:06:10Z',
  currentMarkPrice: '94410358',
  currentMarkOracleUpdateId: '2068119',
  markObservedAt: '2026-12-01T10:05:58Z',
  maintenanceMarginBps: 10,
  activeExposure: null,
  summary: {
    totalPositions: 1,
    openPositions: 0,
    closedPositions: 0,
    liquidatedPositions: 1,
    winCount: 0,
    lossCount: 1,
    winRateBps: 0,
    longPositions: 1,
    shortPositions: 0,
    longNotionalAssets: '18410719797756',
    shortNotionalAssets: '0',
    longNotionalShareBps: 10000,
    shortNotionalShareBps: 0,
    longRealizedPnlAssets: '-67533944175',
    shortRealizedPnlAssets: '0',
    longHoldSeconds: 67049,
    shortHoldSeconds: 0,
    avgEntryLeverageX100: 18422,
    maxLeverageX100: 18422,
    currentLeverageX100: 0,
    avgHoldSeconds: 67049,
    medianHoldSeconds: 67049,
    avgNotionalAssets: '18410719797756',
    peakNotionalAssets: '18410719797756',
    avgMfeAssets: '0',
    avgMaeAssets: '-47166063750',
    tightestLiquidationBps: 0,
  },
  positions: [
    {
      positionId: 'pos-333933827-12',
      market: 'plDXY-PERP',
      status: 'liquidated',
      side: 'long',
      openedAt: '2026-11-30T15:28:33Z',
      closedAt: '2026-12-01T10:06:02Z',
      durationSeconds: 67049,
      entryPrice: '94169108',
      exitPrice: '94410358',
      currentSize: '0',
      peakSize: '19550700000000000000000000',
      peakNotionalAssets: '18410719797756',
      peakMarginAssets: '99935519574',
      entryLeverageX100: 18422,
      maxLeverageX100: 18422,
      currentLeverageX100: 0,
      realizedPnlAssets: '-67533944175',
      unrealizedPnlAssets: '0',
      netPnlAssets: '-67533944175',
      roiBps: -6758,
      totalFeesAssets: '7364287919',
      totalVpiAssets: '7223950618',
      totalKeeperBountyAssets: '9205359898',
      mfePnlAssets: '0',
      mfeBps: 0,
      mfePrice: '94169108',
      mfeOccurredAt: '2026-11-30T15:28:33Z',
      maePnlAssets: '-47166063750',
      maeBps: -2562,
      maePrice: '94410358',
      maeOccurredAt: '2026-12-01T10:06:02Z',
      liquidationPrice: '94410358',
      closestLiquidationBps: 0,
      closestLiquidationAt: '2026-12-01T10:06:02Z',
      currentLiquidationBps: null,
      liquidatable: false,
      fillCount: 2,
      scaleInCount: 0,
      partialCloseCount: 0,
      marginAddCount: 0,
      openTxHash: SEPOLIA_OPEN_TX_HASH,
      closeTxHash: SEPOLIA_TX_HASH,
      openOrderId: '14',
    },
  ],
  exposureTimeline: [],
}

function LiquidationTransactionStoryFrame({
  tx,
  logParam = '15',
}: {
  tx: TransactionDetailsResponse
  logParam?: string
}) {
  const queryClient = useMemo(() => {
    const client = new QueryClient({
      defaultOptions: {
        queries: {
          retry: false,
          staleTime: Infinity,
          refetchOnWindowFocus: false,
          refetchInterval: false,
        },
      },
    })
    client.setQueryData(['insights', 'status'], {
      healthy: true,
      latestIndexedBlock: Number(tx.blockNumber),
      latestIndexedAt: tx.occurredAt,
      chainId: tx.network.chainId,
    })
    client.setQueryData(['insights', 'divisions', 'live'], {
      status: 'ready',
      snapshotBlock: tx.blockNumber,
      snapshotAt: tx.occurredAt,
      scoringRelease: { version: tx.network.releaseVersion, assetSymbol: 'USDG' },
      walletCount: 42,
      standings: [],
    })
    client.setQueryData(['insights', 'tx', tx.txHash.toLowerCase()], tx)
    const primaryAccount = tx.events[0]?.account.toLowerCase()
    if (primaryAccount) {
      client.setQueryData(
        ['insights', 'wallets', primaryAccount, 'exposure'],
        MATCHED_WALLET_EXPOSURE,
      )
    }
    return client
  }, [tx])

  return (
    <QueryClientProvider client={queryClient}>
      <MemoryRouter initialEntries={[`/tx/${tx.txHash}?log=${logParam}`]}>
        <main className="min-h-screen bg-app-bg px-4 py-8 text-content-primary sm:px-8">
          <div className="mx-auto max-w-6xl">
            <Routes>
              <Route path="/tx/:txHash" element={<TransactionPage />} />
            </Routes>
          </div>
        </main>
      </MemoryRouter>
    </QueryClientProvider>
  )
}

const meta = {
  title: 'Insights/Liquidation Transaction',
  component: LiquidationTransactionStoryFrame,
  parameters: {
    layout: 'fullscreen',
  },
} satisfies Meta<typeof LiquidationTransactionStoryFrame>

export default meta
type Story = StoryObj<typeof meta>

export const SepoliaLiquidationExact: Story = {
  name: 'Sepolia Liquidation (0x8ebdb2ef…4617)',
  args: {
    tx: SEPOLIA_LIQUIDATION_TX,
    logParam: '15',
  },
}

export const TreasurySplitAndBatch: Story = {
  name: '50/30/20 Treasury Split + Batch',
  args: {
    tx: {
      ...SEPOLIA_LIQUIDATION_TX,
      liquidationBatch: {
        totalItems: 3,
        liquidatedCount: 2,
        skippedSolventCount: 1,
        skippedNoPositionCount: 0,
        failedCount: 0,
        totalKeeperBountyAssets: '12455359898',
        items: [
          {
            index: 0,
            account: TRADER_ADDR,
            result: 'Liquidated',
            keeperBountyAssets: '9205359898',
          },
          {
            index: 1,
            account: '0x3333333333333333333333333333333333333333',
            result: 'SkippedSolvent',
            keeperBountyAssets: '0',
          },
          {
            index: 2,
            account: '0x4444444444444444444444444444444444444444',
            result: 'Liquidated',
            keeperBountyAssets: '3250000000',
          },
        ],
      },
      events: [
        {
          ...SEPOLIA_LIQUIDATION_TX.events[0],
          liquidation: {
            ...SEPOLIA_LIQUIDATION_TX.events[0].liquidation!,
            feeShare: {
              ...SEPOLIA_LIQUIDATION_TX.events[0].liquidation!.feeShare,
              keeperBountyAssets: '9205359898',
              lpFeeShareAssets: '5523215940',
              protocolTreasuryFeeAssets: '3682143959',
              keeperShareBps: 5000,
              lpShareBps: 3000,
              protocolShareBps: 2000,
              policyKeeperShareBps: 5000,
              policyLpShareBps: 3000,
              policyProtocolShareBps: 2000,
            },
            batch: {
              isBatch: true,
              batchIndex: 0,
              totalItems: 3,
              liquidatedCount: 2,
              skippedSolventCount: 1,
              skippedNoPositionCount: 0,
              failedCount: 0,
              result: 'Liquidated',
            },
          },
        },
      ],
    },
  },
}

export const UndercollateralizedBadDebt: Story = {
  name: 'Undercollateralized (Bad Debt + Near Cutoff)',
  args: {
    tx: {
      ...SEPOLIA_LIQUIDATION_TX,
      events: [
        {
          ...SEPOLIA_LIQUIDATION_TX.events[0],
          liquidation: {
            ...SEPOLIA_LIQUIDATION_TX.events[0].liquidation!,
            timing: {
              ...SEPOLIA_LIQUIDATION_TX.events[0].liquidation!.timing,
              firstBreachOracleUpdateId: '2068116',
              firstBreachMinPublishTime: '2026-12-01T10:05:37Z',
              firstBreachMaxPublishTime: '2026-12-01T10:05:37Z',
              firstBreachBasketPrice: '94408920',
              firstBreachTriggerKind: 'basket_mark',
              breachToExecutionOracleSeconds: 12,
              breachToLiquidationSeconds: 25,
              breachingUpdatesCount: 4,
              priorSolventOracleUpdateId: '2068115',
              priorSolventMaxPublishTime: '2026-12-01T10:05:32Z',
              priorSolventBasketPrice: '94404210',
              oracleMinPublishTime: '2026-12-01T10:05:47Z',
              oracleMaxPublishTime: '2026-12-01T10:05:49Z',
              oracleFetchedAt: '2026-12-01T10:05:52Z',
              oracleSpreadSeconds: 2,
              oracleToLiquidationSeconds: 13,
              publishToFetchSeconds: 3,
              fetchToLiquidationSeconds: 10,
              stalenessBudgetUsedBps: 8667,
            },
            position: {
              ...SEPOLIA_LIQUIDATION_TX.events[0].liquidation!.position,
              priceMoveBps: -48.5,
              preLiquidationEquityAssets: '-11250000000',
              maintenanceShortfallAssets: '29707885861',
            },
            settlement: {
              ...SEPOLIA_LIQUIDATION_TX.events[0].liquidation!.settlement,
              activeMarginUnlockedAssets: '66936561240',
              liquidationReserveUnlockedAssets: '18410719797',
              totalMarginUnlockedAssets: '85347281037',
              carryRealizedAssets: '1957160628',
              directionalPnlAssets: '-76229400612',
              housePoolTotalInflowAssets: '74184760511',
              badDebtAssets: '11250000000',
              totalDebitedAssets: '85347281037',
              netAccountChangeAssets: '-85347281037',
              returnedToFreeBalanceAssets: '0',
              freeBalanceSeizedAssets: '0',
            },
          },
        },
      ],
    },
  },
}

export const ReceiptUnavailableFallback: Story = {
  name: 'Graceful Fallback (No RPC Receipt)',
  args: {
    tx: {
      ...SEPOLIA_LIQUIDATION_TX,
      liquidationBatch: null,
      protocolEvents: [SEPOLIA_LIQUIDATION_TX.protocolEvents![9]],
      events: [
        {
          ...SEPOLIA_LIQUIDATION_TX.events[0],
          liquidation: {
            ...SEPOLIA_LIQUIDATION_TX.events[0].liquidation!,
            feeShare: {
              ...SEPOLIA_LIQUIDATION_TX.events[0].liquidation!.feeShare,
              source: 'policy_derived',
            },
            position: {
              ...SEPOLIA_LIQUIDATION_TX.events[0].liquidation!.position,
              preLiquidationEquityAssets: null,
              maintenanceShortfallAssets: null,
            },
            settlement: {
              receiptAvailable: false,
              activeMarginUnlockedAssets: null,
              liquidationReserveUnlockedAssets: null,
              otherLockedMarginUnlockedAssets: null,
              totalMarginUnlockedAssets: null,
              carryRealizedAssets: null,
              carryFromFreeBalanceAssets: null,
              carryFromMarginAssets: null,
              remainingUnsettledCarryAssets: null,
              directionalPnlAssets: '-47166063750',
              housePoolTotalInflowAssets: null,
              vpiOrOtherClawbackAssets: null,
              badDebtAssets: null,
              totalDebitedAssets: null,
              netAccountChangeAssets: null,
              returnedToFreeBalanceAssets: null,
              freeBalanceSeizedAssets: null,
            },
            batch: null,
          },
        },
      ],
    },
  },
}
