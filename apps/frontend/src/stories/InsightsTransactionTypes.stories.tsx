import type { Meta, StoryObj } from '@storybook/react-vite'
import { QueryClient, QueryClientProvider } from '@tanstack/react-query'
import { useMemo } from 'react'
import { MemoryRouter, Route, Routes } from 'react-router-dom'
import { encodeErrorResult, encodeFunctionData, parseAbi } from 'viem'
import type {
  TransactionDetailsResponse,
  TransactionTraceResponse,
} from '../../../insights/src/api/execution'
import { TransactionPage } from '../../../insights/src/pages/TransactionPage'
import './InsightsPositionBreakdown.css'

const TRADER_ADDR = '0xc0234eb75d698b63a4a104ba5ab44a4a7f791ba6'
const KEEPER_ADDR = '0x0bb6cd5d34be1629c85c138fafd5294b75d4eb67'
const SENIOR_VAULT = '0x1111111111111111111111111111111111111111'
const JUNIOR_VAULT = '0x2222222222222222222222222222222222222222'
const PROT_BOOK = '0x3333333333333333333333333333333333333333'
const ROUTER_ADDR = '0xb4c7548ba764e22107964637e31558af724c1c3e'
const EVALUATOR_ADDR = '0x412266d9a467150dd0ec645d12e62e116c2109b8'
const ENGINE_ADDR = '0xa3c43242f4e0a7c9a21bd7de48376d2f0779caa6'
const CLEARINGHOUSE_ADDR = '0x11bef9bab445c0e1f5b0280ee7e20498e3fc9d63'
const ENTRYPOINT_ADDR = '0x433709009b8330fda32311df1c2afa402ed8d009'
const PAYMASTER_ADDR = '0x9ff288e30489c4e29b13d6ba960612b5d6db8d50'

const SAMPLE_SLIPPAGE_ERROR_HEX = encodeErrorResult({
  abi: parseAbi([
    'error CfdOrderPolicyEvaluator__SlippageToleranceTooTight(uint256 targetPrice, uint256 requiredBound)',
  ]),
  errorName: 'CfdOrderPolicyEvaluator__SlippageToleranceTooTight',
  args: [99_500_000n, 99_750_000n],
})

const SAMPLE_KERNEL_EXECUTE_HEX = encodeFunctionData({
  abi: parseAbi(['function execute(bytes32 mode, bytes executionCalldata)']),
  functionName: 'execute',
  args: [
    '0x0000000000000000000000000000000000000000000000000000000000000000',
    '0xb4c7548ba764e22107964637e31558af724c1c3e0000000000000000000000000000000000000000000000000000000000000000',
  ],
})

const SAMPLE_COMMIT_ORDER_HEX = '0xe4275866'
const SAMPLE_ASSESS_ORDER_HEX = '0x03f52f09'

const SAMPLE_POST_OP_HEX = encodeFunctionData({
  abi: parseAbi(['function postOp(uint8 mode, bytes context, uint256 actualGasCost, uint256 actualUserOpFeePerGas)']),
  functionName: 'postOp',
  args: [1, '0x000000000000000000000000c0234eb75d698b63a4a104ba5ab44a4a7f791ba6', 87_135_752_933_240n, 100_000_000n],
})

const OPEN_TX_HASH = '0xe143be025bd3c363a456a4712a1962087be6b791e4b7969719248bc1e1e451e0'
const CLOSE_TX_HASH = '0xf243be025bd3c363a456a4712a1962087be6b791e4b7969719248bc1e1e452f1'
const COMMIT_TX_HASH = '0xa143be025bd3c363a456a4712a1962087be6b791e4b7969719248bc1e1e453a2'
const FINALIZE_TX_HASH = '0xb143be025bd3c363a456a4712a1962087be6b791e4b7969719248bc1e1e454b3'
const USEROP_HASH = '0x9999999999999999999999999999999999999999999999999999999999999999'

const SEPOLIA_NET = {
  chainId: 421614,
  releaseVersion: 'v2.1.0',
  settlementAssetSymbol: 'USDG',
}

function TransactionTypeStoryFrame({
  tx,
  trace,
}: {
  tx: TransactionDetailsResponse
  trace?: TransactionTraceResponse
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
    client.setQueryData(['insights', 'protocol', 'manifest'], {
      network: tx.network,
      contracts: [
        { key: 'orderRouter', name: 'OrderRouter', address: ROUTER_ADDR },
        { key: 'cfdOrderPolicyEvaluator', name: 'CfdOrderPolicyEvaluator', address: EVALUATOR_ADDR },
        { key: 'cfdEngine', name: 'CfdEngine', address: ENGINE_ADDR },
        { key: 'marginClearinghouse', name: 'MarginClearinghouse', address: CLEARINGHOUSE_ADDR },
      ],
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
    if (trace) {
      client.setQueryData(['insights', 'tx', tx.txHash.toLowerCase(), 'trace'], trace)
    }
    const primaryAccount = tx.events[0]?.account.toLowerCase()
    if (primaryAccount) {
      client.setQueryData(['insights', 'wallets', primaryAccount, 'exposure'], {
        account: primaryAccount,
        positions: [],
        openPosition: null,
      })
    }
    return client
  }, [tx, trace])

  return (
    <QueryClientProvider client={queryClient}>
      <MemoryRouter initialEntries={[`/tx/${tx.txHash}`]}>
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
  title: 'Insights/Transaction Types',
  component: TransactionTypeStoryFrame,
  parameters: {
    layout: 'fullscreen',
  },
} satisfies Meta<typeof TransactionTypeStoryFrame>

export default meta
type Story = StoryObj<typeof meta>

export const AddMarginTopUp: Story = {
  name: '1. Add Margin (Leverage & Risk Reduction)',
  args: {
    tx: {
      network: SEPOLIA_NET,
      txHash: '0x1111111111111111111111111111111111111111111111111111111111111111',
      txKind: 'protocol_tx',
      blockNumber: '334201050',
      occurredAt: '2026-12-01T11:02:14Z',
      executorAddress: TRADER_ADDR,
      finalizedOrders: [],
      protocolEvents: [
        {
          logIndex: 6,
          contractAddress: CLEARINGHOUSE_ADDR,
          eventName: 'MarginLocked',
          account: TRADER_ADDR,
          orderId: null,
          side: 'long',
          data: { bucket: 'ActivePositionMargin', amountAssets: '5000000000' },
        },
      ],
      events: [
        {
          id: '0x1111111111111111111111111111111111111111111111111111111111111111:6',
          activityType: 'Add margin',
          account: TRADER_ADDR,
          orderId: null,
          side: 'long',
          price: null,
          sizeDelta: null,
          amountAssets: '5000000000',
          pnlAssets: null,
          marginAction: {
            kind: 'add_margin',
            positionId: 'pos-14',
            side: 'long',
            positionSize: '378000000000000000000000',
            entryPrice: '94169000',
            entryNotionalAssets: '400000000000',
            addedMarginAssets: '5000000000',
            marginBeforeAssets: '5000000000',
            marginAfterAssets: '10000000000',
            leverageBeforeX100: 8000,
            leverageAfterX100: 4000,
            liquidationPriceBefore: '95410000',
            liquidationPriceAfter: '96820000',
            liquidationBufferBeforeBps: 117,
            liquidationBufferAfterBps: 258,
            liquidationBufferGainedBps: 141,
            openTxHash: OPEN_TX_HASH,
            openOrderId: '14',
          },
          txHash: '0x1111111111111111111111111111111111111111111111111111111111111111',
          blockNumber: '334201050',
          occurredAt: '2026-12-01T11:02:14Z',
        },
      ],
    },
  },
}

export const DepositWithGasSponsorship: Story = {
  name: '2. Deposit + Sponsored UserOperation',
  args: {
    tx: {
      network: SEPOLIA_NET,
      txHash: '0x2222222222222222222222222222222222222222222222222222222222222222',
      txKind: 'sponsored_tx',
      blockNumber: '334201120',
      occurredAt: '2026-12-01T11:04:00Z',
      executorAddress: KEEPER_ADDR,
      finalizedOrders: [],
      protocolEvents: [
        {
          logIndex: 3,
          contractAddress: CLEARINGHOUSE_ADDR,
          eventName: 'Deposit',
          account: TRADER_ADDR,
          orderId: null,
          side: null,
          data: { amountAssets: '25000000000', payer: TRADER_ADDR },
        },
      ],
      sponsoredOperation: {
        userOpHash: USEROP_HASH,
        sender: TRADER_ADDR,
        blockNumber: '334201120',
        success: true,
        actualGasCostWei: '152400000000000',
        maxCostWei: '300000000000000',
        gasUtilizationBps: 5080,
        gasSavedWei: '147600000000000',
        occurredAt: '2026-12-01T11:04:00Z',
      },
      events: [
        {
          id: '0x2222222222222222222222222222222222222222222222222222222222222222:3',
          activityType: 'Deposit',
          account: TRADER_ADDR,
          orderId: null,
          side: null,
          price: null,
          sizeDelta: null,
          amountAssets: '25000000000',
          pnlAssets: null,
          marginAction: {
            kind: 'funding',
            direction: 'deposit',
            amountAssets: '25000000000',
            payer: TRADER_ADDR,
            asset: 'USDG',
            totalDepositsThroughTxAssets: '75000000000',
            totalWithdrawalsThroughTxAssets: '10000000000',
            netDepositsThroughTxAssets: '65000000000',
            fundingTxCount: 4,
          },
          txHash: '0x2222222222222222222222222222222222222222222222222222222222222222',
          blockNumber: '334201120',
          occurredAt: '2026-12-01T11:04:00Z',
        },
      ],
    },
  },
}

export const OrderCommitWithBounds: Story = {
  name: '3. Order Commit + V3 Bounds & Finalization Link',
  args: {
    tx: {
      network: SEPOLIA_NET,
      txHash: COMMIT_TX_HASH,
      txKind: 'order_commit',
      blockNumber: '334201200',
      occurredAt: '2026-12-01T11:06:00Z',
      executorAddress: TRADER_ADDR,
      finalizedOrders: [],
      committedOrders: [
        {
          orderId: '812',
          account: TRADER_ADDR,
          side: 'long',
          commitBlock: '334201200',
          commitAt: '2026-12-01T11:06:00Z',
          terminalTxHash: FINALIZE_TX_HASH,
          terminalBlock: '334201208',
          terminalAt: '2026-12-01T11:06:02Z',
          terminalStatus: 'Executed',
          terminalReason: 'Executed',
          failureReason: null,
          failedConstraint: null,
          executionMode: 'live',
          executionPrice: '94410000',
          oraclePrice: '94410000',
          oracleUpdateId: '2068119',
          oracleFrozen: false,
          latencySeconds: 2,
          latencyBlocks: 8,
          orderProtections: {
            orderId: '812',
            boundsSource: 'onchain_intent',
            fullBoundsAvailable: true,
            summary: {
              v3EnforcedCount: 3,
              v3PassedCount: 3,
              v3FailedCount: 0,
              v3UnboundedCount: 0,
              hasTakeProfit: true,
              hasStopLoss: true,
              positionProtectionStatus: 'Armed',
            },
            executionChecks: [
              {
                key: 'price_limit',
                category: 'core',
                label: 'Max entry price (slippage bound)',
                status: 'passed',
                limitValue: '94200000',
                actualValue: '94410000',
                unit: 'price',
                detail: 'Executed 20 bps inside signed slippage cap',
              },
              {
                key: 'max_action_charge',
                category: 'accounting',
                label: 'Max VPI charge cap',
                status: 'passed',
                limitValue: '25000000',
                actualValue: '4120000',
                unit: 'usdg',
                detail: 'VPI within trader-signed ceiling',
              },
              {
                key: 'execution_window',
                category: 'core',
                label: 'Order expiry deadline',
                status: 'passed',
                limitValue: '60',
                actualValue: '2',
                unit: 'seconds',
                detail: 'Finalized 58s before expiry',
              },
            ],
            positionProtection: null,
          },
        },
      ],
      protocolEvents: [
        {
          logIndex: 4,
          contractAddress: ROUTER_ADDR,
          eventName: 'OrderCommitted',
          account: TRADER_ADDR,
          orderId: '812',
          side: 'long',
          data: { orderId: '812', side: 'long' },
        },
      ],
      events: [],
    },
  },
}

export const TpSlProtectionTriggered: Story = {
  name: '4. TP/SL Protection Triggered (Price Ladder)',
  args: {
    tx: {
      network: SEPOLIA_NET,
      txHash: '0x4444444444444444444444444444444444444444444444444444444444444444',
      txKind: 'protection_tx',
      blockNumber: '334201400',
      occurredAt: '2026-12-01T11:12:30Z',
      executorAddress: KEEPER_ADDR,
      finalizedOrders: [],
      protectionActions: [
        {
          logIndex: 9,
          eventName: 'PositionProtectionTriggered',
          account: TRADER_ADDR,
          protectionId: '77',
          status: 'Triggered',
          triggeredLeg: 'TakeProfit',
          takeProfitTriggerPrice: '93000000',
          stopLossTriggerPrice: '96000000',
          triggerMarkPrice: '92950000',
          triggerPublishTime: '2026-12-01T11:12:28Z',
          triggerOracleUpdateId: '2068250',
          triggerBountyAssets: '2500000',
          armedBlock: '334100000',
          updatedBlock: '334201400',
          parentOrderId: '501',
          parentOrderTxHash: OPEN_TX_HASH,
          parentEntryPrice: '94500000',
          parentSide: 'long',
          linkedOrderId: '599',
          linkedOrderTxHash: CLOSE_TX_HASH,
          linkedOrderStatus: 'Executed',
          linkedExecutionPrice: '92950000',
        },
      ],
      protocolEvents: [
        {
          logIndex: 9,
          contractAddress: PROT_BOOK,
          eventName: 'PositionProtectionTriggered',
          account: TRADER_ADDR,
          orderId: null,
          side: null,
          data: { protectionId: '77', triggeredLeg: 'TakeProfit' },
        },
      ],
      events: [],
    },
  },
}

export const LpVaultDepositAndMint: Story = {
  name: '5. LP Vault Activity (Senior & Junior)',
  args: {
    tx: {
      network: SEPOLIA_NET,
      txHash: '0x5555555555555555555555555555555555555555555555555555555555555555',
      txKind: 'lp_vault_tx',
      blockNumber: '334201500',
      occurredAt: '2026-12-01T11:15:00Z',
      executorAddress: TRADER_ADDR,
      finalizedOrders: [],
      lpVaultActions: [
        {
          logIndex: 4,
          vaultAddress: SENIOR_VAULT,
          tranche: 'senior',
          actionKind: 'deposit_request',
          eventName: 'DepositRequest',
          requestId: '18',
          assetsAmount: '50000000000',
          sharesAmount: null,
          owner: TRADER_ADDR,
          controller: TRADER_ADDR,
          from: null,
          to: null,
        },
        {
          logIndex: 7,
          vaultAddress: JUNIOR_VAULT,
          tranche: 'junior',
          actionKind: 'shares_minted',
          eventName: 'SharesMinted',
          requestId: null,
          assetsAmount: null,
          sharesAmount: '1250500000000',
          owner: TRADER_ADDR,
          controller: null,
          from: '0x0000000000000000000000000000000000000000',
          to: TRADER_ADDR,
        },
      ],
      protocolEvents: [
        {
          logIndex: 4,
          contractAddress: SENIOR_VAULT,
          eventName: 'DepositRequest',
          account: TRADER_ADDR,
          orderId: null,
          side: null,
          data: { requestId: '18', rawAmount: '50000000000' },
        },
        {
          logIndex: 7,
          contractAddress: JUNIOR_VAULT,
          eventName: 'SharesMinted',
          account: TRADER_ADDR,
          orderId: null,
          side: null,
          data: { shares: '1250500000000', to: TRADER_ADDR },
        },
      ],
      events: [],
    },
  },
}

export const LpEpochSettlementEnriched: Story = {
  name: '6. LP Epoch Settlement + HousePool Snapshot',
  args: {
    tx: {
      network: SEPOLIA_NET,
      txHash: '0x6666666666666666666666666666666666666666666666666666666666666666',
      txKind: 'lp_settlement',
      blockNumber: '334201600',
      occurredAt: '2026-12-01T11:20:00Z',
      executorAddress: KEEPER_ADDR,
      finalizedOrders: [],
      lpSettlement: {
        epoch: 18,
        status: 'confirmed_success',
        signerAddress: KEEPER_ADDR,
        confirmationDepth: 12,
        createdAt: '2026-12-01T11:19:48Z',
        confirmedAt: '2026-12-01T11:20:00Z',
        settlementLatencySeconds: 12,
        seniorDepositAssets: '85000000000',
        seniorRedeemAssets: '15000000000',
        juniorDepositAssets: '30000000000',
        juniorRedeemAssets: '5000000000',
        netSeniorFlowAssets: '70000000000',
        netJuniorFlowAssets: '25000000000',
        netTotalFlowAssets: '95000000000',
        totalGrossFlowAssets: '135000000000',
        seniorBacklog: false,
        juniorBacklog: false,
        entriesDeferred: false,
        vaultSnapshot: {
          blockNumber: '334201600',
          observedAt: '2026-12-01T11:20:00Z',
          markFresh: true,
          seniorTotalAssets: '750000000000',
          juniorTotalAssets: '250000000000',
          totalPoolAssets: '1000000000000',
          seniorShareBps: 7500,
          seniorSharePriceWad: '1025400000000000000',
          juniorSharePriceWad: '1089200000000000000',
        },
      },
      protocolEvents: [],
      events: [],
    },
  },
}

export const ExpiredOrderFailureDiagnosis: Story = {
  name: '7. Failed / Expired Order Diagnosis',
  args: {
    tx: {
      network: SEPOLIA_NET,
      txHash: '0x7777777777777777777777777777777777777777777777777777777777777777',
      txKind: 'order_finalization',
      blockNumber: '334201700',
      occurredAt: '2026-12-01T11:25:00Z',
      executorAddress: KEEPER_ADDR,
      batchSummary: {
        totalOrders: 1,
        executedOrders: 0,
        failedOrExpiredOrders: 1,
        uniqueAccounts: 1,
        minLatencySeconds: 62,
        medianLatencySeconds: 62,
        maxLatencySeconds: 62,
        totalVpiAssets: '0',
        oracleMinPublishTime: '2026-12-01T11:24:57Z',
        oracleMaxPublishTime: '2026-12-01T11:24:59Z',
        oracleSpreadSeconds: 2,
        oraclePrice: '94410000',
        oracleUpdateId: '2068300',
        oracleFrozen: false,
      },
      finalizedOrders: [
        {
          orderId: '905',
          account: TRADER_ADDR,
          side: 'short',
          commitTxHash: COMMIT_TX_HASH,
          commitBlock: '334201452',
          commitAt: '2026-12-01T11:23:58Z',
          finalizedBlock: '334201700',
          finalizedAt: '2026-12-01T11:25:00Z',
          oracleMinPublishTime: '2026-12-01T11:24:57Z',
          oracleMaxPublishTime: '2026-12-01T11:24:59Z',
          oracleSpreadSeconds: 2,
          commitToOracleMinSeconds: 59,
          commitToOracleMaxSeconds: 61,
          oracleToFinalizeSeconds: 1,
          latencySeconds: 62,
          latencyBlocks: 248,
          terminalStatus: 'Expired',
          terminalReason: 'Expired',
          failureReason: 'SLIPPAGE_OR_TTL',
          failedConstraint: 'SLIPPAGE_OR_TTL',
          executionMode: 'live',
          executionPrice: null,
          oraclePrice: '94410000',
          oracleUpdateId: '2068300',
          oracleFrozen: false,
          vpiAssets: null,
          frozenCloseSpreadAssets: null,
        },
      ],
      protocolEvents: [
        {
          logIndex: 5,
          contractAddress: ROUTER_ADDR,
          eventName: 'OrderFinalized',
          account: TRADER_ADDR,
          orderId: '905',
          side: 'short',
          data: { status: '3', terminalReason: 'Expired', failedConstraint: 'SLIPPAGE_OR_TTL' },
        },
      ],
      events: [],
    },
  },
}

export const RevertedSponsoredOperation: Story = {
  name: '8. Reverted Sponsored UserOperation (Slippage Revert)',
  args: {
    tx: {
      network: SEPOLIA_NET,
      txHash: '0x0914b0508ba72c5aed5af135aad1959010fa52307cd721f1174813a95e138a0f',
      txKind: 'sponsored_tx',
      blockNumber: '334269684',
      occurredAt: '2026-12-01T20:43:28Z',
      executorAddress: '0x6e57819f6c3a4357b22d2d757e7b58ab54a26128',
      finalizedOrders: [],
      protocolEvents: [],
      sponsoredOperation: {
        userOpHash: '0xf0b18057164126b1753baab0dc1770bbe11062f82bc573a56f16cde9459d54cc',
        sender: TRADER_ADDR,
        blockNumber: '334269684',
        success: false,
        actualGasCostWei: '87135752933240',
        maxCostWei: '192118126200000',
        gasUtilizationBps: 4536,
        gasSavedWei: '104982373266760',
        occurredAt: '2026-12-01T20:43:28Z',
        revertSelector: '0x37831a80',
        contractError: 'CfdOrderPolicyEvaluator__SlippageToleranceTooTight',
        revertMessage:
          "Max slippage is too tight against the protocol's on-chain mark price, which can differ from the live oracle quote. Increase max slippage above the current setting or refresh the review and try again.",
        finality: 'observed',
      },
      events: [],
    },
    trace: {
      txHash: '0x0914b0508ba72c5aed5af135aad1959010fa52307cd721f1174813a95e138a0f',
      available: true,
      truncated: false,
      frameCount: 7,
      reason: null,
      root: {
        type: 'CALL',
        from: '0x6e57819f6c3a4357b22d2d757e7b58ab54a26128',
        to: ENTRYPOINT_ADDR,
        value: '0x0',
        gas: '0x120000',
        gasUsed: '0xd4a20',
        input: '0x765e827f',
        output: null,
        error: null,
        revertReason: null,
        contractError: null,
        revertSelector: null,
        revertMessage: null,
        calls: [
          {
            type: 'CALL',
            from: ENTRYPOINT_ADDR,
            to: PAYMASTER_ADDR,
            value: '0x0',
            gas: '0x30000',
            gasUsed: '0xa410',
            input: '0x52b7512c',
            output: '0x',
            error: null,
            revertReason: null,
            contractError: null,
            revertSelector: null,
            revertMessage: null,
            calls: [],
          },
          {
            type: 'CALL',
            from: ENTRYPOINT_ADDR,
            to: ENTRYPOINT_ADDR,
            value: '0x0',
            gas: '0xc0000',
            gasUsed: '0x98200',
            input: '0x73195fa1',
            output: null,
            error: null,
            revertReason: null,
            contractError: null,
            revertSelector: null,
            revertMessage: null,
            calls: [
              {
                type: 'CALL',
                from: ENTRYPOINT_ADDR,
                to: TRADER_ADDR,
                value: '0x0',
                gas: '0xa0000',
                gasUsed: '0x81240',
                input: SAMPLE_KERNEL_EXECUTE_HEX,
                output: SAMPLE_SLIPPAGE_ERROR_HEX,
                error: 'execution reverted',
                revertReason: null,
                contractError: 'CfdOrderPolicyEvaluator__SlippageToleranceTooTight',
                revertSelector: '0x37831a80',
                revertMessage:
                  "Max slippage is too tight against the protocol's on-chain mark price, which can differ from the live oracle quote. Increase max slippage above the current setting or refresh the review and try again.",
                calls: [
                  {
                    type: 'CALL',
                    from: TRADER_ADDR,
                    to: ROUTER_ADDR,
                    value: '0x0',
                    gas: '0x90000',
                    gasUsed: '0x74100',
                    input: SAMPLE_COMMIT_ORDER_HEX,
                    output: SAMPLE_SLIPPAGE_ERROR_HEX,
                    error: 'execution reverted',
                    revertReason: null,
                    contractError: 'CfdOrderPolicyEvaluator__SlippageToleranceTooTight',
                    revertSelector: '0x37831a80',
                    revertMessage:
                      "Max slippage is too tight against the protocol's on-chain mark price, which can differ from the live oracle quote. Increase max slippage above the current setting or refresh the review and try again.",
                    calls: [
                      {
                        type: 'STATICCALL',
                        from: ROUTER_ADDR,
                        to: ENGINE_ADDR,
                        value: null,
                        gas: '0x20000',
                        gasUsed: '0x9420',
                        input: '0x5dd892b5',
                        output: '0x0000000000000000000000000000000000000000000000000000000005f23360',
                        error: null,
                        revertReason: null,
                        contractError: null,
                        revertSelector: null,
                        revertMessage: null,
                        calls: [],
                      },
                      {
                        type: 'STATICCALL',
                        from: ROUTER_ADDR,
                        to: EVALUATOR_ADDR,
                        value: null,
                        gas: '0x40000',
                        gasUsed: '0x12c80',
                        input: SAMPLE_ASSESS_ORDER_HEX,
                        output: SAMPLE_SLIPPAGE_ERROR_HEX,
                        error: 'execution reverted',
                        revertReason: null,
                        contractError: 'CfdOrderPolicyEvaluator__SlippageToleranceTooTight',
                        revertSelector: '0x37831a80',
                        revertMessage:
                          "Max slippage is too tight against the protocol's on-chain mark price, which can differ from the live oracle quote. Increase max slippage above the current setting or refresh the review and try again.",
                        calls: [],
                      },
                    ],
                  },
                ],
              },
            ],
          },
          {
            type: 'CALL',
            from: ENTRYPOINT_ADDR,
            to: PAYMASTER_ADDR,
            value: '0x0',
            gas: '0x25000',
            gasUsed: '0x8d40',
            input: SAMPLE_POST_OP_HEX,
            output: '0x',
            error: null,
            revertReason: null,
            contractError: null,
            revertSelector: null,
            revertMessage: null,
            calls: [],
          },
        ],
      },
    },
  },
}
