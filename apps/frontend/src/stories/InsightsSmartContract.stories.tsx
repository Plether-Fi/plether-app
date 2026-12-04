import type { Meta, StoryObj } from '@storybook/react-vite'
import { QueryClient, QueryClientProvider } from '@tanstack/react-query'
import { useMemo } from 'react'
import { MemoryRouter, Route, Routes } from 'react-router-dom'
import v210Manifest from '../../../../config/perps/arbitrum-sepolia-v2.1.0.json'
import type { OnchainEventsResponse } from '../../../insights/src/api/events'
import type {
  ProtocolContractCategory,
  ProtocolContractRecord,
  ProtocolManifestResponse,
} from '../../../insights/src/api/protocol'
import perpsAbiBundle from '../../../insights/src/contracts/generated/perpsContractAbis.json'
import { normalizeContractAbiBundle } from '../../../insights/src/contracts/registry'
import type { ZeroArgReadResult } from '../../../insights/src/contracts/rpc'
import { ContractDetailPage } from '../../../insights/src/pages/ContractDetailPage'
import { ProtocolPage } from '../../../insights/src/pages/ProtocolPage'
import './InsightsPositionBreakdown.css'

const CONTRACT_META: Record<
  string,
  { name: string; category: ProtocolContractCategory; role: string; usdgBalanceAssets?: string }
> = {
  settlementToken: {
    name: 'MockUSDG',
    category: 'core',
    role: 'Canonical six-decimal USDG settlement token used for trader margin and LP vaults.',
    usdgBalanceAssets: '0',
  },
  marginClearinghouse: {
    name: 'MarginClearinghouse',
    category: 'core',
    role: 'Custodies trader USDG margin, position pledges, liquidation reserves, and keeper bounties.',
    usdgBalanceAssets: '275000000000',
  },
  cfdEngine: {
    name: 'CfdEngine',
    category: 'core',
    role: 'Core perpetuals position accounting, global carry clock, VPI totals, and margin risk admission.',
    usdgBalanceAssets: '0',
  },
  cfdEnginePlanningReader: {
    name: 'CfdEnginePlanningReader',
    category: 'core',
    role: 'Constructor-bound canonical snapshot builder for deterministic open/close/liquidation planning.',
  },
  terminalNavBookV2: {
    name: 'TerminalNavBookV2',
    category: 'core',
    role: 'Maintains aggregate account-capped terminal price curves for Senior/Junior LP NAV.',
  },
  cfdEnginePlanner: {
    name: 'CfdEnginePlanner',
    category: 'core',
    role: 'Pure deterministic planner for perpetual position opens, closes, and liquidations.',
  },
  cfdEngineSettlementSidecar: {
    name: 'CfdEngineSettlementSidecar',
    category: 'core',
    role: 'Engine-authorized open, close, and liquidation settlement orchestrator.',
  },
  cfdEngineAdmin: {
    name: 'CfdEngineAdmin',
    category: 'safety',
    role: 'Timelocked governance controller for CfdEngine risk and settlement parameters.',
  },
  housePoolRedemptionMathSidecar: {
    name: 'HousePoolRedemptionMathSidecar',
    category: 'liquidity',
    role: 'Stateless pure math sidecar for Senior/Junior tranche redemption budgeting.',
  },
  housePool: {
    name: 'HousePool',
    category: 'liquidity',
    role: 'Recognized LP pool USDG custody, Senior/Junior waterfall, and round-hour LP epoch settlement.',
    usdgBalanceAssets: '760000000000',
  },
  cfdEngineProtocolLens: {
    name: 'CfdEngineProtocolLens',
    category: 'oracle',
    role: 'Read-only protocol aggregate exposure, carry, and risk state lens.',
  },
  seniorVault: {
    name: 'SeniorVault (TrancheVault)',
    category: 'liquidity',
    role: 'Senior LP tranche shares, deposit escrow, FIFO redemption queues, and funded claims.',
    usdgBalanceAssets: '42000000000',
  },
  juniorVault: {
    name: 'JuniorVault (TrancheVault)',
    category: 'liquidity',
    role: 'Junior LP tranche shares, deposit escrow, FIFO redemption queues, and funded claims.',
    usdgBalanceAssets: '18000000000',
  },
  cfdEngineAccountLens: {
    name: 'CfdEngineAccountLens',
    category: 'oracle',
    role: 'Read-only trader account equity, free buying power, and position health lens.',
  },
  cfdEngineLens: {
    name: 'CfdEngineLens',
    category: 'oracle',
    role: 'Read-only CfdEngine position, carry, VPI, and market exposure snapshot lens.',
  },
  cfdEngineOpenQuoter: {
    name: 'CfdEngineOpenQuoter',
    category: 'core',
    role: 'Read-only max-open notional and margin requirement quoter.',
  },
  cfdOrderAdmissionValidator: {
    name: 'CfdOrderAdmissionValidator',
    category: 'orders',
    role: 'Validates order commit and execution admission bounds against protocol policy.',
  },
  cfdOrderPolicyEvaluator: {
    name: 'CfdOrderPolicyEvaluator',
    category: 'orders',
    role: 'Stateless evaluator checking current Engine state against caller-pinned order bounds.',
  },
  cfdClosePreview: {
    name: 'CfdClosePreview',
    category: 'core',
    role: 'Read-only pre-commit close projection including carry, VPI, and execution fees.',
  },
  orderRouterExecutionSidecar: {
    name: 'OrderRouterExecutionSidecar',
    category: 'orders',
    role: 'Fixed delegate implementation for order preparation, isolated execution, and receipts.',
  },
  orderRecoverySidecar: {
    name: 'OrderRecoverySidecar',
    category: 'orders',
    role: 'Handles delegated order expiry and invalid-order risk-off cleanup.',
  },
  pletherOracle: {
    name: 'PletherOracle',
    category: 'oracle',
    role: 'Pyth 6-currency FX PLXY basket validation, value-guards, and FX weekend freeze schedule.',
  },
  orderRouterLiquidationBatchSidecar: {
    name: 'OrderRouterLiquidationBatchSidecar',
    category: 'orders',
    role: 'Delegate implementation for commits, mark refreshes, protection triggers, liquidations, and atomic LP settlement.',
  },
  orderLifecycleBook: {
    name: 'OrderLifecycleBook',
    category: 'orders',
    role: 'Permanent client-id identity, pending order policy, timing, and authenticated terminal receipts.',
  },
  orderRouter: {
    name: 'OrderRouter',
    category: 'orders',
    role: 'Canonical user and keeper entrypoint for global FIFO order commit, execution, expiry, protection triggers, and liquidations.',
    usdgBalanceAssets: '0',
  },
  orderRouterAdmin: {
    name: 'OrderRouterAdmin',
    category: 'safety',
    role: 'Timelocked governance controller for OrderRouter execution and oracle configuration.',
  },
  positionProtectionBook: {
    name: 'PositionProtectionBook',
    category: 'orders',
    role: 'On-chain take-profit / stop-loss protection state, trigger bounty ledger, and retry latch.',
  },
  perpsPublicLens: {
    name: 'PerpsPublicLens',
    category: 'oracle',
    role: 'Compact public read-only API for trader accounts, LP queues, and protocol safety status.',
  },
  settlementMonitorLens: {
    name: 'SettlementMonitorLens',
    category: 'oracle',
    role: 'Bounded LP settlement-route, oracle freshness, queue, and custody parity diagnostics.',
  },
  settlementMonitorLensSidecar: {
    name: 'SettlementMonitorLensSidecar',
    category: 'oracle',
    role: 'Constructor-bound read implementation behind SettlementMonitorLens.',
  },
  emergencyPauseCoordinator: {
    name: 'EmergencyPauseCoordinator',
    category: 'safety',
    role: 'Guardian containment coordinator exposing fixed pause actions for trading, LP entry, and LP settlement.',
  },
}

const ALL_V210_CONTRACTS: ProtocolContractRecord[] = Object.entries(v210Manifest.contracts).map(
  ([key, raw]) => {
    const meta = CONTRACT_META[key] ?? {
      name: key,
      category: 'core' as ProtocolContractCategory,
      role: 'Pinned Core v2.1.0 protocol contract.',
    }
    return {
      key,
      name: meta.name,
      category: meta.category,
      role: meta.role,
      address: raw.address,
      expectedCodeHash: raw.runtimeCodeHash,
      actualCodeHash: raw.runtimeCodeHash,
      verified: true,
      usdgBalanceAssets: meta.usdgBalanceAssets ?? '0',
    }
  },
)

const BASE_MANIFEST: ProtocolManifestResponse = {
  network: {
    chainId: v210Manifest.network.chainId,
    releaseVersion: v210Manifest.release.version,
    settlementAssetSymbol: v210Manifest.settlementToken.symbol,
  },
  observedAt: '2026-12-01T15:30:00Z',
  rpcAvailable: true,
  verifiedAtBlock: '333412890',
  release: {
    version: v210Manifest.release.version,
    date: v210Manifest.release.date,
    phase: v210Manifest.release.phase,
    deploymentBlock: String(v210Manifest.release.deploymentBlock),
    sourceCommit: v210Manifest.release.sourceCommit,
    forgeVersion: v210Manifest.release.forgeVersion,
    manifestSha256: v210Manifest.release.manifestSha256,
    bundleSha256: v210Manifest.release.bundleSha256,
    pythAddress: v210Manifest.release.pyth,
    schemaVersion: v210Manifest.schemaVersion,
    orderInterfaceVersion: v210Manifest.orderInterfaceVersion,
    aaManifestVersion: 'v2',
  },
  settlementToken: {
    name: v210Manifest.settlementToken.name,
    symbol: v210Manifest.settlementToken.symbol,
    decimals: v210Manifest.settlementToken.decimals,
    isMock: v210Manifest.settlementToken.isMock,
    address: v210Manifest.contracts.settlementToken.address,
  },
  safety: {
    available: true,
    phase: 'active',
    lastMarkPrice: '101428500',
    lastMarkTime: '2026-12-01T15:29:45Z',
    tradingActive: true,
    withdrawalLive: true,
    lpEpochSettlementPaused: false,
    oracleFrozen: false,
    fadWindow: false,
    housePoolPaused: false,
    degradedMode: false,
  },
  verification: {
    totalContracts: ALL_V210_CONTRACTS.length,
    verifiedCount: ALL_V210_CONTRACTS.length,
    mismatchCount: 0,
    uncheckedCount: 0,
    matchedParameters: 9,
    driftedParameters: 0,
    unavailableParameters: 0,
  },
  parameters: [
    {
      key: 'minOpenNotionalAssets',
      category: 'trader',
      label: 'Minimum open notional',
      unit: 'assets',
      contract: 'OrderRouter',
      description: 'Smallest position notional accepted by OrderRouter.commitOrder.',
      manifestDefault: '1000000000',
      liveValue: '1000000000',
      status: 'match',
    },
    {
      key: 'maxPendingOrders',
      category: 'trader',
      label: 'Max pending orders per account',
      unit: 'count',
      contract: 'OrderRouter',
      description: 'Per-account cap on concurrent pending FIFO orders.',
      manifestDefault: '5',
      liveValue: '5',
      status: 'match',
    },
    {
      key: 'maxExecutionWindowSeconds',
      category: 'oracle',
      label: 'Max execution window',
      unit: 'seconds',
      contract: 'OrderRouter',
      description: 'Deadline after commit during which keepers can execute a pending order.',
      manifestDefault: '30',
      liveValue: '30',
      status: 'match',
    },
    {
      key: 'initialMarginBps',
      category: 'trader',
      label: 'Initial margin',
      unit: 'bps',
      contract: 'CfdEngine',
      description: 'Minimum collateral ratio required to open or increase a perpetual position.',
      manifestDefault: '30',
      liveValue: '30',
      status: 'match',
    },
    {
      key: 'maintenanceMarginBps',
      category: 'liquidation',
      label: 'Maintenance margin',
      unit: 'bps',
      contract: 'CfdEngine',
      description: 'Equity floor below which an open position becomes liquidatable.',
      manifestDefault: '10',
      liveValue: '10',
      status: 'match',
    },
    {
      key: 'executionFeeBps',
      category: 'trader',
      label: 'Execution fee',
      unit: 'bps',
      contract: 'CfdEngine',
      description: 'Protocol execution fee charged on open and close notional.',
      manifestDefault: '4',
      liveValue: '4',
      status: 'match',
    },
    {
      key: 'maxSeniorExposureAssets',
      category: 'lp',
      label: 'Max Senior exposure',
      unit: 'assets',
      contract: 'HousePool',
      description: 'Hard USDG cap on active Senior tranche exposure inside HousePool.',
      manifestDefault: '10000000000000',
      liveValue: '10000000000000',
      status: 'match',
    },
    {
      key: 'maxSeniorShareBps',
      category: 'lp',
      label: 'Max Senior tranche share',
      unit: 'bps',
      contract: 'HousePool',
      description: 'Maximum share of total LP capital permitted in the Senior tranche.',
      manifestDefault: '6000',
      liveValue: '6000',
      status: 'match',
    },
    {
      key: 'lpEpochDurationSeconds',
      category: 'lp',
      label: 'LP epoch duration',
      unit: 'seconds',
      contract: 'HousePool',
      description: 'Fixed round-hour epoch cadence for LP deposit activation and redemption funding.',
      manifestDefault: '3600',
      liveValue: '3600',
      status: 'match',
    },
  ],
  contracts: ALL_V210_CONTRACTS,
  releaseHistory: [
    {
      version: 'v2.1.0',
      status: 'active',
      date: '2026-11-27',
      deploymentBlock: String(v210Manifest.release.deploymentBlock),
      summary: 'Active Arbitrum Sepolia release with Mock USDG and Order V3.',
    },
  ],
}

const SAMPLE_ZERO_ARG_READS: Record<string, Record<string, ZeroArgReadResult>> = {
  orderRouter: {
    'admin()': { status: 'success', value: v210Manifest.contracts.orderRouterAdmin.address },
    'engine()': { status: 'success', value: v210Manifest.contracts.cfdEngine.address },
    'engineLensForCommit()': {
      status: 'success',
      value: v210Manifest.contracts.cfdEngineLens.address,
    },
    'executionSidecar()': {
      status: 'success',
      value: v210Manifest.contracts.orderRouterExecutionSidecar.address,
    },
    'globalTailOrderId()': { status: 'success', value: 1481n },
    'lifecycleBook()': {
      status: 'success',
      value: v210Manifest.contracts.orderLifecycleBook.address,
    },
    'liquidationBatchSidecar()': {
      status: 'success',
      value: v210Manifest.contracts.orderRouterLiquidationBatchSidecar.address,
    },
    'maxExecutionWindowSeconds()': { status: 'success', value: 30n },
    'maxOpenOrderExecutionBountyAssets()': { status: 'success', value: 250_000n },
    'maxPendingOrders()': { status: 'success', value: 5n },
    'maxPruneOrdersPerCall()': { status: 'success', value: 16n },
    'minEngineGas()': { status: 'success', value: 1_500_000n },
    'minOpenNotionalAssets()': { status: 'success', value: 1_000_000_000n },
    'minOpenOrderExecutionBountyAssets()': { status: 'success', value: 10_000n },
    'nextCommitId()': { status: 'success', value: 1482n },
    'nextExecuteId()': { status: 'success', value: 1482n },
    'openOrderExecutionBountyBps()': { status: 'success', value: 1n },
    'pletherOracle()': {
      status: 'success',
      value: v210Manifest.contracts.pletherOracle.address,
    },
    'policyEvaluator()': {
      status: 'success',
      value: v210Manifest.contracts.cfdOrderPolicyEvaluator.address,
    },
    'positionProtectionBook()': {
      status: 'success',
      value: v210Manifest.contracts.positionProtectionBook.address,
    },
    'positionProtectionTriggerBountyAssets()': { status: 'success', value: 250_000n },
  },
  housePool: {
    'ENGINE()': { status: 'success', value: v210Manifest.contracts.cfdEngine.address },
    'ENGINE_PROTOCOL_LENS()': {
      status: 'success',
      value: v210Manifest.contracts.cfdEngineProtocolLens.address,
    },
    'LP_EPOCH_DURATION()': { status: 'success', value: 3600n },
    'MAX_FROZEN_LP_FEE_BPS()': { status: 'success', value: 200n },
    'MAX_LP_EPOCHS_PER_PHASE()': { status: 'success', value: 24n },
    'MIN_TRANCHE_DEPOSIT_ASSETS()': { status: 'success', value: 100_000_000n },
    'TIMELOCK_DELAY()': { status: 'success', value: 259200n },
    'accountedAssets()': { status: 'success', value: 760_000_000_000n },
    'areSeniorDepositReservationsWithinLimits()': { status: 'success', value: true },
    'canAcceptOrdinaryDeposits()': { status: 'success', value: true },
    'canIncreaseRisk()': { status: 'success', value: true },
    'canSettleDepositEntries()': { status: 'success', value: true },
    'currentLpEpoch()': { status: 'success', value: 498927n },
    'excessAssets()': { status: 'success', value: 0n },
    'getFreeAssets()': { status: 'success', value: 642_500_000_000n },
    'getMaxJuniorWithdraw()': { status: 'success', value: 280_000_000_000n },
    'getMaxSeniorWithdraw()': { status: 'success', value: 362_500_000_000n },
    'getSeniorDepositCapacity()': { status: 'success', value: 9_544_000_000_000n },
    'getSettlementFreeAssets()': { status: 'success', value: 642_500_000_000n },
    'hasSeedLifecycleStarted()': { status: 'success', value: true },
    'isOracleFrozen()': { status: 'success', value: false },
    'isSeedLifecycleComplete()': { status: 'success', value: true },
    'isSeniorImpairedAfterPendingDepositReconcile()': { status: 'success', value: false },
    'isTradingActive()': { status: 'success', value: true },
    'isWithdrawalLive()': { status: 'success', value: true },
    'juniorFrozenLpFeeBps()': { status: 'success', value: 0n },
    'juniorPrincipal()': { status: 'success', value: 304_000_000_000n },
    'juniorSeedInitialized()': { status: 'success', value: true },
    'juniorVault()': { status: 'success', value: v210Manifest.contracts.juniorVault.address },
    'lastReconcileTime()': { status: 'success', value: 1_796_138_400n },
    'lastSeniorCouponCheckpointTime()': { status: 'success', value: 1_796_138_400n },
    'lpEpochSettlementPaused()': { status: 'success', value: false },
    'markStalenessLimit()': { status: 'success', value: 120n },
    'maxSeniorExposureAssets()': { status: 'success', value: 10_000_000_000_000n },
    'maxSeniorShareBps()': { status: 'success', value: 6000n },
    'minTrancheDepositAssets()': { status: 'success', value: 100_000_000n },
    'owner()': { status: 'success', value: v210Manifest.release.owner },
    'paused()': { status: 'success', value: false },
    'pauser()': {
      status: 'success',
      value: v210Manifest.contracts.emergencyPauseCoordinator.address,
    },
    'pendingOwner()': { status: 'success', value: '0x0000000000000000000000000000000000000000' },
    'pendingRecapitalizationAssets()': { status: 'success', value: 0n },
    'pendingTradingRevenueAssets()': { status: 'success', value: 4_820_000_000n },
    'poolConfigActivationTime()': { status: 'success', value: 0n },
    'rawAssets()': { status: 'success', value: 760_000_000_000n },
    'reservedSeniorDepositAssets()': { status: 'success', value: 42_000_000_000n },
    'seniorFrozenLpFeeBps()': { status: 'success', value: 0n },
    'seniorHighWaterMark()': { status: 'success', value: 456_000_000_000n },
    'seniorPrincipal()': { status: 'success', value: 456_000_000_000n },
    'seniorRateBps()': { status: 'success', value: 800n },
    'seniorSeedInitialized()': { status: 'success', value: true },
    'seniorVault()': { status: 'success', value: v210Manifest.contracts.seniorVault.address },
    'settlementToken()': {
      status: 'success',
      value: v210Manifest.contracts.settlementToken.address,
    },
    'terminalDeficitAssets()': { status: 'success', value: 0n },
    'totalAssets()': { status: 'success', value: 760_000_000_000n },
    'unassignedAssets()': { status: 'success', value: 0n },
  },
  emergencyPauseCoordinator: {
    'FULL_CONTAINMENT_PAUSED_MASK()': { status: 'success', value: 7n },
    'HOUSE_POOL()': { status: 'success', value: v210Manifest.contracts.housePool.address },
    'HOUSE_POOL_PAUSED_MASK()': { status: 'success', value: 2n },
    'LP_EPOCH_SETTLEMENT_PAUSED_MASK()': { status: 'success', value: 4n },
    'RISK_OFF_PAUSED_MASK()': { status: 'success', value: 3n },
    'ROUTER_ADMIN()': {
      status: 'success',
      value: v210Manifest.contracts.orderRouterAdmin.address,
    },
    'ROUTER_ADMIN_PAUSED_MASK()': { status: 'success', value: 1n },
    'guardian()': { status: 'success', value: v210Manifest.release.guardian },
    'owner()': { status: 'success', value: v210Manifest.release.owner },
    'pendingOwner()': { status: 'success', value: '0x0000000000000000000000000000000000000000' },
  },
}

function buildSampleEvents(contractAddress: string, contractLabel: string): OnchainEventsResponse {
  return {
    network: BASE_MANIFEST.network,
    observedAt: BASE_MANIFEST.observedAt,
    hasMore: true,
    nextCursor: { beforeBlock: '333412100', beforeLog: 12 },
    events: [
      {
        id: 'evt-1',
        source: 'perps',
        eventName: 'OrderCommitted',
        contractAddress,
        contractLabel,
        txHash: '0x91e4a7c2d5b8f031a6e4c9b7d2f5a8e1c4b70d6b91e4a7c2d5b8f031a6e4c9b7',
        blockNumber: '333412845',
        logIndex: 4,
        occurredAt: '2026-12-01T15:29:12Z',
        account: '0x71c94f82e3b21094f62d50a8411f22e95489c401',
        orderId: '1481',
        data: {
          orderId: '1481',
          isLong: true,
          notionalAssets: '25000000000',
          marginAssets: '1250000000',
          executionBountyAssets: '250000',
        },
      },
      {
        id: 'evt-2',
        source: 'perps',
        eventName: 'OrderExecuted',
        contractAddress,
        contractLabel,
        txHash: '0x42b8d1f9e3a6c502b7d4e9a1c3f6b8d2e5a7c0f342b8d1f9e3a6c502b7d4e9a1',
        blockNumber: '333412854',
        logIndex: 9,
        occurredAt: '2026-12-01T15:29:15Z',
        account: '0x71c94f82e3b21094f62d50a8411f22e95489c401',
        orderId: '1481',
        data: {
          orderId: '1481',
          fillPriceWad: '101428500000000000000',
          executionFeeAssets: '10000000',
          vpiAssets: '-1240000',
        },
      },
      {
        id: 'evt-3',
        source: 'perps',
        eventName: 'OrderExpired',
        contractAddress,
        contractLabel,
        txHash: '0x7c3e5a9b1d4f6028c5e7a9b1d3f50729c4e6a8b07c3e5a9b1d4f6028c5e7a9b1',
        blockNumber: '333412410',
        logIndex: 2,
        occurredAt: '2026-12-01T15:24:02Z',
        account: '0x3a8d1b5c9f440e27c80112a6b5f7e3d901c2a918',
        orderId: '1479',
        data: {
          orderId: '1479',
          refundedMarginAssets: '500000000',
          reason: 'EXECUTION_WINDOW_ELAPSED',
        },
      },
    ],
  }
}

interface ContractStoryProps {
  contractKey: string
  tab?: 'overview' | 'read' | 'write' | 'logs' | 'events' | 'abi'
  simulateMismatch?: boolean
}

function SmartContractStoryHarness({
  contractKey,
  tab = 'overview',
  simulateMismatch = false,
}: ContractStoryProps) {
  const manifest = useMemo<ProtocolManifestResponse>(() => {
    if (!simulateMismatch) return BASE_MANIFEST
    return {
      ...BASE_MANIFEST,
      verification: {
        ...BASE_MANIFEST.verification,
        verifiedCount: BASE_MANIFEST.verification.totalContracts - 1,
        mismatchCount: 1,
      },
      contracts: BASE_MANIFEST.contracts.map((c) =>
        c.key === contractKey
          ? {
              ...c,
              actualCodeHash:
                '0xdeadbeef00000000000000000000000000000000000000000000000000001337',
              verified: false,
            }
          : c,
      ),
    }
  }, [contractKey, simulateMismatch])

  const queryClient = useMemo(() => {
    const qc = new QueryClient({
      defaultOptions: {
        queries: {
          retry: false,
          staleTime: Infinity,
          refetchInterval: false,
        },
      },
    })

    const bundle = normalizeContractAbiBundle(perpsAbiBundle)
    qc.setQueryData(['insights', 'protocol', 'manifest'], manifest)
    qc.setQueryData(['insights', 'contracts', 'abi-bundle'], bundle)
    qc.setQueryData(['insights', 'status'], {
      healthy: true,
      latestIndexedBlock: Number(manifest.verifiedAtBlock),
      latestIndexedAt: manifest.observedAt,
      chainId: manifest.network.chainId,
    })

    for (const c of manifest.contracts) {
      const addrLower = c.address.toLowerCase()
      const abiEntry = bundle.contracts[c.key]
      qc.setQueryData(
        ['insights', 'contracts', manifest.network.chainId, addrLower, 'ethBalance'],
        c.key === 'orderRouter' ? 142_500_000_000_000_000n : 0n,
      )
      if (abiEntry && SAMPLE_ZERO_ARG_READS[c.key]) {
        qc.setQueryData(
          [
            'insights',
            'contracts',
            manifest.network.chainId,
            addrLower,
            'zeroArgReads',
            abiEntry.abiSha256,
          ],
          SAMPLE_ZERO_ARG_READS[c.key],
        )
      }
      qc.setQueryData(
        ['insights', 'protocol', 'events', 'all', '', c.address, '', null, 10],
        buildSampleEvents(c.address, c.name),
      )
    }

    return qc
  }, [manifest])

  const initialPath =
    tab === 'overview'
      ? `/protocol/contracts/${contractKey}`
      : `/protocol/contracts/${contractKey}?tab=${tab}`

  return (
    <QueryClientProvider client={queryClient}>
      <MemoryRouter initialEntries={[initialPath]}>
        <div className="min-h-screen bg-app-bg px-6 py-8 text-content-primary">
          <div className="mx-auto max-w-7xl">
            <Routes>
              <Route path="/protocol" element={<ProtocolPage />} />
              <Route path="/protocol/contracts/:contractId" element={<ContractDetailPage />} />
            </Routes>
          </div>
        </div>
      </MemoryRouter>
    </QueryClientProvider>
  )
}

const meta: Meta<typeof SmartContractStoryHarness> = {
  title: 'Insights/Protocol — Smart Contract Pages',
  component: SmartContractStoryHarness,
  parameters: {
    layout: 'fullscreen',
  },
  argTypes: {
    contractKey: {
      control: 'select',
      options: ALL_V210_CONTRACTS.map((c) => c.key),
    },
    tab: {
      control: 'select',
      options: ['overview', 'read', 'write', 'logs', 'events', 'abi'],
    },
    simulateMismatch: {
      control: 'boolean',
    },
  },
}

export default meta

type Story = StoryObj<typeof SmartContractStoryHarness>

export const OrderRouterOverview: Story = {
  args: {
    contractKey: 'orderRouter',
    tab: 'overview',
  },
}

export const OrderRouterReadContract: Story = {
  args: {
    contractKey: 'orderRouter',
    tab: 'read',
  },
}

export const OrderRouterWriteSimulator: Story = {
  args: {
    contractKey: 'orderRouter',
    tab: 'write',
  },
}

export const OrderRouterEventLogs: Story = {
  args: {
    contractKey: 'orderRouter',
    tab: 'logs',
  },
}

export const OrderRouterDeclaredEvents: Story = {
  args: {
    contractKey: 'orderRouter',
    tab: 'events',
  },
}

export const CfdEngineAbiAndSelectors: Story = {
  args: {
    contractKey: 'cfdEngine',
    tab: 'abi',
  },
}

export const HousePoolOverview: Story = {
  args: {
    contractKey: 'housePool',
    tab: 'overview',
  },
}

export const EmergencyPauseCoordinator: Story = {
  args: {
    contractKey: 'emergencyPauseCoordinator',
    tab: 'overview',
  },
}

export const BytecodeMismatchWarning: Story = {
  args: {
    contractKey: 'orderRouter',
    tab: 'overview',
    simulateMismatch: true,
  },
}
