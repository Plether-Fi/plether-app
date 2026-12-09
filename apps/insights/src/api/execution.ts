import { useQuery, useQueryClient } from '@tanstack/react-query'
import { InsightsApiError } from './client'
import type { LiquidityNetworkMeta } from './liquidity'
import type { ApiErrorBody, TradeExecution, WalletActivity } from './types'

const API_ROOT = '/api/insights/v1'
const LOW_ETH_WEI_THRESHOLD = 10_000_000_000_000_000n // 0.01 ETH

export interface OrderReliabilityBucket {
  bucketStart: string
  bucketEnd: string
  totalOrders: number
  executedOrders: number
  expiredOrders: number
  otherFailedOrders: number
  pendingOrders: number
}

export interface OrderReliabilityCohort {
  windowSeconds: number
  totalOrders: number
  executedOrders: number
  expiredOrders: number
  otherFailedOrders: number
  pendingOrders: number
  activeAccounts: number
  affectedAccounts: number
  repeatAffectedAccounts: number
  fillRateBps: number | null
  expiryRateBps: number | null
  timeline?: OrderReliabilityBucket[]
}

export interface LatencyDistribution {
  sampleCount: number
  p50: number | null
  p95: number | null
  p99: number | null
  max: number | null
}

export interface ExecutionQualityResponse {
  network: LiquidityNetworkMeta
  observedAt: string
  cohortEndAt: string
  volume24hAssets: string
  orderVolume24hAssets?: string
  liquidationVolume24hAssets?: string
  pendingOrderQueue: number
  orderReliability: OrderReliabilityCohort[]
  executionLatency: {
    seconds: LatencyDistribution
    blocks: LatencyDistribution
  }
  protections: {
    indexedThroughBlock: string
    activeProtections: number
    triggered24h: number
    created24h: number
    cancelled24h: number
    expired24h: number
  }
  liquidations: {
    indexedThroughBlock: string
    updatedAt: string | null
    watchedCandidates: number
    liquidations24h: number
    bountiesPaid24hAssets: string
  }
}

export type ProtectionCheckStatus = 'passed' | 'failed' | 'not_set' | 'unavailable'

export interface OrderProtectionCheck {
  key: string
  category: string
  label: string
  status: ProtectionCheckStatus
  limitValue: string | null
  actualValue: string | null
  unit: string
  detail: string
}

export interface LinkedPositionProtection {
  protectionId: string
  parentOrderId: string | null
  linkedOrderId: string | null
  status: string
  triggeredLeg: string | null
  takeProfitTriggerPrice: string | null
  stopLossTriggerPrice: string | null
  triggerMarkPrice: string | null
  triggerOracleUpdateId?: string | null
  triggerBountyAssets: string | null
  armedBlock: string | null
  updatedBlock: string | null
  txHash: string | null
}

export interface OrderProtectionsSummary {
  v3EnforcedCount: number
  v3PassedCount: number
  v3FailedCount: number
  v3UnboundedCount: number
  hasTakeProfit: boolean
  hasStopLoss: boolean
  positionProtectionStatus: string | null
}

export interface OrderProtectionsPayload {
  orderId: string
  boundsSource: string
  fullBoundsAvailable: boolean
  summary: OrderProtectionsSummary
  executionChecks: OrderProtectionCheck[]
  positionProtection: LinkedPositionProtection | null
}

export interface LiquidationTimingInfo {
  positionOpenedAt: string | null
  positionOpenBlock: string | null
  positionOpenTxHash: string | null
  positionOpenOrderId: string | null
  holdDurationSeconds: number | null
  holdBlocks: number | null
  firstBreachOracleUpdateId?: string | null
  firstBreachMinPublishTime?: string | null
  firstBreachMaxPublishTime?: string | null
  firstBreachBasketPrice?: string | null
  firstBreachTriggerKind?: 'basket_mark' | 'adverse_confidence' | null
  breachToExecutionOracleSeconds?: number | null
  breachToLiquidationSeconds?: number | null
  breachingUpdatesCount?: number | null
  priorSolventOracleUpdateId?: string | null
  priorSolventMaxPublishTime?: string | null
  priorSolventBasketPrice?: string | null
  oracleUpdateId: string | null
  oracleMinPublishTime: string | null
  oracleMaxPublishTime: string | null
  oracleFetchedAt: string | null
  oracleSpreadSeconds: number | null
  oracleBasketPrice: string | null
  oracleToLiquidationSeconds: number | null
  publishToFetchSeconds: number | null
  fetchToLiquidationSeconds: number | null
  liquidationStalenessLimitSeconds: number | null
  stalenessBudgetUsedBps: number | null
  adverseConfidenceDeltaRaw: string | null
  adverseConfidenceBps: number | null
  adverseConfidenceMultiplierBps: number | null
}

export interface LiquidationPositionContext {
  entryPrice: string | null
  entryNotionalAssets: string | null
  liquidationNotionalAssets: string | null
  liquidationThresholdPrice?: string | null
  entryMarginAssets: string | null
  entryLeverageX100: number | null
  priceMoveBps: number | null
  maintenanceMarginBps: number | null
  maintenanceMarginAssets: string | null
  preLiquidationEquityAssets: string | null
  maintenanceShortfallAssets: string | null
  scaleInCount: number
  partialCloseCount: number
  marginAddCount: number
}

export interface LiquidationFeeShare {
  source: 'receipt_verified' | 'receipt_reconciled' | 'policy_derived' | 'unavailable'
  totalChargeAssets: string | null
  effectiveChargeBps: number | null
  keeperBountyAssets: string
  lpFeeShareAssets: string | null
  protocolTreasuryFeeAssets: string | null
  keeperShareBps: number | null
  lpShareBps: number | null
  protocolShareBps: number | null
  keeperAddress: string | null
  protocolTreasuryAddress: string | null
  housePoolAddress: string
  policyLiquidationChargeBps: number | null
  policyMinimumChargeAssets: string | null
  policyKeeperShareBps: number | null
  policyProtocolShareBps: number | null
  policyLpShareBps: number | null
}

export interface LiquidationSettlementReconciliation {
  receiptAvailable: boolean
  activeMarginUnlockedAssets: string | null
  liquidationReserveUnlockedAssets: string | null
  otherLockedMarginUnlockedAssets: string | null
  totalMarginUnlockedAssets: string | null
  carryRealizedAssets: string | null
  carryFromFreeBalanceAssets: string | null
  carryFromMarginAssets: string | null
  remainingUnsettledCarryAssets: string | null
  directionalPnlAssets: string | null
  housePoolTotalInflowAssets: string | null
  vpiOrOtherClawbackAssets: string | null
  badDebtAssets: string | null
  totalDebitedAssets: string | null
  netAccountChangeAssets: string | null
  returnedToFreeBalanceAssets: string | null
  freeBalanceSeizedAssets: string | null
}

export interface LiquidationBatchContext {
  isBatch: boolean
  batchIndex: number | null
  totalItems: number
  liquidatedCount: number
  skippedSolventCount: number
  skippedNoPositionCount: number
  failedCount: number
  result: string | null
}

export interface LiquidationForensics {
  timing: LiquidationTimingInfo
  position: LiquidationPositionContext
  feeShare: LiquidationFeeShare
  settlement: LiquidationSettlementReconciliation
  batch: LiquidationBatchContext | null
}

export interface LiquidationBatchItemRecord {
  index: number
  account: string
  result: string
  keeperBountyAssets: string
}

export interface LiquidationBatchSummary {
  totalItems: number
  liquidatedCount: number
  skippedSolventCount: number
  skippedNoPositionCount: number
  failedCount: number
  totalKeeperBountyAssets: string
  items: LiquidationBatchItemRecord[]
}

export interface AddMarginContext {
  kind: 'add_margin'
  positionId: string
  side: string
  positionSize: string
  entryPrice: string
  entryNotionalAssets: string
  addedMarginAssets: string
  marginBeforeAssets: string
  marginAfterAssets: string
  leverageBeforeX100: number
  leverageAfterX100: number
  liquidationPriceBefore: string | null
  liquidationPriceAfter: string | null
  liquidationBufferBeforeBps: number | null
  liquidationBufferAfterBps: number | null
  liquidationBufferGainedBps: number | null
  openTxHash: string
  openOrderId: string | null
}

export interface FundingActionContext {
  kind: 'funding'
  direction: 'deposit' | 'withdraw'
  amountAssets: string
  payer: string | null
  asset: string
  totalDepositsThroughTxAssets: string
  totalWithdrawalsThroughTxAssets: string
  netDepositsThroughTxAssets: string
  fundingTxCount: number
}

export interface ExpiredOrderCleanupContext {
  kind: 'expired_order_cleanup'
  orderId: string | null
  refundedAssets: string | null
  cleanupActor: string | null
  commitTxHash: string | null
  commitBlock: string | null
  commitAt: string | null
  terminalTxHash: string | null
  terminalAt: string | null
  terminalStatus: string | null
  failureReason: string | null
  failedConstraint: string | null
  commitToCleanupSeconds: number | null
}

export type MarginActionContext =
  | AddMarginContext
  | FundingActionContext
  | ExpiredOrderCleanupContext

export interface CommittedOrderRecord {
  orderId: string
  account: string | null
  side: 'long' | 'short' | 'unknown' | null
  commitBlock: string | null
  commitAt: string | null
  terminalTxHash: string | null
  terminalBlock: string | null
  terminalAt: string | null
  terminalStatus: string
  terminalReason: string | null
  failureReason: string | null
  failedConstraint: string | null
  executionMode: string | null
  executionPrice: string | null
  oraclePrice: string | null
  oracleUpdateId?: string | null
  oracleFrozen: boolean | null
  latencySeconds: number | null
  latencyBlocks: number | null
  orderProtections?: OrderProtectionsPayload | null
}

export interface TxProtectionActionRecord {
  logIndex: number
  eventName: string
  account: string
  protectionId: string
  status: string
  triggeredLeg: string | null
  takeProfitTriggerPrice: string | null
  stopLossTriggerPrice: string | null
  triggerMarkPrice: string | null
  triggerPublishTime: string | null
  triggerOracleUpdateId?: string | null
  triggerBountyAssets: string | null
  armedBlock: string | null
  updatedBlock: string | null
  parentOrderId: string | null
  parentOrderTxHash: string | null
  parentEntryPrice: string | null
  parentSide: 'long' | 'short' | 'unknown' | null
  linkedOrderId: string | null
  linkedOrderTxHash: string | null
  linkedOrderStatus: string | null
  linkedExecutionPrice: string | null
}

export interface TxLpVaultActionRecord {
  logIndex: number
  vaultAddress: string
  tranche: 'senior' | 'junior' | 'unknown'
  actionKind:
    | 'deposit_request'
    | 'redeem_request'
    | 'shares_minted'
    | 'shares_burned'
    | 'share_transfer'
  eventName: string
  requestId: string | null
  assetsAmount: string | null
  sharesAmount: string | null
  owner: string | null
  controller: string | null
  from: string | null
  to: string | null
}

export interface TxLpVaultSnapshotRecord {
  blockNumber: string
  observedAt: string
  markFresh: boolean
  seniorTotalAssets: string
  juniorTotalAssets: string
  totalPoolAssets: string
  seniorShareBps: number | null
  seniorSharePriceWad: string
  juniorSharePriceWad: string
}

export interface ProtocolTradeRecord {
  id: string
  activityType: string
  account: string
  orderId?: string | null
  side?: 'long' | 'short' | 'unknown' | null
  price?: string | null
  oracleUpdateId?: string | null
  sizeDelta?: string | null
  amountAssets?: string | null
  pnlAssets?: string | null
  vpiAssets?: string | null
  frozenCloseSpreadAssets?: string | null
  oracleFrozen?: boolean | null
  latencySeconds?: number | null
  keeperBountyAssets?: string | null
  execution?: TradeExecution | null
  orderProtections?: OrderProtectionsPayload | null
  liquidation?: LiquidationForensics | null
  marginAction?: MarginActionContext | null
  txHash: string
  blockNumber: string
  occurredAt: string
}

export interface ExecutionTradesResponse {
  network: LiquidityNetworkMeta
  trades: ProtocolTradeRecord[]
}

export type TransactionKind =
  | 'batch_finalization'
  | 'order_finalization'
  | 'order_commit'
  | 'lp_settlement'
  | 'lp_vault_tx'
  | 'protection_tx'
  | 'sponsored_tx'
  | 'liquidation'
  | 'protocol_tx'

export interface TransactionBatchSummary {
  totalOrders: number
  executedOrders: number
  failedOrExpiredOrders: number
  uniqueAccounts: number
  minLatencySeconds: number | null
  medianLatencySeconds: number | null
  maxLatencySeconds: number | null
  totalVpiAssets: string
  oracleMinPublishTime: string | null
  oracleMaxPublishTime: string | null
  oracleSpreadSeconds: number | null
  oraclePrice: string | null
  oracleUpdateId?: string | null
  oracleFrozen: boolean
}

export interface ProtocolLatencyBenchmark {
  windowLabel: string
  sampleCount: number
  minSeconds: number | null
  p25Seconds: number | null
  p50Seconds: number | null
  p75Seconds: number | null
  p95Seconds: number | null
  p99Seconds: number | null
  maxSeconds: number | null
  p50CommitToOracleSeconds: number | null
  p50OracleToFinalizeSeconds: number | null
}

export interface FinalizedOrderRecord {
  orderId: string
  account: string | null
  side: 'long' | 'short' | 'unknown' | null
  commitTxHash: string | null
  commitBlock: string | null
  commitAt: string | null
  finalizedBlock?: string | null
  finalizedAt?: string | null
  oracleMinPublishTime?: string | null
  oracleMaxPublishTime?: string | null
  oracleSpreadSeconds?: number | null
  commitToOracleMinSeconds?: number | null
  commitToOracleMaxSeconds?: number | null
  oracleToFinalizeSeconds?: number | null
  latencySeconds: number | null
  latencyBlocks: number | null
  latencyPercentile?: number | null
  terminalStatus: string
  terminalReason: string | null
  failureReason: string | null
  failedConstraint: string | null
  executionMode: string | null
  executionPrice: string | null
  oraclePrice: string | null
  oracleUpdateId?: string | null
  oracleFrozen: boolean | null
  vpiAssets: string | null
  frozenCloseSpreadAssets: string | null
  orderProtections?: OrderProtectionsPayload | null
}

export interface ProtocolEventRecord {
  logIndex: number
  contractAddress: string
  eventName: string
  account: string | null
  orderId: string | null
  side: 'long' | 'short' | 'unknown' | null
  data: Record<string, unknown>
}

export interface TxLpSettlementRecord {
  epoch: number
  status: string
  signerAddress?: string | null
  confirmationDepth?: number | null
  createdAt?: string | null
  confirmedAt?: string | null
  settlementLatencySeconds?: number | null
  seniorDepositAssets: string | null
  seniorRedeemAssets: string | null
  juniorDepositAssets: string | null
  juniorRedeemAssets: string | null
  netSeniorFlowAssets?: string | null
  netJuniorFlowAssets?: string | null
  netTotalFlowAssets?: string | null
  totalGrossFlowAssets?: string | null
  seniorBacklog: boolean | null
  juniorBacklog: boolean | null
  entriesDeferred: boolean | null
  vaultSnapshot?: TxLpVaultSnapshotRecord | null
}

export interface TxSponsoredOperationRecord {
  userOpHash: string
  sender: string
  blockNumber: string
  success: boolean
  actualGasCostWei: string
  maxCostWei: string
  gasUtilizationBps?: number | null
  gasSavedWei?: string | null
  occurredAt: string
  revertSelector?: string | null
  contractError?: string | null
  revertMessage?: string | null
  finality?: 'finalized' | 'observed' | null
}

export interface TransactionDetailsResponse {
  network: LiquidityNetworkMeta
  txHash: string
  txKind?: string
  blockNumber: string
  occurredAt: string
  executorAddress?: string | null
  batchSummary?: TransactionBatchSummary | null
  liquidationBatch?: LiquidationBatchSummary | null
  latencyBenchmark?: ProtocolLatencyBenchmark | null
  finalizedOrders?: FinalizedOrderRecord[]
  committedOrders?: CommittedOrderRecord[]
  protectionActions?: TxProtectionActionRecord[]
  lpVaultActions?: TxLpVaultActionRecord[]
  protocolEvents?: ProtocolEventRecord[]
  lpSettlement?: TxLpSettlementRecord | null
  sponsoredOperation?: TxSponsoredOperationRecord | null
  events: ProtocolTradeRecord[]
}

export interface TransactionRouteState {
  trade?: ProtocolTradeRecord
  chainId?: number | null
  releaseVersion?: string | null
  traderLabel?: string | null
  from?: string | null
  fromLabel?: string | null
}

export interface TxTraceCallFrame {
  type: string
  from: string | null
  to: string | null
  value: string | null
  gas: string | null
  gasUsed: string | null
  input: string | null
  output: string | null
  error: string | null
  revertReason: string | null
  contractError: string | null
  revertSelector: string | null
  revertMessage: string | null
  calls: TxTraceCallFrame[]
}

export interface TransactionTraceResponse {
  txHash: string
  available: boolean
  truncated: boolean
  frameCount: number
  reason: string | null
  root: TxTraceCallFrame | null
}

export type KeeperRoleId =
  | 'order_execution'
  | 'lp_settlement'
  | 'protection'
  | 'liquidation'
  | 'oracle'

export interface DetectedKeeperRecord {
  address: string
  roles: string[]
  executions24h: number
  shareBps: number | null
  latencyP50Seconds: number | null
  latencyP95Seconds: number | null
  ethBalanceWei: string | null
  bountiesEarnedAssets: string
  lastActiveBlock: string
  lastActiveAt: string
}

export interface KeepersStatusResponse {
  network: LiquidityNetworkMeta
  observedAt: string
  summary: {
    activeKeepers24h: number
    executions24h: number
    latencyP50Seconds: number | null
    latencyP95Seconds: number | null
    bountiesPaid24hAssets: string
  }
  keepers: DetectedKeeperRecord[]
}

export interface KeeperActivityRecord {
  role: string
  keeperAddress: string
  txHash: string
  blockNumber: string
  occurredAt: string
  latencySeconds: number | null
  bountyAssets: string | null
}

export interface KeepersActivityResponse {
  network: LiquidityNetworkMeta
  observedAt: string
  activity: KeeperActivityRecord[]
}

export interface KeeperRoleBreakdown {
  role: string
  executions24h: number
  shareBps: number | null
  latencyP50Seconds: number | null
  latencyP95Seconds: number | null
  bountiesEarnedAssets: string
}

export interface KeeperDetailResponse {
  network: LiquidityNetworkMeta
  observedAt: string
  keeper: {
    address: string
    roles: string[]
    executions24h: number
    shareBps: number | null
    latency: LatencyDistribution
    ethBalanceWei: string | null
    bountiesEarnedAssets: string
    lastActiveBlock: string | null
    lastActiveAt: string | null
  }
  roleBreakdown: KeeperRoleBreakdown[]
  activity: KeeperActivityRecord[]
}

interface Envelope<T> {
  data: T
}

async function fetchExecutionJson<T>(path: string, signal?: AbortSignal): Promise<T> {
  const response = await fetch(`${API_ROOT}${path}`, {
    headers: { Accept: 'application/json' },
    signal,
  })
  if (!response.ok) {
    let body: ApiErrorBody | undefined
    try {
      body = (await response.json()) as ApiErrorBody
    } catch {
      body = undefined
    }
    const message =
      body?.error?.message ?? body?.message ?? `Request failed (${String(response.status)})`
    throw new InsightsApiError(message, response.status, body?.error?.code)
  }
  const parsed = (await response.json()) as T | Envelope<T>
  if (typeof parsed === 'object' && parsed !== null && 'data' in parsed) {
    return parsed.data
  }
  return parsed
}

function shouldRetryEndpoint(failureCount: number, error: Error): boolean {
  if (error instanceof InsightsApiError && error.status === 404) return false
  return failureCount < 2
}

export function useExecutionQuality() {
  return useQuery({
    queryKey: ['insights', 'execution', 'quality'] as const,
    queryFn: ({ signal }) => fetchExecutionJson<ExecutionQualityResponse>('/execution/quality', signal),
    staleTime: 15_000,
    refetchInterval: 15_000,
    refetchIntervalInBackground: false,
    retry: shouldRetryEndpoint,
  })
}

export function useExecutionTrades(limit = 30) {
  return useQuery({
    queryKey: ['insights', 'execution', 'trades', limit] as const,
    queryFn: ({ signal }) =>
      fetchExecutionJson<ExecutionTradesResponse>(`/execution/trades?limit=${String(limit)}`, signal),
    staleTime: 15_000,
    refetchInterval: 15_000,
    refetchIntervalInBackground: false,
    retry: shouldRetryEndpoint,
  })
}

async function fetchTransactionWithFallback(
  txHash: string,
  signal?: AbortSignal,
): Promise<TransactionDetailsResponse> {
  const normalized = txHash.toLowerCase()
  try {
    return await fetchExecutionJson<TransactionDetailsResponse>(`/tx/${normalized}`, signal)
  } catch (error) {
    // If the dedicated /tx/:txHash route is not yet deployed on the backend
    // (plain 404 without a structured NOT_FOUND API error), fall back to
    // checking recent protocol trades so direct refreshes of recent fills work.
    if (error instanceof InsightsApiError && error.status === 404 && !error.code) {
      const recent = await fetchExecutionJson<ExecutionTradesResponse>(
        '/execution/trades?limit=100',
        signal,
      )
      const matching = recent.trades.filter((row) => row.txHash.toLowerCase() === normalized)
      if (matching.length > 0) {
        const first = matching[0]
        return {
          network: recent.network,
          txHash: normalized,
          blockNumber: first.blockNumber,
          occurredAt: first.occurredAt,
          executorAddress: null,
          events: matching,
        }
      }
    }
    throw error
  }
}

export const txKeys = {
  detail: (txHash: string) => ['insights', 'tx', txHash.toLowerCase()] as const,
  trace: (txHash: string) => ['insights', 'tx', txHash.toLowerCase(), 'trace'] as const,
}

export const TX_INDEXING_POLL_INTERVAL_MS = 2_000
export const TX_INDEXING_WAIT_TIMEOUT_MS = 60_000

export function isTransactionNotFoundError(error: unknown): boolean {
  return error instanceof InsightsApiError && error.status === 404
}

export interface UseTransactionOptions {
  /** Automatically poll while the backend returns 404 (transaction still indexing). */
  pollWhileNotFound?: boolean
}

export function useTransaction(
  txHash: string | undefined,
  options?: UseTransactionOptions,
) {
  const queryClient = useQueryClient()
  const staticPreview = queryClient.getDefaultOptions().queries?.refetchInterval === false
  const pollWhileNotFound = options?.pollWhileNotFound ?? false
  const normalized = txHash?.trim().toLowerCase() ?? ''
  const valid = /^0x[0-9a-f]{64}$/.test(normalized)
  return useQuery({
    queryKey: txKeys.detail(normalized),
    queryFn: ({ signal }) => fetchTransactionWithFallback(normalized, signal),
    enabled: valid,
    staleTime: staticPreview ? Infinity : 60_000,
    refetchInterval: (query) => {
      if (staticPreview || !pollWhileNotFound) return false
      return isTransactionNotFoundError(query.state.error)
        ? TX_INDEXING_POLL_INTERVAL_MS
        : false
    },
    refetchIntervalInBackground: false,
    retry: shouldRetryEndpoint,
  })
}

export function useTransactionTrace(txHash: string | undefined, enabled: boolean) {
  const queryClient = useQueryClient()
  const staticPreview = queryClient.getDefaultOptions().queries?.refetchInterval === false
  const normalized = txHash?.trim().toLowerCase() ?? ''
  const valid = /^0x[0-9a-f]{64}$/.test(normalized)
  const hasSeededData =
    valid && queryClient.getQueryData(txKeys.trace(normalized)) !== undefined
  return useQuery({
    queryKey: txKeys.trace(normalized),
    queryFn: ({ signal }) =>
      fetchExecutionJson<TransactionTraceResponse>(`/tx/${normalized}/trace`, signal),
    enabled: valid && enabled && (!staticPreview || hasSeededData),
    staleTime: Infinity,
    gcTime: 30 * 60_000,
    refetchInterval: false,
    refetchOnWindowFocus: false,
    retry: staticPreview ? false : shouldRetryEndpoint,
  })
}

export function extractLogIndex(eventId: string | null | undefined): string | null {
  if (!eventId) return null
  const colonIdx = eventId.lastIndexOf(':')
  if (colonIdx < 0) return null
  const suffix = eventId.slice(colonIdx + 1)
  return /^\d+$/.test(suffix) ? suffix : null
}

export function transactionPath(txHash: string, eventId?: string | null): string {
  const logIndex = extractLogIndex(eventId)
  const base = `/tx/${txHash.toLowerCase()}`
  return logIndex ? `${base}?log=${logIndex}` : base
}

export const keeperKeys = {
  status: ['insights', 'keepers', 'status'] as const,
  activity: (limit: number) => ['insights', 'keepers', 'activity', limit] as const,
  detail: (address: string, limit = 50) =>
    ['insights', 'keepers', 'detail', address.toLowerCase(), limit] as const,
}

export function useKeepersStatus() {
  return useQuery({
    queryKey: keeperKeys.status,
    queryFn: ({ signal }) => fetchExecutionJson<KeepersStatusResponse>('/keepers/status', signal),
    staleTime: 15_000,
    refetchInterval: 15_000,
    refetchIntervalInBackground: false,
    retry: shouldRetryEndpoint,
  })
}

export function useKeepersActivity(limit = 50) {
  return useQuery({
    queryKey: keeperKeys.activity(limit),
    queryFn: ({ signal }) =>
      fetchExecutionJson<KeepersActivityResponse>(`/keepers/activity?limit=${String(limit)}`, signal),
    staleTime: 15_000,
    refetchInterval: 15_000,
    refetchIntervalInBackground: false,
    retry: shouldRetryEndpoint,
  })
}

function computePercentile(sorted: number[], pct: number): number | null {
  if (sorted.length === 0) return null
  const idx = Math.min(sorted.length - 1, Math.floor((sorted.length * pct + 99) / 100) - 1)
  return sorted[Math.max(0, idx)]
}

async function fetchKeeperDetailWithFallback(
  address: string,
  limit: number,
  signal?: AbortSignal,
): Promise<KeeperDetailResponse> {
  const normalized = address.toLowerCase()
  try {
    return await fetchExecutionJson<KeeperDetailResponse>(
      `/keepers/${normalized}?limit=${String(limit)}`,
      signal,
    )
  } catch (error) {
    // Before /keepers/:address is deployed on the backend, synthesize cleanly from
    // the live /keepers/status and /keepers/activity feeds without faking missing values.
    if (error instanceof InsightsApiError && error.status === 404 && !error.code) {
      const [statusResp, activityResp] = await Promise.all([
        fetchExecutionJson<KeepersStatusResponse>('/keepers/status', signal),
        fetchExecutionJson<KeepersActivityResponse>('/keepers/activity?limit=100', signal),
      ])
      const matchKeeper = statusResp.keepers.find((k) => k.address.toLowerCase() === normalized)
      const matchingEvents = activityResp.activity.filter(
        (ev) => ev.keeperAddress.toLowerCase() === normalized,
      )
      const latencies = matchingEvents
        .map((ev) => ev.latencySeconds)
        .filter((v): v is number => v != null && v >= 0)
        .sort((a, b) => a - b)

      const roles = matchKeeper?.roles ?? Array.from(new Set(matchingEvents.map((e) => e.role))).sort()
      const totalExecs = matchKeeper?.executions24h ?? matchingEvents.length
      const roleBreakdown: KeeperRoleBreakdown[] = roles.map((role) => {
        const rEvents = matchingEvents.filter((ev) => ev.role === role)
        const rLat = rEvents
          .map((ev) => ev.latencySeconds)
          .filter((v): v is number => v != null && v >= 0)
          .sort((a, b) => a - b)
        const rBounty = rEvents.reduce((sum, ev) => sum + (ev.bountyAssets ? BigInt(ev.bountyAssets) : 0n), 0n)
        return {
          role,
          executions24h: rEvents.length,
          shareBps:
            matchingEvents.length > 0
              ? Math.round((rEvents.length * 10000) / matchingEvents.length)
              : null,
          latencyP50Seconds: computePercentile(rLat, 50),
          latencyP95Seconds: computePercentile(rLat, 95),
          bountiesEarnedAssets: rBounty.toString(),
        }
      })

      const latestEvent = matchingEvents.at(0)

      return {
        network: statusResp.network,
        observedAt: statusResp.observedAt,
        keeper: {
          address: normalized,
          roles,
          executions24h: totalExecs,
          shareBps: matchKeeper?.shareBps ?? null,
          latency: {
            sampleCount: latencies.length,
            p50: matchKeeper?.latencyP50Seconds ?? computePercentile(latencies, 50),
            p95: matchKeeper?.latencyP95Seconds ?? computePercentile(latencies, 95),
            p99: computePercentile(latencies, 99),
            max: latencies.length > 0 ? latencies[latencies.length - 1] : null,
          },
          ethBalanceWei: matchKeeper?.ethBalanceWei ?? null,
          bountiesEarnedAssets: matchKeeper?.bountiesEarnedAssets ?? '0',
          lastActiveBlock: matchKeeper?.lastActiveBlock ?? latestEvent?.blockNumber ?? null,
          lastActiveAt: matchKeeper?.lastActiveAt ?? latestEvent?.occurredAt ?? null,
        },
        roleBreakdown,
        activity: matchingEvents.slice(0, limit),
      }
    }
    throw error
  }
}

export function useKeeperDetail(address: string | undefined, limit = 50) {
  const queryClient = useQueryClient()
  const staticPreview = queryClient.getDefaultOptions().queries?.refetchInterval === false
  const normalized = address?.trim().toLowerCase() ?? ''
  const valid = /^0x[0-9a-f]{40}$/.test(normalized)

  return useQuery({
    queryKey: keeperKeys.detail(normalized, limit),
    queryFn: ({ signal }) => fetchKeeperDetailWithFallback(normalized, limit, signal),
    enabled: valid,
    staleTime: staticPreview ? Infinity : 15_000,
    refetchInterval: staticPreview ? false : 15_000,
    refetchIntervalInBackground: false,
    retry: shouldRetryEndpoint,
  })
}

export function formatEthWei(wei: string | null | undefined): string {
  if (wei == null || !/^\d+$/.test(wei)) return 'Unavailable'
  const raw = BigInt(wei)
  const divisor = 10n ** 14n // 4 decimal places
  const scaled = (raw + divisor / 2n) / divisor
  const whole = scaled / 10_000n
  const frac = (scaled % 10_000n).toString().padStart(4, '0')
  return `${whole.toLocaleString('en-US')}.${frac} ETH`
}

export function isLowEthBalance(wei: string | null | undefined): boolean {
  if (wei == null || !/^\d+$/.test(wei)) return false
  return BigInt(wei) < LOW_ETH_WEI_THRESHOLD
}

export function formatRateBps(bps: number | null | undefined): string {
  if (bps == null || !Number.isFinite(bps)) return '—'
  return `${(bps / 100).toFixed(2)}%`
}

export function tradeToWalletActivity(trade: ProtocolTradeRecord): WalletActivity {
  return {
    id: trade.id,
    type: trade.activityType,
    occurredAt: trade.occurredAt,
    market: 'PLXY-PERP',
    side: trade.side === 'long' || trade.side === 'short' ? trade.side : null,
    size: trade.amountAssets ?? null,
    sizeDelta: trade.sizeDelta ?? null,
    price: trade.price ?? null,
    oracleUpdateId: trade.oracleUpdateId ?? null,
    pnl: trade.pnlAssets ?? null,
    execution: trade.execution ?? null,
    executionFee: trade.execution?.receipt.executionFeeAssets ?? null,
    vpi: trade.vpiAssets ?? null,
    txHash: trade.txHash,
  }
}
