/**
 * API response and data types for the Plether backend API.
 * These types match the backend API specification in specs/backend-api.md
 */

// =============================================================================
// Common Types
// =============================================================================

export interface ApiResponse<T> {
  data: T;
  meta: ApiMeta;
}

export interface ApiMeta {
  cached: boolean;
  cachedAt?: number;
  stale?: boolean;
  blockNumber: number;
  chainId: number;
}

export interface ApiError {
  error: {
    code: ApiErrorCode;
    message: string;
    details?: unknown;
  };
}

export type ApiErrorCode =
  | 'INVALID_ADDRESS'
  | 'INVALID_AMOUNT'
  | 'INVALID_SIDE'
  | 'RPC_ERROR'
  | 'RATE_LIMITED'
  | 'FORBIDDEN'
  | 'UPGRADE_REQUIRED'
  | 'INTERNAL_ERROR'
  | 'NETWORK_ERROR'
  | 'NOT_FOUND';

// =============================================================================
// Protocol Types
// =============================================================================

export interface ProtocolConfig {
  constants: {
    adverseConfidenceMultiplierBps: string;
  };
  chainId: number;
}

// =============================================================================
// Perps Basket Types
// =============================================================================

export type BasketHistoryRange = '24h' | '7d' | '30d' | '1y';

export interface BasketComponentPrice {
  symbol: string;
  feedSymbol: string;
  feedId: string;
  price: string;
  rawPrice: string;
  confidence: string;
  exponent: number;
  publishTime: number;
  inverted: boolean;
  weightBps: number;
  basePrice: string;
}

export interface BasketHistoryPoint {
  timestamp: number;
  basketPrice: string;
  volumeAssets?: string;
  components?: BasketComponentPrice[];
}

export interface BasketHistory {
  range: BasketHistoryRange;
  intervalSeconds: number;
  source: 'pyth_benchmarks';
  generatedAt: number;
  latestPrice: string | null;
  changePct: number | null;
  points: BasketHistoryPoint[];
}

export interface BasketLatest {
  timestamp: number;
  basketPrice: string;
  components: BasketComponentPrice[];
  generatedAt: number;
  source: string;
}

export type PerpsCandleIntervalSeconds = 60 | 180 | 300 | 900 | 1800 | 3600 | 86400;
export type PerpsBasketCandleQuality = 'observed' | 'legacy_sampled' | 'mixed';

/**
 * A backend-aggregated candle in the contract's raw oracle-price domain.
 * Consumers displaying plDXY must invert the prices and swap high/low.
 */
export interface PerpsBasketCandle {
  timestamp: number;
  rawOpenPrice: string;
  rawHighPrice: string;
  rawLowPrice: string;
  rawClosePrice: string;
  /** Null means the volume source has not proved coverage for this bucket. */
  volumeAssets: string | null;
  /** Notional flowing toward long exposure: long opens plus short closes. */
  longFlowVolumeAssets: string | null;
  /** Notional flowing toward short exposure: short opens plus long closes. */
  shortFlowVolumeAssets: string | null;
  /** Null means trade-count coverage is unknown, which is distinct from zero. */
  tradeCount: number | null;
  sampleCount: number;
  quality: PerpsBasketCandleQuality;
  revision: number;
  /** Whether the price source proved this bucket. Native chart availability is price-led. */
  priceComplete: boolean;
  /** Whether the current chain/router volume source proved this bucket. */
  volumeComplete: boolean;
  /** Legacy combined completeness: priceComplete && volumeComplete. */
  complete: boolean;
}

export interface PerpsBasketCandlePage {
  intervalSeconds: PerpsCandleIntervalSeconds;
  /** Exclusive end of this fixed 500-bucket page. */
  cursor: number;
  /** Immutable basket-series identity for every candle in this response. */
  seriesId: string;
  /** Hash of the immutable basket configuration used by this series. */
  configurationHash: string;
  /** Raw oracle-domain value representing a displayed price of zero. */
  displayPriceCap: string;
  /** Chain half of the canonical current-router volume scope. */
  volumeChainId: number;
  /** Canonical current-router scope used for nullable candle volume. */
  volumeRouter: string;
  /** Inclusive start of trusted coverage for the current chain/router, if published. */
  volumeCoverageStart: number | null;
  /** Exclusive end of trusted coverage for the current chain/router, if published. */
  volumeCoverageEnd: number | null;
  /** Exclusive end through which current-router volume is finalized. */
  volumeFinalizedThrough: number | null;
  /** Whether the current-router volume coverage bounds are safe to use. */
  volumeCoverageComplete: boolean;
  /** Exclusive end cursor for the next older page, or null at coverage start. */
  previousCursor: number | null;
  hasEarlier: boolean;
  coverageStart: number | null;
  coverageEnd: number | null;
  coverageComplete: boolean;
  finalizedThrough: number | null;
  datasetGeneration: number;
  candles: PerpsBasketCandle[];
}

export interface PerpsBasketCurrentCandle {
  intervalSeconds: PerpsCandleIntervalSeconds;
  seriesId: string;
  configurationHash: string;
  displayPriceCap: string;
  volumeChainId: number;
  volumeRouter: string;
  volumeCoverageStart: number | null;
  volumeCoverageEnd: number | null;
  volumeFinalizedThrough: number | null;
  volumeCoverageComplete: boolean;
  datasetGeneration: number;
  coverageStart: number | null;
  coverageEnd: number | null;
  coverageComplete: boolean;
  finalizedThrough: number | null;
  candle: PerpsBasketCandle | null;
}

export interface PerpsRevealPayload {
  orderId: string;
  updateData: string[];
  fetchedAt: number;
  publishTimes: number[];
  minPublishTime: number;
  maxPublishTime: number;
  source: string;
}

export interface PerpsMarketStats {
  rangeSeconds: number;
  generatedAt: number;
  volume24hAssets: string;
}

// =============================================================================
// Perps Vault Performance Types
// =============================================================================

export type VaultHistoryRange = '7d' | '30d';

export interface VaultHistoryDeployment {
  chainId: number;
  housePool: string;
  seniorVault: string;
  juniorVault: string;
}

export interface VaultHistoryCoverage {
  start: number | null;
  end: number | null;
  complete: boolean;
}

export interface VaultHistoryPoint {
  /** Assets unavailable under the pool withdrawal cap; absent until backfilled or when the mark is stale. */
  lockedAssets?: string | null;
  timestamp: number;
  blockNumber: string;
  /** Whether this hourly observation used a fresh protocol mark; false values carry the last fresh valuation. */
  markFresh: boolean;
  /** convertToAssets price (1e18 USDG/share); includes junior maintenance dilution, excludes exit fees. */
  sharePrice: string;
  totalAssets: string;
  totalSupply: string;
}

export interface VaultHistoryTranche {
  /** Optional audited attribution for this response's coverage; never infer it from dollar totals. */
  returnAttribution?: JuniorReturnAttribution | null;
  /** Realized trailing return annualized from the covered share-price window. */
  apy7d: number | null;
  /** Raw return over the covered seven-day share-price window. */
  return7d: number | null;
  points: VaultHistoryPoint[];
}

export type JuniorReturnComponent =
  | 'netVpi' | 'liquidationFees' | 'realizedCarry' | 'oracleSpread'
  | 'settledTraderPnl' | 'openPositionValuation' | 'seniorCoupon' | 'maintenanceDilution';

/** Backend contract for flow-adjusted, diluted junior share-price attribution. */
export interface JuniorReturnAttribution {
  method: 'diluted-share-price-v1';
  startTimestamp: number;
  endTimestamp: number;
  startDilutedSharePrice: string;
  endDilutedSharePrice: string;
  components: Record<JuniorReturnComponent, {
    /** Additive percentage points, already adjusted for changes in liquidity. */
    contributionPp: number;
    /** Signed raw USDG (6 decimals), from the pool's perspective. */
    amountUsdg: string;
  }>;
  /** Economic gain after coupon and dilution; excludes deposits and withdrawals. */
  netReturnUsdg: string;
  /** Explicit accounting limitations explaining any reconciliation difference. */
  notes?: string[];
}

export interface VaultHistory {
  range: VaultHistoryRange;
  intervalSeconds: 3600;
  deployment: VaultHistoryDeployment;
  coverage: VaultHistoryCoverage;
  senior: VaultHistoryTranche;
  junior: VaultHistoryTranche;
}

export type VaultActivityTrancheName = 'senior' | 'junior';
export type VaultActivityKindName = 'deposit' | 'withdraw';

export interface VaultActivityCoverage {
  confirmedThroughBlock: number;
  confirmedThroughHash: string | null;
  observedSafeHeadBlock: number;
  observedSafeHeadHash: string | null;
  complete: boolean;
  stale: boolean;
  lagBlocks: number;
  lagSeconds: number;
  lastSuccessfulPoll: number;
  shareAttribution?: {
    confirmedThroughBlock: number;
    confirmedThroughHash: string | null;
    complete: boolean;
    lastSuccessfulPoll: number;
  };
  /** Compatibility with an intermediate deposit-only backend rollout. */
  depositShareAttribution?: {
    confirmedThroughBlock: number;
    confirmedThroughHash: string | null;
    complete: boolean;
    lastSuccessfulPoll: number;
  };
}

export interface VaultActivityHolderRow {
  address: string;
  /** Shares directly held by the address. */
  shareBalance: string;
  /** Finalized deposit shares still held by the vault for this controller. */
  unclaimedDepositShares?: string;
  /** Pending or refundable redeem shares still held by the vault for this controller. */
  withdrawalEscrowShares?: string;
  /** Direct plus attributed deposit and withdrawal shares. */
  totalAttributedShares?: string;
}

export interface VaultActivityRow {
  id: string;
  tranche: VaultActivityTrancheName;
  kind: VaultActivityKindName;
  account: string;
  requestId: string;
  rawAssets: string | null;
  rawShares: string | null;
  timestamp: number;
  blockNumber: number;
  transactionIndex: number;
  logIndex: number;
  transactionHash: string;
}

export interface VaultActivityTrancheData {
  holders: VaultActivityHolderRow[];
  holderCount: number;
  holdersTruncated: boolean;
  /** Exact denominator across all attributed holders, including truncated rows. */
  totalAttributedShares?: string;
  activity: VaultActivityRow[];
  activityCount: number;
  activityTruncated: boolean;
}

export interface VaultActivity {
  deployment: VaultHistoryDeployment & { deploymentBlock: number };
  coverage: VaultActivityCoverage;
  senior: VaultActivityTrancheData;
  junior: VaultActivityTrancheData;
}

export interface VaultRequestIdsPage {
  tranche: VaultActivityTrancheName;
  account: string;
  requestIds: string[];
  nextCursor: string | null;
  confirmedThroughBlock: number;
  stale: boolean;
}

export interface TestnetFaucetClaim {
  address: string;
  amount: string;
  token: string;
  txHash: string | null;
  status: 'submitted' | 'minted' | 'already_claimed' | 'already_funded' | 'margin_funded';
  destination?: 'wallet' | 'margin';
}

export interface MarginFundingProgress {
  version: 1;
  destination: 'margin';
  claimId: string;
  address: string;
  token: string;
  clearinghouse: string;
  amount: string;
  phase: 'mint' | 'approval' | 'deposit';
  status: 'pending' | 'funded' | 'failed' | 'recovery';
  reason: string | null;
  depositTxHash: string | null;
}

export interface LegacyMarginFunding {
  version: 1;
  destination: 'wallet';
  status: 'legacy_wallet';
  address: string;
  token: string;
}
