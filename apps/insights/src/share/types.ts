import type { ProtocolParameterUnit } from '../api/protocol'
import type { Tier } from '../divisions/rules'
import type { MacroMatrixCardPayload, MacroRecapCardPayload } from '../macro/viewModel'
import type { PoolEfficiencySummary } from '../api/liquidity'

export interface Network {
  networkName: string
  assetSymbol?: string
  releaseVersion?: string | null
}

interface Trader extends Network {
  traderLabel: string
  account: string
}

interface Fill extends Trader {
  market: string
  side: 'long' | 'short' | null
  price?: string | null
  notionalAssets?: string | null
  occurredAt: string
  txHash?: string | null
  logIndex?: string | null
}

export interface TradeShareCardData extends Fill {
  kind: 'trade'
  action: 'Closed' | 'Reduced' | 'Close fill'
  realizedPnlAssets: string
}

export interface OpenTradeShareCardData extends Fill {
  kind: 'open_trade'
  action: 'Opened' | 'Increased' | 'Open fill'
}

export interface PositionShareCardData extends Trader {
  kind: 'position'
  positionId?: string
  market: string
  side: 'long' | 'short' | 'unknown'
  marginAssets: string
  unrealizedPnlAssets: string
  liquidatable: boolean
  observedAt: string
}

// Intentionally no wallet, timestamp, balance, transaction, name or URL.
export interface ReturnOnlyShareCardData {
  kind: 'return_only'
  basis: 'posted margin' | 'executed notional'
  returnPct: number
  testnet: boolean
}

export interface DivisionShareCardData extends Trader {
  kind: 'division'
  tier?: Tier | null
  rank: number | null
  // The browser formats the frozen score and dates in the selected language.
  // Publishers can also supply preformatted English labels.
  weeklyReturnPct?: number | null
  weekClosesAt?: string | null
  weeklyReturnLabel: string
  weeklyPnlAssets?: string | null
  activeDays: number | null
  qualifying: boolean | null
  movement?: string | null
  weekLabel: string
  weekStart: number
  provisional: boolean
}

export interface AccountShareCardData extends Trader {
  kind: 'account'
  observedAt: string
  accountBalanceAssets?: string | null
  realizedPnlAssets?: string | null
  volumeAssets?: string | null
  totalTrades?: number | null
  activeDays?: number | null
}

export interface PositionLifecycleShareCardData extends Trader {
  kind: 'position_lifecycle'
  market: string
  side: 'long' | 'short' | 'unknown'
  status: 'open' | 'closed' | 'liquidated'
  positionId: string
  netPnlAssets: string
  roiBps?: number | null
  peakMarginAssets?: string | null
  maxLeverageLabel: string
  durationLabel: string
  durationSeconds?: number | null
  observedAt: string
  liquidatable?: boolean
}

export interface LiquidityEfficiencyShareCardData extends Network, Partial<PoolEfficiencySummary> {
  kind: 'liquidity_efficiency'
  view: 'turnover' | 'utilization'
  turnoverSeries?: { start: number; end: number; value: number }[]
  observedAt?: string | null
}

export interface OraclePriceShareCardData extends Network {
  kind: 'oracle_price'
  view: 'price' | 'health' | 'update'
  market: string
  basketPrice: string | null
  updateId?: string | null
  regime: string
  statusCode?: string
  frozen?: boolean
  statusTone: 'positive' | 'negative' | 'warning' | 'neutral'
  displayDeltaBps?: number | null
  change24hBps?: number | null
  admissionRateBps?: number | null
  observedAt: string
  publishedAt?: string | null
  priceHistory24h?: { timestamp: string | number; basketPrice: string }[]
}

export interface ProtocolTimelockShareCardData extends Network {
  kind: 'protocol_timelock'
  phase: 'queued' | 'executed' | 'verified_drift'
  parameterName: string
  parameterKey?: string
  comparison?: { previous: string; current: string; unit: ProtocolParameterUnit }
  oldValue: string
  newValue: string
  contractName: string
  contractId?: string | null
  delayLabel?: string | null
  effectiveAt?: string | null
  blockNumber?: string | null
  txHash?: string | null
  rationale?: string | null
}

export interface TradingSummaryShareCardData extends Network {
  kind: 'trading_summary'
  window: '24h' | '7d'
  periodLabel: string
  headlineMetricAssets?: string | null
  headlineValueOverride?: string | null
  currentOiAssets?: string | null
  feesAssets?: string | null
  takeRateBpsX100?: number | null
  executedFills?: number | null
  fillRateBps?: number | null
  activeTraders?: number | null
  observedAt?: string | null
}

export interface PartnershipLockupShareCardData extends Network {
  kind: 'partnership_lockup'
  partnerName: string
  headline: string
  subline?: string | null
  shareUrl?: string | null
}

export type MacroMatrixShareCardData = MacroMatrixCardPayload
export type MacroRecapShareCardData = MacroRecapCardPayload

export type ShareCardData =
  | TradeShareCardData
  | OpenTradeShareCardData
  | PositionShareCardData
  | ReturnOnlyShareCardData
  | PositionLifecycleShareCardData
  | DivisionShareCardData
  | AccountShareCardData
  | LiquidityEfficiencyShareCardData
  | OraclePriceShareCardData
  | ProtocolTimelockShareCardData
  | TradingSummaryShareCardData
  | PartnershipLockupShareCardData
  | MacroMatrixShareCardData
  | MacroRecapShareCardData

export interface ShareCardOption {
  id: string
  label: string
  data: ShareCardData
  imageOnly?: boolean
}

export interface SummaryCard {
  kind: 'summary'
  section: string
  title: string
  value: string
  caption: string
  stamp?: string
}
