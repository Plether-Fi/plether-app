import type { ShareCardStyle } from '../share/style'
import type { MacroEventSnapshot, MacroManifest, MacroSeriesSnapshot } from '../macro/types'
import type {
  AccountShareCardData, DivisionShareCardData, LiquidityEfficiencyShareCardData, MacroMatrixShareCardData,
  MacroRecapShareCardData, OpenTradeShareCardData, OraclePriceShareCardData, PositionLifecycleShareCardData,
  PositionShareCardData, ProtocolTimelockShareCardData, ShareCardData, SummaryCard, TradeShareCardData,
  TradingSummaryShareCardData,
} from '../share/types'

type Card = ShareCardData | SummaryCard
type Fill = OpenTradeShareCardData | TradeShareCardData
type Payload = object | null

export declare const OG_CARD_WIDTH: number
export declare const OG_CARD_HEIGHT: number
export declare function buildDefaultOgSvg(style?: ShareCardStyle): string
export declare function buildOgCardSvg(data?: Card | null, style?: ShareCardStyle): string
export declare function ogCardText(data?: Card | null): string
export declare function unavailableCard(subject: string, caption?: string): SummaryCard
export declare function selectWalletOgCardData(
  payload: Payload, options?: { tradeId?: string | null; cardMode?: 'position' | null },
): AccountShareCardData | PositionShareCardData | Fill | null
export declare function selectDivisionOgCardData(
  account: string, live?: Payload, published?: Payload, wallet?: Payload,
  options?: { card?: 'published' | 'live' | null; week?: number | null },
): DivisionShareCardData | null
export declare function selectResultsOgCardData(payload: Payload, week?: number | null): SummaryCard | null
export declare function selectLiquidityEfficiencyOgCardData(
  payload?: Payload, view?: 'turnover' | 'utilization',
): LiquidityEfficiencyShareCardData | null
export declare function selectPositionLifecycleOgCardData(payload?: Payload): PositionLifecycleShareCardData | null
export declare function selectTxOgCardData(payload?: Payload, options?: { logIndex?: string | null }): Fill | null
export declare function selectOracleHealthOgCardData(
  payload?: Payload, view?: 'health' | 'price',
): OraclePriceShareCardData | null
export declare function selectOracleUpdateOgCardData(payload?: Payload): OraclePriceShareCardData | null
export declare function selectProtocolOgCardData(
  payload: Payload, key: string, block: string,
): ProtocolTimelockShareCardData | null
export declare function selectTradingSummaryOgCardData(
  quality?: Payload, efficiency?: Payload, window?: '24h' | '7d',
): TradingSummaryShareCardData | null
export declare function selectMacroHubOgCardData(
  manifest: MacroManifest | null, origin?: string,
): MacroMatrixShareCardData | SummaryCard | null
export declare function selectMacroSeriesOgCardData(
  manifest: MacroManifest | null, catalystKey: string, origin?: string,
): MacroMatrixShareCardData | SummaryCard | null
export declare function selectMacroEventOgCardData(
  snapshot?: MacroEventSnapshot | null, origin?: string, cardId?: string,
): MacroRecapShareCardData | MacroMatrixShareCardData | null
export declare function selectScannerOgCardData(snapshots: MacroSeriesSnapshot[], params: URLSearchParams): SummaryCard
