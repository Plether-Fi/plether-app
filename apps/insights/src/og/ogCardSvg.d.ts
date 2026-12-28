export declare const OG_CARD_WIDTH: number
export declare const OG_CARD_HEIGHT: number
export declare function buildDefaultOgSvg(): string
export declare function buildOgCardSvg(data?: Record<string, unknown> | null): string
export declare function selectDivisionOgCardData(
  account: string,
  livePayload?: Record<string, unknown> | null,
  publishedPayload?: Record<string, unknown> | null,
  walletContextPayload?: Record<string, unknown> | null,
): Record<string, unknown> | null
export declare function selectLiquidityEfficiencyOgCardData(
  efficiencyPayload?: Record<string, unknown> | null,
): Record<string, unknown> | null
export declare function selectPositionLifecycleOgCardData(
  detailPayload?: Record<string, unknown> | null,
): Record<string, unknown> | null
export declare function selectTxOgCardData(
  txPayload?: Record<string, unknown> | null,
  options?: { logIndex?: string | null },
): Record<string, unknown> | null
export declare function selectOracleHealthOgCardData(
  healthPayload?: Record<string, unknown> | null,
): Record<string, unknown> | null
export declare function selectMacroHubOgCardData(
  manifest?: Record<string, unknown> | null,
  origin?: string,
): Record<string, unknown> | null
export declare function selectMacroSeriesOgCardData(
  manifest?: Record<string, unknown> | null,
  catalystKey?: string,
  origin?: string,
): Record<string, unknown> | null
export declare function selectMacroEventOgCardData(
  eventSnapshot?: Record<string, unknown> | null,
  origin?: string,
  cardId?: string,
): Record<string, unknown> | null
export declare function selectOracleUpdateOgCardData(
  updatePayload?: Record<string, unknown> | null,
): Record<string, unknown> | null
export declare function selectTradingSummaryOgCardData(
  qualityPayload?: Record<string, unknown> | null,
  efficiencyPayload?: Record<string, unknown> | null,
): Record<string, unknown> | null
