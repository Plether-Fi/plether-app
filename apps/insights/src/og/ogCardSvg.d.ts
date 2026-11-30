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
