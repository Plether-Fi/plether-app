export interface RouteOgMeta {
  title: string
  description: string
  imageUrl: string
  imageAlt: string
  canonicalUrl: string
}

export type OgImageRoute =
  | { kind: 'unavailable' | 'protocol' | 'results' | 'macro_scanner' | 'macro_methodology' }
  | { kind: 'macro_hub' }
  | { kind: 'macro_series'; catalyst: 'nfp' | 'cpi' | 'ppi' | 'pce' | 'gdp' | 'fomc' | 'ecb' | 'boj' }
  | { kind: 'macro_event'; slug: string; revision: number }
  | { kind: 'liquidity' }
  | { kind: 'execution' }
  | { kind: 'oracle'; updateId: string | null }
  | { kind: 'position_lifecycle'; account: string; positionId: string }
  | { kind: 'tx'; txHash: string }
  | { kind: 'wallet'; account: string }
  | { kind: 'divisions'; account: string }

export declare function previewQuery(kind: OgImageRoute['kind'], params: URLSearchParams): string | null
export declare function resolveRouteOgMeta(
  url: URL,
  options?: { macroManifest?: Record<string, unknown> | null },
): RouteOgMeta
export declare function parseOgImageRoute(pathname: string): OgImageRoute | null
export declare function isValidTradeIdParam(value: unknown): boolean
export declare function isValidLogIndexParam(value: unknown): boolean
export declare function rewriteHtmlOgTags(html: string, meta: RouteOgMeta): string
