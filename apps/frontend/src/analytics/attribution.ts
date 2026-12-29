export const ALLOWED_ATTRIBUTION_SOURCES = ['x_brand', 'x_founder', 'insights'] as const
export type AttributionSource = (typeof ALLOWED_ATTRIBUTION_SOURCES)[number]

export const ALLOWED_ANALYTICS_ENVS = ['mainnet', 'sepolia', 'development'] as const
export type AnalyticsEnv = (typeof ALLOWED_ANALYTICS_ENVS)[number]

export type InsightsArrivalSource = 'insights'
export type InsightsMacroSurface = 'hub' | 'nfp' | 'cpi' | 'ppi' | 'pce' | 'gdp' | 'fomc' | 'ecb' | 'boj'

export interface InsightsAttribution {
  arrival_source: InsightsArrivalSource
  arrival_destination?: 'trade' | 'vaults'
  macro_surface?: InsightsMacroSurface
}

export const ALLOWED_ARRIVAL_SOURCES = new Set<string>(['insights'])
export const ALLOWED_MACRO_SURFACES = new Set<string>([
  'hub',
  'nfp',
  'cpi',
  'ppi',
  'pce',
  'gdp',
  'fomc',
  'ecb',
  'boj',
])

const ALLOWED_ATTRIBUTION_SOURCE_SET: ReadonlySet<string> = new Set(ALLOWED_ATTRIBUTION_SOURCES)
const ALLOWED_ANALYTICS_ENV_SET: ReadonlySet<string> = new Set(ALLOWED_ANALYTICS_ENVS)
const SAFE_HOSTNAME_PATTERN = /^[a-z0-9.-]+(?::\d+)?$/i

let cachedEntrySource: AttributionSource | null | undefined
let entryCaptured = false
let capturedAttribution: InsightsAttribution | null = null

export function isAllowedAttributionSource(value: unknown): value is AttributionSource {
  return typeof value === 'string' && ALLOWED_ATTRIBUTION_SOURCE_SET.has(value)
}

export function parseAllowedAttributionSource(value: string | null | undefined): AttributionSource | undefined {
  if (typeof value !== 'string') return undefined
  const normalized = value.trim().toLowerCase()
  return ALLOWED_ATTRIBUTION_SOURCE_SET.has(normalized)
    ? (normalized as AttributionSource)
    : undefined
}

export function isAllowedAnalyticsEnv(value: unknown): value is AnalyticsEnv {
  return typeof value === 'string' && ALLOWED_ANALYTICS_ENV_SET.has(value)
}

export function parseAllowedAnalyticsEnv(value: string | null | undefined): AnalyticsEnv | undefined {
  if (typeof value !== 'string') return undefined
  const normalized = value.trim().toLowerCase()
  return ALLOWED_ANALYTICS_ENV_SET.has(normalized)
    ? (normalized as AnalyticsEnv)
    : undefined
}

/**
 * Capture an allowlisted coarse `?src=` attribution tag into memory for the
 * current page session only (never persisted to cookies or browser storage).
 * Unlisted `?src=` values and all other query parameters are ignored.
 */
export function captureEntryAttribution(search?: string): AttributionSource | undefined {
  const rawSearch = search ?? (typeof window !== 'undefined' ? window.location.search : '')
  const sources = new URLSearchParams(rawSearch).getAll('src')
  const parsed = sources.length === 1 ? parseAllowedAttributionSource(sources[0]) : undefined
  cachedEntrySource = parsed ?? null
  return parsed
}

export function getEntryAttributionSource(): AttributionSource | undefined {
  if (cachedEntrySource === undefined) {
    return captureEntryAttribution()
  }
  return cachedEntrySource ?? undefined
}

export function resetEntryAttributionForTests(): void {
  cachedEntrySource = undefined
}

/**
 * Parses coarse, allowlisted Insights arrival parameters from a URL query string.
 * Accepts `macro` ONLY when paired with `src=insights` and matching
 * `hub | nfp | cpi | ppi | pce | gdp | fomc | ecb | boj`.
 * Discards raw URLs, UTMs, event slugs, wallet IDs, duplicate keys, and unknown values.
 */
export function parseInsightsAttributionSearch(search: string): InsightsAttribution | null {
  if (typeof search !== 'string' || search.length === 0) return null
  let params: URLSearchParams
  try {
    params = new URLSearchParams(search)
  } catch {
    return null
  }

  const srcValues = params.getAll('src')
  if (srcValues.length !== 1 || !ALLOWED_ARRIVAL_SOURCES.has(srcValues[0])) {
    return null
  }

  const attribution: InsightsAttribution = { arrival_source: 'insights' }
  const macroValues = params.getAll('macro')
  if (macroValues.length === 1 && ALLOWED_MACRO_SURFACES.has(macroValues[0])) {
    attribution.macro_surface = macroValues[0] as InsightsMacroSurface
  }
  return attribution
}

/**
 * Captures coarse Insights arrival attribution once per page session, strictly in memory.
 * Never persists to localStorage, sessionStorage, or cookies.
 */
export function captureInsightsAttributionOnce(search?: string): InsightsAttribution | null {
  if (!entryCaptured) {
    const rawSearch =
      search ?? (typeof window !== 'undefined' ? window.location.search : '')
    capturedAttribution = parseInsightsAttributionSearch(rawSearch)
    if (capturedAttribution && typeof window !== 'undefined') {
      // Remember the original destination even if consent or a conversion
      // happens after navigating within the app. Never store the route.
      const { pathname } = window.location
      if (pathname === '/') capturedAttribution.arrival_destination = 'trade'
      else if (/^\/vaults(?:\/(?:senior|junior))?\/?$/.test(pathname)) {
        capturedAttribution.arrival_destination = 'vaults'
      }
    }
    entryCaptured = true
  }
  return capturedAttribution ? { ...capturedAttribution } : null
}

export function getInsightsAttribution(): InsightsAttribution | null {
  return captureInsightsAttributionOnce()
}

export function resetInsightsAttributionForTests(): void {
  entryCaptured = false
  capturedAttribution = null
}

/**
 * Strip query strings and hashes from a URL so raw query parameters never leak
 * into PostHog event properties.
 */
export function sanitizeAnalyticsCurrentUrl(value: unknown): string | undefined {
  if (typeof value !== 'string' || !value.trim()) return undefined
  try {
    const parsed = new URL(value)
    if (parsed.protocol !== 'https:' && parsed.protocol !== 'http:') return undefined
    return `${parsed.origin}${parsed.pathname}`
  } catch {
    return undefined
  }
}

export function sanitizeAnalyticsPathname(value: unknown): string | undefined {
  if (typeof value !== 'string' || !value.trim()) return undefined
  const pathOnly = value.split(/[?#]/, 1)[0]
  return pathOnly || '/'
}

/**
 * Reduce referrers to origin-only (`https://plether.com/`) or `$direct`,
 * removing any path, query string, or hash.
 */
export function sanitizeAnalyticsReferrer(value: unknown): string | undefined {
  if (value === '$direct' || value === '') return '$direct'
  if (typeof value !== 'string') return undefined
  try {
    const parsed = new URL(value)
    if (parsed.protocol !== 'https:' && parsed.protocol !== 'http:') return undefined
    return `${parsed.origin}/`
  } catch {
    return undefined
  }
}

export function sanitizeAnalyticsReferringDomain(
  value: unknown,
  sanitizedReferrer?: string
): string | undefined {
  if (sanitizedReferrer === '$direct') return '$direct'
  if (sanitizedReferrer) {
    try {
      return new URL(sanitizedReferrer).host.toLowerCase()
    } catch {
      return undefined
    }
  }
  if (value === '$direct') return '$direct'
  if (typeof value === 'string' && SAFE_HOSTNAME_PATTERN.test(value.trim())) {
    return value.trim().toLowerCase()
  }
  return undefined
}
