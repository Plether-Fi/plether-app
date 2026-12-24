export type InsightsArrivalSource = 'insights'
export type InsightsMacroSurface = 'hub' | 'nfp' | 'cpi' | 'ppi' | 'fomc' | 'ecb' | 'boj'

export interface InsightsAttribution {
  arrival_source: InsightsArrivalSource
  macro_surface?: InsightsMacroSurface
}

export const ALLOWED_ARRIVAL_SOURCES = new Set<string>(['insights'])
export const ALLOWED_MACRO_SURFACES = new Set<string>([
  'hub',
  'nfp',
  'cpi',
  'ppi',
  'fomc',
  'ecb',
  'boj',
])

let entryCaptured = false
let capturedAttribution: InsightsAttribution | null = null

/**
 * Parses coarse, allowlisted Insights arrival parameters from a URL query string.
 * Accepts `macro` ONLY when paired with `src=insights` and matching
 * `hub | nfp | cpi | ppi | fomc | ecb | boj`.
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
