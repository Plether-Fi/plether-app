export const ALLOWED_ATTRIBUTION_SOURCES = ['x_brand', 'x_founder', 'insights'] as const
export type AttributionSource = (typeof ALLOWED_ATTRIBUTION_SOURCES)[number]

export const ALLOWED_ANALYTICS_ENVS = ['mainnet', 'sepolia', 'development'] as const
export type AnalyticsEnv = (typeof ALLOWED_ANALYTICS_ENVS)[number]

const ALLOWED_ATTRIBUTION_SOURCE_SET: ReadonlySet<string> = new Set(ALLOWED_ATTRIBUTION_SOURCES)
const ALLOWED_ANALYTICS_ENV_SET: ReadonlySet<string> = new Set(ALLOWED_ANALYTICS_ENVS)
const SAFE_HOSTNAME_PATTERN = /^[a-z0-9.-]+(?::\d+)?$/i

let cachedEntrySource: AttributionSource | null | undefined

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
  const parsed = parseAllowedAttributionSource(new URLSearchParams(rawSearch).get('src'))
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
