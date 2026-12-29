import { getScopedApiBaseUrl } from '../api/client'

const REFERRAL_COOKIE_MAX_AGE_SECONDS = 2_592_000 // 30 days
const REFERRAL_CODE_PATTERN = /^[a-z0-9][a-z0-9_-]{2,31}$/
const SHORT_REFERRAL_PATH_PATTERN = /^\/r\/([^/]+)\/?$/
const CAPTURE_VERIFY_TIMEOUT_MS = 2_500

const RESERVED_REFERRAL_CODES = new Set([
  'api', 'app', 'archive', 'assets', 'admin', 'discord', 'divisions', 'docs',
  'execution', 'exit', 'health', 'infra', 'insights', 'keepers', 'leaderboard',
  'liquidity', 'manifesto', 'media-kit', 'methodology', 'null', 'og', 'oracle',
  'perps', 'plether', 'privacy', 'protocol', 'referrals', 'register', 'results',
  'risk', 'sponsored', 'terms', 'trading-accounts', 'treasury', 'undefined',
  'vaults', 'wallets',
])

export interface ReferralCookieSpec {
  name: 'plether_ref' | 'plether_ref_sepolia'
  domain: 'plether.com' | 'sepolia.plether.com' | null
  secure: boolean
}

export function normalizeReferralCode(raw: string | null | undefined): string | null {
  if (typeof raw !== 'string') return null
  const normalized = raw.trim().toLowerCase()
  if (!REFERRAL_CODE_PATTERN.test(normalized)) return null
  if (RESERVED_REFERRAL_CODES.has(normalized)) return null
  return normalized
}

export function resolveReferralCookieSpec(
  hostname = typeof window === 'undefined' ? '' : window.location.hostname,
  protocol = typeof window === 'undefined' ? 'https:' : window.location.protocol,
): ReferralCookieSpec {
  const host = hostname.toLowerCase()
  const isSecure = protocol === 'https:'
  if (host === 'sepolia.plether.com' || host.endsWith('.sepolia.plether.com')) {
    return { name: 'plether_ref_sepolia', domain: 'sepolia.plether.com', secure: true }
  }
  if (host === 'plether.com' || host.endsWith('.plether.com')) {
    return { name: 'plether_ref', domain: 'plether.com', secure: true }
  }
  const name =
    host.includes('sepolia') || host.includes('testnet')
      ? 'plether_ref_sepolia'
      : 'plether_ref'
  return { name, domain: null, secure: isSecure }
}

export function readReferralCookie(
  cookieString = typeof document === 'undefined' ? '' : document.cookie,
  hostname?: string,
  protocol?: string,
): string | null {
  if (!cookieString) return null
  const spec = resolveReferralCookieSpec(hostname, protocol)
  for (const part of cookieString.split(';')) {
    const eqIndex = part.indexOf('=')
    if (eqIndex <= 0) continue
    const key = part.slice(0, eqIndex).trim()
    if (key === spec.name) {
      return normalizeReferralCode(part.slice(eqIndex + 1).trim())
    }
  }
  return null
}

export function writeReferralCookie(
  rawCode: string,
  hostname?: string,
  protocol?: string,
): string | null {
  const code = normalizeReferralCode(rawCode)
  if (!code || typeof document === 'undefined') return null
  const spec = resolveReferralCookieSpec(hostname, protocol)
  const parts = [
    `${spec.name}=${code}`,
    ...(spec.domain ? [`Domain=${spec.domain}`] : []),
    'Path=/',
    `Max-Age=${String(REFERRAL_COOKIE_MAX_AGE_SECONDS)}`,
    ...(spec.secure ? ['Secure'] : []),
    'SameSite=Lax',
  ]
  document.cookie = parts.join('; ')
  return code
}

export function clearReferralCookie(hostname?: string, protocol?: string): void {
  if (typeof document === 'undefined') return
  const spec = resolveReferralCookieSpec(hostname, protocol)
  const expire = (domain: string | null) => {
    const parts = [
      `${spec.name}=`,
      ...(domain ? [`Domain=${domain}`] : []),
      'Path=/',
      'Max-Age=0',
      ...(spec.secure ? ['Secure'] : []),
      'SameSite=Lax',
    ]
    document.cookie = parts.join('; ')
  }
  if (spec.domain) {
    expire(spec.domain)
  }
  // Always expire host-only fallback too in case a preview/dev cookie exists.
  expire(null)
}

function extractUrlReferralCode(loc: Location): { code: string | null; isShortLink: boolean } | null {
  const shortMatch = SHORT_REFERRAL_PATH_PATTERN.exec(loc.pathname)
  if (shortMatch) {
    try {
      return { code: normalizeReferralCode(decodeURIComponent(shortMatch[1])), isShortLink: true }
    } catch {
      return { code: null, isShortLink: true }
    }
  }
  const params = new URLSearchParams(loc.search)
  if (params.has('ref')) {
    return { code: normalizeReferralCode(params.get('ref')), isShortLink: false }
  }
  return null
}

function stripReferralFromBrowserUrl(isShortLink: boolean): void {
  if (typeof window === 'undefined') return
  try {
    const cleanUrl = new URL(window.location.href)
    if (isShortLink) {
      cleanUrl.pathname = '/'
    }
    cleanUrl.searchParams.delete('ref')
    window.history.replaceState(window.history.state, '', cleanUrl.pathname + cleanUrl.search + cleanUrl.hash)
  } catch {
    // Non-fatal in restricted browser environments.
  }
}

/**
 * Localhost / fallback referral URL capture.
 * In production, Cloudflare Pages _worker.js validates and sets the cookie via
 * HTTP Set-Cookie before the page loads. This helper handles local dev (Vite)
 * and transient edge-lookup retries while preserving verified last-touch rules:
 * never overwrite an existing valid cookie unless the new code is confirmed active.
 */
export function captureReferralFromUrl(): void {
  if (typeof window === 'undefined') return
  const extracted = extractUrlReferralCode(window.location)
  if (!extracted) return

  const { code, isShortLink } = extracted
  stripReferralFromBrowserUrl(isShortLink)

  if (!code) {
    return
  }

  void (async () => {
    try {
      const response = await fetch(
        `${getScopedApiBaseUrl('perps')}/referrals/codes/${encodeURIComponent(code)}`,
        {
          method: 'GET',
          credentials: 'omit',
          cache: 'no-store',
          signal: AbortSignal.timeout(CAPTURE_VERIFY_TIMEOUT_MS),
        },
      )
      if (response.ok) {
        writeReferralCookie(code)
      }
      // On 404 or 5xx, preserve any existing valid cookie without clobbering it.
    } catch {
      // Preserve any existing cookie on network failure; never write an unverified code.
    }
  })()
}
