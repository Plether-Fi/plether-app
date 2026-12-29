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
) {
  const host = hostname.toLowerCase()
  const isSecure = protocol === 'https:'
  if (host === 'sepolia.plether.com' || host.endsWith('.sepolia.plether.com')) {
    return { name: 'plether_ref_sepolia' as const, domain: 'sepolia.plether.com' as const, secure: true }
  }
  if (host === 'plether.com' || host.endsWith('.plether.com')) {
    return { name: 'plether_ref' as const, domain: 'plether.com' as const, secure: true }
  }
  const name =
    host.includes('sepolia') || host.includes('testnet')
      ? ('plether_ref_sepolia' as const)
      : ('plether_ref' as const)
  return { name, domain: null, secure: isSecure }
}

export function writeReferralCookie(rawCode: string): string | null {
  const code = normalizeReferralCode(rawCode)
  if (!code || typeof document === 'undefined') return null
  const spec = resolveReferralCookieSpec()
  document.cookie = [
    `${spec.name}=${code}`,
    ...(spec.domain ? [`Domain=${spec.domain}`] : []),
    'Path=/',
    `Max-Age=${String(REFERRAL_COOKIE_MAX_AGE_SECONDS)}`,
    ...(spec.secure ? ['Secure'] : []),
    'SameSite=Lax',
  ].join('; ')
  return code
}

export function captureReferralFromUrl(): void {
  if (typeof window === 'undefined') return
  const shortMatch = SHORT_REFERRAL_PATH_PATTERN.exec(window.location.pathname)
  let code: string | null = null
  let isShortLink = false
  if (shortMatch) {
    isShortLink = true
    try {
      code = normalizeReferralCode(decodeURIComponent(shortMatch[1]))
    } catch {
      code = null
    }
  } else {
    const params = new URLSearchParams(window.location.search)
    if (!params.has('ref')) return
    code = normalizeReferralCode(params.get('ref'))
  }

  try {
    const cleanUrl = new URL(window.location.href)
    if (isShortLink) cleanUrl.pathname = '/'
    cleanUrl.searchParams.delete('ref')
    window.history.replaceState(window.history.state, '', cleanUrl.pathname + cleanUrl.search + cleanUrl.hash)
  } catch {
    // Ignore history API restrictions.
  }

  if (!code) return

  void (async () => {
    try {
      const response = await fetch(
        `/api/insights/v1/referrals/codes/${encodeURIComponent(code)}`,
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
    } catch {
      // Preserve any existing valid cookie on transient lookup failures.
    }
  })()
}
