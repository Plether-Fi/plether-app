const FIRST_PARTY_ROOT_HOST = 'plether.com'
const THIRD_PARTY_REDIRECT_PATHS = new Set(['/discord'])

/**
 * Return true when an href points to a first-party Plether web surface
 * (relative paths or plether.com / *.plether.com, excluding third-party redirects).
 */
export function isFirstPartyPletherUrl(href: string): boolean {
  const trimmed = href.trim()
  if (!trimmed) return false
  if (trimmed.startsWith('/') && !trimmed.startsWith('//')) {
    const pathname = trimmed.split(/[?#]/, 1)[0].replace(/\/+$/, '') || '/'
    return !THIRD_PARTY_REDIRECT_PATHS.has(pathname.toLowerCase())
  }
  try {
    const parsed = new URL(trimmed)
    if (parsed.protocol !== 'https:' && parsed.protocol !== 'http:') return false
    const hostname = parsed.hostname.toLowerCase()
    if (hostname !== FIRST_PARTY_ROOT_HOST && !hostname.endsWith(`.${FIRST_PARTY_ROOT_HOST}`)) {
      return false
    }
    const normalizedPath = parsed.pathname.replace(/\/+$/, '').toLowerCase() || '/'
    if (hostname === FIRST_PARTY_ROOT_HOST && THIRD_PARTY_REDIRECT_PATHS.has(normalizedPath)) {
      return false
    }
    return true
  } catch {
    return false
  }
}

/**
 * Preserve first-party referrers while keeping `noopener` on Plether links,
 * and retain `noopener noreferrer` on third-party external links.
 */
export function externalLinkRel(href: string): 'noopener' | 'noopener noreferrer' {
  return isFirstPartyPletherUrl(href) ? 'noopener' : 'noopener noreferrer'
}
