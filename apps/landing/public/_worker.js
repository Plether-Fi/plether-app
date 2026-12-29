// Cloudflare Pages Advanced Mode worker for plether.com (apps/landing).
// Preserves all static redirects (/discord), security headers, and cache rules
// from public/_redirects & public/_headers while adding verified *.plether.com
// last-touch referral cookie capture (?ref=<code> and /r/<code>).

const DISCORD_INVITE_URL = 'https://discord.gg/raBRRheEcG';
const DEFAULT_INSIGHTS_ORIGIN = 'https://insights.plether.com';
const REFERRAL_COOKIE_MAX_AGE = 2592000; // 30 days
const REFERRAL_LOOKUP_TIMEOUT_MS = 1500;
const REFERRAL_CODE_PATTERN = /^[a-z0-9][a-z0-9_-]{2,31}$/;
const SHORT_REFERRAL_PATH_PATTERN = /^\/r\/([^/]+)\/?$/;
const NON_HTML_ASSET_PATTERN = /\.(?:js|mjs|cjs|css|map|json|webmanifest|svg|png|jpe?g|gif|webp|ico|woff2?|ttf|otf|wasm|txt|xml)$/i;

const RESERVED_REFERRAL_CODES = new Set([
  'api', 'app', 'archive', 'assets', 'admin', 'discord', 'divisions', 'docs',
  'execution', 'exit', 'health', 'infra', 'insights', 'keepers', 'leaderboard',
  'liquidity', 'manifesto', 'media-kit', 'methodology', 'null', 'og', 'oracle',
  'perps', 'plether', 'privacy', 'protocol', 'referrals', 'register', 'results',
  'risk', 'sponsored', 'terms', 'trading-accounts', 'treasury', 'undefined',
  'vaults', 'wallets',
]);

const SECURITY_HEADERS = {
  'X-Frame-Options': 'DENY',
  'X-Content-Type-Options': 'nosniff',
  'Strict-Transport-Security': 'max-age=31536000; includeSubDomains',
  'Referrer-Policy': 'strict-origin-when-cross-origin',
  'Permissions-Policy': 'camera=(), microphone=(), geolocation=(), payment=(), usb=()',
  'Content-Security-Policy':
    "default-src 'self'; script-src 'self'; style-src 'self' 'unsafe-inline'; font-src 'self' data:; img-src 'self' data:; connect-src 'self'; object-src 'none'; base-uri 'self'; form-action 'self'; frame-ancestors 'none'; upgrade-insecure-requests",
};

export function normalizeReferralCode(raw) {
  if (typeof raw !== 'string') return null;
  const normalized = raw.trim().toLowerCase();
  if (!REFERRAL_CODE_PATTERN.test(normalized)) return null;
  if (RESERVED_REFERRAL_CODES.has(normalized)) return null;
  return normalized;
}

export function resolveReferralCookieSpec(url) {
  const host = url.hostname.toLowerCase();
  const isSecure = url.protocol === 'https:';
  if (host === 'sepolia.plether.com' || host.endsWith('.sepolia.plether.com')) {
    return { name: 'plether_ref_sepolia', domain: 'sepolia.plether.com', secure: true };
  }
  if (host === 'plether.com' || host.endsWith('.plether.com')) {
    return { name: 'plether_ref', domain: 'plether.com', secure: true };
  }
  const name = host.includes('sepolia') || host.includes('testnet')
    ? 'plether_ref_sepolia'
    : 'plether_ref';
  return { name, domain: null, secure: isSecure };
}

export function readCookieValue(cookieHeader, cookieName) {
  if (!cookieHeader) return null;
  const parts = cookieHeader.split(';');
  for (const part of parts) {
    const eqIndex = part.indexOf('=');
    if (eqIndex <= 0) continue;
    const key = part.slice(0, eqIndex).trim();
    if (key === cookieName) {
      return part.slice(eqIndex + 1).trim();
    }
  }
  return null;
}

export function buildReferralSetCookieHeader(spec, code) {
  const attributes = [
    `${spec.name}=${code}`,
    ...(spec.domain ? [`Domain=${spec.domain}`] : []),
    'Path=/',
    `Max-Age=${REFERRAL_COOKIE_MAX_AGE}`,
    ...(spec.secure ? ['Secure'] : []),
    'SameSite=Lax',
  ];
  return attributes.join('; ');
}

function extractReferralCandidate(url) {
  const shortMatch = SHORT_REFERRAL_PATH_PATTERN.exec(url.pathname);
  if (shortMatch) {
    let decoded = shortMatch[1];
    try {
      decoded = decodeURIComponent(shortMatch[1]);
    } catch {
      return { raw: shortMatch[1], normalized: null, isShortLink: true };
    }
    return { raw: decoded, normalized: normalizeReferralCode(decoded), isShortLink: true };
  }
  if (url.searchParams.has('ref')) {
    const raw = url.searchParams.get('ref') ?? '';
    return { raw, normalized: normalizeReferralCode(raw), isShortLink: false };
  }
  return null;
}

function buildCleanRedirectUrl(url, isShortLink) {
  const cleanUrl = new URL(url.toString());
  if (isShortLink) {
    cleanUrl.pathname = '/';
  }
  cleanUrl.searchParams.delete('ref');
  return cleanUrl.toString();
}

async function verifyReferralCodeActive(code, env) {
  const backendOrigin = env.BACKEND_URL ?? env.MAINNET_BACKEND_URL;
  const lookupUrl = backendOrigin
    ? new URL(`/api/referrals/codes/${encodeURIComponent(code)}`, backendOrigin).toString()
    : new URL(
        `/api/insights/v1/referrals/codes/${encodeURIComponent(code)}`,
        env.INSIGHTS_PUBLIC_ORIGIN ?? DEFAULT_INSIGHTS_ORIGIN,
      ).toString();
  const headers = new Headers({ Accept: 'application/json' });
  if (backendOrigin) {
    headers.set('Host', new URL(lookupUrl).hostname);
    if (env.ALB_ORIGIN_SECRET) {
      headers.set('X-Plether-Origin-Secret', env.ALB_ORIGIN_SECRET);
    }
  }

  const controller = new AbortController();
  const timer = setTimeout(() => controller.abort(), REFERRAL_LOOKUP_TIMEOUT_MS);
  try {
    const response = await fetch(lookupUrl, {
      method: 'GET',
      headers,
      redirect: 'manual',
      signal: controller.signal,
    });
    if (response.status === 200) return 'active';
    if (response.status === 404 || response.status === 400) return 'invalid';
    return 'unavailable';
  } catch {
    return 'unavailable';
  } finally {
    clearTimeout(timer);
  }
}

function createRedirectResponse(location, setCookieHeader = null) {
  const headers = new Headers(SECURITY_HEADERS);
  headers.set('Location', location);
  headers.set('Cache-Control', 'private, no-store, max-age=0');
  headers.set('Pragma', 'no-cache');
  if (setCookieHeader) {
    headers.append('Set-Cookie', setCookieHeader);
  }
  return new Response(null, { status: 302, headers });
}

function resolveStaticCacheControl(pathname) {
  if (pathname.startsWith('/assets/')) {
    return 'public, max-age=31536000, immutable';
  }
  if (/^\/[^/]+\.(?:svg|png)$/i.test(pathname)) {
    return 'public, max-age=86400, stale-while-revalidate=604800';
  }
  if (
    pathname === '/' ||
    pathname === '/manifesto' ||
    pathname === '/manifesto/' ||
    pathname === '/media-kit' ||
    pathname === '/media-kit/' ||
    pathname === '/exit' ||
    pathname === '/exit/'
  ) {
    return 'public, max-age=0, must-revalidate';
  }
  return null;
}

function applyLandingResponseHeaders(response, pathname) {
  const headers = new Headers(response.headers);
  for (const [key, value] of Object.entries(SECURITY_HEADERS)) {
    headers.set(key, value);
  }
  const cacheControl = resolveStaticCacheControl(pathname);
  if (cacheControl && response.ok) {
    headers.set('Cache-Control', cacheControl);
  }
  return new Response(response.body, {
    status: response.status,
    statusText: response.statusText,
    headers,
  });
}

async function maybeHandleReferralCapture(request, url, env) {
  if (request.method !== 'GET') return null;
  if (url.pathname.startsWith('/assets/') || NON_HTML_ASSET_PATTERN.test(url.pathname)) {
    return null;
  }
  const candidate = extractReferralCandidate(url);
  if (!candidate) return null;

  const cleanUrl = buildCleanRedirectUrl(url, candidate.isShortLink);
  const cookieSpec = resolveReferralCookieSpec(url);
  const existingCode = normalizeReferralCode(
    readCookieValue(request.headers.get('Cookie'), cookieSpec.name),
  );

  if (!candidate.normalized) {
    // Invalid syntax: strip ref without touching any existing valid cookie.
    return createRedirectResponse(cleanUrl);
  }

  const verification = await verifyReferralCodeActive(candidate.normalized, env);
  if (verification === 'active') {
    return createRedirectResponse(
      cleanUrl,
      buildReferralSetCookieHeader(cookieSpec, candidate.normalized),
    );
  }
  if (verification === 'invalid') {
    // Nonexistent or inactive code: never clobber an existing valid referral cookie.
    return createRedirectResponse(cleanUrl);
  }

  // Lookup transiently unavailable:
  // - If an existing valid cookie is present, preserve it and strip ref cleanly.
  // - If no cookie is present, preserve ?ref= in the URL so client boot fallback can retry.
  if (existingCode) {
    return createRedirectResponse(cleanUrl);
  }
  if (candidate.isShortLink) {
    const retryUrl = new URL(cleanUrl);
    retryUrl.searchParams.set('ref', candidate.normalized);
    return createRedirectResponse(retryUrl.toString());
  }
  return null;
}

export default {
  async fetch(request, env) {
    const url = new URL(request.url);

    // Preserve existing public/_redirects rule for /discord.
    if (url.pathname === '/discord' || url.pathname === '/discord/') {
      return createRedirectResponse(DISCORD_INVITE_URL);
    }

    const referralRedirect = await maybeHandleReferralCapture(request, url, env);
    if (referralRedirect) {
      return referralRedirect;
    }

    const response = await env.ASSETS.fetch(request);
    return applyLandingResponseHeaders(response, url.pathname);
  },
};
