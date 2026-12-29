import { defaultOgPath, readCardStyle } from '../src/share/style.ts';
import {
  archivedSnapshotToLiveWindow,
  fetchLiveMacroWindow,
  isValidMacroManifest,
  isValidMacroSlug,
  parseMacroWindowPartParam,
  selectWinningMacroManifest,
} from '../src/macro/windowAdapter.js';
import {
  buildDefaultOgSvg,
  buildOgCardSvg,
  ogCardText,
  selectProtocolOgCardData,
  selectResultsOgCardData,
  selectScannerOgCardData,
  unavailableCard,
  selectDivisionOgCardData,
  selectLiquidityEfficiencyOgCardData,
  selectMacroEventOgCardData,
  selectMacroHubOgCardData,
  selectMacroSeriesOgCardData,
  selectOracleHealthOgCardData,
  selectOracleUpdateOgCardData,
  selectPositionLifecycleOgCardData,
  selectTradingSummaryOgCardData,
  selectTxOgCardData,
  selectWalletOgCardData,
} from '../src/og/ogCardSvg.js';
import {
  previewQuery,
  parseOgImageRoute,
  resolveRouteOgMeta,
  rewriteHtmlOgTags,
} from '../src/og/ogMeta.js';
import { collectReferenceDays, historyUrl } from '../src/hedge/ecb.ts';
import { referencePath } from '../src/hedge/reference.ts';

const API_PREFIX = '/api/insights/v1';
const MACRO_API_PREFIX = `${API_PREFIX}/macro`;
const MACRO_MANIFEST_PATH = '/macro/current.json';
const MACRO_ASSETS_PREFIX = '/macro/assets/';
const MACRO_WINDOW_CACHE_TTL_SECONDS = 5;
const OG_CACHE_TTL_SECONDS = 60;
const OG_ORIGIN_TIMEOUT_MS = 5_000;
const OG_FONT_ASSET_PATHS = [
  '/og/uncut-sans-500.ttf',
  '/og/uncut-sans-700.ttf',
  '/og/jetbrains-mono-700.ttf',
];

let svgToPngRenderer = null;
let cachedFontBuffersPromise = null;

export function setSvgToPngRenderer(renderer) {
  svgToPngRenderer = typeof renderer === 'function' ? renderer : null;
}

export function resetOgFontCache() {
  cachedFontBuffersPromise = null;
}
const REGISTRATION_PATH_PATTERN =
  /^\/api\/insights\/v1\/(?:competitions\/[^/]+\/registrations|divisions\/registrations)(?:\/|$)/;
const REGISTRATION_CALLBACK_PATH_PATTERN =
  /^\/api\/insights\/v1\/(?:competitions\/[^/]+\/registrations\/x|divisions\/registrations\/discord)\/callback$/;
const REGISTRATION_ORIGIN_HEADER = 'X-Plether-Registration-Origin';
const ORIGIN_READ_TIMEOUT_MS = 10_000;
const MAX_ORIGIN_READ_ATTEMPTS = 2;
const RETRYABLE_EDGE_ORIGIN_STATUSES = new Set([520, 522, 524, 525]);

const SECURITY_HEADERS = {
  'X-Frame-Options': 'DENY',
  'X-Content-Type-Options': 'nosniff',
  'Strict-Transport-Security': 'max-age=31536000; includeSubDomains',
  'Referrer-Policy': 'strict-origin-when-cross-origin',
  'Permissions-Policy': 'camera=(), microphone=(), geolocation=(), payment=(), usb=()',
  'Content-Security-Policy':
    "default-src 'self'; script-src 'self' https://challenges.cloudflare.com; style-src 'self' 'unsafe-inline'; connect-src 'self' https://auth.privy.io https://*.rpc.privy.systems https://explorer-api.walletconnect.com https://arb1.arbitrum.io https://sepolia-rollup.arbitrum.io https://eu.i.posthog.com wss://relay.walletconnect.com wss://relay.walletconnect.org wss://www.walletlink.org; img-src 'self' data: blob: https://auth.privy.io https://explorer-api.walletconnect.com; font-src 'self' data:; child-src https://auth.privy.io https://verify.walletconnect.com https://verify.walletconnect.org; frame-src 'self' blob: https://challenges.cloudflare.com https://auth.privy.io https://verify.walletconnect.com https://verify.walletconnect.org; worker-src 'self' blob:; object-src 'none'; base-uri 'self'; form-action 'self'; frame-ancestors 'none'",
};

const REFERRAL_COOKIE_NAMES = new Set(['plether_ref', 'plether_ref_sepolia']);
const REFERRAL_COOKIE_MAX_AGE = 2592000; // 30 days
const REFERRAL_LOOKUP_TIMEOUT_MS = 1500;
const REFERRAL_CODE_PATTERN = /^[a-z0-9][a-z0-9_-]{2,31}$/;
const SHORT_REFERRAL_PATH_PATTERN = /^\/r\/([^/]+)\/?$/;
const RESERVED_REFERRAL_CODES = new Set([
  'api', 'app', 'archive', 'assets', 'admin', 'discord', 'divisions', 'docs',
  'execution', 'exit', 'health', 'infra', 'insights', 'keepers', 'leaderboard',
  'liquidity', 'manifesto', 'media-kit', 'methodology', 'null', 'og', 'oracle',
  'perps', 'plether', 'privacy', 'protocol', 'referrals', 'register', 'results',
  'risk', 'sponsored', 'terms', 'trading-accounts', 'treasury', 'undefined',
  'vaults', 'wallets',
]);

function hasNonReferralCookie(request) {
  const cookieHeader = request.headers.get('Cookie');
  if (!cookieHeader) return false;
  for (const part of cookieHeader.split(';')) {
    const eqIdx = part.indexOf('=');
    const name = (eqIdx >= 0 ? part.slice(0, eqIdx) : part).trim();
    if (!name) continue;
    if (!REFERRAL_COOKIE_NAMES.has(name)) {
      return true;
    }
  }
  return false;
}

function normalizeReferralCodeEdge(raw) {
  if (typeof raw !== 'string') return null;
  const normalized = raw.trim().toLowerCase();
  if (!REFERRAL_CODE_PATTERN.test(normalized)) return null;
  if (RESERVED_REFERRAL_CODES.has(normalized)) return null;
  return normalized;
}

function resolveReferralCookieSpecEdge(url) {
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

function readReferralCookieEdge(cookieHeader, cookieName) {
  if (!cookieHeader) return null;
  for (const part of cookieHeader.split(';')) {
    const eqIdx = part.indexOf('=');
    if (eqIdx <= 0) continue;
    if (part.slice(0, eqIdx).trim() === cookieName) {
      return normalizeReferralCodeEdge(part.slice(eqIdx + 1).trim());
    }
  }
  return null;
}

function buildReferralSetCookieHeaderEdge(spec, code) {
  return [
    `${spec.name}=${code}`,
    ...(spec.domain ? [`Domain=${spec.domain}`] : []),
    'Path=/',
    `Max-Age=${REFERRAL_COOKIE_MAX_AGE}`,
    ...(spec.secure ? ['Secure'] : []),
    'SameSite=Lax',
  ].join('; ');
}

function extractReferralCandidateEdge(url) {
  const shortMatch = SHORT_REFERRAL_PATH_PATTERN.exec(url.pathname);
  if (shortMatch) {
    try {
      const decoded = decodeURIComponent(shortMatch[1]);
      return { normalized: normalizeReferralCodeEdge(decoded), isShortLink: true };
    } catch {
      return { normalized: null, isShortLink: true };
    }
  }
  if (url.searchParams.has('ref')) {
    return { normalized: normalizeReferralCodeEdge(url.searchParams.get('ref') ?? ''), isShortLink: false };
  }
  return null;
}

function isReferralMutationPath(method, pathname) {
  return method === 'POST' && pathname === `${API_PREFIX}/referrals/codes`;
}

async function verifyReferralCodeActiveInsights(code, env) {
  const origin = resolveBackendOrigin(
    env.INSIGHTS_BACKEND_URL ?? env.SEPOLIA_BACKEND_URL ?? env.BACKEND_URL,
  );
  if (!origin) return 'unavailable';
  const lookupUrl = new URL(`/api/insights/v1/referrals/codes/${encodeURIComponent(code)}`, origin);
  const headers = new Headers({
    Accept: 'application/json',
    Host: lookupUrl.hostname,
  });
  if (env.ALB_ORIGIN_SECRET) {
    headers.set('X-Plether-Origin-Secret', env.ALB_ORIGIN_SECRET);
  }
  const controller = new AbortController();
  const timer = setTimeout(() => controller.abort(), REFERRAL_LOOKUP_TIMEOUT_MS);
  try {
    const response = await fetch(lookupUrl.toString(), {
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

async function maybeHandleInsightsReferralCapture(request, url, env) {
  if (request.method !== 'GET') return null;
  if (
    url.pathname.startsWith('/og/') ||
    isNonHtmlStaticAssetPath(url.pathname)
  ) {
    return null;
  }
  const candidate = extractReferralCandidateEdge(url);
  if (!candidate) return null;

  const cleanUrl = new URL(url.toString());
  if (candidate.isShortLink) cleanUrl.pathname = '/';
  cleanUrl.searchParams.delete('ref');

  const cookieSpec = resolveReferralCookieSpecEdge(url);
  const existingCode = readReferralCookieEdge(request.headers.get('Cookie'), cookieSpec.name);
  const makeRedirect = (location, setCookie = null) => {
    const headers = new Headers({
      Location: location,
      'Cache-Control': 'private, no-store, max-age=0',
      Pragma: 'no-cache',
    });
    if (setCookie) headers.append('Set-Cookie', setCookie);
    return applyResponseHeaders(new Response(null, { status: 302, headers }), url.pathname);
  };

  if (!candidate.normalized) {
    return makeRedirect(cleanUrl.toString());
  }

  const verification = await verifyReferralCodeActiveInsights(candidate.normalized, env);
  if (verification === 'active') {
    return makeRedirect(
      cleanUrl.toString(),
      buildReferralSetCookieHeaderEdge(cookieSpec, candidate.normalized),
    );
  }
  if (verification === 'invalid') {
    return makeRedirect(cleanUrl.toString());
  }
  if (existingCode) {
    return makeRedirect(cleanUrl.toString());
  }
  if (candidate.isShortLink) {
    cleanUrl.searchParams.set('ref', candidate.normalized);
    return makeRedirect(cleanUrl.toString());
  }
  return null;
}

const API_CACHE_TTLS = {
  status: 30,
  leaderboard: 15,
  wallet: 15,
  pulse: 15,
  liquidity: 30,
  manifest: 60,
};

function resolvePublicApiCacheTtl(method, pathname) {
  if (method !== 'GET' && method !== 'HEAD') {
    return null;
  }

  const apiPath = pathname.slice(API_PREFIX.length);

  if (apiPath === '/status') {
    return API_CACHE_TTLS.status;
  }

  if (
    apiPath === '/overview' ||
    apiPath === '/execution/quality' ||
    apiPath === '/execution/trades' ||
    apiPath === '/execution/events' ||
    apiPath === '/keepers/status' ||
    apiPath === '/keepers/activity' ||
    /^\/keepers\/0x[0-9a-fA-F]{40}$/.test(apiPath) ||
    apiPath === '/sponsored/status' ||
    apiPath === '/sponsored/operations' ||
    apiPath === '/oracle/health' ||
    /^\/oracle\/updates\/(latest|\d+)$/.test(apiPath) ||
    apiPath === '/market/exposure' ||
    apiPath === '/market/fad-risk' ||
    apiPath === '/trading-accounts/overview' ||
    /^\/trading-accounts\/0x[0-9a-fA-F]{40}$/.test(apiPath) ||
    apiPath === '/treasury/overview' ||
    apiPath === '/liquidity/events' ||
    apiPath === '/protocol/events' ||
    apiPath === '/infra/status'
  ) {
    return API_CACHE_TTLS.pulse;
  }

  if (
    apiPath === '/liquidity/settlements' ||
    apiPath === '/liquidity/forensics' ||
    apiPath === '/liquidity/efficiency' ||
    apiPath === '/liquidity/solvency' ||
    apiPath === '/liquidity/attribution' ||
    /^\/liquidity\/epochs\/\d+$/.test(apiPath)
  ) {
    return API_CACHE_TTLS.liquidity;
  }

  if (apiPath === '/protocol/manifest') {
    return API_CACHE_TTLS.manifest;
  }

  if (
    /^\/wallets\/0x[0-9a-fA-F]{40}\/summary$/.test(apiPath) ||
    /^\/wallets\/0x[0-9a-fA-F]{40}\/exposure$/.test(apiPath) ||
    /^\/wallets\/0x[0-9a-fA-F]{40}\/events$/.test(apiPath) ||
    /^\/wallets\/0x[0-9a-fA-F]{40}\/referrals$/.test(apiPath) ||
    /^\/wallets\/0x[0-9a-fA-F]{40}\/positions\/[a-zA-Z0-9_:%-]{1,100}$/.test(apiPath) ||
    /^\/divisions\/wallets\/0x[0-9a-fA-F]{40}$/.test(apiPath)
  ) {
    return API_CACHE_TTLS.wallet;
  }

  if (/^\/referrals\/codes\/[a-zA-Z0-9][a-zA-Z0-9_-]{2,31}$/.test(apiPath)) {
    return API_CACHE_TTLS.status;
  }

  if (
    apiPath === '/referrals/overview' ||
    apiPath === '/referrals/leaderboard' ||
    apiPath === '/referrals/recent'
  ) {
    return API_CACHE_TTLS.leaderboard;
  }

  if (/^\/tx\/0x[0-9a-fA-F]{64}$/.test(apiPath)) {
    return API_CACHE_TTLS.manifest;
  }

  if (apiPath === '/divisions/stats' || apiPath === '/divisions/traders' || apiPath === '/divisions/live' || apiPath === '/divisions/live/summary' || apiPath === '/divisions/current' || apiPath === '/divisions/history') {
    return API_CACHE_TTLS.leaderboard;
  }

  if (/^\/competitions\/[^/]+\/leaderboard$/.test(apiPath)) {
    return API_CACHE_TTLS.leaderboard;
  }

  if (/^\/competitions\/[^/]+\/wallets\/[^/]+$/.test(apiPath)) {
    return API_CACHE_TTLS.wallet;
  }

  return null;
}

function resolveApiCacheTtl(request, pathname) {
  // Session cookies and authorization credentials must never become part of
  // an anonymous edge-cache entry. Range requests also bypass the cache so a
  // partial response cannot poison a full-response cache key.
  // Public functional referral attribution cookies (plether_ref / plether_ref_sepolia)
  // are ignored here and stripped before forwarding anonymous reads upstream.
  if (
    hasNonReferralCookie(request) ||
    request.headers.has('Authorization') ||
    request.headers.has('Range')
  ) {
    return null;
  }

  return resolvePublicApiCacheTtl(request.method, pathname);
}

function isAnonymousPublicApiPath(method, pathname) {
  if (method !== 'GET' && method !== 'HEAD') return false;
  if (pathname === `${API_PREFIX}/competitions/current`) return true;
  return resolvePublicApiCacheTtl(method, pathname) !== null;
}

function isRegistrationPath(pathname) {
  return REGISTRATION_PATH_PATTERN.test(pathname);
}

function isRegistrationCallback(method, pathname) {
  return method === 'GET' && REGISTRATION_CALLBACK_PATH_PATTERN.test(pathname);
}

function hasSameOriginReferer(headers, publicOrigin) {
  const referer = headers.get('Referer');
  if (!referer) return false;

  try {
    return new URL(referer).origin === publicOrigin;
  } catch {
    return false;
  }
}

function registrationBrowserOriginAllowed(request, pathname, publicOrigin) {
  // X returns by top-level cross-site navigation and commonly omits Origin.
  // OAuth state, the one-time session cookie, and the edge secret authenticate
  // that one callback route; no other registration request gets this exception.
  if (isRegistrationCallback(request.method, pathname)) return true;

  const suppliedOrigin = request.headers.get('Origin');
  if (suppliedOrigin !== null) return suppliedOrigin === publicOrigin;

  // Browsers commonly omit Origin from same-origin GET. Fetch Metadata is the
  // strongest fallback; Referer supports older clients without allowing a
  // sibling Plether origin to drive the trusted registration proxy.
  return (
    request.method === 'GET' &&
    (request.headers.get('Sec-Fetch-Site') === 'same-origin' ||
      hasSameOriginReferer(request.headers, publicOrigin))
  );
}

function createOriginTimeoutError(timeoutMs) {
  const error = new Error(`Origin request timed out after ${timeoutMs}ms`);
  error.name = 'TimeoutError';
  return error;
}

async function fetchWithBoundedTimeout(url, options, timeoutMs, callerSignal) {
  if (!Number.isFinite(timeoutMs) || timeoutMs <= 0) {
    return fetch(url, options);
  }

  const controller = new AbortController();
  let timedOut = false;
  const onCallerAbort = () => controller.abort(callerSignal.reason);
  if (callerSignal) {
    if (callerSignal.aborted) {
      controller.abort(callerSignal.reason);
    } else {
      callerSignal.addEventListener('abort', onCallerAbort, { once: true });
    }
  }

  const timer = setTimeout(() => {
    timedOut = true;
    controller.abort(createOriginTimeoutError(timeoutMs));
  }, timeoutMs);

  try {
    return await fetch(url, {
      ...options,
      signal: controller.signal,
    });
  } catch (error) {
    if (timedOut) {
      throw createOriginTimeoutError(timeoutMs);
    }
    throw error;
  } finally {
    clearTimeout(timer);
    if (callerSignal) {
      callerSignal.removeEventListener('abort', onCallerAbort);
    }
  }
}

export async function fetchOriginWithResilience(
  url,
  options,
  { timeoutMs, maxAttempts = 1, callerSignal } = {},
) {
  const attempts = Math.max(1, maxAttempts);
  for (let attempt = 1; attempt <= attempts; attempt += 1) {
    try {
      const response = await fetchWithBoundedTimeout(
        url,
        options,
        timeoutMs,
        callerSignal,
      );
      if (
        attempt < attempts &&
        RETRYABLE_EDGE_ORIGIN_STATUSES.has(response.status) &&
        !callerSignal?.aborted
      ) {
        await response.body?.cancel().catch(() => undefined);
        continue;
      }
      return response;
    } catch (error) {
      if (attempt >= attempts || callerSignal?.aborted) {
        throw error;
      }
    }
  }
}

function isRetryableInsightsRead(method, pathname) {
  if (method !== 'GET' && method !== 'HEAD') return false;
  return !isRegistrationCallback(method, pathname);
}

function backendUnavailableError(pathname) {
  return applyResponseHeaders(
    Response.json(
      {
        error: {
          code: 'edge_proxy_unavailable',
          message: 'The edge proxy is temporarily unavailable.',
        },
      },
      {
        status: 503,
        headers: {
          'Cache-Control': 'no-store',
          'Retry-After': '1',
        },
      },
    ),
    pathname,
  );
}

function apiFetchOptions(request, headers, cacheTtl, forceNoStore) {
  const options = {
    method: request.method,
    headers,
    body: request.body,
    redirect: 'manual',
  };

  if (forceNoStore) {
    options.cache = 'no-store';
  } else if (cacheTtl !== null) {
    options.cf = {
      cacheEverything: true,
      cacheTtlByStatus: {
        '200-299': cacheTtl,
        '300-599': -1,
      },
    };
  }

  return options;
}

const NON_HTML_ASSET_EXTENSION_PATTERN =
  /\.(?:js|mjs|cjs|css|map|json|svg|png|jpe?g|gif|webp|ico|woff2?|ttf|otf|wasm|txt|xml)$/i;

function isHtmlResponse(response) {
  return response.headers.get('Content-Type')?.toLowerCase().includes('text/html') ?? false;
}

function isNonHtmlStaticAssetPath(pathname) {
  return (
    pathname.startsWith('/assets/') ||
    pathname.startsWith(MACRO_ASSETS_PREFIX) ||
    pathname === MACRO_MANIFEST_PATH ||
    pathname === '/divisions/current.json' ||
    NON_HTML_ASSET_EXTENSION_PATTERN.test(pathname)
  );
}

function applyResponseHeaders(response, pathname) {
  const headers = new Headers(response.headers);

  for (const [name, value] of Object.entries(SECURITY_HEADERS)) {
    headers.set(name, value);
  }

  const isCacheableNonHtmlAsset = response.ok && !isHtmlResponse(response);

  if (pathname.startsWith('/assets/') || pathname.startsWith(MACRO_ASSETS_PREFIX)) {
    headers.set(
      'Cache-Control',
      isCacheableNonHtmlAsset
        ? 'public, max-age=31536000, immutable'
        : 'no-store',
    );
  } else if (pathname === '/favicon.svg') {
    headers.set(
      'Cache-Control',
      isCacheableNonHtmlAsset ? 'public, max-age=86400' : 'no-store',
    );
  } else if (pathname === '/og/default.png' || pathname === '/og/default-plum.png') {
    headers.set(
      'Cache-Control',
      isCacheableNonHtmlAsset ? 'public, max-age=3600' : 'no-store',
    );
  } else if (pathname.startsWith('/og/macro/') && pathname.endsWith('.png')) {
    headers.set(
      'Cache-Control',
      isCacheableNonHtmlAsset ? 'public, max-age=3600, s-maxage=3600' : 'no-store',
    );
  } else if (pathname.startsWith('/og/') && pathname.endsWith('.png')) {
    headers.set(
      'Cache-Control',
      isCacheableNonHtmlAsset
        ? `public, max-age=${String(OG_CACHE_TTL_SECONDS)}, s-maxage=${String(OG_CACHE_TTL_SECONDS)}`
        : 'no-store',
    );
  } else if (
    pathname === MACRO_MANIFEST_PATH ||
    pathname === '/divisions/current.json' ||
    pathname === `${API_PREFIX}/competitions/current`
  ) {
    headers.set('Cache-Control', 'no-store');
  } else if (isRegistrationPath(pathname)) {
    // Registration responses may contain session state or rotate an HttpOnly
    // cookie. Never let a browser, intermediary, or Cloudflare cache retain
    // them, including GET status and OAuth callback responses.
    headers.set('Cache-Control', 'private, no-store, max-age=0');
    headers.set('Pragma', 'no-cache');
    headers.set('Referrer-Policy', 'no-referrer');
  } else if (
    pathname === `${API_PREFIX}/referrals/codes` ||
    pathname === `${API_PREFIX}/referrals/eligibility`
  ) {
    headers.set('Cache-Control', 'private, no-store, max-age=0');
    headers.set('Pragma', 'no-cache');
  } else if (isNonHtmlStaticAssetPath(pathname) && !isCacheableNonHtmlAsset) {
    headers.set('Cache-Control', 'no-store');
  }

  return new Response(response.body, {
    status: response.status,
    statusText: response.statusText,
    headers,
  });
}

function backendConfigurationError(code, message, pathname) {
  return applyResponseHeaders(
    Response.json({ error: { code, message } }, { status: 502 }),
    pathname,
  );
}

function registrationOriginError(pathname) {
  return applyResponseHeaders(
    Response.json(
      {
        error: {
          code: 'registration_origin_not_allowed',
          message: 'Registration is not available on this origin.',
        },
      },
      { status: 403 },
    ),
    pathname,
  );
}

function registrationRedirectAllowed(response, pathname, publicOrigin) {
  if (response.status < 300 || response.status >= 400) return true;

  if (pathname === `${API_PREFIX}/divisions/registrations/discord/callback`) {
    const location = response.headers.get('Location');
    if (response.status !== 303 || !location) return false;
    try {
      const target = new URL(location);
      return target.origin === publicOrigin && target.username === '' &&
        target.password === '' && target.pathname === '/register' &&
        target.search === '' && target.hash === '';
    } catch {
      return false;
    }
  }

  const callbackMatch = pathname.match(
    /^\/api\/insights\/v1\/competitions\/([^/]+)\/registrations\/x\/callback$/,
  );
  const location = response.headers.get('Location');
  if (response.status !== 303 || !callbackMatch || !location) return false;

  try {
    const target = new URL(location);
    return (
      target.origin === publicOrigin &&
      target.username === '' &&
      target.password === '' &&
      target.pathname === `/competitions/${callbackMatch[1]}/register` &&
      target.search === '' &&
      target.hash === ''
    );
  } catch {
    return false;
  }
}

function resolveBackendOrigin(configuredOrigin) {
  if (typeof configuredOrigin !== 'string' || configuredOrigin.length === 0) {
    return null;
  }

  try {
    const origin = new URL(configuredOrigin);
    const isHttpsOrigin =
      configuredOrigin === configuredOrigin.trim() &&
      origin.protocol === 'https:' &&
      origin.username === '' &&
      origin.password === '' &&
      origin.pathname === '/' &&
      origin.search === '' &&
      origin.hash === '';

    return isHttpsOrigin ? origin.origin : null;
  } catch {
    return null;
  }
}

async function loadOgFontBuffers(env, originUrl) {
  if (!cachedFontBuffersPromise) {
    cachedFontBuffersPromise = Promise.all(
      OG_FONT_ASSET_PATHS.map(async (assetPath) => {
        try {
          const res = await env.ASSETS.fetch(new URL(assetPath, originUrl));
          if (!res.ok) return null;
          return new Uint8Array(await res.arrayBuffer());
        } catch {
          return null;
        }
      }),
    )
      .then((buffers) => buffers.filter((buf) => buf !== null && buf.byteLength > 0))
      .catch(() => []);
  }
  const buffers = await cachedFontBuffersPromise;
  if (buffers.length === 0) {
    cachedFontBuffersPromise = null;
  }
  return buffers;
}

async function fetchBackendJsonForOg(env, backendOrigin, apiPath) {
  const backendUrl = new URL(apiPath, backendOrigin);
  const headers = new Headers({
    Accept: 'application/json',
    Host: backendUrl.hostname,
  });
  if (env.ALB_ORIGIN_SECRET) {
    headers.set('X-Plether-Origin-Secret', env.ALB_ORIGIN_SECRET);
  }
  try {
    const res = await fetchOriginWithResilience(
      backendUrl,
      {
        method: 'GET',
        headers,
        redirect: 'manual',
        cf: {
          cacheEverything: true,
          cacheTtlByStatus: {
            '200-299': OG_CACHE_TTL_SECONDS,
            '300-599': -1,
          },
        },
      },
      { timeoutMs: OG_ORIGIN_TIMEOUT_MS, maxAttempts: 1 },
    );
    if (!res.ok) return null;
    return await res.json();
  } catch {
    return null;
  }
}

async function serveDefaultOgImage(env, requestUrl, pathname, method) {
  const style = readCardStyle(new URL(requestUrl).searchParams);
  try {
    const fallback = await env.ASSETS.fetch(new URL(defaultOgPath(style), requestUrl));
    if (fallback.ok && fallback.headers.get('Content-Type')?.toLowerCase().includes('image/png')) {
      const headers = new Headers(fallback.headers);
      headers.set('Content-Type', 'image/png');
      return applyResponseHeaders(
        new Response(method === 'HEAD' ? null : fallback.body, {
          status: 200,
          headers,
        }),
        pathname,
      );
    }
  } catch {
    // Fall through to SVG-rendered fallback below if renderer is registered.
  }

  if (svgToPngRenderer) {
    try {
      const fontBuffers = await loadOgFontBuffers(env, requestUrl);
      const pngBytes = await svgToPngRenderer(buildDefaultOgSvg(style), fontBuffers);
      return applyResponseHeaders(
        new Response(method === 'HEAD' ? null : pngBytes, {
          status: 200,
          headers: { 'Content-Type': 'image/png' },
        }),
        pathname,
      );
    } catch {
      // Fall through to 404.
    }
  }

  return applyResponseHeaders(new Response(null, { status: 404 }), pathname);
}

function resolveMacroEnvironmentName(env, url) {
  if (env?.MACRO_ENV === 'sepolia' || env?.MACRO_ENV === 'mainnet') {
    return env.MACRO_ENV;
  }
  const host = url?.hostname?.toLowerCase() ?? '';
  if (host.includes('sepolia')) return 'sepolia';
  return 'mainnet';
}

function macroJsonError(code, message, status, pathname, extraHeaders = {}) {
  return applyResponseHeaders(
    Response.json(
      { error: { code, message } },
      {
        status,
        headers: {
          'Cache-Control': 'no-store',
          ...extraHeaders,
        },
      },
    ),
    pathname,
  );
}

async function loadMacroManifest(env, requestUrl) {
  const url = new URL(requestUrl);
  const envName = resolveMacroEnvironmentName(env, url);

  let r2Manifest = null;
  let assetsManifest = null;

  // 1. Strongly consistent read from environment-scoped Cloudflare R2 object when bound
  if (env?.MACRO_MANIFEST_R2 && typeof env.MACRO_MANIFEST_R2.get === 'function') {
    for (const key of [`macro/${envName}/current.json`, 'macro/current.json']) {
      try {
        const obj = await env.MACRO_MANIFEST_R2.get(key);
        if (obj && typeof obj.text === 'function') {
          const rawText = await obj.text();
          const parsed = JSON.parse(rawText);
          if (isValidMacroManifest(parsed)) {
            r2Manifest = parsed;
            break;
          }
        }
      } catch {
        // Ignore malformed or unreachable R2 object and fall back to static Git assets
      }
    }
  }

  // 2. Always also read Git-deployed static manifest so a newer Git deploy supersedes an older R2 object
  if (env?.ASSETS && typeof env.ASSETS.fetch === 'function') {
    try {
      const res = await env.ASSETS.fetch(new URL(MACRO_MANIFEST_PATH, requestUrl));
      if (res.ok && !isHtmlResponse(res)) {
        const parsed = await res.json();
        if (isValidMacroManifest(parsed)) {
          assetsManifest = parsed;
        }
      }
    } catch {
      assetsManifest = null;
    }
  }

  return selectWinningMacroManifest(r2Manifest, assetsManifest);
}

async function loadMacroAssetJson(env, requestUrl, assetPath) {
  if (typeof assetPath !== 'string' || !assetPath.startsWith(MACRO_ASSETS_PREFIX)) return null;
  const filename = assetPath.slice(MACRO_ASSETS_PREFIX.length);
  if (!/^[a-z0-9._-]+\.json$/i.test(filename)) return null;

  if (env?.ASSETS && typeof env.ASSETS.fetch === 'function') {
    try {
      const res = await env.ASSETS.fetch(new URL(assetPath, requestUrl));
      if (res.ok && !isHtmlResponse(res)) {
        return await res.json();
      }
    } catch {
      // Fall through to R2
    }
  }

  if (env?.MACRO_MANIFEST_R2 && typeof env.MACRO_MANIFEST_R2.get === 'function') {
    const url = new URL(requestUrl);
    const envName = resolveMacroEnvironmentName(env, url);
    try {
      const obj = await env.MACRO_MANIFEST_R2.get(`macro/${envName}/assets/${filename}`);
      if (obj && typeof obj.text === 'function') {
        return JSON.parse(await obj.text());
      }
    } catch {
      return null;
    }
  }

  return null;
}

function isValidMacroPageRoute(pathname, manifest) {
  if (!manifest || !manifest.features?.enabled) return false;
  const trimmed = pathname.endsWith('/') && pathname.length > 1 ? pathname.slice(0, -1) : pathname;
  if (trimmed === '/macro' || trimmed === '/macro/methodology' || trimmed === '/macro/risk-scanner') return true;
  const match = /^\/macro\/([a-z0-9]+(?:-[a-z0-9]+)*)$/.exec(trimmed);
  if (!match) return false;
  const slug = match[1];
  if (manifest.catalysts.some((c) => c.key === slug)) return true;
  return manifest.events.some((e) => e.slug === slug);
}

async function handleMacroManifestRequest(request, env, url) {
  if (request.method !== 'GET' && request.method !== 'HEAD') {
    return macroJsonError('method_not_allowed', 'Only GET and HEAD are allowed.', 405, url.pathname, {
      Allow: 'GET, HEAD',
    });
  }
  const loaded = await loadMacroManifest(env, request.url);
  if (!loaded) {
    return macroJsonError('macro_manifest_not_found', 'Macro manifest is unavailable.', 404, url.pathname);
  }
  const serialized = JSON.stringify(loaded.manifest);
  const headers = {
    'Content-Type': 'application/json; charset=utf-8',
    'Cache-Control': 'no-store',
    'X-Plether-Macro-Source': loaded.source,
  };
  if (loaded.r2Superseded) {
    headers['X-Plether-Macro-R2-Superseded'] = loaded.supersededReason ?? 'true';
  }
  return applyResponseHeaders(
    new Response(request.method === 'HEAD' ? null : serialized, {
      status: 200,
      headers,
    }),
    url.pathname,
  );
}

async function handleMacroAssetRequest(request, env, url) {
  if (request.method !== 'GET' && request.method !== 'HEAD') {
    return macroJsonError('method_not_allowed', 'Only GET and HEAD are allowed.', 405, url.pathname, {
      Allow: 'GET, HEAD',
    });
  }
  const filename = url.pathname.slice(MACRO_ASSETS_PREFIX.length);
  if (!/^[a-z0-9._-]+\.json$/i.test(filename)) {
    return macroJsonError('macro_asset_not_found', 'Macro asset not found.', 404, url.pathname);
  }

  if (env?.ASSETS && typeof env.ASSETS.fetch === 'function') {
    const res = await env.ASSETS.fetch(new URL(url.pathname, request.url));
    if (res.ok && !isHtmlResponse(res)) {
      const headers = new Headers(res.headers);
      headers.set('Content-Type', 'application/json; charset=utf-8');
      return applyResponseHeaders(
        new Response(request.method === 'HEAD' ? null : res.body, {
          status: 200,
          headers,
        }),
        url.pathname,
      );
    }
  }

  if (env?.MACRO_MANIFEST_R2 && typeof env.MACRO_MANIFEST_R2.get === 'function') {
    const envName = resolveMacroEnvironmentName(env, url);
    try {
      const obj = await env.MACRO_MANIFEST_R2.get(`macro/${envName}/assets/${filename}`);
      if (obj && typeof obj.text === 'function') {
        const bodyText = await obj.text();
        return applyResponseHeaders(
          new Response(request.method === 'HEAD' ? null : bodyText, {
            status: 200,
            headers: {
              'Content-Type': 'application/json; charset=utf-8',
              'X-Plether-Macro-Source': 'r2',
            },
          }),
          url.pathname,
        );
      }
    } catch {
      // Fall through to 404
    }
  }

  return macroJsonError('macro_asset_not_found', 'Macro asset not found.', 404, url.pathname);
}

async function handleMacroWindowRequest(request, env, ctx, url) {
  if (request.method !== 'GET' && request.method !== 'HEAD') {
    return macroJsonError('method_not_allowed', 'Only GET and HEAD are supported.', 405, url.pathname, {
      Allow: 'GET, HEAD',
    });
  }
  const match = /^\/api\/insights\/v1\/macro\/events\/([^/]+)\/window$/.exec(url.pathname);
  if (!match || !isValidMacroSlug(match[1])) {
    return macroJsonError('macro_event_not_found', 'Unknown Macro event.', 404, url.pathname);
  }
  const partParsed = parseMacroWindowPartParam(url.searchParams);
  if (!partParsed.ok) {
    return macroJsonError(partParsed.code, partParsed.message, 400, url.pathname);
  }
  const windowPart = partParsed.windowPart;

  const loaded = await loadMacroManifest(env, request.url);
  if (!loaded || !loaded.manifest.features.enabled) {
    return macroJsonError('macro_unavailable', 'Plether Macro is not enabled.', 404, url.pathname);
  }
  const manifest = loaded.manifest;
  const slug = match[1];
  const eventSummary = manifest.events.find((item) => item.slug === slug);
  if (!eventSummary) {
    return macroJsonError('macro_event_not_found', 'Macro event not found.', 404, url.pathname);
  }
  if (windowPart === 'press_conference' && !eventSummary.pressConferenceWindow) {
    return macroJsonError(
      'macro_window_part_unavailable',
      'This Macro event does not define a separate press conference window.',
      404,
      url.pathname,
    );
  }

  const catalystMeta = manifest.catalysts.find((c) => c.key === eventSummary.catalyst);
  const windowPostMinutes =
    eventSummary.windowPostMinutes === 90 || catalystMeta?.windowPostMinutes === 90 ? 90 : 60;

  const envName = resolveMacroEnvironmentName(env, url);
  const cache = typeof caches !== 'undefined' ? caches?.default ?? null : null;
  const cacheKeyUrl = new URL('/__macro_window_cache', url.origin);
  cacheKeyUrl.searchParams.set('env', envName);
  cacheKeyUrl.searchParams.set('slug', slug);
  cacheKeyUrl.searchParams.set('window', windowPart);
  cacheKeyUrl.searchParams.set(
    'effectiveAt',
    windowPart === 'press_conference'
      ? eventSummary.pressConferenceWindow?.scheduledAt ?? 'none'
      : eventSummary.effectiveAt ?? eventSummary.sessionWindow?.startAt ?? 'none',
  );
  cacheKeyUrl.searchParams.set('publicationId', manifest.publicationId);
  const cacheKey = new Request(cacheKeyUrl.toString(), { method: 'GET' });

  if (cache) {
    const cached = await cache.match(cacheKey);
    if (cached) {
      return request.method === 'HEAD'
        ? new Response(null, { status: cached.status, headers: cached.headers })
        : cached;
    }
  }

  const nowSec = Math.floor(Date.now() / 1000);

  // Serve frozen archived events directly without touching upstream
  const hasArchivedWindow =
    windowPart === 'press_conference'
      ? eventSummary.activePressConferenceWindowRevision != null
      : eventSummary.activeWindowRevision !== null;
  if (hasArchivedWindow) {
    const snapshot = await loadMacroAssetJson(env, request.url, eventSummary.assetPath);
    const archived = snapshot ? archivedSnapshotToLiveWindow(snapshot, nowSec, windowPart) : null;
    if (!archived) {
      return macroJsonError('macro_archive_unavailable', 'Archived Macro window is unavailable.', 503, url.pathname);
    }
    const bodyText = JSON.stringify(archived);
    const response = applyResponseHeaders(
      new Response(bodyText, {
        status: 200,
        headers: {
          'Content-Type': 'application/json; charset=utf-8',
          'Cache-Control': `public, max-age=${String(MACRO_WINDOW_CACHE_TTL_SECONDS)}, s-maxage=${String(MACRO_WINDOW_CACHE_TTL_SECONDS)}`,
        },
      }),
      url.pathname,
    );
    if (cache) {
      const putPromise = cache.put(cacheKey, response.clone()).catch(() => undefined);
      if (ctx && typeof ctx.waitUntil === 'function') ctx.waitUntil(putPromise);
      else await putPromise;
    }
    return request.method === 'HEAD'
      ? new Response(null, { status: 200, headers: response.headers })
      : response;
  }

  if (!manifest.features.liveEnabled || !eventSummary.liveEnabled) {
    return macroJsonError('macro_live_disabled', 'Live price tracking is currently disabled.', 503, url.pathname);
  }

  let liveEffectiveAt = eventSummary.effectiveAt;
  let windowBoundsOverride = null;
  let windowStartSec = null;
  let windowEndSec = null;

  if (windowPart === 'press_conference' && eventSummary.pressConferenceWindow) {
    const pcw = eventSummary.pressConferenceWindow;
    windowStartSec = Math.floor(Date.parse(pcw.startAt) / 1000);
    windowEndSec = Math.floor(Date.parse(pcw.endAt) / 1000);
    liveEffectiveAt = pcw.scheduledAt;
    windowBoundsOverride = {
      windowStart: windowStartSec,
      windowEnd: windowEndSec,
      effectiveAt: pcw.scheduledAt,
    };
  } else if (eventSummary.effectiveAt) {
    const effSec = Math.floor(Date.parse(eventSummary.effectiveAt) / 1000);
    windowStartSec = effSec - 960;
    windowEndSec = effSec + windowPostMinutes * 60;
  } else if (eventSummary.timingPrecision === 'day_only' && eventSummary.sessionWindow) {
    windowStartSec = Math.floor(Date.parse(eventSummary.sessionWindow.startAt) / 1000);
    windowEndSec = Math.floor(Date.parse(eventSummary.sessionWindow.endAt) / 1000);
    liveEffectiveAt = null;
    windowBoundsOverride = {
      windowStart: windowStartSec,
      windowEnd: windowEndSec,
      effectiveAt: null,
    };
  } else {
    return macroJsonError('macro_schedule_suspended', 'Release schedule is currently suspended.', 409, url.pathname);
  }

  const configuredOrigin = env.INSIGHTS_BACKEND_URL ?? env.BACKEND_URL;
  if (!configuredOrigin) {
    return macroJsonError('backend_not_configured', 'Insights backend is not configured.', 502, url.pathname);
  }
  const backendOrigin = resolveBackendOrigin(configuredOrigin);
  if (!backendOrigin) {
    return macroJsonError('backend_configuration_invalid', 'Insights backend configuration is invalid.', 502, url.pathname);
  }

  const includeCurrent =
    Number.isFinite(windowStartSec) &&
    Number.isFinite(windowEndSec) &&
    nowSec >= windowStartSec &&
    nowSec < windowEndSec + 1800;

  const fetchUpstreamJson = async (apiPath) => {
    const backendUrl = new URL(apiPath, backendOrigin);
    const headers = new Headers({
      Accept: 'application/json',
      Host: backendUrl.hostname,
    });
    // Strip visitor credentials/Origin and attach only the private server-side origin secret.
    if (env.ALB_ORIGIN_SECRET) {
      headers.set('X-Plether-Origin-Secret', env.ALB_ORIGIN_SECRET);
    }

    let upstreamRes;
    try {
      upstreamRes = await fetchOriginWithResilience(
        backendUrl,
        {
          method: 'GET',
          headers,
          redirect: 'manual',
          cache: 'no-store',
        },
        {
          timeoutMs: ORIGIN_READ_TIMEOUT_MS,
          maxAttempts: MAX_ORIGIN_READ_ATTEMPTS,
          callerSignal: request.signal,
        },
      );
    } catch (error) {
      const isTimeout = error instanceof Error && error.name === 'TimeoutError';
      return {
        ok: false,
        status: isTimeout ? 504 : 503,
        code: isTimeout ? 'macro_upstream_timeout' : 'macro_upstream_unavailable',
        message: isTimeout ? 'Candle upstream timed out.' : 'Candle upstream is unavailable.',
        retryAfter: '2',
      };
    }

    const retryAfter = upstreamRes.headers.get('Retry-After');
    if (!upstreamRes.ok) {
      return {
        ok: false,
        status: upstreamRes.status === 429 ? 429 : upstreamRes.status >= 500 ? 503 : 502,
        code: upstreamRes.status === 429 ? 'macro_upstream_rate_limited' : 'macro_upstream_error',
        message: `Candle upstream returned HTTP ${String(upstreamRes.status)}.`,
        retryAfter,
      };
    }

    try {
      const body = await upstreamRes.json();
      return { ok: true, status: 200, body };
    } catch {
      return {
        ok: false,
        status: 502,
        code: 'macro_malformed_json',
        message: 'Candle upstream returned malformed JSON.',
      };
    }
  };

  const result = await fetchLiveMacroWindow({
    slug,
    effectiveAt: liveEffectiveAt,
    publicationId: manifest.publicationId,
    nowSec,
    includeCurrent,
    expectedBasket: manifest.expectedBasket,
    windowPostMinutes,
    windowPart,
    windowBoundsOverride,
    fetchJson: fetchUpstreamJson,
  });

  if (!result.ok) {
    const extra = result.retryAfter ? { 'Retry-After': result.retryAfter } : {};
    return macroJsonError(result.code, result.message, result.status, url.pathname, extra);
  }

  const bodyText = JSON.stringify(result.body);
  const response = applyResponseHeaders(
    new Response(bodyText, {
      status: 200,
      headers: {
        'Content-Type': 'application/json; charset=utf-8',
        'Cache-Control': `public, max-age=${String(MACRO_WINDOW_CACHE_TTL_SECONDS)}, s-maxage=${String(MACRO_WINDOW_CACHE_TTL_SECONDS)}`,
      },
    }),
    url.pathname,
  );

  if (cache) {
    const putPromise = cache.put(cacheKey, response.clone()).catch(() => undefined);
    if (ctx && typeof ctx.waitUntil === 'function') ctx.waitUntil(putPromise);
    else await putPromise;
  }

  return request.method === 'HEAD'
    ? new Response(null, { status: 200, headers: response.headers })
    : response;
}

async function macroPreview(env, url, route, params, manifest) {
  if (route.kind === 'macro_methodology') {
    return { kind: 'summary', section: 'Macro', title: 'Methodology', value: 'PLXY reactions', caption: 'Price windows, evidence and exclusions' };
  }
  if (!manifest?.features?.enabled) return null;
  switch (route.kind) {
    case 'macro_hub': return selectMacroHubOgCardData(manifest, url.origin);
    case 'macro_series': return selectMacroSeriesOgCardData(manifest, route.catalyst, url.origin);
    case 'macro_event': {
      const ev = manifest.events.find(item => item.slug === route.slug && item.contentRevision === route.revision);
      if (!ev) return null;
      const snapshot = await loadMacroAssetJson(env, url, ev.assetPath);
      return selectMacroEventOgCardData(snapshot, url.origin, params.get('card') ?? undefined);
    }
    case 'macro_scanner': {
      const key = params.get('series');
      // Compare both samples to reproduce the scanner's joint ranking even
      // when a link was opened through just one of the two catalysts.
      const paired = key === 'pce' || key === 'gdp';
      const series = manifest.catalysts.filter(cat =>
        (!key || cat.key === key || (paired && (cat.key === 'pce' || cat.key === 'gdp'))) &&
        manifest.events.some(event => event.catalyst === cat.key && event.activeWindowRevision != null &&
          event.effectiveAt && (!event.timingPrecision || event.timingPrecision === 'confirmed_minute')));
      const snapshots = await Promise.all(series.map(cat => loadMacroAssetJson(env, url, manifest.seriesAssets?.[cat.key])));
      if (snapshots.some(snapshot => !Array.isArray(snapshot?.releases))) return null;
      return selectScannerOgCardData(snapshots, params);
    }
    default: return null;
  }
}

async function backendPreview(env, origin, route, params) {
  const get = path => fetchBackendJsonForOg(env, origin, API_PREFIX + path);
  const card = params.get('card');
  const week = params.has('week') ? Number(params.get('week')) : null;
  const { account } = route;
  switch (route.kind) {
    case 'wallet': {
      const tradeId = params.get('trade');
      if (tradeId) {
        const [hash, logIndex] = tradeId.split(':');
        const tx = await get('/tx/' + hash.toLowerCase());
        const fill = selectTxOgCardData(tx, { logIndex });
        if (fill) return fill.account === account && fill.txHash?.toLowerCase() === hash.toLowerCase()
          ? fill : unavailableCard('Trade receipt');
      }
      const [wallet, exposure] = await Promise.all([
        get(`/wallets/${account}/summary?limit=50`),
        params.has('position') ? get(`/wallets/${account}/exposure`) : null,
      ]);
      if (params.has('position') && exposure?.data?.activeExposure?.positionId !== params.get('position')) {
        return unavailableCard('Open position');
      }
      const selected = selectWalletOgCardData(wallet, { tradeId, cardMode: card });
      if (selected?.account === account) return selected;
      return tradeId || card ? unavailableCard(tradeId ? 'Trade receipt' : 'Open position') : null;
    }
    case 'divisions': {
      const [live, publication, wallet] = await Promise.all([
        card === 'published' ? null : get('/divisions/live'),
        card === 'live' ? null : get(week ? '/divisions/history?week=' + week : '/divisions/current'),
        get(`/divisions/wallets/${account}`),
      ]);
      const selected = selectDivisionOgCardData(account, live, publication, wallet, { card, week });
      if (!selected && (week || card)) return unavailableCard(card === 'live' ? 'Provisional rank' : 'Published badge');
      return selected;
    }
    case 'results': {
      const history = await get('/divisions/history' + (week ? '?week=' + week : ''));
      return selectResultsOgCardData(history, week) ?? unavailableCard('Weekly results');
    }
    case 'liquidity':
      return selectLiquidityEfficiencyOgCardData(await get('/liquidity/efficiency'), card ?? 'turnover')
        ?? (card ? unavailableCard('Pool ' + card) : null);
    case 'execution': {
      const [quality, efficiency] = await Promise.all([get('/execution/quality'), get('/liquidity/efficiency')]);
      const summary = selectTradingSummaryOgCardData(quality, efficiency, card ?? '24h');
      return summary ?? (card ? unavailableCard(card + ' trading summary') : null);
    }
    case 'position_lifecycle': {
      const detail = await get(`/wallets/${account}/positions/${encodeURIComponent(route.positionId)}`);
      const selected = selectPositionLifecycleOgCardData(detail);
      return selected?.account === account && selected.positionId === route.positionId
        ? selected : unavailableCard('Position lifecycle');
    }
    case 'tx': {
      const tx = await get('/tx/' + route.txHash);
      const fill = selectTxOgCardData(tx, { logIndex: params.get('log') });
      if (fill && fill.txHash?.toLowerCase() === route.txHash) return fill;
      return params.has('log') ? unavailableCard('Trade receipt') : null;
    }
    case 'oracle': {
      if (!route.updateId) {
        return selectOracleHealthOgCardData(await get('/oracle/health'), card ?? 'health')
          ?? (card ? unavailableCard('Oracle ' + card) : null);
      }
      const selected = selectOracleUpdateOgCardData(await get('/oracle/updates/' + route.updateId));
      return selected && (route.updateId === 'latest' || selected.updateId === route.updateId)
        ? selected : unavailableCard('Oracle update');
    }
    case 'protocol': {
      const key = params.get('param');
      const block = params.get('block');
      const selected = selectProtocolOgCardData(await get('/protocol/manifest'), key, block);
      return selected ?? unavailableCard('Protocol parameter', 'No verified snapshot for block ' + block);
    }
    default: return null;
  }
}

async function handleOgImageRequest(request, env, ctx, url, ogRoute) {
  if (request.method !== 'GET' && request.method !== 'HEAD') {
    return applyResponseHeaders(new Response(null, { status: 405 }), url.pathname);
  }
  const query = previewQuery(ogRoute.kind, url.searchParams);
  const cache = query != null && typeof caches !== 'undefined' ? caches?.default : null;
  const cacheKey = new Request(url.origin + url.pathname + (query ?? ''), { method: 'GET' });
  if (cache) {
    const cached = await cache.match(cacheKey);
    if (cached) {
      return request.method === 'HEAD'
        ? new Response(null, { status: cached.status, headers: cached.headers })
        : cached;
    }
  }

  const fallback = () => serveDefaultOgImage(env, request.url, url.pathname, request.method);
  if (!svgToPngRenderer) return fallback();
  try {
    let cardData;
    const params = new URLSearchParams(query ?? '');
    if (query == null || ogRoute.kind === 'unavailable') {
      cardData = unavailableCard('Shared selection');
    } else if (ogRoute.kind.startsWith('macro_')) {
      const loaded = await loadMacroManifest(env, request.url);
      cardData = await macroPreview(env, url, ogRoute, params, loaded?.manifest);
    } else {
      const origin = resolveBackendOrigin(env.INSIGHTS_BACKEND_URL ?? env.BACKEND_URL);
      if (!origin) return fallback();
      cardData = await backendPreview(env, origin, ogRoute, params);
    }
    if (!cardData) return fallback();
    const fontBuffers = await loadOgFontBuffers(env, request.url);
    const svg = buildOgCardSvg(cardData, readCardStyle(url.searchParams));
    const pngBytes = await svgToPngRenderer(svg, fontBuffers);
    const response = applyResponseHeaders(
      new Response(pngBytes, {
        status: 200,
        headers: { 'Content-Type': 'image/png' },
      }),
      url.pathname,
    );
    if (cache) {
      const putPromise = cache.put(cacheKey, response.clone()).catch(() => undefined);
      if (ctx && typeof ctx.waitUntil === 'function') {
        ctx.waitUntil(putPromise);
      } else {
        await putPromise;
      }
    }
    return request.method === 'HEAD'
      ? new Response(null, { status: 200, headers: response.headers })
      : response;
  } catch {
    return serveDefaultOgImage(env, request.url, url.pathname, request.method);
  }
}

// One public set of FX quotes for every user. No cookies, scenario values,
// request headers or query parameters reach the ECB or vary the cache key.
async function hedgeRates(url, env, ctx) {
  const key = new Request(new URL(referencePath, url.origin));
  const cache = globalThis.caches?.default;
  const cached = await cache?.match(key).catch(() => undefined);
  if (cached) return cached;

  let response;
  try {
    const source = await fetch(historyUrl, { signal: AbortSignal.timeout(6000), redirect: 'error' });
    if (!source.ok || !source.body) throw new Error('ECB archive unavailable');
    const days = await collectReferenceDays(source.body);
    response = Response.json(days, {
      headers: { 'Cache-Control': 'public, max-age=3600', 'X-Rates-Source': 'ecb' },
    });
  } catch {
    const snapshot = await env.ASSETS.fetch(key).catch(() => undefined);
    if (!snapshot?.ok || isHtmlResponse(snapshot)) {
      return new Response('Reference rates unavailable', { status: 503, headers: { 'Cache-Control': 'no-store' } });
    }
    response = new Response(snapshot.body, {
      headers: { 'Content-Type': 'application/json', 'Cache-Control': 'public, max-age=300', 'X-Rates-Source': 'snapshot' },
    });
  }
  if (cache && ctx?.waitUntil) ctx.waitUntil(cache.put(key, response.clone()).catch(() => undefined));
  return response;
}

export default {
  async fetch(request, env, ctx) {
    const url = new URL(request.url);

    if ((url.pathname === '/hedge' || url.pathname === '/hedge/') && (request.method === 'GET' || request.method === 'HEAD')) {
      const target = new URL('/sandbox', url);
      target.search = url.search;
      return applyResponseHeaders(Response.redirect(target, 308), url.pathname);
    }

    if (url.pathname === referencePath && (request.method === 'GET' || request.method === 'HEAD')) {
      const rates = await hedgeRates(url, env, ctx);
      return applyResponseHeaders(request.method === 'HEAD' ? new Response(null, rates) : rates, url.pathname);
    }

    const ogRoute = parseOgImageRoute(url.pathname);
    if (ogRoute) {
      return handleOgImageRequest(request, env, ctx, url, ogRoute);
    }

    if (url.pathname === MACRO_MANIFEST_PATH) {
      return handleMacroManifestRequest(request, env, url);
    }

    if (url.pathname.startsWith(MACRO_ASSETS_PREFIX)) {
      return handleMacroAssetRequest(request, env, url);
    }

    if (url.pathname === MACRO_API_PREFIX || url.pathname.startsWith(`${MACRO_API_PREFIX}/`)) {
      return handleMacroWindowRequest(request, env, ctx, url);
    }

    if (url.pathname === API_PREFIX || url.pathname.startsWith(`${API_PREFIX}/`)) {
      const configuredOrigin = env.INSIGHTS_BACKEND_URL ?? env.BACKEND_URL;
      if (!configuredOrigin) {
        return backendConfigurationError(
          'backend_not_configured',
          'Insights backend is not configured.',
          url.pathname,
        );
      }

      const origin = resolveBackendOrigin(configuredOrigin);
      if (!origin) {
        return backendConfigurationError(
          'backend_configuration_invalid',
          'Insights backend configuration is invalid.',
          url.pathname,
        );
      }

      const backendUrl = new URL(url.pathname + url.search, origin);
      const headers = new Headers(request.headers);
      const registrationRequest = isRegistrationPath(url.pathname);

      // A browser must never be able to choose the credential trusted by the
      // backend. Strip it on every API request and add the Pages secret only
      // for the tightly scoped registration namespace.
      headers.delete('X-Plether-Origin-Secret');
      headers.delete(REGISTRATION_ORIGIN_HEADER);
      if (env.ALB_ORIGIN_SECRET) {
        headers.set('X-Plether-Origin-Secret', env.ALB_ORIGIN_SECRET);
      }
      if (registrationRequest) {
        const registrationOrigin = resolveBackendOrigin(
          env.INSIGHTS_REGISTRATION_PUBLIC_ORIGIN,
        );
        if (!registrationOrigin) {
          return backendConfigurationError(
            'registration_public_origin_not_configured',
            'Insights registration public origin is not configured.',
            url.pathname,
          );
        }
        if (url.origin !== registrationOrigin) {
          return registrationOriginError(url.pathname);
        }
        if (
          !registrationBrowserOriginAllowed(
            request,
            url.pathname,
            registrationOrigin,
          )
        ) {
          return registrationOriginError(url.pathname);
        }
        if (!env.INSIGHTS_REGISTRATION_ORIGIN_TOKEN) {
          return backendConfigurationError(
            'registration_proxy_not_configured',
            'Insights registration proxy is not configured.',
            url.pathname,
          );
        }

        headers.set(
          REGISTRATION_ORIGIN_HEADER,
          env.INSIGHTS_REGISTRATION_ORIGIN_TOKEN,
        );
        const canonicalUrl = new URL(registrationOrigin);
        headers.set('X-Forwarded-Host', canonicalUrl.host);
        headers.set('X-Forwarded-Proto', canonicalUrl.protocol.slice(0, -1));
        // Never forward a sibling-site or provider-supplied Origin. The backend
        // receives only the canonical browser origin that this Worker bound to
        // the request before injecting its private edge credential.
        headers.set('Origin', registrationOrigin);
        // Bypass a previously populated intermediary cache as well as
        // preventing storage of this request. The response is rewritten below
        // too, providing defense in depth for OAuth callbacks and sessions.
        headers.set('Cache-Control', 'no-store');
        headers.set('Pragma', 'no-cache');
      }

      if (isReferralMutationPath(request.method, url.pathname)) {
        const suppliedOrigin = request.headers.get('Origin');
        if (suppliedOrigin !== null && suppliedOrigin !== url.origin) {
          return applyResponseHeaders(
            new Response(
              JSON.stringify({
                error: {
                  code: 'ORIGIN_NOT_ALLOWED',
                  message: 'Referral code generation must originate from this Insights host.',
                },
              }),
              {
                status: 403,
                headers: {
                  'Content-Type': 'application/json; charset=utf-8',
                  'Cache-Control': 'private, no-store, max-age=0',
                },
              },
            ),
            url.pathname,
          );
        }
      }

      headers.set('Host', backendUrl.hostname);
      if (!registrationRequest) headers.delete('Origin');

      const cacheTtl = resolveApiCacheTtl(request, url.pathname);
      if (isAnonymousPublicApiPath(request.method, url.pathname)) {
        // These endpoints are deliberately anonymous. Even when a request is
        // forced to bypass cache above, do not disclose unrelated registration
        // cookies or bearer credentials to their handlers.
        headers.delete('Cookie');
        headers.delete('Authorization');
      }
      const forceNoStore = cacheTtl === null;
      if (forceNoStore) {
        // The allowlist above is exhaustive. Mutations, current-competition
        // metadata, credentialed/range reads, and new API routes must bypass
        // both default fetch caching and any intermediary cache lookup.
        headers.set('Cache-Control', 'no-store');
        headers.set('Pragma', 'no-cache');
      }

      const retryableRead = isRetryableInsightsRead(request.method, url.pathname);
      let response;
      try {
        response = await fetchOriginWithResilience(
          backendUrl,
          apiFetchOptions(request, headers, cacheTtl, forceNoStore),
          {
            timeoutMs: retryableRead ? ORIGIN_READ_TIMEOUT_MS : undefined,
            maxAttempts: retryableRead ? MAX_ORIGIN_READ_ATTEMPTS : 1,
            callerSignal: request.signal,
          },
        );
      } catch (error) {
        console.error(JSON.stringify({
          message: 'Insights Cloudflare Worker origin fetch failed',
          method: request.method,
          path: url.pathname,
          error: error instanceof Error ? error.message : 'Unknown error',
        }));
        return backendUnavailableError(url.pathname);
      }

      if (
        registrationRequest &&
        !registrationRedirectAllowed(
          response,
          url.pathname,
          env.INSIGHTS_REGISTRATION_PUBLIC_ORIGIN,
        )
      ) {
        return backendConfigurationError(
          'registration_redirect_invalid',
          'Insights registration backend returned an invalid redirect.',
          url.pathname,
        );
      }

      return applyResponseHeaders(response, url.pathname);
    }

    const referralRedirect = await maybeHandleInsightsReferralCapture(request, url, env);
    if (referralRedirect) {
      return referralRedirect;
    }

    let response = await env.ASSETS.fetch(request);
    // Pages serves index.html with 200 for missing files when no 404.html exists.
    // Never return the SPA HTML fallback for hashed bundles, JSON publications,
    // fonts, images, or other non-HTML static assets — otherwise strict MIME
    // checks fail and immutable /assets/* headers poison edge and browser caches.
    if (isNonHtmlStaticAssetPath(url.pathname) && response.ok && isHtmlResponse(response)) {
      response = new Response(null, {
        status: 404,
        headers: { 'Cache-Control': 'no-store' },
      });
    }
    if (response.status === 404 && !url.pathname.includes('.') && !isNonHtmlStaticAssetPath(url.pathname)) {
      response = await env.ASSETS.fetch(new URL('/', request.url));
    }
    if (
      (request.method === 'GET' || request.method === 'HEAD') &&
      response.ok &&
      isHtmlResponse(response)
    ) {
      const isMacroRoute = url.pathname === '/macro' || url.pathname.startsWith('/macro/');
      let macroManifest = null;
      let forceNotFound = false;
      if (isMacroRoute) {
        const loaded = await loadMacroManifest(env, request.url);
        macroManifest = loaded?.manifest ?? null;
        if (!isValidMacroPageRoute(url.pathname, macroManifest)) {
          forceNotFound = true;
        }
      }
      const html = await response.text();
      const meta = resolveRouteOgMeta(url, { macroManifest: forceNotFound ? null : macroManifest });
      if (isMacroRoute && !forceNotFound) {
        const image = new URL(meta.imageUrl);
        const route = parseOgImageRoute(image.pathname);
        if (route && route.kind !== 'macro_scanner') {
          // Reuse the published story for alt and descriptions. Never call
          // the live price service or block the page on an unavailable asset.
          try {
            const selected = await macroPreview(env, url, route, image.searchParams, macroManifest);
            if (selected) {
              meta.imageAlt = ogCardText(selected);
              if (route.kind === 'macro_event') meta.description = meta.imageAlt;
            }
          } catch { /* Keep the route description. */ }
        }
      }
      const rewritten = rewriteHtmlOgTags(html, meta);
      const headers = new Headers(response.headers);
      headers.delete('Content-Length');
      if (forceNotFound) {
        headers.set('Cache-Control', 'no-store');
      }
      response = new Response(request.method === 'HEAD' ? null : rewritten, {
        status: forceNotFound ? 404 : response.status,
        statusText: forceNotFound ? 'Not Found' : response.statusText,
        headers,
      });
    }
    return applyResponseHeaders(response, url.pathname);
  },
};
