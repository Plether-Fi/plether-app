const ROUTES = {
  '/api/perps/v1/': ['PERPS_BACKEND_URL', 'SEPOLIA_BACKEND_URL'],
};
const TIER_1_SANCTIONED_COUNTRIES = new Set([
  'CU', // Cuba
  'IR', // Iran
  'KP', // North Korea (DPRK)
  'RU', // Russia
  'BY', // Belarus
  'MM', // Myanmar (Burma)
  'SY', // Syria
]);
const TIER_1_SANCTIONED_UA_REGION_CODES = new Set([
  '43', 'UA-43', // Autonomous Republic of Crimea
  '40', 'UA-40', // Sevastopol
  '14', 'UA-14', // Donetsk Oblast
  '09', 'UA-09', // Luhansk Oblast
  '65', 'UA-65', // Kherson Oblast
  '23', 'UA-23', // Zaporizhzhia Oblast
]);
const TIER_1_SANCTIONED_UA_REGION_PATTERN =
  /\b(?:crimea|sevastopol|donetsk|luhansk|lugansk|kherson|zaporizh)/i;
const TIER_2_REGULATORY_COUNTRIES = new Set([
  'US', // United States
  'PR', // Puerto Rico
  'VI', // U.S. Virgin Islands
  'GU', // Guam
  'AS', // American Samoa
  'MP', // Northern Mariana Islands
  'UM', // U.S. Minor Outlying Islands
  'GB', // United Kingdom
  'CA', // Canada
  'VG', // British Virgin Islands (domestic SIBA / VASP exclusion)
]);
const ONCHAIN_EXIT_PAGE_URL = 'https://plether.com/exit';
const SEPOLIA_TRADING_APP_URL = 'https://app.sepolia.plether.com';
const GEO_UNRESTRICTED_TESTNET_HOSTS = new Set([
  'app.sepolia.plether.com',
  'sepolia.plether.com',
  'plether-testnet.pages.dev',
]);

export function classifyGeoRestriction(cf, env, hostname = '') {
  const normalizedHost = typeof hostname === 'string' ? hostname.trim().toLowerCase() : '';
  if (GEO_UNRESTRICTED_TESTNET_HOSTS.has(normalizedHost)) return null;

  const country = typeof cf?.country === 'string' ? cf.country.trim().toUpperCase() : '';
  if (!country) return null;

  if (TIER_1_SANCTIONED_COUNTRIES.has(country)) {
    return { tier: 'sanctions', country };
  }

  if (country === 'UA') {
    const regionCode = typeof cf?.regionCode === 'string' ? cf.regionCode.trim().toUpperCase() : '';
    const region = typeof cf?.region === 'string' ? cf.region.trim() : '';
    if (
      TIER_1_SANCTIONED_UA_REGION_CODES.has(regionCode) ||
      TIER_1_SANCTIONED_UA_REGION_PATTERN.test(region)
    ) {
      return { tier: 'sanctions', country, regionCode: regionCode || region };
    }
  }

  if (env?.GEO_BLOCK_DISABLE_REGULATORY !== 'true' && TIER_2_REGULATORY_COUNTRIES.has(country)) {
    return { tier: 'regulatory', country };
  }

  return null;
}

const BRIDGE_API_PREFIX = '/api/bridge/v1';

function isFrontendApiPath(pathname) {
  if (pathname === BRIDGE_API_PREFIX || pathname.startsWith(`${BRIDGE_API_PREFIX}/`)) {
    return true;
  }
  return Object.keys(ROUTES).some(
    (prefix) => pathname.startsWith(prefix) || pathname === prefix.slice(0, -1),
  );
}

function renderSanctionsBlockedHtml() {
  return `<!doctype html>
<html lang="en">
<head>
  <meta charset="utf-8" />
  <meta name="viewport" content="width=device-width, initial-scale=1" />
  <title>Access Unavailable — Plether</title>
  <style>
    :root { color-scheme: dark; }
    * { box-sizing: border-box; }
    body { margin: 0; min-height: 100vh; display: grid; place-items: center; padding: 24px; background: #250917; color: #FFF5F9; font-family: ui-sans-serif, system-ui, -apple-system, sans-serif; line-height: 1.6; }
    main { width: 100%; max-width: 640px; border: 1px solid rgba(255, 171, 150, 0.3); background: #3B212D; padding: 32px; }
    .eyebrow { margin: 0 0 8px; font-size: 12px; font-weight: 600; letter-spacing: 0.14em; text-transform: uppercase; color: #FFAB96; }
    h1 { margin: 0 0 16px; font-size: 24px; line-height: 1.25; }
    p { margin: 0 0 14px; font-size: 14px; color: #D8CBD0; }
    a { color: #FFAB96; text-decoration: underline; text-underline-offset: 3px; }
    a:hover { color: #FFF5F9; }
    .meta { margin-top: 20px; padding-top: 16px; border-top: 1px solid rgba(255, 171, 150, 0.2); font-size: 12px; color: rgba(216, 203, 208, 0.8); }
  </style>
</head>
<body>
  <main>
    <p class="eyebrow">Plether Labs Limited</p>
    <h1>Access Unavailable</h1>
    <p>Access to the Plether hosted interface, API, and gas sponsorship is unavailable from your location under applicable economic sanctions and export-control laws.</p>
    <p>Circumventing geographic restrictions through VPNs, proxies, or similar technical workarounds is strictly prohibited under our Terms of Service.</p>
    <p class="meta">If you believe your location has been misidentified, contact <a href="mailto:contact@plether.com">contact@plether.com</a>.</p>
  </main>
</body>
</html>`;
}

export function createGeoBlockedResponse(request, url, restriction) {
  const isApi = isFrontendApiPath(url.pathname);
  const baseHeaders = {
    'Cache-Control': 'no-store',
    Pragma: 'no-cache',
    Vary: 'CF-IPCountry',
    'X-Content-Type-Options': 'nosniff',
    'X-Frame-Options': 'DENY',
    'Strict-Transport-Security': 'max-age=31536000; includeSubDomains',
    'Referrer-Policy': 'strict-origin-when-cross-origin',
    'Permissions-Policy': 'camera=(), microphone=(), geolocation=()',
    'X-Plether-Geo-Restriction': restriction.tier,
  };

  if (isApi) {
    const payload = restriction.tier === 'sanctions'
      ? {
          error: {
            code: 'geo_restricted_sanctions',
            tier: 'sanctions',
            message:
              'Access to the Plether interface, API, and gas sponsorship is not available in your jurisdiction under applicable sanctions laws.',
          },
        }
      : {
          error: {
            code: 'geo_restricted_regulatory',
            tier: 'regulatory',
            message:
              'Access to the Plether hosted mainnet interface, API, and gas sponsorship is not available in your jurisdiction. Visit https://plether.com/exit for direct permissionless onchain exit instructions or to use the unrestricted Sepolia testnet app.',
            exitPageUrl: ONCHAIN_EXIT_PAGE_URL,
            sepoliaAppUrl: SEPOLIA_TRADING_APP_URL,
          },
        };
    return new Response(request.method === 'HEAD' ? null : JSON.stringify(payload), {
      status: 451,
      headers: {
        ...baseHeaders,
        'Content-Type': 'application/json; charset=utf-8',
        'Content-Security-Policy': "default-src 'none'; frame-ancestors 'none'",
      },
    });
  }

  if (restriction.tier === 'regulatory') {
    return new Response(null, {
      status: 307,
      headers: {
        ...baseHeaders,
        Location: ONCHAIN_EXIT_PAGE_URL,
      },
    });
  }

  return new Response(
    request.method === 'HEAD' ? null : renderSanctionsBlockedHtml(),
    {
      status: 451,
      headers: {
        ...baseHeaders,
        'Content-Type': 'text/html; charset=utf-8',
        'Content-Security-Policy':
          "default-src 'none'; style-src 'unsafe-inline'; base-uri 'none'; form-action 'none'; frame-ancestors 'none'",
      },
    },
  );
}
const AA_PROXY_PATHS = new Set([
  '/api/perps/v1/readiness',
  '/api/perps/v1/rpc',
  '/api/perps/v1/aa/kernel/rpc',
]);
const KERNEL_AA_PROXY_PATH = '/api/perps/v1/aa/kernel/rpc';
const AA_PROXY_AUTH_HEADER = 'X-Plether-AA-Proxy-Token';
const FAUCET_PROXY_PATH = '/api/perps/v1/testnet/faucet';
const MARGIN_FUNDING_PROXY_PATH = '/api/perps/v1/testnet/margin-funding';
function isFaucetProxyPath(pathname) {
  return pathname === FAUCET_PROXY_PATH || pathname === MARGIN_FUNDING_PROXY_PATH ||
    /^\/api\/perps\/v1\/testnet\/margin-funding\/[0-9a-f]{8}(?:-[0-9a-f]{4}){3}-[0-9a-f]{12}$/i.test(pathname);
}
const FAUCET_PROXY_AUTH_HEADER = 'X-Plether-Faucet-Proxy-Token';
const BASKET_HISTORY_PATH = '/api/perps/basket/history';
const PUBLIC_BASKET_HISTORY_PATH = '/api/perps/v1/perps/basket/history';
const BASKET_LATEST_PATH = '/api/perps/v1/perps/basket/latest';
const MARKET_STATS_PATH = '/api/perps/v1/perps/market/stats';
const VAULT_HISTORY_PATH = '/api/perps/v1/perps/vaults/history';
const VAULT_ACTIVITY_PATH = '/api/perps/v1/perps/vaults/activity';
const CANDLE_PAGE_SIZE = 500;
const PUBLIC_HISTORY_RANGES = new Set(['24h', '7d', '30d', '1y']);
const CANONICAL_POSITIVE_INT_PATTERN = /^[1-9]\d{0,19}$/;
const EDGE_CACHE_STORED_AT_HEADER = 'X-Plether-Edge-Cached-At';
const EDGE_CACHE_STATUS_HEADER = 'X-Plether-Edge-Cache';
const EDGE_ORIGIN_TIMING_METRIC = 'plether_edge_origin';
const EDGE_CACHE_TIMING_METRIC = 'plether_edge_cache';
const ORIGIN_READ_TIMEOUT_MS = 4_000;
const READINESS_TIMEOUT_MS = 1_800;
const CANDLE_PROBE_TIMEOUT_MS = 2_500;
const PUBLIC_RPC_READ_TIMEOUT_MS = 4_000;
const MAX_ORIGIN_READ_ATTEMPTS = 2;
const MAX_RETRYABLE_PUBLIC_RPC_BODY_BYTES = 65_536;
const PUBLIC_RPC_PROXY_PATH = '/api/perps/v1/rpc';
const READINESS_PROXY_PATH = '/api/perps/v1/readiness';
const ORDER_WAIT_PATH_PATTERN = /^\/api\/perps\/v1\/perps\/orders\/[^/]+\/wait$/;
const RETRYABLE_EDGE_ORIGIN_STATUSES = new Set([520, 522, 524, 525]);
const READ_ONLY_PUBLIC_RPC_METHODS = new Set([
  'eth_chainId',
  'net_version',
  'web3_clientVersion',
  'eth_syncing',
  'eth_blockNumber',
  'eth_getBlockByNumber',
  'eth_getBlockByHash',
  'eth_getTransactionByHash',
  'eth_getTransactionReceipt',
  'eth_getTransactionCount',
  'eth_getBalance',
  'eth_getCode',
  'eth_getStorageAt',
  'eth_call',
  'eth_estimateGas',
  'eth_gasPrice',
  'eth_feeHistory',
  'eth_maxPriorityFeePerGas',
  'eth_getLogs',
]);
const CACHE_SERVED_STATUSES = new Set([
  'HIT',
  'REVALIDATED',
  'STALE',
  'UPDATING',
]);

const PUBLIC_PERPS_CACHE_POLICIES = {
  '/api/perps/v1/perps/basket/latest': {
    freshSeconds: 5,
    staleWhileRevalidateSeconds: 10,
  },
  '/api/perps/v1/perps/basket/history': {
    freshSeconds: 60,
    staleWhileRevalidateSeconds: 5 * 60,
  },
  '/api/perps/v1/perps/market/stats': {
    freshSeconds: 30,
    staleWhileRevalidateSeconds: 2 * 60,
  },
  [VAULT_HISTORY_PATH]: {
    freshSeconds: 60,
    staleWhileRevalidateSeconds: 5 * 60,
  },
};
const CANDLE_CURRENT_CACHE_POLICY = {
  // The browser polls every five seconds. Keeping edge reuse to at most four
  // seconds bounds the composed origin-to-next-poll age below the ten-second
  // live-candle SLO instead of budgeting each cache layer independently.
  freshSeconds: 2,
  staleWhileRevalidateSeconds: 2,
};
const ROLLUP_COMPAT_HISTORY_CACHE_POLICY = {
  // This shape can be served by the rollup compatibility reader. Bound edge
  // reuse so a cached success cannot hide the backend's stale-coverage failure
  // for longer than the native live-candle budget.
  freshSeconds: 2,
  staleWhileRevalidateSeconds: 2,
};
const CANDLE_ACTIVE_PAGE_CACHE_POLICY = {
  // Active pages gain the just-finalized candle at interval boundaries, so
  // they share the live freshness budget rather than the immutable-page TTL.
  freshSeconds: 2,
  staleWhileRevalidateSeconds: 2,
};
const CANDLE_CLOSED_PAGE_CACHE_POLICY = {
  freshSeconds: 5 * 60,
  staleWhileRevalidateSeconds: 60 * 60,
};
const CANDLE_INTERVALS = new Set([
  '60',
  '180',
  '300',
  '900',
  '1800',
  '3600',
  '86400',
]);
const CANDLES_PATH = '/api/perps/v1/perps/basket/candles';
const CURRENT_CANDLE_PATH = '/api/perps/v1/perps/basket/candles/current';
const CHART_PATHS = new Set([CANDLES_PATH, CURRENT_CANDLE_PATH, PUBLIC_BASKET_HISTORY_PATH]);
const PUBLIC_HISTORY_QUERY_KEYS = new Set(['range', 'interval', 'includeComponents']);
const PUBLIC_HISTORY_VARIANTS = new Set([
  // Live-volume refreshes use a 24-hour window at the active resolution.
  '24h:60:false',
  '24h:180:false',
  '24h:300:false',
  '24h:900:false',
  '24h:1800:false',
  '24h:3600:false',
  '24h:86400:false',
  // Main TradingView history requests are resolution-capped in the datafeed.
  '7d:60:false',
  '7d:180:false',
  '7d:300:false',
  '7d:900:false',
  '7d:1800:false',
  '30d:300:false',
  '30d:900:false',
  '30d:1800:false',
  '30d:3600:false',
  '1y:3600:false',
  '1y:86400:false',
  // Component-rich snapshots are only needed for the 24-hour comparison rail.
  '24h:3600:true',
]);

function isLongPollRequest(pathname) {
  return ORDER_WAIT_PATH_PATTERN.test(pathname);
}

function isRetryablePublicRpcBody(bodyBytes) {
  if (bodyBytes.byteLength === 0 || bodyBytes.byteLength > MAX_RETRYABLE_PUBLIC_RPC_BODY_BYTES) {
    return false;
  }

  let parsed;
  try {
    parsed = JSON.parse(new TextDecoder().decode(bodyBytes));
  } catch {
    return false;
  }

  const calls = Array.isArray(parsed) ? parsed : [parsed];
  if (calls.length === 0 || calls.length > 20) return false;
  return calls.every(
    (call) =>
      call !== null &&
      typeof call === 'object' &&
      !Array.isArray(call) &&
      typeof call.method === 'string' &&
      READ_ONLY_PUBLIC_RPC_METHODS.has(call.method),
  );
}

function createOriginTimeoutError(timeoutMs) {
  const error = new Error(`Origin request timed out after ${timeoutMs}ms`);
  error.name = 'TimeoutError';
  return error;
}

async function readBoundedPublicRpcBody(request, maxBytes) {
  const contentLengthHeader = request.headers.get('Content-Length');
  if (contentLengthHeader !== null) {
    const trimmed = contentLengthHeader.trim();
    if (/^\d+$/.test(trimmed) && Number(trimmed) > maxBytes) {
      return { body: request.body, retryable: false };
    }
  }

  const reader = request.body.getReader();
  const chunks = [];
  let totalBytes = 0;

  while (true) {
    const { done, value } = await reader.read();
    if (done) {
      reader.releaseLock();
      const buffer = new Uint8Array(totalBytes);
      let offset = 0;
      for (const chunk of chunks) {
        buffer.set(chunk, offset);
        offset += chunk.byteLength;
      }
      return {
        body: buffer,
        retryable: isRetryablePublicRpcBody(buffer),
      };
    }

    const chunk = value instanceof Uint8Array ? value : new Uint8Array(value);
    chunks.push(chunk);
    totalBytes += chunk.byteLength;
    if (totalBytes > maxBytes) {
      let bufferedIndex = 0;
      const passthrough = new ReadableStream({
        async pull(controller) {
          if (bufferedIndex < chunks.length) {
            controller.enqueue(chunks[bufferedIndex]);
            bufferedIndex += 1;
            return;
          }
          const next = await reader.read();
          if (next.done) {
            reader.releaseLock();
            controller.close();
          } else {
            controller.enqueue(next.value);
          }
        },
        cancel(reason) {
          return reader.cancel(reason);
        },
      });
      return { body: passthrough, retryable: false };
    }
  }
}

export async function readJsonWithTimeout(response, timeoutMs) {
  if (!Number.isFinite(timeoutMs) || timeoutMs <= 0 || !response.body) {
    return response.json();
  }

  const reader = response.body.getReader();
  const chunks = [];
  let totalBytes = 0;
  let timedOut = false;
  const timer = setTimeout(() => {
    timedOut = true;
    void reader.cancel(createOriginTimeoutError(timeoutMs)).catch(() => undefined);
  }, timeoutMs);

  try {
    while (true) {
      const { done, value } = await reader.read();
      if (timedOut) {
        throw createOriginTimeoutError(timeoutMs);
      }
      if (done) break;
      const chunk = value instanceof Uint8Array ? value : new Uint8Array(value);
      chunks.push(chunk);
      totalBytes += chunk.byteLength;
    }
  } finally {
    clearTimeout(timer);
    reader.releaseLock();
  }

  const buffer = new Uint8Array(totalBytes);
  let offset = 0;
  for (const chunk of chunks) {
    buffer.set(chunk, offset);
    offset += chunk.byteLength;
  }
  return JSON.parse(new TextDecoder().decode(buffer));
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

function getOriginReadResilience(method, pathname, retryableRpcBody) {
  if (method === 'GET' || method === 'HEAD') {
    if (isLongPollRequest(pathname)) {
      return { timeoutMs: undefined, maxAttempts: 1 };
    }
    return {
      timeoutMs: pathname === READINESS_PROXY_PATH
        ? READINESS_TIMEOUT_MS
        : ORIGIN_READ_TIMEOUT_MS,
      maxAttempts: MAX_ORIGIN_READ_ATTEMPTS,
    };
  }

  if (method === 'POST' && pathname === PUBLIC_RPC_PROXY_PATH && retryableRpcBody) {
    return {
      timeoutMs: PUBLIC_RPC_READ_TIMEOUT_MS,
      maxAttempts: MAX_ORIGIN_READ_ATTEMPTS,
    };
  }

  return { timeoutMs: undefined, maxAttempts: 1 };
}

function withEdgeFetchTiming(response, durationMs) {
  const measuredDuration = Number.isFinite(durationMs)
    ? Math.max(0, durationMs)
    : 0;
  const timedResponse = new Response(response.body, response);
  const cloudflareCacheStatus = response.headers
    .get('CF-Cache-Status')
    ?.toUpperCase();
  const workerCacheStatus = response.headers
    .get(EDGE_CACHE_STATUS_HEADER)
    ?.toUpperCase();
  const servedFromCache =
    CACHE_SERVED_STATUSES.has(cloudflareCacheStatus) ||
    CACHE_SERVED_STATUSES.has(workerCacheStatus);

  if (servedFromCache) timedResponse.headers.delete('Server-Timing');
  timedResponse.headers.append(
    'Server-Timing',
    `${servedFromCache ? EDGE_CACHE_TIMING_METRIC : EDGE_ORIGIN_TIMING_METRIC};dur=${measuredDuration.toFixed(3)}`,
  );
  return timedResponse;
}

function hasHeader(request, name) {
  const value = request.headers.get(name);
  return value !== null && value !== '';
}

function hasSafeHistoryQuery(url) {
  for (const key of url.searchParams.keys()) {
    if (!PUBLIC_HISTORY_QUERY_KEYS.has(key)) return false;
    if (url.searchParams.getAll(key).length !== 1) return false;
  }

  const range = url.searchParams.get('range');
  const interval = url.searchParams.get('interval');
  const includeComponents = url.searchParams.get('includeComponents');

  if (range === null || interval === null) return false;
  if (includeComponents !== null && includeComponents !== 'true' && includeComponents !== 'false') {
    return false;
  }

  return PUBLIC_HISTORY_VARIANTS.has(
    `${range}:${interval}:${includeComponents === 'true' ? 'true' : 'false'}`
  );
}

function hasExactQuery(url, requiredKeys) {
  const allowedKeys = new Set(requiredKeys);
  for (const key of url.searchParams.keys()) {
    if (!allowedKeys.has(key)) return false;
    if (url.searchParams.getAll(key).length !== 1) return false;
  }

  return requiredKeys.every((key) => url.searchParams.getAll(key).length === 1);
}

function getCandleCachePolicy(url) {
  if (url.pathname === CURRENT_CANDLE_PATH) {
    if (!hasExactQuery(url, ['interval'])) return undefined;
    return CANDLE_INTERVALS.has(url.searchParams.get('interval'))
      ? CANDLE_CURRENT_CACHE_POLICY
      : undefined;
  }

  if (url.pathname !== CANDLES_PATH) return undefined;
  if (!hasExactQuery(url, ['interval', 'cursor'])) return undefined;

  const intervalText = url.searchParams.get('interval');
  const cursorText = url.searchParams.get('cursor');
  if (!CANDLE_INTERVALS.has(intervalText) || !/^[1-9]\d*$/.test(cursorText)) {
    return undefined;
  }

  const interval = Number(intervalText);
  const cursor = Number(cursorText);
  const pageSpan = interval * CANDLE_PAGE_SIZE;
  if (!Number.isSafeInteger(cursor) || cursor % pageSpan !== 0) return undefined;

  const nowSeconds = Math.floor(Date.now() / 1000);
  // Permit one additional fixed page for modest browser/backend clock skew.
  // The backend applies the same strict one-page grace bound.
  const latestAllowedCursor = Math.ceil(nowSeconds / pageSpan) * pageSpan + pageSpan;
  if (cursor > latestAllowedCursor) return undefined;

  const currentBucketStart = Math.floor(nowSeconds / interval) * interval;
  return cursor <= currentBucketStart
    ? CANDLE_CLOSED_PAGE_CACHE_POLICY
    : CANDLE_ACTIVE_PAGE_CACHE_POLICY;
}

function edgeJsonErrorResponse(status, code, message) {
  return Response.json(
    {
      error: {
        code,
        message,
      },
    },
    {
      status,
      headers: {
        'Cache-Control': 'no-store',
      },
    },
  );
}

function hasValidBackendHistoryQuery(url) {
  for (const key of url.searchParams.keys()) {
    if (!PUBLIC_HISTORY_QUERY_KEYS.has(key)) return false;
    if (url.searchParams.getAll(key).length !== 1) return false;
  }

  const range = url.searchParams.get('range');
  const interval = url.searchParams.get('interval');
  const includeComponents = url.searchParams.get('includeComponents');

  if (range === null || interval === null) return false;
  if (!PUBLIC_HISTORY_RANGES.has(range)) return false;
  if (!CANONICAL_POSITIVE_INT_PATTERN.test(interval)) return false;
  if (includeComponents !== null && includeComponents !== 'true' && includeComponents !== 'false') {
    return false;
  }
  if (includeComponents === 'true' && (range !== '24h' || interval !== '3600')) {
    return false;
  }

  return true;
}

/**
 * Reject malformed, extra-parameter, or trailing-slash queries on strict
 * public API routes at the Cloudflare edge so cache-busting floods cannot
 * bypass the edge cache and overwhelm the origin.
 */
export function validatePublicPerpsEdgeRequest(request, url = new URL(request.url)) {
  if (url.pathname.endsWith('/')) {
    return edgeJsonErrorResponse(404, 'NOT_FOUND', 'Route not found.');
  }

  // The backend routes decoded path segments. Only canonical chart paths may
  // reach it so validation, admission and caching all agree on the route.
  if (url.pathname.includes('%') || url.pathname.includes('//')) {
    let decoded;
    try {
      decoded = decodeURIComponent(url.pathname).replace(/\/+/g, '/').replace(/\/$/, '');
    } catch {
      return edgeJsonErrorResponse(400, 'INVALID_AMOUNT', 'Invalid path encoding.');
    }
    if (CHART_PATHS.has(decoded)) {
      return edgeJsonErrorResponse(404, 'NOT_FOUND', 'Route not found.');
    }
  }

  if (request.method !== 'GET' && request.method !== 'HEAD') return undefined;

  if (url.pathname === CURRENT_CANDLE_PATH) {
    if (!hasExactQuery(url, ['interval'])) {
      return edgeJsonErrorResponse(
        400,
        'INVALID_AMOUNT',
        'Invalid amount: exactly one interval query parameter is required',
      );
    }
    if (!CANDLE_INTERVALS.has(url.searchParams.get('interval'))) {
      return edgeJsonErrorResponse(
        400,
        'INVALID_AMOUNT',
        'Invalid amount: interval must be one of 60, 180, 300, 900, 1800, 3600, or 86400',
      );
    }
    return undefined;
  }

  if (url.pathname === CANDLES_PATH) {
    if (!hasExactQuery(url, ['interval', 'cursor'])) {
      return edgeJsonErrorResponse(
        400,
        'INVALID_AMOUNT',
        'Invalid amount: exactly one interval and one cursor query parameter are required',
      );
    }
    if (getCandleCachePolicy(url) === undefined) {
      return edgeJsonErrorResponse(
        400,
        'INVALID_AMOUNT',
        'Invalid amount: interval and cursor must match a bounded canonical candle page',
      );
    }
    return undefined;
  }

  if (url.pathname === PUBLIC_BASKET_HISTORY_PATH) {
    if (!hasValidBackendHistoryQuery(url)) {
      return edgeJsonErrorResponse(
        400,
        'INVALID_AMOUNT',
        'Invalid amount: invalid basket history query parameters',
      );
    }
    return undefined;
  }

  if (url.pathname === VAULT_HISTORY_PATH) {
    if (
      !hasExactQuery(url, ['range', 'interval']) ||
      !['7d', '30d'].includes(url.searchParams.get('range')) ||
      url.searchParams.get('interval') !== '3600'
    ) {
      return edgeJsonErrorResponse(
        400,
        'INVALID_AMOUNT',
        'Invalid amount: vault history is restricted to range=7d or range=30d and interval=3600',
      );
    }
    return undefined;
  }

  if (
    url.pathname === BASKET_LATEST_PATH ||
    url.pathname === MARKET_STATS_PATH ||
    url.pathname === VAULT_ACTIVITY_PATH
  ) {
    if (url.search !== '') {
      return edgeJsonErrorResponse(
        400,
        'INVALID_AMOUNT',
        'Invalid amount: this endpoint does not accept query parameters',
      );
    }
    return undefined;
  }

  return undefined;
}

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

export function hasNonReferralCookie(request) {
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

async function verifyReferralCodeActiveFrontend(code, env) {
  const origin = env.BACKEND_URL ?? env.PERPS_BACKEND_URL ?? env.SEPOLIA_BACKEND_URL;
  if (!origin) return 'unavailable';
  const lookupUrl = new URL(`/api/referrals/codes/${encodeURIComponent(code)}`, origin);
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

async function maybeHandleFrontendReferralCapture(request, url, env) {
  if (request.method !== 'GET') return null;
  if (isNonHtmlStaticAssetPath(url.pathname)) return null;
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
    return new Response(null, { status: 302, headers });
  };

  if (!candidate.normalized) {
    return makeRedirect(cleanUrl.toString());
  }

  const verification = await verifyReferralCodeActiveFrontend(candidate.normalized, env);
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

/**
 * Only anonymous, idempotent Perps market-data reads are eligible for shared
 * caching. Keeping this as an exact allowlist makes new endpoints private by
 * default, including orders, reveal payloads, users and AA operations.
 */
export function getPublicPerpsCachePolicy(request, url = new URL(request.url)) {
  if (request.method !== 'GET') return undefined;
  if (
    hasHeader(request, 'Authorization') ||
    hasNonReferralCookie(request) ||
    hasHeader(request, 'Range')
  ) return undefined;

  const policy = PUBLIC_PERPS_CACHE_POLICIES[url.pathname];
  if (!policy) return getCandleCachePolicy(url);

  if (url.pathname === '/api/perps/v1/perps/basket/history') {
    if (!hasSafeHistoryQuery(url)) return undefined;
    return url.searchParams.get('includeComponents') === 'true'
      ? policy
      : ROLLUP_COMPAT_HISTORY_CACHE_POLICY;
  }

  if (url.pathname === VAULT_HISTORY_PATH) {
    if (!hasExactQuery(url, ['range', 'interval'])) return undefined;
    return ['7d', '30d'].includes(url.searchParams.get('range')) &&
      url.searchParams.get('interval') === '3600'
      ? policy
      : undefined;
  }

  return url.search === '' ? policy : undefined;
}

export function getPublicPerpsCacheKey(url) {
  const cacheUrl = new URL(url.origin + url.pathname);

  for (const key of ['range', 'interval', 'cursor']) {
    const value = url.searchParams.get(key);
    if (value !== null) cacheUrl.searchParams.set(key, value);
  }
  if (url.searchParams.get('includeComponents') === 'true') {
    cacheUrl.searchParams.set('includeComponents', 'true');
  }

  return cacheUrl.toString();
}

function parseCandleDatasetIdentity(payload, expectedInterval) {
  const data = payload?.data;
  if (!data || typeof data !== 'object' || data.coverageComplete !== true) {
    return undefined;
  }

  const {
    intervalSeconds,
    seriesId,
    configurationHash,
    displayPriceCap,
    volumeChainId,
    volumeRouter,
    volumeCoverageStart,
    volumeCoverageEnd,
    volumeFinalizedThrough,
    volumeCoverageComplete,
    datasetGeneration,
    coverageStart,
    coverageEnd,
    finalizedThrough,
  } = data;
  const validPriceCoverage =
    Number.isSafeInteger(coverageStart) &&
    Number.isSafeInteger(coverageEnd) &&
    Number.isSafeInteger(finalizedThrough) &&
    coverageStart >= 0 &&
    coverageStart < coverageEnd &&
    finalizedThrough >= coverageStart &&
    finalizedThrough <= coverageEnd &&
    coverageStart % expectedInterval === 0 &&
    coverageEnd % expectedInterval === 0 &&
    finalizedThrough % expectedInterval === 0;
  const validVolumeCoverage = volumeCoverageComplete === true
    ? Number.isSafeInteger(volumeCoverageStart) &&
      Number.isSafeInteger(volumeCoverageEnd) &&
      Number.isSafeInteger(volumeFinalizedThrough) &&
      volumeCoverageStart >= 0 &&
      volumeCoverageStart < volumeCoverageEnd &&
      volumeFinalizedThrough >= volumeCoverageStart &&
      volumeFinalizedThrough <= volumeCoverageEnd &&
      volumeCoverageStart % expectedInterval === 0 &&
      volumeCoverageEnd % expectedInterval === 0 &&
      volumeFinalizedThrough % expectedInterval === 0
    : volumeCoverageComplete === false &&
      volumeCoverageStart === null &&
      volumeCoverageEnd === null &&
      volumeFinalizedThrough === null;
  if (
    intervalSeconds !== expectedInterval ||
    typeof seriesId !== 'string' ||
    seriesId.length === 0 ||
    seriesId.length > 256 ||
    typeof configurationHash !== 'string' ||
    !/^sha256:[0-9a-f]{64}$/.test(configurationHash) ||
    typeof displayPriceCap !== 'string' ||
    !/^[1-9]\d*$/.test(displayPriceCap) ||
    !Number.isSafeInteger(volumeChainId) ||
    volumeChainId <= 0 ||
    typeof volumeRouter !== 'string' ||
    !/^0x[0-9a-fA-F]{40}$/.test(volumeRouter) ||
    !Number.isSafeInteger(datasetGeneration) ||
    datasetGeneration <= 0 ||
    !validPriceCoverage ||
    !validVolumeCoverage
  ) {
    return undefined;
  }

  return {
    intervalSeconds,
    seriesId,
    configurationHash,
    displayPriceCap,
    volumeChainId,
    volumeRouter: volumeRouter.toLowerCase(),
    volumeCoverageStart,
    volumeCoverageEnd,
    volumeFinalizedThrough,
    volumeCoverageComplete,
    datasetGeneration,
    coverageStart,
    coverageEnd,
    finalizedThrough,
  };
}

function getCandlePageState(identity, cursor, pricePageState) {
  if (pricePageState === 'active') return 'active';

  // A page wholly before the published price boundary stays empty under this
  // boundary. Include it in the key so an earlier extension cannot reuse it.
  if (cursor <= identity.coverageStart) {
    return `closed-before-price-${identity.coverageStart}`;
  }
  // A terminal or only-partly-finalized price page can gain ordinary live rows
  // without a generation bump (for example after a weekend). It must retain
  // the live TTL until price is finalized through the full page.
  if (
    cursor > identity.coverageEnd ||
    cursor > identity.finalizedThrough
  ) return 'active';

  if (!identity.volumeCoverageComplete) return 'active';

  if (cursor <= identity.volumeCoverageStart) {
    // Include the boundary so a future backwards extension cannot reuse the
    // formerly-null page under the same internal key.
    return `closed-before-volume-${identity.coverageStart}-${identity.volumeCoverageStart}`;
  }
  if (
    cursor <= identity.volumeCoverageEnd &&
    cursor <= identity.volumeFinalizedThrough
  ) {
    // Rows before the current-router boundary are permanently nullable under
    // this key; every row at/after it is now volume-finalized.
    return `closed-volume-finalized-${identity.coverageStart}-${identity.volumeCoverageStart}`;
  }
  return 'active';
}

function candleDatasetIdentitiesEqual(left, right) {
  return (
    left.intervalSeconds === right.intervalSeconds &&
    left.seriesId === right.seriesId &&
    left.configurationHash === right.configurationHash &&
    left.displayPriceCap === right.displayPriceCap &&
    left.volumeChainId === right.volumeChainId &&
    left.volumeRouter === right.volumeRouter &&
    left.datasetGeneration === right.datasetGeneration
  );
}

function getCandleVariantCacheKey(url, identity, pageState) {
  const cacheUrl = new URL(getPublicPerpsCacheKey(url));
  // These parameters exist only on the Worker's internal Cache API key. The
  // browser and backend continue to use the stable public query contract.
  cacheUrl.searchParams.set('__plether_page_state', pageState);
  cacheUrl.searchParams.set('__plether_series', identity.seriesId);
  cacheUrl.searchParams.set('__plether_configuration', identity.configurationHash);
  cacheUrl.searchParams.set('__plether_display_cap', identity.displayPriceCap);
  cacheUrl.searchParams.set('__plether_volume_chain', String(identity.volumeChainId));
  cacheUrl.searchParams.set('__plether_volume_router', identity.volumeRouter);
  cacheUrl.searchParams.set('__plether_generation', String(identity.datasetGeneration));
  return cacheUrl.toString();
}

async function probeCandleDatasetIdentity(variant) {
  try {
    const response = await variant.fetchIdentity();
    // Only the admitted current handler stamps its validation clock. A
    // coverage failure there can leave history usable. Admission failures
    // have no stamp, and database overload carries explicit retry guidance.
    const currentValidationFailed = response.status === 503 &&
      /^\d+$/.test(response.headers.get('X-Plether-Candle-Validated-At') ?? '') &&
      !response.headers.has('Retry-After');
    if (response.status === 429 || (response.status === 503 && !currentValidationFailed)) {
      return noStoreResponse(response);
    }
    if (
      response.status !== 200 ||
      !response.headers.get('Content-Type')?.toLowerCase().includes('application/json')
    ) {
      await response.body?.cancel().catch(() => undefined);
      return undefined;
    }

    const payload = await readJsonWithTimeout(response, CANDLE_PROBE_TIMEOUT_MS);
    return parseCandleDatasetIdentity(payload, variant.intervalSeconds);
  } catch {
    return undefined;
  }
}

async function responseMatchesCandleDatasetIdentity(
  response,
  identity,
  expectedPageState,
  cursor,
  pricePageState,
) {
  try {
    const payload = await response.clone().json();
    const responseIdentity = parseCandleDatasetIdentity(
      payload,
      identity.intervalSeconds,
    );
    return responseIdentity !== undefined &&
      candleDatasetIdentitiesEqual(responseIdentity, identity) &&
      getCandlePageState(responseIdentity, cursor, pricePageState) === expectedPageState;
  } catch {
    return false;
  }
}

function responseCanBePubliclyCached(response) {
  const cacheControl = response.headers.get('Cache-Control') ?? '';
  const contentType = response.headers.get('Content-Type') ?? '';
  const vary = response.headers.get('Vary') ?? '';

  return (
    response.status === 200 &&
    contentType.toLowerCase().includes('application/json') &&
    !response.headers.has('Set-Cookie') &&
    !/(?:^|,)\s*(?:private|no-store|no-cache)\b/i.test(cacheControl) &&
    (vary === '' || /^accept-encoding$/i.test(vary.trim()))
  );
}

function clientCacheResponse(response, policy, status) {
  const headers = new Headers(response.headers);
  headers.set(
    'Cache-Control',
    `public, max-age=0, s-maxage=${policy.freshSeconds}, stale-while-revalidate=${policy.staleWhileRevalidateSeconds}`
  );
  headers.set(EDGE_CACHE_STATUS_HEADER, status);
  headers.delete(EDGE_CACHE_STORED_AT_HEADER);

  return new Response(response.body, {
    status: response.status,
    statusText: response.statusText,
    headers,
  });
}

function storedCacheResponse(response, policy) {
  const headers = new Headers(response.headers);
  const storageSeconds = policy.freshSeconds + policy.staleWhileRevalidateSeconds;
  headers.set('Cache-Control', `public, max-age=0, s-maxage=${storageSeconds}`);
  headers.set(EDGE_CACHE_STORED_AT_HEADER, String(Date.now()));

  return new Response(response.body, {
    status: response.status,
    statusText: response.statusText,
    headers,
  });
}

function noStoreResponse(response) {
  const headers = new Headers(response.headers);
  headers.set('Cache-Control', 'no-store');
  headers.delete(EDGE_CACHE_STATUS_HEADER);
  headers.delete(EDGE_CACHE_STORED_AT_HEADER);
  return new Response(response.body, {
    status: response.status,
    statusText: response.statusText,
    headers,
  });
}

function runInBackground(context, promise) {
  const guardedPromise = promise.catch(() => undefined);
  if (context?.waitUntil) {
    context.waitUntil(guardedPromise);
  } else {
    void guardedPromise;
  }
}

async function refreshStoredPublicResponse(
  fetchBackend,
  cache,
  cacheKey,
  policy,
  responseMatchesVariant,
) {
  const response = await fetchBackend();
  const matchesVariant = responseMatchesVariant === undefined ||
    await responseMatchesVariant(response);
  if (!responseCanBePubliclyCached(response) || !matchesVariant) {
    await response.body?.cancel().catch(() => undefined);
    return;
  }

  await cache
    .put(cacheKey, storedCacheResponse(response, policy))
    .catch(() => undefined);
}

async function fetchPublicResponse(
  request,
  url,
  policy,
  fetchBackend,
  context,
  candleVariant,
) {
  const cache = globalThis.caches?.default;
  let effectivePolicy = policy;
  const fetchUncachedCandlePage = async () => noStoreResponse(
    await (candleVariant?.fetchUncachedPage ?? fetchBackend)(),
  );
  if (!cache) return fetchBackend();

  const requestCacheControl = request.headers.get('Cache-Control') ?? '';
  let cacheKeyUrl = getPublicPerpsCacheKey(url);
  let responseMatchesVariant;
  if (candleVariant !== undefined) {
    // Never consult a historical-page cache entry until the origin has supplied
    // the authoritative identity for this exact interval. A failed or malformed
    // probe can fall back to an uncached page unless the origin is busy. Candle rewrites,
    // generation changes, and coverage-watermark publications commit
    // atomically at the origin, so this probe is the request's state
    // linearization point; a later commit belongs to the next request.
    const identity = await probeCandleDatasetIdentity(candleVariant);
    if (identity instanceof Response) return identity;
    if (identity === undefined) return fetchUncachedCandlePage();
    const pageState = getCandlePageState(
      identity,
      candleVariant.cursor,
      candleVariant.pricePageState,
    );
    effectivePolicy = pageState === 'active'
      ? CANDLE_ACTIVE_PAGE_CACHE_POLICY
      : CANDLE_CLOSED_PAGE_CACHE_POLICY;
    cacheKeyUrl = getCandleVariantCacheKey(
      url,
      identity,
      pageState,
    );
    responseMatchesVariant = (response) =>
      responseMatchesCandleDatasetIdentity(
        response,
        identity,
        pageState,
        candleVariant.cursor,
        candleVariant.pricePageState,
      );
  }
  if (url.pathname === CURRENT_CANDLE_PATH && /\bno-store\b/i.test(requestCacheControl)) {
    return candleVariant === undefined
      ? fetchBackend()
      : fetchUncachedCandlePage();
  }
  const cacheKey = new Request(cacheKeyUrl, { method: 'GET' });
  const cached = await cache.match(cacheKey);

  if (cached) {
    const storedAt = Number(cached.headers.get(EDGE_CACHE_STORED_AT_HEADER));
    if (Number.isFinite(storedAt) && storedAt > 0) {
      const ageSeconds = Math.max(0, Date.now() - storedAt) / 1000;
      if (ageSeconds <= effectivePolicy.freshSeconds) {
        return clientCacheResponse(cached, effectivePolicy, 'HIT');
      }

      const maximumReusableAgeSeconds =
        effectivePolicy.freshSeconds + effectivePolicy.staleWhileRevalidateSeconds;
      if (ageSeconds <= maximumReusableAgeSeconds) {
        runInBackground(
          context,
          refreshStoredPublicResponse(
            () => fetchBackend({ background: true }),
            cache,
            cacheKey,
            effectivePolicy,
            responseMatchesVariant,
          )
        );
        return clientCacheResponse(cached, effectivePolicy, 'STALE');
      }
    }
  }

  // Keep every origin fetch and Response within the request that created it.
  // Cloudflare Workers cannot share live I/O objects across request contexts;
  // the Cache API is the safe cross-request reuse boundary.
  const response = await fetchBackend();
  const matchesVariant = responseMatchesVariant === undefined ||
    await responseMatchesVariant(response);
  const cacheable = responseCanBePubliclyCached(response) && matchesVariant;
  if (cacheable) {
    runInBackground(
      context,
      cache
        .put(cacheKey, storedCacheResponse(response.clone(), effectivePolicy))
        .catch(() => undefined),
    );
    return clientCacheResponse(response, effectivePolicy, 'MISS');
  }
  return responseMatchesVariant !== undefined && !matchesVariant
    ? noStoreResponse(response)
    : response;
}

const BRIDGE_DESTINATION_CHAIN_ID = 42161;
const BRIDGE_DESTINATION_TOKEN = '0x004B506865409877C9fA29bfb1ebA929984B9bbC';
const BRIDGE_DESTINATION_TOKEN_LOWER = BRIDGE_DESTINATION_TOKEN.toLowerCase();
const BRIDGE_MARGIN_CLEARINGHOUSE = '0x009Be4f9b826d0eF4D19975FB6c40b8b5A39AEF8';
const BRIDGE_MARGIN_CLEARINGHOUSE_LOWER = BRIDGE_MARGIN_CLEARINGHOUSE.toLowerCase();
// Function selector for BridgeDepositAdapter.deposit(address beneficiary, uint256 minAmount).
const BRIDGE_DEPOSIT_ADAPTER_SELECTOR = '0x47e7ef24';
const BRIDGE_DEPOSIT_ADAPTER_GAS_LIMIT = '250000';
const BRIDGE_ADAPTER_MIN_FLOOR_THRESHOLD_USDG = 10_000_000n; // 10 USDG
const BRIDGE_ADAPTER_MIN_FLOOR_BPS = 9_700n; // 97% floor (covers 2% max impact + 0.5% max slippage + buffer)
const RELAY_DEFAULT_API_BASE_URL = 'https://api.relay.link';
const RELAY_SOLANA_CHAIN_ID = 792703809;
const RELAY_TRON_CHAIN_ID = 728126428;
const RELAY_DEPOSIT_ADDRESS_TIMEOUT_MS = 10_000;
const RELAY_DEPOSIT_ADDRESS_MAX_BODY_BYTES = 4_096;
const RELAY_STATUS_TIMEOUT_MS = 6_000;
const RELAY_DEFAULT_SLIPPAGE_BPS = 50;
const RELAY_MAX_SLIPPAGE_BPS = 100;
const RELAY_SOLANA_ADDRESS_PATTERN = /^[1-9A-HJ-NP-Za-km-z]{32,44}$/;
const RELAY_TRON_ADDRESS_PATTERN = /^T[1-9A-HJ-NP-Za-km-z]{33}$/;
const RELAY_REQUEST_ID_PATTERN = /^0x[0-9a-fA-F]{64}$|^[a-zA-Z0-9_-]{8,128}$/;
const RELAY_SOLANA_TX_HASH_PATTERN = /^[1-9A-HJ-NP-Za-km-z]{64,90}$/;
const RELAY_TRON_TX_HASH_PATTERN = /^[0-9a-fA-F]{64}$/;
const BASE58_ALPHABET = '123456789ABCDEFGHJKLMNPQRSTUVWXYZabcdefghijkmnopqrstuvwxyz';
const BASE58_LOOKUP = new Map([...BASE58_ALPHABET].map((ch, idx) => [ch, BigInt(idx)]));
const SHA256_K = new Uint32Array([
  0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5,
  0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174,
  0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da,
  0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7, 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967,
  0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13, 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85,
  0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3, 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070,
  0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3,
  0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2,
]);

function sha256Bytes(data) {
  const bitLen = data.length * 8;
  const paddedLen = Math.ceil((data.length + 9) / 64) * 64;
  const padded = new Uint8Array(paddedLen);
  padded.set(data);
  padded[data.length] = 0x80;
  const view = new DataView(padded.buffer);
  view.setUint32(paddedLen - 8, Math.floor(bitLen / 0x100000000), false);
  view.setUint32(paddedLen - 4, bitLen >>> 0, false);

  let h0 = 0x6a09e667;
  let h1 = 0xbb67ae85;
  let h2 = 0x3c6ef372;
  let h3 = 0xa54ff53a;
  let h4 = 0x510e527f;
  let h5 = 0x9b05688c;
  let h6 = 0x1f83d9ab;
  let h7 = 0x5be0cd19;
  const w = new Uint32Array(64);

  for (let offset = 0; offset < paddedLen; offset += 64) {
    for (let i = 0; i < 16; i += 1) {
      w[i] = view.getUint32(offset + i * 4, false);
    }
    for (let i = 16; i < 64; i += 1) {
      const s0 = ((w[i - 15] >>> 7) | (w[i - 15] << 25)) ^ ((w[i - 15] >>> 18) | (w[i - 15] << 14)) ^ (w[i - 15] >>> 3);
      const s1 = ((w[i - 2] >>> 17) | (w[i - 2] << 15)) ^ ((w[i - 2] >>> 19) | (w[i - 2] << 13)) ^ (w[i - 2] >>> 10);
      w[i] = (w[i - 16] + s0 + w[i - 7] + s1) >>> 0;
    }
    let a = h0;
    let b = h1;
    let c = h2;
    let d = h3;
    let e = h4;
    let f = h5;
    let g = h6;
    let h = h7;
    for (let i = 0; i < 64; i += 1) {
      const S1 = ((e >>> 6) | (e << 26)) ^ ((e >>> 11) | (e << 21)) ^ ((e >>> 25) | (e << 7));
      const ch = (e & f) ^ (~e & g);
      const temp1 = (h + S1 + ch + SHA256_K[i] + w[i]) >>> 0;
      const S0 = ((a >>> 2) | (a << 30)) ^ ((a >>> 13) | (a << 19)) ^ ((a >>> 22) | (a << 10));
      const maj = (a & b) ^ (a & c) ^ (b & c);
      const temp2 = (S0 + maj) >>> 0;
      h = g;
      g = f;
      f = e;
      e = (d + temp1) >>> 0;
      d = c;
      c = b;
      b = a;
      a = (temp1 + temp2) >>> 0;
    }
    h0 = (h0 + a) >>> 0;
    h1 = (h1 + b) >>> 0;
    h2 = (h2 + c) >>> 0;
    h3 = (h3 + d) >>> 0;
    h4 = (h4 + e) >>> 0;
    h5 = (h5 + f) >>> 0;
    h6 = (h6 + g) >>> 0;
    h7 = (h7 + h) >>> 0;
  }

  const out = new Uint8Array(32);
  const outView = new DataView(out.buffer);
  outView.setUint32(0, h0, false);
  outView.setUint32(4, h1, false);
  outView.setUint32(8, h2, false);
  outView.setUint32(12, h3, false);
  outView.setUint32(16, h4, false);
  outView.setUint32(20, h5, false);
  outView.setUint32(24, h6, false);
  outView.setUint32(28, h7, false);
  return out;
}

function decodeBase58Bytes(input) {
  if (typeof input !== 'string' || input.length === 0) return null;
  let value = 0n;
  for (let i = 0; i < input.length; i += 1) {
    const digit = BASE58_LOOKUP.get(input[i]);
    if (digit === undefined) return null;
    value = value * 58n + digit;
  }
  const bytes = [];
  while (value > 0n) {
    bytes.push(Number(value & 0xffn));
    value >>= 8n;
  }
  bytes.reverse();
  let leadingZeros = 0;
  while (leadingZeros < input.length && input[leadingZeros] === '1') {
    leadingZeros += 1;
  }
  const result = new Uint8Array(leadingZeros + bytes.length);
  result.set(bytes, leadingZeros);
  return result;
}

function isValidSolanaAddressChecksum(address) {
  if (typeof address !== 'string' || !RELAY_SOLANA_ADDRESS_PATTERN.test(address)) return false;
  const decoded = decodeBase58Bytes(address);
  return decoded !== null && decoded.length === 32;
}

function isValidTronAddressChecksum(address) {
  if (typeof address !== 'string' || !RELAY_TRON_ADDRESS_PATTERN.test(address)) return false;
  const decoded = decodeBase58Bytes(address);
  if (!decoded || decoded.length !== 25 || decoded[0] !== 0x41) return false;
  const payload = decoded.subarray(0, 21);
  const checksum = sha256Bytes(sha256Bytes(payload));
  return (
    checksum[0] === decoded[21] &&
    checksum[1] === decoded[22] &&
    checksum[2] === decoded[23] &&
    checksum[3] === decoded[24]
  );
}

function isValidRelayOriginTxHash(value) {
  return typeof value === 'string' && (
    BRIDGE_TX_HASH_PATTERN.test(value) ||
    RELAY_TRON_TX_HASH_PATTERN.test(value) ||
    RELAY_SOLANA_TX_HASH_PATTERN.test(value)
  );
}

// Canonical LI.FI contracts verified against https://li.quest/v1/chains and lifinance/contracts.
const LIFI_CANONICAL_DIAMOND = '0x1231deb6f5749ef6ce6943a275a1d3e7486f4eae';
const LIFI_INK_DIAMOND = '0x864b314d4c5a0399368609581d3e8933a63b9232';
const LIFI_LINEA_DIAMOND = '0xde1e598b81620773454588b85d6b5d4eec32573e';
const LIFI_ARBITRUM_EXECUTOR = '0x2dfadab8266483bed9fd9a292ce56596a2d1378d';
const LIFI_ARBITRUM_ERC20_PROXY = '0x5741a7ffe7c39ca175546a54985fa79211290b51';

const BRIDGE_ALLOWED_TX_TARGETS_BY_CHAIN = {
  42161: new Set([LIFI_CANONICAL_DIAMOND, LIFI_ARBITRUM_EXECUTOR]),
  1: new Set([LIFI_CANONICAL_DIAMOND]),
  8453: new Set([LIFI_CANONICAL_DIAMOND]),
  10: new Set([LIFI_CANONICAL_DIAMOND]),
  137: new Set([LIFI_CANONICAL_DIAMOND]),
  56: new Set([LIFI_CANONICAL_DIAMOND]),
  43114: new Set([LIFI_CANONICAL_DIAMOND]),
  57073: new Set([LIFI_INK_DIAMOND]),
  59144: new Set([LIFI_LINEA_DIAMOND]),
};

const BRIDGE_ALLOWED_APPROVAL_SPENDERS_BY_CHAIN = {
  42161: new Set([LIFI_CANONICAL_DIAMOND, LIFI_ARBITRUM_ERC20_PROXY]),
  1: new Set([LIFI_CANONICAL_DIAMOND]),
  8453: new Set([LIFI_CANONICAL_DIAMOND]),
  10: new Set([LIFI_CANONICAL_DIAMOND]),
  137: new Set([LIFI_CANONICAL_DIAMOND]),
  56: new Set([LIFI_CANONICAL_DIAMOND]),
  43114: new Set([LIFI_CANONICAL_DIAMOND]),
  57073: new Set([LIFI_INK_DIAMOND]),
  59144: new Set([LIFI_LINEA_DIAMOND]),
};

// Maximum native msg.value allowed for bridge messaging fees (0 on Arbitrum same-chain swaps).
const BRIDGE_MAX_NATIVE_VALUE_WEI_BY_CHAIN = {
  42161: 0n,
  1: 50_000_000_000_000_000n,      // 0.05 ETH
  8453: 50_000_000_000_000_000n,   // 0.05 ETH
  10: 50_000_000_000_000_000n,     // 0.05 ETH
  57073: 50_000_000_000_000_000n,  // 0.05 ETH
  59144: 50_000_000_000_000_000n,  // 0.05 ETH
  56: 100_000_000_000_000_000n,    // 0.10 BNB
  43114: 2_000_000_000_000_000_000n, // 2 AVAX
  137: 50_000_000_000_000_000_000n,  // 50 POL
};

const BRIDGE_RPC_ALLOWED_METHODS = new Set([
  'eth_chainId',
  'eth_blockNumber',
  'eth_call',
  'eth_getBalance',
  'eth_gasPrice',
  'eth_estimateGas',
  'eth_feeHistory',
  'eth_maxPriorityFeePerGas',
  'eth_getTransactionReceipt',
  'eth_getTransactionByHash',
  'eth_getCode',
]);
const RELAY_NON_EVM_TOKENS = {
  [RELAY_SOLANA_CHAIN_ID]: new Map([
    ['EPjFWdd5AufqSSqeM2qN1xzybapC8G4wEGGkZwyTDt1v', { symbol: 'USDC', decimals: 6 }],
    ['Es9vMFrzaCERmJfrF4H2FYD4KCoNkY11McCe8BenwNYB', { symbol: 'USDT', decimals: 6 }],
  ]),
  [RELAY_TRON_CHAIN_ID]: new Map([
    ['TR7NHqjeKQxGTCi8q8ZY4pL8otSzgjLj6t', { symbol: 'USDT', decimals: 6 }],
  ]),
};
const RELAY_EVM_TOKEN_DECIMALS = {
  56: 18, // BNB Smart Chain USDC/USDT are 18 decimals
};
const RELAY_EVM_18DEC_TOKENS = new Set([
  '0xda10009cbd5d07dd0cecc66161fc93d7c9000da1', // DAI (Arb/OP)
  '0x5d3a1ff2b6bab83b63cd9ad0787074081a52ef34', // USDe (Arb/Base)
  '0x6491c05a82219b8d1479057361ff1654749b876b', // USDS (Arb)
  '0x6b175474e89094c44da98b954eedeac495271d0f', // DAI (Eth)
  '0x4c9edd5852cd905f086c759e8383e09bff1e68b3', // USDe (Eth)
  '0xdc035d45d973e3ec169d2276ddab16f1e407384f', // USDS (Eth)
  '0x50c5725949a6f0c72e6c4a641f24049a917db0cb', // DAI (Base)
  '0x820c137fa70c8691f0e44dc420a5e53c168921dc', // USDS (Base)
  '0x8f3cf7ad23cd3cadbd9735aff958023239c6a063', // DAI (Polygon)
]);
const BRIDGE_ALLOWED_ORIGIN_CHAIN_IDS = [
  42161, // Arbitrum One (same-chain swaps to USDG)
  1,     // Ethereum
  8453,  // Base
  10,    // OP Mainnet
  137,   // Polygon
  56,    // BNB Smart Chain
  43114, // Avalanche C-Chain
  57073, // Ink
  59144, // Linea
];
const BRIDGE_ALLOWED_ORIGIN_CHAIN_SET = new Set(BRIDGE_ALLOWED_ORIGIN_CHAIN_IDS);
const RELAY_ALLOWED_ORIGIN_CHAIN_IDS = [
  ...BRIDGE_ALLOWED_ORIGIN_CHAIN_IDS,
  RELAY_SOLANA_CHAIN_ID,
  RELAY_TRON_CHAIN_ID,
];
const RELAY_ALLOWED_ORIGIN_CHAIN_SET = new Set(RELAY_ALLOWED_ORIGIN_CHAIN_IDS);
const BRIDGE_RPC_CHAIN_SET = new Set(
  BRIDGE_ALLOWED_ORIGIN_CHAIN_IDS.filter((chainId) => chainId !== BRIDGE_DESTINATION_CHAIN_ID),
);
const BRIDGE_ALLOWED_ORIGIN_TOKENS = {
  42161: new Set([
    '0xaf88d065e77c8cc2239327c5edb3a432268e5831', // USDC
    '0xfd086bc7cd5c481dcc9c85ebe478a1c0b69fcbb9', // USDT
    '0xda10009cbd5d07dd0cecc66161fc93d7c9000da1', // DAI
    '0x5d3a1ff2b6bab83b63cd9ad0787074081a52ef34', // USDe
    '0x6491c05a82219b8d1479057361ff1654749b876b', // USDS
  ]),
  1: new Set([
    '0xe343167631d89b6ffc58b88d6b7fb0228795491d', // USDG
    '0xa0b86991c6218b36c1d19d4a2e9eb0ce3606eb48', // USDC
    '0xdac17f958d2ee523a2206206994597c13d831ec7', // USDT
    '0x6b175474e89094c44da98b954eedeac495271d0f', // DAI
    '0x4c9edd5852cd905f086c759e8383e09bff1e68b3', // USDe
    '0xdc035d45d973e3ec169d2276ddab16f1e407384f', // USDS
  ]),
  8453: new Set([
    '0x833589fcd6edb6e08f4c7c32d4f71b54bda02913', // USDC
    '0x50c5725949a6f0c72e6c4a641f24049a917db0cb', // DAI
    '0x5d3a1ff2b6bab83b63cd9ad0787074081a52ef34', // USDe
    '0x820c137fa70c8691f0e44dc420a5e53c168921dc', // USDS
  ]),
  10: new Set([
    '0x0b2c639c533813f4aa9d7837caf62653d097ff85', // USDC
    '0x94b008aa00579c1307b0ef2c499ad98a8ce58e58', // USDT
    '0x01bff41798a0bcf287b996046ca68b395dbc1071', // USDT0
    '0xda10009cbd5d07dd0cecc66161fc93d7c9000da1', // DAI
  ]),
  137: new Set([
    '0x3c499c542cef5e3811e1192ce70d8cc03d5c3359', // USDC
    '0xc2132d05d31c914a87c6611c10748aeb04b58e8f', // USDT
    '0x8f3cf7ad23cd3cadbd9735aff958023239c6a063', // DAI
  ]),
  56: new Set([
    '0x8ac76a51cc950d9822d68b83fe1ad97b32cd580d', // USDC
    '0x55d398326f99059ff775485246999027b3197955', // USDT
  ]),
  43114: new Set([
    '0xb97ef9ef8734c71904d8002f8b6bc66dd9c48a6e', // USDC
    '0x9702230a8ea53601f5cd2dc00fdbc13d4df4a8c7', // USDT
  ]),
  57073: new Set([
    '0xe343167631d89b6ffc58b88d6b7fb0228795491d', // USDG
    '0x2d270e6886d130d724215a266106e6832161eaed', // USDC
    '0xf1815bd50389c46847f0bda824ec8da914045d14', // USDC.e
    '0x0200c29006150606b650577bbe7b6248f58470c1', // USDT0
  ]),
  59144: new Set([
    '0x176211869ca2b568f2a7d4ee941e073a821ee1ff', // USDC
    '0xa21943925853d9a85c65a666dd958e7a6e745e12', // USDT
  ]),
};
const BRIDGE_DEFAULT_SLIPPAGE_BPS = 25;
const BRIDGE_MIN_SLIPPAGE_BPS = 5;
const BRIDGE_MAX_SLIPPAGE_BPS = 50;
const BRIDGE_PRICE_IMPACT_WARNING_BPS = 30;
const BRIDGE_PRICE_IMPACT_CONFIRM_BPS = 100;
const BRIDGE_PRICE_IMPACT_BLOCK_BPS = 200;
const BRIDGE_QUOTE_TTL_MS = 30_000;
const BRIDGE_LIFI_INTEGRATOR = 'plether';
const BRIDGE_DEFAULT_LIFI_BASE_URL = 'https://li.quest/v1';
const BRIDGE_QUOTE_TIMEOUT_MS = 10_000;
const BRIDGE_STATUS_TIMEOUT_MS = 6_000;
const BRIDGE_RPC_TIMEOUT_MS = 5_000;
const BRIDGE_RPC_MAX_BATCH_SIZE = 16;
const BRIDGE_ADDRESS_PATTERN = /^0x[0-9a-fA-F]{40}$/;
const BRIDGE_ZERO_ADDRESS = '0x0000000000000000000000000000000000000000';
const BRIDGE_TX_HASH_PATTERN = /^0x[0-9a-fA-F]{64}$/;
const BRIDGE_POSITIVE_AMOUNT_PATTERN = /^[1-9]\d{0,38}$/;
const BRIDGE_NON_NEGATIVE_INT_PATTERN = /^\d{1,39}$/;
const BRIDGE_HEX_VALUE_PATTERN = /^0x[0-9a-fA-F]+$/;
const BRIDGE_TOOL_NAME_PATTERN = /^[a-zA-Z0-9_-]{1,48}$/;
const BRIDGE_RPC_PATH_PATTERN = /^\/api\/bridge\/v1\/rpc\/([1-9]\d*)$/;

function isNonZeroBridgeAddress(value) {
  return typeof value === 'string'
    && BRIDGE_ADDRESS_PATTERN.test(value)
    && value.toLowerCase() !== BRIDGE_ZERO_ADDRESS;
}

function getConfiguredBridgeDepositAdapter(env) {
  const raw = typeof env?.BRIDGE_DEPOSIT_ADAPTER_ADDRESS === 'string'
    ? env.BRIDGE_DEPOSIT_ADAPTER_ADDRESS.trim()
    : '';
  if (!isNonZeroBridgeAddress(raw)) return null;
  const lower = raw.toLowerCase();
  if (lower === BRIDGE_DESTINATION_TOKEN_LOWER || lower === BRIDGE_MARGIN_CLEARINGHOUSE_LOWER) {
    return null;
  }
  return raw;
}

function encodeBridgeAdapterDepositCallData(beneficiary, minAmount = '1') {
  const beneficiaryWord = beneficiary.slice(2).toLowerCase().padStart(64, '0');
  const minAmountWord = BigInt(minAmount).toString(16).padStart(64, '0');
  return `${BRIDGE_DEPOSIT_ADAPTER_SELECTOR}${beneficiaryWord}${minAmountWord}`;
}

function computeAdapterMinUsdgFloor(fromChainId, fromToken, fromAmount) {
  const decimals = RELAY_EVM_TOKEN_DECIMALS[fromChainId]
    ?? (RELAY_EVM_18DEC_TOKENS.has(fromToken.toLowerCase()) ? 18 : 6);
  const normalizedUsdg = (BigInt(fromAmount) * 1_000_000n) / (10n ** BigInt(decimals));
  if (normalizedUsdg < BRIDGE_ADAPTER_MIN_FLOOR_THRESHOLD_USDG) return '1';
  const floor = (normalizedUsdg * BRIDGE_ADAPTER_MIN_FLOOR_BPS) / 10_000n;
  return floor > 0n ? floor.toString() : '1';
}

function validateBridgePostOrigin(request, url) {
  const originHeader = request.headers.get('Origin');
  if (originHeader !== null && originHeader.trim().length > 0) {
    try {
      if (new URL(originHeader).origin !== url.origin) {
        return edgeJsonErrorResponse(403, 'FORBIDDEN_ORIGIN', 'Cross-origin requests are not allowed.');
      }
    } catch {
      return edgeJsonErrorResponse(403, 'FORBIDDEN_ORIGIN', 'Invalid request origin.');
    }
  }
  const secFetchSite = request.headers.get('Sec-Fetch-Site')?.trim().toLowerCase();
  if (secFetchSite && secFetchSite !== 'same-origin' && secFetchSite !== 'none') {
    return edgeJsonErrorResponse(403, 'FORBIDDEN_ORIGIN', 'Cross-site requests are not allowed.');
  }
  return undefined;
}

function getRelayApiKey(env) {
  return typeof env?.RELAY_API_KEY === 'string' && env.RELAY_API_KEY.trim().length > 0
    ? env.RELAY_API_KEY.trim()
    : null;
}

function isRelayDepositAddressEnabled(env) {
  return (
    env?.BRIDGE_DEPOSIT_ENABLED === 'true' &&
    env?.BRIDGE_DEPOSIT_ADDRESS_ENABLED !== 'false' &&
    getRelayApiKey(env) !== null
  );
}

function isValidRelayOriginAddress(chainId, address) {
  if (typeof address !== 'string') return false;
  if (chainId === RELAY_SOLANA_CHAIN_ID) return isValidSolanaAddressChecksum(address);
  if (chainId === RELAY_TRON_CHAIN_ID) return isValidTronAddressChecksum(address);
  return isNonZeroBridgeAddress(address);
}

function isValidAnyDepositAddress(address) {
  if (typeof address !== 'string') return false;
  return (
    isNonZeroBridgeAddress(address) ||
    isValidSolanaAddressChecksum(address) ||
    isValidTronAddressChecksum(address)
  );
}

function getRelayOriginTokenInfo(chainId, token) {
  if (typeof token !== 'string') return null;
  if (chainId === RELAY_SOLANA_CHAIN_ID || chainId === RELAY_TRON_CHAIN_ID) {
    const info = RELAY_NON_EVM_TOKENS[chainId]?.get(token);
    return info ? { address: token, decimals: info.decimals } : null;
  }
  if (!isNonZeroBridgeAddress(token)) return null;
  const lower = token.toLowerCase();
  if (!BRIDGE_ALLOWED_ORIGIN_TOKENS[chainId]?.has(lower)) return null;
  const decimals = RELAY_EVM_TOKEN_DECIMALS[chainId]
    ?? (RELAY_EVM_18DEC_TOKENS.has(lower) ? 18 : 6);
  return { address: token, decimals };
}

function relayUpstreamHeaders(apiKey, includeContentType = false) {
  return {
    Accept: 'application/json',
    'x-api-key': apiKey,
    ...(includeContentType ? { 'Content-Type': 'application/json' } : {}),
  };
}

function normalizeRelayDepositAddressResponse(raw, expected) {
  if (!raw || typeof raw !== 'object' || Array.isArray(raw)) return null;
  const step0 = Array.isArray(raw.steps) ? raw.steps[0] : null;
  const requestId = typeof raw.requestId === 'string' && raw.requestId.trim().length > 0
    ? raw.requestId.trim()
    : typeof step0?.requestId === 'string' && step0.requestId.trim().length > 0
      ? step0.requestId.trim()
      : null;
  if (!requestId) return null;

  const rawDepositAddress = step0?.depositAddress;
  const depositAddress = typeof rawDepositAddress === 'string'
    ? rawDepositAddress.trim()
    : typeof rawDepositAddress?.address === 'string'
      ? rawDepositAddress.address.trim()
      : null;
  if (!depositAddress || !isValidRelayOriginAddress(expected.originChainId, depositAddress)) {
    return null;
  }
  const depositAddressType = rawDepositAddress?.type === 'strict' ? 'strict' : 'open';
  const depositAddressId = typeof step0?.depositAddressId === 'string' && step0.depositAddressId.trim().length > 0
    ? step0.depositAddressId.trim()
    : undefined;

  const details = raw.details;
  if (!details || typeof details !== 'object') return null;
  const actualRecipient = details.recipient ?? raw.protocol?.v2?.orderData?.output?.payments?.[0]?.recipient;
  if (!isNonZeroBridgeAddress(actualRecipient) || actualRecipient.toLowerCase() !== expected.recipient.toLowerCase()) {
    return null;
  }
  const outCurrencyAddr = details.currencyOut?.currency?.address ?? raw.protocol?.v2?.orderData?.output?.payments?.[0]?.currency;
  if (!isNonZeroBridgeAddress(outCurrencyAddr) || outCurrencyAddr.toLowerCase() !== BRIDGE_DESTINATION_TOKEN_LOWER) {
    return null;
  }
  const outChainId = details.currencyOut?.currency?.chainId;
  if (outChainId !== undefined && outChainId !== BRIDGE_DESTINATION_CHAIN_ID) {
    return null;
  }
  const inChainId = details.currencyIn?.currency?.chainId;
  if (inChainId !== undefined && inChainId !== expected.originChainId) {
    return null;
  }
  const inCurrencyAddr = details.currencyIn?.currency?.address;
  if (typeof inCurrencyAddr === 'string' && inCurrencyAddr.trim().length > 0) {
    const isNonEvm = expected.originChainId === RELAY_SOLANA_CHAIN_ID || expected.originChainId === RELAY_TRON_CHAIN_ID;
    const matchedOriginToken = isNonEvm
      ? inCurrencyAddr.trim() === expected.originToken
      : inCurrencyAddr.trim().toLowerCase() === expected.originToken.toLowerCase();
    if (!matchedOriginToken) return null;
  }
  const echoedRefundTo = details.refundTo ?? raw.protocol?.v2?.orderData?.refundTo;
  if (typeof echoedRefundTo === 'string' && echoedRefundTo.trim().length > 0) {
    const isNonEvm = expected.originChainId === RELAY_SOLANA_CHAIN_ID || expected.originChainId === RELAY_TRON_CHAIN_ID;
    const matchedRefund = isNonEvm
      ? echoedRefundTo.trim() === expected.refundTo
      : echoedRefundTo.trim().toLowerCase() === expected.refundTo.toLowerCase();
    if (!matchedRefund) return null;
  }

  const outAmount = details.currencyOut?.amount;
  const outMinAmount = details.currencyOut?.minimumAmount ?? outAmount;
  if (
    typeof outAmount !== 'string' || !BRIDGE_POSITIVE_AMOUNT_PATTERN.test(outAmount) ||
    typeof outMinAmount !== 'string' || !BRIDGE_POSITIVE_AMOUNT_PATTERN.test(outMinAmount)
  ) {
    return null;
  }

  const deadlineSec = raw.protocol?.v2?.orderData?.output?.deadline;
  const expiresAtMs = typeof deadlineSec === 'number' && Number.isFinite(deadlineSec) && deadlineSec > 0
    ? Math.round(deadlineSec * 1_000)
    : Date.now() + 7 * 24 * 60 * 60 * 1_000;
  const timeEstimateSeconds = typeof details.timeEstimate === 'number' && Number.isFinite(details.timeEstimate) && details.timeEstimate >= 0
    ? Math.max(1, Math.round(details.timeEstimate))
    : 5;
  const relayerFeeUsd = parseUsdMetric(raw.fees?.relayer?.amountUsd);
  const gasFeeUsd = parseUsdMetric(raw.fees?.gas?.amountUsd);
  const impactPercentRaw = details.totalImpact?.percent;
  const impactPercent = typeof impactPercentRaw === 'string' || typeof impactPercentRaw === 'number'
    ? String(impactPercentRaw)
    : '0';

  return {
    provider: 'relay',
    requestId,
    depositAddress,
    depositAddressType,
    ...(depositAddressId ? { depositAddressId } : {}),
    originChainId: expected.originChainId,
    originToken: expected.originToken,
    destinationChainId: BRIDGE_DESTINATION_CHAIN_ID,
    destinationToken: BRIDGE_DESTINATION_TOKEN,
    recipient: expected.recipient,
    refundTo: expected.refundTo,
    referenceAmount: expected.amount,
    estimatedUsdgAmount: outAmount,
    minimumUsdgAmount: outMinAmount,
    estimatedUsdgFormatted: typeof details.currencyOut?.amountFormatted === 'string'
      ? details.currencyOut.amountFormatted
      : (Number(BigInt(outAmount)) / 1_000_000).toFixed(2),
    relayerFeeUsd,
    gasFeeUsd,
    totalImpactPercent: impactPercent,
    timeEstimateSeconds,
    createdAtMs: Date.now(),
    expiresAtMs,
  };
}

const RELAY_ALLOWED_STATUSES = new Set([
  'waiting',
  'depositing',
  'pending',
  'submitted',
  'success',
  'failure',
  'refund',
]);

function normalizeRelayStatusResponse(rawStatus, fallbackRequestId, latestRequest) {
  const fromIntent = rawStatus && typeof rawStatus === 'object' && !Array.isArray(rawStatus)
    ? rawStatus
    : {};
  const intentStatus = typeof fromIntent.status === 'string' && RELAY_ALLOWED_STATUSES.has(fromIntent.status.toLowerCase())
    ? fromIntent.status.toLowerCase()
    : 'waiting';

  let status = intentStatus;
  let requestId = typeof fromIntent.supersededByRequestId === 'string' && fromIntent.supersededByRequestId.trim().length > 0
    ? fromIntent.supersededByRequestId.trim()
    : fallbackRequestId;
  let originTxHash = Array.isArray(fromIntent.inTxHashes) && isValidRelayOriginTxHash(fromIntent.inTxHashes[0])
    ? fromIntent.inTxHashes[0]
    : undefined;
  let destinationTxHash = Array.isArray(fromIntent.txHashes) && typeof fromIntent.txHashes[0] === 'string' && BRIDGE_TX_HASH_PATTERN.test(fromIntent.txHashes[0])
    ? fromIntent.txHashes[0]
    : undefined;
  let receivedUsdgAmount;
  let revertReason = typeof fromIntent.revertReason === 'string' && fromIntent.revertReason.trim().length > 0
    ? fromIntent.revertReason.trim()
    : null;

  if (latestRequest && typeof latestRequest === 'object' && !Array.isArray(latestRequest)) {
    const reqStatusRaw = typeof latestRequest.status === 'string' ? latestRequest.status.toLowerCase() : '';
    const reqStatus = RELAY_ALLOWED_STATUSES.has(reqStatusRaw) ? reqStatusRaw : null;
    if (reqStatus && (status === 'waiting' || reqStatus === 'success' || reqStatus === 'refund' || reqStatus === 'failure')) {
      status = reqStatus;
    }
    if (typeof latestRequest.id === 'string' && RELAY_REQUEST_ID_PATTERN.test(latestRequest.id.trim())) {
      requestId = latestRequest.id.trim();
    }
    const inTx = latestRequest.data?.inTxs?.[0]?.hash ?? latestRequest.depositTxHash;
    if (isValidRelayOriginTxHash(inTx)) originTxHash = inTx;
    const outTx = latestRequest.data?.outTxs?.[0]?.hash;
    if (typeof outTx === 'string' && BRIDGE_TX_HASH_PATTERN.test(outTx)) destinationTxHash = outTx;
    const outAmount = latestRequest.data?.metadata?.currencyOut?.amount;
    const outTokenAddr = latestRequest.data?.metadata?.currencyOut?.currency?.address;
    if (
      typeof outAmount === 'string' &&
      BRIDGE_POSITIVE_AMOUNT_PATTERN.test(outAmount) &&
      (!outTokenAddr || outTokenAddr.toLowerCase() === BRIDGE_DESTINATION_TOKEN_LOWER)
    ) {
      receivedUsdgAmount = outAmount;
    }
    if (!revertReason && typeof latestRequest.data?.failReason === 'string' && latestRequest.data.failReason.trim().length > 0) {
      revertReason = latestRequest.data.failReason.trim();
    }
  }

  return {
    provider: 'relay',
    status,
    requestId,
    ...(typeof fromIntent.supersededByRequestId === 'string' && fromIntent.supersededByRequestId.trim().length > 0
      ? { supersededByRequestId: fromIntent.supersededByRequestId.trim() }
      : {}),
    ...(originTxHash ? { originTxHash } : {}),
    ...(destinationTxHash ? { destinationTxHash } : {}),
    ...(receivedUsdgAmount ? { receivedUsdgAmount } : {}),
    revertReason,
    updatedAtMs: Date.now(),
  };
}

function parseBridgeChainId(raw) {
  if (typeof raw !== 'string' || !/^[1-9]\d{0,9}$/.test(raw)) return null;
  const parsed = Number(raw);
  return BRIDGE_ALLOWED_ORIGIN_CHAIN_SET.has(parsed) ? parsed : null;
}

function parseBridgeValueString(value) {
  if (value === undefined || value === null || value === '') return '0';
  if (typeof value === 'string') {
    const trimmed = value.trim();
    if (BRIDGE_NON_NEGATIVE_INT_PATTERN.test(trimmed)) return trimmed;
    if (BRIDGE_HEX_VALUE_PATTERN.test(trimmed)) {
      try {
        return BigInt(trimmed).toString();
      } catch {
        return null;
      }
    }
  }
  return null;
}

function sumUsdAmounts(items) {
  if (!Array.isArray(items)) return '0';
  let total = 0;
  for (const item of items) {
    const raw = item?.amountUSD;
    const numeric = typeof raw === 'number' ? raw : typeof raw === 'string' ? Number(raw) : NaN;
    if (Number.isFinite(numeric) && numeric > 0) total += numeric;
  }
  return total.toFixed(6);
}

function parseUsdMetric(value) {
  const numeric = typeof value === 'number' ? value : typeof value === 'string' ? Number(value) : NaN;
  if (!Number.isFinite(numeric) || numeric < 0) return '0';
  return numeric.toFixed(6);
}

function computeUsdgUsdMetric(toAmountAtoms, rawUsdMetric, rawTokenPriceUsd) {
  const direct = typeof rawUsdMetric === 'number'
    ? rawUsdMetric
    : typeof rawUsdMetric === 'string'
      ? Number(rawUsdMetric)
      : NaN;
  if (Number.isFinite(direct) && direct > 0) return direct.toFixed(6);
  const price = typeof rawTokenPriceUsd === 'number'
    ? rawTokenPriceUsd
    : typeof rawTokenPriceUsd === 'string'
      ? Number(rawTokenPriceUsd)
      : NaN;
  const usdgUnits = Number(BigInt(toAmountAtoms)) / 1_000_000;
  if (Number.isFinite(usdgUnits) && usdgUnits > 0) {
    const unitPrice = Number.isFinite(price) && price > 0 ? price : 1;
    return (usdgUnits * unitPrice).toFixed(6);
  }
  return '0';
}

function findUsdgDeliveryStep(includedSteps) {
  if (!Array.isArray(includedSteps) || includedSteps.length < 2) return null;
  for (let i = includedSteps.length - 2; i >= 0; i -= 1) {
    const step = includedSteps[i];
    if (
      step &&
      typeof step === 'object' &&
      step.action?.toChainId === BRIDGE_DESTINATION_CHAIN_ID &&
      isNonZeroBridgeAddress(step.action?.toToken?.address) &&
      step.action.toToken.address.toLowerCase() === BRIDGE_DESTINATION_TOKEN_LOWER
    ) {
      return step;
    }
  }
  return null;
}

function normalizeLifiQuoteResponse(raw, expected) {
  if (!raw || typeof raw !== 'object' || Array.isArray(raw)) return null;
  const action = raw.action;
  const estimate = raw.estimate;
  const tx = raw.transactionRequest;
  if (!action || typeof action !== 'object' || !estimate || typeof estimate !== 'object' || !tx || typeof tx !== 'object') {
    return null;
  }
  if (
    action.fromChainId !== expected.fromChainId ||
    action.toChainId !== BRIDGE_DESTINATION_CHAIN_ID ||
    !isNonZeroBridgeAddress(action.fromToken?.address) ||
    action.fromToken.address.toLowerCase() !== expected.fromToken.toLowerCase() ||
    !isNonZeroBridgeAddress(action.toToken?.address) ||
    action.toToken.address.toLowerCase() !== BRIDGE_DESTINATION_TOKEN_LOWER ||
    !isNonZeroBridgeAddress(action.fromAddress) ||
    action.fromAddress.toLowerCase() !== expected.fromAddress.toLowerCase()
  ) {
    return null;
  }
  if (action.fromAmount !== undefined && String(action.fromAmount) !== expected.fromAmount) {
    return null;
  }
  const actualToAddress = action.toAddress ?? action.fromAddress;
  if (!isNonZeroBridgeAddress(actualToAddress) || actualToAddress.toLowerCase() !== expected.fromAddress.toLowerCase()) {
    return null;
  }

  let toAmount;
  let toAmountMin;
  let toAmountUsd;
  let resolvedTool = typeof raw.tool === 'string' && raw.tool.trim().length > 0 ? raw.tool.trim() : 'lifi';
  let resolvedToolName = typeof raw.toolDetails?.name === 'string' && raw.toolDetails.name.trim().length > 0
    ? raw.toolDetails.name.trim()
    : resolvedTool;

  if (expected.depositMode === 'atomic_margin') {
    if (!Array.isArray(raw.includedSteps) || raw.includedSteps.length < 2) return null;
    const customStep = raw.includedSteps[raw.includedSteps.length - 1];
    const customAction = customStep?.action;
    if (
      customStep?.type !== 'custom' ||
      customAction?.fromChainId !== BRIDGE_DESTINATION_CHAIN_ID ||
      customAction?.toChainId !== BRIDGE_DESTINATION_CHAIN_ID ||
      !isNonZeroBridgeAddress(customAction?.fromToken?.address) ||
      customAction.fromToken.address.toLowerCase() !== BRIDGE_DESTINATION_TOKEN_LOWER ||
      !isNonZeroBridgeAddress(customAction?.toContractAddress) ||
      customAction.toContractAddress.toLowerCase() !== expected.depositAdapterAddress.toLowerCase() ||
      typeof customAction?.toContractCallData !== 'string' ||
      customAction.toContractCallData.toLowerCase() !== expected.expectedCallData.toLowerCase() ||
      !isNonZeroBridgeAddress(customAction?.toFallbackAddress) ||
      customAction.toFallbackAddress.toLowerCase() !== expected.fromAddress.toLowerCase()
    ) {
      return null;
    }
    const deliveryStep = findUsdgDeliveryStep(raw.includedSteps);
    if (!deliveryStep) return null;
    toAmount = deliveryStep.estimate?.toAmount;
    toAmountMin = deliveryStep.estimate?.toAmountMin;
    if (
      typeof toAmount !== 'string' || !BRIDGE_POSITIVE_AMOUNT_PATTERN.test(toAmount) ||
      typeof toAmountMin !== 'string' || !BRIDGE_POSITIVE_AMOUNT_PATTERN.test(toAmountMin) ||
      BigInt(toAmountMin) > BigInt(toAmount)
    ) {
      return null;
    }
    toAmountUsd = computeUsdgUsdMetric(
      toAmount,
      deliveryStep.estimate?.toAmountUSD,
      deliveryStep.action?.toToken?.priceUSD ?? action.toToken?.priceUSD,
    );
    if (resolvedTool === 'custom' && typeof deliveryStep.tool === 'string' && deliveryStep.tool.trim().length > 0) {
      resolvedTool = deliveryStep.tool.trim();
      resolvedToolName = typeof deliveryStep.toolDetails?.name === 'string' && deliveryStep.toolDetails.name.trim().length > 0
        ? deliveryStep.toolDetails.name.trim()
        : resolvedTool;
    }
  } else {
    toAmount = estimate.toAmount;
    toAmountMin = estimate.toAmountMin;
    if (
      typeof toAmount !== 'string' || !BRIDGE_POSITIVE_AMOUNT_PATTERN.test(toAmount) ||
      typeof toAmountMin !== 'string' || !BRIDGE_POSITIVE_AMOUNT_PATTERN.test(toAmountMin) ||
      BigInt(toAmountMin) > BigInt(toAmount)
    ) {
      return null;
    }
    toAmountUsd = parseUsdMetric(estimate.toAmountUSD);
  }

  const txChainId = typeof tx.chainId === 'number' ? tx.chainId : Number(tx.chainId);
  const allowedTargets = BRIDGE_ALLOWED_TX_TARGETS_BY_CHAIN[expected.fromChainId];
  if (
    txChainId !== expected.fromChainId ||
    !isNonZeroBridgeAddress(tx.to) ||
    !allowedTargets?.has(tx.to.toLowerCase()) ||
    typeof tx.data !== 'string' || !/^0x[0-9a-fA-F]{2,}$/.test(tx.data)
  ) {
    return null;
  }
  const txValue = parseBridgeValueString(tx.value);
  const maxNativeValue = BRIDGE_MAX_NATIVE_VALUE_WEI_BY_CHAIN[expected.fromChainId];
  if (txValue === null || maxNativeValue === undefined || BigInt(txValue) > maxNativeValue) {
    return null;
  }
  const txGasLimit = tx.gasLimit === undefined || tx.gasLimit === null
    ? undefined
    : parseBridgeValueString(tx.gasLimit);
  if (tx.gasLimit !== undefined && tx.gasLimit !== null && txGasLimit === null) return null;

  const allowedSpenders = BRIDGE_ALLOWED_APPROVAL_SPENDERS_BY_CHAIN[expected.fromChainId];
  const rawApproval = estimate.approvalAddress;
  const approvalAddress = rawApproval === undefined || rawApproval === null || rawApproval === ''
    ? null
    : isNonZeroBridgeAddress(rawApproval) && allowedSpenders?.has(rawApproval.toLowerCase())
      ? rawApproval
      : undefined;
  if (approvalAddress === undefined) return null;

  const executionDuration = typeof estimate.executionDuration === 'number' && Number.isFinite(estimate.executionDuration) && estimate.executionDuration >= 0
    ? Math.round(estimate.executionDuration)
    : 30;
  const quotedAtMs = Date.now();
  const nonIncludedFees = Array.isArray(estimate.feeCosts)
    ? estimate.feeCosts.filter((fee) => fee?.included !== true)
    : [];

  return {
    id: typeof raw.id === 'string' && raw.id.trim().length > 0 ? raw.id.trim() : `lifi-${quotedAtMs}`,
    provider: 'lifi',
    depositMode: expected.depositMode,
    ...(expected.depositMode === 'atomic_margin'
      ? {
          beneficiary: expected.beneficiary,
          depositAdapterAddress: expected.depositAdapterAddress,
        }
      : {}),
    tool: resolvedTool,
    toolName: resolvedToolName,
    fromChainId: expected.fromChainId,
    toChainId: BRIDGE_DESTINATION_CHAIN_ID,
    fromToken: action.fromToken.address,
    toToken: BRIDGE_DESTINATION_TOKEN,
    fromAddress: action.fromAddress,
    toAddress: actualToAddress,
    fromAmount: expected.fromAmount,
    toAmount,
    toAmountMin,
    approvalAddress,
    executionDurationSeconds: executionDuration,
    gasCostsUsd: sumUsdAmounts(estimate.gasCosts),
    feeCostsUsd: sumUsdAmounts(nonIncludedFees.length > 0 ? nonIncludedFees : estimate.feeCosts),
    fromAmountUsd: parseUsdMetric(estimate.fromAmountUSD),
    toAmountUsd,
    transactionRequest: {
      chainId: txChainId,
      to: tx.to,
      data: tx.data,
      value: txValue,
      ...(txGasLimit !== undefined ? { gasLimit: txGasLimit } : {}),
    },
    quotedAtMs,
    expiresAtMs: quotedAtMs + BRIDGE_QUOTE_TTL_MS,
  };
}

function normalizeLifiStatusResponse(raw, fallbackTxHash, fallbackFromChain) {
  if (!raw || typeof raw !== 'object' || Array.isArray(raw)) return null;
  const allowedStatuses = new Set(['NOT_FOUND', 'PENDING', 'DONE', 'FAILED']);
  const rawStatus = typeof raw.status === 'string' ? raw.status.toUpperCase() : 'PENDING';
  const status = allowedStatuses.has(rawStatus) ? rawStatus : 'PENDING';
  const allowedSubstatuses = new Set([
    'WAIT_SOURCE_CONFIRMATIONS',
    'WAIT_DESTINATION_TRANSACTION',
    'BRIDGE_NOT_AVAILABLE',
    'COMPLETED',
    'PARTIAL',
    'REFUNDED',
  ]);
  const rawSubstatus = typeof raw.substatus === 'string' ? raw.substatus.toUpperCase() : '';
  const substatus = allowedSubstatuses.has(rawSubstatus) ? rawSubstatus : 'UNKNOWN';

  const sending = {
    txHash: typeof raw.sending?.txHash === 'string' && BRIDGE_TX_HASH_PATTERN.test(raw.sending.txHash)
      ? raw.sending.txHash
      : fallbackTxHash,
    chainId: typeof raw.sending?.chainId === 'number' ? raw.sending.chainId : fallbackFromChain,
    ...(typeof raw.sending?.amount === 'string' && BRIDGE_NON_NEGATIVE_INT_PATTERN.test(raw.sending.amount) ? { amount: raw.sending.amount } : {}),
  };

  let receiving;
  if (raw.receiving && typeof raw.receiving === 'object') {
    const token = raw.receiving.token;
    receiving = {
      chainId: typeof raw.receiving.chainId === 'number' ? raw.receiving.chainId : BRIDGE_DESTINATION_CHAIN_ID,
      ...(typeof raw.receiving.txHash === 'string' && BRIDGE_TX_HASH_PATTERN.test(raw.receiving.txHash) ? { txHash: raw.receiving.txHash } : {}),
      ...(typeof raw.receiving.amount === 'string' && BRIDGE_NON_NEGATIVE_INT_PATTERN.test(raw.receiving.amount) ? { amount: raw.receiving.amount } : {}),
      ...(token && isNonZeroBridgeAddress(token.address) && typeof token.symbol === 'string' && Number.isInteger(token.decimals)
        ? { token: { address: token.address, symbol: token.symbol, decimals: token.decimals } }
        : {}),
    };
  }

  return {
    status,
    substatus,
    ...(typeof raw.substatusMessage === 'string' && raw.substatusMessage.trim().length > 0
      ? { substatusMessage: raw.substatusMessage.trim() }
      : {}),
    sending,
    ...(receiving ? { receiving } : {}),
  };
}

function validateBridgeRpcPayload(text) {
  let parsed;
  try {
    parsed = JSON.parse(text);
  } catch {
    return { ok: false, status: 400, code: 'INVALID_RPC_PAYLOAD', message: 'Invalid JSON-RPC payload.' };
  }
  const items = Array.isArray(parsed) ? parsed : [parsed];
  if (items.length === 0 || items.length > BRIDGE_RPC_MAX_BATCH_SIZE) {
    return { ok: false, status: 400, code: 'INVALID_RPC_BATCH', message: 'JSON-RPC batch size out of range.' };
  }
  for (const item of items) {
    if (!item || typeof item !== 'object' || Array.isArray(item) || typeof item.method !== 'string') {
      return { ok: false, status: 400, code: 'INVALID_RPC_PAYLOAD', message: 'Malformed JSON-RPC request item.' };
    }
    if (!BRIDGE_RPC_ALLOWED_METHODS.has(item.method)) {
      return { ok: false, status: 403, code: 'RPC_METHOD_NOT_ALLOWED', message: `JSON-RPC method ${item.method} is not allowed.` };
    }
  }
  return { ok: true };
}

function bridgeUpstreamHeaders(env) {
  const headers = { Accept: 'application/json' };
  if (typeof env?.LIFI_API_KEY === 'string' && env.LIFI_API_KEY.trim().length > 0) {
    headers['x-lifi-api-key'] = env.LIFI_API_KEY.trim();
  }
  return headers;
}

export async function handleBridgeApiRequest(request, url, env) {
  const pathname = url.pathname;
  const lifiBase = (typeof env?.LIFI_API_BASE_URL === 'string' && env.LIFI_API_BASE_URL.trim().length > 0
    ? env.LIFI_API_BASE_URL.trim()
    : BRIDGE_DEFAULT_LIFI_BASE_URL).replace(/\/+$/, '');

  if (pathname === `${BRIDGE_API_PREFIX}/config`) {
    if (request.method !== 'GET' && request.method !== 'HEAD') {
      return edgeJsonErrorResponse(405, 'METHOD_NOT_ALLOWED', 'Method not allowed.');
    }
    if (url.search !== '') {
      return edgeJsonErrorResponse(400, 'INVALID_BRIDGE_PARAMS', 'This endpoint does not accept query parameters.');
    }
    const depositAdapterAddress = getConfiguredBridgeDepositAdapter(env);
    const depositAddressEnabled = isRelayDepositAddressEnabled(env);
    return Response.json(
      {
        enabled: env?.BRIDGE_DEPOSIT_ENABLED === 'true',
        provider: 'lifi',
        depositMode: depositAdapterAddress ? 'atomic_margin' : 'owner_wallet',
        depositAdapterAddress,
        depositAddressEnabled,
        depositAddressProvider: 'relay',
        allowedDepositAddressChainIds: RELAY_ALLOWED_ORIGIN_CHAIN_IDS,
        destinationChainId: BRIDGE_DESTINATION_CHAIN_ID,
        destinationToken: BRIDGE_DESTINATION_TOKEN,
        allowedOriginChainIds: BRIDGE_ALLOWED_ORIGIN_CHAIN_IDS,
        defaultSlippageBps: BRIDGE_DEFAULT_SLIPPAGE_BPS,
        maxSlippageBps: BRIDGE_MAX_SLIPPAGE_BPS,
        priceImpactWarningBps: BRIDGE_PRICE_IMPACT_WARNING_BPS,
        priceImpactConfirmBps: BRIDGE_PRICE_IMPACT_CONFIRM_BPS,
        priceImpactBlockBps: BRIDGE_PRICE_IMPACT_BLOCK_BPS,
        quoteTtlMs: BRIDGE_QUOTE_TTL_MS,
      },
      { headers: { 'Cache-Control': 'no-store' } },
    );
  }

  if (pathname === `${BRIDGE_API_PREFIX}/quote`) {
    if (request.method !== 'GET') {
      return edgeJsonErrorResponse(405, 'METHOD_NOT_ALLOWED', 'Method not allowed.');
    }
    if (env?.BRIDGE_DEPOSIT_ENABLED !== 'true') {
      return edgeJsonErrorResponse(503, 'BRIDGE_DISABLED', 'Deposit bridging is temporarily unavailable.');
    }
    const allowedQuoteKeys = new Set([
      'fromChain',
      'fromToken',
      'fromAmount',
      'fromAddress',
      'slippageBps',
      'beneficiary',
    ]);
    for (const key of url.searchParams.keys()) {
      if (!allowedQuoteKeys.has(key) || url.searchParams.getAll(key).length !== 1) {
        return edgeJsonErrorResponse(400, 'INVALID_BRIDGE_PARAMS', 'Invalid bridge quote query parameters.');
      }
    }
    const fromChainId = parseBridgeChainId(url.searchParams.get('fromChain'));
    const fromToken = url.searchParams.get('fromToken');
    const fromAmount = url.searchParams.get('fromAmount');
    const fromAddress = url.searchParams.get('fromAddress');
    const rawSlippageBps = url.searchParams.get('slippageBps');
    const beneficiary = url.searchParams.get('beneficiary');
    if (fromChainId === null) {
      return edgeJsonErrorResponse(400, 'UNSUPPORTED_ORIGIN_CHAIN', 'Selected origin network is not supported.');
    }
    if (
      !isNonZeroBridgeAddress(fromToken) ||
      !BRIDGE_ALLOWED_ORIGIN_TOKENS[fromChainId]?.has(fromToken.toLowerCase())
    ) {
      return edgeJsonErrorResponse(400, 'UNSUPPORTED_ORIGIN_TOKEN', 'Selected origin stablecoin is not supported on this network.');
    }
    if (typeof fromAmount !== 'string' || !BRIDGE_POSITIVE_AMOUNT_PATTERN.test(fromAmount)) {
      return edgeJsonErrorResponse(400, 'INVALID_AMOUNT', 'Bridge amount must be a positive integer.');
    }
    if (!isNonZeroBridgeAddress(fromAddress)) {
      return edgeJsonErrorResponse(400, 'INVALID_ADDRESS', 'A valid EVM wallet address is required.');
    }
    const depositAdapterAddress = getConfiguredBridgeDepositAdapter(env);
    if (beneficiary !== null) {
      const beneficiaryLower = beneficiary.toLowerCase();
      if (
        !isNonZeroBridgeAddress(beneficiary) ||
        beneficiaryLower === BRIDGE_DESTINATION_TOKEN_LOWER ||
        beneficiaryLower === BRIDGE_MARGIN_CLEARINGHOUSE_LOWER ||
        (depositAdapterAddress && beneficiaryLower === depositAdapterAddress.toLowerCase())
      ) {
        return edgeJsonErrorResponse(400, 'INVALID_BENEFICIARY', 'A valid Plether Margin Account beneficiary address is required.');
      }
    }
    let slippageBps = BRIDGE_DEFAULT_SLIPPAGE_BPS;
    if (rawSlippageBps !== null) {
      if (!/^\d{1,3}$/.test(rawSlippageBps)) {
        return edgeJsonErrorResponse(400, 'INVALID_SLIPPAGE', 'Slippage must be between 5 and 50 bps.');
      }
      slippageBps = Number(rawSlippageBps);
      if (slippageBps < BRIDGE_MIN_SLIPPAGE_BPS || slippageBps > BRIDGE_MAX_SLIPPAGE_BPS) {
        return edgeJsonErrorResponse(400, 'INVALID_SLIPPAGE', 'Slippage must be between 5 and 50 bps.');
      }
    }

    const useAtomicMode = Boolean(depositAdapterAddress && beneficiary !== null);
    const adapterMinAmount = useAtomicMode
      ? computeAdapterMinUsdgFloor(fromChainId, fromToken, fromAmount)
      : undefined;
    const expectedCallData = useAtomicMode
      ? encodeBridgeAdapterDepositCallData(beneficiary, adapterMinAmount)
      : undefined;

    let upstreamUrl;
    let upstreamOptions;
    if (useAtomicMode) {
      upstreamUrl = new URL(`${lifiBase}/quote/contractCalls`);
      upstreamOptions = {
        method: 'POST',
        headers: {
          ...bridgeUpstreamHeaders(env),
          'Content-Type': 'application/json',
        },
        body: JSON.stringify({
          fromChain: fromChainId,
          fromToken,
          fromAddress,
          fromAmount,
          toChain: BRIDGE_DESTINATION_CHAIN_ID,
          toToken: BRIDGE_DESTINATION_TOKEN,
          toFallbackAddress: fromAddress,
          slippage: Number((slippageBps / 10_000).toFixed(4)),
          integrator: BRIDGE_LIFI_INTEGRATOR,
          order: 'RECOMMENDED',
          contractCalls: [
            {
              fromAmount: '1',
              fromTokenAddress: BRIDGE_DESTINATION_TOKEN,
              toContractAddress: depositAdapterAddress,
              toContractCallData: expectedCallData,
              toContractGasLimit: BRIDGE_DEPOSIT_ADAPTER_GAS_LIMIT,
            },
          ],
        }),
        redirect: 'manual',
      };
    } else {
      upstreamUrl = new URL(`${lifiBase}/quote`);
      upstreamUrl.searchParams.set('fromChain', String(fromChainId));
      upstreamUrl.searchParams.set('toChain', String(BRIDGE_DESTINATION_CHAIN_ID));
      upstreamUrl.searchParams.set('fromToken', fromToken);
      upstreamUrl.searchParams.set('toToken', BRIDGE_DESTINATION_TOKEN);
      upstreamUrl.searchParams.set('fromAmount', fromAmount);
      upstreamUrl.searchParams.set('fromAddress', fromAddress);
      upstreamUrl.searchParams.set('toAddress', fromAddress);
      upstreamUrl.searchParams.set('slippage', (slippageBps / 10_000).toFixed(4));
      upstreamUrl.searchParams.set('integrator', BRIDGE_LIFI_INTEGRATOR);
      upstreamUrl.searchParams.set('order', 'RECOMMENDED');
      upstreamOptions = {
        method: 'GET',
        headers: bridgeUpstreamHeaders(env),
        redirect: 'manual',
      };
    }

    let upstreamResponse;
    try {
      upstreamResponse = await fetchOriginWithResilience(
        upstreamUrl,
        upstreamOptions,
        {
          timeoutMs: BRIDGE_QUOTE_TIMEOUT_MS,
          maxAttempts: 1,
          callerSignal: request.signal,
        },
      );
    } catch {
      return edgeJsonErrorResponse(504, 'BRIDGE_UPSTREAM_TIMEOUT', 'Bridge quote request timed out. Try again.');
    }

    if (upstreamResponse.status === 404) {
      await upstreamResponse.body?.cancel().catch(() => undefined);
      return edgeJsonErrorResponse(404, 'BRIDGE_ROUTE_UNAVAILABLE', 'No bridge route is currently available for this pair and amount.');
    }
    if (upstreamResponse.status === 429) {
      await upstreamResponse.body?.cancel().catch(() => undefined);
      return edgeJsonErrorResponse(429, 'BRIDGE_RATE_LIMITED', 'Bridge quote provider is busy. Try again in a moment.');
    }
    if (!upstreamResponse.ok) {
      let detail = 'Unable to fetch a bridge quote right now.';
      let code = 'BRIDGE_UPSTREAM_ERROR';
      let status = 502;
      try {
        const errBody = await readJsonWithTimeout(upstreamResponse, 2_000);
        if (errBody?.code === 1002 || /no available quotes/i.test(String(errBody?.message ?? ''))) {
          code = 'BRIDGE_ROUTE_UNAVAILABLE';
          detail = 'No bridge route is currently available for this pair and amount.';
          status = 404;
        } else if (upstreamResponse.status === 422 || errBody?.code === 1004) {
          code = 'BRIDGE_ROUTE_UNAVAILABLE';
          detail = 'Unable to simulate the atomic margin deposit route for this pair and amount.';
          status = 404;
        }
      } catch {
        // Use generic upstream error message.
      }
      return edgeJsonErrorResponse(status, code, detail);
    }

    let rawQuote;
    try {
      rawQuote = await readJsonWithTimeout(upstreamResponse, BRIDGE_QUOTE_TIMEOUT_MS);
    } catch {
      return edgeJsonErrorResponse(502, 'BRIDGE_UPSTREAM_INVALID', 'Received an unreadable quote from the bridge provider.');
    }
    const normalized = normalizeLifiQuoteResponse(rawQuote, {
      fromChainId,
      fromToken,
      fromAmount,
      fromAddress,
      depositMode: useAtomicMode ? 'atomic_margin' : 'owner_wallet',
      beneficiary: useAtomicMode ? beneficiary : undefined,
      depositAdapterAddress: useAtomicMode ? depositAdapterAddress : undefined,
      expectedCallData,
    });
    if (!normalized) {
      return edgeJsonErrorResponse(502, 'BRIDGE_QUOTE_VALIDATION_FAILED', 'Bridge provider quote failed Plether safety validation.');
    }
    return Response.json(normalized, { headers: { 'Cache-Control': 'no-store' } });
  }

  if (pathname === `${BRIDGE_API_PREFIX}/status`) {
    if (request.method !== 'GET') {
      return edgeJsonErrorResponse(405, 'METHOD_NOT_ALLOWED', 'Method not allowed.');
    }
    const allowedStatusKeys = new Set(['txHash', 'fromChain', 'bridge']);
    for (const key of url.searchParams.keys()) {
      if (!allowedStatusKeys.has(key) || url.searchParams.getAll(key).length !== 1) {
        return edgeJsonErrorResponse(400, 'INVALID_BRIDGE_PARAMS', 'Invalid bridge status query parameters.');
      }
    }
    const txHash = url.searchParams.get('txHash');
    const fromChainId = parseBridgeChainId(url.searchParams.get('fromChain'));
    const bridge = url.searchParams.get('bridge');
    if (typeof txHash !== 'string' || !BRIDGE_TX_HASH_PATTERN.test(txHash)) {
      return edgeJsonErrorResponse(400, 'INVALID_TX_HASH', 'A valid 32-byte transaction hash is required.');
    }
    if (fromChainId === null) {
      return edgeJsonErrorResponse(400, 'UNSUPPORTED_ORIGIN_CHAIN', 'Selected origin network is not supported.');
    }
    if (bridge !== null && !BRIDGE_TOOL_NAME_PATTERN.test(bridge)) {
      return edgeJsonErrorResponse(400, 'INVALID_BRIDGE_TOOL', 'Invalid bridge tool identifier.');
    }

    const upstreamUrl = new URL(`${lifiBase}/status`);
    upstreamUrl.searchParams.set('txHash', txHash);
    upstreamUrl.searchParams.set('fromChain', String(fromChainId));
    upstreamUrl.searchParams.set('toChain', String(BRIDGE_DESTINATION_CHAIN_ID));
    if (bridge !== null && fromChainId !== BRIDGE_DESTINATION_CHAIN_ID) {
      upstreamUrl.searchParams.set('bridge', bridge);
    }

    let upstreamResponse;
    try {
      upstreamResponse = await fetchOriginWithResilience(
        upstreamUrl,
        {
          method: 'GET',
          headers: bridgeUpstreamHeaders(env),
          redirect: 'manual',
        },
        {
          timeoutMs: BRIDGE_STATUS_TIMEOUT_MS,
          maxAttempts: 1,
          callerSignal: request.signal,
        },
      );
    } catch {
      return edgeJsonErrorResponse(504, 'BRIDGE_STATUS_TIMEOUT', 'Bridge status check timed out.');
    }

    if (upstreamResponse.status === 404) {
      await upstreamResponse.body?.cancel().catch(() => undefined);
      return Response.json(
        {
          status: 'NOT_FOUND',
          substatus: 'WAIT_SOURCE_CONFIRMATIONS',
          sending: { txHash, chainId: fromChainId },
        },
        { headers: { 'Cache-Control': 'no-store' } },
      );
    }
    if (!upstreamResponse.ok) {
      await upstreamResponse.body?.cancel().catch(() => undefined);
      return edgeJsonErrorResponse(502, 'BRIDGE_STATUS_ERROR', 'Unable to check bridge transfer status right now.');
    }

    let rawStatus;
    try {
      rawStatus = await readJsonWithTimeout(upstreamResponse, BRIDGE_STATUS_TIMEOUT_MS);
    } catch {
      return edgeJsonErrorResponse(502, 'BRIDGE_STATUS_INVALID', 'Received an unreadable status from the bridge provider.');
    }
    const normalized = normalizeLifiStatusResponse(rawStatus, txHash, fromChainId);
    if (!normalized) {
      return edgeJsonErrorResponse(502, 'BRIDGE_STATUS_INVALID', 'Received an invalid status from the bridge provider.');
    }
    return Response.json(normalized, { headers: { 'Cache-Control': 'no-store' } });
  }

  if (pathname === `${BRIDGE_API_PREFIX}/deposit-address`) {
    if (request.method !== 'POST') {
      return edgeJsonErrorResponse(405, 'METHOD_NOT_ALLOWED', 'Method not allowed.');
    }
    const originError = validateBridgePostOrigin(request, url);
    if (originError) return originError;
    if (url.search !== '') {
      return edgeJsonErrorResponse(400, 'INVALID_BRIDGE_PARAMS', 'This endpoint does not accept query parameters.');
    }
    const relayApiKey = getRelayApiKey(env);
    if (!isRelayDepositAddressEnabled(env) || !relayApiKey) {
      return edgeJsonErrorResponse(503, 'DEPOSIT_ADDRESS_DISABLED', 'Cross-chain deposit addresses are currently unavailable.');
    }
    const rawBodyBytes = await request.arrayBuffer();
    if (rawBodyBytes.byteLength === 0 || rawBodyBytes.byteLength > RELAY_DEPOSIT_ADDRESS_MAX_BODY_BYTES) {
      return edgeJsonErrorResponse(413, 'PAYLOAD_TOO_LARGE', 'Deposit address request body size is out of bounds.');
    }
    let body;
    try {
      body = JSON.parse(new TextDecoder().decode(rawBodyBytes));
    } catch {
      return edgeJsonErrorResponse(400, 'INVALID_BRIDGE_PARAMS', 'Request body must be valid JSON.');
    }
    if (!body || typeof body !== 'object' || Array.isArray(body)) {
      return edgeJsonErrorResponse(400, 'INVALID_BRIDGE_PARAMS', 'Invalid deposit address request payload.');
    }
    const originChainId = typeof body.originChainId === 'number' && Number.isSafeInteger(body.originChainId)
      ? body.originChainId
      : null;
    if (originChainId === null || !RELAY_ALLOWED_ORIGIN_CHAIN_SET.has(originChainId)) {
      return edgeJsonErrorResponse(400, 'UNSUPPORTED_ORIGIN_CHAIN', 'Selected origin network is not supported for deposit addresses.');
    }
    const tokenInfo = getRelayOriginTokenInfo(originChainId, body.originToken);
    if (!tokenInfo) {
      return edgeJsonErrorResponse(400, 'UNSUPPORTED_ORIGIN_TOKEN', 'Selected stablecoin is not supported on this network.');
    }
    const recipient = body.recipient;
    if (!isNonZeroBridgeAddress(recipient)) {
      return edgeJsonErrorResponse(400, 'INVALID_ADDRESS', 'A valid Arbitrum Owner Wallet address is required.');
    }
    const isNonEvmOrigin = originChainId === RELAY_SOLANA_CHAIN_ID || originChainId === RELAY_TRON_CHAIN_ID;
    const rawRefundTo = typeof body.refundTo === 'string' && body.refundTo.trim().length > 0
      ? body.refundTo.trim()
      : isNonEvmOrigin
        ? null
        : recipient;
    if (!rawRefundTo || !isValidRelayOriginAddress(originChainId, rawRefundTo)) {
      return edgeJsonErrorResponse(
        400,
        'INVALID_REFUND_ADDRESS',
        isNonEvmOrigin
          ? `A valid ${originChainId === RELAY_SOLANA_CHAIN_ID ? 'Solana' : 'Tron'} refund address is required.`
          : 'A valid EVM refund address is required.',
      );
    }

    const defaultRefAmount = (100n * 10n ** BigInt(tokenInfo.decimals)).toString();
    const amount = body.amount === undefined || body.amount === null || body.amount === ''
      ? defaultRefAmount
      : String(body.amount);
    if (!BRIDGE_POSITIVE_AMOUNT_PATTERN.test(amount)) {
      return edgeJsonErrorResponse(400, 'INVALID_AMOUNT', 'Reference amount must be a positive integer.');
    }

    let slippageBps = RELAY_DEFAULT_SLIPPAGE_BPS;
    if (body.slippageBps !== undefined && body.slippageBps !== null) {
      const parsedSlip = Number(body.slippageBps);
      if (!Number.isInteger(parsedSlip) || parsedSlip < BRIDGE_MIN_SLIPPAGE_BPS || parsedSlip > RELAY_MAX_SLIPPAGE_BPS) {
        return edgeJsonErrorResponse(400, 'INVALID_SLIPPAGE', 'Slippage must be between 5 and 100 bps.');
      }
      slippageBps = parsedSlip;
    }

    const relayBase = (typeof env?.RELAY_API_BASE_URL === 'string' && env.RELAY_API_BASE_URL.trim().length > 0
      ? env.RELAY_API_BASE_URL.trim()
      : RELAY_DEFAULT_API_BASE_URL).replace(/\/+$/, '');
    const relayUser = isNonEvmOrigin ? rawRefundTo : BRIDGE_ZERO_ADDRESS;

    let upstreamResponse;
    try {
      upstreamResponse = await fetchOriginWithResilience(
        new URL(`${relayBase}/quote/v3`),
        {
          method: 'POST',
          headers: relayUpstreamHeaders(relayApiKey, true),
          body: JSON.stringify({
            user: relayUser,
            recipient,
            refundTo: rawRefundTo,
            originChainId,
            destinationChainId: BRIDGE_DESTINATION_CHAIN_ID,
            originCurrency: tokenInfo.address,
            destinationCurrency: BRIDGE_DESTINATION_TOKEN,
            amount,
            tradeType: 'EXACT_INPUT',
            useDepositAddress: true,
            slippageTolerance: String(slippageBps),
          }),
          redirect: 'manual',
        },
        {
          timeoutMs: RELAY_DEPOSIT_ADDRESS_TIMEOUT_MS,
          maxAttempts: 1,
          callerSignal: request.signal,
        },
      );
    } catch {
      return edgeJsonErrorResponse(504, 'BRIDGE_UPSTREAM_TIMEOUT', 'Deposit address request timed out. Try again.');
    }

    if (upstreamResponse.status === 429) {
      await upstreamResponse.body?.cancel().catch(() => undefined);
      return edgeJsonErrorResponse(429, 'BRIDGE_RATE_LIMITED', 'Deposit address provider is busy. Try again in a moment.');
    }
    if (!upstreamResponse.ok) {
      let code = 'BRIDGE_UPSTREAM_ERROR';
      let detail = 'Unable to generate a deposit address right now.';
      let status = 502;
      try {
        const errBody = await readJsonWithTimeout(upstreamResponse, 2_000);
        if (upstreamResponse.status === 400 || errBody?.errorCode === 'NO_SWAP_ROUTES_FOUND' || errBody?.errorCode === 'INSUFFICIENT_LIQUIDITY') {
          code = 'BRIDGE_ROUTE_UNAVAILABLE';
          detail = typeof errBody?.message === 'string' && errBody.message.trim().length > 0
            ? errBody.message.trim()
            : 'No deposit route is currently available for this pair.';
          status = 404;
        }
      } catch {
        // Use generic error message.
      }
      return edgeJsonErrorResponse(status, code, detail);
    }

    let rawRelay;
    try {
      rawRelay = await readJsonWithTimeout(upstreamResponse, RELAY_DEPOSIT_ADDRESS_TIMEOUT_MS);
    } catch {
      return edgeJsonErrorResponse(502, 'BRIDGE_UPSTREAM_INVALID', 'Received an unreadable deposit address response.');
    }
    const normalized = normalizeRelayDepositAddressResponse(rawRelay, {
      originChainId,
      originToken: tokenInfo.address,
      recipient,
      refundTo: rawRefundTo,
      amount,
    });
    if (!normalized) {
      return edgeJsonErrorResponse(502, 'BRIDGE_QUOTE_VALIDATION_FAILED', 'Deposit address failed Plether safety validation.');
    }
    return Response.json(normalized, { headers: { 'Cache-Control': 'no-store' } });
  }

  if (pathname === `${BRIDGE_API_PREFIX}/deposit-address/status`) {
    if (request.method !== 'GET') {
      return edgeJsonErrorResponse(405, 'METHOD_NOT_ALLOWED', 'Method not allowed.');
    }
    const relayApiKey = getRelayApiKey(env);
    if (!relayApiKey) {
      return edgeJsonErrorResponse(503, 'DEPOSIT_ADDRESS_DISABLED', 'Deposit address status checking is unavailable.');
    }
    const allowedKeys = new Set(['requestId', 'depositAddress']);
    for (const key of url.searchParams.keys()) {
      if (!allowedKeys.has(key) || url.searchParams.getAll(key).length !== 1) {
        return edgeJsonErrorResponse(400, 'INVALID_BRIDGE_PARAMS', 'Invalid deposit address status parameters.');
      }
    }
    const requestId = url.searchParams.get('requestId');
    const depositAddress = url.searchParams.get('depositAddress');
    if (typeof requestId !== 'string' || !RELAY_REQUEST_ID_PATTERN.test(requestId)) {
      return edgeJsonErrorResponse(400, 'INVALID_REQUEST_ID', 'A valid Relay requestId is required.');
    }
    if (depositAddress !== null && !isValidAnyDepositAddress(depositAddress)) {
      return edgeJsonErrorResponse(400, 'INVALID_ADDRESS', 'Invalid depositAddress parameter.');
    }

    const relayBase = (typeof env?.RELAY_API_BASE_URL === 'string' && env.RELAY_API_BASE_URL.trim().length > 0
      ? env.RELAY_API_BASE_URL.trim()
      : RELAY_DEFAULT_API_BASE_URL).replace(/\/+$/, '');
    const statusUrl = new URL(`${relayBase}/intents/status/v3`);
    statusUrl.searchParams.set('requestId', requestId);

    let intentResponse;
    try {
      intentResponse = await fetchOriginWithResilience(
        statusUrl,
        { method: 'GET', headers: relayUpstreamHeaders(relayApiKey), redirect: 'manual' },
        { timeoutMs: RELAY_STATUS_TIMEOUT_MS, maxAttempts: 1, callerSignal: request.signal },
      );
    } catch {
      return edgeJsonErrorResponse(504, 'BRIDGE_STATUS_TIMEOUT', 'Deposit status check timed out.');
    }

    let rawStatus = { status: 'waiting' };
    if (intentResponse.ok) {
      try {
        rawStatus = await readJsonWithTimeout(intentResponse, RELAY_STATUS_TIMEOUT_MS);
      } catch {
        return edgeJsonErrorResponse(502, 'BRIDGE_STATUS_INVALID', 'Received unreadable deposit status.');
      }
    } else if (intentResponse.status !== 404) {
      await intentResponse.body?.cancel().catch(() => undefined);
      return edgeJsonErrorResponse(502, 'BRIDGE_STATUS_ERROR', 'Unable to check deposit status right now.');
    } else {
      await intentResponse.body?.cancel().catch(() => undefined);
    }

    let latestRequest = null;
    const intentStatusValue = typeof rawStatus?.status === 'string' ? rawStatus.status.toLowerCase() : 'waiting';
    if (depositAddress && (intentStatusValue === 'waiting' || rawStatus?.supersededByRequestId)) {
      const requestsUrl = new URL(`${relayBase}/requests/v3`);
      requestsUrl.searchParams.set('depositAddress', depositAddress);
      requestsUrl.searchParams.set('sortBy', 'updatedAt');
      requestsUrl.searchParams.set('sortDirection', 'desc');
      requestsUrl.searchParams.set('limit', '5');
      try {
        const reqResp = await fetchOriginWithResilience(
          requestsUrl,
          { method: 'GET', headers: relayUpstreamHeaders(relayApiKey), redirect: 'manual' },
          { timeoutMs: RELAY_STATUS_TIMEOUT_MS, maxAttempts: 1, callerSignal: request.signal },
        );
        if (reqResp.ok) {
          const parsedReqs = await readJsonWithTimeout(reqResp, RELAY_STATUS_TIMEOUT_MS);
          if (Array.isArray(parsedReqs?.requests) && parsedReqs.requests.length > 0) {
            latestRequest = parsedReqs.requests[0];
          }
        } else {
          await reqResp.body?.cancel().catch(() => undefined);
        }
      } catch {
        // Non-fatal; return primary /intents/status/v3 view.
      }
    }

    return Response.json(
      normalizeRelayStatusResponse(rawStatus, requestId, latestRequest),
      { headers: { 'Cache-Control': 'no-store' } },
    );
  }

  const rpcMatch = BRIDGE_RPC_PATH_PATTERN.exec(pathname);
  if (rpcMatch) {
    if (request.method !== 'POST') {
      return edgeJsonErrorResponse(405, 'METHOD_NOT_ALLOWED', 'Method not allowed.');
    }
    const originError = validateBridgePostOrigin(request, url);
    if (originError) return originError;
    if (url.search !== '') {
      return edgeJsonErrorResponse(400, 'INVALID_BRIDGE_PARAMS', 'This endpoint does not accept query parameters.');
    }
    const chainId = Number(rpcMatch[1]);
    if (!BRIDGE_RPC_CHAIN_SET.has(chainId)) {
      return edgeJsonErrorResponse(400, 'UNSUPPORTED_ORIGIN_CHAIN', 'RPC proxy is not enabled for this chain.');
    }
    const rpcOrigin = env?.[`BRIDGE_RPC_URL_${chainId}`];
    if (typeof rpcOrigin !== 'string' || !/^https?:\/\//i.test(rpcOrigin.trim())) {
      return edgeJsonErrorResponse(503, 'BRIDGE_RPC_UNAVAILABLE', 'Origin network RPC is not configured.');
    }

    const rawBody = await request.arrayBuffer();
    if (rawBody.byteLength === 0 || rawBody.byteLength > MAX_RETRYABLE_PUBLIC_RPC_BODY_BYTES) {
      return edgeJsonErrorResponse(413, 'RPC_PAYLOAD_TOO_LARGE', 'JSON-RPC payload size is out of bounds.');
    }
    const bodyText = new TextDecoder().decode(rawBody);
    const validation = validateBridgeRpcPayload(bodyText);
    if (!validation.ok) {
      return edgeJsonErrorResponse(validation.status, validation.code, validation.message);
    }

    let rpcResponse;
    try {
      rpcResponse = await fetchOriginWithResilience(
        rpcOrigin.trim(),
        {
          method: 'POST',
          headers: {
            'Content-Type': 'application/json',
            Accept: 'application/json',
          },
          body: bodyText,
          redirect: 'manual',
        },
        {
          timeoutMs: BRIDGE_RPC_TIMEOUT_MS,
          maxAttempts: MAX_ORIGIN_READ_ATTEMPTS,
          callerSignal: request.signal,
        },
      );
    } catch {
      return edgeJsonErrorResponse(504, 'BRIDGE_RPC_TIMEOUT', 'Origin network RPC request timed out.');
    }

    const responseHeaders = new Headers();
    responseHeaders.set('Content-Type', rpcResponse.headers.get('Content-Type') ?? 'application/json; charset=utf-8');
    responseHeaders.set('Cache-Control', 'no-store');
    return new Response(rpcResponse.body, {
      status: rpcResponse.status,
      statusText: rpcResponse.statusText,
      headers: responseHeaders,
    });
  }

  return edgeJsonErrorResponse(404, 'NOT_FOUND', 'Route not found.');
}

async function admitChartRequest(request, env) {
  // All chart variants share a client budget. Send only Cloudflare's client
  // identity to the private binding, never credentials, URLs or request bodies.
  const result = await env.CHART_LIMITER.fetch('https://chart-limiter.internal/', {
    headers: { 'X-Chart-Client': request.headers.get('CF-Connecting-IP') ?? '' },
  });
  if (result.status === 204) return;
  if (result.status !== 429) throw new Error('Chart rate limiter unavailable');
  const response = edgeJsonErrorResponse(429, 'RATE_LIMITED', 'Too many chart requests. Retry shortly.');
  response.headers.set('Retry-After', '10');
  return response;
}

const requestHandler = {
  async fetch(request, env, context) {
    const url = new URL(request.url);
    const geoRestriction = classifyGeoRestriction(request.cf, env, url.hostname);
    if (geoRestriction) {
      return createGeoBlockedResponse(request, url, geoRestriction);
    }

    if (url.pathname === BRIDGE_API_PREFIX || url.pathname.startsWith(`${BRIDGE_API_PREFIX}/`)) {
      return handleBridgeApiRequest(request, url, env);
    }

    for (const [prefix, envKeys] of Object.entries(ROUTES)) {
      if (url.pathname.startsWith(prefix) || url.pathname === prefix.slice(0, -1)) {
        const edgeValidationError = validatePublicPerpsEdgeRequest(request, url);
        if (edgeValidationError) return edgeValidationError;

        if (CHART_PATHS.has(url.pathname)) {
          const denied = await admitChartRequest(request, env);
          if (denied) return denied;
        }

        const origin = env.BACKEND_URL ?? envKeys.map(key => env[key]).find(Boolean);
        if (!origin) return new Response('Backend not configured', { status: 502 });

        const backendPath = '/api' + url.pathname.slice(prefix.length - 1);
        const backendUrl = new URL(backendPath + url.search, origin);

        const headers = new Headers(request.headers);
        // Never trust or forward browser-supplied origin-auth tokens. The
        // backend may trust CF-Connecting-IP for protected endpoints only
        // after the matching Worker-to-origin credential has been verified.
        headers.delete('X-Plether-Origin-Secret');
        headers.delete(AA_PROXY_AUTH_HEADER);
        headers.delete(FAUCET_PROXY_AUTH_HEADER);
        if (env.ALB_ORIGIN_SECRET) {
          headers.set('X-Plether-Origin-Secret', env.ALB_ORIGIN_SECRET);
        }
        if (!AA_PROXY_PATHS.has(url.pathname)) {
          headers.delete('X-Plether-AA-Recovery');
          headers.delete('X-Plether-AA-Preparation-Recovery');
        }
        if (AA_PROXY_PATHS.has(url.pathname)) {
          const originToken = url.pathname === KERNEL_AA_PROXY_PATH
            ? (env.AA_PROXY_ORIGIN_TOKEN ?? env.KERNEL_CANARY_AA_PROXY_ORIGIN_TOKEN)
            : env.AA_PROXY_ORIGIN_TOKEN;
          if (!originToken) {
            return new Response('AA proxy authentication not configured', {
              status: 502,
            });
          }
          headers.set(AA_PROXY_AUTH_HEADER, originToken);
        }
        if (isFaucetProxyPath(url.pathname)) {
          if (!env.FAUCET_PROXY_ORIGIN_TOKEN) {
            return new Response('Faucet proxy authentication not configured', {
              status: 502,
            });
          }
          const cloudflareClientIp = request.headers.get('CF-Connecting-IP');
          headers.set(
            FAUCET_PROXY_AUTH_HEADER,
            env.FAUCET_PROXY_ORIGIN_TOKEN,
          );
          headers.delete('CF-Connecting-IP');
          if (cloudflareClientIp) {
            headers.set('CF-Connecting-IP', cloudflareClientIp);
          }
        }

        headers.set('Host', backendUrl.hostname);
        headers.delete('Origin');

        const isBasketHistory = backendPath === BASKET_HISTORY_PATH;
        const cachePolicy = getPublicPerpsCachePolicy(request, url);
        const isCandleRead =
          url.pathname === CANDLES_PATH || url.pathname === CURRENT_CANDLE_PATH;
        const shouldExposeEdgeTiming =
          isBasketHistory || (cachePolicy !== undefined && isCandleRead);
        if (cachePolicy) {
          headers.delete('Cookie');
          backendUrl.search = new URL(getPublicPerpsCacheKey(url)).search;
        }
        let requestBody = request.body;
        let retryablePublicRpc = false;
        if (
          request.method === 'POST' &&
          url.pathname === PUBLIC_RPC_PROXY_PATH &&
          request.body !== null
        ) {
          const bounded = await readBoundedPublicRpcBody(
            request,
            MAX_RETRYABLE_PUBLIC_RPC_BODY_BYTES,
          );
          requestBody = bounded.body;
          retryablePublicRpc = bounded.retryable;
        }

        const fetchOptions = {
          method: request.method,
          headers,
          body: requestBody,
          // The origin credential must never be replayed to a Location target.
          // Return a 3xx response to the browser instead of letting fetch follow
          // it with the authenticated request headers.
          redirect: 'manual',
        };
        const originResilience = getOriginReadResilience(
          request.method,
          url.pathname,
          retryablePublicRpc,
        );

        const fetchBackend = ({ background = false } = {}) => fetchOriginWithResilience(
          backendUrl,
          fetchOptions,
          {
            ...originResilience,
            callerSignal: background ? undefined : request.signal,
          },
        );
        let candleVariant;
        if (url.pathname === CANDLES_PATH && cachePolicy !== undefined) {
          const intervalText = url.searchParams.get('interval');
          const identityUrl = new URL(`${backendUrl.pathname}/current`, backendUrl.origin);
          identityUrl.searchParams.set('interval', intervalText);
          const identityHeaders = new Headers(headers);
          identityHeaders.set('Cache-Control', 'no-store');
          identityHeaders.set('Pragma', 'no-cache');
          identityHeaders.delete('If-Modified-Since');
          identityHeaders.delete('If-None-Match');
          candleVariant = {
            intervalSeconds: Number(intervalText),
            cursor: Number(url.searchParams.get('cursor')),
            pricePageState: cachePolicy === CANDLE_CLOSED_PAGE_CACHE_POLICY
              ? 'closed'
              : 'active',
            fetchIdentity: () => fetchOriginWithResilience(
              identityUrl,
              {
                method: 'GET',
                headers: identityHeaders,
                redirect: 'manual',
              },
              {
                timeoutMs: CANDLE_PROBE_TIMEOUT_MS,
                maxAttempts: MAX_ORIGIN_READ_ATTEMPTS,
                callerSignal: request.signal,
              },
            ),
            fetchUncachedPage: () => {
              const uncachedHeaders = new Headers(headers);
              uncachedHeaders.set('Cache-Control', 'no-store');
              uncachedHeaders.set('Pragma', 'no-cache');
              uncachedHeaders.delete('If-Modified-Since');
              uncachedHeaders.delete('If-None-Match');
              return fetchOriginWithResilience(
                backendUrl,
                {
                  ...fetchOptions,
                  headers: uncachedHeaders,
                },
                {
                  ...originResilience,
                  callerSignal: request.signal,
                },
              );
            },
          };
        }
        const fetchStartedAt = shouldExposeEdgeTiming ? performance.now() : null;
        const response = cachePolicy
          ? await fetchPublicResponse(
              request,
              url,
              cachePolicy,
              fetchBackend,
              context,
              candleVariant,
            )
          : await fetchBackend();

        if (!shouldExposeEdgeTiming) return response;
        return withEdgeFetchTiming(response, performance.now() - fetchStartedAt);
      }
    }

    const referralRedirect = await maybeHandleFrontendReferralCapture(request, url, env);
    if (referralRedirect) {
      return referralRedirect;
    }

    const response = await env.ASSETS.fetch(request);
    // Pages serves index.html with 200 for missing files when no 404.html exists.
    // Never return the SPA HTML fallback (or immutable /assets/* cache headers
    // from _headers) for JS/CSS bundles, fonts, images, or other non-HTML static
    // assets — otherwise strict MIME checks fail and poison edge/browser caches.
    if (isNonHtmlStaticAssetPath(url.pathname)) {
      if (response.ok && isHtmlResponse(response)) {
        return missingStaticAssetResponse(response);
      }
      if (!response.ok) {
        return uncacheableStaticAssetResponse(response);
      }
      return response;
    }
    if (response.status === 404 && !url.pathname.includes('.')) {
      return env.ASSETS.fetch(new URL('/', request.url));
    }
    return response;
  },
};

const NON_HTML_ASSET_EXTENSION_PATTERN =
  /\.(?:js|mjs|cjs|css|map|json|webmanifest|svg|png|jpe?g|gif|webp|ico|woff2?|ttf|otf|wasm|txt|xml)$/i;

function isHtmlResponse(response) {
  return response.headers.get('Content-Type')?.toLowerCase().includes('text/html') ?? false;
}

function isNonHtmlStaticAssetPath(pathname) {
  return (
    pathname.startsWith('/assets/') ||
    NON_HTML_ASSET_EXTENSION_PATTERN.test(pathname)
  );
}

function missingStaticAssetResponse(sourceResponse) {
  const headers = new Headers(sourceResponse.headers);
  headers.delete('Content-Type');
  headers.delete('Content-Length');
  headers.delete('ETag');
  headers.delete('Last-Modified');
  headers.set('Cache-Control', 'no-store');
  return new Response(null, { status: 404, headers });
}

function uncacheableStaticAssetResponse(sourceResponse) {
  const headers = new Headers(sourceResponse.headers);
  headers.set('Cache-Control', 'no-store');
  return new Response(sourceResponse.body, {
    status: sourceResponse.status,
    statusText: sourceResponse.statusText,
    headers,
  });
}

export default {
  async fetch(request, env, context) {
    try {
      return await requestHandler.fetch(request, env, context);
    } catch (error) {
      console.error(JSON.stringify({
        message: 'Cloudflare Worker request failed',
        method: request.method,
        path: new URL(request.url).pathname,
        error: error instanceof Error ? error.message : 'Unknown error',
      }));
      return Response.json(
        {
          error: {
            code: 'EDGE_PROXY_UNAVAILABLE',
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
      );
    }
  },
};
