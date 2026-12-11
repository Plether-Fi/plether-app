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

function isFrontendApiPath(pathname) {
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

/**
 * Only anonymous, idempotent Perps market-data reads are eligible for shared
 * caching. Keeping this as an exact allowlist makes new endpoints private by
 * default, including orders, reveal payloads, users and AA operations.
 */
export function getPublicPerpsCachePolicy(request, url = new URL(request.url)) {
  if (request.method !== 'GET') return undefined;
  if (
    hasHeader(request, 'Authorization') ||
    hasHeader(request, 'Cookie') ||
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
    // probe deliberately degrades to an uncached origin page. Candle rewrites,
    // generation changes, and coverage-watermark publications commit
    // atomically at the origin, so this probe is the request's state
    // linearization point; a later commit belongs to the next request.
    const identity = await probeCandleDatasetIdentity(candleVariant);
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

const requestHandler = {
  async fetch(request, env, context) {
    const url = new URL(request.url);
    const geoRestriction = classifyGeoRestriction(request.cf, env, url.hostname);
    if (geoRestriction) {
      return createGeoBlockedResponse(request, url, geoRestriction);
    }

    for (const [prefix, envKeys] of Object.entries(ROUTES)) {
      if (url.pathname.startsWith(prefix) || url.pathname === prefix.slice(0, -1)) {
        const edgeValidationError = validatePublicPerpsEdgeRequest(request, url);
        if (edgeValidationError) return edgeValidationError;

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
