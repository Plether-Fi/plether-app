import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { afterEach, describe, it, mock } from 'node:test';

import worker, { fetchOriginWithResilience, readJsonWithTimeout } from '../public/_worker.js';
import chartLimiter from '../chart-limiter/worker.js';

const REQUEST_URL =
  'https://app.plether.com/api/perps/v1/perps/basket/history?range=7d&interval=300';
const CLOSED_CANDLE_URL =
  'https://app.plether.com/api/perps/v1/perps/basket/candles?cursor=1800000000&interval=300';
const ACTIVE_CANDLE_URL =
  'https://app.plether.com/api/perps/v1/perps/basket/candles?interval=300&cursor=1800150000';
const CURRENT_CANDLE_URL =
  'https://app.plether.com/api/perps/v1/perps/basket/candles/current?interval=300';
const VAULT_HISTORY_URL =
  'https://app.plether.com/api/perps/v1/perps/vaults/history?interval=3600&range=7d';

afterEach(() => {
  mock.restoreAll();
});

describe('Wallet content security policy', () => {
  it('permits Privy authentication and external wallets without legacy AppKit services', () => {
    const headers = readFileSync(new URL('../public/_headers', import.meta.url), 'utf8');
    const policy = headers.split('\n').find(line => line.trim().startsWith('Content-Security-Policy:'));
    assert.ok(policy);
    const directives = Object.fromEntries(policy.slice(policy.indexOf(':') + 1).split(';').map(value => {
      const [name, ...sources] = value.trim().split(/\s+/);
      return [name, sources];
    }));
    assert.ok(directives['connect-src'].includes('https://auth.privy.io'));
    assert.ok(directives['connect-src'].includes('https://*.rpc.privy.systems'));
    assert.ok(directives['connect-src'].includes('https://explorer-api.walletconnect.com'));
    assert.ok(directives['connect-src'].includes('wss://relay.walletconnect.com'));
    assert.ok(directives['connect-src'].includes('https://eu.i.posthog.com'));
    for (const name of ['child-src', 'frame-src']) {
      for (const source of ['https://auth.privy.io', 'https://verify.walletconnect.com', 'https://verify.walletconnect.org']) {
        assert.ok(directives[name].includes(source), `${name} must permit ${source}`);
      }
    }
    assert.ok(directives['script-src'].includes('https://challenges.cloudflare.com'));
    assert.equal(directives['script-src'].includes('https:'), false);
    assert.doesNotMatch(policy, /web3modal\.org|fonts\.reown\.com|secure\.walletconnect\.org/);
  });
});

function mockOriginFetch(response, durationMs) {
  const fetchMock = mock.method(globalThis, 'fetch', async () => response);
  const times = [1_000, 1_000 + durationMs];
  mock.method(performance, 'now', () => times.shift());
  return fetchMock;
}

function workerEnv() {
  return {
    SEPOLIA_BACKEND_URL: 'https://sepolia-api.plether.test',
    CHART_LIMITER: { fetch: async () => new Response(null, { status: 204 }) },
    ASSETS: {
      fetch() {
        throw new Error('API requests must not reach the asset binding');
      },
    },
  };
}

describe('Trading readiness and diagnostics proxy authentication', () => {
  it('authenticates browser RPC at the origin without exposing a node credential or caching responses', async () => {
    const fetchMock = mockOriginFetch(new Response('{"jsonrpc":"2.0","id":1,"result":"0x66eee"}', { headers: { 'Cache-Control': 'no-store' } }), 1);
    const response = await worker.fetch(new Request('https://app.plether.com/api/perps/v1/rpc', {
      method: 'POST', body: '{"jsonrpc":"2.0","id":1,"method":"eth_chainId","params":[]}',
      headers: { 'X-Plether-AA-Proxy-Token': 'forged', 'CF-Connecting-IP': '192.0.2.1' },
    }), { ...workerEnv(), AA_PROXY_ORIGIN_TOKEN: 'trusted-origin-token' });
    assert.equal(fetchMock.mock.calls[0].arguments[0].href, 'https://sepolia-api.plether.test/api/rpc');
    const options = fetchMock.mock.calls[0].arguments[1];
    assert.equal(options.headers.get('X-Plether-AA-Proxy-Token'), 'trusted-origin-token');
    assert.equal(options.headers.get('CF-Connecting-IP'), '192.0.2.1');
    assert.equal(options.redirect, 'manual');
    assert.equal(options.cf, undefined);
    assert.equal(response.headers.get('X-Plether-AA-Proxy-Token'), null);
    assert.equal(response.headers.get('Cache-Control'), 'no-store');
  });
  it('routes Kernel AA to the exact authenticated origin path with recovery credentials', async () => {
    const fetchMock = mockOriginFetch(new Response('{}', { headers: { 'Cache-Control': 'no-store' } }), 1);
    const url = 'https://app.plether.com/api/perps/v1/aa/kernel/rpc';
    const headers = {
      'X-Plether-AA-Proxy-Token': 'browser-token',
      'X-Plether-AA-Recovery': 'kernel-recovery',
      'CF-Connecting-IP': '192.0.2.1',
    };
    const response = await worker.fetch(new Request(url, { method: 'POST', body: '{}', headers }), {
      ...workerEnv(), AA_PROXY_ORIGIN_TOKEN: 'unified-aa-token',
      KERNEL_CANARY_AA_PROXY_ORIGIN_TOKEN: 'fallback-canary-token',
    });
    const [origin, options] = fetchMock.mock.calls[0].arguments;
    assert.equal(String(origin), 'https://sepolia-api.plether.test/api/aa/kernel/rpc');
    assert.equal(options.method, 'POST');
    assert.equal(options.headers.get('X-Plether-AA-Proxy-Token'), 'unified-aa-token');
    assert.equal(options.headers.get('X-Plether-AA-Recovery'), 'kernel-recovery');
    assert.equal(response.headers.get('Cache-Control'), 'no-store');

    const fallback = await worker.fetch(new Request(url, { method: 'POST', body: '{}', headers }), {
      ...workerEnv(), KERNEL_CANARY_AA_PROXY_ORIGIN_TOKEN: 'fallback-canary-token',
    });
    assert.equal(fallback.status, 200);
    assert.equal(fetchMock.mock.calls[1].arguments[1].headers.get('X-Plether-AA-Proxy-Token'), 'fallback-canary-token');

    const unavailable = await worker.fetch(new Request(url, { method: 'POST', body: '{}', headers }), workerEnv());
    assert.equal(unavailable.status, 502);
    assert.equal(fetchMock.mock.callCount(), 2);
  });
  it('passes recovery credentials only to AA and preserves the uncached response credential', async () => {
    const fetchMock = mockOriginFetch(new Response('{}', { headers: { 'Cache-Control': 'no-store', 'X-Plether-AA-Recovery': 'scoped-response' } }), 1);
    const response = await worker.fetch(new Request('https://app.plether.com/api/perps/v1/aa/kernel/rpc', {
      method: 'POST', body: '{}', headers: { 'X-Plether-AA-Recovery': 'scoped-request', 'X-Plether-AA-Preparation-Recovery': 'preparation-session' },
    }), { ...workerEnv(), AA_PROXY_ORIGIN_TOKEN: 'trusted' });
    assert.equal(fetchMock.mock.calls[0].arguments[1].headers.get('X-Plether-AA-Recovery'), 'scoped-request');
    assert.equal(response.headers.get('X-Plether-AA-Recovery'), 'scoped-response');
    assert.equal(fetchMock.mock.calls[0].arguments[1].headers.get('X-Plether-AA-Preparation-Recovery'), 'preparation-session');
    assert.equal(response.headers.get('Cache-Control'), 'no-store');
    await worker.fetch(new Request('https://app.plether.com/api/perps/v1/health', {
      headers: { 'X-Plether-AA-Recovery': 'scoped-request', 'X-Plether-AA-Preparation-Recovery': 'preparation-session' },
    }), workerEnv());
    assert.equal(fetchMock.mock.calls[1].arguments[1].headers.has('X-Plether-AA-Recovery'), false);
    assert.equal(fetchMock.mock.calls[1].arguments[1].headers.has('X-Plether-AA-Preparation-Recovery'), false);
  });
  for (const path of ['readiness']) {
    it(`authenticates and never edge-caches ${path}`, async () => {
      const fetchMock = mockOriginFetch(new Response('{}', { headers: { 'Cache-Control': 'no-store' } }), 1);
      const response = await worker.fetch(new Request(`https://app.plether.com/api/perps/v1/${path}`, {
        headers: { 'X-Plether-AA-Proxy-Token': 'untrusted-browser-token', 'CF-Connecting-IP': '192.0.2.1' },
      }), { ...workerEnv(), AA_PROXY_ORIGIN_TOKEN: 'trusted-test-token' });
      assert.equal(response.status, 200);
      const options = fetchMock.mock.calls[0].arguments[1];
      assert.equal(options.headers.get('X-Plether-AA-Proxy-Token'), 'trusted-test-token');
      assert.equal(options.cf, undefined);
      assert.equal(response.headers.get('Cache-Control'), 'no-store');
    });
    it(`rejects ${path} without a proxy secret`, async () => {
      const fetchMock = mockOriginFetch(new Response('{}'), 1);
      const response = await worker.fetch(new Request(`https://app.plether.com/api/perps/v1/${path}`), workerEnv());
      assert.equal(response.status, 502);
      assert.equal(fetchMock.mock.callCount(), 0);
    });
  }
});

describe('Cloudflare API proxy history caching and Server-Timing', () => {
  it('caches anonymous public history briefly and preserves an origin response', async () => {
    const originResponse = new Response('history payload', {
      headers: {
        'Content-Type': 'application/json',
        'X-Origin-Request': 'history-123',
      },
    });
    const fetchMock = mockOriginFetch(originResponse, 37.4564);

    const response = await worker.fetch(new Request(REQUEST_URL), workerEnv());

    assert.equal(fetchMock.mock.callCount(), 1);
    assert.equal(
      fetchMock.mock.calls[0].arguments[0].href,
      'https://sepolia-api.plether.test/api/perps/basket/history?range=7d&interval=300',
    );
    const fetchOptions = fetchMock.mock.calls[0].arguments[1];
    assert.equal(fetchOptions.headers.has('Authorization'), false);
    assert.equal(fetchOptions.headers.has('Cookie'), false);
    // Origin responses are admitted only after response headers are inspected
    // by the Worker's manual Cache API path. Forced subrequest caching would
    // override private/no-store/Set-Cookie safeguards before that inspection.
    assert.equal(fetchOptions.cf, undefined);
    assert.equal(response.status, 200);
    assert.equal(response.headers.get('Content-Type'), 'application/json');
    assert.equal(response.headers.get('X-Origin-Request'), 'history-123');
    assert.equal(
      response.headers.get('Server-Timing'),
      'plether_edge_origin;dur=37.456',
    );
    assert.equal(await response.text(), 'history payload');
  });

  it('appends plether_edge_origin to existing origin timing metrics', async () => {
    const originResponse = new Response('{"ok":true}', {
      headers: {
        'Server-Timing': 'snapshots;dur=18.125, volume;dur=21.500',
      },
    });
    mockOriginFetch(originResponse, 302.1);

    const response = await worker.fetch(new Request(REQUEST_URL), workerEnv());

    assert.equal(
      response.headers.get('Server-Timing'),
      'snapshots;dur=18.125, volume;dur=21.500, plether_edge_origin;dur=302.100',
    );
    assert.equal(await response.text(), '{"ok":true}');
  });

  for (const cacheStatus of ['HIT', 'REVALIDATED', 'STALE', 'UPDATING']) {
    it(`marks ${cacheStatus} responses without exposing stale backend timings`, async () => {
      const cachedResponse = new Response('{"cached":true}', {
        headers: {
          'CF-Cache-Status': cacheStatus,
          'Server-Timing': 'plether_app;dur=80.000, plether_db_snapshots;dur=50.000',
        },
      });
      mockOriginFetch(cachedResponse, 3.25);

      const response = await worker.fetch(new Request(REQUEST_URL), workerEnv());

      assert.equal(
        response.headers.get('Server-Timing'),
        'plether_edge_cache;dur=3.250',
      );
      assert.equal(response.headers.get('CF-Cache-Status'), cacheStatus);
      assert.equal(await response.text(), '{"cached":true}');
    });
  }

  it('does not cache non-GET history requests', async () => {
    const originResponse = new Response('{"ok":true}');
    const fetchMock = mockOriginFetch(originResponse, 18.5);

    const response = await worker.fetch(
      new Request(REQUEST_URL, {
        method: 'POST',
        body: '{}',
        headers: {
          Authorization: 'Bearer backend-token',
          Cookie: 'session=backend-session',
        },
      }),
      workerEnv(),
    );

    const fetchOptions = fetchMock.mock.calls[0].arguments[1];
    assert.equal(fetchOptions.cf, undefined);
    assert.equal(
      fetchOptions.headers.get('Authorization'),
      'Bearer backend-token',
    );
    assert.equal(fetchOptions.headers.get('Cookie'), 'session=backend-session');
    assert.equal(
      response.headers.get('Server-Timing'),
      'plether_edge_origin;dur=18.500',
    );
  });

  it('does not share-cache credential-bearing history requests', async () => {
    const originResponse = new Response('{"ok":true}');
    const fetchMock = mockOriginFetch(originResponse, 14.25);

    const response = await worker.fetch(
      new Request(REQUEST_URL, {
        headers: {
          Authorization: 'Bearer backend-token',
          Cookie: 'session=backend-session',
        },
      }),
      workerEnv(),
    );

    const fetchOptions = fetchMock.mock.calls[0].arguments[1];
    assert.equal(fetchOptions.cf, undefined);
    assert.equal(
      fetchOptions.headers.get('Authorization'),
      'Bearer backend-token',
    );
    assert.equal(fetchOptions.headers.get('Cookie'), 'session=backend-session');
    assert.equal(
      response.headers.get('Server-Timing'),
      'plether_edge_origin;dur=14.250',
    );
  });

  it('does not add timing to unrelated API responses', async () => {
    const originResponse = new Response('{"ok":true}');
    const fetchMock = mockOriginFetch(originResponse, 12.5);

    const response = await worker.fetch(
      new Request('https://app.plether.com/api/perps/v1/perps/basket/latest'),
      workerEnv(),
    );

    assert.equal(response.headers.get('Server-Timing'), null);
    assert.equal(fetchMock.mock.calls[0].arguments[1].cf, undefined);
  });
});

describe('Cloudflare API proxy vault history caching', () => {
  for (const range of ['7d', '30d']) it(`caches the exact anonymous ${range} query under a canonical key`, async () => {
    mock.method(Date, 'now', () => 1_800_000_000_000);
    const cacheMatch = mock.fn(async () => undefined);
    const cachePut = mock.fn(async () => undefined);
    const originalCaches = Object.getOwnPropertyDescriptor(globalThis, 'caches');
    Object.defineProperty(globalThis, 'caches', {
      configurable: true,
      value: {
        default: {
          match: cacheMatch,
          put: cachePut,
        },
      },
    });
    const fetchMock = mock.method(globalThis, 'fetch', async () => new Response(
      '{"data":{"complete":true}}',
      { headers: { 'Content-Type': 'application/json' } },
    ));
    const backgroundWork = [];

    let response;
    try {
      response = await worker.fetch(
        new Request(VAULT_HISTORY_URL.replace('7d', range)),
        workerEnv(),
        { waitUntil: (promise) => backgroundWork.push(promise) },
      );
      await Promise.all(backgroundWork);
    } finally {
      if (originalCaches === undefined) delete globalThis.caches;
      else Object.defineProperty(globalThis, 'caches', originalCaches);
    }

    const canonicalUrl =
      `https://app.plether.com/api/perps/v1/perps/vaults/history?range=${range}&interval=3600`;
    assert.equal(fetchMock.mock.callCount(), 1);
    assert.equal(
      fetchMock.mock.calls[0].arguments[0].href,
      `https://sepolia-api.plether.test/api/perps/vaults/history?range=${range}&interval=3600`,
    );
    assert.equal(fetchMock.mock.calls[0].arguments[1].cf, undefined);
    assert.equal(cacheMatch.mock.callCount(), 1);
    assert.equal(cacheMatch.mock.calls[0].arguments[0].url, canonicalUrl);
    assert.equal(cachePut.mock.callCount(), 1);
    assert.equal(cachePut.mock.calls[0].arguments[0].url, canonicalUrl);
    assert.equal(
      cachePut.mock.calls[0].arguments[1].headers.get('Cache-Control'),
      'public, max-age=0, s-maxage=360',
    );
    assert.equal(
      response.headers.get('Cache-Control'),
      'public, max-age=0, s-maxage=60, stale-while-revalidate=300',
    );
    assert.equal(response.headers.get('X-Plether-Edge-Cache'), 'MISS');
    assert.equal(await response.text(), '{"data":{"complete":true}}');
  });

  it('rejects vault history with missing, duplicate, extra, or unsupported queries at the edge', async () => {
    const cacheMatch = mock.fn(async () => undefined);
    const cachePut = mock.fn(async () => undefined);
    const originalCaches = Object.getOwnPropertyDescriptor(globalThis, 'caches');
    Object.defineProperty(globalThis, 'caches', {
      configurable: true,
      value: {
        default: {
          match: cacheMatch,
          put: cachePut,
        },
      },
    });
    const fetchMock = mock.method(globalThis, 'fetch', async () => new Response(
      '{"data":{}}',
      { headers: { 'Content-Type': 'application/json' } },
    ));
    const urls = [
      'https://app.plether.com/api/perps/v1/perps/vaults/history?interval=3600',
      'https://app.plether.com/api/perps/v1/perps/vaults/history?range=90d&interval=3600',
      'https://app.plether.com/api/perps/v1/perps/vaults/history?range=7d&interval=300',
      'https://app.plether.com/api/perps/v1/perps/vaults/history?range=7d&interval=3600&cursor=1',
      'https://app.plether.com/api/perps/v1/perps/vaults/history?range=7d&range=7d&interval=3600',
    ];

    const responses = [];
    try {
      for (const url of urls) {
        responses.push(await worker.fetch(new Request(url), workerEnv()));
      }
    } finally {
      if (originalCaches === undefined) delete globalThis.caches;
      else Object.defineProperty(globalThis, 'caches', originalCaches);
    }

    assert.equal(fetchMock.mock.callCount(), 0);
    assert.equal(cacheMatch.mock.callCount(), 0);
    assert.equal(cachePut.mock.callCount(), 0);
    for (const response of responses) {
      assert.equal(response.status, 400);
      assert.equal(response.headers.get('Cache-Control'), 'no-store');
      assert.equal(response.headers.get('X-Plether-Edge-Cache'), null);
    }
  });

  it('does not share-cache credential-bearing or non-GET vault history requests', async () => {
    const cacheMatch = mock.fn(async () => undefined);
    const cachePut = mock.fn(async () => undefined);
    const originalCaches = Object.getOwnPropertyDescriptor(globalThis, 'caches');
    Object.defineProperty(globalThis, 'caches', {
      configurable: true,
      value: {
        default: {
          match: cacheMatch,
          put: cachePut,
        },
      },
    });
    const fetchMock = mock.method(globalThis, 'fetch', async () => new Response(
      '{"data":{}}',
      { headers: { 'Content-Type': 'application/json' } },
    ));

    let authenticatedResponse;
    let postResponse;
    try {
      authenticatedResponse = await worker.fetch(
        new Request(VAULT_HISTORY_URL, {
          headers: {
            Authorization: 'Bearer private-token',
            Cookie: 'session=private-session',
          },
        }),
        workerEnv(),
      );
      postResponse = await worker.fetch(
        new Request(VAULT_HISTORY_URL, {
          method: 'POST',
          body: '{}',
        }),
        workerEnv(),
      );
    } finally {
      if (originalCaches === undefined) delete globalThis.caches;
      else Object.defineProperty(globalThis, 'caches', originalCaches);
    }

    assert.equal(fetchMock.mock.callCount(), 2);
    assert.equal(cacheMatch.mock.callCount(), 0);
    assert.equal(cachePut.mock.callCount(), 0);
    assert.equal(
      fetchMock.mock.calls[0].arguments[1].headers.get('Authorization'),
      'Bearer private-token',
    );
    assert.equal(
      fetchMock.mock.calls[0].arguments[1].headers.get('Cookie'),
      'session=private-session',
    );
    assert.equal(authenticatedResponse.headers.get('X-Plether-Edge-Cache'), null);
    assert.equal(postResponse.headers.get('X-Plether-Edge-Cache'), null);
  });
});

describe('Chart admission through the private Cloudflare Worker', () => {
  it('shares one budget across chart routes and isolates clients and unrelated traffic', async () => {
    mock.method(Date, 'now', () => 1_800_000_100_000);
    const counts = new Map();
    const limits = {
      CHART_READS: {
        async limit({ key }) {
          counts.set(key, (counts.get(key) ?? 0) + 1);
          return { success: counts.get(key) <= 1 };
        },
      },
    };
    const env = {
      ...workerEnv(),
      CHART_LIMITER: {
        async fetch(url, options) {
          const internal = new Request(url, options);
          assert.deepEqual([...internal.headers.keys()], ['x-chart-client']);
          assert.equal(internal.body, null);
          return chartLimiter.fetch(internal, limits);
        },
      },
    };
    const origin = mock.method(globalThis, 'fetch', async () => Response.json({ ok: true }));
    const headers = { 'CF-Connecting-IP': '192.0.2.1', Cookie: 'private=1' };
    const first = await worker.fetch(new Request(CURRENT_CANDLE_URL, { headers }), env);
    assert.equal(first.status, 200);
    for (const [url, method] of [[CLOSED_CANDLE_URL, 'GET'], [REQUEST_URL, 'HEAD'], [CURRENT_CANDLE_URL, 'GET']]) {
      const denied = await worker.fetch(new Request(url, {
        method, headers: { ...headers, 'X-Forwarded-For': '192.0.2.2', 'X-Chart-Client': '192.0.2.3' },
      }), env);
      assert.equal(denied.status, 429);
      assert.equal(denied.headers.get('Retry-After'), '10');
      assert.equal(denied.headers.get('Cache-Control'), 'no-store');
      assert.equal((await denied.json()).error.code, 'RATE_LIMITED');
    }
    assert.equal(origin.mock.callCount(), 1);
    const other = await worker.fetch(new Request(CURRENT_CANDLE_URL, {
      headers: { 'CF-Connecting-IP': '192.0.2.2' },
    }), env);
    const health = await worker.fetch(new Request('https://app.plether.com/api/perps/v1/health', { headers }), env);
    assert.equal(other.status, 200);
    assert.equal(health.status, 200);
    assert.equal(origin.mock.callCount(), 3);
    assert.deepEqual([...counts], [['192.0.2.1', 4], ['192.0.2.2', 1]]);
  });

  it('fails closed for charts if the binding is missing or unavailable', async () => {
    mock.method(console, 'error', () => {});
    const origin = mock.method(globalThis, 'fetch', async () => Response.json({ ok: true }));
    for (const binding of [undefined, { fetch: async () => new Response(null, { status: 500 }) }]) {
      const response = await worker.fetch(new Request(CURRENT_CANDLE_URL), {
        ...workerEnv(), CHART_LIMITER: binding,
      });
      assert.equal(response.status, 503);
      assert.equal(response.headers.get('Cache-Control'), 'no-store');
    }
    assert.equal(origin.mock.callCount(), 0);
  });

  it('binds distinct private limiters before deploying either Pages environment', () => {
    const workflow = readFileSync(new URL('../../../.github/workflows/deploy-frontend.yml', import.meta.url), 'utf8');
    const config = JSON.parse(readFileSync(new URL('../chart-limiter/wrangler.jsonc', import.meta.url), 'utf8'));
    assert.equal(config.workers_dev, false);
    assert.equal(config.preview_urls, false);
    const namespaces = new Set();
    for (const target of ['mainnet', 'sepolia']) {
      const { name, ratelimits } = config.env[target];
      assert.ok(workflow.replaceAll('$TARGET_ENV', target).includes(`service = "${name}"`));
      assert.equal(ratelimits[0].name, 'CHART_READS');
      assert.deepEqual(ratelimits[0].simple, { limit: 60, period: 10 });
      namespaces.add(ratelimits[0].namespace_id);
    }
    assert.equal(namespaces.size, 2);
    assert.match(workflow, /binding = "CHART_LIMITER"[\s\S]+command: deploy --env \$\{\{ inputs.environment \}\}[\s\S]+command: pages deploy/);
  });
});

describe('Cloudflare API proxy candle caching', () => {
  for (const status of [200, 503]) {
    it(`preserves exact origin candle-clock evidence on a no-store ${status} current response`, async () => {
      mock.method(Date, 'now', () => 1_800_000_100_000);
      const cacheMatch = mock.fn(async () => new Response('{"cached":true}', {
        status: 200,
        headers: {
          'X-Plether-Candle-Validated-At': '1799999999',
        },
      }));
      const cachePut = mock.fn(async () => undefined);
      const originalCaches = Object.getOwnPropertyDescriptor(globalThis, 'caches');
      Object.defineProperty(globalThis, 'caches', {
        configurable: true,
        value: {
          default: {
            match: cacheMatch,
            put: cachePut,
          },
        },
      });
      const originResponse = new Response('{"data":{"coverageComplete":true}}', {
        status,
        headers: {
          'Content-Type': 'application/json',
          'X-Plether-Candle-Validated-At': '1800000100',
        },
      });
      const fetchMock = mockOriginFetch(originResponse, 17.25);

      let response;
      try {
        response = await worker.fetch(
          new Request(CURRENT_CANDLE_URL, {
            headers: {
              'Cache-Control': 'no-store',
              Pragma: 'no-cache',
            },
          }),
          workerEnv(),
        );
      } finally {
        if (originalCaches === undefined) delete globalThis.caches;
        else Object.defineProperty(globalThis, 'caches', originalCaches);
      }

      assert.equal(fetchMock.mock.callCount(), 1);
      assert.equal(cacheMatch.mock.callCount(), 0);
      assert.equal(cachePut.mock.callCount(), 0);
      assert.equal(
        fetchMock.mock.calls[0].arguments[1].headers.get('Cache-Control'),
        'no-store',
      );
      assert.equal(response.status, status);
      assert.equal(
        response.headers.get('X-Plether-Candle-Validated-At'),
        '1800000100',
      );
      assert.equal(
        response.headers.get('Server-Timing'),
        'plether_edge_origin;dur=17.250',
      );
    });
  }

  for (const [kind, requestUrl] of [
    ['page', ACTIVE_CANDLE_URL],
    ['current', CURRENT_CANDLE_URL],
  ]) {
    it(`replaces stale origin timing with edge cache timing for a cached candle ${kind}`, async () => {
      mock.method(Date, 'now', () => 1_800_000_100_000);
      const cachedResponse = new Response('{"cached":true}', {
        headers: {
          'Content-Type': 'application/json',
          'X-Plether-Edge-Cache': 'HIT',
          'Server-Timing': 'plether_app;dur=80.000, plether_db_candles;dur=50.000',
        },
      });
      mockOriginFetch(cachedResponse, 2.75);

      const response = await worker.fetch(new Request(requestUrl), workerEnv());

      assert.equal(response.headers.get('Server-Timing'), 'plether_edge_cache;dur=2.750');
      assert.equal(await response.text(), '{"cached":true}');
    });
  }

  it('routes candle reads without forcing pre-validation subrequest caching', async () => {
    mock.method(Date, 'now', () => 1_800_000_100_000);
    const fetchMock = mock.method(globalThis, 'fetch', async () => new Response(
      '{"data":[]}',
      { headers: { 'Content-Type': 'application/json' } },
    ));

    await worker.fetch(new Request(CURRENT_CANDLE_URL), workerEnv());
    await worker.fetch(new Request(ACTIVE_CANDLE_URL), workerEnv());
    await worker.fetch(new Request(CLOSED_CANDLE_URL), workerEnv());

    assert.equal(
      fetchMock.mock.calls[0].arguments[0].href,
      'https://sepolia-api.plether.test/api/perps/basket/candles/current?interval=300',
    );
    assert.equal(
      fetchMock.mock.calls[1].arguments[0].href,
      'https://sepolia-api.plether.test/api/perps/basket/candles?interval=300&cursor=1800150000',
    );
    assert.equal(fetchMock.mock.calls[0].arguments[1].cf, undefined);
    assert.equal(fetchMock.mock.calls[1].arguments[1].cf, undefined);
    assert.equal(fetchMock.mock.calls[2].arguments[1].cf, undefined);
  });

  it('bypasses shared caching for credential-bearing candle requests', async () => {
    mock.method(Date, 'now', () => 1_800_000_000_000);
    const fetchMock = mock.method(globalThis, 'fetch', async () => new Response(
      '{"data":[]}',
      { headers: { 'Content-Type': 'application/json' } },
    ));

    await worker.fetch(new Request(CLOSED_CANDLE_URL, {
      headers: {
        Authorization: 'Bearer backend-token',
        Cookie: 'session=backend-session',
      },
    }), workerEnv());

    const fetchOptions = fetchMock.mock.calls[0].arguments[1];
    assert.equal(fetchOptions.cf, undefined);
    assert.equal(fetchOptions.headers.get('Authorization'), 'Bearer backend-token');
    assert.equal(fetchOptions.headers.get('Cookie'), 'session=backend-session');
  });
});

describe('Cloudflare Sepolia faucet proxy authentication', () => {
  const faucetUrl = 'https://app.plether.com/api/perps/v1/testnet/faucet';
  const faucetHeader = 'X-Plether-Faucet-Proxy-Token';

  for (const path of [
    '/api/perps/v1/testnet/margin-funding',
    '/api/perps/v1/testnet/margin-funding/a6415ba2-5668-4ba5-a058-f627bd1b938d',
  ]) {
    it(`authenticates the bounded direct funding path ${path}`, async () => {
      const fetchMock = mock.method(globalThis, 'fetch', async () => new Response('{}'));
      await worker.fetch(new Request('https://app.plether.com' + path, {
        method: path.endsWith('margin-funding') ? 'POST' : 'GET',
        headers: { [faucetHeader]: 'browser-spoof', 'CF-Connecting-IP': '203.0.113.8' },
      }), { ...workerEnv(), FAUCET_PROXY_ORIGIN_TOKEN: 'trusted-faucet-origin-token' });
      const [url, options] = fetchMock.mock.calls[0].arguments;
      assert.equal(url.href, 'https://sepolia-api.plether.test/api' + path.slice('/api/perps/v1'.length));
      assert.equal(options.headers.get(faucetHeader), 'trusted-faucet-origin-token');
      assert.equal(options.headers.get('CF-Connecting-IP'), '203.0.113.8');
    });
  }

  it('does not send credentials to arbitrary funding subpaths', async () => {
    const fetchMock = mock.method(globalThis, 'fetch', async () => new Response('{}'));
    await worker.fetch(new Request('https://app.plether.com/api/perps/v1/testnet/margin-funding/not-a-claim', {
      headers: { [faucetHeader]: 'browser-spoof' },
    }), { ...workerEnv(), FAUCET_PROXY_ORIGIN_TOKEN: 'trusted-faucet-origin-token' });
    assert.equal(fetchMock.mock.calls[0].arguments[1].headers.has(faucetHeader), false);
  });

  it('injects the trusted token only on the exact faucet path and preserves the Cloudflare IP', async () => {
    const fetchMock = mock.method(globalThis, 'fetch', async () => new Response('{}'));
    const request = new Request(`${faucetUrl}?source=welcome`, {
      method: 'POST',
      headers: {
        [faucetHeader]: 'browser-spoof',
        'CF-Connecting-IP': '203.0.113.8',
        'Content-Type': 'application/json',
      },
      body: JSON.stringify({
        address: '0x1111111111111111111111111111111111111111',
        confirmationMode: 'async',
      }),
    });

    await worker.fetch(request, {
      ...workerEnv(),
      FAUCET_PROXY_ORIGIN_TOKEN: 'trusted-faucet-origin-token',
    });

    assert.equal(fetchMock.mock.callCount(), 1);
    assert.equal(
      fetchMock.mock.calls[0].arguments[0].href,
      'https://sepolia-api.plether.test/api/testnet/faucet?source=welcome',
    );
    const forwardedHeaders = fetchMock.mock.calls[0].arguments[1].headers;
    assert.equal(
      forwardedHeaders.get(faucetHeader),
      'trusted-faucet-origin-token',
    );
    assert.equal(forwardedHeaders.get('CF-Connecting-IP'), '203.0.113.8');
  });

  it('fails closed without the faucet Pages secret', async () => {
    const fetchMock = mock.method(globalThis, 'fetch', async () => new Response('{}'));
    const response = await worker.fetch(new Request(faucetUrl, {
      method: 'POST',
      headers: { 'CF-Connecting-IP': '203.0.113.8' },
      body: '{}',
    }), workerEnv());

    assert.equal(response.status, 502);
    assert.equal(fetchMock.mock.callCount(), 0);
  });

  it('removes caller-supplied faucet credentials from unrelated API routes', async () => {
    const fetchMock = mock.method(globalThis, 'fetch', async () => new Response('{}'));
    await worker.fetch(new Request(
      'https://app.plether.com/api/perps/v1/user/0x1111111111111111111111111111111111111111/dashboard',
      { headers: { [faucetHeader]: 'browser-spoof' } },
    ), {
      ...workerEnv(),
      FAUCET_PROXY_ORIGIN_TOKEN: 'trusted-faucet-origin-token',
    });

    assert.equal(fetchMock.mock.callCount(), 1);
    const forwardedHeaders = fetchMock.mock.calls[0].arguments[1].headers;
    assert.equal(forwardedHeaders.has(faucetHeader), false);
  });

  it('does not inject the credential into a faucet-like subpath', async () => {
    const fetchMock = mock.method(globalThis, 'fetch', async () => new Response('{}'));
    await worker.fetch(new Request(`${faucetUrl}/status`, {
      headers: { [faucetHeader]: 'browser-spoof' },
    }), {
      ...workerEnv(),
      FAUCET_PROXY_ORIGIN_TOKEN: 'trusted-faucet-origin-token',
    });

    const forwardedHeaders = fetchMock.mock.calls[0].arguments[1].headers;
    assert.equal(forwardedHeaders.has(faucetHeader), false);
  });
});

describe('Cloudflare API proxy origin timeout and retry resilience', () => {
  it('retries an idempotent GET once after a transport error and succeeds on the second attempt', async () => {
    let attempts = 0;
    const fetchMock = mock.method(globalThis, 'fetch', async () => {
      attempts += 1;
      if (attempts === 1) throw new Error('socket hang up');
      return new Response('{"status":"ok"}', {
        status: 200,
        headers: { 'Content-Type': 'application/json' },
      });
    });

    const response = await worker.fetch(
      new Request('https://app.plether.com/api/perps/v1/health'),
      workerEnv(),
    );

    assert.equal(response.status, 200);
    assert.equal(await response.text(), '{"status":"ok"}');
    assert.equal(fetchMock.mock.callCount(), 2);
    assert.ok(fetchMock.mock.calls[0].arguments[1].signal instanceof AbortSignal);
    assert.ok(fetchMock.mock.calls[1].arguments[1].signal instanceof AbortSignal);
  });

  for (const edgeOriginStatus of [520, 522, 524, 525]) {
    it(`retries an idempotent GET once on Cloudflare origin status ${edgeOriginStatus}`, async () => {
      let attempts = 0;
      const fetchMock = mock.method(globalThis, 'fetch', async () => {
        attempts += 1;
        if (attempts === 1) {
          return new Response('origin error', { status: edgeOriginStatus });
        }
        return new Response('{"recovered":true}', {
          status: 200,
          headers: { 'Content-Type': 'application/json' },
        });
      });

      const response = await worker.fetch(
        new Request('https://app.plether.com/api/perps/v1/perps/basket/latest'),
        workerEnv(),
      );

      assert.equal(response.status, 200);
      assert.equal(await response.text(), '{"recovered":true}');
      assert.equal(fetchMock.mock.callCount(), 2);
    });
  }

  it('does not retry a normal origin 503 response', async () => {
    const fetchMock = mock.method(globalThis, 'fetch', async () => new Response(
      '{"error":{"code":"NETWORK_ERROR","message":"backend busy"}}',
      { status: 503, headers: { 'Content-Type': 'application/json' } },
    ));

    const response = await worker.fetch(
      new Request('https://app.plether.com/api/perps/v1/perps/basket/latest'),
      workerEnv(),
    );

    assert.equal(response.status, 503);
    assert.equal(fetchMock.mock.callCount(), 1);
  });

  it('aborts a stalled origin fetch after timeoutMs and succeeds on the retry attempt', async () => {
    let attempts = 0;
    const fetchMock = mock.method(globalThis, 'fetch', (_url, options) => {
      attempts += 1;
      if (attempts === 1) {
        return new Promise((_resolve, reject) => {
          options.signal.addEventListener('abort', () => {
            reject(options.signal.reason);
          }, { once: true });
        });
      }
      return Promise.resolve(new Response('{"ok":true}', { status: 200 }));
    });

    const response = await fetchOriginWithResilience(
      new URL('https://sepolia-api.plether.test/api/health'),
      { method: 'GET', redirect: 'manual' },
      { timeoutMs: 25, maxAttempts: 2 },
    );

    assert.equal(response.status, 200);
    assert.equal(await response.text(), '{"ok":true}');
    assert.equal(fetchMock.mock.callCount(), 2);
  });

  it('retries read-only POST /api/perps/v1/rpc calls on transport error with the full request body', async () => {
    const bodyText = JSON.stringify([
      { jsonrpc: '2.0', id: 1, method: 'eth_chainId', params: [] },
      { jsonrpc: '2.0', id: 2, method: 'eth_call', params: [{ to: '0x1111111111111111111111111111111111111111', data: '0x' }, 'latest'] },
    ]);
    const observedBodies = [];
    let attempts = 0;
    const fetchMock = mock.method(globalThis, 'fetch', async (_url, options) => {
      attempts += 1;
      observedBodies.push(new TextDecoder().decode(options.body));
      if (attempts === 1) throw new Error('connection reset');
      return new Response('[{"jsonrpc":"2.0","id":1,"result":"0x66eee"}]', {
        status: 200,
        headers: { 'Content-Type': 'application/json', 'Cache-Control': 'no-store' },
      });
    });

    const response = await worker.fetch(
      new Request('https://app.plether.com/api/perps/v1/rpc', {
        method: 'POST',
        body: bodyText,
        headers: {
          'Content-Type': 'application/json',
          'CF-Connecting-IP': '192.0.2.1',
        },
      }),
      { ...workerEnv(), AA_PROXY_ORIGIN_TOKEN: 'trusted-origin-token' },
    );

    assert.equal(response.status, 200);
    assert.equal(fetchMock.mock.callCount(), 2);
    assert.deepEqual(observedBodies, [bodyText, bodyText]);
  });

  it('never retries POST /api/perps/v1/rpc containing eth_sendRawTransaction', async () => {
    mock.method(console, 'error', () => undefined);
    const fetchMock = mock.method(globalThis, 'fetch', async () => {
      throw new Error('connection reset');
    });

    const response = await worker.fetch(
      new Request('https://app.plether.com/api/perps/v1/rpc', {
        method: 'POST',
        body: JSON.stringify([
          { jsonrpc: '2.0', id: 1, method: 'eth_chainId', params: [] },
          { jsonrpc: '2.0', id: 2, method: 'eth_sendRawTransaction', params: ['0x01'] },
        ]),
        headers: {
          'Content-Type': 'application/json',
          'CF-Connecting-IP': '192.0.2.1',
        },
      }),
      { ...workerEnv(), AA_PROXY_ORIGIN_TOKEN: 'trusted-origin-token' },
    );

    assert.equal(response.status, 503);
    assert.equal(fetchMock.mock.callCount(), 1);
    assert.equal(fetchMock.mock.calls[0].arguments[1].signal, undefined);
  });

  it('never retries or applies a short read timeout to long-poll order wait or write endpoints', async () => {
    mock.method(console, 'error', () => undefined);
    const fetchMock = mock.method(globalThis, 'fetch', async () => {
      throw new Error('upstream closed');
    });

    const waitResponse = await worker.fetch(
      new Request('https://app.plether.com/api/perps/v1/perps/orders/42/wait'),
      workerEnv(),
    );
    const faucetResponse = await worker.fetch(
      new Request('https://app.plether.com/api/perps/v1/testnet/faucet', {
        method: 'POST',
        body: '{}',
        headers: { 'CF-Connecting-IP': '203.0.113.8' },
      }),
      { ...workerEnv(), FAUCET_PROXY_ORIGIN_TOKEN: 'trusted-faucet-origin-token' },
    );
    const aaResponse = await worker.fetch(
      new Request('https://app.plether.com/api/perps/v1/aa/kernel/rpc', {
        method: 'POST',
        body: '{}',
      }),
      { ...workerEnv(), AA_PROXY_ORIGIN_TOKEN: 'trusted-origin-token' },
    );

    assert.equal(waitResponse.status, 503);
    assert.equal(faucetResponse.status, 503);
    assert.equal(aaResponse.status, 503);
    assert.equal(fetchMock.mock.callCount(), 3);
    for (const call of fetchMock.mock.calls) {
      assert.equal(call.arguments[1].signal, undefined);
    }
  });

  it('retries a failed candle identity probe once and falls back to an uncached page if both probe attempts fail', async () => {
    mock.method(Date, 'now', () => 1_800_000_000_000);
    const cacheMatch = mock.fn(async () => undefined);
    const cachePut = mock.fn(async () => undefined);
    const originalCaches = Object.getOwnPropertyDescriptor(globalThis, 'caches');
    Object.defineProperty(globalThis, 'caches', {
      configurable: true,
      value: {
        default: {
          match: cacheMatch,
          put: cachePut,
        },
      },
    });
    const fetchMock = mock.method(globalThis, 'fetch', async (url) => {
      if (url.pathname.endsWith('/candles/current')) {
        throw new Error('probe timed out');
      }
      return new Response('{"data":{"candles":[]}}', {
        status: 200,
        headers: { 'Content-Type': 'application/json' },
      });
    });

    let response;
    try {
      response = await worker.fetch(new Request(CLOSED_CANDLE_URL), workerEnv());
    } finally {
      if (originalCaches === undefined) delete globalThis.caches;
      else Object.defineProperty(globalThis, 'caches', originalCaches);
    }

    assert.equal(response.status, 200);
    assert.equal(response.headers.get('Cache-Control'), 'no-store');
    assert.equal(response.headers.get('X-Plether-Edge-Cache'), null);
    assert.equal(fetchMock.mock.callCount(), 3);
    assert.ok(fetchMock.mock.calls[0].arguments[0].pathname.endsWith('/candles/current'));
    assert.ok(fetchMock.mock.calls[1].arguments[0].pathname.endsWith('/candles/current'));
    assert.ok(fetchMock.mock.calls[2].arguments[0].pathname.endsWith('/candles'));
  });

  it('bounds buffering and disables retry for oversized chunked POST /api/perps/v1/rpc bodies', async () => {
    const chunkA = new Uint8Array(40_000).fill(97); // 'a'
    const chunkB = new Uint8Array(30_000).fill(98); // 'b' -> exceeds 65,536
    const chunkC = new Uint8Array(10_000).fill(99); // 'c' -> within 1-chunk HWM
    const chunkD = new Uint8Array(10_000).fill(100); // 'd' -> must not be pulled before forwarding
    const chunkE = new Uint8Array(10_000).fill(101); // 'e' -> must not be pulled before forwarding
    let pulledPastLimitBeforeFetch = false;
    let fetchInvoked = false;
    let pulledCount = 0;
    const chunks = [chunkA, chunkB, chunkC, chunkD, chunkE];
    const bodyStream = new ReadableStream({
      pull(controller) {
        const next = chunks.shift();
        if (!next) {
          controller.close();
          return;
        }
        pulledCount += 1;
        if (pulledCount >= 4 && !fetchInvoked) {
          pulledPastLimitBeforeFetch = true;
        }
        controller.enqueue(next);
      },
    });

    let forwardedTotalBytes = 0;
    const fetchMock = mock.method(globalThis, 'fetch', async (_url, options) => {
      fetchInvoked = true;
      assert.equal(options.signal, undefined);
      const reader = options.body.getReader();
      while (true) {
        const { done, value } = await reader.read();
        if (done) break;
        forwardedTotalBytes += value.byteLength;
      }
      return new Response('{"error":"too large"}', { status: 413 });
    });

    const response = await worker.fetch(
      new Request('https://app.plether.com/api/perps/v1/rpc', {
        method: 'POST',
        body: bodyStream,
        duplex: 'half',
        headers: {
          'Content-Type': 'application/json',
          'CF-Connecting-IP': '192.0.2.1',
        },
      }),
      { ...workerEnv(), AA_PROXY_ORIGIN_TOKEN: 'trusted-origin-token' },
    );

    assert.equal(response.status, 413);
    assert.equal(fetchMock.mock.callCount(), 1);
    assert.equal(pulledPastLimitBeforeFetch, false);
    assert.equal(forwardedTotalBytes, 100_000);
  });

  it('aborts and cancels a stalled JSON body read after timeoutMs', async () => {
    let streamCancelled = false;
    const stalledResponse = new Response(
      new ReadableStream({
        cancel() {
          streamCancelled = true;
        },
      }),
      { status: 200, headers: { 'Content-Type': 'application/json' } },
    );

    await assert.rejects(
      () => readJsonWithTimeout(stalledResponse, 25),
      (error) => error instanceof Error && error.name === 'TimeoutError',
    );
    assert.equal(streamCancelled, true);
  });
});

describe('Edge geo-blocking (Tier 1 sanctions & Tier 2 regulatory)', () => {
  function requestWithCf(url, cf, init) {
    const req = new Request(url, init);
    Object.defineProperty(req, 'cf', { value: cf, configurable: true });
    return req;
  }

  it('hard-blocks Tier 1 sanctioned countries on UI and AA/API without exit docs', async () => {
    const fetchMock = mock.method(globalThis, 'fetch', async () => {
      throw new Error('Blocked origin fetch must not execute');
    });
    const env = {
      ...workerEnv(),
      AA_PROXY_ORIGIN_TOKEN: 'trusted-origin-token',
      GEO_BLOCK_DISABLE_REGULATORY: 'true', // Sanctions must never be bypassable
    };

    for (const country of ['CU', 'IR', 'KP', 'RU', 'BY', 'MM', 'SY']) {
      const uiRes = await worker.fetch(requestWithCf('https://app.plether.com/', { country }), env);
      assert.equal(uiRes.status, 451, `UI must block ${country}`);
      assert.equal(uiRes.headers.get('X-Plether-Geo-Restriction'), 'sanctions');
      assert.equal(uiRes.headers.get('Cache-Control'), 'no-store');
      assert.equal(uiRes.headers.get('Vary'), 'CF-IPCountry');
      const html = await uiRes.text();
      assert.match(html, /Access Unavailable/);
      assert.doesNotMatch(html, /Exiting an Existing Onchain Position/);

      const aaRes = await worker.fetch(
        requestWithCf(
          'https://app.plether.com/api/perps/v1/aa/kernel/rpc',
          { country },
          { method: 'POST', body: '{}' },
        ),
        env,
      );
      assert.equal(aaRes.status, 451, `AA gas sponsorship must block ${country}`);
      const json = await aaRes.json();
      assert.equal(json.error.code, 'geo_restricted_sanctions');
      assert.equal(json.error.exitPageUrl, undefined);
    }

    assert.equal(fetchMock.mock.callCount(), 0);
  });

  it('hard-blocks occupied Ukrainian regions while allowing non-occupied Ukraine', async () => {
    const assetEnv = {
      ...workerEnv(),
      ASSETS: { fetch: async () => new Response('<html>app</html>', { status: 200 }) },
    };

    for (const cf of [
      { country: 'UA', regionCode: '43' },
      { country: 'UA', regionCode: 'UA-43' },
      { country: 'UA', regionCode: '40' },
      { country: 'UA', regionCode: '14' },
      { country: 'UA', regionCode: '09' },
      { country: 'UA', regionCode: '65' },
      { country: 'UA', regionCode: '23' },
      { country: 'UA', region: 'Crimea' },
    ]) {
      const res = await worker.fetch(requestWithCf('https://app.plether.com/', cf), assetEnv);
      assert.equal(res.status, 451, `Expected 451 for ${JSON.stringify(cf)}`);
      assert.equal(res.headers.get('X-Plether-Geo-Restriction'), 'sanctions');
    }

    const kyivRes = await worker.fetch(
      requestWithCf('https://app.plether.com/', { country: 'UA', regionCode: '30', region: 'Kyiv' }),
      assetEnv,
    );
    assert.equal(kyivRes.status, 200);
  });

  it('redirects Tier 2 regulatory UI traffic to plether.com/exit and hard-blocks API with 451', async () => {
    const fetchMock = mock.method(globalThis, 'fetch', async () => {
      throw new Error('Blocked origin fetch must not execute');
    });
    const env = { ...workerEnv(), AA_PROXY_ORIGIN_TOKEN: 'trusted-origin-token' };

    for (const country of ['US', 'PR', 'VI', 'GU', 'AS', 'MP', 'UM', 'GB', 'CA', 'VG']) {
      const uiRes = await worker.fetch(requestWithCf('https://app.plether.com/', { country }), env);
      assert.equal(uiRes.status, 307, `UI must redirect ${country}`);
      assert.equal(uiRes.headers.get('Location'), 'https://plether.com/exit');
      assert.equal(uiRes.headers.get('X-Plether-Geo-Restriction'), 'regulatory');
      assert.equal(uiRes.headers.get('Cache-Control'), 'no-store');
      assert.equal(uiRes.headers.get('Vary'), 'CF-IPCountry');

      const apiRes = await worker.fetch(
        requestWithCf(
          'https://app.plether.com/api/perps/v1/aa/kernel/rpc',
          { country },
          { method: 'POST', body: '{}' },
        ),
        env,
      );
      assert.equal(apiRes.status, 451, `AA API must block ${country}`);
      const json = await apiRes.json();
      assert.equal(json.error.code, 'geo_restricted_regulatory');
      assert.equal(json.error.exitPageUrl, 'https://plether.com/exit');
      assert.equal(json.error.sepoliaAppUrl, 'https://app.sepolia.plether.com');
    }

    assert.equal(fetchMock.mock.callCount(), 0);
  });

  it('imposes no geographic restrictions on Sepolia testnet hosts', async () => {
    const fetchMock = mockOriginFetch(new Response('{}', { headers: { 'Cache-Control': 'no-store' } }), 1);
    const env = {
      ...workerEnv(),
      AA_PROXY_ORIGIN_TOKEN: 'trusted-origin-token',
      ASSETS: { fetch: async () => new Response('<html>sepolia</html>', { status: 200 }) },
    };

    for (const host of ['app.sepolia.plether.com', 'sepolia.plether.com', 'plether-testnet.pages.dev']) {
      const uiRes = await worker.fetch(
        requestWithCf(`https://${host}/`, { country: 'US' }),
        env,
      );
      assert.equal(uiRes.status, 200, `Sepolia host ${host} must stay unrestricted`);
    }

    const aaRes = await worker.fetch(
      requestWithCf(
        'https://app.sepolia.plether.com/api/perps/v1/aa/kernel/rpc',
        { country: 'US' },
        { method: 'POST', body: '{}' },
      ),
      env,
    );
    assert.equal(aaRes.status, 200);
    assert.equal(fetchMock.mock.callCount(), 1);
  });

  it('allows non-restricted jurisdictions and returns empty body on HEAD 451', async () => {
    const assetEnv = {
      ...workerEnv(),
      ASSETS: { fetch: async () => new Response('<html>ok</html>', { status: 200 }) },
    };

    const chRes = await worker.fetch(
      requestWithCf('https://app.plether.com/', { country: 'CH' }),
      assetEnv,
    );
    assert.equal(chRes.status, 200);

    const headBlocked = await worker.fetch(
      requestWithCf('https://app.plether.com/', { country: 'IR' }, { method: 'HEAD' }),
      assetEnv,
    );
    assert.equal(headBlocked.status, 451);
    assert.equal(await headBlocked.text(), '');
  });
});

describe('Static asset fallback and cache poisoning protection', () => {
  for (const assetPath of [
    '/assets/index-HASH.js',
    '/assets/index-HASH.css',
    '/charting_library/charting_library.standalone.js',
    '/favicon.svg',
    '/favicon.ico',
    '/apple-touch-icon.png',
    '/site.webmanifest',
  ]) {
    it(`returns uncacheable 404 when Pages serves SPA HTML fallback for ${assetPath}`, async () => {
      let fetchCount = 0;
      const response = await worker.fetch(
        new Request(`https://app.plether.com${assetPath}`),
        {
          ASSETS: {
            async fetch() {
              fetchCount += 1;
              return new Response('<!doctype html><html><body>SPA</body></html>', {
                status: 200,
                headers: {
                  'Content-Type': 'text/html; charset=utf-8',
                  'Cache-Control': 'public, max-age=31536000, immutable',
                  'X-Content-Type-Options': 'nosniff',
                  'X-Frame-Options': 'DENY',
                },
              });
            },
          },
        },
      );

      assert.equal(fetchCount, 1);
      assert.equal(response.status, 404);
      assert.equal(response.headers.get('Cache-Control'), 'no-store');
      assert.equal(response.headers.get('Content-Type'), null);
      assert.equal(response.headers.get('X-Content-Type-Options'), 'nosniff');
      assert.equal(response.headers.get('X-Frame-Options'), 'DENY');
    });
  }

  it('overrides immutable Cache-Control on 404 static asset responses', async () => {
    const response = await worker.fetch(
      new Request('https://app.plether.com/assets/stale-chunk-HASH.js'),
      {
        ASSETS: {
          async fetch() {
            return new Response(null, {
              status: 404,
              headers: {
                'Cache-Control': 'public, max-age=31536000, immutable',
              },
            });
          },
        },
      },
    );

    assert.equal(response.status, 404);
    assert.equal(response.headers.get('Cache-Control'), 'no-store');
  });

  it('preserves immutable caching for valid hashed JS bundles and HTML for TradingView iframe bundles', async () => {
    const jsResponse = await worker.fetch(
      new Request('https://app.plether.com/assets/index-HASH.js'),
      {
        ASSETS: {
          async fetch() {
            return new Response('export default 1;', {
              status: 200,
              headers: {
                'Content-Type': 'application/javascript; charset=utf-8',
                'Cache-Control': 'public, max-age=31536000, immutable',
              },
            });
          },
        },
      },
    );
    assert.equal(jsResponse.status, 200);
    assert.equal(jsResponse.headers.get('Cache-Control'), 'public, max-age=31536000, immutable');

    const tvHtmlResponse = await worker.fetch(
      new Request('https://app.plether.com/charting_library/bundles/en-tv-chart.123.html'),
      {
        ASSETS: {
          async fetch() {
            return new Response('<!doctype html><html><body>TV</body></html>', {
              status: 200,
              headers: { 'Content-Type': 'text/html; charset=utf-8' },
            });
          },
        },
      },
    );
    assert.equal(tvHtmlResponse.status, 200);
    assert.equal(tvHtmlResponse.headers.get('Content-Type'), 'text/html; charset=utf-8');
  });

  it('still serves the SPA fallback for extensionless app routes', async () => {
    const fetchedUrls = [];
    const response = await worker.fetch(
      new Request('https://app.plether.com/trade'),
      {
        ASSETS: {
          async fetch(input) {
            const target = typeof input === 'string' ? input : input instanceof URL ? input.href : input.url;
            fetchedUrls.push(new URL(target).pathname);
            if (fetchedUrls.length === 1) {
              return new Response(null, { status: 404 });
            }
            return new Response('<!doctype html><html><body>App</body></html>', {
              status: 200,
              headers: { 'Content-Type': 'text/html; charset=utf-8' },
            });
          },
        },
      },
    );

    assert.deepEqual(fetchedUrls, ['/trade', '/']);
    assert.equal(response.status, 200);
    assert.equal(response.headers.get('Content-Type'), 'text/html; charset=utf-8');
  });
});

describe('Bridge deposit edge proxy (/api/bridge/v1/*)', () => {
  const OWNER = '0x1111111111111111111111111111111111111111';
  const BASE_USDC = '0x833589fCD6eDb6E08f4c7C32D4f71b54bdA02913';
  const ARB_USDG = '0x004B506865409877C9fA29bfb1ebA929984B9bbC';
  const SAMPLE_TX_HASH = '0x' + 'ab'.repeat(32);

  function validLifiQuote(overrides = {}) {
    return {
      id: 'lifi-quote-1',
      tool: 'across',
      toolDetails: { name: 'Across' },
      action: {
        fromChainId: 8453,
        toChainId: 42161,
        fromToken: { address: BASE_USDC, symbol: 'USDC', decimals: 6 },
        toToken: { address: ARB_USDG, symbol: 'USDG', decimals: 6 },
        fromAmount: '100000000',
        fromAddress: OWNER,
        toAddress: OWNER,
      },
      estimate: {
        toAmount: '99850000',
        toAmountMin: '99350000',
        approvalAddress: '0x1231DEB6f5749EF6cE6943a275A1D3E7486F4EaE',
        executionDuration: 15,
        fromAmountUSD: '100.00',
        toAmountUSD: '99.85',
        gasCosts: [{ amountUSD: '0.02' }],
        feeCosts: [{ amountUSD: '0.10', included: false }],
      },
      transactionRequest: {
        chainId: 8453,
        to: '0x1231DEB6f5749EF6cE6943a275A1D3E7486F4EaE',
        data: '0xdeadbeef',
        value: '0x0',
        gasLimit: '250000',
      },
      ...overrides,
    };
  }

  it('returns structured JSON 451 when a geo-restricted client calls /api/bridge/v1/*', async () => {
    const request = new Request('https://app.plether.com/api/bridge/v1/config');
    Object.defineProperty(request, 'cf', { value: { country: 'US' } });
    const response = await worker.fetch(request, { ...workerEnv(), BRIDGE_DEPOSIT_ENABLED: 'true' });
    assert.equal(response.status, 451);
    assert.equal(response.headers.get('Content-Type'), 'application/json; charset=utf-8');
    const body = await response.json();
    assert.equal(body.error.code, 'geo_restricted_regulatory');
  });

  it('serves /api/bridge/v1/config with kill-switch state and all 9 origin chains', async () => {
    const disabled = await worker.fetch(
      new Request('https://app.plether.com/api/bridge/v1/config'),
      workerEnv(),
    );
    assert.equal(disabled.status, 200);
    assert.equal(disabled.headers.get('Cache-Control'), 'no-store');
    const disabledBody = await disabled.json();
    assert.equal(disabledBody.enabled, false);
    assert.equal(disabledBody.destinationChainId, 42161);
    assert.equal(disabledBody.destinationToken, ARB_USDG);
    assert.deepEqual(disabledBody.allowedOriginChainIds, [42161, 1, 8453, 10, 137, 56, 43114, 57073, 59144]);

    const enabled = await worker.fetch(
      new Request('https://app.plether.com/api/bridge/v1/config'),
      { ...workerEnv(), BRIDGE_DEPOSIT_ENABLED: 'true' },
    );
    assert.equal((await enabled.json()).enabled, true);
  });

  it('rejects /api/bridge/v1/quote when kill switch is off or inputs violate allowlists', async () => {
    const quoteUrl = `https://app.plether.com/api/bridge/v1/quote?fromChain=8453&fromToken=${BASE_USDC}&fromAmount=100000000&fromAddress=${OWNER}`;
    const disabled = await worker.fetch(new Request(quoteUrl), workerEnv());
    assert.equal(disabled.status, 503);
    assert.equal((await disabled.json()).error.code, 'BRIDGE_DISABLED');

    const badChain = await worker.fetch(
      new Request(`https://app.plether.com/api/bridge/v1/quote?fromChain=999999&fromToken=${BASE_USDC}&fromAmount=100000000&fromAddress=${OWNER}`),
      { ...workerEnv(), BRIDGE_DEPOSIT_ENABLED: 'true' },
    );
    assert.equal(badChain.status, 400);
    assert.equal((await badChain.json()).error.code, 'UNSUPPORTED_ORIGIN_CHAIN');

    const sameAssetArbUsdg = await worker.fetch(
      new Request(`https://app.plether.com/api/bridge/v1/quote?fromChain=42161&fromToken=${ARB_USDG}&fromAmount=100000000&fromAddress=${OWNER}`),
      { ...workerEnv(), BRIDGE_DEPOSIT_ENABLED: 'true' },
    );
    assert.equal(sameAssetArbUsdg.status, 400);
    assert.equal((await sameAssetArbUsdg.json()).error.code, 'UNSUPPORTED_ORIGIN_TOKEN');

    const highSlippage = await worker.fetch(
      new Request(`${quoteUrl}&slippageBps=75`),
      { ...workerEnv(), BRIDGE_DEPOSIT_ENABLED: 'true' },
    );
    assert.equal(highSlippage.status, 400);
    assert.equal((await highSlippage.json()).error.code, 'INVALID_SLIPPAGE');
  });

  it('pins destination token/recipient, injects LIFI_API_KEY, and normalizes /quote responses', async () => {
    const fetchMock = mockOriginFetch(new Response(JSON.stringify(validLifiQuote()), {
      status: 200,
      headers: { 'Content-Type': 'application/json' },
    }), 5);
    const response = await worker.fetch(
      new Request(`https://app.plether.com/api/bridge/v1/quote?fromChain=8453&fromToken=${BASE_USDC}&fromAmount=100000000&fromAddress=${OWNER}&slippageBps=25`),
      { ...workerEnv(), BRIDGE_DEPOSIT_ENABLED: 'true', LIFI_API_KEY: 'secret-lifi-key' },
    );
    assert.equal(response.status, 200);
    assert.equal(response.headers.get('Cache-Control'), 'no-store');
    const [upstreamUrl, options] = fetchMock.mock.calls[0].arguments;
    assert.equal(upstreamUrl.origin, 'https://li.quest');
    assert.equal(upstreamUrl.pathname, '/v1/quote');
    assert.equal(upstreamUrl.searchParams.get('toChain'), '42161');
    assert.equal(upstreamUrl.searchParams.get('toToken'), ARB_USDG);
    assert.equal(upstreamUrl.searchParams.get('toAddress'), OWNER);
    assert.equal(upstreamUrl.searchParams.get('integrator'), 'plether');
    assert.equal(upstreamUrl.searchParams.get('slippage'), '0.0025');
    assert.equal(options.headers['x-lifi-api-key'], 'secret-lifi-key');

    const body = await response.json();
    assert.equal(body.provider, 'lifi');
    assert.equal(body.toChainId, 42161);
    assert.equal(body.toToken, ARB_USDG);
    assert.equal(body.toAddress, OWNER);
    assert.equal(body.toAmount, '99850000');
    assert.equal(body.toAmountMin, '99350000');
    assert.equal(body.transactionRequest.value, '0');
    assert.equal(body.expiresAtMs - body.quotedAtMs, 30_000);
  });

  it('rejects tampered upstream LI.FI quotes with mismatched recipient or destination token', async () => {
    const tampered = validLifiQuote();
    tampered.action.toAddress = '0x9999999999999999999999999999999999999999';
    mockOriginFetch(new Response(JSON.stringify(tampered), {
      status: 200,
      headers: { 'Content-Type': 'application/json' },
    }), 5);
    const response = await worker.fetch(
      new Request(`https://app.plether.com/api/bridge/v1/quote?fromChain=8453&fromToken=${BASE_USDC}&fromAmount=100000000&fromAddress=${OWNER}`),
      { ...workerEnv(), BRIDGE_DEPOSIT_ENABLED: 'true' },
    );
    assert.equal(response.status, 502);
    assert.equal((await response.json()).error.code, 'BRIDGE_QUOTE_VALIDATION_FAILED');
  });

  it('allows /api/bridge/v1/status even when BRIDGE_DEPOSIT_ENABLED is false so in-flight transfers settle', async () => {
    const fetchMock = mockOriginFetch(new Response(JSON.stringify({
      status: 'DONE',
      substatus: 'COMPLETED',
      sending: { txHash: SAMPLE_TX_HASH, chainId: 8453, txLink: 'https://basescan.org/tx/' + SAMPLE_TX_HASH },
      receiving: {
        txHash: '0x' + 'cd'.repeat(32),
        chainId: 42161,
        amount: '99850000',
        token: { address: ARB_USDG, symbol: 'USDG', decimals: 6 },
      },
    }), { status: 200, headers: { 'Content-Type': 'application/json' } }), 3);
    const response = await worker.fetch(
      new Request(`https://app.plether.com/api/bridge/v1/status?txHash=${SAMPLE_TX_HASH}&fromChain=8453&bridge=across`),
      { ...workerEnv(), BRIDGE_DEPOSIT_ENABLED: 'false', LIFI_API_KEY: 'secret-lifi-key' },
    );
    assert.equal(response.status, 200);
    const [upstreamUrl] = fetchMock.mock.calls[0].arguments;
    assert.equal(upstreamUrl.searchParams.get('toChain'), '42161');
    assert.equal(upstreamUrl.searchParams.get('bridge'), 'across');
    const body = await response.json();
    assert.equal(body.status, 'DONE');
    assert.equal(body.substatus, 'COMPLETED');
    assert.equal(body.receiving.amount, '99850000');
  });

  it('enforces read-only JSON-RPC allowlist on /api/bridge/v1/rpc/:chainId', async () => {
    const forbidden = await worker.fetch(
      new Request('https://app.plether.com/api/bridge/v1/rpc/8453', {
        method: 'POST',
        body: JSON.stringify({ jsonrpc: '2.0', id: 1, method: 'eth_sendRawTransaction', params: ['0x01'] }),
      }),
      { ...workerEnv(), BRIDGE_RPC_URL_8453: 'https://base-rpc.plether.test' },
    );
    assert.equal(forbidden.status, 403);
    assert.equal((await forbidden.json()).error.code, 'RPC_METHOD_NOT_ALLOWED');

    const fetchMock = mockOriginFetch(new Response('{"jsonrpc":"2.0","id":1,"result":"0x2105"}', {
      status: 200,
      headers: { 'Content-Type': 'application/json' },
    }), 2);
    const allowed = await worker.fetch(
      new Request('https://app.plether.com/api/bridge/v1/rpc/8453', {
        method: 'POST',
        body: JSON.stringify([{ jsonrpc: '2.0', id: 1, method: 'eth_chainId', params: [] }]),
      }),
      { ...workerEnv(), BRIDGE_RPC_URL_8453: 'https://base-rpc.plether.test' },
    );
    assert.equal(allowed.status, 200);
    assert.equal(allowed.headers.get('Cache-Control'), 'no-store');
    assert.equal(fetchMock.mock.calls[0].arguments[0], 'https://base-rpc.plether.test');
  });

  it('exposes atomic_margin config when BRIDGE_DEPOSIT_ADAPTER_ADDRESS is valid and ignores unsafe targets', async () => {
    const ADAPTER = '0x4444444444444444444444444444444444444444';
    const atomicResp = await worker.fetch(
      new Request('https://app.plether.com/api/bridge/v1/config'),
      { ...workerEnv(), BRIDGE_DEPOSIT_ENABLED: 'true', BRIDGE_DEPOSIT_ADAPTER_ADDRESS: ADAPTER },
    );
    const atomicBody = await atomicResp.json();
    assert.equal(atomicBody.depositMode, 'atomic_margin');
    assert.equal(atomicBody.depositAdapterAddress, ADAPTER);

    const invalidResp = await worker.fetch(
      new Request('https://app.plether.com/api/bridge/v1/config'),
      { ...workerEnv(), BRIDGE_DEPOSIT_ENABLED: 'true', BRIDGE_DEPOSIT_ADAPTER_ADDRESS: ARB_USDG },
    );
    const invalidBody = await invalidResp.json();
    assert.equal(invalidBody.depositMode, 'owner_wallet');
    assert.equal(invalidBody.depositAdapterAddress, null);
  });

  it('routes atomic quotes via POST /v1/quote/contractCalls with verified deposit(beneficiary, minFloor) calldata', async () => {
    const ADAPTER = '0x4444444444444444444444444444444444444444';
    const TRADING_ACCOUNT = '0x2222222222222222222222222222222222222222';
    // 100 USDC -> 97% on-chain floor = 97_000_000 USDG atoms
    const EXPECTED_CALLDATA =
      '0x47e7ef24' +
      TRADING_ACCOUNT.slice(2).toLowerCase().padStart(64, '0') +
      (97_000_000n).toString(16).padStart(64, '0');

    const lifiAtomicResponse = {
      id: 'lifi-atomic-1',
      tool: 'across',
      toolDetails: { name: 'AcrossV4' },
      action: {
        fromChainId: 8453,
        toChainId: 42161,
        fromToken: { address: BASE_USDC, symbol: 'USDC', decimals: 6 },
        toToken: { address: ARB_USDG, symbol: 'USDG', decimals: 6, priceUSD: '1.0005' },
        fromAmount: '100000000',
        fromAddress: OWNER,
        toAddress: OWNER,
      },
      estimate: {
        toAmount: '0',
        toAmountMin: '0',
        approvalAddress: '0x1231DEB6f5749EF6cE6943a275A1D3E7486F4EaE',
        executionDuration: 30,
        fromAmountUSD: '100.00',
        toAmountUSD: '0.0000',
        gasCosts: [{ amountUSD: '0.01' }],
        feeCosts: [{ amountUSD: '0.25', included: true }],
      },
      includedSteps: [
        {
          type: 'cross',
          tool: 'across',
          toolDetails: { name: 'AcrossV4' },
          action: {
            fromChainId: 8453,
            toChainId: 42161,
            fromToken: { address: BASE_USDC },
            toToken: { address: '0xaf88d065e77c8cC2239327C5EDb3A432268e5831' },
          },
          estimate: { toAmount: '99716628', toAmountMin: '99716628' },
        },
        {
          type: 'swap',
          tool: 'nordstern',
          toolDetails: { name: 'Nordstern Finance' },
          action: {
            fromChainId: 42161,
            toChainId: 42161,
            fromToken: { address: '0xaf88d065e77c8cC2239327C5EDb3A432268e5831' },
            toToken: { address: ARB_USDG, priceUSD: '1.0005' },
          },
          estimate: { toAmount: '99680000', toAmountMin: '99430000' },
        },
        {
          type: 'custom',
          tool: 'custom',
          action: {
            fromChainId: 42161,
            toChainId: 42161,
            fromToken: { address: ARB_USDG },
            toToken: { address: ARB_USDG },
            toContractAddress: ADAPTER,
            toContractCallData: EXPECTED_CALLDATA,
            toFallbackAddress: OWNER,
          },
          estimate: { fromAmount: '99430000', toAmount: '0', toAmountMin: '0' },
        },
      ],
      transactionRequest: {
        chainId: 8453,
        to: '0x1231DEB6f5749EF6cE6943a275A1D3E7486F4EaE',
        data: '0xdeadbeef',
        value: '0x0',
        gasLimit: '0xab108',
      },
    };

    const fetchMock = mockOriginFetch(new Response(JSON.stringify(lifiAtomicResponse), {
      status: 200,
      headers: { 'Content-Type': 'application/json' },
    }), 5);

    const response = await worker.fetch(
      new Request(`https://app.plether.com/api/bridge/v1/quote?fromChain=8453&fromToken=${BASE_USDC}&fromAmount=100000000&fromAddress=${OWNER}&beneficiary=${TRADING_ACCOUNT}&slippageBps=25`),
      {
        ...workerEnv(),
        BRIDGE_DEPOSIT_ENABLED: 'true',
        BRIDGE_DEPOSIT_ADAPTER_ADDRESS: ADAPTER,
        LIFI_API_KEY: 'secret-lifi-key',
      },
    );
    assert.equal(response.status, 200);
    const [upstreamUrl, options] = fetchMock.mock.calls[0].arguments;
    assert.equal(upstreamUrl.pathname, '/v1/quote/contractCalls');
    assert.equal(options.method, 'POST');
    assert.equal(options.headers['x-lifi-api-key'], 'secret-lifi-key');
    const sentBody = JSON.parse(options.body);
    assert.equal(sentBody.toChain, 42161);
    assert.equal(sentBody.toToken, ARB_USDG);
    assert.equal(sentBody.toFallbackAddress, OWNER);
    assert.equal(sentBody.fromAmount, '100000000');
    assert.equal(sentBody.contractCalls.length, 1);
    assert.equal(sentBody.contractCalls[0].toContractAddress, ADAPTER);
    assert.equal(sentBody.contractCalls[0].toContractCallData, EXPECTED_CALLDATA);
    assert.equal(sentBody.contractCalls[0].toContractGasLimit, '250000');

    const body = await response.json();
    assert.equal(body.depositMode, 'atomic_margin');
    assert.equal(body.beneficiary, TRADING_ACCOUNT);
    assert.equal(body.depositAdapterAddress, ADAPTER);
    assert.equal(body.toAmount, '99680000');
    assert.equal(body.toAmountMin, '99430000');
    assert.equal(body.toolName, 'AcrossV4');
    assert.ok(Number(body.toAmountUsd) > 99.6 && Number(body.toAmountUsd) < 99.8);
  });

  it('resolves same-chain atomic swap toolName from delivery step and rejects tampered atomic calldata', async () => {
    const ADAPTER = '0x4444444444444444444444444444444444444444';
    const TRADING_ACCOUNT = '0x2222222222222222222222222222222222222222';
    const ARB_USDC = '0xaf88d065e77c8cC2239327C5EDb3A432268e5831';
    const EXPECTED_CALLDATA =
      '0x47e7ef24' +
      TRADING_ACCOUNT.slice(2).toLowerCase().padStart(64, '0') +
      (97_000_000n).toString(16).padStart(64, '0');

    const sameChainAtomic = {
      id: 'lifi-same-chain-atomic',
      tool: 'custom',
      toolDetails: { name: 'custom' },
      action: {
        fromChainId: 42161,
        toChainId: 42161,
        fromToken: { address: ARB_USDC },
        toToken: { address: ARB_USDG, priceUSD: '1.0000' },
        fromAmount: '100000000',
        fromAddress: OWNER,
        toAddress: OWNER,
      },
      estimate: {
        toAmount: '0',
        toAmountMin: '0',
        approvalAddress: '0x5741A7FfE7c39Ca175546a54985fA79211290b51',
        executionDuration: 10,
        fromAmountUSD: '100.00',
        toAmountUSD: '0.0000',
        gasCosts: [{ amountUSD: '0.01' }],
        feeCosts: [{ amountUSD: '0.25', included: true }],
      },
      includedSteps: [
        {
          type: 'swap',
          tool: 'nordstern',
          toolDetails: { name: 'Nordstern Finance' },
          action: {
            fromChainId: 42161,
            toChainId: 42161,
            fromToken: { address: ARB_USDC },
            toToken: { address: ARB_USDG, priceUSD: '1.0000' },
          },
          estimate: { toAmount: '99740000', toAmountMin: '99490000' },
        },
        {
          type: 'custom',
          tool: 'custom',
          action: {
            fromChainId: 42161,
            toChainId: 42161,
            fromToken: { address: ARB_USDG },
            toToken: { address: ARB_USDG },
            toContractAddress: ADAPTER,
            toContractCallData: EXPECTED_CALLDATA,
            toFallbackAddress: OWNER,
          },
          estimate: { fromAmount: '99490000', toAmount: '0', toAmountMin: '0' },
        },
      ],
      transactionRequest: {
        chainId: 42161,
        to: '0x2dfaDAB8266483beD9Fd9A292Ce56596a2D1378D',
        data: '0xa83cbaa3',
        value: '0x0',
      },
    };

    mockOriginFetch(new Response(JSON.stringify(sameChainAtomic), {
      status: 200,
      headers: { 'Content-Type': 'application/json' },
    }), 5);
    const okResp = await worker.fetch(
      new Request(`https://app.plether.com/api/bridge/v1/quote?fromChain=42161&fromToken=${ARB_USDC}&fromAmount=100000000&fromAddress=${OWNER}&beneficiary=${TRADING_ACCOUNT}`),
      { ...workerEnv(), BRIDGE_DEPOSIT_ENABLED: 'true', BRIDGE_DEPOSIT_ADAPTER_ADDRESS: ADAPTER },
    );
    assert.equal(okResp.status, 200);
    const okBody = await okResp.json();
    assert.equal(okBody.tool, 'nordstern');
    assert.equal(okBody.toolName, 'Nordstern Finance');

    // Tampered beneficiary calldata must fail edge safety validation.
    const tampered = structuredClone(sameChainAtomic);
    tampered.includedSteps[1].action.toContractCallData =
      '0x47e7ef24' + '9'.repeat(40).padStart(64, '0') + '1'.padStart(64, '0');
    mockOriginFetch(new Response(JSON.stringify(tampered), {
      status: 200,
      headers: { 'Content-Type': 'application/json' },
    }), 5);
    const badResp = await worker.fetch(
      new Request(`https://app.plether.com/api/bridge/v1/quote?fromChain=42161&fromToken=${ARB_USDC}&fromAmount=100000000&fromAddress=${OWNER}&beneficiary=${TRADING_ACCOUNT}`),
      { ...workerEnv(), BRIDGE_DEPOSIT_ENABLED: 'true', BRIDGE_DEPOSIT_ADAPTER_ADDRESS: ADAPTER },
    );
    assert.equal(badResp.status, 502);
    assert.equal((await badResp.json()).error.code, 'BRIDGE_QUOTE_VALIDATION_FAILED');

    // Invalid beneficiary query param rejected upfront.
    const badBeneficiary = await worker.fetch(
      new Request(`https://app.plether.com/api/bridge/v1/quote?fromChain=42161&fromToken=${ARB_USDC}&fromAmount=100000000&fromAddress=${OWNER}&beneficiary=${ADAPTER}`),
      { ...workerEnv(), BRIDGE_DEPOSIT_ENABLED: 'true', BRIDGE_DEPOSIT_ADAPTER_ADDRESS: ADAPTER },
    );
    assert.equal(badBeneficiary.status, 400);
    assert.equal((await badBeneficiary.json()).error.code, 'INVALID_BENEFICIARY');
  });

  it('exposes Relay depositAddressEnabled in /config and enforces RELAY_API_KEY + kill switches', async () => {
    const noKey = await worker.fetch(
      new Request('https://app.plether.com/api/bridge/v1/config'),
      { ...workerEnv(), BRIDGE_DEPOSIT_ENABLED: 'true' },
    );
    assert.equal((await noKey.json()).depositAddressEnabled, false);

    const withKey = await worker.fetch(
      new Request('https://app.plether.com/api/bridge/v1/config'),
      { ...workerEnv(), BRIDGE_DEPOSIT_ENABLED: 'true', RELAY_API_KEY: 'relay-secret' },
    );
    const body = await withKey.json();
    assert.equal(body.depositAddressEnabled, true);
    assert.equal(body.depositAddressProvider, 'relay');
    assert.ok(body.allowedDepositAddressChainIds.includes(792703809));
    assert.ok(body.allowedDepositAddressChainIds.includes(728126428));

    const explicitlyDisabled = await worker.fetch(
      new Request('https://app.plether.com/api/bridge/v1/config'),
      { ...workerEnv(), BRIDGE_DEPOSIT_ENABLED: 'true', BRIDGE_DEPOSIT_ADDRESS_ENABLED: 'false', RELAY_API_KEY: 'relay-secret' },
    );
    assert.equal((await explicitlyDisabled.json()).depositAddressEnabled, false);
  });

  it('generates validated Relay deposit addresses for EVM and Solana and rejects tampered recipients', async () => {
    const SOL_USDC = 'EPjFWdd5AufqSSqeM2qN1xzybapC8G4wEGGkZwyTDt1v';
    const SOL_REFUND = 'GThUX1Atko4tqhN2NaiTazWSeFWMuiUvfFnyJyUghFMJ';
    const SOL_DEPOSIT = '7TWyMToy7DVxiN19GAj35uj2eVu1LpxtG3auTKmoRraY';
    const REQ_ID = '0x' + '12'.repeat(32);

    const relayResponse = {
      requestId: REQ_ID,
      steps: [
        {
          id: 'deposit',
          kind: 'transaction',
          depositAddress: { address: SOL_DEPOSIT, type: 'open' },
          depositAddressId: 'dep-uuid-1',
        },
      ],
      details: {
        recipient: OWNER,
        timeEstimate: 1,
        totalImpact: { percent: '-0.07' },
        currencyOut: {
          currency: { address: ARB_USDG, symbol: 'USDG', decimals: 6 },
          amount: '99910000',
          amountFormatted: '99.91',
          minimumAmount: '99410000',
        },
      },
      fees: {
        relayer: { amountUsd: '0.07' },
        gas: { amountUsd: '0.001' },
      },
      protocol: {
        v2: {
          orderData: {
            output: { deadline: 1_800_000_000 },
          },
        },
      },
    };

    // Missing Solana refund address is rejected upfront.
    const missingRefund = await worker.fetch(
      new Request('https://app.plether.com/api/bridge/v1/deposit-address', {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({
          originChainId: 792703809,
          originToken: SOL_USDC,
          recipient: OWNER,
        }),
      }),
      { ...workerEnv(), BRIDGE_DEPOSIT_ENABLED: 'true', RELAY_API_KEY: 'relay-secret' },
    );
    assert.equal(missingRefund.status, 400);
    assert.equal((await missingRefund.json()).error.code, 'INVALID_REFUND_ADDRESS');

    // Valid Solana request forwards x-api-key and pins Arbitrum USDG.
    const fetchMock = mockOriginFetch(new Response(JSON.stringify(relayResponse), {
      status: 200,
      headers: { 'Content-Type': 'application/json' },
    }), 5);
    const okResp = await worker.fetch(
      new Request('https://app.plether.com/api/bridge/v1/deposit-address', {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({
          originChainId: 792703809,
          originToken: SOL_USDC,
          recipient: OWNER,
          refundTo: SOL_REFUND,
          amount: '100000000',
        }),
      }),
      { ...workerEnv(), BRIDGE_DEPOSIT_ENABLED: 'true', RELAY_API_KEY: 'relay-secret' },
    );
    assert.equal(okResp.status, 200);
    const [upstreamUrl, options] = fetchMock.mock.calls[0].arguments;
    assert.equal(upstreamUrl.href, 'https://api.relay.link/quote/v3');
    assert.equal(options.headers['x-api-key'], 'relay-secret');
    const sent = JSON.parse(options.body);
    assert.equal(sent.destinationChainId, 42161);
    assert.equal(sent.destinationCurrency, ARB_USDG);
    assert.equal(sent.useDepositAddress, true);
    assert.equal(sent.tradeType, 'EXACT_INPUT');
    assert.equal(sent.refundTo, SOL_REFUND);

    const body = await okResp.json();
    assert.equal(body.provider, 'relay');
    assert.equal(body.depositAddress, SOL_DEPOSIT);
    assert.equal(body.depositAddressType, 'open');
    assert.equal(body.estimatedUsdgAmount, '99910000');

    // Tampered recipient is rejected.
    const tampered = structuredClone(relayResponse);
    tampered.details.recipient = '0x9999999999999999999999999999999999999999';
    mockOriginFetch(new Response(JSON.stringify(tampered), {
      status: 200,
      headers: { 'Content-Type': 'application/json' },
    }), 5);
    const badResp = await worker.fetch(
      new Request('https://app.plether.com/api/bridge/v1/deposit-address', {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({
          originChainId: 792703809,
          originToken: SOL_USDC,
          recipient: OWNER,
          refundTo: SOL_REFUND,
        }),
      }),
      { ...workerEnv(), BRIDGE_DEPOSIT_ENABLED: 'true', RELAY_API_KEY: 'relay-secret' },
    );
    assert.equal(badResp.status, 502);
    assert.equal((await badResp.json()).error.code, 'BRIDGE_QUOTE_VALIDATION_FAILED');
  });

  it('merges regenerated Relay deposit fills from /requests/v3 when /intents/status/v3 is still waiting', async () => {
    const REQ_ID = '0x' + '34'.repeat(32);
    const REGEN_REQ_ID = '0x' + '56'.repeat(32);
    const DEP_ADDR = '0xA3a94f91e9073343589013950D8ceE140651F849';
    const DEST_TX = '0x' + '78'.repeat(32);

    const originalFetch = globalThis.fetch;
    let callIdx = 0;
    globalThis.fetch = async (url) => {
      callIdx += 1;
      if (String(url).includes('/intents/status/v3')) {
        return new Response(JSON.stringify({ status: 'waiting', revertReason: null }), {
          status: 200,
          headers: { 'Content-Type': 'application/json' },
        });
      }
      return new Response(JSON.stringify({
        requests: [
          {
            id: REGEN_REQ_ID,
            status: 'success',
            data: {
              inTxs: [{ hash: SAMPLE_TX_HASH }],
              outTxs: [{ hash: DEST_TX }],
              metadata: {
                currencyOut: {
                  amount: '149880000',
                  currency: { address: ARB_USDG },
                },
              },
            },
          },
        ],
      }), {
        status: 200,
        headers: { 'Content-Type': 'application/json' },
      });
    };

    try {
      const resp = await worker.fetch(
        new Request(`https://app.plether.com/api/bridge/v1/deposit-address/status?requestId=${REQ_ID}&depositAddress=${DEP_ADDR}`),
        { ...workerEnv(), BRIDGE_DEPOSIT_ENABLED: 'false', RELAY_API_KEY: 'relay-secret' },
      );
      assert.equal(resp.status, 200);
      assert.equal(callIdx, 2);
      const body = await resp.json();
      assert.equal(body.status, 'success');
      assert.equal(body.requestId, REGEN_REQ_ID);
      assert.equal(body.originTxHash, SAMPLE_TX_HASH);
      assert.equal(body.destinationTxHash, DEST_TX);
      assert.equal(body.receivedUsdgAmount, '149880000');
    } finally {
      globalThis.fetch = originalFetch;
    }
  });

  it('enforces LI.FI router/spender allowlists, tx.value ceilings, POST origin/size guards, RPC method restrictions, Tron Base58Check, and tx-hash sanitization', async () => {
    const baseQuote = {
      id: 'sec-q1',
      tool: 'across',
      toolDetails: { name: 'Across' },
      action: {
        fromChainId: 8453,
        toChainId: 42161,
        fromToken: { address: BASE_USDC },
        toToken: { address: ARB_USDG },
        fromAmount: '100000000',
        fromAddress: OWNER,
        toAddress: OWNER,
      },
      estimate: {
        toAmount: '99850000',
        toAmountMin: '99350000',
        approvalAddress: '0x1231DEB6f5749EF6cE6943a275A1D3E7486F4EaE',
        executionDuration: 15,
        fromAmountUSD: '100.00',
        toAmountUSD: '99.85',
        gasCosts: [],
        feeCosts: [],
      },
      transactionRequest: {
        chainId: 8453,
        to: '0x1231DEB6f5749EF6cE6943a275A1D3E7486F4EaE',
        data: '0xdeadbeef',
        value: '0x0',
      },
    };

    // 1. Untrusted tx.to rejected.
    const badTarget = structuredClone(baseQuote);
    badTarget.transactionRequest.to = '0x9999999999999999999999999999999999999999';
    mockOriginFetch(new Response(JSON.stringify(badTarget), { status: 200, headers: { 'Content-Type': 'application/json' } }), 5);
    const badTargetResp = await worker.fetch(
      new Request(`https://app.plether.com/api/bridge/v1/quote?fromChain=8453&fromToken=${BASE_USDC}&fromAmount=100000000&fromAddress=${OWNER}`),
      { ...workerEnv(), BRIDGE_DEPOSIT_ENABLED: 'true' },
    );
    assert.equal(badTargetResp.status, 502);
    assert.equal((await badTargetResp.json()).error.code, 'BRIDGE_QUOTE_VALIDATION_FAILED');

    // 2. Untrusted approvalAddress rejected.
    const badSpender = structuredClone(baseQuote);
    badSpender.estimate.approvalAddress = '0x9999999999999999999999999999999999999999';
    mockOriginFetch(new Response(JSON.stringify(badSpender), { status: 200, headers: { 'Content-Type': 'application/json' } }), 5);
    const badSpenderResp = await worker.fetch(
      new Request(`https://app.plether.com/api/bridge/v1/quote?fromChain=8453&fromToken=${BASE_USDC}&fromAmount=100000000&fromAddress=${OWNER}`),
      { ...workerEnv(), BRIDGE_DEPOSIT_ENABLED: 'true' },
    );
    assert.equal(badSpenderResp.status, 502);

    // 3. Excessive tx.value (> 0.05 ETH on Base) rejected.
    const badValue = structuredClone(baseQuote);
    badValue.transactionRequest.value = '1000000000000000000'; // 1 ETH
    mockOriginFetch(new Response(JSON.stringify(badValue), { status: 200, headers: { 'Content-Type': 'application/json' } }), 5);
    const badValueResp = await worker.fetch(
      new Request(`https://app.plether.com/api/bridge/v1/quote?fromChain=8453&fromToken=${BASE_USDC}&fromAmount=100000000&fromAddress=${OWNER}`),
      { ...workerEnv(), BRIDGE_DEPOSIT_ENABLED: 'true' },
    );
    assert.equal(badValueResp.status, 502);

    // 4. Cross-origin POST to /deposit-address rejected with 403.
    const crossOriginDeposit = await worker.fetch(
      new Request('https://app.plether.com/api/bridge/v1/deposit-address', {
        method: 'POST',
        headers: { 'Content-Type': 'application/json', Origin: 'https://evil.example' },
        body: JSON.stringify({ originChainId: 8453, originToken: BASE_USDC, recipient: OWNER }),
      }),
      { ...workerEnv(), BRIDGE_DEPOSIT_ENABLED: 'true', RELAY_API_KEY: 'relay-secret' },
    );
    assert.equal(crossOriginDeposit.status, 403);
    assert.equal((await crossOriginDeposit.json()).error.code, 'FORBIDDEN_ORIGIN');

    // 5. Oversized POST to /deposit-address rejected with 413.
    const oversizedDeposit = await worker.fetch(
      new Request('https://app.plether.com/api/bridge/v1/deposit-address', {
        method: 'POST',
        headers: { 'Content-Type': 'application/json', Origin: 'https://app.plether.com' },
        body: JSON.stringify({ originChainId: 8453, originToken: BASE_USDC, recipient: OWNER, pad: 'x'.repeat(5000) }),
      }),
      { ...workerEnv(), BRIDGE_DEPOSIT_ENABLED: 'true', RELAY_API_KEY: 'relay-secret' },
    );
    assert.equal(oversizedDeposit.status, 413);
    assert.equal((await oversizedDeposit.json()).error.code, 'PAYLOAD_TOO_LARGE');

    // 6. eth_getLogs is blocked on /api/bridge/v1/rpc/:chainId.
    const getLogsResp = await worker.fetch(
      new Request('https://app.plether.com/api/bridge/v1/rpc/8453', {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({ jsonrpc: '2.0', id: 1, method: 'eth_getLogs', params: [] }),
      }),
      { ...workerEnv(), BRIDGE_RPC_URL_8453: 'https://rpc.example' },
    );
    assert.equal(getLogsResp.status, 403);
    assert.equal((await getLogsResp.json()).error.code, 'RPC_METHOD_NOT_ALLOWED');

    // 7. Invalid Tron Base58Check typo (1 char flipped) rejected upfront.
    const badTronRefund = await worker.fetch(
      new Request('https://app.plether.com/api/bridge/v1/deposit-address', {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({
          originChainId: 728126428,
          originToken: 'TR7NHqjeKQxGTCi8q8ZY4pL8otSzgjLj6t',
          recipient: OWNER,
          refundTo: 'TRpLooMdduhyZ1ggyyfutnVUKb8Y9iaHTw',
        }),
      }),
      { ...workerEnv(), BRIDGE_DEPOSIT_ENABLED: 'true', RELAY_API_KEY: 'relay-secret' },
    );
    assert.equal(badTronRefund.status, 400);
    assert.equal((await badTronRefund.json()).error.code, 'INVALID_REFUND_ADDRESS');

    // 8. LI.FI status strips untrusted upstream txLink URLs.
    mockOriginFetch(new Response(JSON.stringify({
      status: 'DONE',
      substatus: 'COMPLETED',
      sending: { txHash: SAMPLE_TX_HASH, chainId: 8453, txLink: 'https://phishing.example/tx/1' },
      receiving: { txHash: SAMPLE_TX_HASH, chainId: 42161, txLink: 'https://phishing.example/tx/2' },
    }), { status: 200, headers: { 'Content-Type': 'application/json' } }), 5);
    const statusResp = await worker.fetch(
      new Request(`https://app.plether.com/api/bridge/v1/status?txHash=${SAMPLE_TX_HASH}&fromChain=8453&bridge=across`),
      { ...workerEnv(), BRIDGE_DEPOSIT_ENABLED: 'true' },
    );
    assert.equal(statusResp.status, 200);
    const statusBody = await statusResp.json();
    assert.equal(statusBody.sending.txLink, undefined);
    assert.equal(statusBody.receiving.txLink, undefined);
  });
});

describe('Referral attribution capture and edge-cache safety', () => {
  it('verifies ?ref= and /r/<code> before setting *.plether.com cookie and preserves existing cookies on 404/503', async () => {
    let nextStatus = 200;
    mock.method(globalThis, 'fetch', async () =>
      new Response(JSON.stringify({ data: { code: 'k7m4p9x2' } }), { status: nextStatus }),
    );

    const mainnetOk = await worker.fetch(
      new Request('https://app.plether.com/vaults?ref=K7M4P9X2&utm=1'),
      workerEnv(),
    );
    assert.equal(mainnetOk.status, 302);
    assert.equal(mainnetOk.headers.get('Location'), 'https://app.plether.com/vaults?utm=1');
    assert.match(
      mainnetOk.headers.get('Set-Cookie') ?? '',
      /^plether_ref=k7m4p9x2; Domain=plether\.com; Path=\/; Max-Age=2592000; Secure; SameSite=Lax$/,
    );
    assert.equal(mainnetOk.headers.get('Cache-Control'), 'private, no-store, max-age=0');

    nextStatus = 404;
    const invalidRes = await worker.fetch(
      new Request('https://app.plether.com/?ref=nonexistent99', {
        headers: { Cookie: 'plether_ref=k7m4p9x2' },
      }),
      workerEnv(),
    );
    assert.equal(invalidRes.status, 302);
    assert.equal(invalidRes.headers.get('Location'), 'https://app.plether.com/');
    assert.equal(invalidRes.headers.get('Set-Cookie'), null);

    nextStatus = 503;
    const outageWithCookie = await worker.fetch(
      new Request('https://app.plether.com/?ref=othercode', {
        headers: { Cookie: 'plether_ref=k7m4p9x2' },
      }),
      workerEnv(),
    );
    assert.equal(outageWithCookie.status, 302);
    assert.equal(outageWithCookie.headers.get('Set-Cookie'), null);

    nextStatus = 200;
    const sepoliaShort = await worker.fetch(
      new Request('https://app.sepolia.plether.com/r/partner_1'),
      workerEnv(),
    );
    assert.equal(sepoliaShort.status, 302);
    assert.equal(sepoliaShort.headers.get('Location'), 'https://app.sepolia.plether.com/');
    assert.match(
      sepoliaShort.headers.get('Set-Cookie') ?? '',
      /^plether_ref_sepolia=partner_1; Domain=sepolia\.plether\.com;/,
    );
  });
});
