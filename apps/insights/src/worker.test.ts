// @vitest-environment node

import { readFileSync } from 'node:fs'
import { afterEach, describe, expect, it, vi } from 'vitest'
import type { MacroManifest } from './macro/types'

// @ts-expect-error -- the Pages Worker is deployed as a standalone JavaScript entry point.
import worker, { resetOgFontCache, setSvgToPngRenderer } from '../public/_worker.js'

const apiRequest = () => new Request('https://insights.plether.com/api/insights/v1/status?fresh=true')
const assets = { fetch: vi.fn().mockResolvedValue(new Response('asset')) }

type ProxyFetchOptions = {
  cache?: RequestCache
  cf?: {
    cacheEverything: boolean
    cacheTtlByStatus: Record<string, number>
  }
  headers?: Headers
  redirect?: RequestRedirect
}

function proxiedFetchOptions(fetchMock: ReturnType<typeof vi.fn>): ProxyFetchOptions {
  return fetchMock.mock.calls[0]?.[1] as ProxyFetchOptions
}

afterEach(() => {
  setSvgToPngRenderer(null)
  resetOgFontCache()
  vi.unstubAllGlobals()
  vi.clearAllMocks()
})

describe('Cloudflare Pages Worker', () => {
  it('serves the mutable Divisions publication without retaining browser caches', async () => {
    const response = await worker.fetch(new Request('https://insights.plether.com/divisions/current.json'), { ASSETS: assets })
    expect(response.headers.get('cache-control')).toBe('no-store')
    expect(response.status).toBe(200)
  })
  it('returns 404 when Pages serves the SPA for a missing Divisions publication', async () => {
    const htmlAssets = { fetch: vi.fn().mockResolvedValue(new Response('<html>SPA</html>', { headers: { 'Content-Type': 'text/html; charset=utf-8' } })) }
    const response = await worker.fetch(new Request('https://insights.plether.com/divisions/current.json'), { ASSETS: htmlAssets })
    expect(response.status).toBe(404)
    expect(response.headers.get('cache-control')).toBe('no-store')
    expect(htmlAssets.fetch).toHaveBeenCalledTimes(1)
  })
  it('returns a controlled error when the backend binding is missing', async () => {
    const fetchMock = vi.fn()
    vi.stubGlobal('fetch', fetchMock)

    const response = await worker.fetch(apiRequest(), { ASSETS: assets })

    expect(response.status).toBe(502)
    await expect(response.json()).resolves.toEqual({
      error: {
        code: 'backend_not_configured',
        message: 'Insights backend is not configured.',
      },
    })
    expect(response.headers.get('content-security-policy')).toContain("default-src 'self'")
    expect(fetchMock).not.toHaveBeenCalled()
  })

  it.each([
    'http://internal-alb.example.com',
    'not a URL',
    'https://api.example.com/base-path',
    'https://user:password@api.example.com',
  ])('fails closed for invalid backend binding %s', async (configuredOrigin) => {
    const fetchMock = vi.fn()
    vi.stubGlobal('fetch', fetchMock)

    const response = await worker.fetch(apiRequest(), {
      INSIGHTS_BACKEND_URL: configuredOrigin,
      ASSETS: assets,
    })

    expect(response.status).toBe(502)
    await expect(response.json()).resolves.toEqual({
      error: {
        code: 'backend_configuration_invalid',
        message: 'Insights backend configuration is invalid.',
      },
    })
    expect(fetchMock).not.toHaveBeenCalled()
  })

  it('proxies only a valid HTTPS origin and preserves backend response metadata', async () => {
    const fetchMock = vi.fn().mockResolvedValue(
      Response.json(
        { healthy: true },
        { headers: { 'Cache-Control': 'no-store' } },
      ),
    )
    vi.stubGlobal('fetch', fetchMock)

    const response = await worker.fetch(apiRequest(), {
      INSIGHTS_BACKEND_URL: 'https://backend.example.com/',
      ASSETS: assets,
    })

    expect(fetchMock).toHaveBeenCalledOnce()
    expect(String(fetchMock.mock.calls[0]?.[0])).toBe(
      'https://backend.example.com/api/insights/v1/status?fresh=true',
    )
    expect(proxiedFetchOptions(fetchMock).cf).toEqual({
      cacheEverything: true,
      cacheTtlByStatus: {
        '200-299': 30,
        '300-599': -1,
      },
    })
    expect(response.headers.get('cache-control')).toBe('no-store')
    expect(response.headers.get('x-content-type-options')).toBe('nosniff')
    await expect(response.json()).resolves.toEqual({ healthy: true })
  })

  it.each([
    ['/api/insights/v1/status', 30],
    ['/api/insights/v1/overview', 15],
    ['/api/insights/v1/market/exposure', 15],
    ['/api/insights/v1/market/fad-risk', 15],
    ['/api/insights/v1/execution/quality', 15],
    ['/api/insights/v1/execution/trades?limit=25', 15],
    ['/api/insights/v1/execution/events?limit=50', 15],
    ['/api/insights/v1/keepers/status', 15],
    ['/api/insights/v1/keepers/activity?limit=25', 15],
    [`/api/insights/v1/keepers/0x${'b'.repeat(40)}`, 15],
    ['/api/insights/v1/sponsored/status', 15],
    ['/api/insights/v1/sponsored/operations?limit=50', 15],
    ['/api/insights/v1/liquidity/settlements', 30],
    ['/api/insights/v1/liquidity/forensics', 30],
    ['/api/insights/v1/liquidity/efficiency', 30],
    ['/api/insights/v1/liquidity/solvency', 30],
    ['/api/insights/v1/liquidity/attribution', 30],
    ['/api/insights/v1/liquidity/attribution?range=30d', 30],
    ['/api/insights/v1/liquidity/attribution?range=90d', 30],
    ['/api/insights/v1/liquidity/events?limit=50', 15],
    ['/api/insights/v1/liquidity/epochs/498776', 30],
    ['/api/insights/v1/protocol/manifest', 60],
    ['/api/insights/v1/protocol/events?limit=50', 15],
    ['/api/insights/v1/infra/status', 15],
    [`/api/insights/v1/wallets/0x${'a'.repeat(40)}/summary`, 15],
    [`/api/insights/v1/wallets/0x${'a'.repeat(40)}/events?limit=60`, 15],
    [`/api/insights/v1/divisions/wallets/0x${'a'.repeat(40)}`, 15],
    ['/api/insights/v1/divisions/stats', 15],
    ['/api/insights/v1/divisions/traders', 15],
    ['/api/insights/v1/divisions/live', 15],
    ['/api/insights/v1/divisions/live/summary', 15],
    ['/api/insights/v1/divisions/current', 15],
    ['/api/insights/v1/divisions/history?week=1791752400', 15],
    ['/api/insights/v1/competitions/summer-2026/leaderboard?limit=50', 15],
    ['/api/insights/v1/competitions/summer-2026/wallets/0x1234', 15],
  ])('edge-caches successful public reads for %s for %i seconds', async (path, cacheTtl) => {
    const fetchMock = vi.fn().mockResolvedValue(Response.json({ ok: true }))
    vi.stubGlobal('fetch', fetchMock)

    await worker.fetch(new Request(`https://insights.plether.com${path}`), {
      INSIGHTS_BACKEND_URL: 'https://backend.example.com',
      ASSETS: assets,
    })

    expect(proxiedFetchOptions(fetchMock).cf).toEqual({
      cacheEverything: true,
      cacheTtlByStatus: {
        '200-299': cacheTtl,
        '300-599': -1,
      },
    })
  })

  it('does not cache current competition metadata across registration boundaries', async () => {
    const fetchMock = vi.fn().mockResolvedValue(Response.json({ ok: true }))
    vi.stubGlobal('fetch', fetchMock)

    const response = await worker.fetch(new Request('https://insights.plether.com/api/insights/v1/competitions/current'), {
      INSIGHTS_BACKEND_URL: 'https://backend.example.com',
      ASSETS: assets,
    })

    expect(proxiedFetchOptions(fetchMock).cf).toBeUndefined()
    expect(proxiedFetchOptions(fetchMock).cache).toBe('no-store')
    expect(proxiedFetchOptions(fetchMock).headers?.get('cache-control')).toBe(
      'no-store',
    )
    expect(response.headers.get('cache-control')).toBe('no-store')
  })

  it('uses the same cache policy for HEAD reads', async () => {
    const fetchMock = vi.fn().mockResolvedValue(new Response(null))
    vi.stubGlobal('fetch', fetchMock)

    await worker.fetch(
      new Request('https://insights.plether.com/api/insights/v1/status', { method: 'HEAD' }),
      {
        INSIGHTS_BACKEND_URL: 'https://backend.example.com',
        INSIGHTS_REGISTRATION_PUBLIC_ORIGIN: 'https://insights.plether.com',
        ASSETS: assets,
      },
    )

    expect(proxiedFetchOptions(fetchMock).cf?.cacheTtlByStatus['200-299']).toBe(30)
  })

  it.each([
    ['POST', '/api/insights/v1/status'],
    ['POST', '/api/insights/v1/overview'],
    ['POST', '/api/insights/v1/protocol/events'],
    ['GET', '/api/insights/v1/wallets/not-an-address/summary'],
    ['GET', '/api/insights/v1/wallets/not-an-address/events'],
    ['GET', '/api/insights/v1/competitions/summer-2026/activity'],
  ])('does not enable edge caching for %s %s', async (method, path) => {
    const fetchMock = vi.fn().mockResolvedValue(Response.json({ ok: true }))
    vi.stubGlobal('fetch', fetchMock)

    await worker.fetch(new Request(`https://insights.plether.com${path}`, { method }), {
      INSIGHTS_BACKEND_URL: 'https://backend.example.com',
      ASSETS: assets,
    })

    expect(proxiedFetchOptions(fetchMock).cf).toBeUndefined()
    expect(proxiedFetchOptions(fetchMock).cache).toBe('no-store')
  })

  it.each<[string, string, boolean]>([
    ['Cookie', '__Host-plether_registration=opaque-session', false],
    ['Authorization', 'Bearer browser-token', false],
    ['Range', 'bytes=0-99', true],
  ])(
    'bypasses public edge caching when %s is present',
    async (headerName, headerValue, forwarded) => {
      const fetchMock = vi.fn().mockResolvedValue(Response.json({ ok: true }))
      vi.stubGlobal('fetch', fetchMock)

      // The anonymous request must be cacheable, otherwise a missing bypass
      // guard would be indistinguishable from an endpoint with no cache TTL.
      await worker.fetch(apiRequest(), {
        INSIGHTS_BACKEND_URL: 'https://backend.example.com',
        ASSETS: assets,
      })
      expect(proxiedFetchOptions(fetchMock).cf?.cacheTtlByStatus['200-299']).toBe(30)
      expect(proxiedFetchOptions(fetchMock).cache).toBeUndefined()
      fetchMock.mockClear()

      await worker.fetch(
        new Request(
          apiRequest().url,
          { headers: { [headerName]: headerValue } },
        ),
        {
          INSIGHTS_BACKEND_URL: 'https://backend.example.com',
          ASSETS: assets,
        },
      )

      const options = proxiedFetchOptions(fetchMock)
      expect(options.cf).toBeUndefined()
      expect(options.cache).toBe('no-store')
      expect(options.headers?.has(headerName)).toBe(forwarded)
    },
  )

  it('fails closed when the registration origin secret is missing', async () => {
    const fetchMock = vi.fn()
    vi.stubGlobal('fetch', fetchMock)

    const response = await worker.fetch(
      new Request(
        'https://insights.plether.com/api/insights/v1/competitions/testnet-trading-2026-09/registrations/session',
        {
          method: 'POST',
          headers: { Origin: 'https://insights.plether.com' },
        },
      ),
      {
        INSIGHTS_BACKEND_URL: 'https://backend.example.com',
        INSIGHTS_REGISTRATION_PUBLIC_ORIGIN: 'https://insights.plether.com',
        ASSETS: assets,
      },
    )

    expect(response.status).toBe(502)
    expect(response.headers.get('cache-control')).toBe('private, no-store, max-age=0')
    await expect(response.json()).resolves.toEqual({
      error: {
        code: 'registration_proxy_not_configured',
        message: 'Insights registration proxy is not configured.',
      },
    })
    expect(fetchMock).not.toHaveBeenCalled()
  })

  it('authenticates registration requests at the edge and forwards session context', async () => {
    const fetchMock = vi.fn().mockResolvedValue(Response.json({ ok: true }))
    vi.stubGlobal('fetch', fetchMock)

    await worker.fetch(
      new Request(
        'https://insights.plether.com/api/insights/v1/competitions/testnet-trading-2026-09/registrations/session',
        {
          method: 'POST',
          headers: {
            Cookie: '__Host-plether_registration=opaque-session',
            Origin: 'https://insights.plether.com',
            'X-Registration-CSRF': 'csrf-value',
            'X-Plether-Registration-Origin': 'browser-supplied-value',
            'X-Forwarded-Host': 'attacker.example.com',
            'X-Forwarded-Proto': 'http',
          },
        },
      ),
      {
        INSIGHTS_BACKEND_URL: 'https://backend.example.com',
        INSIGHTS_REGISTRATION_PUBLIC_ORIGIN: 'https://insights.plether.com',
        INSIGHTS_REGISTRATION_ORIGIN_TOKEN: 'trusted-pages-secret',
        ASSETS: assets,
      },
    )

    const options = proxiedFetchOptions(fetchMock)
    expect(options.cf).toBeUndefined()
    expect(options.cache).toBe('no-store')
    expect(options.redirect).toBe('manual')
    expect(options.headers?.get('cache-control')).toBe('no-store')
    expect(options.headers?.get('pragma')).toBe('no-cache')
    expect(options.headers?.get('cookie')).toBe(
      '__Host-plether_registration=opaque-session',
    )
    expect(options.headers?.get('origin')).toBe('https://insights.plether.com')
    expect(options.headers?.get('x-registration-csrf')).toBe('csrf-value')
    expect(options.headers?.get('x-plether-registration-origin')).toBe(
      'trusted-pages-secret',
    )
    expect(options.headers?.get('x-forwarded-host')).toBe('insights.plether.com')
    expect(options.headers?.get('x-forwarded-proto')).toBe('https')
  })

  it('proxies Divisions registration with the same origin protection', async () => {
    const fetchMock = vi.fn().mockResolvedValue(Response.json({ registration: {} }))
    vi.stubGlobal('fetch', fetchMock)
    const url = 'https://insights.plether.com/api/insights/v1/divisions/registrations/session'
    const env = {
      INSIGHTS_BACKEND_URL: 'https://backend.example.com',
      INSIGHTS_REGISTRATION_PUBLIC_ORIGIN: 'https://insights.plether.com',
      INSIGHTS_REGISTRATION_ORIGIN_TOKEN: 'trusted-pages-secret',
      ASSETS: assets,
    }
    const response = await worker.fetch(new Request(url, {
      method: 'POST', headers: { Origin: 'https://insights.plether.com' },
    }), env)
    expect(response.status).toBe(200)
    expect(response.headers.get('cache-control')).toBe('private, no-store, max-age=0')
    expect(proxiedFetchOptions(fetchMock).headers?.get('x-plether-registration-origin')).toBe('trusted-pages-secret')

    fetchMock.mockClear()
    const rejected = await worker.fetch(new Request(url, {
      method: 'POST', headers: { Origin: 'https://app.sepolia.plether.com' },
    }), env)
    expect(rejected.status).toBe(403)
    expect(fetchMock).not.toHaveBeenCalled()
  })

  it('permits only the canonical Discord callback redirect', async () => {
    const fetchMock = vi.fn().mockResolvedValue(new Response(null, {
      status: 303, headers: { Location: 'https://insights.plether.com/register' },
    }))
    vi.stubGlobal('fetch', fetchMock)
    const url = 'https://insights.plether.com/api/insights/v1/divisions/registrations/discord/callback?code=provider-code&state=opaque'
    const env = {
      INSIGHTS_BACKEND_URL: 'https://backend.example.com',
      INSIGHTS_REGISTRATION_PUBLIC_ORIGIN: 'https://insights.plether.com',
      INSIGHTS_REGISTRATION_ORIGIN_TOKEN: 'trusted-pages-secret',
      ASSETS: assets,
    }
    expect((await worker.fetch(new Request(url, { headers: { 'Sec-Fetch-Site': 'cross-site' } }), env)).status).toBe(303)
    fetchMock.mockResolvedValue(new Response(null, {
      status: 303, headers: { Location: 'https://insights.plether.com/register?code=leaked' },
    }))
    expect((await worker.fetch(new Request(url), env)).status).toBe(502)
  })

  it.each([
    ['a sibling Plether origin', { Origin: 'https://app.sepolia.plether.com' }],
    ['an opaque origin', { Origin: 'null' }],
    ['a missing mutation origin', { 'Sec-Fetch-Site': 'same-origin' }],
  ])('rejects %s before injecting the registration credential', async (_, headers) => {
    const fetchMock = vi.fn()
    vi.stubGlobal('fetch', fetchMock)

    const response = await worker.fetch(
      new Request(
        'https://insights.plether.com/api/insights/v1/competitions/testnet-trading-2026-09/registrations/x/authorize',
        { method: 'POST', headers },
      ),
      {
        INSIGHTS_BACKEND_URL: 'https://backend.example.com',
        INSIGHTS_REGISTRATION_PUBLIC_ORIGIN: 'https://insights.plether.com',
        INSIGHTS_REGISTRATION_ORIGIN_TOKEN: 'trusted-pages-secret',
        ASSETS: assets,
      },
    )

    expect(response.status).toBe(403)
    expect(response.headers.get('cache-control')).toBe('private, no-store, max-age=0')
    expect(fetchMock).not.toHaveBeenCalled()
  })

  it.each([
    ['Fetch Metadata', { 'Sec-Fetch-Site': 'same-origin' }],
    [
      'a same-origin Referer',
      { Referer: 'https://insights.plether.com/competitions/testnet-trading-2026-09/register' },
    ],
  ])('accepts a same-origin registration GET proven by %s', async (_, headers) => {
    const fetchMock = vi.fn().mockResolvedValue(Response.json({ ok: true }))
    vi.stubGlobal('fetch', fetchMock)

    const response = await worker.fetch(
      new Request(
        'https://insights.plether.com/api/insights/v1/competitions/testnet-trading-2026-09/registrations/session',
        { headers },
      ),
      {
        INSIGHTS_BACKEND_URL: 'https://backend.example.com',
        INSIGHTS_REGISTRATION_PUBLIC_ORIGIN: 'https://insights.plether.com',
        INSIGHTS_REGISTRATION_ORIGIN_TOKEN: 'trusted-pages-secret',
        ASSETS: assets,
      },
    )

    expect(response.status).toBe(200)
    expect(proxiedFetchOptions(fetchMock).headers?.get('origin')).toBe(
      'https://insights.plether.com',
    )
  })

  it.each([
    ['cross-site Fetch Metadata', { 'Sec-Fetch-Site': 'cross-site' }],
    [
      'a sibling-site Referer',
      { Referer: 'https://app.sepolia.plether.com/competition' },
    ],
    ['no browser provenance', {}],
  ])('rejects an Origin-less registration GET with %s', async (_, headers) => {
    const fetchMock = vi.fn()
    vi.stubGlobal('fetch', fetchMock)

    const response = await worker.fetch(
      new Request(
        'https://insights.plether.com/api/insights/v1/competitions/testnet-trading-2026-09/registrations/session',
        { headers },
      ),
      {
        INSIGHTS_BACKEND_URL: 'https://backend.example.com',
        INSIGHTS_REGISTRATION_PUBLIC_ORIGIN: 'https://insights.plether.com',
        INSIGHTS_REGISTRATION_ORIGIN_TOKEN: 'trusted-pages-secret',
        ASSETS: assets,
      },
    )

    expect(response.status).toBe(403)
    expect(fetchMock).not.toHaveBeenCalled()
  })

  it('preserves the fixed callback redirect and multiple cookies while forcing no-store', async () => {
    const backendHeaders = new Headers({
      'Cache-Control': 'public, max-age=300',
      Location:
        'https://insights.plether.com/competitions/testnet-trading-2026-09/register',
    })
    backendHeaders.append(
      'Set-Cookie',
      '__Host-plether_registration=rotated; Path=/; Secure; HttpOnly; SameSite=Lax',
    )
    backendHeaders.append(
      'Set-Cookie',
      '__Host-plether_oauth=cleared; Path=/; Secure; HttpOnly; SameSite=Lax; Max-Age=0',
    )
    const fetchMock = vi.fn().mockResolvedValue(
      new Response(null, {
        status: 303,
        headers: backendHeaders,
      }),
    )
    vi.stubGlobal('fetch', fetchMock)

    const response = await worker.fetch(
      new Request(
        'https://insights.plether.com/api/insights/v1/competitions/testnet-trading-2026-09/registrations/x/callback?code=provider-code&state=opaque',
        { headers: { Origin: 'https://x.com', 'Sec-Fetch-Site': 'cross-site' } },
      ),
      {
        INSIGHTS_BACKEND_URL: 'https://backend.example.com',
        INSIGHTS_REGISTRATION_PUBLIC_ORIGIN: 'https://insights.plether.com',
        INSIGHTS_REGISTRATION_ORIGIN_TOKEN: 'trusted-pages-secret',
        ASSETS: assets,
      },
    )

    expect(response.status).toBe(303)
    expect(response.headers.get('location')).toBe(
      'https://insights.plether.com/competitions/testnet-trading-2026-09/register',
    )
    expect(response.headers.get('set-cookie')).toContain(
      '__Host-plether_registration=rotated',
    )
    expect(response.headers.get('set-cookie')).toContain(
      '__Host-plether_oauth=cleared',
    )
    const responseCookies = (
      response.headers as Headers & { getSetCookie: () => string[] }
    ).getSetCookie()
    expect(responseCookies).toHaveLength(2)
    expect(responseCookies[0]).toContain('__Host-plether_registration=rotated')
    expect(responseCookies[1]).toContain('__Host-plether_oauth=cleared')
    expect(response.headers.get('cache-control')).toBe('private, no-store, max-age=0')
    expect(response.headers.get('pragma')).toBe('no-cache')
    expect(response.headers.get('referrer-policy')).toBe('no-referrer')
    expect(proxiedFetchOptions(fetchMock).headers?.get('origin')).toBe(
      'https://insights.plether.com',
    )
  })

  it.each([
    'https://attacker.example/register',
    'https://insights.plether.com/competitions/testnet-trading-2026-09/register?code=reflected',
    'https://insights.plether.com/competitions/another-slug/register',
  ])('rejects an unsafe registration callback redirect to %s', async (location) => {
    const fetchMock = vi.fn().mockResolvedValue(
      new Response(null, { status: 303, headers: { Location: location } }),
    )
    vi.stubGlobal('fetch', fetchMock)

    const response = await worker.fetch(
      new Request(
        'https://insights.plether.com/api/insights/v1/competitions/testnet-trading-2026-09/registrations/x/callback?code=provider-code&state=opaque',
      ),
      {
        INSIGHTS_BACKEND_URL: 'https://backend.example.com',
        INSIGHTS_REGISTRATION_PUBLIC_ORIGIN: 'https://insights.plether.com',
        INSIGHTS_REGISTRATION_ORIGIN_TOKEN: 'trusted-pages-secret',
        ASSETS: assets,
      },
    )

    expect(response.status).toBe(502)
    expect(response.headers.get('cache-control')).toBe('private, no-store, max-age=0')
    await expect(response.json()).resolves.toEqual({
      error: {
        code: 'registration_redirect_invalid',
        message: 'Insights registration backend returned an invalid redirect.',
      },
    })
  })

  it.each([
    ['POST', 'session'],
    ['GET', 'x/callback?code=provider-code&state=opaque'],
  ])('rejects preview-host registration %s %s before exposing the origin credential', async (method, path) => {
    const fetchMock = vi.fn().mockResolvedValue(Response.json({ ok: true }))
    vi.stubGlobal('fetch', fetchMock)

    const response = await worker.fetch(
      new Request(
        `https://deployment.plether-insights.pages.dev/api/insights/v1/competitions/testnet-trading-2026-09/registrations/${path}`,
        // Supply valid browser provenance so only the preview-host binding
        // rejects this request. OAuth callbacks bypass that provenance gate.
        { method, headers: { Origin: 'https://insights.plether.com' } },
      ),
      {
        INSIGHTS_BACKEND_URL: 'https://backend.example.com',
        INSIGHTS_REGISTRATION_PUBLIC_ORIGIN: 'https://insights.plether.com',
        INSIGHTS_REGISTRATION_ORIGIN_TOKEN: 'trusted-pages-secret',
        ASSETS: assets,
      },
    )

    expect(response.status).toBe(403)
    expect(response.headers.get('cache-control')).toBe('private, no-store, max-age=0')
    await expect(response.json()).resolves.toEqual({
      error: {
        code: 'registration_origin_not_allowed',
        message: 'Registration is not available on this origin.',
      },
    })
    expect(fetchMock).not.toHaveBeenCalled()
  })

  it('never forwards a browser-supplied registration origin credential elsewhere', async () => {
    const fetchMock = vi.fn().mockResolvedValue(Response.json({ ok: true }))
    vi.stubGlobal('fetch', fetchMock)

    await worker.fetch(
      new Request('https://insights.plether.com/api/insights/v1/status', {
        headers: { 'X-Plether-Registration-Origin': 'browser-supplied-value' },
      }),
      {
        INSIGHTS_BACKEND_URL: 'https://backend.example.com',
        INSIGHTS_REGISTRATION_ORIGIN_TOKEN: 'trusted-pages-secret',
        ASSETS: assets,
      },
    )

    expect(
      proxiedFetchOptions(fetchMock).headers?.has('x-plether-registration-origin'),
    ).toBe(false)
  })

  it('applies immutable caching and security headers to hashed assets', async () => {
    const jsAssets = {
      fetch: vi.fn().mockResolvedValue(
        new Response('export default 1;', {
          status: 200,
          headers: { 'Content-Type': 'application/javascript; charset=utf-8' },
        }),
      ),
    }
    const response = await worker.fetch(
      new Request('https://insights.plether.com/assets/app-HASH.js'),
      { ASSETS: jsAssets },
    )

    expect(response.status).toBe(200)
    expect(response.headers.get('cache-control')).toBe('public, max-age=31536000, immutable')
    expect(response.headers.get('x-frame-options')).toBe('DENY')
    const csp = response.headers.get('content-security-policy') ?? ''
    expect(csp).toContain('https://challenges.cloudflare.com')
    expect(csp).toContain('connect-src \'self\' https://auth.privy.io')
    expect(csp).toMatch(/connect-src [^;]*https:\/\/eu\.i\.posthog\.com(?: |;)/)
    expect(csp).not.toMatch(/script-src [^;]*posthog/)
    expect(csp).toContain('https://*.rpc.privy.systems')
    expect(csp).toContain('https://explorer-api.walletconnect.com')
    expect(csp).toContain('wss://relay.walletconnect.com')
    expect(csp).toContain('https://verify.walletconnect.com')
    expect(csp).toContain('https://verify.walletconnect.org')
    expect(csp).not.toContain('web3modal.org')
    expect(csp).not.toContain('fonts.reown.com')
    expect(csp).not.toContain('secure.walletconnect.org')
    expect(csp).not.toContain('wasm-unsafe-eval')
    expect(csp.match(/https:\/\/\*\.[^; ]+/g)).toEqual(['https://*.rpc.privy.systems'])
  })

  it.each([
    '/assets/index-HASH.js',
    '/assets/index-HASH.css',
    '/assets/perpsContractAbis-HASH.js',
    '/favicon.svg',
    '/og/default.png',
    '/og/default-plum.png',
  ])('returns uncacheable 404 when Pages serves SPA HTML fallback for missing static asset %s', async (assetPath) => {
    const htmlAssets = {
      fetch: vi.fn().mockResolvedValue(
        new Response('<!doctype html><html><body>SPA</body></html>', {
          status: 200,
          headers: { 'Content-Type': 'text/html; charset=utf-8' },
        }),
      ),
    }

    const response = await worker.fetch(
      new Request(`https://insights.plether.com${assetPath}`),
      { ASSETS: htmlAssets },
    )

    expect(response.status).toBe(404)
    expect(response.headers.get('cache-control')).toBe('no-store')
    expect(response.headers.get('content-type')).toBeNull()
    expect(htmlAssets.fetch).toHaveBeenCalledTimes(1)
  })

  it('never caches 404 responses for missing hashed assets as immutable', async () => {
    const missingAssets = {
      fetch: vi.fn().mockResolvedValue(new Response(null, { status: 404 })),
    }

    const response = await worker.fetch(
      new Request('https://insights.plether.com/assets/stale-chunk-HASH.js'),
      { ASSETS: missingAssets },
    )

    expect(response.status).toBe(404)
    expect(response.headers.get('cache-control')).toBe('no-store')
    expect(missingAssets.fetch).toHaveBeenCalledTimes(1)
  })

  it.each([520, 522, 524, 525])('retries an idempotent GET once on Cloudflare origin status %i', async (originStatus) => {
    const fetchMock = vi.fn()
      .mockResolvedValueOnce(new Response('origin error', { status: originStatus }))
      .mockResolvedValueOnce(Response.json({ healthy: true }))
    vi.stubGlobal('fetch', fetchMock)

    const response = await worker.fetch(apiRequest(), {
      INSIGHTS_BACKEND_URL: 'https://backend.example.com',
      ASSETS: assets,
    })

    expect(response.status).toBe(200)
    await expect(response.json()).resolves.toEqual({ healthy: true })
    expect(fetchMock).toHaveBeenCalledTimes(2)
  })

  it('retries an idempotent GET once on transport failure and recovers', async () => {
    const fetchMock = vi.fn()
      .mockRejectedValueOnce(new Error('socket hang up'))
      .mockResolvedValueOnce(Response.json({ healthy: true }))
    vi.stubGlobal('fetch', fetchMock)

    const response = await worker.fetch(apiRequest(), {
      INSIGHTS_BACKEND_URL: 'https://backend.example.com',
      ASSETS: assets,
    })

    expect(response.status).toBe(200)
    await expect(response.json()).resolves.toEqual({ healthy: true })
    expect(fetchMock).toHaveBeenCalledTimes(2)
  })

  it('returns a controlled 503 with security headers when both origin attempts fail', async () => {
    vi.spyOn(console, 'error').mockImplementation(() => undefined)
    const fetchMock = vi.fn().mockRejectedValue(new Error('origin timeout'))
    vi.stubGlobal('fetch', fetchMock)

    const response = await worker.fetch(apiRequest(), {
      INSIGHTS_BACKEND_URL: 'https://backend.example.com',
      ASSETS: assets,
    })

    expect(response.status).toBe(503)
    expect(response.headers.get('cache-control')).toBe('no-store')
    expect(response.headers.get('retry-after')).toBe('1')
    expect(response.headers.get('x-frame-options')).toBe('DENY')
    await expect(response.json()).resolves.toEqual({
      error: {
        code: 'edge_proxy_unavailable',
        message: 'The edge proxy is temporarily unavailable.',
      },
    })
    expect(fetchMock).toHaveBeenCalledTimes(2)
  })

  it('never retries OAuth callbacks or POST mutations', async () => {
    vi.spyOn(console, 'error').mockImplementation(() => undefined)
    const fetchMock = vi.fn().mockRejectedValue(new Error('origin reset'))
    vi.stubGlobal('fetch', fetchMock)
    const env = {
      INSIGHTS_BACKEND_URL: 'https://backend.example.com',
      INSIGHTS_REGISTRATION_PUBLIC_ORIGIN: 'https://insights.plether.com',
      INSIGHTS_REGISTRATION_ORIGIN_TOKEN: 'trusted-pages-secret',
      ASSETS: assets,
    }

    const callbackResponse = await worker.fetch(
      new Request(
        'https://insights.plether.com/api/insights/v1/divisions/registrations/discord/callback?code=provider-code&state=opaque',
        { headers: { 'Sec-Fetch-Site': 'cross-site' } },
      ),
      env,
    )
    const postResponse = await worker.fetch(
      new Request(
        'https://insights.plether.com/api/insights/v1/divisions/registrations/session',
        { method: 'POST', headers: { Origin: 'https://insights.plether.com' } },
      ),
      env,
    )

    expect(callbackResponse.status).toBe(503)
    expect(postResponse.status).toBe(503)
    expect(fetchMock).toHaveBeenCalledTimes(2)
  })
})

describe('OpenGraph thumbnails and HTML meta rewriting', () => {
  const wallet = '0xfe2c91e9d193a5de484f6b4a7cca3dc05a3533c2'
  const txHash = `0x${'a'.repeat(64)}`
  const tradeId = `${txHash}:12`
  const baseHtml = `<!doctype html><html><head><meta charset="UTF-8" /><meta name="description" content="old" /><meta property="og:title" content="Plether Insights" /><meta name="twitter:card" content="summary" /><title>Old</title></head><body><div id="root"></div></body></html>`

  const spaAssets = () => ({
    fetch: vi.fn(async (input: RequestInfo | URL) => {
      const target = typeof input === 'string' ? input : input instanceof URL ? input.toString() : input.url
      const pathname = new URL(target).pathname
      if (pathname === '/og/default.png' || pathname === '/og/default-plum.png') {
        return new Response(new Uint8Array([0x89, 0x50, 0x4e, 0x47]), {
          status: 200,
          headers: { 'Content-Type': 'image/png' },
        })
      }
      if (pathname.startsWith('/og/') && pathname.endsWith('.ttf')) {
        return new Response(new Uint8Array([0, 1, 0, 0]), { status: 200 })
      }
      return new Response(baseHtml, {
        status: 200,
        headers: { 'Content-Type': 'text/html; charset=utf-8' },
      })
    }),
  })

  it.each([['GET', '/hedge'], ['HEAD', '/hedge/']])('redirects %s %s to FX Sandbox with its query intact', async (method, path) => {
    const url = new URL(path + '?goal=revenue&ref=demo%20link', 'https://insights.plether.com')
    const env = { ASSETS: spaAssets() }
    const response = await worker.fetch(new Request(url, { method }), env)
    expect(response.status).toBe(308)
    expect(response.headers.get('Location')).toBe('https://insights.plether.com/sandbox?goal=revenue&ref=demo%20link')
    expect(env.ASSETS.fetch).not.toHaveBeenCalled()
  })

  it.each(['/sandbox', '/sandbox/?goal=expenses'])('uses the canonical FX Sandbox URL for %s previews', async path => {
    const response = await worker.fetch(new Request('https://insights.plether.com' + path), { ASSETS: spaAssets() })
    expect(response.status).toBe(200)
    const html = await response.text()
    expect(html).toContain('<title>FX Sandbox — Plether Insights</title>')
    expect(html).toContain('property="og:url" content="https://insights.plether.com/sandbox"')
  })

  it('rewrites wallet, trade, position, and Divisions routes to dynamic og:image cards', async () => {
    const assetEnv = { ASSETS: spaAssets() }

    const walletRes = await worker.fetch(new Request(`https://insights.plether.com/wallets/${wallet}`), assetEnv)
    const walletHtml = await walletRes.text()
    expect(walletHtml).toContain(`property="og:image" content="https://insights.plether.com/og/wallet/${wallet}.png"`)
    expect(walletHtml).toContain('name="twitter:card" content="summary_large_image"')
    expect(walletHtml).not.toContain('content="summary"')

    const tradeRes = await worker.fetch(
      new Request(`https://insights.plether.com/wallets/${wallet}?trade=${encodeURIComponent(tradeId)}`),
      assetEnv,
    )
    const tradeHtml = await tradeRes.text()
    expect(tradeHtml).toContain(
      `property="og:image" content="https://insights.plether.com/og/wallet/${wallet}.png?trade=${encodeURIComponent(tradeId)}"`,
    )
    expect(tradeHtml).toContain('Trade receipt')

    const posRes = await worker.fetch(
      new Request(`https://insights.plether.com/wallets/${wallet}?card=position`),
      assetEnv,
    )
    const posHtml = await posRes.text()
    expect(posHtml).toContain(`property="og:image" content="https://insights.plether.com/og/wallet/${wallet}.png?card=position"`)

    const divRes = await worker.fetch(
      new Request(`https://insights.plether.com/divisions/wallets/${wallet}`),
      assetEnv,
    )
    const divHtml = await divRes.text()
    expect(divHtml).toContain(`property="og:image" content="https://insights.plether.com/og/divisions/${wallet}.png"`)

    // Invalid trade param must never be reflected into og:image.
    const badTradeRes = await worker.fetch(
      new Request(`https://insights.plether.com/wallets/${wallet}?trade=../../evil`),
      assetEnv,
    )
    const badTradeHtml = await badTradeRes.text()
    expect(badTradeHtml).toContain('property="og:image" content="https://insights.plether.com/og/unavailable.png"')
    expect(badTradeHtml).not.toContain('evil')

    // Execution route uses the dynamic trading summary OG card.
    const execRes = await worker.fetch(new Request('https://insights.plether.com/execution'), assetEnv)
    const execHtml = await execRes.text()
    expect(execHtml).toContain('property="og:image" content="https://insights.plether.com/og/execution.png"')
    expect(execHtml).toContain('Execution Quality')

    // Non-card routes still get the static branded default card.
    const protocolRes = await worker.fetch(new Request('https://insights.plether.com/protocol'), assetEnv)
    const protocolHtml = await protocolRes.text()
    expect(protocolHtml).toContain('property="og:image" content="https://insights.plether.com/og/default.png"')
  })

  function previewServer(payloads: Record<string, unknown>) {
    const cached = new Map<string, Response>()
    vi.stubGlobal('caches', {
      default: {
        match: async (req: Request) => cached.get(req.url)?.clone(),
        put: async (req: Request, response: Response) => { cached.set(req.url, response) },
      },
    })
    setSvgToPngRenderer(async (svg: string) => new TextEncoder().encode(svg))
    const read = vi.fn(async (input: RequestInfo | URL) => {
      const url = new URL(input instanceof Request ? input.url : input)
      const key = url.pathname.replace('/api/insights/v1', '') + url.search
      return key in payloads ? Response.json({ data: payloads[key], meta: { chainId: 42161 } }) :
        new Response(null, { status: 404 })
    })
    vi.stubGlobal('fetch', read)
    const env = { INSIGHTS_BACKEND_URL: 'https://backend.example.com', ASSETS: spaAssets() }
    const get = async (path: string) => (await worker.fetch(new Request('https://insights.plether.com' + path), env)).text()
    return { get, read, cached }
  }

  it('isolates cached palettes and ignores unrecognized styles on the same image route', async () => {
    const { get, cached } = previewServer({})
    const route = '/og/unavailable.png'
    const orange = await get(route)
    const plum = await get(route + '?style=plum')
    expect(orange).toContain('<rect width="1200" height="630" fill="#ff572d"/>')
    expect(plum).toContain('<rect width="1200" height="630" fill="#200b18"/>')
    expect(await get(route + '?style=unknown')).toBe(orange)
    expect(await get(route + '?style=plum&amount=2')).toBe(plum)
    expect(cached.size).toBe(2)
  })

  it('keeps the selected palette when falling back to static previews', async () => {
    const env = { ASSETS: spaAssets() }
    const route = 'https://insights.plether.com/og/oracle.png?card=price'
    await worker.fetch(new Request(route), env)
    await worker.fetch(new Request(route + '&style=plum'), env)
    expect(env.ASSETS.fetch.mock.calls.map(([url]) => String(url))).toEqual([
      'https://insights.plether.com/og/default.png', 'https://insights.plether.com/og/default-plum.png',
    ])
  })

  it('never widens an unavailable or replaced fill or position link to a wallet overview', async () => {
    const route = '/og/wallet/' + wallet + '.png'
    const hash = '0x' + 'b'.repeat(64)
    const fill = { account: wallet, id: tradeId, txHash, activityType: 'Close', pnlAssets: '-1000', side: 'short' }
    const summary = {
      account: wallet, performance: { realizedPnlAssets: '1000000000' },
      ledger: { hasPosition: true, position: { market: 'PLXY-PERP', side: 'long', marginAssets: '10000000', unrealizedPnlAssets: '2000000' } },
      activity: [...Array.from({ length: 30 }, (_, i) => ({ id: 'old-' + String(i) })), fill],
    }
    const { get, read } = previewServer({
      ['/wallets/' + wallet + '/summary?limit=50']: summary,
      ['/wallets/' + wallet + '/exposure']: { activeExposure: { positionId: 'active' } },
      ['/tx/' + hash]: { events: [{ ...fill, txHash: hash, id: hash + ':12', account: '0x' + 'd'.repeat(40) }] },
    })
    expect(await get(route)).toContain('Settlement balance')
    expect(await get(route + '?card=position&position=active')).toContain('+20.00% on posted margin')
    expect(await get(route + '?trade=' + encodeURIComponent(tradeId))).toContain('−0.001 USDG')
    expect(read.mock.calls.some(([request]) => String(request).endsWith('/summary?limit=50'))).toBe(true)
    for (const link of [
      route + '?card=position&position=old', route + '?trade=garbage', route + '?trade=' + hash + '%3A12',
      route + '?trade=' + txHash + '%3A33', '/og/tx/' + hash + '.png?log=13', '/og/tx/' + hash + '.png?log=X',
    ]) {
      const svg = await get(link)
      expect(svg, link).toContain('Unavailable')
      expect(svg).not.toMatch(/Settlement balance|Unrealized P|−0.001 USDG/)
    }
  })

  it('partitions live ranks, published weeks, weekly results and verified parameters in the image cache', async () => {
    const week = 1797195600
    const publication = {
      scoringRelease: { assetSymbol: 'USDC' },
      week: { startsAt: '2026-12-13T21:00:00Z', closesAt: '2026-12-18T21:00:00Z' },
      standings: [{ address: wallet, displayName: 'mika', tier: 'Gold', rank: 3, activeDays: 3, movement: 'promoted',
        weeklyPnlAssets: '13000000', adjustedEquityAssets: '100000000', qualifying: true }],
    }
    const { get, cached } = previewServer({
      ['/divisions/history?week=' + String(week)]: { publication },
      '/divisions/live': { status: 'ready', weekStartsAt: '2026-12-20T21:00:00Z',
        standings: [{ address: wallet, weeklyReturnBps: -445, activeDays: 1, rank: 5 }] },
      '/protocol/manifest': { verifiedAtBlock: '111', rpcAvailable: true, parameters: [
        { key: 'fee', label: 'Execution fee', manifestDefault: '4', liveValue: '6', status: 'drifted', unit: 'bps', contract: 'Engine' },
      ] },
    })
    const badge = '/og/divisions/' + wallet + '.png?card=published&week=' + String(week)
    const live = '/og/divisions/' + wallet + '.png?card=live&week=1797800400'
    expect(await get('/divisions/wallets/' + wallet + '?card=published&week=' + String(week)))
      .toContain(badge.replace('&', '&amp;'))
    const earned = await get(badge + '&utm_source=ignored')
    expect(earned).toContain('+13.00%')
    expect(earned).toContain('13.00 mock USDC')
    expect(await get(live)).toContain('−4.45%')
    expect(await get(badge.replace('published', 'live'))).toContain('Unavailable')
    expect(await get('/og/results.png?week=' + String(week))).toContain('1 qualified · 1 promoted')
    expect(await get('/og/protocol.png?block=111&param=fee')).toContain('6 bps')
    expect(await get('/og/protocol.png?block=112&param=fee')).toContain('No verified snapshot for block 112')
    expect(await get(badge)).toBe(earned)
    expect(cached.size).toBe(6)
    expect([...cached.keys()].some(url => url.includes('utm_source'))).toBe(false)
  })

  it('keeps both choices on each live market route separate, with a matching HTML URL and one cache entry each', async () => {
    const { get, cached } = previewServer({
      '/execution/quality': { volume24hAssets: '12000000' },
      '/liquidity/efficiency': { summary: { volume7dAssets: '89000000', turnover24hX100: 42, grossOiToPoolBps: 3100 } },
      '/oracle/health': { regime: 'Live', overallStatus: 'stale', live: { basketPrice: '94589000' } },
    })
    for (const [path, card, text] of [
      ['execution', '24h', '12.00 USDG'], ['execution', '7d', '89.00 USDG'],
      ['liquidity', 'turnover', '0.42×'], ['liquidity', 'utilization', '31.00%'],
      ['oracle', 'health', 'PLXY feed health'], ['oracle', 'price', '1.05411'],
    ]) {
      const image = '/og/' + path + '.png?card=' + card
      const html = await get('/' + path + '?card=' + card + '&amount=ignore')
      expect(html).toContain(image)
      expect(html).not.toContain('amount=ignore')
      const rendered = await get(image)
      expect(rendered).toContain(text)
      if (path === 'oracle') expect(rendered).toContain('Stale')
      expect(await get(image + '&amount=ignore')).toBe(rendered)
    }
    expect(cached.size).toBe(6)
  })

  it('renders wallet account, closed trade, live position, and Divisions PNG thumbnails via the SVG renderer', async () => {
    const renderedSvgs: string[] = []
    setSvgToPngRenderer(async (svg: string) => {
      renderedSvgs.push(svg)
      return new Uint8Array([0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a])
    })

    const fetchMock = vi.fn(async (input: RequestInfo | URL) => {
      const target = String(input)
      if (target.includes(`/wallets/${wallet}/summary`)) {
        return Response.json({
          data: {
            network: { chainId: 421614, releaseVersion: 'v2.0.0' },
            account: wallet,
            identity: { discordUsername: 'stan_trader', isDivisionsLinked: true },
            ledgerAvailable: true,
            ledger: {
              netEquityAssets: '1250000000',
              hasPosition: true,
              position: {
                market: 'PLXY-PERP',
                side: 'long',
                size: '250000000000000000000',
                entryPrice: '104500000000000000000',
                marginAssets: '200000000',
                unrealizedPnlAssets: '55000000',
                liquidatable: false,
              },
            },
            performance: {
              totalTrades: 14,
              volumeAssets: '9500000000',
              realizedPnlAssets: '420500000',
              activeDays: 4,
            },
            balanceHistory: [
              { balanceAssets: '1000000000' },
              { balanceAssets: '1250000000' },
            ],
            activity: [
              {
                id: tradeId,
                activityType: 'Close',
                side: 'long',
                price: '104523000000000000000',
                sizeDelta: '250000000000000000000',
                amountAssets: '26130750000',
                pnlAssets: '1450250000',
                occurredAt: '2026-11-26T14:22:00Z',
                txHash,
              },
            ],
            divisionsHistory: [{ tier: 'Gold', rank: 2 }],
          },
        })
      }
      if (target.includes('/divisions/live')) {
        return Response.json({
          meta: { chainId: 421614, blockNumber: 333915367 },
          data: {
            status: 'ready',
            weekStartsAt: '2026-11-29T21:00:00Z',
            provisional: true,
            standings: [
              {
                address: wallet,
                discordUsername: 'stan_trader',
                rank: 1,
                weeklyReturnBps: 2835,
                activeDays: 3,
              },
            ],
          },
        })
      }
      if (target.includes(`/divisions/wallets/${wallet}`)) {
        return Response.json({
          meta: { chainId: 421614, blockNumber: 333915367 },
          data: {
            network: { chainId: 421614, releaseVersion: 'v2.1.0', settlementAssetSymbol: 'USDG' },
            account: wallet,
            identity: { discordUsername: 'stan_trader', isDivisionsLinked: true },
            liveWeek: null,
            publishedWeek: null,
            history: [
              {
                weekStart: 1795381200,
                closingBlock: '333240561',
                weekStartsAt: '2026-11-22T21:00:00.000Z',
                weekClosesAt: '2026-11-27T21:00:00.000Z',
                publishedAt: '2026-11-30T12:17:40.000Z',
                displayName: 'stan_trader',
                rank: 2,
                tier: 'Gold',
                previousTier: 'Silver',
                movement: 'promoted',
                weeklyPnlAssets: '420000000',
                adjustedEquityAssets: '1000000000',
                activeDays: 4,
                qualifying: true,
              },
            ],
          },
        })
      }
      return new Response(null, { status: 404 })
    })
    vi.stubGlobal('fetch', fetchMock)

    const env = {
      INSIGHTS_BACKEND_URL: 'https://backend.example.com',
      ASSETS: spaAssets(),
    }

    const acctPng = await worker.fetch(new Request(`https://insights.plether.com/og/wallet/${wallet}.png`), env)
    expect(acctPng.status).toBe(200)
    expect(acctPng.headers.get('content-type')).toBe('image/png')
    expect(acctPng.headers.get('cache-control')).toBe('public, max-age=60, s-maxage=60')
    expect(renderedSvgs[0]).toContain('Realized P&amp;L this release')
    expect(renderedSvgs[0]).toContain('Settlement balance')
    expect(renderedSvgs[0]).toContain('+420.50 USDG')
    expect(renderedSvgs[0]).not.toContain('$')

    const tradePng = await worker.fetch(
      new Request(`https://insights.plether.com/og/wallet/${wallet}.png?trade=${encodeURIComponent(tradeId)}`),
      env,
    )
    expect(tradePng.status).toBe(200)
    expect(renderedSvgs[1]).toContain('Close fill long')
    expect(renderedSvgs[1]).toContain('+1,450.25 USDG')

    const posPng = await worker.fetch(
      new Request(`https://insights.plether.com/og/wallet/${wallet}.png?card=position`),
      env,
    )
    expect(posPng.status).toBe(200)
    expect(renderedSvgs[2]).toContain('Open long')
    expect(renderedSvgs[2]).toContain('+55.00 USDG')

    const divPng = await worker.fetch(new Request(`https://insights.plether.com/og/divisions/${wallet}.png`), env)
    expect(divPng.status).toBe(200)
    expect(renderedSvgs[3]).toContain('Rank #1')
    expect(renderedSvgs[3]).toContain('+28.35% weekly return')
    expect(renderedSvgs[3]).toContain('Week of 29 Nov 2026')
    expect(renderedSvgs[3]).toContain('Provisional')
    expect(renderedSvgs[3]).not.toContain('>Gold</text>')
    expect(renderedSvgs[3]).not.toContain('GOLD DIVISION')
    expect(renderedSvgs[3]).toContain('@stan_trader')

    const headRes = await worker.fetch(
      new Request(`https://insights.plether.com/og/wallet/${wallet}.png`, { method: 'HEAD' }),
      env,
    )
    expect(headRes.status).toBe(200)
    expect(headRes.headers.get('content-type')).toBe('image/png')
    expect(await headRes.text()).toBe('')
  })

  it('renders dedicated published Divisions card from /divisions/wallets/:address when wallet is not in live standings', async () => {
    const renderedSvgs: string[] = []
    setSvgToPngRenderer(async (svg: string) => {
      renderedSvgs.push(svg)
      return new Uint8Array([0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a])
    })

    const fetchMock = vi.fn(async (input: RequestInfo | URL) => {
      const target = String(input)
      if (target.includes('/divisions/live')) {
        return Response.json({
          meta: { chainId: 421614, blockNumber: 333915367 },
          data: {
            status: 'ready',
            weekStartsAt: '2026-11-29T21:00:00Z',
            provisional: true,
            standings: [
              {
                address: `0x${'f'.repeat(40)}`,
                discordUsername: null,
                rank: 1,
                weeklyReturnBps: 30,
                activeDays: 1,
              },
            ],
          },
        })
      }
      if (target.includes(`/divisions/wallets/${wallet}`)) {
        return Response.json({
          meta: { chainId: 421614, blockNumber: 333916437 },
          data: {
            network: { chainId: 421614, releaseVersion: 'v2.1.0', settlementAssetSymbol: 'USDG' },
            account: wallet,
            identity: { discordUsername: 'stanislaw.plether', isDivisionsLinked: true },
            liveWeek: null,
            publishedWeek: null,
            history: [
              {
                weekStart: 1795381200,
                closingBlock: '333240561',
                weekStartsAt: '2026-11-22T21:00:00.000Z',
                weekClosesAt: '2026-11-27T21:00:00.000Z',
                publishedAt: '2026-11-30T12:17:40.000Z',
                displayName: null,
                rank: 2404,
                tier: 'Iron',
                previousTier: 'Iron',
                movement: 'unchanged',
                weeklyPnlAssets: '0',
                adjustedEquityAssets: '39721747276',
                activeDays: 0,
                qualifying: false,
              },
            ],
          },
        })
      }
      return new Response(null, { status: 404 })
    })
    vi.stubGlobal('fetch', fetchMock)

    const env = {
      INSIGHTS_BACKEND_URL: 'https://backend.example.com',
      ASSETS: spaAssets(),
    }

    const divPng = await worker.fetch(new Request(`https://insights.plether.com/og/divisions/${wallet}.png`), env)
    expect(divPng.status).toBe(200)
    expect(divPng.headers.get('content-type')).toBe('image/png')
    expect(renderedSvgs).toHaveLength(1)
    expect(renderedSvgs[0]).toContain('>Divisions</text>')
    expect(renderedSvgs[0]).toContain('Rank #2,404')
    expect(renderedSvgs[0]).toContain('>Iron · Rank #2,404</text>')
    expect(renderedSvgs[0]).not.toContain('IRON DIVISION')
    expect(renderedSvgs[0]).toContain('0.00% weekly return')
    expect(renderedSvgs[0]).toContain('Ended 27 Nov 2026')
    expect(renderedSvgs[0]).toContain('Published')
    expect(renderedSvgs[0]).toContain('@stanislaw.plether')
    expect(renderedSvgs[0]).toContain('Arbitrum Sepolia')
    expect(renderedSvgs[0]).not.toContain('Verifiable On-Chain')
  })

  it('falls back cleanly to /og/default.png when backend is unavailable', async () => {
    setSvgToPngRenderer(async () => new Uint8Array([1, 2, 3]))
    vi.stubGlobal('fetch', vi.fn().mockResolvedValue(new Response(null, { status: 500 })))

    const res = await worker.fetch(
      new Request(`https://insights.plether.com/og/wallet/${wallet}.png`),
      {
        INSIGHTS_BACKEND_URL: 'https://backend.example.com',
        ASSETS: spaAssets(),
      },
    )
    expect(res.status).toBe(200)
    expect(res.headers.get('content-type')).toBe('image/png')
    expect(Array.from(new Uint8Array(await res.arrayBuffer()))).toEqual([0x89, 0x50, 0x4e, 0x47])
  })

  it('rewrites OG metadata cleanly for /tx/:txHash routes and validates optional ?log param', async () => {
    const env = {
      INSIGHTS_BACKEND_URL: 'https://backend.example.com',
      ASSETS: spaAssets(),
    }

    const res = await worker.fetch(
      new Request(`https://insights.plether.com/tx/${txHash}?log=42`),
      env,
    )
    expect(res.status).toBe(200)
    const html = await res.text()
    expect(html).toContain(`Transaction 0xaaaa...aaaa · Log 42 — Plether Insights`)
    expect(html).toContain(`content="https://insights.plether.com/tx/${txHash}?log=42"`)
    expect(html).toContain(`property="og:image" content="https://insights.plether.com/og/tx/${txHash}.png?log=42"`)

    const unsafeRes = await worker.fetch(
      new Request(`https://insights.plether.com/tx/${txHash}?log=evil<script>`),
      env,
    )
    const unsafeHtml = await unsafeRes.text()
    expect(unsafeHtml).toContain(`content="https://insights.plether.com/tx/${txHash}"`)
    expect(unsafeHtml).toContain('property="og:image" content="https://insights.plether.com/og/unavailable.png"')
    expect(unsafeHtml).not.toContain('evil')
  })

  it('rewrites and renders dedicated OG cards for position lifecycles, tx receipts, and oracle prices', async () => {
    const renderedSvgs: string[] = []
    setSvgToPngRenderer(async (svg: string) => {
      renderedSvgs.push(svg)
      return new Uint8Array([0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a])
    })

    const posId = 'pos-333903547-26'
    const fetchMock = vi.fn(async (input: RequestInfo | URL) => {
      const target = String(input)
      if (target.includes(`/wallets/${wallet}/positions/${posId}`)) {
        return Response.json({
          meta: { chainId: 421614, blockNumber: 333903547 },
          data: {
            network: { chainId: 421614, releaseVersion: 'v2.1.0', settlementAssetSymbol: 'USDG' },
            account: wallet,
            identity: { discordUsername: 'stan_trader' },
            currentMarkPrice: '94154049',
            position: {
              positionId: posId,
              market: 'PLXY-PERP',
              side: 'long',
              status: 'open',
              netPnlAssets: '3052487340',
              roiBps: 303,
              entryPrice: '94240442',
              exitPrice: null,
              peakNotionalAssets: '3167798217388',
              maxLeverageX100: 3296,
              mfePnlAssets: '5392559564',
              maePnlAssets: '-1219650376',
              currentLiquidationBps: 268,
              closestLiquidationBps: 270,
              durationSeconds: 9827,
            },
          },
        })
      }
      if (target.includes(`/tx/${txHash}`)) {
        return Response.json({
          meta: { chainId: 421614, blockNumber: 333903547 },
          data: {
            network: { chainId: 421614, releaseVersion: 'v2.1.0' },
            txHash,
            events: [
              {
                id: `${txHash}:26`,
                activityType: 'Open',
                side: 'long',
                account: wallet,
                discordUsername: null,
                price: '94240442',
                sizeDelta: '3361400000000000000000000',
                amountAssets: '100687295390',
                pnlAssets: null,
                occurredAt: '2026-11-30T12:32:24Z',
                txHash,
                execution: {
                  protocolVersion: 'v1.2.3', status: 'complete', settlements: [],
                  receipt: {
                    executionNotionalAssets: '3167798217388', postPositionSize: '3361400000000000000000000',
                    realizedPnlAssets: '0', executionFeeAssets: '0', vpiAssets: '0', carryAssets: '0', frozenSpreadAssets: '0',
                    executionBountyAssets: '0', preSettlementBalanceAssets: '0', postSettlementBalanceAssets: '0',
                    preTraderClaimBalanceAssets: '0', postTraderClaimBalanceAssets: '0',
                  },
                },
              },
            ],
          },
        })
      }
      if (target.includes('/oracle/health')) {
        return Response.json({
          meta: { chainId: 421614 },
          data: {
            network: { chainId: 421614, releaseVersion: 'v2.1.0' },
            observedAt: '2026-11-30T15:16:34Z',
            regime: 'Live',
            live: {
              basketPrice: '94149022',
              latestUpdateId: '2055427',
              displayChange24hBps: 33.2,
              spreadSeconds: 0,
              latestPublishTime: '2026-11-30T15:16:31Z',
            },
            summary24h: { admissionRateBps: 9966 },
            components: [
              { symbol: 'EUR/USD', feedSymbol: 'EUR/USD', rawPrice: '108859', exponent: -5, weightBps: 5760, confidenceBps: 0.2, confidenceExceeded: false },
              { symbol: 'JPY/USD', feedSymbol: 'USD/JPY', rawPrice: '159548', exponent: -3, weightBps: 1360, confidenceBps: 0.3, confidenceExceeded: false },
            ],
            priceHistory24h: [
              { timestamp: '2026-11-29T15:16:31Z', basketPrice: '94490000' },
              { timestamp: '2026-11-30T03:00:00Z', basketPrice: '94310000' },
              { timestamp: '2026-11-30T15:16:31Z', basketPrice: '94149022' },
            ],
          },
        })
      }
      if (target.includes('/oracle/updates/2055427')) {
        return Response.json({
          meta: { chainId: 421614 },
          data: {
            network: { chainId: 421614, releaseVersion: 'v2.1.0' },
            update: {
              id: '2055427',
              basketPrice: '94150347',
              status: 'admitted',
              displayDeltaBps: -0.4,
              displayChange24hBps: -12.5,
              maxComponentConfidenceBps: 0.7,
              spreadSeconds: 0,
              vaaCount: 1,
              maxPublishTime: '2026-11-30T15:15:54Z',
            },
            components: [
              { symbol: 'EUR/USD', feedSymbol: 'EUR/USD', rawPrice: '108858', exponent: -5, weightBps: 5760, confidenceBps: 0.2, confidenceExceeded: false },
            ],
            priceHistory24h: [
              { timestamp: '2026-11-29T15:15:54Z', basketPrice: '94020000' },
              { timestamp: '2026-11-30T15:15:54Z', basketPrice: '94150347' },
            ],
          },
        })
      }
      return new Response(null, { status: 404 })
    })
    vi.stubGlobal('fetch', fetchMock)

    const env = {
      INSIGHTS_BACKEND_URL: 'https://backend.example.com',
      ASSETS: spaAssets(),
    }

    const posHtml = await (
      await worker.fetch(new Request(`https://insights.plether.com/wallets/${wallet}/positions/${posId}`), env)
    ).text()
    expect(posHtml).toContain(`property="og:image" content="https://insights.plether.com/og/position/${wallet}/${posId}.png"`)

    const posPng = await worker.fetch(
      new Request(`https://insights.plether.com/og/position/${wallet}/${posId}.png`),
      env,
    )
    expect(posPng.status).toBe(200)
    expect(renderedSvgs[0]).toContain('>Lifecycle</text>')
    expect(renderedSvgs[0]).toContain('Open long')
    expect(renderedSvgs[0]).toContain('P&amp;L incl. unrealized')
    expect(renderedSvgs[0]).toContain('+3,052.49 USDG')
    expect(renderedSvgs[0]).toContain('+3.03% on peak margin')
    expect(renderedSvgs[0]).toContain('Before fees, VPI and settlement adjustments')
    expect(renderedSvgs[0]).toContain('Held 2h 43m')
    expect(renderedSvgs[0]).not.toContain(posId)

    const txPng = await worker.fetch(
      new Request(`https://insights.plether.com/og/tx/${txHash}.png?log=26`),
      env,
    )
    expect(txPng.status).toBe(200)
    expect(renderedSvgs[1]).toContain('>Fill</text>')
    expect(renderedSvgs[1]).toContain('Opened long')
    expect(renderedSvgs[1]).toContain('3,167,798.22 USDG')

    const oracleHtml = await (
      await worker.fetch(new Request('https://insights.plether.com/oracle'), env)
    ).text()
    expect(oracleHtml).toContain('property="og:image" content="https://insights.plether.com/og/oracle.png"')

    const oraclePng = await worker.fetch(new Request('https://insights.plether.com/og/oracle.png'), env)
    expect(oraclePng.status).toBe(200)
    expect(renderedSvgs[2]).toContain('PLXY feed health')
    expect(renderedSvgs[2]).toContain('99.66% admitted')
    expect(renderedSvgs[2]).not.toContain('Admitted ·')
    expect(renderedSvgs[2]).not.toContain('data-chart="oracle-24h"')

    const oracleUpdHtml = await (
      await worker.fetch(new Request('https://insights.plether.com/oracle/updates/2055427'), env)
    ).text()
    expect(oracleUpdHtml).toContain('property="og:image" content="https://insights.plether.com/og/oracle/2055427.png"')

    const oracleUpdPng = await worker.fetch(
      new Request('https://insights.plether.com/og/oracle/2055427.png'),
      env,
    )
    expect(oracleUpdPng.status).toBe(200)
    expect(renderedSvgs[3]).toContain('PLXY update #2055427')
    expect(renderedSvgs[3]).toContain('Admitted')
    expect(renderedSvgs[3]).toContain('−0.4 bps vs. prior update')
    expect(renderedSvgs[3]).toContain('0.13%')
    expect(renderedSvgs[3]).not.toContain('data-chart="oracle-24h"')
    expect(renderedSvgs[3]).toMatch(/fill="#ff97ad"\/><text [^>]+fill="#200b18">−0\.4 bps/)
    await worker.fetch(new Request('https://insights.plether.com/og/oracle.png?card=price'), env)
    expect(renderedSvgs[4]).toContain('data-chart="oracle-24h"')
    expect(renderedSvgs[4]).toContain('PLXY mark price')
    expect(renderedSvgs[4]).toContain('>Mark price</text>')
    expect(renderedSvgs[4]).not.toContain('Basket price')
    expect(renderedSvgs[4]).toContain('0.33%')
    expect(renderedSvgs[4]).toContain('1.0585')
  })

  it('renders /og/execution.png from execution quality and liquidity efficiency and falls back on backend failure', async () => {
    const renderedSvgs: string[] = []
    setSvgToPngRenderer(async (svg: string) => {
      renderedSvgs.push(svg)
      return new Uint8Array([0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a])
    })

    const fetchMock = vi.fn(async (input: RequestInfo | URL) => {
      const target = String(input)
      if (target.includes('/api/insights/v1/execution/quality')) {
        return Response.json({
          data: {
            network: { chainId: 42161, releaseVersion: 'v2.3.0' },
            observedAt: '2026-12-19T21:00:00Z',
            volume24hAssets: '500000000000',
            orderReliability: [
              { windowSeconds: 86400, executedOrders: 92, activeAccounts: 19, fillRateBps: 9850 },
            ],
            executionLatency: { seconds: { p50: 2.5 } },
          },
        })
      }
      if (target.includes('/api/insights/v1/liquidity/efficiency')) {
        return Response.json({
          data: {
            network: { chainId: 42161, releaseVersion: 'v2.3.0' },
            observedAt: '2026-12-19T21:00:00Z',
            summary: {
              volume7dAssets: '2450000000000',
              currentGrossOiAssets: '420000000000',
              currentLongOiAssets: '231000000000',
              currentShortOiAssets: '189000000000',
            },
          },
        })
      }
      return new Response('not found', { status: 404 })
    })
    vi.stubGlobal('fetch', fetchMock)

    const env = {
      INSIGHTS_BACKEND_URL: 'https://backend.example.com',
      ASSETS: spaAssets(),
    }

    const res = await worker.fetch(new Request('https://insights.plether.com/og/execution.png'), env)
    expect(res.status).toBe(200)
    expect(res.headers.get('content-type')).toBe('image/png')
    expect(renderedSvgs).toHaveLength(1)
    expect(renderedSvgs[0]).toContain('PLXY notional volume · 24h')
    expect(renderedSvgs[0]).toContain('500.00K USDG')
    expect(renderedSvgs[0]).toContain('92 fills')
    expect(renderedSvgs[0]).toContain('98.50% fill rate')
    expect(renderedSvgs[0]).not.toContain('2.45M USDG')
    await worker.fetch(new Request('https://insights.plether.com/og/execution.png?card=7d'), env)
    expect(renderedSvgs[1]).toContain('PLXY notional volume · 7d')
    expect(renderedSvgs[1]).toContain('2.45M USDG')
    expect(renderedSvgs[1]).not.toMatch(/92 fills|98.50%|24h/)

    // Backend failure falls back to /og/default.png without calling the renderer again
    fetchMock.mockResolvedValue(new Response('error', { status: 503 }))
    const fallbackRes = await worker.fetch(new Request('https://insights.plether.com/og/execution.png'), env)
    expect(fallbackRes.status).toBe(200)
    expect(fallbackRes.headers.get('content-type')).toBe('image/png')
    expect(renderedSvgs).toHaveLength(2)
  })

  it('rewrites OG metadata for /protocol, /sponsored, and /infra', async () => {
    const env = {
      INSIGHTS_BACKEND_URL: 'https://backend.example.com',
      ASSETS: spaAssets(),
    }

    const res = await worker.fetch(new Request('https://insights.plether.com/protocol'), env)
    expect(res.status).toBe(200)
    const html = await res.text()
    expect(html).toContain('Protocol Contracts &amp; Parameters — Plether Insights')
    expect(html).toContain('content="https://insights.plether.com/protocol"')

    const sponsoredRes = await worker.fetch(new Request('https://insights.plether.com/sponsored'), env)
    expect(sponsoredRes.status).toBe(200)
    const sponsoredHtml = await sponsoredRes.text()
    expect(sponsoredHtml).toContain('Sponsored Transactions &amp; Paymaster Health — Plether Insights')
    expect(sponsoredHtml).toContain('content="https://insights.plether.com/sponsored"')

    const infraRes = await worker.fetch(new Request('https://insights.plether.com/infra'), env)
    expect(infraRes.status).toBe(200)
    const infraHtml = await infraRes.text()
    expect(infraHtml).toContain('AWS Infrastructure &amp; Action Readiness — Plether Insights')
    expect(infraHtml).toContain('content="https://insights.plether.com/infra"')

    const epochRes = await worker.fetch(
      new Request('https://insights.plether.com/liquidity/epochs/498776'),
      env,
    )
    expect(epochRes.status).toBe(200)
    const epochHtml = await epochRes.text()
    expect(epochHtml).toContain('LP Epoch #498776 — Plether Insights')
    expect(epochHtml).toContain('content="https://insights.plether.com/liquidity/epochs/498776"')

    const keeperAddr = `0x5a71${'0'.repeat(32)}0d6b`
    const keeperRes = await worker.fetch(
      new Request(`https://insights.plether.com/keepers/${keeperAddr}`),
      env,
    )
    expect(keeperRes.status).toBe(200)
    const keeperHtml = await keeperRes.text()
    expect(keeperHtml).toContain('Keeper 0x5a71...0d6b — Plether Insights')
    expect(keeperHtml).toContain(`content="https://insights.plether.com/keepers/${keeperAddr}"`)
  })

  it('keeps insights UI and API unrestricted across jurisdictions', async () => {
    const fetchMock = vi.fn().mockResolvedValue(
      new Response(JSON.stringify({ ok: true }), {
        status: 200,
        headers: { 'content-type': 'application/json' },
      }),
    )
    vi.stubGlobal('fetch', fetchMock)
    const env = {
      INSIGHTS_BACKEND_URL: 'https://backend.example.com',
      ASSETS: assets,
    }
    const reqWithCf = (url: string, cf: Record<string, string>) => {
      const req = new Request(url)
      Object.defineProperty(req, 'cf', { value: cf, configurable: true })
      return req
    }

    for (const country of ['US', 'GB', 'CA', 'VG', 'CH']) {
      const uiRes = await worker.fetch(reqWithCf('https://insights.plether.com/', { country }), env)
      expect(uiRes.status).toBe(200)
      expect(uiRes.headers.get('x-plether-geo-restriction')).toBeNull()
    }

    const apiRes = await worker.fetch(
      reqWithCf('https://insights.plether.com/api/insights/v1/status', { country: 'US' }),
      env,
    )
    expect(apiRes.status).toBe(200)
    expect(apiRes.headers.get('x-plether-geo-restriction')).toBeNull()
    expect(fetchMock).toHaveBeenCalledTimes(1)
  })

  it('captures verified ?ref= and /r/<code> onto *.plether.com without clobbering existing cookies on 404/503', async () => {
    const fetchMock = vi.fn()
    vi.stubGlobal('fetch', fetchMock)
    const env = {
      INSIGHTS_BACKEND_URL: 'https://backend.example.com',
      ALB_ORIGIN_SECRET: 'origin-secret',
      ASSETS: assets,
    }

    fetchMock.mockResolvedValueOnce(
      new Response(JSON.stringify({ data: { code: 'k7m4p9x2' } }), { status: 200 }),
    )
    const okRes = await worker.fetch(
      new Request('https://insights.plether.com/divisions?ref=K7M4P9X2&q=alice'),
      env,
    )
    expect(okRes.status).toBe(302)
    expect(okRes.headers.get('Location')).toBe('https://insights.plether.com/divisions?q=alice')
    expect(okRes.headers.get('Set-Cookie')).toContain('plether_ref=k7m4p9x2; Domain=plether.com;')
    expect(okRes.headers.get('Cache-Control')).toBe('private, no-store, max-age=0')

    fetchMock.mockResolvedValueOnce(new Response('not found', { status: 404 }))
    const invalidRes = await worker.fetch(
      new Request('https://insights.plether.com/?ref=nonexistent', {
        headers: { Cookie: 'plether_ref=k7m4p9x2' },
      }),
      env,
    )
    expect(invalidRes.status).toBe(302)
    expect(invalidRes.headers.get('Set-Cookie')).toBeNull()

    fetchMock.mockResolvedValueOnce(new Response(JSON.stringify({ data: { code: 'partner_1' } }), { status: 200 }))
    const sepoliaRes = await worker.fetch(
      new Request('https://insights.sepolia.plether.com/r/partner_1'),
      env,
    )
    expect(sepoliaRes.status).toBe(302)
    expect(sepoliaRes.headers.get('Location')).toBe('https://insights.sepolia.plether.com/')
    expect(sepoliaRes.headers.get('Set-Cookie')).toContain('plether_ref_sepolia=partner_1; Domain=sepolia.plether.com;')
  })

  it('keeps public Insights edge caching active when only plether_ref cookie is present and blocks cross-origin code generation', async () => {
    const fetchMock = vi.fn(async () =>
      new Response(JSON.stringify({ data: { ok: true } }), {
        status: 200,
        headers: { 'content-type': 'application/json' },
      }),
    )
    vi.stubGlobal('fetch', fetchMock)
    const env = {
      INSIGHTS_BACKEND_URL: 'https://backend.example.com',
      ASSETS: assets,
    }

    // Request with ONLY plether_ref cookie remains edge-cached and strips Cookie upstream.
    const refCachedRes = await worker.fetch(
      new Request('https://insights.plether.com/api/insights/v1/referrals/leaderboard', {
        headers: { Cookie: 'plether_ref=k7m4p9x2' },
      }),
      env,
    )
    expect(refCachedRes.status).toBe(200)
    const [, refInit] = fetchMock.mock.calls[0] as [unknown, RequestInit & { cf?: { cacheEverything?: boolean } }]
    expect(refInit.cf?.cacheEverything).toBe(true)
    expect((refInit.headers as Headers).has('Cookie')).toBe(false)

    // Request with __Host-plether_divisions session cookie still bypasses edge cache.
    await worker.fetch(
      new Request('https://insights.plether.com/api/insights/v1/referrals/leaderboard', {
        headers: { Cookie: 'plether_ref=k7m4p9x2; __Host-plether_divisions=secret' },
      }),
      env,
    )
    const [, sessionInit] = fetchMock.mock.calls[1] as [unknown, RequestInit & { cf?: { cacheEverything?: boolean } }]
    expect(sessionInit.cf).toBeUndefined()

    // Cross-origin POST /api/insights/v1/referrals/codes is blocked at edge.
    const badOriginRes = await worker.fetch(
      new Request('https://insights.plether.com/api/insights/v1/referrals/codes', {
        method: 'POST',
        headers: {
          Origin: 'https://evil.example',
          'Content-Type': 'application/json',
        },
        body: '{}',
      }),
      env,
    )
    expect(badOriginRes.status).toBe(403)
    expect(badOriginRes.headers.get('Cache-Control')).toBe('private, no-store, max-age=0')
  })
})

describe('Plether Macro Pages Worker routes, R2 manifest precedence, live window adapter, and OG unfurls', () => {
  const sampleManifest = {
    schemaVersion: 1,
    publicationId: 'macro-2026-12-23-r1',
    asOf: '2026-12-23T11:30:00Z',
    network: 'mainnet',
    features: { enabled: true, liveEnabled: true, exportsEnabled: true },
    expectedBasket: {
      seriesId: 'dxy-v1',
      configurationHash: 'sha256:7a8c27411ae4bbc7f82a392ac7788d8d356ff4d05c43a50b4332d1446769ad4c',
      displayPriceCap: '200000000',
    },
    reservedSlugs: ['nfp', 'cpi', 'methodology'],
    catalysts: [
      {
        key: 'nfp',
        title: 'US Nonfarm Payrolls (NFP)',
        shortTitle: 'US Payrolls (NFP)',
        currency: 'USD',
        reporter: 'BLS',
        seriesDefinition: 'Monthly nonfarm payroll change',
        reportingUnit: 'thousands of jobs',
        unitShort: 'k',
        decimalScale: 0,
        comparisonRuleVersion: 'macro-compare-v1',
        officialScheduleUrl: 'https://www.bls.gov/schedule/2027/01_sched.htm',
        archiveUrl: 'https://www.bls.gov/bls/news-release/empsit.htm',
        surpriseLabels: { positive: 'Above consensus', zero: 'In line', negative: 'Below consensus' },
        consensusPolicy: 'Dated poll required',
      },
      {
        key: 'cpi',
        title: 'US Consumer Price Index (CPI)',
        shortTitle: 'US CPI',
        currency: 'USD',
        reporter: 'BLS',
        seriesDefinition: 'Monthly CPI-U SA change',
        reportingUnit: 'tenths of a percentage point',
        unitShort: '%',
        decimalScale: 1,
        comparisonRuleVersion: 'macro-compare-v1',
        officialScheduleUrl: 'https://www.bls.gov/schedule/2027/01_sched.htm',
        archiveUrl: 'https://www.bls.gov/bls/news-release/cpi.htm',
        surpriseLabels: { positive: 'Hotter', zero: 'In line', negative: 'Cooler' },
        consensusPolicy: 'Dated poll required',
      },
    ],
    events: [
      {
        slug: 'nfp-2027-01-08',
        catalyst: 'nfp',
        referencePeriod: '2026-12',
        originalScheduledAt: '2027-01-08T13:30:00Z',
        effectiveAt: '2027-01-08T13:30:00Z',
        schedulingStatus: 'scheduled',
        scheduleNotice: null,
        contentRevision: 1,
        activeWindowRevision: null,
        liveEnabled: true,
        hasConsensus: false,
        hasFirstActual: false,
        surpriseLabel: null,
        return15mPct: null,
        return60mPct: null,
        evidenceLabel: 'Price data unavailable',
        assetPath: '/macro/assets/event-nfp-2027-01-08-r1-abc123456789.json',
        ogImagePath: '/og/macro/nfp-2027-01-08/1.png',
        valuesSummary: { previousText: '−6k', consensusText: null, firstActualText: null },
      },
      {
        slug: 'cpi-2026-12-10',
        catalyst: 'cpi',
        referencePeriod: '2026-11',
        originalScheduledAt: '2026-12-10T13:30:00Z',
        effectiveAt: '2026-12-10T13:30:00Z',
        schedulingStatus: 'released',
        scheduleNotice: null,
        contentRevision: 1,
        activeWindowRevision: 1,
        liveEnabled: false,
        hasConsensus: false,
        hasFirstActual: true,
        surpriseLabel: null,
        return15mPct: 0.1003,
        return60mPct: 0.2278,
        evidenceLabel: 'Observed Pyth basket',
        assetPath: '/macro/assets/event-cpi-2026-12-10-r1-def123456789.json',
        ogImagePath: '/og/macro/cpi-2026-12-10/1.png',
        valuesSummary: { previousText: '+0.4%', consensusText: null, firstActualText: '−0.1%' },
      },
    ],
    seriesAssets: {
      nfp: '/macro/assets/series-nfp-111111111111.json',
      cpi: '/macro/assets/series-cpi-222222222222.json',
    },
    hubSummaries: {},
    coverageSummary: {},
  }

  const archivedCpiEventSnapshot = {
    schemaVersion: 1,
    publicationId: 'macro-2026-12-23-r1',
    asOf: '2026-12-23T11:30:00Z',
    network: 'mainnet',
    catalyst: sampleManifest.catalysts[1],
    event: {
      slug: 'cpi-2026-12-10',
      catalyst: 'cpi',
      referencePeriod: '2026-11',
      originalScheduledAt: '2026-12-10T13:30:00Z',
      effectiveAt: '2026-12-10T13:30:00Z',
      schedulingStatus: 'released',
      contentRevision: 1,
      values: { firstActual: { scaledInt: -1 }, consensus: null },
    },
    surprise: { direction: 'unclassified', label: 'Unclassified', formattedActual: '−0.1%', formattedConsensus: null },
    archivedWindow: {
      slug: 'cpi-2026-12-10',
      revision: 1,
      effectiveAt: '2026-12-10T13:30:00Z',
      windowStart: 1796908440,
      windowEnd: 1796913000,
      intervalSeconds: 60,
      chainId: 42161,
      seriesId: 'dxy-v1',
      configurationHash: sampleManifest.expectedBasket.configurationHash,
      displayPriceCap: '200000000',
      sourceType: 'published_candles',
      datasetGeneration: 671088643,
      coverageStart: 1794096000,
      coverageEnd: 1798023300,
      finalizedThrough: 1798023180,
      candles: [
        {
          timestamp: 1796909340,
          offsetMinutes: 0,
          rawOpenPrice: '93784752',
          rawHighPrice: '93784752',
          rawLowPrice: '93784752',
          rawClosePrice: '93784752',
          sampleCount: 12,
          quality: 'observed',
          revision: 12,
          priceComplete: true,
          volumeComplete: true,
          tradeCount: 0,
        },
      ],
      missingOffsets: [],
    },
    archivedMetrics: {
      return15m: { complete: true, returnPct: 0.1003 },
      return60m: { complete: true, returnPct: 0.2278 },
      points: [
        { offsetMinutes: -15, returnPct: -0.02, provisional: false },
        { offsetMinutes: 0, returnPct: 0, provisional: false },
        { offsetMinutes: 15, returnPct: 0.1003, provisional: false },
        { offsetMinutes: 60, returnPct: 0.2278, provisional: false },
      ],
      earlyExcursion: { complete: true, rangeWidthPct: 0.14, basisLabel: 'Observed intraminute OHLC' },
      leverage60m: {
        tiers: [
          { leverage: 50, indicativeGrossMovePct: 12.6 },
          { leverage: 150, indicativeGrossMovePct: 37.9 },
          { leverage: 333, indicativeGrossMovePct: 84.1 },
        ],
        adverseExcursionLabel: 'First 5m downside vs long USD',
        adverseExcursionPct: 0.04,
        disclosure: 'Indicative gross sensitivity (raw-notional leverage: |R| × L × D₀ / (2 − D₀)) before fees, carry, VPI, spread and earlier maintenance liquidation — not a filled trade.',
      },
      evidenceLabel: 'Observed Pyth basket',
    },
    cohort: { eligiblePriceCount: 1, rangeBasisLabel: 'Observed intraminute OHLC' },
  }

  function makeMacroAssets(manifestOverride: unknown = sampleManifest) {
    return {
      fetch: vi.fn(async (input: Request | URL | string) => {
        const u = new URL(typeof input === 'string' ? input : input instanceof URL ? input.toString() : input.url)
        if (u.pathname === '/macro/current.json') {
          if (manifestOverride === null) {
            return new Response('<html>SPA fallback</html>', {
              status: 200,
              headers: { 'Content-Type': 'text/html; charset=utf-8' },
            })
          }
          return Response.json(manifestOverride)
        }
        if (u.pathname === '/macro/assets/event-cpi-2026-12-10-r1-def123456789.json') {
          return Response.json(archivedCpiEventSnapshot)
        }
        if (u.pathname === '/macro/assets/event-nfp-2027-01-08-r1-abc123456789.json') {
          return Response.json({
            schemaVersion: 1,
            publicationId: 'macro-2026-12-23-r1',
            asOf: '2026-12-23T11:30:00Z',
            network: 'mainnet',
            catalyst: sampleManifest.catalysts[0],
            event: {
              slug: 'nfp-2027-01-08',
              catalyst: 'nfp',
              referencePeriod: '2026-12',
              originalScheduledAt: '2027-01-08T13:30:00Z',
              effectiveAt: '2027-01-08T13:30:00Z',
              schedulingStatus: 'scheduled',
              contentRevision: 1,
              values: { firstActual: null, consensus: null },
            },
            archivedWindow: null,
            archivedMetrics: null,
            cohort: { eligiblePriceCount: 1, rangeBasisLabel: 'Sampled minute closes' },
          })
        }
        if (u.pathname.startsWith('/macro/assets/')) {
          return new Response('<html>SPA fallback</html>', {
            status: 200,
            headers: { 'Content-Type': 'text/html; charset=utf-8' },
          })
        }
        if (u.pathname === '/og/default.png') {
          return new Response(new Uint8Array([137, 80, 78, 71]), {
            status: 200,
            headers: { 'Content-Type': 'image/png' },
          })
        }
        return new Response(
          '<!doctype html><html><head><title>Plether Insights</title></head><body><div id="root"></div></body></html>',
          { status: 200, headers: { 'Content-Type': 'text/html; charset=utf-8' } },
        )
      }),
    }
  }

  it('serves /macro/current.json from R2 only when strictly newer than Git ASSETS, falls back on stale/malformed/cross-network R2, serves hot R2 assets, and rejects SPA HTML as JSON 404', async () => {
    // 1. Strictly newer R2 manifest overrides older Git ASSETS
    const newerR2Manifest = {
      ...sampleManifest,
      publicationId: 'macro-2027-01-08-r2',
      manifestRevision: 2,
      asOf: '2027-01-08T13:30:20Z',
    }
    const r2HotAsset = { ...archivedCpiEventSnapshot, publicationId: 'macro-2027-01-08-r2' }
    const r2Bucket = {
      get: vi.fn(async (key: string) => {
        if (key === 'macro/mainnet/current.json') {
          return { text: async () => JSON.stringify(newerR2Manifest) }
        }
        if (key === 'macro/mainnet/assets/event-nfp-2027-01-08-r2-hot123456.json') {
          return { text: async () => JSON.stringify(r2HotAsset) }
        }
        return null
      }),
    }
    const r2Res = await worker.fetch(new Request('https://insights.plether.com/macro/current.json'), {
      ASSETS: makeMacroAssets(),
      MACRO_MANIFEST_R2: r2Bucket,
    })
    expect(r2Res.status).toBe(200)
    expect(r2Res.headers.get('cache-control')).toBe('no-store')
    expect(r2Res.headers.get('x-plether-macro-source')).toBe('r2')
    expect(r2Res.headers.get('x-plether-macro-r2-superseded')).toBeNull()
    await expect(r2Res.json()).resolves.toMatchObject({ publicationId: 'macro-2027-01-08-r2' })

    // Hot-published hashed asset not yet in static ASSETS is served from R2
    const hotAssetRes = await worker.fetch(
      new Request('https://insights.plether.com/macro/assets/event-nfp-2027-01-08-r2-hot123456.json'),
      { ASSETS: makeMacroAssets(), MACRO_MANIFEST_R2: r2Bucket },
    )
    expect(hotAssetRes.status).toBe(200)
    expect(hotAssetRes.headers.get('x-plether-macro-source')).toBe('r2')
    expect(hotAssetRes.headers.get('cache-control')).toBe('public, max-age=31536000, immutable')

    // 2. Older R2 manifest MUST NOT override a newer Git deployment!
    const newerGitManifest = {
      ...sampleManifest,
      publicationId: 'macro-2027-01-08-r3',
      manifestRevision: 3,
      asOf: '2027-01-08T14:40:00Z',
    }
    const supersededRes = await worker.fetch(new Request('https://insights.plether.com/macro/current.json'), {
      ASSETS: makeMacroAssets(newerGitManifest),
      MACRO_MANIFEST_R2: r2Bucket,
    })
    expect(supersededRes.status).toBe(200)
    expect(supersededRes.headers.get('x-plether-macro-source')).toBe('assets')
    expect(supersededRes.headers.get('x-plether-macro-r2-superseded')).toBe('superseded_by_git_deploy')
    await expect(supersededRes.json()).resolves.toMatchObject({ publicationId: 'macro-2027-01-08-r3' })

    // 3. Cross-network R2 manifest (sepolia in mainnet) is rejected in favor of Git ASSETS
    const crossNetworkR2 = {
      ...newerR2Manifest,
      network: 'sepolia',
      asOf: '2027-01-09T00:00:00Z',
    }
    const crossRes = await worker.fetch(new Request('https://insights.plether.com/macro/current.json'), {
      ASSETS: makeMacroAssets(),
      MACRO_MANIFEST_R2: {
        get: vi.fn().mockResolvedValue({ text: async () => JSON.stringify(crossNetworkR2) }),
      },
    })
    expect(crossRes.status).toBe(200)
    expect(crossRes.headers.get('x-plether-macro-source')).toBe('assets')
    expect(crossRes.headers.get('x-plether-macro-r2-superseded')).toBe('network_mismatch')

    // 4. Malformed R2 JSON falls back cleanly to static ASSETS
    const malformedR2Res = await worker.fetch(new Request('https://insights.plether.com/macro/current.json'), {
      ASSETS: makeMacroAssets(),
      MACRO_MANIFEST_R2: { get: vi.fn().mockResolvedValue({ text: async () => '{bad json' }) },
    })
    expect(malformedR2Res.status).toBe(200)
    expect(malformedR2Res.headers.get('x-plether-macro-source')).toBe('assets')

    // 5. Missing manifest when Pages returns SPA HTML must return JSON 404 with no-store
    const missingRes = await worker.fetch(new Request('https://insights.plether.com/macro/current.json'), {
      ASSETS: makeMacroAssets(null),
    })
    expect(missingRes.status).toBe(404)
    expect(missingRes.headers.get('cache-control')).toBe('no-store')
    expect(missingRes.headers.get('content-type')).toContain('application/json')

    // Valid hashed macro asset gets immutable header; missing hashed asset returns JSON 404
    const goodAsset = await worker.fetch(
      new Request('https://insights.plether.com/macro/assets/event-cpi-2026-12-10-r1-def123456789.json'),
      { ASSETS: makeMacroAssets() },
    )
    expect(goodAsset.status).toBe(200)
    expect(goodAsset.headers.get('cache-control')).toBe('public, max-age=31536000, immutable')

    const badAsset = await worker.fetch(
      new Request('https://insights.plether.com/macro/assets/missing.json'),
      { ASSETS: makeMacroAssets() },
    )
    expect(badAsset.status).toBe(404)
    expect(badAsset.headers.get('cache-control')).toBe('no-store')
    expect(badAsset.headers.get('content-type')).toContain('application/json')
  })

  it('serves the same recorded PLXY minutes under each joint event API slug', async () => {
    const fetchMock = vi.fn()
    vi.stubGlobal('fetch', fetchMock)
    const assets = {
      fetch: vi.fn(async (input: Request | URL | string) => {
        const { pathname } = new URL(input instanceof Request ? input.url : input)
        return new Response(readFileSync('public' + pathname, 'utf8'), { headers: { 'Content-Type': 'application/json' } })
      }),
    }
    const windowFor = async (slug: string) => {
      const url = 'https://insights.plether.com/api/insights/v1/macro/events/' + slug + '/window'
      const response = await worker.fetch(new Request(url), { ASSETS: assets })
      expect(response.status).toBe(200)
      const { data } = await response.json() as { data: { slug: string; archived: boolean; finalizedMinutes: unknown[] } }
      expect(data).toMatchObject({ slug, archived: true })
      expect(data.finalizedMinutes).toHaveLength(76)
      return data.finalizedMinutes
    }
    expect(await windowFor('gdp-2026-12-23')).toEqual(await windowFor('pce-2026-12-23'))
    expect(fetchMock).not.toHaveBeenCalled()
  })

  it('rejects unsupported methods, query overrides, unknown slugs, and serves archived events directly without upstream reads', async () => {
    const fetchMock = vi.fn()
    vi.stubGlobal('fetch', fetchMock)
    const env = {
      INSIGHTS_BACKEND_URL: 'https://backend.example.com',
      ASSETS: makeMacroAssets(),
    }

    const postRes = await worker.fetch(
      new Request('https://insights.plether.com/api/insights/v1/macro/events/cpi-2026-12-10/window', { method: 'POST' }),
      env,
    )
    expect(postRes.status).toBe(405)
    expect(postRes.headers.get('cache-control')).toBe('no-store')

    const queryRes = await worker.fetch(
      new Request('https://insights.plether.com/api/insights/v1/macro/events/cpi-2026-12-10/window?cursor=1796400000'),
      env,
    )
    expect(queryRes.status).toBe(400)
    expect(queryRes.headers.get('cache-control')).toBe('no-store')

    const unknownRes = await worker.fetch(
      new Request('https://insights.plether.com/api/insights/v1/macro/events/unknown-2027-01-01/window'),
      env,
    )
    expect(unknownRes.status).toBe(404)
    expect(unknownRes.headers.get('cache-control')).toBe('no-store')

    // Archived event returns 200 (GET and HEAD parity) without calling upstream fetch
    const archivedGet = await worker.fetch(
      new Request('https://insights.plether.com/api/insights/v1/macro/events/cpi-2026-12-10/window'),
      env,
    )
    expect(archivedGet.status).toBe(200)
    expect(archivedGet.headers.get('cache-control')).toBe('public, max-age=5, s-maxage=5')
    const archivedBody = await archivedGet.json()
    expect(archivedBody.data.archived).toBe(true)
    expect(archivedBody.data.slug).toBe('cpi-2026-12-10')
    expect(fetchMock).not.toHaveBeenCalled()

    const archivedHead = await worker.fetch(
      new Request('https://insights.plether.com/api/insights/v1/macro/events/cpi-2026-12-10/window', { method: 'HEAD' }),
      env,
    )
    expect(archivedHead.status).toBe(200)
    expect(await archivedHead.text()).toBe('')
    expect(archivedHead.headers.get('content-type')).toContain('application/json')
  })

  it('isolates credentials/secrets, retries once on generation rollover, caches validated live responses by 4-part key, and handles timeout/malformed JSON', async () => {
    vi.useFakeTimers()
    vi.setSystemTime(new Date('2027-01-08T13:32:20Z'))
    try {
      const tSec = Math.floor(Date.parse('2027-01-08T13:30:00Z') / 1000)
      const cursor = Math.ceil((tSec + 120) / 30000) * 30000

      const makePagePayload = (gen: number) => ({
        meta: { chainId: 42161, blockNumber: 401000000 },
        data: {
          intervalSeconds: 60,
          cursor,
          seriesId: 'dxy-v1',
          configurationHash: sampleManifest.expectedBasket.configurationHash,
          displayPriceCap: '200000000',
          volumeChainId: 42161,
          previousCursor: cursor - 30000,
          coverageStart: tSec - 86400,
          coverageEnd: tSec + 120,
          coverageComplete: true,
          finalizedThrough: tSec + 120,
          datasetGeneration: gen,
          candles: [
            {
              timestamp: tSec - 60,
              rawOpenPrice: '94000000',
              rawHighPrice: '94000000',
              rawLowPrice: '94000000',
              rawClosePrice: '94000000',
              sampleCount: 12,
              quality: 'observed',
              revision: 12,
              priceComplete: true,
              volumeComplete: true,
              tradeCount: 0,
            },
          ],
        },
      })

      const makeCurrentPayload = (gen: number) => ({
        meta: { chainId: 42161 },
        data: {
          intervalSeconds: 60,
          seriesId: 'dxy-v1',
          configurationHash: sampleManifest.expectedBasket.configurationHash,
          displayPriceCap: '200000000',
          volumeChainId: 42161,
          coverageStart: tSec - 86400,
          coverageEnd: tSec + 120,
          coverageComplete: true,
          finalizedThrough: tSec + 120,
          datasetGeneration: gen,
          candle: {
            timestamp: tSec + 120,
            rawOpenPrice: '93900000',
            rawHighPrice: '93900000',
            rawLowPrice: '93800000',
            rawClosePrice: '93850000',
            sampleCount: 4,
            quality: 'observed',
            revision: 4,
            priceComplete: false,
            volumeComplete: false,
            tradeCount: null,
          },
        },
      })

      // First attempt hits generation rollover (page=10, current=11), second attempt succeeds (page=11, current=11)
      let currentCalls = 0
      let pageCalls = 0
      const fetchMock = vi.fn(async (input: URL | string, init?: RequestInit) => {
        const u = String(input)
        const hdrs = new Headers(init?.headers)
        expect(hdrs.get('X-Plether-Origin-Secret')).toBe('top-secret-edge')
        expect(hdrs.get('Cookie')).toBeNull()
        expect(hdrs.get('Authorization')).toBeNull()
        expect(hdrs.get('Origin')).toBeNull()

        if (u.includes('/candles/current')) {
          currentCalls += 1
          return Response.json(makeCurrentPayload(11))
        }
        pageCalls += 1
        return Response.json(makePagePayload(pageCalls === 1 ? 10 : 11))
      })
      vi.stubGlobal('fetch', fetchMock)

      const cacheStore = new Map<string, Response>()
      vi.stubGlobal('caches', {
        default: {
          match: vi.fn(async (req: Request) => cacheStore.get(req.url)?.clone()),
          put: vi.fn(async (req: Request, res: Response) => {
            cacheStore.set(req.url, res)
          }),
        },
      })

      const env = {
        INSIGHTS_BACKEND_URL: 'https://backend.example.com',
        ALB_ORIGIN_SECRET: 'top-secret-edge',
        ASSETS: makeMacroAssets(),
      }

      const liveRes = await worker.fetch(
        new Request('https://insights.plether.com/api/insights/v1/macro/events/nfp-2027-01-08/window', {
          headers: {
            Cookie: 'session=visitor-secret',
            Authorization: 'Bearer visitor-token',
            Origin: 'https://evil.example',
          },
        }),
        env,
      )
      expect(liveRes.status).toBe(200)
      expect(liveRes.headers.get('cache-control')).toBe('public, max-age=5, s-maxage=5')
      expect(pageCalls).toBe(2)
      expect(currentCalls).toBe(2)
      const body = await liveRes.json()
      expect(body.data.datasetGeneration).toBe(11)
      expect(body.data.finalizedMinutes).toHaveLength(1)
      expect(body.data.currentMinute?.timestamp).toBe(tSec + 120)

      // Verify cache key includes env, slug, effectiveAt, publicationId
      const cachedKey = [...cacheStore.keys()][0]
      expect(cachedKey).toContain('env=mainnet')
      expect(cachedKey).toContain('slug=nfp-2027-01-08')
      expect(cachedKey).toContain('effectiveAt=2027-01-08T13%3A30%3A00Z')
      expect(cachedKey).toContain('publicationId=macro-2026-12-23-r1')

      // Malformed JSON from upstream returns 502 with no-store (never cached)
      cacheStore.clear()
      fetchMock.mockResolvedValueOnce(new Response('not-json', { status: 200 }))
      const malformedRes = await worker.fetch(
        new Request('https://insights.plether.com/api/insights/v1/macro/events/nfp-2027-01-08/window'),
        env,
      )
      expect(malformedRes.status).toBe(502)
      expect(malformedRes.headers.get('cache-control')).toBe('no-store')
      expect(cacheStore.size).toBe(0)

      // Upstream 429 preserves Retry-After and no-store
      fetchMock.mockResolvedValueOnce(new Response('slow down', { status: 429, headers: { 'Retry-After': '7' } }))
      const rateLimitedRes = await worker.fetch(
        new Request('https://insights.plether.com/api/insights/v1/macro/events/nfp-2027-01-08/window'),
        env,
      )
      expect(rateLimitedRes.status).toBe(429)
      expect(rateLimitedRes.headers.get('retry-after')).toBe('7')
      expect(rateLimitedRes.headers.get('cache-control')).toBe('no-store')
    } finally {
      vi.useRealTimers()
    }
  })

  it('returns real HTTP 404 for unknown /macro slugs on direct load and rewrites social metadata + OG PNGs from published data only', async () => {
    const renderedSvgs: string[] = []
    setSvgToPngRenderer(async (svg: string) => {
      renderedSvgs.push(svg)
      return new Uint8Array([137, 80, 78, 71, 13, 10, 26, 10])
    })

    const env = { ASSETS: makeMacroAssets() }

    // Unknown slug -> REAL HTTP 404
    const notFoundRes = await worker.fetch(
      new Request('https://insights.plether.com/macro/not-a-real-event'),
      env,
    )
    expect(notFoundRes.status).toBe(404)
    expect(notFoundRes.headers.get('cache-control')).toBe('no-store')

    const scanner = await worker.fetch(
      new Request('https://insights.plether.com/macro/risk-scanner?side=short&start=5'),
      env,
    )
    expect(scanner.status).toBe(200)
    const scannerHtml = await scanner.text()
    expect(scannerHtml).toContain('Macro Risk Scanner — Plether Insights')
    expect(scannerHtml).toContain('property="og:url" content="https://insights.plether.com/macro/risk-scanner?side=short&amp;start=5"')

    // Valid event direct load -> 200 with canonical URL (no tracking params) & versioned OG image
    const eventHtmlRes = await worker.fetch(
      new Request('https://insights.plether.com/macro/cpi-2026-12-10?utm_source=x'),
      env,
    )
    expect(eventHtmlRes.status).toBe(200)
    const eventHtml = await eventHtmlRes.text()
    expect(eventHtml).toContain('US CPI (2026-12-10) — Plether Macro')
    expect(eventHtml).toContain('property="og:url" content="https://insights.plether.com/macro/cpi-2026-12-10"')
    expect(eventHtml).toContain('property="og:image" content="https://insights.plether.com/og/macro/cpi-2026-12-10/1.png"')

    // Render OG PNGs purely from published assets (no backend origin configured!)
    const recapOg = await worker.fetch(
      new Request('https://insights.plether.com/og/macro/cpi-2026-12-10/1.png'),
      env,
    )
    expect(recapOg.status).toBe(200)
    expect(recapOg.headers.get('content-type')).toBe('image/png')
    expect(renderedSvgs[0]).toContain('+0.23%')

    const scheduleOg = await worker.fetch(
      new Request('https://insights.plether.com/og/macro/nfp-2027-01-08/1.png'),
      env,
    )
    expect(scheduleOg.status).toBe(200)
    expect(renderedSvgs[1]).toContain('8 Jan 2027')
    expect(renderedSvgs[1]).toContain('13:30 UTC')
    expect(renderedSvgs[1]).not.toContain('T−') // never countdowns in cached OG images
  })

  it('preserves the selected Macro card in link previews and isolates each image in the edge cache', async () => {
    const manifest = JSON.parse(readFileSync('public/macro/current.json', 'utf8')) as MacroManifest
    const release = manifest.events.find(event => event.slug === 'nfp-2026-12-04')!
    const page = 'https://insights.plether.com/macro/' + release.slug
    const image = 'https://insights.plether.com' + release.ogImagePath
    const assets = makeMacroAssets(manifest)
    const fallback = assets.fetch.getMockImplementation()!
    assets.fetch.mockImplementation(async input => {
      const { pathname } = new URL(input instanceof Request ? input.url : input)
      return pathname === release.assetPath
        ? new Response(readFileSync('public' + pathname, 'utf8'), { headers: { 'Content-Type': 'application/json' } })
        : fallback(input)
    })
    const env = { ASSETS: assets }
    const read = async (url: string) => (await worker.fetch(new Request(url), env)).text()
    const html = await read(page + '?utm_source=social&card=print')
    expect(html).toContain(`property="og:url" content="${page}?card=print"`)
    expect(html).toContain(`property="og:image" content="${image}?card=print"`)
    expect(html).toContain(`name="twitter:image" content="${image}?card=print"`)
    expect(html).not.toContain('utm_source')
    const invalid = await read(page + '?card=print%26extra')
    expect(invalid).toContain(`property="og:image" content="${image}"`)
    expect(invalid).toContain(`property="og:url" content="${page}"`)

    // Echo the renderer input to distinguish PNG variants without a WASM dependency.
    setSvgToPngRenderer(async (svg: string) => new TextEncoder().encode(svg))
    const cached = new Map<string, Response>()
    vi.stubGlobal('caches', {
      default: {
        match: async (req: Request) => cached.get(req.url)?.clone(),
        put: async (req: Request, response: Response) => { cached.set(req.url, response) },
      },
    })
    const print = await read(image + '?card=print&source=test')
    expect(print).toContain('+90k')
    expect(print).toContain('−6k')
    const move = await read(image + '?card=move')
    expect(move).toContain('−0.37%')
    expect(move).not.toEqual(print)
    expect(await read(image + '?card=print')).toEqual(print)
    const adaptive = await read(image)
    expect(adaptive).not.toEqual(print)
    expect(await read(image + '?card=unrecognized')).toEqual(adaptive)
    expect([...cached.keys()]).toEqual([image + '?card=print', image + '?card=move', image])
    // A valid but unavailable session view also falls back to this release's default.
    expect(await read(image + '?card=session')).toEqual(adaptive)
  })

  it('enforces ?window=decision|press_conference allowlist, serves BoJ dual windows separately, and supports 90m FOMC live windows', async () => {
    const bojAssetPath = '/macro/assets/event-boj-2026-12-18-r1-boj123456789.json'
    const bojManifest = {
      ...sampleManifest,
      reservedSlugs: ['nfp', 'cpi', 'ppi', 'fomc', 'ecb', 'boj', 'methodology'],
      catalysts: [
        ...sampleManifest.catalysts,
        {
          key: 'fomc',
          title: 'Federal Reserve Rate Decision (FOMC)',
          shortTitle: 'FOMC',
          currency: 'USD',
          category: 'central_bank',
          windowPostMinutes: 90,
          secondaryHorizon: '90m',
          expectationMethod: 'cme_fedwatch',
          supportsStatementPresserReversal: true,
        },
        {
          key: 'boj',
          title: 'Bank of Japan Policy Decision',
          shortTitle: 'BoJ',
          currency: 'JPY',
          category: 'central_bank',
          windowPostMinutes: 90,
          secondaryHorizon: '90m',
          expectationMethod: 'ois_modal',
        },
      ],
      events: [
        ...sampleManifest.events,
        {
          slug: 'boj-2026-12-18',
          catalyst: 'boj',
          referencePeriod: '2026-12',
          originalScheduledAt: '2026-12-18T03:00:00Z',
          effectiveAt: null,
          timingPrecision: 'day_only',
          windowPostMinutes: 90,
          sessionWindow: {
            startAt: '2026-12-18T02:30:00Z',
            endAt: '2026-12-18T04:30:00Z',
            label: 'Tokyo Decision Window',
          },
          pressConferenceWindow: {
            scheduledAt: '2026-12-18T06:30:00Z',
            startAt: '2026-12-18T06:15:00Z',
            endAt: '2026-12-18T07:30:00Z',
            label: 'BoJ Governor Press Conference',
          },
          schedulingStatus: 'released',
          scheduleNotice: null,
          contentRevision: 1,
          activeWindowRevision: 1,
          activePressConferenceWindowRevision: 1,
          liveEnabled: false,
          hasConsensus: false,
          hasFirstActual: true,
          surpriseLabel: null,
          return15mPct: null,
          return60mPct: null,
          evidenceLabel: 'Reconstructed PLXY · minute closes',
          assetPath: bojAssetPath,
          ogImagePath: '/og/macro/boj-2026-12-18/1.png',
          valuesSummary: { previousText: '0.50%', consensusText: null, firstActualText: '0.75%' },
        },
        {
          slug: 'fomc-2027-01-27',
          catalyst: 'fomc',
          referencePeriod: '2027-01',
          originalScheduledAt: '2027-01-27T19:00:00Z',
          effectiveAt: '2027-01-27T19:00:00Z',
          timingPrecision: 'confirmed_minute',
          windowPostMinutes: 90,
          schedulingStatus: 'scheduled',
          scheduleNotice: null,
          contentRevision: 1,
          activeWindowRevision: null,
          liveEnabled: true,
          hasConsensus: true,
          hasFirstActual: false,
          surpriseLabel: null,
          return15mPct: null,
          return60mPct: null,
          evidenceLabel: 'Price data unavailable',
          assetPath: '/macro/assets/event-fomc-2027-01-27-r1-fomc12345678.json',
          ogImagePath: '/og/macro/fomc-2027-01-27/1.png',
          valuesSummary: { previousText: '4.25%', consensusText: '4.25%', firstActualText: null },
        },
      ],
    }

    const bojSnapshot = {
      schemaVersion: 1,
      publicationId: bojManifest.publicationId,
      asOf: bojManifest.asOf,
      catalyst: { key: 'boj', windowPostMinutes: 90 },
      archivedWindow: {
        slug: 'boj-2026-12-18',
        revision: 1,
        windowPart: 'decision',
        effectiveAt: null,
        windowStart: 1797561000,
        windowEnd: 1797568200,
        intervalSeconds: 60,
        chainId: 42161,
        seriesId: 'dxy-v1',
        configurationHash: sampleManifest.expectedBasket.configurationHash,
        displayPriceCap: '200000000',
        sourceType: 'pyth_reconstructed',
        datasetGeneration: null,
        coverageStart: null,
        coverageEnd: null,
        finalizedThrough: 1797568200,
        candles: [],
        missingOffsets: [],
      },
      archivedPressConferenceWindow: {
        slug: 'boj-2026-12-18',
        revision: 1,
        windowPart: 'press_conference',
        effectiveAt: '2026-12-18T06:30:00Z',
        windowStart: 1797574500,
        windowEnd: 1797579000,
        intervalSeconds: 60,
        chainId: 42161,
        seriesId: 'dxy-v1',
        configurationHash: sampleManifest.expectedBasket.configurationHash,
        displayPriceCap: '200000000',
        sourceType: 'published_candles',
        datasetGeneration: 5,
        coverageStart: 1797574500,
        coverageEnd: 1797579000,
        finalizedThrough: 1797579000,
        candles: [],
        missingOffsets: [],
      },
    }

    const assets = {
      fetch: vi.fn(async (input: Request | URL | string) => {
        const u =
          input instanceof URL
            ? input
            : new URL(typeof input === 'string' ? input : input.url)
        if (u.pathname === '/macro/current.json') {
          return new Response(JSON.stringify(bojManifest), {
            status: 200,
            headers: { 'Content-Type': 'application/json' },
          })
        }
        if (u.pathname === bojAssetPath) {
          return new Response(JSON.stringify(bojSnapshot), {
            status: 200,
            headers: { 'Content-Type': 'application/json' },
          })
        }
        return new Response('<!doctype html><html><body>SPA</body></html>', {
          status: 200,
          headers: { 'Content-Type': 'text/html' },
        })
      }),
    }

    const env = {
      INSIGHTS_BACKEND_URL: 'https://backend.example.com',
      ASSETS: assets,
    }

    // 1. Invalid ?window values and extra query params are rejected with 400 no-store
    const badSelector = await worker.fetch(
      new Request('https://insights.plether.com/api/insights/v1/macro/events/boj-2026-12-18/window?window=bogus'),
      env,
    )
    expect(badSelector.status).toBe(400)
    expect(badSelector.headers.get('cache-control')).toBe('no-store')

    const extraParam = await worker.fetch(
      new Request('https://insights.plether.com/api/insights/v1/macro/events/boj-2026-12-18/window?window=decision&cursor=1'),
      env,
    )
    expect(extraParam.status).toBe(400)

    // 2. ?window=press_conference on an event without a separate pressConferenceWindow returns 404
    const noPresser = await worker.fetch(
      new Request('https://insights.plether.com/api/insights/v1/macro/events/cpi-2026-12-10/window?window=press_conference'),
      env,
    )
    expect(noPresser.status).toBe(404)

    // 3. BoJ decision window serves mode='raw_plxy' (effectiveAt=null), while ?window=press_conference serves mode='relative' anchored at 06:30 UTC
    const bojDecisionRes = await worker.fetch(
      new Request('https://insights.plether.com/api/insights/v1/macro/events/boj-2026-12-18/window?window=decision'),
      env,
    )
    expect(bojDecisionRes.status).toBe(200)
    const bojDecisionBody = (await bojDecisionRes.json()) as { data: Record<string, unknown> }
    expect(bojDecisionBody.data.windowPart).toBe('decision')
    expect(bojDecisionBody.data.mode).toBe('raw_plxy')
    expect(bojDecisionBody.data.effectiveAt).toBeNull()

    const bojPresserRes = await worker.fetch(
      new Request('https://insights.plether.com/api/insights/v1/macro/events/boj-2026-12-18/window?window=press_conference'),
      env,
    )
    expect(bojPresserRes.status).toBe(200)
    const bojPresserBody = (await bojPresserRes.json()) as { data: Record<string, unknown> }
    expect(bojPresserBody.data.windowPart).toBe('press_conference')
    expect(bojPresserBody.data.mode).toBe('relative')
    expect(bojPresserBody.data.effectiveAt).toBe('2026-12-18T06:30:00Z')

    // 4. Live 90m FOMC window reads up to T+90m (offset +90)
    const fomcT = Math.floor(Date.parse('2027-01-27T19:00:00Z') / 1000)
    const fomcEnd = fomcT + 5400
    const cursor = Math.ceil(fomcEnd / 30000) * 30000
    const fomcCandle90 = {
      timestamp: fomcEnd - 60,
      rawOpenPrice: '94000000',
      rawHighPrice: '94000000',
      rawLowPrice: '94000000',
      rawClosePrice: '94000000',
      sampleCount: 8,
      quality: 'observed',
      revision: 1,
      priceComplete: true,
      volumeComplete: true,
      tradeCount: 0,
    }
    vi.useFakeTimers()
    try {
      vi.setSystemTime(new Date((fomcEnd + 30) * 1000))
      const fetchMock = vi.fn(async (input: Request | URL | string) => {
        const u =
          input instanceof URL
            ? input
            : new URL(typeof input === 'string' ? input : input.url)
        if (u.pathname === '/api/perps/basket/candles') {
          const reqCursor = Number(u.searchParams.get('cursor'))
          return new Response(
            JSON.stringify({
              data: {
                intervalSeconds: 60,
                cursor: reqCursor,
                previousCursor: reqCursor - 30000,
                seriesId: 'dxy-v1',
                configurationHash: sampleManifest.expectedBasket.configurationHash,
                displayPriceCap: '200000000',
                datasetGeneration: 9,
                coverageComplete: true,
                coverageStart: fomcT - 3600,
                coverageEnd: fomcEnd + 60,
                finalizedThrough: fomcEnd,
                candles: reqCursor === cursor ? [fomcCandle90] : [],
              },
              meta: { chainId: 42161 },
            }),
            { status: 200, headers: { 'Content-Type': 'application/json' } },
          )
        }
        return new Response(
          JSON.stringify({
            data: {
              intervalSeconds: 60,
              seriesId: 'dxy-v1',
              configurationHash: sampleManifest.expectedBasket.configurationHash,
              displayPriceCap: '200000000',
              datasetGeneration: 9,
              coverageComplete: true,
              coverageStart: fomcT - 3600,
              coverageEnd: fomcEnd + 60,
              finalizedThrough: fomcEnd,
              candle: null,
            },
            meta: { chainId: 42161 },
          }),
          { status: 200, headers: { 'Content-Type': 'application/json' } },
        )
      })
      vi.stubGlobal('fetch', fetchMock)

      const fomcRes = await worker.fetch(
        new Request('https://insights.plether.com/api/insights/v1/macro/events/fomc-2027-01-27/window'),
        env,
      )
      expect(fomcRes.status).toBe(200)
      const fomcBody = (await fomcRes.json()) as {
        data: { windowPostMinutes: number; finalizedMinutes: { offsetMinutes: number }[] }
      }
      expect(fomcBody.data.windowPostMinutes).toBe(90)
      expect(fomcBody.data.finalizedMinutes.some((c) => c.offsetMinutes === 90)).toBe(true)
    } finally {
      vi.useRealTimers()
    }
  })
})
