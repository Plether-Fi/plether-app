import assert from 'node:assert/strict'
import test from 'node:test'
import worker, {
  buildReferralSetCookieHeader,
  normalizeReferralCode,
  resolveReferralCookieSpec,
} from '../public/_worker.js'

function createEnv(overrides = {}) {
  return {
    BACKEND_URL: 'https://backend.example',
    ALB_ORIGIN_SECRET: 'secret-token',
    ASSETS: {
      async fetch(request) {
        const url = new URL(request.url)
        return new Response(`<html>${url.pathname}</html>`, {
          status: 200,
          headers: { 'Content-Type': 'text/html; charset=utf-8' },
        })
      },
    },
    ...overrides,
  }
}

test('normalizeReferralCode accepts self-service and partner slugs and rejects reserved paths', () => {
  assert.equal(normalizeReferralCode(' K7M4P9X2 '), 'k7m4p9x2')
  assert.equal(normalizeReferralCode('Partner_Alpha-1'), 'partner_alpha-1')
  assert.equal(normalizeReferralCode('ab'), null)
  assert.equal(normalizeReferralCode('discord'), null)
  assert.equal(normalizeReferralCode('referrals'), null)
  assert.equal(normalizeReferralCode('../evil'), null)
})

test('resolveReferralCookieSpec scopes mainnet to Domain=plether.com and Sepolia to Domain=sepolia.plether.com', () => {
  const mainnet = resolveReferralCookieSpec(new URL('https://plether.com/?ref=k7m4p9x2'))
  assert.deepEqual(mainnet, { name: 'plether_ref', domain: 'plether.com', secure: true })
  assert.match(
    buildReferralSetCookieHeader(mainnet, 'k7m4p9x2'),
    /plether_ref=k7m4p9x2; Domain=plether\.com; Path=\/; Max-Age=2592000; Secure; SameSite=Lax/,
  )

  const sepolia = resolveReferralCookieSpec(new URL('https://app.sepolia.plether.com/?ref=k7m4p9x2'))
  assert.deepEqual(sepolia, { name: 'plether_ref_sepolia', domain: 'sepolia.plether.com', secure: true })

  const local = resolveReferralCookieSpec(new URL('http://localhost:5173/?ref=k7m4p9x2'))
  assert.deepEqual(local, { name: 'plether_ref', domain: null, secure: false })
})

test('preserves /discord 302 redirect and security headers', async () => {
  const res = await worker.fetch(new Request('https://plether.com/discord'), createEnv())
  assert.equal(res.status, 302)
  assert.equal(res.headers.get('Location'), 'https://discord.gg/raBRRheEcG')
  assert.equal(res.headers.get('X-Frame-Options'), 'DENY')
  assert.equal(res.headers.get('Cache-Control'), 'private, no-store, max-age=0')
})

test('applies CSP, HSTS, and static cache headers to landing pages and assets', async () => {
  const pageRes = await worker.fetch(new Request('https://plether.com/'), createEnv())
  assert.equal(pageRes.status, 200)
  assert.equal(pageRes.headers.get('Cache-Control'), 'public, max-age=0, must-revalidate')
  assert.match(pageRes.headers.get('Content-Security-Policy') ?? '', /default-src 'self'/)
  assert.match(pageRes.headers.get('Strict-Transport-Security') ?? '', /includeSubDomains/)

  const assetRes = await worker.fetch(new Request('https://plether.com/assets/app.js'), createEnv())
  assert.equal(assetRes.headers.get('Cache-Control'), 'public, max-age=31536000, immutable')
})

test('verified active ?ref= and /r/<code> set Domain=plether.com cookie with no-store 302', async () => {
  const originalFetch = globalThis.fetch
  globalThis.fetch = async (url, init) => {
    assert.equal(String(url), 'https://backend.example/api/referrals/codes/k7m4p9x2')
    assert.equal(init.headers.get('X-Plether-Origin-Secret'), 'secret-token')
    return new Response(JSON.stringify({ data: { code: 'k7m4p9x2' } }), { status: 200 })
  }
  try {
    const res = await worker.fetch(
      new Request('https://plether.com/manifesto?ref=K7M4P9X2&utm_source=x'),
      createEnv(),
    )
    assert.equal(res.status, 302)
    assert.equal(res.headers.get('Location'), 'https://plether.com/manifesto?utm_source=x')
    assert.equal(res.headers.get('Cache-Control'), 'private, no-store, max-age=0')
    assert.match(res.headers.get('Set-Cookie') ?? '', /^plether_ref=k7m4p9x2; Domain=plether\.com;/)

    const shortRes = await worker.fetch(new Request('https://plether.com/r/k7m4p9x2'), createEnv())
    assert.equal(shortRes.status, 302)
    assert.equal(shortRes.headers.get('Location'), 'https://plether.com/')
    assert.match(shortRes.headers.get('Set-Cookie') ?? '', /^plether_ref=k7m4p9x2; Domain=plether\.com;/)
  } finally {
    globalThis.fetch = originalFetch
  }
})

test('nonexistent (404) or unavailable (503) code NEVER overwrites an existing valid cookie', async () => {
  const originalFetch = globalThis.fetch
  try {
    globalThis.fetch = async () => new Response('not found', { status: 404 })
    const res404 = await worker.fetch(
      new Request('https://plether.com/?ref=nonexistent99', {
        headers: { Cookie: 'plether_ref=alice123' },
      }),
      createEnv(),
    )
    assert.equal(res404.status, 302)
    assert.equal(res404.headers.get('Location'), 'https://plether.com/')
    assert.equal(res404.headers.get('Set-Cookie'), null)

    globalThis.fetch = async () => new Response('down', { status: 503 })
    const res503WithExisting = await worker.fetch(
      new Request('https://plether.com/?ref=partner-new', {
        headers: { Cookie: 'plether_ref=alice123' },
      }),
      createEnv(),
    )
    assert.equal(res503WithExisting.status, 302)
    assert.equal(res503WithExisting.headers.get('Set-Cookie'), null)

    // Without an existing cookie, 503 passes through preserving ?ref= so client can retry.
    const res503Fresh = await worker.fetch(
      new Request('https://plether.com/?ref=partner-new'),
      createEnv(),
    )
    assert.equal(res503Fresh.status, 200)
    assert.equal(res503Fresh.headers.get('Set-Cookie'), null)
  } finally {
    globalThis.fetch = originalFetch
  }
})
