// @vitest-environment node

import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'
import archive from '../../public/hedge-data/ecb.json'
// @ts-expect-error -- deployed as a standalone JavaScript entry point.
import worker from '../../public/_worker.js'
import { collectReferenceDays, historyUrl } from './ecb'
import { dayMs, readReferenceDays, referencePath } from './reference'
import { referenceMarket } from './basket'

const url = 'https://insights.plether.com' + referencePath
const xml = '<Envelope><Cube>' + [...archive].reverse().map(({ date, ...quotes }) =>
  '<Cube time="' + date + '">' + Object.entries(quotes).map(([code, value]) =>
    '<Cube currency="' + code + '" rate="' + value + '"/>'
  ).join('') + '<Cube currency="CZK" rate="25"/></Cube>'
).join('') + '</Cube></Envelope>'

beforeEach(() => {
  vi.spyOn(Date, 'now').mockReturnValue(Date.parse(archive.at(-1)!.date) + dayMs)
})

afterEach(() => {
  vi.unstubAllGlobals()
  vi.restoreAllMocks()
})

describe('ECB daily series', () => {
  it('reads split XML tags, drops unused currencies, and cancels after 270 complete days', async () => {
    const cancel = vi.fn()
    const stream = new ReadableStream({
      start(controller) {
        const bytes = new TextEncoder().encode(xml)
        for (let i = 0; i < bytes.length; i += 701) controller.enqueue(bytes.slice(i, i + 701))
      },
      cancel,
    })
    expect(await collectReferenceDays(stream)).toEqual(archive)
    expect(cancel).toHaveBeenCalledOnce()
  })

  it('rejects invalid quotes, omitted days, repeated or future dates and incomplete history', () => {
    const replace = (fields: object) => [{ ...archive[0], ...fields }, ...archive.slice(1)]
    for (const fields of [{ USD: '0' }, { JPY: '-2' }, { CAD: '1e10' }, { PLN: undefined },
      { date: '2025-02-29' }, { date: archive[1].date }]) {
      expect(() => readReferenceDays(replace(fields))).toThrow()
    }
    expect(() => readReferenceDays([archive[0], ...archive.slice(12)])).toThrow(/gap/)
    expect(() => readReferenceDays(archive.slice(-240))).toThrow(/window/)
    expect(() => readReferenceDays([...archive, { ...archive[0], date: new Date(Date.now() + dayMs).toISOString().slice(0, 10) }])).toThrow(/window/)
    expect(() => referenceMarket({ ...archive[0], USD: '10' })).toThrow()
    expect(() => referenceMarket({ ...archive[0], PLN: '99000' })).toThrow()
  })

  it('does not trust truncated, duplicate or unbounded XML responses', async () => {
    const duplicate = xml.replace('<Cube currency="USD"', '<Cube currency="USD" rate="2"/><Cube currency="USD"')
    await expect(collectReferenceDays(new Response(duplicate).body!)).rejects.toThrow(/Duplicate/)
    await expect(collectReferenceDays(new Response(xml.slice(0, -1000)).body!)).rejects.toThrow(/Truncated/)
    await expect(collectReferenceDays(new Response('x'.repeat(660000)).body!)).rejects.toThrow(/limit/)
  })
})

describe('FX Sandbox reference data at the edge', () => {
  it('fetches one public upstream URL, strips user details and caches only by path', async () => {
    const fetch = vi.fn().mockResolvedValue(new Response(xml))
    const cache = { match: vi.fn().mockResolvedValue(undefined), put: vi.fn().mockResolvedValue(undefined) }
    vi.stubGlobal('fetch', fetch)
    vi.stubGlobal('caches', { default: cache })
    const ctx = { waitUntil: vi.fn() }
    const request = new Request(url + '?private=123', { headers: { Cookie: 'private=456', Authorization: 'abc' } })
    const result = await worker.fetch(request, {}, ctx)
    expect(fetch).toHaveBeenCalledExactlyOnceWith(historyUrl, { signal: expect.any(AbortSignal), redirect: 'error' })
    expect(cache.match.mock.calls[0][0].url).toBe(url)
    expect(cache.put.mock.calls[0][0].url).toBe(url)
    expect(ctx.waitUntil).toHaveBeenCalledOnce()
    expect(result.headers.get('x-rates-source')).toBe('ecb')
    expect(result.headers.get('cache-control')).toBe('public, max-age=3600')
    expect(result.headers.get('content-security-policy')).toContain("default-src 'self'")
    expect(await result.json()).toEqual(archive)

    cache.match.mockResolvedValue(cache.put.mock.calls[0][1])
    const head = await worker.fetch(new Request(url, { method: 'HEAD' }), {})
    expect(head.body).toBeNull()
    expect(head.headers.get('x-rates-source')).toBe('ecb')
    expect(fetch).toHaveBeenCalledOnce()
  })

  it('uses the bundled data with a short TTL if cache and upstream fail', async () => {
    vi.stubGlobal('caches', { default: { match: vi.fn().mockRejectedValue(new Error('cache miss')) } })
    vi.stubGlobal('fetch', vi.fn().mockResolvedValue(new Response('<html>Unexpected</html>')))
    const assets = { fetch: vi.fn().mockResolvedValue(Response.json(archive)) }
    const result = await worker.fetch(new Request(url + '?private=123'), { ASSETS: assets })
    expect(assets.fetch.mock.calls[0][0].url).toBe(url)
    expect(result.headers.get('x-rates-source')).toBe('snapshot')
    expect(result.headers.get('cache-control')).toBe('public, max-age=300')
    expect(await result.json()).toEqual(archive)
  })

  it('returns an uncached error if the fallback is missing', async () => {
    vi.stubGlobal('fetch', vi.fn().mockRejectedValue(new Error('timeout')))
    const assets = { fetch: vi.fn().mockResolvedValue(new Response('<html/>', { headers: { 'Content-Type': 'text/html' } })) }
    const result = await worker.fetch(new Request(url), { ASSETS: assets })
    expect(result.status).toBe(503)
    expect(result.headers.get('cache-control')).toBe('no-store')
  })
})
