import { gunzipSync } from 'node:zlib'
import { afterEach, expect, it, vi } from 'vitest'
import { startAnalytics, trackInteraction, viewPage } from './client'
import { setConsent } from './consent'

afterEach(() => {
  vi.restoreAllMocks()
  vi.unstubAllEnvs()
  vi.unstubAllGlobals()
})

it('sends only allowlisted properties through the real SDK, without an SDK retry queue', async () => {
  vi.stubEnv('VITE_POSTHOG_KEY', 'phc_test')
  vi.stubEnv('VITE_DEPLOYMENT_ENV', 'development')
  const fetchMock = vi.fn().mockResolvedValue(new Response('{}'))
  vi.stubGlobal('fetch', fetchMock)
  // The SDK drops virtual browsers by default.
  const { default: sdk } = await import('posthog-js/dist/module.slim.no-external')
  const init = sdk.init.bind(sdk)
  vi.spyOn(sdk, 'init').mockImplementation((key, config) =>
    init(key, { ...config, opt_out_useragent_filter: true }),
  )
  const bodies: Blob[] = []
  const beacon = vi.fn((_url: string, data: Blob) => { bodies.push(data); return true })
  Object.defineProperty(navigator, 'sendBeacon', { configurable: true, value: beacon })
  const original = window.location.href
  const hash = '0x' + 'ab'.repeat(32)
  window.history.replaceState({}, '', '/tx/' + hash + '?search=sensitive#sensitive')
  vi.spyOn(document, 'referrer', 'get').mockReturnValue('https://example.test/sensitive?token=sensitive')
  setConsent('granted')
  const stop = startAnalytics()
  try {
    viewPage(window.location.pathname)
    trackInteraction('search', 'global_transaction')
    await vi.waitFor(() => { expect(beacon).toHaveBeenCalledTimes(2) })
    expect(fetchMock).not.toHaveBeenCalled()
    const wire = (await Promise.all(bodies.map(async body => {
      const bytes = Buffer.from(await body.arrayBuffer())
      return (bytes[0] === 0x1f ? gunzipSync(bytes) : bytes).toString()
    }))).join('\n')
    expect(wire).toContain('"$pathname":"/tx/:txHash"')
    expect(wire).toContain('"$referring_domain":"example.test"')
    expect(wire).toContain('"$process_person_profile":false')
    expect(wire).toContain('"$session_id"')
    expect(wire).toContain('"target":"global_transaction"')
    expect(wire).not.toContain(hash)
    expect(wire).not.toMatch(/sensitive|\$set|\$title|\$user_id|\$initial_/)
    setConsent('denied')
    viewPage('/')
    expect(beacon).toHaveBeenCalledTimes(2)
  } finally {
    stop?.()
    Reflect.deleteProperty(navigator, 'sendBeacon')
    window.history.replaceState({}, '', original)
  }
})
