import { afterEach, expect, it, vi } from 'vitest'
import { createAnalyticsConfig } from './client'

afterEach(() => {
  localStorage.clear()
  sessionStorage.clear()
  vi.unstubAllGlobals()
  vi.restoreAllMocks()
})

it('sends coarse attribution and env=mainnet without leaking raw query strings, hashes, or wallet addresses on the wire', async () => {
  // No live project, no network: intercept the final fetch body through the real
  // posthog-js SDK to verify before_send strips $current_url/$session_entry_* queries.
  const fetchMock = vi.fn().mockResolvedValue(new Response('{}', { status: 200 }))
  vi.stubGlobal('fetch', fetchMock)
  const originalHref = window.location.href
  const referrerDescriptor = Object.getOwnPropertyDescriptor(document, 'referrer')
  window.history.replaceState(
    {},
    '',
    '/?src=x_brand&wallet=0x5a71a4094Ec81165Ada48AA4c27dA48ec27E0d6B&secret_query=drop_me&utm_campaign=raw_utm&gclid=raw_click#secret_hash'
  )
  Object.defineProperty(document, 'referrer', {
    configurable: true,
    value: 'https://plether.com/manifesto?ref_secret=123#ref_hash',
  })

  const { PostHog } = await import('posthog-js')
  const sdk = new PostHog()
  sdk.init('phc_test_attribution_wire', {
    ...createAnalyticsConfig(0, 'mainnet'),
    api_host: 'https://telemetry.invalid',
    api_transport: 'fetch',
    request_batching: false,
    disable_compression: true,
    advanced_disable_flags: true,
    disable_external_dependency_loading: true,
    capture_performance: false,
    opt_out_useragent_filter: true,
  })
  try {
    sdk.capture('perps page viewed', {
      surface: 'perps',
      env: 'mainnet',
      deployment_name: 'mainnet',
      src: 'x_brand',
    })
    await vi.waitFor(() => expect(fetchMock).toHaveBeenCalled())
    const wire = fetchMock.mock.calls.map(call => String((call[1] as RequestInit).body)).join('\n')
    expect(wire).toContain('"env":"mainnet"')
    expect(wire).toContain('"src":"x_brand"')
    expect(wire).toContain('"$referrer":"https://plether.com/"')
    expect(wire).toContain('"$referring_domain":"plether.com"')
    expect(wire).toContain('"$session_entry_referrer":"https://plether.com/"')
    expect(wire).toContain(`"$session_entry_url":"${window.location.origin}/"`)
    expect(wire).toContain(`"$current_url":"${window.location.origin}/"`)
    expect(wire).not.toMatch(/secret_query|drop_me|0x5a71a4094Ec81165Ada48AA4c27dA48ec27E0d6B|raw_utm|raw_click|secret_hash|ref_secret|ref_hash|manifesto|utm_campaign|gclid|"\$set"|"\$set_once"/)
  } finally {
    sdk.opt_out_capturing()
    window.history.replaceState({}, '', originalHref)
    if (referrerDescriptor) {
      Object.defineProperty(document, 'referrer', referrerDescriptor)
    }
  }
})
