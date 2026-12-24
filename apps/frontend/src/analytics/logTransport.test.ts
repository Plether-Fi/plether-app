import { afterEach, expect, it, vi } from 'vitest'
import { createAnalyticsConfig } from './client'

afterEach(() => { vi.unstubAllGlobals(); vi.restoreAllMocks() })

it('strips OAuth query parameters from url.full and tags mainnet deployment metadata through real OTLP log transport', async () => {
  const originalPath = `${location.pathname}${location.search}${location.hash}`
  window.history.replaceState({}, '', '/perps?privy_oauth_code=secret-oauth-code&privy_oauth_state=secret-oauth-state#secret-hash')
  const fetchMock = vi.fn().mockResolvedValue(new Response('{}', { status: 200 }))
  vi.stubGlobal('fetch', fetchMock)
  const { PostHog } = await import('posthog-js')
  const sdk = new PostHog()
  sdk.init('phc_test_log_transport', {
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
    sdk.captureLog({
      level: 'error',
      body: 'frontend api request failed',
      attributes: { component: 'api_client', deployment_name: 'mainnet' },
    })
    const logsExt = (sdk as unknown as { logs?: { flush?: () => Promise<void> } }).logs
    await logsExt?.flush?.()
    await vi.waitFor(() => expect(fetchMock).toHaveBeenCalled())
    const wire = fetchMock.mock.calls.map(call => String((call[1] as RequestInit).body)).join('\n')
    expect(wire).toContain('frontend api request failed')
    expect(wire).toContain(`${location.origin}/perps`)
    expect(wire).toContain('deployment_name')
    expect(wire).toContain('deployment.environment.name')
    expect(wire).toContain('mainnet')
    expect(wire).not.toMatch(/privy_oauth_code|privy_oauth_state|secret-oauth-code|secret-oauth-state|secret-hash/)
  } finally {
    sdk.opt_out_capturing()
    window.history.replaceState({}, '', originalPath)
  }
})
