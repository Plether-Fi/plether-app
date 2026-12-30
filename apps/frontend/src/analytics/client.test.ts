import { describe, expect, it, vi, beforeEach } from 'vitest'
import { captureEntryAttribution, captureInsightsAttributionOnce } from './attribution'
import {
  trackPerpsBridgeEvent,
  trackPerpsMarginLifecycle,
  trackPerpsOrderLifecycle,
  trackPerpsPageViewed,
  trackVaultsEvent,
} from './perps'
import {
  captureAnalyticsEvent,
  captureFrontendLog,
  captureReactException,
  createAnalyticsConfig,
  getAnalyticsConsentPreference,
  initAnalytics,
  isAnalyticsEnabled,
  resetAnalyticsForTests,
  resolveAnalyticsEnvironment,
  resolveDeploymentName,
  sanitizeAnalyticsProperties,
  sanitizeFrontendLogAttributes,
  sanitizeFrontendLogRecord,
  setAnalyticsConsentPreference,
  stripUrlQueryAndHash,
} from './client'

const posthogMock = vi.hoisted(() => ({
  capture: vi.fn(),
  captureLog: vi.fn(),
  captureException: vi.fn(),
  init: vi.fn(),
  opt_in_capturing: vi.fn(),
  opt_out_capturing: vi.fn(),
  startSessionRecording: vi.fn(),
  stopSessionRecording: vi.fn(),
}))

vi.mock('posthog-js', () => ({
  default: posthogMock,
}))

describe('analytics client', () => {
  it('queues sanitized React exceptions while loading and includes component stack and release', async () => {
    resetAnalyticsForTests()
    vi.stubEnv('VITE_POSTHOG_KEY', 'phc_test')
    setAnalyticsConsentPreference('granted')
    const initialization = initAnalytics()
    const error = new Error('Cannot read properties of undefined')
    captureReactException(error, { componentStack: '\n    at Funding (/src/Funding.tsx:10:1)' }, 'uncaught')
    await initialization
    expect(posthogMock.captureException).toHaveBeenCalledWith(expect.any(Error), expect.objectContaining({
      error_category: 'uncaught', component_stack: expect.stringContaining('Funding'), build_commit: expect.any(String),
    }))
    expect(posthogMock.captureException.mock.lastCall?.[0]).not.toBe(error)
  })
  it('never throws from exception reporting, including malformed error getters', () => {
    const error = new Error('hidden')
    Object.defineProperty(error, 'message', { get() { throw new Error('getter') } })
    expect(() => captureReactException(error, {}, 'uncaught')).not.toThrow()
  })
  it('omits credentials and signed payloads from replay network metadata', () => {
    const mask = createAnalyticsConfig(0.05, 'sepolia').session_recording?.maskCapturedNetworkRequestFn
    const input = { name: '/api/aa/rpc?token=secret', entryType: 'resource', startTime: 0, duration: 1,
      requestHeaders: { 'X-Plether-AA-Recovery': 'secret' }, responseHeaders: { 'X-Plether-AA-Recovery': 'secret' },
      requestBody: 'signed operation', responseBody: 'credential' }
    const result = mask?.(input)
    expect(result).toEqual({ name: '/api/aa/rpc', entryType: 'resource', startTime: 0, duration: 1 })
  })
  it.each([
    'https://auth.privy.io/api/v1/users/did:privy:private/wallets',
    'https://api.privy.io/v1/wallets/private-wallet-id',
    'https://ethereum.rpc.privy.systems/private-app-id',
    '/oauth/callback?code=private-code#private-token',
    '/api/auth/session',
  ])('excludes authentication and Privy requests from replay: %s', (name) => {
    const mask = createAnalyticsConfig(0.05, 'sepolia').session_recording?.maskCapturedNetworkRequestFn
    expect(mask?.({ name, entryType: 'resource', startTime: 0, duration: 1 })).toBeNull()
  })
  it('blocks Privy and app-owned wallet dialogs from session replay', () => {
    const config = createAnalyticsConfig(0.05, 'sepolia')
    expect(config.session_recording?.blockSelector).toBe('.ph-no-record, #privy-dialog, #privy-modal-content, [id^="headlessui-dialog-"]')
  })
  it('keeps exception metadata but drops SDK URL and arbitrary context properties', () => {
    const before = createAnalyticsConfig(0.05, 'sepolia').before_send
    if (typeof before !== 'function') throw new Error('missing exception privacy filter')
    const result = before({ uuid: 'test', event: '$exception', properties: {
      token: 'phc_public_project_key', support_reference: 'ui-test-reference',
      $exception_list: [{ type: 'TypeError', value: 'Cannot read properties of undefined' }],
      $session_id: 'session', build_commit: 'release', component_stack: 'at Funding',
      $current_url: 'https://rpc.example/secret', $referrer: 'private', request: 'signed operation',
    } })
    expect(result?.properties).toEqual({
      token: 'phc_public_project_key', support_reference: 'ui-test-reference',
      $exception_list: [{ type: 'TypeError', value: 'Cannot read properties of undefined' }],
      $session_id: 'session', build_commit: 'release', component_stack: 'at Funding',
    })
  })
  it('starts analytics immediately for a startup crash and preserves its support reference', async () => {
    vi.stubEnv('VITE_POSTHOG_KEY', 'phc_test')
    setAnalyticsConsentPreference('granted')
    captureReactException(new TypeError('startup failed'), {}, 'caught', 'ui-test-reference')
    await initAnalytics()
    expect(posthogMock.captureException).toHaveBeenCalledOnce()
    expect(posthogMock.captureException).toHaveBeenCalledWith(expect.any(Error), expect.objectContaining({ support_reference: 'ui-test-reference' }))
    expect(sanitizeFrontendLogAttributes({ support_reference: 'ui-test-reference', token: 'secret' }))
      .toEqual({ support_reference: 'ui-test-reference' })
  })
  beforeEach(() => {
    localStorage.clear()
    vi.unstubAllEnvs()
    window.history.replaceState({}, '', '/')
    resetAnalyticsForTests()
    vi.clearAllMocks()
  })

  it('keeps only allow-listed properties', () => {
    expect(sanitizeAnalyticsProperties({
      surface: 'perps',
      direction: 'long',
      wallet_address: '0x5a71a4094Ec81165Ada48AA4c27dA48ec27E0d6B',
      wallet_family: 'MetaMask',
      wallet_version: '12.0.0',
      manifest_version: 'perps-aa-arbitrum-sepolia-v2',
      exact_amount: '1000',
      arbitrary: 'value',
    })).toEqual({
      surface: 'perps',
      direction: 'long',
      wallet_family: 'MetaMask',
      wallet_version: '12.0.0',
      manifest_version: 'perps-aa-arbitrum-sepolia-v2',
    })
  })

  it('retains bounded preparation diagnostics while dropping raw error context', () => {
    expect(sanitizeAnalyticsProperties({ error_code: 'undecoded_revert', stage: 'commit_simulation',
      contract_function: 'commitOrder', error_message: 'user@example.com', revert_data: '0x12345678',
      wallet_address: '0x5a71a4094Ec81165Ada48AA4c27dA48ec27E0d6B', rpc_payload: 'signed payload',
    })).toEqual({ error_code: 'undecoded_revert', stage: 'commit_simulation', contract_function: 'commitOrder' })
  })

  it('redacts address-like, tx-hash-like, and email-like values', () => {
    expect(sanitizeAnalyticsProperties({
      surface: '0x5a71a4094Ec81165Ada48AA4c27dA48ec27E0d6B',
      button_id: '0x1111111111111111111111111111111111111111111111111111111111111111',
      validation_reason: 'user@example.com',
    })).toEqual({
      surface: '[redacted]',
      button_id: '[redacted]',
      validation_reason: '[redacted]',
    })
  })

  it('drops null, undefined, and non-finite numeric values', () => {
    expect(sanitizeAnalyticsProperties({
      surface: 'perps',
      duration_ms: Number.NaN,
      modal_id: undefined,
      close_reason: null,
    })).toEqual({
      surface: 'perps',
    })
  })

  it('does not capture when analytics is disabled', () => {
    captureAnalyticsEvent('perps button clicked', {
      button_id: 'review_trade',
      surface: 'perps',
    })

    expect(posthogMock.capture).not.toHaveBeenCalled()
  })

  it('flushes captures queued while the analytics bundle loads', async () => {
    vi.stubEnv('VITE_POSTHOG_KEY', 'phc_test')
    setAnalyticsConsentPreference('granted')

    const initialization = initAnalytics()
    captureAnalyticsEvent('perps button clicked', {
      button_id: 'review_trade',
      surface: 'perps',
    })
    await initialization

    expect(posthogMock.init).toHaveBeenCalledOnce()
    expect(posthogMock.capture).toHaveBeenCalledWith('perps button clicked', {
      button_id: 'review_trade',
      surface: 'perps',
      env: 'development',
    })
  })

  it('does not initialize PostHog or capture telemetry before explicit opt-in consent', async () => {
    vi.stubEnv('VITE_POSTHOG_KEY', 'phc_test')
    expect(getAnalyticsConsentPreference()).toBe('unset')

    await initAnalytics()
    captureAnalyticsEvent('perps button clicked', { button_id: 'review_trade', surface: 'perps' })
    captureFrontendLog('error', 'frontend failed', { component: 'react_root' })
    captureReactException(new Error('blocked without consent'), {}, 'uncaught')

    expect(posthogMock.init).not.toHaveBeenCalled()
    expect(posthogMock.capture).not.toHaveBeenCalled()
    expect(posthogMock.captureLog).not.toHaveBeenCalled()
    expect(posthogMock.captureException).not.toHaveBeenCalled()
    expect(isAnalyticsEnabled()).toBe(false)
  })

  it('stops recording and opts out immediately when a user revokes analytics consent', async () => {
    vi.stubEnv('VITE_POSTHOG_KEY', 'phc_test')
    setAnalyticsConsentPreference('granted')
    await initAnalytics()
    expect(isAnalyticsEnabled()).toBe(true)

    setAnalyticsConsentPreference('denied')
    expect(posthogMock.stopSessionRecording).toHaveBeenCalledOnce()
    expect(posthogMock.opt_out_capturing).toHaveBeenCalledOnce()
    expect(isAnalyticsEnabled()).toBe(false)

    captureAnalyticsEvent('perps button clicked', { button_id: 'review_trade', surface: 'perps' })
    captureFrontendLog('error', 'should not send', { component: 'react_root' })
    expect(posthogMock.capture).not.toHaveBeenCalled()
    expect(posthogMock.captureLog).not.toHaveBeenCalled()

    setAnalyticsConsentPreference('granted')
    expect(posthogMock.opt_in_capturing).toHaveBeenCalledOnce()
    expect(isAnalyticsEnabled()).toBe(true)
  })

  it('configures privacy-safe structured logs with deployment metadata', () => {
    expect(createAnalyticsConfig(0.05, 'sepolia')).toEqual(expect.objectContaining({
      disable_capture_url_hashes: true,
      logs: expect.objectContaining({
        serviceName: 'plether-web',
        environment: 'sepolia',
        serviceVersion: expect.any(String),
        resourceAttributes: {
          'deployment.environment.name': 'sepolia',
        },
        captureConsoleLogs: false,
        maxLogsPerInterval: 100,
        beforeSend: sanitizeFrontendLogRecord,
      }),
    }))
  })

  it('strips query parameters and hashes from URLs on regular events in before_send', () => {
    const before = createAnalyticsConfig(0.05, 'mainnet').before_send
    if (typeof before !== 'function') throw new Error('missing before_send filter')
    const result = before({
      uuid: 'test',
      event: 'perps button clicked',
      properties: {
        surface: 'perps',
        $current_url: 'https://app.plether.com/perps?privy_oauth_code=secret_code&privy_oauth_state=secret_state#frag',
        $referrer: 'https://auth.privy.io/callback?code=secret',
      },
    })
    expect(result?.properties).toEqual({
      surface: 'perps',
      $current_url: 'https://app.plether.com/perps',
      $referrer: 'https://auth.privy.io/',
    })
  })

  it.each([
    ['sepolia', '19999999', true],
    ['sepolia', '1999999a', false],
    ['mainnet', 'ffffffff', true],
    ['development', 'ffffffff', true],
  ] as const)('samples product events and Web Vitals together on %s for session suffix %s', (env, suffix, included) => {
    const before = createAnalyticsConfig(0.05, env).before_send
    if (typeof before !== 'function') throw new Error('missing before_send filter')
    const properties = {
      $session_id: '019ef924-47fc-7000-8d54-fe50' + suffix,
      $current_url: 'https://app.sepolia.plether.com/?secret=hidden',
    }
    for (const event of ['perps page viewed', 'wallet_connection_state_changed', '$web_vitals', 'perps order executed']) {
      const result = before({ event, uuid: 'test', properties })
      if (included) expect(result?.properties.$current_url).toBe('https://app.sepolia.plether.com/')
      else expect(result).toBeNull()
    }
    expect(before({ event: '$exception', uuid: 'test', properties })?.properties).toEqual({ $session_id: properties.$session_id })
    expect(before({ event: '$snapshot', uuid: 'test', properties })?.event).toBe('$snapshot')
  })

  it('uses one fallback sampling decision per page when a Sepolia event lacks a usable session ID', () => {
    const random = vi.spyOn(Math, 'random').mockReturnValueOnce(0.1).mockReturnValue(0)
    try {
      const before = createAnalyticsConfig(0, 'sepolia').before_send
      if (typeof before !== 'function') throw new Error('missing before_send filter')
      expect(before({ event: 'perps page viewed', uuid: 'one', properties: {} })).toBeNull()
      expect(before({ event: '$web_vitals', uuid: 'two', properties: { $session_id: 'invalid' } })).toBeNull()
      expect(random).toHaveBeenCalledOnce()
    } finally {
      random.mockRestore()
    }
  })

  it('allow-lists structured log attributes and redacts embedded sensitive values', () => {
    expect(sanitizeFrontendLogAttributes({
      component: 'perps_trade_ticket',
      operation: 'order_commit',
      outcome: 'failure',
      error_category: 'failed for user@example.com',
      http_status: 503,
      timeout_ms: 180_000,
      wallet_address: '0x5a71a4094Ec81165Ada48AA4c27dA48ec27E0d6B',
      details: { rpc: 'payload' },
    })).toEqual({
      component: 'perps_trade_ticket',
      operation: 'order_commit',
      outcome: 'failure',
      error_category: 'failed for [redacted]',
      http_status: 503,
      timeout_ms: 180_000,
    })
  })

  it('sanitizes log records and strips OAuth query strings from url.full before they enter the PostHog buffer', () => {
    expect(sanitizeFrontendLogRecord({
      body: 'request failed for 0x5a71a4094Ec81165Ada48AA4c27dA48ec27E0d6B',
      level: 'error',
      attributes: {
        component: 'api_client',
        authorization: 'Bearer secret',
        'url.full': 'https://app.plether.com/perps?privy_oauth_code=secret_code&privy_oauth_state=secret_state#frag',
      },
    })).toEqual({
      body: 'request failed for [redacted]',
      level: 'error',
      attributes: {
        component: 'api_client',
        'url.full': 'https://app.plether.com/perps',
      },
    })
  })

  it('strips query parameters, fragments, credentials, and embedded addresses from logged URLs', () => {
    expect(stripUrlQueryAndHash('https://app.plether.com/?privy_oauth_code=abc&privy_oauth_state=def#token'))
      .toBe('https://app.plether.com/')
    expect(stripUrlQueryAndHash('https://app.plether.com/user/0x5a71a4094Ec81165Ada48AA4c27dA48ec27E0d6B?code=1'))
      .toBe('https://app.plether.com/user/[redacted]')
    expect(stripUrlQueryAndHash('javascript:alert(1)')).toBeUndefined()
  })

  it('accepts only fixed endpoint and response-format values and valid Cloudflare Ray IDs', () => {
    expect(sanitizeFrontendLogAttributes({ endpoint: 'get_perps_basket_latest', response_format: 'html', cf_ray: 'a55dad75ebc80296-WAW' }))
      .toEqual({ endpoint: 'get_perps_basket_latest', response_format: 'html', cf_ray: 'a55dad75ebc80296-WAW' })
    expect(sanitizeFrontendLogAttributes({ endpoint: '/user/private-account', response_format: 'text/html; token=secret', cf_ray: 'Bearer secret' }))
      .toEqual({})
  })

  it('does not capture structured logs when analytics is disabled', () => {
    captureFrontendLog('error', 'frontend failed', { component: 'react_root' })
    expect(posthogMock.captureLog).not.toHaveBeenCalled()
  })

  it('keeps exporter exceptions out of the transaction lifecycle', async () => {
    vi.stubEnv('VITE_POSTHOG_KEY', 'phc_test')
    setAnalyticsConsentPreference('granted')
    await initAnalytics()
    posthogMock.capture.mockImplementationOnce(() => { throw new Error('export unavailable') })
    posthogMock.captureLog.mockImplementationOnce(() => { throw new Error('export unavailable') })
    expect(() => captureAnalyticsEvent('perps sponsored operation', { stage: 'submitting' })).not.toThrow()
    expect(() => captureFrontendLog('error', 'Sponsored operation failed', { stage: 'submitting' })).not.toThrow()
  })

  it('attaches deployment_name on both sepolia and mainnet events and logs', async () => {
    vi.stubEnv('VITE_POSTHOG_KEY', 'phc_test')
    vi.stubEnv('VITE_DEPLOYMENT_ENV', 'sepolia')
    setAnalyticsConsentPreference('granted')
    await initAnalytics()
    captureAnalyticsEvent('perps sponsored operation', { stage: 'submitting' })
    expect(posthogMock.capture).toHaveBeenCalledWith('perps sponsored operation', {
      stage: 'submitting',
      env: 'sepolia',
      deployment_name: 'sepolia',
    })
    captureFrontendLog('error', 'frontend api request failed', { component: 'api_client' })
    expect(posthogMock.captureLog).toHaveBeenCalledWith(expect.objectContaining({
      attributes: expect.objectContaining({ component: 'api_client', env: 'sepolia', deployment_name: 'sepolia' }),
    }))

    resetAnalyticsForTests()
    vi.clearAllMocks()
    vi.stubEnv('VITE_POSTHOG_KEY', 'phc_test')
    vi.stubEnv('VITE_DEPLOYMENT_ENV', 'mainnet')
    setAnalyticsConsentPreference('granted')
    await initAnalytics()
    captureAnalyticsEvent('perps sponsored operation', { stage: 'submitting' })
    expect(posthogMock.capture).toHaveBeenCalledWith('perps sponsored operation', {
      stage: 'submitting',
      env: 'mainnet',
      deployment_name: 'mainnet',
    })
    captureFrontendLog('error', 'frontend api request failed', { component: 'api_client' })
    expect(posthogMock.captureLog).toHaveBeenCalledWith(expect.objectContaining({
      attributes: expect.objectContaining({ component: 'api_client', env: 'mainnet', deployment_name: 'mainnet' }),
    }))
  })

  it('infers deployment_name from canonical Plether hostnames when VITE_DEPLOYMENT_ENV is absent', () => {
    expect(resolveDeploymentName('app.plether.com')).toBe('mainnet')
    expect(resolveDeploymentName('app.sepolia.plether.com')).toBe('sepolia')
    expect(resolveDeploymentName('localhost')).toBeUndefined()
  })

  it('attaches consistent env=mainnet and allowlisted coarse src tags across consented events, logs, and exceptions', async () => {
    vi.stubEnv('VITE_POSTHOG_KEY', 'phc_test')
    vi.stubEnv('VITE_DEPLOYMENT_ENV', 'mainnet')
    window.history.replaceState({}, '', '/?src=x_brand&wallet=0x5a71a4094Ec81165Ada48AA4c27dA48ec27E0d6B&secret=1')
    setAnalyticsConsentPreference('granted')
    await initAnalytics()

    expect(resolveAnalyticsEnvironment()).toBe('mainnet')
    expect(posthogMock.init).toHaveBeenCalledWith(
      'phc_test',
      expect.objectContaining({
        disable_persistence: true,
        person_profiles: 'never',
        save_campaign_params: false,
        disable_capture_url_hashes: true,
        logs: expect.objectContaining({ environment: 'mainnet' }),
      })
    )

    captureAnalyticsEvent('perps page viewed', { surface: 'perps' })
    expect(posthogMock.capture).toHaveBeenCalledWith('perps page viewed', {
      surface: 'perps',
      env: 'mainnet',
      deployment_name: 'mainnet',
      src: 'x_brand',
    })

    captureFrontendLog('warn', 'oracle sync delayed', { component: 'oracle' })
    expect(posthogMock.captureLog).toHaveBeenCalledWith(expect.objectContaining({
      attributes: expect.objectContaining({
        component: 'oracle',
        env: 'mainnet',
        deployment_name: 'mainnet',
      }),
    }))

    captureReactException(new Error('render failed'), {}, 'caught')
    expect(posthogMock.captureException).toHaveBeenCalledWith(expect.any(Error), expect.objectContaining({
      env: 'mainnet',
      deployment_name: 'mainnet',
    }))
  })

  it('drops unallowlisted src and env values during sanitization', () => {
    expect(sanitizeAnalyticsProperties({
      surface: 'perps',
      src: 'x_founder',
      env: 'mainnet',
    })).toEqual({
      surface: 'perps',
      src: 'x_founder',
      env: 'mainnet',
    })

    expect(sanitizeAnalyticsProperties({
      surface: 'perps',
      src: 'untrusted_campaign',
      env: 'arbitrary_env',
    })).toEqual({
      surface: 'perps',
    })
  })

  it('strips raw query strings, hashes, campaign params, and person-linking fields in before_send while keeping origin-only referrer', () => {
    const beforeSend = createAnalyticsConfig(0.05, 'mainnet').before_send
    if (typeof beforeSend !== 'function') throw new Error('missing before_send filter')

    const result = beforeSend({
      uuid: 'test-attribution',
      event: 'perps page viewed',
      properties: {
        token: 'phc_public_project_key',
        surface: 'perps',
        env: 'mainnet',
        src: 'insights',
        $current_url: 'https://app.plether.com/vaults?src=insights&wallet=0x5a71a4094Ec81165Ada48AA4c27dA48ec27E0d6B#secret',
        $pathname: '/vaults?token=secret#frag',
        $referrer: 'https://plether.com/manifesto?ref_secret=123#frag',
        $referring_domain: 'plether.com',
        $initial_referrer: 'https://plether.com/manifesto?ref_secret=123',
        $initial_referring_domain: 'plether.com',
        $search: '?wallet=0x5a71a4094Ec81165Ada48AA4c27dA48ec27E0d6B',
        ph_keyword: 'private search',
        utm_source: 'twitter',
        utm_campaign: 'raw_campaign',
        gclid: 'click_id_123',
        fbclid: 'fb_123',
        $set: { email: 'user@example.com' },
        $set_once: { $initial_utm_source: 'twitter' },
      },
    })

    expect(result?.properties).toEqual({
      token: 'phc_public_project_key',
      surface: 'perps',
      env: 'mainnet',
      src: 'insights',
      $current_url: 'https://app.plether.com/vaults',
      $pathname: '/vaults',
      $referrer: 'https://plether.com/',
      $referring_domain: 'plether.com',
      $initial_referrer: 'https://plether.com/',
      $initial_referring_domain: 'plether.com',
    })
  })

  it('immediately starts loading analytics on a tagged landing only after consent', async () => {
    vi.stubEnv('MODE', 'production')
    vi.stubEnv('VITE_POSTHOG_KEY', 'phc_test')
    window.history.replaceState({}, '', '/?src=insights')
    captureEntryAttribution()
    captureInsightsAttributionOnce()
    setAnalyticsConsentPreference('denied')
    expect(posthogMock.init).not.toHaveBeenCalled()
    setAnalyticsConsentPreference('granted')
    trackPerpsPageViewed()
    await vi.waitFor(() => expect(posthogMock.init).toHaveBeenCalledOnce())
    expect(posthogMock.capture).toHaveBeenCalledExactlyOnceWith(
      'perps page viewed',
      expect.objectContaining({ arrival_source: 'insights', arrival_destination: 'trade' }),
    )
  })

  it('attributes only consented views and conversions to the original Insights destination', async () => {
    vi.stubEnv('VITE_POSTHOG_KEY', 'phc_test')
    vi.stubEnv('VITE_DEPLOYMENT_ENV', 'mainnet')
    window.history.replaceState({}, '', '/vaults?src=insights&macro=hub&token=private')
    captureEntryAttribution()
    captureInsightsAttributionOnce()
    trackVaultsEvent('page viewed')
    expect(posthogMock.capture).not.toHaveBeenCalled()

    setAnalyticsConsentPreference('granted')
    const loading = initAnalytics()
    trackVaultsEvent('page viewed')
    await loading
    window.history.replaceState({}, '', '/vaults/senior')
    trackVaultsEvent('deposit queued')
    window.history.replaceState({}, '', '/?src=x_brand')
    trackPerpsPageViewed()
    trackPerpsMarginLifecycle('deposit_succeeded')
    trackPerpsBridgeEvent('atomic_deposited')
    trackPerpsBridgeEvent('handoff_deposited')
    trackPerpsOrderLifecycle('commit_started')
    trackPerpsOrderLifecycle('executed')
    setAnalyticsConsentPreference('denied')
    trackVaultsEvent('deposit queued')
    trackPerpsOrderLifecycle('executed')

    const attributed = {
      env: 'mainnet', deployment_name: 'mainnet', src: 'insights',
      arrival_source: 'insights', arrival_destination: 'vaults', macro_surface: 'hub',
    }
    expect(posthogMock.capture.mock.calls).toEqual([
      ['vaults page viewed', { ...attributed, surface: 'vaults' }],
      ['vaults deposit queued', { ...attributed, surface: 'vaults' }],
      ['perps page viewed', { ...attributed, surface: 'perps' }],
      ['perps margin deposit_succeeded', { ...attributed, surface: 'perps' }],
      ['perps bridge atomic_deposited', { ...attributed, surface: 'perps' }],
      ['perps bridge handoff_deposited', { ...attributed, surface: 'perps' }],
      ['perps order commit_started', { ...attributed, surface: 'perps' }],
      ['perps order executed', { ...attributed, surface: 'perps' }],
    ])
  })

  it('allows only known Insights landing destinations through the final privacy filters', () => {
    const before = createAnalyticsConfig(0, 'mainnet').before_send
    if (typeof before !== 'function') throw new Error('missing attribution privacy filter')
    for (const [properties, expected] of [
      [{ arrival_destination: 'trade' }, {}],
      [{ arrival_source: 'insights', arrival_destination: '/vaults/private' }, { arrival_source: 'insights' }],
      [{ arrival_source: 'insights', arrival_destination: 'trade' }, { arrival_source: 'insights', arrival_destination: 'trade' }],
    ] as const) {
      expect(sanitizeAnalyticsProperties(properties)).toEqual(expected)
      expect(sanitizeFrontendLogAttributes(properties)).toEqual(expected)
      expect(before({ event: 'perps page viewed', uuid: 'test', properties })?.properties).toEqual(expected)
    }
  })

  it('sanitizes coarse Insights & Macro arrival attribution strictly against the allowlist', () => {
    expect(sanitizeAnalyticsProperties({
      surface: 'perps',
      arrival_source: 'insights',
      macro_surface: 'nfp',
      utm_source: 'twitter',
      event_slug: 'nfp-2027-01-08',
      raw_url: 'https://app.plether.com/?src=insights&macro=nfp',
    })).toEqual({
      surface: 'perps',
      arrival_source: 'insights',
      macro_surface: 'nfp',
    })

    // Drops macro_surface without arrival_source=insights or with unknown values
    expect(sanitizeAnalyticsProperties({
      surface: 'perps',
      macro_surface: 'cpi',
    })).toEqual({ surface: 'perps' })

    expect(sanitizeAnalyticsProperties({
      surface: 'perps',
      arrival_source: 'insights',
      macro_surface: 'nfp-2027-01-08',
    })).toEqual({ surface: 'perps', arrival_source: 'insights' })

    for (const surface of ['ppi', 'fomc', 'ecb', 'boj'] as const) {
      expect(sanitizeAnalyticsProperties({
        surface: 'perps',
        arrival_source: 'insights',
        macro_surface: surface,
      })).toEqual({
        surface: 'perps',
        arrival_source: 'insights',
        macro_surface: surface,
      })
    }

    expect(sanitizeAnalyticsProperties({
      surface: 'perps',
      arrival_source: 'insights',
      macro_surface: 'fomc-2027-01-27',
    })).toEqual({ surface: 'perps', arrival_source: 'insights' })

    expect(sanitizeFrontendLogAttributes({
      arrival_source: 'insights',
      macro_surface: 'hub',
      component: 'perps_trade_ticket',
    })).toEqual({
      arrival_source: 'insights',
      macro_surface: 'hub',
      component: 'perps_trade_ticket',
    })
  })
})
