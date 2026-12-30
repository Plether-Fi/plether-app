import { StrictMode } from 'react'
import { act, cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react'
import { Link, MemoryRouter } from 'react-router-dom'
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'
import type { CaptureResult, PostHogConfig } from 'posthog-js'
import { Analytics } from './Analytics'
import { trackInteraction } from './client'
import { analyticsAvailable, getConsent, rememberSession, setConsent, visitorBootstrap } from './consent'
import { pageFor, referral } from './pages'

const { events, init, sdk, session } = vi.hoisted(() => {
  const events: CaptureResult[] = []
  const session = { id: '019ef924-47fc-7000-8d54-fe50f05edf32' }
  let filter: PostHogConfig['before_send']
  const init = vi.fn((_key: string, config: Partial<PostHogConfig>) => { filter = config.before_send })
  const sdk = {
    init,
    reset: vi.fn(),
    capture: vi.fn((event: string) => {
      if (typeof filter !== 'function') throw new Error('Missing capture filter')
      const result = filter({
        event, uuid: 'uuid', $set: { private: 'secret' }, $set_once: { private: 'secret' },
        properties: {
          $session_id: session.id, $device_type: 'Mobile',
          $current_url: 'https://insights.plether.com/secret', $title: 'secret',
          $session_entry_pathname: '/secret', $referrer: 'secret', $initial_referrer: 'secret',
          distinct_id: 'secret', $set: { private: 'secret' }, field: 'secret',
        },
      })
      if (result) events.push(result)
    }),
  }
  return { events, init, sdk, session }
})

vi.mock('posthog-js/dist/module.slim.no-external', () => ({ default: sdk }))

beforeEach(() => {
  vi.stubEnv('VITE_POSTHOG_KEY', 'phc_test')
  vi.stubEnv('VITE_DEPLOYMENT_ENV', 'development')
  sdk.capture.mockClear()
  session.id = '019ef924-47fc-7000-8d54-fe50f05edf32'
  events.length = 0
  setConsent('denied')
})

afterEach(() => {
  cleanup()
  vi.restoreAllMocks()
  vi.unstubAllEnvs()
})

function mount() {
  render(
    <StrictMode>
      <MemoryRouter initialEntries={['/wallets/secret?utm_source=secret#secret']}>
        <Analytics />
        <Link to="/wallets/secret?tab=lp">Tab</Link>
        <Link to="/wallets/secret2">Next wallet</Link>
        <Link to="/macro/risk-scanner">Risk</Link>
        <a href="https://app.plether.com/vaults?src=insights&other=secret" onClick={e => { e.preventDefault() }}>Earn</a>
        <a href="https://example.com/?src=insights" onClick={e => { e.preventDefault() }}>External</a>
      </MemoryRouter>
    </StrictMode>,
  )
}

describe('Insights analytics', () => {
  it('only captures consented page changes and safe control categories, stripping SDK browser context', async () => {
    mount()
    trackInteraction('search', 'global_wallet')
    expect(init).not.toHaveBeenCalled()
    expect(events).toHaveLength(0)
    act(() => { setConsent('granted') })
    await waitFor(() => { expect(events).toHaveLength(1) })
    expect(init).toHaveBeenCalledExactlyOnceWith('phc_test', expect.objectContaining({
      advanced_disable_flags: true, disable_persistence: true, person_profiles: 'never',
      capture_pageview: false, autocapture: false, disable_session_recording: true,
    }))
    expect(events[0].properties).toMatchObject({
      $device_type: 'Mobile', $pathname: '/wallets/:address', $process_person_profile: false,
      $current_url: window.location.origin + '/wallets/:address', page: 'Wallet', previous_page: 'Entry',
      env: 'development', token: 'phc_test',
    })
    fireEvent.click(screen.getByText('Tab'))
    expect(events).toHaveLength(1)
    fireEvent.click(screen.getByText('Next wallet'))
    fireEvent.click(screen.getByText('Risk'))
    trackInteraction('search', 'global_wallet')
    trackInteraction('search', 'secret' as 'global_wallet')
    fireEvent.click(screen.getByText('Earn'))
    fireEvent.click(screen.getByText('External'))
    sdk.capture('$autocapture')
    expect(events.map(e => e.event)).toEqual([
      '$pageview', '$pageleave', '$pageview', '$pageleave', '$pageview',
      'insights interaction', 'insights outbound clicked',
    ])
    expect(events[4].properties).toMatchObject({ page: 'Risk Scanner', previous_page: 'Wallet', macro_surface: 'risk' })
    expect(events[5].properties).toMatchObject({ action: 'search', target: 'global_wallet' })
    expect(events[6].properties).toMatchObject({ destination: 'vaults', page: 'Risk Scanner' })
    expect(JSON.stringify(events)).not.toMatch(/secret|utm_|\$set|\$title|\$initial_/)
    const visitor = events[0].properties.distinct_id
    act(() => { setConsent('denied') })
    expect(localStorage.length).toBe(1)
    expect(getConsent()).toBe('denied')
    trackInteraction('search', 'global_wallet')
    fireEvent.click(screen.getByText('Earn'))
    fireEvent.click(screen.getByText('Next wallet'))
    expect(events).toHaveLength(7)
    act(() => { setConsent('granted') })
    expect(events).toHaveLength(8)
    expect(events[7].properties.distinct_id).not.toBe(visitor)
    expect(events[7].properties.previous_page).toBe('Entry')
    localStorage.clear()
    act(() => { window.dispatchEvent(new StorageEvent('storage', { key: null })) })
    expect(getConsent()).toBe('unset')
    trackInteraction('search', 'global_wallet')
    expect(events).toHaveLength(8)
  })

  it('counts visible time once, excluding time in hidden tabs and resuming from the back-forward cache', async () => {
    const clock = vi.spyOn(performance, 'now').mockReturnValue(100)
    const visibility = vi.spyOn(document, 'hidden', 'get').mockReturnValue(false)
    mount()
    act(() => { setConsent('granted') })
    await waitFor(() => { expect(events).toHaveLength(1) })
    visibility.mockReturnValue(true)
    clock.mockReturnValue(500)
    document.dispatchEvent(new Event('visibilitychange'))
    visibility.mockReturnValue(false)
    clock.mockReturnValue(2000)
    document.dispatchEvent(new Event('visibilitychange'))
    clock.mockReturnValue(2250)
    window.dispatchEvent(new Event('pagehide'))
    window.dispatchEvent(new Event('pagehide'))
    expect(events).toHaveLength(2)
    expect(events[1].properties).toMatchObject({ duration_ms: 650, page: 'Wallet' })
    const restore = () => { window.dispatchEvent(Object.assign(new Event('pageshow'), { persisted: true })) }
    act(restore)
    expect(events[2].event).toBe('$pageview')
    window.dispatchEvent(new Event('pagehide'))
    localStorage.clear()
    act(restore)
    expect(getConsent()).toBe('unset')
    expect(events.map(e => e.event)).toEqual(['$pageview', '$pageleave', '$pageview', '$pageleave'])
  })

  it.each([
    ['sepolia', '19999999', true],
    ['sepolia', '1999999a', false],
    ['mainnet', 'ffffffff', true],
  ] as const)('samples whole %s sessions with UUID suffix %s', async (env, suffix, included) => {
    vi.stubEnv('VITE_DEPLOYMENT_ENV', env)
    vi.stubEnv('VITE_DEFAULT_CHAIN_ID', env === 'sepolia' ? '421614' : '42161')
    const origin = env === 'sepolia' ? 'https://insights.sepolia.plether.com' : 'https://insights.plether.com'
    vi.spyOn(window, 'location', 'get').mockReturnValue(new URL(origin) as unknown as Location)
    session.id = '019ef924-47fc-7000-8d54-fe50' + suffix
    vi.spyOn(Date, 'now').mockReturnValue(0x019ef92447fc)
    mount()
    act(() => { setConsent('granted') })
    await waitFor(() => { expect(sdk.capture).toHaveBeenCalledTimes(1) })
    fireEvent.click(screen.getByText('Risk'))
    trackInteraction('search', 'global_wallet')
    fireEvent.click(screen.getByText('Earn'))
    expect(events.map(e => e.event)).toEqual(included
      ? ['$pageview', '$pageleave', '$pageview', 'insights interaction', 'insights outbound clicked']
      : [])
    expect(visitorBootstrap().sessionID).toBe(session.id)
  })

  it('restricts production analytics to the matching environment, chain and host', () => {
    expect(analyticsAvailable()).toBe(true)
    vi.stubEnv('VITE_DEPLOYMENT_ENV', 'mainnet')
    vi.stubEnv('VITE_DEFAULT_CHAIN_ID', '42161')
    expect(analyticsAvailable()).toBe(false)
    vi.spyOn(window, 'location', 'get').mockReturnValue(new URL('https://insights.plether.com') as unknown as Location)
    expect(analyticsAvailable()).toBe(true)
    vi.stubEnv('VITE_DEFAULT_CHAIN_ID', '421614')
    expect(analyticsAvailable()).toBe(false)
    vi.stubEnv('VITE_DEPLOYMENT_ENV', 'sepolia')
    expect(analyticsAvailable()).toBe(false)
    vi.stubEnv('VITE_POSTHOG_KEY', '')
    expect(analyticsAvailable()).toBe(false)
  })

  it('reuses a browser ID for 90 days and only resumes recent sessions for the same ID', () => {
    setConsent('granted')
    const now = vi.spyOn(Date, 'now').mockReturnValue(0x019ef92447fc)
    const id = visitorBootstrap().distinctID
    const session = '019ef924-47fc-7000-8d54-fe50f05edf32'
    rememberSession(session)
    expect(visitorBootstrap()).toMatchObject({ distinctID: id, sessionID: session })
    now.mockReturnValue(0x019ef92447fc + 30 * 60_000)
    expect(visitorBootstrap().sessionID).toBeUndefined()
    expect(visitorBootstrap().distinctID).toBe(id)
    now.mockReturnValue(0x019ef92447fc + 90 * 86_400_000)
    expect(visitorBootstrap().distinctID).not.toBe(id)
  })

  it('never sends user-provided identifiers as route names or referral paths', () => {
    for (const path of ['/tx/secret', '/protocol/contracts/secret', '/wallets/secret/positions/secret',
      '/keepers/secret', '/unknown/secret', '/competitions/secret/wallets/secret', '/macro/secret']) {
      expect(JSON.stringify(pageFor(path))).not.toContain('secret')
    }
    expect(pageFor('/macro/nfp-2026-12-01')).toEqual({ path: '/macro/:event', page: 'Macro release', macro_surface: 'nfp' })
    expect(referral('https://site.test/secret?secret#secret')).toEqual({ $referrer: 'https://site.test/', $referring_domain: 'site.test' })
    expect(referral('https://0x' + 'a'.repeat(40) + '.test/').$referrer).toBe('$direct')
    expect(referral('javascript:secret').$referrer).toBe('$direct')
  })
})
