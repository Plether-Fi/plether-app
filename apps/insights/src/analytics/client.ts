import type { CaptureResult } from 'posthog-js'
import { getConsent, isSessionId, rememberSession, visitorBootstrap } from './consent'
import { isInteraction, type InteractionAction, type InteractionTarget } from './interactionTypes'
import { pageFor, referral, type Page } from './pages'

type Client = typeof import('posthog-js/dist/module.slim.no-external')['default']
type Event =
  | { name: '$pageview'; previous_page: string }
  | { name: '$pageleave'; duration_ms: number }
  | { name: 'insights interaction'; action: InteractionAction; target: InteractionTarget }
  | { name: 'insights outbound clicked'; destination: 'trade' | 'vaults' }

interface View {
  route: Page
  visibleSince: number | null
  elapsed: number
}

interface Visit {
  id: string
  referral: ReturnType<typeof referral>
  view?: View
  pending: { event: Event; route: Page }[]
}

let visit: Visit | undefined
let sdk: Client | undefined
let prepared: { event: Event; route: Page } | undefined
const SEPOLIA_SAMPLE_RATE = 0.10

// capture() invokes before_send synchronously. Only our explicit, typed event
// and the SDK's session and device category may cross this boundary. In
// particular, the SDK can add raw URLs, titles, campaign tags and $set fields.
function beforeSend(raw: CaptureResult): CaptureResult | null {
  if (!visit || raw.event !== prepared?.event.name || getConsent() !== 'granted') return null
  const { event, route } = prepared
  const { name, ...attributes } = event
  const rawSession: unknown = raw.properties.$session_id
  const session = isSessionId(rawSession) ? rawSession : undefined
  if (session) rememberSession(session)
  if (import.meta.env.VITE_DEPLOYMENT_ENV === 'sepolia') {
    // Sample the random UUID tail so all events in a resumed session stay together.
    const bucket = parseInt((session ?? visit.id).slice(-8), 16) / 2 ** 32
    if (bucket >= SEPOLIA_SAMPLE_RATE) return null
  }
  const device: unknown = raw.properties.$device_type
  return {
    uuid: raw.uuid,
    timestamp: raw.timestamp,
    event: name,
    properties: {
      token: import.meta.env.VITE_POSTHOG_KEY,
      distinct_id: visit.id,
      $process_person_profile: false,
      $is_identified: false,
      $session_id: session,
      $device_type: device === 'Mobile' || device === 'Desktop' || device === 'Tablet' ? device : 'Other',
      $lib: 'web',
      $host: window.location.hostname,
      $pathname: route.path,
      $current_url: window.location.origin + route.path,
      env: import.meta.env.VITE_DEPLOYMENT_ENV,
      page: route.page,
      macro_surface: route.macro_surface,
      ...visit.referral,
      ...attributes,
    },
  }
}

function send(item: Visit['pending'][number]) {
  if (getConsent() !== 'granted') return
  prepared = item
  try {
    // No SDK batch or retry queue should survive consent withdrawal.
    sdk?.capture(item.event.name, {}, { send_instantly: true, transport: 'sendBeacon' })
  } catch { /* Analytics must not interfere with navigation or user actions. */ }
  finally { prepared = undefined }
}

function capture(event: Event) {
  if (!visit?.view || getConsent() !== 'granted') return
  const item = { event, route: visit.view.route }
  if (sdk) send(item)
  else if (visit.pending.length < 50) visit.pending.push(item)
}

export function startAnalytics() {
  if (getConsent() !== 'granted') return
  const token = import.meta.env.VITE_POSTHOG_KEY
  if (!token || typeof crypto.randomUUID !== 'function') return
  const bootstrap = visitorBootstrap()
  const current: Visit = { id: bootstrap.distinctID, referral: referral(document.referrer), pending: [] }
  visit = current
  if (sdk) {
    try { sdk.reset({ resetDeviceID: true, bootstrap }) } catch { /* No user flow depends on telemetry. */ }
  } else {
    void import('posthog-js/dist/module.slim.no-external').then(({ default: posthog }) => {
      if (current !== visit || getConsent() !== 'granted') return
      posthog.init(token, {
        api_host: 'https://eu.i.posthog.com',
        defaults: '2026-05-30',
        bootstrap,
        persistence: 'memory',
        disable_persistence: true,
        person_profiles: 'never',
        cross_subdomain_cookie: false,
        save_campaign_params: false,
        save_referrer: false,
        disable_capture_url_hashes: true,
        capture_pageview: false,
        capture_pageleave: false,
        autocapture: false,
        capture_performance: false,
        capture_exceptions: false,
        capture_dead_clicks: false,
        capture_heatmaps: false,
        disable_session_recording: true,
        disable_external_dependency_loading: true,
        advanced_disable_flags: true,
        request_batching: false,
        before_send: beforeSend,
      })
      sdk = posthog
      current.pending.splice(0).forEach(send)
    }).catch(() => {
      if (current === visit) visit = undefined
    })
  }

  const onVisibility = () => {
    const view = current.view
    if (!view) return
    if (document.hidden) pause(view)
    else view.visibleSince ??= performance.now()
  }
  const onRestore = (event: PageTransitionEvent) => {
    if (event.persisted) viewPage(window.location.pathname)
  }
  document.addEventListener('visibilitychange', onVisibility)
  window.addEventListener('pagehide', leavePage)
  window.addEventListener('pageshow', onRestore)
  document.addEventListener('click', outbound, true)
  document.addEventListener('auxclick', outbound, true)
  return () => {
    if (current === visit) visit = undefined
    document.removeEventListener('visibilitychange', onVisibility)
    window.removeEventListener('pagehide', leavePage)
    window.removeEventListener('pageshow', onRestore)
    document.removeEventListener('click', outbound, true)
    document.removeEventListener('auxclick', outbound, true)
  }
}

function pause(view: View) {
  if (view.visibleSince === null) return
  view.elapsed += performance.now() - view.visibleSince
  view.visibleSince = null
}

function leavePage() {
  if (!visit?.view) return
  pause(visit.view)
  capture({ name: '$pageleave', duration_ms: Math.round(visit.view.elapsed) })
  visit.view = undefined
}

export function viewPage(pathname: string) {
  if (!visit) return
  const previous = visit.view?.route.page ?? 'Entry'
  leavePage()
  visit.view = { route: pageFor(pathname), visibleSince: document.hidden ? null : performance.now(), elapsed: 0 }
  capture({ name: '$pageview', previous_page: previous })
}

function outbound(event: MouseEvent) {
  if (event.button > 1 || !(event.target instanceof Element)) return
  const link = event.target.closest('a')
  if (link?.protocol !== 'https:' || !['app.plether.com', 'app.sepolia.plether.com'].includes(link.host)) return
  if (new URLSearchParams(link.search).get('src') !== 'insights') return
  if (link.pathname === '/' || link.pathname === '/vaults') {
    capture({ name: 'insights outbound clicked', destination: link.pathname === '/' ? 'trade' : 'vaults' })
  }
}

export function trackInteraction(action: InteractionAction, target: InteractionTarget) {
  if (isInteraction(action, target)) capture({ name: 'insights interaction', action, target })
}
