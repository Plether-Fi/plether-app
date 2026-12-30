import type {
  CaptureLogOptions,
  CaptureResult,
  LogAttributes,
  LogSeverityLevel,
  PostHogConfig,
  Properties,
} from 'posthog-js'
import { BUILD_COMMIT } from '../config/buildInfo'
import { STORAGE_KEYS } from '../config/constants'
import { isSepoliaDeployment } from '../utils/deployment'
import {
  ALLOWED_ARRIVAL_SOURCES,
  ALLOWED_MACRO_SURFACES,
  getEntryAttributionSource,
  getInsightsAttribution,
  isAllowedAnalyticsEnv,
  isAllowedAttributionSource,
  parseAllowedAnalyticsEnv,
  resetEntryAttributionForTests,
  resetInsightsAttributionForTests,
  sanitizeAnalyticsCurrentUrl,
  sanitizeAnalyticsPathname,
  sanitizeAnalyticsReferrer,
  sanitizeAnalyticsReferringDomain,
  type AnalyticsEnv,
} from './attribution'
import { sanitizedReactException } from './reactErrors'
import { API_ENDPOINTS, API_RESPONSE_FORMATS, validCloudflareRayId } from '../api/diagnostics'

type PostHogClient = typeof import('posthog-js')['default']

export type AnalyticsConsentPreference = 'unset' | 'granted' | 'denied'
export type AnalyticsPropertyValue = string | number | boolean | null | undefined
export type AnalyticsProperties = Record<string, AnalyticsPropertyValue>

const DEFAULT_POSTHOG_HOST = 'https://eu.i.posthog.com'
const SEPOLIA_SAMPLE_RATE = 0.10
const DEFAULT_REPLAY_SAMPLE_RATE = 0.05
const DEFAULT_LOG_SERVICE_NAME = 'plether-web'
const MAX_LOG_BODY_LENGTH = 256
const MAX_LOG_ATTRIBUTE_STRING_LENGTH = 128

const MAINNET_HOSTS = new Set([
  'app.plether.com',
  'plether.pages.dev',
])

const SEPOLIA_HOSTS = new Set([
  'app.sepolia.plether.com',
  'sepolia.plether.com',
  'plether-testnet.pages.dev',
])

const ALLOWED_PROPERTY_KEYS = new Set([
  'attempt_id',
  'support_reference',
  'build_commit',
  'stage',
  'outcome',
  'env',
  'deployment_name',
  'src',
  'component',
  'occurrence_count',
  'account_mode',
  'action_kind',
  'arrival_destination',
  'arrival_source',
  'button_id',
  'chain_state',
  'close_reason',
  'connected_state',
  'direction',
  'duration_ms',
  'error_category',
  'error_code',
  'gas_payment_mode',
  'gas_estimate_usage',
  'contract_error',
  'contract_function',
  'assessment_point',
  'lifecycle_state',
  'macro_surface',
  'manifest_version',
  'market_phase',
  'modal_id',
  'onchain_included',
  'reason_code',
  'recovery_source',
  'reduce_only',
  'retry_count',
  'revert_selector',
  'revert_source',
  'size_bucket',
  'sponsorship_accepted',
  'sponsorship_status',
  'surface',
  'terminal_outcome',
  'timeout_ms',
  'validation_reason',
  'wallet_family',
  'wallet_version',
])

const ALLOWED_LOG_ATTRIBUTE_KEYS = new Set([
  ...ALLOWED_PROPERTY_KEYS,
  'component',
  'http_status',
  'endpoint',
  'response_format',
  'cf_ray',
  'safe_block_number',
  'included_block_number',
  'operation',
  'outcome',
  'support_reference',
])

const FORBIDDEN_PROPERTY_PATTERNS = [
  /address/i,
  /amount/i,
  /balance/i,
  /email/i,
  /hash/i,
  /order_?id/i,
  /permit/i,
  /raw/i,
  /rpc/i,
  /signature/i,
  /tx/i,
  /wallet.*address/i,
]

const ADDRESS_PATTERN = /^0x[a-fA-F0-9]{40}$/
const TX_HASH_PATTERN = /^0x[a-fA-F0-9]{64}$/
const EMAIL_PATTERN = /^[^\s@]+@[^\s@]+\.[^\s@]+$/
const EMBEDDED_TX_HASH_PATTERN = /0x[a-fA-F0-9]{64}/g
const EMBEDDED_ADDRESS_PATTERN = /0x[a-fA-F0-9]{40}/g
const EMBEDDED_EMAIL_PATTERN = /[^\s@]+@[^\s@]+\.[^\s@]+/g
const POSTHOG_CREDENTIAL_PATTERN = /\bph[ctx]_[A-Za-z0-9_-]+\b/g
const BEARER_TOKEN_PATTERN = /\bBearer\s+\S+/gi

type PendingCapture =
  | { kind: 'exception'; error: Error; properties: Properties }
  | { kind: 'event'; eventName: string; properties: Properties }
  | { kind: 'log'; record: CaptureLogOptions }

const MAX_PENDING_CAPTURES = 100

let posthogClient: PostHogClient | undefined
let initializationPromise: Promise<void> | undefined
let initializationScheduled = false
let initialized = false
let pendingCaptures: PendingCapture[] = []
let analyticsConsentPreference: AnalyticsConsentPreference | undefined

function readPersistedAnalyticsConsent(): AnalyticsConsentPreference {
  if (typeof globalThis === 'undefined' || !('localStorage' in globalThis)) return 'unset'
  try {
    const raw = globalThis.localStorage.getItem(STORAGE_KEYS.SETTINGS)
    if (!raw) return 'unset'
    const parsed = JSON.parse(raw) as { state?: { analyticsConsent?: unknown } } | null
    const consent = parsed?.state?.analyticsConsent
    if (consent === 'granted' || consent === 'denied') return consent
    return 'unset'
  } catch {
    return 'unset'
  }
}

export function getAnalyticsConsentPreference(): AnalyticsConsentPreference {
  if (analyticsConsentPreference !== undefined) return analyticsConsentPreference
  const persisted = readPersistedAnalyticsConsent()
  if (import.meta.env.MODE !== 'test') {
    analyticsConsentPreference = persisted
  }
  return persisted
}

export function setAnalyticsConsentPreference(consent: 'granted' | 'denied'): void {
  analyticsConsentPreference = consent

  if (consent === 'denied') {
    initializationScheduled = false
    pendingCaptures = []
    if (posthogClient) {
      try {
        posthogClient.stopSessionRecording()
        posthogClient.opt_out_capturing()
      } catch { /* Opt-out must never interrupt UI state updates. */ }
    }
    return
  }

  if (posthogClient) {
    try {
      posthogClient.opt_in_capturing()
      const replaySampleRate = parseReplaySampleRate(envString('VITE_POSTHOG_REPLAY_SAMPLE_RATE'))
      if (replaySampleRate > 0 && Math.random() < replaySampleRate) {
        posthogClient.startSessionRecording({ sampling: true, linked_flag: true })
      }
    } catch { /* Opt-in must never interrupt UI state updates. */ }
    return
  }

  scheduleAnalyticsInitialization()
}

function envString(name: string): string | undefined {
  const env = import.meta.env as Record<string, unknown>
  const value = env[name]
  return typeof value === 'string' && value.trim() !== '' ? value.trim() : undefined
}

export function resolveAnalyticsEnvironment(): AnalyticsEnv {
  const configured = parseAllowedAnalyticsEnv(
    envString('VITE_DEPLOYMENT_ENV') ?? envString('VITE_AA_DIAGNOSTIC_DEPLOYMENT')
  )
  if (configured) return configured

  if (typeof window !== 'undefined') {
    const hostname = window.location.hostname.toLowerCase()
    if (MAINNET_HOSTS.has(hostname)) return 'mainnet'
    if (SEPOLIA_HOSTS.has(hostname)) return 'sepolia'
  }

  if (import.meta.env.DEV || import.meta.env.MODE === 'test') return 'development'
  return isSepoliaDeployment() ? 'sepolia' : 'mainnet'
}

function analyticsEnvironmentProperties(): AnalyticsProperties {
  const env = resolveAnalyticsEnvironment()
  return env === 'mainnet' || env === 'sepolia'
    ? { env, deployment_name: env }
    : { env }
}

function parseReplaySampleRate(value: string | undefined): number {
  if (value === undefined) return DEFAULT_REPLAY_SAMPLE_RATE
  const parsed = Number(value)
  if (!Number.isFinite(parsed)) return DEFAULT_REPLAY_SAMPLE_RATE
  return Math.min(1, Math.max(0, parsed))
}

function shouldDropProperty(key: string): boolean {
  if (!ALLOWED_PROPERTY_KEYS.has(key)) return true
  return FORBIDDEN_PROPERTY_PATTERNS.some((pattern) => pattern.test(key))
}

function sanitizeStringValue(value: string): string {
  if (
    ADDRESS_PATTERN.test(value) ||
    TX_HASH_PATTERN.test(value) ||
    EMAIL_PATTERN.test(value)
  ) {
    return '[redacted]'
  }
  return value
    .replace(EMBEDDED_TX_HASH_PATTERN, '[redacted]')
    .replace(EMBEDDED_ADDRESS_PATTERN, '[redacted]')
    .replace(EMBEDDED_EMAIL_PATTERN, '[redacted]')
    .replace(POSTHOG_CREDENTIAL_PATTERN, '[redacted]')
    .replace(BEARER_TOKEN_PATTERN, 'Bearer [redacted]')
}

const ALLOWED_DEPLOYMENT_NAMES = new Set(['sepolia', 'mainnet'])

export function resolveDeploymentName(hostname?: string): 'sepolia' | 'mainnet' | undefined {
  const envValue = (envString('VITE_DEPLOYMENT_ENV') ?? envString('VITE_AA_DIAGNOSTIC_DEPLOYMENT'))?.toLowerCase()
  if (envValue && ALLOWED_DEPLOYMENT_NAMES.has(envValue)) {
    return envValue as 'sepolia' | 'mainnet'
  }
  const host = (
    hostname ??
    (typeof globalThis !== 'undefined' && 'location' in globalThis ? globalThis.location.hostname : undefined)
  )?.toLowerCase()
  if (host === 'app.plether.com') return 'mainnet'
  if (host === 'app.sepolia.plether.com') return 'sepolia'
  return undefined
}

export function stripUrlQueryAndHash(rawUrl: string): string | undefined {
  const trimmed = rawUrl.trim()
  if (!trimmed) return undefined
  try {
    const parsed = new URL(trimmed)
    if (parsed.protocol !== 'http:' && parsed.protocol !== 'https:') return undefined
    const sanitizedPath = sanitizeStringValue(parsed.pathname)
    return `${parsed.origin}${sanitizedPath}`.slice(0, MAX_LOG_BODY_LENGTH)
  } catch {
    return undefined
  }
}

function resolveSanitizedLogUrl(explicitUrl?: unknown): string | undefined {
  if (typeof explicitUrl === 'string') {
    const stripped = stripUrlQueryAndHash(explicitUrl)
    if (stripped) return stripped
  }
  const currentHref =
    typeof globalThis !== 'undefined' && 'location' in globalThis
      ? globalThis.location.href
      : undefined
  if (typeof currentHref === 'string') {
    return stripUrlQueryAndHash(currentHref)
  }
  return undefined
}

export function sanitizeFrontendLogBody(body: string): string {
  return sanitizeStringValue(body.trim()).slice(0, MAX_LOG_BODY_LENGTH)
}

const CONTRACT_ERROR_PATTERN = /^[A-Za-z][A-Za-z0-9_]{1,95}$/
const REVERT_SELECTOR_PATTERN = /^0x[0-9a-fA-F]{8}$/
const ALLOWED_REVERT_SOURCES = new Set(['simulation', 'user_op', 'post_op', 'outer_tx', 'direct_tx', 'unknown'])

function validInsightsDestination(value: unknown, source: unknown): boolean {
  return source === 'insights' && (value === 'trade' || value === 'vaults')
}

export function sanitizeFrontendLogAttributes(
  attributes?: Record<string, unknown>
): LogAttributes {
  if (!attributes) return {}

  const sanitized: LogAttributes = {}
  for (const [key, value] of Object.entries(attributes)) {
    if (key === 'env' && !isAllowedAnalyticsEnv(value)) continue
    if (key === 'src' && !isAllowedAttributionSource(value)) continue
    if (key === 'endpoint' && !(API_ENDPOINTS as readonly unknown[]).includes(value)) continue
    if (key === 'response_format' && !(API_RESPONSE_FORMATS as readonly unknown[]).includes(value)) continue
    if (key === 'cf_ray' && !validCloudflareRayId(value)) continue
    if (key === 'support_reference' && (typeof value !== 'string' || !/^(?:ui-[a-z0-9-]{1,60}|(?:tx-)?[0-9a-f]{8}-[0-9a-f]{4}-4[0-9a-f]{3}-[89ab][0-9a-f]{3}-[0-9a-f]{12})$/i.test(value))) continue
    if (key === 'attempt_id' && (typeof value !== 'string' || !/^[0-9a-f]{8}-[0-9a-f]{4}-4[0-9a-f]{3}-[89ab][0-9a-f]{3}-[0-9a-f]{12}$/i.test(value))) continue
    if (key === 'contract_error' && (typeof value !== 'string' || !CONTRACT_ERROR_PATTERN.test(value))) continue
    if (key === 'revert_selector' && (typeof value !== 'string' || !REVERT_SELECTOR_PATTERN.test(value))) continue
    if (key === 'revert_source' && (typeof value !== 'string' || !ALLOWED_REVERT_SOURCES.has(value))) continue
    if (key === 'onchain_included' && typeof value !== 'boolean') continue
    if (key === 'arrival_source' && (typeof value !== 'string' || !ALLOWED_ARRIVAL_SOURCES.has(value))) continue
    if (key === 'arrival_destination' && !validInsightsDestination(value, attributes.arrival_source)) continue
    if (
      key === 'macro_surface' &&
      (typeof value !== 'string' ||
        !ALLOWED_MACRO_SURFACES.has(value) ||
        attributes.arrival_source !== 'insights')
    ) {
      continue
    }
    if (!ALLOWED_LOG_ATTRIBUTE_KEYS.has(key) || value === undefined || value === null) continue

    if (typeof value === 'string') {
      sanitized[key] = (key === 'revert_selector' ? value.toLowerCase() : sanitizeStringValue(value)).slice(0, MAX_LOG_ATTRIBUTE_STRING_LENGTH)
    } else if (typeof value === 'number') {
      if (Number.isFinite(value)) sanitized[key] = value
    } else if (typeof value === 'boolean') {
      sanitized[key] = value
    }
  }

  return sanitized
}

export function sanitizeFrontendLogRecord(
  record: Omit<CaptureLogOptions, 'attributes'> & { attributes?: Record<string, unknown> }
): CaptureLogOptions | null {
  const body = sanitizeFrontendLogBody(record.body)
  if (!body) return null

  const attributes = sanitizeFrontendLogAttributes(record.attributes)
  // posthog-js populates OTLP `url.full` from raw `window.location.href` before
  // merging user attributes. Explicitly overwrite it with origin + sanitized
  // pathname so OAuth callback parameters (e.g. privy_oauth_code, privy_oauth_state)
  // and URL fragments are never exported.
  const safeUrl = resolveSanitizedLogUrl(record.attributes?.['url.full'])
  if (safeUrl) {
    attributes['url.full'] = safeUrl
  }

  return {
    ...record,
    body,
    attributes,
  }
}

export function sanitizeAnalyticsProperties(properties?: AnalyticsProperties): Properties {
  if (!properties) return {}

  const sanitized: Properties = {}
  for (const [key, value] of Object.entries(properties)) {
    if (key === 'env' && !isAllowedAnalyticsEnv(value)) continue
    if (key === 'src' && !isAllowedAttributionSource(value)) continue
    if (key === 'support_reference' && (typeof value !== 'string' || !/^(?:ui-[a-z0-9-]{1,60}|(?:tx-)?[0-9a-f]{8}-[0-9a-f]{4}-4[0-9a-f]{3}-[89ab][0-9a-f]{3}-[0-9a-f]{12})$/i.test(value))) continue
    if (key === 'attempt_id' && (typeof value !== 'string' || !/^[0-9a-f]{8}-[0-9a-f]{4}-4[0-9a-f]{3}-[89ab][0-9a-f]{3}-[0-9a-f]{12}$/i.test(value))) continue
    if (key === 'contract_error' && (typeof value !== 'string' || !CONTRACT_ERROR_PATTERN.test(value))) continue
    if (key === 'revert_selector' && (typeof value !== 'string' || !REVERT_SELECTOR_PATTERN.test(value))) continue
    if (key === 'revert_source' && (typeof value !== 'string' || !ALLOWED_REVERT_SOURCES.has(value))) continue
    if (key === 'onchain_included' && typeof value !== 'boolean') continue
    if (key === 'arrival_source' && (typeof value !== 'string' || !ALLOWED_ARRIVAL_SOURCES.has(value))) continue
    if (key === 'arrival_destination' && !validInsightsDestination(value, properties.arrival_source)) continue
    if (
      key === 'macro_surface' &&
      (typeof value !== 'string' ||
        !ALLOWED_MACRO_SURFACES.has(value) ||
        properties.arrival_source !== 'insights')
    ) {
      continue
    }
    if (shouldDropProperty(key) || value === undefined || value === null) continue

    if (typeof value === 'string') {
      sanitized[key] = key === 'revert_selector' ? value.toLowerCase() : sanitizeStringValue(value)
    } else if (typeof value === 'number') {
      if (Number.isFinite(value)) sanitized[key] = value
    } else if (typeof value === 'boolean') {
      sanitized[key] = value
    }
  }

  return sanitized
}

const EXCEPTION_ALLOWED_KEYS = new Set([
  'token', '$exception_list', '$exception_level', '$exception_fingerprint',
  '$exception_type', '$exception_message', '$exception_source', '$exception_handled',
  '$session_id', '$window_id', 'distinct_id', '$lib', '$lib_version',
  'component_stack', 'error_category', 'build_commit', 'env', 'deployment_name', 'support_reference',
])

const STRIPPED_EVENT_PROPERTY_KEYS = new Set([
  '$search',
  '$search_engine',
  'ph_keyword',
  '$set',
  '$set_once',
  '$anon_distinct_id',
  '$user_id',
  '$fbc',
  '$fbp',
  'gad_source',
  'mc_cid',
  'gclid',
  'gclsrc',
  'dclid',
  'gbraid',
  'wbraid',
  'fbclid',
  'twclid',
  'li_fat_id',
  'msclkid',
  'ttclid',
  'igshid',
  'rdt_cid',
  'epik',
  'qclid',
  'sccid',
  'irclid',
  '_kx',
  'yclid',
  'sclid',
])

function stripAttributionKeyPrefix(key: string): string {
  if (key.startsWith('$initial_')) return key.slice('$initial_'.length)
  if (key.startsWith('$session_entry_')) return key.slice('$session_entry_'.length)
  return key
}

function shouldStripBeforeSendKey(key: string): boolean {
  if (STRIPPED_EVENT_PROPERTY_KEYS.has(key)) return true
  const baseKey = stripAttributionKeyPrefix(key)
  if (STRIPPED_EVENT_PROPERTY_KEYS.has(baseKey)) return true
  if (baseKey.startsWith('utm_')) return true
  return false
}

function sanitizePostHogEvent(event: CaptureResult): CaptureResult {
  if (event.event === '$exception') {
    // Do not attach arbitrary SDK/browser context (URLs, referrers, etc.) to
    // sanitized exceptions. Retain only grouping, release and session fields.
    // `token` is the SDK's public project ingestion key, not a wallet/RPC
    // credential. Removing it makes the final exception payload unauthenticated.
    return {
      ...event,
      properties: Object.fromEntries(
        Object.entries(event.properties).filter(([key]) => EXCEPTION_ALLOWED_KEYS.has(key))
      ),
    }
  }

  const rawProperties: Record<string, unknown> = event.properties
  const sanitizedReferrer = '$referrer' in rawProperties
    ? sanitizeAnalyticsReferrer(rawProperties.$referrer)
    : undefined
  const sanitizedInitialReferrer = '$initial_referrer' in rawProperties
    ? sanitizeAnalyticsReferrer(rawProperties.$initial_referrer)
    : undefined
  const sanitizedSessionEntryReferrer = '$session_entry_referrer' in rawProperties
    ? sanitizeAnalyticsReferrer(rawProperties.$session_entry_referrer)
    : undefined

  const sanitizedProperties: Record<string, unknown> = {}
  for (const [key, value] of Object.entries(rawProperties)) {
    if (shouldStripBeforeSendKey(key)) continue
    if (key === 'src') {
      if (isAllowedAttributionSource(value)) sanitizedProperties[key] = value
      continue
    }
    if (key === 'arrival_source') {
      if (typeof value === 'string' && ALLOWED_ARRIVAL_SOURCES.has(value)) sanitizedProperties[key] = value
      continue
    }
    if (key === 'arrival_destination') {
      if (validInsightsDestination(value, rawProperties.arrival_source)) sanitizedProperties[key] = value
      continue
    }
    if (key === 'macro_surface') {
      if (
        typeof value === 'string' &&
        ALLOWED_MACRO_SURFACES.has(value) &&
        rawProperties.arrival_source === 'insights'
      ) {
        sanitizedProperties[key] = value
      }
      continue
    }
    if (key === 'env') {
      if (isAllowedAnalyticsEnv(value)) sanitizedProperties[key] = value
      continue
    }
    if (key === '$current_url' || key === '$session_entry_url' || key.endsWith('_url')) {
      const cleaned = sanitizeAnalyticsCurrentUrl(value)
      if (cleaned) sanitizedProperties[key] = sanitizeStringValue(cleaned)
      continue
    }
    if (key === '$pathname' || key === '$session_entry_pathname' || key.endsWith('_pathname')) {
      const cleaned = sanitizeAnalyticsPathname(value)
      if (cleaned) sanitizedProperties[key] = sanitizeStringValue(cleaned)
      continue
    }
    if (key === '$referrer') {
      if (sanitizedReferrer) sanitizedProperties[key] = sanitizedReferrer
      continue
    }
    if (key === '$initial_referrer') {
      if (sanitizedInitialReferrer) sanitizedProperties[key] = sanitizedInitialReferrer
      continue
    }
    if (key === '$session_entry_referrer') {
      if (sanitizedSessionEntryReferrer) sanitizedProperties[key] = sanitizedSessionEntryReferrer
      continue
    }
    if (key.endsWith('_referrer')) {
      const cleaned = sanitizeAnalyticsReferrer(value)
      if (cleaned) sanitizedProperties[key] = cleaned
      continue
    }
    if (key === '$referring_domain') {
      const cleaned = sanitizeAnalyticsReferringDomain(value, sanitizedReferrer)
      if (cleaned) sanitizedProperties[key] = cleaned
      continue
    }
    if (key === '$initial_referring_domain') {
      const cleaned = sanitizeAnalyticsReferringDomain(value, sanitizedInitialReferrer)
      if (cleaned) sanitizedProperties[key] = cleaned
      continue
    }
    if (key === '$session_entry_referring_domain') {
      const cleaned = sanitizeAnalyticsReferringDomain(value, sanitizedSessionEntryReferrer)
      if (cleaned) sanitizedProperties[key] = cleaned
      continue
    }
    if (key === 'token') {
      sanitizedProperties[key] = value
      continue
    }
    if (typeof value === 'string') {
      sanitizedProperties[key] = sanitizeStringValue(value)
      continue
    }
    sanitizedProperties[key] = value
  }

  return { ...event, properties: sanitizedProperties }
}

function createBeforeSend(environment: AnalyticsEnv) {
  if (environment !== 'sepolia') return sanitizePostHogEvent

  // Sample at the SDK boundary so queued events and automatic Web Vitals
  // follow the same decision. Errors and replay have separate controls.
  let pageBucket: number | undefined
  return (event: CaptureResult): CaptureResult | null => {
    if (event.event === '$exception' || event.event === '$snapshot' || event.event === '$recording_observed') {
      return sanitizePostHogEvent(event)
    }

    // The last 32 bits of a session UUID are random. No additional storage
    // or wallet identity is needed to keep the whole session together.
    const session: unknown = event.properties.$session_id
    const bucket = typeof session === 'string' && /[\da-f]{8}$/i.test(session)
      ? parseInt(session.slice(-8), 16) / 2 ** 32
      : (pageBucket ??= Math.random())
    return bucket < SEPOLIA_SAMPLE_RATE ? sanitizePostHogEvent(event) : null
  }
}

export function createAnalyticsConfig(
  replaySampleRate: number,
  environment: AnalyticsEnv
): Partial<PostHogConfig> {
  return {
    api_host: envString('VITE_POSTHOG_HOST') ?? DEFAULT_POSTHOG_HOST,
    defaults: '2026-05-30',
    disable_persistence: true,
    person_profiles: 'never',
    save_campaign_params: false,
    disable_capture_url_hashes: true,
    capture_pageview: false,
    capture_pageleave: false,
    autocapture: false,
    capture_dead_clicks: false,
    capture_exceptions: false,
    before_send: createBeforeSend(environment),
    logs: {
      serviceName: DEFAULT_LOG_SERVICE_NAME,
      environment,
      serviceVersion: BUILD_COMMIT,
      resourceAttributes: {
        'deployment.environment.name': environment,
      },
      captureConsoleLogs: false,
      maxBufferSize: 100,
      maxLogsPerInterval: 100,
      beforeSend: sanitizeFrontendLogRecord,
    },
    disable_session_recording: true,
    enable_recording_console_log: false,
    mask_all_text: true,
    mask_all_element_attributes: true,
    session_recording: {
      maskAllInputs: true,
      maskTextSelector: '*',
      blockSelector: '.ph-no-record, #privy-dialog, #privy-modal-content, [id^="headlessui-dialog-"]',
      sampleRate: replaySampleRate,
      maskCapturedNetworkRequestFn: (request) => {
        if (request.name) {
          // Auth and wallet endpoints may contain user IDs in the path. Do not
          // include these requests in replay, even after removing their bodies.
          try {
            const url = new URL(request.name, window.location.origin)
            if (
              url.hostname === 'privy.io' || url.hostname.endsWith('.privy.io') ||
              url.hostname.endsWith('.privy.systems') ||
              /\/(?:oauth|auth|login|logout|callback)(?:\/|$)/i.test(url.pathname)
            ) return null
            request.name = request.name.split(/[?#]/)[0]
          } catch {
            return null
          }
        }
        // Never record signed operations or the read-only recovery credential.
        delete request.requestHeaders
        delete request.responseHeaders
        delete request.requestBody
        delete request.responseBody
        return request
      },
    },
  }
}

function flushPendingCaptures(): void {
  if (!posthogClient) return

  for (const pendingCapture of pendingCaptures) {
    try {
      if (pendingCapture.kind === 'event') {
        posthogClient.capture(pendingCapture.eventName, pendingCapture.properties)
      } else if (pendingCapture.kind === 'log') {
        posthogClient.captureLog(pendingCapture.record)
      } else {
        posthogClient.captureException(pendingCapture.error, pendingCapture.properties)
      }
    } catch { /* One failed telemetry record must not interrupt initialization. */ }
  }
  pendingCaptures = []
}

function enqueueCapture(capture: PendingCapture): void {
  if (!initializationScheduled || pendingCaptures.length >= MAX_PENDING_CAPTURES) return
  pendingCaptures.push(capture)
}

export function initAnalytics(): Promise<void> {
  if (getAnalyticsConsentPreference() !== 'granted') return Promise.resolve()
  if (initialized) return Promise.resolve()
  if (initializationPromise) return initializationPromise

  const token = envString('VITE_POSTHOG_KEY')
  if (!token) return Promise.resolve()
  initializationScheduled = true

  const replaySampleRate = parseReplaySampleRate(envString('VITE_POSTHOG_REPLAY_SAMPLE_RATE'))
  const environment = resolveAnalyticsEnvironment()

  initializationPromise = import('posthog-js').then(({ default: posthog }) => {
    if (getAnalyticsConsentPreference() !== 'granted') {
      initializationPromise = undefined
      initializationScheduled = false
      pendingCaptures = []
      return
    }
    posthog.init(token, createAnalyticsConfig(replaySampleRate, environment))
    posthogClient = posthog
    initialized = true

    if (replaySampleRate > 0 && Math.random() < replaySampleRate) {
      posthog.startSessionRecording({ sampling: true, linked_flag: true })
    }

    flushPendingCaptures()
  }).catch(() => {
    initializationPromise = undefined
    pendingCaptures = []
  })

  return initializationPromise
}

export function scheduleAnalyticsInitialization(): void {
  if (getAnalyticsConsentPreference() !== 'granted') return
  if (initializationScheduled || initialized || import.meta.env.MODE === 'test') return
  if (!envString('VITE_POSTHOG_KEY')) return

  // Avoid losing short, consented referrals while waiting for load + idle.
  if (getInsightsAttribution()?.arrival_destination) {
    void initAnalytics()
    return
  }

  initializationScheduled = true
  const scheduleImport = () => {
    if (getAnalyticsConsentPreference() !== 'granted') return
    if (typeof window.requestIdleCallback === 'function') {
      window.requestIdleCallback(() => { void initAnalytics() }, { timeout: 3_000 })
    } else {
      window.setTimeout(() => { void initAnalytics() }, 1_000)
    }
  }

  if (document.readyState === 'complete') {
    scheduleImport()
  } else {
    window.addEventListener('load', scheduleImport, { once: true })
  }
}

export function isAnalyticsEnabled(): boolean {
  return initialized && getAnalyticsConsentPreference() === 'granted'
}

export function captureAnalyticsEvent(eventName: string, properties?: AnalyticsProperties): void {
  if (getAnalyticsConsentPreference() !== 'granted') return
  const entrySource = getEntryAttributionSource()
  const sanitizedProperties = sanitizeAnalyticsProperties({
    ...properties,
    ...analyticsEnvironmentProperties(),
    ...(entrySource ? { src: entrySource } : {}),
  })
  if (!posthogClient) {
    enqueueCapture({ kind: 'event', eventName, properties: sanitizedProperties })
    return
  }
  try { posthogClient.capture(eventName, sanitizedProperties) } catch { /* Telemetry must not interrupt signing or recovery. */ }
}

export function captureFrontendLog(
  level: LogSeverityLevel,
  body: string,
  attributes?: Record<string, unknown>
): void {
  if (getAnalyticsConsentPreference() !== 'granted') return
  const record = sanitizeFrontendLogRecord({
    body,
    level,
    attributes: {
      ...attributes,
      ...analyticsEnvironmentProperties(),
    },
  })
  if (!record) return
  if (!posthogClient) {
    enqueueCapture({ kind: 'log', record })
    return
  }
  try { posthogClient.captureLog(record) } catch { /* Telemetry must not interrupt signing or recovery. */ }
}

export function captureReactException(error: unknown, info: { componentStack?: string | null }, category: 'caught' | 'uncaught' | 'recoverable', supportReference?: string): void {
  if (getAnalyticsConsentPreference() !== 'granted') return
  try {
    const safe = sanitizedReactException(error, info.componentStack)
    const env = resolveAnalyticsEnvironment()
    const properties = { component_stack: safe.componentStack, error_category: category,
      build_commit: BUILD_COMMIT, env, deployment_name: env,
      ...(supportReference && /^ui-[a-z0-9-]{1,60}$/.test(supportReference) ? { support_reference: supportReference } : {}) }
    if (!posthogClient) {
      // Startup crashes must not wait for the page load/idle scheduling path.
      void initAnalytics()
      enqueueCapture({ kind: 'exception', error: safe.error, properties })
    }
    else posthogClient.captureException(safe.error, properties)
  } catch { /* Error reporting must never throw from a React error callback. */ }
}

export function resetAnalyticsForTests(): void {
  posthogClient = undefined
  initializationPromise = undefined
  initializationScheduled = false
  initialized = false
  pendingCaptures = []
  analyticsConsentPreference = undefined
  resetInsightsAttributionForTests()
  resetEntryAttributionForTests()
}
