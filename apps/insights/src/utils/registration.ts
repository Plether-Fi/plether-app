import { InsightsApiError } from '../api/client'
import { english, type Translate } from '../i18n'
import messages from '../i18n/registration/en.json'
import { walletRequestRejected, WalletChangedError } from '../wallet/errors'

type RegistrationErrorId = Extract<keyof typeof messages, `registration.error.${string}`>
type RegistrationTranslator = Translate<keyof typeof messages>
export interface RegistrationFailure {
  id: RegistrationErrorId
  retryAfterSeconds?: number | null
}

const errors = new Map<string, RegistrationErrorId>([
  ['CLOSED_REGISTRATION', 'registration.error.closed'],
  ['CONSENT_MISMATCH', 'registration.error.consent'],
  ['CSRF_FAILED', 'registration.error.invalid'],
  ['DUPLICATE_REGISTRATION', 'registration.error.duplicate'],
  ['EXPIRED_CHALLENGE', 'registration.error.challenge'],
  ['EXPIRED_SESSION', 'registration.error.expired'],
  ['INTERNAL_ERROR', 'registration.error.unavailable'],
  ['INVALID_REQUEST', 'registration.error.invalid'],
  ['INVALID_SIGNATURE', 'registration.error.invalidSignature'],
  ['ORIGIN_REJECTED', 'registration.error.invalid'],
  ['PROVIDER_UNAVAILABLE', 'registration.error.provider'],
  ['RATE_LIMITED', 'registration.error.rate'],
  ['REGISTRATION_BUSY', 'registration.error.busy'],
  ['REGISTRATION_INCOMPLETE', 'registration.error.incomplete'],
  ['REGISTRATION_NETWORK_ERROR', 'registration.error.network'],
  ['REGISTRATION_NOT_FOUND', 'registration.error.expired'],
  ['REGISTRATION_TIMEOUT', 'registration.error.timeout'],
  ['TRADING_ACCOUNT_EXISTS', 'registration.error.account'],
  ['TURNSTILE_FAILED', 'registration.error.spam'],
  ['X_ACCOUNT_TOO_NEW', 'registration.error.xAge'],
  ['X_EMAIL_UNVERIFIED', 'registration.error.xEmail'],
  ['X_FOLLOW_REQUIRED', 'registration.error.xFollow'],
])

export function registrationErrorCodeMessage(code: string, t: RegistrationTranslator = english.bind(messages).t) {
  return registrationErrorMessage(t, { id: errors.get(code) ?? 'registration.error.x' })
}

const ALLOWED_X_CALLBACK_URLS = new Set([
  'https://insights.plether.com/api/insights/v1/competitions/testnet-trading-2026-09/registrations/x/callback',
  'https://insights.sepolia.plether.com/api/insights/v1/competitions/testnet-trading-2026-09/registrations/x/callback',
])
const X_OAUTH_PARAMETERS = [
  'response_type',
  'client_id',
  'redirect_uri',
  'scope',
  'state',
  'code_challenge',
  'code_challenge_method',
] as const
const X_OAUTH_SCOPES = ['follows.read', 'tweet.read', 'users.email', 'users.read']

export function safeXAuthorizationUrl(value: string): string {
  const url = new URL(value)
  const validEndpoint = url.origin === 'https://x.com'
    && url.pathname === '/i/oauth2/authorize'
    && url.username === ''
    && url.password === ''
    && url.port === ''
    && url.hash === ''
  const parametersAreUnique = X_OAUTH_PARAMETERS.every(
    (name) => url.searchParams.getAll(name).length === 1,
  ) && [...url.searchParams.keys()].every(
    (name) => X_OAUTH_PARAMETERS.includes(name as typeof X_OAUTH_PARAMETERS[number]),
  ) && [...url.searchParams.keys()].length === X_OAUTH_PARAMETERS.length
  const state = url.searchParams.get('state') ?? ''
  const challenge = url.searchParams.get('code_challenge') ?? ''
  const scopes = (url.searchParams.get('scope') ?? '').split(' ').filter(Boolean).sort()
  const validProtocol = url.searchParams.get('response_type') === 'code'
    && url.searchParams.get('code_challenge_method') === 'S256'
    && (url.searchParams.get('client_id')?.length ?? 0) > 0
    && ALLOWED_X_CALLBACK_URLS.has(url.searchParams.get('redirect_uri') ?? '')
    && /^[A-Za-z0-9_-]{43}$/.test(state)
    && /^[A-Za-z0-9_-]{43}$/.test(challenge)
    && scopes.length === X_OAUTH_SCOPES.length
    && scopes.every((scope, index) => scope === X_OAUTH_SCOPES[index])
  if (!validEndpoint || !parametersAreUnique || !validProtocol) {
    throw new Error('X returned an invalid authorization address.')
  }
  return url.toString()
}

// Store a safe description of the failure. Translate it at render time so
// switching languages never has to repeat a challenge or a failed request.
export function registrationFailure(error: unknown): RegistrationFailure {
  if (error instanceof InsightsApiError) {
    const { status, code, retryAfterSeconds } = error
    const id = errors.get(code ?? '') ?? (status === 429 ? 'registration.error.rate'
      : status === 401 ? 'registration.error.expired'
        : status === 0 ? 'registration.error.network'
          : status >= 500 ? 'registration.error.unavailable' : 'registration.error.unknown')
    return { id, retryAfterSeconds }
  }
  if (error instanceof WalletChangedError) return { id: 'registration.error.changed' }
  return { id: walletRequestRejected(error) ? 'registration.error.rejected' : 'registration.error.unknown' }
}

export function registrationErrorMessage(t: RegistrationTranslator, { id, retryAfterSeconds }: RegistrationFailure) {
  const message = t(id)
  const seconds = retryAfterSeconds != null && retryAfterSeconds > 0 ? retryAfterSeconds : 0
  switch (id) {
    case 'registration.error.busy':
    case 'registration.error.provider':
    case 'registration.error.rate':
    case 'registration.error.unavailable':
      return t('registration.error.retry', { message, seconds })
    default:
      return seconds ? t('registration.error.retry', { message, seconds }) : message
  }
}

export function registrationNeedsRecovery(error: unknown): boolean {
  return error instanceof InsightsApiError && (error.status === 0 || error.status >= 500)
}
