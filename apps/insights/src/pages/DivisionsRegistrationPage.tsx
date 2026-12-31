import { useCallback, useEffect, useState } from 'react'
import { Link } from 'react-router-dom'
import { useConnection, useSignMessage, useSwitchChain } from 'wagmi'
import { InsightsApiError } from '../api'
import { TurnstileWidget } from '../components/TurnstileWidget'
import { ErrorState, LoadingState, Panel } from '../components/ui'
import { useRegistrationWallet } from '../wallet/useRegistrationWallet'
import {
  completeDivisionsRegistration,
  createDiscordAuthorization,
  createDivisionsRegistrationSession,
  createDivisionsWalletChallenge,
  getDivisionsRegistrationSession,
  safeDiscordAuthorizationUrl,
  verifyDivisionsWallet,
  type DivisionsRegistrationSession,
} from '../divisions/registration'
import { resolvePerpsChain } from '../utils/chain'
import { shortAddress } from '../utils/format'
import { useCatalog } from '../i18n'
import messages from '../i18n/registration/en.json'
import { useSigningGuard } from '../wallet/useSigningGuard'
import {
  registrationErrorMessage,
  registrationFailure,
  registrationNeedsRecovery,
  type RegistrationFailure,
} from '../utils/registration'

const siteKey =
  typeof import.meta.env.VITE_TURNSTILE_SITE_KEY === 'string' ? import.meta.env.VITE_TURNSTILE_SITE_KEY.trim() : ''
const TURNSTILE_SITE_KEY = siteKey || (import.meta.env.DEV ? '1x00000000000000000000AA' : '')
const PRIMARY_BUTTON =
  'inline-flex min-h-touch items-center justify-center border primary-action px-5 py-2.5 text-sm font-semibold transition-colors disabled:cursor-not-allowed disabled:opacity-50'
const SECONDARY_BUTTON =
  'inline-flex min-h-touch items-center justify-center border border-brand-border/40 px-5 py-2.5 text-sm font-semibold text-content-primary transition-colors hover:border-brand-peach disabled:cursor-not-allowed disabled:opacity-50'
const STEPS = [
  'registration.rail.spam',
  'registration.rail.discord',
  'registration.rail.wallet',
  'registration.rail.review',
] as const

function localDevelopmentDiscordUrl(value: string): string | null {
  if (!import.meta.env.DEV) return null
  const url = new URL(value)
  if (
    url.origin !== window.location.origin ||
    url.pathname !== '/api/insights/v1/divisions/registrations/discord/callback' ||
    url.search !== '?mock=1' ||
    url.hash
  )
    return null
  return url.toString()
}

function StepRail({ completed }: { completed: number }) {
  const { t, fmt } = useCatalog(messages)
  return (
    <ol className="grid grid-cols-2 gap-2 wrap-anywhere sm:grid-cols-4" aria-label={t('registration.rail.label')}>
      {STEPS.map((step, index) => (
        <li
          key={step}
          aria-current={index === completed ? 'step' : undefined}
          className={`border-t-2 pt-3 text-xs font-semibold ${index < completed ? 'border-positive text-content-primary' : index === completed ? 'border-brand-peach text-brand-peach' : 'border-brand-border/30 text-content-tertiary'}`}
        >
          <span className="block font-mono">{fmt.number(index + 1, { minimumIntegerDigits: 2 })}</span>
          {t(step)}
        </li>
      ))}
    </ol>
  )
}

function WalletStep({
  session,
  onVerified,
}: {
  session: DivisionsRegistrationSession
  onVerified: (value: DivisionsRegistrationSession) => void
}) {
  const targetChain = resolvePerpsChain()
  const { t } = useCatalog(messages)
  const { address, chainId, isConnected } = useConnection()
  const wallet = useRegistrationWallet()
  const { mutateAsync: switchChain } = useSwitchChain()
  const { mutateAsync: signMessage } = useSignMessage()
  const [pending, setPending] = useState(false)
  const [error, setError] = useState<RegistrationFailure | null>(null)
  const startAttempt = useSigningGuard(address, chainId, isConnected && wallet.ready && !wallet.isSelecting)

  async function verify() {
    if (!address || !isConnected || !wallet.ready || wallet.isSelecting) return
    setPending(true)
    setError(null)
    try {
      if (chainId !== targetChain.chainId) {
        await switchChain({ chainId: targetChain.chainId })
        return
      }
      const owner = address.toLowerCase()
      const assertCurrentWallet = startAttempt()
      const challenge = await createDivisionsWalletChallenge(session.csrfToken, owner)
      assertCurrentWallet()
      const signature = await signMessage({ account: address, message: challenge.message })
      assertCurrentWallet()
      onVerified(await verifyDivisionsWallet(session.csrfToken, owner, signature.toLowerCase()))
    } catch (caught) {
      setError(registrationFailure(caught))
      if (registrationNeedsRecovery(caught)) {
        try {
          onVerified(await getDivisionsRegistrationSession())
        } catch {
          /* Keep the actionable error above. */
        }
      }
    } finally {
      setPending(false)
    }
  }

  if (!wallet.configured)
    return (
      <p role="alert" className="text-negative">
        {t('registration.wallet.unconfigured')}
      </p>
    )

  return (
    <div className="space-y-4">
      <p className="text-sm leading-6 text-content-secondary">{t('registration.wallet.explain')}</p>
      {isConnected && address ? (
        <div className="flex flex-wrap items-center justify-between gap-4 border border-brand-border/25 bg-app-bg/50 p-4">
          <div>
            <p className="text-xs text-content-tertiary">{t('registration.wallet.connected')}</p>
            <p className="mt-1 font-mono text-sm" dir="ltr" title={address}>
              {shortAddress(address)}
            </p>
            <p className="mt-1 text-xs text-content-tertiary">
              {chainId === targetChain.chainId ? targetChain.name : t('registration.wallet.wrongNetwork')}
            </p>
          </div>
          <button
            type="button"
            className={PRIMARY_BUTTON}
            disabled={pending || !wallet.ready || wallet.isSelecting}
            onClick={() => {
              void verify()
            }}
          >
            {pending
              ? t('registration.wallet.checking')
              : chainId === targetChain.chainId
                ? t('registration.wallet.sign')
                : t('registration.wallet.switch', { network: targetChain.name })}
          </button>
        </div>
      ) : (
        <button type="button" className={PRIMARY_BUTTON} disabled={!wallet.ready} onClick={wallet.connect}>
          {t('registration.wallet.connect')}
        </button>
      )}
      {wallet.error && (
        <p role="alert" className="text-sm text-negative">
          {wallet.error}
        </p>
      )}
      {error && (
        <p role="alert" className="border border-brand-orange/40 bg-brand-orange/10 p-3 text-sm text-negative">
          {registrationErrorMessage(t, error)}
        </p>
      )}
    </div>
  )
}

export function DivisionsRegistrationPage() {
  const { t, rich, fmt } = useCatalog(messages)
  const targetChain = resolvePerpsChain()
  const [session, setSession] = useState<DivisionsRegistrationSession | null>(null)
  const [loading, setLoading] = useState(true)
  const [registrationClosed, setRegistrationClosed] = useState(false)
  const [loadError, setLoadError] = useState<RegistrationFailure | null>(null)
  const [actionError, setActionError] = useState<RegistrationFailure | null>(null)
  const [pending, setPending] = useState<'session' | 'discord' | 'complete' | null>(null)
  const [turnstileToken, setTurnstileToken] = useState<string | null>(null)
  const [turnstileReset, setTurnstileReset] = useState(0)
  const [acceptRules, setAcceptRules] = useState(false)
  const [acceptPrivacy, setAcceptPrivacy] = useState(false)

  const load = useCallback(async () => {
    setLoading(true)
    setLoadError(null)
    setRegistrationClosed(false)
    try {
      setSession(await getDivisionsRegistrationSession())
    } catch (caught) {
      if (caught instanceof InsightsApiError && caught.status === 401) setSession(null)
      else if (caught instanceof InsightsApiError && caught.status === 404 && targetChain.isTestnet)
        setRegistrationClosed(true)
      else setLoadError(registrationFailure(caught))
    } finally {
      setLoading(false)
    }
  }, [targetChain.isTestnet])
  useEffect(() => {
    queueMicrotask(() => {
      void load()
    })
  }, [load])

  async function start() {
    if (!turnstileToken) return
    setPending('session')
    setActionError(null)
    try {
      setSession(await createDivisionsRegistrationSession(turnstileToken))
    } catch (caught) {
      setActionError(registrationFailure(caught))
      setTurnstileToken(null)
      setTurnstileReset((value) => value + 1)
    } finally {
      setPending(null)
    }
  }

  async function connectDiscord() {
    if (!session) return
    setPending('discord')
    setActionError(null)
    try {
      const url = await createDiscordAuthorization(session.csrfToken)
      window.location.assign(localDevelopmentDiscordUrl(url) ?? safeDiscordAuthorizationUrl(url))
    } catch (caught) {
      setActionError(registrationFailure(caught))
      setPending(null)
    }
  }

  async function complete() {
    if (!session || !acceptRules || !acceptPrivacy) return
    setPending('complete')
    setActionError(null)
    try {
      setSession(await completeDivisionsRegistration(session))
    } catch (caught) {
      setActionError(registrationFailure(caught))
      if (registrationNeedsRecovery(caught)) await load()
    } finally {
      setPending(null)
    }
  }

  const completed = !session
    ? 0
    : session.status === 'completed' || session.steps.completed
      ? 4
      : session.steps.wallet === 'verified'
        ? 3
        : session.steps.discord === 'verified'
          ? 2
          : 1

  const user = (
    <strong className="text-content-primary">
      <bdi>{session?.identity?.username}</bdi>
    </strong>
  )

  return (
    <div className="mx-auto max-w-5xl space-y-6 wrap-anywhere">
      <header>
        <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">{t('registration.brand')}</p>
        <h1 className="mt-3 text-3xl font-semibold sm:text-4xl">{t('registration.title')}</h1>
        {!registrationClosed && (
          <p className="mt-4 max-w-3xl text-sm leading-6 text-content-secondary sm:text-base">
            {t('registration.intro')}
          </p>
        )}
      </header>
      {!registrationClosed && <StepRail completed={completed} />}
      {loading ? (
        <Panel>
          <LoadingState rows={4} />
        </Panel>
      ) : registrationClosed ? (
        <Panel className="p-5 sm:p-7">
          <p className="text-xs font-semibold uppercase tracking-widest text-brand-detail">
            {t('registration.archive.label')}
          </p>
          <h2 className="mt-2 text-2xl font-semibold">{t('registration.archive.title')}</h2>
          <p className="mt-3 max-w-2xl text-sm leading-6 text-content-secondary">
            {t('registration.archive.migration')}
          </p>
          <div className="mt-5 flex flex-wrap gap-3 max-xs:[&_a]:w-full">
            <a href="https://insights.plether.com/register" className={PRIMARY_BUTTON}>
              {t('registration.archive.mainnet')}
            </a>
            <Link to="/results" className={SECONDARY_BUTTON}>
              {t('registration.archive.view')}
            </Link>
          </div>
        </Panel>
      ) : loadError ? (
        <ErrorState
          title={t('registration.error.load')}
          message={registrationErrorMessage(t, loadError)}
          onRetry={() => {
            void load()
          }}
        />
      ) : (
        <Panel className="p-5 sm:p-7">
          {completed !== 4 && actionError && (
            <p role="alert" className="mb-5 border border-brand-orange/40 bg-brand-orange/10 p-3 text-sm text-negative">
              {registrationErrorMessage(t, actionError)}
            </p>
          )}
          {!session ? (
            <div>
              <p className="text-xs font-semibold uppercase tracking-widest text-brand-detail">
                {t('registration.step', { step: 1, total: 4 })}
              </p>
              <h2 className="mt-2 text-2xl font-semibold">{t('registration.spam.title')}</h2>
              <p className="mt-3 text-sm leading-6 text-content-secondary">{t('registration.spam.explain')}</p>
              <div className="mt-5">
                <TurnstileWidget siteKey={TURNSTILE_SITE_KEY} onToken={setTurnstileToken} resetKey={turnstileReset} />
              </div>
              <button
                type="button"
                className={`mt-5 ${PRIMARY_BUTTON}`}
                disabled={!turnstileToken || pending === 'session'}
                onClick={() => {
                  void start()
                }}
              >
                {pending === 'session' ? t('registration.spam.starting') : t('registration.spam.start')}
              </button>
            </div>
          ) : completed === 4 ? (
            <div>
              <p className="text-xs font-semibold uppercase tracking-widest text-positive">
                {t('registration.success.label')}
              </p>
              <h2 className="mt-2 text-2xl font-semibold">{t('registration.success.title')}</h2>
              <p className="mt-3 text-sm leading-6 text-content-secondary">
                {rich('registration.success.explain', {
                  user,
                  owner: (
                    <bdi dir="ltr" className="font-mono text-content-primary">
                      {session.wallet && shortAddress(session.wallet.ownerAddress)}
                    </bdi>
                  ),
                })}
              </p>
              <div className="mt-5 flex flex-wrap gap-3">
                <Link to="/divisions" className={PRIMARY_BUTTON}>
                  {t('registration.success.view')}
                </Link>
                <a href="https://plether.com/discord" target="_blank" rel="noreferrer" className={SECONDARY_BUTTON}>
                  {t('registration.success.join')}
                </a>
              </div>
            </div>
          ) : completed === 1 ? (
            <div>
              <p className="text-xs font-semibold uppercase tracking-widest text-brand-detail">
                {t('registration.step', { step: 2, total: 4 })}
              </p>
              <h2 className="mt-2 text-2xl font-semibold">{t('registration.discord.title')}</h2>
              <p className="mt-3 max-w-2xl text-sm leading-6 text-content-secondary">
                {t('registration.discord.explain')}
              </p>
              <button
                type="button"
                className={`mt-5 ${PRIMARY_BUTTON}`}
                disabled={pending === 'discord'}
                onClick={() => {
                  void connectDiscord()
                }}
              >
                {pending === 'discord' ? t('registration.discord.opening') : t('registration.discord.continue')}
              </button>
            </div>
          ) : completed === 2 ? (
            <div>
              <p className="text-xs font-semibold uppercase tracking-widest text-brand-detail">
                {t('registration.step', { step: 3, total: 4 })}
              </p>
              <h2 className="mt-2 text-2xl font-semibold">{t('registration.wallet.title')}</h2>
              <p className="mt-3 text-sm text-content-secondary">{rich('registration.wallet.discord', { user })}</p>
              <div className="mt-5">
                <WalletStep session={session} onVerified={setSession} />
              </div>
            </div>
          ) : (
            <div>
              <p className="text-xs font-semibold uppercase tracking-widest text-brand-detail">
                {t('registration.step', { step: 4, total: 4 })}
              </p>
              <h2 className="mt-2 text-2xl font-semibold">{t('registration.review.title')}</h2>
              <dl className="mt-5 grid gap-px bg-brand-border/20 sm:grid-cols-2">
                <div className="bg-app-bg p-4">
                  <dt className="text-xs text-content-tertiary">{t('registration.review.discord')}</dt>
                  <dd className="mt-1 font-semibold">
                    <bdi>{session.identity?.username}</bdi>
                  </dd>
                </div>
                <div className="bg-app-bg p-4">
                  <dt className="text-xs text-content-tertiary">{t('registration.review.owner')}</dt>
                  <dd className="mt-1 font-mono text-sm" dir="ltr" title={session.wallet?.ownerAddress}>
                    {session.wallet && shortAddress(session.wallet.ownerAddress)}
                  </dd>
                </div>
                <div className="bg-app-bg p-4 sm:col-span-2">
                  <dt className="text-xs text-content-tertiary">{t('registration.review.trading')}</dt>
                  <dd className="mt-1 font-mono text-sm" dir="ltr" title={session.wallet?.tradingAccount}>
                    {session.wallet && shortAddress(session.wallet.tradingAccount)}
                  </dd>
                </div>
              </dl>
              <div className="mt-5 space-y-3 text-sm leading-6 text-content-secondary">
                <label className="flex items-start gap-3">
                  <input
                    type="checkbox"
                    checked={acceptRules}
                    onChange={(event) => {
                      setAcceptRules(event.target.checked)
                    }}
                    className="mt-1 size-4 shrink-0 accent-interactive"
                  />
                  <span>
                    {rich('registration.review.accept', {
                      rules: (
                        <Link to="/methodology" className="text-brand-peach underline">
                          {t('registration.review.rules')}
                        </Link>
                      ),
                      terms: (
                        <a
                          href="https://app.plether.com/terms"
                          target="_blank"
                          rel="noopener"
                          className="text-brand-peach underline"
                        >
                          {t('registration.review.terms')}
                        </a>
                      ),
                    })}
                  </span>
                </label>
                <label className="flex items-start gap-3">
                  <input
                    type="checkbox"
                    checked={acceptPrivacy}
                    onChange={(event) => {
                      setAcceptPrivacy(event.target.checked)
                    }}
                    className="mt-1 size-4 shrink-0 accent-interactive"
                  />
                  <span>
                    {rich('registration.review.disclosure', {
                      privacy: (
                        <a
                          href="https://app.plether.com/privacy"
                          target="_blank"
                          rel="noopener"
                          className="text-brand-peach underline"
                        >
                          {t('registration.review.privacy')}
                        </a>
                      ),
                    })}
                  </span>
                </label>
              </div>
              <button
                type="button"
                className={`mt-5 ${PRIMARY_BUTTON}`}
                disabled={!acceptRules || !acceptPrivacy || pending === 'complete'}
                onClick={() => {
                  void complete()
                }}
              >
                {pending === 'complete' ? t('registration.review.completing') : t('registration.review.complete')}
              </button>
            </div>
          )}
        </Panel>
      )}
      {session && completed < 4 && (
        <p className="text-xs text-content-tertiary">
          {t('registration.expiration', { time: fmt.formatUtc(session.expiresAt) })}
        </p>
      )}
    </div>
  )
}
