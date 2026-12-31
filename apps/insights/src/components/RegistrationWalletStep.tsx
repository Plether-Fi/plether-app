import { useState } from 'react'
import type { Address } from 'viem'
import { useConnection, useSignMessage, useSwitchChain } from 'wagmi'
import { arbitrumSepolia } from 'wagmi/chains'
import {
  createWalletChallenge,
  getRegistrationSession,
  verifyRegistrationWallet,
  type RegistrationSession,
} from '../api'
import { useRegistrationWallet } from '../wallet/useRegistrationWallet'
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

const BUTTON_CLASS =
  'min-h-touch border primary-action px-4 py-2.5 text-sm font-semibold transition-colors disabled:cursor-not-allowed disabled:opacity-50'

function chainIdOrZero(value: number | undefined): number {
  return value ?? 0
}

export function RegistrationWalletStep({
  slug,
  registration,
  onVerified,
}: {
  slug: string
  registration: RegistrationSession
  onVerified: (registration: RegistrationSession) => void
}) {
  const { t } = useCatalog(messages)
  const { address, chainId: connectedChainId, isConnected } = useConnection()
  const canonicalAddress = address?.toLowerCase() as Address | undefined
  const chainId = chainIdOrZero(connectedChainId)
  const wallet = useRegistrationWallet()
  const { mutateAsync: switchChain } = useSwitchChain()
  const { mutateAsync: signMessage } = useSignMessage()
  const [pending, setPending] = useState(false)
  const [error, setError] = useState<RegistrationFailure | null>(null)
  const [needsRecovery, setNeedsRecovery] = useState(false)
  const startAttempt = useSigningGuard(address, chainId, isConnected && wallet.ready && !wallet.isSelecting)

  async function recoverSession() {
    setPending(true)
    try {
      onVerified(await getRegistrationSession(slug))
      setNeedsRecovery(false)
    } catch {
      setNeedsRecovery(true)
      setError({ id: 'registration.error.recovery' })
    } finally {
      setPending(false)
    }
  }

  async function verifyWallet() {
    if (!canonicalAddress || !isConnected || !wallet.ready || wallet.isSelecting) return
    setError(null)
    setPending(true)
    try {
      if (chainId !== arbitrumSepolia.id) {
        await switchChain({ chainId: arbitrumSepolia.id })
        return
      }
      const assertCurrentWallet = startAttempt()
      const challenge = await createWalletChallenge(slug, registration.csrfToken, canonicalAddress)
      assertCurrentWallet()
      const signature = await signMessage({ account: canonicalAddress, message: challenge.message })
      assertCurrentWallet()
      const nextRegistration = await verifyRegistrationWallet(
        slug,
        registration.csrfToken,
        canonicalAddress,
        signature.toLowerCase(),
      )
      onVerified(nextRegistration)
    } catch (caught) {
      setError(registrationFailure(caught))
      if (registrationNeedsRecovery(caught)) await recoverSession()
    } finally {
      setPending(false)
    }
  }

  if (!wallet.configured) {
    return (
      <p className="border border-brand-orange/40 bg-brand-orange/10 p-3 text-sm text-negative" role="alert">
        {t('registration.wallet.unconfigured')}
      </p>
    )
  }

  return (
    <div className="space-y-4">
      <p className="text-sm leading-6 text-content-secondary">{t('registration.legacy.wallet.explain')}</p>

      {!wallet.ready ? (
        <p className="text-sm text-content-secondary" role="status">
          {t('registration.legacy.loading')}
        </p>
      ) : null}

      {wallet.wallets.length > 0 ? (
        <div className="space-y-2">
          <label
            className="block text-xs font-semibold uppercase tracking-wider text-content-tertiary"
            htmlFor="registration-wallet-owner"
          >
            {t('registration.review.owner')}
          </label>
          <select
            id="registration-wallet-owner"
            className="min-h-touch w-full border border-brand-border/25 bg-app-bg px-3 py-2.5 text-sm text-content-primary"
            value={isConnected && canonicalAddress ? canonicalAddress : ''}
            disabled={pending || needsRecovery || !wallet.ready}
            onChange={(event) => {
              wallet.selectWallet(event.target.value)
            }}
          >
            <option value="" disabled>
              {t('registration.legacy.choose')}
            </option>
            {wallet.wallets.map((choice) => (
              <option
                dir="ltr"
                key={choice.address.toLowerCase()}
                value={choice.address.toLowerCase()}
                title={choice.address}
              >
                {choice.label} · {shortAddress(choice.address)}
              </option>
            ))}
          </select>
          <p className="text-xs text-content-tertiary">{t('registration.legacy.sameOwner')}</p>
        </div>
      ) : null}

      {isConnected && address ? (
        <div className="flex flex-col gap-3 border border-brand-border/25 bg-app-bg/50 p-4 sm:flex-row sm:items-center sm:justify-between">
          <div>
            <p className="text-xs font-semibold uppercase tracking-wider text-content-tertiary">
              {t('registration.legacy.connected')}
            </p>
            <p className="mt-1 font-mono text-sm text-content-primary" dir="ltr" title={address}>
              {shortAddress(address)}
            </p>
            <p className="mt-1 text-xs text-content-tertiary">
              {chainId === arbitrumSepolia.id ? arbitrumSepolia.name : t('registration.wallet.wrongNetwork')}
            </p>
          </div>
          <button
            type="button"
            className={BUTTON_CLASS}
            disabled={pending || needsRecovery || !wallet.ready || wallet.isSelecting}
            onClick={() => {
              void verifyWallet()
            }}
          >
            {pending
              ? t('registration.legacy.check')
              : chainId === arbitrumSepolia.id
                ? t('registration.wallet.sign')
                : t('registration.wallet.switch', { network: arbitrumSepolia.name })}
          </button>
        </div>
      ) : (
        <button
          type="button"
          className={BUTTON_CLASS}
          disabled={!wallet.ready || pending || needsRecovery}
          onClick={wallet.connect}
        >
          {t('registration.wallet.connect')}
        </button>
      )}

      {isConnected ? (
        <button
          type="button"
          className={BUTTON_CLASS}
          disabled={pending || needsRecovery || !wallet.ready}
          onClick={wallet.connect}
        >
          {t('registration.legacy.change')}
        </button>
      ) : null}

      {needsRecovery ? (
        <button
          type="button"
          className={BUTTON_CLASS}
          disabled={pending}
          onClick={() => {
            void recoverSession()
          }}
        >
          {t('registration.legacy.recover')}
        </button>
      ) : null}
      {wallet.error ? (
        <p className="border border-brand-orange/40 bg-brand-orange/10 p-3 text-sm text-negative" role="alert">
          {wallet.error}
        </p>
      ) : null}
      {error ? (
        <p className="border border-brand-orange/40 bg-brand-orange/10 p-3 text-sm text-negative" role="alert">
          {registrationErrorMessage(t, error)}
        </p>
      ) : null}
    </div>
  )
}
