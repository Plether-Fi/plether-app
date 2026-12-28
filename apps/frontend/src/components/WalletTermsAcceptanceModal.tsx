import { useCallback, useEffect, useLayoutEffect, useRef, useState } from 'react'
import { useLocation } from 'react-router-dom'
import { useAccount, useDisconnect, useSignMessage } from 'wagmi'
import {
  buildTermsAcceptanceMessage,
  CURRENT_TERMS_VERSION,
  fetchReferralCodePreview,
  fetchTermsAcceptance,
  normalizeTermsWalletAddress,
  submitTermsAcceptance,
  type ReferralCodePreview,
} from '../legal/termsAcceptance'
import {
  hasSessionVerifiedTerms,
  useLegalTermsGateStore,
} from '../stores/legalTermsGateStore'
import { useSettingsStore } from '../stores/settingsStore'
import { isSepoliaDeployment } from '../utils/deployment'
import { clearReferralCookie, readReferralCookie } from '../utils/referralCookie'
import { useWalletActions } from '../wallet/useWalletActions'
import { isWalletConnectUnapprovedChainError } from '../wallet/walletConnectSession'
import { Alert, Button, Modal, ModalActions } from './ui'
import { externalLinkRel } from '../utils/firstPartyLink'

const LEGAL_PATHS = new Set(['/terms', '/privacy', '/risk'])
const SKIP_LOADING_REVEAL_MS = 1_500

export type ReferralPreviewState =
  | { kind: 'none' }
  | { kind: 'loading'; code: string }
  | { kind: 'ready'; code: string; preview: ReferralCodePreview }
  | { kind: 'unavailable'; code: string }
  | { kind: 'removed' }

export interface WalletTermsAcceptanceModalViewProps {
  isOpen: boolean
  termsChecked: boolean
  storageChecked: boolean
  phase: 'idle' | 'signing' | 'saving' | 'disconnecting'
  signerUnavailable?: boolean
  referralState: ReferralPreviewState
  showSkipReferralLoading?: boolean
  errorMessage?: string | null
  showRetryStatusCheck?: boolean
  onTermsCheckedChange: (checked: boolean) => void
  onStorageCheckedChange: (checked: boolean) => void
  onRemoveReferral: () => void
  onAccept: () => void
  onDecline: () => void
  onRetryStatusCheck?: () => void
}

function shortAddress(address: string): string {
  return `${address.slice(0, 6)}…${address.slice(-4)}`
}

function getDeploymentPerpsChainId(): number {
  return isSepoliaDeployment() ? 421614 : 42161
}

function ExternalLegalLink({ href, children }: { href: string; children: string }) {
  return (
    <a
      href={href}
      target="_blank"
      rel={externalLinkRel(href)}
      className="inline-flex items-baseline gap-0.5 text-brand-peach hover:text-content-primary"
    >
      <span className="underline underline-offset-4">{children}</span>
      <span
        aria-hidden="true"
        className="material-symbols-outlined self-center !text-[13px] !leading-none"
      >
        open_in_new
      </span>
    </a>
  )
}

function isUserRejectedSignatureError(error: unknown): boolean {
  if (!error || typeof error !== 'object') return false
  const record = error as { name?: unknown; code?: unknown; message?: unknown; shortMessage?: unknown }
  if (record.code === 4001 || record.name === 'UserRejectedRequestError') return true
  const shortMessage = typeof record.shortMessage === 'string' ? record.shortMessage : ''
  const message = typeof record.message === 'string' ? record.message : ''
  const text = `${shortMessage} ${message}`.toLowerCase()
  return (
    text.includes('user rejected') ||
    text.includes('user denied') ||
    text.includes('rejected the request') ||
    text.includes('cancelled') ||
    text.includes('canceled')
  )
}

interface WalletTermsAcceptanceDialogProps {
  address: `0x${string}`
  normalizedWallet: string
  isLegalRoute: boolean
}

function WalletTermsAcceptanceDialog({
  address,
  normalizedWallet,
  isLegalRoute,
}: WalletTermsAcceptanceDialogProps) {
  const { disconnectAsync } = useDisconnect()
  const { signMessageAsync } = useSignMessage()
  const walletActions = useWalletActions()

  const status = useLegalTermsGateStore((s) => s.status)
  const verifiedByWallet = useLegalTermsGateStore((s) => s.verifiedByWallet)
  const setGateState = useLegalTermsGateStore((s) => s.setGateState)
  const markWalletVerified = useLegalTermsGateStore((s) => s.markWalletVerified)
  const resetGate = useLegalTermsGateStore((s) => s.resetGate)
  const acceptRisk = useSettingsStore((s) => s.acceptRisk)

  const [termsChecked, setTermsChecked] = useState(false)
  const [storageChecked, setStorageChecked] = useState(false)
  const [phase, setPhase] = useState<'idle' | 'signing' | 'saving' | 'disconnecting'>('idle')
  const [errorMessage, setErrorMessage] = useState<string | null>(null)
  const [checkNonce, setCheckNonce] = useState(0)
  const [referralState, setReferralState] = useState<ReferralPreviewState>(() => {
    const cookieCode = readReferralCookie()
    return cookieCode ? { kind: 'loading', code: cookieCode } : { kind: 'none' }
  })
  const [showSkipReferralLoading, setShowSkipReferralLoading] = useState(false)

  const activeWalletRef = useRef<string>(normalizedWallet)
  useLayoutEffect(() => {
    activeWalletRef.current = normalizedWallet
  }, [normalizedWallet])

  const isAlreadyVerified = hasSessionVerifiedTerms({ verifiedByWallet }, normalizedWallet)

  useEffect(() => {
    if (isAlreadyVerified) {
      setGateState('accepted', normalizedWallet)
      return
    }

    const controller = new AbortController()
    setGateState('checking', normalizedWallet)

    void fetchTermsAcceptance(normalizedWallet, CURRENT_TERMS_VERSION, controller.signal)
      .then((result) => {
        if (controller.signal.aborted || activeWalletRef.current !== normalizedWallet) return
        setErrorMessage(null)
        if (result.accepted) {
          markWalletVerified(normalizedWallet, CURRENT_TERMS_VERSION)
          acceptRisk()
          return
        }
        setGateState('required', normalizedWallet)
      })
      .catch((error: unknown) => {
        if (controller.signal.aborted || activeWalletRef.current !== normalizedWallet) return
        setErrorMessage(
          error instanceof Error
            ? error.message
            : 'Unable to check your Terms acceptance status. Retry, sign below, or Decline to disconnect.',
        )
        setGateState('error', normalizedWallet)
      })

    return () => {
      controller.abort()
    }
  }, [
    acceptRisk,
    checkNonce,
    isAlreadyVerified,
    markWalletVerified,
    normalizedWallet,
    setGateState,
  ])

  // Load and validate any *.plether.com referral cookie as soon as Terms signing is needed.
  const pendingReferralCode = referralState.kind === 'loading' ? referralState.code : null
  useEffect(() => {
    if ((status !== 'required' && status !== 'error') || !pendingReferralCode) {
      return
    }

    const controller = new AbortController()
    const revealSkipTimer = window.setTimeout(() => {
      setShowSkipReferralLoading(true)
    }, SKIP_LOADING_REVEAL_MS)

    void fetchReferralCodePreview(pendingReferralCode, controller.signal).then((result) => {
      if (controller.signal.aborted || activeWalletRef.current !== normalizedWallet) return
      window.clearTimeout(revealSkipTimer)
      setShowSkipReferralLoading(false)
      if (result.status === 'ready') {
        setReferralState({ kind: 'ready', code: result.preview.code, preview: result.preview })
      } else if (result.status === 'invalid') {
        clearReferralCookie()
        setReferralState({ kind: 'none' })
      } else {
        setReferralState({ kind: 'unavailable', code: pendingReferralCode })
      }
    })

    return () => {
      controller.abort()
      window.clearTimeout(revealSkipTimer)
    }
  }, [normalizedWallet, pendingReferralCode, status])

  const handleRemoveReferral = useCallback(() => {
    clearReferralCookie()
    setShowSkipReferralLoading(false)
    setReferralState({ kind: 'removed' })
  }, [])

  const handleDecline = useCallback(async () => {
    if (phase === 'disconnecting') return
    setPhase('disconnecting')
    setErrorMessage(null)
    try {
      if (walletActions.configured) {
        await walletActions.disconnect()
      }
      await disconnectAsync().catch(() => undefined)
    } finally {
      resetGate()
      setPhase('idle')
    }
  }, [disconnectAsync, phase, resetGate, walletActions])

  const handleAccept = useCallback(async () => {
    if (!termsChecked || !storageChecked || phase !== 'idle') return
    if (referralState.kind === 'loading') return
    if (walletActions.configured && !walletActions.signerReady) {
      setErrorMessage('Wallet signer is still initializing. Wait a moment and try again.')
      return
    }

    setErrorMessage(null)
    setPhase('signing')
    const signedAt = Math.floor(Date.now() / 1000)
    const activeReferralCode =
      referralState.kind === 'ready' || referralState.kind === 'unavailable'
        ? referralState.code
        : null
    const deploymentChainId = getDeploymentPerpsChainId()
    const message = buildTermsAcceptanceMessage(
      normalizedWallet,
      signedAt,
      CURRENT_TERMS_VERSION,
      activeReferralCode ? { chainId: deploymentChainId, code: activeReferralCode } : null,
    )

    let signature: string
    try {
      signature = await signMessageAsync({
        account: address,
        message,
      })
    } catch (error: unknown) {
      if (activeWalletRef.current !== normalizedWallet) return
      setPhase('idle')
      setErrorMessage(
        isUserRejectedSignatureError(error)
          ? 'Signature was rejected in your wallet. Sign to confirm and stay connected, or click Decline to disconnect.'
          : isWalletConnectUnapprovedChainError(error)
            ? 'Your wallet session does not support signing on the active network. Click Decline to disconnect, then reconnect your wallet and try again.'
            : error instanceof Error
              ? error.message
              : 'Could not obtain a wallet signature. Try again or click Decline to disconnect.',
      )
      return
    }

    if (activeWalletRef.current !== normalizedWallet) return
    setPhase('saving')

    try {
      await submitTermsAcceptance({
        walletAddress: normalizedWallet,
        termsVersion: CURRENT_TERMS_VERSION,
        signedAt,
        signature,
        ...(activeReferralCode
          ? { chainId: deploymentChainId, referralCode: activeReferralCode }
          : {}),
      })
      if (activeWalletRef.current !== normalizedWallet) return
      if (activeReferralCode) {
        clearReferralCookie()
      }
      markWalletVerified(normalizedWallet, CURRENT_TERMS_VERSION)
      acceptRisk()
      setPhase('idle')
    } catch (error: unknown) {
      if (activeWalletRef.current !== normalizedWallet) return
      setPhase('idle')
      setErrorMessage(
        error instanceof Error
          ? error.message
          : 'Could not store your signed Terms acceptance. Try again or click Decline to disconnect.',
      )
    }
  }, [
    acceptRisk,
    address,
    markWalletVerified,
    normalizedWallet,
    phase,
    referralState,
    signMessageAsync,
    storageChecked,
    termsChecked,
    walletActions.configured,
    walletActions.signerReady,
  ])

  const isOpen = !isLegalRoute && (status === 'required' || status === 'error')
  const signerUnavailable = walletActions.configured && !walletActions.signerReady

  return (
    <WalletTermsAcceptanceModalView
      isOpen={isOpen}
      termsChecked={termsChecked}
      storageChecked={storageChecked}
      phase={phase}
      signerUnavailable={signerUnavailable}
      referralState={referralState}
      showSkipReferralLoading={showSkipReferralLoading}
      errorMessage={errorMessage}
      showRetryStatusCheck={status === 'error'}
      onTermsCheckedChange={setTermsChecked}
      onStorageCheckedChange={setStorageChecked}
      onRemoveReferral={handleRemoveReferral}
      onAccept={() => { void handleAccept() }}
      onDecline={() => { void handleDecline() }}
      onRetryStatusCheck={() => {
        setErrorMessage(null)
        setCheckNonce((n) => n + 1)
      }}
    />
  )
}

export function WalletTermsAcceptanceModalView({
  isOpen,
  termsChecked,
  storageChecked,
  phase,
  signerUnavailable = false,
  referralState,
  showSkipReferralLoading = false,
  errorMessage = null,
  showRetryStatusCheck = false,
  onTermsCheckedChange,
  onStorageCheckedChange,
  onRemoveReferral,
  onAccept,
  onDecline,
  onRetryStatusCheck,
}: WalletTermsAcceptanceModalViewProps) {
  const isBusy = phase !== 'idle'
  const isCheckingReferral = referralState.kind === 'loading'
  const canAccept = termsChecked && storageChecked && !isBusy && !signerUnavailable && !isCheckingReferral

  const acceptLabel =
    phase === 'signing'
      ? 'Sign in wallet…'
      : phase === 'saving'
        ? 'Saving…'
        : signerUnavailable
          ? 'Preparing wallet…'
          : isCheckingReferral
            ? 'Checking referral…'
            : 'Accept'

  const referrerDisplayLabel =
    referralState.kind === 'ready'
      ? referralState.preview.partnerLabel ??
        (referralState.preview.referrerDiscordUsername
          ? `@${referralState.preview.referrerDiscordUsername.replace(/^@/, '')}`
          : shortAddress(referralState.preview.referrerTradingAccount))
      : null

  return (
    <Modal
      isOpen={isOpen}
      onClose={() => { /* User must either sign to accept or decline to disconnect. */ }}
      title="Terms of Service, Privacy Policy, and Risk Disclosure"
      subtitle="To proceed, review and accept the following:"
      size="lg"
      dismissible={false}
      busy={isBusy}
      footer={
        <ModalActions
          secondary={
            <Button
              type="button"
              variant="secondary"
              onClick={onDecline}
              isLoading={phase === 'disconnecting'}
              disabled={phase === 'disconnecting'}
            >
              Decline
            </Button>
          }
          primary={
            <Button
              type="button"
              variant="primary"
              onClick={onAccept}
              isLoading={phase === 'signing' || phase === 'saving'}
              disabled={!canAccept}
            >
              {acceptLabel}
            </Button>
          }
        />
      }
    >
      <div className="space-y-4 sm:space-y-5">
        {referralState.kind === 'loading' ? (
          <div className="border border-brand-border/30 bg-surface-panel px-3.5 py-3 text-xs text-content-secondary">
            <div className="flex flex-wrap items-center justify-between gap-2">
              <span>
                Checking referral code <span className="font-mono text-content-primary">{referralState.code}</span>…
              </span>
              {showSkipReferralLoading ? (
                <button
                  type="button"
                  disabled={isBusy}
                  onClick={onRemoveReferral}
                  className="font-semibold text-brand-peach underline underline-offset-4 hover:text-content-primary"
                >
                  Continue without referral
                </button>
              ) : null}
            </div>
          </div>
        ) : null}

        {referralState.kind === 'ready' || referralState.kind === 'unavailable' ? (
          <div className="space-y-2 border border-brand-peach/35 bg-brand-peach/5 px-3.5 py-3 text-xs">
            <div className="flex flex-wrap items-center justify-between gap-2">
              <div className="flex flex-wrap items-center gap-2 text-content-primary">
                <span className="font-semibold uppercase tracking-wider text-brand-peach">
                  Referral Attribution
                </span>
                {referrerDisplayLabel ? (
                  <span>
                    Referred by <strong className="font-semibold">{referrerDisplayLabel}</strong>
                  </span>
                ) : null}
                {referralState.kind === 'ready' && referralState.preview.source === 'partner' ? (
                  <span className="border border-brand-peach/40 bg-brand-peach/15 px-1.5 py-0.5 font-mono text-[10px] uppercase text-brand-peach">
                    Partner
                  </span>
                ) : null}
                <span className="font-mono text-content-secondary">
                  code {referralState.code}
                </span>
              </div>
              <button
                type="button"
                disabled={isBusy}
                onClick={onRemoveReferral}
                className="font-semibold text-content-secondary underline underline-offset-4 transition-colors hover:text-content-primary disabled:opacity-50"
              >
                Remove referral
              </button>
            </div>
            <p className="leading-relaxed text-content-secondary">
              Signing will permanently attribute this wallet to referral code{' '}
              <span className="font-mono text-content-primary">{referralState.code}</span> once verified and
              publicly display your Trading Account&rsquo;s referral connection on{' '}
              <span className="text-content-primary">Plether Insights</span>. Click{' '}
              <span className="text-content-primary">Remove referral</span> above if you prefer to sign without
              referral attribution.
            </p>
          </div>
        ) : null}

        <div className="space-y-4">
          <label className="flex cursor-pointer items-start gap-3 text-sm leading-relaxed text-content-secondary">
            <input
              type="checkbox"
              checked={termsChecked}
              disabled={isBusy}
              onChange={(event) => { onTermsCheckedChange(event.target.checked) }}
              className="mt-1 h-4 w-4 shrink-0 accent-brand-orange"
            />
            <span>
              You acknowledge that you have read, understood, and agreed to the{' '}
              <ExternalLegalLink href="/terms">Terms of Service</ExternalLegalLink>{' '}
              (including binding BVI IAC individual arbitration and class-action waiver),{' '}
              <ExternalLegalLink href="/privacy">Privacy Policy</ExternalLegalLink>, and{' '}
              <ExternalLegalLink href="/risk">Risk Disclosure</ExternalLegalLink>, and confirm you are not in a
              restricted jurisdiction or using a VPN or proxy.
            </span>
          </label>

          <label className="flex cursor-pointer items-start gap-3 text-sm leading-relaxed text-content-secondary">
            <input
              type="checkbox"
              checked={storageChecked}
              disabled={isBusy}
              onChange={(event) => { onStorageCheckedChange(event.target.checked) }}
              className="mt-1 h-4 w-4 shrink-0 accent-brand-orange"
            />
            <span>
              This site uses essential browser storage for wallet sessions, settings, and smart-account
              recovery (and an optional functional referral cookie when arriving via a referral link).
              Confirming requires a free offchain wallet signature to record your acceptance of Terms
              version <span className="font-mono text-xs text-content-primary">{CURRENT_TERMS_VERSION}</span>.
            </span>
          </label>
        </div>

        {errorMessage ? (
          <Alert variant="error" hideIcon>
            <p>{errorMessage}</p>
            {showRetryStatusCheck && onRetryStatusCheck ? (
              <button
                type="button"
                disabled={isBusy}
                onClick={onRetryStatusCheck}
                className="mt-2 inline-flex items-center text-sm font-semibold text-brand-peach underline underline-offset-4 transition-colors hover:text-content-primary disabled:cursor-not-allowed disabled:opacity-50"
              >
                Retry status check
              </button>
            ) : null}
          </Alert>
        ) : null}
      </div>
    </Modal>
  )
}

export function WalletTermsAcceptanceModal() {
  const location = useLocation()
  const { address, isConnected } = useAccount()
  const resetGate = useLegalTermsGateStore((s) => s.resetGate)

  const normalizedWallet = isConnected && address ? normalizeTermsWalletAddress(address) : null

  useEffect(() => {
    if (!normalizedWallet) {
      resetGate()
    }
  }, [normalizedWallet, resetGate])

  if (!isConnected || !address || !normalizedWallet) {
    return null
  }

  return (
    <WalletTermsAcceptanceDialog
      key={normalizedWallet}
      address={address}
      normalizedWallet={normalizedWallet}
      isLegalRoute={LEGAL_PATHS.has(location.pathname)}
    />
  )
}
