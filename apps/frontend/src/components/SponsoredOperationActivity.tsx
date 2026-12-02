import { useEffect, useId, useRef, useState } from 'react'
import { formatEther, isAddressEqual, parseEventLogs } from 'viem'
import { PERPS_ORDER_LIFECYCLE_BOOK_ABI } from '../contracts/abis'
import { trackPerpsButtonClicked } from '../analytics/perps'
import { usePerpsUiStore } from '../stores/perpsUiStore'
import { RecoveredOrderStatus } from './RecoveredOrderStatus'
import { TradingStatus } from './TradingStatus'
import {
  useGasPaymentPreference,
  writeGasPaymentPreference,
  type GasPaymentPreferenceScope,
} from '../perps-aa/gasPaymentPreference'
import { usePerpsAaRuntime, type KernelPerpsAaSmartAccountRuntime } from '../perps-aa/runtimeContext'
import { KernelAttemptRecoveryControls } from '../perps-aa/KernelAttemptRecoveryControls'
import { KernelEthFunding } from './KernelEthFunding'
import {
  isKernelAttemptPending,
  kernelAttemptBlocksFollowUp,
  type KernelOperationAttempt,
} from '../perps-aa/kernelOperationJournal'
import { useKernelAttempts } from '../perps-aa/useKernelAttempts'
import {
  getInsightsSponsoredOperationUrl,
  getInsightsTradingAccountUrl,
  getInsightsTxUrl,
  getInsightsWalletUrl,
} from '../utils/insights'
import { usePerpsIdentity } from '../perps-aa'
import { extractUserOpRevert } from '../perps-aa/userOpRevert'
import { getUserOpRevertMessage } from '../utils/perpsErrors'
import { sponsoredOperationActionLabel } from '../utils/sponsoredOperation'
import { Badge, InsightsLinkButton, Modal } from './ui'

const SUCCESS_FEEDBACK_DURATION_MS = 5_000
const SUCCESS_EXIT_ANIMATION_MS = 240

function abbreviatedHash(hash: string): string {
  return `${hash.slice(0, 10)}…${hash.slice(-8)}`
}

function formatOperationTime(timestamp: number): string {
  return new Date(timestamp).toLocaleString(undefined, {
    dateStyle: 'medium',
    timeStyle: 'short',
  })
}

function actionCountLabel(count: number): string {
  return `${count.toString()} ${count === 1 ? 'action' : 'actions'}`
}

function kernelAttemptNeedsAttention(attempt: KernelOperationAttempt): boolean {
  if (attempt.phase === 'signed' || attempt.phase === 'sending') return true
  if (isKernelAttemptPending(attempt) && attempt.observedReceipt?.success === false) return true
  return false
}

function kernelAttemptAttentionKey(attempt: KernelOperationAttempt): string {
  return `${attempt.prepared.userOperationHash}:${attempt.phase}:${attempt.observedReceipt?.success === false ? 'reverted' : 'pending'}`
}

function isKernelAttemptConfirmedSuccess(attempt: KernelOperationAttempt): boolean {
  if (attempt.phase === 'included' && attempt.receipt?.success === true) return true
  if (isKernelAttemptPending(attempt) && attempt.observedReceipt?.success === true) return true
  return false
}

function HashActions({
  hash,
  label,
  explorerUrl,
}: {
  hash: string
  label: string
  explorerUrl?: string
}) {
  return (
    <div className="grid min-w-0 grid-cols-[auto_minmax(0,1fr)] items-center gap-x-3 gap-y-1 text-xs">
      <span className="text-content-secondary">{label}</span>
      <span className="flex min-w-0 items-center justify-end gap-1">
        <span className="min-w-0 truncate text-content-primary" title={hash}>
          {abbreviatedHash(hash)}
        </span>
        <button
          type="button"
          aria-label={`Copy ${label} hash`}
          title={`Copy ${label} hash`}
          className="inline-flex h-5 w-5 shrink-0 items-center justify-center text-content-secondary transition-colors hover:text-[#FFAB96]"
          onClick={() => {
            void navigator.clipboard.writeText(hash)
          }}
        >
          <span className="material-symbols-outlined !text-[14px] !leading-none">
            content_copy
          </span>
        </button>
        {explorerUrl ? (
          <InsightsLinkButton
            href={explorerUrl}
            size="xs"
            ariaLabel={`Open ${label} on Plether Insights`}
          />
        ) : null}
      </span>
    </div>
  )
}

function AddressRow({
  address,
  explorerUrl,
  label,
}: {
  address: string
  explorerUrl?: string
  label: string
}) {
  return (
    <div className="grid min-w-0 grid-cols-[auto_minmax(0,1fr)] items-center gap-3 text-sm">
      <span className="text-content-secondary">{label}</span>
      <span className="flex min-w-0 items-center justify-end gap-1">
        <span className="min-w-0 truncate text-content-primary" title={address}>
          {abbreviatedHash(address)}
        </span>
        <button
          type="button"
          aria-label={`Copy ${label} address`}
          title={`Copy ${label} address`}
          className="inline-flex h-5 w-5 shrink-0 items-center justify-center text-content-secondary transition-colors hover:text-[#FFAB96]"
          onClick={() => {
            void navigator.clipboard.writeText(address)
          }}
        >
          <span className="material-symbols-outlined !text-[14px] !leading-none">
            content_copy
          </span>
        </button>
        {explorerUrl ? (
          <InsightsLinkButton
            href={explorerUrl}
            size="xs"
            ariaLabel={`View ${label} on Plether Insights`}
          />
        ) : null}
      </span>
    </div>
  )
}

function GasSponsorshipSetting({ scope, readiness, paysEthFromWallet }: {
  scope: GasPaymentPreferenceScope
  readiness: { sponsored: boolean; eth: boolean }
  paysEthFromWallet?: boolean
}) {
  const { mode } = useGasPaymentPreference(scope)
  const [saveFailed, setSaveFailed] = useState(false)
  const id = useId()
  const sponsored = mode === 'sponsored'

  return (
    <div className="flex items-start justify-between gap-4 border border-brand-border/40 bg-app-bg/30 p-4">
      <div>
        <p id={`${id}-label`} className="text-sm font-semibold text-content-primary">Gas sponsorship</p>
        <p id={`${id}-value`} className="mt-1 text-sm text-content-secondary" aria-live="polite">
          {sponsored ? 'Sponsored by Plether' : paysEthFromWallet ? 'Pay from wallet' : 'Pay with ETH'}
        </p>
        <p className="mt-1 text-xs text-content-secondary">Applies to future transactions.</p>
        {!readiness[mode] && (
          <p className="mt-1 text-sm text-warning">
            {sponsored ? 'Sponsorship is currently unavailable.' : 'ETH payments are currently unavailable.'}
          </p>
        )}
        {saveFailed && <p role="alert" className="mt-1 text-sm text-warning">This device could not save your gas preference.</p>}
      </div>
      <button
        type="button"
        role="switch"
        aria-checked={sponsored}
        aria-labelledby={`${id}-label`}
        aria-describedby={`${id}-value`}
        onClick={() => {
          const nextMode = sponsored ? 'eth' : 'sponsored'
          const saved = writeGasPaymentPreference(scope, nextMode)
          setSaveFailed(!saved)
          if (saved) trackPerpsButtonClicked('trading_account_gas_sponsorship', { account_mode: 'kernel', gas_payment_mode: nextMode })
        }}
        className={`relative flex min-h-11 shrink-0 items-center px-1 focus-visible:outline focus-visible:outline-2 focus-visible:outline-offset-2 focus-visible:outline-brand-orange ${sponsored ? 'text-brand-orange' : 'text-content-secondary'}`}
      >
        <span aria-hidden="true" className="block h-6 w-11 border border-current" />
        <span aria-hidden="true" className={`absolute left-2 h-4 w-4 bg-current transition-transform motion-reduce:transition-none ${sponsored ? 'translate-x-5' : ''}`} />
      </button>
    </div>
  )
}

function KernelOperationHistoryItem({ attempt, manifest, runtime }: {
  attempt: KernelOperationAttempt
  manifest: ReturnType<typeof usePerpsIdentity>['manifest']
  runtime?: KernelPerpsAaSmartAccountRuntime['kernel']
}) {
  const { prepared, receipt, observedReceipt } = attempt
  const pending = isKernelAttemptPending(attempt)
  const sponsored = prepared.mode === 'sponsored'
  const cancelled = attempt.phase === 'cancelled'
  const walletPaid = prepared.transport === 'wallet'
  const activeObservedReceipt = pending ? observedReceipt : undefined
  const visibleReceipt = receipt ?? (runtime?.readBundledInclusion ? activeObservedReceipt : undefined)
  const transactionHash = attempt.outerReceipt?.transactionHash ?? (receipt ?? activeObservedReceipt)?.receipt.transactionHash ?? attempt.walletSubmission?.transactionHash
  const actualGasCost = attempt.outerReceipt
    ? attempt.outerReceipt.gasUsed * attempt.outerReceipt.effectiveGasPrice
    : visibleReceipt?.actualGasCost
  const status = visibleReceipt && !cancelled
    ? visibleReceipt.success ? 'Confirmed onchain' : 'Failed onchain'
    : activeObservedReceipt
    ? activeObservedReceipt.success ? 'Included, awaiting confirmation' : 'Execution reverted, awaiting confirmation'
    : {
    signed: 'Awaiting submission',
    sending: 'Checking submission status',
    submitted: 'Pending onchain',
    included: receipt?.success === false ? 'Failed onchain' : 'Confirmed onchain',
    nonce_consumed: 'Another transaction used this nonce',
    sponsorship_expired: 'Sponsorship expired',
    cancelled: 'Cancelled onchain',
    discarded: 'Discarded before submission',
    wallet_failed: 'Wallet transaction failed onchain',
    wallet_replaced: 'Replaced in Owner Wallet',
  }[attempt.phase]
  const orderCommitted = visibleReceipt?.success && !cancelled &&
    (attempt.action === 'place-order' || attempt.action === 'place-protected-order' || attempt.action === 'cancel-protection-and-close')
  const revertedReceipt = !cancelled
    ? (visibleReceipt?.success === false ? visibleReceipt : activeObservedReceipt?.success === false ? activeObservedReceipt : undefined)
    : undefined
  const revertAction = attempt.action === 'deposit' ? 'deposit'
    : attempt.action === 'withdraw' || attempt.action === 'withdraw-to-owner' ? 'withdraw'
    : attempt.action === 'add-margin' ? 'addPositionMargin'
    : attempt.action === 'settle-claim' ? 'settleClaim'
    : attempt.action === 'create-protection' || attempt.action === 'replace-protection' || attempt.action === 'cancel-protection' || attempt.action === 'amend-protection-close-limits' ? 'protection'
    : 'commit'
  const preparedOperation = prepared.operation as { callGasLimit?: bigint } | undefined
  const revertExplanation = revertedReceipt
    ? getUserOpRevertMessage(
        extractUserOpRevert(revertedReceipt, { callGasLimit: preparedOperation?.callGasLimit }),
        revertAction,
      )
    : undefined
  const book = manifest?.orderLifecycleBook
  const clientOrderId = attempt.orderRequestV3?.clientOrderId
  const registered = orderCommitted && book && clientOrderId && runtime?.readBundledInclusion
    ? parseEventLogs({ abi: PERPS_ORDER_LIFECYCLE_BOOK_ABI, eventName: 'IntentRegistered', logs: visibleReceipt.logs })
      .filter(log => isAddressEqual(log.address, book) && isAddressEqual(log.args.account, attempt.scope.sender)
        && log.args.clientOrderId.toLowerCase() === clientOrderId.toLowerCase()) : []

  return (
    <article className="space-y-3 border border-brand-border/30 bg-app-bg/30 p-4">
      <div className="flex flex-wrap items-baseline gap-x-3 gap-y-1">
        <h3 className="font-semibold text-content-primary">{sponsoredOperationActionLabel(attempt.action)}</h3>
        <time dateTime={new Date(attempt.createdAt).toISOString()} className="text-xs text-content-secondary">
          {formatOperationTime(attempt.createdAt)}
        </time>
      </div>
      <div className="flex flex-wrap items-center gap-x-3 gap-y-1">
        <Badge variant={attempt.phase === 'wallet_failed' || (visibleReceipt?.success === false && !cancelled) ? 'danger' : visibleReceipt ? 'success' : 'default'}>{status}</Badge>
        <span className="text-xs text-content-secondary">{sponsored ? 'Sponsored by Plether' : walletPaid ? 'Pay from wallet' : 'Pay with ETH'}</span>
      </div>
      {revertExplanation && (
        <p className="text-xs leading-5 text-content-secondary">{revertExplanation}</p>
      )}
      {actualGasCost !== undefined && (
        <dl className="flex flex-wrap items-baseline gap-x-2 text-xs text-content-secondary">
          <dt>{cancelled ? 'Cancellation gas paid by Trading Account' : sponsored ? 'Network gas paid by Plether' : walletPaid ? 'Network gas paid by Owner Wallet' : 'Network gas paid by Trading Account'}</dt>
          <dd className="font-semibold text-content-primary">{formatEther(actualGasCost)} ETH</dd>
        </dl>
      )}
      {orderCommitted && transactionHash && (
        <RecoveredOrderStatus accountAddress={attempt.scope.sender} transactionHash={transactionHash} clientOrderId={clientOrderId}
          liveOrderId={registered.length === 1 ? registered[0].args.orderId : undefined} />
      )}
      {pending && !receipt && (
        <KernelAttemptRecoveryControls
          attempt={attempt}
          quoteCancellation={runtime?.quoteCancellation}
          signPrepared={runtime?.signPrepared}
          isObservationReorged={runtime?.isObservationReorged}
          readWalletOutcome={runtime?.readWalletOutcome}
          readBundledInclusion={runtime?.readBundledInclusion}
        />
      )}
      <details className="border-t border-brand-border/20 pt-3">
        <summary className="cursor-pointer text-xs font-semibold text-content-secondary">Technical details</summary>
        <div className="mt-3 space-y-2">
          <HashActions hash={prepared.userOperationHash} label="UserOperation" explorerUrl={getInsightsSponsoredOperationUrl(prepared.userOperationHash)} />
          {transactionHash && (
            <HashActions hash={transactionHash} label={cancelled ? 'Cancellation transaction' : 'Transaction'} explorerUrl={getInsightsTxUrl(transactionHash)} />
          )}
        </div>
      </details>
    </article>
  )
}

export function SponsoredOperationHistoryButton() {
  const identity = usePerpsIdentity()
  const runtime = usePerpsAaRuntime()
  const kernelRuntime = identity.status === 'ready' && runtime &&
    runtime.chainId === identity.chainId &&
    runtime.ownerAddress.toLowerCase() === identity.ownerAddress?.toLowerCase() &&
    runtime.smartAccount.accountAddress.toLowerCase() === identity.accountAddress?.toLowerCase()
    ? runtime : undefined
  const gasPayment = kernelRuntime?.gasPayment
  const preferenceScope = identity.kernelGasPreferenceScope ?? gasPayment?.scope
  const kernelActivity = useKernelAttempts(kernelRuntime?.kernel.scope)
  const activityRequest = usePerpsUiStore(state => state.activityRequest)
  const activityDismissal = usePerpsUiStore(state => state.activityDismissal)
  const [locallyOpenedActivity, setLocallyOpenedActivity] = useState<{
    identityKey: string
    dismissal: number
  } | null>(null)
  const [acknowledgedAttention, setAcknowledgedAttention] = useState<{
    identityKey: string
    keys: string[]
  }>({ identityKey: '', keys: [] })
  const closeActivity = () => {
    setLocallyOpenedActivity(null)
    if (activityRequest) usePerpsUiStore.getState().clearActivityRequest(activityRequest.id)
  }
  const identityKey = preferenceScope?.ownerAddress !== undefined
    ? `${preferenceScope.chainId.toString()}:${preferenceScope.deployment}:${preferenceScope.ownerAddress.toLowerCase()}`
    : identity.accountAddress && identity.chainId !== undefined
      ? `${identity.chainId.toString()}:${identity.accountAddress.toLowerCase()}`
      : null
  const accountAddress = identity.accountAddress?.toLowerCase()
  const ownerAddress = identity.ownerAddress?.toLowerCase()
  const requestedIdentityMatches = activityRequest !== null &&
    activityRequest.ownerAddress.toLowerCase() === ownerAddress && (
      (activityRequest.chainId === identity.chainId && activityRequest.accountAddress.toLowerCase() === accountAddress) ||
      (activityRequest.operationId === undefined && activityRequest.chainId === preferenceScope?.chainId &&
        activityRequest.accountAddress.toLowerCase() === preferenceScope.sender?.toLowerCase())
    )
  const openedActivity = requestedIdentityMatches && identityKey
    ? { identityKey }
    : locallyOpenedActivity?.dismissal === activityDismissal ? locallyOpenedActivity : null

  useEffect(() => {
    if (!activityRequest) return
    if (!requestedIdentityMatches) {
      usePerpsUiStore.getState().clearActivityRequest(activityRequest.id)
    }
  }, [activityRequest, requestedIdentityMatches])

  const gasPreference = useGasPaymentPreference(preferenceScope)
  const awaitingKernelInclusion = (attempt: KernelOperationAttempt) => isKernelAttemptPending(attempt) && (
    !(kernelRuntime?.kernel.readBundledInclusion && attempt.observedReceipt) ||
    kernelAttemptBlocksFollowUp(attempt, { mode: gasPreference.mode })
  )
  const kernelPending = kernelActivity.attempts.filter(awaitingKernelInclusion)
  const kernelAttention = kernelPending.filter(kernelAttemptNeedsAttention)
  const kernelInProgress = kernelPending.filter(attempt => !kernelAttemptNeedsAttention(attempt))
  const kernelRecent = kernelActivity.attempts.filter(attempt => !awaitingKernelInclusion(attempt))
  const acknowledgedKeys = new Set(
    acknowledgedAttention.identityKey === identityKey ? acknowledgedAttention.keys : []
  )
  const unreviewedAttentionAttempts = kernelAttention.filter(
    attempt => !acknowledgedKeys.has(kernelAttemptAttentionKey(attempt))
  )

  const [confirmationFeedback, setConfirmationFeedback] = useState<{
    identityKey: string
    operationHash: string
    phase: 'visible' | 'exiting'
    sequence: number
  } | null>(null)
  const confirmationTimeoutRef = useRef<number | null>(null)
  const confirmationExitTimeoutRef = useRef<number | null>(null)
  const confirmationSequenceRef = useRef(0)
  const previousAttemptStatesRef = useRef<{
    identityKey: string | null
    states: Map<string, boolean>
  }>({ identityKey: null, states: new Map() })

  useEffect(() => {
    if (identityKey === null) return
    const previous = previousAttemptStatesRef.current
    const nextStates = new Map(
      kernelActivity.attempts.map(attempt => [
        attempt.prepared.userOperationHash,
        isKernelAttemptConfirmedSuccess(attempt),
      ])
    )
    if (previous.identityKey === identityKey) {
      const newlyConfirmed = kernelActivity.attempts.find(attempt =>
        isKernelAttemptConfirmedSuccess(attempt) &&
        previous.states.get(attempt.prepared.userOperationHash) === false
      )
      if (newlyConfirmed) {
        if (confirmationTimeoutRef.current !== null) {
          window.clearTimeout(confirmationTimeoutRef.current)
        }
        if (confirmationExitTimeoutRef.current !== null) {
          window.clearTimeout(confirmationExitTimeoutRef.current)
        }
        confirmationSequenceRef.current += 1
        const sequence = confirmationSequenceRef.current
        const feedback = {
          identityKey,
          operationHash: newlyConfirmed.prepared.userOperationHash,
          phase: 'visible' as const,
          sequence,
        }
        queueMicrotask(() => {
          if (confirmationSequenceRef.current === sequence) {
            setConfirmationFeedback(feedback)
          }
        })
        confirmationTimeoutRef.current = window.setTimeout(() => {
          if (confirmationSequenceRef.current !== sequence) return
          setConfirmationFeedback(current =>
            current?.identityKey === feedback.identityKey &&
            current.operationHash === feedback.operationHash &&
            current.sequence === sequence
              ? { ...current, phase: 'exiting' }
              : current
          )
          confirmationTimeoutRef.current = null
          confirmationExitTimeoutRef.current = window.setTimeout(() => {
            if (confirmationSequenceRef.current !== sequence) return
            setConfirmationFeedback(current =>
              current?.identityKey === feedback.identityKey &&
              current.operationHash === feedback.operationHash &&
              current.sequence === sequence
                ? null
                : current
            )
            confirmationExitTimeoutRef.current = null
          }, SUCCESS_EXIT_ANIMATION_MS)
        }, SUCCESS_FEEDBACK_DURATION_MS)
      }
    }
    previousAttemptStatesRef.current = { identityKey, states: nextStates }
  }, [identityKey, kernelActivity.attempts])

  useEffect(() => {
    return () => {
      if (confirmationTimeoutRef.current !== null) {
        window.clearTimeout(confirmationTimeoutRef.current)
        confirmationTimeoutRef.current = null
      }
      if (confirmationExitTimeoutRef.current !== null) {
        window.clearTimeout(confirmationExitTimeoutRef.current)
        confirmationExitTimeoutRef.current = null
      }
    }
  }, [])

  const activeConfirmationFeedback =
    confirmationFeedback?.identityKey === identityKey
      ? confirmationFeedback
      : null
  const showConfirmationFeedback = activeConfirmationFeedback !== null
  const isConfirmationFeedbackVisible =
    activeConfirmationFeedback?.phase === 'visible'
  const isConfirmationFeedbackExiting =
    activeConfirmationFeedback?.phase === 'exiting'
  const unreviewedAttentionCount = unreviewedAttentionAttempts.length
  const inProgressCount = kernelPending.length
  const buttonTone = isConfirmationFeedbackVisible
    ? 'border-positive text-positive hover:bg-positive/15'
    : unreviewedAttentionCount > 0
      ? 'border-brand-orange text-brand-orange hover:bg-brand-orange/15'
      : inProgressCount > 0
        ? 'border-[#FFAB96] text-[#FFAB96] hover:bg-[#FFAB96]/15'
        : 'border-brand-border/50 text-content-secondary hover:border-[#FFAB96] hover:text-[#FFAB96]'
  const buttonIcon = unreviewedAttentionCount > 0
    ? 'warning'
    : inProgressCount > 0
      ? 'progress_activity'
      : 'history'
  const buttonTitle = showConfirmationFeedback
    ? 'Transaction confirmed'
    : unreviewedAttentionCount > 0
      ? `${actionCountLabel(unreviewedAttentionCount)} ${unreviewedAttentionCount === 1 ? 'needs' : 'need'} attention`
      : inProgressCount > 0
        ? `${actionCountLabel(inProgressCount)} in progress`
        : 'Trading Account activity'
  const buttonStatusLabel = [
    unreviewedAttentionCount > 0
      ? `${actionCountLabel(unreviewedAttentionCount)} ${unreviewedAttentionCount === 1 ? 'needs' : 'need'} attention`
      : null,
    inProgressCount > 0
      ? `${actionCountLabel(inProgressCount)} in progress`
      : null,
  ].filter(Boolean).join('; ')
  const openActivityLabel = buttonStatusLabel
    ? `Open Trading Account activity. ${buttonStatusLabel}.`
    : 'Open Trading Account activity.'
  const buttonLabel = showConfirmationFeedback
    ? `Transaction confirmed. ${openActivityLabel}`
    : openActivityLabel
  const statusSummary = kernelAttention.length > 0
    ? {
        title: `${actionCountLabel(kernelAttention.length)} ${kernelAttention.length === 1 ? 'needs' : 'need'} attention`,
        description: [
          `Review the highlighted ${kernelAttention.length === 1 ? 'action' : 'actions'} before retrying.`,
          kernelInProgress.length > 0
            ? `${actionCountLabel(kernelInProgress.length)} still in progress.`
            : null,
        ].filter(Boolean).join(' '),
        tone: 'border-brand-orange/40 bg-brand-orange/10',
      }
    : inProgressCount > 0
      ? {
          title: `${actionCountLabel(inProgressCount)} in progress`,
          description: 'Plether is waiting for wallet approval, sponsorship, submission, or onchain confirmation.',
          tone: 'border-[#FFAB96]/40 bg-[#FFAB96]/10',
        }
      : null

  if (identityKey === null || (!preferenceScope && identity.status !== 'ready')) {
    return null
  }

  return (
    <>
      <button
        type="button"
        aria-label={buttonLabel}
        title={buttonTitle}
        className={`relative inline-flex h-11 w-11 shrink-0 items-center justify-center overflow-visible rounded-full border transition-colors duration-200 motion-reduce:transition-none ${buttonTone}`}
        onClick={() => {
          if (kernelAttention.length > 0) {
            setAcknowledgedAttention({
              identityKey,
              keys: kernelAttention.map(kernelAttemptAttentionKey),
            })
          }
          setLocallyOpenedActivity({
            dismissal: activityDismissal,
            identityKey,
          })
        }}
      >
        <span
          aria-hidden="true"
          className={`sponsored-activity-base-icon material-symbols-outlined relative z-10 !text-[20px] !leading-none ${buttonIcon === 'progress_activity' && !showConfirmationFeedback ? 'animate-spin motion-reduce:animate-none' : ''} ${isConfirmationFeedbackVisible ? 'sponsored-activity-base-icon-suppressed' : ''} ${isConfirmationFeedbackExiting ? 'sponsored-activity-base-icon-return' : ''}`}
        >
          {buttonIcon}
        </span>
        {showConfirmationFeedback ? (
          <span
            key={activeConfirmationFeedback.sequence}
            aria-hidden="true"
            className="pointer-events-none absolute inset-0 z-20 flex items-center justify-center"
          >
            <svg
              data-testid="sponsored-operation-success-icon"
              viewBox="0 0 20 20"
              fill="none"
              className={`h-5 w-5 overflow-visible ${isConfirmationFeedbackExiting ? 'sponsored-activity-success-icon-exit' : 'sponsored-activity-success-icon-enter'}`}
            >
              <path
                className="sponsored-activity-success-check-path"
                d="M4.5 10.25 8 13.75 15.5 6.25"
                stroke="currentColor"
                strokeWidth="2.25"
                strokeLinecap="round"
                strokeLinejoin="round"
              />
            </svg>
          </span>
        ) : null}
        {isConfirmationFeedbackVisible ? (
          <span
            key={`success-ring-${activeConfirmationFeedback.sequence.toString()}`}
            aria-hidden="true"
            className="sponsored-activity-success-ring"
          />
        ) : null}
      </button>

      <Modal
        isOpen={openedActivity?.identityKey === identityKey}
        onClose={closeActivity}
        title="Trading Account activity"
        size="xl"
        analyticsId="sponsored_operation_history"
      >
        <div className="space-y-5">
          {preferenceScope && <GasSponsorshipSetting scope={preferenceScope} readiness={gasPayment?.readiness ?? { sponsored: false, eth: false }}
            paysEthFromWallet={gasPayment?.paysEthFromWallet} />}
          {kernelRuntime && identity.manifest &&
            <KernelEthFunding key={identityKey} runtime={kernelRuntime} manifest={identity.manifest} />}
          {identity.manifest && <TradingStatus />}
          {kernelActivity.error && <p role="status" className="text-sm text-warning">{kernelActivity.error}</p>}
          {statusSummary ? (
            <div className={`border p-4 ${statusSummary.tone}`} aria-live="polite">
              <div className="font-semibold text-content-primary">
                {statusSummary.title}
              </div>
              <p className="mt-1 text-sm leading-5 text-content-secondary">
                {statusSummary.description}
              </p>
            </div>
          ) : null}

          {kernelAttention.length > 0 ? (
            <section className="space-y-3" aria-labelledby="sponsored-activity-attention">
              <h3 id="sponsored-activity-attention" className="text-sm font-semibold uppercase tracking-wide text-brand-orange">
                Needs attention
              </h3>
              {kernelAttention.map(attempt => (
                <KernelOperationHistoryItem key={attempt.prepared.userOperationHash} attempt={attempt} manifest={identity.manifest} runtime={kernelRuntime?.kernel} />
              ))}
            </section>
          ) : null}

          {kernelInProgress.length > 0 ? (
            <section className="space-y-3" aria-labelledby="sponsored-activity-progress">
              <h3 id="sponsored-activity-progress" className="text-sm font-semibold uppercase tracking-wide text-[#FFAB96]">
                In progress
              </h3>
              {kernelInProgress.map(attempt => (
                <KernelOperationHistoryItem key={attempt.prepared.userOperationHash} attempt={attempt} manifest={identity.manifest} runtime={kernelRuntime?.kernel} />
              ))}
            </section>
          ) : null}

          {kernelRecent.length > 0 ? (
            <section className="space-y-3" aria-labelledby="sponsored-activity-recent">
              <h3 id="sponsored-activity-recent" className="text-sm font-semibold uppercase tracking-wide text-content-secondary">
                Recent activity
              </h3>
              {kernelRecent.map(attempt => (
                <KernelOperationHistoryItem key={attempt.prepared.userOperationHash} attempt={attempt} manifest={identity.manifest} runtime={kernelRuntime?.kernel} />
              ))}
            </section>
          ) : null}

          {kernelActivity.attempts.length === 0 && !kernelActivity.error ? (
            <div className="border border-dashed border-brand-border/40 p-8 text-center text-sm text-content-secondary">
              {preferenceScope && !kernelRuntime
                ? 'Trading Account history is temporarily unavailable.'
                : 'No Trading Account activity saved on this device.'}
            </div>
          ) : null}

          <details className="border border-brand-border/30 bg-app-bg/30 p-4">
            <summary className="cursor-pointer text-sm font-semibold text-content-primary">
              Account details
            </summary>
            <div className="mt-4 space-y-3 border-t border-brand-border/20 pt-4">
              {identity.ownerAddress ? (
                <AddressRow
                  address={identity.ownerAddress}
                  explorerUrl={getInsightsWalletUrl(identity.ownerAddress)}
                  label="Owner Wallet"
                />
              ) : null}
              {identity.accountAddress ? (
                <AddressRow
                  address={identity.accountAddress}
                  explorerUrl={getInsightsTradingAccountUrl(identity.accountAddress)}
                  label="Trading Account"
                />
              ) : null}
            </div>
          </details>

          <p className="text-xs leading-5 text-content-secondary">
            This activity is saved on this device. Completed and unsuccessful actions are retained for up to 24 hours and may not appear on another device.
          </p>
        </div>
      </Modal>
    </>
  )
}
