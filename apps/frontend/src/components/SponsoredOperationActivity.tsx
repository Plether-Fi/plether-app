import { useEffect, useId, useMemo, useRef, useState } from 'react'
import { formatEther, isAddressEqual, parseEventLogs } from 'viem'
import { trackPerpsButtonClicked } from '../analytics/perps'
import { PERPS_ORDER_LIFECYCLE_BOOK_ABI } from '../contracts/abis'
import { usePerpsIdentity } from '../perps-aa'
import {
  useGasPaymentPreference,
  writeGasPaymentPreference,
  type GasPaymentPreferenceScope,
} from '../perps-aa/gasPaymentPreference'
import { KernelAttemptRecoveryControls } from '../perps-aa/KernelAttemptRecoveryControls'
import {
  isKernelAttemptPending,
  kernelAttemptBlocksFollowUp,
  type KernelOperationAttempt,
} from '../perps-aa/kernelOperationJournal'
import {
  usePerpsAaRuntime,
  type KernelPerpsAaSmartAccountRuntime,
} from '../perps-aa/runtimeContext'
import { useKernelAttempts } from '../perps-aa/useKernelAttempts'
import { extractUserOpRevert } from '../perps-aa/userOpRevert'
import { usePerpsUiStore } from '../stores/perpsUiStore'
import {
  getInsightsProtocolContractUrl,
  getInsightsSponsoredOperationUrl,
  getInsightsSponsoredUrl,
  getInsightsTradingAccountUrl,
  getInsightsTxUrl,
  getInsightsWalletUrl,
} from '../utils/insights'
import { getUserOpRevertMessage } from '../utils/perpsErrors'
import { sponsoredOperationActionLabel } from '../utils/sponsoredOperation'
import { KernelEthFunding } from './KernelEthFunding'
import { RecoveredOrderStatus } from './RecoveredOrderStatus'
import { TradingStatus } from './TradingStatus'
import { CopyButton, InsightsLinkButton, Modal } from './ui'

const SUCCESS_FEEDBACK_DURATION_MS = 5_000
const SUCCESS_EXIT_ANIMATION_MS = 240

type RecentActivityFilter = 'all' | 'confirmed' | 'failed' | 'other'
type StatusTone = 'success' | 'danger' | 'warning' | 'neutral'

function abbreviatedHash(hash: string): string {
  return `${hash.slice(0, 10)}…${hash.slice(-8)}`
}

function formatOperationTime(timestamp: number): string {
  return new Date(timestamp).toLocaleString('en-US', {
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

function isKernelAttemptFailed(attempt: KernelOperationAttempt): boolean {
  if (attempt.phase === 'cancelled') return false
  if (attempt.phase === 'wallet_failed') return true
  if (attempt.receipt?.success === false) return true
  if (isKernelAttemptPending(attempt) && attempt.observedReceipt?.success === false) return true
  return false
}

function matchesRecentFilter(
  attempt: KernelOperationAttempt,
  filter: RecentActivityFilter,
): boolean {
  if (filter === 'all') return true
  if (filter === 'confirmed') return isKernelAttemptConfirmedSuccess(attempt)
  if (filter === 'failed') return isKernelAttemptFailed(attempt)
  return !isKernelAttemptConfirmedSuccess(attempt) && !isKernelAttemptFailed(attempt)
}

function SponsorshipOffIcon({ className }: { className?: string }) {
  const maskId = useId()
  return (
    <svg
      data-testid="sponsored-operation-sponsorship-off-icon"
      aria-hidden="true"
      viewBox="0 0 24 24"
      fill="none"
      stroke="currentColor"
      strokeWidth="1.9"
      strokeLinecap="round"
      strokeLinejoin="round"
      className={className}
    >
      <defs>
        <mask id={maskId}>
          <rect width="24" height="24" fill="white" />
          <line x1="3.5" y1="3.5" x2="20.5" y2="20.5" stroke="black" strokeWidth="4.2" />
        </mask>
      </defs>
      <g mask={`url(#${maskId})`}>
        <path d="M12 2.5v19" />
        <path d="M16 8.25C16 6.18 14.21 4.5 12 4.5C9.79 4.5 8 6.18 8 8.25C8 10.32 9.79 11.35 12 12C14.21 12.65 16 13.68 16 15.75C16 17.82 14.21 19.5 12 19.5C9.79 19.5 8 17.82 8 15.75" />
      </g>
      <line x1="3.5" y1="3.5" x2="20.5" y2="20.5" />
    </svg>
  )
}

function StatusTag({ tone, label }: { tone: StatusTone; label: string }) {
  const styles: Record<StatusTone, { container: string; dot: string }> = {
    success: {
      container: 'border-positive/35 bg-positive/10 text-positive',
      dot: 'bg-positive',
    },
    danger: {
      container: 'border-brand-orange/45 bg-brand-orange/15 text-brand-peach',
      dot: 'bg-brand-orange',
    },
    warning: {
      container: 'border-warning/40 bg-warning-bg text-warning',
      dot: 'bg-warning',
    },
    neutral: {
      container: 'border-brand-border/30 bg-surface-panel text-content-secondary',
      dot: 'bg-content-secondary',
    },
  }
  const style = styles[tone]
  return (
    <span
      className={`inline-flex items-center gap-1.5 border px-2 py-0.5 text-[11px] font-semibold leading-4 ${style.container}`}
    >
      <span className={`h-1.5 w-1.5 shrink-0 rounded-full ${style.dot}`} aria-hidden="true" />
      <span>{label}</span>
    </span>
  )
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
    <div className="flex min-w-0 flex-col gap-1.5 text-xs sm:flex-row sm:items-center sm:justify-between sm:gap-3">
      <span className="text-content-secondary">{label}</span>
      <span className="flex min-w-0 flex-wrap items-center gap-1.5 sm:justify-end">
        <span className="font-mono text-content-primary" title={hash}>
          {abbreviatedHash(hash)}
        </span>
        <CopyButton value={hash} ariaLabel={`Copy ${label} hash`} size="xs" />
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
  ariaLabel,
  label,
}: {
  address: string
  explorerUrl?: string
  ariaLabel?: string
  label: string
}) {
  return (
    <div className="flex min-w-0 flex-col gap-1.5 text-xs sm:flex-row sm:items-center sm:justify-between sm:gap-3 sm:text-sm">
      <span className="text-content-secondary">{label}</span>
      <span className="flex min-w-0 flex-wrap items-center gap-1.5 sm:justify-end">
        <span className="font-mono text-xs text-content-primary" title={address}>
          {abbreviatedHash(address)}
        </span>
        <CopyButton value={address} ariaLabel={`Copy ${label} address`} size="xs" />
        {explorerUrl ? (
          <InsightsLinkButton
            href={explorerUrl}
            size="xs"
            ariaLabel={ariaLabel ?? `View ${label} on Plether Insights`}
          />
        ) : null}
      </span>
    </div>
  )
}

function GasSponsorshipSetting({
  scope,
  readiness,
  paysEthFromWallet,
}: {
  scope: GasPaymentPreferenceScope
  readiness: { sponsored: boolean; eth: boolean }
  paysEthFromWallet?: boolean
}) {
  const { mode } = useGasPaymentPreference(scope)
  const [saveFailed, setSaveFailed] = useState(false)
  const id = useId()
  const sponsored = mode === 'sponsored'
  const isAvailable = readiness[mode]

  return (
    <div className="flex flex-col justify-between space-y-3 border border-brand-border/25 bg-app-bg p-4">
      <div className="space-y-3">
        <div className="flex items-start justify-between gap-4">
          <div className="min-w-0">
            <p className="text-[11px] font-semibold uppercase tracking-[0.12em] text-brand-peach">
              Gas mode
            </p>
            <p id={`${id}-label`} className="mt-0.5 text-sm font-semibold text-content-primary">
              Gas sponsorship
            </p>
            <p
              id={`${id}-value`}
              className="mt-1 text-xs font-medium text-content-secondary"
              aria-live="polite"
            >
              {sponsored
                ? 'Sponsored by Plether'
                : paysEthFromWallet
                  ? 'Pay from wallet'
                  : 'Pay with ETH'}
            </p>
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
              if (saved) {
                trackPerpsButtonClicked('trading_account_gas_sponsorship', {
                  account_mode: 'kernel',
                  gas_payment_mode: nextMode,
                })
              }
            }}
            className="inline-flex min-h-11 shrink-0 items-center gap-2.5 focus-visible:outline focus-visible:outline-2 focus-visible:outline-offset-2 focus-visible:outline-brand-orange"
          >
            <span
              className={`min-w-[1.5rem] text-right text-xs font-semibold ${
                sponsored ? 'text-brand-orange' : 'text-content-secondary'
              }`}
            >
              {sponsored ? 'On' : 'Off'}
            </span>
            <span
              aria-hidden="true"
              className={`relative flex h-6 w-11 items-center border transition-colors ${
                sponsored
                  ? 'border-brand-orange bg-brand-orange/20 text-brand-orange'
                  : 'border-brand-border/45 bg-surface-panel text-content-secondary'
              }`}
            >
              <span
                className={`block h-4 w-4 bg-current transition-transform motion-reduce:transition-none ${
                  sponsored ? 'translate-x-[23px]' : 'translate-x-[3px]'
                }`}
              />
            </span>
          </button>
        </div>

        <p className="text-xs leading-5 text-content-secondary">Applies to future transactions.</p>

        {!isAvailable && (
          <p className="border border-warning/35 bg-warning-bg px-3 py-2 text-xs text-warning">
            {sponsored
              ? 'Sponsorship is currently unavailable.'
              : 'ETH payments are currently unavailable.'}
          </p>
        )}
        {saveFailed && (
          <p role="alert" className="border border-warning/35 bg-warning-bg px-3 py-2 text-xs text-warning">
            This device could not save your gas preference.
          </p>
        )}
      </div>

      <div className="flex flex-wrap items-center justify-between gap-2 border-t border-brand-border/15 pt-2.5">
        <StatusTag
          tone={isAvailable ? 'success' : 'warning'}
          label={isAvailable ? 'Available' : 'Unavailable'}
        />
        <InsightsLinkButton
          href={getInsightsSponsoredUrl()}
          size="xs"
          ariaLabel="Open Sponsored AA and Paymaster health on Plether Insights"
        />
      </div>
    </div>
  )
}

function KernelOperationHistoryItem({
  attempt,
  manifest,
  runtime,
}: {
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
  const transactionHash =
    attempt.outerReceipt?.transactionHash ??
    (receipt ?? activeObservedReceipt)?.receipt.transactionHash ??
    attempt.walletSubmission?.transactionHash
  const actualGasCost = attempt.outerReceipt
    ? attempt.outerReceipt.gasUsed * attempt.outerReceipt.effectiveGasPrice
    : visibleReceipt?.actualGasCost
  const status =
    visibleReceipt && !cancelled
      ? visibleReceipt.success
        ? 'Confirmed onchain'
        : 'Failed onchain'
      : activeObservedReceipt
        ? activeObservedReceipt.success
          ? 'Included, awaiting confirmation'
          : 'Execution reverted, awaiting confirmation'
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

  const isFailure =
    attempt.phase === 'wallet_failed' ||
    (visibleReceipt?.success === false && !cancelled) ||
    (activeObservedReceipt?.success === false && !cancelled)
  const isSuccess =
    !isFailure &&
    !cancelled &&
    ((visibleReceipt?.success === true) || activeObservedReceipt?.success === true)
  const statusTone: StatusTone = isFailure
    ? 'danger'
    : isSuccess
      ? 'success'
      : pending
        ? 'warning'
        : 'neutral'
  const cardBorderTone =
    statusTone === 'danger'
      ? 'border-l-brand-orange'
      : statusTone === 'success'
        ? 'border-l-positive'
        : statusTone === 'warning'
          ? 'border-l-warning'
          : 'border-l-brand-border/45'

  const orderCommitted =
    visibleReceipt?.success &&
    !cancelled &&
    (attempt.action === 'place-order' ||
      attempt.action === 'place-protected-order' ||
      attempt.action === 'cancel-protection-and-close')
  const revertedReceipt = !cancelled
    ? visibleReceipt?.success === false
      ? visibleReceipt
      : activeObservedReceipt?.success === false
        ? activeObservedReceipt
        : undefined
    : undefined
  const revertAction =
    attempt.action === 'deposit'
      ? 'deposit'
      : attempt.action === 'withdraw' || attempt.action === 'withdraw-to-owner'
        ? 'withdraw'
        : attempt.action === 'add-margin'
          ? 'addPositionMargin'
          : attempt.action === 'settle-claim'
            ? 'settleClaim'
            : attempt.action === 'create-protection' ||
                attempt.action === 'replace-protection' ||
                attempt.action === 'cancel-protection' ||
                attempt.action === 'amend-protection-close-limits'
              ? 'protection'
              : 'commit'
  const preparedOperation = prepared.operation as { callGasLimit?: bigint; nonce?: bigint } | undefined
  const revertExplanation = revertedReceipt
    ? getUserOpRevertMessage(
        extractUserOpRevert(revertedReceipt, { callGasLimit: preparedOperation?.callGasLimit }),
        revertAction,
      )
    : undefined
  const book = manifest?.orderLifecycleBook
  const clientOrderId = attempt.orderRequestV3?.clientOrderId
  const visibleReceiptLogs = visibleReceipt?.logs
  const hasBundledInclusionReader = Boolean(runtime?.readBundledInclusion)
  const registered = useMemo(
    () =>
      orderCommitted && book && clientOrderId && hasBundledInclusionReader && visibleReceiptLogs
        ? parseEventLogs({
            abi: PERPS_ORDER_LIFECYCLE_BOOK_ABI,
            eventName: 'IntentRegistered',
            logs: visibleReceiptLogs,
          }).filter(
            log =>
              isAddressEqual(log.address, book) &&
              isAddressEqual(log.args.account, attempt.scope.sender) &&
              log.args.clientOrderId.toLowerCase() === clientOrderId.toLowerCase(),
          )
        : [],
    [attempt.scope.sender, book, clientOrderId, hasBundledInclusionReader, orderCommitted, visibleReceiptLogs],
  )

  const isFinalizedSponsored = sponsored && attempt.phase === 'included' && !cancelled
  const userOpInsightsUrl = isFinalizedSponsored
    ? getInsightsSponsoredOperationUrl(prepared.userOperationHash)
    : getInsightsTradingAccountUrl(attempt.scope.sender, { op: prepared.userOperationHash })

  return (
    <article
      className={`space-y-3 border border-brand-border/25 border-l-2 bg-app-bg p-4 ${cardBorderTone}`}
    >
      <div className="flex flex-wrap items-start justify-between gap-2">
        <div className="min-w-0 space-y-1.5">
          <div className="flex flex-wrap items-baseline gap-x-2.5 gap-y-1">
            <h3 className="text-sm font-semibold text-content-primary">
              {sponsoredOperationActionLabel(attempt.action)}
            </h3>
            <time
              dateTime={new Date(attempt.createdAt).toISOString()}
              className="font-mono text-[11px] tabular-nums text-content-secondary"
            >
              {formatOperationTime(attempt.createdAt)}
            </time>
          </div>
          <div className="flex flex-wrap items-center gap-2">
            <StatusTag tone={statusTone} label={status} />
            <span className="border border-brand-border/25 bg-surface-panel/70 px-2 py-0.5 text-[11px] text-content-secondary">
              {sponsored ? 'Sponsored by Plether' : walletPaid ? 'Pay from wallet' : 'Pay with ETH'}
            </span>
            {preparedOperation?.nonce !== undefined ? (
              <span className="font-mono text-[11px] tabular-nums text-content-secondary">
                Nonce #{preparedOperation.nonce.toString()}
              </span>
            ) : null}
          </div>
        </div>

        {transactionHash ? (
          <InsightsLinkButton
            href={getInsightsTxUrl(transactionHash)}
            size="xs"
            ariaLabel={
              cancelled
                ? 'Open cancellation transaction on Plether Insights'
                : 'Open transaction on Plether Insights'
            }
          />
        ) : null}
      </div>

      {revertExplanation && (
        <p className="border border-brand-orange/35 bg-brand-orange/10 px-3 py-2 text-xs leading-5 text-brand-peach">
          {revertExplanation}
        </p>
      )}

      {actualGasCost !== undefined && (
        <dl className="flex flex-wrap items-baseline justify-between gap-x-3 gap-y-1 border-t border-brand-border/15 pt-2.5 text-xs text-content-secondary">
          <dt>
            {cancelled
              ? 'Cancellation gas paid by Trading Account'
              : sponsored
                ? 'Network gas paid by Plether'
                : walletPaid
                  ? 'Network gas paid by Owner Wallet'
                  : 'Network gas paid by Trading Account'}
          </dt>
          <dd className="font-mono font-semibold tabular-nums text-content-primary">
            {formatEther(actualGasCost)} ETH
          </dd>
        </dl>
      )}

      {orderCommitted && transactionHash && (
        <RecoveredOrderStatus
          accountAddress={attempt.scope.sender}
          transactionHash={transactionHash}
          clientOrderId={clientOrderId}
          liveOrderId={registered.length === 1 ? registered[0].args.orderId : undefined}
        />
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

      <details className="group border-t border-brand-border/15 pt-2.5">
        <summary className="flex cursor-pointer list-none items-center justify-between text-xs font-semibold text-content-secondary transition-colors hover:text-[#FFAB96] [&::-webkit-details-marker]:hidden">
          <span>Technical details</span>
          <span
            aria-hidden="true"
            className="text-[10px] leading-none text-[#FFAB96] transition-transform group-open:rotate-180"
          >
            ▼
          </span>
        </summary>
        <div className="mt-3 space-y-2 border-t border-brand-border/10 pt-2.5">
          <HashActions
            hash={prepared.userOperationHash}
            label="UserOperation"
            explorerUrl={userOpInsightsUrl}
          />
          {transactionHash && (
            <HashActions
              hash={transactionHash}
              label={cancelled ? 'Cancellation transaction' : 'Transaction'}
              explorerUrl={getInsightsTxUrl(transactionHash)}
            />
          )}
          {attempt.cancellation ? (
            <HashActions
              hash={attempt.cancellation.prepared.userOperationHash}
              label="Cancellation UserOp"
              explorerUrl={getInsightsTradingAccountUrl(attempt.scope.sender, {
                op: attempt.cancellation.prepared.userOperationHash,
              })}
            />
          ) : null}
        </div>
      </details>
    </article>
  )
}

export function SponsoredOperationHistoryButton() {
  const identity = usePerpsIdentity()
  const runtime = usePerpsAaRuntime()
  const kernelRuntime =
    identity.status === 'ready' &&
    runtime &&
    runtime.chainId === identity.chainId &&
    runtime.ownerAddress.toLowerCase() === identity.ownerAddress?.toLowerCase() &&
    runtime.smartAccount.accountAddress.toLowerCase() === identity.accountAddress?.toLowerCase()
      ? runtime
      : undefined
  const gasPayment = kernelRuntime?.gasPayment
  const preferenceScope = identity.kernelGasPreferenceScope ?? gasPayment?.scope
  const kernelActivity = useKernelAttempts(kernelRuntime?.kernel.scope)
  const activityRequest = usePerpsUiStore(state => state.activityRequest)
  const [locallyOpenedActivity, setLocallyOpenedActivity] = useState<{
    identityKey: string
  } | null>(null)
  const [acknowledgedAttention, setAcknowledgedAttention] = useState<{
    identityKey: string
    keys: string[]
  }>({ identityKey: '', keys: [] })
  const [recentFilter, setRecentFilter] = useState<RecentActivityFilter>('all')

  const closeActivity = () => {
    setLocallyOpenedActivity(null)
    if (activityRequest) usePerpsUiStore.getState().clearActivityRequest(activityRequest.id)
  }

  const identityKey =
    preferenceScope?.ownerAddress !== undefined
      ? `${preferenceScope.chainId.toString()}:${preferenceScope.deployment}:${preferenceScope.ownerAddress.toLowerCase()}`
      : identity.accountAddress && identity.chainId !== undefined
        ? `${identity.chainId.toString()}:${identity.accountAddress.toLowerCase()}`
        : null
  const accountAddress = identity.accountAddress?.toLowerCase()
  const ownerAddress = identity.ownerAddress?.toLowerCase()
  const requestedIdentityMatches =
    activityRequest !== null &&
    activityRequest.ownerAddress.toLowerCase() === ownerAddress &&
    ((activityRequest.chainId === identity.chainId &&
      activityRequest.accountAddress.toLowerCase() === accountAddress) ||
      (activityRequest.operationId === undefined &&
        activityRequest.chainId === preferenceScope?.chainId &&
        activityRequest.accountAddress.toLowerCase() === preferenceScope.sender?.toLowerCase()))
  const openedActivity =
    requestedIdentityMatches && identityKey
      ? { identityKey }
      : locallyOpenedActivity
  const isActivityOpen = openedActivity?.identityKey === identityKey

  useEffect(() => {
    if (!activityRequest) return
    if (!requestedIdentityMatches) {
      usePerpsUiStore.getState().clearActivityRequest(activityRequest.id)
    }
  }, [activityRequest, requestedIdentityMatches])

  const gasPreference = useGasPaymentPreference(preferenceScope)
  const awaitingKernelInclusion = (attempt: KernelOperationAttempt) =>
    isKernelAttemptPending(attempt) &&
    (!(kernelRuntime?.kernel.readBundledInclusion && attempt.observedReceipt) ||
      kernelAttemptBlocksFollowUp(attempt, { mode: gasPreference.mode }))
  const kernelPending = kernelActivity.attempts.filter(awaitingKernelInclusion)
  const kernelAttention = kernelPending.filter(kernelAttemptNeedsAttention)
  const kernelInProgress = kernelPending.filter(attempt => !kernelAttemptNeedsAttention(attempt))
  const kernelRecent = kernelActivity.attempts.filter(attempt => !awaitingKernelInclusion(attempt))
  const showRecentFilters = kernelRecent.length > 3
  const effectiveRecentFilter: RecentActivityFilter = showRecentFilters ? recentFilter : 'all'
  const filteredKernelRecent = kernelRecent.filter(attempt =>
    matchesRecentFilter(attempt, effectiveRecentFilter),
  )

  const acknowledgedKeys = new Set(
    acknowledgedAttention.identityKey === identityKey ? acknowledgedAttention.keys : [],
  )
  const unreviewedAttentionAttempts = kernelAttention.filter(
    attempt => !acknowledgedKeys.has(kernelAttemptAttentionKey(attempt)),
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
      ]),
    )
    if (previous.identityKey === identityKey) {
      const newlyConfirmed = kernelActivity.attempts.find(
        attempt =>
          isKernelAttemptConfirmedSuccess(attempt) &&
          previous.states.get(attempt.prepared.userOperationHash) === false,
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
              : current,
          )
          confirmationTimeoutRef.current = null
          confirmationExitTimeoutRef.current = window.setTimeout(() => {
            if (confirmationSequenceRef.current !== sequence) return
            setConfirmationFeedback(current =>
              current?.identityKey === feedback.identityKey &&
              current.operationHash === feedback.operationHash &&
              current.sequence === sequence
                ? null
                : current,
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
    confirmationFeedback?.identityKey === identityKey ? confirmationFeedback : null
  const showConfirmationFeedback = activeConfirmationFeedback !== null
  const isConfirmationFeedbackVisible = activeConfirmationFeedback?.phase === 'visible'
  const isConfirmationFeedbackExiting = activeConfirmationFeedback?.phase === 'exiting'
  const unreviewedAttentionCount = unreviewedAttentionAttempts.length
  const inProgressCount = kernelPending.length
  const buttonTone = isConfirmationFeedbackVisible
    ? 'border-positive text-positive hover:bg-positive/15'
    : unreviewedAttentionCount > 0
      ? 'border-brand-orange text-brand-orange hover:bg-brand-orange/15'
      : inProgressCount > 0
        ? 'border-[#FFAB96] text-[#FFAB96] hover:bg-[#FFAB96]/15'
        : 'border-brand-border/50 text-content-secondary hover:border-[#FFAB96] hover:text-[#FFAB96]'
  const gasSponsorshipOff = preferenceScope !== undefined && gasPreference.mode === 'eth'
  const buttonIcon =
    unreviewedAttentionCount > 0
      ? 'warning'
      : inProgressCount > 0
        ? 'progress_activity'
        : gasSponsorshipOff
          ? 'sponsorship_off'
          : 'history'
  const buttonTitle = showConfirmationFeedback
    ? 'Transaction confirmed'
    : unreviewedAttentionCount > 0
      ? `${actionCountLabel(unreviewedAttentionCount)} ${unreviewedAttentionCount === 1 ? 'needs' : 'need'} attention`
      : inProgressCount > 0
        ? `${actionCountLabel(inProgressCount)} in progress`
        : gasSponsorshipOff
          ? 'Trading Account activity · Gas sponsorship off'
          : 'Trading Account activity'
  const buttonStatusLabel = [
    unreviewedAttentionCount > 0
      ? `${actionCountLabel(unreviewedAttentionCount)} ${unreviewedAttentionCount === 1 ? 'needs' : 'need'} attention`
      : null,
    inProgressCount > 0 ? `${actionCountLabel(inProgressCount)} in progress` : null,
  ]
    .filter(Boolean)
    .join('; ')
  const openActivityLabel = buttonStatusLabel
    ? `Open Trading Account activity. ${buttonStatusLabel}.`
    : 'Open Trading Account activity.'
  const buttonLabel = showConfirmationFeedback
    ? `Transaction confirmed. ${openActivityLabel}`
    : openActivityLabel

  const statusSummary =
    kernelAttention.length > 0
      ? {
          title: `${actionCountLabel(kernelAttention.length)} ${kernelAttention.length === 1 ? 'needs' : 'need'} attention`,
          description: [
            `Review the highlighted ${kernelAttention.length === 1 ? 'action' : 'actions'} before retrying.`,
            kernelInProgress.length > 0
              ? `${actionCountLabel(kernelInProgress.length)} still in progress.`
              : null,
          ]
            .filter(Boolean)
            .join(' '),
          tone: 'border-brand-orange/40 border-l-brand-orange bg-brand-orange/10',
          titleTone: 'text-brand-peach',
        }
      : inProgressCount > 0
        ? {
            title: `${actionCountLabel(inProgressCount)} in progress`,
            description:
              'Plether is waiting for wallet approval, sponsorship, submission, or onchain confirmation.',
            tone: 'border-[#FFAB96]/35 border-l-[#FFAB96] bg-[#FFAB96]/10',
            titleTone: 'text-content-primary',
          }
        : null

  const manifestContracts = [
    identity.manifest?.entryPoint
      ? {
          label: `EntryPoint v${identity.manifest.entryPointVersion}`,
          address: identity.manifest.entryPoint,
        }
      : null,
    identity.manifest?.kernel.paymaster
      ? {
          label: 'Paymaster',
          address: identity.manifest.kernel.paymaster,
        }
      : null,
    identity.manifest?.smartAccountFactory
      ? {
          label: 'Kernel Factory',
          address: identity.manifest.smartAccountFactory,
        }
      : null,
  ].filter((entry): entry is { label: string; address: `0x${string}` } => entry !== null)

  const hasControlPair = Boolean(preferenceScope) && Boolean(kernelRuntime && identity.manifest)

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
            identityKey,
          })
        }}
      >
        {buttonIcon === 'sponsorship_off' ? (
          <SponsorshipOffIcon
            className={`sponsored-activity-base-icon relative z-10 h-5 w-5 ${
              isConfirmationFeedbackVisible ? 'sponsored-activity-base-icon-suppressed' : ''
            } ${isConfirmationFeedbackExiting ? 'sponsored-activity-base-icon-return' : ''}`}
          />
        ) : (
          <span
            aria-hidden="true"
            className={`sponsored-activity-base-icon material-symbols-outlined relative z-10 !text-[20px] !leading-none ${
              buttonIcon === 'progress_activity' && !showConfirmationFeedback
                ? 'animate-spin motion-reduce:animate-none'
                : ''
            } ${isConfirmationFeedbackVisible ? 'sponsored-activity-base-icon-suppressed' : ''} ${
              isConfirmationFeedbackExiting ? 'sponsored-activity-base-icon-return' : ''
            }`}
          >
            {buttonIcon}
          </span>
        )}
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
              className={`h-5 w-5 overflow-visible ${
                isConfirmationFeedbackExiting
                  ? 'sponsored-activity-success-icon-exit'
                  : 'sponsored-activity-success-icon-enter'
              }`}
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

      {isActivityOpen ? (
      <Modal
        isOpen
        onClose={closeActivity}
        title="Trading Account activity"
        size="xl"
        analyticsId="sponsored_operation_history"
        headerContent={
          identity.accountAddress ? (
            <div className="flex flex-wrap items-center justify-between gap-3 border border-brand-border/20 bg-app-bg px-3 py-2 text-xs">
              <div className="flex min-w-0 flex-wrap items-center gap-2">
                <span className="font-mono text-[11px] uppercase tracking-[0.1em] text-content-secondary">
                  Account
                </span>
                <span
                  className="font-mono font-semibold text-content-primary"
                  title={identity.accountAddress}
                >
                  {abbreviatedHash(identity.accountAddress)}
                </span>
                <CopyButton
                  value={identity.accountAddress}
                  ariaLabel="Copy Trading Account address"
                  size="xs"
                />
                {identity.manifest ? (
                  <span className="hidden border border-brand-border/25 bg-surface-panel px-2 py-0.5 font-mono text-[10px] text-content-secondary sm:inline-block">
                    Kernel v4 · EP v{identity.manifest.entryPointVersion}
                  </span>
                ) : null}
              </div>
              <InsightsLinkButton
                href={getInsightsTradingAccountUrl(identity.accountAddress)}
                size="xs"
                ariaLabel="Open Trading Account Kernel v4 inspector on Plether Insights"
              />
            </div>
          ) : undefined
        }
        footer={
          <p className="text-xs leading-5 text-content-secondary">
            This activity is saved on this device for up to 24 hours and may not appear on another
            device.
          </p>
        }
      >
        <div className="space-y-5">
          {kernelActivity.error && (
            <p
              role="status"
              className="border border-warning/35 border-l-2 border-l-warning bg-warning-bg px-4 py-3 text-xs text-warning"
            >
              {kernelActivity.error}
            </p>
          )}

          {statusSummary ? (
            <div className={`border border-l-2 p-4 ${statusSummary.tone}`} aria-live="polite">
              <div className={`text-sm font-semibold ${statusSummary.titleTone}`}>
                {statusSummary.title}
              </div>
              <p className="mt-1 text-xs leading-5 text-content-secondary">
                {statusSummary.description}
              </p>
            </div>
          ) : null}

          {kernelAttention.length > 0 ? (
            <section className="space-y-3" aria-labelledby="sponsored-activity-attention">
              <div className="flex items-center justify-between gap-2">
                <h3
                  id="sponsored-activity-attention"
                  className="text-xs font-semibold uppercase tracking-[0.12em] text-brand-orange"
                >
                  Needs attention
                </h3>
                <span className="font-mono text-xs tabular-nums text-brand-peach">
                  {kernelAttention.length.toString()}
                </span>
              </div>
              {kernelAttention.map(attempt => (
                <KernelOperationHistoryItem
                  key={attempt.prepared.userOperationHash}
                  attempt={attempt}
                  manifest={identity.manifest}
                  runtime={kernelRuntime?.kernel}
                />
              ))}
            </section>
          ) : null}

          {kernelInProgress.length > 0 ? (
            <section className="space-y-3" aria-labelledby="sponsored-activity-progress">
              <div className="flex items-center justify-between gap-2">
                <h3
                  id="sponsored-activity-progress"
                  className="text-xs font-semibold uppercase tracking-[0.12em] text-[#FFAB96]"
                >
                  In progress
                </h3>
                <span className="font-mono text-xs tabular-nums text-[#FFAB96]">
                  {kernelInProgress.length.toString()}
                </span>
              </div>
              {kernelInProgress.map(attempt => (
                <KernelOperationHistoryItem
                  key={attempt.prepared.userOperationHash}
                  attempt={attempt}
                  manifest={identity.manifest}
                  runtime={kernelRuntime?.kernel}
                />
              ))}
            </section>
          ) : null}

          {(preferenceScope !== undefined || (kernelRuntime !== undefined && identity.manifest !== null)) && (
            <div className={`grid gap-4 ${hasControlPair ? 'md:grid-cols-2' : ''}`}>
              {preferenceScope && (
                <GasSponsorshipSetting
                  scope={preferenceScope}
                  readiness={gasPayment?.readiness ?? { sponsored: false, eth: false }}
                  paysEthFromWallet={gasPayment?.paysEthFromWallet}
                />
              )}
              {kernelRuntime && identity.manifest && (
                <KernelEthFunding
                  key={identityKey}
                  runtime={kernelRuntime}
                  manifest={identity.manifest}
                />
              )}
            </div>
          )}

          {identity.manifest && <TradingStatus />}

          {kernelRecent.length > 0 ? (
            <section className="space-y-3" aria-labelledby="sponsored-activity-recent">
              <div className="flex flex-wrap items-center justify-between gap-2">
                <div className="flex items-center gap-2">
                  <h3
                    id="sponsored-activity-recent"
                    className="text-xs font-semibold uppercase tracking-[0.12em] text-content-secondary"
                  >
                    Recent activity
                  </h3>
                  <span className="border border-brand-border/25 bg-app-bg px-1.5 py-0.5 font-mono text-[11px] tabular-nums text-content-secondary">
                    {kernelRecent.length.toString()}
                  </span>
                </div>
                <div className="flex flex-wrap items-center gap-2">
                  {showRecentFilters ? (
                    <div
                      className="flex flex-wrap items-center gap-1"
                      role="group"
                      aria-label="Filter recent activity"
                    >
                      {(
                        [
                          ['all', 'All'],
                          ['confirmed', 'Confirmed'],
                          ['failed', 'Failed'],
                          ['other', 'Other'],
                        ] as const
                      ).map(([filterId, filterLabel]) => (
                        <button
                          key={filterId}
                          type="button"
                          aria-pressed={effectiveRecentFilter === filterId}
                          onClick={() => {
                            setRecentFilter(filterId)
                          }}
                          className={`border px-2 py-0.5 text-[11px] font-semibold transition-colors ${
                            effectiveRecentFilter === filterId
                              ? 'border-brand-orange bg-brand-orange text-content-primary'
                              : 'border-brand-border/30 bg-app-bg text-content-secondary hover:border-[#FFAB96] hover:text-content-primary'
                          }`}
                        >
                          {filterLabel}
                        </button>
                      ))}
                    </div>
                  ) : null}
                  {identity.accountAddress ? (
                    <InsightsLinkButton
                      href={getInsightsTradingAccountUrl(identity.accountAddress, {
                        hash: 'operations',
                      })}
                      size="xs"
                      ariaLabel="View full onchain operation ledger on Plether Insights"
                    />
                  ) : null}
                </div>
              </div>

              {filteredKernelRecent.length > 0 ? (
                filteredKernelRecent.map(attempt => (
                  <KernelOperationHistoryItem
                    key={attempt.prepared.userOperationHash}
                    attempt={attempt}
                    manifest={identity.manifest}
                    runtime={kernelRuntime?.kernel}
                  />
                ))
              ) : (
                <div className="border border-dashed border-brand-border/35 bg-app-bg/50 px-6 py-6 text-center text-xs text-content-secondary">
                  No recent actions match this filter.
                </div>
              )}
            </section>
          ) : null}

          {kernelActivity.attempts.length === 0 && !kernelActivity.error ? (
            <div className="space-y-3 border border-dashed border-brand-border/35 bg-app-bg/50 px-6 py-8 text-center">
              <p className="text-sm font-medium text-content-primary">
                {preferenceScope && !kernelRuntime
                  ? 'Trading Account history is temporarily unavailable.'
                  : 'No Trading Account activity saved on this device.'}
              </p>
              {identity.accountAddress ? (
                <>
                  <p className="mx-auto max-w-md text-xs leading-5 text-content-secondary">
                    Completed operations across all devices and sessions remain permanently
                    indexed on Plether Insights.
                  </p>
                  <div className="flex flex-wrap items-center justify-center gap-2 pt-1">
                    <InsightsLinkButton
                      href={getInsightsTradingAccountUrl(identity.accountAddress)}
                      size="sm"
                      ariaLabel="Inspect Kernel v4 operations on Plether Insights"
                    >
                      Operations on Insights
                    </InsightsLinkButton>
                    <InsightsLinkButton
                      href={getInsightsWalletUrl(identity.accountAddress, 'trades')}
                      size="sm"
                      ariaLabel="Inspect trade history on Plether Insights"
                    >
                      Trades on Insights
                    </InsightsLinkButton>
                  </div>
                </>
              ) : null}
            </div>
          ) : null}

          <details className="group border border-brand-border/25 bg-app-bg px-4 py-3">
            <summary className="flex cursor-pointer list-none items-center justify-between text-sm font-semibold text-content-primary [&::-webkit-details-marker]:hidden">
              <span>Account details</span>
              <span
                aria-hidden="true"
                className="text-[10px] leading-none text-[#FFAB96] transition-transform group-open:rotate-180"
              >
                ▼
              </span>
            </summary>
            <div className="mt-3 space-y-3 border-t border-brand-border/15 pt-3">
              {identity.ownerAddress ? (
                <AddressRow
                  address={identity.ownerAddress}
                  label="Owner Wallet"
                  explorerUrl={getInsightsWalletUrl(identity.ownerAddress)}
                />
              ) : null}
              {identity.accountAddress ? (
                <>
                  <AddressRow
                    address={identity.accountAddress}
                    label="Trading Account"
                    explorerUrl={getInsightsTradingAccountUrl(identity.accountAddress)}
                  />
                  <div className="flex items-center justify-between gap-3 text-xs sm:text-sm">
                    <span className="text-content-secondary">Wallet ledger</span>
                    <InsightsLinkButton
                      href={getInsightsWalletUrl(identity.accountAddress)}
                      size="xs"
                      ariaLabel="View Trading Account ledger on Plether Insights"
                    />
                  </div>
                </>
              ) : null}
              {manifestContracts.length > 0 ? (
                <div className="space-y-2.5 border-t border-brand-border/15 pt-2.5">
                  <p className="text-[11px] font-semibold uppercase tracking-[0.1em] text-content-secondary">
                    Verified contracts
                  </p>
                  {manifestContracts.map(contract => (
                    <AddressRow
                      key={contract.label}
                      address={contract.address}
                      label={contract.label}
                      explorerUrl={getInsightsProtocolContractUrl(contract.address)}
                    />
                  ))}
                </div>
              ) : null}
            </div>
          </details>
        </div>
      </Modal>
      ) : null}
    </>
  )
}
