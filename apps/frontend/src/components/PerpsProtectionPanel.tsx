import { PERPS_CHAIN_ID, PERPS_SETTLEMENT_TOKEN_LABEL } from '../contracts/perpsAddresses'
import { useEffect, useRef, useState, type ReactNode } from 'react'
import { formatUnits } from 'viem'
import { ProtectionInputs, ProtectionPriceSummary } from './ProtectionInputs'
import { EMPTY_PROTECTION_DRAFT, type ProtectionDraft, protectionParamsFromInputs, validateProtectionParams, type PositionProtection, type PositionProtectionParams } from '../contracts/positionProtection'
import { useProtectionEvents, useProtectionHistory, useProtectionExecution, type ProtectionHistoryEvent, type ProtectionHistoryRecord } from '../hooks/useProtectionHistory'
import { usePerpsTrading, type ReviewKernelGas } from '../hooks/usePerpsTrading'
import { KernelGasApprovalButtons, PerpsGasReview } from './PerpsGasReview'
import { KernelGasReviewCancelled, useKernelGasApproval, usePerpsGasReview } from '../hooks/usePerpsGasReview'
import { KernelObservedPendingError } from '../perps-aa/errors'
import type { ProtectionConfiguration } from '../hooks/useProtectionConfiguration'
import type { PerpsPosition } from '../hooks/usePerpsAccount'
import { formatPerpsPositionSize, formatPerpsAssets, perpsSideToDirection } from '../utils/perps'
import { protectionPrice, protectionStatusLabel, protectionStateDescription } from '../utils/positionProtection'
import { ProtectionExecutionNotice } from './ProtectionExecutionNotice'
import type { ProtectionExecutionReport } from '../utils/protectionExecution'
import { PERPS_TERMINAL_REASON_LABELS } from '../contracts/perpsOrderV3'
import { Button, TokenAmount, TransactionHashLink } from './ui'
import { usePerpsIdentity } from '../perps-aa'
import { getExplorerTxUrl } from '../utils/explorer'

interface ProtectionPanelProps {
  protection?: PositionProtection
  position?: PerpsPosition
  rawMark?: bigint
  cap?: bigint
  configuration: ProtectionConfiguration
  pendingOrders: number
  /** Free USDG remaining after pending carry, excluding position margin. */
  availableFreeSettlementAssets: bigint | undefined
  initialOpenEdit?: boolean
  onRefresh: () => void
}
export interface ProtectionManagementRequest {
  action: 'create' | 'replace' | 'cancel'
  protectionId?: bigint
  params?: PositionProtectionParams
}
interface ProtectionReview extends ProtectionManagementRequest {
  params: PositionProtectionParams
  cap: bigint
  rawMark: bigint
  reward: bigint
  position?: PerpsPosition
}

const ACTION_CLASS = '!border-[#FFAB96] !bg-[#FFAB96] !text-app-bg enabled:hover:!bg-[#FF572D]'
const STATE_CHANGED = 'Your account, position, or TP/SL changed. Go back and review it again.'

export function PerpsProtectionPanel(props: ProtectionPanelProps) {
  const { managePositionProtection } = usePerpsTrading()
  const { accountAddress, manifest } = usePerpsIdentity()
  const configuration = manifest && !manifest.kernel.protectionCommitsEnabled
    ? { ...props.configuration, enabled: false }
    : props.configuration
  const execution = useProtectionExecution(props.protection?.protectionId, [2, 8].includes(props.protection?.status ?? 0))
  return <PositionProtectionManager {...props} accountAddress={accountAddress} configuration={configuration}
    executionReport={execution.data} executionLoading={execution.isFetching && !execution.data} executionError={execution.isError}
    onRefreshExecution={() => { void execution.refetch() }}
    onManage={async (request, reviewGas) => {
      await managePositionProtection(reviewGas ? { ...request, reviewGas } : request)
      props.onRefresh()
    }}
    history={<ProtectionHistory activeProtectionId={props.protection?.protectionId} />}
  />
}

/** The same stateful UI is used by the app and the transaction-free Storybook demo. */
export function PositionProtectionManager({ protection, position, rawMark, cap, configuration, pendingOrders, availableFreeSettlementAssets, initialOpenEdit, accountAddress, onManage, history, executionReport, executionLoading, executionError, onRefreshExecution }: Omit<ProtectionPanelProps, 'onRefresh'> & {
  accountAddress?: string
  onManage: (request: ProtectionManagementRequest, reviewGas?: ReviewKernelGas) => Promise<void>
  history?: ReactNode
  executionReport?: ProtectionExecutionReport
  executionLoading?: boolean
  executionError?: boolean
  onRefreshExecution?: () => void
}) {
  const gasReview = usePerpsGasReview()
  const gasApproval = useKernelGasApproval(gasReview, { autoConfirm: gasReview?.preference.mode === 'sponsored' })
  const targetKey = [accountAddress, position?.exists, position?.direction, position?.size, position?.entryPrice, position?.marginAssets, protection?.protectionId, protection?.status, protection?.takeProfitTriggerPrice, protection?.stopLossTriggerPrice].join(':')
  const editable = protection !== undefined && [1, 2].includes(protection.status)
  const creatable = !protection && position?.exists && pendingOrders === 0
  const startInEdit = Boolean(initialOpenEdit && creatable && configuration.enabled)
  const [view, setView] = useState<'overview' | 'edit' | 'review' | 'remove'>(startInEdit ? 'edit' : 'overview')
  const [draft, setDraft] = useState<ProtectionDraft>(EMPTY_PROTECTION_DRAFT)
  const [pending, setPending] = useState(false)
  const [error, setError] = useState<Error>()
  const [success, setSuccess] = useState<string>()
  const [review, setReview] = useState<ProtectionReview>()
  const heading = useRef<HTMLHeadingElement>(null)
  const previousView = useRef(view)
  const [reviewTarget, setReviewTarget] = useState<string | undefined>(startInEdit ? targetKey : undefined)
  const targetChanged = reviewTarget !== undefined && reviewTarget !== targetKey
  const direction = position?.exists ? position.direction : perpsSideToDirection(protection?.side)
  const liquidationThreshold = position?.liquidationThreshold ?? (position?.liquidationPrice !== undefined ? { status: 'boundary' as const, price: position.liquidationPrice } : { status: 'unavailable' as const })
  const priceContext = { direction, rawMark, cap, liquidationThreshold, position: position?.exists ? position : undefined, liquidationPrice: position?.exists ? position.liquidationPrice : undefined }
  let reviewPriceError: string | undefined
  if (review) {
    try { validateProtectionParams(review.params, direction, rawMark ?? 0n, cap ?? 0n, priceContext.liquidationPrice, priceContext.liquidationThreshold) }
    catch (cause) { reviewPriceError = cause instanceof Error ? cause.message : 'Review your TP/SL prices again.' }
  }
  const reward = (configuration.triggerBountyAssets ?? 0n) + (configuration.executionBountyAssets ?? 0n)
  const rewardKnown = configuration.triggerBountyAssets !== undefined && configuration.executionBountyAssets !== undefined
  const fundingError = protection ? undefined : !rewardKnown
    ? 'Waiting for the current TP/SL execution reserve. Please try again.'
    : availableFreeSettlementAssets === undefined
      ? 'Waiting for your available free margin. Refresh your account if this continues.'
      : availableFreeSettlementAssets < reward
        ? `Deposit at least ${formatUnits(reward - availableFreeSettlementAssets, 6)} ${PERPS_SETTLEMENT_TOKEN_LABEL} into your perps account to fund the TP/SL execution reserve. Adding position margin does not fund this reserve.`
        : undefined
  const reviewChanged = targetChanged || (review?.action === 'create' && (review.reward !== reward || pendingOrders > 0))
  const canConfirmReview = !reviewChanged && !reviewPriceError && !fundingError && configuration.enabled && gasReview?.available !== false
  const canConfirmRemoval = !targetChanged && gasReview?.available !== false
  const delayed = protection?.status === 8
  const closing = protection?.status === 3 || delayed
  const currentSize = position?.exists ? position.size : protection?.size
  const reserve = protection ? protection.triggerBountyAssets : reward

  useEffect(() => {
    if (previousView.current !== view) heading.current?.focus()
    previousView.current = view
  }, [view])

  function edit() {
    const display = (price?: bigint) => price && cap ? formatUnits(cap - price, 8) : ''
    setDraft({ mode: 'price', takeProfit: display(protection?.takeProfitTriggerPrice), stopLoss: display(protection?.stopLossTriggerPrice) })
    setError(undefined)
    setSuccess(undefined)
    setReviewTarget(targetKey)
    setReview(undefined)
    setView('edit')
  }
  function reviewChanges() {
    setError(undefined)
    try {
      if (targetChanged) throw new Error(STATE_CHANGED)
      if (fundingError) throw new Error(fundingError)
      if (!rawMark || !cap) throw new Error('Waiting for a current market price. Please try again.')
      const params = protectionParamsFromInputs({ ...draft, ...priceContext, rawMark, cap })
      setReview({ action: protection ? 'replace' : 'create', protectionId: protection?.protectionId, params, rawMark, cap, reward, position: priceContext.position })
      setView('review')
    } catch (cause) { setError(cause instanceof Error ? cause : new Error('Check your TP/SL prices')) }
  }
  async function submit(remove = false) {
    if (pending) return
    setPending(true)
    setError(undefined)
    try {
      if (remove ? targetChanged : reviewChanged) throw new Error(STATE_CHANGED)
      // Do not recompute percentage inputs against a moving mark after review.
      let request: ProtectionManagementRequest
      if (remove) {
        if (!editable) throw new Error(STATE_CHANGED)
        request = { action: 'cancel', protectionId: protection.protectionId }
      } else {
        if (!review || !configuration.enabled) throw new Error('Review your TP/SL again before confirming.')
        if (review.action === 'create' && fundingError) throw new Error(fundingError)
        if (reviewPriceError) throw new Error(reviewPriceError)
        request = { action: review.action, protectionId: review.protectionId, params: review.params }
      }
      if (gasReview) await onManage(request, gasApproval.review)
      else await onManage(request)
      setView('overview')
      setReview(undefined)
      setSuccess(remove ? 'TP/SL removed. No position-close order was submitted.' : 'TP/SL saved.')
    } catch (cause) {
      if (cause instanceof KernelObservedPendingError) {
        setView('overview')
        setReview(undefined)
        setSuccess(undefined)
        gasReview?.openActivity()
      } else if (!(cause instanceof KernelGasReviewCancelled)) {
        setError(cause instanceof Error ? cause : new Error('We could not update your TP/SL. Please try again.'))
      }
    }
    finally { setPending(false) }
  }

  const hasPositionContext = protection !== undefined || Boolean(position?.exists)
  const sideBadgeClass = direction === 'long'
    ? 'border-positive/40 text-positive'
    : 'border-brand-orange/40 text-brand-orange'
  const statusBadgeClass = delayed
    ? 'border-[#F7D977]/40 bg-[#F7D977]/10 text-[#F7D977]'
    : protection?.status === 2
      ? 'border-positive/35 bg-positive/10 text-positive'
      : 'border-brand-border/30 bg-surface-muted text-content-secondary'

  return <div className="space-y-5 text-sm text-content-primary">
    <section className="border border-brand-border/20 bg-app-bg p-3 sm:p-4">
      <header className="mb-4 flex flex-wrap items-center justify-between gap-3 border-b border-brand-border/15 pb-3.5">
        <div className="flex flex-wrap items-center gap-2.5">
          {hasPositionContext ? (
            <span className={`border px-2.5 py-1 text-xs font-semibold uppercase tracking-wide ${sideBadgeClass}`}>
              {direction === 'long' ? 'Long' : 'Short'}
            </span>
          ) : null}
          <h3 ref={heading} tabIndex={-1} className="text-lg font-semibold leading-none text-content-primary focus:outline-none">
            {view === 'edit' ? 'Set your TP/SL' : view === 'review' ? 'Review your TP/SL' : view === 'remove' ? 'Remove TP/SL?' : 'Take profit & stop loss'}
          </h3>
          <span className={`inline-flex items-center gap-1.5 border px-2.5 py-1 text-xs font-medium leading-none ${statusBadgeClass}`}>
            <span className="h-1.5 w-1.5 rounded-full bg-current" aria-hidden="true" />
            {protectionStatusLabel(protection?.status)}
          </span>
          {!hasPositionContext ? (
            <span className="text-xs text-content-secondary">PLXY Perp · No open position</span>
          ) : null}
        </div>
        {view === 'overview' && ((creatable || editable) && configuration.enabled || editable) ? (
          <div className="flex flex-wrap items-center gap-2">
            {(creatable || editable) && configuration.enabled ? (
              <Button size="sm" className={ACTION_CLASS} onClick={edit}>
                {protection ? 'Edit TP/SL' : 'Add TP/SL'}
              </Button>
            ) : null}
            {editable ? (
              <Button
                size="sm"
                variant="secondary"
                onClick={() => {
                  setReviewTarget(targetKey)
                  setView('remove')
                  setError(undefined)
                  setSuccess(undefined)
                }}
              >
                Remove TP/SL
              </Button>
            ) : null}
          </div>
        ) : null}
      </header>

      <div className="space-y-4">
        {view === 'overview' ? <>
          {protection ? <>
            <ProtectionPriceSummary params={protection} {...priceContext} />
            <div className="grid grid-cols-2 gap-x-4 gap-y-3 border-t border-brand-border/15 pt-4 sm:grid-cols-4">
              <div className="min-w-0">
                <div className="text-[11px] font-medium uppercase tracking-wider text-content-secondary">Scope</div>
                <div className="mt-1.5 text-base font-semibold text-content-primary sm:text-lg">Full position</div>
                {currentSize ? (
                  <div className="mt-1 text-xs font-medium tabular-nums text-content-secondary">
                    <TokenAmount amount={formatPerpsPositionSize(currentSize)} token="PLXY" />
                  </div>
                ) : null}
              </div>
              <div className="min-w-0">
                <div className="text-[11px] font-medium uppercase tracking-wider text-content-secondary">Current mark</div>
                <div className="mt-1.5 text-base font-semibold tabular-nums text-content-primary sm:text-lg">
                  <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={protectionPrice(rawMark, cap)} />
                </div>
              </div>
              <div className="min-w-0">
                <div className="text-[11px] font-medium uppercase tracking-wider text-content-secondary">Execution reserve</div>
                <div className="mt-1.5 text-base font-semibold tabular-nums text-content-primary sm:text-lg">
                  <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={formatPerpsAssets(reserve)} />
                </div>
              </div>
              <div className="min-w-0">
                <div className="text-[11px] font-medium uppercase tracking-wider text-content-secondary">Protection</div>
                <div className="mt-1.5 text-base font-semibold tabular-nums text-content-primary sm:text-lg">
                  #{protection.protectionId.toString()}
                </div>
                {protection.linkedOrderId > 0n ? (
                  <div className="mt-1 text-xs font-medium tabular-nums text-content-secondary">
                    Latest close #{protection.linkedOrderId.toString()}
                  </div>
                ) : protection.parentOrderId > 0n ? (
                  <div className="mt-1 text-xs font-medium tabular-nums text-content-secondary">
                    Order #{protection.parentOrderId.toString()}
                  </div>
                ) : null}
              </div>
            </div>
            {protection.status === 1 ? (
              <p className="border border-brand-border/15 bg-[#250917]/30 px-3.5 py-2.5 text-xs leading-5 text-content-secondary">
                Your triggers will become active after opening order #{protection.parentOrderId.toString()} fills. They are not monitoring a position yet.
              </p>
            ) : null}
            {closing ? <div className={`border border-brand-border/20 border-l-2 p-3.5 ${delayed ? 'border-l-[#F7D977] bg-[#F7D977]/5' : 'border-l-[#FFAB96] bg-[#FFAB96]/5'}`}>
              <p className="font-semibold">{delayed ? 'Your position is still open' : `${protection.triggeredLeg === 1 ? 'Take profit' : 'Stop loss'} reached`}</p>
              <p className="mt-1 text-xs leading-5 text-content-secondary">{delayed
                ? 'The triggered close did not complete. Your original trigger remains binding, even if the price moves back. TP/SL cannot be changed or removed while this close is unresolved.'
                : `Close order #${protection.linkedOrderId.toString()} is waiting for execution. The final fill price may differ from your trigger. TP/SL can no longer be changed or removed.`}</p>
              {protection.triggerMarkPrice > 0n ? <p className="mt-2 text-xs text-content-secondary">{protection.triggeredLeg === 1 ? 'Take profit' : 'Stop loss'} triggered at <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={protectionPrice(protection.triggerMarkPrice, cap)} />{delayed ? ` · latest close #${protection.linkedOrderId.toString()}` : ''}</p> : null}
              <p className="mt-1.5 text-xs text-content-secondary">You can still add margin from the Position tab.</p>
            </div> : null}
            {[4, 5, 6, 7].includes(protection.status) ? <p className="text-xs leading-5 text-content-secondary">{protectionStateDescription(protection.status)}</p> : null}
            {[2, 8].includes(protection.status) ? <ProtectionExecutionNotice protection={protection} report={executionReport} loading={executionLoading} error={executionError} onRefresh={onRefreshExecution} /> : null}
          </> : <div className="border border-brand-border/15 bg-[#250917]/35 px-4 py-4">
            <p className="font-semibold text-content-primary">Choose when to exit</p>
            <p className="mt-1.5 max-w-lg text-xs leading-5 text-content-secondary">Set a take-profit price, a stop-loss price, or both. The first trigger reached queues a full close and cancels the other.</p>
            {!position?.exists ? <p className="mt-2 text-xs text-content-secondary">Open a position first, or add TP/SL to a new order in the trade ticket.</p> : pendingOrders > 0 ? <p className="mt-2 text-xs text-[#F7D977]">Wait for your pending orders to finish before adding TP/SL.</p> : null}
          </div>}
          {!configuration.enabled ? <p className="text-xs leading-5 text-content-secondary">Adding and editing TP/SL is temporarily unavailable.{editable ? ' You can still remove your existing triggers.' : ''}</p> : null}
        </> : view === 'edit' ? <>
          <ProtectionInputs value={draft} onChange={setDraft} disabled={pending || targetChanged} {...priceContext} />
          <p className="text-xs text-content-secondary">{protection ? 'Your current triggers stay in place until the update is confirmed.' : 'The execution reserve pays for triggering and executing the close. It is reserved from free margin when you add TP/SL.'}</p>
          <div className="flex flex-wrap gap-2">
            <Button size="sm" className={ACTION_CLASS} disabled={pending || targetChanged || Boolean(fundingError) || !configuration.enabled || (!draft.takeProfit && !draft.stopLoss)} onClick={reviewChanges}>Review TP/SL</Button>
            <Button size="sm" variant="secondary" onClick={() => { setView('overview'); setError(undefined) }}>Back</Button>
          </div>
        </> : view === 'review' && review ? <>
          <ProtectionPriceSummary params={review.params} cap={review.cap} rawMark={review.rawMark} position={review.position} direction={direction} />
          <dl className="space-y-2 border-y border-brand-border/15 py-3 text-xs">
            <div className="flex justify-between gap-4"><dt className="text-content-secondary">Amount to close</dt><dd className="font-medium text-content-primary">100% of the position</dd></div>
            <div className="flex justify-between gap-4"><dt className="text-content-secondary">Execution reserve</dt><dd className="font-medium text-content-primary"><TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={formatUnits(protection ? reserve : review.reward, 6)} /> {protection ? '· already reserved' : '· from free margin'}</dd></div>
            <div className="flex justify-between gap-4"><dt className="text-content-secondary">Active from</dt><dd className="font-medium text-content-primary">{protection?.status === 1 ? 'Opening order execution' : 'Update confirmation'}</dd></div>
          </dl>
          <p className="text-xs leading-5 text-content-secondary">These trigger prices are fixed for confirmation. Reaching one queues a close; it does not guarantee that fill price.</p>
          <PerpsGasReview gas={gasReview} quote={gasApproval.quote} error={error} showSettings={!pending} />
          {gasApproval.quote ? <KernelGasApprovalButtons confirm={gasApproval.confirm} cancel={gasApproval.cancel} disabled={!canConfirmReview || !gasApproval.canConfirm} /> : <div className="flex flex-wrap gap-2">
            <Button size="sm" className={ACTION_CLASS} isLoading={pending} disabled={!canConfirmReview} onClick={() => void submit()}>{gasApproval.requiresConfirmation ? 'Review network gas' : 'Confirm TP/SL'}</Button>
            <Button size="sm" variant="secondary" disabled={pending} onClick={() => { setView('edit'); setError(undefined) }}>Back to edit</Button>
          </div>}
        </> : view === 'remove' ? <>
          <p className="text-sm leading-6">{protection?.status === 1 ? 'Your opening order will remain committed and can still fill without TP/SL.' : 'Your position will stay open without take-profit or stop-loss triggers.'}</p>
          <p className="text-xs leading-5 text-content-secondary">Removing TP/SL does not close your position. It releases the unpaid execution reserve of <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={formatPerpsAssets(reserve)} />.</p>
          <PerpsGasReview gas={gasReview} quote={gasApproval.quote} error={error} showSettings={!pending} />
          {gasApproval.quote ? <KernelGasApprovalButtons confirm={gasApproval.confirm} cancel={gasApproval.cancel} disabled={!canConfirmRemoval || !gasApproval.canConfirm} /> : <div className="flex flex-wrap gap-2">
            <Button size="sm" variant="danger" isLoading={pending} disabled={!canConfirmRemoval} onClick={() => void submit(true)}>{gasApproval.requiresConfirmation ? 'Review network gas' : 'Confirm removal'}</Button>
            <Button size="sm" variant="secondary" disabled={pending} onClick={() => { setView('overview'); setError(undefined) }}>Keep TP/SL</Button>
          </div>}
        </> : null}
        {!protection && (creatable || view === 'edit' || view === 'review') ? <div className="space-y-2 border-t border-brand-border/15 pt-3 text-xs">
          <dl className="space-y-2">
            {view !== 'review' ? <div className="flex justify-between gap-4"><dt className="text-content-secondary">Execution reserve required</dt><dd className="font-medium text-content-primary"><TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={rewardKnown ? formatUnits(reward, 6) : '—'} /></dd></div> : null}
            <div className="flex justify-between gap-4"><dt className="text-content-secondary">Available free margin</dt><dd className="font-medium text-content-primary"><TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={availableFreeSettlementAssets === undefined ? '—' : formatPerpsAssets(availableFreeSettlementAssets)} /></dd></div>
          </dl>
          {fundingError ? <p role="alert" className="leading-5 text-brand-orange">{fundingError}</p> : null}
        </div> : null}
        {pending && !gasApproval.quote ? <p role="status" className="text-xs text-content-secondary">{gasReview ? 'Preparing your Trading Account action…' : 'Confirm in your wallet, then wait for the update.'}</p> : null}
        {!pending && view !== 'overview' && (targetChanged || (view === 'review' && reviewChanged)) ? <p role="alert" className="text-xs text-brand-orange">{STATE_CHANGED}</p> : null}
        {error ? <p role="alert" className="whitespace-pre-line [overflow-wrap:anywhere] text-sm text-brand-orange">{error.message}</p> : null}
        {view === 'review' && reviewPriceError ? <p role="alert" className="text-sm text-brand-orange">{reviewPriceError}</p> : null}
        {success ? <p role="status" className="text-xs text-positive">{success}</p> : null}
      </div>
      {protection && view === 'overview' ? <details className="group mt-4 border-t border-brand-border/15 pt-3 text-xs text-content-secondary">
        <summary className="flex cursor-pointer list-none items-center justify-between font-medium text-[#FFAB96] transition-colors hover:text-content-primary [&::-webkit-details-marker]:hidden">
          <span>Execution details</span>
          <span aria-hidden="true" className="text-[10px] leading-none transition-transform group-open:rotate-180">▼</span>
        </summary>
        <p className="mt-2.5 leading-5">
          The first trigger reached queues a full close and cancels the other. You can still add margin{protection.status === 2 ? ' or close the full position directly (which removes active TP/SL in one transaction)' : ''}. To place a partial reduction or other discretionary order, remove TP/SL first if it has not triggered. Execution depends on the oracle and order queue.
        </p>
      </details> : null}
    </section>
    {history ? <section><h3 className="mb-2.5 text-xs font-medium uppercase tracking-wider text-content-secondary">TP/SL activity</h3>{history}</section> : null}
  </div>
}

function ProtectionHistory({ activeProtectionId }: { activeProtectionId?: bigint }) {
  const history = useProtectionHistory(true)
  if (history.isPending) return <p className="text-xs text-content-secondary">Loading TP/SL activity…</p>
  if (history.isError) return <div className="text-xs text-content-secondary"><p>Activity is unavailable. Your current TP/SL is shown above.</p><button type="button" className="mt-2 underline" onClick={() => void history.refetch()}>Try again</button></div>
  const rows = history.data.pages.flatMap(page => page.protections)
  return <div className="space-y-2">
    {rows.map((row, index) => {
      const initiallyExpanded = !activeProtectionId && index === 0 && [4, 5, 6, 7].includes(row.status)
      return <ConnectedProtectionHistoryRow key={`${row.protectionId}:${initiallyExpanded ? 'terminal' : 'default'}`} row={row} initiallyExpanded={initiallyExpanded} />
    })}
    {!rows.length ? <p className="text-xs text-content-secondary">Your confirmed TP/SL updates will appear here. Recent changes may take a moment to show.</p> : null}
    {history.hasNextPage ? <Button size="sm" variant="secondary" disabled={history.isFetchingNextPage} onClick={() => void history.fetchNextPage()}>Earlier activity</Button> : null}
  </div>
}

const PROTECTION_EVENT_LABELS: Record<string, string> = {
  PositionProtectionCreated: 'TP/SL added',
  PositionProtectionArmed: 'Triggers became active',
  PositionProtectionReplaced: 'Trigger prices updated',
  PositionProtectionCancelled: 'TP/SL removed',
  PositionProtectionTriggered: 'Exit price reached',
  PositionProtectionCloseAttemptQueued: 'Close order queued',
  PositionProtectionCloseAttemptFailed: 'Close did not complete',
  PositionProtectionTerminal: 'Protection finished',
}

function ConnectedProtectionHistoryRow({ row, initiallyExpanded = false }: { row: ProtectionHistoryRecord; initiallyExpanded?: boolean }) {
  const [expanded, setExpanded] = useState(initiallyExpanded)
  const isTerminal = [4, 5, 6, 7].includes(row.status)
  const events = useProtectionEvents(row.protectionId, expanded, isTerminal)
  return <ProtectionHistoryRow row={row} initiallyExpanded={initiallyExpanded} onToggle={setExpanded}
    events={events.data?.pages.flatMap(page => page.events)}
    pending={events.isPending} error={events.isError}
    more={events.hasNextPage ? <Button size="sm" variant="secondary" disabled={events.isFetchingNextPage} onClick={() => void events.fetchNextPage()}>Earlier events</Button> : undefined}
  />
}

export function ProtectionHistoryRow({ row, events, pending, error, more, onToggle, initiallyExpanded = false }: {
  row: ProtectionHistoryRecord
  events?: ProtectionHistoryEvent[]
  pending?: boolean
  error?: boolean
  more?: ReactNode
  onToggle?: (expanded: boolean) => void
  initiallyExpanded?: boolean
}) {
  const [expanded, setExpanded] = useState(initiallyExpanded)
  const rowStatusClass = row.status === 2
    ? 'border-positive/35 bg-positive/10 text-positive'
    : row.status === 8
      ? 'border-[#F7D977]/40 bg-[#F7D977]/10 text-[#F7D977]'
      : 'border-brand-border/25 bg-surface-muted text-content-secondary'
  return <details open={expanded} className="group border border-brand-border/20 bg-app-bg px-3.5 py-3 sm:px-4" onToggle={event => { setExpanded(event.currentTarget.open); onToggle?.(event.currentTarget.open) }}>
    <summary className="flex cursor-pointer list-none flex-wrap items-center justify-between gap-2 text-sm [&::-webkit-details-marker]:hidden">
      <div className="flex flex-wrap items-center gap-2">
        <span className={`inline-flex items-center border px-2 py-0.5 text-xs font-medium leading-none ${rowStatusClass}`}>
          {protectionStatusLabel(row.status)}
        </span>
        <span className="text-xs font-medium text-content-primary">{row.side === 0 ? 'Long' : 'Short'}</span>
        <span className="text-xs tabular-nums text-content-secondary">#{row.protectionId}</span>
      </div>
      <div className="flex items-center gap-3 text-xs tabular-nums text-content-secondary">
        <span>
          TP {row.takeProfitTriggerPrice === '0' ? '—' : protectionPrice(BigInt(row.takeProfitTriggerPrice), 200_000_000n)}
          {' · '}
          SL {row.stopLossTriggerPrice === '0' ? '—' : protectionPrice(BigInt(row.stopLossTriggerPrice), 200_000_000n)}
        </span>
        <span aria-hidden="true" className="text-[10px] leading-none text-[#FFAB96] transition-transform group-open:rotate-180">▼</span>
      </div>
    </summary>
    <div className="mt-3 border-t border-brand-border/15 pt-3">
      <p className="text-xs leading-5 text-content-secondary">{protectionStateDescription(row.status)}</p>
      <p className="mt-1.5 text-xs tabular-nums text-content-secondary">{row.parentOrderId !== '0' ? `Opening order #${row.parentOrderId} · ` : ''}{row.linkedOrderId !== '0' ? `Latest close #${row.linkedOrderId}` : 'No close order queued'}{row.status === 5 ? ' · See History for the order outcome.' : ''}</p>
      <p className="mt-2 text-xs tabular-nums text-content-secondary">TP {row.takeProfitTriggerPrice === '0' ? 'not set' : <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={protectionPrice(BigInt(row.takeProfitTriggerPrice), 200_000_000n)} />} · SL {row.stopLossTriggerPrice === '0' ? 'not set' : <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={protectionPrice(BigInt(row.stopLossTriggerPrice), 200_000_000n)} />}</p>
      {pending ? <p className="mt-3 text-xs">Loading activity…</p> : error ? <p className="mt-3 text-xs text-content-secondary">Event details are temporarily unavailable.</p> : <ol className="mt-3 space-y-2.5 border-l border-brand-border/30 pl-4">
        {events?.map(event => {
          const eventLabel = event.event === 'PositionProtectionTerminal'
            ? `TP/SL ${protectionStatusLabel(Number(event.args.status ?? row.status)).toLowerCase()}`
            : event.event === 'PositionProtectionTriggered'
              ? `${Number(event.args.leg ?? row.triggeredLeg) === 1 ? 'Take profit' : 'Stop loss'} reached`
              : PROTECTION_EVENT_LABELS[event.event] ?? 'TP/SL update'
          return (
            <li key={`${event.blockHash}:${event.logIndex}`} className="text-xs">
              <div className="flex flex-wrap items-center justify-between gap-x-3 gap-y-1">
                <span className="font-medium text-content-primary">{eventLabel}</span>
                <TransactionHashLink
                  hash={event.transactionHash}
                  href={getExplorerTxUrl(PERPS_CHAIN_ID, event.transactionHash)}
                  size="xs"
                  tone="secondary"
                  ariaLabel={`Open ${eventLabel} transaction on Plether Insights`}
                />
              </div>
              <p className="mt-1 text-content-secondary">{event.args.linkedOrderId && event.args.linkedOrderId !== '0' ? `Close #${String(event.args.linkedOrderId)} · ` : ''}Block {event.blockNumber}</p>
              {event.args.reason !== undefined ? <p className="mt-1 text-content-secondary">{PERPS_TERMINAL_REASON_LABELS[Number(event.args.reason)] ?? 'Execution needs review'}{event.args.relatched === true ? ' · the original trigger remained binding after this attempt' : ''}</p> : null}
            </li>
          )
        })}
      </ol>}
      {!pending && !error && events?.length === 0 ? <p className="mt-3 text-xs text-content-secondary">No event details are available yet. Recent updates may still be indexing.</p> : null}
      {more}
    </div>
  </details>
}
