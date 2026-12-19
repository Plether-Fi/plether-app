import { useEffect, useRef, useState, type ReactNode } from 'react'
import { Link, useLocation, useParams, useSearchParams } from 'react-router-dom'
import {
  TX_INDEXING_WAIT_TIMEOUT_MS,
  extractLogIndex,
  formatDurationCompact,
  formatPlxyQuantity,
  isTransactionNotFoundError,
  matchPositionForTrade,
  positionPath,
  tradeToWalletActivity,
  useTransaction,
  useWalletExposure,
  type ProtocolTradeRecord,
  type TransactionRouteState,
} from '../api'
import { ArbiscanButton, CopyButton } from '../components/ActionButtons'
import { AddressAvatar } from '../components/AddressAvatar'
import { DataFreshnessBanner } from '../components/DataFreshnessBanner'
import { BreadcrumbActionLink, PageBreadcrumbBar } from '../components/PageBreadcrumbBar'
import { OraclePriceLink } from '../components/OraclePriceLink'
import { TraderIdentity } from '../components/TraderIdentity'
import { LiquidationBreakdownDetails } from '../components/LiquidationBreakdown'
import { LiquidationTimingTimelinePanel } from '../components/LiquidationTimingTimeline'
import {
  MarginActionBreakdownPanel,
  MarginActionHeroPanel,
} from '../components/MarginActionPanels'
import { OrderProtectionsChecklistPanel } from '../components/OrderProtectionsChecklist'
import { OrderTimingTimelinePanel } from '../components/OrderTimingTimeline'
import { ShareCardModal } from '../components/ShareCardModal'
import { StatusPill, type StatusTone } from '../components/StatusPill'
import { ExactUsdgAmount, TradeBreakdownDetails } from '../components/TradeBreakdown'
import {
  BatchFinalizationPanel,
  ProtocolEventTracePanel,
  TxLpSettlementPanel,
} from '../components/TransactionBatchInspector'
import {
  CommittedOrdersPanel,
  LpVaultActivityPanel,
  OrderFailureDiagnosisPanel,
  SponsoredOperationPanel,
  TxProtectionActionsPanel,
} from '../components/TransactionContextPanels'
import { TransactionTracePanel } from '../components/TransactionTracePanel'
import { EmptyState, ErrorState, LoadingState, Panel, Pnl } from '../components/ui'
import { useProtocolContext } from '../hooks/useProtocolContext'
import { arbiscanLinkKey, resolvePerpsChain } from '../utils/chain'
import {
  formatAssets,
  formatCompactAssets,
  formatPrice,
  formatSignedAssets,
  formatUtc,
  isTxHash,
  shortAddress,
} from '../utils/format'
import { deriveTradeBreakdown } from '../utils/tradeBreakdown'
import { SlidingGroup } from '../components/SlidingGroup'

function unsigned(value: string | null | undefined): bigint | null {
  return value != null && /^\d+$/.test(value) ? BigInt(value) : null
}

function ExactPlxy({ value }: { value: bigint | null }) {
  if (value === null) return <>Unavailable</>
  const scale = 10n ** 18n
  const whole = new Intl.NumberFormat('en-US').format(value / scale)
  const frac = (value % scale).toString().padStart(18, '0').replace(/0{1,12}$/, '')
  const head = frac.slice(0, 2)
  const tail = frac.slice(2)
  return (
    <span className="whitespace-nowrap font-mono tabular-nums text-content-primary">
      <span>{whole}.{head}</span>
      {tail ? <span className="text-[11px] text-content-tertiary">{tail}</span> : null}
      <span className="text-xs font-normal text-content-tertiary"> PLXY</span>
    </span>
  )
}

function activityTone(activityType: string): StatusTone {
  const lower = activityType.toLowerCase()
  if (lower === 'open' || lower === 'add margin') return 'live'
  if (lower === 'close') return 'unknown'
  if (lower === 'liquidated') return 'blocked'
  if (lower === 'deposit') return 'ready'
  if (lower === 'withdraw' || lower === 'cleaned up expired order') return 'degraded'
  return 'unknown'
}

function DetailRow({ label, children }: { label: string; children: ReactNode }) {
  return (
    <div className="flex items-start justify-between gap-4 border-b border-brand-border/15 py-2.5 last:border-0">
      <dt className="text-content-secondary">{label}</dt>
      <dd className="min-w-0 text-right tabular-nums [overflow-wrap:anywhere]">{children}</dd>
    </div>
  )
}

function resolveEventOrderId(ev: ProtocolTradeRecord): string | null {
  return ev.orderId ?? ev.execution?.orderId ?? null
}

function pickInitialEvent(
  events: ProtocolTradeRecord[],
  logParam: string | null,
): ProtocolTradeRecord | null {
  if (events.length === 0) return null
  if (logParam) {
    const matched = events.find((ev) => extractLogIndex(ev.id) === logParam)
    if (matched) return matched
  }
  const withReceipt = events.find(
    (ev) => ev.execution != null && (ev.activityType === 'Open' || ev.activityType === 'Close'),
  )
  return withReceipt ?? events[0]
}

export function TransactionPage() {
  const { txHash = '' } = useParams()
  const location = useLocation()
  const [searchParams, setSearchParams] = useSearchParams()
  const protocol = useProtocolContext()
  const receiptTopRef = useRef<HTMLDivElement>(null)

  const normalizedHash = txHash.trim().toLowerCase()
  const validHash = isTxHash(normalizedHash)
  const logParam = searchParams.get('log')

  const rawState = location.state as TransactionRouteState | null
  const routeState =
    rawState?.trade?.txHash.toLowerCase() === normalizedHash ? rawState : null

  const [waitState, setWaitState] = useState<{
    txHash: string
    elapsedMs: number
    timedOut: boolean
  }>({
    txHash: normalizedHash,
    elapsedMs: 0,
    timedOut: false,
  })

  const isCurrentHashWait = waitState.txHash === normalizedHash
  const waitElapsedMs = isCurrentHashWait ? waitState.elapsedMs : 0
  const waitTimedOut = isCurrentHashWait ? waitState.timedOut : false

  const txQuery = useTransaction(validHash ? normalizedHash : undefined, {
    pollWhileNotFound: validHash && !routeState?.trade && !waitTimedOut,
  })
  const txData = txQuery.data
  const events: ProtocolTradeRecord[] = txData?.events.length
    ? txData.events
    : routeState?.trade
      ? [routeState.trade]
      : []
  const selectedEvent = pickInitialEvent(events, logParam)
  const exposureQuery = useWalletExposure(validHash ? selectedEvent?.account : undefined)

  const finalizedOrders = txData?.finalizedOrders ?? []
  const committedOrders = txData?.committedOrders ?? []
  const protectionActions = txData?.protectionActions ?? []
  const lpVaultActions = txData?.lpVaultActions ?? []
  const protocolEvents = txData?.protocolEvents ?? []
  const batchSummary = txData?.batchSummary ?? null
  const liquidationBatch = txData?.liquidationBatch ?? null
  const latencyBenchmark = txData?.latencyBenchmark ?? null
  const lpSettlement = txData?.lpSettlement ?? null
  const sponsoredOperation = txData?.sponsoredOperation ?? null
  const hasAnyProtocolData =
    events.length > 0 ||
    finalizedOrders.length > 0 ||
    committedOrders.length > 0 ||
    protectionActions.length > 0 ||
    lpVaultActions.length > 0 ||
    protocolEvents.length > 0 ||
    lpSettlement != null ||
    sponsoredOperation != null

  const isNotFound = txQuery.isError && isTransactionNotFoundError(txQuery.error)
  const isWaitingForIndexing =
    validHash && !hasAnyProtocolData && isNotFound && !waitTimedOut

  useEffect(() => {
    if (!isWaitingForIndexing) return

    const intervalId = window.setInterval(() => {
      if (document.visibilityState === 'hidden') return
      setWaitState((prev) => {
        const prevElapsed = prev.txHash === normalizedHash ? prev.elapsedMs : 0
        const nextElapsed = prevElapsed + 1_000
        return {
          txHash: normalizedHash,
          elapsedMs: nextElapsed,
          timedOut: nextElapsed >= TX_INDEXING_WAIT_TIMEOUT_MS,
        }
      })
    }, 1_000)

    return () => {
      window.clearInterval(intervalId)
    }
  }, [isWaitingForIndexing, normalizedHash])

  function handleRestartIndexingWait() {
    setWaitState({
      txHash: normalizedHash,
      elapsedMs: 0,
      timedOut: false,
    })
    void txQuery.refetch()
  }

  if (!validHash) {
    return (
      <div className="space-y-4">
        <PageBreadcrumbBar
          items={[
            { label: 'Markets', to: '/execution' },
            { label: 'Transaction' },
          ]}
        />
        <ErrorState
          title="Invalid transaction hash"
          message="Enter a complete 0x-prefixed 66-character Arbitrum transaction hash."
        />
      </div>
    )
  }

  const chainId = txData?.network.chainId ?? routeState?.chainId ?? protocol.chainId
  const chain = resolvePerpsChain(chainId)
  const releaseVersion =
    txData?.network.releaseVersion ?? routeState?.releaseVersion ?? protocol.releaseVersion

  const blockNumber = txData?.blockNumber ?? selectedEvent?.blockNumber ?? null
  const occurredAt = txData?.occurredAt ?? selectedEvent?.occurredAt ?? null
  const executorAddress = txData?.executorAddress ?? null

  const backTarget = routeState?.from ?? '/execution'
  const backLabel = (routeState?.fromLabel ?? 'Execution').replace(/^Back to\s+/i, '')
  const txCrumbs = [
    { label: 'Markets', to: '/execution' },
    ...(backTarget !== '/execution'
      ? [{ label: backLabel, to: backTarget }]
      : [{ label: 'Execution', to: '/execution' }]),
    { label: `Tx ${shortAddress(normalizedHash)}` },
  ]
  const claimedExternalKeys = new Set<string>([
    arbiscanLinkKey('tx', normalizedHash, chainId),
    ...(executorAddress ? [arbiscanLinkKey('address', executorAddress, chainId)] : []),
  ])

  if (!hasAnyProtocolData && txQuery.isLoading) {
    return (
      <div className="space-y-4">
        <PageBreadcrumbBar items={txCrumbs} />
        <LoadingState rows={4} />
      </div>
    )
  }

  if (!hasAnyProtocolData && txQuery.isError) {
    const waitElapsedSeconds = Math.floor(waitElapsedMs / 1_000)
    return (
      <div className="space-y-5">
        <PageBreadcrumbBar
          items={txCrumbs}
          rightSlot={<ArbiscanButton kind="tx" value={normalizedHash} chainId={chainId} />}
        />
        {isNotFound ? (
          isWaitingForIndexing ? (
            <Panel className="p-6">
              <div
                className="flex flex-col items-center px-5 py-14 text-center"
                role="status"
                aria-live="polite"
              >
                <div
                  className="mb-4 flex h-10 w-10 items-center justify-center border border-brand-peach/35 bg-brand-peach/10"
                  aria-hidden="true"
                >
                  <span className="h-4 w-4 animate-spin rounded-full border-2 border-brand-peach/30 border-t-brand-peach" />
                </div>
                <p className="text-base font-semibold text-content-primary">
                  Waiting for transaction to be indexed
                </p>
                <p className="mx-auto mt-2 max-w-md text-sm text-content-secondary">
                  Transaction{' '}
                  <span className="font-mono text-content-primary">
                    {shortAddress(normalizedHash)}
                  </span>{' '}
                  is not in the indexed Plether Perps history on {chain.name} yet. This page will
                  load automatically as soon as it is indexed.
                </p>
                <div className="mt-4 inline-flex items-center gap-2 font-mono text-xs text-content-tertiary">
                  <span
                    className="h-1.5 w-1.5 animate-pulse rounded-full bg-brand-peach"
                    aria-hidden="true"
                  />
                  <span>
                    Checking automatically
                    {waitElapsedSeconds > 0 ? ` · ${String(waitElapsedSeconds)}s` : ''}
                  </span>
                </div>
              </div>
            </Panel>
          ) : (
            <Panel className="p-6">
              <div className="px-5 py-14 text-center">
                <p className="text-base font-semibold text-content-primary">
                  No Plether Perps execution indexed for this transaction
                </p>
                <p className="mx-auto mt-2 max-w-md text-sm text-content-secondary">
                  Transaction {shortAddress(normalizedHash)} was not found in the indexed Plether
                  Perps history on {chain.name}. It may belong to another contract or still be
                  indexing.
                </p>
                <button
                  type="button"
                  onClick={handleRestartIndexingWait}
                  className="mt-5 border border-brand-border/40 bg-surface-raised px-4 py-2 text-xs font-semibold text-content-primary transition-colors hover:border-brand-peach hover:text-brand-peach"
                >
                  Keep waiting
                </button>
              </div>
            </Panel>
          )
        ) : (
          <ErrorState
            title="Unable to load transaction receipt"
            message={txQuery.error.message}
            onRetry={() => {
              void txQuery.refetch()
            }}
          />
        )}
      </div>
    )
  }

  if (!selectedEvent) {
    if (!hasAnyProtocolData) {
      return (
        <div className="space-y-4">
          <PageBreadcrumbBar items={txCrumbs} />
          <EmptyState
            title="No execution events"
            message="This transaction does not contain any decoded Perps trade events."
          />
        </div>
      )
    }

    const firstProtectedOrder = finalizedOrders.find((order) => order.orderProtections != null)
    const kindLabel =
      txData?.txKind === 'batch_finalization'
        ? `Batch Finalization (${String(finalizedOrders.length)} orders)`
        : txData?.txKind === 'order_finalization'
          ? 'Order Finalization'
          : txData?.txKind === 'order_commit'
            ? committedOrders.length > 1
              ? `Order Commits (${String(committedOrders.length)} orders)`
              : 'Order Commit'
            : txData?.txKind === 'lp_settlement'
              ? 'LP Epoch Settlement'
              : txData?.txKind === 'lp_vault_tx'
                ? 'LP Vault Activity'
                : txData?.txKind === 'protection_tx'
                  ? 'TP/SL Protection'
                  : txData?.txKind === 'sponsored_tx'
                    ? 'Sponsored UserOperation'
                    : 'Protocol Transaction'

    const hasAllFailedOrders =
      finalizedOrders.length > 0 &&
      finalizedOrders.every((o) => o.terminalStatus.toLowerCase() !== 'executed')
    const hasTriggeredProtection = protectionActions.some(
      (a) => a.eventName === 'PositionProtectionTriggered',
    )
    const nonTradeBannerTone: StatusTone = lpSettlement
      ? 'ready'
      : hasTriggeredProtection
        ? 'blocked'
        : hasAllFailedOrders
          ? 'degraded'
          : finalizedOrders.length > 0 || committedOrders.length > 0
            ? 'live'
            : lpVaultActions.length > 0
              ? 'ready'
              : sponsoredOperation
                ? sponsoredOperation.success
                  ? 'live'
                  : 'blocked'
                : 'unknown'

    return (
      <div className="space-y-6">
        <PageBreadcrumbBar items={txCrumbs} />

        <DataFreshnessBanner
          tone={nonTradeBannerTone}
          statusLabel={kindLabel}
          networkName={chain.name}
          isTestnet={chain.isTestnet}
          releaseVersion={releaseVersion}
          blockNumber={blockNumber ? Number(blockNumber) : null}
          observedAt={occurredAt}
          note={`Transaction ${shortAddress(normalizedHash)}`}
        />

        <Panel className="space-y-4 p-5 sm:p-6">
          <p className="text-xs font-semibold uppercase tracking-[0.14em] text-brand-peach">
            {kindLabel}
          </p>
          <div className="flex flex-wrap items-center gap-2">
            <h1 className="break-all font-mono text-base font-semibold text-content-primary sm:text-lg">
              {normalizedHash}
            </h1>
            <CopyButton value={normalizedHash} ariaLabel={`Copy ${normalizedHash}`} />
            <ArbiscanButton kind="tx" value={normalizedHash} chainId={chainId} />
          </div>
          <div className="grid gap-4 border-t border-brand-border/20 pt-4 text-xs sm:grid-cols-3">
            <div>
              <span className="text-content-tertiary">Executor / Keeper</span>
              <div className="mt-1 font-mono text-sm">
                {executorAddress ? (
                  <Link
                    to={`/keepers/${executorAddress.toLowerCase()}`}
                    className="inline-flex items-center gap-2 text-brand-peach hover:underline"
                  >
                    <AddressAvatar address={executorAddress} size={18} />
                    {shortAddress(executorAddress)}
                  </Link>
                ) : (
                  <span className="text-content-tertiary">—</span>
                )}
              </div>
            </div>
            <div>
              <span className="text-content-tertiary">Block</span>
              <div className="mt-1 font-mono text-sm text-content-primary">
                {blockNumber ? `#${Number(blockNumber).toLocaleString('en-US')}` : '—'}
              </div>
            </div>
            <div>
              <span className="text-content-tertiary">Timestamp (UTC)</span>
              <div className="mt-1 font-mono text-sm text-content-primary">
                {occurredAt ? formatUtc(occurredAt) : '—'}
              </div>
            </div>
          </div>
        </Panel>

        {lpSettlement ? <TxLpSettlementPanel settlement={lpSettlement} /> : null}
        {lpVaultActions.length > 0 ? <LpVaultActivityPanel actions={lpVaultActions} /> : null}
        {protectionActions.length > 0 ? (
          <TxProtectionActionsPanel actions={protectionActions} />
        ) : null}
        {committedOrders.length > 0 ? <CommittedOrdersPanel orders={committedOrders} /> : null}
        <OrderFailureDiagnosisPanel
          finalizedOrders={finalizedOrders}
          fallbackOracleUpdateId={batchSummary?.oracleUpdateId}
        />
        {sponsoredOperation ? <SponsoredOperationPanel op={sponsoredOperation} /> : null}
        <TransactionTracePanel
          txHash={normalizedHash}
          tradingAccountAddress={sponsoredOperation?.sender ?? null}
          autoLoad={sponsoredOperation?.success === false}
        />
        {finalizedOrders.length > 0 ? (
          <OrderTimingTimelinePanel
            finalizedOrders={finalizedOrders}
            activeOrderId={null}
            batchSummary={batchSummary}
            latencyBenchmark={latencyBenchmark}
            fallbackFinalizedAt={occurredAt}
            fallbackFinalizedBlock={blockNumber}
            txHash={normalizedHash}
            chainId={chainId}
            excludeExternalKeys={claimedExternalKeys}
          />
        ) : null}
        {firstProtectedOrder?.orderProtections ? (
          <OrderProtectionsChecklistPanel
            protections={firstProtectedOrder.orderProtections}
            side={firstProtectedOrder.side}
          />
        ) : null}
        <BatchFinalizationPanel
          batchSummary={batchSummary}
          finalizedOrders={finalizedOrders}
          chainId={chainId}
          activeOrderId={null}
          excludeExternalKeys={claimedExternalKeys}
        />
        <ProtocolEventTracePanel
          protocolEvents={protocolEvents}
          chainId={chainId}
          excludeExternalKeys={claimedExternalKeys}
        />
      </div>
    )
  }

  const walletActivity = tradeToWalletActivity(selectedEvent)
  const lowerActivityType = selectedEvent.activityType.toLowerCase()
  const isClose = lowerActivityType === 'close'
  const isOpen = lowerActivityType === 'open'
  const isLiquidation = lowerActivityType === 'liquidated'
  const isMarginOrFunding =
    lowerActivityType === 'add margin' ||
    lowerActivityType === 'deposit' ||
    lowerActivityType === 'withdraw' ||
    lowerActivityType === 'cleaned up expired order'
  const addMarginAction =
    selectedEvent.marginAction?.kind === 'add_margin' ? selectedEvent.marginAction : null
  const liquidation = isLiquidation ? selectedEvent.liquidation ?? null : null
  const validReceipt = deriveTradeBreakdown(walletActivity.execution, walletActivity.type) !== null
  const receipt = validReceipt ? walletActivity.execution?.receipt : undefined

  const remaining = unsigned(receipt?.postPositionSize)
  const margin = unsigned(receipt?.postPositionMarginAssets)
  const notional = unsigned(receipt?.executionNotionalAssets)
  const quantityDelta = unsigned(selectedEvent.sizeDelta)
  const liquidationNotional =
    unsigned(liquidation?.position.liquidationNotionalAssets) ??
    (isLiquidation &&
    quantityDelta !== null &&
    selectedEvent.price != null &&
    /^\d+$/.test(selectedEvent.price)
      ? (quantityDelta * BigInt(selectedEvent.price)) / 10n ** 20n
      : null)
  const effectiveNotional = notional ?? liquidationNotional
  const effectivePnlAssets =
    selectedEvent.pnlAssets ?? liquidation?.settlement.directionalPnlAssets ?? null
  const positionStatus = isLiquidation
    ? 'Liquidated (Flat)'
    : remaining === null
      ? 'Unavailable'
      : isClose
        ? remaining === 0n
          ? 'Fully closed'
          : 'Partially closed'
        : remaining > 0n
          ? 'Open'
          : 'Unavailable'

  const traderLabel = routeState?.traderLabel ?? shortAddress(selectedEvent.account)
  const effectiveOrderId =
    resolveEventOrderId(selectedEvent) ??
    (events.length === 1 &&
    finalizedOrders.length === 1 &&
    finalizedOrders[0].terminalStatus === 'Executed'
      ? finalizedOrders[0].orderId
      : null)
  const matchedFinalizedOrder =
    effectiveOrderId != null
      ? finalizedOrders.find((order) => order.orderId === effectiveOrderId) ?? null
      : null
  const selectedOracleUpdateId =
    selectedEvent.oracleUpdateId ??
    liquidation?.timing.oracleUpdateId ??
    matchedFinalizedOrder?.oracleUpdateId ??
    batchSummary?.oracleUpdateId ??
    null
  const selectedOrderProtections =
    selectedEvent.orderProtections ??
    (isOpen ? matchedFinalizedOrder?.orderProtections ?? null : null)
  const liquidationTotalCharge = unsigned(liquidation?.feeShare.totalChargeAssets)
  const liquidationKeeperBounty =
    unsigned(liquidation?.feeShare.keeperBountyAssets) ??
    unsigned(selectedEvent.keeperBountyAssets)
  const liquidationLpFee = unsigned(liquidation?.feeShare.lpFeeShareAssets)
  const liquidationProtoFee = unsigned(liquidation?.feeShare.protocolTreasuryFeeAssets)
  const liquidationCarry = unsigned(liquidation?.settlement.carryRealizedAssets)
  const liquidationReturnedFree = unsigned(liquidation?.settlement.returnedToFreeBalanceAssets)
  const liquidationBadDebt = unsigned(liquidation?.settlement.badDebtAssets)
  const liquidationEntryLev =
    liquidation?.position.entryLeverageX100 != null && liquidation.position.entryLeverageX100 > 0
      ? `${(liquidation.position.entryLeverageX100 / 100).toFixed(
          liquidation.position.entryLeverageX100 >= 10000 ? 1 : 2,
        )}×`
      : null

  const bannerTone: StatusTone = validReceipt
    ? 'ready'
    : isLiquidation
      ? 'blocked'
      : lowerActivityType === 'deposit'
        ? 'ready'
        : lowerActivityType === 'withdraw' || lowerActivityType === 'cleaned up expired order'
          ? 'degraded'
          : 'live'
  const bannerLabel = validReceipt
    ? 'Verified execution receipt'
    : isLiquidation
      ? 'On-chain liquidation'
      : lowerActivityType === 'add margin'
        ? 'Position margin top-up'
        : lowerActivityType === 'deposit'
          ? 'Clearinghouse deposit'
          : lowerActivityType === 'withdraw'
            ? 'Clearinghouse withdrawal'
            : lowerActivityType === 'cleaned up expired order'
              ? 'Expired order cleanup'
              : 'Indexed transaction'

  const matchedPosition = matchPositionForTrade(exposureQuery.data, {
    id: selectedEvent.id,
    txHash: selectedEvent.txHash,
    blockNumber: selectedEvent.blockNumber,
    occurredAt: selectedEvent.occurredAt,
    orderId: effectiveOrderId,
    side: selectedEvent.side,
  })
  const positionHref = matchedPosition
    ? positionPath(selectedEvent.account, matchedPosition.positionId)
    : `/wallets/${selectedEvent.account.toLowerCase()}?tab=exposure`
  const pageOrigin =
    typeof window !== 'undefined' && window.location.origin.startsWith('http')
      ? window.location.origin
      : 'https://insights.plether.com'
  const selectedLogIndex = extractLogIndex(selectedEvent.id)
  const txShareUrl =
    events.length > 1 && selectedLogIndex
      ? `${pageOrigin}/tx/${normalizedHash}?log=${encodeURIComponent(selectedLogIndex)}`
      : `${pageOrigin}/tx/${normalizedHash}`

  return (
    <div ref={receiptTopRef} className="space-y-6">
      <PageBreadcrumbBar
        items={txCrumbs}
        rightSlot={
          <BreadcrumbActionLink to={positionHref}>
            {matchedPosition ? 'Position lifecycle →' : 'Market exposure →'}
          </BreadcrumbActionLink>
        }
      />

      <DataFreshnessBanner
        tone={bannerTone}
        statusLabel={bannerLabel}
        networkName={chain.name}
        isTestnet={chain.isTestnet}
        releaseVersion={releaseVersion}
        blockNumber={blockNumber}
        observedAt={occurredAt}
        note={`Transaction ${shortAddress(normalizedHash)}`}
      />

      <Panel className="p-5 sm:p-6">
        <div className="flex flex-wrap items-start justify-between gap-4">
          <div className="min-w-0 space-y-2">
            <div className="flex flex-wrap items-center gap-2.5">
              <p className="text-xs font-semibold uppercase tracking-[0.14em] text-brand-peach">
                Transaction Breakdown
              </p>
              <StatusPill
                tone={activityTone(selectedEvent.activityType)}
                label={selectedEvent.activityType}
              />
              {selectedEvent.side ? (
                <span
                  className={`font-mono text-xs font-semibold uppercase ${
                    selectedEvent.side === 'long'
                      ? 'text-positive'
                      : selectedEvent.side === 'short'
                        ? 'text-brand-orange'
                        : 'text-content-tertiary'
                  }`}
                >
                  {selectedEvent.side} · PLXY-PERP
                </span>
              ) : null}
            </div>
            <div className="flex flex-wrap items-center gap-2">
              <h1 className="break-all font-mono text-base font-semibold text-content-primary sm:text-lg">
                {normalizedHash}
              </h1>
              <CopyButton value={normalizedHash} ariaLabel={`Copy ${normalizedHash}`} />
              <ArbiscanButton kind="tx" value={normalizedHash} chainId={chainId} />
            </div>
          </div>
          <div className="flex flex-col items-start gap-2 sm:items-end">
            <div className="flex items-center gap-2">
              {isClose && selectedEvent.pnlAssets != null ? (
                <ShareCardModal
                  shareUrl={txShareUrl}
                  cards={[
                    {
                      id: `trade-${selectedEvent.id}`,
                      label: 'Closed Position PnL',
                      data: {
                        kind: 'trade',
                        traderLabel,
                        account: selectedEvent.account,
                        networkName: chain.name,
                        releaseVersion,
                        market: 'PLXY-PERP',
                        side:
                          selectedEvent.side === 'long' || selectedEvent.side === 'short'
                            ? selectedEvent.side
                            : null,
                        realizedPnlAssets: selectedEvent.pnlAssets,
                        price: selectedEvent.price ?? null,
                        sizeDelta: selectedEvent.sizeDelta ?? null,
                        notionalAssets:
                          receipt?.executionNotionalAssets ?? selectedEvent.amountAssets ?? null,
                        occurredAt: selectedEvent.occurredAt,
                        txHash: selectedEvent.txHash,
                      },
                    },
                  ]}
                />
              ) : selectedEvent.activityType === 'Open' ? (
                <ShareCardModal
                  shareUrl={txShareUrl}
                  cards={[
                    {
                      id: `open-${selectedEvent.id}`,
                      label: 'Opened Position Receipt',
                      data: {
                        kind: 'open_trade',
                        traderLabel,
                        account: selectedEvent.account,
                        networkName: chain.name,
                        releaseVersion,
                        market: 'PLXY-PERP',
                        side:
                          selectedEvent.side === 'long' || selectedEvent.side === 'short'
                            ? selectedEvent.side
                            : null,
                        price: selectedEvent.price ?? null,
                        sizeDelta: selectedEvent.sizeDelta ?? null,
                        notionalAssets:
                          receipt?.executionNotionalAssets ?? selectedEvent.amountAssets ?? null,
                        occurredAt: selectedEvent.occurredAt,
                        txHash: selectedEvent.txHash,
                      },
                    },
                  ]}
                />
              ) : null}
            </div>
            <div className="text-left sm:text-right">
              <p className="text-xs text-content-tertiary">Executed at</p>
              <p className="mt-0.5 font-mono text-sm text-content-primary">
                {formatUtc(selectedEvent.occurredAt)}
              </p>
            </div>
          </div>
        </div>

        <div className="mt-5 grid gap-3 border-t border-brand-border/20 pt-4 text-xs sm:grid-cols-2 lg:grid-cols-4">
          <div>
            <span className="text-content-tertiary">Trading Account</span>
            <div className="mt-1">
              <TraderIdentity
                address={selectedEvent.account}
                discordUsername={
                  routeState?.traderLabel?.startsWith('@') ? routeState.traderLabel : undefined
                }
                avatarSize={18}
              />
            </div>
          </div>
          <div>
            <span className="text-content-tertiary">Block</span>
            <div className="mt-1 font-mono text-sm text-content-primary">
              {Number(selectedEvent.blockNumber).toLocaleString('en-US')}
            </div>
          </div>
          <div>
            <span className="text-content-tertiary">
              {isLiquidation
                ? liquidation?.timing.positionOpenTxHash
                  ? 'Origin Position'
                  : 'Execution Mode'
                : addMarginAction
                  ? 'Origin Position'
                  : lowerActivityType === 'deposit' || lowerActivityType === 'withdraw'
                    ? 'Settlement Asset'
                    : 'Order ID'}
            </span>
            <div className="mt-1 font-mono text-sm text-content-primary">
              {isLiquidation ? (
                liquidation?.timing.positionOpenTxHash ? (
                  <Link
                    to={`/tx/${liquidation.timing.positionOpenTxHash.toLowerCase()}`}
                    className="text-brand-peach hover:underline"
                    title={liquidation.timing.positionOpenTxHash}
                  >
                    {liquidation.timing.positionOpenOrderId
                      ? `Opened #${liquidation.timing.positionOpenOrderId}`
                      : shortAddress(liquidation.timing.positionOpenTxHash)}
                  </Link>
                ) : liquidation?.batch?.isBatch ? (
                  `Batch (${String(liquidation.batch.liquidatedCount)}/${String(liquidation.batch.totalItems)})`
                ) : (
                  'Permissionless'
                )
              ) : addMarginAction ? (
                <Link
                  to={`/tx/${addMarginAction.openTxHash.toLowerCase()}`}
                  className="text-brand-peach hover:underline"
                  title={addMarginAction.openTxHash}
                >
                  {addMarginAction.openOrderId
                    ? `Opened #${addMarginAction.openOrderId}`
                    : shortAddress(addMarginAction.openTxHash)}
                </Link>
              ) : lowerActivityType === 'deposit' || lowerActivityType === 'withdraw' ? (
                'USDG'
              ) : (
                selectedEvent.orderId ?? (validReceipt ? walletActivity.execution?.orderId : '—')
              )}
            </div>
          </div>
          <div>
            <span className="text-content-tertiary">Executor / Keeper</span>
            <div className="mt-1 font-mono text-sm">
              {executorAddress ? (
                <Link
                  to={`/keepers/${executorAddress.toLowerCase()}`}
                  className="inline-flex items-center gap-2 text-brand-peach hover:underline"
                >
                  <AddressAvatar address={executorAddress} size={18} />
                  {shortAddress(executorAddress)}
                </Link>
              ) : (
                <span className="text-content-tertiary">—</span>
              )}
            </div>
          </div>
        </div>
      </Panel>

      {events.length > 1 ? (
        <section aria-label="Events in transaction" className="space-y-2">
          <p className="text-xs font-medium text-content-secondary">
            Events in this transaction ({events.length})
          </p>
          <SlidingGroup role="group" aria-label="Choose an event" className="flex flex-wrap gap-2">
            {events.map((ev, index) => {
              const evLog = extractLogIndex(ev.id)
              const active = ev.id === selectedEvent.id
              return (
                <button
                  key={ev.id}
                  aria-pressed={active}
                  type="button"
                  onClick={() => {
                    if (evLog) {
                      setSearchParams({ log: evLog }, { replace: true })
                    }
                  }}
                  className={`cursor-pointer border px-3 py-1.5 text-xs font-semibold transition-colors ${
                    active
                      ? 'border-transparent text-brand-peach'
                      : 'border-brand-border/35 text-content-secondary hover:border-brand-peach/50 hover:text-content-primary'
                  }`}
                >
                  #{index + 1} {ev.activityType}
                  {ev.side ? ` · ${ev.side.toUpperCase()}` : ''}
                  {evLog ? ` (log ${evLog})` : ''}
                </button>
              )
            })}
          </SlidingGroup>
        </section>
      ) : null}

      {/* Unified Execution Fill Summary Panel (or dedicated Margin/Funding Hero) */}
      {isMarginOrFunding ? (
        <MarginActionHeroPanel event={selectedEvent} />
      ) : (
      <Panel className="overflow-hidden">
        <div className="flex flex-wrap items-end justify-between gap-4 p-4 sm:p-6">
          <div>
            <p className="text-xs font-semibold uppercase tracking-[0.14em] text-brand-peach">
              {isLiquidation ? 'Liquidated Exposure' : 'Executed Exposure'}
            </p>
            <p className="mt-1 font-mono text-3xl font-bold tracking-tight tabular-nums text-content-primary sm:text-4xl">
              {effectiveNotional !== null
                ? formatAssets(effectiveNotional.toString())
                : !isLiquidation && selectedEvent.amountAssets
                  ? formatCompactAssets(selectedEvent.amountAssets)
                  : 'Unavailable'}
            </p>
            <p className="mt-1 font-mono text-xs text-content-tertiary">
              {isLiquidation
                ? [
                    liquidation?.timing.oracleToLiquidationSeconds != null
                      ? `Oracle → liquidate: ${String(liquidation.timing.oracleToLiquidationSeconds)}s${
                          liquidation.timing.liquidationStalenessLimitSeconds != null
                            ? ` / ${String(liquidation.timing.liquidationStalenessLimitSeconds)}s cap`
                            : ''
                        }`
                      : null,
                    liquidation?.timing.holdDurationSeconds != null
                      ? `Held ${formatDurationCompact(liquidation.timing.holdDurationSeconds)}`
                      : null,
                    liquidationTotalCharge !== null
                      ? `Penalty: ${formatCompactAssets(liquidationTotalCharge.toString())}`
                      : null,
                  ]
                    .filter(Boolean)
                    .join(' · ') || 'Permissionless on-chain liquidation'
                : selectedEvent.latencySeconds != null
                  ? `Commit → fill: ${String(selectedEvent.latencySeconds)}s${
                      matchedFinalizedOrder?.latencyPercentile != null
                        ? ` (P${String(matchedFinalizedOrder.latencyPercentile)})`
                        : ''
                    }`
                  : 'Settled in USDG'}
            </p>
          </div>

          <div className="text-left font-mono sm:text-right">
            <p className="text-xs text-content-tertiary">
              {isLiquidation ? 'Liquidation Price' : 'Execution Price'}
            </p>
            <p className="mt-1 text-2xl font-bold tabular-nums text-content-primary">
              {selectedEvent.price ? (
                <OraclePriceLink updateId={selectedOracleUpdateId}>
                  {formatPrice(selectedEvent.price)}
                </OraclePriceLink>
              ) : (
                'Unavailable'
              )}
            </p>
            <p className="mt-0.5 text-xs text-content-tertiary">
              {isLiquidation && liquidation?.position.entryPrice
                ? `Entry ${formatPrice(liquidation.position.entryPrice)}${
                    liquidation.position.priceMoveBps != null
                      ? ` (${liquidation.position.priceMoveBps > 0 ? '+' : ''}${liquidation.position.priceMoveBps.toFixed(1)} bps)`
                      : ''
                  }`
                : selectedEvent.oracleFrozen
                  ? 'Executed with frozen oracle mark'
                  : 'Final verified PLXY mark'}
            </p>
          </div>
        </div>

        <dl className="grid grid-cols-1 divide-y divide-brand-border/15 border-t border-brand-border/20 bg-app-bg/35 sm:grid-cols-2 sm:divide-x sm:divide-y-0">
          <div className="px-4 py-3.5 sm:px-6">
            <dt className="text-xs text-content-tertiary">
              {isClose
                ? 'Quantity closed'
                : isOpen
                  ? 'Quantity added'
                  : isLiquidation
                    ? 'Quantity liquidated'
                    : 'Quantity'}
            </dt>
            <dd className="mt-1 font-mono text-lg font-bold tabular-nums text-content-primary">
              {quantityDelta !== null ? formatPlxyQuantity(selectedEvent.sizeDelta) : 'Unavailable'}
            </dd>
            <p className="mt-0.5 font-mono text-[11px] text-content-tertiary">
              {selectedEvent.side
                ? `${selectedEvent.side.toUpperCase()} exposure${
                    liquidationEntryLev ? ` · ${liquidationEntryLev} entry lev` : ''
                  }`
                : 'Position size delta'}
            </p>
          </div>

          <div className="px-4 py-3.5 sm:px-6">
            {effectivePnlAssets != null ? (
              <>
                <dt className="text-xs text-content-tertiary">Directional realized PnL</dt>
                <dd
                  className={`mt-1 font-mono text-lg font-bold tabular-nums ${
                    effectivePnlAssets.startsWith('-')
                      ? 'text-brand-orange'
                      : effectivePnlAssets === '0'
                        ? 'text-content-primary'
                        : 'text-positive'
                  }`}
                >
                  {formatSignedAssets(effectivePnlAssets)}
                </dd>
                <p className="mt-0.5 font-mono text-[11px] text-content-tertiary">
                  {isLiquidation
                    ? [
                        liquidationTotalCharge !== null
                          ? `Penalty: ${formatCompactAssets(liquidationTotalCharge.toString())}`
                          : selectedEvent.keeperBountyAssets
                            ? `Keeper bounty: ${formatCompactAssets(selectedEvent.keeperBountyAssets)}`
                            : null,
                        liquidationReturnedFree !== null
                          ? `Returned: ${formatCompactAssets(liquidationReturnedFree.toString())}`
                          : null,
                      ]
                        .filter(Boolean)
                        .join(' · ') || 'Before carry & liquidation penalty'
                    : 'Before fees, VPI & adjustments'}
                </p>
              </>
            ) : (
              <>
                <dt className="text-xs text-content-tertiary">
                  {isLiquidation ? 'Position after liquidation' : 'Position after fill'}
                </dt>
                <dd
                  className={`mt-1 font-mono text-lg font-bold ${
                    positionStatus === 'Open'
                      ? 'text-positive'
                      : isLiquidation
                        ? 'text-brand-orange'
                        : 'text-content-primary'
                  }`}
                >
                  {positionStatus}
                </dd>
                <p className="mt-0.5 font-mono text-[11px] text-content-tertiary">
                  {isLiquidation && liquidationReturnedFree !== null
                    ? `Returned to free balance: ${formatAssets(liquidationReturnedFree.toString())}`
                    : isLiquidation && selectedEvent.keeperBountyAssets
                      ? `Keeper bounty: ${formatCompactAssets(selectedEvent.keeperBountyAssets)}`
                      : margin !== null
                        ? `Margin: ${formatAssets(margin.toString())}`
                        : 'Post-execution position state'}
                </p>
              </>
            )}
          </div>
        </dl>
      </Panel>
      )}

      {isLiquidation && liquidation ? (
        <LiquidationTimingTimelinePanel
          liquidation={liquidation}
          side={selectedEvent.side}
          executionPrice={selectedEvent.price}
          oracleUpdateId={selectedOracleUpdateId}
          oracleFrozen={selectedEvent.oracleFrozen}
          occurredAt={selectedEvent.occurredAt}
          blockNumber={selectedEvent.blockNumber}
          executorAddress={executorAddress}
        />
      ) : null}

      {finalizedOrders.length > 0 ? (
        <OrderTimingTimelinePanel
          finalizedOrders={finalizedOrders}
          activeOrderId={effectiveOrderId}
          batchSummary={batchSummary}
          latencyBenchmark={latencyBenchmark}
          fallbackFinalizedAt={occurredAt}
          fallbackFinalizedBlock={blockNumber}
          txHash={normalizedHash}
          chainId={chainId}
          excludeExternalKeys={claimedExternalKeys}
        />
      ) : null}

      {selectedOrderProtections ? (
        <OrderProtectionsChecklistPanel
          protections={selectedOrderProtections}
          side={selectedEvent.side}
        />
      ) : null}

      <OrderFailureDiagnosisPanel
        finalizedOrders={finalizedOrders}
        fallbackOracleUpdateId={batchSummary?.oracleUpdateId}
      />

      {isMarginOrFunding ? (
        <MarginActionBreakdownPanel event={selectedEvent} positionHref={positionHref} />
      ) : (
      <div className="grid gap-6 lg:grid-cols-12">
        <Panel className="p-5 sm:p-6 lg:col-span-7">
          <h2 className="text-base font-semibold text-content-primary">
            {isLiquidation
              ? 'Liquidation fee share & account settlement'
              : 'Execution result & account change'}
          </h2>
          <p className="mt-1 text-xs leading-5 text-content-secondary">
            {isLiquidation
              ? 'Exact 6-decimal USDG penalty split across keeper, HousePool LPs, and protocol treasury, plus collateral settlement reconciliation.'
              : 'Full 6-decimal USDG reconciliation for this single execution. Other opens, increases, and closes appear on their own transaction events.'}
          </p>
          <div className="mt-5">
            {isOpen || isClose ? (
              <TradeBreakdownDetails item={walletActivity} />
            ) : isLiquidation && liquidation ? (
              <LiquidationBreakdownDetails liquidation={liquidation} />
            ) : (
              <dl className="text-sm">
                <DetailRow label="Event type">{selectedEvent.activityType}</DetailRow>
                <DetailRow label="Amount">{formatCompactAssets(selectedEvent.amountAssets)}</DetailRow>
                <DetailRow label="Realized PnL">
                  {selectedEvent.pnlAssets != null ? (
                    <Pnl value={selectedEvent.pnlAssets} />
                  ) : (
                    '—'
                  )}
                </DetailRow>
                {selectedEvent.keeperBountyAssets ? (
                  <DetailRow label="Liquidation keeper bounty">
                    {formatCompactAssets(selectedEvent.keeperBountyAssets)}
                  </DetailRow>
                ) : null}
              </dl>
            )}
          </div>
        </Panel>

        <div className="space-y-6 lg:col-span-5">
          <Panel className="p-5 sm:p-6">
            <h2 className="text-base font-semibold text-content-primary">Execution details</h2>
            <dl className="mt-3 text-sm">
              <DetailRow label="Action">
                {isClose
                  ? 'Close'
                  : isOpen
                    ? 'Open / increase'
                    : isLiquidation
                      ? 'Forced liquidation'
                      : selectedEvent.activityType}
              </DetailRow>
              <DetailRow label="Market">PLXY-PERP</DetailRow>
              <DetailRow label="Position side">
                {selectedEvent.side?.toUpperCase() ?? 'Unavailable'}
              </DetailRow>
              {isLiquidation ? (
                <>
                  <DetailRow label="Execution path">
                    {liquidation?.batch?.isBatch
                      ? `Permissionless batch (#${String((liquidation.batch.batchIndex ?? 0) + 1)} of ${String(liquidation.batch.totalItems)})`
                      : 'Permissionless (keeper)'}
                  </DetailRow>
                  {liquidation?.timing.positionOpenTxHash ? (
                    <DetailRow label="Origin open tx">
                      <Link
                        to={`/tx/${liquidation.timing.positionOpenTxHash.toLowerCase()}`}
                        className="font-mono text-brand-peach hover:underline"
                      >
                        {liquidation.timing.positionOpenOrderId
                          ? `Order #${liquidation.timing.positionOpenOrderId}`
                          : shortAddress(liquidation.timing.positionOpenTxHash)}
                      </Link>
                    </DetailRow>
                  ) : null}
                </>
              ) : (
                <DetailRow label="Order ID">
                  <span className="font-mono">
                    {selectedEvent.orderId ?? (validReceipt ? walletActivity.execution?.orderId : 'Unavailable')}
                  </span>
                </DetailRow>
              )}
              {isLiquidation && liquidation?.position.entryPrice ? (
                <DetailRow label="Entry PLXY price">
                  <span className="font-mono">
                    {formatPrice(liquidation.position.entryPrice)}
                    {liquidation.position.priceMoveBps != null ? (
                      <span
                        className={`ml-1.5 text-xs ${
                          liquidation.position.priceMoveBps < 0
                            ? 'text-brand-orange'
                            : 'text-positive'
                        }`}
                      >
                        ({liquidation.position.priceMoveBps > 0 ? '+' : ''}
                        {liquidation.position.priceMoveBps.toFixed(1)} bps)
                      </span>
                    ) : null}
                  </span>
                </DetailRow>
              ) : null}
              <DetailRow label={isLiquidation ? 'Liquidation PLXY price' : 'Final PLXY price'}>
                {selectedEvent.price ? (
                  <OraclePriceLink updateId={selectedOracleUpdateId} className="font-mono">
                    {formatPrice(selectedEvent.price)}
                  </OraclePriceLink>
                ) : (
                  <span className="font-mono">—</span>
                )}
              </DetailRow>
              <DetailRow
                label={
                  isClose
                    ? 'Quantity closed'
                    : isLiquidation
                      ? 'Quantity liquidated'
                      : 'Quantity added'
                }
              >
                <ExactPlxy value={quantityDelta} />
              </DetailRow>
              <DetailRow label={isLiquidation ? 'Liquidated exposure' : 'Executed exposure'}>
                {effectiveNotional === null ? (
                  'Unavailable'
                ) : (
                  <ExactUsdgAmount value={effectiveNotional} />
                )}
              </DetailRow>
              {isLiquidation && liquidationTotalCharge !== null ? (
                <DetailRow label="Total liquidation charge">
                  <span className="inline-flex flex-wrap items-baseline justify-end gap-1.5">
                    <ExactUsdgAmount value={liquidationTotalCharge} />
                    {liquidation?.feeShare.effectiveChargeBps != null ? (
                      <span className="font-mono text-xs text-content-tertiary">
                        ({liquidation.feeShare.effectiveChargeBps.toFixed(2)} bps)
                      </span>
                    ) : null}
                  </span>
                </DetailRow>
              ) : null}
              {isLiquidation && liquidationKeeperBounty !== null ? (
                <DetailRow label="Keeper bounty">
                  <ExactUsdgAmount value={liquidationKeeperBounty} />
                </DetailRow>
              ) : null}
              {isLiquidation && liquidationLpFee !== null ? (
                <DetailRow label="HousePool LP fee share">
                  <ExactUsdgAmount value={liquidationLpFee} />
                </DetailRow>
              ) : null}
              {isLiquidation && liquidationProtoFee !== null ? (
                <DetailRow label="Protocol treasury share">
                  <ExactUsdgAmount value={liquidationProtoFee} />
                </DetailRow>
              ) : null}
              {isLiquidation && liquidationCarry !== null ? (
                <DetailRow label="Accrued carry realized">
                  <ExactUsdgAmount value={liquidationCarry} />
                </DetailRow>
              ) : null}
              {isLiquidation && liquidation?.timing.oracleToLiquidationSeconds != null ? (
                <DetailRow label="Oracle → liquidate lag">
                  <span className="font-mono">
                    {String(liquidation.timing.oracleToLiquidationSeconds)}s
                    {liquidation.timing.liquidationStalenessLimitSeconds != null
                      ? ` / ${String(liquidation.timing.liquidationStalenessLimitSeconds)}s cap`
                      : ''}
                  </span>
                </DetailRow>
              ) : null}
              {isLiquidation && liquidation?.timing.holdDurationSeconds != null ? (
                <DetailRow label="Position hold duration">
                  <span className="font-mono">
                    {formatDurationCompact(liquidation.timing.holdDurationSeconds)}
                  </span>
                </DetailRow>
              ) : null}
              {!isLiquidation && selectedEvent.latencySeconds != null ? (
                <DetailRow label="Execution latency">
                  {`${String(selectedEvent.latencySeconds)}s`}
                </DetailRow>
              ) : null}
            </dl>
          </Panel>

          <Panel className="p-5 sm:p-6">
            <h2 className="text-base font-semibold text-content-primary">
              Position after execution
            </h2>
            <dl className="mt-3 text-sm">
              <DetailRow label="Status">{positionStatus}</DetailRow>
              {isLiquidation ? (
                <>
                  <DetailRow label="Post-liquidation size">
                    <ExactPlxy value={0n} />
                  </DetailRow>
                  <DetailRow label="Post-liquidation margin">
                    <ExactUsdgAmount value={0n} />
                  </DetailRow>
                  {liquidationReturnedFree !== null ? (
                    <DetailRow label="Returned to free balance">
                      <ExactUsdgAmount value={liquidationReturnedFree} signed />
                    </DetailRow>
                  ) : null}
                  {liquidationBadDebt !== null ? (
                    <DetailRow label="HousePool bad debt">
                      {liquidationBadDebt === 0n ? (
                        <span className="font-mono text-positive">None (0.00 USDG)</span>
                      ) : (
                        <ExactUsdgAmount value={-liquidationBadDebt} signed tone="total" />
                      )}
                    </DetailRow>
                  ) : null}
                </>
              ) : remaining !== null && remaining > 0n ? (
                <>
                  <DetailRow label="Position quantity">
                    <ExactPlxy value={remaining} />
                  </DetailRow>
                  <DetailRow label="Position margin">
                    {margin === null ? 'Unavailable' : <ExactUsdgAmount value={margin} />}
                  </DetailRow>
                </>
              ) : null}
            </dl>
            <div className="mt-4 flex flex-wrap items-center justify-between gap-3 border-t border-brand-border/20 pt-3">
              <div className="space-y-0.5">
                <Link
                  to={positionHref}
                  className="inline-block text-sm font-semibold text-brand-peach hover:underline"
                >
                  {matchedPosition ? 'View full position lifecycle →' : 'View wallet market exposure →'}
                </Link>
                {matchedPosition ? (
                  <p className="font-mono text-xs text-content-tertiary">
                    {matchedPosition.side.toUpperCase()} · {matchedPosition.status} ·{' '}
                    {String(matchedPosition.fillCount)}{' '}
                    {matchedPosition.fillCount === 1 ? 'fill' : 'fills'} · held{' '}
                    {formatDurationCompact(matchedPosition.durationSeconds)}
                  </p>
                ) : null}
              </div>
              <Link
                to={`/wallets/${selectedEvent.account}`}
                className="text-xs font-semibold text-content-secondary hover:text-content-primary hover:underline"
              >
                Inspect full Trading Account →
              </Link>
            </div>
          </Panel>
        </div>
      </div>
      )}

      {sponsoredOperation ? <SponsoredOperationPanel op={sponsoredOperation} /> : null}
      <TransactionTracePanel
        txHash={normalizedHash}
        tradingAccountAddress={sponsoredOperation?.sender ?? null}
        autoLoad={sponsoredOperation?.success === false}
      />
      {protectionActions.length > 0 ? (
        <TxProtectionActionsPanel actions={protectionActions} />
      ) : null}
      {committedOrders.length > 0 ? <CommittedOrdersPanel orders={committedOrders} /> : null}
      {lpVaultActions.length > 0 ? <LpVaultActivityPanel actions={lpVaultActions} /> : null}

      {liquidationBatch && liquidationBatch.totalItems > 1 ? (
        <section aria-labelledby="tx-liq-batch-title" className="space-y-3">
          <div className="flex flex-wrap items-center justify-between gap-2">
            <div>
              <h2 id="tx-liq-batch-title" className="text-lg font-semibold text-content-primary">
                Liquidation batch manifest ({String(liquidationBatch.totalItems)} accounts evaluated)
              </h2>
              <p className="mt-0.5 text-xs text-content-tertiary">
                OrderRouter permissionless executeLiquidationBatch results across evaluated accounts
              </p>
            </div>
            <StatusPill
              tone={liquidationBatch.failedCount > 0 ? 'degraded' : 'ready'}
              label={`${String(liquidationBatch.liquidatedCount)}/${String(liquidationBatch.totalItems)} liquidated`}
            />
          </div>
          <Panel className="overflow-x-auto">
            <table className="w-full min-w-[620px] text-left text-xs">
              <thead className="border-b border-brand-border/25 bg-app-bg/40 text-[11px] uppercase tracking-[0.1em] text-content-tertiary">
                <tr>
                  <th scope="col" className="px-4 py-3">Index</th>
                  <th scope="col" className="px-4 py-3">Account</th>
                  <th scope="col" className="px-4 py-3">Outcome</th>
                  <th scope="col" className="px-4 py-3 text-right">Keeper Bounty</th>
                </tr>
              </thead>
              <tbody className="divide-y divide-brand-border/15">
                {liquidationBatch.items.map((item) => {
                  const isCurrent = item.account.toLowerCase() === selectedEvent.account.toLowerCase()
                  return (
                    <tr
                      key={`${String(item.index)}-${item.account}`}
                      className={isCurrent ? 'bg-brand-orange/10' : 'hover:bg-app-bg/35'}
                    >
                      <td className="px-4 py-2.5 font-mono text-content-secondary">
                        #{String(item.index + 1)}
                      </td>
                      <td className="px-4 py-2.5 font-mono">
                        <Link
                          to={`/wallets/${item.account.toLowerCase()}`}
                          className="text-brand-peach hover:underline"
                        >
                          {shortAddress(item.account)}
                        </Link>
                      </td>
                      <td className="px-4 py-2.5">
                        <StatusPill
                          tone={
                            item.result === 'Liquidated'
                              ? 'blocked'
                              : item.result === 'Failed'
                                ? 'degraded'
                                : 'unknown'
                          }
                          label={item.result}
                        />
                      </td>
                      <td className="px-4 py-2.5 text-right font-mono tabular-nums text-content-primary">
                        {formatAssets(item.keeperBountyAssets)}
                      </td>
                    </tr>
                  )
                })}
              </tbody>
            </table>
          </Panel>
        </section>
      ) : null}

      {lpSettlement ? <TxLpSettlementPanel settlement={lpSettlement} /> : null}

      <BatchFinalizationPanel
        batchSummary={batchSummary}
        finalizedOrders={finalizedOrders}
        chainId={chainId}
        activeOrderId={effectiveOrderId}
        excludeExternalKeys={claimedExternalKeys}
        onInspectOrder={(orderId) => {
          const order = finalizedOrders.find((o) => o.orderId === orderId)
          const orderAccount = order?.account?.toLowerCase()
          const match =
            events.find((ev) => resolveEventOrderId(ev) === orderId) ??
            (orderAccount
              ? events.find((ev) => ev.account.toLowerCase() === orderAccount)
              : undefined) ??
            (events.length === 1 ? events[0] : undefined)
          const idx = match ? extractLogIndex(match.id) : null
          if (idx) {
            setSearchParams({ log: idx }, { replace: true })
          }
          if (typeof receiptTopRef.current?.scrollIntoView === 'function') {
            receiptTopRef.current.scrollIntoView({ behavior: 'smooth', block: 'start' })
          }
        }}
      />

      <ProtocolEventTracePanel
        protocolEvents={protocolEvents}
        chainId={chainId}
        excludeExternalKeys={claimedExternalKeys}
      />
    </div>
  )
}
