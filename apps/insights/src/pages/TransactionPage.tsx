import { useI18n, type Translate } from '../i18n'
import { useMessages } from '../i18n/transaction'
import { useEffect, useRef, useState } from 'react'
import { Link, useLocation, useParams, useSearchParams } from 'react-router-dom'
import {
  TX_INDEXING_WAIT_TIMEOUT_MS,
  extractLogIndex,
  isTransactionNotFoundError,
  matchPositionForTrade,
  positionPath,
  tradeToWalletActivity,
  useTransaction,
  useWalletExposure,
  type ProtocolTradeRecord,
  type TransactionRouteState,
} from '../api'
import { AnalyticsPage } from '../components/AnalyticsPage'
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
import { isTxHash, shortAddress } from '../utils/format'
import { fillCard, selectTransactionEvent } from '../share/receipts'
import { networkInfo } from '../share/format'
import { deriveTradeBreakdown } from '../utils/tradeBreakdown'
import { ReceiptDetailRow as DetailRow } from '../components/ReceiptDetailRow'
import { SlidingGroup } from '../components/SlidingGroup'

function unsigned(value: string | null | undefined): bigint | null {
  return value != null && /^\d+$/.test(value) ? BigInt(value) : null
}

function ExactPlxy({ value }: { value: bigint | null }) {
  const i18n = useMessages()
  if (value === null) return <>{i18n.t('analytics.unit.unavailable')}</>
  const scale = 10n ** 18n
  const frac = (value % scale)
    .toString()
    .padStart(18, '0')
    .replace(/0{1,12}$/, '')
  const head = frac.slice(0, 2)
  const primary = i18n.fmt.fixed({ whole: value / scale, fraction: head, sign: '' }, 'decimal', true)
  const tail = i18n.fmt.number(BigInt(frac.slice(2)), { useGrouping: false, minimumIntegerDigits: frac.length - 2 })
  return (
    <span className="whitespace-nowrap font-mono tabular-nums text-content-primary">
      <span>{primary}</span>
      {tail ? <span className="text-xs text-content-tertiary">{tail}</span> : null}
      <span className="text-xs font-normal text-content-tertiary"> PLXY</span>
    </span>
  )
}

function activityTone(activityType: string): StatusTone {
  const lower = activityType.toLowerCase()
  if (lower === 'liquidated') return 'blocked'
  if (lower === 'cleaned up expired order') return 'degraded'
  return 'info'
}

function resolveEventOrderId(ev: ProtocolTradeRecord): string | null {
  return ev.orderId ?? ev.execution?.orderId ?? null
}

// Router state contains the original route and, optionally, a handle or contract name.
function transactionOrigin(t: Translate, state: TransactionRouteState | null) {
  const from = state?.from ?? '/execution'
  const [, page, id] = from.split('?')[0].split('/')
  switch (page) {
    case '':
      return { to: from, label: t('shell.pillar.overview') }
    case 'wallets':
      return { to: from, label: state?.traderLabel ?? state?.sourceName ?? shortAddress(id) }
    case 'keepers':
      return {
        to: from,
        label: id ? t('shell.title.keeper', { address: shortAddress(id) }) : t('shell.tab.keepers'),
      }
    case 'trading-accounts':
      return { to: from, label: id ? shortAddress(id) : t('shell.tab.accounts') }
    case 'sponsored':
      return { to: from, label: t('shell.tab.sponsored') }
    case 'liquidity':
      return { to: from, label: t('shell.pillar.liquidity') }
    case 'protocol':
      return { to: from, label: state?.sourceName ?? t('shell.compact.protocol') }
    default:
      return null
  }
}

export function TransactionPage() {
  const { t } = useI18n()
  const { txHash = '' } = useParams()
  const location = useLocation()
  const [searchParams, setSearchParams] = useSearchParams()
  const protocol = useProtocolContext()
  const receiptTopRef = useRef<HTMLDivElement>(null)

  const normalizedHash = txHash.trim().toLowerCase()
  const validHash = isTxHash(normalizedHash)
  const logParam = searchParams.get('log')

  const rawState = location.state as TransactionRouteState | null
  const routeState = !rawState?.trade || rawState.trade.txHash.toLowerCase() === normalizedHash ? rawState : null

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
  const i18n = useMessages(txData?.network.settlementAssetSymbol)
  const events: ProtocolTradeRecord[] = txData?.events.length
    ? txData.events
    : routeState?.trade
      ? [routeState.trade]
      : []
  const selectedEvent = selectTransactionEvent(events, logParam)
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
            { label: i18n.t('analytics.markets'), to: '/execution' },
            { label: i18n.t('analytics.transaction') },
          ]}
        />
        <ErrorState
          pageHeading
          title={i18n.t('transaction.invalidTransactionHash')}
          message={i18n.t('transaction.enterAComplete0xPrefixed66')}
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

  const origin = transactionOrigin(t, routeState)
  const txCrumbs = [
    { label: i18n.t('analytics.markets'), to: '/execution' },
    origin ?? { label: i18n.t('analytics.execution'), to: '/execution' },
    { label: i18n.t('transaction.txNormalizedhash', { normalizedHash: shortAddress(normalizedHash) }) },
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
                <h1 className="text-2xl text-content-primary sm:text-3xl">
                  {i18n.t('transaction.waitingForTransactionToBeIndexed')}
                </h1>
                <p className="mx-auto mt-2 max-w-md text-sm text-content-secondary">
                  {i18n.rich('transaction.transactionIsNotInTheIndexed', {
                    value: <span className="font-mono text-content-primary">{shortAddress(normalizedHash)}</span>,
                    name: chain.name,
                  })}
                </p>
                <div className="mt-4 inline-flex items-center gap-2 font-mono text-xs text-content-tertiary">
                  <span className="h-1.5 w-1.5 animate-pulse rounded-full bg-brand-peach" aria-hidden="true" />
                  <span>
                    {i18n.t('transaction.checkingAutomatically', {
                      state:
                        waitElapsedSeconds > 0
                          ? i18n.t('transaction.waitelapsedsecondsS', {
                              waitElapsedSeconds: i18n.fmt.number(waitElapsedSeconds),
                            })
                          : '',
                    })}
                  </span>
                </div>
              </div>
            </Panel>
          ) : (
            <Panel className="p-6">
              <div className="px-5 py-14 text-center">
                <h1 className="text-2xl text-content-primary sm:text-3xl">
                  {i18n.t('transaction.noPletherPerpsExecutionIndexedFor')}
                </h1>
                <p className="mx-auto mt-2 max-w-md text-sm text-content-secondary">
                  {i18n.t('transaction.transactionWasNotFoundInThe', {
                    normalizedHash: shortAddress(normalizedHash),
                    name: chain.name,
                  })}
                </p>
                <button
                  type="button"
                  onClick={handleRestartIndexingWait}
                  className="mt-5 border border-brand-border/40 bg-surface-raised px-4 py-2 text-xs font-semibold text-content-primary transition-colors hover:border-brand-peach hover:text-brand-peach"
                >
                  {i18n.t('transaction.keepWaiting')}
                </button>
              </div>
            </Panel>
          )
        ) : (
          <ErrorState
            pageHeading
            title={i18n.t('transaction.unableToLoadTransactionReceipt')}
            message={i18n.error(txQuery.error)}
            onRetry={() => {
              void txQuery.refetch()
            }}
          />
        )}
      </div>
    )
  }

  if (!selectedEvent && logParam != null) {
    return (
      <div className="space-y-4">
        <PageBreadcrumbBar items={txCrumbs} />
        <EmptyState
          pageHeading
          title={i18n.t('analytics.tradeReceiptUnavailable')}
          message={i18n.t('transaction.thisTransactionHasNoMatchingFill')}
        />
      </div>
    )
  }
  if (!selectedEvent) {
    if (!hasAnyProtocolData) {
      return (
        <div className="space-y-4">
          <PageBreadcrumbBar items={txCrumbs} />
          <EmptyState
            pageHeading
            title={i18n.t('transaction.noExecutionEvents')}
            message={i18n.t('transaction.thisTransactionDoesNotContainAny')}
          />
        </div>
      )
    }

    const firstProtectedOrder = finalizedOrders.find((order) => order.orderProtections != null)
    const kindLabel =
      txData?.txKind === 'batch_finalization'
        ? i18n.t('transaction.batchFinalizationOrders', { count: finalizedOrders.length })
        : txData?.txKind === 'order_finalization'
          ? i18n.t('transaction.orderFinalization')
          : txData?.txKind === 'order_commit'
            ? committedOrders.length > 1
              ? i18n.t('transaction.orderCommitsOrders', { count: committedOrders.length })
              : i18n.t('transaction.orderCommit')
            : txData?.txKind === 'lp_settlement'
              ? i18n.t('transaction.lpEpochSettlement')
              : txData?.txKind === 'lp_vault_tx'
                ? i18n.t('transaction.lpVaultActivity')
                : txData?.txKind === 'protection_tx'
                  ? i18n.t('transaction.tpSlProtection')
                  : txData?.txKind === 'sponsored_tx'
                    ? i18n.t('transaction.sponsoredUseroperation')
                    : i18n.t('transaction.protocolTransaction')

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
      <AnalyticsPage assetSymbol={i18n.assetSymbol} className="space-y-6">
        <PageBreadcrumbBar items={txCrumbs} />

        <DataFreshnessBanner
          tone={nonTradeBannerTone}
          statusLabel={kindLabel}
          networkName={chain.name}
          isTestnet={chain.isTestnet}
          releaseVersion={releaseVersion}
          blockNumber={blockNumber}
          observedAt={occurredAt}
          note={i18n.t('transaction.transaction', { normalizedHash: shortAddress(normalizedHash) })}
        />

        <Panel className="space-y-4 p-4 sm:p-6">
          <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
            {kindLabel}
          </p>
          <div className="flex flex-wrap items-center gap-2">
            <h1 className="break-all font-mono text-base font-semibold text-content-primary xl:text-xl">
              {normalizedHash}
            </h1>
            <CopyButton value={normalizedHash} ariaLabel={i18n.t('transaction.copy', { normalizedHash })} />
            <ArbiscanButton kind="tx" value={normalizedHash} chainId={chainId} />
          </div>
          <div className="grid gap-4 border-t border-brand-border/20 pt-4 text-xs sm:grid-cols-3">
            <div>
              <span className="text-content-tertiary">{i18n.t('transaction.executorKeeper')}</span>
              <div className="mt-1 font-mono text-sm">
                {executorAddress ? (
                  <Link
                    to={`/keepers/${executorAddress.toLowerCase()}`}
                    className="inline-flex items-center gap-2 text-brand-peach hover:underline"
                  >
                    <AddressAvatar address={executorAddress} />
                    {shortAddress(executorAddress)}
                  </Link>
                ) : (
                  <span className="text-content-tertiary">—</span>
                )}
              </div>
            </div>
            <div>
              <span className="text-content-tertiary">{i18n.t('analytics.block2')}</span>
              <div className="mt-1 font-mono text-sm text-content-primary">
                {blockNumber ? `#${i18n.fmt.number(BigInt(blockNumber))}` : '—'}
              </div>
            </div>
            <div>
              <span className="text-content-tertiary">{i18n.t('transaction.timestampUtc')}</span>
              <div className="mt-1 font-mono text-sm text-content-primary">
                {occurredAt ? i18n.fmt.formatUtc(occurredAt) : '—'}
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
      </AnalyticsPage>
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
    (isLiquidation && quantityDelta !== null && selectedEvent.price != null && /^\d+$/.test(selectedEvent.price)
      ? (quantityDelta * BigInt(selectedEvent.price)) / 10n ** 20n
      : null)
  const effectiveNotional = notional != null && notional > 0n ? notional : liquidationNotional
  const effectivePnlAssets =
    selectedEvent.pnlAssets ??
    (isClose ? receipt?.realizedPnlAssets : null) ??
    liquidation?.settlement.directionalPnlAssets ??
    null
  const positionStatus = isLiquidation
    ? i18n.t('transaction.liquidatedFlat')
    : remaining === null
      ? i18n.t('analytics.unit.unavailable')
      : isClose
        ? remaining === 0n
          ? i18n.t('transaction.fullyClosed')
          : i18n.t('transaction.partiallyClosed')
        : remaining > 0n
          ? i18n.t('analytics.open')
          : i18n.t('analytics.unit.unavailable')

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
      ? `${i18n.fmt.decimal(liquidation.position.entryLeverageX100 / 100, liquidation.position.entryLeverageX100 >= 10000 ? 1 : 2)}×`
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
    ? i18n.t('transaction.verifiedExecutionReceipt')
    : isLiquidation
      ? i18n.t('transaction.onChainLiquidation')
      : lowerActivityType === 'add margin'
        ? i18n.t('transaction.positionMarginTopUp')
        : lowerActivityType === 'deposit'
          ? i18n.t('analytics.clearinghouseDeposit')
          : lowerActivityType === 'withdraw'
            ? i18n.t('transaction.clearinghouseWithdrawal')
            : lowerActivityType === 'cleaned up expired order'
              ? i18n.t('transaction.expiredOrderCleanup')
              : i18n.t('transaction.indexedTransaction')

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
  const shareNetwork = networkInfo(txData?.network ?? {
    chainId: chainId ?? undefined, releaseVersion: releaseVersion ?? undefined,
  })
  const shareReceipt = fillCard(selectedEvent, selectedEvent.account, shareNetwork)

  return (
    <AnalyticsPage assetSymbol={i18n.assetSymbol} ref={receiptTopRef} className="space-y-6">
      <PageBreadcrumbBar
        items={txCrumbs}
        rightSlot={
          <BreadcrumbActionLink to={positionHref}>
            {matchedPosition ? i18n.t('transaction.positionLifecycle') : i18n.t('transaction.marketExposure')}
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
        note={i18n.t('transaction.transaction', { normalizedHash: shortAddress(normalizedHash) })}
      />

      <Panel className="p-4 sm:p-6">
        <div className="flex flex-col items-start justify-between gap-4 sm:flex-row">
          <div className="min-w-0 max-w-full space-y-2">
            <div className="flex flex-wrap items-center gap-2.5">
              <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
                {i18n.t('transaction.transactionBreakdown')}
              </p>
              <StatusPill
                tone={activityTone(selectedEvent.activityType)}
                label={i18n.activity(selectedEvent.activityType)}
              />
              {selectedEvent.side ? (
                <span
                  className={`font-mono text-xs font-semibold uppercase ${
                    selectedEvent.side === 'long'
                      ? 'text-chart-blue'
                      : selectedEvent.side === 'short'
                        ? 'text-chart-violet'
                        : 'text-content-tertiary'
                  }`}
                >
                  {i18n.t('transaction.plxyPerp', { side: i18n.code(selectedEvent.side) })}
                </span>
              ) : null}
            </div>
            <div className="flex flex-wrap items-center gap-2">
              <h1 className="break-all font-mono text-base font-semibold text-content-primary xl:text-xl">
                {normalizedHash}
              </h1>
              <CopyButton value={normalizedHash} ariaLabel={i18n.t('transaction.copy', { normalizedHash })} />
              <ArbiscanButton kind="tx" value={normalizedHash} chainId={chainId} />
            </div>
          </div>
          <div className="flex shrink-0 flex-col items-start gap-2 sm:items-end">
            <div className="flex items-center gap-2">
              {shareReceipt && (
                <ShareCardModal
                  cards={[
                    { id: 'fill-' + selectedEvent.id, label: i18n.t('analytics.tradeReceipt'), data: shareReceipt },
                  ]}
                />
              )}
            </div>
            <div className="text-left sm:text-right">
              <p className="text-xs text-content-tertiary">{i18n.t('transaction.executedAt')}</p>
              <p className="mt-0.5 font-mono text-sm text-content-primary">
                {i18n.fmt.formatUtc(selectedEvent.occurredAt)}
              </p>
            </div>
          </div>
        </div>

        <div className="mt-5 grid gap-3 border-t border-brand-border/20 pt-4 text-xs sm:grid-cols-2 lg:grid-cols-4">
          <div>
            <span className="text-content-tertiary">{i18n.t('analytics.tradingAccount')}</span>
            <div className="mt-1">
              <TraderIdentity
                address={selectedEvent.account}
                discordUsername={
                  routeState?.traderLabel?.startsWith('@') ? routeState.traderLabel : undefined
                }
              />
            </div>
          </div>
          <div>
            <span className="text-content-tertiary">{i18n.t('analytics.block2')}</span>
            <div className="mt-1 font-mono text-sm text-content-primary">
              {i18n.fmt.number(BigInt(selectedEvent.blockNumber))}
            </div>
          </div>
          <div>
            <span className="text-content-tertiary">
              {isLiquidation
                ? liquidation?.timing.positionOpenTxHash
                  ? i18n.t('transaction.originPosition')
                  : i18n.t('transaction.executionMode')
                : addMarginAction
                  ? i18n.t('transaction.originPosition')
                  : lowerActivityType === 'deposit' || lowerActivityType === 'withdraw'
                    ? i18n.t('transaction.settlementAsset')
                    : i18n.t('transaction.orderId')}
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
                      ? i18n.t('transaction.opened', {
                          positionOpenOrderId: liquidation.timing.positionOpenOrderId,
                        })
                      : shortAddress(liquidation.timing.positionOpenTxHash)}
                  </Link>
                ) : liquidation?.batch?.isBatch ? (
                  i18n.t('transaction.batch', {
                    liquidatedCount: i18n.fmt.number(liquidation.batch.liquidatedCount),
                    totalItems: i18n.fmt.number(liquidation.batch.totalItems),
                  })
                ) : (
                  i18n.t('analytics.permissionless')
                )
              ) : addMarginAction ? (
                <Link
                  to={`/tx/${addMarginAction.openTxHash.toLowerCase()}`}
                  className="text-brand-peach hover:underline"
                  title={addMarginAction.openTxHash}
                >
                  {addMarginAction.openOrderId
                    ? i18n.t('transaction.openedOpenorderid', { openOrderId: addMarginAction.openOrderId })
                    : shortAddress(addMarginAction.openTxHash)}
                </Link>
              ) : lowerActivityType === 'deposit' || lowerActivityType === 'withdraw' ? (
                i18n.assetSymbol
              ) : (
                (selectedEvent.orderId ?? (validReceipt ? walletActivity.execution?.orderId : '—'))
              )}
            </div>
          </div>
          <div>
            <span className="text-content-tertiary">{i18n.t('transaction.executorKeeper')}</span>
            <div className="mt-1 font-mono text-sm">
              {executorAddress ? (
                <Link
                  to={`/keepers/${executorAddress.toLowerCase()}`}
                  className="inline-flex items-center gap-2 text-brand-peach hover:underline"
                >
                  <AddressAvatar address={executorAddress} />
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
        <section aria-label={i18n.t('transaction.eventsInTransaction')} className="space-y-2">
          <p className="text-xs font-medium text-content-secondary">
            {i18n.t('transaction.eventsInThisTransaction', { count: events.length })}
          </p>
          <SlidingGroup
            role="group"
            data-insights-filter="transaction_event"
            aria-label={i18n.t('transaction.chooseAnEvent')}
            className="flex flex-wrap gap-2"
          >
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
                  #{index + 1} {i18n.activity(ev.activityType)}
                  {ev.side ? ` · ${i18n.code(ev.side.toUpperCase())}` : ''}
                  {evLog ? i18n.t('transaction.logEvlog', { evLog }) : ''}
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
              <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
                {isLiquidation ? i18n.t('transaction.liquidatedExposure') : i18n.t('transaction.executedExposure')}
              </p>
              <p className="mt-1 wrap-anywhere font-mono text-3xl font-bold tracking-tight tabular-nums text-content-primary sm:text-4xl">
                {effectiveNotional !== null
                  ? i18n.fmt.formatAssets(effectiveNotional.toString())
                  : i18n.t('analytics.unit.unavailable')}
              </p>
              <p className="mt-1 font-mono text-xs text-content-tertiary">
                {isLiquidation
                  ? [
                      liquidation?.timing.oracleToLiquidationSeconds != null
                        ? i18n.t('transaction.oracleLiquidateS', {
                            oracleToLiquidationSeconds: i18n.fmt.number(liquidation.timing.oracleToLiquidationSeconds),
                            state:
                              liquidation.timing.liquidationStalenessLimitSeconds != null
                                ? i18n.t('transaction.sCap', {
                                    liquidationStalenessLimitSeconds: i18n.fmt.number(
                                      liquidation.timing.liquidationStalenessLimitSeconds,
                                    ),
                                  })
                                : '',
                          })
                        : null,
                      liquidation?.timing.holdDurationSeconds != null
                        ? i18n.t('transaction.held', {
                            holdDurationSeconds: i18n.fmt.formatDurationCompact(
                              liquidation.timing.holdDurationSeconds,
                            ),
                          })
                        : null,
                      liquidationTotalCharge !== null
                        ? i18n.t('transaction.penalty', {
                            liquidationTotalCharge: i18n.fmt.formatCompactAssets(liquidationTotalCharge.toString()),
                          })
                        : null,
                    ]
                      .filter(Boolean)
                      .join(' · ') || i18n.t('transaction.permissionlessOnChainLiquidation')
                  : selectedEvent.latencySeconds != null
                    ? i18n.t('transaction.commitFillS', {
                        latencySeconds: i18n.fmt.number(selectedEvent.latencySeconds),
                        state:
                          matchedFinalizedOrder?.latencyPercentile != null
                            ? i18n.t('transaction.pLatencypercentile', {
                                latencyPercentile: i18n.fmt.number(matchedFinalizedOrder.latencyPercentile),
                              })
                            : '',
                      })
                    : i18n.t('transaction.settledInUsdg', { assetSymbol: i18n.assetSymbol })}
              </p>
            </div>

            <div className="text-left font-mono sm:text-right">
              <p className="text-xs text-content-tertiary">
                {isLiquidation ? i18n.t('analytics.liquidationPrice') : i18n.t('analytics.executionPrice')}
              </p>
              <p className="mt-1 text-2xl font-bold tabular-nums text-content-primary">
                {selectedEvent.price ? (
                  <OraclePriceLink updateId={selectedOracleUpdateId}>
                    {i18n.fmt.formatPrice(selectedEvent.price)}
                  </OraclePriceLink>
                ) : (
                  i18n.t('analytics.unit.unavailable')
                )}
              </p>
              <p className="mt-0.5 text-xs text-content-tertiary">
                {isLiquidation && liquidation?.position.entryPrice
                  ? i18n.t('transaction.entry', {
                      entryPrice: i18n.fmt.formatPrice(liquidation.position.entryPrice),
                      state:
                        liquidation.position.priceMoveBps != null
                          ? i18n.t('transaction.signPricemovebpsBps', {
                              sign: liquidation.position.priceMoveBps > 0 ? '+' : '',
                              priceMoveBps: i18n.fmt.decimal(liquidation.position.priceMoveBps, 1),
                            })
                          : '',
                    })
                  : selectedEvent.oracleFrozen
                    ? i18n.t('transaction.executedWithFrozenOracleMark')
                    : i18n.t('transaction.finalVerifiedPlxyMark')}
              </p>
            </div>
          </div>

          <dl className="grid grid-cols-1 divide-y divide-brand-border/15 border-t border-brand-border/20 bg-app-bg/35 sm:grid-cols-2 sm:divide-x sm:divide-y-0">
            <div className="px-4 py-3 sm:px-6">
              <dt className="text-xs text-content-tertiary">
                {isClose
                  ? i18n.t('transaction.quantityClosed')
                  : isOpen
                    ? i18n.t('transaction.quantityAdded')
                    : isLiquidation
                      ? i18n.t('transaction.quantityLiquidated')
                      : i18n.t('transaction.quantity')}
              </dt>
              <dd className="mt-1 font-mono text-xl font-bold tabular-nums text-content-primary">
                {quantityDelta !== null
                  ? i18n.fmt.formatPlxyQuantity(selectedEvent.sizeDelta)
                  : i18n.t('analytics.unit.unavailable')}
              </dd>
              <dd className="mt-0.5 font-mono text-xs text-content-tertiary">
                {selectedEvent.side
                  ? i18n.t('transaction.exposure', {
                      side: i18n.code(selectedEvent.side.toUpperCase()),
                      state: liquidationEntryLev ? i18n.t('transaction.entryLev', { liquidationEntryLev }) : '',
                    })
                  : i18n.t('transaction.positionSizeDelta')}
              </dd>
            </div>

            <div className="px-4 py-3 sm:px-6">
              {effectivePnlAssets != null ? (
                <>
                  <dt className="text-xs text-content-tertiary">{i18n.t('analytics.directionalRealizedPnl')}</dt>
                  <dd
                    className={`mt-1 font-mono text-xl font-bold tabular-nums ${
                      effectivePnlAssets.startsWith('-')
                        ? 'text-negative'
                        : effectivePnlAssets === '0'
                          ? 'text-content-primary'
                          : 'text-positive'
                    }`}
                  >
                    {i18n.fmt.formatSignedAssets(effectivePnlAssets)}
                  </dd>
                  <dd className="mt-0.5 font-mono text-xs text-content-tertiary">
                    {isLiquidation
                      ? [
                          liquidationTotalCharge !== null
                            ? i18n.t('transaction.penalty', {
                                liquidationTotalCharge: i18n.fmt.formatCompactAssets(
                                  liquidationTotalCharge.toString(),
                                ),
                              })
                            : selectedEvent.keeperBountyAssets
                              ? i18n.t('transaction.keeperBounty', {
                                  keeperBountyAssets: i18n.fmt.formatCompactAssets(
                                    selectedEvent.keeperBountyAssets,
                                  ),
                                })
                              : null,
                          liquidationReturnedFree !== null
                            ? i18n.t('transaction.returned', {
                                liquidationReturnedFree: i18n.fmt.formatCompactAssets(
                                  liquidationReturnedFree.toString(),
                                ),
                              })
                            : null,
                        ]
                          .filter(Boolean)
                          .join(' · ') || i18n.t('transaction.beforeCarryLiquidationPenalty')
                      : i18n.t('transaction.beforeFeesVpiAdjustments')}
                  </dd>
                </>
              ) : (
                <>
                  <dt className="text-xs text-content-tertiary">
                    {isLiquidation
                      ? i18n.t('transaction.positionAfterLiquidation')
                      : i18n.t('transaction.positionAfterFill')}
                  </dt>
                  <dd
                    className={`mt-1 font-mono text-xl font-bold ${
                      !isClose && !isLiquidation && remaining != null && remaining > 0n
                        ? 'text-neutral-info'
                        : isLiquidation
                          ? 'text-brand-orange'
                          : 'text-content-primary'
                    }`}
                  >
                    {positionStatus}
                  </dd>
                  <dd className="mt-0.5 font-mono text-xs text-content-tertiary">
                    {isLiquidation && liquidationReturnedFree !== null
                      ? i18n.t('transaction.returnedToFreeBalance', {
                          liquidationReturnedFree: i18n.fmt.formatAssets(liquidationReturnedFree.toString()),
                        })
                      : isLiquidation && selectedEvent.keeperBountyAssets
                        ? i18n.t('transaction.keeperBounty', {
                            keeperBountyAssets: i18n.fmt.formatCompactAssets(selectedEvent.keeperBountyAssets),
                          })
                        : margin !== null
                          ? i18n.t('transaction.margin', { margin: i18n.fmt.formatAssets(margin.toString()) })
                          : i18n.t('transaction.postExecutionPositionState')}
                  </dd>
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
          <Panel className="p-4 sm:p-6 lg:col-span-7">
            <h2 className="text-base font-semibold text-content-primary">
              {isLiquidation
                ? i18n.t('transaction.liquidationFeeShareAccountSettlement')
                : i18n.t('transaction.executionResultAccountChange')}
            </h2>
            <p className="mt-1 text-xs leading-5 text-content-secondary">
              {isLiquidation
                ? i18n.t('transaction.exact6DecimalUsdgPenaltySplit', { assetSymbol: i18n.assetSymbol })
                : i18n.t('transaction.full6DecimalUsdgReconciliationFor', { assetSymbol: i18n.assetSymbol })}
            </p>
            <div className="mt-5">
              {isOpen || isClose ? (
                <TradeBreakdownDetails item={walletActivity} />
              ) : isLiquidation && liquidation ? (
                <LiquidationBreakdownDetails liquidation={liquidation} />
              ) : (
                <dl className="text-sm">
                  <DetailRow label={i18n.t('transaction.eventType')}>
                    {i18n.activity(selectedEvent.activityType)}
                  </DetailRow>
                  <DetailRow label={i18n.t('analytics.amount')}>
                    {i18n.fmt.formatCompactAssets(selectedEvent.amountAssets)}
                  </DetailRow>
                  <DetailRow label={i18n.t('analytics.realizedPnl')}>
                    {selectedEvent.pnlAssets != null ? <Pnl value={selectedEvent.pnlAssets} /> : '—'}
                  </DetailRow>
                  {selectedEvent.keeperBountyAssets ? (
                    <DetailRow label={i18n.t('analytics.liquidationKeeperBounty')}>
                      {i18n.fmt.formatCompactAssets(selectedEvent.keeperBountyAssets)}
                    </DetailRow>
                  ) : null}
                </dl>
              )}
            </div>
          </Panel>

          <div className="min-w-0 space-y-6 lg:col-span-5">
            <Panel className="p-4 sm:p-6">
              <h2 className="text-base font-semibold text-content-primary">
                {i18n.t('transaction.executionDetails')}
              </h2>
              <dl className="mt-3 text-sm">
                <DetailRow label={i18n.t('analytics.action')}>
                  {isClose
                    ? i18n.t('analytics.activity.close')
                    : isOpen
                      ? i18n.t('transaction.openIncrease')
                      : isLiquidation
                        ? i18n.t('transaction.forcedLiquidation')
                        : i18n.activity(selectedEvent.activityType)}
                </DetailRow>
                <DetailRow label={i18n.t('analytics.market')}>{'PLXY-PERP'}</DetailRow>
                <DetailRow label={i18n.t('analytics.positionSide')}>
                  {selectedEvent.side ? i18n.code(selectedEvent.side.toUpperCase()) : i18n.t('analytics.unit.unavailable')}
                </DetailRow>
                {isLiquidation ? (
                  <>
                    <DetailRow label={i18n.t('transaction.executionPath')}>
                      {liquidation?.batch?.isBatch
                        ? i18n.t('transaction.permissionlessBatchOf', {
                            batchIndex: i18n.fmt.number((liquidation.batch.batchIndex ?? 0) + 1),
                            totalItems: i18n.fmt.number(liquidation.batch.totalItems),
                          })
                        : i18n.t('transaction.permissionlessKeeper')}
                    </DetailRow>
                    {liquidation?.timing.positionOpenTxHash ? (
                      <DetailRow label={i18n.t('transaction.originOpenTx')}>
                        <Link
                          to={`/tx/${liquidation.timing.positionOpenTxHash.toLowerCase()}`}
                          className="font-mono text-brand-peach hover:underline"
                        >
                          {liquidation.timing.positionOpenOrderId
                            ? i18n.t('analytics.orderPositionopenorderid', {
                                positionOpenOrderId: liquidation.timing.positionOpenOrderId,
                              })
                            : shortAddress(liquidation.timing.positionOpenTxHash)}
                        </Link>
                      </DetailRow>
                    ) : null}
                  </>
                ) : (
                  <DetailRow label={i18n.t('transaction.orderId')}>
                    <span className="font-mono">
                      {selectedEvent.orderId ??
                        (validReceipt ? walletActivity.execution?.orderId : i18n.t('analytics.unit.unavailable'))}
                    </span>
                  </DetailRow>
                )}
                {isLiquidation && liquidation?.position.entryPrice ? (
                  <DetailRow label={i18n.t('transaction.entryPlxyPrice')}>
                    <span className="font-mono">
                      {i18n.fmt.formatPrice(liquidation.position.entryPrice)}
                      {liquidation.position.priceMoveBps != null ? (
                        <span
                          className={`ml-1.5 text-xs ${
                            liquidation.position.priceMoveBps < 0
                              ? 'text-negative'
                              : liquidation.position.priceMoveBps > 0
                                ? 'text-positive'
                                : 'text-content-primary'
                          }`}
                        >
                          {i18n.t('transaction.signPricemovebpsBps2', {
                            sign: liquidation.position.priceMoveBps > 0 ? '+' : '',
                            priceMoveBps: i18n.fmt.decimal(liquidation.position.priceMoveBps, 1),
                          })}
                        </span>
                      ) : null}
                    </span>
                  </DetailRow>
                ) : null}
                <DetailRow
                  label={
                    isLiquidation
                      ? i18n.t('transaction.liquidationPlxyPrice')
                      : i18n.t('transaction.finalPlxyPrice')
                  }
                >
                  {selectedEvent.price ? (
                    <OraclePriceLink updateId={selectedOracleUpdateId} className="font-mono">
                      {i18n.fmt.formatPrice(selectedEvent.price)}
                    </OraclePriceLink>
                  ) : (
                    <span className="font-mono">—</span>
                  )}
                </DetailRow>
                <DetailRow
                  label={
                    isClose
                      ? i18n.t('transaction.quantityClosed')
                      : isLiquidation
                        ? i18n.t('transaction.quantityLiquidated')
                        : i18n.t('transaction.quantityAdded')
                  }
                >
                  <ExactPlxy value={quantityDelta} />
                </DetailRow>
                <DetailRow
                  label={
                    isLiquidation
                      ? i18n.t('transaction.liquidatedExposure2')
                      : i18n.t('transaction.executedExposure2')
                  }
                >
                  {effectiveNotional === null ? (
                    i18n.t('analytics.unit.unavailable')
                  ) : (
                    <ExactUsdgAmount value={effectiveNotional} />
                  )}
                </DetailRow>
                {isLiquidation && liquidationTotalCharge !== null ? (
                  <DetailRow label={i18n.t('transaction.totalLiquidationCharge')}>
                    <span className="inline-flex flex-wrap items-baseline justify-end gap-1.5">
                      <ExactUsdgAmount value={liquidationTotalCharge} />
                      {liquidation?.feeShare.effectiveChargeBps != null ? (
                        <span className="font-mono text-xs text-content-tertiary">
                          {i18n.t('transaction.effectivechargebpsBps', {
                            effectiveChargeBps: i18n.fmt.decimal(liquidation.feeShare.effectiveChargeBps, 2),
                          })}
                        </span>
                      ) : null}
                    </span>
                  </DetailRow>
                ) : null}
                {isLiquidation && liquidationKeeperBounty !== null ? (
                  <DetailRow label={i18n.t('analytics.keeperBounty2')}>
                    <ExactUsdgAmount value={liquidationKeeperBounty} />
                  </DetailRow>
                ) : null}
                {isLiquidation && liquidationLpFee !== null ? (
                  <DetailRow label={i18n.t('transaction.housepoolLpFeeShare')}>
                    <ExactUsdgAmount value={liquidationLpFee} />
                  </DetailRow>
                ) : null}
                {isLiquidation && liquidationProtoFee !== null ? (
                  <DetailRow label={i18n.t('transaction.protocolTreasuryShare')}>
                    <ExactUsdgAmount value={liquidationProtoFee} />
                  </DetailRow>
                ) : null}
                {isLiquidation && liquidationCarry !== null ? (
                  <DetailRow label={i18n.t('analytics.accruedCarryRealized')}>
                    <ExactUsdgAmount value={liquidationCarry} />
                  </DetailRow>
                ) : null}
                {isLiquidation && liquidation?.timing.oracleToLiquidationSeconds != null ? (
                  <DetailRow label={i18n.t('transaction.oracleLiquidateLag')}>
                    <span className="font-mono">
                      {i18n.t('transaction.oracletoliquidationsecondsSState', {
                        oracleToLiquidationSeconds: i18n.fmt.number(liquidation.timing.oracleToLiquidationSeconds),
                        state:
                          liquidation.timing.liquidationStalenessLimitSeconds != null
                            ? i18n.t('transaction.sCap', {
                                liquidationStalenessLimitSeconds: i18n.fmt.number(
                                  liquidation.timing.liquidationStalenessLimitSeconds,
                                ),
                              })
                            : '',
                      })}
                    </span>
                  </DetailRow>
                ) : null}
                {isLiquidation && liquidation?.timing.holdDurationSeconds != null ? (
                  <DetailRow label={i18n.t('transaction.positionHoldDuration')}>
                    <span className="font-mono">
                      {i18n.fmt.formatDurationCompact(liquidation.timing.holdDurationSeconds)}
                    </span>
                  </DetailRow>
                ) : null}
                {!isLiquidation && selectedEvent.latencySeconds != null ? (
                  <DetailRow label={i18n.t('transaction.executionLatency')}>
                    {i18n.t('analytics.unit.seconds', { value: i18n.fmt.number(selectedEvent.latencySeconds) })}
                  </DetailRow>
                ) : null}
              </dl>
            </Panel>

            <Panel className="p-4 sm:p-6">
              <h2 className="text-base font-semibold text-content-primary">
                {i18n.t('transaction.positionAfterExecution')}
              </h2>
              <dl className="mt-3 text-sm">
                <DetailRow label={i18n.t('analytics.status')}>{positionStatus}</DetailRow>
                {isLiquidation ? (
                  <>
                    <DetailRow label={i18n.t('transaction.postLiquidationSize')}>
                      <ExactPlxy value={0n} />
                    </DetailRow>
                    <DetailRow label={i18n.t('transaction.postLiquidationMargin')}>
                      <ExactUsdgAmount value={0n} />
                    </DetailRow>
                    {liquidationReturnedFree !== null ? (
                      <DetailRow label={i18n.t('transaction.returnedToFreeBalance2')}>
                        <ExactUsdgAmount value={liquidationReturnedFree} signed />
                      </DetailRow>
                    ) : null}
                    {liquidationBadDebt !== null ? (
                      <DetailRow label={i18n.t('transaction.housepoolBadDebt')}>
                        {liquidationBadDebt === 0n ? (
                          <span className="font-mono text-content-primary">
                            {i18n.t('transaction.none000Usdg', { assetSymbol: i18n.assetSymbol })}
                          </span>
                        ) : (
                          <ExactUsdgAmount value={-liquidationBadDebt} signed tone="total" />
                        )}
                      </DetailRow>
                    ) : null}
                  </>
                ) : remaining !== null && remaining > 0n ? (
                  <>
                    <DetailRow label={i18n.t('transaction.positionQuantity')}>
                      <ExactPlxy value={remaining} />
                    </DetailRow>
                    <DetailRow label={i18n.t('analytics.positionMargin')}>
                      {margin === null ? i18n.t('analytics.unit.unavailable') : <ExactUsdgAmount value={margin} />}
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
                    {matchedPosition
                      ? i18n.t('transaction.viewFullPositionLifecycle')
                      : i18n.t('transaction.viewWalletMarketExposure')}
                  </Link>
                  {matchedPosition ? (
                    <p className="font-mono text-xs text-content-tertiary">
                      {i18n.t('transaction.positionFills', {
                        side: i18n.code(matchedPosition.side.toUpperCase()),
                        status: i18n.code(matchedPosition.status),
                        fillCount: matchedPosition.fillCount,
                        durationSeconds: i18n.fmt.formatDurationCompact(matchedPosition.durationSeconds),
                      })}
                    </p>
                  ) : null}
                </div>
                <Link
                  to={`/wallets/${selectedEvent.account}`}
                  className="text-xs font-semibold text-content-secondary hover:text-content-primary hover:underline"
                >
                  {i18n.t('transaction.inspectFullTradingAccount')}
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
              <h2 id="tx-liq-batch-title" className="text-xl font-semibold text-content-primary">
                {i18n.t('transaction.liquidationBatchManifestAccountsEvaluated', {
                  totalItems: liquidationBatch.totalItems,
                })}
              </h2>
              <p className="mt-0.5 text-xs text-content-tertiary">
                {i18n.t('transaction.orderrouterPermissionlessExecuteliquidationbatchResultsAcrossEvaluated')}
              </p>
            </div>
            <StatusPill
              tone={liquidationBatch.failedCount > 0 ? 'degraded' : 'ready'}
              label={i18n.t('transaction.liquidated', {
                liquidatedCount: i18n.fmt.number(liquidationBatch.liquidatedCount),
                totalItems: i18n.fmt.number(liquidationBatch.totalItems),
              })}
            />
          </div>
          <Panel className="overflow-x-auto">
            <table className="w-full min-w-xl text-left text-xs">
              <thead className="border-b border-brand-border/25 bg-app-bg/40 text-xs uppercase tracking-label text-content-tertiary">
                <tr>
                  <th scope="col" className="px-4 py-3">
                    {i18n.t('transaction.index')}
                  </th>
                  <th scope="col" className="px-4 py-3">
                    {i18n.t('analytics.account')}
                  </th>
                  <th scope="col" className="px-4 py-3">
                    {i18n.t('analytics.outcome')}
                  </th>
                  <th scope="col" className="px-4 py-3 text-right">
                    {i18n.t('analytics.keeperBounty')}
                  </th>
                </tr>
              </thead>
              <tbody className="divide-y divide-brand-border/15">
                {liquidationBatch.items.map((item) => {
                  const isCurrent = item.account.toLowerCase() === selectedEvent.account.toLowerCase()
                  return (
                    <tr
                      key={`${String(item.index)}-${item.account}`}
                      className={isCurrent ? 'bg-brand-peach/10' : 'hover:bg-app-bg/35'}
                    >
                      <td className="px-4 py-2.5 font-mono text-content-secondary">
                        #{i18n.fmt.number(item.index + 1)}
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
                          label={i18n.code(item.result)}
                        />
                      </td>
                      <td className="px-4 py-2.5 text-right font-mono tabular-nums text-content-primary">
                        {i18n.fmt.formatAssets(item.keeperBountyAssets)}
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
    </AnalyticsPage>
  )
}
