import { type Messages, useMessages } from '../i18n/execution'
import { useState } from 'react'
import { Link, useSearchParams } from 'react-router-dom'
import {
  InsightsApiError,
  useEventCursorPagination,
  useExecutionEvents,
  useExecutionQuality,
  useExecutionTrades,
  useMarketFadRisk,
  useLiquidityEfficiency,
  type ExecutionEventCategory,
  type ProtocolTradeRecord,
  type TransactionRouteState,
} from '../api'
import { AnalyticsPage } from '../components/AnalyticsPage'
import { DataFreshnessBanner } from '../components/DataFreshnessBanner'
import { FadLiquidationWatchlistSection } from '../components/FadLiquidationWatchlistSection'
import { OnchainEventTrace } from '../components/OnchainEventTrace'
import { TraderIdentity } from '../components/TraderIdentity'
import {
  ExecutionLatencyWhisker,
  OrderOutcomeProportionCard,
} from '../components/ExecutionVisuals'
import { OrderProtectionsInlineChecklist } from '../components/OrderProtectionsChecklist'
import { tradingCard } from '../share/markets'
import { SharedSelection } from '../components/SharedSelection'
import { ShareCardModal } from '../components/ShareCardModal'
import { StatusPill, type StatusTone } from '../components/StatusPill'
import { TxHashLink } from '../components/TxHashLink'
import { VpiImpact } from '../components/VpiImpact'
import { DashboardHeading, EmptyState, ErrorState, LoadingState, Panel, Pnl } from '../components/ui'
import { useProtocolContext } from '../hooks/useProtocolContext'
import { resolvePerpsChain } from '../utils/chain'
import { shortAddress } from '../utils/format'
import { SlidingGroup } from '../components/SlidingGroup'

type TradeTypeFilter = 'all' | 'Open' | 'Close' | 'Liquidated'

function isEndpointNotDeployed(error: unknown): boolean {
  return error instanceof InsightsApiError && error.status === 404
}

function windowLabel(i18n: Messages, seconds: number): string {
  if (seconds === 3600) return i18n.t('execution.period1Hour')
  if (seconds === 86400) return i18n.t('execution.period24Hours')
  return i18n.t('analytics.unit.seconds', { value: i18n.fmt.number(seconds) })
}

function tradeTone(activityType: ProtocolTradeRecord['activityType']): StatusTone {
  if (activityType === 'Open' || activityType === 'Close') return 'info'
  if (activityType === 'Liquidated') return 'blocked'
  return 'unknown'
}

function resolveTradeNotionalAssets(row: ProtocolTradeRecord): string | null {
  const receiptNotional = row.execution?.receipt.executionNotionalAssets
  if (receiptNotional && /^\d+$/.test(receiptNotional) && receiptNotional !== '0') {
    return receiptNotional
  }
  if (row.sizeDelta && row.price && /^-?\d+$/.test(row.sizeDelta) && /^\d+$/.test(row.price)) {
    try {
      const absSize = BigInt(row.sizeDelta) < 0n ? -BigInt(row.sizeDelta) : BigInt(row.sizeDelta)
      const notional = (absSize * BigInt(row.price)) / 100_000_000_000_000_000_000n
      if (notional > 0n) return notional.toString()
    } catch {
      // fall through to amountAssets
    }
  }
  return row.amountAssets ?? null
}

function getExecutionEventTabs(i18n: Messages): readonly { id: ExecutionEventCategory; label: string }[] {
  return [
    { id: 'all', label: i18n.t('analytics.all') },
    { id: 'protections', label: i18n.t('analytics.tpSlProtections') },
    { id: 'failures', label: i18n.t('execution.orderFailures') },
    { id: 'frozen', label: i18n.t('execution.frozenSpreads') },
  ]
}

export function ExecutionPage() {
  const protocol = useProtocolContext()
  const qualityQuery = useExecutionQuality()
  const tradesQuery = useExecutionTrades(30)
  const fadRiskQuery = useMarketFadRisk()
  const [tradeFilter, setTradeFilter] = useState<TradeTypeFilter>('all')
  const [eventCategory, setEventCategory] = useState<ExecutionEventCategory>('all')
  const executionEventPagination = useEventCursorPagination(eventCategory)
  const executionEventsQuery = useExecutionEvents({
    category: eventCategory,
    beforeBlock: executionEventPagination.beforeBlock,
    beforeLog: executionEventPagination.beforeLog,
    limit: executionEventPagination.pageSize,
  })

  const quality = qualityQuery.data
  const tradesData = tradesQuery.data
  const i18n = useMessages(
    quality?.network.settlementAssetSymbol ??
      tradesData?.network.settlementAssetSymbol ??
      fadRiskQuery.data?.network.settlementAssetSymbol,
  )
  const chainId = quality?.network.chainId ?? tradesData?.network.chainId ?? protocol.chainId
  const chain = resolvePerpsChain(chainId)
  const releaseVersion =
    quality?.network.releaseVersion ?? tradesData?.network.releaseVersion ?? protocol.releaseVersion

  const awaitingDeploy = isEndpointNotDeployed(qualityQuery.error) || isEndpointNotDeployed(tradesQuery.error)

  const cohort24h = quality?.orderReliability.find((row) => row.windowSeconds === 86400) ?? null

  const bannerTone: StatusTone = awaitingDeploy
    ? 'unknown'
    : qualityQuery.isError && tradesQuery.isError
      ? 'blocked'
      : cohort24h
        ? cohort24h.expiryRateBps !== null && cohort24h.expiryRateBps > 500
          ? 'degraded'
          : 'ready'
        : qualityQuery.isLoading
          ? 'unknown'
          : 'stale'

  const bannerLabel = awaitingDeploy
    ? i18n.t('analytics.awaitingStage2BackendDeploy')
    : qualityQuery.isError && tradesQuery.isError
      ? i18n.t('execution.executionTelemetryUnavailable')
      : cohort24h
        ? cohort24h.expiryRateBps !== null && cohort24h.expiryRateBps > 500
          ? i18n.t('execution.elevatedOrderExpirations')
          : i18n.t('execution.executionPipelineHealthy')
        : qualityQuery.isLoading
          ? i18n.t('execution.loadingExecutionTelemetry')
          : i18n.t('execution.noExecutionCohortsYet')

  const visibleTrades =
    tradesData?.trades.filter((row) => (tradeFilter === 'all' ? true : row.activityType === tradeFilter)) ?? []

  const [params] = useSearchParams()
  const efficiency = useLiquidityEfficiency()
  const executionShareCards = (['24h', '7d'] as const).flatMap((window) => {
    const data = tradingCard(quality, efficiency.data, window)
    return data ? [{ id: window, label: i18n.t('execution.summary', { window: i18n.window(window) }), data }] : []
  })
  const shareWindow = params.get('card')
  const selectedShare = executionShareCards.find((card) => card.id === shareWindow)

  return (
    <AnalyticsPage assetSymbol={i18n.assetSymbol} className="space-y-8">
      <DataFreshnessBanner
        loading={qualityQuery.isLoading}
        networkName={chain.name}
        isTestnet={chain.isTestnet}
        releaseVersion={releaseVersion}
        blockNumber={
          quality?.liquidations.indexedThroughBlock && quality.liquidations.indexedThroughBlock !== '0'
            ? quality.liquidations.indexedThroughBlock
            : protocol.blockNumber
        }
        observedAt={quality?.observedAt ?? protocol.observedAt}
        tone={bannerTone}
        statusLabel={bannerLabel}
        note={
          quality
            ? i18n.t('execution.canonicalCohortsThrough', { cohortEndAt: i18n.fmt.formatUtc(quality.cohortEndAt) })
            : i18n.t('execution.orderReliabilityProtectionsLiquidationsProtocolTape')
        }
      />

      <header className="flex flex-wrap items-end justify-between gap-4">
        <DashboardHeading
          label={i18n.t('execution.traderExecutionMarketForensics')}
          title={i18n.t('execution.orderReliabilityProtectionsLiquidationsTradeTape')}
        >
          {i18n.t('execution.protocolWideExecutionTelemetryBeyondThe')}
        </DashboardHeading>
        {executionShareCards.length > 0 ? (
          <ShareCardModal
            cards={executionShareCards}
            initialCardId={selectedShare?.id}
            triggerLabel={i18n.t('execution.shareSummary')}
          />
        ) : null}
      </header>
      {(shareWindow === '24h' || shareWindow === '7d') && (
        <SharedSelection
          card={selectedShare}
          loading={qualityQuery.isLoading || efficiency.isLoading}
          unavailable={i18n.t('execution.theSelectedTradingPeriodIsUnavailable')}
        />
      )}

      {awaitingDeploy ? (
        <div
          role="status"
          className="border border-brand-yellow/40 bg-brand-yellow/10 px-4 py-3 text-sm text-brand-yellow"
        >
          <strong>{i18n.t('execution.connectedBackendDoesNotServeStage')}</strong>
          {i18n.rich('execution.deployTheUpdatedBackendContainingAnd', {
            code: <code className="font-mono text-xs">{'/api/insights/v1/execution/quality'}</code>,
            code2: <code className="font-mono text-xs">{'/api/insights/v1/execution/trades'}</code>,
          })}
        </div>
      ) : null}

      <section aria-labelledby="execution-kpis-title">
        <h2 id="execution-kpis-title" className="sr-only">
          {i18n.t('execution.executionQualitySnapshot')}
        </h2>
        <Panel className="p-4 sm:p-6">
          {qualityQuery.isLoading ? (
            <LoadingState rows={3} />
          ) : !quality ? (
            <div className="flex flex-wrap items-center justify-between gap-3 font-mono text-xs text-content-tertiary">
              <span>
                {i18n.rich('execution.period24hVolumeOrderReliabilityTelemetry', {
                  strong: (
                    <strong className="text-content-secondary">{i18n.t('analytics.unit.unavailable')}</strong>
                  ),
                })}
              </span>
              <span>
                {i18n.rich('execution.tpSlProtectionsLiquidations', {
                  strong: (
                    <strong className="text-content-secondary">{i18n.t('analytics.unit.unavailable')}</strong>
                  ),
                })}
              </span>
            </div>
          ) : (
            <>
              <div className="grid gap-5 lg:grid-cols-12 lg:items-center">
                {/* Primary Hero: 24h Notional Volume & Active Scope */}
                <div className="space-y-3 lg:col-span-6 lg:border-r lg:border-brand-border/20 lg:pr-6">
                  <div>
                    <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
                      {i18n.t('execution.period24hNotionalVolume')}
                    </p>
                    <p className="mt-1 font-mono text-3xl font-bold tracking-tight tabular-nums text-content-primary sm:text-4xl">
                      {i18n.fmt.formatCompactAssets(quality.volume24hAssets)}
                    </p>
                    <p className="mt-1 font-mono text-xs tabular-nums text-content-tertiary">
                      {quality.orderVolume24hAssets != null && quality.liquidationVolume24hAssets != null
                        ? i18n.t('execution.ordersLiquidations', {
                            orderVolume24hAssets: i18n.fmt.formatCompactAssets(quality.orderVolume24hAssets),
                            liquidationVolume24hAssets: i18n.fmt.formatCompactAssets(
                              quality.liquidationVolume24hAssets,
                            ),
                          })
                        : i18n.t('execution.allExecutedFillsLiquidations')}
                    </p>
                  </div>
                  <div className="flex flex-wrap items-center gap-x-4 gap-y-1 border-t border-brand-border/15 pt-2.5 font-mono text-xs tabular-nums text-content-tertiary">
                    <span>
                      <strong className="text-content-primary">
                        {i18n.fmt.number(quality.protections.created24h)}
                      </strong>
                      {i18n.t('execution.tpSlCreated24h')}
                    </span>
                    <span>
                      <strong className="text-content-primary">
                        {i18n.fmt.number(quality.liquidations.watchedCandidates)}
                      </strong>
                      {i18n.t('execution.liquidationWatch')}
                    </span>
                    {cohort24h ? (
                      <span>
                        <strong className="text-content-primary">
                          {i18n.fmt.number(cohort24h.activeAccounts)}
                        </strong>
                        {i18n.t('execution.activeTraders24h', { count: cohort24h.activeAccounts })}
                      </span>
                    ) : null}
                  </div>
                </div>

                {/* Secondary Operational Strip: Queue, TP/SL & Liquidations */}
                <dl className="grid grid-cols-1 gap-3 sm:grid-cols-3 lg:col-span-6 lg:grid-cols-1 lg:gap-0 lg:divide-y lg:divide-brand-border/15">
                  <div className="flex items-baseline justify-between gap-3 py-1 lg:py-2.5">
                    <dt className="text-xs text-content-tertiary">{i18n.t('execution.pendingKeeperQueue')}</dt>
                    <dd className="font-mono text-sm font-semibold tabular-nums text-content-primary">
                      {i18n.fmt.number(quality.pendingOrderQueue)}
                    </dd>
                  </div>
                  <div className="flex flex-wrap items-baseline justify-between gap-x-3 gap-y-0.5 py-1 lg:py-2.5">
                    <dt className="text-xs text-content-tertiary">{i18n.t('execution.activeTpSlProtections')}</dt>
                    <dd className="text-right font-mono tabular-nums">
                      <span className="text-sm font-semibold text-content-primary">
                        {i18n.fmt.number(quality.protections.activeProtections)}
                      </span>
                      <span className="ml-2 text-xs text-content-tertiary">
                        {i18n.t('execution.trigCancelExp', {
                          triggered24h: i18n.fmt.number(quality.protections.triggered24h),
                          cancelled24h: i18n.fmt.number(quality.protections.cancelled24h),
                          expired24h: i18n.fmt.number(quality.protections.expired24h),
                        })}
                      </span>
                    </dd>
                  </div>
                  <div className="flex flex-wrap items-baseline justify-between gap-x-3 gap-y-0.5 py-1 lg:py-2.5">
                    <dt className="text-xs text-content-tertiary">{i18n.t('execution.liquidations24h')}</dt>
                    <dd className="text-right font-mono tabular-nums">
                      <span
                        className={`text-sm font-semibold ${
                          quality.liquidations.liquidations24h > 0
                            ? 'text-brand-yellow'
                            : 'text-content-primary'
                        }`}
                      >
                        {i18n.fmt.number(quality.liquidations.liquidations24h)}
                      </span>
                      <span className="ml-2 text-xs text-content-tertiary">
                        {i18n.t('execution.bounties', {
                          bountiesPaid24hAssets: i18n.fmt.formatCompactAssets(
                            quality.liquidations.bountiesPaid24hAssets,
                          ),
                        })}
                      </span>
                    </dd>
                  </div>
                </dl>
              </div>
            </>
          )}
        </Panel>
      </section>

      <FadLiquidationWatchlistSection
        data={fadRiskQuery.data}
        isLoading={fadRiskQuery.isLoading}
        isError={fadRiskQuery.isError}
        error={fadRiskQuery.error}
        onRetry={() => void fadRiskQuery.refetch()}
      />

      <section aria-labelledby="cohorts-title" className="space-y-4">
        <div className="flex flex-wrap items-baseline justify-between gap-2">
          <div>
            <h2 id="cohorts-title" className="text-xl font-semibold">
              {i18n.t('execution.canonicalOrderReliabilityLatency')}
            </h2>
            <p className="mt-1 text-xs text-content-tertiary">
              {i18n.t('execution.halfOpenCommitmentWindowsShifted120s')}
            </p>
          </div>
        </div>

        {quality && quality.orderReliability.length > 0 ? (
          <div className="grid gap-4 lg:grid-cols-2">
            <Panel className="space-y-3 p-5">
              <div>
                <h3 className="text-base font-semibold">{i18n.t('execution.orderOutcomeBreakdown')}</h3>
                <p className="mt-0.5 text-xs text-content-tertiary">{i18n.t('execution.executedVsExpiredR2And')}</p>
              </div>
              <div className="space-y-3">
                {quality.orderReliability.map((cohort) => (
                  <OrderOutcomeProportionCard key={cohort.windowSeconds} cohort={cohort} />
                ))}
              </div>
            </Panel>

            <ExecutionLatencyWhisker
              seconds={quality.executionLatency.seconds}
              blocks={quality.executionLatency.blocks}
            />
          </div>
        ) : null}

        <Panel>
          {qualityQuery.isLoading ? (
            <LoadingState rows={2} />
          ) : qualityQuery.isError && !awaitingDeploy ? (
            <ErrorState
              title={i18n.t('execution.orderReliabilityUnavailable')}
              message={i18n.error(qualityQuery.error)}
              onRetry={() => void qualityQuery.refetch()}
            />
          ) : quality && quality.orderReliability.length > 0 ? (
            <div className="overflow-x-auto">
              <table className="w-full min-w-3xl text-right text-sm">
                <caption className="sr-only">{i18n.t('execution.canonicalKeeperOrderReliabilityWindows')}</caption>
                <thead className="border-b border-brand-border/25 text-xs text-content-tertiary">
                  <tr>
                    <th scope="col" className="px-4 py-3 text-left">
                      {i18n.t('analytics.window')}
                    </th>
                    <th scope="col" className="px-4 py-3">
                      {i18n.t('execution.committed')}
                    </th>
                    <th scope="col" className="px-4 py-3">
                      {i18n.t('analytics.executed')}
                    </th>
                    <th scope="col" className="px-4 py-3">
                      {i18n.t('execution.fillRate')}
                    </th>
                    <th scope="col" className="px-4 py-3">
                      {i18n.t('execution.expiredR2')}
                    </th>
                    <th scope="col" className="px-4 py-3">
                      {i18n.t('execution.otherFailed')}
                    </th>
                    <th scope="col" className="px-4 py-3">
                      {i18n.t('analytics.pending')}
                    </th>
                    <th scope="col" className="px-4 py-3">
                      {i18n.t('execution.affectedAccounts')}
                    </th>
                  </tr>
                </thead>
                <tbody>
                  {quality.orderReliability.map((cohort) => (
                    <tr key={cohort.windowSeconds} className="border-b border-brand-border/15 last:border-0">
                      <td className="whitespace-nowrap px-4 py-3 text-left font-semibold">
                        {windowLabel(i18n, cohort.windowSeconds)}
                      </td>
                      <td className="px-4 py-3 font-mono tabular-nums">{i18n.fmt.number(cohort.totalOrders)}</td>
                      <td
                        className={`px-4 py-3 font-mono tabular-nums ${cohort.executedOrders > 0 ? 'text-positive' : 'text-content-tertiary'}`}
                      >
                        {i18n.fmt.number(cohort.executedOrders)}
                      </td>
                      <td className="px-4 py-3 font-mono tabular-nums">
                        {i18n.fmt.formatRateBps(cohort.fillRateBps)}
                      </td>
                      <td
                        className={`px-4 py-3 font-mono tabular-nums ${cohort.expiredOrders > 0 ? 'text-negative' : 'text-content-tertiary'}`}
                      >
                        {i18n.fmt.number(cohort.expiredOrders)} ({i18n.fmt.formatRateBps(cohort.expiryRateBps)})
                      </td>
                      <td className="px-4 py-3 font-mono tabular-nums">
                        {i18n.fmt.number(cohort.otherFailedOrders)}
                      </td>
                      <td className="px-4 py-3 font-mono tabular-nums">{i18n.fmt.number(cohort.pendingOrders)}</td>
                      <td className="px-4 py-3 font-mono text-xs tabular-nums">
                        {i18n.t('execution.repeat', {
                          affectedAccounts: cohort.affectedAccounts,
                          activeAccounts: cohort.activeAccounts,
                          repeatAffectedAccounts: cohort.repeatAffectedAccounts,
                        })}
                      </td>
                    </tr>
                  ))}
                </tbody>
              </table>
            </div>
          ) : (
            <EmptyState
              title={i18n.t('execution.noReliabilityCohortsAvailable')}
              message={i18n.t('execution.canonical1HourAnd24Hour')}
            />
          )}
        </Panel>
      </section>

      <section aria-labelledby="trade-tape-title" className="space-y-4">
        <div className="flex flex-col justify-between gap-3 sm:flex-row sm:items-end">
          <div>
            <h2 id="trade-tape-title" className="text-xl font-semibold">
              {i18n.t('execution.protocolWideTradeLiquidationTape')}
            </h2>
            <p className="mt-1 text-xs text-content-tertiary">
              {i18n.t('analytics.directionalRealizedPnlExcludesFeesVpi')}
            </p>
          </div>
          <SlidingGroup
            className="flex flex-wrap gap-1.5"
            role="group"
            data-insights-filter="trade_tape"
            aria-label={i18n.t('execution.filterTradeTape')}
          >
            {(
              [
                ['all', i18n.t('execution.allFills')],
                ['Open', i18n.t('analytics.opens')],
                ['Close', i18n.t('analytics.closes')],
                ['Liquidated', i18n.t('analytics.liquidations')],
              ] as const
            ).map(([option, label]) => (
              <button
                key={option}
                type="button"
                aria-pressed={tradeFilter === option}
                onClick={() => {
                  setTradeFilter(option)
                }}
                className={`border px-3 py-1.5 text-xs font-semibold transition-colors ${
                  tradeFilter === option
                    ? 'border-transparent text-brand-peach'
                    : 'border-brand-border/30 text-content-secondary hover:border-interactive/50 hover:text-content-primary'
                }`}
              >
                {label}
              </button>
            ))}
          </SlidingGroup>
        </div>

        <Panel>
          {tradesQuery.isLoading ? (
            <LoadingState rows={5} />
          ) : tradesQuery.isError && !awaitingDeploy ? (
            <ErrorState
              title={i18n.t('execution.tradeTapeUnavailable')}
              message={i18n.error(tradesQuery.error)}
              onRetry={() => void tradesQuery.refetch()}
            />
          ) : visibleTrades.length > 0 ? (
            <div className="overflow-x-auto">
              <table className="w-full min-w-5xl text-left text-sm">
                <caption className="sr-only">{i18n.t('execution.recentProtocolWideExecutedTradesAnd')}</caption>
                <thead className="border-b border-brand-border/25 text-xs text-content-tertiary">
                  <tr>
                    <th scope="col" className="px-3 py-3">
                      {i18n.t('analytics.timeUtc')}
                    </th>
                    <th scope="col" className="px-3 py-3">
                      {i18n.t('analytics.tx')}
                    </th>
                    <th scope="col" className="px-3 py-3">
                      {i18n.t('analytics.type')}
                    </th>
                    <th scope="col" className="px-3 py-3">
                      {i18n.t('analytics.side')}
                    </th>
                    <th scope="col" className="px-3 py-3">
                      {i18n.t('analytics.tradingAccount')}
                    </th>
                    <th scope="col" className="px-3 py-3 text-right">
                      {i18n.t('execution.notional')}
                    </th>
                    <th scope="col" className="px-3 py-3 text-right">
                      {i18n.t('analytics.realizedPnl')}
                    </th>
                    <th scope="col" className="px-3 py-3 text-right">
                      {i18n.t('analytics.vpiSpread')}
                    </th>
                    <th scope="col" className="px-3 py-3">
                      {i18n.t('analytics.protections')}
                    </th>
                    <th scope="col" className="px-3 py-3 text-right">
                      {i18n.t('analytics.latency')}
                    </th>
                    <th scope="col" className="px-3 py-3">
                      {i18n.t('analytics.exposure')}
                    </th>
                  </tr>
                </thead>
                <tbody>
                  {visibleTrades.map((trade) => {
                    const txState: TransactionRouteState = {
                      trade,
                      chainId,
                      releaseVersion,
                      from: '/execution',
                    }
                    return (
                      <tr key={trade.id} className="border-b border-brand-border/15 last:border-0">
                        <td className="whitespace-nowrap px-3 py-3 text-xs text-content-secondary">
                          {i18n.fmt.formatUtc(trade.occurredAt)}
                        </td>
                        <td className="whitespace-nowrap px-3 py-3">
                          <TxHashLink txHash={trade.txHash} eventId={trade.id} state={txState} />
                        </td>
                        <td className="px-3 py-3">
                          <StatusPill tone={tradeTone(trade.activityType)} label={i18n.activity(trade.activityType)} />
                        </td>
                        <td className="px-3 py-3 font-mono text-xs uppercase">
                          {trade.side ? (
                            <span
                              className={
                                trade.side === 'long'
                                  ? 'text-chart-blue'
                                  : trade.side === 'short'
                                    ? 'text-chart-violet'
                                    : 'text-content-tertiary'
                              }
                            >
                              {i18n.code(trade.side)}
                            </span>
                          ) : (
                            '—'
                          )}
                        </td>
                        <td className="px-3 py-3 font-mono text-xs">
                          <TraderIdentity address={trade.account} avatarSize="compact" showCopy />
                        </td>
                        <td className="whitespace-nowrap px-3 py-3 text-right font-mono text-xs tabular-nums">
                          {(() => {
                            const notional = resolveTradeNotionalAssets(trade)
                            return notional != null ? i18n.fmt.formatCompactAssets(notional) : '—'
                          })()}
                        </td>
                        <td className="whitespace-nowrap px-3 py-3 text-right font-mono text-xs">
                          {trade.pnlAssets != null ? <Pnl value={trade.pnlAssets} /> : '—'}
                        </td>
                        <td className="whitespace-nowrap px-3 py-3 text-right font-mono text-xs tabular-nums">
                          <VpiImpact vpiAssets={trade.vpiAssets} frozenCloseSpreadAssets={trade.frozenCloseSpreadAssets} />
                        </td>
                        <td className="whitespace-nowrap px-3 py-3">
                          {trade.activityType === 'Open' ? (
                            <OrderProtectionsInlineChecklist protections={trade.orderProtections} />
                          ) : (
                            <span className="font-mono text-xs text-content-tertiary">—</span>
                          )}
                        </td>
                        <td className="whitespace-nowrap px-3 py-3 text-right font-mono text-xs tabular-nums">
                          {trade.latencySeconds != null
                            ? i18n.t('analytics.unit.seconds', { value: i18n.fmt.number(trade.latencySeconds) })
                            : '—'}
                        </td>
                        <td className="whitespace-nowrap px-3 py-3">
                          <Link
                            to={`/wallets/${trade.account.toLowerCase()}?tab=exposure`}
                            className="action-target border border-brand-border/25 px-2 py-1 text-xs font-medium text-content-secondary transition-colors hover:border-brand-peach/50 hover:text-brand-peach"
                            title={i18n.t('execution.inspectMarketExposurePositionLifecycles', {
                              account: shortAddress(trade.account),
                            })}
                          >
                            {i18n.t('execution.exposure')}
                          </Link>
                        </td>
                      </tr>
                    )
                  })}
                </tbody>
              </table>
            </div>
          ) : (
            <EmptyState
              title={i18n.t('execution.noMatchingFills')}
              message={
                tradesData
                  ? i18n.t('execution.noRecentExecutionsMatchTheSelected')
                  : i18n.t('execution.protocolWideFillsAndLiquidationsWill')
              }
            />
          )}
        </Panel>
      </section>

      <OnchainEventTrace
        title={i18n.t('execution.protectionsOrderFailureEvents')}
        subtitle={i18n.t('execution.protocolWideTpSlProtectionLifecycle')}
        events={executionEventsQuery.data?.events ?? []}
        isLoading={executionEventsQuery.isLoading}
        isError={executionEventsQuery.isError}
        awaitingDeploy={isEndpointNotDeployed(executionEventsQuery.error)}
        errorMessage={i18n.error(executionEventsQuery.error)}
        onRetry={() => void executionEventsQuery.refetch()}
        filters={getExecutionEventTabs(i18n)}
        activeFilter={eventCategory}
        onFilterChange={setEventCategory}
        pageSize={executionEventPagination.pageSize}
        page={executionEventPagination.page}
        hasMore={Boolean(
          executionEventsQuery.data?.hasMore && executionEventsQuery.data.nextCursor,
        )}
        isFetchingPage={executionEventsQuery.isFetching && !executionEventsQuery.isLoading}
        onPrevPage={executionEventPagination.goPrev}
        onNextPage={() => {
          executionEventPagination.goNext(executionEventsQuery.data?.nextCursor)
        }}
        onFirstPage={executionEventPagination.goFirst}
        fromPath="/execution"
        emptyTitle={i18n.t('execution.noProtectionOrFailureEventsRecorded')}
        emptyMessage={i18n.t('execution.tpSlTriggersFailedOrderFinalizations')}
        caption={i18n.t('execution.protocolWideTpSlProtectionAnd')}
      />
    </AnalyticsPage>
  )
}
