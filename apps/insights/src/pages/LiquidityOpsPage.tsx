import { AnalyticsPage } from '../components/AnalyticsPage'
import { MaskCard } from '../components/MaskCard'
import { type Messages, useMessages } from '../i18n/liquidity'
import { useState } from 'react'
import { Link, useSearchParams } from 'react-router-dom'
import {
  InsightsApiError,
  useEventCursorPagination,
  useLiquidityAttribution,
  useLiquidityDegradedRisk,
  useLiquidityEfficiency,
  useLiquidityEvents,
  useLiquidityForensics,
  useLiquiditySettlements,
  useLiquiditySolvency,
  useMarketFadRisk,
  type LiquidityAttributionRange,
  type LiquidityEventCategory,
  type LiquidityEventTranche,
  type LpSettlementObservation,
  type SnapshotFreshnessWindow,
} from '../api'
import { ArbiscanButton, CopyButton } from '../components/ActionButtons'
import { DataFreshnessBanner } from '../components/DataFreshnessBanner'
import { DegradedModeRiskSection } from '../components/DegradedModeRiskSection'
import { JuniorReturnAttributionSection } from '../components/JuniorReturnAttributionSection'
import { OnchainEventTrace } from '../components/OnchainEventTrace'
import {
  ResidualAccuracyMeter,
  SettlementContinuityStrip,
} from '../components/LiquidityVisuals'
import { PoolEfficiencySection } from '../components/PoolEfficiencySection'
import { PoolPayoffCurveSection } from '../components/PoolPayoffCurveSection'
import { PoolSolvencySection } from '../components/PoolSolvencySection'
import { liquidityCard } from '../share/markets'
import { SharedSelection } from '../components/SharedSelection'
import { ShareCardModal } from '../components/ShareCardModal'
import { StatusPill, type StatusTone } from '../components/StatusPill'
import { TxHashLink } from '../components/TxHashLink'
import { DashboardHeading, EmptyState, ErrorState, LoadingState, Panel } from '../components/ui'
import { useProtocolContext } from '../hooks/useProtocolContext'
import { resolvePerpsChain, vaultsAppUrl, withInsightsSource } from '../utils/chain'
import { shortAddress } from '../utils/format'
import { SlidingGroup } from '../components/SlidingGroup'

function getExecutionPathLabels(i18n: Messages): Record<LpSettlementObservation['executionPath'], string> {
  return {
    no_matured_work: i18n.t('liquidity.noMaturedWork'),
    cached_mark: i18n.t('liquidity.cachedMark'),
    atomic_oracle_refresh: i18n.t('liquidity.atomicOracleRefresh'),
    unknown: i18n.t('analytics.unknown'),
  }
}

function readinessTone(readiness?: LpSettlementObservation['readiness'] | null): StatusTone {
  switch (readiness) {
    case 'ready':
      return 'ready'
    case 'ready_with_warnings':
    case 'incomplete':
      return 'degraded'
    case 'blocked':
    case 'faulted':
    case 'paused':
      return 'blocked'
    default:
      return 'unknown'
  }
}

function readinessLabel(i18n: Messages, readiness?: LpSettlementObservation['readiness'] | null): string {
  switch (readiness) {
    case 'ready':
      return i18n.t('liquidity.settlementReady')
    case 'ready_with_warnings':
      return i18n.t('liquidity.readyWithWarnings')
    case 'incomplete':
      return i18n.t('liquidity.observationIncomplete')
    case 'blocked':
      return i18n.t('liquidity.settlementBlocked')
    case 'faulted':
      return i18n.t('liquidity.criticalFault')
    case 'paused':
      return i18n.t('liquidity.settlementPaused')
    default:
      return i18n.t('liquidity.awaitingObservation')
  }
}

function txStatusTone(status: string): StatusTone {
  if (status === 'confirmed_success') return 'ready'
  if (status === 'pending' || status === 'broadcast' || status === 'confirming' || status === 'replaced') {
    return 'degraded'
  }
  if (status === 'confirmed_revert' || status === 'failed' || status === 'manual_review') {
    return 'blocked'
  }
  return 'unknown'
}

function FreshnessBar({ title, windowData }: { title: string; windowData: SnapshotFreshnessWindow }) {
  const i18n = useMessages()
  const observedPct =
    windowData.expectedHours > 0 ? Math.min(100, (windowData.observedHours / windowData.expectedHours) * 100) : 0
  const freshPct =
    windowData.expectedHours > 0 ? Math.min(100, (windowData.freshHours / windowData.expectedHours) * 100) : 0

  return (
    <div className="space-y-2 border border-brand-border/20 bg-app-bg/50 p-4">
      <div className="flex items-baseline justify-between gap-2">
        <h3 className="text-sm font-semibold">{title}</h3>
        <span className="font-mono text-xs text-content-secondary tabular-nums">
          {i18n.t('liquidity.freshHrs', {
            freshHours: windowData.freshHours,
            expectedHours: windowData.expectedHours,
          })}
        </span>
      </div>
      <div className="h-2.5 w-full overflow-hidden bg-surface-raised">
        <div className="flex h-full">
          <div className="bg-positive" style={{ width: `${freshPct.toFixed(2)}%` }} />
          <div
            className="bg-brand-yellow"
            style={{ width: `${Math.max(0, observedPct - freshPct).toFixed(2)}%` }}
          />
        </div>
      </div>
      <div className="flex flex-wrap justify-between gap-2 text-xs text-content-tertiary">
        <span>{i18n.t('liquidity.observedHrs', { observedHours: windowData.observedHours })}</span>
        <span>{i18n.t('liquidity.staleMarkGaps', { staleHours: windowData.staleHours })}</span>
        <span>
          {i18n.t('liquidity.latestMark', {
            state:
              windowData.latestMarkFresh === true
                ? i18n.t('analytics.fresh')
                : windowData.latestMarkFresh === false
                  ? i18n.t('analytics.stale')
                  : i18n.t('analytics.unit.unavailable'),
          })}
        </span>
      </div>
    </div>
  )
}

function isEndpointNotDeployed(error: unknown): boolean {
  return error instanceof InsightsApiError && error.status === 404
}

function getLiquidityEventCategoryTabs(i18n: Messages): readonly { id: LiquidityEventCategory; label: string }[] {
  return [
    { id: 'all', label: i18n.t('analytics.all') },
    { id: 'requests', label: i18n.t('liquidity.depositRedeemRequests') },
    { id: 'transfers', label: i18n.t('liquidity.shareTransfers') },
  ]
}

function getLiquidityTrancheOptions(i18n: Messages): readonly { id: LiquidityEventTranche; label: string }[] {
  return [
    { id: 'all', label: i18n.t('liquidity.bothVaults') },
    { id: 'senior', label: i18n.t('analytics.senior') },
    { id: 'junior', label: i18n.t('analytics.junior') },
  ]
}

export function LiquidityOpsPage() {
  const protocol = useProtocolContext()
  const settlementsQuery = useLiquiditySettlements()
  const forensicsQuery = useLiquidityForensics()
  const efficiencyQuery = useLiquidityEfficiency()
  const solvencyQuery = useLiquiditySolvency()
  const degradedRiskQuery = useLiquidityDegradedRisk()
  const [attributionRange, setAttributionRange] = useState<LiquidityAttributionRange>('7d')
  const fadRiskQuery = useMarketFadRisk()
  const attributionQuery = useLiquidityAttribution(attributionRange)
  const [vaultEventCategory, setVaultEventCategory] = useState<LiquidityEventCategory>('all')
  const [vaultEventTranche, setVaultEventTranche] = useState<LiquidityEventTranche>('all')
  const liquidityEventPagination = useEventCursorPagination(
    `${vaultEventTranche}:${vaultEventCategory}`,
  )
  const liquidityEventsQuery = useLiquidityEvents({
    tranche: vaultEventTranche,
    category: vaultEventCategory,
    beforeBlock: liquidityEventPagination.beforeBlock,
    beforeLog: liquidityEventPagination.beforeLog,
    limit: liquidityEventPagination.pageSize,
  })

  const settlements = settlementsQuery.data
  const forensics = forensicsQuery.data
  const i18n = useMessages(
    settlements?.network.settlementAssetSymbol ??
      forensics?.network.settlementAssetSymbol ??
      efficiencyQuery.data?.network.settlementAssetSymbol ??
      solvencyQuery.data?.network.settlementAssetSymbol,
  )
  const chainId = settlements?.network.chainId ?? forensics?.network.chainId ?? protocol.chainId
  const chain = resolvePerpsChain(chainId)
  const releaseVersion =
    settlements?.network.releaseVersion ?? forensics?.network.releaseVersion ?? protocol.releaseVersion

  const latestObs = settlements?.latestObservation ?? null
  const awaitingDeploy =
    isEndpointNotDeployed(settlementsQuery.error) || isEndpointNotDeployed(forensicsQuery.error)

  const bannerTone: StatusTone = awaitingDeploy
    ? 'unknown'
    : settlementsQuery.isError && forensicsQuery.isError
      ? 'blocked'
      : latestObs
        ? readinessTone(latestObs.readiness)
        : settlementsQuery.isLoading || forensicsQuery.isLoading
          ? 'unknown'
          : 'stale'

  const bannerLabel = awaitingDeploy
    ? i18n.t('liquidity.awaitingStage1BackendDeploy')
    : settlementsQuery.isError && forensicsQuery.isError
      ? i18n.t('liquidity.lpTelemetryUnavailable')
      : latestObs
        ? readinessLabel(i18n, latestObs.readiness)
        : settlementsQuery.isLoading || forensicsQuery.isLoading
          ? i18n.t('liquidity.loadingLpSettlementTelemetry')
          : i18n.t('liquidity.noSettlementObservationsYet')

  const blockNumber =
    latestObs?.observedBlock ??
    forensics?.attributionWorker.indexedThroughBlock ??
    protocol.blockNumber
  const observedAt = latestObs?.observedAt ?? forensics?.observedAt ?? protocol.observedAt

  const fresh7d = forensics?.snapshotFreshness.window7d ?? null
  const activityIndexer = forensics?.vaultIndexers.activity ?? null
  const depositAttr = forensics?.vaultIndexers.depositAttribution ?? null
  const efficiency = efficiencyQuery.data ?? null

  const [params] = useSearchParams()
  const efficiencyShareCards = (['turnover', 'utilization'] as const).flatMap((view) => {
    const data = liquidityCard(efficiency, view)
    return data
      ? [
          {
            id: view,
            label: view === 'turnover' ? i18n.t('liquidity.turnoverYield') : i18n.t('liquidity.poolUtilization'),
            data,
          },
        ]
      : []
  })
  const selectedShare = efficiencyShareCards.find((card) => card.id === params.get('card'))

  return (
    <AnalyticsPage assetSymbol={i18n.assetSymbol} className="space-y-8">
      <DataFreshnessBanner
        loading={settlementsQuery.isLoading}
        networkName={chain.name}
        isTestnet={chain.isTestnet}
        releaseVersion={releaseVersion}
        blockNumber={blockNumber}
        observedAt={observedAt}
        tone={bannerTone}
        statusLabel={bannerLabel}
        note={
          settlements?.monitorAddress
            ? i18n.t('liquidity.monitor', { monitorAddress: shortAddress(settlements.monitorAddress) })
            : i18n.t('liquidity.lpSettlementEngineRiskForensics')
        }
      />

      <header className="flex flex-col gap-4 sm:flex-row sm:items-start sm:justify-between">
        <DashboardHeading
          label={i18n.t('liquidity.lpSettlementEngineRiskForensics')}
          title={i18n.t('liquidity.epochSettlementsAttributionAuditPoolForensics')}
        >
          {i18n.t('liquidity.deepSettlementAndAccountingTelemetryComplementing')}
        </DashboardHeading>
        {efficiencyShareCards.length > 0 ? (
          <div className="shrink-0">
            <ShareCardModal cards={efficiencyShareCards} initialCardId={selectedShare?.id} />
          </div>
        ) : null}
      </header>
      {['turnover', 'utilization'].includes(params.get('card') ?? '') && (
        <SharedSelection
          card={selectedShare}
          loading={efficiencyQuery.isLoading}
          unavailable={i18n.t('liquidity.theSelectedPoolSnapshotIsUnavailable')}
        />
      )}

      {awaitingDeploy ? (
        <div
          role="status"
          className="border border-brand-yellow/40 bg-brand-yellow/10 px-4 py-3 text-sm text-brand-yellow"
        >
          <strong>{i18n.t('liquidity.connectedBackendDoesNotServeStage')}</strong>
          {i18n.rich('liquidity.deployTheUpdatedBackendContainingAnd', {
            code: <code className="font-mono text-xs">{'/api/insights/v1/liquidity/settlements'}</code>,
            code2: <code className="font-mono text-xs">{'/api/insights/v1/liquidity/forensics'}</code>,
          })}
        </div>
      ) : null}

      <section aria-labelledby="lp-ops-kpis-title">
        <h2 id="lp-ops-kpis-title" className="sr-only">
          {i18n.t('liquidity.settlementAccountingHealth')}
        </h2>
        <Panel className="p-4 sm:p-6">
          {settlementsQuery.isLoading && forensicsQuery.isLoading ? (
            <LoadingState rows={3} />
          ) : !latestObs && !settlements && !fresh7d ? (
            <div className="flex flex-wrap items-center justify-between gap-2 font-mono text-xs text-content-tertiary">
              <span>
                {i18n.rich('liquidity.latestLpEpoch24hSettlements', {
                  strong: (
                    <strong className="text-content-secondary">{i18n.t('analytics.unit.unavailable')}</strong>
                  ),
                })}
              </span>
              <span>
                {i18n.rich('liquidity.period7dMarkFreshnessIndexerLag', {
                  strong: (
                    <strong className="text-content-secondary">{i18n.t('analytics.unit.unavailable')}</strong>
                  ),
                })}
              </span>
            </div>
          ) : (
            <div className="grid gap-5 lg:grid-cols-12 lg:items-center">
              {/* Left: Latest LP Epoch + 24h Settlement Tally */}
              <div className="space-y-3 lg:col-span-6 lg:border-r lg:border-brand-border/20 lg:pr-6">
                <div className="flex flex-wrap items-center justify-between gap-2">
                  <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
                    {i18n.t('liquidity.latestLpEpoch')}
                  </p>
                  {latestObs ? (
                    <StatusPill
                      tone={readinessTone(latestObs.readiness)}
                      label={readinessLabel(i18n, latestObs.readiness)}
                    />
                  ) : null}
                </div>
                <div className="flex flex-wrap items-baseline justify-between gap-3">
                  <span className="font-mono text-3xl font-bold tracking-tight tabular-nums text-content-primary sm:text-4xl">
                    {latestObs ? `#${i18n.fmt.number(latestObs.epoch)}` : i18n.t('analytics.unit.unavailable')}
                  </span>
                  {latestObs ? (
                    <span className="font-mono text-xs text-content-secondary">
                      {getExecutionPathLabels(i18n)[latestObs.executionPath]} · {i18n.code(latestObs.healthState)}
                    </span>
                  ) : null}
                </div>
                {settlements ? (
                  <div className="flex flex-wrap items-center gap-x-4 gap-y-1 border-t border-brand-border/15 pt-2.5 font-mono text-xs tabular-nums">
                    <span>
                      <strong className="text-positive">
                        {i18n.fmt.number(settlements.summary.confirmedSettlements24h)}
                      </strong>{' '}
                      <span className="text-content-tertiary">
                        {i18n.t('liquidity.confirmed24hEpochs', {
                          observedEpochs24h: settlements.summary.observedEpochs24h,
                        })}
                      </span>
                    </span>
                    <span
                      className={
                        settlements.summary.failedOrReverted24h > 0
                          ? 'font-semibold text-brand-orange'
                          : 'text-content-tertiary'
                      }
                    >
                      {i18n.t('liquidity.failed', {
                        failedOrReverted24h: i18n.fmt.number(settlements.summary.failedOrReverted24h),
                      })}
                    </span>
                    <span className="text-content-tertiary">
                      {i18n.t('liquidity.gasBumped', {
                        replacedAttempts24h: i18n.fmt.number(settlements.summary.replacedAttempts24h),
                      })}
                    </span>
                  </div>
                ) : null}
              </div>

              {/* Right: 7d Mark Freshness Gauge + Indexer Lag */}
              <div className="space-y-3 lg:col-span-6">
                <div className="space-y-1.5">
                  <div className="flex flex-wrap items-baseline justify-between gap-2 font-mono text-xs">
                    <span className="text-content-tertiary">{i18n.t('liquidity.period7dMarkFreshness')}</span>
                    {fresh7d ? (
                      <span className="tabular-nums">
                        <strong className={fresh7d.staleHours > 0 ? 'text-brand-yellow' : 'text-positive'}>
                          {i18n.t('liquidity.freshhoursExpectedhoursHrs', {
                            freshHours: i18n.fmt.number(fresh7d.freshHours),
                            expectedHours: i18n.fmt.number(fresh7d.expectedHours),
                          })}
                        </strong>{' '}
                        <span className="text-content-tertiary">
                          {i18n.t('liquidity.staleGapsObserved', {
                            staleHours: fresh7d.staleHours,
                            observedHours: i18n.fmt.number(fresh7d.observedHours),
                          })}
                        </span>
                      </span>
                    ) : (
                      <span className="text-content-tertiary">{i18n.t('analytics.unit.unavailable')}</span>
                    )}
                  </div>
                  <div className="h-2 w-full overflow-hidden border border-brand-border/20 bg-app-bg">
                    {fresh7d && fresh7d.expectedHours > 0 ? (
                      <div
                        className={fresh7d.staleHours > 0 ? 'h-full bg-brand-yellow' : 'h-full bg-positive'}
                        style={{
                          width: `${String(Math.min(100, Math.round((fresh7d.freshHours / fresh7d.expectedHours) * 100)))}%`,
                        }}
                      />
                    ) : null}
                  </div>
                </div>

                <dl className="grid grid-cols-1 gap-y-2 border-t border-brand-border/15 pt-2.5 font-mono text-xs sm:grid-cols-2 sm:divide-x sm:divide-brand-border/20">
                  <div className="flex items-baseline justify-between gap-3 sm:pr-4">
                    <dt className="text-content-tertiary">{i18n.t('liquidity.vaultIndexerLag')}</dt>
                    <dd
                      className={`font-semibold tabular-nums ${
                        activityIndexer && activityIndexer.lagSeconds > 120 ? 'text-brand-yellow' : 'text-positive'
                      }`}
                    >
                      {activityIndexer
                        ? i18n.t('liquidity.blkS', {
                            lagBlocks: i18n.fmt.number(activityIndexer.lagBlocks),
                            lagSeconds: i18n.fmt.number(activityIndexer.lagSeconds),
                          })
                        : '—'}
                    </dd>
                  </div>
                  <div className="flex items-baseline justify-between gap-3 sm:pl-4">
                    <dt className="text-content-tertiary">{i18n.t('liquidity.returnAttributionBlock')}</dt>
                    <dd className="font-semibold tabular-nums text-content-primary">
                      {forensics?.attributionWorker.indexedThroughBlock
                        ? i18n.fmt.number(BigInt(forensics.attributionWorker.indexedThroughBlock))
                        : activityIndexer
                          ? i18n.fmt.number(BigInt(activityIndexer.lastIndexedBlock))
                          : i18n.t('analytics.unit.unavailable')}
                    </dd>
                  </div>
                </dl>
              </div>
            </div>
          )}
        </Panel>
      </section>

      <PoolEfficiencySection
        data={efficiencyQuery.data}
        isLoading={efficiencyQuery.isLoading}
        isError={efficiencyQuery.isError}
        error={efficiencyQuery.error}
        onRetry={() => void efficiencyQuery.refetch()}
      />

      <PoolSolvencySection
        data={solvencyQuery.data}
        isLoading={solvencyQuery.isLoading}
        isError={solvencyQuery.isError}
        error={solvencyQuery.error}
        onRetry={() => void solvencyQuery.refetch()}
      />

      <DegradedModeRiskSection
        data={degradedRiskQuery.data}
        isLoading={degradedRiskQuery.isLoading}
        isError={degradedRiskQuery.isError}
        error={degradedRiskQuery.error}
        onRetry={() => void degradedRiskQuery.refetch()}
      />

      <PoolPayoffCurveSection
        solvency={solvencyQuery.data}
        fadRisk={fadRiskQuery.data}
        isLoading={solvencyQuery.isLoading || fadRiskQuery.isLoading}
        isError={fadRiskQuery.isError}
        error={fadRiskQuery.error}
        onRetry={() => void fadRiskQuery.refetch()}
      />

      <JuniorReturnAttributionSection
        data={attributionQuery.data}
        range={attributionRange}
        onRangeChange={setAttributionRange}
        isLoading={attributionQuery.isLoading}
        isError={attributionQuery.isError}
        error={attributionQuery.error}
        onRetry={() => void attributionQuery.refetch()}
      />

      <section aria-labelledby="settlement-masks-title" className="space-y-4">
        <div className="flex flex-wrap items-baseline justify-between gap-2">
          <div>
            <h2 id="settlement-masks-title" className="text-xl font-semibold">
              {i18n.t('liquidity.latestEpochSettlementMasks')}
            </h2>
            <p className="mt-1 text-xs text-content-tertiary">
              {i18n.t('liquidity.sanitizedOnChainSettlementmonitorlensObservationFlags')}
            </p>
          </div>
          {settlements?.monitorAddress ? (
            <div className="inline-flex items-center gap-1.5 font-mono text-xs text-content-secondary">
              <span title={settlements.monitorAddress}>
                {i18n.t('liquidity.monitor', { monitorAddress: shortAddress(settlements.monitorAddress) })}
              </span>
              <CopyButton value={settlements.monitorAddress} />
              <ArbiscanButton
                kind="address"
                value={settlements.monitorAddress}
                chainId={chainId}
              />
            </div>
          ) : null}
        </div>

        {settlementsQuery.isLoading ? (
          <Panel>
            <LoadingState rows={3} />
          </Panel>
        ) : settlementsQuery.isError && !awaitingDeploy ? (
          <ErrorState
            title={i18n.t('liquidity.settlementMonitorTelemetryUnavailable')}
            message={i18n.error(settlementsQuery.error)}
            onRetry={() => void settlementsQuery.refetch()}
          />
        ) : latestObs ? (
          <Panel className="space-y-4 p-5">
            <div className="flex flex-wrap items-center gap-3 text-xs text-content-secondary">
              <StatusPill
                tone={readinessTone(latestObs.readiness)}
                label={readinessLabel(i18n, latestObs.readiness)}
              />
              <span>
                {i18n.t('liquidity.observationComplete')}
                <strong className="text-content-primary">
                  {latestObs.observationComplete === null
                    ? i18n.t('analytics.unknown')
                    : latestObs.observationComplete
                      ? i18n.t('analytics.yes')
                      : i18n.t('analytics.no')}
                </strong>
              </span>
              <span>
                {i18n.t('liquidity.maturedWork')}
                <strong className="text-content-primary">
                  {latestObs.hasMaturedWork === null
                    ? i18n.t('analytics.unknown')
                    : latestObs.hasMaturedWork
                      ? i18n.t('liquidity.queued')
                      : i18n.t('analytics.none')}
                </strong>
              </span>
              <span>
                {i18n.t('liquidity.paused')}
                <strong className="text-content-primary">
                  {latestObs.paused === null
                    ? i18n.t('analytics.unknown')
                    : latestObs.paused
                      ? i18n.t('analytics.yes')
                      : i18n.t('analytics.no')}
                </strong>
              </span>
              <Link
                to={`/liquidity/epochs/${String(latestObs.epoch)}`}
                className="ml-auto font-mono font-semibold text-brand-peach hover:underline"
              >
                {i18n.t('liquidity.inspectEpoch', { epoch: latestObs.epoch })}
              </Link>
            </div>

            <div className="grid gap-3 sm:grid-cols-2">
              <MaskCard
                title={i18n.t('liquidity.operationalBlockerMask')}
                description={i18n.t('liquidity.conditionsPreventingEpochExecutionCooldownsPause')}
                kind="operationalBlocker"
                mask={latestObs.masks.operationalBlocker}
                severity="blocked"
              />
              <MaskCard
                title={i18n.t('liquidity.warningMask')}
                description={i18n.t('liquidity.nonBlockingAdvisoryFlagsSurfacedBy')}
                kind="warning"
                mask={latestObs.masks.warning}
                severity="warning"
              />
              <MaskCard
                title={i18n.t('liquidity.dependencyFailureMask')}
                description={i18n.t('liquidity.combinedStatusHealthDependencyFailuresOracle')}
                kind="dependencyFailure"
                mask={latestObs.masks.dependencyFailure}
                severity="blocked"
              />
              <MaskCard
                title={i18n.t('liquidity.criticalFaultMask')}
                description={i18n.t('liquidity.terminalNavOrAccountingInvariantViolations')}
                kind="criticalFault"
                mask={latestObs.masks.criticalFault}
                severity="blocked"
              />
            </div>
          </Panel>
        ) : (
          <Panel>
            <EmptyState
              title={i18n.t('liquidity.noSettlementMonitorObservationsAvailable')}
              message={i18n.t('liquidity.onceSettlementmonitorlensObservationsAreIndexedBy')}
            />
          </Panel>
        )}
      </section>

      <section aria-labelledby="recent-settlements-title" className="space-y-4">
        <div className="flex flex-wrap items-baseline justify-between gap-2">
          <h2 id="recent-settlements-title" className="text-xl font-semibold">
            {i18n.t('liquidity.recentLpEpochSettlements')}
          </h2>
          {settlements ? (
            <span className="text-xs text-content-tertiary">
              {i18n.t('liquidity.period24hBacklogEpochsDeferredEntries', {
                backlogEpochs24h: settlements.summary.backlogEpochs24h,
                deferredEntryEpochs24h: settlements.summary.deferredEntryEpochs24h,
              })}
            </span>
          ) : null}
        </div>

        {!settlementsQuery.isLoading && (settlements || forensics) ? (
          <SettlementContinuityStrip
            settlements={settlements?.recentSettlements ?? []}
            reports={forensics?.attributionWorker.recentReports}
          />
        ) : null}

        <Panel>
          {settlementsQuery.isLoading ? (
            <LoadingState rows={4} />
          ) : settlements && settlements.recentSettlements.length > 0 ? (
            <div className="overflow-x-auto">
              <table className="w-full min-w-4xl text-left text-sm">
                <caption className="sr-only">
                  {i18n.t('liquidity.recentHourlyLpEpochSettlementTransactions')}
                </caption>
                <thead className="border-b border-brand-border/25 text-xs text-content-tertiary">
                  <tr>
                    <th scope="col" className="px-4 py-3">
                      {i18n.t('liquidity.epoch')}
                    </th>
                    <th scope="col" className="px-4 py-3">
                      {i18n.t('analytics.status')}
                    </th>
                    <th scope="col" className="px-4 py-3">
                      {i18n.t('liquidity.path')}
                    </th>
                    <th scope="col" className="px-4 py-3 text-right">
                      {i18n.t('analytics.latency')}
                    </th>
                    <th scope="col" className="px-4 py-3 text-right">
                      {i18n.t('liquidity.seniorDepRed')}
                    </th>
                    <th scope="col" className="px-4 py-3 text-right">
                      {i18n.t('liquidity.juniorDepRed')}
                    </th>
                    <th scope="col" className="px-4 py-3">
                      {i18n.t('liquidity.flags')}
                    </th>
                    <th scope="col" className="px-4 py-3">
                      {i18n.t('analytics.tx')}
                    </th>
                  </tr>
                </thead>
                <tbody>
                  {settlements.recentSettlements.map((row) => {
                    const flags: string[] = []
                    if (row.seniorBacklog) flags.push(i18n.t('analytics.seniorBacklog'))
                    if (row.juniorBacklog) flags.push(i18n.t('analytics.juniorBacklog'))
                    if (row.entriesDeferred) flags.push(i18n.t('analytics.entriesDeferred'))
                    if (row.replacementCount > 0)
                      flags.push(i18n.t('liquidity.replaced', { replacementCount: i18n.fmt.number(row.replacementCount) }))
                    return (
                      <tr
                        key={`${String(row.epoch)}-${row.txHash ?? row.createdAt}`}
                        className="border-b border-brand-border/15 last:border-0"
                      >
                        <td className="px-4 py-3 font-mono">
                          <Link
                            to={`/liquidity/epochs/${String(row.epoch)}`}
                            className="font-semibold text-brand-peach hover:underline"
                          >
                            #{row.epoch}
                          </Link>
                        </td>
                        <td className="px-4 py-3">
                          <StatusPill tone={txStatusTone(row.status)} label={i18n.code(row.status)} />
                        </td>
                        <td className="px-4 py-3 text-xs text-content-secondary">
                          {getExecutionPathLabels(i18n)[row.executionPath]}
                        </td>
                        <td className="px-4 py-3 text-right font-mono text-xs tabular-nums">
                          {row.confirmationLatencySeconds !== null
                            ? i18n.t('analytics.unit.seconds', { value: i18n.fmt.number(row.confirmationLatencySeconds) })
                            : '—'}
                        </td>
                        <td className="px-4 py-3 text-right font-mono text-xs tabular-nums">
                          {i18n.fmt.formatCompactAssets(row.seniorDepositAssets)} /{' '}
                          {i18n.fmt.formatCompactAssets(row.seniorRedeemAssets)}
                        </td>
                        <td className="px-4 py-3 text-right font-mono text-xs tabular-nums">
                          {i18n.fmt.formatCompactAssets(row.juniorDepositAssets)} /{' '}
                          {i18n.fmt.formatCompactAssets(row.juniorRedeemAssets)}
                        </td>
                        <td className="px-4 py-3 text-xs text-content-secondary">
                          {flags.length > 0 ? flags.join(' · ') : i18n.t('liquidity.clean')}
                        </td>
                        <td className="whitespace-nowrap px-4 py-3 font-mono text-xs">
                          {row.txHash ? <TxHashLink txHash={row.txHash} /> : '—'}
                        </td>
                      </tr>
                    )
                  })}
                </tbody>
              </table>
            </div>
          ) : (
            <EmptyState
              title={i18n.t('liquidity.noLpEpochSettlementTransactionsRecorded')}
              message={i18n.t('liquidity.settledHourlyEpochTransactionsCapitalFlows')}
            />
          )}
        </Panel>
      </section>

      <section aria-labelledby="forensics-title" className="space-y-4">
        <h2 id="forensics-title" className="text-xl font-semibold">
          {i18n.t('liquidity.attributionResidualsVaultIndexerForensics')}
        </h2>

        {forensicsQuery.isLoading ? (
          <Panel>
            <LoadingState rows={3} />
          </Panel>
        ) : forensicsQuery.isError && !awaitingDeploy ? (
          <ErrorState
            title={i18n.t('liquidity.vaultForensicsUnavailable')}
            message={i18n.error(forensicsQuery.error)}
            onRetry={() => void forensicsQuery.refetch()}
          />
        ) : forensics ? (
          <div className="space-y-4">
            <div className="grid gap-4 lg:grid-cols-2">
              <FreshnessBar
                title={i18n.t('liquidity.period7DayHourlySnapshotCoverage')}
                windowData={forensics.snapshotFreshness.window7d}
              />
              <FreshnessBar
                title={i18n.t('liquidity.period30DayHourlySnapshotCoverage')}
                windowData={forensics.snapshotFreshness.window30d}
              />
            </div>

            <div className="grid gap-4 sm:grid-cols-2">
              <Panel className="p-5">
                <div className="flex flex-wrap items-center justify-between gap-2">
                  <h3 className="text-base font-semibold">{i18n.t('liquidity.vaultActivityIndexer')}</h3>
                  <StatusPill
                    tone={
                      !activityIndexer
                        ? 'unknown'
                        : activityIndexer.backfillComplete && activityIndexer.lagBlocks <= 120
                          ? 'ready'
                          : 'degraded'
                    }
                    label={
                      !activityIndexer
                        ? i18n.t('analytics.unit.unavailable')
                        : activityIndexer.backfillComplete
                          ? i18n.t('liquidity.backfillComplete')
                          : i18n.t('liquidity.backfilling')
                    }
                  />
                </div>
                {activityIndexer ? (
                  <dl className="mt-4 space-y-2 text-xs">
                    <div className="flex justify-between gap-3">
                      <dt className="text-content-tertiary">{i18n.t('liquidity.indexedSafeHead')}</dt>
                      <dd className="font-mono tabular-nums">
                        {i18n.fmt.number(BigInt(activityIndexer.lastIndexedBlock))} /{' '}
                        {i18n.fmt.number(BigInt(activityIndexer.safeHeadBlock))}
                      </dd>
                    </div>
                    <div className="flex justify-between gap-3">
                      <dt className="text-content-tertiary">{i18n.t('liquidity.blockTimeLag')}</dt>
                      <dd className="font-mono tabular-nums">
                        {i18n.t('liquidity.blocksS', {
                          lagBlocks: activityIndexer.lagBlocks,
                          lagSeconds: activityIndexer.lagSeconds,
                        })}
                      </dd>
                    </div>
                    <div className="flex justify-between gap-3">
                      <dt className="text-content-tertiary">{i18n.t('liquidity.lastSuccessfulPoll')}</dt>
                      <dd className="font-mono tabular-nums">
                        {i18n.t('liquidity.sAgo', { pollAgeSeconds: activityIndexer.pollAgeSeconds })}
                      </dd>
                    </div>
                  </dl>
                ) : (
                  <p className="mt-3 text-xs text-content-tertiary">{i18n.t('liquidity.noIndexerStateRecorded')}</p>
                )}
              </Panel>

              <Panel className="p-5">
                <div className="flex flex-wrap items-center justify-between gap-2">
                  <h3 className="text-base font-semibold">{i18n.t('liquidity.depositAttributionIndexer')}</h3>
                  <StatusPill
                    tone={!depositAttr ? 'unknown' : depositAttr.backfillComplete ? 'ready' : 'degraded'}
                    label={
                      !depositAttr
                        ? i18n.t('analytics.unit.unavailable')
                        : depositAttr.backfillComplete
                          ? i18n.t('liquidity.backfillComplete')
                          : i18n.t('liquidity.backfilling')
                    }
                  />
                </div>
                {depositAttr ? (
                  <dl className="mt-4 space-y-2 text-xs">
                    <div className="flex justify-between gap-3">
                      <dt className="text-content-tertiary">{i18n.t('liquidity.confirmedThroughBlock')}</dt>
                      <dd className="font-mono tabular-nums">
                        {i18n.fmt.number(BigInt(depositAttr.confirmedThroughBlock))}
                      </dd>
                    </div>
                    <div className="flex justify-between gap-3">
                      <dt className="text-content-tertiary">{i18n.t('liquidity.lastSuccessfulPoll')}</dt>
                      <dd className="font-mono tabular-nums">
                        {i18n.t('liquidity.sAgo', { pollAgeSeconds: depositAttr.pollAgeSeconds })}
                      </dd>
                    </div>
                  </dl>
                ) : (
                  <p className="mt-3 text-xs text-content-tertiary">
                    {i18n.t('liquidity.noDepositAttributionStateRecorded')}
                  </p>
                )}
              </Panel>
            </div>

            <Panel>
              <div className="border-b border-brand-border/20 px-5 py-4">
                <h3 className="text-base font-semibold">
                  {i18n.t('liquidity.recentJuniorReturnAttributionResidualAudits')}
                </h3>
                <p className="mt-1 text-xs text-content-tertiary">
                  {i18n.t('liquidity.verifiesExactReconciliationBetween7Day')}
                </p>
              </div>
              {forensics.attributionWorker.recentReports.length > 0 ? (
                <div className="overflow-x-auto">
                  <table className="w-full min-w-3xl text-left text-sm">
                    <caption className="sr-only">
                      {i18n.t('liquidity.juniorVaultReturnAttributionResidualAudit')}
                    </caption>
                    <thead className="border-b border-brand-border/25 text-xs text-content-tertiary">
                      <tr>
                        <th scope="col" className="px-4 py-3">
                          {i18n.t('liquidity.blockRange')}
                        </th>
                        <th scope="col" className="px-4 py-3 text-right">
                          {i18n.t('liquidity.traceBlocks')}
                        </th>
                        <th scope="col" className="px-4 py-3 text-right">
                          {i18n.t('liquidity.period7dReturn')}
                        </th>
                        <th scope="col" className="px-4 py-3 text-right">
                          {i18n.t('liquidity.netReturn')}
                        </th>
                        <th scope="col" className="px-4 py-3 text-right">
                          {i18n.t('liquidity.juniorLiqFees')}
                        </th>
                        <th scope="col" className="px-4 py-3">
                          {i18n.t('liquidity.attributionAccuracy')}
                        </th>
                        <th scope="col" className="px-4 py-3">
                          {i18n.t('liquidity.updated')}
                        </th>
                      </tr>
                    </thead>
                    <tbody>
                      {forensics.attributionWorker.recentReports.map((report) => (
                        <tr
                          key={`${report.startBlockNumber}-${report.endBlockNumber}`}
                          className="border-b border-brand-border/15 last:border-0"
                        >
                          <td className="px-4 py-3 font-mono text-xs tabular-nums">
                            <div>
                              {i18n.fmt.number(BigInt(report.startBlockNumber))} →{' '}
                              {i18n.fmt.number(BigInt(report.endBlockNumber))}
                            </div>
                            <span className="text-2xs text-content-tertiary">
                              {i18n.t('liquidity.schemaV', { schemaVersion: report.schemaVersion })}
                            </span>
                          </td>
                          <td className="px-4 py-3 text-right font-mono text-xs tabular-nums">
                            {report.sourceBlockCount != null ? i18n.fmt.number(report.sourceBlockCount) : '—'}
                          </td>
                          <td className="px-4 py-3 text-right font-mono text-xs tabular-nums">
                            {report.reportedReturnPp !== null
                              ? `${report.reportedReturnPp > 0 ? '+' : ''}${i18n.fmt.percent(report.reportedReturnPp, 4)}`
                              : '—'}
                          </td>
                          <td className="px-4 py-3 text-right font-mono text-xs tabular-nums">
                            {i18n.fmt.formatCompactAssets(report.netReturnUsdg)}
                          </td>
                          <td className="px-4 py-3 text-right font-mono text-xs tabular-nums">
                            {i18n.fmt.formatCompactAssets(report.liquidationFeesUsdg)}
                          </td>
                          <td className="px-4 py-3">
                            <ResidualAccuracyMeter report={report} />
                          </td>
                          <td className="px-4 py-3 text-xs text-content-secondary">
                            {i18n.fmt.formatUtc(report.updatedAt)}
                          </td>
                        </tr>
                      ))}
                    </tbody>
                  </table>
                </div>
              ) : (
                <EmptyState
                  title={i18n.t('liquidity.noAttributionReportsCachedYet')}
                  message={i18n.t('liquidity.traceProven7DayJuniorAttribution')}
                />
              )}
            </Panel>
          </div>
        ) : (
          <Panel>
            <EmptyState
              title={i18n.t('liquidity.vaultForensicsAwaitingBackendEndpoint')}
              message={i18n.t('liquidity.snapshotFreshnessAttributionResidualAuditsAnd')}
            />
          </Panel>
        )}
      </section>

      <OnchainEventTrace
        title={i18n.t('liquidity.liveLpVaultEvents')}
        subtitle={i18n.t('liquidity.indexedSeniorJuniorErc7540Async')}
        events={liquidityEventsQuery.data?.events ?? []}
        isLoading={liquidityEventsQuery.isLoading}
        isError={liquidityEventsQuery.isError}
        awaitingDeploy={
          liquidityEventsQuery.error instanceof InsightsApiError && liquidityEventsQuery.error.status === 404
        }
        errorMessage={i18n.error(liquidityEventsQuery.error)}
        onRetry={() => void liquidityEventsQuery.refetch()}
        filters={getLiquidityEventCategoryTabs(i18n)}
        activeFilter={vaultEventCategory}
        onFilterChange={setVaultEventCategory}
        pageSize={liquidityEventPagination.pageSize}
        page={liquidityEventPagination.page}
        hasMore={Boolean(
          liquidityEventsQuery.data?.hasMore && liquidityEventsQuery.data.nextCursor,
        )}
        isFetchingPage={liquidityEventsQuery.isFetching && !liquidityEventsQuery.isLoading}
        onPrevPage={liquidityEventPagination.goPrev}
        onNextPage={() => {
          liquidityEventPagination.goNext(liquidityEventsQuery.data?.nextCursor)
        }}
        onFirstPage={liquidityEventPagination.goFirst}
        extraControls={
          <SlidingGroup
            indicatorClassName="selected-control"
            className="inline-flex max-w-full flex-wrap border border-brand-border/30 bg-app-bg p-0.5 font-mono text-xs"
            role="group"
            aria-label={i18n.t('liquidity.vaultTrancheFilter')}
          >
            {getLiquidityTrancheOptions(i18n).map((opt) => (
              <button
                key={opt.id}
                type="button"
                aria-pressed={vaultEventTranche === opt.id}
                onClick={() => {
                  setVaultEventTranche(opt.id)
                }}
                className={`min-h-touch flex-1 cursor-pointer px-2 py-1 font-semibold transition-colors lg:min-h-control ${
                  vaultEventTranche === opt.id
                    ? 'text-brand-peach'
                    : 'text-content-secondary hover:text-content-primary'
                }`}
              >
                {opt.label}
              </button>
            ))}
          </SlidingGroup>
        }
        fromPath="/liquidity"
        caption={i18n.t('liquidity.liveSeniorAndJuniorLpVault')}
      />

      <div className="flex flex-wrap items-center justify-between gap-4 border-t border-brand-border/20 pt-4 text-sm font-semibold">
        <a href={withInsightsSource(vaultsAppUrl(chainId))} className="text-brand-peach hover:underline">
          {i18n.t('liquidity.liveTvlSharePricesReturnBreakdown')}
        </a>
      </div>
    </AnalyticsPage>
  )
}
