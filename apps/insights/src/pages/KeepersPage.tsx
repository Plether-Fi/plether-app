import { type Messages, useMessages } from '../i18n/keepers'
import { useState } from 'react'
import { Link } from 'react-router-dom'
import { InsightsApiError, isLowEthBalance, useKeepersActivity, useKeepersStatus, type KeeperRoleId } from '../api'
import { AnalyticsPage } from '../components/AnalyticsPage'
import { AddressAvatar } from '../components/AddressAvatar'
import { DataFreshnessBanner } from '../components/DataFreshnessBanner'
import { StatusPill, type StatusTone } from '../components/StatusPill'
import { TxHashLink } from '../components/TxHashLink'
import { DashboardHeading, EmptyState, ErrorState, LoadingState, Panel } from '../components/ui'
import { useProtocolContext } from '../hooks/useProtocolContext'
import { resolvePerpsChain } from '../utils/chain'
import { shortAddress } from '../utils/format'
import { SlidingGroup } from '../components/SlidingGroup'

type KeeperRoleFilter = 'all' | KeeperRoleId

interface RoleSurface {
  id: KeeperRoleId
  label: string
  contract: string
  contractKey: string
  detectionRule: string
  indexingStatus: 'indexed' | 'pending'
}

function getRoleSurfaces(i18n: Messages): RoleSurface[] {
  return [
    {
      id: 'order_execution',
      label: i18n.t('keepers.orderExecution'),
      contract: 'OrderRouter',
      contractKey: 'orderRouter',
      detectionRule: i18n.t('keepers.txFromOnExecutedV3Open'),
      indexingStatus: 'indexed',
    },
    {
      id: 'lp_settlement',
      label: i18n.t('keepers.lpSettlement'),
      contract: 'HousePool',
      contractKey: 'housePool',
      detectionRule: i18n.t('keepers.txFromOnCanonicalHousepoolLpepochsettled'),
      indexingStatus: 'indexed',
    },
    {
      id: 'protection',
      label: i18n.t('analytics.tpSlProtection'),
      contract: 'PositionProtectionBook',
      contractKey: 'positionProtectionBook',
      detectionRule: i18n.t('keepers.txFromOnPositionprotectiontriggeredExecutions'),
      indexingStatus: 'indexed',
    },
    {
      id: 'liquidation',
      label: i18n.t('analytics.liquidation'),
      contract: 'CfdEngine',
      contractKey: 'cfdEngine',
      detectionRule: i18n.t('keepers.txFromOnPositionliquidatedTransactionsKeeperbountyassets'),
      indexingStatus: 'indexed',
    },
    {
      id: 'oracle',
      label: i18n.t('keepers.oracleUpdates'),
      contract: 'PletherOracle',
      contractKey: 'pletherOracle',
      detectionRule: i18n.t('keepers.standaloneOnChainPletheroraclePricePush'),
      indexingStatus: 'pending',
    },
  ]
}

function getRoleLabels(i18n: Messages): Record<string, string> {
  return {
    order_execution: i18n.t('analytics.orders'),
    lp_settlement: i18n.t('keepers.lpSettlement2'),
    protection: i18n.t('analytics.protection2'),
    liquidation: i18n.t('analytics.liquidation'),
    oracle: i18n.t('analytics.oracle'),
  }
}

function isEndpointNotDeployed(error: unknown): boolean {
  return error instanceof InsightsApiError && error.status === 404
}

export function KeepersPage() {
  const protocol = useProtocolContext()
  const keepersQuery = useKeepersStatus()
  const activityQuery = useKeepersActivity(50)
  const [roleFilter, setRoleFilter] = useState<KeeperRoleFilter>('all')
  const [search, setSearch] = useState('')

  const statusData = keepersQuery.data
  const activityData = activityQuery.data
  const i18n = useMessages(statusData?.network.settlementAssetSymbol ?? activityData?.network.settlementAssetSymbol)
  const chainId = statusData?.network.chainId ?? activityData?.network.chainId ?? protocol.chainId
  const chain = resolvePerpsChain(chainId)
  const releaseVersion =
    statusData?.network.releaseVersion ?? activityData?.network.releaseVersion ?? protocol.releaseVersion

  const awaitingDeploy = isEndpointNotDeployed(keepersQuery.error) || isEndpointNotDeployed(activityQuery.error)

  const selectedSurface = getRoleSurfaces(i18n).find((surface) => surface.id === roleFilter) ?? null
  const normalizedSearch = search.trim().toLowerCase()

  const filteredKeepers =
    statusData?.keepers.filter((keeper) => {
      const matchesRole = roleFilter === 'all' || keeper.roles.includes(roleFilter)
      const matchesSearch =
        normalizedSearch.length === 0 || keeper.address.toLowerCase().includes(normalizedSearch)
      return matchesRole && matchesSearch
    }) ?? []

  const filteredActivity =
    activityData?.activity.filter((item) => {
      const matchesRole = roleFilter === 'all' || item.role === roleFilter
      const matchesSearch =
        normalizedSearch.length === 0 ||
        item.keeperAddress.toLowerCase().includes(normalizedSearch) ||
        item.txHash.toLowerCase().includes(normalizedSearch)
      return matchesRole && matchesSearch
    }) ?? []

  const bannerTone: StatusTone = awaitingDeploy
    ? 'unknown'
    : keepersQuery.isError && activityQuery.isError
      ? 'blocked'
      : statusData && statusData.summary.activeKeepers24h > 0
        ? 'live'
        : keepersQuery.isLoading
          ? 'unknown'
          : 'stale'

  const bannerLabel = awaitingDeploy
    ? i18n.t('analytics.awaitingStage2BackendDeploy')
    : keepersQuery.isError && activityQuery.isError
      ? i18n.t('keepers.keeperTelemetryUnavailable')
      : statusData
        ? i18n.t('keepers.activeKeepers24h', {
            activeKeepers24h: i18n.fmt.number(statusData.summary.activeKeepers24h),
          })
        : keepersQuery.isLoading
          ? i18n.t('keepers.scanningOnChainKeepers')
          : i18n.t('keepers.noKeeperExecutionsDetected')

  const summary = statusData?.summary ?? null
  const latencyDisplay =
    summary && (summary.latencyP50Seconds !== null || summary.latencyP95Seconds !== null)
      ? `${summary.latencyP50Seconds !== null ? i18n.t('analytics.unit.seconds', { value: i18n.fmt.number(summary.latencyP50Seconds) }) : '—'} / ${summary.latencyP95Seconds !== null ? i18n.t('analytics.unit.seconds', { value: i18n.fmt.number(summary.latencyP95Seconds) }) : '—'}`
      : undefined

  return (
    <AnalyticsPage assetSymbol={i18n.assetSymbol} className="space-y-8">
      <DataFreshnessBanner
        loading={keepersQuery.isLoading}
        networkName={chain.name}
        isTestnet={chain.isTestnet}
        releaseVersion={releaseVersion}
        blockNumber={protocol.blockNumber}
        observedAt={statusData?.observedAt ?? protocol.observedAt}
        tone={bannerTone}
        statusLabel={bannerLabel}
        note={i18n.t('keepers.permissionlessTxFromDiscoveryLiveEth')}
      />

      <header>
        <DashboardHeading
          label={i18n.t('keepers.permissionlessOnChainKeepers')}
          title={i18n.t('keepers.detectedKeepersLatencyEthBalances')}
        >
          {i18n.t('keepers.protocolExecutionIsPermissionlessEveryAddress')}
        </DashboardHeading>
      </header>

      {awaitingDeploy ? (
        <div role="status" className="border border-warning/40 bg-warning/10 px-4 py-3 text-sm text-warning">
          <strong>{i18n.t('keepers.connectedBackendDoesNotServeStage')}</strong>
          {i18n.rich('keepers.deployTheUpdatedBackendContainingAnd', {
            code: <code className="font-mono text-xs">{'/api/insights/v1/keepers/status'}</code>,
            code2: <code className="font-mono text-xs">{'/api/insights/v1/keepers/activity'}</code>,
          })}
        </div>
      ) : null}

      <section aria-labelledby="keepers-summary-title">
        <h2 id="keepers-summary-title" className="sr-only">
          {i18n.t('keepers.ecosystemSummary')}
        </h2>
        <Panel className="space-y-4 p-4 sm:p-6">
          {keepersQuery.isLoading ? (
            <LoadingState rows={3} />
          ) : !summary ? (
            <div className="font-mono text-xs text-content-tertiary">
              {i18n.rich('keepers.keeperFleetTelemetry', {
                strong: <strong className="text-content-secondary">{i18n.t('analytics.unit.unavailable')}</strong>,
              })}
            </div>
          ) : (
            <>
              <div className="flex flex-wrap items-end justify-between gap-4">
                <div>
                  <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
                    {i18n.t('keepers.period24hPermissionlessKeeperExecutions')}
                  </p>
                  <div className="mt-1 flex flex-wrap items-baseline gap-3">
                    <span className="font-mono text-3xl font-bold tracking-tight tabular-nums text-content-primary sm:text-4xl">
                      {i18n.fmt.number(summary.executions24h)}
                    </span>
                    <span className="font-mono text-sm font-semibold tabular-nums text-content-secondary">
                      {i18n.t('keepers.activeKeeperCount', {
                        activeKeepers24h: summary.activeKeepers24h,
                      })}
                    </span>
                  </div>
                </div>

                <dl className="flex flex-wrap gap-x-6 gap-y-2 font-mono text-xs">
                  <div>
                    <dt className="text-content-tertiary">{i18n.t('keepers.latencyP50P95')}</dt>
                    <dd
                      className={`mt-0.5 text-base font-bold tabular-nums ${latencyDisplay ? 'text-content-primary' : 'text-content-tertiary'}`}
                    >
                      {latencyDisplay ?? i18n.t('analytics.unit.unavailable')}
                    </dd>
                  </div>
                  <div>
                    <dt className="text-content-tertiary">{i18n.t('keepers.bountiesPaid24h')}</dt>
                    <dd className="mt-0.5 text-base font-bold tabular-nums text-content-primary">
                      {i18n.fmt.formatCompactAssets(summary.bountiesPaid24hAssets)}
                    </dd>
                  </div>
                </dl>
              </div>

              {/* Fleet Execution Concentration Bar */}
              {(statusData?.keepers.length ?? 0) > 0 ? (
                <div className="space-y-1.5 border-t border-brand-border/20 pt-3">
                  <div className="flex flex-wrap items-center justify-between gap-2 font-mono text-xs text-content-tertiary">
                    <span>{i18n.t('keepers.period24hExecutionShareByDetectedKeeper')}</span>
                    <span>{i18n.t('keepers.ordersEpochsProtectionsLiquidations')}</span>
                  </div>
                  {(() => {
                    const colors = ['var(--color-chart-mint)', 'var(--color-chart-amber)', 'var(--color-chart-blue)', 'var(--color-chart-violet)', 'var(--color-chart-gold)']
                    const topKeepers = (statusData?.keepers ?? []).slice(0, 5).filter((k) => (k.shareBps ?? 0) > 0)
                    const assignedBps = topKeepers.reduce((sum, k) => sum + (k.shareBps ?? 0), 0)
                    const remainderBps = Math.max(0, 10000 - assignedBps)
                    return (
                      <>
                        <div className="flex h-2.5 w-full overflow-hidden border border-brand-border/20 bg-app-bg">
                          {topKeepers.map((k, idx) => (
                            <div
                              key={k.address}
                              title={`${shortAddress(k.address)}: ${i18n.fmt.formatRateBps(k.shareBps)}`}
                              style={{
                                width: `${String((k.shareBps ?? 0) / 100)}%`,
                                background: colors[idx % colors.length],
                              }}
                            />
                          ))}
                          {remainderBps > 0 ? (
                            <div
                              title={i18n.t('keepers.otherUnattributed', {
                                remainderBps: i18n.fmt.formatRateBps(remainderBps),
                              })}
                              className="bg-brand-border/30"
                              style={{ width: `${String(remainderBps / 100)}%` }}
                            />
                          ) : null}
                        </div>
                        <div className="flex flex-wrap gap-x-4 gap-y-1 font-mono text-xs text-content-secondary">
                          {topKeepers.map((k, idx) => (
                            <Link
                              key={k.address}
                              to={`/keepers/${k.address}`}
                              className="inline-flex items-center gap-1.5 hover:text-brand-peach"
                            >
                              <span className="h-2 w-2" style={{ background: colors[idx % colors.length] }} />
                              <span>{shortAddress(k.address)}</span>
                              <span className="text-content-tertiary">{i18n.fmt.formatRateBps(k.shareBps)}</span>
                            </Link>
                          ))}
                        </div>
                      </>
                    )
                  })()}
                </div>
              ) : null}
            </>
          )}
        </Panel>
      </section>

      <section aria-labelledby="keepers-detected-title" className="space-y-4">
        <div className="flex flex-col justify-between gap-4 lg:flex-row lg:items-end">
          <div>
            <h2 id="keepers-detected-title" className="text-xl font-semibold">
              {i18n.t('keepers.detectedOnChainKeepers')}
            </h2>
            <p className="mt-1 text-xs text-content-tertiary">
              {i18n.t('keepers.rankedDynamicallyByOnChainExecutions')}
            </p>
          </div>

          <div className="w-full sm:max-w-xs">
            <label htmlFor="keeper-address-filter" className="sr-only">
              {i18n.t('keepers.filterKeeperAddress')}
            </label>
            <input
              id="keeper-address-filter"
              type="search"
              value={search}
              onChange={(event) => {
                setSearch(event.target.value)
              }}
              placeholder={i18n.t('keepers.filterKeeperAddress0x')}
              className="min-h-touch w-full border border-brand-border/35 bg-app-bg px-4 py-2 font-mono text-base lg:min-h-control lg:text-sm placeholder:font-sans placeholder:text-content-tertiary"
            />
          </div>
        </div>

        <SlidingGroup
          className="grid grid-cols-2 gap-2 xs:flex xs:flex-wrap"
          role="group"
          aria-label={i18n.t('keepers.filterKeepersByRole')}
        >
          <button
            type="button"
            aria-pressed={roleFilter === 'all'}
            onClick={() => {
              setRoleFilter('all')
            }}
            className={`min-h-touch border px-3 py-1.5 lg:min-h-control text-xs font-semibold transition-colors ${
              roleFilter === 'all'
                ? 'border-transparent text-brand-peach'
                : 'border-brand-border/30 text-content-secondary hover:border-interactive/50 hover:text-content-primary'
            }`}
          >
            {i18n.t('keepers.allRoles')}
          </button>
          {getRoleSurfaces(i18n).map((surface) => (
            <button
              key={surface.id}
              type="button"
              aria-pressed={roleFilter === surface.id}
              onClick={() => {
                setRoleFilter(surface.id)
              }}
              className={`min-h-touch border px-3 py-1.5 lg:min-h-control text-xs font-semibold transition-colors ${
                roleFilter === surface.id
                  ? 'border-transparent text-brand-peach'
                  : 'border-brand-border/30 text-content-secondary hover:border-interactive/50 hover:text-content-primary'
              }`}
            >
              {surface.label}
            </button>
          ))}
        </SlidingGroup>

        <Panel>
          {keepersQuery.isLoading ? (
            <LoadingState rows={4} />
          ) : keepersQuery.isError && !awaitingDeploy ? (
            <ErrorState
              title={i18n.t('keepers.keeperDiscoveryUnavailable')}
              message={i18n.error(keepersQuery.error)}
              onRetry={() => void keepersQuery.refetch()}
            />
          ) : filteredKeepers.length > 0 ? (
            <div className="overflow-x-auto">
              <table className="w-full min-w-3xl text-left text-sm">
                <caption className="sr-only">{i18n.t('keepers.permissionlessOnChainKeepersDetectedBy')}</caption>
                <thead className="border-b border-brand-border/25 text-xs text-content-tertiary">
                  <tr>
                    <th scope="col" className="px-4 py-3">
                      {i18n.t('keepers.keeperAddress')}
                    </th>
                    <th scope="col" className="px-4 py-3">
                      {i18n.t('keepers.observedRoles')}
                    </th>
                    <th scope="col" className="px-4 py-3 text-right">
                      {i18n.t('keepers.executions24h')}
                    </th>
                    <th scope="col" className="px-4 py-3 text-right">
                      {i18n.t('keepers.share')}
                    </th>
                    <th scope="col" className="px-4 py-3 text-right">
                      {i18n.t('keepers.latencyP50P95')}
                    </th>
                    <th scope="col" className="px-4 py-3 text-right">
                      {i18n.t('keepers.ethBalance')}
                    </th>
                    <th scope="col" className="px-4 py-3 text-right">
                      {i18n.t('keepers.bountiesEarned')}
                    </th>
                    <th scope="col" className="px-4 py-3 text-right">
                      {i18n.t('analytics.lastActive')}
                    </th>
                  </tr>
                </thead>
                <tbody>
                  {filteredKeepers.map((keeper) => {
                    const lowEth = isLowEthBalance(keeper.ethBalanceWei)
                    const sharePct =
                      keeper.shareBps !== null ? Math.min(100, keeper.shareBps / 100) : 0
                    return (
                      <tr
                        key={keeper.address}
                        className="border-b border-brand-border/15 last:border-0"
                      >
                        <td className="whitespace-nowrap px-4 py-3 font-mono text-xs">
                          <Link
                            to={`/keepers/${keeper.address.toLowerCase()}`}
                            title={keeper.address}
                            className="inline-flex items-center gap-2 text-brand-peach hover:underline"
                          >
                            <AddressAvatar address={keeper.address} />
                            {shortAddress(keeper.address)}
                          </Link>
                        </td>
                        <td className="px-4 py-3">
                          <div className="flex flex-wrap gap-1">
                            {keeper.roles.map((role) => (
                              <span
                                key={role}
                                className="border border-brand-border/30 bg-app-bg px-2 py-0.5 text-xs font-semibold text-content-secondary"
                              >
                                {getRoleLabels(i18n)[role] ?? role}
                              </span>
                            ))}
                          </div>
                        </td>
                        <td className="px-4 py-3 text-right font-mono tabular-nums">
                          {i18n.fmt.number(keeper.executions24h)}
                        </td>
                        <td className="px-4 py-3 text-right font-mono text-xs tabular-nums">
                          <div className="flex items-center justify-end">
                            <div className="hidden h-1.5 w-14 shrink-0 overflow-hidden bg-surface-raised sm:block">
                              <div
                                className="h-full bg-chart-accent"
                                style={{ width: `${sharePct.toFixed(1)}%` }}
                              />
                            </div>
                            <span className="sm:min-w-rate">{i18n.fmt.formatRateBps(keeper.shareBps)}</span>
                          </div>
                        </td>
                        <td className="whitespace-nowrap px-4 py-3 text-right font-mono text-xs tabular-nums">
                          {keeper.latencyP50Seconds !== null || keeper.latencyP95Seconds !== null
                            ? `${keeper.latencyP50Seconds !== null ? i18n.t('analytics.unit.seconds', { value: i18n.fmt.number(keeper.latencyP50Seconds) }) : '—'} / ${keeper.latencyP95Seconds !== null ? i18n.t('analytics.unit.seconds', { value: i18n.fmt.number(keeper.latencyP95Seconds) }) : '—'}`
                            : '—'}
                        </td>
                        <td className="whitespace-nowrap px-4 py-3 text-right font-mono text-xs tabular-nums">
                          <div className="flex items-center justify-end gap-2">
                            {lowEth ? <StatusPill tone="degraded" label={i18n.t('keepers.low')} /> : null}
                            <span
                              className={
                                keeper.ethBalanceWei == null ? 'text-content-tertiary' : 'text-content-primary'
                              }
                            >
                              {i18n.fmt.formatEthWei(keeper.ethBalanceWei)}
                            </span>
                          </div>
                        </td>
                        <td className="whitespace-nowrap px-4 py-3 text-right font-mono text-xs tabular-nums">
                          {i18n.fmt.formatCompactAssets(keeper.bountiesEarnedAssets)}
                        </td>
                        <td className="px-4 py-3 text-right font-mono text-xs tabular-nums text-content-secondary">
                          <div>#{i18n.fmt.number(BigInt(keeper.lastActiveBlock))}</div>
                          <div className="text-xs text-content-tertiary">
                            {i18n.fmt.formatUtc(keeper.lastActiveAt)}
                          </div>
                        </td>
                      </tr>
                    )
                  })}
                </tbody>
              </table>
            </div>
          ) : statusData?.keepers.length === 0 ? (
            <EmptyState
              title={i18n.t('keepers.noActiveKeepers')}
              message={i18n.t('keepers.noKeeperExecutionsWereRecordedIn')}
            />
          ) : (
            <EmptyState
              title={
                statusData
                  ? i18n.t('keepers.noMatchingKeepers')
                  : i18n.t('keepers.keeperDiscoveryFeedAwaitingBackendEndpoint')
              }
              message={
                statusData
                  ? i18n.t('keepers.noDetectedOnChainKeepersMatch')
                  : selectedSurface
                    ? i18n.t('keepers.onceApiInsightsV1KeepersStatus', {
                        label: selectedSurface.label.toLowerCase(),
                        contract: selectedSurface.contract,
                      })
                    : i18n.t('keepers.onceApiInsightsV1KeepersStatusIsConnected')
              }
            />
          )}
        </Panel>
      </section>

      <section aria-labelledby="keepers-surfaces-title" className="space-y-4">
        <div className="flex flex-wrap items-baseline justify-between gap-2">
          <h2 id="keepers-surfaces-title" className="text-xl font-semibold">
            {i18n.t('keepers.indexedPermissionlessSurfaces')}
          </h2>
          <Link to="/infra" className="text-sm font-semibold text-brand-peach hover:underline">
            {i18n.t('keepers.aaBundlerInfraReadiness')}
          </Link>
        </div>
        <div className="grid gap-3 sm:grid-cols-2 lg:grid-cols-5">
          {getRoleSurfaces(i18n).map((surface) => (
            <Panel key={surface.id} className="flex flex-col gap-2 p-4">
              <div>
                <StatusPill
                  tone={surface.indexingStatus === 'indexed' ? 'info' : 'degraded'}
                  label={
                    surface.indexingStatus === 'indexed'
                      ? i18n.t('keepers.indexed')
                      : i18n.t('keepers.indexerPending')
                  }
                />
              </div>
              <div className="min-w-0">
                <Link
                  to={`/protocol/contracts/${surface.contractKey}`}
                  className="block truncate font-mono text-xs text-brand-peach hover:underline"
                  title={i18n.t('keepers.inspectSmartContract', { contract: surface.contract })}
                >
                  {surface.contract}
                </Link>
                <h3 className="mt-1 text-sm font-semibold wrap-anywhere">{surface.label}</h3>
              </div>
              <p className="text-xs leading-5 text-content-secondary wrap-anywhere">{surface.detectionRule}</p>
            </Panel>
          ))}
        </div>
      </section>

      <section aria-labelledby="keepers-feed-title" className="space-y-4">
        <h2 id="keepers-feed-title" className="text-xl font-semibold">
          {i18n.t('keepers.recentPermissionlessKeeperActivity')}
        </h2>
        <Panel>
          {activityQuery.isLoading ? (
            <LoadingState rows={4} />
          ) : activityQuery.isError && !awaitingDeploy ? (
            <ErrorState
              title={i18n.t('keepers.keeperActivityUnavailable')}
              message={i18n.error(activityQuery.error)}
              onRetry={() => void activityQuery.refetch()}
            />
          ) : filteredActivity.length > 0 ? (
            <div className="overflow-x-auto">
              <table className="w-full min-w-2xl sm:min-w-3xl text-left text-sm">
                <caption className="sr-only">
                  {i18n.t('keepers.recentOnChainPermissionlessKeeperExecutions')}
                </caption>
                <thead className="border-b border-brand-border/25 text-xs text-content-tertiary">
                  <tr>
                    <th scope="col" className="px-3 py-3 sm:px-4">
                      {i18n.t('analytics.timeUtc')}
                    </th>
                    <th scope="col" className="px-3 py-3 sm:px-4">
                      {i18n.t('analytics.tx')}
                    </th>
                    <th scope="col" className="px-3 py-3 sm:px-4">
                      {i18n.t('analytics.role')}
                    </th>
                    <th scope="col" className="px-3 py-3 sm:px-4">
                      {i18n.t('analytics.keeper')}
                    </th>
                    <th scope="col" className="px-3 py-3 sm:px-4 text-right">
                      {i18n.t('analytics.latency')}
                    </th>
                    <th scope="col" className="px-3 py-3 sm:px-4 text-right">
                      {i18n.t('keepers.bounty')}
                    </th>
                    <th scope="col" className="px-3 py-3 sm:px-4 text-right">
                      {i18n.t('analytics.block2')}
                    </th>
                  </tr>
                </thead>
                <tbody>
                  {filteredActivity.map((item, index) => (
                    <tr
                      key={`${item.txHash}-${item.role}-${String(index)}`}
                      className="border-b border-brand-border/15 last:border-0"
                    >
                      <td className="whitespace-nowrap px-3 py-3 sm:px-4 font-mono text-xs tabular-nums text-content-secondary">
                        {i18n.fmt.formatUtc(item.occurredAt)}
                      </td>
                      <td className="whitespace-nowrap px-3 py-3 sm:px-4">
                        <TxHashLink txHash={item.txHash} state={{ from: '/keepers' }} />
                      </td>
                      <td className="px-3 py-3 sm:px-4">
                        <span className="border border-brand-border/30 bg-app-bg px-2 py-0.5 text-xs font-semibold text-content-secondary">
                          {getRoleLabels(i18n)[item.role] ?? item.role}
                        </span>
                      </td>
                      <td className="whitespace-nowrap px-3 py-3 sm:px-4 font-mono text-xs">
                        <Link
                          to={`/keepers/${item.keeperAddress.toLowerCase()}`}
                          title={item.keeperAddress}
                          className="inline-flex items-center gap-2 text-brand-peach hover:underline"
                        >
                          <AddressAvatar address={item.keeperAddress} size="compact" />
                          {shortAddress(item.keeperAddress)}
                        </Link>
                      </td>
                      <td className="px-3 py-3 sm:px-4 text-right font-mono text-xs tabular-nums">
                        {item.latencySeconds !== null
                          ? i18n.t('analytics.unit.seconds', { value: i18n.fmt.number(item.latencySeconds) })
                          : '—'}
                      </td>
                      <td className="whitespace-nowrap px-3 py-3 sm:px-4 text-right font-mono text-xs tabular-nums">
                        {item.bountyAssets ? i18n.fmt.formatCompactAssets(item.bountyAssets) : '—'}
                      </td>
                      <td className="px-3 py-3 sm:px-4 text-right font-mono text-xs tabular-nums">
                        {i18n.fmt.number(BigInt(item.blockNumber))}
                      </td>
                    </tr>
                  ))}
                </tbody>
              </table>
            </div>
          ) : activityData?.activity.length === 0 ? (
            <EmptyState
              title={i18n.t('keepers.noRecentKeeperActivity')}
              message={i18n.t('keepers.theActivityFeedHasNoRecent')}
            />
          ) : (
            <EmptyState
              title={
                activityData
                  ? i18n.t('keepers.noMatchingKeeperActivity')
                  : i18n.t('keepers.keeperActivityStreamAwaitingBackendEndpoint')
              }
              message={
                activityData
                  ? i18n.t('keepers.noRecentTransactionsMatchYourCurrent')
                  : i18n.t('keepers.recentOnChainOrderFillsLp')
              }
            />
          )}
        </Panel>
      </section>
    </AnalyticsPage>
  )
}
