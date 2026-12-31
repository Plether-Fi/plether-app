import { serviceName, formatInfraReason, infraHealthLabel, ecsTaskSummary, deriveInfraBanner } from '../i18n/infra/presentation'
import { type Messages, useMessages } from '../i18n/infra'
import { useMemo, useState } from 'react'
import { Link } from 'react-router-dom'
import {
  infraHealthTone,
  InsightsApiError,
  useInfraStatus,
  type InfraActionReadiness,
  type InfraServiceCategory,
  type InfraServiceStatus,
} from '../api'
import { DataFreshnessBanner } from '../components/DataFreshnessBanner'
import { StatusPill, type StatusTone } from '../components/StatusPill'
import { DashboardHeading, EmptyState, LoadingState, Panel } from '../components/ui'
import { useProtocolContext } from '../hooks/useProtocolContext'
import { resolvePerpsChain } from '../utils/chain'
import { SlidingGroup } from '../components/SlidingGroup'

function getCategoryTabs(i18n: Messages): { key: InfraServiceCategory; label: string }[] {
  return [
    { key: 'all', label: i18n.t('infra.allServices') },
    { key: 'execution', label: i18n.t('analytics.execution') },
    { key: 'oracle', label: i18n.t('analytics.oracle') },
    { key: 'liquidity', label: i18n.t('analytics.liquidity') },
    { key: 'sponsorship', label: i18n.t('infra.sponsorship') },
    { key: 'indexing', label: i18n.t('infra.indexing') },
  ]
}

function getActions(
  i18n: Messages,
): { key: 'open' | 'close' | 'deposit' | 'protection'; label: string; detail: string }[] {
  return [
    {
      key: 'deposit',
      label: i18n.t('infra.depositMargin'),
      detail: i18n.t('infra.postgresqlAltoBundlerRpcReadiness'),
    },
    { key: 'open', label: i18n.t('infra.openPosition'), detail: i18n.t('infra.orderKeeperPythOracleAaPipeline') },
    { key: 'close', label: i18n.t('infra.closePosition'), detail: i18n.t('infra.orderKeeperCloseOraclePolicy') },
    {
      key: 'protection',
      label: i18n.t('analytics.tpSlProtection'),
      detail: i18n.t('infra.protectionWorkerLiveTriggerFeeds'),
    },
  ]
}

function fundingPill(
  i18n: Messages,
  state: string | null | undefined,
  reason: string | null | undefined,
): {
  label: string
  tone: StatusTone
  title: string
} {
  if (!state) {
    return { label: '—', tone: 'unknown', title: i18n.t('infra.serviceDoesNotSubmitOnChain') }
  }
  const reasonText = formatInfraReason(reason, i18n)
  if (state === 'ready') {
    return { label: i18n.t('analytics.funded'), tone: 'live', title: reasonText }
  }
  if (state === 'degraded' || state === 'warning') {
    return { label: i18n.t('infra.lowEth'), tone: 'stale', title: reasonText }
  }
  if (state === 'blocked') {
    return { label: i18n.t('infra.depleted'), tone: 'blocked', title: reasonText }
  }
  return { label: i18n.t('analytics.unverified'), tone: 'unknown', title: reasonText }
}

function blockBgForStatus(status: string): string {
  switch (status) {
    case 'healthy':
      return 'bg-positive'
    case 'degraded':
    case 'scaled_zero':
      return 'bg-brand-yellow'
    case 'down':
      return 'bg-brand-orange'
    default:
      return 'bg-brand-border/50'
  }
}

function ActionReadinessCell({ action, label }: { action: InfraActionReadiness; label: string }) {
  const i18n = useMessages()
  const tone = infraHealthTone(action.status)
  return (
    <div className="flex flex-col justify-between gap-1.5 px-4 py-3">
      <div className="flex flex-wrap items-center justify-between gap-2">
        <span className="text-xs font-semibold text-content-primary">{label}</span>
        <StatusPill tone={tone} label={infraHealthLabel(action.status, i18n)} />
      </div>
      <p className="text-xs leading-4 text-content-tertiary">{formatInfraReason(action.reason, i18n)}</p>
    </div>
  )
}

function ConnectionPoolBar({
  active,
  idle,
  total,
  max,
}: {
  active: number | null
  idle: number | null
  total: number | null
  max: number | null
}) {
  const i18n = useMessages()
  if (total == null || max == null || max <= 0) {
    return <p className="font-mono text-xs text-content-tertiary">{i18n.t('infra.poolMetricsUnavailable')}</p>
  }
  const activePct = Math.min(100, Math.max(0, ((active ?? 0) / max) * 100))
  const idlePct = Math.min(100 - activePct, Math.max(0, ((idle ?? 0) / max) * 100))
  const totalPct = Math.min(100, (total / max) * 100)
  const barColor =
    totalPct >= 85 ? 'bg-brand-orange' : totalPct >= 65 ? 'bg-brand-yellow' : 'bg-positive'

  return (
    <div className="space-y-1.5">
      <div className="flex items-center justify-between text-xs">
        <span className="text-content-secondary">{i18n.t('infra.connectionPool')}</span>
        <span className="font-mono text-content-primary">
          {i18n.fmt.number(total)} / {i18n.fmt.number(max)} ({i18n.fmt.percent(totalPct, 0)})
        </span>
      </div>
      <div
        className="flex h-2 w-full overflow-hidden bg-app-bg ring-1 ring-brand-border/30"
        role="img"
        aria-label={i18n.t('infra.postgresqlConnectionsOfActiveIdle', {
          total: i18n.fmt.number(total),
          max: i18n.fmt.number(max),
          active: i18n.fmt.number(active ?? 0),
          idle: i18n.fmt.number(idle ?? 0),
        })}
      >
        <div className={barColor} style={{ width: `${activePct.toFixed(2)}%` }} />
        <div className="bg-brand-peach/45" style={{ width: `${idlePct.toFixed(2)}%` }} />
      </div>
      <div className="flex flex-wrap items-center gap-x-3 gap-y-1 font-mono text-xs text-content-tertiary">
        <span>{i18n.t('infra.active', { active: active ?? 0 })}</span>
        <span>·</span>
        <span>{i18n.t('infra.idle', { idle: idle ?? 0 })}</span>
      </div>
    </div>
  )
}

function ServiceFleetStrip({
  services,
  selectedCategory,
  onSelectCategory,
}: {
  services: InfraServiceStatus[]
  selectedCategory: InfraServiceCategory
  onSelectCategory: (cat: InfraServiceCategory) => void
}) {
  const i18n = useMessages()
  return (
    <div className="border border-brand-border/25 bg-app-bg p-4">
      <div className="flex flex-wrap items-center justify-between gap-2 text-xs">
        <span className="font-medium text-content-secondary">{i18n.t('infra.fleetHeartbeatStrip')}</span>
        <div className="flex flex-wrap items-center gap-x-3 gap-y-1 font-mono text-xs text-content-tertiary">
          <span className="inline-flex items-center gap-1.5">
            <span className="h-2 w-2 bg-positive" />
            {i18n.t('infra.healthy')}
          </span>
          <span className="inline-flex items-center gap-1.5">
            <span className="h-2 w-2 bg-brand-yellow" />
            {i18n.t('infra.degraded')}
          </span>
          <span className="inline-flex items-center gap-1.5">
            <span className="h-2 w-2 bg-brand-orange" />
            {i18n.t('infra.down')}
          </span>
          <span className="inline-flex items-center gap-1.5">
            <span className="h-2 w-2 bg-brand-border/50" />
            {i18n.t('infra.unknown')}
          </span>
        </div>
      </div>
      <div className="mt-2.5 grid grid-cols-3 gap-1.5 sm:grid-cols-5 lg:grid-flow-col lg:auto-cols-fr lg:grid-cols-none">
        {services.map((svc) => {
          const dimmed = selectedCategory !== 'all' && svc.category !== selectedCategory
          const ecsText = svc.ecs
            ? i18n.t('infra.runningcountDesiredcountEcs', {
                runningCount: i18n.fmt.number(svc.ecs.runningCount),
                desiredCount: i18n.fmt.number(svc.ecs.desiredCount),
              })
            : i18n.t('infra.ecsNA')
          return (
            <button
              key={svc.key}
              type="button"
              onClick={() => {
                onSelectCategory(selectedCategory === svc.category ? 'all' : (svc.category as InfraServiceCategory))
              }}
              title={`${serviceName(svc, i18n)} · ${infraHealthLabel(svc.status, i18n)} · ${ecsText}`}
              aria-label={`${serviceName(svc, i18n)}: ${infraHealthLabel(svc.status, i18n)}`}
              className={`group flex min-h-touch min-w-0 flex-col gap-1 text-left lg:min-h-control transition-opacity ${
                dimmed ? 'opacity-35 hover:opacity-80' : 'opacity-100'
              }`}
            >
              <span className={`block h-3 w-full ${blockBgForStatus(svc.status)}`} />
              <span className="block w-full wrap-anywhere font-mono text-2xs text-content-tertiary group-hover:text-content-primary">
                {serviceName(svc, i18n, true)}
              </span>
            </button>
          )
        })}
      </div>
    </div>
  )
}

export function InfraPage() {
  const i18n = useMessages()
  const {
    chain: fallbackChain,
    releaseVersion: fallbackRelease,
    blockNumber: fallbackBlock,
    observedAt: fallbackObserved,
  } = useProtocolContext()
  const infraQuery = useInfraStatus()
  const [categoryFilter, setCategoryFilter] = useState<InfraServiceCategory>('all')

  const data = infraQuery.data
  const chain = data ? resolvePerpsChain(data.network.chainId) : fallbackChain
  const banner = deriveInfraBanner(data, infraQuery.isLoading, infraQuery.error, i18n)
  const isPendingBackend = infraQuery.error instanceof InsightsApiError && infraQuery.error.status === 404

  const headBlockNum = data?.aws.node.headBlock ?? fallbackBlock
  const observedAt = data?.observedAt ?? fallbackObserved
  const releaseVersion = data?.network.releaseVersion ?? fallbackRelease

  const filteredServices = useMemo(() => {
    const all = data?.aws.services ?? []
    if (categoryFilter === 'all') return all
    return all.filter((svc) => svc.category === categoryFilter)
  }, [data, categoryFilter])

  const backendEcs = ecsTaskSummary(data?.aws.backend.ecs, i18n)
  const gatewayEcs = ecsTaskSummary(data?.aws.node.gatewayEcs, i18n)
  const altoEcs = ecsTaskSummary(data?.aws.alto.ecs, i18n)
  const altoFunding = fundingPill(i18n, data?.aws.alto.fundingState, data?.aws.alto.fundingReason)

  return (
    <div className="space-y-6 sm:space-y-8">
      <DataFreshnessBanner
        loading={infraQuery.isLoading}
        detailed
        networkName={chain.name}
        isTestnet={chain.isTestnet}
        releaseVersion={releaseVersion}
        blockNumber={headBlockNum}
        observedAt={observedAt}
        tone={banner.tone}
        statusLabel={banner.statusLabel}
        note={banner.note}
      />

      <header className="flex flex-col gap-3 sm:flex-row sm:items-end sm:justify-between">
        <DashboardHeading
          label={i18n.t('infra.infrastructureReliability')}
          title={i18n.t('infra.awsStackKeepersDatabaseAltoRpc')}
        >
          {i18n.t('infra.liveRuntimeProbesPairedWithScoped')}
        </DashboardHeading>
        {data && (
          <div className="shrink-0">
            <StatusPill
              tone={data.aws.controlPlaneAvailable ? 'live' : 'unknown'}
              label={
                data.aws.controlPlaneAvailable
                  ? i18n.t('infra.awsControlPlaneConnected')
                  : i18n.t('infra.runtimeProbesOnly')
              }
            />
          </div>
        )}
      </header>

      {isPendingBackend && (
        <Panel className="p-6">
          <h2 className="text-xl font-semibold">{i18n.t('infra.stage6BackendEndpointAwaitingDeployment')}</h2>
          <p className="mt-2 text-sm leading-6 text-content-secondary">
            {i18n.rich('infra.thisEnvironmentDoesNotYetServe', {
              code: (
                <code className="font-mono text-xs text-content-primary">{'/api/insights/v1/infra/status'}</code>
              ),
            })}
          </p>
          <div className="mt-4 flex flex-wrap gap-4 text-sm font-semibold">
            <Link to="/keepers" className="text-brand-peach hover:underline">
              {i18n.t('infra.inspectOnChainKeepers')}
            </Link>
            <Link to="/sponsored" className="text-content-secondary hover:text-content-primary hover:underline">
              {i18n.t('infra.inspectSponsoredAa')}
            </Link>
          </div>
        </Panel>
      )}

      {!isPendingBackend && infraQuery.isError && (
        <Panel>
          <EmptyState
            title={i18n.t('infra.infrastructureTelemetryUnavailable')}
            message={i18n.error(infraQuery.error, i18n.t('infra.couldNotLoadLiveInfrastructureStatus'))}
          />
        </Panel>
      )}

      <section aria-labelledby="infra-actions-title">
        <h2 id="infra-actions-title" className="sr-only">
          {i18n.t('infra.userActionReadiness')}
        </h2>
        <Panel className="overflow-hidden">
          {infraQuery.isLoading ? (
            <div className="grid grid-cols-1 divide-y divide-brand-border/15 sm:grid-cols-2 lg:grid-cols-4 lg:divide-x lg:divide-y-0">
              {getActions(i18n).map((item) => (
                <div key={item.key} className="space-y-2 px-4 py-3">
                  <div className="skeleton h-4 w-28" />
                  <div className="skeleton h-3 w-40" />
                </div>
              ))}
            </div>
          ) : data ? (
            <div className="grid grid-cols-1 divide-y divide-brand-border/15 sm:grid-cols-2 lg:grid-cols-4 lg:divide-x lg:divide-y-0">
              {getActions(i18n).map(({ key, label }) => (
                <ActionReadinessCell key={key} label={label} action={data.actions[key]} />
              ))}
            </div>
          ) : (
            <div className="grid grid-cols-1 divide-y divide-brand-border/15 sm:grid-cols-2 lg:grid-cols-4 lg:divide-x lg:divide-y-0">
              {getActions(i18n).map((item) => (
                <div key={item.key} className="space-y-1.5 px-4 py-3">
                  <div className="flex flex-wrap items-center justify-between gap-2">
                    <span className="text-xs font-semibold text-content-primary">{item.label}</span>
                    <StatusPill tone="unknown" label={i18n.t('analytics.unit.unavailable')} />
                  </div>
                  <p className="text-xs text-content-tertiary">{item.detail}</p>
                </div>
              ))}
            </div>
          )}
        </Panel>
      </section>

      {infraQuery.isLoading && !data && <LoadingState />}
      {data && (
        <>
          <section aria-labelledby="aws-core-title" className="space-y-3">
            <div className="flex flex-wrap items-center justify-between gap-2">
              <h2 id="aws-core-title" className="text-xl font-semibold">
                {i18n.t('infra.awsCoreInfrastructure')}
              </h2>
              <p className="font-mono text-xs text-content-tertiary">
                {i18n.t('analytics.observed', { observedAt: i18n.fmt.formatUtc(data.observedAt) })}
              </p>
            </div>

            <div className="grid gap-4 lg:grid-cols-2">
              {/* Backend API */}
              <Panel className="flex flex-col justify-between gap-4 p-5">
                <div className="flex flex-wrap items-start justify-between gap-3 [&>span]:shrink-0">
                  <div>
                    <p className="font-mono text-xs uppercase tracking-kicker text-brand-detail">
                      {i18n.t('infra.awsEcsPletherApi')}
                    </p>
                    <h3 className="mt-1 text-base font-semibold">{i18n.t('infra.backendApiService')}</h3>
                  </div>
                  <StatusPill
                    tone={infraHealthTone(data.aws.backend.status)}
                    label={infraHealthLabel(data.aws.backend.status, i18n)}
                  />
                </div>

                <dl className="grid grid-cols-2 gap-3 border-t border-brand-border/20 pt-3 text-xs sm:grid-cols-3">
                  <div>
                    <dt className="text-content-tertiary">{i18n.t('infra.processUptime')}</dt>
                    <dd className="mt-1 font-mono text-sm font-semibold text-content-primary">
                      {i18n.fmt.formatUptimeSeconds(data.aws.backend.uptimeSeconds)}
                    </dd>
                  </div>
                  <div>
                    <dt className="text-content-tertiary">{i18n.t('infra.coreRelease')}</dt>
                    <dd className="mt-1 font-mono text-sm font-semibold text-content-primary">
                      {data.aws.backend.releaseVersion}
                    </dd>
                  </div>
                  <div>
                    <dt className="text-content-tertiary">{i18n.t('infra.ecsTasks')}</dt>
                    <dd className="mt-1">
                      <StatusPill tone={backendEcs.tone} label={backendEcs.label} />
                    </dd>
                  </div>
                </dl>

                <div className="flex flex-wrap items-center justify-between gap-2 border-t border-brand-border/15 pt-2.5 font-mono text-xs text-content-tertiary">
                  <span>
                    {i18n.t('infra.rollout')}
                    <span className="text-content-secondary">
                      {data.aws.backend.ecs?.rolloutState
                        ? i18n.code(data.aws.backend.ecs.rolloutState)
                        : i18n.t('infra.unreported')}
                    </span>
                  </span>
                  <span>
                    {i18n.t('infra.serviceState')}
                    <span className="text-content-secondary">
                      {data.aws.backend.ecs?.status
                        ? i18n.code(data.aws.backend.ecs.status)
                        : i18n.t('infra.liveHttp')}
                    </span>
                  </span>
                </div>
              </Panel>

              {/* PostgreSQL RDS */}
              <Panel className="flex flex-col justify-between gap-4 p-5">
                <div className="flex flex-wrap items-start justify-between gap-3 [&>span]:shrink-0">
                  <div>
                    <p className="font-mono text-xs uppercase tracking-kicker text-brand-detail">
                      {i18n.t('infra.awsRdsPostgresql')}
                    </p>
                    <h3 className="mt-1 text-base font-semibold">{i18n.t('infra.primaryDatabase')}</h3>
                  </div>
                  <StatusPill
                    tone={data.aws.database.reachable ? 'live' : 'blocked'}
                    label={
                      data.aws.database.reachable ? i18n.t('infra.reachable') : i18n.t('analytics.unreachable')
                    }
                  />
                </div>

                <ConnectionPoolBar
                  active={data.aws.database.activeConnections}
                  idle={data.aws.database.idleConnections}
                  total={data.aws.database.totalConnections}
                  max={data.aws.database.maxConnections}
                />

                <dl className="grid grid-cols-2 gap-3 border-t border-brand-border/20 pt-3 text-xs sm:grid-cols-4 lg:grid-cols-2 xl:grid-cols-4">
                  <div>
                    <dt className="text-content-tertiary">{i18n.t('infra.pingLatency')}</dt>
                    <dd className="mt-1 font-mono text-sm font-semibold text-content-primary">
                      {i18n.fmt.formatLatencyMs(data.aws.database.pingLatencyMs)}
                    </dd>
                  </div>
                  <div>
                    <dt className="text-content-tertiary">{i18n.t('infra.dbSize')}</dt>
                    <dd className="mt-1 font-mono text-sm font-semibold text-content-primary">
                      {i18n.fmt.formatBytes(data.aws.database.databaseSizeBytes)}
                    </dd>
                  </div>
                  <div>
                    <dt className="text-content-tertiary">{i18n.t('analytics.role')}</dt>
                    <dd className="mt-1 font-mono text-sm font-semibold text-content-primary">
                      {data.aws.database.inRecovery == null
                        ? '—'
                        : data.aws.database.inRecovery
                          ? i18n.t('infra.replica')
                          : i18n.t('infra.primary')}
                    </dd>
                  </div>
                  <div>
                    <dt className="text-content-tertiary">{i18n.t('infra.rdsStatus')}</dt>
                    <dd className="mt-1">
                      <StatusPill
                        tone={infraHealthTone(data.aws.database.rds?.status)}
                        label={
                          data.aws.database.rds?.status
                            ? i18n.code(data.aws.database.rds.status)
                            : i18n.t('analytics.unverified')
                        }
                      />
                    </dd>
                  </div>
                </dl>

                {data.aws.database.rds && (
                  <div className="flex flex-wrap items-center gap-x-4 gap-y-1 border-t border-brand-border/15 pt-2.5 font-mono text-xs text-content-tertiary">
                    {data.aws.database.rds.engineVersion && (
                      <span>
                        {i18n.t('infra.pgEngineversion', { engineVersion: data.aws.database.rds.engineVersion })}
                      </span>
                    )}
                    {data.aws.database.rds.allocatedStorageGb != null && (
                      <span>
                        {i18n.t('infra.gbAllocated', {
                          allocatedStorageGb: data.aws.database.rds.allocatedStorageGb,
                        })}
                      </span>
                    )}
                    {data.aws.database.rds.multiAz != null && (
                      <span>
                        {data.aws.database.rds.multiAz ? i18n.t('infra.multiAz') : i18n.t('infra.singleAz')}
                      </span>
                    )}
                    {data.aws.database.rds.storageEncrypted != null && (
                      <span>
                        {data.aws.database.rds.storageEncrypted
                          ? i18n.t('infra.encrypted')
                          : i18n.t('infra.unencrypted')}
                      </span>
                    )}
                  </div>
                )}
              </Panel>

              {/* Arbitrum Nitro Node & RPC Gateway */}
              <Panel className="flex flex-col justify-between gap-4 p-5">
                <div className="flex flex-wrap items-start justify-between gap-3 [&>span]:shrink-0">
                  <div>
                    <p className="font-mono text-xs uppercase tracking-kicker text-brand-detail">
                      {i18n.t('infra.awsEc2EcsArbitrumNitroGateway')}
                    </p>
                    <h3 className="mt-1 text-base font-semibold">{i18n.t('infra.selfHostedRpcNode')}</h3>
                  </div>
                  <StatusPill
                    tone={
                      !data.aws.node.reachable
                        ? 'blocked'
                        : data.aws.node.syncing === true ||
                            (data.aws.node.headLagSeconds != null &&
                              data.aws.node.headLagSeconds > 30)
                          ? 'stale'
                          : 'live'
                    }
                    label={
                      !data.aws.node.reachable
                        ? i18n.t('analytics.unreachable')
                        : data.aws.node.syncing === true
                          ? i18n.t('infra.syncing')
                          : data.aws.node.headLagSeconds != null && data.aws.node.headLagSeconds > 30
                            ? i18n.t('infra.lagging')
                            : i18n.t('infra.synced')
                    }
                  />
                </div>

                <dl className="grid grid-cols-2 gap-3 border-t border-brand-border/20 pt-3 text-xs sm:grid-cols-4 lg:grid-cols-2 xl:grid-cols-4">
                  <div>
                    <dt className="text-content-tertiary">{i18n.t('infra.headBlock')}</dt>
                    <dd className="mt-1 font-mono text-sm font-semibold text-content-primary">
                      {data.aws.node.headBlock ? i18n.fmt.number(BigInt(data.aws.node.headBlock)) : '—'}
                    </dd>
                  </div>
                  <div>
                    <dt className="text-content-tertiary">{i18n.t('infra.headLag')}</dt>
                    <dd className="mt-1 font-mono text-sm font-semibold text-content-primary">
                      {data.aws.node.headLagSeconds != null
                        ? i18n.t('analytics.unit.seconds', { value: i18n.fmt.number(data.aws.node.headLagSeconds) })
                        : '—'}
                    </dd>
                  </div>
                  <div>
                    <dt className="text-content-tertiary">{i18n.t('infra.rpcLatency')}</dt>
                    <dd className="mt-1 font-mono text-sm font-semibold text-content-primary">
                      {i18n.fmt.formatLatencyMs(data.aws.node.rpcLatencyMs)}
                    </dd>
                  </div>
                  <div>
                    <dt className="text-content-tertiary">{i18n.t('infra.peers')}</dt>
                    <dd className="mt-1 font-mono text-sm font-semibold text-content-primary">
                      {data.aws.node.peerCount != null ? i18n.fmt.number(data.aws.node.peerCount) : '—'}
                    </dd>
                  </div>
                </dl>

                <div className="flex flex-wrap items-center justify-between gap-2 border-t border-brand-border/15 pt-2.5 text-xs">
                  <div className="flex flex-wrap items-center gap-2">
                    <span className="font-mono text-xs text-content-tertiary">{i18n.t('infra.ec2Node')}</span>
                    <StatusPill
                      tone={infraHealthTone(data.aws.node.ec2?.instanceState)}
                      label={data.aws.node.ec2?.instanceState ? i18n.code(data.aws.node.ec2.instanceState) : i18n.t('analytics.unverified')}
                    />
                    {data.aws.node.ec2?.systemStatus && (
                      <span className="font-mono text-xs text-content-tertiary">
                        {i18n.t('infra.sysInst', {
                          systemStatus: i18n.code(data.aws.node.ec2.systemStatus),
                          instanceStatus: data.aws.node.ec2.instanceStatus ? i18n.code(data.aws.node.ec2.instanceStatus) : i18n.t('infra.nA'),
                        })}
                      </span>
                    )}
                  </div>
                  <div className="flex items-center gap-2">
                    <span className="font-mono text-xs text-content-tertiary">{i18n.t('infra.gateway')}</span>
                    <StatusPill tone={gatewayEcs.tone} label={gatewayEcs.label} />
                  </div>
                </div>
              </Panel>

              {/* Alto ERC-4337 Bundler */}
              <Panel className="flex flex-col justify-between gap-4 p-5">
                <div className="flex flex-wrap items-start justify-between gap-3 [&>span]:shrink-0">
                  <div>
                    <p className="font-mono text-xs uppercase tracking-kicker text-brand-detail">
                      {i18n.t('infra.awsEcsPletherAlto')}
                    </p>
                    <h3 className="mt-1 text-base font-semibold">{i18n.t('infra.altoErc4337Bundler')}</h3>
                  </div>
                  <StatusPill
                    tone={
                      !data.aws.alto.configured
                        ? 'unknown'
                        : data.aws.alto.reachable && data.aws.alto.entryPointSupported
                          ? 'live'
                          : 'blocked'
                    }
                    label={
                      !data.aws.alto.configured
                        ? i18n.t('analytics.notConfigured')
                        : data.aws.alto.reachable && data.aws.alto.entryPointSupported
                          ? i18n.t('analytics.ready')
                          : data.aws.alto.reachable
                            ? i18n.t('infra.entrypointMismatch')
                            : i18n.t('analytics.unreachable')
                    }
                  />
                </div>

                <dl className="grid grid-cols-2 gap-3 border-t border-brand-border/20 pt-3 text-xs sm:grid-cols-4 lg:grid-cols-2 xl:grid-cols-4">
                  <div>
                    <dt className="text-content-tertiary">{i18n.t('infra.probeLatency')}</dt>
                    <dd className="mt-1 font-mono text-sm font-semibold text-content-primary">
                      {i18n.fmt.formatLatencyMs(data.aws.alto.probeLatencyMs)}
                    </dd>
                  </div>
                  <div>
                    <dt className="text-content-tertiary">{'EntryPoint'}</dt>
                    <dd className="mt-1 font-mono text-sm font-semibold text-content-primary">
                      {data.aws.alto.entryPointVersion
                        ? i18n.t('infra.vEntrypointversion', { entryPointVersion: data.aws.alto.entryPointVersion })
                        : '—'}
                    </dd>
                  </div>
                  <div>
                    <dt className="text-content-tertiary">{i18n.t('infra.executorEth')}</dt>
                    <dd className="mt-1" title={altoFunding.title}>
                      <StatusPill tone={altoFunding.tone} label={altoFunding.label} />
                    </dd>
                  </div>
                  <div>
                    <dt className="text-content-tertiary">{i18n.t('infra.ecsTasks')}</dt>
                    <dd className="mt-1">
                      <StatusPill tone={altoEcs.tone} label={altoEcs.label} />
                    </dd>
                  </div>
                </dl>

                <div className="flex flex-wrap items-center justify-between gap-2 border-t border-brand-border/15 pt-2.5 text-xs">
                  <span className="font-mono text-xs text-content-tertiary">
                    {altoFunding.title}
                  </span>
                  <Link
                    to="/sponsored"
                    className="font-semibold text-brand-peach hover:underline hover:underline-offset-4"
                  >
                    {i18n.t('infra.paymasterUserops')}
                  </Link>
                </div>
              </Panel>
            </div>
          </section>

          {/* ECS Keepers, Workers & Indexers Fleet */}
          <section aria-labelledby="workers-fleet-title" className="space-y-3">
            <div className="flex flex-col gap-3 sm:flex-row sm:items-center sm:justify-between">
              <div>
                <h2 id="workers-fleet-title" className="text-xl font-semibold">
                  {i18n.t('infra.ecsKeepersWorkersIndexers')}
                </h2>
                <p className="text-xs text-content-secondary">
                  {i18n.t('infra.ofServicesPassingEcsTaskHeartbeat', {
                    healthyServices: data.aws.summary.healthyServices,
                    totalServices: data.aws.summary.totalServices,
                  })}
                </p>
              </div>
              <SlidingGroup
                className="flex flex-wrap gap-1.5"
                role="tablist"
                aria-label={i18n.t('infra.serviceCategory')}
              >
                {getCategoryTabs(i18n).map((tab) => {
                  const active = categoryFilter === tab.key
                  return (
                    <button
                      key={tab.key}
                      type="button"
                      role="tab"
                      aria-selected={active}
                      onClick={() => {
                        setCategoryFilter(tab.key)
                      }}
                      className={`min-h-touch lg:min-h-control border px-2.5 py-1 text-xs font-semibold transition-colors ${
                        active
                          ? 'border-transparent text-brand-peach'
                          : 'border-brand-border/35 text-content-secondary hover:border-brand-peach/50 hover:text-content-primary'
                      }`}
                    >
                      {tab.label}
                    </button>
                  )
                })}
              </SlidingGroup>
            </div>

            <ServiceFleetStrip
              services={data.aws.services}
              selectedCategory={categoryFilter}
              onSelectCategory={setCategoryFilter}
            />

            <Panel className="overflow-x-auto">
              <table className="w-full min-w-3xl border-collapse text-left text-xs [&_td]:whitespace-nowrap [&_td:first-child]:whitespace-normal">
                <thead>
                  <tr className="border-b border-brand-border/25 text-xs uppercase tracking-kicker text-content-tertiary">
                    <th className="px-4 py-3 font-semibold">{i18n.t('infra.service')}</th>
                    <th className="px-4 py-3 font-semibold">{i18n.t('infra.health')}</th>
                    <th className="px-4 py-3 font-semibold">{i18n.t('infra.awsEcs')}</th>
                    <th className="px-4 py-3 font-semibold">{i18n.t('infra.scannedBlockLag')}</th>
                    <th className="px-4 py-3 font-semibold">{i18n.t('infra.heartbeat')}</th>
                    <th className="px-4 py-3 font-semibold">{i18n.t('infra.ethFunding')}</th>
                  </tr>
                </thead>
                <tbody className="divide-y divide-brand-border/15">
                  {filteredServices.map((svc) => {
                    const ecs = ecsTaskSummary(svc.ecs, i18n)
                    const fund = fundingPill(i18n, svc.fundingState, svc.fundingReason)
                    return (
                      <tr key={svc.key} className="hover:bg-brand-border/10">
                        <td className="px-4 py-3">
                          <div className="font-semibold text-content-primary">{serviceName(svc, i18n)}</div>
                          <div className="mt-0.5 font-mono text-xs capitalize text-content-tertiary">
                            {i18n.code(svc.category)}
                          </div>
                        </td>
                        <td className="px-4 py-3">
                          <StatusPill
                            tone={infraHealthTone(svc.status)}
                            label={infraHealthLabel(svc.status, i18n)}
                          />
                        </td>
                        <td className="px-4 py-3">
                          <div className="flex flex-col gap-1">
                            <StatusPill tone={ecs.tone} label={ecs.label} />
                            {svc.ecs?.rolloutState && (
                              <span className="font-mono text-2xs text-content-tertiary">
                                {i18n.code(svc.ecs.rolloutState)}
                              </span>
                            )}
                          </div>
                        </td>
                        <td className="px-4 py-3 font-mono">
                          {svc.lastBlock ? (
                            <>
                              <div className="text-content-primary">{i18n.fmt.number(BigInt(svc.lastBlock))}</div>
                              <div className="text-xs text-content-tertiary">
                                {svc.blocksBehind != null
                                  ? svc.blocksBehind === 0
                                    ? i18n.t('infra.atHead')
                                    : i18n.t('infra.blksBehind', {
                                        blocksBehind: svc.blocksBehind,
                                      })
                                  : i18n.t('infra.lagUnverified')}
                              </div>
                            </>
                          ) : (
                            <span className="text-content-tertiary">{i18n.t('infra.timestampBased')}</span>
                          )}
                        </td>
                        <td className="px-4 py-3 font-mono">
                          <div className="text-content-primary">
                            {i18n.fmt.formatAgeDuration(svc.heartbeatAgeSeconds)}
                          </div>
                          <div className="text-xs text-content-tertiary">
                            {i18n.t('infra.limitS', { freshThresholdSeconds: svc.freshThresholdSeconds })}
                          </div>
                        </td>
                        <td className="px-4 py-3" title={fund.title}>
                          {svc.fundingState ? (
                            <StatusPill tone={fund.tone} label={fund.label} />
                          ) : (
                            <span className="font-mono text-content-tertiary">—</span>
                          )}
                        </td>
                      </tr>
                    )
                  })}
                </tbody>
              </table>
            </Panel>
          </section>

          {/* Pyth Oracle Pipeline */}
          <section aria-labelledby="oracle-pipeline-title" className="space-y-3">
            <h2 id="oracle-pipeline-title" className="text-xl font-semibold">
              {i18n.t('infra.pythOraclePipeline')}
            </h2>
            <Panel className="p-5">
              <div className="grid grid-cols-1 gap-4 xs:grid-cols-2 sm:grid-cols-3 xl:grid-cols-6">
                <div>
                  <p className="text-xs text-content-tertiary">{i18n.t('infra.latestPublish')}</p>
                  <p className="mt-1 font-mono text-sm font-semibold text-content-primary">
                    {data.oracle.latestPublishTime
                      ? i18n.fmt.formatUtc(data.oracle.latestPublishTime)
                      : i18n.t('analytics.unit.unavailable')}
                  </p>
                </div>
                <div>
                  <p className="text-xs text-content-tertiary">{i18n.t('infra.oracleAge')}</p>
                  <p className="mt-1 font-mono text-sm font-semibold text-content-primary">
                    {data.oracle.ageSeconds != null
                      ? i18n.t('analytics.unit.seconds', { value: i18n.fmt.number(data.oracle.ageSeconds) })
                      : '—'}
                  </p>
                </div>
                <div>
                  <p className="text-xs text-content-tertiary">{i18n.t('analytics.period6FeedSpread')}</p>
                  <p className="mt-1 font-mono text-sm font-semibold text-content-primary">
                    {data.oracle.feedSpreadSeconds != null
                      ? i18n.t('analytics.unit.seconds', { value: i18n.fmt.number(data.oracle.feedSpreadSeconds) })
                      : '—'}
                  </p>
                </div>
                <div>
                  <p className="text-xs text-content-tertiary">{i18n.t('infra.openPolicy')}</p>
                  <div className="mt-1">
                    <StatusPill
                      tone={infraHealthTone(data.oracle.openPolicyStatus)}
                      label={infraHealthLabel(data.oracle.openPolicyStatus, i18n)}
                    />
                  </div>
                </div>
                <div>
                  <p className="text-xs text-content-tertiary">{i18n.t('infra.closePolicy')}</p>
                  <div className="mt-1">
                    <StatusPill
                      tone={infraHealthTone(data.oracle.closePolicyStatus)}
                      label={infraHealthLabel(data.oracle.closePolicyStatus, i18n)}
                    />
                  </div>
                </div>
                <div>
                  <p className="text-xs text-content-tertiary">{i18n.t('infra.protectionPolicy')}</p>
                  <div className="mt-1">
                    <StatusPill
                      tone={infraHealthTone(data.oracle.protectionPolicyStatus)}
                      label={infraHealthLabel(data.oracle.protectionPolicyStatus, i18n)}
                    />
                  </div>
                </div>
              </div>
            </Panel>
          </section>
        </>
      )}

      <Panel className="p-5 text-xs leading-6 text-content-secondary">
        <span className="font-semibold text-content-primary">{i18n.t('infra.publicSafeTelemetryBoundary')}</span>
        {i18n.t('infra.awsEcsRdsAndEc2Health')}
      </Panel>
    </div>
  )
}
