import { type Messages, useMessages } from '../i18n/keepers'
import { useState } from 'react'
import { useParams } from 'react-router-dom'
import { isLowEthBalance, useKeeperDetail } from '../api'
import { AnalyticsPage } from '../components/AnalyticsPage'
import { ArbiscanButton, CopyButton } from '../components/ActionButtons'
import { AddressAvatar } from '../components/AddressAvatar'
import { DataFreshnessBanner } from '../components/DataFreshnessBanner'
import { BreadcrumbActionLink, PageBreadcrumbBar } from '../components/PageBreadcrumbBar'
import { StatusPill, type StatusTone } from '../components/StatusPill'
import { TxHashLink } from '../components/TxHashLink'
import { EmptyState, ErrorState, LoadingState, Panel } from '../components/ui'
import { useProtocolContext } from '../hooks/useProtocolContext'
import { resolvePerpsChain } from '../utils/chain'
import { shortAddress } from '../utils/format'
import { SlidingGroup } from '../components/SlidingGroup'

function getRoleLabels(i18n: Messages): Record<string, string> {
  return {
    order_execution: i18n.t('analytics.orders'),
    lp_settlement: i18n.t('keepers.lpSettlement2'),
    protection: i18n.t('analytics.protection2'),
    liquidation: i18n.t('analytics.liquidation'),
    oracle: i18n.t('analytics.oracle'),
  }
}

export function KeeperDetailPage() {
  const { address } = useParams()
  const normalized = address?.trim().toLowerCase() ?? ''
  const validAddress = /^0x[0-9a-f]{40}$/.test(normalized)

  const protocol = useProtocolContext()
  const keeperQuery = useKeeperDetail(address, 50)
  const [roleFilter, setRoleFilter] = useState<string>('all')

  const data = keeperQuery.data
  const i18n = useMessages(data?.network.settlementAssetSymbol)
  const keeper = data?.keeper ?? null
  const chainId = data?.network.chainId ?? protocol.chainId
  const chain = resolvePerpsChain(chainId)
  const releaseVersion = data?.network.releaseVersion ?? protocol.releaseVersion

  const lowEth = isLowEthBalance(keeper?.ethBalanceWei)
  const filteredActivity =
    data?.activity.filter((item) => roleFilter === 'all' || item.role === roleFilter) ?? []

  const bannerTone: StatusTone = !validAddress
    ? 'unknown'
    : keeperQuery.isError
      ? 'blocked'
      : keeper && keeper.executions24h > 0
        ? lowEth
          ? 'stale'
          : 'live'
        : keeperQuery.isLoading
          ? 'unknown'
          : 'stale'

  const bannerLabel = !validAddress
    ? i18n.t('keepers.invalidKeeperAddress')
    : keeperQuery.isError
      ? i18n.t('keepers.keeperTelemetryUnavailable')
      : keeper
        ? keeper.executions24h > 0
          ? i18n.t('keepers.executions24hExecutions24hState', {
              executions24h: i18n.fmt.number(keeper.executions24h),
              state: lowEth ? i18n.t('keepers.lowEth') : '',
            })
          : i18n.t('keepers.noExecutionsInLast24h')
        : i18n.t('keepers.loadingKeeperTelemetry')

  const latency = keeper?.latency ?? null
  const latencyDisplay =
    latency && (latency.p50 != null || latency.p95 != null)
      ? `${latency.p50 != null ? i18n.t('keepers.p50S', { p50: i18n.fmt.number(latency.p50) }) : '—'} / ${latency.p95 != null ? i18n.t('keepers.p95S', { p95: i18n.fmt.number(latency.p95) }) : '—'}`
      : undefined

  return (
    <AnalyticsPage assetSymbol={i18n.assetSymbol} className="space-y-6 sm:space-y-8">
      <PageBreadcrumbBar
        items={[
          { label: i18n.t('analytics.system'), to: '/protocol' },
          { label: i18n.t('keepers.keepers'), to: '/keepers' },
          { label: validAddress ? shortAddress(normalized) : i18n.t('analytics.invalidAddress') },
        ]}
        rightSlot={
          validAddress ? (
            <BreadcrumbActionLink to={`/wallets/${normalized}`}>
              {i18n.t('keepers.walletLedger')}
            </BreadcrumbActionLink>
          ) : undefined
        }
      />

      <DataFreshnessBanner
        loading={keeperQuery.isLoading}
        networkName={chain.name}
        isTestnet={chain.isTestnet}
        releaseVersion={releaseVersion}
        blockNumber={keeper?.lastActiveBlock ?? protocol.blockNumber}
        observedAt={data?.observedAt ?? protocol.observedAt}
        tone={bannerTone}
        statusLabel={bannerLabel}
        note={i18n.t('keepers.permissionlessOnChainTxFromAttribution')}
      />

      <header className="flex flex-col gap-4 sm:flex-row sm:items-end sm:justify-between">
        <div className="flex items-start gap-3">
          {validAddress ? <AddressAvatar address={normalized} size="detail" /> : null}
          <div className="min-w-0 space-y-1.5">
            <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
              {i18n.t('keepers.permissionlessKeeperProfile')}
            </p>
            <div className="flex flex-wrap items-center gap-2">
              <h1 className="wrap-anywhere font-mono text-xl font-semibold tracking-tight xs:text-2xl sm:text-3xl">
                {validAddress ? shortAddress(normalized) : (address ?? i18n.t('analytics.invalidAddress'))}
              </h1>
              {validAddress ? (
                <span className="inline-flex gap-2">
                  <CopyButton value={normalized} />
                  <ArbiscanButton kind="address" value={normalized} chainId={chainId} />
                </span>
              ) : null}
            </div>
            {validAddress ? (
              <p className="break-all font-mono text-xs text-content-tertiary">{normalized}</p>
            ) : null}
          </div>
        </div>

        {keeper && (keeper.roles.length > 0 || keeper.ethBalanceWei != null) ? (
          <div className="flex flex-wrap items-center gap-1.5">
            {keeper.roles.map((role) => (
              <span
                key={role}
                className="border border-brand-border/35 bg-surface-panel px-2.5 py-1 text-xs font-semibold text-content-secondary"
              >
                {getRoleLabels(i18n)[role] ?? role}
              </span>
            ))}
            {lowEth ? (
              <StatusPill tone="degraded" label={i18n.t('analytics.lowEthRunway')} />
            ) : keeper.ethBalanceWei != null ? (
              <StatusPill tone="live" label={i18n.t('keepers.ethFunded')} />
            ) : null}
          </div>
        ) : null}
      </header>

      {!validAddress ? (
        <Panel>
          <EmptyState
            title={i18n.t('keepers.invalidKeeperAddress')}
            message={i18n.t('keepers.keeperAddressesMustBeValid42')}
          />
        </Panel>
      ) : keeperQuery.isLoading ? (
        <Panel>
          <LoadingState rows={5} />
        </Panel>
      ) : keeperQuery.isError ? (
        <ErrorState
          title={i18n.t('keepers.unableToLoadKeeperProfile')}
          message={i18n.error(keeperQuery.error)}
          onRetry={() => void keeperQuery.refetch()}
        />
      ) : data && keeper ? (
        <>
          <section aria-labelledby="keeper-summary-title">
            <h2 id="keeper-summary-title" className="sr-only">
              {i18n.t('keepers.keeper24hSummary')}
            </h2>
            <Panel className="overflow-hidden">
              <div className="flex flex-col gap-4 p-4 sm:flex-row sm:items-end sm:justify-between sm:p-6">
                <div className="min-w-0 flex-1 space-y-2">
                  <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
                    {i18n.t('keepers.period24hExecutionsFleetShare')}
                  </p>
                  <div className="flex flex-wrap items-baseline gap-3">
                    <span className="font-mono text-3xl font-bold tracking-tight tabular-nums text-content-primary sm:text-4xl">
                      {i18n.fmt.number(keeper.executions24h)}
                    </span>
                    {keeper.shareBps != null ? (
                      <span className="font-mono text-sm text-content-secondary">
                        {i18n.t('keepers.of24hProtocolExecutions', {
                          shareBps: i18n.fmt.formatRateBps(keeper.shareBps),
                        })}
                      </span>
                    ) : null}
                  </div>
                  {keeper.shareBps != null ? (
                    <div className="h-2 max-w-md overflow-hidden border border-brand-border/20 bg-app-bg">
                      <div
                        className="h-full bg-chart-accent"
                        style={{ width: `${String(Math.min(100, keeper.shareBps / 100))}%` }}
                      />
                    </div>
                  ) : null}
                </div>

                <div className="text-left font-mono sm:text-right">
                  <p className="text-xs text-content-tertiary">{i18n.t('keepers.liveEthBalance')}</p>
                  <p
                    className={`mt-1 text-2xl font-bold tabular-nums ${
                      keeper.ethBalanceWei == null ? 'text-content-tertiary' : 'text-content-primary'
                    }`}
                  >
                    {keeper.ethBalanceWei != null
                      ? i18n.fmt.formatEthWei(keeper.ethBalanceWei)
                      : i18n.t('analytics.unit.unavailable')}
                  </p>
                  <p className="mt-0.5 text-xs text-content-tertiary">
                    {keeper.ethBalanceWei == null
                      ? i18n.t('keepers.balanceCouldNotBeRead')
                      : lowEth
                        ? i18n.t('keepers.below001EthGasRunway')
                        : i18n.t('keepers.liveEthGetbalanceRead')}
                  </p>
                </div>
              </div>

              <dl className="grid grid-cols-1 divide-y divide-brand-border/15 border-t border-brand-border/20 bg-app-bg/35 sm:grid-cols-2 sm:divide-x sm:divide-y-0">
                <div className="px-4 py-3 sm:px-6">
                  <dt className="text-xs text-content-tertiary">{i18n.t('keepers.latencyP50P95')}</dt>
                  <dd
                    className={`mt-1 font-mono text-xl font-bold tabular-nums ${latencyDisplay ? 'text-content-primary' : 'text-content-tertiary'}`}
                  >
                    {latencyDisplay ?? i18n.t('analytics.unit.unavailable')}
                  </dd>
                  <dd className="mt-0.5 font-mono text-xs text-content-tertiary">
                    {latency && latency.sampleCount > 0
                      ? i18n.t('keepers.p99MaxSamples', {
                          state: latency.p99 != null ? i18n.t('keepers.p99S', { p99: i18n.fmt.number(latency.p99) }) : '—',
                          state2: latency.max != null ? i18n.t('keepers.maxS', { max: i18n.fmt.number(latency.max) }) : '—',
                          sampleCount: latency.sampleCount,
                        })
                      : i18n.t('keepers.commitOrTriggerConfirmation')}
                  </dd>
                </div>
                <div className="px-4 py-3 sm:px-6">
                  <dt className="text-xs text-content-tertiary">{i18n.t('keepers.bountiesEarned24h')}</dt>
                  <dd className="mt-1 font-mono text-xl font-bold tabular-nums text-content-primary">
                    {i18n.fmt.formatCompactAssets(keeper.bountiesEarnedAssets)}
                  </dd>
                  <dd className="mt-0.5 font-mono text-xs text-content-tertiary">
                    {keeper.lastActiveAt
                      ? i18n.t('keepers.lastActive', { lastActiveAt: i18n.fmt.formatUtc(keeper.lastActiveAt) })
                      : i18n.t('keepers.noExecutionsInLast24h')}
                  </dd>
                </div>
              </dl>
            </Panel>
          </section>

          {/* Per-Role Breakdown */}
          {data.roleBreakdown.length > 0 ? (
            <section aria-labelledby="keeper-roles-title" className="space-y-3">
              <h2 id="keeper-roles-title" className="text-xl font-semibold">
                {i18n.t('keepers.roleBreakdown24h')}
              </h2>
              <Panel className="overflow-x-auto">
                <table className="w-full min-w-2xl text-left text-sm">
                  <thead className="border-b border-brand-border/25 bg-app-bg/40 text-xs font-medium text-content-secondary">
                    <tr>
                      <th scope="col" className="px-4 py-3">
                        {i18n.t('analytics.role')}
                      </th>
                      <th scope="col" className="px-4 py-3 text-right">
                        {i18n.t('keepers.executions')}
                      </th>
                      <th scope="col" className="px-4 py-3 text-right">
                        {i18n.t('keepers.shareOfKeeper')}
                      </th>
                      <th scope="col" className="px-4 py-3 text-right">
                        {i18n.t('keepers.latencyP50P95')}
                      </th>
                      <th scope="col" className="px-4 py-3 text-right">
                        {i18n.t('keepers.bountiesEarned')}
                      </th>
                    </tr>
                  </thead>
                  <tbody>
                    {data.roleBreakdown.map((rb) => {
                      const pct = rb.shareBps != null ? Math.min(100, rb.shareBps / 100) : 0
                      return (
                        <tr
                          key={rb.role}
                          className="border-b border-brand-border/15 last:border-0"
                        >
                          <td className="px-4 py-3">
                            <span className="border border-brand-border/30 bg-app-bg px-2.5 py-0.5 text-xs font-semibold text-content-primary">
                              {getRoleLabels(i18n)[rb.role] ?? rb.role}
                            </span>
                          </td>
                          <td className="px-4 py-3 text-right font-mono tabular-nums">
                            {i18n.fmt.number(rb.executions24h)}
                          </td>
                          <td className="px-4 py-3 text-right font-mono text-xs tabular-nums">
                            <div className="flex items-center justify-end">
                              <div className="h-1.5 w-20 shrink-0 overflow-hidden bg-surface-raised">
                                <div className="h-full bg-chart-accent" style={{ width: `${pct.toFixed(1)}%` }} />
                              </div>
                              <span className="min-w-rate">{i18n.fmt.formatRateBps(rb.shareBps)}</span>
                            </div>
                          </td>
                          <td className="whitespace-nowrap px-4 py-3 text-right font-mono text-xs tabular-nums">
                            {rb.latencyP50Seconds != null || rb.latencyP95Seconds != null
                              ? `${rb.latencyP50Seconds != null ? i18n.t('analytics.unit.seconds', { value: i18n.fmt.number(rb.latencyP50Seconds) }) : '—'} / ${rb.latencyP95Seconds != null ? i18n.t('analytics.unit.seconds', { value: i18n.fmt.number(rb.latencyP95Seconds) }) : '—'}`
                              : '—'}
                          </td>
                          <td className="whitespace-nowrap px-4 py-3 text-right font-mono text-xs tabular-nums">
                            {i18n.fmt.formatCompactAssets(rb.bountiesEarnedAssets)}
                          </td>
                        </tr>
                      )
                    })}
                  </tbody>
                </table>
              </Panel>
            </section>
          ) : null}

          {/* Recent Executions */}
          <section aria-labelledby="keeper-activity-title" className="space-y-3">
            <div className="flex flex-wrap items-center justify-between gap-3">
              <h2 id="keeper-activity-title" className="text-xl font-semibold">
                {i18n.t('keepers.recentOnChainExecutions', { count: filteredActivity.length })}
              </h2>
              {keeper.roles.length > 1 ? (
                <SlidingGroup
                  className="flex flex-wrap gap-1.5"
                  role="tablist"
                  aria-label={i18n.t('keepers.filterExecutionsByRole')}
                >
                  {(['all', ...keeper.roles] as const).map((role) => {
                    const active = roleFilter === role
                    return (
                      <button
                        key={role}
                        type="button"
                        role="tab"
                        aria-selected={active}
                        onClick={() => {
                          setRoleFilter(role)
                        }}
                        className={`min-h-touch border px-2.5 py-1 text-xs lg:min-h-control font-semibold transition-colors ${
                          active
                            ? 'border-transparent text-brand-peach'
                            : 'border-brand-border/35 text-content-secondary hover:border-brand-peach/50 hover:text-content-primary'
                        }`}
                      >
                        {role === 'all' ? i18n.t('keepers.allRoles') : (getRoleLabels(i18n)[role] ?? role)}
                      </button>
                    )
                  })}
                </SlidingGroup>
              ) : null}
            </div>

            <Panel>
              {filteredActivity.length > 0 ? (
                <div className="overflow-x-auto">
                  <table className="w-full min-w-2xl text-left text-sm">
                    <thead className="border-b border-brand-border/25 bg-app-bg/40 text-xs font-medium text-content-secondary">
                      <tr>
                        <th scope="col" className="px-4 py-3">
                          {i18n.t('analytics.timeUtc')}
                        </th>
                        <th scope="col" className="px-4 py-3">
                          {i18n.t('analytics.tx')}
                        </th>
                        <th scope="col" className="px-4 py-3">
                          {i18n.t('analytics.role')}
                        </th>
                        <th scope="col" className="px-4 py-3 text-right">
                          {i18n.t('analytics.latency')}
                        </th>
                        <th scope="col" className="px-4 py-3 text-right">
                          {i18n.t('keepers.bounty')}
                        </th>
                        <th scope="col" className="px-4 py-3 text-right">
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
                          <td className="whitespace-nowrap px-4 py-3 font-mono text-xs tabular-nums text-content-secondary">
                            {i18n.fmt.formatUtc(item.occurredAt)}
                          </td>
                          <td className="whitespace-nowrap px-4 py-3">
                            <TxHashLink
                              txHash={item.txHash}
                              state={{
                                from: `/keepers/${normalized}`,
                              }}
                            />
                          </td>
                          <td className="px-4 py-3">
                            <span className="border border-brand-border/30 bg-app-bg px-2 py-0.5 text-xs font-semibold text-content-secondary">
                              {getRoleLabels(i18n)[item.role] ?? item.role}
                            </span>
                          </td>
                          <td className="px-4 py-3 text-right font-mono text-xs tabular-nums">
                            {item.latencySeconds != null
                              ? i18n.t('analytics.unit.seconds', { value: i18n.fmt.number(item.latencySeconds) })
                              : '—'}
                          </td>
                          <td className="whitespace-nowrap px-4 py-3 text-right font-mono text-xs tabular-nums">
                            {item.bountyAssets ? i18n.fmt.formatCompactAssets(item.bountyAssets) : '—'}
                          </td>
                          <td className="px-4 py-3 text-right font-mono text-xs tabular-nums">
                            #{i18n.fmt.number(BigInt(item.blockNumber))}
                          </td>
                        </tr>
                      ))}
                    </tbody>
                  </table>
                </div>
              ) : (
                <EmptyState
                  title={i18n.t('keepers.noExecutionsRecordedInTheLast')}
                  message={i18n.t('keepers.onChainOrderFillsLpSettlements')}
                />
              )}
            </Panel>
          </section>
        </>
      ) : null}
    </AnalyticsPage>
  )
}
