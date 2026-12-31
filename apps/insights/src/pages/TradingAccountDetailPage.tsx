import { shortHash } from '../i18n/analytics'
import { type Messages, useMessages } from '../i18n/accounts'
import { useMemo, useState } from 'react'
import { Link, Navigate, useParams, useSearchParams } from 'react-router-dom'
import { InsightsApiError, useTradingAccountDetail, type KernelAccountOperationItem } from '../api'
import { ArbiscanButton, CopyButton } from '../components/ActionButtons'
import { AddressAvatar } from '../components/AddressAvatar'
import { DataFreshnessBanner } from '../components/DataFreshnessBanner'
import { PageBreadcrumbBar, WalletPerspectiveSwitcher } from '../components/PageBreadcrumbBar'
import { StatusPill, type StatusTone } from '../components/StatusPill'
import { TxHashLink } from '../components/TxHashLink'
import '../components/wallet-activity.css'
import { EmptyState, ErrorState, LoadingState, Panel } from '../components/ui'
import { useProtocolContext } from '../hooks/useProtocolContext'
import { arbiscanLinkKey, resolvePerpsChain } from '../utils/chain'
import { isWalletAddress, shortAddress } from '../utils/format'
import { SlidingGroup } from '../components/SlidingGroup'

type OpModeFilter = 'all' | 'sponsored' | 'eth' | 'cancel'
type OpStatusFilter = 'all' | 'pending' | 'included' | 'retired'

const LOW_ETH_GAS_THRESHOLD_WEI = 500_000_000_000_000n // 0.0005 ETH

function parseWeiBigInt(raw: string | null): bigint | null {
  if (!raw || !/^\d+$/.test(raw)) return null
  try {
    return BigInt(raw)
  } catch {
    return null
  }
}

function utilizationBarClass(bps: number | null): string {
  if (bps == null) return 'bg-brand-border/50'
  if (bps >= 9000) return 'bg-brand-orange'
  if (bps >= 7000) return 'bg-brand-yellow'
  return 'bg-chart-blue'
}

function opStatusBadge(i18n: Messages, op: KernelAccountOperationItem): { label: string; className: string } {
  if (op.status === 'included') {
    if (op.executionSuccess === false) {
      return {
        label: i18n.t('analytics.reverted'),
        className: 'border-brand-orange/40 bg-brand-orange/10 text-brand-orange',
      }
    }
    return {
      label: i18n.t('accounts.included'),
      className: 'border-positive/40 bg-positive/10 text-positive',
    }
  }
  if (op.status === 'pending') {
    if (op.observedStatus === 'observed_reverted') {
      return {
        label: i18n.t('analytics.revertedAwaitingFinality'),
        className: 'border-brand-orange/40 bg-brand-orange/10 text-brand-orange',
      }
    }
    if (op.observedStatus === 'observed_succeeded') {
      return {
        label: i18n.t('analytics.includedAwaitingFinality'),
        className: 'border-positive/40 bg-positive/10 text-positive',
      }
    }
    return {
      label: i18n.t('analytics.pending'),
      className: 'border-neutral-info/40 bg-neutral-info/10 text-neutral-info',
    }
  }
  if (op.status === 'nonce_consumed') {
    return {
      label: op.cancellationHash ? i18n.t('analytics.cancelled') : i18n.t('accounts.nonceUsed'),
      className: 'border-neutral-info/40 bg-neutral-info/10 text-neutral-info',
    }
  }
  return {
    label: i18n.t('analytics.expired'),
    className: 'border-brand-border/40 bg-app-bg text-content-tertiary',
  }
}

function deploymentPill(
  i18n: Messages,
  rpcAvailable: boolean,
  deployed: boolean,
  codeHashMatchesPinned: boolean | null,
): { tone: StatusTone; label: string } {
  if (!rpcAvailable) return { tone: 'unknown', label: i18n.t('accounts.rpcUnavailable') }
  if (!deployed) return { tone: 'degraded', label: i18n.t('accounts.counterfactualNotDeployed') }
  if (codeHashMatchesPinned === false) return { tone: 'blocked', label: i18n.t('accounts.codeHashMismatch') }
  if (codeHashMatchesPinned === true) return { tone: 'live', label: i18n.t('accounts.deployedPinnedKernelV4') }
  return { tone: 'live', label: i18n.t('accounts.deployed') }
}

export function TradingAccountDetailPage() {
  const i18n = useMessages()
  const { address = '' } = useParams()
  const [searchParams, setSearchParams] = useSearchParams()
  const normalizedAddress = address.trim().toLowerCase()
  const validAddress = isWalletAddress(normalizedAddress)
  const rawOpParam = searchParams.get('op')?.trim() ?? ''
  const activeOpHash = /^0x[0-9a-f]{64}$/i.test(rawOpParam) ? rawOpParam.toLowerCase() : undefined

  const ctx = useProtocolContext()
  const query = useTradingAccountDetail(validAddress ? normalizedAddress : '')
  const [modeFilter, setModeFilter] = useState<OpModeFilter>('all')
  const [statusFilter, setStatusFilter] = useState<OpStatusFilter>('all')

  const data = query.data
  const chain = resolvePerpsChain(data?.network.chainId ?? ctx.chainId)
  const awaitingDeploy =
    query.isError && query.error instanceof InsightsApiError && query.error.status === 404

  const seenArbiscan = new Set<string>()
  const claimArbiscan = (kind: 'address' | 'tx', value: string): boolean => {
    const key = arbiscanLinkKey(kind, value)
    if (seenArbiscan.has(key)) return false
    seenArbiscan.add(key)
    return true
  }

  const filteredOperations = useMemo(() => {
    const ops = data?.operations ?? []
    return ops.filter((op) => {
      if (
        activeOpHash &&
        op.userOpHash.toLowerCase() !== activeOpHash &&
        op.cancellationHash?.toLowerCase() !== activeOpHash
      ) {
        return false
      }
      if (modeFilter === 'sponsored' && op.mode !== 'sponsored') return false
      if (modeFilter === 'eth' && (op.mode !== 'eth' || op.cancellationOnly)) return false
      if (modeFilter === 'cancel' && !op.cancellationOnly && !op.cancellationHash) return false
      if (statusFilter === 'pending' && op.status !== 'pending') return false
      if (statusFilter === 'included' && op.status !== 'included') return false
      if (
        statusFilter === 'retired' &&
        op.status !== 'nonce_consumed' &&
        op.status !== 'sponsorship_expired'
      ) {
        return false
      }
      return true
    })
  }, [activeOpHash, data?.operations, modeFilter, statusFilter])

  if (
    data &&
    !data.found &&
    data.linkedSmartWalletAddress &&
    data.linkedSmartWalletAddress.toLowerCase() !== normalizedAddress
  ) {
    const redirectSearch = activeOpHash ? `?op=${encodeURIComponent(activeOpHash)}` : ''
    return (
      <Navigate
        to={`/trading-accounts/${data.linkedSmartWalletAddress.toLowerCase()}${redirectSearch}`}
        replace
      />
    )
  }

  if (!validAddress) {
    return (
      <div className="space-y-4">
        <PageBreadcrumbBar
          items={[
            { label: i18n.t('analytics.system'), to: '/protocol' },
            { label: i18n.t('accounts.tradingAccounts'), to: '/trading-accounts' },
            { label: i18n.t('analytics.invalidAddress') },
          ]}
        />
        <Panel>
          <EmptyState
            title={i18n.t('accounts.invalidSmartAccountAddress')}
            message={i18n.t('accounts.isNotAValid20Byte', { address })}
          />
        </Panel>
      </div>
    )
  }

  const onchain = data?.onchain
  const summary = data?.summary
  const sponsorship = data?.sponsorship
  const ethBalWei = parseWeiBigInt(onchain?.ethBalanceWei ?? null)
  const lowEthGas =
    ethBalWei !== null && ethBalWei < LOW_ETH_GAS_THRESHOLD_WEI && (summary?.ethCount ?? 0) > 0
  const totalModeOps = (summary?.sponsoredCount ?? 0) + (summary?.ethCount ?? 0)
  const sponsoredSharePct =
    totalModeOps > 0 ? (((summary?.sponsoredCount ?? 0) / totalModeOps) * 100) : 0
  const ethSharePct = totalModeOps > 0 ? (((summary?.ethCount ?? 0) / totalModeOps) * 100) : 0

  const depPill = onchain
    ? deploymentPill(i18n, onchain.rpcAvailable, onchain.deployed, onchain.codeHashMatchesPinned)
    : { tone: 'unknown' as StatusTone, label: i18n.t('accounts.loadingOnChainState') }

  function accountBanner(): { tone: StatusTone; label: string } {
    if (query.isLoading) return { tone: 'unknown', label: i18n.t('accounts.loadingKernelTelemetry') }
    if (awaitingDeploy) {
      return { tone: 'unknown', label: i18n.t('accounts.awaitingKernelTradingAccountsBackendDeploy') }
    }
    if (!data) return { tone: 'blocked', label: i18n.t('accounts.kernelTradingAccountsTelemetryUnavailable') }
    if (!data.configured) return { tone: 'unknown', label: i18n.t('accounts.kernelV4GatewayUnconfigured') }
    if (onchain?.codeHashMatchesPinned === false) {
      return { tone: 'degraded', label: i18n.t('accounts.smartAccountCodeHashMismatch') }
    }
    if (onchain?.nonceSynced === false) {
      return { tone: 'degraded', label: i18n.t('accounts.entrypointNonceDriftDetected') }
    }
    return { tone: 'live', label: i18n.t('accounts.kernelV4SmartAccountLive') }
  }

  const banner = accountBanner()
  const showSenderArb = claimArbiscan('address', normalizedAddress)
  const showOwnerArb = data?.ownerAddress ? claimArbiscan('address', data.ownerAddress) : false

  return (
    <div className="space-y-6">
      <PageBreadcrumbBar
        items={[
          { label: i18n.t('analytics.system'), to: '/protocol' },
          { label: i18n.t('accounts.tradingAccounts'), to: '/trading-accounts' },
          { label: shortAddress(normalizedAddress) },
        ]}
        rightSlot={
          <WalletPerspectiveSwitcher address={normalizedAddress} active="smart-account" />
        }
      />

      <DataFreshnessBanner
        loading={query.isLoading}
        networkName={chain.name}
        isTestnet={chain.isTestnet}
        releaseVersion={data?.network.releaseVersion ?? ctx.releaseVersion}
        blockNumber={ctx.blockNumber}
        observedAt={data?.observedAt ?? ctx.observedAt}
        tone={banner.tone}
        statusLabel={banner.label}
      />

      {/* Header */}
      <header className="min-w-0 border border-brand-border/30 bg-surface-panel p-4 sm:p-6">
        <div className="flex flex-col gap-4 lg:flex-row lg:items-start lg:justify-between">
          <div className="flex min-w-0 flex-1 items-start gap-3">
            <AddressAvatar address={normalizedAddress} size="detail" className="mt-0.5 shrink-0" />
            <div className="min-w-0 flex-1">
              <p className="font-mono text-xs uppercase tracking-kicker text-brand-detail">
                {i18n.t('accounts.zerodevKernelV4SmartWalletInspector')}
              </p>
              <div className="mt-1 flex flex-wrap items-center gap-2">
                <h1 className="wrap-anywhere font-mono text-xl font-semibold text-content-primary sm:text-2xl">
                  {data?.discordUsername ? `@${data.discordUsername}` : shortAddress(normalizedAddress)}
                </h1>
                {data?.profile ? (
                  <span className="border border-brand-border/35 bg-app-bg px-2 py-0.5 font-mono text-xs text-content-tertiary">
                    {i18n.t('accounts.epV', {
                      deployment: data.profile.deployment,
                      entryPointVersion: data.profile.entryPointVersion,
                    })}
                  </span>
                ) : null}
              </div>

              {/* Sender & Owner identity rows */}
              <div className="mt-2.5 flex flex-col gap-1.5 font-mono text-xs">
                <div className="flex flex-wrap items-center gap-2">
                  <span className="w-24 text-xs uppercase tracking-label text-content-tertiary">
                    {i18n.t('accounts.smartAcct')}
                  </span>
                  <Link
                    to={`/wallets/${normalizedAddress}`}
                    title={i18n.t('accounts.openWalletPageForThisSmart')}
                    className="break-all text-content-primary hover:text-brand-peach hover:underline"
                  >
                    {normalizedAddress}
                  </Link>
                  <CopyButton value={normalizedAddress} />
                  {showSenderArb ? (
                    <ArbiscanButton
                      kind="address"
                      value={normalizedAddress}
                      chainId={chain.chainId}
                    />
                  ) : null}
                </div>
                {data?.ownerAddress ? (
                  <div className="flex flex-wrap items-center gap-2">
                    <span className="w-24 text-xs uppercase tracking-label text-content-tertiary">
                      {i18n.t('accounts.ownerEoa')}
                    </span>
                    <Link
                      to={`/wallets/${data.ownerAddress}`}
                      title={i18n.t('accounts.openWalletPageForControllingOwner')}
                      className="break-all text-brand-peach hover:underline"
                    >
                      {data.ownerAddress}
                    </Link>
                    <CopyButton value={data.ownerAddress} />
                    {showOwnerArb ? (
                      <ArbiscanButton
                        kind="address"
                        value={data.ownerAddress}
                        chainId={chain.chainId}
                      />
                    ) : null}
                  </div>
                ) : null}
              </div>
            </div>
          </div>

          <div className="flex shrink-0 flex-col items-start gap-2 lg:items-end">
            <Link
              to={`/wallets/${normalizedAddress}`}
              className="inline-flex min-h-touch items-center gap-1.5 border border-brand-peach/50 lg:min-h-control bg-brand-peach/10 px-3 py-1.5 font-mono text-xs font-semibold text-brand-peach transition-colors hover:border-brand-peach hover:bg-brand-peach/20"
            >
              {i18n.t('accounts.openWalletPage')}
            </Link>
            {data?.firstSeenAt || data?.lastActivityAt ? (
              <div className="flex flex-col items-start gap-0.5 font-mono text-xs text-content-tertiary lg:items-end">
                {data.firstSeenAt ? (
                  <span>{i18n.t('accounts.firstSeen', { firstSeenAt: i18n.fmt.formatUtc(data.firstSeenAt) })}</span>
                ) : null}
                {data.lastActivityAt ? (
                  <span>
                    {i18n.t('accounts.lastActiveLastactivityat', {
                      lastActivityAt: i18n.fmt.formatUtc(data.lastActivityAt),
                    })}
                  </span>
                ) : null}
              </div>
            ) : null}
          </div>
        </div>

        {/* Status Pills */}
        {data?.configured && onchain ? (
          <div className="mt-4 flex flex-wrap gap-2 border-t border-brand-border/20 pt-4">
            <StatusPill tone={depPill.tone} label={depPill.label} />
            {onchain.nonceSynced != null ? (
              <StatusPill
                tone={onchain.nonceSynced ? 'live' : 'blocked'}
                label={
                  onchain.nonceSynced
                    ? i18n.t('accounts.nonceSyncedEp', { entryPointNonce: onchain.entryPointNonce ?? '0' })
                    : i18n.t('accounts.nonceDriftEpVsDb', {
                        entryPointNonce: onchain.entryPointNonce ?? '?',
                        dbHighestNonce: onchain.dbHighestNonce ?? '?',
                      })
                }
              />
            ) : null}
            {onchain.ethBalanceWei != null ? (
              <StatusPill
                tone={lowEthGas ? 'degraded' : 'live'}
                label={
                  lowEthGas
                    ? i18n.t('accounts.lowEthGas', {
                        ethBalanceWei: i18n.fmt.formatSponsoredEthWei(onchain.ethBalanceWei, 5),
                      })
                    : i18n.t('accounts.ethGas', {
                        ethBalanceWei: i18n.fmt.formatSponsoredEthWei(onchain.ethBalanceWei, 4),
                      })
                }
              />
            ) : null}
            {sponsorship ? (
              <StatusPill
                tone={
                  !sponsorship.enabled
                    ? 'blocked'
                    : (sponsorship.hourlyUtilizationBps ?? 0) >= 9000
                      ? 'degraded'
                      : 'live'
                }
                label={
                  !sponsorship.enabled
                    ? i18n.t('accounts.sponsorshipDisabled')
                    : i18n.t('accounts.hourlyCap', {
                        hourlyUtilizationBps: i18n.fmt.formatBpsPercent(sponsorship.hourlyUtilizationBps),
                      })
                }
              />
            ) : null}
            {onchain.codeHash ? (
              <span
                className="inline-flex items-center border border-brand-border/30 bg-app-bg px-2 py-0.5 font-mono text-xs text-content-tertiary"
                title={onchain.codeHash}
              >
                {i18n.t('accounts.codehash', { codeHash: shortHash(onchain.codeHash, i18n) })}
              </span>
            ) : null}
          </div>
        ) : null}
      </header>

      {query.isLoading && !data ? (
        <Panel>
          <LoadingState rows={5} />
        </Panel>
      ) : !data && awaitingDeploy ? (
        <Panel>
          <EmptyState
            title={i18n.t('accounts.perAccountKernelTelemetryAwaitingBackend')}
            message={i18n.t('accounts.deployTheBackendServingGetApiInsightsV1')}
          />
        </Panel>
      ) : !data && query.isError ? (
        <ErrorState
          title={i18n.t('accounts.unableToLoadKernelSmartAccount')}
          message={i18n.error(query.error)}
          onRetry={() => void query.refetch()}
        />
      ) : data && !data.configured ? (
        <Panel>
          <EmptyState
            title={i18n.t('accounts.zerodevKernelV4GatewayNotActive')}
            message={i18n.t('accounts.onceTheKernelV4GatewayIs')}
          />
        </Panel>
      ) : data && onchain && summary ? (
        <>
          {!data.found ? (
            <Panel className="border-brand-yellow/40 bg-brand-yellow/5 p-4">
              <p className="font-mono text-xs text-brand-yellow">
                {i18n.t('accounts.noKernelV4PreparationsOrUseroperations')}
              </p>
            </Panel>
          ) : null}

          {/* Unified Smart Account Gas, Quota & Execution Hero */}
          <section aria-label={i18n.t('accounts.kernelSmartAccountDetailKpis')}>
            <Panel className="overflow-hidden">
              <div className="grid gap-5 p-4 sm:p-6 lg:grid-cols-12 lg:items-center">
                <div className="lg:col-span-5 lg:border-r lg:border-brand-border/20 lg:pr-6">
                  <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
                    {i18n.t('accounts.smartAccountEthGas')}
                  </p>
                  <p
                    className={`mt-1 font-mono text-3xl font-bold tracking-tight tabular-nums sm:text-4xl ${
                      lowEthGas ? 'text-warning' : 'text-content-primary'
                    }`}
                  >
                    {onchain.ethBalanceWei != null ? i18n.fmt.formatSponsoredEthWei(onchain.ethBalanceWei, 4) : '—'}
                  </p>
                  <p className="mt-1 font-mono text-xs text-content-tertiary">
                    {i18n.t('accounts.epV09NonceDbMax', {
                      entryPointNonce: onchain.entryPointNonce ?? '—',
                      dbHighestNonce: onchain.dbHighestNonce ?? '—',
                    })}
                  </p>
                </div>

                <div className="space-y-3 lg:col-span-7">
                  <div className="space-y-1.5">
                    <div className="flex flex-wrap items-baseline justify-between gap-2 font-mono text-xs">
                      <span className="text-content-tertiary">{i18n.t('accounts.hourlySponsorshipQuota')}</span>
                      <span
                        className={`font-semibold tabular-nums ${
                          sponsorship && (sponsorship.hourlyUtilizationBps ?? 0) >= 9000
                            ? 'text-warning'
                            : 'text-content-primary'
                        }`}
                      >
                        {sponsorship
                          ? i18n.fmt.formatBpsPercent(sponsorship.hourlyUtilizationBps)
                          : i18n.t('analytics.notConfigured')}
                        {sponsorship ? (
                          <span className="block font-normal text-content-tertiary xs:ml-2 xs:inline">
                            {i18n.t('accounts.active', {
                              hourlyUsedWei: i18n.fmt.formatSponsoredEthWei(sponsorship.hourlyUsedWei, 4),
                              hourlyCapWei: i18n.fmt.formatSponsoredEthWei(sponsorship.hourlyCapWei, 4),
                              activeReservedCount: i18n.fmt.number(sponsorship.activeReservedCount),
                            })}
                          </span>
                        ) : null}
                      </span>
                    </div>
                    {sponsorship ? (
                      <div className="h-2 w-full overflow-hidden border border-brand-border/20 bg-app-bg">
                        <div
                          className={
                            (sponsorship.hourlyUtilizationBps ?? 0) >= 9000
                              ? 'h-full bg-warning'
                              : 'h-full bg-chart-blue'
                          }
                          style={{
                            width: `${String(Math.min(100, (sponsorship.hourlyUtilizationBps ?? 0) / 100))}%`,
                          }}
                        />
                      </div>
                    ) : null}
                  </div>

                  <dl className="grid grid-cols-1 gap-3 border-t border-brand-border/15 pt-3 font-mono text-xs sm:grid-cols-2">
                    <div>
                      <dt className="text-content-tertiary">{i18n.t('accounts.gasModeSplit')}</dt>
                      <dd className="mt-0.5 text-base font-bold tabular-nums text-content-primary">
                        {totalModeOps > 0
                          ? `${i18n.fmt.percent(sponsoredSharePct, 0)} / ${i18n.fmt.percent(ethSharePct, 0)}`
                          : '—'}
                      </dd>
                      <dd className="text-xs text-content-tertiary">
                        {i18n.t('accounts.sponsoredEthPaid', {
                          sponsoredCount: i18n.fmt.number(summary.sponsoredCount),
                          ethCount: i18n.fmt.number(summary.ethCount),
                        })}
                        <span className="whitespace-nowrap">
                          {i18n.fmt.formatSponsoredEthWei(summary.totalGasCostWei, 4)}
                        </span>
                      </dd>
                    </div>
                    <div>
                      <dt className="text-content-tertiary">{i18n.t('accounts.executionRecovery')}</dt>
                      <dd
                        className={`mt-0.5 text-base font-bold tabular-nums ${
                          summary.successRateBps != null && summary.successRateBps >= 9500
                            ? 'text-positive'
                            : summary.successRateBps != null && summary.successRateBps < 9000
                              ? 'text-brand-orange'
                              : 'text-content-primary'
                        }`}
                      >
                        {i18n.fmt.formatBpsPercent(summary.successRateBps)}
                      </dd>
                      <dd className="text-xs text-content-tertiary">
                        {i18n.t('accounts.okRevEthCancels', {
                          includedSucceeded: i18n.fmt.number(summary.includedSucceeded),
                          includedReverted: i18n.fmt.number(summary.includedReverted),
                          cancellationsAccepted: summary.cancellationsAccepted,
                        })}
                      </dd>
                    </div>
                  </dl>
                </div>
              </div>
            </Panel>
          </section>

          {/* Active Pending Nonce Lanes */}
          <section id="pending-lanes" aria-labelledby="pending-lanes-title" className="space-y-3 scroll-mt-24">
            <div className="flex flex-wrap items-baseline justify-between gap-2">
              <h2 id="pending-lanes-title" className="text-xl font-semibold">
                {i18n.t('accounts.activePendingNonceLanes')}
              </h2>
              <span className="font-mono text-xs text-content-tertiary">
                {data.pendingOperations.length === 0
                  ? i18n.t('accounts.allNonceLanesClear')
                  : i18n.t('accounts.pending', {
                      count: i18n.fmt.number(data.pendingOperations.length),
                      state:
                        summary.oldestPendingAgeSeconds != null
                          ? i18n.t('accounts.oldest', {
                              oldestPendingAgeSeconds: i18n.fmt.formatDurationSeconds(
                                summary.oldestPendingAgeSeconds,
                              ),
                            })
                          : '',
                    })}
              </span>
            </div>

            {data.pendingOperations.length > 0 ? (
              <Panel className="border-brand-yellow/40">
                <div className="overflow-x-auto">
                  <table className="w-full min-w-2xl text-left text-sm">
                    <caption className="sr-only">
                      {i18n.t('accounts.currentlyPendingKernelUseroperationsAndNonce')}
                    </caption>
                    <thead className="border-b border-brand-border/25 text-xs uppercase tracking-label text-content-tertiary">
                      <tr>
                        <th scope="col" className="py-3 pl-4 pr-2.5">
                          {i18n.t('accounts.userop')}
                        </th>
                        <th scope="col" className="px-2.5 py-3">
                          {i18n.t('accounts.mode')}
                        </th>
                        <th scope="col" className="px-2.5 py-3">
                          {i18n.t('analytics.status')}
                        </th>
                        <th scope="col" className="px-2.5 py-3">
                          {i18n.t('accounts.txBlocks')}
                        </th>
                        <th scope="col" className="px-2.5 py-3 text-right">
                          {i18n.t('accounts.age')}
                        </th>
                        <th scope="col" className="px-2.5 py-3 text-right">
                          {i18n.t('accounts.reservedExpiry')}
                        </th>
                        <th scope="col" className="py-3 pl-2.5 pr-4 text-right">
                          {i18n.t('accounts.cancel')}
                        </th>
                      </tr>
                    </thead>
                    <tbody className="divide-y divide-brand-border/15 font-mono text-xs">
                      {data.pendingOperations.map((p) => {
                        const isHighlighted =
                          activeOpHash !== undefined &&
                          (p.userOpHash.toLowerCase() === activeOpHash ||
                            p.cancellationHash?.toLowerCase() === activeOpHash)
                        const statusBadge =
                          p.observedStatus === 'observed_reverted'
                            ? {
                                label: i18n.t('analytics.revertedAwaitingFinality'),
                                className: 'border-brand-orange/40 bg-brand-orange/10 text-brand-orange',
                              }
                            : p.observedStatus === 'observed_succeeded'
                              ? {
                                  label: i18n.t('analytics.includedAwaitingFinality'),
                                  className: 'border-positive/40 bg-positive/10 text-positive',
                                }
                              : {
                                  label: i18n.t('analytics.pending'),
                                  className: 'border-neutral-info/40 bg-neutral-info/10 text-neutral-info',
                                }
                        return (
                          <tr
                            key={p.userOpHash}
                            data-highlighted={isHighlighted ? 'true' : undefined}
                            className={
                              isHighlighted
                                ? 'bg-brand-peach/10 ring-1 ring-inset ring-brand-peach/60'
                                : p.observedStatus === 'observed_reverted'
                                  ? 'bg-brand-orange/[0.04]'
                                  : p.observedStatus === 'observed_succeeded'
                                    ? 'bg-positive/[0.03]'
                                    : 'bg-neutral-info/[0.03]'
                            }
                          >
                            <td className="whitespace-nowrap py-2.5 pl-4 pr-2.5">
                              <div title={p.userOpHash} className="text-content-primary">
                                {shortAddress(p.userOpHash)}
                              </div>
                              <div className="text-2xs tabular-nums text-content-tertiary">
                                {i18n.t('accounts.nonceNonce', { nonce: p.nonce })}
                              </div>
                            </td>
                            <td className="whitespace-nowrap px-2.5 py-2.5">
                              <span
                                className={`border px-1.5 py-0.5 text-2xs font-semibold uppercase ${
                                  p.cancellationOnly
                                    ? 'border-neutral-info/40 bg-neutral-info/10 text-neutral-info'
                                    : p.mode === 'sponsored'
                                      ? 'border-chart-blue/40 bg-chart-blue/10 text-chart-blue'
                                      : 'border-chart-violet/40 bg-chart-violet/10 text-chart-violet'
                                }`}
                              >
                                {p.cancellationOnly
                                  ? i18n.t('accounts.ethCancel')
                                  : p.mode === 'sponsored'
                                    ? i18n.t('accounts.sponsored')
                                    : i18n.t('accounts.ethPaid')}
                              </span>
                            </td>
                            <td className="whitespace-nowrap px-2.5 py-2.5">
                              <span
                                className={`inline-block whitespace-nowrap border px-1.5 py-0.5 text-2xs font-semibold uppercase ${statusBadge.className}`}
                              >
                                {statusBadge.label}
                              </span>
                            </td>
                            <td className="whitespace-nowrap px-2.5 py-2.5 tabular-nums">
                              {p.observedTxHash ? (
                                <>
                                  <div>
                                    <TxHashLink
                                      txHash={p.observedTxHash}
                                      state={{
                                        from: `/trading-accounts/${normalizedAddress}`,
                                      }}
                                    />
                                  </div>
                                  {p.observedBlockNumber ? (
                                    <div className="text-2xs text-content-tertiary">
                                      {i18n.t('accounts.blkObservedblocknumber', {
                                        observedBlockNumber: i18n.fmt.number(BigInt(p.observedBlockNumber)),
                                      })}
                                    </div>
                                  ) : null}
                                </>
                              ) : (
                                <span className="text-content-secondary">
                                  {p.preparedSafeBlock ?? '—'} → {p.nonceScanThroughBlock ?? '—'}
                                </span>
                              )}
                            </td>
                            <td className="whitespace-nowrap px-2.5 py-2.5 text-right tabular-nums text-neutral-info">
                              {i18n.fmt.formatDurationSeconds(p.ageSeconds)}
                            </td>
                            <td className="whitespace-nowrap px-2.5 py-2.5 text-right tabular-nums">
                              <div className="text-content-primary">
                                {p.reservedMaxCostWei
                                  ? i18n.fmt.formatSponsoredEthWei(p.reservedMaxCostWei, 5)
                                  : '—'}
                              </div>
                              {p.sponsorshipValidUntil ? (
                                <div className="text-2xs text-content-tertiary">
                                  {i18n.fmt.formatUtc(p.sponsorshipValidUntil)}
                                </div>
                              ) : null}
                            </td>
                            <td className="whitespace-nowrap py-2.5 pl-2.5 pr-4 text-right">
                              {p.cancellationHash ? (
                                <span className="border border-brand-peach/40 bg-brand-peach/10 px-1.5 py-0.5 text-2xs font-semibold uppercase text-brand-peach">
                                  {i18n.t('accounts.accepted')}
                                </span>
                              ) : p.cancellationPrepared ? (
                                <span className="border border-brand-yellow/40 bg-brand-yellow/10 px-1.5 py-0.5 text-2xs font-semibold uppercase text-brand-yellow">
                                  {i18n.t('accounts.prepared')}
                                </span>
                              ) : (
                                <span className="text-content-tertiary">{i18n.t('analytics.none')}</span>
                              )}
                            </td>
                          </tr>
                        )
                      })}
                    </tbody>
                  </table>
                </div>
              </Panel>
            ) : (
              <Panel className="px-4 py-3">
                <p className="font-mono text-xs text-content-secondary">
                  {i18n.t('accounts.noPendingKernelUseroperationsAllEntrypoint')}
                </p>
              </Panel>
            )}
          </section>

          {/* Per-Account Sponsorship Quota & Gas Mode Breakdown */}
          {sponsorship ? (
            <section aria-labelledby="sponsorship-quota-title" className="space-y-3">
              <div className="flex flex-wrap items-baseline justify-between gap-2">
                <h2 id="sponsorship-quota-title" className="text-xl font-semibold">
                  {i18n.t('accounts.perAccountSponsorshipQuotaGasSpend')}
                </h2>
                <div className="flex flex-wrap gap-x-4 gap-y-1 font-mono text-xs text-content-tertiary">
                  <span>
                    {i18n.t('accounts.maxCostOp', {
                      maxCostPerOpWei: i18n.fmt.formatSponsoredEthWei(sponsorship.maxCostPerOpWei, 4),
                    })}
                  </span>
                  <span>
                    {i18n.t('accounts.sponsoredGas', {
                      sponsoredGasCostWei: i18n.fmt.formatSponsoredEthWei(summary.sponsoredGasCostWei, 4),
                    })}
                  </span>
                  <span>
                    {i18n.t('accounts.selfPaidEth', {
                      ethGasCostWei: i18n.fmt.formatSponsoredEthWei(summary.ethGasCostWei, 4),
                    })}
                  </span>
                </div>
              </div>

              <Panel className="grid gap-4 p-5 sm:grid-cols-2">
                <div className="space-y-2">
                  <div className="flex flex-wrap items-baseline justify-between gap-x-3 gap-y-1 font-mono text-xs">
                    <span className="font-semibold text-content-primary">
                      {i18n.t('accounts.rolling1hSponsorshipCap')}
                    </span>
                    <span className="tabular-nums text-content-secondary">
                      {i18n.fmt.formatSponsoredEthWei(sponsorship.hourlyUsedWei, 5)} /{' '}
                      {i18n.fmt.formatSponsoredEthWei(sponsorship.hourlyCapWei, 4)} (
                      {i18n.fmt.formatBpsPercent(sponsorship.hourlyUtilizationBps)})
                    </span>
                  </div>
                  <div className="h-2.5 w-full overflow-hidden bg-app-bg">
                    <div
                      className={`h-full transition-all ${utilizationBarClass(sponsorship.hourlyUtilizationBps)}`}
                      style={{
                        width: `${Math.min(100, Math.max(0, (sponsorship.hourlyUtilizationBps ?? 0) / 100)).toFixed(2)}%`,
                      }}
                    />
                  </div>
                  <p className="text-xs text-content-tertiary">
                    {i18n.t('accounts.activeReservedAuthorizationsPlusSettledSponsored')}
                  </p>
                </div>

                <div className="space-y-2">
                  <div className="flex flex-wrap items-baseline justify-between gap-x-3 gap-y-1 font-mono text-xs">
                    <span className="font-semibold text-content-primary">
                      {i18n.t('accounts.concurrentOutstandingCap')}
                    </span>
                    <span className="tabular-nums text-content-secondary">
                      {i18n.fmt.formatSponsoredEthWei(sponsorship.outstandingUsedWei, 5)} /{' '}
                      {i18n.fmt.formatSponsoredEthWei(sponsorship.outstandingCapWei, 4)} (
                      {i18n.fmt.formatBpsPercent(sponsorship.outstandingUtilizationBps)})
                    </span>
                  </div>
                  <div className="h-2.5 w-full overflow-hidden bg-app-bg">
                    <div
                      className={`h-full transition-all ${utilizationBarClass(sponsorship.outstandingUtilizationBps)}`}
                      style={{
                        width: `${Math.min(100, Math.max(0, (sponsorship.outstandingUtilizationBps ?? 0) / 100)).toFixed(2)}%`,
                      }}
                    />
                  </div>
                  <p className="text-xs text-content-tertiary">
                    {i18n.t('accounts.reservedAuthorizations', {
                      activeReservedCount: sponsorship.activeReservedCount,
                    })}
                  </p>
                </div>
              </Panel>
            </section>
          ) : null}

          {/* Per-Account Kernel Operation & Sponsorship Journal */}
          <section id="operations" aria-labelledby="account-ops-title" className="space-y-3 scroll-mt-24">
            {activeOpHash ? (
              <div className="flex flex-wrap items-center justify-between gap-3 border border-brand-peach/35 bg-brand-peach/10 px-4 py-3 text-xs">
                <div className="flex flex-wrap items-center gap-2">
                  <span className="font-semibold text-brand-peach">
                    {i18n.t('analytics.filteredUseroperation')}
                  </span>
                  <span className="font-mono text-content-primary" title={activeOpHash}>
                    {shortHash(activeOpHash, i18n)}
                  </span>
                  <CopyButton value={activeOpHash} ariaLabel={i18n.t('analytics.copy', { activeOpHash })} />
                </div>
                <button
                  type="button"
                  onClick={() => {
                    const next = new URLSearchParams(searchParams)
                    next.delete('op')
                    setSearchParams(next)
                  }}
                  className="border border-brand-border/40 bg-surface-panel px-2.5 py-1 font-semibold text-content-secondary hover:border-brand-peach/60 hover:text-content-primary"
                >
                  {i18n.t('analytics.clearFilter')}
                </button>
              </div>
            ) : null}
            <div className="flex flex-col justify-between gap-3 xl:flex-row xl:items-end">
              <div>
                <h2 id="account-ops-title" className="text-xl font-semibold">
                  {i18n.t('accounts.kernelOperationSponsorshipLedger')}
                </h2>
                <p className="mt-0.5 text-xs text-content-tertiary">
                  {i18n.t('accounts.everyRecordedEntrypointV09Useroperation')}
                </p>
              </div>

              <div className="flex flex-wrap items-center gap-2 xl:shrink-0">
                <SlidingGroup
                  className="grid grid-cols-2 gap-1 max-xs:w-full xs:flex xs:flex-wrap xs:items-center"
                  role="group"
                  aria-label={i18n.t('accounts.filterAccountOperationMode')}
                >
                  {(
                    [
                      ['all', i18n.t('accounts.allModes')],
                      ['sponsored', i18n.t('accounts.sponsoredMode')],
                      ['eth', i18n.t('accounts.ethPaid')],
                      ['cancel', i18n.t('accounts.cancellations')],
                    ] as const
                  ).map(([id, label]) => (
                    <button
                      key={id}
                      type="button"
                      aria-pressed={modeFilter === id}
                      onClick={() => {
                        setModeFilter(id)
                      }}
                      className={`cursor-pointer whitespace-nowrap border px-2.5 py-1.5 text-xs font-semibold transition-colors min-h-touch lg:min-h-control ${
                        modeFilter === id
                          ? 'border-transparent text-brand-peach'
                          : 'border-brand-border/35 text-content-secondary hover:border-brand-peach/50 hover:text-content-primary'
                      }`}
                    >
                      {label}
                    </button>
                  ))}
                </SlidingGroup>

                <select
                  aria-label={i18n.t('accounts.filterAccountOperationStatus')}
                  value={statusFilter}
                  onChange={(event) => {
                    setStatusFilter(event.target.value as OpStatusFilter)
                  }}
                  className="min-h-touch border border-brand-border/35 bg-surface-panel px-2.5 py-1.5 text-xs font-semibold text-content-primary max-xs:w-full lg:min-h-control focus:border-brand-peach/70 focus:outline-none"
                >
                  <option value="all">{i18n.t('accounts.allStatuses')}</option>
                  <option value="pending">{i18n.t('analytics.pending')}</option>
                  <option value="included">{i18n.t('accounts.included')}</option>
                  <option value="retired">{i18n.t('accounts.retiredExpired')}</option>
                </select>
              </div>
            </div>

            <Panel>
              {filteredOperations.length > 0 ? (
                <div className="overflow-x-auto">
                  <table className="wallet-activity w-full sm:min-w-2xl text-left text-sm">
                    <caption className="sr-only">{i18n.t('accounts.kernelV4UseroperationsForThisSmart')}</caption>
                    <thead className="border-b border-brand-border/25 text-xs uppercase tracking-label text-content-tertiary">
                      <tr>
                        <th scope="col" className="py-3 pl-4 pr-2.5">
                          {i18n.t('accounts.userop')}
                        </th>
                        <th scope="col" className="px-2.5 py-3">
                          {i18n.t('accounts.mode')}
                        </th>
                        <th scope="col" className="px-2.5 py-3">
                          {i18n.t('analytics.status')}
                        </th>
                        <th scope="col" className="px-2.5 py-3 text-right">
                          {i18n.t('accounts.gasActualMax')}
                        </th>
                        <th scope="col" className="px-2.5 py-3">
                          {i18n.t('analytics.tx')}
                        </th>
                        <th scope="col" className="px-2.5 py-3">
                          {i18n.t('accounts.cancel')}
                        </th>
                        <th scope="col" className="py-3 pl-2.5 pr-4 text-right">
                          {i18n.t('accounts.created')}
                        </th>
                      </tr>
                    </thead>
                    <tbody className="divide-y divide-brand-border/15 font-mono text-xs">
                      {filteredOperations.map((op) => {
                        const badge = opStatusBadge(i18n, op)
                        return (
                          <tr key={op.userOpHash} className="hover:bg-brand-peach/[0.03]">
                            <td
                              data-label={i18n.t('accounts.userop')}
                              className="whitespace-nowrap py-2.5 pl-4 pr-2.5"
                            >
                              <div title={op.userOpHash} className="text-content-primary">
                                {shortAddress(op.userOpHash)}
                              </div>
                              <div className="text-2xs tabular-nums text-content-tertiary">
                                {i18n.t('accounts.nonceNonce', { nonce: op.nonce })}
                              </div>
                            </td>
                            <td
                              data-label={i18n.t('accounts.mode')}
                              className="max-sm:text-right whitespace-nowrap px-2.5 py-2.5"
                            >
                              <span
                                className={`border px-1.5 py-0.5 text-2xs font-semibold uppercase ${
                                  op.cancellationOnly
                                    ? 'border-neutral-info/40 bg-neutral-info/10 text-neutral-info'
                                    : op.mode === 'sponsored'
                                      ? 'border-chart-blue/40 bg-chart-blue/10 text-chart-blue'
                                      : 'border-chart-violet/40 bg-chart-violet/10 text-chart-violet'
                                }`}
                              >
                                {op.cancellationOnly
                                  ? i18n.t('accounts.ethCancel')
                                  : op.mode === 'sponsored'
                                    ? i18n.t('accounts.sponsored')
                                    : i18n.t('accounts.ethPaid')}
                              </span>
                            </td>
                            <td data-label={i18n.t('analytics.status')} className="whitespace-nowrap px-2.5 py-2.5">
                              <span
                                className={`inline-block whitespace-nowrap border px-1.5 py-0.5 text-2xs font-semibold uppercase ${badge.className}`}
                              >
                                {badge.label}
                              </span>
                            </td>
                            <td
                              data-label={i18n.t('accounts.gasCost2')}
                              className="whitespace-nowrap px-2.5 py-2.5 text-right tabular-nums"
                            >
                              <div className="text-content-primary">
                                {op.actualGasCostWei ? i18n.fmt.formatSponsoredEthWei(op.actualGasCostWei, 5) : '—'}
                              </div>
                              {op.reservedMaxCostWei ? (
                                <div className="text-2xs text-content-tertiary">
                                  {i18n.t('accounts.maxReservedmaxcostwei', {
                                    reservedMaxCostWei: i18n.fmt.formatSponsoredEthWei(op.reservedMaxCostWei, 5),
                                  })}
                                </div>
                              ) : null}
                            </td>
                            <td
                              data-field="receipt"
                              data-label={i18n.t('analytics.tx')}
                              className="whitespace-nowrap px-2.5 py-2.5"
                            >
                              {op.txHash ? (
                                <TxHashLink
                                  txHash={op.txHash}
                                  state={{
                                    from: `/trading-accounts/${normalizedAddress}`,
                                  }}
                                />
                              ) : (
                                <span className="text-content-tertiary">—</span>
                              )}
                            </td>
                            <td
                              data-label={i18n.t('accounts.cancel')}
                              className="max-sm:text-right whitespace-nowrap px-2.5 py-2.5 text-content-tertiary"
                            >
                              {op.cancellationHash ? (
                                <span title={op.cancellationHash} className="text-brand-yellow">
                                  {shortAddress(op.cancellationHash)}
                                </span>
                              ) : (
                                '—'
                              )}
                            </td>
                            <td
                              data-label={i18n.t('accounts.created')}
                              className="max-sm:col-span-full max-sm:text-left whitespace-nowrap py-2.5 pl-2.5 pr-4 text-right tabular-nums text-content-tertiary"
                            >
                              {i18n.fmt.formatUtc(op.createdAt)}
                            </td>
                          </tr>
                        )
                      })}
                    </tbody>
                  </table>
                </div>
              ) : (
                <EmptyState
                  title={
                    activeOpHash
                      ? i18n.t('accounts.useroperationNotFoundInLedger')
                      : i18n.t('accounts.noMatchingKernelOperations')
                  }
                  message={
                    activeOpHash
                      ? i18n.t('accounts.useroperationIsNotRecordedForThis', {
                          activeOpHash: shortHash(activeOpHash, i18n),
                        })
                      : i18n.t('accounts.switchThePaymentModeOrStatusFilterTo')
                  }
                />
              )}
            </Panel>
          </section>

          {/* Cancellations & Unsubmitted Preparations Audit Trail */}
          <section
            aria-label={i18n.t('accounts.cancellationsAndUnsubmittedPreparations')}
            className="grid gap-4 xl:grid-cols-2"
          >
            <div className="min-w-0 space-y-2.5">
              <div className="flex flex-wrap items-baseline justify-between gap-x-3 gap-y-1">
                <h2 className="text-base font-semibold">{i18n.t('accounts.ethNonceCancellations')}</h2>
                <span className="font-mono text-xs text-content-tertiary">
                  {i18n.t('accounts.acceptedPrepared', {
                    cancellationsAccepted: summary.cancellationsAccepted,
                    cancellationsPrepared: summary.cancellationsPrepared,
                  })}
                </span>
              </div>
              <Panel>
                {data.cancellations.length > 0 ? (
                  <div className="overflow-x-auto">
                    <table className="w-full text-left text-xs">
                      <caption className="sr-only">
                        {i18n.t('accounts.ethNonceCancellationRecoveriesForThis')}
                      </caption>
                      <thead className="border-b border-brand-border/25 uppercase tracking-label text-content-tertiary">
                        <tr>
                          <th scope="col" className="py-2.5 pl-4 pr-2">
                            {i18n.t('accounts.originalOp')}
                          </th>
                          <th scope="col" className="px-2 py-2.5 text-right">
                            {i18n.t('accounts.nonce')}
                          </th>
                          <th scope="col" className="px-2 py-2.5">
                            {i18n.t('accounts.state')}
                          </th>
                          <th scope="col" className="py-2.5 pl-2 pr-4 text-right">
                            {i18n.t('accounts.created')}
                          </th>
                        </tr>
                      </thead>
                      <tbody className="divide-y divide-brand-border/15 font-mono">
                        {data.cancellations.map((c) => (
                          <tr key={c.cancellationPreparationId} className="hover:bg-brand-peach/[0.03]">
                            <td className="whitespace-nowrap py-2.5 pl-4 pr-2">
                              <span title={c.originalHash} className="text-content-primary">
                                {shortAddress(c.originalHash)}
                              </span>
                            </td>
                            <td className="whitespace-nowrap px-2 py-2.5 text-right tabular-nums text-content-secondary">
                              {c.nonce}
                            </td>
                            <td className="whitespace-nowrap px-2 py-2.5">
                              <span
                                className={`border px-1.5 py-0.5 text-2xs font-semibold uppercase ${
                                  c.accepted
                                    ? 'border-positive/40 bg-positive/10 text-positive'
                                    : 'border-brand-yellow/40 bg-brand-yellow/10 text-brand-yellow'
                                }`}
                              >
                                {c.accepted ? i18n.t('accounts.accepted') : i18n.t('accounts.prepared')}
                              </span>
                            </td>
                            <td className="whitespace-nowrap py-2.5 pl-2 pr-4 text-right tabular-nums text-content-tertiary">
                              {i18n.fmt.formatUtc(c.createdAt)}
                            </td>
                          </tr>
                        ))}
                      </tbody>
                    </table>
                  </div>
                ) : (
                  <EmptyState
                    title={i18n.t('accounts.noEthNonceCancellations')}
                    message={i18n.t('accounts.thisSmartAccountHasNotRequired')}
                  />
                )}
              </Panel>
            </div>

            <div className="min-w-0 space-y-2.5">
              <div className="flex flex-wrap items-baseline justify-between gap-x-3 gap-y-1">
                <h2 className="text-base font-semibold">{i18n.t('accounts.unsubmittedPreparations')}</h2>
                <span className="font-mono text-xs text-content-tertiary">
                  {i18n.t('accounts.ofTotalPreps', {
                    unsubmittedPreparations: summary.unsubmittedPreparations,
                    totalPreparations: summary.totalPreparations,
                  })}
                </span>
              </div>
              <Panel>
                {data.unsubmittedPreparations.length > 0 ? (
                  <div className="overflow-x-auto">
                    <table className="wallet-activity w-full text-left text-xs">
                      <caption className="sr-only">
                        {i18n.t('accounts.preparedKernelUseroperationsThatWereNever')}
                      </caption>
                      <thead className="border-b border-brand-border/25 uppercase tracking-label text-content-tertiary">
                        <tr>
                          <th scope="col" className="py-2.5 pl-4 pr-2">
                            {i18n.t('accounts.prepId')}
                          </th>
                          <th scope="col" className="px-2 py-2.5">
                            {i18n.t('accounts.mode')}
                          </th>
                          <th scope="col" className="px-2 py-2.5 text-right">
                            {i18n.t('accounts.nonce')}
                          </th>
                          <th scope="col" className="px-2 py-2.5">
                            {i18n.t('accounts.state')}
                          </th>
                          <th scope="col" className="py-2.5 pl-2 pr-4 text-right">
                            {i18n.t('accounts.created')}
                          </th>
                        </tr>
                      </thead>
                      <tbody className="divide-y divide-brand-border/15 font-mono">
                        {data.unsubmittedPreparations.map((p) => (
                          <tr key={p.preparationId} className="hover:bg-brand-peach/[0.03]">
                            <td
                              data-label={i18n.t('accounts.prepId')}
                              className="whitespace-nowrap py-2.5 pl-4 pr-2 text-content-primary"
                              title={p.preparationId}
                            >
                              {p.preparationId.length > 16 ? `${p.preparationId.slice(0, 12)}…` : p.preparationId}
                            </td>
                            <td
                              data-label={i18n.t('accounts.mode')}
                              className="max-sm:text-right whitespace-nowrap px-2 py-2.5"
                            >
                              <span
                                className={`border px-1.5 py-0.5 text-2xs font-semibold uppercase ${
                                  p.mode === 'sponsored'
                                    ? 'border-chart-blue/40 bg-chart-blue/10 text-chart-blue'
                                    : 'border-chart-violet/40 bg-chart-violet/10 text-chart-violet'
                                }`}
                              >
                                {p.mode === 'sponsored' ? i18n.t('accounts.sponsored') : i18n.t('accounts.ethPaid')}
                              </span>
                            </td>
                            <td
                              data-label={i18n.t('accounts.nonce')}
                              className="max-sm:text-left whitespace-nowrap px-2 py-2.5 text-right tabular-nums text-content-secondary"
                            >
                              {p.nonce}
                            </td>
                            <td
                              data-label={i18n.t('accounts.state')}
                              className="max-sm:text-right whitespace-nowrap px-2 py-2.5"
                            >
                              <span
                                className={`border px-1.5 py-0.5 text-2xs font-semibold uppercase ${
                                  p.expired
                                    ? 'border-brand-border/40 bg-app-bg text-content-tertiary'
                                    : 'border-brand-yellow/40 bg-brand-yellow/10 text-brand-yellow'
                                }`}
                              >
                                {p.expired ? i18n.t('analytics.expired') : i18n.t('accounts.prepared')}
                              </span>
                            </td>
                            <td
                              data-label={i18n.t('accounts.created')}
                              className="max-sm:col-span-full max-sm:text-left whitespace-nowrap py-2.5 pl-2 pr-4 text-right tabular-nums text-content-tertiary"
                            >
                              {i18n.fmt.formatUtc(p.createdAt)}
                            </td>
                          </tr>
                        ))}
                      </tbody>
                    </table>
                  </div>
                ) : (
                  <EmptyState
                    title={i18n.t('accounts.noUnsubmittedPreparations')}
                    message={i18n.t('accounts.everyPreparedUseroperationForThisAccount')}
                  />
                )}
              </Panel>
            </div>
          </section>
        </>
      ) : null}
    </div>
  )
}
