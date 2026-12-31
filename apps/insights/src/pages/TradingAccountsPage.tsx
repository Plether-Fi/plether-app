import { shortHash } from '../i18n/analytics'
import { type Messages, useMessages } from '../i18n/accounts'
import { useMemo, useState } from 'react'
import {
  InsightsApiError,
  useTradingAccountsOverview,
  type KernelOperationItem,
  type KernelStackStatus,
} from '../api'
import { ArbiscanButton, CopyButton } from '../components/ActionButtons'
import { DataFreshnessBanner } from '../components/DataFreshnessBanner'
import { StatusPill, type StatusTone } from '../components/StatusPill'
import { TraderIdentity } from '../components/TraderIdentity'
import { TxHashLink } from '../components/TxHashLink'
import '../components/wallet-activity.css'
import { DashboardHeading, EmptyState, ErrorState, LoadingState, Panel } from '../components/ui'
import { useProtocolContext } from '../hooks/useProtocolContext'
import { arbiscanLinkKey, resolvePerpsChain } from '../utils/chain'
import { shortAddress } from '../utils/format'
import { SlidingGroup } from '../components/SlidingGroup'

type OpModeFilter = 'all' | 'sponsored' | 'eth' | 'cancel'
type OpStatusFilter = 'all' | 'pending' | 'included' | 'retired'

function stackTone(status: KernelStackStatus | undefined): StatusTone {
  if (status === 'healthy') return 'live'
  if (status === 'paused' || status === 'degraded') return 'degraded'
  if (status === 'disabled') return 'blocked'
  return 'unknown'
}

function stackLabel(i18n: Messages, status: KernelStackStatus | undefined): string {
  if (status === 'healthy') return i18n.t('accounts.kernelV4Healthy')
  if (status === 'paused') return i18n.t('accounts.kernelReconcilerPaused')
  if (status === 'degraded') return i18n.t('accounts.kernelStackDegraded')
  if (status === 'disabled') return i18n.t('accounts.kernelSubmissionDisabled')
  if (status === 'unconfigured') return i18n.t('accounts.kernelV4GatewayNotConfigured')
  return i18n.t('accounts.loadingKernelTelemetry')
}

function opStatusBadge(i18n: Messages, op: KernelOperationItem): { label: string; className: string } {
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
      label: op.cancellationHash ? i18n.t('analytics.cancelled') : i18n.t('accounts.nonceConsumed'),
      className: 'border-neutral-info/40 bg-neutral-info/10 text-neutral-info',
    }
  }
  return {
    label: i18n.t('analytics.expired'),
    className: 'border-brand-border/40 bg-app-bg text-content-tertiary',
  }
}

export function TradingAccountsPage() {
  const i18n = useMessages()
  const protocol = useProtocolContext()
  const query = useTradingAccountsOverview()
  const [accountSearch, setAccountSearch] = useState('')
  const [modeFilter, setModeFilter] = useState<OpModeFilter>('all')
  const [statusFilter, setStatusFilter] = useState<OpStatusFilter>('all')

  const data = query.data
  const awaitingDeploy = query.error instanceof InsightsApiError && query.error.status === 404
  const chain = resolvePerpsChain(data?.network.chainId ?? protocol.chainId)
  const releaseVersion = data?.network.releaseVersion ?? protocol.releaseVersion

  const adoption = data?.adoption
  const lifecycle = data?.lifecycle
  const profile = data?.profile
  const controls = data?.controls
  const pipeline = data?.pipeline

  const totalModeOps = (adoption?.sponsoredOpsTotal ?? 0) + (adoption?.ethOpsTotal ?? 0)
  const sponsoredSharePct =
    totalModeOps > 0 ? Math.round(((adoption?.sponsoredOpsTotal ?? 0) / totalModeOps) * 1000) / 10 : 0
  const ethSharePct = totalModeOps > 0 ? Math.max(0, Number((100 - sponsoredSharePct).toFixed(1))) : 0

  const filteredAccounts = useMemo(() => {
    const items = data?.accounts ?? []
    const q = accountSearch.trim().replace(/^@/, '').toLowerCase()
    if (!q) return items
    return items.filter(
      (a) =>
        a.sender.toLowerCase().includes(q) ||
        a.ownerAddress.toLowerCase().includes(q) ||
        (a.discordUsername?.toLowerCase().includes(q) ?? false),
    )
  }, [data?.accounts, accountSearch])

  const filteredOperations = useMemo(() => {
    const items = data?.operations ?? []
    return items.filter((op) => {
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
  }, [data?.operations, modeFilter, statusFilter])

  const seenArbiscanKeys = new Set<string>()
  function claimArbiscan(kind: 'address' | 'tx', value: string): boolean {
    const key = arbiscanLinkKey(kind, value, chain.chainId)
    if (seenArbiscanKeys.has(key)) return false
    seenArbiscanKeys.add(key)
    return true
  }

  const pinnedContracts = profile
    ? [
        {
          label: i18n.t('analytics.entrypointV', { entryPointVersion: profile.entryPointVersion }),
          address: profile.entryPoint,
          codeHash: profile.entryPointCodeHash,
        },
        {
          label: 'KernelFactory',
          address: profile.factory,
          codeHash: profile.factoryCodeHash,
        },
        {
          label: i18n.t('accounts.kerneluupsImplementation'),
          address: profile.implementation,
          codeHash: profile.implementationCodeHash,
        },
        {
          label: 'ECDSAValidator',
          address: profile.validator,
          codeHash: profile.validatorCodeHash,
        },
        ...(profile.paymaster
          ? [
              {
                label: i18n.t('accounts.verifyingPaymaster'),
                address: profile.paymaster,
                codeHash: profile.policyId ? i18n.t('accounts.policy', { policyId: profile.policyId }) : null,
              },
            ]
          : []),
      ]
    : []

  return (
    <div className="space-y-6 sm:space-y-8">
      <DataFreshnessBanner
        loading={query.isLoading}
        networkName={chain.name}
        isTestnet={chain.isTestnet}
        releaseVersion={releaseVersion}
        blockNumber={pipeline?.reconcilerHeadBlock ?? protocol.blockNumber}
        observedAt={data?.observedAt ?? protocol.observedAt}
        tone={awaitingDeploy ? 'unknown' : query.isError ? 'blocked' : stackTone(data?.status)}
        statusLabel={
          awaitingDeploy
            ? i18n.t('accounts.awaitingKernelTradingAccountsBackendDeploy')
            : query.isError
              ? i18n.t('accounts.kernelTradingAccountsTelemetryUnavailable')
              : stackLabel(i18n, data?.status)
        }
        note={pipeline?.reconcilerPausedReason ?? undefined}
      />

      <header>
        <DashboardHeading
          label={
            <>
              {i18n.t('accounts.zerodevKernelV4')}
              <span className="inline-block">
                {i18n.t('accounts.erc4337EntrypointV', { entryPointVersion: profile?.entryPointVersion ?? '0.9' })}
              </span>
            </>
          }
          title={i18n.t('accounts.tradingAccountsSmartWallets')}
        >
          {i18n.t('accounts.smartWalletDeploymentStackSponsoredVs')}
        </DashboardHeading>

        {controls && pipeline ? (
          <div className="mt-4 flex flex-wrap items-center gap-2 border-t border-brand-border/20 pt-4 text-xs">
            <StatusPill
              tone={controls.sponsorshipEnabled ? 'live' : 'unknown'}
              label={
                controls.sponsorshipEnabled ? i18n.t('accounts.sponsoredGasOn') : i18n.t('accounts.sponsoredGasOff')
              }
            />
            <StatusPill
              tone={controls.ethModeEnabled ? 'live' : 'unknown'}
              label={controls.ethModeEnabled ? i18n.t('accounts.ethPaidGasOn') : i18n.t('accounts.ethPaidGasOff')}
            />
            <StatusPill
              tone={controls.protectionCommitsEnabled ? 'live' : 'unknown'}
              label={
                controls.protectionCommitsEnabled
                  ? i18n.t('accounts.tpSlCommitsOn')
                  : i18n.t('accounts.tpSlCommitsOff')
              }
            />
            <StatusPill
              tone={controls.ownerAdmissionMode === 'open' ? 'live' : 'degraded'}
              label={
                controls.ownerAdmissionMode === 'canary'
                  ? i18n.t('accounts.admissionCanary', {
                      state:
                        controls.admittedOwnerCount != null
                          ? i18n.t('accounts.owners', { admittedOwnerCount: controls.admittedOwnerCount })
                          : '',
                    })
                  : i18n.t('accounts.admissionOpen')
              }
            />
            <StatusPill
              tone={pipeline.bundlerReachable && pipeline.bundlerEntryPointSupported ? 'live' : 'blocked'}
              label={
                pipeline.bundlerReachable && pipeline.bundlerEntryPointSupported
                  ? i18n.t('accounts.altoV09SafemodeOk')
                  : i18n.t('accounts.alto', { bundlerStatus: pipeline.bundlerStatus })
              }
            />
            {pipeline.reconcilerSafeBlock ? (
              <StatusPill
                tone={pipeline.reconcilerFresh ? 'live' : 'stale'}
                label={
                  pipeline.reconcilerLagSeconds != null
                    ? i18n.t('accounts.reconcilerLag', {
                        reconcilerLagSeconds: i18n.fmt.formatDurationSeconds(pipeline.reconcilerLagSeconds),
                      })
                    : i18n.t('accounts.reconcilerActive')
                }
              />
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
            title={i18n.t('accounts.kernelTradingAccountsTelemetryAwaitingBackend')}
            message={i18n.t('accounts.deployTheBackendServingGetApi')}
          />
        </Panel>
      ) : !data && query.isError ? (
        <ErrorState
          title={i18n.t('accounts.unableToLoadKernelTradingAccounts')}
          message={i18n.error(query.error)}
          onRetry={() => void query.refetch()}
        />
      ) : data && !data.configured ? (
        <Panel>
          <EmptyState
            title={i18n.t('accounts.zerodevKernelV4GatewayNotActive')}
            message={i18n.t('accounts.theBackendCurrentlyRunsWithoutA')}
          />
        </Panel>
      ) : data && adoption && lifecycle ? (
        <>
          {/* Unified Adoption, Gas Payment Mode Split & Operation Lifecycle Hero */}
          <section aria-labelledby="kernel-modes-title" className="space-y-3">
            <h2 id="kernel-modes-title" className="sr-only">
              {i18n.t('accounts.kernelSmartAccountsAdoptionGasPayment')}
            </h2>
            <Panel className="space-y-5 p-4 sm:p-6">
              <div className="grid gap-4 border-b border-brand-border/20 pb-4 sm:grid-cols-3">
                <div>
                  <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
                    {i18n.t('accounts.kernelSmartAccounts')}
                  </p>
                  <p className="mt-1 font-mono text-3xl font-bold tabular-nums text-content-primary">
                    {i18n.fmt.number(adoption.uniqueAccounts)}
                  </p>
                  <p className="mt-0.5 font-mono text-xs text-content-tertiary">
                    {i18n.t('accounts.ownersActive24h', {
                      uniqueOwners: adoption.uniqueOwners,
                      activeAccounts24h: i18n.fmt.number(adoption.activeAccounts24h),
                    })}
                  </p>
                </div>

                <div>
                  <p className="text-xs text-content-tertiary">{i18n.t('accounts.totalKernelOperations')}</p>
                  <p className="mt-1 font-mono text-3xl font-bold tabular-nums text-content-primary">
                    {i18n.fmt.number(adoption.totalOperations)}
                  </p>
                  <p className="mt-0.5 font-mono text-xs text-content-tertiary">
                    {i18n.t('accounts.in24h', {
                      operations24h: i18n.fmt.number(adoption.operations24h),
                      state:
                        adoption.oldestPendingAgeSeconds != null
                          ? i18n.t('accounts.oldestPending', {
                              oldestPendingAgeSeconds: i18n.fmt.formatDurationSeconds(
                                adoption.oldestPendingAgeSeconds,
                              ),
                            })
                          : i18n.t('accounts.totalGas', {
                              totalGasCostWei: i18n.fmt.formatSponsoredEthWei(lifecycle.totalGasCostWei, 4),
                            }),
                    })}
                  </p>
                </div>

                <div className="sm:text-right">
                  <p className="text-xs text-content-tertiary">{i18n.t('accounts.executionSuccessRate')}</p>
                  <p
                    className={`mt-1 font-mono text-3xl font-bold tabular-nums ${
                      lifecycle.successRateBps != null && lifecycle.successRateBps >= 9500
                        ? 'text-positive'
                        : lifecycle.successRateBps != null && lifecycle.successRateBps < 9000
                          ? 'text-brand-orange'
                          : 'text-content-primary'
                    }`}
                  >
                    {i18n.fmt.formatBpsPercent(lifecycle.successRateBps)}
                  </p>
                  <p className="mt-0.5 font-mono text-xs text-content-tertiary">
                    {totalModeOps > 0
                      ? i18n.t('accounts.splitSponsoredEth', {
                          sponsoredSharePct: i18n.fmt.percent(sponsoredSharePct, 0),
                          ethSharePct: i18n.fmt.percent(ethSharePct, 0),
                        })
                      : i18n.t('accounts.noFinalizedOperationsYet')}
                  </p>
                </div>
              </div>

              <div>
                <div className="mb-1.5 flex flex-wrap items-center justify-between gap-2 font-mono text-xs">
                  <div className="flex flex-wrap items-center gap-4">
                    <span className="font-semibold text-chart-blue">
                      {i18n.t('accounts.sponsoredOps24h', {
                        sponsoredSharePct: i18n.fmt.percent(sponsoredSharePct, 1),
                        sponsoredOpsTotal: adoption.sponsoredOpsTotal,
                        sponsoredOps24h: i18n.fmt.number(adoption.sponsoredOps24h),
                      })}
                      <span className="whitespace-nowrap">
                        {i18n.fmt.formatSponsoredEthWei(lifecycle.sponsoredGasCostWei, 4)})
                      </span>
                    </span>
                    <span className="font-semibold text-chart-violet">
                      {i18n.t('accounts.ethPaidOps24h', {
                        ethSharePct: i18n.fmt.percent(ethSharePct, 1),
                        ethOpsTotal: adoption.ethOpsTotal,
                        ethOps24h: i18n.fmt.number(adoption.ethOps24h),
                      })}
                      <span className="whitespace-nowrap">
                        {i18n.fmt.formatSponsoredEthWei(lifecycle.ethGasCostWei, 4)})
                      </span>
                    </span>
                  </div>
                  <span className="text-xs text-content-tertiary">
                    {i18n.t('accounts.cancellationOnlyEthOps', {
                      cancellationOpsTotal: adoption.cancellationOpsTotal,
                    })}
                  </span>
                </div>
                <div className="flex h-2.5 w-full overflow-hidden bg-app-bg">
                  {totalModeOps > 0 ? (
                    <>
                      <div
                        className="bg-chart-blue transition-all"
                        style={{ width: `${sponsoredSharePct.toFixed(2)}%` }}
                      />
                      <div
                        className="bg-chart-violet transition-all"
                        style={{ width: `${ethSharePct.toFixed(2)}%` }}
                      />
                    </>
                  ) : null}
                </div>
              </div>

              <dl className="grid grid-cols-2 gap-2.5 border-t border-brand-border/20 pt-4 sm:grid-cols-3 lg:grid-cols-6">
                <div className="border border-brand-border/20 bg-app-bg p-3">
                  <dt className="text-xs text-content-tertiary">{i18n.t('accounts.prepared')}</dt>
                  <dd className="mt-1 font-mono text-base font-semibold tabular-nums text-content-primary">
                    {i18n.fmt.number(adoption.totalPreparations)}
                  </dd>
                </div>
                <div className="border border-brand-border/20 bg-app-bg p-3">
                  <dt className="text-xs text-content-tertiary">{i18n.t('accounts.includedOk')}</dt>
                  <dd
                    className={`mt-1 font-mono text-base font-semibold tabular-nums ${lifecycle.includedSucceeded > 0 ? 'text-positive' : 'text-content-secondary'}`}
                  >
                    {i18n.fmt.number(lifecycle.includedSucceeded)}
                  </dd>
                </div>
                <div className="border border-brand-border/20 bg-app-bg p-3">
                  <dt className="text-xs text-content-tertiary">{i18n.t('accounts.includedReverted')}</dt>
                  <dd
                    className={`mt-1 font-mono text-base font-semibold tabular-nums ${lifecycle.includedReverted > 0 ? 'text-negative' : 'text-content-secondary'}`}
                  >
                    {i18n.fmt.number(lifecycle.includedReverted)}
                  </dd>
                </div>
                <div className="border border-brand-border/20 bg-app-bg p-3">
                  <dt className="text-xs text-content-tertiary">{i18n.t('analytics.pending')}</dt>
                  <dd className="mt-1 font-mono text-base font-semibold tabular-nums text-neutral-info">
                    {i18n.fmt.number(lifecycle.pending)}
                  </dd>
                </div>
                <div className="border border-brand-border/20 bg-app-bg p-3">
                  <dt className="text-xs text-content-tertiary">{i18n.t('accounts.nonceConsumed2')}</dt>
                  <dd className="mt-1 font-mono text-base font-semibold tabular-nums text-neutral-info">
                    {i18n.fmt.number(lifecycle.nonceConsumed)}
                  </dd>
                </div>
                <div className="border border-brand-border/20 bg-app-bg p-3">
                  <dt className="text-xs text-content-tertiary">{i18n.t('accounts.expiredCancelled')}</dt>
                  <dd className="mt-1 font-mono text-base font-semibold tabular-nums text-content-secondary">
                    {i18n.fmt.number(lifecycle.sponsorshipExpired)} /{' '}
                    {i18n.fmt.number(lifecycle.cancellationsAccepted)}
                  </dd>
                </div>
              </dl>
            </Panel>
          </section>

          {/* Pinned ZeroDev Kernel v4 Contract Stack */}
          {profile ? (
            <section aria-labelledby="kernel-contracts-title" className="space-y-3">
              <div className="flex flex-wrap items-baseline justify-between gap-2">
                <h2 id="kernel-contracts-title" className="text-xl font-semibold">
                  {i18n.t('accounts.pinnedKernelV4ContractStack')}
                </h2>
                <span className="font-mono text-xs text-content-tertiary">
                  {i18n.t('accounts.profileProxyCodeHash', {
                    deployment: profile.deployment,
                    accountVersion: profile.accountVersion,
                    accountCodeHash: shortHash(profile.accountCodeHash, i18n),
                  })}
                </span>
              </div>
              <Panel>
                <div className="overflow-x-auto">
                  <table className="w-full text-left text-sm max-lg:block">
                    <caption className="sr-only">{i18n.t('accounts.pinnedZerodevKernelV4SmartAccount')}</caption>
                    <thead className="max-lg:sr-only border-b border-brand-border/25 text-xs uppercase tracking-label text-content-tertiary">
                      <tr>
                        <th scope="col" className="px-4 py-3">
                          {i18n.t('analytics.component')}
                        </th>
                        <th scope="col" className="px-4 py-3">
                          {i18n.t('accounts.contractAddress')}
                        </th>
                        <th scope="col" className="px-4 py-3">
                          {i18n.t('accounts.pinnedCodeHashPolicy')}
                        </th>
                      </tr>
                    </thead>
                    <tbody className="max-lg:block divide-y divide-brand-border/15 font-mono text-xs">
                      {pinnedContracts.map((item) => {
                        const showArb = claimArbiscan('address', item.address)
                        return (
                          <tr key={item.label} className="hover:bg-brand-peach/[0.03] max-lg:grid max-lg:gap-2 max-lg:px-4 max-lg:py-3 max-lg:[&>td]:p-0">
                            <td className="px-4 py-3 font-sans text-xs font-semibold text-content-primary">
                              {item.label}
                            </td>
                            <td className="px-4 py-3">
                              <div className="flex items-center gap-2 max-xs:flex-wrap">
                                <span className="wrap-anywhere text-brand-peach lg:whitespace-nowrap" title={item.address}>
                                  {item.address}
                                </span>
                                <CopyButton value={item.address} />
                                {showArb ? (
                                  <ArbiscanButton
                                    kind="address"
                                    value={item.address}
                                    chainId={chain.chainId}
                                  />
                                ) : null}
                              </div>
                            </td>
                            <td className="px-4 py-3 text-content-tertiary">
                              {item.codeHash ? (
                                <span className="wrap-anywhere" title={item.codeHash}>
                                  {item.codeHash.startsWith('0x') ? (
                                    <>
                                      <span className="lg:hidden">{i18n.t('accounts.codeHash')}</span>
                                      {shortHash(item.codeHash, i18n)}
                                    </>
                                  ) : (
                                    item.codeHash
                                  )}
                                </span>
                              ) : (
                                '—'
                              )}
                            </td>
                          </tr>
                        )
                      })}
                    </tbody>
                  </table>
                </div>
              </Panel>
            </section>
          ) : null}

          {/* Active Kernel Smart Accounts (Sender ↔ Owner) */}
          <section aria-labelledby="kernel-accounts-title" className="space-y-3">
            <div className="flex flex-col justify-between gap-3 sm:flex-row sm:items-end">
              <div>
                <h2 id="kernel-accounts-title" className="text-xl font-semibold">
                  {i18n.t('accounts.kernelSmartAccountsSenderOwner')}
                </h2>
                <p className="mt-0.5 text-xs text-content-tertiary">
                  {i18n.t('accounts.recentlyActiveZerodevKernelV4Trading')}
                </p>
              </div>
              <div className="w-full sm:w-64">
                <label htmlFor="kernel-acct-search" className="sr-only">
                  {i18n.t('accounts.filterKernelSmartAccounts')}
                </label>
                <input
                  id="kernel-acct-search"
                  type="search"
                  value={accountSearch}
                  onChange={(event) => {
                    setAccountSearch(event.target.value)
                  }}
                  placeholder={i18n.t('accounts.filter0xOrHandle')}
                  className="min-h-touch w-full border border-brand-border/35 bg-app-bg px-3 py-1.5 lg:min-h-control font-mono text-base text-content-primary placeholder:font-sans placeholder:text-xs placeholder:text-content-tertiary focus:border-brand-peach/70 focus:outline-none sm:text-xs"
                />
              </div>
            </div>

            <Panel>
              {filteredAccounts.length > 0 ? (
                <div className="overflow-x-auto">
                  <table className="wallet-activity w-full sm:min-w-3xl text-left text-sm">
                    <caption className="sr-only">{i18n.t('accounts.zerodevKernelV4SmartAccountsAnd')}</caption>
                    <thead className="border-b border-brand-border/25 text-xs uppercase tracking-label text-content-tertiary">
                      <tr>
                        <th scope="col" className="px-4 py-3">
                          {i18n.t('accounts.smartAccountSender')}
                        </th>
                        <th scope="col" className="px-4 py-3">
                          {i18n.t('accounts.ownerPrivyEoa')}
                        </th>
                        <th scope="col" className="px-4 py-3">
                          {i18n.t('accounts.lastMode')}
                        </th>
                        <th scope="col" className="px-4 py-3 text-right">
                          {i18n.t('accounts.sponsoredEth')}
                        </th>
                        <th scope="col" className="px-4 py-3 text-right">
                          {i18n.t('accounts.includedPendRet')}
                        </th>
                        <th scope="col" className="px-4 py-3 text-right">
                          {i18n.t('accounts.maxNonce')}
                        </th>
                        <th scope="col" className="px-4 py-3 text-right">
                          {i18n.t('accounts.lastActive')}
                        </th>
                      </tr>
                    </thead>
                    <tbody className="divide-y divide-brand-border/15">
                      {filteredAccounts.map((acct) => (
                        <tr key={acct.sender} className="hover:bg-brand-peach/[0.03]">
                          <td
                            data-field="sender"
                            data-label={i18n.t('accounts.sender')}
                            className="whitespace-nowrap px-4 py-3"
                          >
                            <TraderIdentity
                              className="max-w-full"
                              address={acct.sender}
                              discordUsername={acct.discordUsername}
                              to={`/trading-accounts/${acct.sender}`}
                            />
                          </td>
                          <td
                            data-label={i18n.t('accounts.owner')}
                            className="max-sm:text-right whitespace-nowrap px-4 py-3 font-mono text-xs text-content-secondary"
                          >
                            <span title={acct.ownerAddress}>{shortAddress(acct.ownerAddress)}</span>
                          </td>
                          <td
                            data-label={i18n.t('accounts.lastMode2')}
                            className="whitespace-nowrap px-4 py-3 font-mono text-xs"
                          >
                            <span
                              className={`border px-1.5 py-0.5 text-2xs font-semibold uppercase ${
                                acct.lastMode === 'sponsored'
                                  ? 'border-chart-blue/40 bg-chart-blue/10 text-chart-blue'
                                  : 'border-chart-violet/40 bg-chart-violet/10 text-chart-violet'
                              }`}
                            >
                              {acct.lastMode === 'sponsored'
                                ? i18n.t('accounts.sponsored')
                                : i18n.t('accounts.ethPaid')}
                            </span>
                          </td>
                          <td
                            data-label={i18n.t('accounts.sponsoredEth')}
                            className="whitespace-nowrap px-4 py-3 text-right font-mono text-xs tabular-nums"
                          >
                            <span className="text-chart-blue">{i18n.fmt.number(acct.sponsoredCount)}</span>
                            <span className="text-content-tertiary"> / </span>
                            <span className="text-chart-violet">{i18n.fmt.number(acct.ethCount)}</span>
                          </td>
                          <td
                            data-label={i18n.t('accounts.includedPendRet')}
                            className="max-sm:text-left whitespace-nowrap px-4 py-3 text-right font-mono text-xs tabular-nums text-content-secondary"
                          >
                            <span className="text-content-primary">{i18n.fmt.number(acct.includedCount)}</span>
                            <span className="text-content-tertiary"> / </span>
                            <span className={acct.pendingCount > 0 ? 'text-neutral-info' : ''}>
                              {i18n.fmt.number(acct.pendingCount)}
                            </span>
                            <span className="text-content-tertiary"> / </span>
                            <span>{i18n.fmt.number(acct.retiredCount)}</span>
                          </td>
                          <td
                            data-label={i18n.t('accounts.maxNonce2')}
                            className="whitespace-nowrap px-4 py-3 text-right font-mono text-xs tabular-nums text-content-secondary"
                          >
                            {acct.highestNonce}
                          </td>
                          <td
                            data-label={i18n.t('analytics.lastActive')}
                            className="max-sm:col-span-full max-sm:text-left whitespace-nowrap px-4 py-3 text-right font-mono text-xs tabular-nums text-content-tertiary"
                          >
                            {i18n.fmt.formatUtc(acct.lastActivityAt)}
                          </td>
                        </tr>
                      ))}
                    </tbody>
                  </table>
                </div>
              ) : (
                <EmptyState
                  title={i18n.t('accounts.noMatchingKernelSmartAccounts')}
                  message={i18n.t('accounts.noKernelV4PreparationsOrOperations')}
                />
              )}
            </Panel>
          </section>

          {/* Unified Kernel Operation Journal (Sponsored + ETH-Paid + Cancellations) */}
          <section aria-labelledby="kernel-ops-title" className="space-y-3">
            <div className="flex flex-col justify-between gap-3 lg:flex-row lg:items-end">
              <div>
                <h2 id="kernel-ops-title" className="text-xl font-semibold">
                  {i18n.t('accounts.kernelOperationJournalSponsoredEthPaid')}
                </h2>
                <p className="mt-0.5 text-xs text-content-tertiary">
                  {i18n.t('accounts.unifiedErc4337EntrypointV09')}
                </p>
              </div>

              <div className="flex flex-wrap items-center gap-2">
                <SlidingGroup
                  className="grid grid-cols-2 gap-1 max-xs:w-full xs:flex xs:flex-wrap xs:items-center"
                  role="group"
                  aria-label={i18n.t('accounts.filterOperationMode')}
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
                      className={`cursor-pointer border px-2.5 py-1.5 text-xs font-semibold transition-colors min-h-touch lg:min-h-control ${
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
                  aria-label={i18n.t('accounts.filterOperationStatus')}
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
                  <table className="wallet-activity w-full sm:min-w-3xl text-left text-sm">
                    <caption className="sr-only">
                      {i18n.t('accounts.recentZerodevKernelV4UseroperationsAcross')}
                    </caption>
                    <thead className="border-b border-brand-border/25 text-xs uppercase tracking-label text-content-tertiary">
                      <tr>
                        <th scope="col" className="py-3 pl-4 pr-2.5">
                          {i18n.t('accounts.userop')}
                        </th>
                        <th scope="col" className="px-2.5 py-3">
                          {i18n.t('accounts.smartAccount')}
                        </th>
                        <th scope="col" className="px-2.5 py-3">
                          {i18n.t('accounts.mode')}
                        </th>
                        <th scope="col" className="px-2.5 py-3 text-right">
                          {i18n.t('accounts.nonce')}
                        </th>
                        <th scope="col" className="px-2.5 py-3">
                          {i18n.t('analytics.status')}
                        </th>
                        <th scope="col" className="px-2.5 py-3 text-right">
                          {i18n.t('accounts.gasCost')}
                        </th>
                        <th scope="col" className="px-2.5 py-3">
                          {i18n.t('analytics.tx')}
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
                              <span title={op.userOpHash} className="text-content-primary">
                                {shortAddress(op.userOpHash)}
                              </span>
                            </td>
                            <td
                              data-field="sender"
                              data-label={i18n.t('accounts.smartAccount2')}
                              className="max-sm:text-right whitespace-nowrap px-2.5 py-2.5"
                            >
                              <TraderIdentity
                                className="max-w-full"
                                address={op.sender}
                                to={`/trading-accounts/${op.sender}`}
                                avatarSize="compact"
                              />
                            </td>
                            <td className="whitespace-nowrap px-2.5 py-2.5">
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
                            <td
                              data-label={i18n.t('accounts.nonce')}
                              className="max-sm:order-2 max-sm:text-left whitespace-nowrap px-2.5 py-2.5 text-right tabular-nums text-content-secondary"
                            >
                              {op.nonce}
                            </td>
                            <td className="max-sm:order-1 max-sm:text-right whitespace-nowrap px-2.5 py-2.5">
                              <span
                                className={`inline-block whitespace-nowrap border px-1.5 py-0.5 text-2xs font-semibold uppercase ${badge.className}`}
                              >
                                {badge.label}
                              </span>
                            </td>
                            <td
                              data-label={i18n.t('accounts.gas')}
                              className="max-sm:order-2 whitespace-nowrap px-2.5 py-2.5 text-right tabular-nums text-content-secondary"
                            >
                              {op.actualGasCostWei ? i18n.fmt.formatSponsoredEthWei(op.actualGasCostWei, 5) : '—'}
                            </td>
                            <td
                              data-field="receipt"
                              data-label={i18n.t('analytics.tx')}
                              className="max-sm:order-3 whitespace-nowrap px-2.5 py-2.5"
                            >
                              {op.txHash ? (
                                <TxHashLink
                                  txHash={op.txHash}
                                  state={{
                                    from: '/trading-accounts',
                                  }}
                                />
                              ) : (
                                <span className="text-content-tertiary">—</span>
                              )}
                            </td>
                            <td
                              data-label={i18n.t('accounts.created')}
                              className="max-sm:order-3 whitespace-nowrap py-2.5 pl-2.5 pr-4 text-right tabular-nums text-content-tertiary"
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
                  title={i18n.t('accounts.noMatchingKernelOperations')}
                  message={i18n.t('accounts.switchThePaymentModeOrStatus')}
                />
              )}
            </Panel>
          </section>
        </>
      ) : null}
    </div>
  )
}
