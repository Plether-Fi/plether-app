import { deriveSponsoredBanner, altoFundingPill } from '../i18n/sponsored/presentation'
import { shortHash } from '../i18n/analytics'
import { type Messages, useMessages } from '../i18n/sponsored'
import { useState } from 'react'
import { Link, useSearchParams } from 'react-router-dom'
import {
  InsightsApiError,
  budgetGaugeTone,
  useSponsoredOperations,
  useSponsoredStatus,
  type SponsoredBudgetGauge,
  type SponsoredOpStatusFilter,
  type SponsoredWindowMetrics,
} from '../api'
import { ArbiscanButton, CopyButton } from '../components/ActionButtons'
import { AddressAvatar } from '../components/AddressAvatar'
import { DataFreshnessBanner } from '../components/DataFreshnessBanner'
import { StatusPill, type StatusTone } from '../components/StatusPill'
import { TxHashLink } from '../components/TxHashLink'
import { DashboardHeading, EmptyState, ErrorState, LoadingState, Panel } from '../components/ui'
import { useProtocolContext } from '../hooks/useProtocolContext'
import { arbiscanLinkKey, resolvePerpsChain } from '../utils/chain'
import { shortAddress } from '../utils/format'
import { SlidingGroup } from '../components/SlidingGroup'

function getOpFilterTabs(i18n: Messages): { id: SponsoredOpStatusFilter; label: string }[] {
  return [
    { id: 'all', label: i18n.t('analytics.all') },
    { id: 'succeeded', label: i18n.t('analytics.succeeded') },
    { id: 'reverted', label: i18n.t('analytics.reverted') },
  ]
}

function barFillClass(tone: StatusTone): string {
  if (tone === 'blocked') return 'bg-brand-orange'
  if (tone === 'degraded' || tone === 'stale') return 'bg-brand-yellow'
  if (tone === 'live' || tone === 'ready') return 'bg-positive'
  return 'bg-content-tertiary'
}

function BudgetGaugeBar({
  label,
  gauge,
  subtitle,
}: {
  label: string
  gauge: SponsoredBudgetGauge
  subtitle?: string
}) {
  const i18n = useMessages()
  const tone = budgetGaugeTone(gauge.utilizationBps)
  const pct = gauge.utilizationBps != null ? Math.min(100, gauge.utilizationBps / 100) : 0

  return (
    <div className="space-y-2 border border-brand-border/20 bg-app-bg p-4">
      <div className="flex flex-wrap items-baseline justify-between gap-2">
        <div>
          <p className="text-xs font-semibold text-content-primary">{label}</p>
          {subtitle ? <p className="mt-0.5 text-xs text-content-tertiary">{subtitle}</p> : null}
        </div>
        <div className="text-right font-mono text-xs tabular-nums">
          <span className="font-semibold text-content-primary">
            {i18n.fmt.formatSponsoredEthWei(gauge.usedWei, 4)}
          </span>
          <span className="text-content-tertiary"> / {i18n.fmt.formatSponsoredEthWei(gauge.capWei, 4)}</span>
          <span className="ml-2 text-brand-peach">{i18n.fmt.formatBpsPercent(gauge.utilizationBps)}</span>
        </div>
      </div>
      <div
        className="h-2 w-full overflow-hidden bg-surface-panel"
        role="progressbar"
        aria-label={label}
        aria-valuenow={Math.round(pct)}
        aria-valuemin={0}
        aria-valuemax={100}
      >
        <div
          className={`h-full transition-all ${barFillClass(tone)}`}
          style={{ width: `${String(Math.max(pct > 0 ? 1.5 : 0, pct))}%` }}
        />
      </div>
    </div>
  )
}

function CohortRow({ label, metrics }: { label: string; metrics: SponsoredWindowMetrics }) {
  const i18n = useMessages()
  return (
    <tr className="border-b border-brand-border/15 last:border-0">
      <td className="px-3 py-2.5 font-mono text-xs font-semibold text-content-primary">{label}</td>
      <td className="px-3 py-2.5 font-mono text-xs tabular-nums text-content-primary">
        {i18n.fmt.number(metrics.totalOps)}
      </td>
      <td className="px-3 py-2.5 font-mono text-xs tabular-nums">
        <span className="text-positive">{i18n.fmt.number(metrics.succeededOps)}</span>
        <span className="text-content-tertiary"> / </span>
        <span className={metrics.revertedOps > 0 ? 'text-brand-orange' : 'text-content-tertiary'}>
          {i18n.fmt.number(metrics.revertedOps)}
        </span>
      </td>
      <td className="px-3 py-2.5 font-mono text-xs font-semibold tabular-nums text-content-primary">
        {i18n.fmt.formatBpsPercent(metrics.successRateBps)}
      </td>
      <td className="px-3 py-2.5 font-mono text-xs tabular-nums text-content-secondary">
        {i18n.fmt.formatSponsoredEthWei(metrics.gasSpentWei, 5)}
      </td>
      <td className="px-3 py-2.5 text-right font-mono text-xs tabular-nums text-content-secondary">
        {i18n.fmt.formatBpsPercent(metrics.gasEfficiencyBps)}
      </td>
    </tr>
  )
}

export function SponsoredPage() {
  const i18n = useMessages()
  const ctx = useProtocolContext()
  const [searchParams, setSearchParams] = useSearchParams()
  const rawOpParam = searchParams.get('op')?.trim() ?? ''
  const activeOpHash = /^0x[0-9a-fA-F]{64}$/.test(rawOpParam) ? rawOpParam.toLowerCase() : undefined
  const [opFilter, setOpFilter] = useState<SponsoredOpStatusFilter>('all')

  const statusQuery = useSponsoredStatus()
  const opsQuery = useSponsoredOperations(opFilter, 50, activeOpHash)

  const data = statusQuery.data
  const chain = resolvePerpsChain(data?.network.chainId ?? ctx.chain.chainId)
  const isEndpointMissing =
    statusQuery.isError
    && statusQuery.error instanceof InsightsApiError
    && statusQuery.error.status === 404

  const banner = data
    ? deriveSponsoredBanner(data, i18n)
    : statusQuery.isLoading
      ? {
          tone: 'unknown' as StatusTone,
          label: i18n.t('sponsored.checkingSponsorshipHealth'),
          note: i18n.t('sponsored.readingPaymasterEntrypointDepositAaReconciler'),
        }
      : isEndpointMissing
        ? {
            tone: 'unknown' as StatusTone,
            label: i18n.t('sponsored.awaitingStage5BackendDeploy'),
            note: i18n.t('sponsored.connectedBackendDoesNotServeApi'),
          }
        : {
            tone: 'blocked' as StatusTone,
            label: i18n.t('sponsored.sponsorshipTelemetryUnavailable'),
            note: i18n.t('sponsored.couldNotReadErc4337Paymaster'),
          }

  const gateCard = (() => {
    if (!data)
      return {
        label: undefined,
        tone: 'unknown' as StatusTone,
        detail: i18n.t('sponsored.paymasterIssuanceKillSwitch'),
      }
    if (!data.configured)
      return {
        label: i18n.t('analytics.notConfigured'),
        tone: 'unknown' as StatusTone,
        detail: i18n.t('sponsored.noActiveAaSponsorshipStack'),
      }
    if (data.gate.status === 'issuing') {
      return {
        label: data.gate.rolloutMode === 'canary' ? i18n.t('sponsored.issuingCanary') : i18n.t('sponsored.issuing'),
        tone: 'live' as StatusTone,
        detail: i18n.t('sponsored.rolloutOnChainPaymasterUnpaused', {
          rolloutMode: i18n.code(data.gate.rolloutMode),
        }),
      }
    }
    if (data.gate.status === 'paused') {
      return {
        label: i18n.t('analytics.paused'),
        tone: 'blocked' as StatusTone,
        detail: data.gate.paymasterOnchainPaused
          ? i18n.t('sponsored.paymasterContractPausedOnChain')
          : (data.gate.pausedReason ?? i18n.t('sponsored.issuanceKillSwitchEngaged')),
      }
    }
    if (data.gate.status === 'degraded') {
      return {
        label: i18n.t('analytics.degraded'),
        tone: 'degraded' as StatusTone,
        detail: !data.reconciler.fresh
          ? i18n.t('sponsored.reconcilerLagExceedsSafeWindow')
          : i18n.t('sponsored.bundlerOrControlCheckDegraded'),
      }
    }
    return {
      label: i18n.t('sponsored.disabled'),
      tone: 'unknown' as StatusTone,
      detail: i18n.t('sponsored.sponsorshipFeatureFlagTurnedOff'),
    }
  })()

  const altoBadge = data
    ? altoFundingPill(data.paymaster.altoFundingState, data.paymaster.altoFundingReason, i18n)
    : { tone: 'unknown' as StatusTone, label: i18n.t('analytics.unverified') }

  const funnel = data?.execution.funnel24h
  const funnelTotal = funnel
    ? funnel.reserved + funnel.signed + funnel.submitted + funnel.settled + funnel.expired + funnel.cancelled
    : 0

  const funnelSegments =
    funnel && funnelTotal > 0
      ? [
          { key: 'settled', label: i18n.t('analytics.settled'), count: funnel.settled, color: 'bg-positive' },
          {
            key: 'inflight',
            label: i18n.t('sponsored.inFlight'),
            count: funnel.reserved + funnel.signed + funnel.submitted,
            color: 'bg-brand-peach',
          },
          { key: 'expired', label: i18n.t('analytics.expired'), count: funnel.expired, color: 'bg-brand-yellow' },
          {
            key: 'cancelled',
            label: i18n.t('analytics.cancelled'),
            count: funnel.cancelled,
            color: 'bg-brand-orange',
          },
        ].filter((s) => s.count > 0)
      : []

  const operations = opsQuery.data?.operations ?? []
  const controlEvents = opsQuery.data?.controlEvents ?? []

  return (
    <div className="space-y-6 sm:space-y-8">
      <DataFreshnessBanner
        loading={statusQuery.isLoading}
        networkName={chain.name}
        isTestnet={chain.isTestnet}
        releaseVersion={data?.network.releaseVersion ?? ctx.releaseVersion}
        blockNumber={data?.reconciler.headBlock ?? ctx.blockNumber}
        observedAt={data?.observedAt ?? ctx.observedAt}
        tone={banner.tone}
        statusLabel={banner.label}
        note={banner.note}
      />

      <header className="flex flex-wrap items-end justify-between gap-4">
        <DashboardHeading
          label={i18n.t('sponsored.erc4337GaslessOperations')}
          title={i18n.t('sponsored.sponsoredTransactionsPaymasterHealth')}
        >
          {i18n.t('sponsored.liveMonitoringForEveryDependencyKeeping')}
        </DashboardHeading>

        {data?.configured && data.paymasterAddress && data.entryPointAddress ? (
          <div className="border border-brand-border/30 bg-surface-panel px-4 py-2.5 text-xs">
            <div className="flex flex-wrap items-center justify-between gap-2 xs:gap-4">
              <span className="text-content-tertiary">{i18n.t('sponsored.paymaster')}</span>
              <span className="inline-flex items-center gap-1.5 font-mono whitespace-nowrap text-content-primary">
                <span title={data.paymasterAddress}>{shortAddress(data.paymasterAddress)}</span>
                <CopyButton value={data.paymasterAddress} />
                <ArbiscanButton kind="address" value={data.paymasterAddress} chainId={chain.chainId} />
              </span>
            </div>
            <div className="mt-1.5 flex flex-wrap items-center justify-between gap-2 xs:gap-4">
              <span className="text-content-tertiary">
                {i18n.t('analytics.entrypointV', { entryPointVersion: data.entryPointVersion ?? '0.9' })}
              </span>
              <span className="inline-flex items-center gap-1.5 font-mono whitespace-nowrap text-content-secondary">
                <span title={data.entryPointAddress}>{shortAddress(data.entryPointAddress)}</span>
                <CopyButton value={data.entryPointAddress} />
                {arbiscanLinkKey('address', data.entryPointAddress, chain.chainId) !==
                arbiscanLinkKey('address', data.paymasterAddress, chain.chainId) ? (
                  <ArbiscanButton
                    kind="address"
                    value={data.entryPointAddress}
                    chainId={chain.chainId}
                  />
                ) : null}
              </span>
            </div>
          </div>
        ) : null}
      </header>

      {/* Paymaster ETH Runway Fuel Gauge + Live Health Strip */}
      <Panel className="p-4 sm:p-6">
        {statusQuery.isLoading ? (
          <LoadingState rows={3} />
        ) : !data?.configured ? (
          <div className="flex flex-wrap items-center justify-between gap-2 font-mono text-xs text-content-tertiary">
            <span>
              {i18n.t('sponsored.sponsorshipGate')}
              <strong className="text-content-secondary">
                {gateCard.label ?? i18n.t('analytics.unit.unavailable')}
              </strong>
            </span>
            <span>{gateCard.detail}</span>
          </div>
        ) : (
          <div className="grid gap-5 lg:grid-cols-12 lg:items-center">
            {/* Left: EntryPoint Deposit Fuel Gauge & Runway */}
            <div className="space-y-3 lg:col-span-7 lg:border-r lg:border-brand-border/20 lg:pr-6">
              <div className="flex flex-wrap items-end justify-between gap-4">
                <div>
                  <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
                    {i18n.t('sponsored.paymasterEntrypointDeposit')}
                  </p>
                  <p
                    className={`mt-1 font-mono text-3xl font-bold tracking-tight tabular-nums sm:text-4xl ${
                      data.paymaster.depositHealthy === false
                        ? 'text-brand-orange'
                        : data.paymaster.depositHealthy === true
                          ? 'text-positive'
                          : 'text-content-primary'
                    }`}
                  >
                    {data.paymaster.entryPointDepositWei != null
                      ? i18n.fmt.formatSponsoredEthWei(data.paymaster.entryPointDepositWei, 4)
                      : i18n.t('analytics.unit.unavailable')}
                  </p>
                </div>
                <div className="text-left font-mono sm:text-right">
                  <p className="text-xs text-content-tertiary">{i18n.t('sponsored.estimatedRunway')}</p>
                  <p className="mt-0.5 text-xl font-bold tabular-nums text-content-primary">
                    {i18n.fmt.formatRunwayHours(data.paymaster.estimatedRunwayHours)}
                  </p>
                </div>
              </div>

              {(() => {
                const dep = BigInt(data.paymaster.entryPointDepositWei ?? '0')
                const floor = BigInt(data.paymaster.minDepositWei ?? '0')
                const scale = floor > 0n ? (dep > floor * 10n ? dep : floor * 10n) : dep > 0n ? dep : 1n
                const fillPct = dep > 0n ? Math.min(100, Number((dep * 10000n) / scale) / 100) : 0
                const floorPct = floor > 0n ? Math.min(95, Math.max(4, Number((floor * 10000n) / scale) / 100)) : 0
                return (
                  <div className="space-y-1.5">
                    <div className="relative h-2.5 w-full overflow-hidden border border-brand-border/20 bg-app-bg">
                      <div
                        className={data.paymaster.depositHealthy === false ? 'h-full bg-brand-orange' : 'h-full bg-positive'}
                        style={{ width: `${String(fillPct)}%` }}
                      />
                      {floorPct > 0 ? (
                        <span
                          className="absolute inset-y-0 w-0.5 bg-brand-orange"
                          style={{ left: `${String(floorPct)}%` }}
                          title={i18n.t('sponsored.minimumFloor', {
                            minDepositWei: i18n.fmt.formatSponsoredEthWei(data.paymaster.minDepositWei, 3),
                          })}
                        />
                      ) : null}
                    </div>
                    <div className="flex flex-wrap justify-between gap-2 font-mono text-xs tabular-nums text-content-tertiary">
                      <span>
                        {i18n.t('sponsored.floor', {
                          minDepositWei: i18n.fmt.formatSponsoredEthWei(data.paymaster.minDepositWei, 3),
                        })}
                      </span>
                      <span>
                        {i18n.t('sponsored.period24hBurn', {
                          burn24hWei: i18n.fmt.formatSponsoredEthWei(data.paymaster.burn24hWei, 4),
                        })}
                      </span>
                    </div>
                  </div>
                )
              })()}
            </div>

            {/* Right: 24h UserOp Success + Gate / Alto / Reconciler Strip */}
            <div className="space-y-3 lg:col-span-5">
              <div className="flex flex-wrap items-baseline justify-between gap-2">
                <span className="text-xs text-content-tertiary">{i18n.t('sponsored.period24hUseropSuccess')}</span>
                <span
                  className={`font-mono text-2xl font-bold tabular-nums ${
                    data.execution.window24h.successRateBps != null
                      ? data.execution.window24h.successRateBps >= 9800
                        ? 'text-positive'
                        : data.execution.window24h.successRateBps >= 9000
                          ? 'text-brand-yellow'
                          : 'text-brand-orange'
                      : 'text-content-tertiary'
                  }`}
                >
                  {data.execution.window24h.totalOps > 0
                    ? i18n.fmt.formatBpsPercent(data.execution.window24h.successRateBps)
                    : '—'}
                </span>
              </div>
              <p className="font-mono text-xs tabular-nums text-content-tertiary">
                {data.execution.window24h.totalOps > 0
                  ? i18n.t('sponsored.okRevertedP50', {
                      succeededOps: i18n.fmt.number(data.execution.window24h.succeededOps),
                      revertedOps: i18n.fmt.number(data.execution.window24h.revertedOps),
                      latencyP50Seconds: i18n.fmt.formatDurationSeconds(data.execution.latencyP50Seconds),
                    })
                  : i18n.t('sponsored.noFinalizedSponsoredUseropsInLast')}
              </p>
              <div className="flex flex-wrap items-center gap-2 border-t border-brand-border/15 pt-3 font-mono text-xs">
                <StatusPill
                  tone={gateCard.tone}
                  label={i18n.t('sponsored.gate', { label: gateCard.label ?? i18n.t('analytics.unknown') })}
                />
                <StatusPill
                  tone={data.bundler.reachable && data.bundler.entryPointSupported ? 'live' : 'blocked'}
                  label={data.bundler.reachable ? i18n.t('sponsored.altoOk') : i18n.t('sponsored.altoDown')}
                />
                <StatusPill
                  tone={data.reconciler.fresh ? 'live' : 'degraded'}
                  label={
                    data.reconciler.fresh
                      ? i18n.t('sponsored.reconcilerLag', {
                          lagSeconds: i18n.fmt.formatDurationSeconds(data.reconciler.lagSeconds),
                        })
                      : i18n.t('sponsored.stale', {
                          lagSeconds: i18n.fmt.formatDurationSeconds(data.reconciler.lagSeconds),
                        })
                  }
                />
              </div>
            </div>
          </div>
        )}
      </Panel>

      {statusQuery.isLoading ? (
        <Panel>
          <LoadingState rows={6} />
        </Panel>
      ) : isEndpointMissing ? (
        <Panel className="p-6">
          <h2 className="text-xl font-semibold">{i18n.t('sponsored.stage5BackendDeploymentPending')}</h2>
          <p className="mt-2 max-w-2xl text-sm leading-6 text-content-secondary">
            {i18n.rich('sponsored.connectedBackendDoesNotServeYet', {
              code: <code className="font-mono text-xs">{'/api/insights/v1/sponsored/status'}</code>,
              name: chain.name,
            })}
          </p>
          <div className="mt-4 flex flex-wrap items-center gap-4 text-sm font-semibold">
            <button
              type="button"
              onClick={() => { void statusQuery.refetch() }}
              className="min-h-touch lg:min-h-control border border-brand-border/40 px-4 py-1.5 text-content-primary hover:border-brand-peach hover:text-brand-peach"
            >
              {i18n.t('analytics.recheckEndpoint')}
            </button>
            <Link to="/" className="action-target text-brand-peach hover:underline">
              {i18n.t('analytics.backToOverview')}
            </Link>
          </div>
        </Panel>
      ) : statusQuery.isError || !data ? (
        <ErrorState
          title={i18n.t('sponsored.sponsoredTelemetryUnavailable')}
          message={i18n.error(statusQuery.error, i18n.t('sponsored.couldNotFetchErc4337Sponsorship'))}
          onRetry={() => {
            void statusQuery.refetch()
          }}
        />
      ) : !data.configured ? (
        <Panel className="p-6">
          <h2 className="text-xl font-semibold">{i18n.t('sponsored.sponsorshipBackendNotConfigured')}</h2>
          <p className="mt-2 max-w-2xl text-sm leading-6 text-content-secondary">
            {i18n.t('sponsored.thisBackendDeploymentDoesNotCurrently')}
          </p>
          <Link to="/protocol" className="mt-4 inline-block text-sm font-semibold text-brand-peach hover:underline">
            {i18n.t('sponsored.inspectVerifiedProtocolContracts')}
          </Link>
        </Panel>
      ) : (
        <>
          <section aria-labelledby="paymaster-budgets-title" className="grid gap-4 lg:grid-cols-2">
            <Panel className="flex flex-col justify-between p-5 sm:p-6">
              <div>
                <div className="flex items-start justify-between gap-3 max-xs:flex-col max-xs:gap-2 [&>span]:shrink-0">
                  <div>
                    <h2 id="paymaster-budgets-title" className="text-base font-semibold">
                      {i18n.t('sponsored.paymasterDepositEthRunway')}
                    </h2>
                    <p className="mt-0.5 text-xs text-content-tertiary">
                      {i18n.t('sponsored.onChainEntrypointBalanceVsSafety')}
                    </p>
                  </div>
                  <StatusPill
                    tone={
                      data.paymaster.depositHealthy === true
                        ? 'live'
                        : data.paymaster.depositHealthy === false
                          ? 'blocked'
                          : 'unknown'
                    }
                    label={
                      data.paymaster.depositHealthy === true
                        ? i18n.t('analytics.funded')
                        : data.paymaster.depositHealthy === false
                          ? i18n.t('sponsored.lowDeposit')
                          : i18n.t('analytics.unchecked')
                    }
                  />
                </div>

                <dl className="mt-4 divide-y divide-brand-border/15 text-xs">
                  <div className="flex items-center justify-between gap-4 py-2.5">
                    <dt className="text-content-secondary">{i18n.t('sponsored.freeHeadroomDepositReserved')}</dt>
                    <dd className="font-mono font-semibold tabular-nums text-content-primary">
                      {i18n.fmt.formatSponsoredEthWei(data.paymaster.freeHeadroomWei, 5)}
                    </dd>
                  </div>
                  <div className="flex items-center justify-between gap-4 py-2.5">
                    <dt className="text-content-secondary">{i18n.t('sponsored.reconcilerBlocksBehind')}</dt>
                    <dd className="font-mono tabular-nums text-content-primary">
                      {data.reconciler.blocksBehind != null
                        ? i18n.t('sponsored.blocks', {
                            blocksBehind: data.reconciler.blocksBehind,
                          })
                        : '—'}
                    </dd>
                  </div>
                  <div className="flex items-center justify-between gap-4 py-2.5">
                    <dt className="text-content-secondary">{i18n.t('sponsored.rolloutGatePolicy')}</dt>
                    <dd className="font-mono text-content-secondary">{gateCard.detail}</dd>
                  </div>
                  <div className="flex items-center justify-between gap-4 py-2.5">
                    <dt className="text-content-secondary">{i18n.t('sponsored.altoExecutorEthFunding')}</dt>
                    <dd>
                      <StatusPill tone={altoBadge.tone} label={altoBadge.label} />
                    </dd>
                  </div>
                </dl>
              </div>
            </Panel>

            <Panel className="p-5 sm:p-6">
              <div className="flex items-start justify-between gap-3 max-xs:flex-col max-xs:gap-2 [&>span]:shrink-0">
                <div>
                  <h2 className="text-base font-semibold">{i18n.t('sponsored.globalBudgetUtilization')}</h2>
                  <p className="mt-0.5 text-xs text-content-tertiary">
                    {i18n.t('sponsored.hardCapsPreventingRunawayGasDrain')}
                  </p>
                </div>
                {data.execution.activeUnfinalizedCount > 0 ? (
                  <StatusPill
                    tone={
                      !data.reconciler.fresh
                      || (data.execution.oldestUnfinalizedAgeSeconds ?? 0)
                        > Math.max(900, (data.reconciler.maxSafeLagSeconds ?? 600) + 300)
                        ? 'degraded'
                        : 'unknown'
                    }
                    label={i18n.t('sponsored.active', {
                      activeUnfinalizedCount: i18n.fmt.number(data.execution.activeUnfinalizedCount),
                    })}
                  />
                ) : (
                  <StatusPill tone="live" label={i18n.t('sponsored.period0Stuck')} />
                )}
              </div>

              {data.budgets ? (
                <div className="mt-4 space-y-3">
                  <BudgetGaugeBar
                    label={i18n.t('sponsored.globalOutstandingReserved')}
                    gauge={data.budgets.globalOutstanding}
                    subtitle={
                      data.execution.activeUnfinalizedCount > 0
                        ? i18n.t('sponsored.unfinalizedOldest', {
                            activeUnfinalizedCount: i18n.fmt.number(data.execution.activeUnfinalizedCount),
                            oldestUnfinalizedAgeSeconds: i18n.fmt.formatDurationSeconds(
                              data.execution.oldestUnfinalizedAgeSeconds,
                            ),
                          })
                        : i18n.t('sponsored.noActiveUnfinalizedReservations')
                    }
                  />
                  <BudgetGaugeBar label={i18n.t('sponsored.global1hSpend')} gauge={data.budgets.globalHourly} />
                  <BudgetGaugeBar label={i18n.t('sponsored.global24hSpend')} gauge={data.budgets.globalDaily} />

                  <div className="flex flex-wrap items-center justify-between gap-2 pt-1 font-mono text-xs text-content-tertiary">
                    <span>
                      {i18n.t('sponsored.perOpMax', {
                        maxCostPerOpWei: i18n.fmt.formatSponsoredEthWei(data.budgets.maxCostPerOpWei, 4),
                      })}
                    </span>
                    <span>
                      {i18n.t('sponsored.account1hCap', {
                        accountHourlyCapWei: i18n.fmt.formatSponsoredEthWei(data.budgets.accountHourlyCapWei, 4),
                      })}
                    </span>
                  </div>
                </div>
              ) : (
                <EmptyState
                  title={i18n.t('sponsored.budgetLimitsUnavailable')}
                  message={i18n.t('sponsored.noGlobalPaymasterBudgetThresholdsAre')}
                />
              )}
            </Panel>
          </section>

          <section aria-labelledby="pipeline-execution-title" className="grid gap-4 lg:grid-cols-2">
            <Panel className="p-5 sm:p-6">
              <h2 id="pipeline-execution-title" className="text-base font-semibold">
                {i18n.t('sponsored.pipelineLivenessCloseAssistance')}
              </h2>
              <p className="mt-0.5 text-xs text-content-tertiary">
                {i18n.t('sponsored.reconcilerSafeBlockLagAltoEntrypoint')}
              </p>

              <div className="mt-4 space-y-3">
                <div className="border border-brand-border/20 bg-app-bg p-4">
                  <div className="flex items-center justify-between gap-3">
                    <p className="text-xs font-semibold text-content-primary">{i18n.t('sponsored.aaReconciler')}</p>
                    <StatusPill
                      tone={data.reconciler.fresh ? 'live' : 'blocked'}
                      label={data.reconciler.fresh ? i18n.t('analytics.fresh') : i18n.t('analytics.stale')}
                    />
                  </div>
                  <div className="mt-2 grid grid-cols-2 gap-2 font-mono text-xs">
                    <div>
                      <span className="text-content-tertiary">{i18n.t('sponsored.safeBlock')}</span>
                      <span className="text-content-primary">
                        {data.reconciler.safeBlock
                          ? i18n.fmt.number(BigInt(data.reconciler.safeBlock))
                          : i18n.t('analytics.unit.unavailable')}
                      </span>
                    </div>
                    <div>
                      <span className="text-content-tertiary">{i18n.t('sponsored.behindHead')}</span>
                      <span className="text-content-primary">
                        {data.reconciler.blocksBehind != null
                          ? i18n.t('sponsored.blocks', {
                              blocksBehind: data.reconciler.blocksBehind,
                            })
                          : i18n.t('analytics.unit.unavailable')}
                      </span>
                    </div>
                    <div>
                      <span className="text-content-tertiary">{i18n.t('sponsored.heartbeatLag')}</span>
                      <span className="text-content-primary">
                        {i18n.fmt.formatDurationSeconds(data.reconciler.lagSeconds)}
                        {data.reconciler.maxSafeLagSeconds != null
                          ? ` / ${i18n.fmt.formatDurationSeconds(data.reconciler.maxSafeLagSeconds)}`
                          : ''}
                      </span>
                    </div>
                    <div>
                      <span className="text-content-tertiary">{i18n.t('sponsored.lastSuccess')}</span>
                      <span className="text-content-secondary">
                        {data.reconciler.lastSuccessAt
                          ? i18n.fmt.formatUtc(data.reconciler.lastSuccessAt)
                          : i18n.t('analytics.unit.unavailable')}
                      </span>
                    </div>
                  </div>
                </div>

                <div className="border border-brand-border/20 bg-app-bg p-4">
                  <div className="flex items-center justify-between gap-3">
                    <p className="text-xs font-semibold text-content-primary">{i18n.t('sponsored.altoBundler')}</p>
                    <StatusPill
                      tone={
                        data.bundler.reachable && data.bundler.entryPointSupported
                          ? 'live'
                          : data.bundler.reachable
                            ? 'degraded'
                            : 'blocked'
                      }
                      label={
                        data.bundler.reachable && data.bundler.entryPointSupported
                          ? i18n.t('sponsored.entrypointVReady', {
                              entryPointVersion: data.entryPointVersion ?? '0.9',
                            })
                          : data.bundler.reachable
                            ? i18n.t('sponsored.unsupportedEntrypoint')
                            : i18n.t('analytics.unreachable')
                      }
                    />
                  </div>
                  <p className="mt-1.5 text-xs text-content-secondary">
                    {i18n.rich('sponsored.liveProbeAgainstPrivateBundlerRpc', {
                      code: <code className="font-mono text-xs">{'eth_supportedEntryPoints'}</code>,
                    })}
                  </p>
                </div>
              </div>
            </Panel>

            <Panel className="p-5 sm:p-6">
              <div className="flex items-start justify-between gap-3 max-xs:flex-col max-xs:gap-2 [&>span]:shrink-0">
                <div>
                  <h2 className="text-base font-semibold">{i18n.t('sponsored.executionQuality24hFunnel')}</h2>
                  <p className="mt-0.5 text-xs text-content-tertiary">
                    {i18n.t('sponsored.useroperationSuccessRateGasEfficiencyActual')}
                  </p>
                </div>
                <div className="font-mono text-xs xs:text-right">
                  <span className="text-content-tertiary">{i18n.t('sponsored.p50P95')}</span>
                  <span className="font-semibold text-content-primary">
                    {i18n.fmt.formatDurationSeconds(data.execution.latencyP50Seconds)} /{' '}
                    {i18n.fmt.formatDurationSeconds(data.execution.latencyP95Seconds)}
                  </span>
                </div>
              </div>

              <div className="mt-4 overflow-x-auto border border-brand-border/20 bg-app-bg">
                <table className="w-full min-w-md text-right [&_tr>:first-child]:text-left">
                  <caption className="sr-only">{i18n.t('sponsored.sponsoredUseroperationCohorts')}</caption>
                  <thead className="border-b border-brand-border/20 text-xs font-medium text-content-secondary">
                    <tr>
                      <th scope="col" className="px-3 py-2">
                        {i18n.t('analytics.window')}
                      </th>
                      <th scope="col" className="px-3 py-2">
                        {i18n.t('sponsored.ops')}
                      </th>
                      <th scope="col" className="px-3 py-2">
                        {i18n.t('sponsored.okRev')}
                      </th>
                      <th scope="col" className="px-3 py-2">
                        {i18n.t('sponsored.success')}
                      </th>
                      <th scope="col" className="px-3 py-2">
                        {i18n.t('sponsored.gasSpent')}
                      </th>
                      <th scope="col" className="px-3 py-2 text-right">
                        {i18n.t('sponsored.eff')}
                      </th>
                    </tr>
                  </thead>
                  <tbody>
                    <CohortRow label={i18n.t('sponsored.period1h')} metrics={data.execution.window1h} />
                    <CohortRow label={i18n.t('analytics.period24h')} metrics={data.execution.window24h} />
                    <CohortRow label={i18n.t('analytics.7d')} metrics={data.execution.window7d} />
                  </tbody>
                </table>
              </div>

              <div className="@container mt-4 space-y-2.5 border border-brand-border/20 bg-app-bg p-4">
                <div className="flex flex-wrap items-center justify-between gap-x-2 gap-y-1 text-xs">
                  <span className="font-semibold text-content-primary">
                    {i18n.t('sponsored.period24hAuthorizationFunnel')}
                  </span>
                  <span className="font-mono text-content-tertiary">
                    {i18n.t('sponsored.total', { funnelTotal: i18n.fmt.number(funnelTotal) })}
                  </span>
                </div>

                {funnelSegments.length > 0 ? (
                  <div className="flex h-2.5 w-full overflow-hidden bg-surface-panel">
                    {funnelSegments.map((seg) => (
                      <div
                        key={seg.key}
                        className={seg.color}
                        style={{ width: `${String((seg.count / funnelTotal) * 100)}%` }}
                        title={`${seg.label}: ${i18n.fmt.number(seg.count)}`}
                      />
                    ))}
                  </div>
                ) : (
                  <div className="h-2.5 w-full bg-surface-panel" />
                )}

                {funnel ? (
                  <div className="grid grid-cols-2 gap-2 pt-1 font-mono text-xs wrap-anywhere @sm:grid-cols-3 @2xl:grid-cols-6">
                    <div>
                      <span className="block text-content-tertiary">{i18n.t('analytics.settled')}</span>
                      <span className="font-semibold text-positive">{i18n.fmt.number(funnel.settled)}</span>
                    </div>
                    <div>
                      <span className="block text-content-tertiary">{i18n.t('sponsored.reserved')}</span>
                      <span className="text-content-primary">{i18n.fmt.number(funnel.reserved)}</span>
                    </div>
                    <div>
                      <span className="block text-content-tertiary">{i18n.t('sponsored.signed')}</span>
                      <span className="text-content-primary">{i18n.fmt.number(funnel.signed)}</span>
                    </div>
                    <div>
                      <span className="block text-content-tertiary">{i18n.t('sponsored.submitted')}</span>
                      <span className="text-content-primary">{i18n.fmt.number(funnel.submitted)}</span>
                    </div>
                    <div>
                      <span className="block text-content-tertiary">{i18n.t('analytics.expired')}</span>
                      <span className={funnel.expired > 0 ? 'text-brand-yellow' : 'text-content-tertiary'}>
                        {i18n.fmt.number(funnel.expired)}
                      </span>
                    </div>
                    <div>
                      <span className="block text-content-tertiary">{i18n.t('analytics.cancelled')}</span>
                      <span className={funnel.cancelled > 0 ? 'text-brand-orange' : 'text-content-tertiary'}>
                        {i18n.fmt.number(funnel.cancelled)}
                      </span>
                    </div>
                  </div>
                ) : null}
              </div>
            </Panel>
          </section>

          <section id="operations" aria-labelledby="sponsored-ops-title" className="space-y-3 scroll-mt-24">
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
                  className="min-h-touch lg:min-h-control border border-brand-border/40 bg-surface-panel px-2.5 py-1 font-semibold text-content-secondary hover:border-brand-peach/60 hover:text-content-primary"
                >
                  {i18n.t('analytics.clearFilter')}
                </button>
              </div>
            ) : null}
            <div className="flex flex-wrap items-end justify-between gap-3">
              <div>
                <h2 id="sponsored-ops-title" className="text-xl font-semibold">
                  {i18n.t('sponsored.recentSponsoredUseroperations')}
                </h2>
                <p className="mt-1 text-xs text-content-tertiary">
                  {i18n.t('sponsored.finalizedOnChainUseroperationsSettledBy')}
                </p>
              </div>
              <SlidingGroup
                className="flex flex-wrap gap-1.5"
                role="tablist"
                aria-label={i18n.t('sponsored.useroperationStatusFilter')}
              >
                {getOpFilterTabs(i18n).map((tab) => {
                  const active = opFilter === tab.id
                  return (
                    <button
                      key={tab.id}
                      type="button"
                      role="tab"
                      aria-selected={active}
                      onClick={() => { setOpFilter(tab.id) }}
                      className={`min-h-touch lg:min-h-control border px-3 py-1.5 text-xs font-semibold transition-colors ${
                        active
                          ? 'border-transparent text-brand-peach'
                          : 'border-brand-border/30 text-content-secondary hover:border-brand-peach/50 hover:text-content-primary'
                      }`}
                    >
                      {tab.label}
                    </button>
                  )
                })}
              </SlidingGroup>
            </div>

            <Panel>
              {opsQuery.isLoading ? (
                <LoadingState rows={4} />
              ) : operations.length > 0 ? (
                <div className="overflow-x-auto">
                  <table className="w-full min-w-2xl text-left text-sm">
                    <caption className="sr-only">{i18n.t('sponsored.finalizedSponsoredUseroperations')}</caption>
                    <thead className="border-b border-brand-border/25 bg-app-bg/40 text-xs font-medium text-content-secondary">
                      <tr>
                        <th scope="col" className="px-4 py-3">
                          {i18n.t('analytics.timeUtc')}
                        </th>
                        <th scope="col" className="px-4 py-3">
                          {i18n.t('analytics.tx')}
                        </th>
                        <th scope="col" className="px-4 py-3">
                          {i18n.t('analytics.tradingAccount')}
                        </th>
                        <th scope="col" className="px-4 py-3">
                          {i18n.t('analytics.outcome')}
                        </th>
                        <th scope="col" className="px-4 py-3 text-right">
                          {i18n.t('sponsored.gasCostMax')}
                        </th>
                        <th scope="col" className="px-4 py-3 text-right">
                          {i18n.t('analytics.latency')}
                        </th>
                      </tr>
                    </thead>
                    <tbody>
                      {operations.map((op) => (
                        <tr
                          key={op.userOpHash}
                          className="border-b border-brand-border/15 transition-colors last:border-0 hover:bg-app-bg/35"
                        >
                          <td className="whitespace-nowrap px-4 py-3 font-mono text-xs text-content-secondary">
                            {i18n.fmt.formatUtc(op.occurredAt)}
                          </td>
                          <td className="whitespace-nowrap px-4 py-3 font-mono text-xs">
                            {op.txHash ? (
                              <TxHashLink txHash={op.txHash} state={{ from: '/sponsored' }} />
                            ) : (
                              <span className="text-content-primary" title={op.userOpHash}>
                                {shortHash(op.userOpHash, i18n)}
                              </span>
                            )}
                          </td>
                          <td className="whitespace-nowrap px-4 py-3">
                            <Link
                              to={`/wallets/${op.sender}`}
                              className="inline-flex items-center gap-2 font-mono text-xs text-brand-peach hover:underline"
                            >
                              <AddressAvatar address={op.sender} size="compact" />
                              <span>{shortAddress(op.sender)}</span>
                            </Link>
                          </td>
                          <td className="whitespace-nowrap px-4 py-3">
                            <StatusPill
                              tone={op.success ? 'live' : 'blocked'}
                              label={op.success ? i18n.t('analytics.succeeded') : i18n.t('analytics.reverted')}
                            />
                          </td>
                          <td className="whitespace-nowrap px-4 py-3 text-right font-mono text-xs tabular-nums">
                            <div className="font-semibold text-content-primary">
                              {i18n.fmt.formatSponsoredEthWei(op.actualGasCostWei, 6)}
                            </div>
                            <div className="text-xs text-content-tertiary">
                              {i18n.t('sponsored.maxMaxcostweiState', {
                                maxCostWei: i18n.fmt.formatSponsoredEthWei(op.maxCostWei, 5),
                                state:
                                  op.efficiencyBps != null
                                    ? ` · ${i18n.fmt.formatBpsPercent(op.efficiencyBps)}`
                                    : '',
                              })}
                            </div>
                          </td>
                          <td className="whitespace-nowrap px-4 py-3 text-right font-mono text-xs tabular-nums text-content-secondary">
                            {op.latencySeconds != null ? i18n.fmt.formatDurationSeconds(op.latencySeconds) : '—'}
                          </td>
                        </tr>
                      ))}
                    </tbody>
                  </table>
                </div>
              ) : (
                <EmptyState
                  title={
                    activeOpHash
                      ? i18n.t('sponsored.sponsoredUseroperationNotSettledYet')
                      : i18n.t('sponsored.noSponsoredUseroperationsFound')
                  }
                  message={
                    activeOpHash
                      ? i18n.t('sponsored.useroperationHasNotBeenFinalizedIn', {
                          activeOpHash: shortHash(activeOpHash, i18n),
                        })
                      : opFilter === 'all'
                        ? i18n.t('sponsored.finalizedSponsoredTransactionsWillAppearHere')
                        : i18n.t('sponsored.noSponsoredUseroperationsRecordedInThe', { opFilter })
                  }
                />
              )}
            </Panel>
          </section>

          {controlEvents.length > 0 ? (
            <section aria-labelledby="control-events-title" className="space-y-3">
              <div>
                <h2 id="control-events-title" className="text-xl font-semibold">
                  {i18n.t('sponsored.sponsorshipControlAuditTrail')}
                </h2>
                <p className="mt-1 text-xs text-content-tertiary">
                  {i18n.t('sponsored.sanitizedPauseAndResumeStateTransitions')}
                </p>
              </div>
              <Panel className="divide-y divide-brand-border/15">
                {controlEvents.map((ev) => (
                  <div
                    key={ev.id}
                    className="flex flex-wrap items-center justify-between gap-3 px-4 py-3 text-xs"
                  >
                    <div className="flex flex-wrap items-center gap-2.5">
                      <StatusPill
                        tone={ev.action === 'resume' ? 'live' : 'blocked'}
                        label={ev.action === 'resume' ? i18n.t('sponsored.resumed') : i18n.t('analytics.paused')}
                      />
                      <bdi lang="en" className="text-content-primary wrap-anywhere">{ev.reason}</bdi>
                    </div>
                    <span className="font-mono text-content-tertiary">{i18n.fmt.formatUtc(ev.createdAt)}</span>
                  </div>
                ))}
              </Panel>
            </section>
          ) : null}
        </>
      )}
    </div>
  )
}
