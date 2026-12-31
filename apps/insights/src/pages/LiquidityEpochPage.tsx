import { AnalyticsPage } from '../components/AnalyticsPage'
import { MaskCard } from '../components/MaskCard'
import { type Messages, useMessages } from '../i18n/liquidity'
import { Link, useParams } from 'react-router-dom'
import {
  InsightsApiError,
  useLiquidityEpoch,
  type EpochTrancheSnapshot,
  type LpSettlementObservation,
} from '../api'
import { ArbiscanButton, CopyButton } from '../components/ActionButtons'
import { DataFreshnessBanner } from '../components/DataFreshnessBanner'
import { PageBreadcrumbBar } from '../components/PageBreadcrumbBar'
import { ResidualAccuracyMeter } from '../components/LiquidityVisuals'
import { StatusPill, type StatusTone } from '../components/StatusPill'
import { TxHashLink } from '../components/TxHashLink'
import { EmptyState, ErrorState, LoadingState, Panel } from '../components/ui'
import { useProtocolContext } from '../hooks/useProtocolContext'
import { resolvePerpsChain } from '../utils/chain'
import { shortAddress } from '../utils/format'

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
      return i18n.t('liquidity.unobserved')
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

function txStatusLabel(i18n: Messages, status: string): string {
  switch (status) {
    case 'confirmed_success':
      return i18n.t('liquidity.confirmed')
    case 'confirmed_revert':
      return i18n.t('analytics.reverted')
    case 'manual_review':
      return i18n.t('liquidity.manualReview')
    default:
      return status.replaceAll('_', ' ')
  }
}

function formatDeltaBps(i18n: Messages, bps: number | null): string | null {
  if (bps == null) return null
  const sign = bps > 0 ? '+' : ''
  return i18n.t('liquidity.signBps1h', { sign, bps: i18n.fmt.percent(bps / 100, 2) })
}

function TrancheSnapshotCard({
  title,
  subtitle,
  tranche,
  assetSymbol,
}: {
  title: string
  subtitle: string
  tranche: EpochTrancheSnapshot
  assetSymbol: string
}) {
  const i18n = useMessages()
  const delta = formatDeltaBps(i18n, tranche.sharePriceDeltaBps)
  const deltaTone =
    tranche.sharePriceDeltaBps != null && tranche.sharePriceDeltaBps > 0
      ? 'text-positive'
      : tranche.sharePriceDeltaBps != null && tranche.sharePriceDeltaBps < 0
        ? 'text-brand-orange'
        : 'text-content-tertiary'

  return (
    <Panel className="space-y-4 p-5">
      <div className="flex items-baseline justify-between gap-2">
        <div>
          <p className="font-mono text-xs uppercase tracking-kicker text-brand-detail">
            {subtitle}
          </p>
          <h3 className="mt-1 text-base font-semibold">{title}</h3>
        </div>
        {delta ? <span className={`font-mono text-xs font-semibold ${deltaTone}`}>{delta}</span> : null}
      </div>

      <dl className="grid grid-cols-2 gap-3 border-t border-brand-border/20 pt-3 text-xs">
        <div>
          <dt className="text-content-tertiary">{i18n.t('liquidity.sharePrice')}</dt>
          <dd className="mt-1 font-mono text-sm font-semibold tabular-nums text-content-primary">
            {i18n.fmt.formatSharePriceWad(tranche.sharePriceWad, assetSymbol)}
          </dd>
        </div>
        <div>
          <dt className="text-content-tertiary">{i18n.t('liquidity.totalAssets')}</dt>
          <dd className="mt-1 font-mono text-sm font-semibold tabular-nums text-content-primary">
            {i18n.fmt.formatCompactAssets(tranche.totalAssets)}
          </dd>
        </div>
        <div>
          <dt className="text-content-tertiary">{i18n.t('liquidity.lockedAssets')}</dt>
          <dd className="mt-1 font-mono text-sm tabular-nums text-content-secondary">
            {tranche.lockedAssets != null ? i18n.fmt.formatCompactAssets(tranche.lockedAssets) : '—'}
          </dd>
        </div>
        <div>
          <dt className="text-content-tertiary">{i18n.t('liquidity.totalShares')}</dt>
          <dd className="mt-1 font-mono text-sm tabular-nums text-content-secondary">
            {i18n.fmt.formatCompactAssets(tranche.totalSupply, '')}
          </dd>
        </div>
      </dl>
    </Panel>
  )
}

export function LiquidityEpochPage() {
  const { epoch } = useParams()
  const validEpoch = epoch != null && /^\d+$/.test(epoch)
  const {
    chain: fallbackChain,
    releaseVersion: fallbackRelease,
    blockNumber: fallbackBlock,
    observedAt: fallbackObserved,
  } = useProtocolContext()

  const epochQuery = useLiquidityEpoch(epoch)
  const data = epochQuery.data
  const i18n = useMessages(data?.network.settlementAssetSymbol)

  const chainId = data?.network.chainId ?? fallbackChain.chainId
  const chain = resolvePerpsChain(chainId)
  const releaseVersion = data?.network.releaseVersion ?? fallbackRelease
  const assetSymbol = data?.network.settlementAssetSymbol ?? chain.defaultAssetSymbol
  const latestObs = data?.latestObservation ?? null
  const primaryTx = data?.settlements[0] ?? null

  const refBlock =
    latestObs?.observedBlock ?? primaryTx?.receiptBlock ?? data?.vaultSnapshot?.blockNumber ?? fallbackBlock

  const isNotFound = epochQuery.error instanceof InsightsApiError && epochQuery.error.status === 404

  const bannerTone: StatusTone =
    !validEpoch || isNotFound
      ? 'unknown'
      : epochQuery.isError
        ? 'blocked'
        : primaryTx
          ? txStatusTone(primaryTx.status)
          : latestObs
            ? readinessTone(latestObs.readiness)
            : data?.vaultSnapshot
              ? 'live'
              : 'unknown'

  const bannerLabel = !validEpoch
    ? i18n.t('liquidity.invalidEpochIdentifier')
    : isNotFound
      ? i18n.t('liquidity.epochNotFoundOrBackendPending', { epoch })
      : epochQuery.isError
        ? i18n.t('liquidity.epochTelemetryUnavailable')
        : primaryTx
          ? i18n.t('liquidity.epochEpochStatus', {
              epoch: String(data?.epoch ?? epoch),
              status: i18n.code(primaryTx.status),
            })
          : latestObs
            ? i18n.t('liquidity.epochEpochReadinesslabel', {
                epoch: String(data?.epoch ?? epoch),
                readinessLabel: readinessLabel(i18n, latestObs.readiness),
              })
            : data
              ? i18n.t('liquidity.epochSnapshotRecorded', { epoch: String(data.epoch) })
              : i18n.t('liquidity.loadingEpoch', { epoch })

  return (
    <AnalyticsPage assetSymbol={i18n.assetSymbol} className="space-y-6 sm:space-y-8">
      <PageBreadcrumbBar
        items={[
          { label: i18n.t('analytics.liquidity'), to: '/liquidity' },
          { label: i18n.t('liquidity.lpOps'), to: '/liquidity' },
          { label: i18n.t('liquidity.epochState', { state: data ? i18n.fmt.number(data.epoch) : (epoch ?? '') }) },
        ]}
        rightSlot={
          data ? (
            <div className="flex items-center gap-1.5 font-mono text-xs">
              {data.previousEpoch != null ? (
                <Link
                  to={`/liquidity/epochs/${String(data.previousEpoch)}`}
                  className="action-target border border-brand-border/35 bg-surface-panel px-2.5 py-1 text-content-secondary transition-colors hover:border-brand-peach hover:text-content-primary"
                >
                  ← #{i18n.fmt.number(data.previousEpoch)}
                </Link>
              ) : null}
              {data.nextEpoch != null ? (
                <Link
                  to={`/liquidity/epochs/${String(data.nextEpoch)}`}
                  className="action-target border border-brand-border/35 bg-surface-panel px-2.5 py-1 text-content-secondary transition-colors hover:border-brand-peach hover:text-content-primary"
                >
                  #{i18n.fmt.number(data.nextEpoch)} →
                </Link>
              ) : null}
            </div>
          ) : undefined
        }
      />

      <DataFreshnessBanner
        loading={epochQuery.isLoading}
        networkName={chain.name}
        isTestnet={chain.isTestnet}
        releaseVersion={releaseVersion}
        blockNumber={refBlock}
        observedAt={latestObs?.observedAt ?? data?.vaultSnapshot?.blockUtc ?? fallbackObserved}
        tone={bannerTone}
        statusLabel={bannerLabel}
        note={
          data
            ? i18n.t('liquidity.hourBoundary', { epochUtc: i18n.fmt.formatUtc(data.epochUtc) })
            : i18n.t('liquidity.lpEpochForensicDetail')
        }
      />

      <header className="flex flex-col gap-3 sm:flex-row sm:items-end sm:justify-between">
        <div className="space-y-2">
          <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
            {i18n.t('liquidity.lpSettlementEpoch')}
          </p>
          <h1 className="font-mono text-3xl font-semibold tracking-tight sm:text-4xl">
            {i18n.t('liquidity.epochState', {
              state: validEpoch ? i18n.fmt.number(BigInt(epoch)) : (epoch ?? '—'),
            })}
          </h1>
          <p className="text-sm text-content-secondary">
            {data
              ? i18n.t('liquidity.hourlySettlementWindowAnchoredAtMonitor', {
                  epochUtc: i18n.fmt.formatUtc(data.epochUtc),
                  monitorAddress: shortAddress(data.monitorAddress),
                })
              : i18n.t('liquidity.hourlyLpEpochSettlementAttemptsVault')}
          </p>
        </div>

        {data ? (
          <div className="flex flex-wrap items-center gap-2">
            {primaryTx ? (
              <StatusPill tone={txStatusTone(primaryTx.status)} label={i18n.code(primaryTx.status)} />
            ) : null}
            {latestObs ? (
              <StatusPill
                tone={readinessTone(latestObs.readiness)}
                label={readinessLabel(i18n, latestObs.readiness)}
              />
            ) : null}
          </div>
        ) : null}
      </header>

      {!validEpoch ? (
        <Panel>
          <EmptyState
            title={i18n.t('liquidity.invalidLpEpochNumber')}
            message={i18n.t('liquidity.epochIdentifiersMustBeNonNegative')}
          />
        </Panel>
      ) : epochQuery.isLoading ? (
        <Panel>
          <LoadingState rows={5} />
        </Panel>
      ) : isNotFound ? (
        <Panel className="p-6">
          <h2 className="text-xl font-semibold">{i18n.t('liquidity.noTelemetryFoundForEpoch', { epoch })}</h2>
          <p className="mt-2 text-sm leading-6 text-content-secondary">
            {i18n.rich('liquidity.eitherEpochHasNoIndexedSettlement', {
              epoch,
              code: (
                <code className="wrap-anywhere font-mono text-xs text-content-primary">
                  {'/api/insights/v1/liquidity/epochs/:epoch'}
                </code>
              ),
            })}
          </p>
          <Link
            to="/liquidity"
            className="mt-4 inline-block text-sm font-semibold text-brand-peach hover:underline"
          >
            {i18n.t('liquidity.returnToRecentSettledEpochs')}
          </Link>
        </Panel>
      ) : epochQuery.isError ? (
        <ErrorState
          title={i18n.t('liquidity.unableToLoadEpochDetails')}
          message={i18n.error(epochQuery.error)}
          onRetry={() => void epochQuery.refetch()}
        />
      ) : data ? (
        <>
          {/* Unified Epoch Settlement & Tranche Flows Hero */}
          <section aria-labelledby="epoch-summary-title">
            <h2 id="epoch-summary-title" className="sr-only">
              {i18n.t('liquidity.epochSummaryMetrics')}
            </h2>
            <Panel className="overflow-hidden">
              <div className="flex flex-wrap items-end justify-between gap-4 p-4 sm:p-6">
                <div>
                  <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
                    {i18n.t('liquidity.settlementStatus')}
                  </p>
                  <p
                    className={`mt-1 font-mono text-3xl font-bold tracking-tight sm:text-4xl ${
                      primaryTx?.status === 'confirmed_success'
                        ? 'text-positive'
                        : 'text-content-primary'
                    }`}
                  >
                    {primaryTx
                      ? txStatusLabel(i18n, primaryTx.status)
                      : latestObs
                        ? readinessLabel(i18n, latestObs.readiness)
                        : i18n.t('liquidity.noTx')}
                  </p>
                  <p className="mt-1 font-mono text-xs text-content-tertiary">
                    {primaryTx?.confirmationLatencySeconds != null
                      ? i18n.t('liquidity.confirmedInS', {
                          confirmationLatencySeconds: i18n.fmt.number(primaryTx.confirmationLatencySeconds),
                          executionPathLabels: getExecutionPathLabels(i18n)[primaryTx.executionPath],
                        })
                      : latestObs
                        ? i18n.t('liquidity.pathExecutionpathlabels', {
                            executionPathLabels: getExecutionPathLabels(i18n)[latestObs.executionPath],
                          })
                        : i18n.t('liquidity.noSettlementTransactionRecorded')}
                  </p>
                </div>

                <div className="text-left font-mono sm:text-right">
                  <p className="text-xs text-content-tertiary">{i18n.t('liquidity.vaultMarkFreshness')}</p>
                  <p
                    className={`mt-1 text-xl font-bold ${
                      data.vaultSnapshot?.markFresh === true
                        ? 'text-positive'
                        : data.vaultSnapshot?.markFresh === false
                          ? 'text-brand-yellow'
                          : 'text-content-primary'
                    }`}
                  >
                    {data.vaultSnapshot
                      ? data.vaultSnapshot.markFresh === true
                        ? i18n.t('analytics.fresh')
                        : data.vaultSnapshot.markFresh === false
                          ? i18n.t('analytics.stale')
                          : i18n.t('liquidity.recorded')
                      : i18n.t('analytics.unit.unavailable')}
                  </p>
                  <p className="mt-0.5 text-xs text-content-tertiary">
                    {data.vaultSnapshot
                      ? i18n.t('liquidity.hourlyBoundaryMarkVerified')
                      : i18n.t('liquidity.noHourlyVaultSnapshotAtBoundary')}
                  </p>
                </div>
              </div>

              <dl className="grid grid-cols-1 divide-y divide-brand-border/15 border-t border-brand-border/20 bg-app-bg/35 sm:grid-cols-2 sm:divide-x sm:divide-y-0">
                <div className="px-4 py-3 sm:px-6">
                  <dt className="text-xs text-content-tertiary">{i18n.t('liquidity.seniorFlowsDepositRedeem')}</dt>
                  <dd className="mt-1 font-mono text-xl font-bold tabular-nums text-content-primary">
                    {primaryTx
                      ? `${i18n.fmt.formatCompactAssets(primaryTx.seniorDepositAssets, '')} / ${i18n.fmt.formatCompactAssets(primaryTx.seniorRedeemAssets)}`
                      : i18n.t('analytics.unit.unavailable')}
                  </dd>
                  <dd className="mt-0.5 font-mono text-xs text-content-tertiary">
                    {primaryTx
                      ? primaryTx.seniorBacklog
                        ? i18n.t('liquidity.seniorBacklogFlagged')
                        : i18n.t('liquidity.noSeniorBacklog')
                      : i18n.t('liquidity.awaitingSettlementReceipt')}
                  </dd>
                </div>
                <div className="px-4 py-3 sm:px-6">
                  <dt className="text-xs text-content-tertiary">{i18n.t('liquidity.juniorFlowsDepositRedeem')}</dt>
                  <dd className="mt-1 font-mono text-xl font-bold tabular-nums text-content-primary">
                    {primaryTx
                      ? `${i18n.fmt.formatCompactAssets(primaryTx.juniorDepositAssets, '')} / ${i18n.fmt.formatCompactAssets(primaryTx.juniorRedeemAssets)}`
                      : i18n.t('analytics.unit.unavailable')}
                  </dd>
                  <dd className="mt-0.5 font-mono text-xs text-content-tertiary">
                    {primaryTx
                      ? primaryTx.juniorBacklog
                        ? i18n.t('liquidity.juniorBacklogFlagged')
                        : i18n.t('liquidity.noJuniorBacklog')
                      : i18n.t('liquidity.awaitingSettlementReceipt')}
                  </dd>
                </div>
              </dl>
            </Panel>
          </section>

          {/* Vault Snapshot */}
          <section aria-labelledby="epoch-vaults-title" className="space-y-3">
            <div className="flex flex-wrap items-baseline justify-between gap-2">
              <h2 id="epoch-vaults-title" className="text-xl font-semibold">
                {i18n.t('liquidity.hourlyVaultStateAtEpochBoundary')}
              </h2>
              {data.vaultSnapshot ? (
                <p className="font-mono text-xs text-content-tertiary">
                  {i18n.t('liquidity.snapshotBlock', {
                    blockNumber: i18n.fmt.number(BigInt(data.vaultSnapshot.blockNumber)),
                    blockUtc: i18n.fmt.formatUtc(data.vaultSnapshot.blockUtc),
                  })}
                </p>
              ) : null}
            </div>
            {data.vaultSnapshot ? (
              <div className="grid gap-4 sm:grid-cols-2">
                <TrancheSnapshotCard
                  title={i18n.t('analytics.seniorVault')}
                  subtitle={i18n.t('liquidity.protectedYieldTranche')}
                  tranche={data.vaultSnapshot.senior}
                  assetSymbol={assetSymbol}
                />
                <TrancheSnapshotCard
                  title={i18n.t('analytics.juniorVault')}
                  subtitle={i18n.t('liquidity.firstLossCounterpartyTranche')}
                  tranche={data.vaultSnapshot.junior}
                  assetSymbol={assetSymbol}
                />
              </div>
            ) : (
              <Panel>
                <EmptyState
                  title={i18n.t('liquidity.noHourlyVaultSnapshotRecordedFor')}
                  message={i18n.t('liquidity.vaultPerformanceSnapshotsAreCapturedAt')}
                />
              </Panel>
            )}
          </section>

          {/* Settlement Attempts Table */}
          <section aria-labelledby="epoch-txs-title" className="space-y-3">
            <h2 id="epoch-txs-title" className="text-xl font-semibold">
              {i18n.t('liquidity.settlementTransactions', { count: data.settlements.length })}
            </h2>
            <Panel>
              {data.settlements.length > 0 ? (
                <div className="overflow-x-auto">
                  <table className="w-full min-w-3xl text-left text-sm">
                    <thead className="border-b border-brand-border/25 bg-app-bg/40 text-xs font-medium text-content-secondary">
                      <tr>
                        <th scope="col" className="px-4 py-3">
                          {i18n.t('analytics.status')}
                        </th>
                        <th scope="col" className="px-4 py-3">
                          {i18n.t('liquidity.path')}
                        </th>
                        <th scope="col" className="px-4 py-3">
                          {i18n.t('liquidity.cutoff')}
                        </th>
                        <th scope="col" className="px-4 py-3 text-right">
                          {i18n.t('analytics.latency')}
                        </th>
                        <th scope="col" className="px-4 py-3 text-right">
                          {i18n.t('liquidity.seniorDepRed2')}
                        </th>
                        <th scope="col" className="px-4 py-3 text-right">
                          {i18n.t('liquidity.juniorDepRed2')}
                        </th>
                        <th scope="col" className="px-4 py-3">
                          {i18n.t('liquidity.flags')}
                        </th>
                        <th scope="col" className="px-4 py-3">
                          {i18n.t('liquidity.receipt')}
                        </th>
                      </tr>
                    </thead>
                    <tbody>
                      {data.settlements.map((row) => {
                        const flags: string[] = []
                        if (row.seniorBacklog) flags.push(i18n.t('analytics.seniorBacklog'))
                        if (row.juniorBacklog) flags.push(i18n.t('analytics.juniorBacklog'))
                        if (row.entriesDeferred) flags.push(i18n.t('analytics.entriesDeferred'))
                        if (row.replacementCount > 0) {
                          flags.push(
                            i18n.t('liquidity.replaced', { replacementCount: i18n.fmt.number(row.replacementCount) }),
                          )
                        }
                        return (
                          <tr
                            key={`${String(row.epoch)}-${row.txHash ?? row.createdAt}`}
                            className="border-b border-brand-border/15 last:border-0"
                          >
                            <td className="px-4 py-3">
                              <StatusPill tone={txStatusTone(row.status)} label={i18n.code(row.status)} />
                            </td>
                            <td className="px-4 py-3 text-xs text-content-secondary">
                              {getExecutionPathLabels(i18n)[row.executionPath]}
                            </td>
                            <td className="px-4 py-3 font-mono text-xs text-content-secondary">
                              {row.cutoffEpoch ? `#${row.cutoffEpoch}` : '—'}
                            </td>
                            <td className="px-4 py-3 text-right font-mono text-xs tabular-nums">
                              {row.confirmationLatencySeconds != null
                                ? i18n.t('analytics.unit.seconds', {
                                    value: i18n.fmt.number(row.confirmationLatencySeconds),
                                  })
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
                  title={i18n.t('liquidity.noSettlementTransactionBroadcastForThis')}
                  message={i18n.t('liquidity.thisEpochMayHaveHadNo')}
                />
              )}
            </Panel>
          </section>

          {/* Decoded Monitor Bitmasks */}
          {latestObs ? (
            <section aria-labelledby="epoch-masks-title" className="space-y-3">
              <div className="flex flex-wrap items-baseline justify-between gap-2">
                <h2 id="epoch-masks-title" className="wrap-anywhere text-xl font-semibold">
                  {i18n.t('liquidity.settlementmonitorlensDiagnostics')}
                </h2>
                <div className="inline-flex items-center gap-1.5 font-mono text-xs text-content-secondary">
                  <span title={data.monitorAddress}>
                    {i18n.t('liquidity.monitor', { monitorAddress: shortAddress(data.monitorAddress) })}
                  </span>
                  <CopyButton value={data.monitorAddress} />
                  <ArbiscanButton kind="address" value={data.monitorAddress} chainId={chainId} />
                </div>
              </div>
              <div className="grid gap-4 sm:grid-cols-2">
                <MaskCard
                  title={i18n.t('liquidity.operationalBlockerMask')}
                  description={i18n.t('liquidity.blocksKeeperSubmissionUntilClearedE')}
                  kind="operationalBlocker"
                  mask={latestObs.masks.operationalBlocker}
                  severity="blocked"
                />
                <MaskCard
                  title={i18n.t('liquidity.warningMask')}
                  description={i18n.t('liquidity.nonBlockingConditionsWorthMonitoringE')}
                  kind="warning"
                  mask={latestObs.masks.warning}
                  severity="warning"
                />
                <MaskCard
                  title={i18n.t('liquidity.dependencyFailureMask')}
                  description={i18n.t('liquidity.upstreamContractOrOracleReadFailures')}
                  kind="dependencyFailure"
                  mask={latestObs.masks.dependencyFailure}
                  severity="blocked"
                />
                <MaskCard
                  title={i18n.t('liquidity.criticalFaultMask')}
                  description={i18n.t('liquidity.invariantOrAccountingFaultsThatImmediately')}
                  kind="criticalFault"
                  mask={latestObs.masks.criticalFault}
                  severity="blocked"
                />
              </div>
            </section>
          ) : null}

          {/* Covering Attribution Report */}
          {data.coveringReport ? (
            <section aria-labelledby="epoch-attribution-title" className="space-y-3">
              <h2 id="epoch-attribution-title" className="text-xl font-semibold">
                {i18n.t('liquidity.coveringJuniorReturnAttributionAudit')}
              </h2>
              <Panel className="flex flex-col gap-4 p-5 sm:flex-row sm:items-center sm:justify-between">
                <div className="space-y-1 text-xs">
                  <p className="font-mono text-sm font-semibold text-content-primary">
                    {i18n.t('liquidity.blocks', {
                      startBlockNumber: i18n.fmt.number(BigInt(data.coveringReport.startBlockNumber)),
                      endBlockNumber: i18n.fmt.number(BigInt(data.coveringReport.endBlockNumber)),
                    })}
                  </p>
                  <p className="font-mono text-content-tertiary">
                    {i18n.t('liquidity.schemaVNetReturnUpdated', {
                      schemaVersion: String(data.coveringReport.schemaVersion),
                      netReturnUsdg: i18n.fmt.formatCompactAssets(data.coveringReport.netReturnUsdg),
                      updatedAt: i18n.fmt.formatUtc(data.coveringReport.updatedAt),
                    })}
                  </p>
                </div>
                <ResidualAccuracyMeter report={data.coveringReport} />
              </Panel>
            </section>
          ) : null}
        </>
      ) : null}
    </AnalyticsPage>
  )
}
