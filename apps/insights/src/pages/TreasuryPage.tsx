import { type Messages, useMessages } from '../i18n/treasury'
import { Link } from 'react-router-dom'
import { InsightsApiError } from '../api'
import { useTreasuryOverview, type TreasuryWindowSummary } from '../api/treasury'
import { AnalyticsPage } from '../components/AnalyticsPage'
import { ArbiscanButton, CopyButton } from '../components/ActionButtons'
import { DataFreshnessBanner } from '../components/DataFreshnessBanner'
import { StatusPill, type StatusTone } from '../components/StatusPill'
import { TreasuryRevenueChart } from '../components/TreasuryRevenueChart'
import { TxHashLink } from '../components/TxHashLink'
import { DashboardHeading, EmptyState, ErrorState, LoadingState, Panel } from '../components/ui'
import { useProtocolContext } from '../hooks/useProtocolContext'
import { arbiscanLinkKey, resolvePerpsChain } from '../utils/chain'
import { shortAddress } from '../utils/format'

function formatBpsRate(i18n: Messages, bps: number | null): string {
  if (bps === null) return i18n.t('analytics.unit.unavailable')
  return i18n.t('treasury.bpsBpsBps2', {
    bps: i18n.fmt.decimal(bps, bps % 1 === 0 ? 0 : 2),
    bps2: i18n.fmt.percent(bps / 100, 2),
  })
}

function movementKindBadge(i18n: Messages, kind: string): { label: string; tone: StatusTone } {
  switch (kind) {
    case 'clearinghouse_withdraw':
      return { label: i18n.t('treasury.clearinghouseWithdraw'), tone: 'info' }
    case 'clearinghouse_deposit':
      return { label: i18n.t('analytics.clearinghouseDeposit'), tone: 'info' }
    case 'usdg_transfer_in':
      return { label: i18n.t('treasury.usdgIn', { assetSymbol: i18n.assetSymbol }), tone: 'info' }
    case 'usdg_transfer_out':
      return { label: i18n.t('treasury.usdgOut', { assetSymbol: i18n.assetSymbol }), tone: 'info' }
    default:
      return { label: kind, tone: 'unknown' }
  }
}

function ProfitLedgerRow({ label, row }: { label: string; row: TreasuryWindowSummary }) {
  const i18n = useMessages()
  const surplusBig = BigInt(row.netUsdgSurplusAssets || '0')
  return (
    <tr className="border-b border-brand-border/15 last:border-0">
      <td className="whitespace-nowrap px-2 py-3 font-mono text-xs font-semibold text-content-primary">{label}</td>
      <td className="whitespace-nowrap px-2 py-3 font-mono text-xs tabular-nums text-content-secondary">
        {i18n.fmt.number(row.executedOrders)}
      </td>
      <td className="whitespace-nowrap px-2 py-3 font-mono text-xs tabular-nums text-content-secondary">
        {i18n.fmt.formatCompactAssets(row.volumeAssets)}
      </td>
      <td className="whitespace-nowrap px-2 py-3 font-mono text-xs font-semibold tabular-nums text-content-primary">
        {i18n.fmt.formatAssets(row.executionFeeAssessedAssets)}
      </td>
      <td className="whitespace-nowrap px-2 py-3 font-mono text-xs tabular-nums text-content-secondary">
        {row.effectiveFeeBps !== null
          ? i18n.t('treasury.effectivefeebpsBps', { effectiveFeeBps: i18n.fmt.decimal(row.effectiveFeeBps, 2) })
          : '—'}
      </td>
      <td className="whitespace-nowrap px-2 py-3 font-mono text-xs tabular-nums text-content-secondary">
        {i18n.fmt.formatAssets(row.closeAssistanceUsdgAssets)}
      </td>
      <td
        className={`whitespace-nowrap px-2 py-3 font-mono text-xs font-semibold tabular-nums ${
          surplusBig > 0n
            ? 'text-positive'
            : surplusBig < 0n
              ? 'text-brand-orange'
              : 'text-content-secondary'
        }`}
      >
        {i18n.fmt.formatAssets(row.netUsdgSurplusAssets)}
      </td>
      <td className="whitespace-nowrap px-2 py-3 text-right font-mono text-xs tabular-nums text-content-secondary">
        {i18n.fmt.formatSponsoredEthWei(row.sponsoredGasSpentWei, 5)}
      </td>
    </tr>
  )
}

function HoldingRow({
  label,
  value,
  sublabel,
  pct,
}: {
  label: string
  value: string
  sublabel?: string
  pct?: number | null
}) {
  return (
    <div className="space-y-1.5 border border-brand-border/20 bg-app-bg p-3">
      <div className="flex flex-wrap items-baseline justify-between gap-2">
        <span className="text-xs font-medium text-content-primary">{label}</span>
        <span className="font-mono text-xs font-semibold tabular-nums text-content-primary">
          {value}
        </span>
      </div>
      {pct != null ? (
        <div className="h-1.5 w-full overflow-hidden bg-surface-panel">
          <div
            className="h-full bg-chart-accent transition-all"
            style={{ width: `${String(Math.min(100, Math.max(pct > 0 ? 1.5 : 0, pct)))}%` }}
          />
        </div>
      ) : null}
      {sublabel ? (
        <p className="font-mono text-xs text-content-tertiary">{sublabel}</p>
      ) : null}
    </div>
  )
}

function sharePct(partRaw: string | null, totalRaw: string | null): number | null {
  if (!partRaw || !totalRaw) return null
  const part = Number(partRaw)
  const total = Number(totalRaw)
  if (!Number.isFinite(part) || !Number.isFinite(total) || total <= 0) return null
  return (part / total) * 100
}

export function TreasuryPage() {
  const ctx = useProtocolContext()
  const query = useTreasuryOverview()
  const data = query.data
  const i18n = useMessages(data?.network.settlementAssetSymbol)
  const chain = resolvePerpsChain(data?.network.chainId ?? ctx.chain.chainId)

  const isEndpointMissing =
    query.isError
    && query.error instanceof InsightsApiError
    && query.error.status === 404

  const banner: { tone: StatusTone; label: string; note: string } = data
    ? data.rpcAvailable
      ? {
          tone: 'live',
          label: i18n.t('treasury.treasuryVerifiedOnChain'),
          note: data.treasury.address
            ? i18n.t('treasury.liveCfdengineProtocoltreasuryClearinghouseErc20', {
                address: shortAddress(data.treasury.address),
              })
            : i18n.t('treasury.protocolFeeLedgerAndOnChain'),
        }
      : {
          tone: 'degraded',
          label: i18n.t('treasury.rpcDegradedIndexedFeeLedger'),
          note: i18n.t('treasury.liveOnChainWalletBalancesUnavailable'),
        }
    : query.isLoading
      ? {
          tone: 'unknown',
          label: i18n.t('treasury.readingProtocolTreasury'),
          note: i18n.t('treasury.loadingOnChainTreasuryBalancesFee'),
        }
      : isEndpointMissing
        ? {
            tone: 'unknown',
            label: i18n.t('treasury.awaitingTreasuryBackendDeploy'),
            note: i18n.t('treasury.connectedBackendDoesNotServeApi'),
          }
        : {
            tone: 'blocked',
            label: i18n.t('treasury.treasuryTelemetryUnavailable'),
            note: i18n.t('treasury.couldNotReadProtocolTreasuryBalances'),
          }

  const allTime = data?.profitOverview.allTime
  const win24 = data?.profitOverview.window24h
  const win7 = data?.profitOverview.window7d
  const win30 = data?.profitOverview.window30d

  const netSurplusClass = allTime
    ? BigInt(allTime.netUsdgSurplusAssets || '0') > 0n
      ? 'text-positive'
      : BigInt(allTime.netUsdgSurplusAssets || '0') < 0n
        ? 'text-brand-orange'
        : 'text-content-primary'
    : 'text-content-primary'

  const seenExternalKeys = new Set<string>()
  function claimAddressArbiscan(address: string | null | undefined): boolean {
    if (!address) return false
    const key = arbiscanLinkKey('address', address, chain.chainId)
    if (seenExternalKeys.has(key)) return false
    seenExternalKeys.add(key)
    return true
  }
  const showTreasuryArbiscan = claimAddressArbiscan(data?.treasury.address)
  const showPendingRotationArbiscan = claimAddressArbiscan(data?.treasury.pendingRotation?.treasury)
  const showMaintenanceRecipientArbiscan = claimAddressArbiscan(
    data?.feePolicy.juniorMaintenanceFeeRecipient,
  )

  return (
    <AnalyticsPage assetSymbol={i18n.assetSymbol} className="space-y-6 sm:space-y-8">
      <DataFreshnessBanner
        loading={query.isLoading}
        networkName={chain.name}
        isTestnet={chain.isTestnet}
        releaseVersion={data?.network.releaseVersion ?? ctx.releaseVersion}
        blockNumber={data?.blockNumber ?? ctx.blockNumber}
        observedAt={data?.observedAt ?? ctx.observedAt}
        tone={banner.tone}
        statusLabel={banner.label}
        note={banner.note}
      />

      <header className="flex flex-wrap items-end justify-between gap-4">
        <DashboardHeading
          label={i18n.t('treasury.protocolTreasuryProfitOverview')}
          title={i18n.t('treasury.treasuryWalletRevenueLedger')}
        >
          {i18n.rich('treasury.liveBalanceSheetForCumulativeProtocol', {
            link: (
              <Link
                to="/protocol/contracts/cfdEngine?tab=read"
                className="font-mono text-xs text-brand-peach hover:underline"
              >
                {i18n.t('treasury.cfdengineProtocoltreasury')}
              </Link>
            ),
          })}
        </DashboardHeading>

        {data?.treasury.address ? (
          <div className="border border-brand-border/30 bg-surface-panel px-4 py-3 text-xs">
            <div className="flex items-center justify-between gap-4">
              <span className="text-content-tertiary">{i18n.t('analytics.protocolTreasury')}</span>
              <StatusPill
                tone={data.treasury.addressSource === 'onchain' ? 'live' : 'unknown'}
                label={
                  data.treasury.addressSource === 'onchain'
                    ? i18n.t('analytics.onChain')
                    : i18n.t('treasury.manifest')
                }
              />
            </div>
            <div className="mt-1.5 flex flex-wrap items-center gap-2 font-mono">
              <span className="text-content-primary" title={data.treasury.address}>
                {shortAddress(data.treasury.address)}
              </span>
              <CopyButton value={data.treasury.address} />
              {showTreasuryArbiscan ? (
                <ArbiscanButton
                  kind="address"
                  value={data.treasury.address}
                  chainId={chain.chainId}
                />
              ) : null}
              <Link
                to={`/wallets/${data.treasury.address}`}
                className="ml-1 text-content-secondary hover:text-content-primary hover:underline"
              >
                {i18n.t('treasury.walletExplorer')}
              </Link>
            </div>
            <p className="mt-1 font-mono text-xs text-content-tertiary">
              {data.treasury.isLocked && data.treasury.lockedUntil
                ? i18n.t('treasury.governanceLockedUntil', {
                    lockedUntil: i18n.fmt.formatUtc(data.treasury.lockedUntil),
                  })
                : i18n.t('treasury.noActiveGovernanceTreasuryLock')}
            </p>
          </div>
        ) : null}
      </header>

      {data?.treasury.pendingRotation ? (
        <Panel className="border-brand-yellow/40 bg-brand-yellow/10 p-4">
          <div className="flex flex-wrap items-center justify-between gap-3">
            <div className="space-y-1">
              <p className="text-xs font-semibold uppercase tracking-wider text-brand-yellow">
                {i18n.t('treasury.pendingTreasuryRotationProposed')}
              </p>
              <div className="flex flex-wrap items-center gap-1.5 font-mono text-xs text-content-primary">
                <span>
                  {i18n.t('treasury.nextTreasury', {
                    treasury: shortAddress(data.treasury.pendingRotation.treasury),
                  })}
                </span>
                <CopyButton value={data.treasury.pendingRotation.treasury} />
                {showPendingRotationArbiscan ? (
                  <ArbiscanButton
                    kind="address"
                    value={data.treasury.pendingRotation.treasury}
                    chainId={chain.chainId}
                  />
                ) : null}
                <span>
                  {i18n.t('treasury.activates', {
                    activationTime: i18n.fmt.formatUtc(data.treasury.pendingRotation.activationTime),
                  })}
                </span>
              </div>
            </div>
            <StatusPill tone="degraded" label={i18n.t('treasury.timelockActive')} />
          </div>
        </Panel>
      ) : null}

      {/* Capital Stack + P&L Equation Hero */}
      <Panel className="space-y-4 p-4 sm:p-6">
        {query.isLoading ? (
          <LoadingState rows={3} />
        ) : !data ? (
          <div className="flex flex-wrap items-center justify-between gap-2 font-mono text-xs text-content-tertiary">
            <span>
              {i18n.rich('treasury.totalTreasuryHoldings', {
                strong: <strong className="text-content-secondary">{i18n.t('analytics.unit.unavailable')}</strong>,
              })}
            </span>
            <span>
              {i18n.rich('treasury.allTimeFeesNetSurplus', {
                strong: <strong className="text-content-secondary">{i18n.t('analytics.unit.unavailable')}</strong>,
              })}
            </span>
          </div>
        ) : (
          <>
            <div className="flex flex-wrap items-end justify-between gap-4">
              <div>
                <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
                  {i18n.t('treasury.totalTreasuryHoldings2')}
                </p>
                <p
                  className={`mt-1 font-mono text-3xl font-bold tracking-tight tabular-nums sm:text-4xl ${data.holdings.totalUsdgAssets != null ? 'text-content-primary' : 'text-content-secondary'}`}
                >
                  {data.holdings.totalUsdgAssets != null
                    ? i18n.fmt.formatAssets(data.holdings.totalUsdgAssets)
                    : i18n.t('analytics.unit.unavailable')}
                </p>
              </div>
              <div className="text-left font-mono sm:text-right">
                <p className="text-xs text-content-tertiary">{i18n.t('treasury.period7dAnnualizedFeeRunRate')}</p>
                <p className="mt-0.5 text-xl font-bold tabular-nums text-content-primary">
                  {data.profitOverview.annualizedExecutionFeeRunRate7dAssets != null
                    ? i18n.fmt.formatAssets(data.profitOverview.annualizedExecutionFeeRunRate7dAssets)
                    : i18n.t('analytics.unit.unavailable')}
                </p>
                {win24 && win7 ? (
                  <p className="text-xs tabular-nums text-content-tertiary">
                    {i18n.t('treasury.period24h7d', {
                      executionFeeAssessedAssets: i18n.fmt.formatCompactAssets(win24.executionFeeAssessedAssets),
                      executionFeeAssessedAssets2: i18n.fmt.formatCompactAssets(win7.executionFeeAssessedAssets),
                    })}
                  </p>
                ) : null}
              </div>
            </div>

            {/* Proportional Capital Allocation Bar */}
            {(() => {
              const totalBig = BigInt(data.holdings.totalUsdgAssets ?? '0')
              const chBig = BigInt(data.holdings.clearinghouseSettlementAssets ?? '0')
              const walletBig = BigInt(data.holdings.walletUsdgAssets ?? '0')
              const lpBig =
                BigInt(data.holdings.juniorVaultAssets ?? '0') +
                BigInt(data.holdings.seniorVaultAssets ?? '0')
              const pct = (part: bigint) =>
                totalBig > 0n ? Number((part * 10000n) / totalBig) / 100 : 0
              const chPct = pct(chBig)
              const lpPct = pct(lpBig)
              const walletPct = pct(walletBig)
              return totalBig > 0n ? (
                <div className="space-y-1.5">
                  <div className="flex h-2.5 w-full overflow-hidden border border-brand-border/20 bg-app-bg">
                    {chPct > 0 ? <div style={{ width: `${String(chPct)}%`, background: 'var(--color-chart-mint)' }} /> : null}
                    {lpPct > 0 ? <div style={{ width: `${String(lpPct)}%`, background: 'var(--color-chart-amber)' }} /> : null}
                    {walletPct > 0 ? <div style={{ width: `${String(walletPct)}%`, background: 'var(--color-chart-blue)' }} /> : null}
                  </div>
                  <div className="flex flex-wrap gap-x-4 gap-y-1 font-mono text-xs tabular-nums text-content-tertiary">
                    <span className="inline-flex items-center gap-1.5">
                      <span className="h-2 w-2" style={{ background: 'var(--color-chart-mint)' }} />
                      {i18n.t('treasury.clearinghouse', { chPct: i18n.fmt.percent(chPct, 1) })}
                    </span>
                    <span className="inline-flex items-center gap-1.5">
                      <span className="h-2 w-2" style={{ background: 'var(--color-chart-amber)' }} />
                      {i18n.t('treasury.lpVaults', { lpPct: i18n.fmt.percent(lpPct, 1) })}
                    </span>
                    <span className="inline-flex items-center gap-1.5">
                      <span className="h-2 w-2" style={{ background: 'var(--color-chart-blue)' }} />
                      {i18n.t('treasury.walletUsdg', {
                        assetSymbol: i18n.assetSymbol,
                        walletPct: i18n.fmt.percent(walletPct, 1),
                      })}
                    </span>
                  </div>
                </div>
              ) : null
            })()}

            {/* Accounting Equation Strip: Fees − Subsidies = Net Surplus */}
            {allTime ? (
              <dl className="grid grid-cols-1 gap-3 border-t border-brand-border/20 pt-4 font-mono sm:grid-cols-3">
                <div>
                  <dt className="text-xs text-content-tertiary">{i18n.t('treasury.allTimeExecutionFees')}</dt>
                  <dd className="mt-1 text-base font-bold tabular-nums text-content-primary">
                    +{i18n.fmt.formatAssets(allTime.executionFeeAssessedAssets)}
                  </dd>
                  <dd className="mt-0.5 text-xs tabular-nums text-content-tertiary">
                    {i18n.t('treasury.fillsOrderVol', {
                      executedOrders: allTime.executedOrders,
                      volumeAssets: i18n.fmt.formatCompactAssets(allTime.volumeAssets),
                      state:
                        allTime.effectiveFeeBps !== null
                          ? i18n.t('treasury.bpsEff', {
                              effectiveFeeBps: i18n.fmt.decimal(allTime.effectiveFeeBps, 2),
                            })
                          : '—',
                    })}
                  </dd>
                </div>
                <div>
                  <dt className="text-xs text-content-tertiary">{i18n.t('treasury.subsidiesSponsoredGas')}</dt>
                  <dd className="mt-1 text-base font-bold tabular-nums text-neutral-info">
                    −{i18n.fmt.formatAssets(allTime.closeAssistanceUsdgAssets)}
                  </dd>
                  <dd className="mt-0.5 text-xs tabular-nums text-content-tertiary">
                    {i18n.t('treasury.sponsoredEth', {
                      sponsoredGasSpentWei: i18n.fmt.formatSponsoredEthWei(allTime.sponsoredGasSpentWei, 4),
                    })}
                  </dd>
                </div>
                <div>
                  <dt className="text-xs text-content-tertiary">
                    {i18n.t('treasury.netUsdgSurplusAllTime', { assetSymbol: i18n.assetSymbol })}
                  </dt>
                  <dd className={`mt-1 text-base font-bold tabular-nums ${netSurplusClass}`}>
                    {i18n.fmt.formatAssets(allTime.netUsdgSurplusAssets)}
                  </dd>
                  <dd className="mt-0.5 text-xs text-content-tertiary">
                    {i18n.t('treasury.feesMinusUsdgCloseAssistance', { assetSymbol: i18n.assetSymbol })}
                  </dd>
                </div>
              </dl>
            ) : null}
          </>
        )}
      </Panel>

      {query.isLoading ? (
        <Panel>
          <LoadingState rows={6} />
        </Panel>
      ) : isEndpointMissing ? (
        <Panel className="p-6">
          <h2 className="text-xl font-semibold">{i18n.t('treasury.treasuryEndpointDeploymentPending')}</h2>
          <p className="mt-2 max-w-2xl text-sm leading-6 text-content-secondary">
            {i18n.rich('treasury.connectedBackendDoesNotServeYet', {
              code: <code className="font-mono text-xs">{'/api/insights/v1/treasury/overview'}</code>,
              name: chain.name,
            })}
          </p>
          <div className="mt-4 flex flex-wrap items-center gap-4 text-sm font-semibold">
            <button
              type="button"
              onClick={() => { void query.refetch() }}
              className="min-h-touch lg:min-h-control border border-brand-border/40 px-4 py-1.5 text-content-primary hover:border-brand-peach hover:text-brand-peach"
            >
              {i18n.t('analytics.recheckEndpoint')}
            </button>
            <Link to="/" className="action-target text-brand-peach hover:underline">
              {i18n.t('analytics.backToOverview')}
            </Link>
          </div>
        </Panel>
      ) : query.isError || !data ? (
        <ErrorState
          title={i18n.t('treasury.treasuryTelemetryUnavailable')}
          message={i18n.error(query.error, i18n.t('treasury.couldNotFetchProtocolTreasuryOverview'))}
          onRetry={() => {
            void query.refetch()
          }}
        />
      ) : (
        <>
          <Panel className="p-4 sm:p-6">
            <TreasuryRevenueChart series={data.dailySeries} />
          </Panel>

          <section aria-labelledby="profit-holdings-title" className="grid gap-4 lg:grid-cols-12">
            <Panel className="p-4 sm:p-6 lg:col-span-7">
              <div className="flex flex-wrap items-start justify-between gap-3">
                <div>
                  <h2 id="profit-holdings-title" className="text-base font-semibold">
                    {i18n.t('treasury.protocolProfitSubsidyLedger')}
                  </h2>
                  <p className="mt-0.5 text-xs text-content-tertiary">
                    {i18n.t('treasury.executionFeeRevenueVsEmergencyClose', { assetSymbol: i18n.assetSymbol })}
                  </p>
                </div>
                {allTime ? (
                  <span className="font-mono text-xs text-content-tertiary">
                    {i18n.t('treasury.directChCredits', {
                      executionFeeCreditedAssets: i18n.fmt.formatAssets(allTime.executionFeeCreditedAssets),
                    })}
                  </span>
                ) : null}
              </div>

              <div className="mt-4 overflow-x-auto border border-brand-border/20 bg-app-bg">
                <table className="w-full text-right [&_tr>:first-child]:text-left">
                  <caption className="sr-only">{i18n.t('treasury.protocolRevenueAndSubsidyWindows')}</caption>
                  <thead className="border-b border-brand-border/20 text-xs font-medium text-content-secondary">
                    <tr>
                      <th scope="col" className="whitespace-nowrap px-2 py-2">
                        {i18n.t('analytics.window')}
                      </th>
                      <th scope="col" className="whitespace-nowrap px-2 py-2">
                        {i18n.t('treasury.fills')}
                      </th>
                      <th scope="col" className="whitespace-nowrap px-2 py-2">
                        {i18n.t('treasury.orderVolume')}
                      </th>
                      <th scope="col" className="whitespace-nowrap px-2 py-2">
                        {i18n.t('treasury.execFees')}
                      </th>
                      <th scope="col" className="whitespace-nowrap px-2 py-2">
                        {i18n.t('treasury.rate')}
                      </th>
                      <th scope="col" className="whitespace-nowrap px-2 py-2">
                        {i18n.t('treasury.subsidies')}
                      </th>
                      <th scope="col" className="whitespace-nowrap px-2 py-2">
                        {i18n.t('treasury.netUsdg', { assetSymbol: i18n.assetSymbol })}
                      </th>
                      <th scope="col" className="whitespace-nowrap px-2 py-2 text-right">
                        {i18n.t('treasury.gasPaid')}
                      </th>
                    </tr>
                  </thead>
                  <tbody>
                    {win24 ? <ProfitLedgerRow label={i18n.t('analytics.period24h')} row={win24} /> : null}
                    {win7 ? <ProfitLedgerRow label={i18n.t('analytics.7d')} row={win7} /> : null}
                    {win30 ? <ProfitLedgerRow label={i18n.t('analytics.30d')} row={win30} /> : null}
                    {allTime ? <ProfitLedgerRow label={i18n.t('treasury.allTime')} row={allTime} /> : null}
                  </tbody>
                </table>
              </div>

              <div className="mt-4 space-y-1.5 border border-brand-border/20 bg-app-bg p-4 text-xs leading-5 text-content-secondary">
                <p>
                  <strong className="text-content-primary">{i18n.t('treasury.accountingBasis')}</strong>
                  {i18n.rich('treasury.executionFeesAreAssessedOnEvery', {
                    code: <code className="font-mono text-xs">{'OrderFinalized'}</code>,
                    link: (
                      <Link
                        to="/protocol/contracts/marginClearinghouse"
                        className="font-mono text-xs text-brand-peach hover:underline"
                      >
                        {'MarginClearinghouse'}
                      </Link>
                    ),
                    link2: (
                      <Link
                        to="/protocol/contracts/housePool"
                        className="font-mono text-xs text-brand-peach hover:underline"
                      >
                        {'HousePool'}
                      </Link>
                    ),
                  })}
                </p>
                <p>
                  <strong className="text-content-primary">{i18n.t('treasury.honestCostSeparation')}</strong>
                  {i18n.rich('treasury.emergencyCloseAssistanceGrantsAreUsdg', {
                    assetSymbol: i18n.assetSymbol,
                    em: <em>{i18n.t('treasury.netUsdg', { assetSymbol: i18n.assetSymbol })}</em>,
                    code: <code className="font-mono text-xs">{'ETH'}</code>,
                    state: allTime ? i18n.fmt.formatAssets(allTime.keeperBountyAssets) : '—',
                    state2: allTime ? i18n.fmt.formatAssets(allTime.liquidationKeeperBountyAssets) : '—',
                  })}
                </p>
              </div>
            </Panel>

            <Panel className="space-y-4 p-5 sm:p-6 lg:col-span-5">
              <div>
                <h2 className="text-base font-semibold">{i18n.t('treasury.liveTreasuryBalanceSheet')}</h2>
                <p className="mt-0.5 text-xs text-content-tertiary">
                  {i18n.t('treasury.realTimeOnChainPositionsHeld')}
                </p>
              </div>

              <div className="space-y-2.5">
                <HoldingRow
                  label={i18n.t('treasury.marginclearinghouseBalance')}
                  value={
                    data.holdings.clearinghouseSettlementAssets != null
                      ? i18n.fmt.formatAssets(data.holdings.clearinghouseSettlementAssets)
                      : i18n.t('analytics.unit.unavailable')
                  }
                  pct={sharePct(data.holdings.clearinghouseSettlementAssets, data.holdings.totalUsdgAssets)}
                  sublabel={
                    data.holdings.clearinghouseFreeAssets != null
                      ? i18n.t('treasury.withdrawableFree', {
                          clearinghouseFreeAssets: i18n.fmt.formatAssets(data.holdings.clearinghouseFreeAssets),
                          state:
                            data.holdings.clearinghouseClaimAssets && data.holdings.clearinghouseClaimAssets !== '0'
                              ? i18n.t('treasury.claim', {
                                  clearinghouseClaimAssets: i18n.fmt.formatAssets(
                                    data.holdings.clearinghouseClaimAssets,
                                  ),
                                })
                              : '',
                        })
                      : i18n.t('treasury.accruedProtocolFeesInsideMarginclearinghouse')
                  }
                />

                <HoldingRow
                  label={i18n.t('treasury.walletLiquidUsdg', { assetSymbol: i18n.assetSymbol })}
                  value={
                    data.holdings.walletUsdgAssets != null
                      ? i18n.fmt.formatAssets(data.holdings.walletUsdgAssets)
                      : i18n.t('analytics.unit.unavailable')
                  }
                  pct={sharePct(data.holdings.walletUsdgAssets, data.holdings.totalUsdgAssets)}
                  sublabel={i18n.t('treasury.erc20UsdgHeldDirectlyIn', { assetSymbol: i18n.assetSymbol })}
                />

                <HoldingRow
                  label={i18n.t('treasury.juniorVaultLpPosition')}
                  value={
                    data.holdings.juniorVaultAssets != null
                      ? i18n.fmt.formatAssets(data.holdings.juniorVaultAssets)
                      : i18n.t('analytics.unit.unavailable')
                  }
                  pct={sharePct(data.holdings.juniorVaultAssets, data.holdings.totalUsdgAssets)}
                  sublabel={
                    data.holdings.pendingMaintenanceFeeAssets != null
                      ? i18n.t('treasury.pendingUnmintedMaintenanceFee', {
                          pendingMaintenanceFeeAssets: i18n.fmt.formatAssets(
                            data.holdings.pendingMaintenanceFeeAssets,
                          ),
                        })
                      : i18n.t('treasury.treasuryOwnedJuniorTrancheLpEquity')
                  }
                />

                <HoldingRow
                  label={i18n.t('treasury.seniorVaultLpPosition')}
                  value={
                    data.holdings.seniorVaultAssets != null
                      ? i18n.fmt.formatAssets(data.holdings.seniorVaultAssets)
                      : i18n.t('analytics.unit.unavailable')
                  }
                  pct={sharePct(data.holdings.seniorVaultAssets, data.holdings.totalUsdgAssets)}
                  sublabel={i18n.t('treasury.treasuryOwnedSeniorTrancheLpEquity')}
                />

                <HoldingRow
                  label={i18n.t('treasury.nativeEthGasReserve')}
                  value={
                    data.holdings.walletEthWei != null
                      ? i18n.fmt.formatSponsoredEthWei(data.holdings.walletEthWei, 4)
                      : i18n.t('analytics.unit.unavailable')
                  }
                  sublabel={i18n.t('treasury.directEthBalanceOnTheTreasury')}
                />
              </div>

              <div className="border-t border-brand-border/20 pt-4">
                <h3 className="text-xs font-semibold uppercase tracking-wider text-content-secondary">
                  {i18n.t('treasury.activeOnChainFeePolicy')}
                </h3>
                <dl className="mt-2.5 space-y-2 text-xs">
                  <div className="flex items-center justify-between gap-2">
                    <dt className="text-content-tertiary">{i18n.t('treasury.executionFeeRate')}</dt>
                    <dd className="font-mono font-semibold text-content-primary">
                      {formatBpsRate(i18n, data.feePolicy.executionFeeBps)}
                    </dd>
                  </div>
                  <div className="flex items-center justify-between gap-2">
                    <dt className="text-content-tertiary">{i18n.t('treasury.liquidationTreasuryShare')}</dt>
                    <dd className="font-mono text-content-primary">
                      {formatBpsRate(i18n, data.feePolicy.liquidationProtocolShareBps)}
                    </dd>
                  </div>
                  <div className="flex items-center justify-between gap-2">
                    <dt className="text-content-tertiary">{i18n.t('treasury.liquidationKeeperShare')}</dt>
                    <dd className="font-mono text-content-secondary">
                      {formatBpsRate(i18n, data.feePolicy.liquidationKeeperShareBps)}
                    </dd>
                  </div>
                  <div className="flex items-center justify-between gap-2">
                    <dt className="text-content-tertiary">{i18n.t('treasury.juniorMaintenanceFeeApr')}</dt>
                    <dd className="font-mono text-content-primary">
                      {formatBpsRate(i18n, data.feePolicy.juniorMaintenanceFeeAprBps)}
                    </dd>
                  </div>
                  {data.feePolicy.juniorMaintenanceFeeRecipient ? (
                    <div className="flex items-center justify-between gap-2">
                      <dt className="text-content-tertiary">{i18n.t('treasury.maintenanceFeeRecipient')}</dt>
                      <dd className="inline-flex items-center gap-1.5 font-mono text-content-primary">
                        <span title={data.feePolicy.juniorMaintenanceFeeRecipient}>
                          {shortAddress(data.feePolicy.juniorMaintenanceFeeRecipient)}
                        </span>
                        <CopyButton value={data.feePolicy.juniorMaintenanceFeeRecipient} />
                        {showMaintenanceRecipientArbiscan ? (
                          <ArbiscanButton
                            kind="address"
                            value={data.feePolicy.juniorMaintenanceFeeRecipient}
                            chainId={chain.chainId}
                          />
                        ) : null}
                      </dd>
                    </div>
                  ) : null}
                </dl>
              </div>
            </Panel>
          </section>

          <section aria-labelledby="treasury-audit-title" className="grid items-start gap-4 lg:grid-cols-2">
            <Panel className="p-5 sm:p-6">
              <div className="flex items-center justify-between gap-3 max-xs:flex-col max-xs:items-start max-xs:gap-2 [&>a]:shrink-0">
                <div>
                  <h2 id="treasury-audit-title" className="text-base font-semibold">
                    {i18n.t('treasury.recentFeeGeneratingFills')}
                  </h2>
                  <p className="mt-0.5 text-xs text-content-tertiary">
                    {i18n.t('treasury.latestExecutedOrdersContributingProtocolExecution')}
                  </p>
                </div>
                <Link to="/execution" className="text-xs font-semibold text-brand-peach hover:underline">
                  {i18n.t('treasury.allExecutions')}
                </Link>
              </div>

              {data.recentFeeOrders.length === 0 ? (
                <div className="mt-4">
                  <EmptyState
                    title={i18n.t('treasury.noFeeGeneratingFillsIndexedYet')}
                    message={i18n.t('treasury.executedTradesWithNonZeroExecutionfeeassets')}
                  />
                </div>
              ) : (
                <div className="mt-4 overflow-x-auto border border-brand-border/20 bg-app-bg">
                  <table className="w-full min-w-lg text-left">
                    <caption className="sr-only">{i18n.t('treasury.recentProtocolFeeGeneratingTrades')}</caption>
                    <thead className="border-b border-brand-border/20 text-xs font-medium text-content-secondary">
                      <tr>
                        <th scope="col" className="px-2.5 py-2">
                          {i18n.t('analytics.order')}
                        </th>
                        <th scope="col" className="px-2.5 py-2">
                          {i18n.t('analytics.trader')}
                        </th>
                        <th scope="col" className="px-2.5 py-2 text-right">
                          {i18n.t('treasury.volume')}
                        </th>
                        <th scope="col" className="px-2.5 py-2 text-right">
                          {i18n.t('treasury.fee')}
                        </th>
                        <th scope="col" className="px-2.5 py-2 text-right">
                          {i18n.t('analytics.tx')}
                        </th>
                      </tr>
                    </thead>
                    <tbody>
                      {data.recentFeeOrders.map((row) => (
                        <tr
                          key={`${row.orderId}-${row.txHash}`}
                          className="border-b border-brand-border/15 last:border-0"
                        >
                          <td className="whitespace-nowrap px-2.5 py-2 font-mono text-xs">
                            <span className="font-semibold text-content-primary">#{row.orderId}</span>{' '}
                            <span
                              className={
                                row.side === 'Long'
                                  ? 'text-chart-blue'
                                  : row.side === 'Short'
                                    ? 'text-chart-violet'
                                    : 'text-content-tertiary'
                              }
                            >
                              {i18n.code(row.side)}
                            </span>
                          </td>
                          <td className="whitespace-nowrap px-2.5 py-2 font-mono text-xs">
                            <Link
                              to={`/wallets/${row.account}`}
                              className="text-content-secondary hover:text-brand-peach hover:underline"
                            >
                              {shortAddress(row.account)}
                            </Link>
                          </td>
                          <td className="whitespace-nowrap px-2.5 py-2 text-right font-mono text-xs tabular-nums text-content-secondary">
                            {i18n.fmt.formatCompactAssets(row.volumeAssets)}
                          </td>
                          <td className="whitespace-nowrap px-2.5 py-2 text-right font-mono text-xs font-semibold tabular-nums text-content-primary">
                            {i18n.fmt.formatAssets(row.executionFeeAssets)}
                          </td>
                          <td className="whitespace-nowrap px-2.5 py-2 text-right font-mono text-xs">
                            {row.txHash ? <TxHashLink txHash={row.txHash} /> : '—'}
                          </td>
                        </tr>
                      ))}
                    </tbody>
                  </table>
                </div>
              )}
            </Panel>

            <Panel className="p-5 sm:p-6">
              <div className="flex items-center justify-between gap-3 max-xs:flex-col max-xs:items-start max-xs:gap-2 [&>a]:shrink-0">
                <div>
                  <h2 className="text-base font-semibold">{i18n.t('treasury.treasuryWalletMovements')}</h2>
                  <p className="mt-0.5 text-xs text-content-tertiary">
                    {i18n.t('treasury.clearinghouseWithdrawalsDepositsAndDirectUsdg', {
                      assetSymbol: i18n.assetSymbol,
                    })}
                  </p>
                </div>
                {data.treasury.address ? (
                  <Link
                    to={`/wallets/${data.treasury.address}`}
                    className="text-xs font-semibold text-brand-peach hover:underline"
                  >
                    {i18n.t('treasury.fullLedger')}
                  </Link>
                ) : null}
              </div>

              {data.treasuryMovements.length === 0 ? (
                <div className="mt-4">
                  <EmptyState
                    title={i18n.t('treasury.noTreasuryWithdrawalsOrTransfersYet')}
                    message={i18n.t('treasury.protocolFeesCurrentlyRemainRetainedInside', {
                      assetSymbol: i18n.assetSymbol,
                    })}
                  />
                </div>
              ) : (
                <div className="mt-4 overflow-x-auto border border-brand-border/20 bg-app-bg">
                  <table className="w-full min-w-md text-left">
                    <caption className="sr-only">
                      {i18n.t('treasury.treasuryWalletTransfersAndWithdrawals')}
                    </caption>
                    <thead className="border-b border-brand-border/20 text-xs font-medium text-content-secondary">
                      <tr>
                        <th scope="col" className="px-2.5 py-2">
                          {i18n.t('analytics.type')}
                        </th>
                        <th scope="col" className="px-2.5 py-2 text-right">
                          {i18n.t('analytics.amount')}
                        </th>
                        <th scope="col" className="px-2.5 py-2">
                          {i18n.t('analytics.timeUtc')}
                        </th>
                        <th scope="col" className="px-2.5 py-2 text-right">
                          {i18n.t('analytics.tx')}
                        </th>
                      </tr>
                    </thead>
                    <tbody>
                      {data.treasuryMovements.map((mov) => {
                        const badge = movementKindBadge(i18n, mov.kind)
                        return (
                          <tr
                            key={`${mov.txHash}-${mov.kind}-${mov.blockNumber}`}
                            className="border-b border-brand-border/15 last:border-0"
                          >
                            <td className="whitespace-nowrap px-2 py-2">
                              <StatusPill tone={badge.tone} label={badge.label} />
                            </td>
                            <td className="whitespace-nowrap px-2.5 py-2 text-right font-mono text-xs font-semibold tabular-nums text-content-primary">
                              {i18n.fmt.formatAssets(mov.amountAssets)}
                            </td>
                            <td className="whitespace-nowrap px-2.5 py-2 font-mono text-xs text-content-secondary">
                              {i18n.fmt.formatUtc(mov.occurredAt)}
                            </td>
                            <td className="whitespace-nowrap px-2.5 py-2 text-right font-mono text-xs">
                              <TxHashLink txHash={mov.txHash} />
                            </td>
                          </tr>
                        )
                      })}
                    </tbody>
                  </table>
                </div>
              )}
            </Panel>
          </section>
        </>
      )}
    </AnalyticsPage>
  )
}
