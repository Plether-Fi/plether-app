import { useState } from 'react'
import { Link, Navigate, useParams, useSearchParams } from 'react-router-dom'
import {
  InsightsApiError,
  accountActivityToProtocolTrade,
  buildAffiliateLinks,
  enrichBalanceHistory,
  extractLatestVaultSharePrices,
  formatDurationCompact,
  formatPlxyQuantity,
  formatSharePriceWad,
  formatVaultShares,
  useLiquidityAttribution,
  useMarketFadRisk,
  useProtocolManifest,
  useEventCursorPagination,
  useTransaction,
  useWalletEvents,
  useWalletExposure,
  useWalletReferrals,
  useWalletSummary,
  vaultSharesToAssets,
  type AccountActivityRecord,
  type LatestVaultSharePrice,
  type LiquidityAttributionRange,
  type TransactionRouteState,
  type WalletEventSourceFilter,
} from '../api'
import { ArbiscanButton, CopyButton } from '../components/ActionButtons'
import { AddressAvatar } from '../components/AddressAvatar'
import { DataFreshnessBanner } from '../components/DataFreshnessBanner'
import { OnchainEventTrace } from '../components/OnchainEventTrace'
import { TraderIdentity } from '../components/TraderIdentity'
import {
  PageBreadcrumbBar,
  WalletPerspectiveSwitcher,
} from '../components/PageBreadcrumbBar'
import {
  ActivePositionProtectionStrip,
  OrderProtectionsInlineChecklist,
} from '../components/OrderProtectionsChecklist'
import {
  ActivePositionRiskStrip,
  WalletExposureSection,
} from '../components/WalletExposureSection'
import {
  normalizeAccountProtection,
  protectionLifecycleTone,
} from '../utils/orderProtections'
import { walletCards, walletFill, selectTransactionEvent } from '../share/receipts'
import { isValidTradeIdParam } from '../utils/transactionPath'
import { SharedSelection } from '../components/SharedSelection'
import { ShareCardModal } from '../components/ShareCardModal'
import { StatusPill, type StatusTone } from '../components/StatusPill'
import { TxHashLink } from '../components/TxHashLink'
import { VpiImpact } from '../components/VpiImpact'
import { EmptyState, ErrorState, LoadingState, Panel, Pnl } from '../components/ui'
import { LpPositionValueChart } from '../components/LpPositionValueChart'
import { WalletBalanceChart } from '../components/WalletBalanceChart'
import { WalletMetric as Metric } from '../components/WalletMetric'
import { CurrentBadge } from '../divisions/CurrentBadge'
import { formatReturn } from '../divisions/engine'
import { useDivisions, useLiveDivisions } from '../divisions/query'
import { usePanelSlide } from '../hooks/usePanelSlide'
import { useProtocolContext } from '../hooks/useProtocolContext'
import { resolvePerpsChain, vaultsAppUrl, withInsightsSource } from '../utils/chain'
import {
  formatAssets,
  formatCompactAssets,
  formatPrice,
  formatUtc,
  isWalletAddress,
  shortAddress,
} from '../utils/format'
import '../components/wallet-activity.css'
import { SlidingGroup } from '../components/SlidingGroup'

type InspectorTab = 'overview' | 'exposure' | 'trades' | 'protections' | 'lp' | 'events' | 'divisions' | 'referrals'
type ActivityFilter = 'all' | 'Open' | 'Close' | 'Liquidated' | 'other'

const WALLET_EVENT_SOURCE_TABS: readonly { id: WalletEventSourceFilter; label: string }[] = [
  { id: 'all', label: 'All' },
  { id: 'perps', label: 'Perps' },
  { id: 'protection', label: 'TP/SL Protections' },
  { id: 'vault', label: 'LP Vaults' },
]

function isEndpointNotDeployed(error: unknown): boolean {
  return error instanceof InsightsApiError && error.status === 404
}

function activityTone(activityType: string): StatusTone {
  return activityType === 'Liquidated' ? 'blocked' : 'info'
}

function trancheLabel(tranche: 'senior' | 'junior' | 'unknown'): string {
  if (tranche === 'senior') return 'Senior Vault'
  if (tranche === 'junior') return 'Junior Vault'
  return 'Vault'
}

function VaultShareAmount({
  rawShares,
  sharePrice,
  assetSymbol,
  emphasizeValue = false,
}: {
  rawShares: string
  sharePrice: LatestVaultSharePrice | null
  assetSymbol: string
  emphasizeValue?: boolean
}) {
  const formattedShares = formatVaultShares(rawShares)
  const hasPositiveShares = /^\d+$/.test(rawShares) && BigInt(rawShares) > 0n
  const rawAssets =
    hasPositiveShares && sharePrice
      ? vaultSharesToAssets(rawShares, sharePrice.sharePriceWad)
      : null
  const formattedAssets = rawAssets !== null ? formatAssets(rawAssets) : null
  const valueTooltip =
    sharePrice && formattedAssets
      ? `Estimated at ${formatSharePriceWad(sharePrice.sharePriceWad, assetSymbol)}/share (snapshot block ${Number(sharePrice.blockNumber).toLocaleString('en-US')})`
      : undefined

  return (
    <div>
      <div>{formattedShares}</div>
      {formattedAssets ? (
        <div
          title={valueTooltip}
          className={`mt-0.5 text-xs font-normal tabular-nums ${
            emphasizeValue ? 'text-content-secondary' : 'text-content-tertiary'
          }`}
        >
          ≈ {formattedAssets}
        </div>
      ) : null}
    </div>
  )
}

const VALID_TABS: readonly InspectorTab[] = [
  'overview',
  'exposure',
  'trades',
  'protections',
  'lp',
  'events',
  'divisions',
  'referrals',
]

function parseTabParam(raw: string | null): InspectorTab {
  return VALID_TABS.includes(raw as InspectorTab) ? (raw as InspectorTab) : 'overview'
}

function TradingAccountInspector({ address }: { address: string }) {
  const protocol = useProtocolContext()
  const [searchParams, setSearchParams] = useSearchParams()
  const summaryQuery = useWalletSummary(address, 50)
  const exposureQuery = useWalletExposure(address)
  const fadRiskQuery = useMarketFadRisk()
  const manifestQuery = useProtocolManifest()
  const pinnedContract = manifestQuery.data?.contracts.find(
    (c) => c.address.toLowerCase() === address.toLowerCase(),
  )
  const [walletEventSource, setWalletEventSource] = useState<WalletEventSourceFilter>('all')
  const walletEventPagination = useEventCursorPagination(
    `${address.toLowerCase()}:${walletEventSource}`,
  )
  const walletEventsQuery = useWalletEvents(address, {
    source: walletEventSource,
    beforeBlock: walletEventPagination.beforeBlock,
    beforeLog: walletEventPagination.beforeLog,
    limit: walletEventPagination.pageSize,
  })
  const liveQuery = useLiveDivisions()
  const publicationQuery = useDivisions()
  const activeTab = parseTabParam(searchParams.get('tab'))
  const tabPanel = usePanelSlide(VALID_TABS.indexOf(activeTab), { resize: true })
  const [activityFilter, setActivityFilter] = useState<ActivityFilter>('all')
  const [lpChartRange, setLpChartRange] = useState<LiquidityAttributionRange>('7d')

  const summary = summaryQuery.data
  const exposure = exposureQuery.data
  const awaitingDeploy = isEndpointNotDeployed(summaryQuery.error)
  const awaitingExposureDeploy = isEndpointNotDeployed(exposureQuery.error)
  const chainId = summary?.network.chainId ?? protocol.chainId
  const chain = resolvePerpsChain(chainId)
  const releaseVersion = summary?.network.releaseVersion ?? protocol.releaseVersion

  const live = liveQuery.data?.status === 'ready' ? liveQuery.data : null
  const publication = publicationQuery.data
  const current = live?.standings?.find(
    (row) => row.address.toLowerCase() === address.toLowerCase(),
  )
  const awarded = publication?.standings.find(
    (row) => row.address.toLowerCase() === address.toLowerCase(),
  )
  const handle =
    summary?.identity.discordUsername ?? current?.discordUsername ?? awarded?.displayName
  const traderLabel = handle ? `@${handle.replace(/^@/, '')}` : shortAddress(address)

  const ledger = summary?.ledger ?? null
  const position = ledger?.hasPosition ? ledger.position : null
  const walletFadRisk =
    fadRiskQuery.data?.positions.find(
      (p) => p.account.toLowerCase() === address.toLowerCase(),
    ) ?? null
  const fadCalendar = fadRiskQuery.data?.calendar ?? null
  const fadThresholds = fadRiskQuery.data?.thresholds ?? null
  const perf = summary?.performance ?? null
  const protections = summary?.protections.items ?? []
  const lpBalances = summary?.lp.balances ?? []
  const lpRequestStates = summary?.lp.requestStates ?? []
  const lpRequestEvents = summary?.lp.requestEvents ?? []
  const hasLpPositions = lpBalances.length > 0 || lpRequestStates.length > 0
  const attributionQuery = useLiquidityAttribution(lpChartRange, {
    enabled: hasLpPositions,
    keepPrevious: true,
  })
  const latestSharePrices = extractLatestVaultSharePrices(attributionQuery.data)
  const assetSymbol = summary?.network.settlementAssetSymbol ?? 'USDG'
  const sharePriceForTranche = (tranche: 'senior' | 'junior' | 'unknown'): LatestVaultSharePrice | null => {
    if (tranche === 'senior') return latestSharePrices.senior
    if (tranche === 'junior') return latestSharePrices.junior
    return null
  }
  const lpValuationSnapshot =
    lpBalances.map((bal) => sharePriceForTranche(bal.tranche)).find((p) => p !== null) ??
    lpRequestStates.map((req) => sharePriceForTranche(req.tranche)).find((p) => p !== null) ??
    null
  let totalAttributedLpAssetsSum = 0n
  let pricedLpBalanceCount = 0
  for (const bal of lpBalances) {
    const price = sharePriceForTranche(bal.tranche)
    const rawAssets = price ? vaultSharesToAssets(bal.totalAttributedShares, price.sharePriceWad) : null
    if (rawAssets !== null) {
      totalAttributedLpAssetsSum += BigInt(rawAssets)
      pricedLpBalanceCount += 1
    }
  }
  const totalAttributedLpAssets =
    lpBalances.length > 0 && pricedLpBalanceCount === lpBalances.length
      ? totalAttributedLpAssetsSum.toString()
      : null
  const divisionsHistory = summary?.divisionsHistory ?? []

  const enrichedBalanceHistory = enrichBalanceHistory(
    summary?.balanceHistory ?? [],
    summary?.activity ?? [],
  )

  const linkedPosition = searchParams.get('card') === 'position'
  const requestedPosition = searchParams.get('position')
  const activeId = exposure?.activeExposure?.positionId
  const shareCards = walletCards(summary, activeId)
  const positionOption = shareCards.find(card => card.id === 'open-position')

  const filteredActivity: AccountActivityRecord[] = (summary?.activity ?? []).filter((row) => {
    if (activityFilter === 'all') return true
    if (activityFilter === 'other') {
      return !['Open', 'Close', 'Liquidated'].includes(row.activityType)
    }
    return row.activityType === activityFilter
  })

  const bannerTone: StatusTone = awaitingDeploy
    ? 'unknown'
    : summaryQuery.isError
      ? 'blocked'
      : summary
        ? summary.ledgerAvailable
          ? position?.liquidatable
            ? 'degraded'
            : 'live'
          : 'degraded'
        : summaryQuery.isLoading
          ? 'unknown'
          : 'stale'

  const bannerLabel = awaitingDeploy
    ? 'Awaiting Stage 3 backend deploy'
    : summaryQuery.isError
      ? 'Account summary unavailable'
      : summary
        ? summary.ledgerAvailable
          ? position?.liquidatable
            ? 'Position liquidatable'
            : 'Live account telemetry'
          : 'Live ledger RPC unavailable'
        : 'Loading Trading Account'

  const [referralPage, setReferralPage] = useState(0)
  const walletReferralsQuery = useWalletReferrals(address, {
    limit: 25,
    offset: referralPage * 25,
  })
  const walletReferrals = walletReferralsQuery.data

  const tabs: { id: InspectorTab; label: string; count?: number }[] = [
    { id: 'overview', label: 'Overview' },
    {
      id: 'exposure',
      label: 'Exposure',
      count: exposure?.summary.totalPositions,
    },
    { id: 'trades', label: 'Trades', count: summary?.activity.length },
    { id: 'protections', label: 'Protections', count: protections.length },
    {
      id: 'lp',
      label: 'LP Vaults',
      count: lpBalances.length + lpRequestStates.filter((r) => r.isActive).length,
    },
    {
      id: 'events',
      label: 'Events',
      count: walletEventsQuery.data?.events.length,
    },
    { id: 'divisions', label: 'Divisions', count: divisionsHistory.length || (awarded ? 1 : 0) },
    {
      id: 'referrals',
      label: 'Referrals',
      count: walletReferrals?.affiliate.totalReferred,
    },
  ]

  const linkedSmartWallet =
    summary?.identity.smartWalletAddress &&
    summary.identity.smartWalletAddress.toLowerCase() !== address.toLowerCase()
      ? summary.identity.smartWalletAddress.toLowerCase()
      : null
  const linkedOwner =
    summary?.identity.ownerAddress &&
    summary.identity.ownerAddress.toLowerCase() !== address.toLowerCase()
      ? summary.identity.ownerAddress.toLowerCase()
      : null
  const walletTokenBalance = summary?.walletSettlementBalanceAssets ?? null

  if (linkedPosition && (!positionOption || (requestedPosition != null && activeId !== requestedPosition))) {
    if (summaryQuery.isLoading || (requestedPosition && exposureQuery.isLoading)) return <LoadingState rows={3} />
    return (
      <Panel>
        <EmptyState pageHeading title="Open position unavailable" message="The selected position is closed or unavailable." />
        {requestedPosition && /^[a-zA-Z0-9_:-]{1,100}$/.test(requestedPosition) && (
          <Link className="action-target px-4 text-interactive underline"
            to={`/wallets/${address}/positions/${encodeURIComponent(requestedPosition)}`}>View position lifecycle →</Link>
        )}
      </Panel>
    )
  }

  return (
    <div className="space-y-6 sm:space-y-8">
      <PageBreadcrumbBar
        items={[
          { label: 'Markets', to: '/execution' },
          { label: traderLabel },
        ]}
        rightSlot={
          <WalletPerspectiveSwitcher
            address={address}
            smartAccountAddress={summary?.identity.smartWalletAddress}
            active="wallet"
          />
        }
      />

      <DataFreshnessBanner
        networkName={chain.name}
        isTestnet={chain.isTestnet}
        releaseVersion={releaseVersion}
        blockNumber={protocol.blockNumber}
        observedAt={summary?.observedAt ?? protocol.observedAt}
        tone={bannerTone}
        statusLabel={bannerLabel}
        note="Direct Trading Account lookup · Read-only public forensics"
      />

      <header className="flex flex-col items-start justify-between gap-4 border border-brand-border/25 bg-surface-panel p-4 sm:flex-row sm:p-6">
        <div className="min-w-0 max-w-full">
          <div className="flex flex-wrap items-center gap-2">
            <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
              Public Trading Account Inspector
            </p>
            <span className="border border-brand-border/25 bg-app-bg px-2 py-0.5 font-mono text-xs text-content-secondary">
              {chain.name}
            </span>
            {summary?.identity.isDivisionsLinked ? (
              <StatusPill tone="live" label="Discord linked" />
            ) : null}
            {walletReferrals && (walletReferrals.affiliate.codes.length > 0 || walletReferrals.affiliate.totalReferred > 0) ? (
              <button
                type="button"
                onClick={() => {
                  const next = new URLSearchParams(searchParams)
                  next.set('tab', 'referrals')
                  setSearchParams(next, { replace: true })
                }}
                className="action-target"
              >
                <StatusPill
                  tone="live"
                  label={`Referrer · ${String(walletReferrals.affiliate.totalReferred)} referred`}
                />
              </button>
            ) : null}
          </div>
          <div className="mt-3 flex items-center gap-3">
            <AddressAvatar address={address} size="detail" className="shrink-0" />
            <h1 className="break-all text-2xl font-semibold sm:text-4xl">
              {handle ? `@${handle.replace(/^@/, '')}` : shortAddress(address)}
            </h1>
          </div>
          <div className="mt-2 flex flex-wrap items-center gap-1.5">
            <p className="break-all font-mono text-xs text-content-secondary sm:text-sm">
              {address}
            </p>
            <CopyButton value={address} />
            <ArbiscanButton kind="address" value={address} chainId={chainId} />
          </div>
          {linkedSmartWallet ? (
            <div className="mt-2.5 flex flex-wrap items-center gap-2 border border-brand-border/25 bg-app-bg/60 px-3 py-2 font-mono text-xs">
              <span className="text-content-tertiary">Smart Wallet (Kernel v4):</span>
              <Link
                to={`/wallets/${linkedSmartWallet}`}
                className="break-all text-brand-peach hover:underline"
              >
                {shortAddress(linkedSmartWallet)}
              </Link>
              <CopyButton value={linkedSmartWallet} />
              <Link
                to={`/wallets/${linkedSmartWallet}`}
                className="border border-brand-border/30 px-2 py-0.5 text-xs text-content-secondary hover:border-brand-peach/50 hover:text-brand-peach"
              >
                Margin ledger
              </Link>
              <Link
                to={`/trading-accounts/${linkedSmartWallet}`}
                className="border border-brand-border/30 px-2 py-0.5 text-xs text-content-secondary hover:border-brand-peach/50 hover:text-brand-peach"
              >
                Kernel v4 ops
              </Link>
            </div>
          ) : null}
          {linkedOwner ? (
            <div className="mt-2 flex flex-wrap items-center gap-1.5 font-mono text-xs text-content-tertiary">
              <span>Owner Wallet:</span>
              <Link
                to={`/wallets/${linkedOwner}`}
                className="text-content-secondary hover:text-brand-peach hover:underline"
              >
                {shortAddress(linkedOwner)}
              </Link>
              <CopyButton value={linkedOwner} />
            </div>
          ) : null}
          {walletReferrals?.referredBy ? (
            <div className="mt-2 flex flex-wrap items-center gap-2 font-mono text-xs text-content-tertiary">
              <span>Referred by:</span>
              <Link
                to={`/wallets/${walletReferrals.referredBy.tradingAccount}?tab=referrals`}
                className="font-semibold text-brand-peach hover:underline"
              >
                {walletReferrals.referredBy.partnerLabel ??
                  (walletReferrals.referredBy.discordUsername
                    ? `@${walletReferrals.referredBy.discordUsername.replace(/^@/, '')}`
                    : shortAddress(walletReferrals.referredBy.tradingAccount))}
              </Link>
              <span className="border border-brand-border/25 bg-app-bg px-1.5 py-0.5 text-xs text-content-secondary">
                {walletReferrals.referredBy.code}
              </span>
            </div>
          ) : null}
        </div>
        <div className="flex flex-col items-start gap-3 sm:items-end">
          {shareCards.length > 0 ? (
            <ShareCardModal
              cards={shareCards}
              initialCardId={linkedPosition ? positionOption?.id : undefined}
              referralCodes={walletReferrals?.affiliate.codes}
            />
          ) : null}
          <div className="space-y-1 sm:text-right">
            <p className="text-xs text-content-tertiary">Current Divisions badge</p>
            <CurrentBadge
              tier={awarded?.tier}
              loading={publicationQuery.isLoading}
              unavailable={publicationQuery.isError && !publication}
            />
          </div>
        </div>
      </header>
      {linkedPosition && <SharedSelection card={positionOption} unavailable="The selected position is no longer open." />}

      {pinnedContract ? (
        <div
          role="status"
          className="flex flex-wrap items-center justify-between gap-3 border border-brand-peach/40 bg-brand-peach/10 px-4 py-3 text-sm"
        >
          <p className="text-content-primary">
            <strong className="text-brand-peach">Pinned protocol contract:</strong>{' '}
            <span className="font-mono font-semibold">{pinnedContract.name}</span> —{' '}
            <span className="text-content-secondary">{pinnedContract.role}</span>
          </p>
          <Link
            to={`/protocol/contracts/${pinnedContract.key}`}
            className="shrink-0 border border-brand-peach bg-brand-peach px-3 py-1.5 font-mono text-xs font-semibold text-app-bg transition-colors hover:bg-brand-peach/90 hover:text-on-accent"
          >
            Open Smart Contract Page →
          </Link>
        </div>
      ) : null}

      {awaitingDeploy ? (
        <div
          role="status"
          className="border border-brand-yellow/40 bg-brand-yellow/10 px-4 py-3 text-sm text-brand-yellow"
        >
          <strong>Connected backend does not serve Stage 3 Account Summary yet (HTTP 404).</strong>{' '}
          Visit the{' '}
          <Link to={`/divisions/wallets/${address}`} className="text-brand-peach underline">
            Divisions Scorecard
          </Link>{' '}
          for weekly competition standings, or deploy the updated backend containing{' '}
          <code className="wrap-anywhere font-mono text-xs">/api/insights/v1/wallets/:address/summary</code> to
          hydrate live on-chain margin health, trade receipts, TP/SL protections, and attributed LP
          vault activity.
        </div>
      ) : null}

      <section aria-labelledby="account-kpis-title">
        <h2 id="account-kpis-title" className="sr-only">
          Trading Account headline metrics
        </h2>
        <Panel className="overflow-hidden">
          {summaryQuery.isLoading ? (
            <div className="p-5">
              <LoadingState rows={3} />
            </div>
          ) : (
            <>
              <div className="flex flex-wrap items-end justify-between gap-4 p-4 sm:p-6">
                <div>
                  <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
                    Net Account Equity
                  </p>
                  <p className="mt-1 font-mono text-3xl font-bold tracking-tight tabular-nums text-content-primary sm:text-4xl">
                    {ledger ? formatAssets(ledger.accountEquityAssets) : 'Unavailable'}
                  </p>
                  <p className="mt-1 font-mono text-xs text-content-tertiary">
                    {ledger
                      ? `Free collateral ${formatCompactAssets(ledger.freeSettlementAssets)} · Pending orders: ${String(ledger.pendingOrderCount)}`
                      : 'Live CfdEngineAccountLens read'}
                  </p>
                  {walletTokenBalance !== null ? (
                    <p className="mt-1 font-mono text-xs text-content-secondary">
                      Wallet balance (outside Perps):{' '}
                      <span className="font-semibold text-content-primary">
                        {formatAssets(walletTokenBalance)}
                      </span>
                    </p>
                  ) : null}
                </div>

                <div className="text-left font-mono sm:text-right">
                  <p className="text-xs text-content-tertiary">Open Position</p>
                  <p
                    className={`mt-1 text-xl font-bold tabular-nums ${
                      position?.liquidatable
                        ? 'text-brand-orange'
                        : position
                          ? position.side === 'long' ? 'text-chart-blue' : 'text-chart-violet'
                          : 'text-content-secondary'
                    }`}
                  >
                    {ledger
                      ? position
                        ? `${position.side.toUpperCase()} · ${formatPlxyQuantity(position.size)}`
                        : 'Flat'
                      : 'Unavailable'}
                  </p>
                  <p className="mt-0.5 text-xs text-content-tertiary">
                    {position
                      ? `Entry ${formatPrice(position.entryPrice)} · Margin ${formatCompactAssets(position.marginAssets)}${position.liquidatable ? ' · LIQUIDATABLE' : ''}`
                      : ledger
                        ? 'No active perpetual position'
                        : 'Position size, entry & liquidation status'}
                  </p>
                </div>
              </div>

              <dl className="grid grid-cols-1 divide-y divide-brand-border/15 border-t border-brand-border/20 bg-app-bg/35 sm:grid-cols-2 sm:divide-x sm:divide-y-0">
                <div className="px-4 py-3 sm:px-6">
                  <dt className="text-xs text-content-tertiary">
                    Directional realized PnL ({releaseVersion ?? 'current'})
                  </dt>
                  <dd className="mt-1 font-mono text-xl font-bold tabular-nums">
                    {perf ? <Pnl value={perf.realizedPnlAssets} /> : <span className="text-sm font-normal text-content-tertiary">Unavailable</span>}
                  </dd>
                  <dd className="mt-0.5 font-mono text-xs text-content-tertiary">
                    {perf
                      ? `${String(perf.totalTrades)} fills (${String(perf.opensCount)} open / ${String(perf.closesCount)} close / ${String(perf.liquidationsCount)} liq)`
                      : 'Release-scoped realized PnL'}
                  </dd>
                </div>
                <div className="px-4 py-3 sm:px-6">
                  <dt className="text-xs text-content-tertiary">
                    Trading Volume ({releaseVersion ?? 'current'})
                  </dt>
                  <dd className="mt-1 font-mono text-xl font-bold tabular-nums text-content-primary">
                    {perf ? formatCompactAssets(perf.volumeAssets) : <span className="text-sm font-normal text-content-tertiary">Unavailable</span>}
                  </dd>
                  <dd className="mt-0.5 font-mono text-xs text-content-tertiary">
                    {perf
                      ? `${String(perf.activeDays)} active day${perf.activeDays === 1 ? '' : 's'} · ${String(lpBalances.length)} attributed LP vault${lpBalances.length === 1 ? '' : 's'}${totalAttributedLpAssets && BigInt(totalAttributedLpAssets) > 0n ? ` (≈ ${formatCompactAssets(totalAttributedLpAssets)})` : ''}`
                      : 'Notional volume & LP vault holdings'}
                  </dd>
                </div>
              </dl>
            </>
          )}
        </Panel>
      </section>

      {walletFadRisk && walletFadRisk.dangerStatus !== 'safe' && fadCalendar && fadThresholds ? (
        <div
          role="alert"
          className={`border px-4 py-3 text-sm sm:px-5 ${
            walletFadRisk.dangerStatus === 'liquidatable_now' ||
            walletFadRisk.dangerStatus === 'would_liquidate_at_fad'
              ? 'border-brand-orange/55 bg-brand-orange/10 text-content-primary'
              : 'border-brand-yellow/45 bg-brand-yellow/10 text-content-primary'
          }`}
        >
          <div className="flex flex-wrap items-start justify-between gap-3">
            <div className="space-y-1">
              <div className="flex flex-wrap items-center gap-2">
                <StatusPill
                  tone={
                    walletFadRisk.dangerStatus === 'liquidatable_now' ||
                    walletFadRisk.dangerStatus === 'would_liquidate_at_fad'
                      ? 'blocked'
                      : 'degraded'
                  }
                  label={
                    walletFadRisk.dangerStatus === 'liquidatable_now'
                      ? 'Liquidatable Now'
                      : walletFadRisk.dangerStatus === 'would_liquidate_at_fad'
                        ? 'Would Liquidate at FAD'
                        : walletFadRisk.dangerStatus === 'critical'
                          ? 'FAD Critical (≤0.5%)'
                          : 'FAD At Risk (≤1.5%)'
                  }
                />
                <strong className="text-sm font-semibold">
                  {fadCalendar.fadWindow
                    ? 'FAD elevated margin window is active'
                    : fadCalendar.secondsUntilNextFad != null
                      ? `Next FAD window starts in ${formatDurationCompact(fadCalendar.secondsUntilNextFad)}`
                      : 'Upcoming FAD elevated margin window'}
                </strong>
              </div>
              <p className="font-mono text-xs text-content-secondary">
                Projected equity at FAD{' '}
                <strong className="text-content-primary">
                  {formatCompactAssets(walletFadRisk.projectedEquityAtFadAssets)}
                </strong>{' '}
                vs. {(fadThresholds.fadMarginBps / 100).toFixed(2)}% required{' '}
                <strong className="text-content-primary">
                  {formatCompactAssets(walletFadRisk.fadRequiredMarginAssets)}
                </strong>
                {Number(walletFadRisk.marginNeededToSurviveAssets) > 0 ? (
                  <>
                    {' '}
                    ·{' '}
                    <strong className="text-brand-orange">
                      Add &ge; {formatCompactAssets(walletFadRisk.marginNeededToSurviveAssets)} to
                      survive FAD
                    </strong>
                  </>
                ) : null}
              </p>
            </div>
            <Link
              to="/execution#fad-watchlist"
              className="shrink-0 font-mono text-xs font-semibold text-brand-peach hover:underline"
            >
              View FAD Watchlist →
            </Link>
          </div>
        </div>
      ) : null}

      <SlidingGroup
        role="tablist"
        aria-label="Trading Account sections"
        className="flex flex-nowrap items-center gap-1 overflow-x-auto border-b border-brand-border/25 pb-2"
      >
        {tabs.map((tab) => {
          const isSelected = activeTab === tab.id
          return (
            <button
              key={tab.id}
              type="button"
              role="tab"
              data-insights-tab={`wallet_${tab.id}`}
              aria-selected={isSelected}
              onClick={() => {
                const next = new URLSearchParams(searchParams)
                next.delete('card')
                next.delete('position')
                if (tab.id === 'overview') {
                  next.delete('tab')
                } else {
                  next.set('tab', tab.id)
                }
                setSearchParams(next, { replace: true })
              }}
              className={`min-h-touch shrink-0 whitespace-nowrap border px-4 py-2.5 text-sm font-semibold transition-colors ${
                isSelected
                  ? 'border-transparent text-brand-peach'
                  : 'border-brand-border/25 text-content-secondary hover:border-interactive/50 hover:text-content-primary'
              }`}
            >
              {tab.label}
              {tab.count !== undefined ? (
                <span className="ml-1.5 font-mono text-xs">({tab.count})</span>
              ) : null}
            </button>
          )
        })}
      </SlidingGroup>

      {activeTab === 'overview' ? (
        <div ref={tabPanel} role="tabpanel" className="space-y-8">
          <WalletBalanceChart
            points={enrichedBalanceHistory}
            activity={summary?.activity ?? []}
            observedAt={summary?.observedAt ?? protocol.observedAt}
            releaseVersion={releaseVersion}
            loading={summaryQuery.isLoading}
            awaitingDeploy={awaitingDeploy}
          />

          <section aria-labelledby="account-ledger-title" className="space-y-4">
            <div className="flex flex-wrap items-baseline justify-between gap-2">
              <h2 id="account-ledger-title" className="text-xl font-semibold">
                On-chain margin &amp; position health
              </h2>
              <Link
                to="/protocol/contracts/cfdEngineAccountLens?tab=read"
                className="wrap-anywhere font-mono text-xs text-content-tertiary transition-colors hover:text-brand-peach hover:underline"
              >
                CfdEngineAccountLens.<wbr />getAccountLedgerSnapshot
              </Link>
            </div>

            {summaryQuery.isLoading ? (
              <Panel>
                <LoadingState rows={3} />
              </Panel>
            ) : summaryQuery.isError && !awaitingDeploy ? (
              <ErrorState
                title="Account telemetry unavailable"
                message={summaryQuery.error.message}
                onRetry={() => void summaryQuery.refetch()}
              />
            ) : ledger ? (
              <div className="grid gap-4 lg:grid-cols-2">
                <Panel>
                  <div className="border-b border-brand-border/15 px-5 py-3 text-xs font-semibold uppercase tracking-wider text-content-tertiary">
                    Collateral &amp; margin buckets
                  </div>
                  <CollateralAllocationBar
                    freeAssets={ledger.freeSettlementAssets}
                    positionMarginAssets={ledger.activePositionMarginAssets}
                    committedOrderAssets={ledger.committedMarginAssets}
                    otherLockedAssets={
                      parseUnsignedBigInt(ledger.executionBountyReserveAssets) +
                      parseUnsignedBigInt(ledger.otherLockedMarginAssets)
                    }
                  />
                  <dl className="grid grid-cols-1 divide-y divide-brand-border/15 sm:grid-cols-2 sm:divide-y-0 sm:[&>div:nth-child(even)]:border-l">
                    <Metric label="Settlement balance">
                      {formatAssets(ledger.settlementBalanceAssets)}
                    </Metric>
                    <Metric label="Free collateral">
                      {formatAssets(ledger.freeSettlementAssets)}
                    </Metric>
                    <Metric label="Active position margin">
                      {formatAssets(ledger.activePositionMarginAssets)}
                    </Metric>
                    <Metric label="Committed order margin">
                      {formatAssets(ledger.committedMarginAssets)}
                    </Metric>
                    <Metric label="Free buying power">
                      {formatAssets(ledger.freeBuyingPowerAssets)}
                    </Metric>
                    <Metric label="Trader claim balance">
                      {formatAssets(ledger.traderClaimBalanceAssets)}
                    </Metric>
                  </dl>
                </Panel>

                <Panel>
                  <div className="flex flex-wrap items-center justify-between gap-2 border-b border-brand-border/15 px-5 py-3">
                    <span className="text-xs font-semibold uppercase tracking-wider text-content-tertiary">
                      Open perpetual position
                    </span>
                    <div className="flex items-center gap-2">
                      {position ? (
                        <>
                          <StatusPill
                            tone={position.liquidatable ? 'blocked' : 'info'}
                            label={position.liquidatable ? 'Liquidatable' : `${position.side.toUpperCase()} active`}
                          />
                          <ShareCardModal
                            cards={shareCards}
                            initialCardId="open-position"
                            referralCodes={walletReferrals?.affiliate.codes}
                          />
                        </>
                      ) : (
                        <StatusPill tone="unknown" label="Flat" />
                      )}
                    </div>
                  </div>
                  {position ? (
                    <>
                      <dl className="grid grid-cols-1 divide-y divide-brand-border/15 sm:grid-cols-2 sm:divide-y-0 sm:[&>div:nth-child(even)]:border-l">
                        <Metric label="Market">{position.market}</Metric>
                        <Metric label="Size">{formatPlxyQuantity(position.size)}</Metric>
                        <Metric label="Entry price">{formatPrice(position.entryPrice)}</Metric>
                        <Metric label="Position margin">
                          {formatAssets(position.marginAssets)}
                        </Metric>
                        <Metric label="Unrealized PnL">
                          <Pnl value={position.unrealizedPnlAssets} />
                        </Metric>
                        <Metric label="Execution bounty reserve">
                          {formatAssets(ledger.executionBountyReserveAssets)}
                        </Metric>
                      </dl>
                      <ActivePositionProtectionStrip protections={protections} />
                      {exposure?.activeExposure ? (
                        <ActivePositionRiskStrip
                          address={address}
                          exposure={exposure.activeExposure}
                          markOracleUpdateId={exposure.currentMarkOracleUpdateId}
                        />
                      ) : null}
                    </>
                  ) : (
                    <EmptyState
                      title="No open position"
                      message="This Trading Account currently holds zero open PLXY-PERP exposure."
                    />
                  )}
                </Panel>
              </div>
            ) : (
              <Panel>
                <EmptyState
                  title={
                    awaitingDeploy
                      ? 'Live margin snapshot awaiting Stage 3 backend'
                      : 'On-chain ledger snapshot unavailable'
                  }
                  message="We fail closed rather than manufacturing zeros when the on-chain CfdEngineAccountLens call is unavailable."
                />
              </Panel>
            )}
          </section>
        </div>
      ) : null}

      {activeTab === 'exposure' ? (
        <div ref={tabPanel} role="tabpanel">
          <WalletExposureSection
            address={address}
            data={exposure}
            isLoading={exposureQuery.isLoading}
            isError={exposureQuery.isError}
            awaitingDeploy={awaitingExposureDeploy}
            errorMessage={
              exposureQuery.error instanceof Error ? exposureQuery.error.message : undefined
            }
            releaseVersion={releaseVersion}
            onRetry={() => void exposureQuery.refetch()}
          />
        </div>
      ) : null}

      {activeTab === 'trades' ? (
        <section ref={tabPanel} role="tabpanel" aria-labelledby="account-trades-title" className="space-y-4">
          <div className="flex flex-col justify-between gap-3 sm:flex-row sm:items-end">
            <div>
              <h2 id="account-trades-title" className="text-xl font-semibold">
                Account activity &amp; trade receipts
              </h2>
              <p className="mt-1 text-xs text-content-tertiary">
                Directional realized PnL excludes fees, VPI and adjustments. Open a transaction to see the account change.
              </p>
            </div>
            <SlidingGroup className="flex flex-wrap gap-1.5" role="group" data-insights-filter="account_activity" aria-label="Filter account activity">
              {([
                ['all', 'All'],
                ['Open', 'Opens'],
                ['Close', 'Closes'],
                ['Liquidated', 'Liquidations'],
                ['other', 'Transfers'],
              ] as const).map(([option, label]) => (
                <button
                  key={option}
                  type="button"
                  aria-pressed={activityFilter === option}
                  onClick={() => {
                    setActivityFilter(option)
                  }}
                  className={`min-h-touch min-w-touch border px-3 py-1.5 text-xs font-semibold transition-colors lg:min-h-control lg:min-w-control ${
                    activityFilter === option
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
            {summaryQuery.isLoading ? (
              <LoadingState rows={4} />
            ) : filteredActivity.length > 0 ? (
              <div className="overflow-x-auto">
                <table className="wallet-activity w-full sm:min-w-3xl text-left text-sm">
                  <caption className="sr-only">Trading Account activity and receipts</caption>
                  <thead className="border-b border-brand-border/25 text-xs text-content-tertiary">
                    <tr>
                      <th scope="col" className="whitespace-nowrap px-4 py-3">Time (UTC)</th>
                      <th scope="col" className="whitespace-nowrap px-4 py-3">Tx</th>
                      <th scope="col" className="px-4 py-3">Type</th>
                      <th scope="col" className="px-4 py-3">Side</th>
                      <th scope="col" className="whitespace-nowrap px-4 py-3 text-right">Price</th>
                      <th scope="col" className="whitespace-nowrap px-4 py-3 text-right">Amount</th>
                      <th scope="col" className="whitespace-nowrap px-4 py-3 text-right">Realized PnL</th>
                      <th scope="col" className="whitespace-nowrap px-4 py-3 text-right">VPI / Spread</th>
                      <th scope="col" className="px-4 py-3">Protections</th>
                    </tr>
                  </thead>
                  <tbody>
                    {filteredActivity.map((row) => {
                      const txState: TransactionRouteState = {
                        trade: accountActivityToProtocolTrade(row, address),
                        chainId,
                        releaseVersion,
                        traderLabel,
                        from: `/wallets/${address}`,
                        fromLabel: `Back to ${traderLabel}`,
                      }
                      return (
                        <tr key={row.id} className="border-b border-brand-border/15 last:border-0">
                          <td data-field="time" className="px-4 py-3 text-xs text-content-secondary whitespace-nowrap">
                            {formatUtc(row.occurredAt)}
                          </td>
                          <td data-field="tx" className="whitespace-nowrap px-4 py-3">
                            <TxHashLink txHash={row.txHash} eventId={row.id} state={txState} />
                          </td>
                          <td className="px-4 py-3">
                            <StatusPill tone={activityTone(row.activityType)} label={row.activityType} />
                          </td>
                          <td className="px-4 py-3 font-mono text-xs uppercase max-sm:text-right">
                            {row.side ? (
                              <span
                                className={
                                  row.side === 'long'
                                    ? 'text-chart-blue'
                                    : row.side === 'short'
                                      ? 'text-chart-violet'
                                      : 'text-content-tertiary'
                                }
                              >
                                {row.side}
                              </span>
                            ) : (
                              '—'
                            )}
                          </td>
                          <td data-label="Price" className="px-4 py-3 font-mono text-xs tabular-nums text-right whitespace-nowrap max-sm:text-left">
                            {row.price ? formatPrice(row.price) : '—'}
                          </td>
                          <td data-label="Amount" className="px-4 py-3 font-mono text-xs tabular-nums text-right whitespace-nowrap">
                            {formatCompactAssets(row.amountAssets)}
                          </td>
                          <td data-label="Realized PnL" className="px-4 py-3 font-mono text-xs tabular-nums text-right whitespace-nowrap max-sm:text-left">
                            {row.pnlAssets != null ? <Pnl value={row.pnlAssets} /> : '—'}
                          </td>
                          <td data-label="VPI / Spread" className="px-4 py-3 font-mono text-xs tabular-nums text-right whitespace-nowrap">
                            <VpiImpact vpiAssets={row.vpiAssets} frozenCloseSpreadAssets={row.frozenCloseSpreadAssets} />
                          </td>
                          <td data-field="protections" data-label="Protections" className={`px-4 py-3 ${row.activityType === 'Open' ? '' : 'max-sm:hidden'}`}>
                            {row.activityType === 'Open' ? (
                              <OrderProtectionsInlineChecklist protections={row.orderProtections} />
                            ) : (
                              <span className="font-mono text-xs text-content-tertiary">—</span>
                            )}
                          </td>
                        </tr>
                      )
                    })}
                  </tbody>
                </table>
              </div>
            ) : (
              <EmptyState
                title={summary ? 'No matching activity' : 'Trade history awaiting Stage 3 backend'}
                message={
                  summary
                    ? 'No indexed fills or transfers match the active filter for this Trading Account.'
                    : 'Deploy /api/insights/v1/wallets/:address/summary to inspect paginated trade receipts.'
                }
              />
            )}
          </Panel>
        </section>
      ) : null}

      {activeTab === 'protections' ? (
        <section ref={tabPanel} role="tabpanel" aria-labelledby="account-protections-title" className="space-y-4">
          <div className="flex flex-wrap items-baseline justify-between gap-2">
            <h2 id="account-protections-title" className="text-xl font-semibold">
              TP/SL Position Protections
            </h2>
            {summary && summary.protections.indexedThroughBlock !== '0' ? (
              <span className="font-mono text-xs text-content-tertiary">
                Indexed through block{' '}
                {Number(summary.protections.indexedThroughBlock).toLocaleString('en-US')}
              </span>
            ) : null}
          </div>

          <Panel>
            {summaryQuery.isLoading ? (
              <LoadingState rows={3} />
            ) : protections.length > 0 ? (
              <div className="overflow-x-auto">
                <table className="w-full min-w-3xl text-left text-sm">
                  <caption className="sr-only">TP/SL protections for this Trading Account</caption>
                  <thead className="border-b border-brand-border/25 text-xs text-content-tertiary">
                    <tr>
                      <th scope="col" className="px-4 py-3">Protection ID</th>
                      <th scope="col" className="px-4 py-3">Status</th>
                      <th scope="col" className="px-4 py-3">Open Order</th>
                      <th scope="col" className="px-4 py-3">Take Profit (TP)</th>
                      <th scope="col" className="px-4 py-3">Stop Loss (SL)</th>
                      <th scope="col" className="px-4 py-3">Triggered leg</th>
                      <th scope="col" className="px-4 py-3">Updated block</th>
                    </tr>
                  </thead>
                  <tbody>
                    {protections.map((item, idx) => {
                      const p = normalizeAccountProtection(item, String(idx + 1))
                      return (
                        <tr
                          key={`${p.protectionId}-${String(idx)}`}
                          className="border-b border-brand-border/15 last:border-0"
                        >
                          <td className="px-4 py-3 font-mono text-xs">#{p.protectionId}</td>
                          <td className="px-4 py-3">
                            <StatusPill tone={protectionLifecycleTone(p.status)} label={p.status} />
                          </td>
                          <td className="px-4 py-3 font-mono text-xs text-content-secondary">
                            {p.parentOrderId ? `#${p.parentOrderId}` : 'Standalone'}
                          </td>
                          <td className="px-4 py-3 font-mono text-xs tabular-nums">
                            {p.takeProfitTriggerPrice ? (
                              <span className="text-positive">
                                ✓ {formatPrice(p.takeProfitTriggerPrice)}
                              </span>
                            ) : (
                              <span className="text-content-tertiary">○ Not set</span>
                            )}
                          </td>
                          <td className="px-4 py-3 font-mono text-xs tabular-nums">
                            {p.stopLossTriggerPrice ? (
                              <span className="text-negative">
                                ✓ {formatPrice(p.stopLossTriggerPrice)}
                              </span>
                            ) : (
                              <span className="text-content-tertiary">○ Not set</span>
                            )}
                          </td>
                          <td className="px-4 py-3 font-mono text-xs">
                            {p.triggeredLeg ? (
                              <span className="text-content-primary">
                                {p.triggeredLeg}
                                {p.linkedOrderId ? ` (#${p.linkedOrderId})` : ''}
                              </span>
                            ) : (
                              <span className="text-content-tertiary">—</span>
                            )}
                          </td>
                          <td className="px-4 py-3 font-mono text-xs tabular-nums">
                            {p.updatedBlock ? Number(p.updatedBlock).toLocaleString('en-US') : '—'}
                          </td>
                        </tr>
                      )
                    })}
                  </tbody>
                </table>
              </div>
            ) : (
              <EmptyState
                title={summary ? 'No TP/SL protections recorded' : 'Protections awaiting Stage 3 backend'}
                message={
                  summary
                    ? 'This Trading Account has no indexed PositionProtectionBook orders on the current release.'
                    : 'Deploy /api/insights/v1/wallets/:address/summary to inspect TP/SL protection states.'
                }
              />
            )}
          </Panel>
        </section>
      ) : null}

      {activeTab === 'lp' ? (
        <section ref={tabPanel} role="tabpanel" aria-labelledby="account-lp-title" className="space-y-6">
          <div className="flex flex-wrap items-baseline justify-between gap-2">
            <div>
              <h2 id="account-lp-title" className="text-xl font-semibold">
                Attributed LP Vault Shares &amp; Async Requests
              </h2>
              <p className="mt-1 text-xs text-content-tertiary">
                Canonical Senior &amp; Junior ERC-7540 share balances, unclaimed deposit shares, and
                withdrawal escrow
              </p>
            </div>
            <a
              href={withInsightsSource(vaultsAppUrl(chainId))}
              className="text-xs font-semibold text-brand-peach hover:underline"
            >
              Manage LP deposits on Main App ↗
            </a>
          </div>

          <LpPositionValueChart
            balances={lpBalances}
            requestEvents={lpRequestEvents}
            attribution={attributionQuery.data}
            range={lpChartRange}
            onRangeChange={setLpChartRange}
            assetSymbol={assetSymbol}
            loading={attributionQuery.isLoading}
            fetching={attributionQuery.isFetching}
            error={attributionQuery.isError}
          />

          <Panel>
            <div className="flex flex-wrap items-center justify-between gap-2 border-b border-brand-border/15 px-5 py-3 text-xs">
              <span className="font-semibold uppercase tracking-wider text-content-tertiary">
                Attributed share balances
              </span>
              {lpValuationSnapshot ? (
                <span
                  title={`Latest hourly vault snapshot · ${formatUtc(new Date(lpValuationSnapshot.timestamp * 1000).toISOString())}`}
                  className="font-mono text-xs tabular-nums text-content-tertiary"
                >
                  {lpBalances.length > 1 && totalAttributedLpAssets !== null ? (
                    <>
                      Total{' '}
                      <span className="font-semibold text-content-secondary">
                        ≈ {formatAssets(totalAttributedLpAssets)}
                      </span>{' '}
                      ·{' '}
                    </>
                  ) : null}
                  Valued at snapshot block{' '}
                  {Number(lpValuationSnapshot.blockNumber).toLocaleString('en-US')}
                </span>
              ) : attributionQuery.isError && lpBalances.length > 0 ? (
                <span className="font-mono text-xs text-content-tertiary">
                  Share price unavailable
                </span>
              ) : null}
            </div>
            {lpBalances.length > 0 ? (
              <div className="overflow-x-auto">
                <table className="w-full min-w-2xl text-left text-sm">
                  <caption className="sr-only">Attributed Senior and Junior vault share balances</caption>
                  <thead className="border-b border-brand-border/25 text-xs text-content-tertiary">
                    <tr>
                      <th scope="col" className="px-4 py-3">Tranche</th>
                      <th scope="col" className="px-4 py-3">Held shares</th>
                      <th scope="col" className="px-4 py-3">Unclaimed deposit</th>
                      <th scope="col" className="px-4 py-3">Withdrawal escrow</th>
                      <th scope="col" className="px-4 py-3">Total attributed</th>
                      <th scope="col" className="px-4 py-3">Observed block</th>
                    </tr>
                  </thead>
                  <tbody>
                    {lpBalances.map((bal) => {
                      const price = sharePriceForTranche(bal.tranche)
                      return (
                        <tr
                          key={bal.vaultAddress}
                          className="border-b border-brand-border/15 last:border-0"
                        >
                          <td className="px-4 py-3 align-top">
                            <div className="font-semibold">{trancheLabel(bal.tranche)}</div>
                            {price ? (
                              <div className="mt-0.5 font-mono text-xs tabular-nums text-content-tertiary">
                                {formatSharePriceWad(price.sharePriceWad, assetSymbol)}/share
                              </div>
                            ) : null}
                          </td>
                          <td className="px-4 py-3 align-top font-mono text-xs tabular-nums">
                            <VaultShareAmount
                              rawShares={bal.shareBalance}
                              sharePrice={price}
                              assetSymbol={assetSymbol}
                            />
                          </td>
                          <td className="px-4 py-3 align-top font-mono text-xs tabular-nums">
                            <VaultShareAmount
                              rawShares={bal.unclaimedDepositShares}
                              sharePrice={price}
                              assetSymbol={assetSymbol}
                            />
                          </td>
                          <td className="px-4 py-3 align-top font-mono text-xs tabular-nums">
                            <VaultShareAmount
                              rawShares={bal.withdrawalEscrowShares}
                              sharePrice={price}
                              assetSymbol={assetSymbol}
                            />
                          </td>
                          <td className="px-4 py-3 align-top font-mono text-xs font-semibold text-brand-peach tabular-nums">
                            <VaultShareAmount
                              rawShares={bal.totalAttributedShares}
                              sharePrice={price}
                              assetSymbol={assetSymbol}
                              emphasizeValue
                            />
                          </td>
                          <td className="px-4 py-3 align-top font-mono text-xs tabular-nums">
                            {Number(bal.observedBlock).toLocaleString('en-US')}
                          </td>
                        </tr>
                      )
                    })}
                  </tbody>
                </table>
              </div>
            ) : (
              <EmptyState
                title={summary ? 'No attributed LP vault shares' : 'LP balances awaiting Stage 3 backend'}
                message="This address does not currently hold attributed Senior or Junior vault shares on the active release."
              />
            )}
          </Panel>

          <Panel>
            <div className="flex flex-wrap items-center justify-between gap-2 border-b border-brand-border/15 px-5 py-3 text-xs">
              <span className="font-semibold uppercase tracking-wider text-content-tertiary">
                Async deposit &amp; redeem requests ({lpRequestStates.length} states · {lpRequestEvents.length} events)
              </span>
              {lpBalances.length === 0 && lpValuationSnapshot ? (
                <span
                  title={`Latest hourly vault snapshot · ${formatUtc(new Date(lpValuationSnapshot.timestamp * 1000).toISOString())}`}
                  className="font-mono text-xs tabular-nums text-content-tertiary"
                >
                  Valued at snapshot block{' '}
                  {Number(lpValuationSnapshot.blockNumber).toLocaleString('en-US')}
                </span>
              ) : null}
            </div>
            {lpRequestStates.length > 0 ? (
              <div className="overflow-x-auto">
                <table className="w-full min-w-3xl text-left text-sm">
                  <caption className="sr-only">Async LP deposit and redeem request states</caption>
                  <thead className="border-b border-brand-border/25 text-xs text-content-tertiary">
                    <tr>
                      <th scope="col" className="px-4 py-3">Tranche</th>
                      <th scope="col" className="px-4 py-3">Request ID</th>
                      <th scope="col" className="px-4 py-3">Status</th>
                      <th scope="col" className="px-4 py-3">Pending deposit</th>
                      <th scope="col" className="px-4 py-3">Claimable shares</th>
                      <th scope="col" className="px-4 py-3">Pending redeem</th>
                    </tr>
                  </thead>
                  <tbody>
                    {lpRequestStates.map((req) => {
                      const price = sharePriceForTranche(req.tranche)
                      return (
                        <tr
                          key={`${req.vaultAddress}-${req.requestId}`}
                          className="border-b border-brand-border/15 last:border-0"
                        >
                          <td className="px-4 py-3 align-top font-semibold">
                            {trancheLabel(req.tranche)}
                          </td>
                          <td className="px-4 py-3 align-top font-mono text-xs">
                            #{req.requestId}
                          </td>
                          <td className="px-4 py-3 align-top">
                            <StatusPill
                              tone={req.isActive ? 'live' : 'unknown'}
                              label={req.isActive ? 'Active' : 'Settled'}
                            />
                          </td>
                          <td className="px-4 py-3 align-top font-mono text-xs tabular-nums">
                            {formatCompactAssets(req.pendingDepositAssets)}
                          </td>
                          <td className="px-4 py-3 align-top font-mono text-xs tabular-nums">
                            <VaultShareAmount
                              rawShares={req.claimableDepositShares}
                              sharePrice={price}
                              assetSymbol={assetSymbol}
                            />
                          </td>
                          <td className="px-4 py-3 align-top font-mono text-xs tabular-nums">
                            <VaultShareAmount
                              rawShares={req.pendingRedeemShares}
                              sharePrice={price}
                              assetSymbol={assetSymbol}
                            />
                          </td>
                        </tr>
                      )
                    })}
                  </tbody>
                </table>
              </div>
            ) : lpRequestEvents.length > 0 ? (
              <div className="overflow-x-auto">
                <table className="w-full min-w-2xl text-left text-sm">
                  <caption className="sr-only">Recent LP vault request events</caption>
                  <thead className="border-b border-brand-border/25 text-xs text-content-tertiary">
                    <tr>
                      <th scope="col" className="px-4 py-3">Time (UTC)</th>
                      <th scope="col" className="px-4 py-3">Tx</th>
                      <th scope="col" className="px-4 py-3">Tranche</th>
                      <th scope="col" className="px-4 py-3">Event</th>
                      <th scope="col" className="px-4 py-3">Request ID</th>
                    </tr>
                  </thead>
                  <tbody>
                    {lpRequestEvents.map((ev) => (
                      <tr
                        key={`${ev.txHash}-${ev.requestId}-${ev.eventName}`}
                        className="border-b border-brand-border/15 last:border-0"
                      >
                        <td className="px-4 py-3 text-xs text-content-secondary">
                          {formatUtc(ev.occurredAt)}
                        </td>
                        <td className="whitespace-nowrap px-4 py-3">
                          <TxHashLink
                            txHash={ev.txHash}
                            state={{ from: `/wallets/${address}`, fromLabel: `Back to ${traderLabel}` }}
                          />
                        </td>
                        <td className="px-4 py-3 font-semibold">{trancheLabel(ev.tranche)}</td>
                        <td className="px-4 py-3 font-mono text-xs">{ev.eventName}</td>
                        <td className="px-4 py-3 font-mono text-xs">#{ev.requestId}</td>
                      </tr>
                    ))}
                  </tbody>
                </table>
              </div>
            ) : (
              <EmptyState
                title="No LP request history"
                message="No Senior or Junior async deposit/redeem requests have been indexed for this address."
              />
            )}
          </Panel>
        </section>
      ) : null}

      {activeTab === 'events' ? (
        <div ref={tabPanel} role="tabpanel">
          <OnchainEventTrace
            title="On-chain event log"
            subtitle="Raw indexed contract logs emitted for this Trading Account across Perps, PositionProtectionBook, and LP vaults"
            events={walletEventsQuery.data?.events ?? []}
            isLoading={walletEventsQuery.isLoading}
            isError={walletEventsQuery.isError}
            awaitingDeploy={isEndpointNotDeployed(walletEventsQuery.error)}
            errorMessage={walletEventsQuery.error?.message}
            onRetry={() => void walletEventsQuery.refetch()}
            hideAccountColumn
            filters={WALLET_EVENT_SOURCE_TABS}
            activeFilter={walletEventSource}
            onFilterChange={setWalletEventSource}
            pageSize={walletEventPagination.pageSize}
            page={walletEventPagination.page}
            hasMore={Boolean(
              walletEventsQuery.data?.hasMore && walletEventsQuery.data.nextCursor,
            )}
            isFetchingPage={walletEventsQuery.isFetching && !walletEventsQuery.isLoading}
            onPrevPage={walletEventPagination.goPrev}
            onNextPage={() => {
              walletEventPagination.goNext(walletEventsQuery.data?.nextCursor)
            }}
            onFirstPage={walletEventPagination.goFirst}
            fromPath={`/wallets/${address}?tab=events`}
            fromLabel={`Back to ${traderLabel}`}
            emptyTitle="No on-chain events recorded"
            emptyMessage="No indexed Perps, TP/SL protection, or LP vault logs match this filter for this Trading Account."
            caption="Raw on-chain contract events for this Trading Account"
          />
        </div>
      ) : null}

      {activeTab === 'divisions' ? (
        <section ref={tabPanel} role="tabpanel" aria-labelledby="account-divisions-history-title" className="space-y-4">
          <h2 id="account-divisions-history-title" className="text-xl font-semibold">
            Published Divisions history
          </h2>

          {divisionsHistory.length > 0 ? (
            <Panel>
              <div className="overflow-x-auto">
                <table className="w-full min-w-3xl text-left text-sm">
                  <caption className="sr-only">Historical published Divisions weeks</caption>
                  <thead className="border-b border-brand-border/25 text-xs text-content-tertiary">
                    <tr>
                      <th scope="col" className="px-4 py-3">Week ending</th>
                      <th scope="col" className="px-4 py-3">Rank</th>
                      <th scope="col" className="px-4 py-3">Tier</th>
                      <th scope="col" className="px-4 py-3">Movement</th>
                      <th scope="col" className="px-4 py-3">Weekly PnL</th>
                      <th scope="col" className="px-4 py-3">Active days</th>
                      <th scope="col" className="px-4 py-3">Qualifying</th>
                    </tr>
                  </thead>
                  <tbody>
                    {divisionsHistory.map((week) => (
                      <tr
                        key={week.weekStart}
                        className="border-b border-brand-border/15 last:border-0"
                      >
                        <td className="px-4 py-3 text-xs text-content-secondary">
                          {week.weekClosesAt ? formatUtc(week.weekClosesAt) : String(week.weekStart)}
                        </td>
                        <td className="px-4 py-3 font-mono tabular-nums">
                          {week.rank !== null ? `#${String(week.rank)}` : '—'}
                        </td>
                        <td className="px-4 py-3 font-semibold capitalize">
                          {week.tier ?? '—'}
                        </td>
                        <td className="px-4 py-3 text-xs capitalize text-content-secondary">
                          {week.movement ?? '—'}
                        </td>
                        <td className="px-4 py-3 font-mono text-xs">
                          {week.weeklyPnlAssets ? <Pnl value={week.weeklyPnlAssets} /> : '—'}
                        </td>
                        <td className="px-4 py-3 font-mono tabular-nums">
                          {week.activeDays ?? '—'}
                        </td>
                        <td className="px-4 py-3">
                          <StatusPill
                            tone={week.qualifying ? 'ready' : 'unknown'}
                            label={week.qualifying ? 'Qualifying' : 'Non-qualifying'}
                          />
                        </td>
                      </tr>
                    ))}
                  </tbody>
                </table>
              </div>
            </Panel>
          ) : awarded && publication ? (
            <Panel>
              <div className="border-b border-brand-border/15 px-5 py-3 text-xs text-content-tertiary">
                Last published week ending {formatUtc(publication.week.closesAt)} · Published{' '}
                {formatUtc(publication.publishedAt)}
              </div>
              <dl className="grid grid-cols-1 divide-y divide-brand-border/15 sm:grid-cols-2 sm:max-lg:[&>div:nth-child(even)]:border-l lg:grid-cols-4 lg:divide-x lg:divide-y-0">
                <Metric label="Final rank">{awarded.rank ?? '—'}</Metric>
                <Metric label="Weekly return">
                  {formatReturn(awarded.weeklyPnlAssets, awarded.adjustedEquityAssets)}
                </Metric>
                <Metric label="Weekly PnL">
                  <Pnl value={awarded.weeklyPnlAssets} />
                </Metric>
                <Metric label="Active days">{awarded.activeDays}</Metric>
              </dl>
            </Panel>
          ) : (
            <Panel>
              <EmptyState
                title="No published Divisions history yet"
                message="Completed weekly Divisions standings for this Trading Account will appear here after weekly publication."
              />
            </Panel>
          )}
        </section>
      ) : null}

      {activeTab === 'referrals' ? (
        <section role="tabpanel" aria-label="Wallet referrals" className="space-y-6">
          {walletReferralsQuery.isLoading ? (
            <Panel className="p-6">
              <LoadingState rows={4} />
            </Panel>
          ) : walletReferralsQuery.isError ? (
            <Panel className="p-6">
              <ErrorState
                title="Referral data unavailable"
                message="Could not load verified referral records for this Trading Account."
                onRetry={() => { void walletReferralsQuery.refetch() }}
              />
            </Panel>
          ) : walletReferrals ? (
            <>
              <Panel className="p-5 sm:p-6">
                <div className="flex flex-wrap items-baseline justify-between gap-2">
                  <h2 className="text-xl font-semibold">Referred by</h2>
                  <Link
                    to="/referrals"
                    className="font-mono text-xs font-semibold text-brand-peach hover:underline"
                  >
                    Open Referral Program →
                  </Link>
                </div>
                {walletReferrals.referredBy ? (
                  <div className="mt-4 flex flex-wrap items-center justify-between gap-4 border border-brand-border/25 bg-app-bg/60 p-4">
                    <div className="flex flex-wrap items-center gap-3">
                      <TraderIdentity
                        address={walletReferrals.referredBy.tradingAccount}
                        discordUsername={walletReferrals.referredBy.discordUsername}
                        to={`/wallets/${walletReferrals.referredBy.tradingAccount}?tab=referrals`}
                        avatarSize="detail"
                      />
                      {walletReferrals.referredBy.partnerLabel ? (
                        <StatusPill tone="live" label={walletReferrals.referredBy.partnerLabel} />
                      ) : null}
                      {walletReferrals.referredBy.currentTier ? (
                        <CurrentBadge
                          tier={walletReferrals.referredBy.currentTier}
                          loading={false}
                          unavailable={false}
                        />
                      ) : null}
                    </div>
                    <div className="space-y-0.5 text-right font-mono text-xs text-content-secondary">
                      <div>
                        Code:{' '}
                        <span className="font-semibold text-brand-peach">
                          {walletReferrals.referredBy.code}
                        </span>
                      </div>
                      <div className="text-content-tertiary">
                        Verified {formatUtc(walletReferrals.referredBy.assignedAt)}
                      </div>
                    </div>
                  </div>
                ) : (
                  <p className="mt-3 text-sm text-content-secondary">
                    Direct signup — no verified referrer assigned.
                  </p>
                )}
              </Panel>

              <Panel className="space-y-4 p-5 sm:p-6">
                <div className="flex flex-wrap items-center justify-between gap-2">
                  <h2 className="text-xl font-semibold">Affiliate profile &amp; referred traders</h2>
                  {walletReferrals.affiliate.codes.length === 0 ? (
                    <Link
                      to="/referrals"
                      className="border border-brand-peach/50 bg-brand-peach/10 px-3 py-1.5 text-xs font-semibold text-brand-peach hover:border-brand-peach hover:bg-brand-peach/20"
                    >
                      {walletReferrals.affiliate.eligible
                        ? 'Generate affiliate link →'
                        : 'Silver+ unlocks referrals →'}
                    </Link>
                  ) : null}
                </div>

                {walletReferrals.affiliate.codes.length > 0 ? (
                  <div className="space-y-2.5">
                    {walletReferrals.affiliate.codes.map((code) => {
                      const primaryLink = buildAffiliateLinks(code.code, chainId)[0]
                      return (
                        <div
                          key={code.code}
                          className="flex flex-wrap items-center justify-between gap-3 border border-brand-border/25 bg-app-bg/60 px-4 py-2.5"
                        >
                          <div className="flex min-w-0 flex-wrap items-center gap-2">
                            <span className="break-all font-mono text-sm font-semibold text-brand-peach">
                              {code.code}
                            </span>
                            <CopyButton value={code.code} />
                            {code.source === 'partner' ? (
                              <StatusPill
                                tone="live"
                                label={code.partnerLabel ? `Partner · ${code.partnerLabel}` : 'Partner'}
                              />
                            ) : null}
                            {!code.active ? <StatusPill tone="blocked" label="Paused" /> : null}
                          </div>
                          {code.active ? (
                            <div className="flex min-w-0 items-center gap-2 font-mono text-xs text-content-secondary">
                              <span className="truncate" title={primaryLink.url}>{primaryLink.url}</span>
                              <CopyButton value={primaryLink.url} />
                            </div>
                          ) : null}
                        </div>
                      )
                    })}
                  </div>
                ) : null}

                <dl className="grid grid-cols-1 divide-y divide-brand-border/15 border border-brand-border/20 sm:grid-cols-3 sm:divide-x sm:divide-y-0">
                  <Metric label="Active referred traders">
                    <span className="text-positive">
                      {walletReferrals.affiliate.activeReferred.toLocaleString()}
                    </span>
                  </Metric>
                  <Metric label="Total verified referrals">
                    {walletReferrals.affiliate.totalReferred.toLocaleString()}
                  </Metric>
                  <Metric label="Divisions ranked referees">
                    {walletReferrals.affiliate.rankedReferred.toLocaleString()}
                  </Metric>
                </dl>

                {walletReferrals.referrals.items.length > 0 ? (
                  <div className="overflow-x-auto border border-brand-border/20">
                    <table className="w-full text-left text-sm">
                      <caption className="sr-only">Verified referred traders for this account</caption>
                      <thead className="border-b border-brand-border/25 text-xs text-content-tertiary">
                        <tr>
                          <th scope="col" className="px-4 py-3">Referred Trader</th>
                          <th scope="col" className="px-4 py-3">Badge</th>
                          <th scope="col" className="px-4 py-3">Status</th>
                          <th scope="col" className="px-4 py-3">Code</th>
                          <th scope="col" className="px-4 py-3 text-right">Verified</th>
                        </tr>
                      </thead>
                      <tbody>
                        {walletReferrals.referrals.items.map((ref) => (
                          <tr
                            key={`${ref.tradingAccount}-${ref.code}`}
                            className="border-b border-brand-border/15 last:border-0 hover:bg-surface-raised/40"
                          >
                            <td className="px-4 py-3">
                              <TraderIdentity
                                address={ref.tradingAccount}
                                discordUsername={ref.discordUsername}
                                to={`/wallets/${ref.tradingAccount}?tab=referrals`}
                              />
                            </td>
                            <td className="px-4 py-3">
                              <CurrentBadge
                                tier={ref.currentTier ?? undefined}
                                loading={false}
                                unavailable={false}
                              />
                            </td>
                            <td className="px-4 py-3">
                              <StatusPill
                                tone={ref.hasTraded ? 'live' : 'ready'}
                                label={ref.hasTraded ? 'Active Trader' : 'Signed Terms'}
                              />
                            </td>
                            <td className="px-4 py-3 font-mono text-xs text-content-secondary">
                              {ref.code}
                            </td>
                            <td className="px-4 py-3 text-right font-mono text-xs text-content-tertiary">
                              {formatUtc(ref.assignedAt)}
                            </td>
                          </tr>
                        ))}
                      </tbody>
                    </table>
                    {walletReferrals.referrals.total > 25 ? (
                      <div className="flex items-center justify-between border-t border-brand-border/20 px-4 py-3 text-xs text-content-secondary">
                        <span>
                          Showing {referralPage * 25 + 1}–
                          {Math.min((referralPage + 1) * 25, walletReferrals.referrals.total)} of{' '}
                          {walletReferrals.referrals.total}
                        </span>
                        <div className="flex items-center gap-2">
                          <button
                            type="button"
                            disabled={referralPage === 0}
                            onClick={() => { setReferralPage((p) => Math.max(0, p - 1)) }}
                            className="border border-brand-border/30 px-2.5 py-1 font-semibold hover:border-brand-peach disabled:opacity-40"
                          >
                            Previous
                          </button>
                          <button
                            type="button"
                            disabled={(referralPage + 1) * 25 >= walletReferrals.referrals.total}
                            onClick={() => { setReferralPage((p) => p + 1) }}
                            className="border border-brand-border/30 px-2.5 py-1 font-semibold hover:border-brand-peach disabled:opacity-40"
                          >
                            Next
                          </button>
                        </div>
                      </div>
                    ) : null}
                  </div>
                ) : (
                  <EmptyState
                    title="No referred traders yet"
                    message="Verified Trading Accounts onboarded through this account's referral code(s) will appear here."
                  />
                )}
              </Panel>
            </>
          ) : null}
        </section>
      ) : null}
    </div>
  )
}

function parseUnsignedBigInt(raw: string | null | undefined): bigint {
  return raw != null && /^\d+$/.test(raw) ? BigInt(raw) : 0n
}

function CollateralAllocationBar({
  freeAssets,
  positionMarginAssets,
  committedOrderAssets,
  otherLockedAssets,
}: {
  freeAssets: string
  positionMarginAssets: string
  committedOrderAssets: string
  otherLockedAssets: bigint
}) {
  const free = parseUnsignedBigInt(freeAssets)
  const posMargin = parseUnsignedBigInt(positionMarginAssets)
  const orderMargin = parseUnsignedBigInt(committedOrderAssets)
  const other = otherLockedAssets > 0n ? otherLockedAssets : 0n
  const total = free + posMargin + orderMargin + other

  const buckets = [
    { id: 'free', label: 'Free collateral', value: free, color: 'bg-chart-blue' },
    { id: 'position', label: 'Position margin', value: posMargin, color: 'bg-chart-violet' },
    { id: 'orders', label: 'Committed orders', value: orderMargin, color: 'bg-chart-gold' },
    { id: 'locked', label: 'Bounty & locked', value: other, color: 'bg-chart-slate' },
  ].filter((b) => b.value > 0n)

  const usedPct =
    total > 0n ? ((Number(posMargin + orderMargin + other) / Number(total)) * 100).toFixed(1) : null

  return (
    <div
      aria-label="Collateral allocation"
      className="border-b border-brand-border/15 bg-app-bg/45 px-5 py-3"
    >
      <div className="flex items-center justify-between gap-2 text-xs">
        <span className="text-content-secondary">Collateral utilization</span>
        <span className="font-mono text-content-primary">
          {usedPct !== null ? `${usedPct}% locked` : 'No collateral'}
        </span>
      </div>
      <div className="mt-2 flex h-2 w-full overflow-hidden bg-surface-raised">
        {total > 0n
          ? buckets.map((bucket) => {
              const pct = (Number(bucket.value) / Number(total)) * 100
              return (
                <div
                  key={bucket.id}
                  title={`${bucket.label}: ${formatAssets(bucket.value.toString())} (${pct.toFixed(1)}%)`}
                  className={`h-full ${bucket.color}`}
                  style={{ width: `${Math.max(pct, 1).toFixed(2)}%` }}
                />
              )
            })
          : null}
      </div>
      {buckets.length > 0 ? (
        <div className="mt-2.5 flex flex-wrap gap-x-4 gap-y-1 text-xs text-content-secondary">
          {buckets.map((bucket) => {
            const pct = total > 0n ? ((Number(bucket.value) / Number(total)) * 100).toFixed(1) : '0.0'
            return (
              <span key={bucket.id} className="inline-flex items-center gap-1.5">
                <span aria-hidden="true" className={`inline-block h-2 w-2 ${bucket.color}`} />
                <span>{bucket.label}</span>
                <span className="font-mono text-content-tertiary">{pct}%</span>
              </span>
            )
          })}
        </div>
      ) : null}
    </div>
  )
}

function LinkedFill({ address, id }: { address: string; id: string }) {
  const [hash, log] = id.split(':')
  const valid = isValidTradeIdParam(id)
  const tx = useTransaction(valid ? hash : undefined)
  if (valid && tx.isLoading) return <LoadingState rows={3} />
  const match = valid && tx.data && selectTransactionEvent(tx.data.events, log)
  if (match && match.account.toLowerCase() === address.toLowerCase() && match.txHash.toLowerCase() === hash.toLowerCase() &&
    ['Open', 'Close'].includes(match.activityType)) {
    return <Navigate to={`/tx/${hash.toLowerCase()}?log=${log}`} replace />
  }
  if (valid && !match) return <LegacyWalletFill id={id} address={address} />
  return <MissingFill />
}

// Some older wallet links predate the transaction index. Resolve the exact row
// from the same 50-record window as the preview, without showing the account.
function LegacyWalletFill({ address, id }: { address: string; id: string }) {
  const summary = useWalletSummary(address)
  if (summary.isLoading) return <LoadingState rows={3} />
  const data = summary.data?.account.toLowerCase() === address.toLowerCase() && walletFill(summary.data, id)
  if (!data) return <MissingFill />
  return (
    <div className="space-y-4">
      <h1 className="text-xl font-semibold">Trade receipt</h1>
      <SharedSelection card={{ id, data, label: 'Wallet activity' }} unavailable="Trade receipt unavailable" />
      <p className="text-sm text-content-secondary">The transaction detail is unavailable. This receipt comes from wallet activity.</p>
    </div>
  )
}

function MissingFill() {
  return <EmptyState pageHeading title="Trade receipt unavailable" message="No matching fill was found for this account." />
}

export function AccountPage() {
  const [params] = useSearchParams()
  const { address } = useParams()
  if (!address || !isWalletAddress(address)) {
    return (
      <div className="space-y-6">
        <PageBreadcrumbBar
          items={[
            { label: 'Markets', to: '/execution' },
            { label: 'Invalid address' },
          ]}
        />
        <Panel>
          <EmptyState
            title="Invalid Trading Account address"
            message="Enter a 42-character 0x Trading Account address in the header search bar."
          />
        </Panel>
      </div>
    )
  }
  const trade = params.get('trade')
  if (trade != null) return <LinkedFill id={trade} address={address} />
  return <TradingAccountInspector address={address} />
}
