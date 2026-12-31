import { useCatalog } from '../i18n'
import results from '../i18n/results/en.json'
import { useRegistry } from '../i18n/registry'
import { type Messages, useMessages } from '../i18n/wallet'
import { useState } from 'react'
import { Link, Navigate, useParams, useSearchParams } from 'react-router-dom'
import {
  REFERRAL_PAGE_SIZE,
  InsightsApiError,
  accountActivityToProtocolTrade,
  buildAffiliateLinks,
  enrichBalanceHistory,
  extractLatestVaultSharePrices,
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
import { AnalyticsPage } from '../components/AnalyticsPage'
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
import { ReferralPagination } from '../components/ReferralPagination'
import { historyTierId } from '../divisions/rules'
import { CurrentBadge } from '../divisions/CurrentBadge'
import { useDivisions, useLiveDivisions } from '../divisions/query'
import { usePanelSlide } from '../hooks/usePanelSlide'
import { useProtocolContext } from '../hooks/useProtocolContext'
import { resolvePerpsChain, vaultsAppUrl, withInsightsSource } from '../utils/chain'
import { isWalletAddress, shortAddress } from '../utils/format'
import '../components/wallet-activity.css'
import { SlidingGroup } from '../components/SlidingGroup'

type InspectorTab = 'overview' | 'exposure' | 'trades' | 'protections' | 'lp' | 'events' | 'divisions' | 'referrals'
type ActivityFilter = 'all' | 'Open' | 'Close' | 'Liquidated' | 'other'

function getWalletEventSourceTabs(i18n: Messages): readonly { id: WalletEventSourceFilter; label: string }[] {
  return [
    { id: 'all', label: i18n.t('analytics.all') },
    { id: 'perps', label: i18n.t('wallet.perps') },
    { id: 'protection', label: i18n.t('analytics.tpSlProtections') },
    { id: 'vault', label: i18n.t('analytics.lpVaults') },
  ]
}

function isEndpointNotDeployed(error: unknown): boolean {
  return error instanceof InsightsApiError && error.status === 404
}

function activityTone(activityType: string): StatusTone {
  return activityType === 'Liquidated' ? 'blocked' : 'info'
}

function trancheLabel(i18n: Messages, tranche: 'senior' | 'junior' | 'unknown'): string {
  if (tranche === 'senior') return i18n.t('analytics.seniorVault')
  if (tranche === 'junior') return i18n.t('analytics.juniorVault')
  return i18n.t('analytics.vault')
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
  const i18n = useMessages()
  const formattedShares = i18n.fmt.formatVaultShares(rawShares)
  const hasPositiveShares = /^\d+$/.test(rawShares) && BigInt(rawShares) > 0n
  const rawAssets =
    hasPositiveShares && sharePrice ? vaultSharesToAssets(rawShares, sharePrice.sharePriceWad) : null
  const formattedAssets = rawAssets !== null ? i18n.fmt.formatAssets(rawAssets) : null
  const valueTooltip =
    sharePrice && formattedAssets
      ? i18n.t('wallet.estimatedAtShareSnapshotBlock', {
          sharePriceWad: i18n.fmt.formatSharePriceWad(sharePrice.sharePriceWad, assetSymbol),
          blockNumber: i18n.fmt.number(BigInt(sharePrice.blockNumber)),
        })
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
  const walletEventPagination = useEventCursorPagination(`${address.toLowerCase()}:${walletEventSource}`)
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
  const { t: result } = useCatalog(results)
  const i18n = useMessages(summary?.network.settlementAssetSymbol ?? exposure?.network.settlementAssetSymbol)
  const registry = useRegistry(i18n.assetSymbol)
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
  const assetSymbol = i18n.assetSymbol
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
    ? i18n.t('wallet.awaitingStage3BackendDeploy')
    : summaryQuery.isError
      ? i18n.t('wallet.accountSummaryUnavailable')
      : summary
        ? summary.ledgerAvailable
          ? position?.liquidatable
            ? i18n.t('wallet.positionLiquidatable')
            : i18n.t('wallet.liveAccountTelemetry')
          : i18n.t('wallet.liveLedgerRpcUnavailable')
        : i18n.t('wallet.loadingTradingAccount')

  const [referralPage, setReferralPage] = useState(0)
  const walletReferralsQuery = useWalletReferrals(address, {
    limit: REFERRAL_PAGE_SIZE,
    offset: referralPage * REFERRAL_PAGE_SIZE,
  })
  const walletReferrals = walletReferralsQuery.data

  const tabs: { id: InspectorTab; label: string; count?: number }[] = [
    { id: 'overview', label: i18n.t('wallet.overview') },
    {
      id: 'exposure',
      label: i18n.t('analytics.exposure'),
      count: exposure?.summary.totalPositions,
    },
    { id: 'trades', label: i18n.t('wallet.trades'), count: summary?.activity.length },
    { id: 'protections', label: i18n.t('analytics.protections'), count: protections.length },
    {
      id: 'lp',
      label: i18n.t('analytics.lpVaults'),
      count: lpBalances.length + lpRequestStates.filter((r) => r.isActive).length,
    },
    {
      id: 'events',
      label: i18n.t('analytics.events'),
      count: walletEventsQuery.data?.events.length,
    },
    { id: 'divisions', label: i18n.t('wallet.divisions'), count: divisionsHistory.length || (awarded ? 1 : 0) },
    {
      id: 'referrals',
      label: i18n.t('wallet.referrals'),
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
        <EmptyState
          pageHeading
          title={i18n.t('wallet.openPositionUnavailable')}
          message={i18n.t('wallet.theSelectedPositionIsClosedOr')}
        />
        {requestedPosition && /^[a-zA-Z0-9_:-]{1,100}$/.test(requestedPosition) && (
          <Link
            className="action-target px-4 text-interactive underline"
            to={`/wallets/${address}/positions/${encodeURIComponent(requestedPosition)}`}
          >
            {i18n.t('wallet.viewPositionLifecycle')}
          </Link>
        )}
      </Panel>
    )
  }

  return (
    <AnalyticsPage assetSymbol={i18n.assetSymbol} className="space-y-6 sm:space-y-8">
      <PageBreadcrumbBar
        items={[{ label: i18n.t('analytics.markets'), to: '/execution' }, { label: traderLabel }]}
        rightSlot={
          <WalletPerspectiveSwitcher
            address={address}
            smartAccountAddress={summary?.identity.smartWalletAddress}
            active="wallet"
          />
        }
      />

      <DataFreshnessBanner
        loading={summaryQuery.isLoading}
        networkName={chain.name}
        isTestnet={chain.isTestnet}
        releaseVersion={releaseVersion}
        blockNumber={protocol.blockNumber}
        observedAt={summary?.observedAt ?? protocol.observedAt}
        tone={bannerTone}
        statusLabel={bannerLabel}
        note={i18n.t('wallet.directTradingAccountLookupReadOnly')}
      />

      <header className="flex flex-col items-start justify-between gap-4 border border-brand-border/25 bg-surface-panel p-4 sm:flex-row sm:p-6">
        <div className="min-w-0 max-w-full">
          <div className="flex flex-wrap items-center gap-2">
            <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
              {i18n.t('wallet.publicTradingAccountInspector')}
            </p>
            <span className="border border-brand-border/25 bg-app-bg px-2 py-0.5 font-mono text-xs text-content-secondary">
              {chain.name}
            </span>
            {summary?.identity.isDivisionsLinked ? (
              <StatusPill tone="live" label={i18n.t('wallet.discordLinked')} />
            ) : null}
            {walletReferrals &&
            (walletReferrals.affiliate.codes.length > 0 || walletReferrals.affiliate.totalReferred > 0) ? (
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
                  label={i18n.t('wallet.referrerReferred', {
                    totalReferred: i18n.fmt.number(walletReferrals.affiliate.totalReferred),
                  })}
                />
              </button>
            ) : null}
          </div>
          <div className="mt-3 flex items-center gap-3">
            <AddressAvatar address={address} size="detail" className="shrink-0" />
            <h1 dir="ltr" className="break-all text-2xl font-semibold sm:text-4xl">
              {handle ? `@${handle.replace(/^@/, '')}` : shortAddress(address)}
            </h1>
          </div>
          <div className="mt-2 flex flex-wrap items-center gap-1.5">
            <p dir="ltr" className="break-all font-mono text-xs text-content-secondary sm:text-sm">
              {address}
            </p>
            <CopyButton value={address} />
            <ArbiscanButton kind="address" value={address} chainId={chainId} />
          </div>
          {linkedSmartWallet ? (
            <div className="mt-2.5 flex flex-wrap items-center gap-2 border border-brand-border/25 bg-app-bg/60 px-3 py-2 font-mono text-xs">
              <span className="text-content-tertiary">{i18n.t('wallet.smartWalletKernelV4')}</span>
              <Link to={`/wallets/${linkedSmartWallet}`} className="break-all text-brand-peach hover:underline">
                {shortAddress(linkedSmartWallet)}
              </Link>
              <CopyButton value={linkedSmartWallet} />
              <Link
                to={`/wallets/${linkedSmartWallet}`}
                className="border border-brand-border/30 px-2 py-0.5 text-xs text-content-secondary hover:border-brand-peach/50 hover:text-brand-peach"
              >
                {i18n.t('wallet.marginLedger')}
              </Link>
              <Link
                to={`/trading-accounts/${linkedSmartWallet}`}
                className="border border-brand-border/30 px-2 py-0.5 text-xs text-content-secondary hover:border-brand-peach/50 hover:text-brand-peach"
              >
                {i18n.t('wallet.kernelV4Ops')}
              </Link>
            </div>
          ) : null}
          {linkedOwner ? (
            <div className="mt-2 flex flex-wrap items-center gap-1.5 font-mono text-xs text-content-tertiary">
              <span>{i18n.t('wallet.ownerWallet')}</span>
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
              <span>{i18n.t('wallet.referredBy')}</span>
              <Link
                dir="auto"
                to={`/wallets/${walletReferrals.referredBy.tradingAccount}?tab=referrals`}
                className="font-semibold text-brand-peach hover:underline"
              >
                {walletReferrals.referredBy.partnerLabel ??
                  (walletReferrals.referredBy.discordUsername
                    ? `@${walletReferrals.referredBy.discordUsername.replace(/^@/, '')}`
                    : shortAddress(walletReferrals.referredBy.tradingAccount))}
              </Link>
              <span dir="ltr" className="border border-brand-border/25 bg-app-bg px-1.5 py-0.5 text-xs text-content-secondary">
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
            <p className="text-xs text-content-tertiary">{i18n.t('wallet.currentDivisionsBadge')}</p>
            <CurrentBadge
              tier={awarded?.tier}
              loading={publicationQuery.isLoading}
              unavailable={publicationQuery.isError && !publication}
            />
          </div>
        </div>
      </header>
      {linkedPosition && (
        <SharedSelection card={positionOption} unavailable={i18n.t('wallet.theSelectedPositionIsNoLonger')} />
      )}

      {pinnedContract ? (
        <div
          role="status"
          className="flex flex-wrap items-center justify-between gap-3 border border-brand-peach/40 bg-brand-peach/10 px-4 py-3 text-sm"
        >
          <p className="text-content-primary">
            <strong className="text-brand-peach">{i18n.t('wallet.pinnedProtocolContract')}</strong>{' '}
            <span className="font-mono font-semibold">{pinnedContract.name}</span> —{' '}
            <span className="text-content-secondary">{registry.role(pinnedContract)}</span>
          </p>
          <Link
            to={`/protocol/contracts/${pinnedContract.key}`}
            className="shrink-0 border border-brand-peach bg-brand-peach px-3 py-1.5 font-mono text-xs font-semibold text-app-bg transition-colors hover:bg-brand-peach/90 hover:text-on-accent"
          >
            {i18n.t('wallet.openSmartContractPage')}
          </Link>
        </div>
      ) : null}

      {awaitingDeploy ? (
        <div
          role="status"
          className="border border-brand-yellow/40 bg-brand-yellow/10 px-4 py-3 text-sm text-brand-yellow"
        >
          <strong>{i18n.t('wallet.connectedBackendDoesNotServeStage')}</strong>
          {i18n.rich('wallet.visitTheForWeeklyCompetitionStandings', {
            link: (
              <Link to={`/divisions/wallets/${address}`} className="text-brand-peach underline">
                {i18n.t('wallet.divisionsScorecard')}
              </Link>
            ),
            code: (
              <code className="wrap-anywhere font-mono text-xs">{'/api/insights/v1/wallets/:address/summary'}</code>
            ),
          })}
        </div>
      ) : null}

      <section aria-labelledby="account-kpis-title">
        <h2 id="account-kpis-title" className="sr-only">
          {i18n.t('wallet.tradingAccountHeadlineMetrics')}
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
                    {i18n.t('wallet.netAccountEquity')}
                  </p>
                  <p className="mt-1 font-mono text-3xl font-bold tracking-tight tabular-nums text-content-primary sm:text-4xl">
                    {ledger
                      ? i18n.fmt.formatAssets(ledger.accountEquityAssets)
                      : i18n.t('analytics.unit.unavailable')}
                  </p>
                  <p className="mt-1 font-mono text-xs text-content-tertiary">
                    {ledger
                      ? i18n.t('wallet.freeCollateralPendingOrders', {
                          freeSettlementAssets: i18n.fmt.formatCompactAssets(ledger.freeSettlementAssets),
                          pendingOrderCount: i18n.fmt.number(ledger.pendingOrderCount),
                        })
                      : i18n.t('wallet.liveCfdengineaccountlensRead')}
                  </p>
                  {walletTokenBalance !== null ? (
                    <p className="mt-1 font-mono text-xs text-content-secondary">
                      {i18n.rich('wallet.walletBalanceOutsidePerps', {
                        value: (
                          <span className="font-semibold text-content-primary">
                            {i18n.fmt.formatAssets(walletTokenBalance)}
                          </span>
                        ),
                      })}
                    </p>
                  ) : null}
                </div>

                <div className="text-left font-mono sm:text-right">
                  <p className="text-xs text-content-tertiary">{i18n.t('wallet.openPosition')}</p>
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
                        ? `${i18n.code(position.side.toUpperCase())} · ${i18n.fmt.formatPlxyQuantity(position.size)}`
                        : i18n.t('analytics.flat')
                      : i18n.t('analytics.unit.unavailable')}
                  </p>
                  <p className="mt-0.5 text-xs text-content-tertiary">
                    {position
                      ? i18n.t('wallet.entryMargin', {
                          entryPrice: i18n.fmt.formatPrice(position.entryPrice),
                          marginAssets: i18n.fmt.formatCompactAssets(position.marginAssets),
                          state: position.liquidatable ? i18n.t('wallet.liquidatable') : '',
                        })
                      : ledger
                        ? i18n.t('wallet.noActivePerpetualPosition')
                        : i18n.t('wallet.positionSizeEntryLiquidationStatus')}
                  </p>
                </div>
              </div>

              <dl className="grid grid-cols-1 divide-y divide-brand-border/15 border-t border-brand-border/20 bg-app-bg/35 sm:grid-cols-2 sm:divide-x sm:divide-y-0">
                <div className="px-4 py-3 sm:px-6">
                  <dt className="text-xs text-content-tertiary">
                    {i18n.t('wallet.directionalRealizedPnl', {
                      releaseVersion: releaseVersion ?? i18n.t('wallet.current'),
                    })}
                  </dt>
                  <dd className="mt-1 font-mono text-xl font-bold tabular-nums">
                    {perf ? (
                      <Pnl value={perf.realizedPnlAssets} />
                    ) : (
                      <span className="text-sm font-normal text-content-tertiary">
                        {i18n.t('analytics.unit.unavailable')}
                      </span>
                    )}
                  </dd>
                  <dd className="mt-0.5 font-mono text-xs text-content-tertiary">
                    {perf
                      ? i18n.t('wallet.fillsOpenCloseLiq', {
                          totalTrades: perf.totalTrades,
                          opensCount: perf.opensCount,
                          closesCount: perf.closesCount,
                          liquidationsCount: i18n.fmt.number(perf.liquidationsCount),
                        })
                      : i18n.t('wallet.releaseScopedRealizedPnl')}
                  </dd>
                </div>
                <div className="px-4 py-3 sm:px-6">
                  <dt className="text-xs text-content-tertiary">
                    {i18n.t('wallet.tradingVolume', { releaseVersion: releaseVersion ?? i18n.t('wallet.current') })}
                  </dt>
                  <dd className="mt-1 font-mono text-xl font-bold tabular-nums text-content-primary">
                    {perf ? (
                      i18n.fmt.formatCompactAssets(perf.volumeAssets)
                    ) : (
                      <span className="text-sm font-normal text-content-tertiary">
                        {i18n.t('analytics.unit.unavailable')}
                      </span>
                    )}
                  </dd>
                  <dd className="mt-0.5 font-mono text-xs text-content-tertiary">
                    {perf
                      ? i18n.t('wallet.activeDayCount', {
                          activeDays: perf.activeDays,
                          count: lpBalances.length,
                          state:
                            totalAttributedLpAssets && BigInt(totalAttributedLpAssets) > 0n
                              ? ` (≈ ${i18n.fmt.formatCompactAssets(totalAttributedLpAssets)})`
                              : '',
                        })
                      : i18n.t('wallet.notionalVolumeLpVaultHoldings')}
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
                      ? i18n.t('analytics.liquidatableNow')
                      : walletFadRisk.dangerStatus === 'would_liquidate_at_fad'
                        ? i18n.t('analytics.wouldLiquidateAtFad')
                        : walletFadRisk.dangerStatus === 'critical'
                          ? i18n.t('wallet.fadCritical05')
                          : i18n.t('wallet.fadAtRisk15')
                  }
                />
                <strong className="text-sm font-semibold">
                  {fadCalendar.fadWindow
                    ? i18n.t('wallet.fadElevatedMarginWindowIsActive')
                    : fadCalendar.secondsUntilNextFad != null
                      ? i18n.t('wallet.nextFadWindowStartsIn', {
                          secondsUntilNextFad: i18n.fmt.formatDurationCompact(fadCalendar.secondsUntilNextFad),
                        })
                      : i18n.t('wallet.upcomingFadElevatedMarginWindow')}
                </strong>
              </div>
              <p className="font-mono text-xs text-content-secondary">
                {i18n.rich('wallet.projectedEquityAtFadVsRequired', {
                  strong: (
                    <strong className="text-content-primary">
                      {i18n.fmt.formatCompactAssets(walletFadRisk.projectedEquityAtFadAssets)}
                    </strong>
                  ),
                  fadMarginBps: i18n.fmt.percent(fadThresholds.fadMarginBps / 100, 2),
                })}
                <strong className="text-content-primary">
                  {i18n.fmt.formatCompactAssets(walletFadRisk.fadRequiredMarginAssets)}
                </strong>
                {Number(walletFadRisk.marginNeededToSurviveAssets) > 0 ? (
                  <>
                    {' '}
                    ·{' '}
                    <strong className="text-brand-orange">
                      {i18n.t('wallet.addToSurviveFad', {
                        marginNeededToSurviveAssets: i18n.fmt.formatCompactAssets(
                          walletFadRisk.marginNeededToSurviveAssets,
                        ),
                      })}
                    </strong>
                  </>
                ) : null}
              </p>
            </div>
            <Link
              to="/execution#fad-watchlist"
              className="shrink-0 font-mono text-xs font-semibold text-brand-peach hover:underline"
            >
              {i18n.t('wallet.viewFadWatchlist')}
            </Link>
          </div>
        </div>
      ) : null}

      <SlidingGroup
        role="tablist"
        aria-label={i18n.t('wallet.tradingAccountSections')}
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
                <span className="ml-1.5 font-mono text-xs">({i18n.fmt.number(tab.count)})</span>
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
                {i18n.t('wallet.onChainMarginPositionHealth')}
              </h2>
              <Link
                to="/protocol/contracts/cfdEngineAccountLens?tab=read"
                className="wrap-anywhere font-mono text-xs text-content-tertiary transition-colors hover:text-brand-peach hover:underline"
              >
                {i18n.t('wallet.cfdengineaccountlens')}
                <wbr />
                {'getAccountLedgerSnapshot'}
              </Link>
            </div>

            {summaryQuery.isLoading ? (
              <Panel>
                <LoadingState rows={3} />
              </Panel>
            ) : summaryQuery.isError && !awaitingDeploy ? (
              <ErrorState
                title={i18n.t('wallet.accountTelemetryUnavailable')}
                message={i18n.error(summaryQuery.error)}
                onRetry={() => void summaryQuery.refetch()}
              />
            ) : ledger ? (
              <div className="grid gap-4 lg:grid-cols-2">
                <Panel>
                  <div className="border-b border-brand-border/15 px-5 py-3 text-xs font-semibold uppercase tracking-wider text-content-tertiary">
                    {i18n.t('wallet.collateralMarginBuckets')}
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
                    <Metric label={i18n.t('wallet.settlementBalance')}>
                      {i18n.fmt.formatAssets(ledger.settlementBalanceAssets)}
                    </Metric>
                    <Metric label={i18n.t('wallet.freeCollateral')}>
                      {i18n.fmt.formatAssets(ledger.freeSettlementAssets)}
                    </Metric>
                    <Metric label={i18n.t('wallet.activePositionMargin')}>
                      {i18n.fmt.formatAssets(ledger.activePositionMarginAssets)}
                    </Metric>
                    <Metric label={i18n.t('wallet.committedOrderMargin')}>
                      {i18n.fmt.formatAssets(ledger.committedMarginAssets)}
                    </Metric>
                    <Metric label={i18n.t('wallet.freeBuyingPower')}>
                      {i18n.fmt.formatAssets(ledger.freeBuyingPowerAssets)}
                    </Metric>
                    <Metric label={i18n.t('wallet.traderClaimBalance')}>
                      {i18n.fmt.formatAssets(ledger.traderClaimBalanceAssets)}
                    </Metric>
                  </dl>
                </Panel>

                <Panel>
                  <div className="flex flex-wrap items-center justify-between gap-2 border-b border-brand-border/15 px-5 py-3">
                    <span className="text-xs font-semibold uppercase tracking-wider text-content-tertiary">
                      {i18n.t('wallet.openPerpetualPosition')}
                    </span>
                    <div className="flex flex-wrap items-center gap-2">
                      {position ? (
                        <>
                          <StatusPill
                            tone={position.liquidatable ? 'blocked' : 'info'}
                            label={
                              position.liquidatable
                                ? i18n.t('wallet.liquidatable2')
                                : i18n.t('wallet.active', { side: i18n.code(position.side.toUpperCase()) })
                            }
                          />
                          <ShareCardModal
                            cards={shareCards}
                            initialCardId="open-position"
                            referralCodes={walletReferrals?.affiliate.codes}
                          />
                        </>
                      ) : (
                        <StatusPill tone="unknown" label={i18n.t('analytics.flat')} />
                      )}
                    </div>
                  </div>
                  {position ? (
                    <>
                      <dl className="grid grid-cols-1 divide-y divide-brand-border/15 sm:grid-cols-2 sm:divide-y-0 sm:[&>div:nth-child(even)]:border-l">
                        <Metric label={i18n.t('analytics.market')}>{position.market}</Metric>
                        <Metric label={i18n.t('wallet.size')}>{i18n.fmt.formatPlxyQuantity(position.size)}</Metric>
                        <Metric label={i18n.t('analytics.entryPrice')}>
                          {i18n.fmt.formatPrice(position.entryPrice)}
                        </Metric>
                        <Metric label={i18n.t('analytics.positionMargin')}>
                          {i18n.fmt.formatAssets(position.marginAssets)}
                        </Metric>
                        <Metric label={i18n.t('wallet.unrealizedPnl')}>
                          <Pnl value={position.unrealizedPnlAssets} />
                        </Metric>
                        <Metric label={i18n.t('wallet.executionBountyReserve')}>
                          {i18n.fmt.formatAssets(ledger.executionBountyReserveAssets)}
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
                      title={i18n.t('wallet.noOpenPosition')}
                      message={i18n.t('wallet.thisTradingAccountCurrentlyHoldsZero')}
                    />
                  )}
                </Panel>
              </div>
            ) : (
              <Panel>
                <EmptyState
                  title={
                    awaitingDeploy
                      ? i18n.t('wallet.liveMarginSnapshotAwaitingStage3')
                      : i18n.t('wallet.onChainLedgerSnapshotUnavailable')
                  }
                  message={i18n.t('wallet.weFailClosedRatherThanManufacturing')}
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
            errorMessage={exposureQuery.error ? i18n.error(exposureQuery.error) : undefined}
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
                {i18n.t('wallet.accountActivityTradeReceipts')}
              </h2>
              <p className="mt-1 text-xs text-content-tertiary">
                {i18n.t('analytics.directionalRealizedPnlExcludesFeesVpi')}
              </p>
            </div>
            <SlidingGroup
              className="flex flex-wrap gap-1.5"
              role="group"
              data-insights-filter="account_activity"
              aria-label={i18n.t('wallet.filterAccountActivity')}
            >
              {(
                [
                  ['all', i18n.t('analytics.all')],
                  ['Open', i18n.t('analytics.opens')],
                  ['Close', i18n.t('analytics.closes')],
                  ['Liquidated', i18n.t('analytics.liquidations')],
                  ['other', i18n.t('wallet.transfers')],
                ] as const
              ).map(([option, label]) => (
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
                  <caption className="sr-only">{i18n.t('wallet.tradingAccountActivityAndReceipts')}</caption>
                  <thead className="border-b border-brand-border/25 text-xs text-content-tertiary">
                    <tr>
                      <th scope="col" className="whitespace-nowrap px-4 py-3">
                        {i18n.t('analytics.timeUtc')}
                      </th>
                      <th scope="col" className="whitespace-nowrap px-4 py-3">
                        {i18n.t('analytics.tx')}
                      </th>
                      <th scope="col" className="px-4 py-3">
                        {i18n.t('analytics.type')}
                      </th>
                      <th scope="col" className="px-4 py-3">
                        {i18n.t('analytics.side')}
                      </th>
                      <th scope="col" className="whitespace-nowrap px-4 py-3 text-right">
                        {i18n.t('analytics.price')}
                      </th>
                      <th scope="col" className="whitespace-nowrap px-4 py-3 text-right">
                        {i18n.t('analytics.amount')}
                      </th>
                      <th scope="col" className="whitespace-nowrap px-4 py-3 text-right">
                        {i18n.t('analytics.realizedPnl')}
                      </th>
                      <th scope="col" className="whitespace-nowrap px-4 py-3 text-right">
                        {i18n.t('analytics.vpiSpread')}
                      </th>
                      <th scope="col" className="px-4 py-3">
                        {i18n.t('analytics.protections')}
                      </th>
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
                      }
                      return (
                        <tr key={row.id} className="border-b border-brand-border/15 last:border-0">
                          <td
                            data-field="time"
                            className="px-4 py-3 text-xs text-content-secondary whitespace-nowrap"
                          >
                            {i18n.fmt.formatUtc(row.occurredAt)}
                          </td>
                          <td data-field="tx" className="whitespace-nowrap px-4 py-3">
                            <TxHashLink txHash={row.txHash} eventId={row.id} state={txState} />
                          </td>
                          <td className="px-4 py-3">
                            <StatusPill tone={activityTone(row.activityType)} label={i18n.activity(row.activityType)} />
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
                                {i18n.code(row.side)}
                              </span>
                            ) : (
                              '—'
                            )}
                          </td>
                          <td
                            data-label={i18n.t('analytics.price')}
                            className="px-4 py-3 font-mono text-xs tabular-nums text-right whitespace-nowrap max-sm:text-left"
                          >
                            {row.price ? i18n.fmt.formatPrice(row.price) : '—'}
                          </td>
                          <td
                            data-label={i18n.t('analytics.amount')}
                            className="px-4 py-3 font-mono text-xs tabular-nums text-right whitespace-nowrap"
                          >
                            {i18n.fmt.formatCompactAssets(row.amountAssets)}
                          </td>
                          <td
                            data-label={i18n.t('analytics.realizedPnl')}
                            className="px-4 py-3 font-mono text-xs tabular-nums text-right whitespace-nowrap max-sm:text-left"
                          >
                            {row.pnlAssets != null ? <Pnl value={row.pnlAssets} /> : '—'}
                          </td>
                          <td
                            data-label={i18n.t('analytics.vpiSpread')}
                            className="px-4 py-3 font-mono text-xs tabular-nums text-right whitespace-nowrap"
                          >
                            <VpiImpact
                              vpiAssets={row.vpiAssets}
                              frozenCloseSpreadAssets={row.frozenCloseSpreadAssets}
                            />
                          </td>
                          <td
                            data-field="protections"
                            data-label={i18n.t('analytics.protections')}
                            className={`px-4 py-3 ${row.activityType === 'Open' ? '' : 'max-sm:hidden'}`}
                          >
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
                title={
                  summary ? i18n.t('wallet.noMatchingActivity') : i18n.t('wallet.tradeHistoryAwaitingStage3Backend')
                }
                message={
                  summary
                    ? i18n.t('wallet.noIndexedFillsOrTransfersMatch')
                    : i18n.t('wallet.deployApiInsightsV1WalletsAddress')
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
              {i18n.t('wallet.tpSlPositionProtections')}
            </h2>
            {summary && summary.protections.indexedThroughBlock !== '0' ? (
              <span className="font-mono text-xs text-content-tertiary">
                {i18n.t('wallet.indexedThroughBlock', {
                  indexedThroughBlock: i18n.fmt.number(BigInt(summary.protections.indexedThroughBlock)),
                })}
              </span>
            ) : null}
          </div>

          <Panel>
            {summaryQuery.isLoading ? (
              <LoadingState rows={3} />
            ) : protections.length > 0 ? (
              <div className="overflow-x-auto">
                <table className="w-full min-w-3xl text-left text-sm">
                  <caption className="sr-only">{i18n.t('wallet.tpSlProtectionsForThisTrading')}</caption>
                  <thead className="border-b border-brand-border/25 text-xs text-content-tertiary">
                    <tr>
                      <th scope="col" className="px-4 py-3">
                        {i18n.t('wallet.protectionId')}
                      </th>
                      <th scope="col" className="px-4 py-3">
                        {i18n.t('analytics.status')}
                      </th>
                      <th scope="col" className="px-4 py-3">
                        {i18n.t('wallet.openOrder')}
                      </th>
                      <th scope="col" className="px-4 py-3">
                        {i18n.t('analytics.takeProfitTp')}
                      </th>
                      <th scope="col" className="px-4 py-3">
                        {i18n.t('analytics.stopLossSl')}
                      </th>
                      <th scope="col" className="px-4 py-3">
                        {i18n.t('analytics.triggeredLeg')}
                      </th>
                      <th scope="col" className="px-4 py-3">
                        {i18n.t('wallet.updatedBlock')}
                      </th>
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
                            <StatusPill tone={protectionLifecycleTone(p.status)} label={i18n.code(p.status)} />
                          </td>
                          <td className="px-4 py-3 font-mono text-xs text-content-secondary">
                            {p.parentOrderId ? `#${p.parentOrderId}` : i18n.t('wallet.standalone')}
                          </td>
                          <td className="px-4 py-3 font-mono text-xs tabular-nums">
                            {p.takeProfitTriggerPrice ? (
                              <span className="text-positive">
                                ✓ {i18n.fmt.formatPrice(p.takeProfitTriggerPrice)}
                              </span>
                            ) : (
                              <span className="text-content-tertiary">{i18n.t('wallet.notSet')}</span>
                            )}
                          </td>
                          <td className="px-4 py-3 font-mono text-xs tabular-nums">
                            {p.stopLossTriggerPrice ? (
                              <span className="text-negative">
                                ✓ {i18n.fmt.formatPrice(p.stopLossTriggerPrice)}
                              </span>
                            ) : (
                              <span className="text-content-tertiary">{i18n.t('wallet.notSet')}</span>
                            )}
                          </td>
                          <td className="px-4 py-3 font-mono text-xs">
                            {p.triggeredLeg ? (
                              <span className="text-content-primary">
                                {i18n.code(p.triggeredLeg)}
                                {p.linkedOrderId ? ` (#${p.linkedOrderId})` : ''}
                              </span>
                            ) : (
                              <span className="text-content-tertiary">—</span>
                            )}
                          </td>
                          <td className="px-4 py-3 font-mono text-xs tabular-nums">
                            {p.updatedBlock ? i18n.fmt.number(BigInt(p.updatedBlock)) : '—'}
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
                  summary
                    ? i18n.t('wallet.noTpSlProtectionsRecorded')
                    : i18n.t('wallet.protectionsAwaitingStage3Backend')
                }
                message={
                  summary
                    ? i18n.t('wallet.thisTradingAccountHasNoIndexed')
                    : i18n.t('wallet.deployApiInsightsV1WalletsAddressSummaryTo')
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
                {i18n.t('wallet.attributedLpVaultSharesAsyncRequests')}
              </h2>
              <p className="mt-1 text-xs text-content-tertiary">
                {i18n.t('wallet.canonicalSeniorJuniorErc7540Share')}
              </p>
            </div>
            <a
              href={withInsightsSource(vaultsAppUrl(chainId))}
              className="text-xs font-semibold text-brand-peach hover:underline"
            >
              {i18n.t('wallet.manageLpDepositsOnMainApp')}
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
                {i18n.t('wallet.attributedShareBalances')}
              </span>
              {lpValuationSnapshot ? (
                <span
                  title={i18n.t('wallet.latestHourlyVaultSnapshot', {
                    toISOString: i18n.fmt.formatUtc(new Date(lpValuationSnapshot.timestamp * 1000).toISOString()),
                  })}
                  className="font-mono text-xs tabular-nums text-content-tertiary"
                >
                  {lpBalances.length > 1 && totalAttributedLpAssets !== null ? (
                    <>
                      {i18n.rich('wallet.total', {
                        value: (
                          <span className="font-semibold text-content-secondary">
                            ≈ {i18n.fmt.formatAssets(totalAttributedLpAssets)}
                          </span>
                        ),
                      })}
                    </>
                  ) : null}
                  {i18n.t('wallet.valuedAtSnapshotBlock', {
                    blockNumber: i18n.fmt.number(BigInt(lpValuationSnapshot.blockNumber)),
                  })}
                </span>
              ) : attributionQuery.isError && lpBalances.length > 0 ? (
                <span className="font-mono text-xs text-content-tertiary">
                  {i18n.t('wallet.sharePriceUnavailable')}
                </span>
              ) : null}
            </div>
            {lpBalances.length > 0 ? (
              <div className="overflow-x-auto">
                <table className="w-full min-w-2xl text-left text-sm">
                  <caption className="sr-only">{i18n.t('wallet.attributedSeniorAndJuniorVaultShare')}</caption>
                  <thead className="border-b border-brand-border/25 text-xs text-content-tertiary">
                    <tr>
                      <th scope="col" className="px-4 py-3">
                        {i18n.t('wallet.tranche')}
                      </th>
                      <th scope="col" className="px-4 py-3">
                        {i18n.t('wallet.heldShares')}
                      </th>
                      <th scope="col" className="px-4 py-3">
                        {i18n.t('wallet.unclaimedDeposit')}
                      </th>
                      <th scope="col" className="px-4 py-3">
                        {i18n.t('wallet.withdrawalEscrow')}
                      </th>
                      <th scope="col" className="px-4 py-3">
                        {i18n.t('wallet.totalAttributed')}
                      </th>
                      <th scope="col" className="px-4 py-3">
                        {i18n.t('wallet.observedBlock')}
                      </th>
                    </tr>
                  </thead>
                  <tbody>
                    {lpBalances.map((bal) => {
                      const price = sharePriceForTranche(bal.tranche)
                      return (
                        <tr key={bal.vaultAddress} className="border-b border-brand-border/15 last:border-0">
                          <td className="px-4 py-3 align-top">
                            <div className="font-semibold">{trancheLabel(i18n, bal.tranche)}</div>
                            {price ? (
                              <div className="mt-0.5 font-mono text-xs tabular-nums text-content-tertiary">
                                {i18n.t('wallet.share', {
                                  sharePriceWad: i18n.fmt.formatSharePriceWad(price.sharePriceWad, assetSymbol),
                                })}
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
                            {i18n.fmt.number(BigInt(bal.observedBlock))}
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
                  summary
                    ? i18n.t('wallet.noAttributedLpVaultShares')
                    : i18n.t('wallet.lpBalancesAwaitingStage3Backend')
                }
                message={i18n.t('wallet.thisAddressDoesNotCurrentlyHold')}
              />
            )}
          </Panel>

          <Panel>
            <div className="flex flex-wrap items-center justify-between gap-2 border-b border-brand-border/15 px-5 py-3 text-xs">
              <span className="font-semibold uppercase tracking-wider text-content-tertiary">
                {i18n.t('wallet.asyncDepositRedeemRequestsStatesEvents', {
                  count: lpRequestStates.length,
                  count2: lpRequestEvents.length,
                })}
              </span>
              {lpBalances.length === 0 && lpValuationSnapshot ? (
                <span
                  title={i18n.t('wallet.latestHourlyVaultSnapshot', {
                    toISOString: i18n.fmt.formatUtc(new Date(lpValuationSnapshot.timestamp * 1000).toISOString()),
                  })}
                  className="font-mono text-xs tabular-nums text-content-tertiary"
                >
                  {i18n.t('wallet.valuedAtSnapshotBlock', {
                    blockNumber: i18n.fmt.number(BigInt(lpValuationSnapshot.blockNumber)),
                  })}
                </span>
              ) : null}
            </div>
            {lpRequestStates.length > 0 ? (
              <div className="overflow-x-auto">
                <table className="w-full min-w-3xl text-left text-sm">
                  <caption className="sr-only">{i18n.t('wallet.asyncLpDepositAndRedeemRequest')}</caption>
                  <thead className="border-b border-brand-border/25 text-xs text-content-tertiary">
                    <tr>
                      <th scope="col" className="px-4 py-3">
                        {i18n.t('wallet.tranche')}
                      </th>
                      <th scope="col" className="px-4 py-3">
                        {i18n.t('wallet.requestId')}
                      </th>
                      <th scope="col" className="px-4 py-3">
                        {i18n.t('analytics.status')}
                      </th>
                      <th scope="col" className="px-4 py-3">
                        {i18n.t('wallet.pendingDeposit')}
                      </th>
                      <th scope="col" className="px-4 py-3">
                        {i18n.t('wallet.claimableShares')}
                      </th>
                      <th scope="col" className="px-4 py-3">
                        {i18n.t('wallet.pendingRedeem')}
                      </th>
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
                          <td className="px-4 py-3 align-top font-semibold">{trancheLabel(i18n, req.tranche)}</td>
                          <td className="px-4 py-3 align-top font-mono text-xs">#{req.requestId}</td>
                          <td className="px-4 py-3 align-top">
                            <StatusPill
                              tone={req.isActive ? 'live' : 'unknown'}
                              label={req.isActive ? i18n.t('analytics.active') : i18n.t('analytics.settled')}
                            />
                          </td>
                          <td className="px-4 py-3 align-top font-mono text-xs tabular-nums">
                            {i18n.fmt.formatCompactAssets(req.pendingDepositAssets)}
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
                  <caption className="sr-only">{i18n.t('wallet.recentLpVaultRequestEvents')}</caption>
                  <thead className="border-b border-brand-border/25 text-xs text-content-tertiary">
                    <tr>
                      <th scope="col" className="px-4 py-3">
                        {i18n.t('analytics.timeUtc')}
                      </th>
                      <th scope="col" className="px-4 py-3">
                        {i18n.t('analytics.tx')}
                      </th>
                      <th scope="col" className="px-4 py-3">
                        {i18n.t('wallet.tranche')}
                      </th>
                      <th scope="col" className="px-4 py-3">
                        {i18n.t('analytics.event')}
                      </th>
                      <th scope="col" className="px-4 py-3">
                        {i18n.t('wallet.requestId')}
                      </th>
                    </tr>
                  </thead>
                  <tbody>
                    {lpRequestEvents.map((ev) => (
                      <tr
                        key={`${ev.txHash}-${ev.requestId}-${ev.eventName}`}
                        className="border-b border-brand-border/15 last:border-0"
                      >
                        <td className="px-4 py-3 text-xs text-content-secondary">
                          {i18n.fmt.formatUtc(ev.occurredAt)}
                        </td>
                        <td className="whitespace-nowrap px-4 py-3">
                          <TxHashLink txHash={ev.txHash} state={{ from: `/wallets/${address}`, traderLabel }} />
                        </td>
                        <td className="px-4 py-3 font-semibold">{trancheLabel(i18n, ev.tranche)}</td>
                        <td className="px-4 py-3 font-mono text-xs">{ev.eventName}</td>
                        <td className="px-4 py-3 font-mono text-xs">#{ev.requestId}</td>
                      </tr>
                    ))}
                  </tbody>
                </table>
              </div>
            ) : (
              <EmptyState
                title={i18n.t('wallet.noLpRequestHistory')}
                message={i18n.t('wallet.noSeniorOrJuniorAsyncDeposit')}
              />
            )}
          </Panel>
        </section>
      ) : null}

      {activeTab === 'events' ? (
        <div ref={tabPanel} role="tabpanel">
          <OnchainEventTrace
            title={i18n.t('wallet.onChainEventLog')}
            subtitle={i18n.t('wallet.rawIndexedContractLogsEmittedFor')}
            events={walletEventsQuery.data?.events ?? []}
            isLoading={walletEventsQuery.isLoading}
            isError={walletEventsQuery.isError}
            awaitingDeploy={isEndpointNotDeployed(walletEventsQuery.error)}
            errorMessage={i18n.error(walletEventsQuery.error)}
            onRetry={() => void walletEventsQuery.refetch()}
            hideAccountColumn
            filters={getWalletEventSourceTabs(i18n)}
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
            sourceName={traderLabel}
            emptyTitle={i18n.t('analytics.noOnChainEventsRecorded')}
            emptyMessage={i18n.t('wallet.noIndexedPerpsTpSlProtection')}
            caption={i18n.t('wallet.rawOnChainContractEventsFor')}
          />
        </div>
      ) : null}

      {activeTab === 'divisions' ? (
        <section
          ref={tabPanel}
          role="tabpanel"
          aria-labelledby="account-divisions-history-title"
          className="space-y-4"
        >
          <h2 id="account-divisions-history-title" className="text-xl font-semibold">
            {i18n.t('wallet.publishedDivisionsHistory')}
          </h2>

          {divisionsHistory.length > 0 ? (
            <Panel>
              <div className="overflow-x-auto">
                <table className="w-full min-w-3xl text-start text-sm">
                  <caption className="sr-only">{i18n.t('wallet.historicalPublishedDivisionsWeeks')}</caption>
                  <thead className="border-b border-brand-border/25 text-xs text-content-tertiary">
                    <tr>
                      <th scope="col" className="px-4 py-3 text-start">
                        {i18n.t('wallet.weekEnding')}
                      </th>
                      <th scope="col" className="px-4 py-3 text-start">
                        {i18n.t('wallet.rank')}
                      </th>
                      <th scope="col" className="px-4 py-3 text-start">
                        {i18n.t('wallet.tier')}
                      </th>
                      <th scope="col" className="px-4 py-3 text-start">
                        {i18n.t('wallet.movement')}
                      </th>
                      <th scope="col" className="px-4 py-3 text-start">
                        {i18n.t('wallet.weeklyPnl')}
                      </th>
                      <th scope="col" className="px-4 py-3 text-start">
                        {i18n.t('wallet.activeDays')}
                      </th>
                      <th scope="col" className="px-4 py-3 text-start">
                        {i18n.t('wallet.qualifying')}
                      </th>
                    </tr>
                  </thead>
                  <tbody>
                    {divisionsHistory.map((week) => (
                      <tr key={week.weekStart} className="border-b border-brand-border/15 last:border-0">
                        <td className="px-4 py-3 text-xs text-content-secondary">
                          {week.weekClosesAt ? i18n.fmt.formatUtc(week.weekClosesAt) : String(week.weekStart)}
                        </td>
                        <td className="px-4 py-3 font-mono tabular-nums">
                          {week.rank !== null ? `#${i18n.fmt.number(week.rank)}` : '—'}
                        </td>
                        <td className="px-4 py-3 font-semibold capitalize">
                          {week.tier ? result('results.tier', { tier: historyTierId(week.tier) }) : '—'}
                        </td>
                        <td className="px-4 py-3 text-xs capitalize text-content-secondary">
                          {week.movement ? i18n.t('wallet.standingChange', { movement: week.movement }) : '—'}
                        </td>
                        <td className="px-4 py-3 font-mono text-xs">
                          {week.weeklyPnlAssets ? <Pnl value={week.weeklyPnlAssets} /> : '—'}
                        </td>
                        <td className="px-4 py-3 font-mono tabular-nums">
                          {week.activeDays != null ? i18n.fmt.number(week.activeDays) : '—'}
                        </td>
                        <td className="px-4 py-3">
                          <StatusPill
                            tone={week.qualifying ? 'ready' : 'unknown'}
                            label={week.qualifying ? i18n.t('wallet.qualifying') : i18n.t('wallet.nonQualifying')}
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
                {i18n.t('wallet.lastPublishedWeekEndingPublished', {
                  closesAt: i18n.fmt.formatUtc(publication.week.closesAt),
                  publishedAt: i18n.fmt.formatUtc(publication.publishedAt),
                })}
              </div>
              <dl className="grid grid-cols-1 divide-y divide-brand-border/15 sm:grid-cols-2 sm:max-lg:[&>div:nth-child(even)]:border-l lg:grid-cols-4 lg:divide-x lg:divide-y-0">
                <Metric label={i18n.t('wallet.finalRank')}>{awarded.rank != null ? i18n.fmt.number(awarded.rank) : '—'}</Metric>
                <Metric label={i18n.t('wallet.weeklyReturn')}>
                  {i18n.fmt.formatReturn(awarded.weeklyPnlAssets, awarded.adjustedEquityAssets)}
                </Metric>
                <Metric label={i18n.t('wallet.weeklyPnl')}>
                  <Pnl value={awarded.weeklyPnlAssets} />
                </Metric>
                <Metric label={i18n.t('wallet.activeDays')}>{i18n.fmt.number(awarded.activeDays)}</Metric>
              </dl>
            </Panel>
          ) : (
            <Panel>
              <EmptyState
                title={i18n.t('wallet.noPublishedDivisionsHistoryYet')}
                message={i18n.t('wallet.completedWeeklyDivisionsStandingsForThis')}
              />
            </Panel>
          )}
        </section>
      ) : null}

      {activeTab === 'referrals' ? (
        <section role="tabpanel" aria-label={i18n.t('wallet.walletReferrals')} className="space-y-6">
          {walletReferralsQuery.isLoading ? (
            <Panel className="p-6">
              <LoadingState rows={4} />
            </Panel>
          ) : walletReferralsQuery.isError ? (
            <Panel className="p-6">
              <ErrorState
                title={i18n.t('wallet.referralDataUnavailable')}
                message={i18n.error(walletReferralsQuery.error, i18n.t('wallet.couldNotLoadVerifiedReferralRecords'))}
                onRetry={() => {
                  void walletReferralsQuery.refetch()
                }}
              />
            </Panel>
          ) : walletReferrals ? (
            <>
              <Panel className="p-5 sm:p-6">
                <div className="flex flex-wrap items-baseline justify-between gap-2">
                  <h2 className="text-xl font-semibold">{i18n.t('wallet.referredBy2')}</h2>
                  <Link
                    to="/referrals"
                    className="inline-flex items-center font-mono text-xs font-semibold text-brand-peach hover:underline max-lg:min-h-touch"
                  >
                    {i18n.t('wallet.openReferralProgram')}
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
                    <div className="space-y-0.5 text-end font-mono text-xs text-content-secondary">
                      <div>
                        {i18n.t('wallet.code')}
                        <bdi dir="ltr" className="font-semibold text-brand-peach">{walletReferrals.referredBy.code}</bdi>
                      </div>
                      <div className="text-content-tertiary">
                        {i18n.t('wallet.verified', {
                          assignedAt: i18n.fmt.formatUtc(walletReferrals.referredBy.assignedAt),
                        })}
                      </div>
                    </div>
                  </div>
                ) : (
                  <p className="mt-3 text-sm text-content-secondary">
                    {i18n.t('wallet.directSignupNoVerifiedReferrerAssigned')}
                  </p>
                )}
              </Panel>

              <Panel className="space-y-4 p-5 sm:p-6">
                <div className="flex flex-wrap items-center justify-between gap-2">
                  <h2 className="text-xl font-semibold">{i18n.t('wallet.affiliateProfileReferredTraders')}</h2>
                  {walletReferrals.affiliate.codes.length === 0 ? (
                    <Link
                      to="/referrals"
                      className="inline-flex min-h-control items-center border border-brand-peach/50 bg-brand-peach/10 px-3 py-1.5 max-lg:min-h-touch text-xs font-semibold text-brand-peach hover:border-brand-peach hover:bg-brand-peach/20"
                    >
                      {walletReferrals.affiliate.eligible
                        ? i18n.t('wallet.generateAffiliateLink')
                        : i18n.t('wallet.silverUnlocksReferrals')}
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
                            <span dir="ltr" className="break-all font-mono text-sm font-semibold text-brand-peach">
                              {code.code}
                            </span>
                            <CopyButton value={code.code} />
                            {code.source === 'partner' ? (
                              <StatusPill
                                tone="live"
                                label={
                                  code.partnerLabel
                                    ? i18n.t('wallet.partner', { partnerLabel: code.partnerLabel })
                                    : i18n.t('wallet.partner2')
                                }
                              />
                            ) : null}
                            {!code.active ? <StatusPill tone="blocked" label={i18n.t('analytics.paused')} /> : null}
                          </div>
                          {code.active ? (
                            <div className="flex min-w-0 items-center gap-2 font-mono text-xs text-content-secondary">
                              <bdi dir="ltr" className="break-all">{primaryLink.url}</bdi>
                              <CopyButton value={primaryLink.url} />
                            </div>
                          ) : null}
                        </div>
                      )
                    })}
                  </div>
                ) : null}

                <dl className="grid grid-cols-1 divide-y divide-brand-border/15 border border-brand-border/20 sm:grid-cols-3 sm:divide-x sm:divide-y-0">
                  <Metric label={i18n.t('wallet.activeReferredTraders')}>
                    <span className="text-positive">
                      {i18n.fmt.number(walletReferrals.affiliate.activeReferred)}
                    </span>
                  </Metric>
                  <Metric label={i18n.t('wallet.totalVerifiedReferrals')}>
                    {i18n.fmt.number(walletReferrals.affiliate.totalReferred)}
                  </Metric>
                  <Metric label={i18n.t('wallet.divisionsRankedReferees')}>
                    {i18n.fmt.number(walletReferrals.affiliate.rankedReferred)}
                  </Metric>
                </dl>

                {walletReferrals.referrals.items.length > 0 ? (
                  <div className="border border-brand-border/20">
                    <div className="overflow-x-auto [overflow-wrap:normal]">
                      <table className="w-full text-start text-sm">
                        <caption className="sr-only">
                          {i18n.t('wallet.verifiedReferredTradersForThisAccount')}
                        </caption>
                        <thead className="border-b border-brand-border/25 text-xs text-content-tertiary">
                          <tr>
                            <th scope="col" className="px-4 py-3 text-start">
                              {i18n.t('wallet.referredTrader')}
                            </th>
                            <th scope="col" className="px-4 py-3 text-start">
                              {i18n.t('wallet.badge')}
                            </th>
                            <th scope="col" className="px-4 py-3 text-start">
                              {i18n.t('analytics.status')}
                            </th>
                            <th scope="col" className="px-4 py-3 text-start">
                              {i18n.t('wallet.code2')}
                            </th>
                            <th scope="col" className="px-4 py-3 text-end">
                              {i18n.t('analytics.verified')}
                            </th>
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
                              <td className="whitespace-nowrap px-4 py-3">
                                <CurrentBadge
                                  tier={ref.currentTier ?? undefined}
                                  loading={false}
                                  unavailable={false}
                                />
                              </td>
                              <td className="px-4 py-3">
                                <StatusPill
                                  tone={ref.hasTraded ? 'live' : 'ready'}
                                  label={ref.hasTraded ? i18n.t('wallet.activeTrader') : i18n.t('wallet.signedTerms')}
                                />
                              </td>
                              <td className="whitespace-nowrap px-4 py-3 font-mono text-xs text-content-secondary">
                                <bdi dir="ltr">{ref.code}</bdi>
                              </td>
                              <td className="whitespace-nowrap px-4 py-3 text-end font-mono text-xs text-content-tertiary">
                                {i18n.fmt.formatUtc(ref.assignedAt)}
                              </td>
                            </tr>
                          ))}
                        </tbody>
                      </table>
                    </div>
                    <ReferralPagination
                      page={referralPage}
                      total={walletReferrals.referrals.total}
                      onChange={setReferralPage}
                    />
                  </div>
                ) : (
                  <EmptyState
                    title={i18n.t('wallet.noReferredTradersYet')}
                    message={i18n.t('wallet.verifiedTradingAccountsOnboardedThroughThis')}
                  />
                )}
              </Panel>
            </>
          ) : null}
        </section>
      ) : null}
    </AnalyticsPage>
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
  const i18n = useMessages()
  const free = parseUnsignedBigInt(freeAssets)
  const posMargin = parseUnsignedBigInt(positionMarginAssets)
  const orderMargin = parseUnsignedBigInt(committedOrderAssets)
  const other = otherLockedAssets > 0n ? otherLockedAssets : 0n
  const total = free + posMargin + orderMargin + other

  const buckets = [
    { id: 'free', label: i18n.t('wallet.freeCollateral'), value: free, color: 'bg-chart-blue' },
    { id: 'position', label: i18n.t('analytics.positionMargin'), value: posMargin, color: 'bg-chart-violet' },
    { id: 'orders', label: i18n.t('wallet.committedOrders'), value: orderMargin, color: 'bg-chart-gold' },
    { id: 'locked', label: i18n.t('wallet.bountyLocked'), value: other, color: 'bg-chart-slate' },
  ].filter((b) => b.value > 0n)

  const usedPct =
    total > 0n ? i18n.fmt.decimal((Number(posMargin + orderMargin + other) / Number(total)) * 100, 1) : null

  return (
    <div
      aria-label={i18n.t('wallet.collateralAllocation')}
      className="border-b border-brand-border/15 bg-app-bg/45 px-5 py-3"
    >
      <div className="flex items-center justify-between gap-2 text-xs">
        <span className="text-content-secondary">{i18n.t('wallet.collateralUtilization')}</span>
        <span className="font-mono text-content-primary">
          {usedPct !== null ? i18n.t('wallet.locked', { usedPct }) : i18n.t('wallet.noCollateral')}
        </span>
      </div>
      <div className="mt-2 flex h-2 w-full overflow-hidden bg-surface-raised">
        {total > 0n
          ? buckets.map((bucket) => {
              const pct = (Number(bucket.value) / Number(total)) * 100
              return (
                <div
                  key={bucket.id}
                  title={`${bucket.label}: ${i18n.fmt.formatAssets(bucket.value.toString())} (${i18n.fmt.percent(pct, 1)})`}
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
            const pct = i18n.fmt.percent((Number(bucket.value) / Number(total)) * 100, 1)
            return (
              <span key={bucket.id} className="inline-flex items-center gap-1.5">
                <span aria-hidden="true" className={`inline-block h-2 w-2 ${bucket.color}`} />
                <span>{bucket.label}</span>
                <span className="font-mono text-content-tertiary">{pct}</span>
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
  const i18n = useMessages()
  const summary = useWalletSummary(address)
  if (summary.isLoading) return <LoadingState rows={3} />
  const data = summary.data?.account.toLowerCase() === address.toLowerCase() && walletFill(summary.data, id)
  if (!data) return <MissingFill />
  return (
    <div className="space-y-4">
      <h1 className="text-xl font-semibold">{i18n.t('analytics.tradeReceipt')}</h1>
      <SharedSelection
        card={{ id, data, label: i18n.t('wallet.walletActivity') }}
        unavailable={i18n.t('analytics.tradeReceiptUnavailable')}
      />
      <p className="text-sm text-content-secondary">{i18n.t('wallet.theTransactionDetailIsUnavailableThis')}</p>
    </div>
  )
}

function MissingFill() {
  const i18n = useMessages()
  return (
    <EmptyState
      pageHeading
      title={i18n.t('analytics.tradeReceiptUnavailable')}
      message={i18n.t('wallet.noMatchingFillWasFoundFor')}
    />
  )
}

export function AccountPage() {
  const i18n = useMessages()
  const [params] = useSearchParams()
  const { address } = useParams()
  if (!address || !isWalletAddress(address)) {
    return (
      <div className="space-y-6">
        <PageBreadcrumbBar
          items={[
            { label: i18n.t('analytics.markets'), to: '/execution' },
            { label: i18n.t('analytics.invalidAddress') },
          ]}
        />
        <Panel>
          <EmptyState
            title={i18n.t('analytics.invalidTradingAccountAddress')}
            message={i18n.t('wallet.enterA42Character0xTrading')}
          />
        </Panel>
      </div>
    )
  }
  const trade = params.get('trade')
  if (trade != null) return <LinkedFill id={trade} address={address} />
  return <TradingAccountInspector address={address} />
}
