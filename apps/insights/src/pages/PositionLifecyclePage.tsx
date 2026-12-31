import { useMessages } from '../i18n/position'
import { useParams } from 'react-router-dom'
import { InsightsApiError, useWalletPositionDetail } from '../api'
import { AnalyticsPage } from '../components/AnalyticsPage'
import { AddressAvatar } from '../components/AddressAvatar'
import { DataFreshnessBanner } from '../components/DataFreshnessBanner'
import { OraclePriceLink } from '../components/OraclePriceLink'
import { PageBreadcrumbBar } from '../components/PageBreadcrumbBar'
import { OrderProtectionsInlineChecklist } from '../components/OrderProtectionsChecklist'
import { PositionLifecycleChart } from '../components/PositionLifecycleChart'
import { PositionAttributionSection } from '../components/PositionAttributionSection'
import { lifecyclePoints } from '../share/format'
import { lifecycleCard } from '../share/receipts'
import { ShareCardModal } from '../components/ShareCardModal'
import { StatusPill, type StatusTone } from '../components/StatusPill'
import { TxHashLink } from '../components/TxHashLink'
import { VpiImpact } from '../components/VpiImpact'
import { EmptyState, ErrorState, LoadingState, Panel, Pnl } from '../components/ui'
import '../components/wallet-activity.css'
import { ExcursionMiniBar } from '../components/WalletExposureSection'
import { useProtocolContext } from '../hooks/useProtocolContext'
import { resolvePerpsChain } from '../utils/chain'
import { isWalletAddress, shortAddress } from '../utils/format'

function statusTone(status: 'open' | 'closed' | 'liquidated'): StatusTone {
  return status === 'liquidated' ? 'blocked' : 'info'
}

function actionTone(action: string): StatusTone {
  return action === 'Liquidated' ? 'blocked' : 'info'
}

export function PositionLifecyclePage() {
  const { address = '', positionId = '' } = useParams()
  const validAddress = isWalletAddress(address)
  const protocol = useProtocolContext()
  const query = useWalletPositionDetail(validAddress ? address : undefined, positionId)

  const data = query.data
  const i18n = useMessages(data?.network.settlementAssetSymbol)
  const chainId = data?.network.chainId ?? protocol.chainId
  const chain = resolvePerpsChain(chainId)
  const releaseVersion = data?.network.releaseVersion ?? protocol.releaseVersion

  if (!validAddress) {
    return (
      <div className="space-y-4">
        <PageBreadcrumbBar
          items={[
            { label: i18n.t('analytics.markets'), to: '/execution' },
            { label: i18n.t('position.positionLifecycle') },
          ]}
        />
        <ErrorState
          pageHeading
          title={i18n.t('analytics.invalidTradingAccountAddress')}
          message={i18n.t('position.expectedA42CharacterHexadecimalArbitrum')}
        />
      </div>
    )
  }

  const shareCard = lifecycleCard(data)
  const pos = data?.position
  const roi = pos ? lifecyclePoints(pos) : null
  const handle = data?.identity.discordUsername
  const traderLabel = handle ? `@${handle.replace(/^@/, '')}` : shortAddress(address)
  const isNotFound = query.error instanceof InsightsApiError && query.error.status === 404

  const liqBuffer = i18n.fmt.classifyLiquidationBuffer(
    pos
      ? pos.status === 'open'
        ? (pos.currentLiquidationBps ?? pos.closestLiquidationBps)
        : pos.closestLiquidationBps
      : null,
  )

  return (
    <AnalyticsPage assetSymbol={i18n.assetSymbol} className="space-y-6 sm:space-y-8">
      <PageBreadcrumbBar
        items={[
          { label: i18n.t('analytics.markets'), to: '/execution' },
          { label: traderLabel, to: `/wallets/${address.toLowerCase()}` },
          { label: i18n.t('position.position', { positionId: pos?.positionId ?? positionId }) },
        ]}
      />

      <DataFreshnessBanner
        loading={query.isLoading}
        networkName={chain.name}
        isTestnet={chain.isTestnet}
        releaseVersion={releaseVersion}
        blockNumber={protocol.blockNumber}
        observedAt={data?.observedAt ?? protocol.observedAt}
        tone={
          query.isError
            ? isNotFound
              ? 'stale'
              : 'blocked'
            : pos?.status === 'liquidated'
              ? 'blocked'
              : pos?.status === 'open'
                ? pos.liquidatable
                  ? 'degraded'
                  : 'live'
                : pos
                  ? 'ready'
                  : 'unknown'
        }
        statusLabel={
          query.isLoading
            ? i18n.t('position.loadingPositionLifecycle')
            : pos
              ? pos.status === 'open'
                ? i18n.t('position.activePositionLifecycle')
                : pos.status === 'liquidated'
                  ? i18n.t('position.liquidatedPosition')
                  : i18n.t('position.closedPositionAudit')
              : isNotFound
                ? i18n.t('position.positionNotFound')
                : i18n.t('position.positionTelemetryUnavailable')
        }
        note={i18n.t('position.positionLevelOpenToCloseForensics')}
      />

      {query.isLoading ? (
        <Panel>
          <LoadingState rows={5} />
        </Panel>
      ) : query.isError || !data || !pos ? (
        isNotFound ? (
          <Panel>
            <EmptyState
              pageHeading
              title={i18n.t('position.positionLifecycleNotFound')}
              message={i18n.t('position.noReconstructedPositionMatchingWasFound', {
                positionId,
                address: shortAddress(address),
                releaseVersion: releaseVersion ?? i18n.t('position.thisRelease'),
              })}
            />
          </Panel>
        ) : (
          <ErrorState
            pageHeading
            title={i18n.t('position.couldNotLoadPositionLifecycle')}
            message={i18n.error(query.error)}
            onRetry={() => void query.refetch()}
          />
        )
      ) : (
        <>
          {/* Clean Header */}
          <header className="flex flex-col justify-between gap-4 border border-brand-border/25 bg-surface-panel p-4 sm:flex-row sm:items-center sm:p-6">
            <div className="space-y-2">
              <div className="flex flex-wrap items-center gap-2">
                <span className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
                  {i18n.t('position.positionLifecycle')}
                </span>
                <StatusPill tone={statusTone(pos.status)} label={i18n.code(pos.status)} />
                <span className="border border-brand-border/25 bg-app-bg px-2 py-0.5 font-mono text-xs text-content-secondary">
                  {pos.positionId}
                </span>
              </div>
              <div className="flex flex-wrap items-center gap-3">
                <AddressAvatar address={address} size="detail" />
                <h1 className="text-2xl font-semibold sm:text-3xl">
                  <span
                    className={
                      pos.side === 'long' ? 'text-chart-blue' : 'text-chart-violet'
                    }
                  >
                    {i18n.code(pos.side.toUpperCase())}
                  </span>{' '}
                  {pos.market}
                </h1>
              </div>
              <p className="font-mono text-xs text-content-secondary">
                {i18n.t('position.openedHeld', {
                  traderLabel,
                  openedAt: i18n.fmt.formatUtc(pos.openedAt),
                  state: pos.closedAt
                    ? i18n.t('position.closed', { closedAt: i18n.fmt.formatUtc(pos.closedAt) })
                    : i18n.t('position.active'),
                  durationSeconds: i18n.fmt.formatDurationCompact(pos.durationSeconds),
                })}
              </p>
            </div>

            <div className="flex flex-col items-start gap-2 sm:items-end">
              <div className="flex items-center gap-2">
                {shareCard && (
                  <ShareCardModal
                    cards={[
                      {
                        id: 'lifecycle-' + pos.positionId,
                        label: i18n.t('position.positionLifecycle2'),
                        data: shareCard,
                      },
                    ]}
                  />
                )}
              </div>
              <div className="flex flex-col items-start gap-1 font-mono text-xs sm:items-end">
                <span className="text-content-tertiary">{i18n.t('position.weightedEntryExitMark')}</span>
                <span className="text-base font-semibold text-content-primary">
                  {i18n.fmt.formatPrice(pos.entryPrice)} →{' '}
                  {pos.exitPrice ? (
                    i18n.fmt.formatPrice(pos.exitPrice)
                  ) : data.currentMarkPrice ? (
                    <OraclePriceLink updateId={data.currentMarkOracleUpdateId} allowLatestFallback>
                      {i18n.t('analytics.currentmarkpriceMark', {
                        currentMarkPrice: i18n.fmt.formatPrice(data.currentMarkPrice),
                      })}
                    </OraclePriceLink>
                  ) : (
                    i18n.t('analytics.open')
                  )}
                </span>
                <span className="text-content-tertiary">
                  {i18n.t('position.fillCount', {
                    fillCount: pos.fillCount,
                    state:
                      pos.scaleInCount > 0
                        ? i18n.t('analytics.scaleIn', { scaleInCount: pos.scaleInCount })
                        : '',
                    state2:
                      pos.marginAddCount > 0
                        ? i18n.t('position.marginAdd', { marginAddCount: i18n.fmt.number(pos.marginAddCount) })
                        : '',
                    state3:
                      pos.partialCloseCount > 0
                        ? i18n.t('position.partialClose', { partialCloseCount: i18n.fmt.number(pos.partialCloseCount) })
                        : '',
                  })}
                </span>
              </div>
            </div>
          </header>

          {/* Unified Position Performance & Risk Hero */}
          <Panel className="overflow-hidden">
            <div className="flex flex-wrap items-baseline justify-between gap-4 p-4 sm:p-6">
              <div>
                <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
                  {pos.status === 'open'
                    ? i18n.t('position.directionalPnlInclUnrealized')
                    : pos.status === 'liquidated'
                      ? i18n.t('position.estimatedLiquidationPnl')
                      : i18n.t('analytics.directionalRealizedPnl')}
                </p>
                <p className="mt-1 font-mono text-3xl font-bold tracking-tight tabular-nums sm:text-4xl">
                  <Pnl value={pos.netPnlAssets} />
                </p>
                <p className="mt-1 font-mono text-xs text-content-tertiary">
                  {roi != null
                    ? i18n.t('position.roiOnPeakMargin', {
                        positionReturn: i18n.fmt.positionReturn(roi),
                        peakMarginAssets: i18n.fmt.formatCompactAssets(pos.peakMarginAssets),
                      })
                    : i18n.t('position.peakMargin', {
                        peakMarginAssets: i18n.fmt.formatCompactAssets(pos.peakMarginAssets),
                      })}
                </p>
                <p className="mt-1 text-xs text-content-secondary">
                  {i18n.t('position.feesVpiAndSettlementAdjustments', {
                    state: roi != null ? i18n.t('position.pnlAndRoiExclude') : i18n.t('position.pnlExcludes'),
                  })}
                </p>
                {data.attribution && (
                  <a
                    href="#currency-pnl"
                    className="action-target text-sm font-semibold text-interactive underline underline-offset-4 hover:text-content-primary"
                  >
                    {i18n.t('position.explainPL')}
                  </a>
                )}
              </div>

              <div className="text-left font-mono sm:text-right">
                <p className="text-xs text-content-tertiary">
                  {pos.status === 'open'
                    ? i18n.t('position.currentLiqBuffer')
                    : i18n.t('position.closestLiqBuffer')}
                </p>
                <p
                  className={`mt-1 text-2xl font-bold tabular-nums sm:text-4xl ${
                    pos.status === 'liquidated' || liqBuffer.tone === 'negative'
                      ? 'text-brand-orange'
                      : liqBuffer.tone === 'warning'
                        ? 'text-warning'
                        : liqBuffer.tone === 'positive' ? 'text-positive' : 'text-content-tertiary'
                  }`}
                >
                  {pos.status === 'liquidated' ? i18n.t('analytics.period000Liq') : liqBuffer.text}
                </p>
                <p className="mt-0.5 text-xs text-content-tertiary">
                  {pos.liquidationPrice
                    ? i18n.t('position.liqMaint', {
                        liquidationPrice: i18n.fmt.formatPrice(pos.liquidationPrice),
                        maintenanceMarginBps: i18n.fmt.formatPositionBpsPercent(data.maintenanceMarginBps),
                      })
                    : i18n.t('position.liquidationOutOfRangeMaint', {
                        maintenanceMarginBps: i18n.fmt.formatPositionBpsPercent(data.maintenanceMarginBps),
                      })}
                </p>
              </div>
            </div>

            <dl className="grid grid-cols-1 divide-y divide-brand-border/15 border-t border-brand-border/20 bg-app-bg/35 sm:grid-cols-2 sm:divide-x sm:divide-y-0">
              <div className="px-4 py-3 sm:px-6">
                <dt className="text-xs text-content-tertiary">{i18n.t('position.peakExposureLeverage')}</dt>
                <dd className="mt-1 font-mono text-xl font-bold tabular-nums text-neutral-info">
                  {i18n.fmt.formatCompactAssets(pos.peakNotionalAssets)}
                </dd>
                <dd className="mt-0.5 font-mono text-xs text-content-tertiary">
                  {i18n.t('position.entryMax', {
                    entryLeverageX100: i18n.fmt.formatLeverageX100(pos.entryLeverageX100),
                    maxLeverageX100: i18n.fmt.formatLeverageX100(pos.maxLeverageX100),
                    peakSize: i18n.fmt.formatPlxyQuantity(pos.peakSize),
                  })}
                </dd>
              </div>
              <div className="px-4 py-3 sm:px-6">
                <dt className="text-xs text-content-tertiary">{i18n.t('position.excursionMfeMae')}</dt>
                <dd className="mt-1 font-mono text-xl font-bold tabular-nums text-content-primary">
                  {BigInt(pos.mfePnlAssets) > 0n ? '+' : ''}
                  {i18n.fmt.formatCompactAssets(pos.mfePnlAssets, '')} /{' '}
                  {i18n.fmt.formatCompactAssets(pos.maePnlAssets)}
                </dd>
                <dd className="mt-0.5 font-mono text-xs text-content-tertiary">
                  {pos.captureRatioBps != null
                    ? i18n.t('position.capturedOfPeakMfe', {
                        captureRatioBps: i18n.fmt.formatPositionBpsPercent(pos.captureRatioBps),
                      })
                    : i18n.t('position.peakWorst', {
                        mfeBps: i18n.fmt.formatPositionBpsPercent(pos.mfeBps, true),
                        maeBps: i18n.fmt.formatPositionBpsPercent(pos.maeBps, true),
                      })}
                </dd>
              </div>
            </dl>
          </Panel>

          {/* Hero Interactive Price / PnL / Leverage Trajectory Chart */}
          <PositionLifecycleChart
            position={pos}
            priceSeries={data.priceSeries}
            events={data.events}
            protections={data.protections}
          />

          <PositionAttributionSection key={pos.positionId} data={data} />

          {/* Side-by-side Context Panels: Excursion & Risk Anatomy + Economics & Protections */}
          <div className="grid gap-4 lg:grid-cols-2">
            <Panel className="p-4 sm:p-6">
              <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
                {i18n.t('position.excursionLiquidationAnatomy')}
              </p>
              <p className="mt-1 text-xs text-content-tertiary">{i18n.t('position.howFarTheMarketMovedAgainst')}</p>

              <div className="mt-5">
                <ExcursionMiniBar
                  maeAssets={pos.maePnlAssets}
                  mfeAssets={pos.mfePnlAssets}
                  actualAssets={pos.netPnlAssets}
                  size="lg"
                />
              </div>

              <div className="mt-4 grid grid-cols-1 gap-2.5 text-xs sm:grid-cols-3 sm:gap-3">
                <div className="border border-brand-orange/25 bg-brand-orange/[0.04] p-3">
                  <p className="text-2xs font-semibold uppercase tracking-wider text-brand-orange">
                    {i18n.t('position.maeWorst')}
                  </p>
                  <p className="mt-1 font-mono text-sm font-semibold text-brand-orange">
                    {i18n.fmt.formatCompactAssets(pos.maePnlAssets)}
                  </p>
                  <p className="mt-0.5 font-mono text-xs text-content-tertiary">
                    {pos.maePrice ? `@ ${i18n.fmt.formatPrice(pos.maePrice)}` : '—'} ·{' '}
                    {i18n.fmt.formatPositionBpsPercent(pos.maeBps, true)}
                  </p>
                </div>

                <div className="border border-brand-border/25 bg-app-bg p-3">
                  <p className="text-2xs font-semibold uppercase tracking-wider text-content-tertiary">
                    {pos.status === 'open'
                      ? i18n.t('position.currentPnl')
                      : pos.status === 'liquidated'
                        ? i18n.t('position.estimatedExit')
                        : i18n.t('position.exitPnl')}
                  </p>
                  <p className="mt-1 font-mono text-sm font-semibold">
                    <Pnl value={pos.netPnlAssets} />
                  </p>
                  <p className="mt-0.5 font-mono text-xs text-content-tertiary">
                    {pos.captureRatioBps != null
                      ? i18n.t('position.mfeCap', {
                          captureRatioBps: i18n.fmt.formatPositionBpsPercent(pos.captureRatioBps),
                        })
                      : i18n.t('position.markerOnBar')}
                  </p>
                </div>

                <div className="border border-positive/25 bg-positive/[0.04] p-3">
                  <p className="text-2xs font-semibold uppercase tracking-wider text-positive">
                    {i18n.t('position.mfePeak')}
                  </p>
                  <p className="mt-1 font-mono text-sm font-semibold text-positive">
                    +{i18n.fmt.formatCompactAssets(pos.mfePnlAssets)}
                  </p>
                  <p className="mt-0.5 font-mono text-xs text-content-tertiary">
                    {pos.mfePrice ? `@ ${i18n.fmt.formatPrice(pos.mfePrice)}` : '—'} ·{' '}
                    {i18n.fmt.formatPositionBpsPercent(pos.mfeBps, true)}
                  </p>
                </div>
              </div>

              <div className="mt-5 border-t border-brand-border/20 pt-4 text-xs">
                <div className="flex flex-wrap items-baseline justify-between gap-x-2 gap-y-1">
                  <span className="font-semibold text-content-secondary">
                    {i18n.t('position.closestLiquidationProximity')}
                  </span>
                  <span className="font-mono font-semibold text-content-primary">
                    {pos.closestLiquidationBps != null
                      ? i18n.t('position.fromLiquidation', {
                          closestLiquidationBps: i18n.fmt.percent(pos.closestLiquidationBps / 100, 2),
                        })
                      : i18n.t('analytics.unit.unavailable')}
                  </span>
                </div>
                {pos.closestLiquidationAt ? (
                  <p className="mt-1 font-mono text-xs text-content-tertiary">
                    {i18n.t('position.tightestPointObservedLiqPrice', {
                      closestLiquidationAt: i18n.fmt.formatUtc(pos.closestLiquidationAt),
                      state: pos.liquidationPrice
                        ? i18n.fmt.formatPrice(pos.liquidationPrice)
                        : i18n.t('analytics.outOfRange'),
                    })}
                  </p>
                ) : null}
              </div>
            </Panel>

            <Panel className="p-4 sm:p-6">
              <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
                {i18n.t('position.economicsArmedProtections')}
              </p>
              <dl className="mt-4 divide-y divide-brand-border/15 text-xs">
                <div className="flex items-baseline justify-between gap-2 py-2">
                  <dt className="text-content-secondary">{i18n.t('position.peakPositionSize')}</dt>
                  <dd className="font-mono font-semibold text-content-primary">
                    {i18n.fmt.formatPlxyQuantity(pos.peakSize)}
                  </dd>
                </div>
                <div className="flex items-baseline justify-between gap-2 py-2">
                  <dt className="text-content-secondary">{i18n.t('position.peakLockedMargin')}</dt>
                  <dd className="font-mono text-content-primary">{i18n.fmt.formatAssets(pos.peakMarginAssets)}</dd>
                </div>
                <div className="flex items-baseline justify-between gap-2 py-2">
                  <dt className="text-content-secondary">
                    {pos.status === 'liquidated'
                      ? i18n.t('position.estimatedLiquidationPnl')
                      : i18n.t('analytics.directionalRealizedPnl')}
                  </dt>
                  <dd className="font-mono font-semibold">
                    <Pnl value={pos.realizedPnlAssets} />
                  </dd>
                </div>
                {pos.status === 'open' ? (
                  <div className="flex items-baseline justify-between gap-2 py-2">
                    <dt className="text-content-secondary">{i18n.t('position.unrealizedPnlLive')}</dt>
                    <dd className="font-mono font-semibold">
                      <Pnl value={pos.unrealizedPnlAssets} />
                    </dd>
                  </div>
                ) : null}
                <div className="flex items-baseline justify-between gap-2 py-2">
                  <dt className="text-content-secondary">{i18n.t('position.cost.fees')}</dt>
                  <dd className="font-mono text-content-primary">{i18n.fmt.formatAssets(pos.totalFeesAssets)}</dd>
                </div>
                <div className="flex items-baseline justify-between gap-2 py-2">
                  <dt className="text-content-secondary">{i18n.t('analytics.netVpi')}</dt>
                  <dd className="text-right font-mono">
                    <VpiImpact vpiAssets={pos.totalVpiAssets} />
                  </dd>
                </div>
                {BigInt(pos.totalKeeperBountyAssets) > 0n ? (
                  <div className="flex items-baseline justify-between gap-2 py-2">
                    <dt className="text-content-secondary">{i18n.t('analytics.liquidationKeeperBounty')}</dt>
                    <dd className="font-mono text-brand-orange">
                      {i18n.fmt.formatAssets(pos.totalKeeperBountyAssets)}
                    </dd>
                  </div>
                ) : null}
              </dl>

              <div className="mt-4 border-t border-brand-border/20 pt-4">
                <p className="text-xs font-semibold uppercase tracking-wider text-content-tertiary">
                  {i18n.t('position.tpSlProtectionEvents', { count: data.protections.length })}
                </p>
                {data.protections.length > 0 ? (
                  <ul className="mt-2 space-y-1.5 text-xs">
                    {data.protections.map((pr) => {
                      const trig =
                        typeof pr.snapshot.triggerPrice === 'string'
                          ? pr.snapshot.triggerPrice
                          : typeof pr.snapshot.triggerPrice === 'number'
                            ? String(pr.snapshot.triggerPrice)
                            : null
                      return (
                        <li
                          key={`${pr.protectionId}-${pr.blockNumber}-${String(pr.logIndex)}`}
                          className="flex items-center justify-between gap-2 border border-brand-border/20 bg-app-bg px-3 py-1.5 font-mono text-xs"
                        >
                          <span className="text-content-primary">
                            #{pr.protectionId} · {pr.eventName}
                          </span>
                          <span className="text-content-secondary">
                            {trig
                              ? i18n.t('position.trigger', { trig: i18n.fmt.formatPrice(trig) })
                              : i18n.t('analytics.block', { blockNumber: pr.blockNumber })}
                          </span>
                        </li>
                      )
                    })}
                  </ul>
                ) : (
                  <p className="mt-1.5 text-xs text-content-tertiary">
                    {i18n.t('position.noPositionprotectionbookTpSlEventsRecorded')}
                  </p>
                )}
              </div>
            </Panel>
          </div>

          {/* Full Chronological Step-by-Step Lifecycle Timeline */}
          <section aria-labelledby="position-timeline-title" className="space-y-3">
            <div>
              <h2 id="position-timeline-title" className="text-xl font-semibold">
                {i18n.t('position.positionLifecycleTimeline', { count: data.events.length })}
              </h2>
              <p className="mt-1 text-xs text-content-tertiary">
                {i18n.t('position.eachFillShowsDirectionalPnlBefore')}
              </p>
            </div>

            <Panel>
              {data.events.length > 0 ? (
                <div className="overflow-x-auto">
                  <table className="wallet-activity w-full sm:min-w-3xl text-left text-sm">
                    <caption className="sr-only">
                      {i18n.t('position.chronologicalPositionLifecycleEventsFromOpen')}
                    </caption>
                    <thead className="border-b border-brand-border/25 bg-app-bg/40 text-xs font-medium text-content-secondary">
                      <tr>
                        <th scope="col" className="whitespace-nowrap py-3 pl-4 pr-3">
                          {i18n.t('analytics.timeUtc')}
                        </th>
                        <th scope="col" className="whitespace-nowrap px-3 py-3">
                          {i18n.t('analytics.tx')}
                        </th>
                        <th scope="col" className="whitespace-nowrap px-3 py-3">
                          {i18n.t('analytics.action')}
                        </th>
                        <th scope="col" className="whitespace-nowrap px-3 py-3 text-right">
                          {i18n.t('analytics.price')}
                        </th>
                        <th scope="col" className="whitespace-nowrap px-3 py-3 text-right">
                          {i18n.t('position.sizeTotal')}
                        </th>
                        <th scope="col" className="whitespace-nowrap px-3 py-3 text-right">
                          {i18n.t('position.marginLev')}
                        </th>
                        <th scope="col" className="whitespace-nowrap px-3 py-3 text-right">
                          {i18n.t('position.liqAfter')}
                        </th>
                        <th scope="col" className="whitespace-nowrap px-3 py-3">
                          {i18n.t('analytics.protections')}
                        </th>
                        <th scope="col" className="whitespace-nowrap py-3 pl-3 pr-4 text-right">
                          {i18n.t('position.pnlFee')}
                        </th>
                      </tr>
                    </thead>
                    <tbody>
                      {data.events.map((ev) => (
                        <tr
                          key={ev.id}
                          className="border-b border-brand-border/15 last:border-0 hover:bg-app-bg/35"
                        >
                          <td
                            data-field="time"
                            className="whitespace-nowrap py-3 pl-4 pr-3 align-top font-mono text-xs text-content-secondary"
                          >
                            {i18n.fmt.formatUtc(ev.occurredAt)}
                          </td>
                          <td data-field="tx" className="whitespace-nowrap px-3 py-3 align-top">
                            <TxHashLink txHash={ev.txHash} eventId={ev.id} />
                          </td>
                          <td className="whitespace-nowrap px-3 py-3 align-top">
                            <StatusPill tone={actionTone(ev.action)} label={i18n.activity(ev.action)} />
                          </td>
                          <td
                            data-label={i18n.t('analytics.price')}
                            className="whitespace-nowrap px-3 py-3 align-top text-right font-mono text-xs tabular-nums text-content-primary"
                          >
                            {ev.price ? i18n.fmt.formatPrice(ev.price) : '—'}
                          </td>
                          <td
                            data-label={i18n.t('position.sizeTotal')}
                            className="whitespace-nowrap px-3 py-3 align-top text-right font-mono text-xs tabular-nums max-sm:text-left"
                          >
                            {ev.sizeDelta !== '0' ? (
                              <div className="text-content-secondary">
                                {ev.sizeDelta.startsWith('-') ? '−' : '+'}
                                {i18n.fmt.formatPlxyQuantity(ev.sizeDelta.replace(/^-/, ''))}
                              </div>
                            ) : (
                              <div className="text-brand-yellow">
                                {i18n.t('position.margin', {
                                  marginDeltaAssets: i18n.fmt.formatCompactAssets(ev.marginDeltaAssets),
                                })}
                              </div>
                            )}
                            <div className="mt-0.5 text-xs font-semibold text-content-primary">
                              →{' '}
                              {ev.resultingSize === '0'
                                ? i18n.t('analytics.flat')
                                : i18n.fmt.formatPlxyQuantity(ev.resultingSize)}
                            </div>
                          </td>
                          <td
                            data-label={i18n.t('position.marginLev')}
                            className="whitespace-nowrap px-3 py-3 align-top text-right font-mono text-xs tabular-nums"
                          >
                            <div className="text-content-primary">
                              {i18n.fmt.formatCompactAssets(ev.resultingMarginAssets)}
                            </div>
                            <div className="mt-0.5 text-xs text-brand-peach">
                              {ev.resultingLeverageX100 > 0
                                ? i18n.fmt.formatLeverageX100(ev.resultingLeverageX100)
                                : '0×'}
                            </div>
                          </td>
                          <td
                            data-label={i18n.t('position.liqAfter')}
                            className="whitespace-nowrap px-3 py-3 align-top text-right font-mono text-xs tabular-nums text-content-secondary max-sm:text-left"
                          >
                            {ev.resultingLiquidationPrice
                              ? i18n.fmt.formatPrice(ev.resultingLiquidationPrice)
                              : '—'}
                          </td>
                          <td
                            data-field="protections"
                            data-label={i18n.t('analytics.protections')}
                            className={`px-3 py-3 align-top ${ev.activityType === 'Open' ? '' : 'max-sm:hidden'}`}
                          >
                            {ev.activityType === 'Open' ? (
                              <OrderProtectionsInlineChecklist protections={ev.orderProtections} />
                            ) : (
                              <span className="font-mono text-xs text-content-tertiary">—</span>
                            )}
                          </td>
                          <td
                            data-label={i18n.t('position.pnlFee')}
                            className="whitespace-nowrap py-3 pl-3 pr-4 align-top text-right font-mono text-xs tabular-nums"
                          >
                            {ev.pnlAssets != null ? (
                              <div>
                                <Pnl value={ev.pnlAssets} />
                              </div>
                            ) : null}
                            {ev.feeAssets != null && ev.feeAssets !== '0' ? (
                              <div className="text-xs text-content-tertiary">
                                {i18n.t('position.feeFeeassets', {
                                  feeAssets: i18n.fmt.formatCompactAssets(ev.feeAssets),
                                })}
                              </div>
                            ) : ev.pnlAssets == null ? (
                              <span className="text-content-tertiary">—</span>
                            ) : null}
                          </td>
                        </tr>
                      ))}
                    </tbody>
                  </table>
                </div>
              ) : (
                <EmptyState
                  title={i18n.t('position.noIndexedFillEvents')}
                  message={i18n.t('position.thisLivePositionHasNotYet')}
                />
              )}
            </Panel>
          </section>
        </>
      )}
    </AnalyticsPage>
  )
}
