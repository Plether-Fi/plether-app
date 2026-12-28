import { PERPS_RELEASE_IS_DEPLOYED, PERPS_SETTLEMENT_TOKEN_LABEL } from '../contracts/perpsAddresses'
import { PerpsDeploymentPending } from '../components/PerpsDeploymentPending'
import { useCallback, useEffect, useMemo, useRef, useState, type ReactNode } from 'react'
import { DxyBasketPanel } from '../components/DxyBasketPanel'
import { DxyBasketComponentsRail } from '../components/DxyBasketComponentsRail'
import { PerpsAccountPanel, type PerpsAccountTab } from '../components/PerpsAccountPanel'
import { PerpsInstrumentPanel, type PerpsInstrumentStat } from '../components/PerpsInstrumentPanel'
import { PerpsPoolLiquidityDetails } from '../components/PerpsPoolLiquidityDetails'
import { PerpsMarketStatePanel } from '../components/PerpsMarketStatePanel'
import { getPerpsMarketSchedule } from '../utils/perpsMarketSchedule'
import { PerpsTradeTicket } from '../components/PerpsTradeTicket'
import { INFO_TOOLTIP_PANEL_CLASS_NAME, TokenAmount } from '../components/ui'
import { useProtocolConfig } from '../api'
import { usePerpsAccount, usePerpsDocumentTitle, usePerpsHistory, usePerpsMarket } from '../hooks'
import { trackPerpsPageViewed } from '../analytics/perps'
import { usePerpsIdentity } from '../perps-aa'
import { DOCS_LINKS } from '../config/docs'
import { useProtectionConfiguration } from '../hooks/useProtectionConfiguration'
import { PerpsProtectionPanel } from '../components/PerpsProtectionPanel'
import { PROTECTION_RELEASE_ENABLED } from '../contracts/positionProtection'
import { isLegalTermsGateBlocking, useLegalTermsGateStore } from '../stores/legalTermsGateStore'
import { hasAcceptedCurrentLegal, useSettingsStore } from '../stores/settingsStore'
import { usePerpsUiStore } from '../stores/perpsUiStore'
import { useSponsoredTransactionsChoicePending } from '../stores/sponsoredTransactionsPromptStore'
import { isSepoliaDeployment } from '../utils/deployment'

function displayValue(value: string | undefined, isLoading: boolean): string {
  if (value) return value
  return isLoading ? '...' : '--'
}

function assetsValue(value: string | undefined, isLoading: boolean): ReactNode {
  if (value) return <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={value} />
  return isLoading ? '...' : '--'
}

function formatMarkAge(ageSeconds: number): string {
  if (!Number.isFinite(ageSeconds) || ageSeconds < 0) return 'unknown age'
  if (ageSeconds < 60) return `${ageSeconds.toString()}s ago`

  const minutes = Math.floor(ageSeconds / 60)
  const seconds = ageSeconds % 60
  if (minutes < 60) return seconds > 0 ? `${minutes.toString()}m ${seconds.toString()}s ago` : `${minutes.toString()}m ago`

  const hours = Math.floor(minutes / 60)
  const remainingMinutes = minutes % 60
  if (hours < 24) return remainingMinutes > 0 ? `${hours.toString()}h ${remainingMinutes.toString()}m ago` : `${hours.toString()}h ago`

  const days = Math.floor(hours / 24)
  const remainingHours = hours % 24
  return remainingHours > 0 ? `${days.toString()}d ${remainingHours.toString()}h ago` : `${days.toString()}d ago`
}

export function Perps() {
  return PERPS_RELEASE_IS_DEPLOYED ? <LivePerps /> : <PerpsDeploymentPending />
}

function PerpsLiveInstrumentPanel({
  perpsMarket,
}: {
  perpsMarket: ReturnType<typeof usePerpsMarket>
}) {
  const [nowSeconds, setNowSeconds] = useState(() => Math.floor(Date.now() / 1000))

  useEffect(() => {
    const interval = window.setInterval(() => {
      setNowSeconds(Math.floor(Date.now() / 1000))
    }, 5_000)

    return () => {
      window.clearInterval(interval)
    }
  }, [])

  const dxyFreshnessTooltip = useMemo(() => {
    if (perpsMarket.oracleFreshness === 'checking') return 'checking backend for a fresh update'

    if (!perpsMarket.oracleFreshnessTime) return undefined

    const ageSeconds = Math.max(0, nowSeconds - perpsMarket.oracleFreshnessTime)
    return `updated ${formatMarkAge(ageSeconds)}`
  }, [
    nowSeconds,
    perpsMarket.oracleFreshness,
    perpsMarket.oracleFreshnessTime,
  ])

  const instrumentStats = useMemo<PerpsInstrumentStat[]>(
    () => {
      const costOfCarryTooltip = (
        <div className="w-full space-y-3 text-left leading-5">
          <p>
            Annualized max carry paid by traders to LPs for the part of a position&apos;s worst-case
            payout backed by pool capital.
          </p>
          <p>
            This is not a funding rate; both sides can pay carry at the same time. The actual
            {PERPS_SETTLEMENT_TOKEN_LABEL} amount depends on borrow base, side utilization, and elapsed time.
          </p>
        </div>
      )

      return [
        {
          label: 'PLXY Perp price',
          value: displayValue(perpsMarket.oraclePrice, perpsMarket.isLoading),
          freshness: perpsMarket.oracleFreshness,
          freshnessTooltip: dxyFreshnessTooltip,
          tooltip: 'The oracle-derived dollar-oriented mark, not a guaranteed execution price. Final execution may differ because of oracle confidence; VPI, fees, and execution rewards are separate adjustments.',
          tooltipDocsLink: DOCS_LINKS.perpsPrice,
          tooltipClassName: INFO_TOOLTIP_PANEL_CLASS_NAME,
          tooltipPosition: 'bottom',
          hoverDetails: (
            <DxyBasketComponentsRail
              components={perpsMarket.latestBasket?.components}
              priceChanges={perpsMarket.basketComponentPriceChanges}
              isLoading={perpsMarket.isBasketComponentsLoading}
              isError={perpsMarket.isBasketComponentsError}
              nowSeconds={nowSeconds}
              docsLink={DOCS_LINKS.direction}
            />
          ),
        },
        {
          label: '24h change',
          value: displayValue(perpsMarket.priceChange24h, perpsMarket.isStatsLoading),
          tone: perpsMarket.priceChange24hTone,
        },
        {
          label: '24h volume',
          value: assetsValue(perpsMarket.volume24h, perpsMarket.isStatsLoading),
        },
        {
          label: 'Directional limit used',
          directionalLimit: {
            usagePercent: perpsMarket.directionalLimit?.usagePercent,
            side: perpsMarket.directionalLimit?.side,
            totalExposure: assetsValue(perpsMarket.directionalLimit?.totalExposure, perpsMarket.isLoading),
            netExposure: assetsValue(perpsMarket.directionalLimit?.netExposure, perpsMarket.isLoading),
            limit: assetsValue(perpsMarket.directionalLimit?.limit, perpsMarket.isLoading),
            isLoading: perpsMarket.isLoading,
          },
        },
        {
          label: 'Free pool liquidity',
          value: assetsValue(perpsMarket.availableLiquidity, perpsMarket.isLoading),
          hoverDetailsType: 'pool-liquidity',
          hoverDetailsLabel: 'Free pool liquidity details',
          hoverDetails: (
            <PerpsPoolLiquidityDetails
              poolAssets={perpsMarket.raw.poolAssets}
              freeAssets={perpsMarket.raw.freeAssets}
              juniorPrincipal={assetsValue(perpsMarket.poolCapital?.juniorPrincipal, perpsMarket.isLoading)}
              seniorPrincipal={assetsValue(perpsMarket.poolCapital?.seniorPrincipal, perpsMarket.isLoading)}
              juniorSharePercent={perpsMarket.poolCapital?.juniorSharePercent}
              seniorSharePercent={perpsMarket.poolCapital?.seniorSharePercent}
              seniorStatus={perpsMarket.poolCapital?.seniorStatus}
              seniorImpairment={assetsValue(perpsMarket.poolCapital?.seniorImpairment, perpsMarket.isLoading)}
              isJuniorExhausted={perpsMarket.poolCapital?.isJuniorExhausted}
              isEmpty={perpsMarket.poolCapital?.isEmpty}
              isLoading={perpsMarket.isLoading}
              docsLink={DOCS_LINKS.poolLiquidity}
            />
          ),
        },
        {
          label: 'Cost of carry',
          value: displayValue(perpsMarket.costOfCarry, perpsMarket.isLoading),
          tooltip: costOfCarryTooltip,
          tooltipDocsLink: DOCS_LINKS.marketCostOfCarry,
          tooltipClassName: INFO_TOOLTIP_PANEL_CLASS_NAME,
          tooltipPosition: 'left',
        },
      ]
    },
    [
      perpsMarket.availableLiquidity,
      perpsMarket.basketComponentPriceChanges,
      perpsMarket.costOfCarry,
      perpsMarket.directionalLimit,
      dxyFreshnessTooltip,
      perpsMarket.isLoading,
      perpsMarket.isBasketComponentsError,
      perpsMarket.isBasketComponentsLoading,
      perpsMarket.isStatsLoading,
      perpsMarket.latestBasket,
      perpsMarket.oracleFreshness,
      perpsMarket.oraclePrice,
      perpsMarket.poolCapital,
      perpsMarket.priceChange24h,
      perpsMarket.priceChange24hTone,
      perpsMarket.raw.poolAssets,
      perpsMarket.raw.freeAssets,
      perpsMarket.volume24h,
      nowSeconds,
    ]
  )

  return <PerpsInstrumentPanel stats={instrumentStats} poolCapacity={perpsMarket.poolCapacity} />
}

function LivePerps() {
  const perpsIdentity = usePerpsIdentity()
  const perpsMarket = usePerpsMarket()
  usePerpsDocumentTitle(perpsMarket.oraclePrice)
  const protectionConfiguration = useProtectionConfiguration()
  const protocolConfig = useProtocolConfig()
  const perpsAccount = usePerpsAccount(perpsMarket.raw.markPrice)
  const legalGateBlocking = useLegalTermsGateStore(isLegalTermsGateBlocking)
  const sponsoredChoicePending = useSponsoredTransactionsChoicePending(perpsIdentity.kernelGasPreferenceScope)
  const analyticsConsent = useSettingsStore(state => state.analyticsConsent)
  const onboardingDismissed = useSettingsStore(state => isSepoliaDeployment()
    ? state.sepoliaWelcomeDismissed : hasAcceptedCurrentLegal(state))
  const [isHistoryTabActive, setIsHistoryTabActive] = useState(false)
  const perpsHistory = usePerpsHistory({
    activityEnabled: isHistoryTabActive,
  })
  const [scheduleClockSeconds, setScheduleClockSeconds] = useState(() => Math.floor(Date.now() / 1000))
  const [closePositionRequestId, setClosePositionRequestId] = useState(0)
  const [openProtectionEditOnMount, setOpenProtectionEditOnMount] = useState(false)
  const trackedPageViewRef = useRef(false)

  const handleAccountTabChange = useCallback((activeTab: PerpsAccountTab) => {
    setIsHistoryTabActive(activeTab === 'history')
    if (activeTab !== 'protections') {
      setOpenProtectionEditOnMount(false)
    }
  }, [])

  const handleAccountRefresh = useCallback(async () => {
    const accountRefresh = perpsAccount.refetchDynamic()
    void perpsMarket.refetchDynamic()
    void perpsHistory.refetch()
    await accountRefresh
  }, [perpsAccount, perpsHistory, perpsMarket])

  const handleAccountRefreshVoid = useCallback(() => {
    void handleAccountRefresh()
  }, [handleAccountRefresh])

  const handleOpenProtectionEdit = useCallback(() => {
    setOpenProtectionEditOnMount(true)
  }, [])

  const handleClosePosition = useCallback(() => {
    setClosePositionRequestId((requestId) => requestId + 1)
  }, [])

  useEffect(() => {
    if (analyticsConsent !== 'granted' || trackedPageViewRef.current) return
    trackedPageViewRef.current = true
    trackPerpsPageViewed()
  }, [analyticsConsent])

  useEffect(() => {
    const interval = window.setInterval(() => {
      setScheduleClockSeconds(Math.floor(Date.now() / 1000))
    }, 30_000)

    return () => {
      window.clearInterval(interval)
    }
  }, [])

  const marketSchedule = useMemo(
    () => getPerpsMarketSchedule(new Date(scheduleClockSeconds * 1000), perpsMarket.marketPhase),
    [scheduleClockSeconds, perpsMarket.marketPhase]
  )

  const bridgeDepositModalOpen = usePerpsUiStore((state) => state.bridgeDepositModalOpen)
  const suppressBridgeChainMismatch =
    bridgeDepositModalOpen &&
    perpsIdentity.status === 'blocked' &&
    perpsIdentity.error?.code === 'CHAIN_MISMATCH'

  return (
    <div className="space-y-4">
      {perpsIdentity.isAaManifestConfigured && !suppressBridgeChainMismatch && (
        perpsIdentity.status === 'selection-required' ||
        perpsIdentity.status === 'continuity-required' ||
        perpsIdentity.status === 'blocked'
      ) ? (
        <div className="border border-brand-orange/40 bg-brand-orange/10 p-4 text-sm leading-5 text-content-primary">
          <div className="font-semibold text-brand-orange">Trading Account action required</div>
          <p className="mt-1 text-content-secondary">
            {perpsIdentity.error?.message ??
              (perpsIdentity.status === 'selection-required'
                ? 'Your connected wallet will remain the owner and signature surface for a Plether Trading Account. Positions, margin, orders, and claims will belong to that Trading Account.'
                : 'Plether updated its testnet deployment. Confirm the updated Trading Account configuration before continuing. The app will not fall back to the owner wallet.')}
          </p>
          {(perpsIdentity.status === 'selection-required' ||
            perpsIdentity.status === 'continuity-required') &&
          perpsIdentity.proposedIdentity ? (
            <button
              type="button"
              className="mt-3 border border-[#FFAB96] bg-[#FFAB96] px-4 py-2 text-sm font-semibold text-[#250917] hover:bg-[#FF572D] hover:text-[#FFF5F9]"
              onClick={() => {
                perpsIdentity.confirmIdentityAfterContinuityCheck()
              }}
            >
              {perpsIdentity.status === 'selection-required'
                ? 'Use Plether Trading Account'
                : 'Confirm updated Trading Account'}
            </button>
          ) : null}
        </div>
      ) : null}
      <div className="flex flex-col gap-4 sm:gap-6 xl:flow-root">
        <div className="flex min-w-0 flex-col gap-4 sm:gap-6 xl:float-left xl:mb-6 xl:w-[calc(100%_-_clamp(340px,28vw,380px)_-_1.5rem)]">
          <PerpsLiveInstrumentPanel perpsMarket={perpsMarket} />
          <a
            href="#trading-pane"
            className="not-focus:sr-only focus:fixed focus:top-4 focus:left-4 focus:z-[60] focus:bg-brand-peach focus:px-4 focus:py-2 focus:font-semibold focus:text-app-bg"
          >
            Skip to trading pane
          </a>
          <DxyBasketPanel
            entryPriceRaw={perpsAccount.position?.exists ? perpsAccount.position.entryPrice : undefined}
            liquidationPriceRaw={perpsAccount.position?.liquidationPrice}
            capPrice={perpsAccount.capPrice ?? perpsMarket.raw.capPrice}
            takeProfitPriceRaw={perpsAccount.activePositionProtection?.takeProfitTriggerPrice}
            stopLossPriceRaw={perpsAccount.activePositionProtection?.stopLossTriggerPrice}
            marketPhase={perpsMarket.marketPhase}
            marketCurrentDuration={marketSchedule.currentDuration}
            orderHistory={perpsHistory.orderHistory}
          />
        </div>

        <div
          id="trading-pane"
          role="region"
          aria-label="Trading pane"
          tabIndex={-1}
          className="min-w-0 scroll-mt-48 sm:scroll-mt-36 xl:float-right xl:w-[clamp(340px,28vw,380px)]"
        >
          <div className="-mb-px">
            <PerpsMarketStatePanel
              currentPhase={perpsMarket.marketPhase}
              currentDuration={marketSchedule.currentDuration}
              nextPhase={marketSchedule.nextPhase}
              nextDuration={marketSchedule.nextDuration}
            />
          </div>
          <PerpsTradeTicket
            enableLiveTrading
            autoDepositOnConnect={onboardingDismissed && !legalGateBlocking && !sponsoredChoicePending
              && perpsIdentity.status === 'ready'
              && perpsAccount.snapshotStatus === 'ready' && !perpsAccount.isLoading
              && !perpsAccount.isRefreshing && !perpsAccount.error}
            oraclePriceRaw={perpsMarket.raw.markPrice}
            oraclePublishTime={perpsMarket.oracleFreshnessTime}
            oraclePriceDisplay={perpsMarket.oraclePrice}
            latestBasket={perpsMarket.latestBasket}
            adverseConfidenceMultiplierBps={protocolConfig.data?.data.constants.adverseConfidenceMultiplierBps}
            oracleFrozen={perpsMarket.oracleFrozen}
            oracleFreshness={perpsMarket.oracleFreshness}
            availableToTradeRaw={perpsAccount.freeBuyingPowerAssets ?? perpsAccount.withdrawableAssets}
            availableToTradeAmount={perpsAccount.display.availableToTrade}
            settlementBalanceAssetsRaw={perpsAccount.settlementBalanceAssets}
            positionEquityAssetsRaw={perpsAccount.positionEquityAssets}
            withdrawableAssetsRaw={perpsAccount.withdrawableAssets}
            walletAssetsRaw={perpsAccount.walletAssets}
            ownerWalletAssetsRaw={perpsAccount.ownerWalletAssets}
            tradingAccountAssetsRaw={perpsAccount.tradingAccountAssets}
            marginAllowanceAssets={perpsAccount.marginAllowanceAssets}
            accountError={perpsAccount.error}
            currentPosition={perpsAccount.position}
            currentPositionSide={perpsAccount.position?.direction}
            closePositionRequestId={closePositionRequestId}
            pendingOrders={perpsAccount.pendingOrders}
            orderHistory={perpsHistory.orderHistory}
            ordersIndexedThroughBlockRaw={perpsHistory.ordersIndexedThroughBlockRaw}
            pendingOrderCount={perpsAccount.pendingOrders.length}
            activePositionProtectionId={perpsAccount.activePositionProtectionId}
            activePositionProtection={perpsAccount.activePositionProtection}
            protectionConfiguration={protectionConfiguration}
            protectionCapPrice={perpsAccount.capPrice ?? perpsMarket.raw.capPrice}
            maxPendingOrders={perpsAccount.maxPendingOrders}
            firstPendingOrderId={perpsAccount.firstPendingOrderId}
            firstPendingOrderExpiryTime={perpsAccount.firstPendingOrderExpiryTime}
            longOpenCapacityAssets={perpsMarket.raw.longOpenCapacityAssets}
            shortOpenCapacityAssets={perpsMarket.raw.shortOpenCapacityAssets}
            minOpenNotionalAssets={perpsMarket.raw.minOpenNotionalAssets}
            minNewPositionNotionalAssets={perpsMarket.raw.minNewPositionNotionalAssets}
            maintenanceMarginBps={perpsMarket.raw.maintenanceMarginBps}
            fadMarginBps={perpsMarket.raw.fadMarginBps}
            initialMarginBps={perpsMarket.raw.initialMarginBps}
            executionFeeBps={perpsMarket.raw.executionFeeBps}
            minOpenSlippageToleranceBps={perpsMarket.raw.minOpenSlippageToleranceBps}
            marketPhase={perpsMarket.marketPhase}
            marketCurrentDuration={marketSchedule.currentDuration}
            onAccountRefresh={handleAccountRefresh}
          />
        </div>

        <div className="min-w-0 xl:clear-left xl:float-left xl:w-[calc(100%_-_clamp(340px,28vw,380px)_-_1.5rem)]">
          <PerpsAccountPanel
            positionProtection={perpsAccount.activePositionProtection}
            protectionCapPrice={perpsAccount.capPrice ?? perpsMarket.raw.capPrice}
            onOpenProtectionEdit={handleOpenProtectionEdit}
            protectionContent={PROTECTION_RELEASE_ENABLED || perpsAccount.activePositionProtection ? <PerpsProtectionPanel protection={perpsAccount.activePositionProtection} position={perpsAccount.position} rawMark={perpsMarket.raw.markPrice} cap={perpsAccount.capPrice ?? perpsMarket.raw.capPrice} configuration={protectionConfiguration} pendingOrders={perpsAccount.pendingOrders.length} availableFreeSettlementAssets={perpsAccount.carryProjection?.freeSettlementAssets} initialOpenEdit={openProtectionEditOnMount} onRefresh={handleAccountRefreshVoid} /> : undefined}
            position={perpsAccount.position}
            equityAssets={perpsAccount.positionEquityAssets}
            freeBuyingPowerAssets={perpsAccount.freeBuyingPowerAssets}
            traderClaimBalanceAssets={perpsAccount.traderClaimBalanceAssets}
            fadMarginBps={perpsMarket.raw.fadMarginBps}
            marketPhase={perpsMarket.marketPhase}
            marketCurrentDuration={marketSchedule.currentDuration}
            pendingOrders={perpsAccount.pendingOrders}
            orderHistory={perpsHistory.orderHistory}
            tradeHistory={perpsHistory.tradeHistory}
            isConnected={perpsAccount.isConnected}
            isLoading={perpsAccount.isLoading || perpsIdentity.status === 'loading'}
            accountError={perpsAccount.error}
            accountStatus={perpsAccount.snapshotStatus}
            isOrderHistoryLoading={perpsHistory.isOrderHistoryLoading}
            isTradeHistoryLoading={perpsHistory.isTradeHistoryLoading}
            orderHistoryError={perpsHistory.orderHistoryError}
            tradeHistoryError={perpsHistory.tradeHistoryError}
            onActiveTabChange={handleAccountTabChange}
            onAccountRefresh={handleAccountRefreshVoid}
            onClosePosition={handleClosePosition}
          />
        </div>
      </div>
    </div>
  )
}

export default Perps
