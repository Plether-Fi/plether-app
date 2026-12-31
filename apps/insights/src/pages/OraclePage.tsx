import { admissionCheck, rejectionReason } from '../i18n/oracle/checks'
import { type Messages, useMessages } from '../i18n/oracle'
import { Link, useSearchParams } from 'react-router-dom'
import { InsightsApiError, oracleFeedPath, useMarketFadRisk, useOracleHealth } from '../api'
import { DataFreshnessBanner } from '../components/DataFreshnessBanner'
import { OracleHealthBlocks } from '../components/OracleHealthBlocks'
import { OraclePriceLink } from '../components/OraclePriceLink'
import { oracleCard } from '../share/markets'
import { SharedSelection } from '../components/SharedSelection'
import { ShareCardModal } from '../components/ShareCardModal'
import { StatusPill, type StatusTone } from '../components/StatusPill'
import { UncertaintyBandCell } from '../components/UncertaintyBandCell'
import { DashboardHeading, EmptyState, ErrorState, LoadingState, Panel } from '../components/ui'
import { useProtocolContext } from '../hooks/useProtocolContext'
import { resolvePerpsChain } from '../utils/chain'
import { computeAggregateBasketUncertaintyBps, computeComponentBasketImpactBps } from '../utils/uncertainty'

function overallTone(status: string | undefined): StatusTone {
  if (status === 'healthy') return 'live'
  if (status === 'stale') return 'stale'
  if (status === 'degraded') return 'degraded'
  if (status === 'frozen') return 'blocked'
  return 'unknown'
}

function checkTone(status: string): StatusTone {
  if (status === 'passed') return 'live'
  if (status === 'warning') return 'degraded'
  if (status === 'failed') return 'blocked'
  return 'unknown'
}

function checkGlyph(status: string): string {
  if (status === 'passed') return '✓'
  if (status === 'warning') return '!'
  if (status === 'failed') return '✕'
  return '○'
}

function formatNormalizedFxPrice(i18n: Messages, raw: string): string {
  if (!/^\d+$/.test(raw)) return raw
  const num = Number(raw) / 1e8
  if (!Number.isFinite(num)) return raw
  return i18n.fmt.decimal(num, 5)
}

export function OraclePage() {
  const i18n = useMessages()
  const protocol = useProtocolContext()
  const oracleQuery = useOracleHealth()
  const fadRiskQuery = useMarketFadRisk()
  const data = oracleQuery.data
  const fadData = fadRiskQuery.data
  const awaitingDeploy =
    oracleQuery.error instanceof InsightsApiError && oracleQuery.error.status === 404

  const chainId = data?.network.chainId ?? protocol.chainId
  const chain = resolvePerpsChain(chainId)
  const releaseVersion = data?.network.releaseVersion ?? protocol.releaseVersion

  const bannerTone: StatusTone = awaitingDeploy
    ? 'unknown'
    : oracleQuery.isError
      ? 'blocked'
      : data
        ? overallTone(data.overallStatus)
        : 'unknown'

  const bannerLabel = awaitingDeploy
    ? i18n.t('oracle.awaitingOracleHealthBackendDeploy')
    : oracleQuery.isError
      ? i18n.t('oracle.oracleTelemetryUnavailable')
      : data
        ? i18n.t('oracle.oracleRegime', {
            overallStatus: i18n.code(data.overallStatus),
            regime: i18n.code(data.regime),
          })
        : i18n.t('oracle.loadingOracleTelemetry')

  const frozen = data?.overallStatus === 'frozen' || data?.regime === 'Frozen' || data?.live.oracleFrozen
  const markLabel = frozen
    ? data.overallStatus === 'stale'
      ? i18n.t('oracle.staleFrozen')
      : i18n.t('analytics.frozen')
    : data?.overallStatus === 'stale'
      ? i18n.t('analytics.stale')
      : data?.overallStatus === 'degraded'
        ? i18n.t('analytics.degraded')
        : data?.overallStatus && data.overallStatus !== 'healthy'
          ? i18n.code(data.overallStatus.charAt(0).toUpperCase() + data.overallStatus.slice(1))
          : data?.regime
            ? i18n.code(data.regime)
            : i18n.t('analytics.unknown')
  const markTone: StatusTone = frozen
    ? 'blocked'
    : bannerTone === 'live' && data?.regime !== 'Live'
      ? 'unknown'
      : bannerTone

  const maxConfLimit = data?.thresholds.maxConfidenceRatioBps ?? 50
  const aggregateBasketUncertaintyBps = data ? computeAggregateBasketUncertaintyBps(data.components) : null
  const basketUncertaintyExceeded =
    aggregateBasketUncertaintyBps != null && maxConfLimit > 0 && aggregateBasketUncertaintyBps > maxConfLimit
  const [params] = useSearchParams()
  const oracleShareCards = (['health', 'price'] as const).flatMap((view) => {
    const card = oracleCard(data, view)
    return card
      ? [
          {
            id: view,
            label: view === 'health' ? i18n.t('oracle.feedHealth') : i18n.t('oracle.priceMovement'),
            data: card,
          },
        ]
      : []
  })
  const selectedShare = oracleShareCards.find((card) => card.id === params.get('card'))

  return (
    <div className="space-y-8">
      <DataFreshnessBanner
        loading={oracleQuery.isLoading}
        tone={bannerTone}
        statusLabel={bannerLabel}
        networkName={chain.name}
        isTestnet={chain.isTestnet}
        releaseVersion={releaseVersion}
        blockNumber={null}
        observedAt={data?.observedAt ?? protocol.observedAt}
        note={i18n.t('oracle.pletheroracle6FeedPythFxBasket')}
      />

      <header className="flex flex-wrap items-start justify-between gap-4">
        <DashboardHeading
          label={i18n.t('oracle.oracleAdmissionRejectionHealth')}
          title={i18n.t('oracle.pythFxBasketValueGuardTelemetry')}
        >
          {i18n.rich('oracle.liveVerificationOfThe6Currency', {
            link: (
              <Link
                to="/protocol/contracts/pletherOracle"
                className="font-mono text-xs text-brand-peach hover:underline"
              >
                {'PletherOracle'}
              </Link>
            ),
          })}
        </DashboardHeading>
        <div className="flex flex-wrap items-center gap-3 text-sm font-semibold">
          {oracleShareCards.length > 0 ? (
            <ShareCardModal cards={oracleShareCards} initialCardId={selectedShare?.id} />
          ) : null}
          <Link
            to={`/oracle/updates/${data?.live.latestUpdateId ?? 'latest'}`}
            className="action-target border border-brand-peach/50 bg-brand-peach/15 px-4 py-2 font-mono leading-5 text-brand-peach transition-colors hover:bg-brand-peach/25"
          >
            {i18n.t('oracle.inspectLatestUpdate')}
          </Link>
        </div>
      </header>
      {['health', 'price'].includes(params.get('card') ?? '') && (
        <SharedSelection
          card={selectedShare}
          loading={oracleQuery.isLoading}
          unavailable={i18n.t('oracle.theSelectedOracleObservationIsUnavailable')}
        />
      )}

      {oracleQuery.isLoading ? (
        <Panel>
          <LoadingState rows={4} />
        </Panel>
      ) : oracleQuery.isError && !awaitingDeploy ? (
        <ErrorState
          title={i18n.t('oracle.unableToLoadOracleHealth')}
          message={i18n.error(oracleQuery.error)}
          onRetry={() => void oracleQuery.refetch()}
        />
      ) : awaitingDeploy ? (
        <Panel className="p-6">
          <EmptyState
            title={i18n.t('oracle.oracleHealthEndpointAwaitingBackendDeployment')}
            message={i18n.t('oracle.deployGetApiInsightsV1Oracle')}
          />
        </Panel>
      ) : data ? (
        <>
          <Panel className="p-4 sm:p-6">
            <div className="grid gap-5 lg:grid-cols-12 lg:items-center">
              {/* Left: Live PLXY Mark + 6-FX Feed Heartbeat Strip */}
              <div className="space-y-3 lg:col-span-6 lg:border-r lg:border-brand-border/20 lg:pr-6">
                <div className="flex flex-wrap items-center justify-between gap-2">
                  <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
                    {markTone === 'live' ? i18n.t('oracle.plxyLiveMark') : i18n.t('oracle.plxyMark')}
                  </p>
                  <StatusPill
                    tone={markTone}
                    label={
                      data.live.ageSeconds != null
                        ? i18n.t('oracle.marklabelAgesecondsOld', {
                            markLabel,
                            ageSeconds: i18n.fmt.formatDurationCompact(data.live.ageSeconds),
                          })
                        : markLabel
                    }
                    title={
                      data.live.ageSeconds == null
                        ? undefined
                        : i18n.t('oracle.sOld', { ageSeconds: i18n.fmt.number(data.live.ageSeconds) })
                    }
                  />
                </div>
                <div className="flex flex-wrap items-baseline justify-between gap-2">
                  {data.live.basketPrice ? (
                    <OraclePriceLink
                      updateId={data.live.latestUpdateId}
                      allowLatestFallback
                      preserveColor
                      className={`font-mono text-3xl font-bold tracking-tight tabular-nums sm:text-4xl ${
                        markTone === 'blocked' ? 'text-negative' : 'text-content-primary'
                      }`}
                    >
                      {i18n.fmt.formatPrice(data.live.basketPrice)}
                    </OraclePriceLink>
                  ) : (
                    <span className="font-mono text-3xl font-bold tracking-tight tabular-nums text-content-primary sm:text-4xl">
                      {i18n.t('analytics.unit.unavailable')}
                    </span>
                  )}
                  {data.live.latestUpdateId ? (
                    <Link
                      to={`/oracle/updates/${data.live.latestUpdateId}`}
                      className="font-mono text-xs font-semibold text-brand-peach hover:underline"
                    >
                      {i18n.t('oracle.inspectBasketWeights')}
                    </Link>
                  ) : null}
                </div>
                {data.components.length > 0 ? (
                  <div
                    className="grid grid-cols-2 gap-1.5 xs:grid-cols-3 sm:grid-cols-6 lg:grid-cols-3 xl:grid-cols-6"
                    aria-label={i18n.t('oracle.period6FeedFxComponentStatus')}
                  >
                    {data.components.map((comp) => {
                      const dotClass = comp.confidenceExceeded
                        ? 'bg-negative'
                        : comp.driftFromMinSeconds != null &&
                            comp.driftFromMinSeconds > data.thresholds.maxComponentDivergenceSeconds
                          ? 'bg-warning'
                          : 'bg-positive'
                      return (
                        <Link
                          key={comp.feedId}
                          to={`/oracle/updates/${data.live.latestUpdateId ?? 'latest'}`}
                          className="action-target gap-1 border border-brand-border/25 bg-app-bg px-1.5 py-1 font-mono text-xs text-content-secondary transition-colors hover:border-brand-peach/50 hover:text-content-primary"
                        >
                          <span className={`h-1.5 w-1.5 shrink-0 rounded-full ${dotClass}`} />
                          <span className="font-semibold text-content-primary">
                            {comp.symbol.split('/')[0]}
                          </span>
                          {comp.weightBps != null ? (
                            <span className="text-content-tertiary">
                              {i18n.fmt.percent(comp.weightBps / 100, 1)}
                            </span>
                          ) : null}
                        </Link>
                      )
                    })}
                  </div>
                ) : null}
              </div>

              {/* Right: Policy Headroom Gauges */}
              <div className="space-y-3 lg:col-span-6">
                <div className="space-y-1.5">
                  <div className="flex flex-wrap items-baseline justify-between gap-2 font-mono text-xs">
                    <span className="text-content-tertiary">{i18n.t('oracle.period24hAdmissionRate')}</span>
                    <span className="tabular-nums">
                      <strong
                        className={
                          data.summary24h.rejectedUpdates > 0
                            ? 'text-warning'
                            : data.summary24h.admittedUpdates > 0
                              ? 'text-positive'
                              : 'text-neutral-info'
                        }
                      >
                        {i18n.fmt.formatRateBps(data.summary24h.admissionRateBps)}
                      </strong>{' '}
                      <span className="text-content-tertiary">
                        {i18n.t('oracle.okRej', {
                          admittedUpdates: i18n.fmt.number(data.summary24h.admittedUpdates),
                          rejectedUpdates: i18n.fmt.number(data.summary24h.rejectedUpdates),
                        })}
                      </span>
                    </span>
                  </div>
                  <div className="flex h-2 w-full overflow-hidden border border-brand-border/20 bg-app-bg">
                    {(() => {
                      const total = data.summary24h.admittedUpdates + data.summary24h.rejectedUpdates
                      if (total === 0) return null
                      const okPct = (data.summary24h.admittedUpdates / total) * 100
                      return (
                        <>
                          <div className="bg-positive" style={{ width: `${String(okPct)}%` }} />
                          {data.summary24h.rejectedUpdates > 0 ? (
                            <div
                              className="bg-negative"
                              style={{ width: `${String(Math.max(1, 100 - okPct))}%` }}
                            />
                          ) : null}
                        </>
                      )
                    })()}
                  </div>
                  <div className="flex flex-wrap justify-between gap-2 font-mono text-xs text-content-tertiary">
                    <span>
                      {i18n.t('oracle.latestReveal', {
                        latestAdmittedUpdates: i18n.fmt.number(data.summary24h.latestAdmittedUpdates),
                        revealAdmittedUpdates: i18n.fmt.number(data.summary24h.revealAdmittedUpdates),
                      })}
                    </span>
                    <span>
                      {i18n.t('oracle.marketClosedStale', {
                        staleMarketClosedPolls: i18n.fmt.number(data.summary24h.staleMarketClosedPolls),
                      })}
                    </span>
                  </div>
                </div>

                <div className="space-y-1.5">
                  <div className="flex flex-wrap items-baseline justify-between gap-2 font-mono text-xs">
                    <span className="text-content-tertiary">{i18n.t('oracle.period24hMax6FeedSpread')}</span>
                    <span className="tabular-nums text-content-primary">
                      <strong>
                        {data.summary24h.maxSpreadSeconds != null
                          ? i18n.t('analytics.unit.seconds', { value: i18n.fmt.number(data.summary24h.maxSpreadSeconds) })
                          : '—'}
                      </strong>{' '}
                      <span className="text-content-tertiary">
                        {i18n.t('oracle.sLimit', {
                          maxComponentDivergenceSeconds: i18n.fmt.number(data.thresholds.maxComponentDivergenceSeconds),
                          state:
                            data.summary24h.maxLagSeconds != null
                              ? i18n.t('oracle.maxLagS', { maxLagSeconds: i18n.fmt.number(data.summary24h.maxLagSeconds) })
                              : '',
                        })}
                      </span>
                    </span>
                  </div>
                  <div className="h-2 w-full overflow-hidden border border-brand-border/20 bg-app-bg">
                    <div
                      className={
                        data.summary24h.maxSpreadSeconds != null &&
                        data.summary24h.maxSpreadSeconds > data.thresholds.maxComponentDivergenceSeconds
                          ? 'h-full bg-negative'
                          : 'h-full bg-neutral-info'
                      }
                      style={{
                        width: `${String(
                          data.summary24h.maxSpreadSeconds != null &&
                            data.thresholds.maxComponentDivergenceSeconds > 0
                            ? Math.min(
                                100,
                                Math.round(
                                  (data.summary24h.maxSpreadSeconds /
                                    data.thresholds.maxComponentDivergenceSeconds) *
                                    100,
                                ),
                              )
                            : 0,
                        )}%`,
                      }}
                    />
                  </div>
                </div>
              </div>
            </div>

            {/* On-Chain Mark Parity & Open/Close Policy Flags */}
            {data.live.onChainMarkPrice || data.live.openPolicy || data.live.closePolicy ? (
              <div className="mt-5 grid gap-4 border-t border-brand-border/20 pt-4 sm:grid-cols-3 sm:gap-0 sm:divide-x sm:divide-brand-border/15">
                <div className="sm:pr-4">
                  <p className="font-mono text-2xs uppercase tracking-wider text-content-tertiary">
                    {i18n.t('oracle.onChainMarkVsHermes')}
                  </p>
                  <p className="mt-1 font-mono text-xs font-semibold tabular-nums text-content-primary">
                    {data.live.onChainMarkPrice ? i18n.fmt.formatPrice(data.live.onChainMarkPrice) : '—'}
                    {(() => {
                      if (!data.live.onChainMarkPrice || !data.live.basketPrice) return null
                      const onChain = Number(data.live.onChainMarkPrice)
                      const hermes = Number(data.live.basketPrice)
                      const cap = Number(data.thresholds.displayPriceCap)
                      const displayBase =
                        Number.isFinite(cap) && cap > hermes ? cap - hermes : hermes
                      if (!Number.isFinite(onChain) || !Number.isFinite(hermes) || displayBase <= 0) {
                        return null
                      }
                      const diffBps = (Math.abs(onChain - hermes) / displayBase) * 10_000
                      return (
                        <span className={`ml-2 font-normal ${diffBps > 20 ? 'text-warning' : 'text-neutral-info'}`}>
                          {i18n.t('oracle.bpsDrift', { diffBps: i18n.fmt.decimal(diffBps, 1) })}
                        </span>
                      )
                    })()}
                  </p>
                  <p className="mt-0.5 font-mono text-2xs text-content-tertiary">
                    {data.live.onChainMarkTime
                      ? i18n.t('oracle.cached', {
                          onChainMarkTime: i18n.fmt.formatUtc(data.live.onChainMarkTime),
                        })
                      : i18n.t('oracle.cfdengineCachedMark')}
                  </p>
                </div>

                <div className="sm:px-4">
                  <p className="font-mono text-2xs uppercase tracking-wider text-content-tertiary">
                    {i18n.t('oracle.openOrderPolicy')}
                  </p>
                  <p className="mt-1 font-mono text-xs font-semibold text-content-primary">
                    {data.live.openPolicy
                      ? data.live.openPolicy.closeOnly
                        ? i18n.t('oracle.closeOnlyOpensBlocked')
                        : i18n.t('oracle.openAllowedS', {
                            maxStalenessSeconds: i18n.fmt.number(data.live.openPolicy.maxStalenessSeconds),
                          })
                      : '—'}
                  </p>
                  <p className="mt-0.5 font-mono text-2xs text-content-tertiary">
                    {data.live.openPolicy
                      ? i18n.t('oracle.fadStoredMark', {
                          state: data.live.openPolicy.isFadWindow
                            ? i18n.t('analytics.yes')
                            : i18n.t('analytics.no'),
                          state2: data.live.openPolicy.requireStoredMark
                            ? i18n.t('oracle.req')
                            : i18n.t('oracle.opt'),
                        })
                      : 'PletherOracle.getOrderPolicy(open)'}
                  </p>
                </div>

                <div className="sm:pl-4">
                  <p className="font-mono text-2xs uppercase tracking-wider text-content-tertiary">
                    {i18n.t('oracle.closeOrderPolicy')}
                  </p>
                  <p className="mt-1 font-mono text-xs font-semibold text-content-primary">
                    {data.live.closePolicy
                      ? i18n.t('oracle.closeAllowedS', {
                          maxStalenessSeconds: i18n.fmt.number(data.live.closePolicy.maxStalenessSeconds),
                        })
                      : '—'}
                  </p>
                  <p className="mt-0.5 font-mono text-2xs text-content-tertiary">
                    {data.live.closePolicy
                      ? i18n.t('oracle.frozenAnyStoredMark', {
                          state: data.live.closePolicy.oracleFrozen
                            ? i18n.t('analytics.yes')
                            : i18n.t('analytics.no'),
                          state2: data.live.closePolicy.allowAnyStoredMark
                            ? i18n.t('analytics.yes')
                            : i18n.t('analytics.no'),
                        })
                      : 'PletherOracle.getOrderPolicy(close)'}
                  </p>
                </div>
              </div>
            ) : null}
          </Panel>

          <OracleHealthBlocks
            window1h={data.windows.window1h.timeline}
            window24h={data.windows.window24h.timeline}
            divergenceLimitSeconds={data.thresholds.maxComponentDivergenceSeconds}
          />

          {/* Upcoming FX Freeze & FAD Calendar */}
          {fadData ? (
            <section id="fx-calendar" aria-labelledby="fx-calendar-title" className="space-y-4">
              <div className="flex flex-wrap items-baseline justify-between gap-3">
                <div>
                  <h2 id="fx-calendar-title" className="text-xl font-semibold">
                    {i18n.t('oracle.upcomingFxFreezeFadCalendar')}
                  </h2>
                  <p className="mt-1 text-xs text-content-tertiary">
                    {i18n.rich('oracle.derivedFromOnChain1700', {
                      code: <code className="font-mono text-xs">{'MarketCalendarLib'}</code>,
                      state: fadData.calendar.isNewYorkDst
                        ? i18n.t('oracle.edt2100Utc')
                        : i18n.t('oracle.est2200Utc'),
                    })}
                    <Link
                      to="/protocol/contracts/cfdEngine?tab=read"
                      className="font-mono text-xs text-brand-peach hover:underline"
                    >
                      {'CfdEngine.marketClosures[]'}
                    </Link>
                  </p>
                </div>
                <div className="flex flex-wrap items-center gap-2">
                  <StatusPill
                    tone={
                      fadData.calendar.oracleFrozen
                        ? 'blocked'
                        : fadData.calendar.fadWindow
                          ? 'degraded'
                          : 'live'
                    }
                    label={
                      fadData.calendar.fadWindow
                        ? fadData.calendar.oracleFrozen
                          ? i18n.t('oracle.fxMarketFrozen')
                          : i18n.t('oracle.fadRunwayActive')
                        : fadData.calendar.secondsUntilNextFad != null
                          ? i18n.t('analytics.nextFadIn', {
                              secondsUntilNextFad: i18n.fmt.formatDurationCompact(
                                fadData.calendar.secondsUntilNextFad,
                              ),
                            })
                          : i18n.t('oracle.fxMarketLive')
                    }
                  />
                  {fadData.summary.endangeredCount > 0 ? (
                    <Link
                      to="/execution#fad-watchlist"
                      className="action-target border border-negative/45 bg-negative/15 px-2.5 py-0.5 font-mono text-xs font-semibold text-negative transition-colors hover:bg-negative/25"
                    >
                      {i18n.t('oracle.endangeredAtFad', {
                        endangeredCount: i18n.fmt.number(fadData.summary.endangeredCount),
                      })}
                    </Link>
                  ) : (
                    <Link
                      to="/execution#fad-watchlist"
                      className="font-mono text-xs font-semibold text-brand-peach hover:underline"
                    >
                      {i18n.t('oracle.fadWatchlist')}
                    </Link>
                  )}
                </div>
              </div>

              <Panel className="overflow-hidden">
                <div className="grid gap-5 border-b border-brand-border/20 p-5 lg:grid-cols-12 lg:items-center">
                  <div className="space-y-1.5 lg:col-span-5 lg:border-r lg:border-brand-border/20 lg:pr-6">
                    <p className="font-mono text-xs font-semibold uppercase tracking-kicker text-brand-detail">
                      {i18n.t('oracle.nextFadStartMargin', {
                        fadMarginBps: i18n.fmt.formatRateBps(fadData.thresholds.fadMarginBps),
                      })}
                    </p>
                    <p className="font-mono text-xl font-bold tabular-nums text-content-primary sm:text-2xl">
                      {fadData.calendar.nextFadStartsAtUtc
                        ? i18n.fmt.formatUtc(fadData.calendar.nextFadStartsAtUtc)
                        : '—'}
                    </p>
                    <p className="font-mono text-xs text-content-tertiary">
                      {fadData.calendar.fadWindow
                        ? i18n.t('oracle.currentlyActive')
                        : fadData.calendar.secondsUntilNextFad != null
                          ? i18n.t('oracle.activatesIn', {
                              secondsUntilNextFad: i18n.fmt.formatDurationCompact(
                                fadData.calendar.secondsUntilNextFad,
                              ),
                            })
                          : '—'}
                    </p>
                  </div>

                  <dl className="divide-y divide-brand-border/15 font-mono text-xs lg:col-span-7">
                    <div className="flex flex-wrap items-baseline justify-between gap-2 pb-2">
                      <dt className="text-content-tertiary">{i18n.t('oracle.nextOracleFreeze')}</dt>
                      <dd className="tabular-nums text-content-primary">
                        <strong>
                          {fadData.calendar.nextFreezeStartsAtUtc
                            ? i18n.fmt.formatUtc(fadData.calendar.nextFreezeStartsAtUtc)
                            : '—'}
                        </strong>
                        {fadData.calendar.oracleFrozen
                          ? i18n.t('oracle.frozenNow')
                          : fadData.calendar.secondsUntilNextFreeze != null
                            ? i18n.t('oracle.inSecondsuntilnextfreeze', {
                                secondsUntilNextFreeze: i18n.fmt.formatDurationCompact(
                                  fadData.calendar.secondsUntilNextFreeze,
                                ),
                              })
                            : ''}
                      </dd>
                    </div>
                    <div className="flex flex-wrap items-baseline justify-between gap-2 py-2">
                      <dt className="text-content-tertiary">{i18n.t('oracle.nextMarketReopen')}</dt>
                      <dd className="tabular-nums text-content-primary">
                        <strong>
                          {fadData.calendar.nextReopenAtUtc
                            ? i18n.fmt.formatUtc(fadData.calendar.nextReopenAtUtc)
                            : '—'}
                        </strong>{' '}
                        <span className="text-content-tertiary">{i18n.t('oracle.fadEnds5mAfter')}</span>
                      </dd>
                    </div>
                    <div className="flex flex-wrap items-baseline justify-between gap-2 pt-2">
                      <dt className="text-content-tertiary">{i18n.t('oracle.governanceHolidayClosures')}</dt>
                      <dd className="tabular-nums text-content-primary">
                        {i18n.t('oracle.scheduledRunway', {
                          count: i18n.fmt.number(fadData.calendar.scheduledClosures.length),
                          fadRunwaySeconds: i18n.fmt.formatDurationCompact(fadData.calendar.fadRunwaySeconds),
                        })}
                      </dd>
                    </div>
                  </dl>
                </div>

                {fadData.calendar.upcomingWindows.length > 0 ? (
                  <div className="overflow-x-auto">
                    <table className="w-full min-w-2xl text-left text-xs">
                      <caption className="sr-only">{i18n.t('oracle.upcoming14DayFxFreezeAnd')}</caption>
                      <thead className="border-b border-brand-border/20 bg-app-bg/40 font-mono text-xs text-content-secondary">
                        <tr>
                          <th scope="col" className="py-2.5 pl-5 pr-3">
                            {i18n.t('analytics.window')}
                          </th>
                          <th scope="col" className="px-3 py-2.5">
                            {i18n.t('oracle.fadStarts')}
                          </th>
                          <th scope="col" className="px-3 py-2.5">
                            {i18n.t('oracle.oracleFreezes')}
                          </th>
                          <th scope="col" className="px-3 py-2.5">
                            {i18n.t('oracle.oracleReopens')}
                          </th>
                          <th scope="col" className="py-2.5 pl-3 pr-5 text-right">
                            {i18n.t('oracle.fadEnds')}
                          </th>
                        </tr>
                      </thead>
                      <tbody className="divide-y divide-brand-border/15 font-mono tabular-nums">
                        {fadData.calendar.upcomingWindows.map((win) => (
                          <tr key={`${win.kind}-${String(win.fadStartsAt)}`}>
                            <td className="py-2.5 pl-5 pr-3">
                              <span
                                className={`mr-2 inline-block border px-1.5 py-0.5 text-2xs font-semibold uppercase ${
                                  win.kind === 'scheduled_closure'
                                    ? 'border-warning/45 bg-warning/10 text-warning'
                                    : 'border-brand-border/30 bg-app-bg text-content-secondary'
                                }`}
                              >
                                {win.kind === 'scheduled_closure'
                                  ? i18n.t('oracle.holiday')
                                  : i18n.t('oracle.weekend')}
                              </span>
                              <span className="font-sans text-content-primary">
                                {i18n.locale === 'en'
                                  ? win.label
                                  : win.kind === 'scheduled_closure'
                                    ? i18n.t('oracle.calendar.closure')
                                    : i18n.t('oracle.calendar.weekend')}
                              </span>
                            </td>
                            <td className="px-3 py-2.5 text-content-primary">
                              {i18n.fmt.formatUtc(win.fadStartsAtUtc)}
                            </td>
                            <td className="px-3 py-2.5 text-content-primary">
                              {i18n.fmt.formatUtc(win.freezeStartsAtUtc)}
                            </td>
                            <td className="px-3 py-2.5 text-content-primary">
                              {i18n.fmt.formatUtc(win.freezeEndsAtUtc)}
                            </td>
                            <td className="py-2.5 pl-3 pr-5 text-right text-content-secondary">
                              {i18n.fmt.formatUtc(win.fadEndsAtUtc)}
                            </td>
                          </tr>
                        ))}
                      </tbody>
                    </table>
                  </div>
                ) : null}
              </Panel>
            </section>
          ) : null}

          <section aria-labelledby="oracle-guards-title" className="space-y-4">
            <div className="flex flex-wrap items-baseline justify-between gap-2">
              <div>
                <h2 id="oracle-guards-title" className="text-xl font-semibold">
                  {i18n.t('oracle.valueRejectionAdmissionGuardChecklist')}
                </h2>
                <p className="mt-1 text-xs text-content-tertiary">
                  {i18n.t('oracle.everyGuardEnforcedByBasketworkerAnd')}
                </p>
              </div>
              <span className="font-mono text-xs text-content-tertiary">
                {i18n.t('oracle.checksPassing', {
                  count: data.admissionChecks.filter((c) => c.status === 'passed').length,
                  count2: data.admissionChecks.length,
                })}
              </span>
            </div>

            <Panel>
              <ul className="divide-y divide-brand-border/15" aria-label={i18n.t('oracle.oracleAdmissionGuards')}>
                {data.admissionChecks
                  .map((item) => admissionCheck(i18n, item, data))
                  .map((check) => (
                    <li
                      key={check.key}
                      className="flex flex-col justify-between gap-3 px-5 py-3 sm:flex-row sm:items-center"
                    >
                      <div className="flex min-w-0 items-start gap-3">
                        <span
                          aria-hidden="true"
                          className={`mt-0.5 inline-flex h-5 w-5 shrink-0 items-center justify-center border font-mono text-xs font-bold ${
                            check.status === 'passed'
                              ? 'border-positive/50 bg-positive/15 text-positive'
                              : check.status === 'warning'
                                ? 'border-warning/55 bg-warning/15 text-warning'
                                : check.status === 'failed'
                                  ? 'border-negative/60 bg-negative/15 text-negative'
                                  : 'border-brand-border/35 text-content-tertiary'
                          }`}
                        >
                          {checkGlyph(check.status)}
                        </span>
                        <div className="min-w-0">
                          <div className="flex flex-wrap items-center gap-2">
                            <span className="text-sm font-semibold text-content-primary">{check.label}</span>
                            <StatusPill tone={checkTone(check.status)} label={i18n.code(check.status)} />
                          </div>
                          <p className="mt-0.5 wrap-anywhere text-xs text-content-tertiary">{check.description}</p>
                        </div>
                      </div>
                      <div className="flex shrink-0 items-center justify-between gap-3 pl-8 font-mono text-xs sm:gap-6 sm:pl-0">
                        <div className="sm:text-right">
                          <div className="text-content-primary">{check.currentValue}</div>
                          <div className="text-xs text-content-tertiary">{check.threshold}</div>
                        </div>
                        <div className="shrink-0 text-right sm:min-w-24">
                          <div
                            className={
                              check.rejections24h > 0 ? 'font-semibold text-negative' : 'text-content-tertiary'
                            }
                          >
                            {i18n.t('oracle.rejections24hRej', {
                              rejections24h: i18n.fmt.number(check.rejections24h),
                            })}
                          </div>
                          <div className="text-xs text-content-tertiary">{i18n.t('analytics.period24h')}</div>
                        </div>
                      </div>
                    </li>
                  ))}
              </ul>
            </Panel>
          </section>

          <section aria-labelledby="oracle-components-title" className="space-y-4">
            <div className="flex flex-wrap items-baseline justify-between gap-2">
              <div>
                <h2 id="oracle-components-title" className="text-xl font-semibold">
                  {i18n.t('oracle.period6FeedPythFxBasketComponents')}
                </h2>
                <p className="mt-1 text-xs text-content-tertiary">
                  {i18n.t('oracle.latestSignedComponentPricesPerFeed', { maxConfLimit: i18n.fmt.number(maxConfLimit) })}
                </p>
              </div>
              <div className="flex flex-wrap items-center gap-3 font-mono text-xs">
                {data.live.latestPublishTime ? (
                  <span className="text-content-tertiary">
                    {i18n.t('oracle.published', {
                      latestPublishTime: i18n.fmt.formatUtc(data.live.latestPublishTime),
                    })}
                  </span>
                ) : null}
                <Link
                  to={`/oracle/updates/${data.live.latestUpdateId ?? 'latest'}`}
                  className="font-semibold text-brand-peach hover:underline"
                >
                  {i18n.t('oracle.openBasketPieChartDetail')}
                </Link>
              </div>
            </div>

            <Panel>
              {data.components.length > 0 ? (
                <div className="overflow-x-auto">
                  <table className="w-full min-w-3xl text-left text-sm">
                    <caption className="sr-only">{i18n.t('oracle.sixFeedPythFxBasketComponent')}</caption>
                    <thead className="border-b border-brand-border/25 text-xs text-content-tertiary">
                      <tr>
                        <th scope="col" className="px-4 py-3">
                          {i18n.t('oracle.pair')}
                        </th>
                        <th scope="col" className="px-4 py-3">
                          {i18n.t('oracle.pythFeed')}
                        </th>
                        <th scope="col" className="px-4 py-3 text-right">
                          {i18n.t('oracle.weight')}
                        </th>
                        <th scope="col" className="px-4 py-3 text-right">
                          {i18n.t('oracle.normalizedFx')}
                        </th>
                        <th
                          scope="col"
                          className="px-4 py-3"
                          title={i18n.t('oracle.pythConfidenceIntervalPerFeedAnd', {
                            maxConfLimit: i18n.fmt.number(maxConfLimit),
                          })}
                        >
                          {i18n.t('oracle.uncertainty')}
                        </th>
                        <th scope="col" className="px-4 py-3 text-right">
                          {i18n.t('oracle.publishDrift')}
                        </th>
                        <th scope="col" className="px-4 py-3">
                          {i18n.t('analytics.status')}
                        </th>
                      </tr>
                    </thead>
                    <tbody>
                      {data.components.map((comp) => {
                        const driftExceeded =
                          comp.driftFromMinSeconds != null &&
                          comp.driftFromMinSeconds > data.thresholds.maxComponentDivergenceSeconds
                        return (
                          <tr
                            key={comp.feedId}
                            className="border-b border-brand-border/15 last:border-0"
                          >
                            <td className="px-4 py-3 font-mono text-xs font-semibold text-content-primary">
                              {comp.symbol}
                            </td>
                            <td className="px-4 py-3 font-mono text-xs text-content-secondary">
                              <Link
                                to={oracleFeedPath(comp.feedId)}
                                title={i18n.t('oracle.inspectPythFeed', {
                                  feedSymbol: comp.feedSymbol,
                                  feedId: comp.feedId,
                                })}
                                className="text-brand-peach hover:underline"
                              >
                                {comp.feedSymbol}
                                {comp.inverted ? i18n.t('oracle.inv') : ''}
                              </Link>
                            </td>
                            <td className="px-4 py-3 text-right font-mono text-xs tabular-nums">
                              {comp.weightBps != null ? i18n.fmt.percent(comp.weightBps / 100, 1) : '—'}
                            </td>
                            <td className="px-4 py-3 text-right font-mono text-xs tabular-nums text-content-primary">
                              {formatNormalizedFxPrice(i18n, comp.price)}
                            </td>
                            <td className="px-4 py-3">
                              <UncertaintyBandCell
                                confidenceBps={comp.confidenceBps}
                                basketImpactBps={computeComponentBasketImpactBps(
                                  comp.confidenceBps,
                                  comp.effectiveShareBps ?? comp.weightBps,
                                )}
                                basketCapBps={maxConfLimit}
                                basketExceeded={basketUncertaintyExceeded}
                              />
                            </td>
                            <td className="px-4 py-3 text-right font-mono text-xs tabular-nums">
                              <span
                                className={driftExceeded ? 'font-semibold text-negative' : 'text-content-secondary'}
                              >
                                {comp.driftFromMinSeconds != null
                                  ? i18n.t('oracle.driftfromminsecondsS', {
                                      driftFromMinSeconds: i18n.fmt.number(comp.driftFromMinSeconds),
                                    })
                                  : '—'}
                              </span>
                            </td>
                            <td className="px-4 py-3">
                              <StatusPill
                                tone={comp.confidenceExceeded || driftExceeded ? 'blocked' : 'live'}
                                label={
                                  comp.confidenceExceeded
                                    ? i18n.t('oracle.confWide')
                                    : driftExceeded
                                      ? i18n.t('oracle.diverged')
                                      : i18n.t('oracle.admitted')
                                }
                              />
                            </td>
                          </tr>
                        )
                      })}
                    </tbody>
                  </table>
                </div>
              ) : (
                <EmptyState
                  title={i18n.t('oracle.noComponentPayloadCached')}
                  message={i18n.t('oracle.componentFxFeedsWillAppearOnce')}
                />
              )}
            </Panel>
          </section>

          {data.recentUpdates && data.recentUpdates.length > 0 ? (
            <section aria-labelledby="oracle-recent-updates-title" className="space-y-4">
              <div className="flex flex-wrap items-baseline justify-between gap-2">
                <div>
                  <h2 id="oracle-recent-updates-title" className="text-xl font-semibold">
                    {i18n.t('oracle.recentAdmittedOracleUpdates')}
                  </h2>
                  <p className="mt-1 text-xs text-content-tertiary">
                    {i18n.t('oracle.clickAnyAdmittedPythBasketPayload')}
                  </p>
                </div>
                <span className="font-mono text-xs text-content-tertiary">
                  {i18n.t('oracle.latestPayloads', { count: data.recentUpdates.length })}
                </span>
              </div>

              <Panel>
                <div className="overflow-x-auto">
                  <table className="w-full min-w-3xl text-left text-sm">
                    <caption className="sr-only">{i18n.t('oracle.recentAdmittedPythBasketOracleUpdates')}</caption>
                    <thead className="border-b border-brand-border/25 text-xs text-content-tertiary">
                      <tr>
                        <th scope="col" className="px-4 py-3">
                          {i18n.t('oracle.payload')}
                        </th>
                        <th scope="col" className="px-4 py-3">
                          {i18n.t('oracle.publishedUtc')}
                        </th>
                        <th scope="col" className="px-4 py-3 text-right">
                          {i18n.t('oracle.plxyMark')}
                        </th>
                        <th scope="col" className="px-4 py-3 text-right">
                          {i18n.t('oracle.spreadLag')}
                        </th>
                        <th scope="col" className="px-4 py-3">
                          {i18n.t('oracle.source')}
                        </th>
                        <th scope="col" className="px-4 py-3 text-right">
                          {i18n.t('oracle.ordersSettled')}
                        </th>
                        <th scope="col" className="px-4 py-3 text-right">
                          {i18n.t('oracle.detail')}
                        </th>
                      </tr>
                    </thead>
                    <tbody>
                      {data.recentUpdates.map((upd) => (
                        <tr key={upd.id} className="border-b border-brand-border/15 last:border-0">
                          <td className="px-4 py-3 font-mono text-xs font-semibold">
                            <Link to={`/oracle/updates/${upd.id}`} className="text-brand-peach hover:underline">
                              #{upd.id}
                            </Link>
                          </td>
                          <td className="px-4 py-3 font-mono text-xs text-content-secondary">
                            {i18n.fmt.formatUtcWithSeconds(upd.maxPublishTime)}
                          </td>
                          <td className="px-4 py-3 text-right font-mono text-xs font-semibold tabular-nums text-content-primary">
                            {upd.basketPrice ? (
                              <OraclePriceLink updateId={upd.id}>
                                {i18n.fmt.formatPrice(upd.basketPrice)} PLXY
                              </OraclePriceLink>
                            ) : (
                              '—'
                            )}
                          </td>
                          <td className="px-4 py-3 text-right font-mono text-xs tabular-nums text-content-secondary">
                            <span
                              className={
                                upd.spreadSeconds >= data.thresholds.maxComponentDivergenceSeconds - 1
                                  ? 'font-semibold text-warning'
                                  : ''
                              }
                            >
                              {i18n.t('oracle.sSpread', { spreadSeconds: i18n.fmt.number(upd.spreadSeconds) })}
                            </span>
                            {i18n.t('oracle.sLag', { lagSeconds: i18n.fmt.number(upd.lagSeconds) })}
                          </td>
                          <td className="px-4 py-3 font-mono text-xs text-content-tertiary">
                            {upd.source === 'backend_hermes_latest_v2' ? i18n.t('oracle.latestV2') : upd.source}
                          </td>
                          <td className="px-4 py-3 text-right font-mono text-xs tabular-nums">
                            {upd.ordersSettledCount > 0 ? (
                              <span className="font-semibold text-content-primary">
                                {i18n.fmt.number(upd.ordersSettledCount)}
                              </span>
                            ) : (
                              <span className="text-content-tertiary">0</span>
                            )}
                          </td>
                          <td className="px-4 py-3 text-right font-mono text-xs">
                            <Link
                              to={`/oracle/updates/${upd.id}`}
                              className="font-semibold text-brand-peach hover:underline"
                            >
                              {i18n.t('analytics.inspect')}
                            </Link>
                          </td>
                        </tr>
                      ))}
                    </tbody>
                  </table>
                </div>
              </Panel>
            </section>
          ) : null}

          <section aria-labelledby="oracle-rejections-title" className="space-y-4">
            <div className="flex flex-wrap items-baseline justify-between gap-2">
              <div>
                <h2 id="oracle-rejections-title" className="text-xl font-semibold">
                  {i18n.t('oracle.recentRejectedStaleOracleChecks24h')}
                </h2>
                <p className="mt-1 text-xs text-content-tertiary">
                  {i18n.t('oracle.sanitizedAuditTrailOfPythUpdates')}
                </p>
              </div>
              {data.rejectionBreakdown.length > 0 ? (
                <div className="flex flex-wrap gap-1.5">
                  {data.rejectionBreakdown.map((item) => (
                    <span
                      key={`${item.reasonCode}-${item.outcome}`}
                      className={`border px-2 py-0.5 font-mono text-xs ${
                        item.outcome === 'rejected'
                          ? 'border-negative/40 bg-negative/10 text-negative'
                          : 'border-warning/40 bg-warning/10 text-warning'
                      }`}
                    >
                      {rejectionReason(i18n, item.reasonCode)}: {i18n.fmt.number(item.count24h)}
                    </span>
                  ))}
                </div>
              ) : null}
            </div>

            <Panel>
              {data.recentRejections.length > 0 ? (
                <div className="overflow-x-auto">
                  <table className="w-full min-w-3xl text-left text-sm">
                    <caption className="sr-only">{i18n.t('oracle.recentRejectedAndStaleOracleUpdate')}</caption>
                    <thead className="border-b border-brand-border/25 text-xs text-content-tertiary">
                      <tr>
                        <th scope="col" className="px-4 py-3">
                          {i18n.t('analytics.timeUtc')}
                        </th>
                        <th scope="col" className="px-4 py-3">
                          {i18n.t('oracle.route')}
                        </th>
                        <th scope="col" className="px-4 py-3">
                          {i18n.t('analytics.outcome')}
                        </th>
                        <th scope="col" className="px-4 py-3">
                          {i18n.t('oracle.guardReason')}
                        </th>
                        <th scope="col" className="px-4 py-3 text-right">
                          {i18n.t('oracle.spreadAge')}
                        </th>
                        <th scope="col" className="px-4 py-3">
                          {i18n.t('oracle.detail')}
                        </th>
                      </tr>
                    </thead>
                    <tbody>
                      {data.recentRejections.map((ev) => (
                        <tr key={ev.id} className="border-b border-brand-border/15 last:border-0">
                          <td className="px-4 py-3 text-xs text-content-secondary">
                            {i18n.fmt.formatUtc(ev.occurredAt)}
                          </td>
                          <td className="px-4 py-3 font-mono text-xs uppercase text-content-secondary">
                            {ev.route}
                          </td>
                          <td className="px-4 py-3">
                            <StatusPill
                              tone={ev.outcome === 'rejected' ? 'blocked' : 'degraded'}
                              label={
                                ev.outcome === 'rejected'
                                  ? i18n.t('oracle.rejected')
                                  : i18n.t('oracle.staleFxClosed')
                              }
                            />
                          </td>
                          <td className="px-4 py-3 font-mono text-xs text-content-primary">
                            {rejectionReason(i18n, ev.reasonCode)}
                          </td>
                          <td className="px-4 py-3 text-right font-mono text-xs tabular-nums text-content-secondary">
                            {ev.spreadSeconds != null || ev.ageSeconds != null
                              ? `${ev.spreadSeconds != null ? i18n.t('oracle.sSpread', { spreadSeconds: i18n.fmt.number(ev.spreadSeconds) }) : '—'} · ${ev.ageSeconds != null ? i18n.t('oracle.sAge', { ageSeconds: i18n.fmt.number(ev.ageSeconds) }) : '—'}`
                              : '—'}
                          </td>
                          <td lang="en" dir="ltr" className="px-4 py-3 text-xs text-content-secondary">
                            {ev.detail}
                          </td>
                        </tr>
                      ))}
                    </tbody>
                  </table>
                </div>
              ) : (
                <EmptyState
                  title={i18n.t('oracle.zeroRejectedOracleUpdatesInThe')}
                  message={i18n.t('oracle.everyPythFxBasketUpdatePolled')}
                />
              )}
            </Panel>
          </section>
        </>
      ) : null}
    </div>
  )
}
