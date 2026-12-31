import { Link } from 'react-router-dom'
import {
  infraHealthTone,
  useExecutionTrades,
  useInsightsStatus,
  useLiquidityDegradedRisk,
  useLiquidityEfficiency,
  useLiquiditySolvency,
  useMarketExposure,
  useMarketFadRisk,
  useOracleHealth,
  useOverview,
  useTreasuryOverview,
  type ProtocolTradeRecord,
  type TransactionRouteState,
} from '../api'
import { selectPrimaryMacroEvent, useMacroManifest } from '../api/macro'
import { StatusPill, type StatusTone } from '../components/StatusPill'
import { TraderIdentity } from '../components/TraderIdentity'
import { TxHashLink } from '../components/TxHashLink'
import { EmptyState, Panel, Pnl } from '../components/ui'
import { CurrentBadge } from '../divisions/CurrentBadge'
import { useDivisions, useLiveDivisionsSummary } from '../divisions/query'
import { MacroCountdown } from '../macro/MacroCountdown'
import { useCatalog } from '../i18n'
import messages from '../i18n/overview/en.json'
import { resolvePerpsChain } from '../utils/chain'

function parseUsdgUnits(raw: string | null | undefined): number {
  if (!raw || !/^-?\d+$/.test(raw)) return 0
  const n = Number(raw) / 1_000_000
  return Number.isFinite(n) ? Math.max(0, n) : 0
}

function oracleTone(regime: string | null | undefined, overallStatus: string | null | undefined): StatusTone {
  const r = (regime ?? '').toLowerCase()
  const s = (overallStatus ?? '').toLowerCase()
  if (r.includes('frozen') || s === 'frozen' || s === 'down') return 'blocked'
  if (r.includes('fad') || r.includes('degraded') || s === 'degraded' || s === 'stale') return 'degraded'
  if (r.includes('live') || s === 'healthy') return 'live'
  return 'unknown'
}

function tradeTypeTone(activityType: string): StatusTone {
  if (activityType === 'Open' || activityType === 'Close') return 'info'
  if (activityType === 'Liquidated') return 'blocked'
  return 'unknown'
}

function resolveTradeNotionalAssets(row: ProtocolTradeRecord): string | null {
  const receiptNotional = row.execution?.receipt.executionNotionalAssets
  if (receiptNotional && /^\d+$/.test(receiptNotional) && receiptNotional !== '0') {
    return receiptNotional
  }
  if (row.sizeDelta && row.price && /^-?\d+$/.test(row.sizeDelta) && /^\d+$/.test(row.price)) {
    try {
      const absSize = BigInt(row.sizeDelta) < 0n ? -BigInt(row.sizeDelta) : BigInt(row.sizeDelta)
      const notional = (absSize * BigInt(row.price)) / 100_000_000_000_000_000_000n
      if (notional > 0n) return notional.toString()
    } catch {
      return row.amountAssets ?? null
    }
  }
  if (row.amountAssets && /^\d+$/.test(row.amountAssets) && row.amountAssets !== '0') {
    return row.amountAssets
  }
  return row.amountAssets ?? null
}

export function OverviewPage() {
  const { t, fmt } = useCatalog(messages)
  const { formatPrice, formatRoi, formatTimeAgo, formatUtc } = fmt
  const statusQuery = useInsightsStatus()
  const overviewQuery = useOverview()
  const oracleQuery = useOracleHealth()
  const marketExposureQuery = useMarketExposure()
  const fadRiskQuery = useMarketFadRisk()
  const efficiencyQuery = useLiquidityEfficiency()
  const solvencyQuery = useLiquiditySolvency()
  const degradedRiskQuery = useLiquidityDegradedRisk()
  const treasuryQuery = useTreasuryOverview()
  const tradesQuery = useExecutionTrades(5)
  const liveQuery = useLiveDivisionsSummary()
  const publicationQuery = useDivisions()
  const macroQuery = useMacroManifest()
  const macroManifest = macroQuery.data?.manifest
  const macroClockOffsetMs = macroQuery.data?.serverClockOffsetMs ?? 0
  const macroNowMs = macroQuery.data ? macroQuery.data.fetchedAtMs + macroClockOffsetMs : 0
  const primaryMacro = selectPrimaryMacroEvent(macroManifest, macroNowMs)

  const overview = overviewQuery.data
  const oracle = oracleQuery.data
  const exposure = marketExposureQuery.data
  const fadRisk = fadRiskQuery.data
  const efficiency = efficiencyQuery.data
  const solvency = solvencyQuery.data
  const degradedRisk = degradedRiskQuery.data
  const treasury = treasuryQuery.data

  const network = overview?.network ?? solvency?.network ?? oracle?.network
  const chainId = network?.chainId ?? statusQuery.data?.chainId
  const chain = resolvePerpsChain(chainId)
  const live = liveQuery.data?.status === 'ready' ? liveQuery.data : null
  const publication = publicationQuery.data
  const earnedTiers = new Map(
    publication?.standings.map((row) => [row.address.toLowerCase(), row.tier]),
  )

  // Pair the block and its observation. Divisions snapshots describe rankings.
  const poolBlock = overview?.headBlock == null && solvency?.observedBlock != null
  const blockNumber = overview?.headBlock ?? solvency?.observedBlock ?? null
  const observedAt = poolBlock ? solvency.observedAt : overview?.observedAt
  const releaseVersion = network?.releaseVersion
  const assetSymbol = network?.settlementAssetSymbol ?? chain.defaultAssetSymbol
  const tradeNetwork = tradesQuery.data?.network
  const tradeSymbol = tradeNetwork?.settlementAssetSymbol ?? assetSymbol
  const formatCompactAssets = (raw: string | null | undefined) => fmt.formatCompactAssets(raw, assetSymbol)
  const formatBpsRate = (bps: number, digits = 2) => fmt.percent(bps / 100, digits)
  const fixed = (value: number, digits: number) => fmt.number(Number(value.toFixed(digits)), {
    minimumFractionDigits: digits,
    maximumFractionDigits: digits,
    useGrouping: false,
  })

  function duration(seconds: number) {
    if (!Number.isFinite(seconds) || seconds < 0) return '—'
    const total = Math.floor(seconds)
    const days = Math.floor(total / 86_400)
    const hours = Math.floor((total % 86_400) / 3_600)
    const minutes = Math.floor((total % 3_600) / 60)
    if (days) return t('overview.duration.days', { days, hours })
    if (hours) return t('overview.duration.hours', { hours, minutes })
    if (minutes) return t('overview.duration.minutes', { minutes })
    return t('overview.duration.seconds', { seconds: total })
  }

  function latency(ms: number | null) {
    if (ms == null || !Number.isFinite(ms) || ms < 0) return '—'
    if (ms >= 1000) return t('overview.latency.seconds', { seconds: fixed(ms / 1000, 2) })
    return t('overview.latency.ms', { ms: Math.round(ms) })
  }

  function leverage(x100: number) {
    if (!Number.isFinite(x100) || x100 <= 0) return '—'
    return fixed(x100 / 100, x100 >= 10_000 ? 0 : x100 >= 1000 ? 1 : 2) + '×'
  }

  function signedChange(points: number) {
    // Match the publisher's two-decimal threshold for tiny returns.
    return fmt.percent(Math.abs(points) < 0.005 ? 0 : points, 2, true)
  }

  function referencePeriod(period: string) {
    if (!/^\d{4}-(0[1-9]|1[0-2])$/.test(period)) return period
    return fmt.date(new Date(period + '-01T00:00:00Z'), { year: 'numeric', month: 'long', timeZone: 'UTC' })
  }

  // Band 1: Live mark, FAD countdown, System health
  const liveMarkRaw =
    oracle?.live.basketPrice ??
    oracle?.live.onChainMarkPrice ??
    exposure?.currentMarkPrice ??
    fadRisk?.markPrice ??
    null
  const staleMark = oracle?.overallStatus.toLowerCase() === 'stale'
  const oracleRegime = staleMark ? 'stale' : oracle?.regime ?? (fadRisk?.calendar.oracleFrozen ? 'frozen' : null)
  const oraclePillTone = oracleTone(oracleRegime, oracle?.overallStatus)
  const oracleRegimeLabel = oracleRegime && t('overview.oracle.status', { regime: oracleRegime.toLowerCase() })

  const fadCalendar = fadRisk?.calendar ?? null
  // An empty assessment can coexist with open positions in the exposure feed.
  const fadSummary = fadRisk && fadRisk.summary.totalOpenPositions > 0 ? fadRisk.summary : null
  const fadCountdownText = fadCalendar?.oracleFrozen
    ? t('overview.fad.frozen')
    : fadCalendar?.fadWindow
      ? t('overview.fad.active')
      : fadCalendar?.secondsUntilNextFad != null
        ? t('overview.fad.countdown', { duration: duration(fadCalendar.secondsUntilNextFad) })
        : '—'
  const endangeredCount = fadSummary?.endangeredCount ?? null
  const fadRiskTone: StatusTone =
    endangeredCount == null
      ? 'unknown'
      : (fadSummary?.liquidatableNowCount ?? 0) > 0 || (fadSummary?.wouldLiquidateCount ?? 0) > 0
        ? 'blocked'
        : endangeredCount > 0
          ? 'degraded'
          : 'live'

  // Band 2 Left: Markets & Exposure
  const volume24hAssets = efficiency?.summary.volume24hAssets ?? treasury?.profitOverview.window24h.volumeAssets ?? null
  const volume7dAssets = efficiency?.summary.volume7dAssets ?? treasury?.profitOverview.window7d.volumeAssets ?? null
  const longOiAssets = exposure?.summary.longOpenInterestAssets ?? efficiency?.summary.currentLongOiAssets ?? null
  const shortOiAssets = exposure?.summary.shortOpenInterestAssets ?? efficiency?.summary.currentShortOiAssets ?? null
  const totalOiAssets = exposure?.summary.totalOpenInterestAssets ?? efficiency?.summary.currentGrossOiAssets ?? null

  const longOiNum = parseUsdgUnits(longOiAssets)
  const shortOiNum = parseUsdgUnits(shortOiAssets)
  const oiSum = longOiNum + shortOiNum
  const longPct =
    exposure?.summary.longShareBps != null
      ? exposure.summary.longShareBps / 100
      : oiSum > 0
        ? (longOiNum / oiSum) * 100
        : 50
  const shortPct =
    exposure?.summary.shortShareBps != null
      ? exposure.summary.shortShareBps / 100
      : oiSum > 0
        ? (shortOiNum / oiSum) * 100
        : 50

  // Band 2 Right: Pool Solvency & Treasury
  const poolTvlAssets = solvency?.solvency.poolTotalAssets ?? efficiency?.summary.poolTvlAssets ?? null
  const seniorAssets = solvency?.waterfall.seniorPrincipalAssets ?? efficiency?.summary.seniorTvlAssets ?? null
  const juniorAssets = solvency?.waterfall.juniorPrincipalAssets ?? efficiency?.summary.juniorTvlAssets ?? null
  const seniorNum = parseUsdgUnits(seniorAssets)
  const juniorNum = parseUsdgUnits(juniorAssets)
  const trancheSum = seniorNum + juniorNum
  const seniorPct = trancheSum > 0 ? (seniorNum / trancheSum) * 100 : 50
  const juniorPct = trancheSum > 0 ? (juniorNum / trancheSum) * 100 : 50

  const coverageBps = solvency?.solvency.solvencyCoverageBps ?? null
  const coverageColorClass =
    coverageBps == null
      ? 'text-content-primary'
      : coverageBps >= 15_000
        ? 'text-positive'
        : coverageBps >= 10_000
          ? 'text-warning'
          : 'text-negative'
  const custodyBalanced = solvency?.custodyAudit?.custodyBalanced ?? null
  const fees24hAssets =
    treasury?.profitOverview.window24h.executionFeeAssessedAssets ?? null
  const treasuryHoldingsAssets = treasury?.holdings.totalUsdgAssets ?? null

  // Band 4: Latest trades & Top 5 Divisions
  const recentTrades: ProtocolTradeRecord[] = (tradesQuery.data?.trades ?? []).slice(0, 5)
  const topStandings = live?.topStandings?.slice(0, 5) ?? []

  const isOracleFrozen =
    (oracle?.regime ?? '').toLowerCase().includes('frozen') ||
    (oracle?.overallStatus ?? '').toLowerCase() === 'frozen'
  const isOracleWeekendClosed =
    isOracleFrozen &&
    ((oracle?.summary24h.admittedUpdates ?? 0) === 0 || (oracle?.summary24h.admissionRateBps ?? 0) === 0)

  const systemHealthTone: StatusTone = overview
    ? infraHealthTone(overview.infra.overallStatus)
    : overviewQuery.isLoading ? 'unknown' : 'blocked'
  const infraHealthLabel = (status: string) => t('overview.health.status', { status })
  const systemHealthLabel = overview
    ? infraHealthLabel(overview.infra.overallStatus)
    : overviewQuery.isLoading ? t('overview.health.checking') : t('overview.health.unavailable')

  return (
    <div className="space-y-6">
      <h1 className="sr-only">{t('overview.title')}</h1>

      {/* Band 1: Compact Live Ticker Strip */}
      <section aria-label={t('overview.live')}>
        <Panel className="overflow-hidden">
          <div className="grid grid-cols-1 divide-y divide-brand-border/20 lg:grid-cols-12 lg:divide-x lg:divide-y-0">
            <Link
              to="/oracle"
              className="group flex flex-wrap items-center justify-between gap-2 px-4 py-3 transition-colors hover:bg-app-bg/35 lg:col-span-3 xl:col-span-4 xl:px-5"
            >
              <div className="min-w-0">
                <div className="flex flex-wrap items-center gap-2">
                  <span className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
                    {oraclePillTone === 'live' ? t('overview.oracle.liveMark') : t('overview.oracle.mark')}
                  </span>
                  {oracleRegimeLabel ? (
                    <StatusPill tone={oraclePillTone} label={oracleRegimeLabel} />
                  ) : null}
                </div>
                <div className="mt-1 flex flex-wrap items-baseline gap-x-2.5 gap-y-1">
                  <span className="font-mono text-2xl font-bold tabular-nums text-content-primary group-hover:text-brand-peach sm:text-3xl">
                    {oracleQuery.isLoading && !liveMarkRaw ? (
                      <span className="skeleton inline-block h-7 w-24 align-middle" />
                    ) : liveMarkRaw ? (
                      formatPrice(liveMarkRaw)
                    ) : (
                      <span className="text-sm font-normal text-content-tertiary">{t('overview.unavailable')}</span>
                    )}
                  </span>
                  {staleMark && oracle.live.ageSeconds != null ? (
                    <span className="font-mono text-xs text-warning">
                      {t('overview.oracle.age', { duration: duration(oracle.live.ageSeconds) })}
                    </span>
                  ) : oracle?.live.spreadSeconds != null ? (
                    <span className="font-mono text-xs text-content-tertiary">
                      {t('overview.oracle.spread', { seconds: oracle.live.spreadSeconds })}
                    </span>
                  ) : null}
                </div>
              </div>
              <span className="shrink-0 font-mono text-xs font-semibold text-brand-peach group-hover:underline">
                {t('overview.oracle.link')}
              </span>
            </Link>

            <div className="grid grid-cols-1 divide-y divide-brand-border/15 sm:grid-cols-3 sm:divide-x sm:divide-y-0 lg:col-span-9 xl:col-span-8">
              <Link
                to="/protocol"
                className="group flex flex-col justify-center px-4 py-3 transition-colors hover:bg-app-bg/35 xl:px-5"
              >
                <span className="text-xs font-medium uppercase tracking-label text-content-tertiary">
                  {poolBlock ? t('overview.release.pool') : t('overview.release.protocol')}
                </span>
                <div className="mt-1 flex flex-wrap items-baseline gap-2 font-mono">
                  <span className="text-sm font-semibold tabular-nums text-content-primary group-hover:text-brand-peach">
                    {blockNumber && /^\d+$/.test(blockNumber) ? `#${fmt.number(BigInt(blockNumber))}` : '—'}
                  </span>
                  {releaseVersion ? (
                    <span className="text-xs font-semibold text-neutral-info">{releaseVersion}</span>
                  ) : null}
                </div>
                <span
                  className="mt-0.5 text-xs text-content-tertiary"
                  title={observedAt ? formatUtc(observedAt) : undefined}
                >
                  {chain.name} · {assetSymbol}
                  {observedAt ? ` · ${formatTimeAgo(observedAt)}` : ''}
                </span>
              </Link>

              <Link
                to="/execution#fad-watchlist"
                className="group flex flex-col justify-center px-4 py-3 transition-colors hover:bg-app-bg/35 xl:px-5"
              >
                <div className="flex flex-wrap items-center justify-between gap-2">
                  <span className="text-xs font-medium uppercase tracking-label text-content-tertiary">
                    {t('overview.fad.next')}
                  </span>
                  {endangeredCount != null ? (
                    <StatusPill
                      tone={fadRiskTone}
                      label={t('overview.fad.atRisk', { count: endangeredCount })}
                    />
                  ) : null}
                </div>
                <div className="mt-1 font-mono text-sm font-semibold tabular-nums text-content-primary group-hover:text-brand-peach">
                  {fadRiskQuery.isLoading && !fadCalendar ? (
                    <span className="skeleton inline-block h-4 w-20 align-middle" />
                  ) : (
                    fadCountdownText
                  )}
                </div>
                <span className="mt-0.5 text-xs text-content-tertiary">
                  {fadSummary != null
                    ? t('overview.fad.monitored', { count: fadSummary.totalOpenPositions })
                    : fadRisk ? t('overview.fad.unassessed') : t('overview.fad.guard')}
                </span>
              </Link>

              <Link
                to="/infra"
                className="group flex flex-col justify-center px-4 py-3 transition-colors hover:bg-app-bg/35 xl:px-5"
              >
                <div className="flex flex-wrap items-center justify-between gap-2">
                  <span className="text-xs font-medium uppercase tracking-label text-content-tertiary">
                    {t('overview.health.heading')}
                  </span>
                  <StatusPill tone={systemHealthTone} label={systemHealthLabel} />
                </div>
                <div className="mt-1 font-mono text-sm font-semibold tabular-nums text-content-primary group-hover:text-brand-peach">
                  {overviewQuery.isLoading && !overview ? (
                    <span className="skeleton inline-block h-4 w-24 align-middle" />
                  ) : overview ? (
                    t('overview.health.workers', { healthy: overview.infra.healthyServices, total: overview.infra.totalServices })
                  ) : (
                    <span className="font-normal text-content-tertiary">{t('overview.unavailable')}</span>
                  )}
                </div>
                <span className="mt-0.5 font-mono text-xs text-content-tertiary">
                  {overview?.infra.rpcReachable
                    ? overview.infra.dbPingLatencyMs != null
                      ? t('overview.health.rpcAndDb', {
                          rpc: latency(overview.infra.rpcLatencyMs),
                          db: latency(overview.infra.dbPingLatencyMs),
                        })
                      : t('overview.health.rpc', { rpc: latency(overview.infra.rpcLatencyMs) })
                    : t('overview.health.services')}
                </span>
              </Link>
            </div>
          </div>
        </Panel>
      </section>

      {primaryMacro ? (
        <section aria-label={t('overview.macro.teaser')}>
          <Panel className="overflow-hidden border-brand-peach/35">
            <div className="flex flex-wrap items-center justify-between gap-3 px-4 py-3 sm:px-5">
              <div className="flex flex-wrap items-center gap-x-3 gap-y-1">
                <span className="font-mono text-xs font-semibold uppercase tracking-kicker text-brand-detail">
                  Plether Macro
                </span>
                <StatusPill
                  tone={primaryMacro.kind === 'live' ? 'live' : primaryMacro.kind === 'upcoming' ? 'ready' : 'unknown'}
                  label={
                    primaryMacro.kind === 'live'
                      ? t('overview.macro.live')
                      : primaryMacro.kind === 'upcoming'
                        ? t('overview.macro.upcoming')
                        : t('overview.macro.replay')
                  }
                />
                <span className="text-sm font-semibold text-content-primary">
                  {t('overview.macro.catalyst', { key: primaryMacro.event.catalyst })}
                  {' · '}{referencePeriod(primaryMacro.event.referencePeriod)}
                </span>
                <span className="font-mono text-xs text-content-tertiary">
                  {primaryMacro.event.effectiveAt ? formatUtc(primaryMacro.event.effectiveAt) : t('overview.macro.tba')}
                  {primaryMacro.kind === 'replay' && primaryMacro.event.return15mPct != null
                    ? ' · ' + t('overview.macro.return', { change: signedChange(primaryMacro.event.return15mPct) })
                    : ''}
                </span>
              </div>
              <div className="flex flex-wrap items-center gap-3">
                {primaryMacro.kind !== 'replay' ? (
                  <MacroCountdown
                    effectiveAt={primaryMacro.event.effectiveAt}
                    schedulingStatus={primaryMacro.event.schedulingStatus}
                    serverClockOffsetMs={macroClockOffsetMs}
                    compact
                  />
                ) : null}
                <Link
                  to={`/macro/${primaryMacro.event.slug}`}
                  className="action-target font-mono text-xs font-semibold text-interactive hover:underline"
                >
                  {primaryMacro.kind === 'live'
                    ? t('overview.macro.watch')
                    : primaryMacro.kind === 'upcoming'
                      ? t('overview.macro.playbook')
                      : t('overview.macro.viewReplay')}
                </Link>
                <Link
                  to="/macro"
                  className="action-target font-mono text-xs text-content-secondary hover:text-interactive hover:underline"
                >
                  {t('overview.macro.hub')}
                </Link>
              </div>
            </div>
          </Panel>
        </section>
      ) : null}

      {/* Band 2: Aligned market and solvency comparisons */}
      <section aria-label={t('overview.markets.region')} className="grid grid-cols-1 gap-4 lg:grid-cols-2 lg:gap-6">
        {/* Left: Markets & Exposure */}
        <Panel className="grid grid-rows-[auto_auto_auto_1fr] overflow-hidden lg:row-span-4 lg:grid-rows-subgrid lg:gap-y-0">
          <div className="contents">
            <div className="flex flex-wrap items-baseline justify-between gap-3 border-b border-brand-border/20 p-4 lg:max-xl:flex-col xl:px-5">
              <div>
                <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
                  {t('overview.markets.heading')}
                </p>
                <h2 className="mt-0.5 text-xl font-semibold text-content-primary">
                  {t('overview.markets.title')}
                </h2>
              </div>
              <Link
                to="/execution"
                className="font-mono text-xs font-semibold text-brand-peach hover:underline"
              >
                {t('overview.markets.link')}
              </Link>
            </div>

            <dl className="grid grid-cols-1 divide-y divide-brand-border/15 sm:grid-cols-2 sm:divide-x sm:divide-y-0">
              <div className="p-4 xl:px-5">
                <dt className="text-xs text-content-tertiary">{t('overview.markets.volume')}</dt>
                <dd className="mt-1 wrap-anywhere font-mono text-2xl font-bold tabular-nums text-content-primary">
                  {efficiencyQuery.isLoading && !volume24hAssets ? (
                    <span className="skeleton inline-block h-7 w-32 align-middle" />
                  ) : volume24hAssets != null ? (
                    formatCompactAssets(volume24hAssets)
                  ) : (
                    <span className="text-sm font-normal text-content-tertiary">{t('overview.unavailable')}</span>
                  )}
                </dd>
                <dd className="mt-1 font-mono text-xs text-content-tertiary">
                  {volume7dAssets != null
                    ? t('overview.markets.sevenDays', { volume: formatCompactAssets(volume7dAssets) })
                    : t('overview.markets.canonical')}
                  {efficiency?.summary.turnover24hX100 != null
                    ? ' · ' + t('overview.markets.turnover', {
                        multiple: fixed(efficiency.summary.turnover24hX100 / 100, efficiency.summary.turnover24hX100 >= 10_000 ? 1 : 2),
                      })
                    : ''}
                </dd>
              </div>

              <div className="p-4 xl:px-5">
                <dt className="text-xs text-content-tertiary">{t('overview.markets.gross')}</dt>
                <dd className="mt-1 wrap-anywhere font-mono text-2xl font-bold tabular-nums text-content-primary">
                  {marketExposureQuery.isLoading && !totalOiAssets ? (
                    <span className="skeleton inline-block h-7 w-32 align-middle" />
                  ) : totalOiAssets != null ? (
                    formatCompactAssets(totalOiAssets)
                  ) : (
                    <span className="text-sm font-normal text-content-tertiary">{t('overview.unavailable')}</span>
                  )}
                </dd>
                <dd className="mt-1 font-mono text-xs text-content-tertiary">
                  {exposure
                    ? t('overview.markets.positions', { count: exposure.summary.openPositionCount })
                      + (exposure.summary.avgLeverageX100 != null
                        ? ' · ' + t('overview.markets.leverage', { value: leverage(exposure.summary.avgLeverageX100) })
                        : '')
                    : efficiency?.summary.grossOiToPoolBps != null
                      ? t('overview.markets.ratio', { value: formatBpsRate(efficiency.summary.grossOiToPoolBps, 1) })
                      : t('overview.markets.book')}
                </dd>
              </div>
            </dl>

            {/* Long / Short proportional skew bar */}
            <div className="border-t border-brand-border/15 p-4 xl:px-5">
              <div className="flex flex-wrap items-baseline justify-between gap-2 font-mono text-xs">
                <span className="font-semibold text-chart-blue">
                  {t('overview.markets.long', { percent: oiSum > 0 ? fmt.percent(longPct, 1) : '—' })}
                  {longOiAssets != null ? ` · ${formatCompactAssets(longOiAssets)}` : ''}
                </span>
                <span className="font-semibold text-chart-violet">
                  {shortOiAssets != null ? `${formatCompactAssets(shortOiAssets)} · ` : ''}
                  {t('overview.markets.short', { percent: oiSum > 0 ? fmt.percent(shortPct, 1) : '—' })}
                </span>
              </div>
              <div
                className="mt-2 flex h-2.5 w-full overflow-hidden bg-app-bg"
                role="img"
                aria-label={oiSum > 0
                  ? t('overview.markets.split', { long: fmt.percent(longPct, 1), short: fmt.percent(shortPct, 1) })
                  : t('overview.markets.noSplit')}
              >
                {oiSum > 0 ? (
                  <>
                    <div className="h-full bg-chart-blue" style={{ width: `${longPct.toFixed(2)}%` }} />
                    <div className="h-full bg-chart-violet" style={{ width: `${shortPct.toFixed(2)}%` }} />
                  </>
                ) : (
                  <div className="h-full w-full bg-brand-border/20" />
                )}
              </div>
            </div>
          </div>

          {/* Hairline bottom telemetry strip */}
          <dl className="grid grid-cols-1 divide-y divide-brand-border/15 border-t border-brand-border/20 bg-app-bg/35 wrap-anywhere sm:grid-cols-3 sm:divide-x sm:divide-y-0">
            <div className="px-4 py-3 xl:px-5">
              <dt className="text-xs text-content-tertiary">{t('overview.execution.fillRate')}</dt>
              <dd
                className={`mt-1 font-mono text-base font-bold tabular-nums ${
                  overview?.execution.fillRate24hBps != null && overview.execution.fillRate24hBps >= 9800
                    ? 'text-positive'
                    : 'text-content-primary'
                }`}
              >
                {overviewQuery.isLoading ? (
                  <span className="skeleton inline-block h-5 w-16 align-middle" />
                ) : overview?.execution.fillRate24hBps != null ? (
                  formatBpsRate(overview.execution.fillRate24hBps)
                ) : (
                  <span className="text-xs font-normal text-content-tertiary">{t('overview.unavailable')}</span>
                )}
              </dd>
              <dd className="mt-0.5 font-mono text-xs text-content-tertiary">
                {overview?.execution.orders24h != null
                  ? t('overview.execution.orders', { count: overview.execution.orders24h })
                  : t('overview.execution.cohort')}
              </dd>
            </div>

            <div className="px-4 py-3 xl:px-5">
              <dt className="text-xs text-content-tertiary">{t('overview.execution.latency')}</dt>
              <dd className="mt-1 font-mono text-base font-bold tabular-nums text-content-primary">
                {overview?.execution.latencyP50Seconds != null
                  ? t('overview.execution.p50', { seconds: overview.execution.latencyP50Seconds })
                  : '—'}
                {overview?.execution.latencyP95Seconds != null ? (
                  <span className="ml-1.5 text-xs font-medium text-content-secondary">
                    · {t('overview.execution.p95', { seconds: overview.execution.latencyP95Seconds })}
                  </span>
                ) : null}
              </dd>
              <dd className="mt-0.5 font-mono text-xs text-content-tertiary">
                {t('overview.execution.keeper')}
              </dd>
            </div>

            <div className="px-4 py-3 xl:px-5">
              <dt className="text-xs text-content-tertiary">{t('overview.fad.rollover')}</dt>
              <dd className="mt-1 font-mono text-base font-bold tabular-nums">
                {fadSummary != null ? (
                  <Link
                    to="/execution#fad-watchlist"
                    className={
                      fadSummary.endangeredCount > 0
                        ? 'text-negative hover:underline'
                        : 'text-positive hover:underline'
                    }
                  >
                    {fadSummary.endangeredCount === 0
                      ? t('overview.fad.atRisk', { count: 0 })
                      : t('overview.fad.endangered', { count: fadSummary.endangeredCount })}
                  </Link>
                ) : (
                  <span className="text-xs font-normal text-content-tertiary">{fadRisk ? t('overview.fad.unchecked') : t('overview.unavailable')}</span>
                )}
              </dd>
              {fadSummary ? (
                <dd className="mt-0.5 font-mono text-xs text-content-tertiary">
                  {fadSummary.endangeredCount > 0
                    ? t('overview.fad.notional', { value: formatCompactAssets(fadSummary.totalEndangeredNotionalAssets) })
                    : t('overview.fad.none')}
                </dd>
              ) : null}
            </div>
          </dl>
        </Panel>

        {/* Right: Pool Solvency & Treasury */}
        <Panel className="grid grid-rows-[auto_auto_auto_1fr] overflow-hidden lg:row-span-4 lg:grid-rows-subgrid lg:gap-y-0">
          <div className="contents">
            <div className="flex flex-wrap items-baseline justify-between gap-3 border-b border-brand-border/20 p-4 lg:max-xl:flex-col xl:px-5">
              <div>
                <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
                  {t('overview.pool.heading')}
                </p>
                <h2 className="mt-0.5 text-xl font-semibold text-content-primary">
                  {t('overview.pool.title')}
                </h2>
              </div>
              <div className="flex items-center gap-3 font-mono text-xs font-semibold">
                <Link to="/liquidity" className="text-brand-peach hover:underline">
                  {t('overview.pool.link')}
                </Link>
                <Link to="/treasury" className="text-content-secondary hover:text-content-primary hover:underline">
                  {t('overview.pool.treasury')}
                </Link>
              </div>
            </div>

            <dl className="grid grid-cols-1 divide-y divide-brand-border/15 sm:grid-cols-2 sm:divide-x sm:divide-y-0">
              <div className="p-4 xl:px-5">
                <dt className="text-xs text-content-tertiary">{t('overview.pool.tvl')}</dt>
                <dd className="mt-1 wrap-anywhere font-mono text-2xl font-bold tabular-nums text-content-primary">
                  {solvencyQuery.isLoading && efficiencyQuery.isLoading && !poolTvlAssets ? (
                    <span className="skeleton inline-block h-7 w-28 align-middle" />
                  ) : poolTvlAssets != null ? (
                    formatCompactAssets(poolTvlAssets)
                  ) : (
                    <span className="text-sm font-normal text-content-tertiary">{t('overview.unavailable')}</span>
                  )}
                </dd>
                <dd className="mt-1 font-mono text-xs text-content-tertiary">
                  {efficiency?.summary.annualizedFeeYield7dBps != null
                    ? t('overview.pool.yield', { rate: formatBpsRate(efficiency.summary.annualizedFeeYield7dBps) })
                    : t('overview.pool.vaults')}
                </dd>
              </div>

              <div className="p-4 xl:px-5">
                <dt className="text-xs text-content-tertiary">{t('overview.pool.coverage')}</dt>
                <dd className={`mt-1 wrap-anywhere font-mono text-2xl font-bold tabular-nums ${coverageColorClass}`}>
                  {solvencyQuery.isLoading && !solvency ? (
                    <span className="skeleton inline-block h-7 w-20 align-middle" />
                  ) : coverageBps != null ? (
                    fixed(coverageBps / 10_000, coverageBps >= 1_000_000 ? 0 : 2) + '×'
                  ) : solvency ? (
                    t('overview.pool.unencumbered')
                  ) : (
                    <span className="text-sm font-normal text-content-tertiary">{t('overview.unavailable')}</span>
                  )}
                </dd>
                <dd className="mt-1 font-mono text-xs">
                  {custodyBalanced === true ? (
                    <span className="text-positive">{t('overview.pool.balanced')}</span>
                  ) : custodyBalanced === false ? (
                    <span className="text-negative">{t('overview.pool.mismatch')}</span>
                  ) : (
                    <span className="text-content-tertiary">{t('overview.pool.chain')}</span>
                  )}
                </dd>
              </div>
            </dl>

            {/* Senior / Junior Tranche Allocation Bar */}
            <div className="border-t border-brand-border/15 p-4 xl:px-5">
              <div className="flex flex-wrap items-baseline justify-between gap-2 font-mono text-xs">
                <span className="font-semibold text-chart-gold">
                  {t('overview.pool.senior', { percent: trancheSum > 0 ? fmt.percent(seniorPct, 1) : '—' })}
                  {seniorAssets != null ? ` · ${formatCompactAssets(seniorAssets)}` : ''}
                </span>
                <span className="font-semibold text-chart-accent">
                  {juniorAssets != null ? `${formatCompactAssets(juniorAssets)} · ` : ''}
                  {t('overview.pool.junior', { percent: trancheSum > 0 ? fmt.percent(juniorPct, 1) : '—' })}
                </span>
              </div>
              <div
                className="mt-2 flex h-2.5 w-full overflow-hidden bg-app-bg"
                role="img"
                aria-label={trancheSum > 0
                  ? t('overview.pool.split', { senior: fmt.percent(seniorPct, 1), junior: fmt.percent(juniorPct, 1) })
                  : t('overview.pool.noSplit')}
              >
                {trancheSum > 0 ? (
                  <>
                    <div className="h-full bg-chart-gold" style={{ width: `${seniorPct.toFixed(2)}%` }} />
                    <div className="h-full bg-chart-accent" style={{ width: `${juniorPct.toFixed(2)}%` }} />
                  </>
                ) : (
                  <div className="h-full w-full bg-brand-border/20" />
                )}
              </div>
            </div>
          </div>

          {/* Hairline bottom Treasury, Fees & Degraded Risk strip */}
          <dl className="grid grid-cols-1 divide-y divide-brand-border/15 border-t border-brand-border/20 bg-app-bg/35 wrap-anywhere sm:grid-cols-3 sm:divide-x sm:divide-y-0">
            <div className="px-4 py-3 xl:px-5">
              <dt className="text-xs text-content-tertiary">{t('overview.treasury.fees')}</dt>
              <dd className="mt-1 font-mono text-base font-bold tabular-nums text-content-primary">
                {treasuryQuery.isLoading && efficiencyQuery.isLoading && !fees24hAssets ? (
                  <span className="skeleton inline-block h-5 w-20 align-middle" />
                ) : fees24hAssets != null ? (
                  formatCompactAssets(fees24hAssets)
                ) : (
                  <span className="text-xs font-normal text-content-tertiary">{t('overview.unavailable')}</span>
                )}
              </dd>
              <dd className="mt-0.5 font-mono text-xs text-content-tertiary">
                {treasury?.profitOverview.window24h.effectiveFeeBps != null
                  ? t('overview.treasury.effective', { bps: fixed(treasury.profitOverview.window24h.effectiveFeeBps, 2) })
                  : t('overview.treasury.execution')}
              </dd>
            </div>

            <div className="px-4 py-3 xl:px-5">
              <dt className="text-xs text-content-tertiary">{t('overview.treasury.holdings')}</dt>
              <dd className="mt-1 font-mono text-base font-bold tabular-nums text-content-primary">
                {treasuryQuery.isLoading && !treasuryHoldingsAssets ? (
                  <span className="skeleton inline-block h-5 w-20 align-middle" />
                ) : treasuryHoldingsAssets != null ? (
                  formatCompactAssets(treasuryHoldingsAssets)
                ) : (
                  <span className="text-xs font-normal text-content-tertiary">{t('overview.unavailable')}</span>
                )}
              </dd>
              <dd className="mt-0.5 text-xs">
                <Link to="/treasury" className="font-mono text-brand-peach hover:underline">
                  {t('overview.treasury.audit')}
                </Link>
              </dd>
            </div>

            <div className="px-4 py-3 xl:px-5">
              <dt className="text-xs text-content-tertiary">{t('overview.risk.heading')}</dt>
              <dd className="mt-1 font-mono text-base font-bold tabular-nums">
                {degradedRisk ? (
                  <Link
                    to="/liquidity#degraded-risk"
                    className={
                      degradedRisk.pool.degradedMode || degradedRisk.summary.singleTriggerCount > 0
                        ? 'text-negative hover:underline'
                        : degradedRisk.summary.collectiveExceedsHeadroom ||
                            degradedRisk.summary.nearTriggerCount > 0 ||
                            degradedRisk.pool.status === 'buffer_constrained'
                          ? 'text-warning hover:underline'
                          : 'text-positive hover:underline'
                    }
                  >
                    {degradedRisk.pool.degradedMode
                      ? t('overview.risk.degraded')
                      : degradedRisk.summary.singleTriggerCount > 0
                        ? t('overview.risk.triggers', { count: degradedRisk.summary.singleTriggerCount })
                        : degradedRisk.summary.collectiveExceedsHeadroom
                          ? t('overview.risk.cluster')
                          : degradedRisk.summary.nearTriggerCount > 0
                            ? t('overview.risk.near', { count: degradedRisk.summary.nearTriggerCount })
                            : t('overview.risk.triggers', { count: 0 })}
                  </Link>
                ) : (
                  <span className="text-xs font-normal text-content-tertiary">{t('overview.unavailable')}</span>
                )}
              </dd>
              <dd className="mt-0.5 font-mono text-xs text-content-tertiary">
                {degradedRisk
                  ? degradedRisk.pool.degradedMode
                    ? t('overview.risk.shortfall', { value: formatCompactAssets(degradedRisk.pool.recapitalizationShortfallAssets) })
                    : t('overview.risk.headroom', { value: formatCompactAssets(degradedRisk.pool.headroomAssets) })
                  : t('overview.risk.monitor')}
              </dd>
            </div>
          </dl>
        </Panel>
      </section>

      {/* Band 3: Operational Health Strip — Single 4-column hairline-divided ledger */}
      <section aria-labelledby="ops-health-title">
        <h2 id="ops-health-title" className="sr-only">
          {t('overview.health.subsystems')}
        </h2>
        <Panel className="overflow-hidden">
          <div className="grid grid-cols-1 divide-y divide-brand-border/15 sm:grid-cols-2 sm:divide-y-0 xl:grid-cols-4 xl:divide-x">
            {/* 1. Oracle */}
            <div className="flex flex-col justify-between p-4 sm:p-5">
              <div>
                <div className="flex flex-wrap items-center justify-between gap-2">
                  <Link
                    to="/oracle"
                    className="text-xs font-semibold uppercase tracking-kicker text-brand-peach hover:underline"
                  >
                    {t('overview.oracle.link')}
                  </Link>
                  {oracleRegimeLabel ? (
                    <StatusPill tone={oraclePillTone} label={oracleRegimeLabel} />
                  ) : null}
                </div>
                <p className="mt-2 font-mono text-xl font-bold tabular-nums text-content-primary">
                  {isOracleWeekendClosed
                    ? t('overview.oracle.closed')
                    : oracle?.summary24h.admissionRateBps != null
                      ? formatBpsRate(oracle.summary24h.admissionRateBps)
                      : '—'}
                </p>
                <p className="mt-0.5 font-mono text-xs text-content-tertiary">
                  {isOracleWeekendClosed
                    ? oracle?.summary24h.staleMarketClosedPolls != null &&
                      oracle.summary24h.staleMarketClosedPolls > 0
                      ? t('overview.oracle.polls', { count: oracle.summary24h.staleMarketClosedPolls })
                      : t('overview.oracle.weekend')
                    : (
                      <>
                        {t('overview.oracle.admission')}
                        {oracle?.summary24h.admittedUpdates != null
                          ? ' · ' + t('overview.oracle.admitted', { count: oracle.summary24h.admittedUpdates })
                          : ''}
                      </>
                    )}
                </p>
              </div>
              <div className="mt-3 flex flex-wrap items-center gap-x-2.5 gap-y-1 font-mono text-xs">
                {(oracle?.components ?? []).slice(0, 6).length > 0 ? (
                  (oracle?.components ?? []).slice(0, 6).map((comp) => {
                    const code = comp.symbol.split('/')[0] ?? comp.symbol
                    const dotClass = comp.confidenceExceeded
                      ? 'bg-negative'
                      : isOracleFrozen || staleMark
                        ? 'bg-content-tertiary'
                        : 'bg-positive'
                    return (
                      <span key={comp.feedId} className="inline-flex items-center gap-1 text-content-secondary">
                        <span
                          className={`h-1.5 w-1.5 rounded-full ${dotClass}`}
                          aria-hidden="true"
                        />
                        {code}
                      </span>
                    )
                  })
                ) : (
                  <span className="text-content-tertiary">{t('overview.oracle.basket')}</span>
                )}
              </div>
            </div>

            {/* 2. LP Settlement */}
            <div className="flex flex-col justify-between border-brand-border/15 p-4 sm:border-l sm:p-5 xl:border-l-0">
              <div>
                <div className="flex flex-wrap items-center justify-between gap-2">
                  <Link
                    to="/liquidity"
                    className="text-xs font-semibold uppercase tracking-kicker text-brand-peach hover:underline"
                  >
                    {t('overview.settlement.link')}
                  </Link>
                  {overview?.liquidity.readiness ? (
                    <StatusPill
                      tone={infraHealthTone(overview.liquidity.readiness)}
                      label={infraHealthLabel(overview.liquidity.readiness)}
                    />
                  ) : null}
                </div>
                <p className="mt-2 font-mono text-xl font-bold tabular-nums text-content-primary">
                  {overview?.liquidity.latestEpoch != null
                    ? t('overview.settlement.epoch', { epoch: overview.liquidity.latestEpoch })
                    : '—'}
                </p>
                <p className="mt-0.5 font-mono text-xs text-content-tertiary">
                  {overview?.liquidity.confirmedSettlements24h != null
                    ? t('overview.settlement.confirmed', { count: overview.liquidity.confirmedSettlements24h })
                    : t('overview.settlement.hourly')}
                </p>
              </div>
              <p className="mt-3 font-mono text-xs text-content-secondary">
                {solvency?.solvency.freeLiquidityShareBps != null
                  ? t('overview.settlement.liquidity', { percent: formatBpsRate(solvency.solvency.freeLiquidityShareBps, 1) })
                  : t('overview.settlement.queue')}
              </p>
            </div>

            {/* 3. Keepers & Contracts */}
            <div className="flex flex-col justify-between border-brand-border/15 p-4 sm:border-t sm:p-5 xl:border-t-0">
              <div>
                <div className="flex flex-wrap items-center justify-between gap-2">
                  <Link
                    to="/protocol"
                    className="text-xs font-semibold uppercase tracking-kicker text-brand-peach hover:underline"
                  >
                    {t('overview.contracts.link')}
                  </Link>
                  {overview ? (
                    <StatusPill tone="info" label={t('overview.contracts.pinned')} />
                  ) : null}
                </div>
                <p className="mt-2 font-mono text-xl font-bold tabular-nums text-content-primary">
                  {overview?.protocol.pinnedContracts != null
                    ? t('overview.contracts.count', { count: overview.protocol.pinnedContracts })
                    : '—'}
                </p>
                <p className="mt-0.5 font-mono text-xs text-content-tertiary">
                  {overview?.protocol.releaseVersion
                    ? t('overview.contracts.release', { version: overview.protocol.releaseVersion })
                    : t('overview.contracts.parameters')}
                </p>
              </div>
              <div className="mt-3 flex items-center gap-3 font-mono text-xs font-semibold">
                <Link to="/keepers" className="text-brand-peach hover:underline">
                  {t('overview.contracts.keepers')}
                </Link>
                <Link to="/protocol" className="text-content-secondary hover:text-content-primary hover:underline">
                  {t('overview.contracts.audit')}
                </Link>
              </div>
            </div>

            {/* 4. Sponsored AA */}
            <div className="flex flex-col justify-between border-brand-border/15 p-4 sm:border-l sm:border-t sm:p-5 xl:border-l-0 xl:border-t-0">
              <div>
                <div className="flex flex-wrap items-center justify-between gap-2">
                  <Link
                    to="/sponsored"
                    className="text-xs font-semibold uppercase tracking-kicker text-brand-peach hover:underline"
                  >
                    {t('overview.aa.link')}
                  </Link>
                  {overview?.sponsored.configured ? (
                    <StatusPill
                      tone={overview.sponsored.enabled ? 'info' : 'stale'}
                      label={overview.sponsored.enabled ? t('overview.aa.issuing') : t('overview.aa.paused')}
                    />
                  ) : null}
                </div>
                <p className="mt-2 font-mono text-xl font-bold tabular-nums text-content-primary">
                  {overview?.sponsored.configured
                    ? t('overview.aa.ops', { count: overview.sponsored.ops24h })
                    : '—'}
                </p>
                <p className="mt-0.5 font-mono text-xs text-content-tertiary">
                  {overview?.sponsored.configured
                    ? overview.sponsored.successRate24hBps != null
                      ? t('overview.aa.success', { rate: formatBpsRate(overview.sponsored.successRate24hBps) })
                      : t('overview.aa.sponsored')
                    : t('overview.aa.paymaster')}
                </p>
              </div>
              <p className="mt-3 font-mono text-xs text-content-secondary">
                {overview?.sponsored.stack ? t('overview.aa.stack', { stack: overview.sponsored.stack }) : t('overview.aa.runway')}
              </p>
            </div>
          </div>
        </Panel>
      </section>

      {/* Band 4: Live Activity Split — Latest Executed Trades (7) + Live Divisions Leaders (5) */}
      <section aria-label={t('overview.activity.region')} className="grid grid-cols-1 gap-4 sm:gap-6 xl:grid-cols-12">
        {/* Left (7 cols): Latest Executed Trades */}
        <div className="flex min-w-0 flex-col gap-3 xl:col-span-7 xl:row-span-2 xl:grid xl:grid-rows-subgrid">
          <div className="flex flex-wrap content-start items-baseline justify-between gap-3">
            <div>
              <h2 className="text-xl font-semibold text-content-primary">{t('overview.trades.title')}</h2>
              <p className="mt-0.5 text-xs text-content-tertiary">
                {t('overview.trades.subtitle')}
              </p>
            </div>
            <Link
              to="/execution"
              className="text-sm font-semibold text-brand-peach hover:underline hover:underline-offset-4"
            >
              {t('overview.trades.link')}
            </Link>
          </div>
          <Panel className={recentTrades.length ? 'flex-1' : 'grid flex-1 items-center'}>
            {tradesQuery.isLoading ? (
              <div className="space-y-2.5 p-5">
                {Array.from({ length: 5 }, (_, idx) => (
                  <div key={idx} className="skeleton h-9 w-full" />
                ))}
              </div>
            ) : recentTrades.length > 0 ? (
              <div className="overflow-x-auto">
                <table className="overview-activity overview-trades w-full sm:min-w-xl text-left text-xs">
                  <caption className="sr-only">{t('overview.trades.caption')}</caption>
                  <thead className="border-b border-brand-border/25 bg-app-bg/40 text-xs font-medium text-content-secondary">
                    <tr>
                      <th scope="col" className="whitespace-nowrap px-2.5 py-3">{t('overview.trades.age')}</th>
                      <th scope="col" className="whitespace-nowrap px-2.5 py-3">{t('overview.trades.tx')}</th>
                      <th scope="col" className="whitespace-nowrap px-2.5 py-3">{t('overview.trades.action')}</th>
                      <th scope="col" className="whitespace-nowrap px-2.5 py-3">{t('overview.trades.account')}</th>
                      <th scope="col" className="whitespace-nowrap px-2.5 py-3 text-right">{t('overview.trades.amount')}</th>
                      <th scope="col" className="whitespace-nowrap px-2.5 py-3 text-right">{t('overview.trades.pnl')}</th>
                    </tr>
                  </thead>
                  <tbody className="xl:[&_tr]:h-16">
                    {recentTrades.map((row) => {
                      const txState: TransactionRouteState = {
                        trade: row,
                        chainId,
                        releaseVersion,
                        from: '/',
                      }
                      return (
                        <tr
                          key={row.id}
                          className="border-b border-brand-border/15 transition-colors last:border-0 hover:bg-app-bg/35"
                        >
                          <td
                            data-field="age"
                            className="whitespace-nowrap px-2.5 py-3 font-mono text-content-secondary"
                            title={formatUtc(row.occurredAt)}
                          >
                            {formatTimeAgo(row.occurredAt)}
                          </td>
                          <td
                            data-field="tx"
                            data-label={t('overview.trades.tx')}
                            className="whitespace-nowrap px-2.5 py-3"
                          >
                            <TxHashLink txHash={row.txHash} eventId={row.id} state={txState} />
                          </td>
                          <td data-field="action" className="whitespace-nowrap px-2.5 py-3">
                            <div className="inline-flex flex-wrap items-center gap-1.5">
                              <StatusPill
                                tone={tradeTypeTone(row.activityType)}
                                label={t('overview.trades.type', { action: row.activityType })}
                              />
                              {row.side ? (
                                <span
                                  className={`font-mono text-xs font-semibold uppercase ${
                                    row.side === 'long'
                                      ? 'text-chart-blue'
                                      : row.side === 'short'
                                        ? 'text-chart-violet'
                                        : 'text-content-tertiary'
                                  }`}
                                >
                                  {t('overview.trades.side', { side: row.side })}
                                </span>
                              ) : null}
                            </div>
                          </td>
                          <td data-field="wallet" className="whitespace-nowrap px-2.5 py-3">
                            <TraderIdentity address={row.account} avatarSize="compact" />
                          </td>
                          <td
                            data-field="amount"
                            data-label={t('overview.trades.amount')}
                            className="whitespace-nowrap px-2.5 py-3 text-right font-mono tabular-nums text-content-primary"
                          >
                            {fmt.formatCompactAssets(resolveTradeNotionalAssets(row), tradeSymbol)}
                          </td>
                          <td
                            data-field="pnl"
                            data-label={t('overview.trades.pnl')}
                            className="whitespace-nowrap px-2.5 py-3 text-right font-mono tabular-nums"
                          >
                            {row.pnlAssets != null ? (
                              <Pnl
                                value={row.pnlAssets}
                                assetKind={tradeSymbol === 'USDC' ? (chain.isTestnet ? 'mock' : 'real') : undefined}
                              />
                            ) : '—'}
                          </td>
                        </tr>
                      )
                    })}
                  </tbody>
                </table>
              </div>
            ) : (
              <EmptyState
                title={tradesQuery.isError ? t('overview.trades.unavailable') : t('overview.trades.none')}
                message={
                  tradesQuery.isError
                    ? t('overview.trades.failure')
                    : t('overview.trades.pending')
                }
              />
            )}
          </Panel>
        </div>

        {/* Right (5 cols): Live Divisions Leaders */}
        <div className="flex min-w-0 flex-col gap-3 xl:col-span-5 xl:row-span-2 xl:grid xl:grid-rows-subgrid">
          <div className="flex flex-wrap content-start items-baseline justify-between gap-3">
            <div>
              <h2 className="text-xl font-semibold text-content-primary">{t('overview.leaders.title')}</h2>
              <p className="mt-0.5 text-xs text-content-tertiary">
                {t('overview.leaders.subtitle')}
              </p>
            </div>
            <Link
              to="/divisions"
              className="text-sm font-semibold text-brand-peach hover:underline hover:underline-offset-4"
            >
              {t('overview.leaders.link')}
            </Link>
          </div>
          <Panel className={topStandings.length ? 'flex-1' : 'grid flex-1 items-center'}>
            {topStandings.length > 0 ? (
              <div className="overflow-x-auto">
                <table className="overview-activity overview-leaders w-full sm:min-w-sm text-left text-xs">
                  <caption className="sr-only">{t('overview.leaders.caption')}</caption>
                  <thead className="border-b border-brand-border/25 bg-app-bg/40 text-xs font-medium text-content-secondary">
                    <tr>
                      <th scope="col" className="px-3 py-3">#</th>
                      <th scope="col" className="px-3 py-3">{t('overview.leaders.trader')}</th>
                      <th scope="col" className="px-3 py-3">{t('overview.leaders.badge')}</th>
                      <th scope="col" className="px-3 py-3 text-right">{t('overview.leaders.return')}</th>
                      <th scope="col" className="px-3 py-3 text-right">{t('overview.leaders.days')}</th>
                    </tr>
                  </thead>
                  <tbody className="xl:[&_tr]:h-16">
                    {topStandings.map((row) => (
                      <tr
                        key={row.address}
                        className="border-b border-brand-border/15 transition-colors last:border-0 hover:bg-app-bg/35"
                      >
                        <td data-field="rank" className="whitespace-nowrap px-3 py-3 font-mono text-content-secondary">
                          #{row.rank == null ? '—' : fmt.number(row.rank)}
                        </td>
                        <td data-field="wallet" className="whitespace-nowrap px-3 py-3">
                          <TraderIdentity
                            className="max-w-full"
                            address={row.address}
                            discordUsername={row.discordUsername}
                          />
                        </td>
                        <td data-field="badge" className="whitespace-nowrap px-3 py-3">
                          <CurrentBadge
                            tier={earnedTiers.get(row.address.toLowerCase())}
                            loading={publicationQuery.isLoading}
                            unavailable={publicationQuery.isError && !publication}
                          />
                        </td>
                        <td
                          data-field="return"
                          data-label={t('overview.leaders.weeklyReturn')}
                          className={`whitespace-nowrap px-3 py-3 text-right font-mono font-semibold tabular-nums ${
                            row.weeklyReturnBps != null && row.weeklyReturnBps > 0
                              ? 'text-positive'
                              : row.weeklyReturnBps != null && row.weeklyReturnBps < 0
                                ? 'text-negative'
                                : 'text-content-primary'
                          }`}
                        >
                          {formatRoi(row.weeklyReturnBps)}
                        </td>
                        <td
                          data-field="days"
                          data-label={t('overview.leaders.activeDays')}
                          className="whitespace-nowrap px-3 py-3 text-right font-mono tabular-nums text-content-secondary"
                        >
                          {fmt.number(row.activeDays)}
                        </td>
                      </tr>
                    ))}
                  </tbody>
                </table>
              </div>
            ) : (
              <EmptyState
                title={
                  liveQuery.data?.status === 'discontinued'
                    ? t('overview.leaders.moved')
                    : liveQuery.isError
                      ? t('overview.leaders.unavailable')
                      : t('overview.leaders.pending')
                }
                message={
                  liveQuery.data?.status === 'discontinued'
                    ? t('overview.leaders.discontinued')
                    : liveQuery.isError
                      ? t('overview.leaders.failure')
                      : t('overview.leaders.empty')
                }
              />
            )}
          </Panel>
        </div>
      </section>
    </div>
  )
}
