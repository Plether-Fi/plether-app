import { Link } from 'react-router-dom'
import {
  formatDurationCompact,
  formatLatencyMs,
  formatLeverageX100,
  formatPoolBpsPercent,
  formatTurnoverX100,
  infraHealthLabel,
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
import { formatReferencePeriod, formatSignedPct } from '../macro/math.ts'
import { resolvePerpsChain } from '../utils/chain'
import {
  formatCompactAssets,
  formatPrice,
  formatRoi,
  formatTimeAgo,
  formatUtc,
} from '../utils/format'

function formatBpsRate(bps: number | null | undefined, digits = 2): string {
  if (bps == null || !Number.isFinite(bps)) return '—'
  return `${(bps / 100).toFixed(digits)}%`
}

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

function formatCoverageMultiple(bps: number | null | undefined): string {
  if (bps == null || !Number.isFinite(bps)) return '—'
  const mult = bps / 10_000
  if (mult >= 100) return `${mult.toFixed(0)}×`
  return `${mult.toFixed(2)}×`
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

  // Band 1: Live mark, FAD countdown, System health
  const liveMarkRaw =
    oracle?.live.basketPrice ??
    oracle?.live.onChainMarkPrice ??
    exposure?.currentMarkPrice ??
    fadRisk?.markPrice ??
    null
  const staleMark = oracle?.overallStatus.toLowerCase() === 'stale'
  const oracleRegimeLabel = staleMark ? 'Stale' : oracle?.regime ?? (fadRisk?.calendar.oracleFrozen ? 'Frozen' : null)
  const oraclePillTone = oracleTone(oracleRegimeLabel, oracle?.overallStatus)

  const fadCalendar = fadRisk?.calendar ?? null
  // An empty assessment can coexist with open positions in the exposure feed.
  const fadSummary = fadRisk && fadRisk.summary.totalOpenPositions > 0 ? fadRisk.summary : null
  const fadCountdownText = fadCalendar?.oracleFrozen
    ? 'Market frozen'
    : fadCalendar?.fadWindow
      ? 'FAD active'
      : fadCalendar?.secondsUntilNextFad != null
        ? `in ${formatDurationCompact(fadCalendar.secondsUntilNextFad)}`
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
  const systemHealthLabel = overview
    ? infraHealthLabel(overview.infra.overallStatus)
    : overviewQuery.isLoading ? 'Checking' : 'Telemetry unavailable'

  return (
    <div className="space-y-6">
      <h1 className="sr-only">Plether Insights — Protocol Command Center</h1>

      {/* Band 1: Compact Live Ticker Strip */}
      <section aria-label="Live protocol command bar">
        <Panel className="overflow-hidden">
          <div className="grid grid-cols-1 divide-y divide-brand-border/20 lg:grid-cols-12 lg:divide-x lg:divide-y-0">
            <Link
              to="/oracle"
              className="group flex flex-wrap items-center justify-between gap-2 px-4 py-3 transition-colors hover:bg-app-bg/35 lg:col-span-3 xl:col-span-4 xl:px-5"
            >
              <div className="min-w-0">
                <div className="flex flex-wrap items-center gap-2">
                  <span className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
                    {oraclePillTone === 'live' ? 'PLXY Live Mark' : 'PLXY Mark'}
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
                      <span className="text-sm font-normal text-content-tertiary">Unavailable</span>
                    )}
                  </span>
                  {staleMark && oracle.live.ageSeconds != null ? (
                    <span className="font-mono text-xs text-warning">
                      {formatDurationCompact(oracle.live.ageSeconds)} old
                    </span>
                  ) : oracle?.live.spreadSeconds != null ? (
                    <span className="font-mono text-xs text-content-tertiary">
                      {oracle.live.spreadSeconds}s spread
                    </span>
                  ) : null}
                </div>
              </div>
              <span className="shrink-0 font-mono text-xs font-semibold text-brand-peach group-hover:underline">
                Oracle →
              </span>
            </Link>

            <div className="grid grid-cols-1 divide-y divide-brand-border/15 sm:grid-cols-3 sm:divide-x sm:divide-y-0 lg:col-span-9 xl:col-span-8">
              <Link
                to="/protocol"
                className="group flex flex-col justify-center px-4 py-3 transition-colors hover:bg-app-bg/35 xl:px-5"
              >
                <span className="text-xs font-medium uppercase tracking-label text-content-tertiary">
                  {poolBlock ? 'Pool block & release' : 'Block & Release'}
                </span>
                <div className="mt-1 flex flex-wrap items-baseline gap-2 font-mono">
                  <span className="text-sm font-semibold tabular-nums text-content-primary group-hover:text-brand-peach">
                    {blockNumber !== null ? `#${Number(blockNumber).toLocaleString('en-US')}` : '—'}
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
                    Next FAD
                  </span>
                  {endangeredCount != null ? (
                    <StatusPill
                      tone={fadRiskTone}
                      label={`${String(endangeredCount)} at risk`}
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
                    ? `${fadSummary.totalOpenPositions.toLocaleString('en-US')} open positions monitored`
                    : fadRisk ? 'No positions assessed' : 'Pre-freeze leverage guard'}
                </span>
              </Link>

              <Link
                to="/infra"
                className="group flex flex-col justify-center px-4 py-3 transition-colors hover:bg-app-bg/35 xl:px-5"
              >
                <div className="flex flex-wrap items-center justify-between gap-2">
                  <span className="text-xs font-medium uppercase tracking-label text-content-tertiary">
                    System Health
                  </span>
                  <StatusPill tone={systemHealthTone} label={systemHealthLabel} />
                </div>
                <div className="mt-1 font-mono text-sm font-semibold tabular-nums text-content-primary group-hover:text-brand-peach">
                  {overviewQuery.isLoading && !overview ? (
                    <span className="skeleton inline-block h-4 w-24 align-middle" />
                  ) : overview ? (
                    `${String(overview.infra.healthyServices)}/${String(overview.infra.totalServices)} workers`
                  ) : (
                    <span className="font-normal text-content-tertiary">Unavailable</span>
                  )}
                </div>
                <span className="mt-0.5 font-mono text-xs text-content-tertiary">
                  {overview?.infra.rpcReachable
                    ? `RPC ${formatLatencyMs(overview.infra.rpcLatencyMs)}${
                        overview.infra.dbPingLatencyMs != null
                          ? ` · DB ${formatLatencyMs(overview.infra.dbPingLatencyMs)}`
                          : ''
                      }`
                    : 'ECS, Nitro RPC & RDS'}
                </span>
              </Link>
            </div>
          </div>
        </Panel>
      </section>

      {primaryMacro ? (
        <section aria-label="Plether Macro USD Event Lab teaser">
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
                      ? 'Live window'
                      : primaryMacro.kind === 'upcoming'
                        ? 'Next USD catalyst'
                        : 'Latest replay'
                  }
                />
                <span className="text-sm font-semibold text-content-primary">
                  {macroManifest?.catalysts.find((c) => c.key === primaryMacro.event.catalyst)?.title ??
                    primaryMacro.event.catalyst.toUpperCase()}{' '}
                  · {formatReferencePeriod(primaryMacro.event.referencePeriod)}
                </span>
                <span className="font-mono text-xs text-content-tertiary">
                  {primaryMacro.event.effectiveAt ? formatUtc(primaryMacro.event.effectiveAt) : 'TBA'}
                  {primaryMacro.kind === 'replay' && primaryMacro.event.return15mPct != null
                    ? ` · +15m ${formatSignedPct(primaryMacro.event.return15mPct)}`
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
                    ? 'Watch live →'
                    : primaryMacro.kind === 'upcoming'
                      ? 'View playbook →'
                      : 'View replay →'}
                </Link>
                <Link
                  to="/macro"
                  className="action-target font-mono text-xs text-content-secondary hover:text-interactive hover:underline"
                >
                  Macro hub →
                </Link>
              </div>
            </div>
          </Panel>
        </section>
      ) : null}

      {/* Band 2: Aligned market and solvency comparisons */}
      <section aria-label="Markets and Solvency overview" className="grid grid-cols-1 gap-4 lg:grid-cols-2 lg:gap-6">
        {/* Left: Markets & Exposure */}
        <Panel className="grid grid-rows-[auto_auto_auto_1fr] overflow-hidden lg:row-span-4 lg:grid-rows-subgrid lg:gap-y-0">
          <div className="contents">
            <div className="flex flex-wrap items-baseline justify-between gap-3 border-b border-brand-border/20 p-4 lg:max-xl:flex-col xl:px-5">
              <div>
                <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
                  Markets &amp; Exposure
                </p>
                <h2 className="mt-0.5 text-xl font-semibold text-content-primary">
                  Volume, Open Interest &amp; Execution
                </h2>
              </div>
              <Link
                to="/execution"
                className="font-mono text-xs font-semibold text-brand-peach hover:underline"
              >
                Execution &amp; FAD →
              </Link>
            </div>

            <dl className="grid grid-cols-1 divide-y divide-brand-border/15 sm:grid-cols-2 sm:divide-x sm:divide-y-0">
              <div className="p-4 xl:px-5">
                <dt className="text-xs text-content-tertiary">24h Trading Volume</dt>
                <dd className="mt-1 font-mono text-2xl font-bold tabular-nums text-content-primary">
                  {efficiencyQuery.isLoading && !volume24hAssets ? (
                    <span className="skeleton inline-block h-7 w-32 align-middle" />
                  ) : volume24hAssets != null ? (
                    formatCompactAssets(volume24hAssets)
                  ) : (
                    <span className="text-sm font-normal text-content-tertiary">Unavailable</span>
                  )}
                </dd>
                <dd className="mt-1 font-mono text-xs text-content-tertiary">
                  {volume7dAssets != null
                    ? `7d ${formatCompactAssets(volume7dAssets)}`
                    : 'Canonical perps volume'}
                  {efficiency?.summary.turnover24hX100 != null
                    ? ` · ${formatTurnoverX100(efficiency.summary.turnover24hX100)} Vol/Pool`
                    : ''}
                </dd>
              </div>

              <div className="p-4 xl:px-5">
                <dt className="text-xs text-content-tertiary">Gross Open Interest</dt>
                <dd className="mt-1 font-mono text-2xl font-bold tabular-nums text-content-primary">
                  {marketExposureQuery.isLoading && !totalOiAssets ? (
                    <span className="skeleton inline-block h-7 w-32 align-middle" />
                  ) : totalOiAssets != null ? (
                    formatCompactAssets(totalOiAssets)
                  ) : (
                    <span className="text-sm font-normal text-content-tertiary">Unavailable</span>
                  )}
                </dd>
                <dd className="mt-1 font-mono text-xs text-content-tertiary">
                  {exposure
                    ? `${exposure.summary.openPositionCount.toLocaleString('en-US')} open position${exposure.summary.openPositionCount === 1 ? '' : 's'}${
                        exposure.summary.avgLeverageX100 != null
                          ? ` · avg ${formatLeverageX100(exposure.summary.avgLeverageX100)} lev`
                          : ''
                      }`
                    : efficiency?.summary.grossOiToPoolBps != null
                      ? `${formatPoolBpsPercent(efficiency.summary.grossOiToPoolBps)} of pool TVL`
                      : 'Active PLXY-PERP book'}
                </dd>
              </div>
            </dl>

            {/* Long / Short proportional skew bar */}
            <div className="border-t border-brand-border/15 p-4 xl:px-5">
              <div className="flex flex-wrap items-baseline justify-between gap-2 font-mono text-xs">
                <span className="font-semibold text-chart-blue">
                  Long {oiSum > 0 ? `${longPct.toFixed(1)}%` : '—'}
                  {longOiAssets != null ? ` · ${formatCompactAssets(longOiAssets)}` : ''}
                </span>
                <span className="font-semibold text-chart-violet">
                  {shortOiAssets != null ? `${formatCompactAssets(shortOiAssets)} · ` : ''}
                  Short {oiSum > 0 ? `${shortPct.toFixed(1)}%` : '—'}
                </span>
              </div>
              <div
                className="mt-2 flex h-2.5 w-full overflow-hidden bg-app-bg"
                role="img"
                aria-label={`Open interest split: Long ${longPct.toFixed(1)}%, Short ${shortPct.toFixed(1)}%`}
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
          <dl className="grid grid-cols-1 divide-y divide-brand-border/15 border-t border-brand-border/20 bg-app-bg/35 sm:grid-cols-3 sm:divide-x sm:divide-y-0">
            <div className="px-4 py-3 xl:px-5">
              <dt className="text-xs text-content-tertiary">24h Fill Rate</dt>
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
                  <span className="text-xs font-normal text-content-tertiary">Unavailable</span>
                )}
              </dd>
              <dd className="mt-0.5 font-mono text-xs text-content-tertiary">
                {overview?.execution.orders24h != null
                  ? `${overview.execution.orders24h.toLocaleString('en-US')} orders`
                  : '24h cohort'}
              </dd>
            </div>

            <div className="px-4 py-3 xl:px-5">
              <dt className="text-xs text-content-tertiary">Commit → Fill Latency</dt>
              <dd className="mt-1 font-mono text-base font-bold tabular-nums text-content-primary">
                {overview?.execution.latencyP50Seconds != null
                  ? `p50 ${String(overview.execution.latencyP50Seconds)}s`
                  : '—'}
                {overview?.execution.latencyP95Seconds != null ? (
                  <span className="ml-1.5 text-xs font-medium text-content-secondary">
                    · p95 {String(overview.execution.latencyP95Seconds)}s
                  </span>
                ) : null}
              </dd>
              <dd className="mt-0.5 font-mono text-xs text-content-tertiary">
                Keeper batch settlement
              </dd>
            </div>

            <div className="px-4 py-3 xl:px-5">
              <dt className="text-xs text-content-tertiary">FAD Rollover Risk</dt>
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
                      ? '0 at risk'
                      : `${String(fadSummary.endangeredCount)} endangered`}
                  </Link>
                ) : (
                  <span className="text-xs font-normal text-content-tertiary">{fadRisk ? 'Not assessed' : 'Unavailable'}</span>
                )}
              </dd>
              {fadSummary ? (
                <dd className="mt-0.5 font-mono text-xs text-content-tertiary">
                  {fadSummary.endangeredCount > 0
                    ? `${formatCompactAssets(fadSummary.totalEndangeredNotionalAssets)} notional`
                    : 'None flagged in this scan'}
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
                  Pool Solvency &amp; Treasury
                </p>
                <h2 className="mt-0.5 text-xl font-semibold text-content-primary">
                  HousePool TVL &amp; Coverage
                </h2>
              </div>
              <div className="flex items-center gap-3 font-mono text-xs font-semibold">
                <Link to="/liquidity" className="text-brand-peach hover:underline">
                  Liquidity →
                </Link>
                <Link to="/treasury" className="text-content-secondary hover:text-content-primary hover:underline">
                  Treasury →
                </Link>
              </div>
            </div>

            <dl className="grid grid-cols-1 divide-y divide-brand-border/15 sm:grid-cols-2 sm:divide-x sm:divide-y-0">
              <div className="p-4 xl:px-5">
                <dt className="text-xs text-content-tertiary">HousePool TVL</dt>
                <dd className="mt-1 font-mono text-2xl font-bold tabular-nums text-content-primary">
                  {solvencyQuery.isLoading && efficiencyQuery.isLoading && !poolTvlAssets ? (
                    <span className="skeleton inline-block h-7 w-28 align-middle" />
                  ) : poolTvlAssets != null ? (
                    formatCompactAssets(poolTvlAssets)
                  ) : (
                    <span className="text-sm font-normal text-content-tertiary">Unavailable</span>
                  )}
                </dd>
                <dd className="mt-1 font-mono text-xs text-content-tertiary">
                  {efficiency?.summary.annualizedFeeYield7dBps != null
                    ? `7d fee APR ${formatBpsRate(efficiency.summary.annualizedFeeYield7dBps)}`
                    : 'Senior + Junior vaults'}
                </dd>
              </div>

              <div className="p-4 xl:px-5">
                <dt className="text-xs text-content-tertiary">Solvency Coverage</dt>
                <dd className={`mt-1 font-mono text-2xl font-bold tabular-nums ${coverageColorClass}`}>
                  {solvencyQuery.isLoading && !solvency ? (
                    <span className="skeleton inline-block h-7 w-20 align-middle" />
                  ) : coverageBps != null ? (
                    formatCoverageMultiple(coverageBps)
                  ) : solvency ? (
                    'Unencumbered'
                  ) : (
                    <span className="text-sm font-normal text-content-tertiary">Unavailable</span>
                  )}
                </dd>
                <dd className="mt-1 font-mono text-xs">
                  {custodyBalanced === true ? (
                    <span className="text-positive">✓ Custody balanced</span>
                  ) : custodyBalanced === false ? (
                    <span className="text-negative">! Custody mismatch</span>
                  ) : (
                    <span className="text-content-tertiary">On-chain solvency lens</span>
                  )}
                </dd>
              </div>
            </dl>

            {/* Senior / Junior Tranche Allocation Bar */}
            <div className="border-t border-brand-border/15 p-4 xl:px-5">
              <div className="flex flex-wrap items-baseline justify-between gap-2 font-mono text-xs">
                <span className="font-semibold text-chart-gold">
                  Senior {trancheSum > 0 ? `${seniorPct.toFixed(1)}%` : '—'}
                  {seniorAssets != null ? ` · ${formatCompactAssets(seniorAssets)}` : ''}
                </span>
                <span className="font-semibold text-chart-accent">
                  {juniorAssets != null ? `${formatCompactAssets(juniorAssets)} · ` : ''}
                  Junior {trancheSum > 0 ? `${juniorPct.toFixed(1)}%` : '—'}
                </span>
              </div>
              <div
                className="mt-2 flex h-2.5 w-full overflow-hidden bg-app-bg"
                role="img"
                aria-label={`Vault tranche split: Senior ${seniorPct.toFixed(1)}%, Junior ${juniorPct.toFixed(1)}%`}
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
          <dl className="grid grid-cols-1 divide-y divide-brand-border/15 border-t border-brand-border/20 bg-app-bg/35 sm:grid-cols-3 sm:divide-x sm:divide-y-0">
            <div className="px-4 py-3 xl:px-5">
              <dt className="text-xs text-content-tertiary">24h Protocol Fees</dt>
              <dd className="mt-1 font-mono text-base font-bold tabular-nums text-content-primary">
                {treasuryQuery.isLoading && efficiencyQuery.isLoading && !fees24hAssets ? (
                  <span className="skeleton inline-block h-5 w-20 align-middle" />
                ) : fees24hAssets != null ? (
                  formatCompactAssets(fees24hAssets)
                ) : (
                  <span className="text-xs font-normal text-content-tertiary">Unavailable</span>
                )}
              </dd>
              <dd className="mt-0.5 font-mono text-xs text-content-tertiary">
                {treasury?.profitOverview.window24h.effectiveFeeBps != null
                  ? `Eff. ${treasury.profitOverview.window24h.effectiveFeeBps.toFixed(2)} bps · orders`
                  : 'Order execution fees'}
              </dd>
            </div>

            <div className="px-4 py-3 xl:px-5">
              <dt className="text-xs text-content-tertiary">Treasury Holdings</dt>
              <dd className="mt-1 font-mono text-base font-bold tabular-nums text-content-primary">
                {treasuryQuery.isLoading && !treasuryHoldingsAssets ? (
                  <span className="skeleton inline-block h-5 w-20 align-middle" />
                ) : treasuryHoldingsAssets != null ? (
                  formatCompactAssets(treasuryHoldingsAssets)
                ) : (
                  <span className="text-xs font-normal text-content-tertiary">Unavailable</span>
                )}
              </dd>
              <dd className="mt-0.5 text-xs">
                <Link to="/treasury" className="font-mono text-brand-peach hover:underline">
                  Audit reserves →
                </Link>
              </dd>
            </div>

            <div className="px-4 py-3 xl:px-5">
              <dt className="text-xs text-content-tertiary">Degraded Mode Risk</dt>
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
                      ? 'DEGRADED'
                      : degradedRisk.summary.singleTriggerCount > 0
                        ? `${String(degradedRisk.summary.singleTriggerCount)} trigger${degradedRisk.summary.singleTriggerCount === 1 ? '' : 's'}`
                        : degradedRisk.summary.collectiveExceedsHeadroom
                          ? 'Cluster risk'
                          : degradedRisk.summary.nearTriggerCount > 0
                            ? `${String(degradedRisk.summary.nearTriggerCount)} near`
                            : '0 triggers'}
                  </Link>
                ) : (
                  <span className="text-xs font-normal text-content-tertiary">Unavailable</span>
                )}
              </dd>
              <dd className="mt-0.5 font-mono text-xs text-content-tertiary">
                {degradedRisk
                  ? degradedRisk.pool.degradedMode
                    ? `Shortfall ${formatCompactAssets(degradedRisk.pool.recapitalizationShortfallAssets)}`
                    : `Headroom ${formatCompactAssets(degradedRisk.pool.headroomAssets)}`
                  : 'Close solvency monitor'}
              </dd>
            </div>
          </dl>
        </Panel>
      </section>

      {/* Band 3: Operational Health Strip — Single 4-column hairline-divided ledger */}
      <section aria-labelledby="ops-health-title">
        <h2 id="ops-health-title" className="sr-only">
          Operational health across protocol subsystems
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
                    Oracle →
                  </Link>
                  {oracleRegimeLabel ? (
                    <StatusPill tone={oraclePillTone} label={oracleRegimeLabel} />
                  ) : null}
                </div>
                <p className="mt-2 font-mono text-xl font-bold tabular-nums text-content-primary">
                  {isOracleWeekendClosed
                    ? 'FX Closed'
                    : oracle?.summary24h.admissionRateBps != null
                      ? formatBpsRate(oracle.summary24h.admissionRateBps)
                      : '—'}
                </p>
                <p className="mt-0.5 font-mono text-xs text-content-tertiary">
                  {isOracleWeekendClosed
                    ? oracle?.summary24h.staleMarketClosedPolls != null &&
                      oracle.summary24h.staleMarketClosedPolls > 0
                      ? `${oracle.summary24h.staleMarketClosedPolls.toLocaleString('en-US')} market-closed polls · mark cached`
                      : 'Weekend FX freeze · last mark cached'
                    : (
                      <>
                        24h admission rate
                        {oracle?.summary24h.admittedUpdates != null
                          ? ` · ${oracle.summary24h.admittedUpdates.toLocaleString('en-US')} ok`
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
                  <span className="text-content-tertiary">6-currency Pyth FX basket</span>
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
                    LP Settlement →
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
                    ? `Epoch #${overview.liquidity.latestEpoch.toLocaleString('en-US')}`
                    : '—'}
                </p>
                <p className="mt-0.5 font-mono text-xs text-content-tertiary">
                  {overview?.liquidity.confirmedSettlements24h != null
                    ? `${overview.liquidity.confirmedSettlements24h.toLocaleString('en-US')} settled (24h)`
                    : 'Hourly epoch settlement'}
                </p>
              </div>
              <p className="mt-3 font-mono text-xs text-content-secondary">
                {solvency?.solvency.freeLiquidityShareBps != null
                  ? `Free liquidity ${formatBpsRate(solvency.solvency.freeLiquidityShareBps, 1)}`
                  : 'Senior & Junior epoch queue'}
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
                    Contracts →
                  </Link>
                  {overview ? (
                    <StatusPill tone="info" label="Pinned" />
                  ) : null}
                </div>
                <p className="mt-2 font-mono text-xl font-bold tabular-nums text-content-primary">
                  {overview?.protocol.pinnedContracts != null
                    ? `${String(overview.protocol.pinnedContracts)} pinned`
                    : '—'}
                </p>
                <p className="mt-0.5 font-mono text-xs text-content-tertiary">
                  {overview?.protocol.releaseVersion
                    ? `Release ${overview.protocol.releaseVersion}`
                    : 'Bytecode & risk parameters'}
                </p>
              </div>
              <div className="mt-3 flex items-center gap-3 font-mono text-xs font-semibold">
                <Link to="/keepers" className="text-brand-peach hover:underline">
                  Keepers →
                </Link>
                <Link to="/protocol" className="text-content-secondary hover:text-content-primary hover:underline">
                  Audit registry →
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
                    Sponsored AA →
                  </Link>
                  {overview?.sponsored.configured ? (
                    <StatusPill
                      tone={overview.sponsored.enabled ? 'info' : 'stale'}
                      label={overview.sponsored.enabled ? 'Issuing' : 'Paused'}
                    />
                  ) : null}
                </div>
                <p className="mt-2 font-mono text-xl font-bold tabular-nums text-content-primary">
                  {overview?.sponsored.configured
                    ? `${overview.sponsored.ops24h.toLocaleString('en-US')} ops`
                    : '—'}
                </p>
                <p className="mt-0.5 font-mono text-xs text-content-tertiary">
                  {overview?.sponsored.configured
                    ? overview.sponsored.successRate24hBps != null
                      ? `24h UserOps · ${formatBpsRate(overview.sponsored.successRate24hBps)} success`
                      : '24h sponsored UserOps'
                    : 'ERC-4337 Paymaster'}
                </p>
              </div>
              <p className="mt-3 font-mono text-xs text-content-secondary">
                {overview?.sponsored.stack ? `${overview.sponsored.stack} AA stack` : 'Gasless execution runway'}
              </p>
            </div>
          </div>
        </Panel>
      </section>

      {/* Band 4: Live Activity Split — Latest Executed Trades (7) + Live Divisions Leaders (5) */}
      <section aria-label="Live protocol activity and leaders" className="grid grid-cols-1 gap-4 sm:gap-6 xl:grid-cols-12">
        {/* Left (7 cols): Latest Executed Trades */}
        <div className="flex min-w-0 flex-col gap-3 xl:col-span-7">
          <div className="flex flex-wrap items-baseline justify-between gap-3">
            <div>
              <h2 className="text-xl font-semibold text-content-primary">Latest executed trades</h2>
              <p className="mt-0.5 text-xs text-content-tertiary">
                Most recent canonical PLXY-PERP fills and liquidations
              </p>
            </div>
            <Link
              to="/execution"
              className="text-sm font-semibold text-brand-peach hover:underline hover:underline-offset-4"
            >
              Full tape →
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
                  <caption className="sr-only">Latest executed PLXY-PERP trades</caption>
                  <thead className="border-b border-brand-border/25 bg-app-bg/40 text-xs font-medium text-content-secondary">
                    <tr>
                      <th scope="col" className="whitespace-nowrap px-2.5 py-3">Age</th>
                      <th scope="col" className="whitespace-nowrap px-2.5 py-3">Tx</th>
                      <th scope="col" className="whitespace-nowrap px-2.5 py-3">Action</th>
                      <th scope="col" className="whitespace-nowrap px-2.5 py-3">Account</th>
                      <th scope="col" className="whitespace-nowrap px-2.5 py-3 text-right">Amount</th>
                      <th scope="col" className="whitespace-nowrap px-2.5 py-3 text-right">PnL</th>
                    </tr>
                  </thead>
                  <tbody className="xl:[&_tr]:h-16">
                    {recentTrades.map((row) => {
                      const txState: TransactionRouteState = {
                        trade: row,
                        chainId,
                        releaseVersion,
                        from: '/',
                        fromLabel: 'Back to Overview',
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
                          <td data-field="tx" className="whitespace-nowrap px-2.5 py-3">
                            <TxHashLink txHash={row.txHash} eventId={row.id} state={txState} />
                          </td>
                          <td data-field="action" className="whitespace-nowrap px-2.5 py-3">
                            <div className="inline-flex flex-wrap items-center gap-1.5">
                              <StatusPill tone={tradeTypeTone(row.activityType)} label={row.activityType} />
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
                                  {row.side}
                                </span>
                              ) : null}
                            </div>
                          </td>
                          <td data-field="wallet" className="whitespace-nowrap px-2.5 py-3">
                            <TraderIdentity address={row.account} avatarSize="compact" />
                          </td>
                          <td data-field="amount" className="whitespace-nowrap px-2.5 py-3 text-right font-mono tabular-nums text-content-primary">
                            {(() => {
                              const notional = resolveTradeNotionalAssets(row)
                              return notional != null ? formatCompactAssets(notional) : '—'
                            })()}
                          </td>
                          <td data-field="pnl" className="whitespace-nowrap px-2.5 py-3 text-right font-mono tabular-nums">
                            {row.pnlAssets != null ? <Pnl value={row.pnlAssets} /> : '—'}
                          </td>
                        </tr>
                      )
                    })}
                  </tbody>
                </table>
              </div>
            ) : (
              <EmptyState
                title={tradesQuery.isError ? 'Trade tape unavailable' : 'No executed fills yet'}
                message={
                  tradesQuery.isError
                    ? 'Could not load recent protocol fills. Check the Execution page for details.'
                    : 'Executed PLXY-PERP trades will stream here as soon as orders settle.'
                }
              />
            )}
          </Panel>
        </div>

        {/* Right (5 cols): Live Divisions Leaders */}
        <div className="flex min-w-0 flex-col gap-3 xl:col-span-5">
          <div className="flex flex-wrap items-baseline justify-between gap-3">
            <div>
              <h2 className="text-xl font-semibold text-content-primary">Live Divisions leaders</h2>
              <p className="mt-0.5 text-xs text-content-tertiary">
                Top 5 provisional weekly return on adjusted equity
              </p>
            </div>
            <Link
              to="/divisions"
              className="text-sm font-semibold text-brand-peach hover:underline hover:underline-offset-4"
            >
              Full leaderboard →
            </Link>
          </div>
          <Panel className={topStandings.length ? 'flex-1' : 'grid flex-1 items-center'}>
            {topStandings.length > 0 ? (
              <div className="overflow-x-auto">
                <table className="overview-activity overview-leaders w-full sm:min-w-sm text-left text-xs">
                  <caption className="sr-only">Top live weekly Divisions traders</caption>
                  <thead className="border-b border-brand-border/25 bg-app-bg/40 text-xs font-medium text-content-secondary">
                    <tr>
                      <th scope="col" className="px-3 py-3">#</th>
                      <th scope="col" className="px-3 py-3">Trader</th>
                      <th scope="col" className="px-3 py-3">Badge</th>
                      <th scope="col" className="px-3 py-3 text-right">Return</th>
                      <th scope="col" className="px-3 py-3 text-right">Days</th>
                    </tr>
                  </thead>
                  <tbody className="xl:[&_tr]:h-16">
                    {topStandings.map((row) => (
                      <tr
                        key={row.address}
                        className="border-b border-brand-border/15 transition-colors last:border-0 hover:bg-app-bg/35"
                      >
                        <td data-field="rank" className="whitespace-nowrap px-3 py-3 font-mono text-content-secondary">
                          #{row.rank ?? '—'}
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
                        <td data-field="days" className="whitespace-nowrap px-3 py-3 text-right font-mono tabular-nums text-content-secondary">
                          {row.activeDays}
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
                    ? 'Divisions moved to Arbitrum One'
                    : liveQuery.isError
                      ? 'Live rankings unavailable'
                      : 'Awaiting live rankings'
                }
                message={
                  liveQuery.data?.status === 'discontinued'
                    ? 'Sepolia Divisions ended after Dec 6. Active weekly rankings now run on Arbitrum One (insights.plether.com/divisions).'
                    : liveQuery.isError
                      ? 'Could not reach the live Divisions feed. Check back shortly.'
                      : 'Current-week rankings will appear here as soon as the snapshot worker publishes them.'
                }
              />
            )}
          </Panel>
        </div>
      </section>
    </div>
  )
}
