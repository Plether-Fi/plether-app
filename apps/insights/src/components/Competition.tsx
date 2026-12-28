import type { ReactNode } from 'react'
import { Link } from 'react-router-dom'
import { DEFAULT_COMPETITION_SLUG, useInsightsStatus, type Competition, type Standing } from '../api'
import { useUtcNow } from '../hooks/useUtcNow'
import { ARBITRUM_ONE_CHAIN_ID } from '../utils/chain'
import { formatCompactAssets, formatCountdown, formatRoi, formatAssets, formatUtc } from '../utils/format'
import { EligibilityBadge, EmptyState, Panel, Pnl, WalletIdentity } from './ui'

export function SeptemberArchiveFallback({ address, children }: { address?: string; children: ReactNode }) {
  const status = useInsightsStatus()
  if (status.data?.chainId !== ARBITRUM_ONE_CHAIN_ID) return children

  const path = address
    ? `/competitions/${DEFAULT_COMPETITION_SLUG}/wallets/${address}`
    : '/archive/september-2026'
  return (
    <Panel className="p-5 sm:p-8">
      <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">Arbitrum Sepolia</p>
      <h1 className="mt-2 text-3xl sm:text-4xl">September 2026 competition archive</h1>
      <p className="mt-3 max-w-2xl text-sm leading-6 text-content-secondary">
        The September competition ran on the testnet. Visit Sepolia Insights for the standings, trader activity and prize eligibility.
      </p>
      <div className="mt-5 flex flex-wrap gap-3 text-sm font-semibold max-xs:[&_a]:w-full max-xs:[&_a]:justify-center">
        <a href={`https://insights.sepolia.plether.com${path}`} className="inline-flex items-center border primary-action px-4 py-2">
          {address ? 'View trader on Sepolia ↗' : 'View Sepolia leaderboard ↗'}
        </a>
        <Link to="/archive/september-2026/methodology" className="inline-flex items-center border border-brand-border/40 px-4 py-2 hover:border-brand-peach max-lg:min-h-touch">
          Archived competition rules
        </Link>
      </div>
    </Panel>
  )
}

function labelMockAssets(value: string): string {
  return value.replace(/ USDG$/, ' mock USDC')
}

function formatMockAssets(value: string): string {
  return labelMockAssets(formatAssets(value))
}

function formatCompactMockAssets(value: string | null | undefined): string {
  return labelMockAssets(formatCompactAssets(value))
}

function statusLabel(status: Competition['status']): string {
  const labels: Record<Competition['status'], string> = {
    scheduled: 'Starts soon',
    live: 'Live competition',
    ended: 'Trading closed',
    review: 'Under review',
    final: 'Results final',
  }
  return labels[status]
}

export function CompetitionHero({ competition, archived = false }: { competition: Competition; archived?: boolean }) {
  const now = useUtcNow()
  const target = competition.status === 'scheduled' ? competition.startsAt : competition.tradingCutoffAt
  const countdown = formatCountdown(target, now)
  const showCountdown = competition.status === 'scheduled' || competition.status === 'live'
  // Registration mutations are authorized against the backend/database clock.
  // A visitor's device clock must not hide an otherwise open server window.
  const registrationOpen = competition.registration?.status === 'open'
  const registrationStatus = competition.registration
    ? competition.registration.status === 'upcoming'
      ? `Registration opens ${formatUtc(competition.registration.opensAt)}`
      : competition.registration.status === 'closed'
        ? `Registration closed ${formatUtc(competition.registration.closesAt)}`
        : `Registration closes ${formatUtc(competition.registration.closesAt)}`
    : 'View application details and eligibility'

  return (
    <div className="relative overflow-hidden border border-brand-border/25 bg-surface-panel px-5 py-7 sm:px-8 sm:py-9">
      <div className="absolute -right-20 -top-28 h-72 w-72 rounded-full bg-brand-detail/10 blur-3xl" aria-hidden="true" />
      <div className="relative grid gap-8 lg:grid-cols-[1fr_auto] lg:items-end">
        <div>
          <div className="mb-4 flex flex-wrap items-center gap-3">
            <span className={`inline-flex items-center gap-2 rounded-full border px-3 py-1 text-xs font-semibold uppercase tracking-wider ${competition.status === 'live' ? 'border-positive/40 bg-positive/10 text-positive' : 'border-brand-yellow/40 bg-brand-yellow/10 text-brand-yellow'}`}>
              <span className={`h-1.5 w-1.5 rounded-full ${competition.status === 'live' ? 'animate-pulse bg-positive' : 'bg-brand-yellow'}`} />
              {statusLabel(competition.status)}
            </span>
            <span className="text-xs uppercase tracking-kicker text-content-tertiary">Arbitrum Sepolia</span>
          </div>
          <h1 className="max-w-3xl text-3xl font-semibold leading-tight sm:text-4xl lg:text-5xl">{competition.name}</h1>
          <p className="mt-4 max-w-2xl text-sm leading-6 text-content-secondary sm:text-base">
            Follow every registered trader’s performance, activity, and prize eligibility from finalized onchain data.
          </p>
          {archived ? null : <div className="mt-5 flex flex-wrap items-center gap-3">
            <Link
              to={`/competitions/${encodeURIComponent(competition.slug)}/register`}
              className={`border px-5 py-2.5 text-sm font-semibold ${registrationOpen ? 'primary-action' : 'selected-control'}`}
            >
              {registrationOpen ? 'Enter competition' : 'Competition application'}
            </Link>
            <span className="text-xs text-content-tertiary">{registrationStatus}</span>
          </div>}
        </div>
        <div className="min-w-0 border-l-2 border-brand-detail pl-4 lg:min-w-64 lg:text-right">
          <p className="text-xs font-semibold uppercase tracking-kicker text-content-tertiary">
            {showCountdown ? (competition.status === 'live' ? 'Trading closes in' : 'Trading starts in') : 'Trading closed'}
          </p>
          <p className="mt-1 font-mono text-base font-semibold tabular-nums text-brand-peach xs:text-xl sm:text-2xl">
            {showCountdown ? countdown : formatUtc(competition.tradingCutoffAt)}
          </p>
          {showCountdown ? <p className="mt-2 text-xs text-content-tertiary">Cutoff {formatUtc(competition.tradingCutoffAt)}</p> : null}
        </div>
      </div>
    </div>
  )
}

function prizePool(prizes: Competition['prizes']): string {
  try {
    return formatAssets(prizes.reduce((total, prize) => total + BigInt(prize.amount), 0n).toString()).replace(/ USDG$/, ' USDC')
  } catch {
    return '2,000.00 USDC'
  }
}

export function CompetitionStats({ competition }: { competition: Competition }) {
  const stats = [
    { label: 'Starting balance', value: formatMockAssets(competition.startingBalance) },
    { label: 'Minimum activity', value: `${String(competition.minActiveDays)} active days` },
    { label: 'Registered traders', value: competition.participantCount?.toLocaleString() ?? '—' },
  ]

  return (
    <div className="grid border-x border-b border-brand-border/25 sm:grid-cols-3">
      {stats.map((stat, index) => (
        <div key={stat.label} className={`bg-app-bg/40 px-5 py-4 sm:px-8 ${index > 0 ? 'border-t border-brand-border/15 sm:border-l sm:border-t-0' : ''}`}>
          <div className="text-xs font-semibold uppercase tracking-kicker text-content-tertiary">{stat.label}</div>
          <div className="mt-1 text-sm font-semibold tabular-nums text-content-primary sm:text-base">{stat.value}</div>
        </div>
      ))}
    </div>
  )
}

function Rank({ value, prizePlace }: { value: number | null; prizePlace: number | null }) {
  return (
    <div className="flex min-w-9 flex-col items-center gap-1 font-mono text-xs font-semibold">
      <span className="text-content-secondary" title="Overall net P&L rank">#{value ?? '—'}</span>
      {prizePlace !== null ? <span className="bg-brand-peach px-1.5 py-0.5 text-on-accent" title={`Prize place ${String(prizePlace)}`}>P{prizePlace}</span> : null}
    </div>
  )
}

function PrizeAward({ standing }: { standing: Standing }) {
  if (standing.prizePlace === null || standing.prizeAmountAssets === null) return null
  const places = standing.prizePlaces.length > 0 ? standing.prizePlaces : [standing.prizePlace]
  const placeLabel = places.length > 1 ? `Places ${places.join('–')} tie` : `Place #${String(places[0])}`
  return <div className="mt-1 text-xs font-semibold uppercase tracking-wide text-chart-gold">{placeLabel} · {formatAssets(standing.prizeAmountAssets).replace(/ USDG$/, ' USDC')}</div>
}

function DesktopTable({ standings, competitionSlug, competitionStatus }: { standings: Standing[]; competitionSlug: string; competitionStatus: Competition['status'] }) {
  return (
    <div className="hidden overflow-x-auto lg:block">
      <table className="w-full min-w-4xl border-collapse text-left max-xl:[&_:is(td,th)]:px-2">
        <thead>
          <tr className="border-b border-brand-border/20 text-xs font-semibold uppercase tracking-kicker text-content-tertiary">
            <th className="px-5 py-3 xl:w-20">Rank</th>
            <th className="px-3 py-3">Trader</th>
            <th className="px-3 py-3 text-right">Net P&amp;L</th>
            <th className="px-3 py-3 text-right">Net return</th>
            <th className="px-3 py-3 text-right">Volume</th>
            <th className="px-3 py-3 text-right">Trades</th>
            <th className="px-3 py-3 text-right">Active days</th>
            <th className="px-5 py-3 text-right">Entry status</th>
          </tr>
        </thead>
        <tbody className="divide-y divide-brand-border/15">
          {standings.map((standing) => (
            <tr key={standing.address} className={`transition-colors hover:bg-brand-peach/5 ${standing.prizePlace !== null ? 'bg-chart-gold/5' : ''}`}>
              <td className="px-5 py-4"><Rank value={standing.rank} prizePlace={standing.prizePlace} /></td>
              <td className="px-3 py-4"><WalletIdentity address={standing.address} displayName={standing.displayName} competitionSlug={competitionSlug} /><PrizeAward standing={standing} /></td>
              <td className="whitespace-nowrap px-3 py-4 text-right font-mono text-sm font-semibold"><Pnl value={standing.pnl} assetKind="mock" /></td>
              <td className={`px-3 py-4 text-right font-mono text-sm tabular-nums ${standing.roiBps == null || standing.roiBps === 0 ? 'text-content-primary' : standing.roiBps > 0 ? 'text-positive' : 'text-negative'}`}>{formatRoi(standing.roiBps)}</td>
              <td className="whitespace-nowrap px-3 py-4 text-right font-mono text-sm tabular-nums text-content-secondary">{standing.pnl === null ? '—' : formatCompactMockAssets(standing.volume)}</td>
              <td className="px-3 py-4 text-right text-sm tabular-nums">{standing.pnl === null ? '—' : standing.trades}</td>
              <td className="px-3 py-4 text-right text-sm tabular-nums">{standing.pnl === null ? '—' : standing.activeDays}<span className="text-content-tertiary"> / 5</span></td>
              <td className="px-5 py-4 text-right max-xl:[&>span]:max-w-28 max-xl:[&>span]:whitespace-normal max-xl:[&>span]:text-center"><EligibilityBadge standing={standing} competitionStatus={competitionStatus} competitionSlug={competitionSlug} /></td>
            </tr>
          ))}
        </tbody>
      </table>
    </div>
  )
}

function MobileList({ standings, competitionSlug, competitionStatus }: { standings: Standing[]; competitionSlug: string; competitionStatus: Competition['status'] }) {
  return (
    <div className="divide-y divide-brand-border/15 lg:hidden">
      {standings.map((standing) => (
        <div key={standing.address} className={`px-4 py-4 transition-colors hover:bg-brand-peach/5 ${standing.prizePlace !== null ? 'bg-chart-gold/5' : ''}`}>
          <div className="grid gap-3 xs:grid-cols-[minmax(0,1fr)_auto]">
            <div className="flex min-w-0 items-start gap-3">
              <Rank value={standing.rank} prizePlace={standing.prizePlace} />
              <div className="min-w-0">
                <WalletIdentity address={standing.address} displayName={standing.displayName} competitionSlug={competitionSlug} />
                <PrizeAward standing={standing} />
              </div>
            </div>
            <div className="flex flex-wrap items-baseline justify-between gap-x-2 gap-y-1 xs:flex-col xs:items-end xs:justify-start">
              <span className="text-xs font-semibold uppercase tracking-label text-content-tertiary">Net P&amp;L</span>
              <Pnl value={standing.pnl} assetKind="mock" className="font-mono text-sm font-semibold" />
            </div>
          </div>
          <div className="mt-3 flex flex-wrap items-center justify-between gap-2 text-xs text-content-tertiary">
            <span>{standing.pnl === null ? 'Updating trading data…' : <>{standing.activeDays} active {standing.activeDays === 1 ? 'day' : 'days'} · {standing.trades} {standing.trades === 1 ? 'trade' : 'trades'}</>}</span>
            <EligibilityBadge standing={standing} competitionStatus={competitionStatus} competitionSlug={competitionSlug} />
          </div>
        </div>
      ))}
    </div>
  )
}

export function Leaderboard({ standings, search, competitionSlug, competitionStatus }: { standings: Standing[]; search: string; competitionSlug: string; competitionStatus: Competition['status'] }) {
  if (standings.length === 0) {
    return <EmptyState title={search ? 'No matching traders' : 'No standings yet'} message={search ? 'Try a different alias or full wallet address.' : 'Standings will appear after the first finalized trades are indexed.'} />
  }
  return <>
    {standings.some((standing) => standing.pnl === null) ? (
      <p role="status" className="border-b border-brand-border/20 px-4 py-3 text-sm text-content-secondary">Trading data is updating for some traders. Their scores will appear automatically when ready.</p>
    ) : null}
    <DesktopTable standings={standings} competitionSlug={competitionSlug} competitionStatus={competitionStatus} />
    <MobileList standings={standings} competitionSlug={competitionSlug} competitionStatus={competitionStatus} />
  </>
}

export function LeaderboardTitle({ count, competitionSlug }: { count: number; competitionSlug: string }) {
  const rankingScope = competitionSlug === 'testnet-trading-2026'
    ? 'zero-trade accounts are unranked'
    : 'all registered accounts remain in the raw P&L ranking'
  return (
    <div>
      <h2 className="text-xl font-semibold sm:text-2xl">Leaderboard</h2>
      <p className="mt-1 text-sm text-content-secondary">Overall rank by net account return after trading costs · {rankingScope} · prize places exclude ineligible traders · {count} {count === 1 ? 'trader' : 'traders'} shown</p>
    </div>
  )
}

export function RulesSummary({ competition }: { competition: Competition }) {
  return (
    <section aria-labelledby="prizes-title" className="space-y-3">
      <div className="flex items-end justify-between gap-4">
        <div>
          <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">Competition rewards</p>
          <h2 id="prizes-title" className="mt-1 text-xl font-semibold sm:text-2xl">Two ways to win</h2>
        </div>
        <p className="hidden text-xs uppercase tracking-kicker text-content-tertiary sm:block">Prizes stack</p>
      </div>

      <Panel className="relative overflow-hidden">
        <div className="absolute inset-y-0 left-0 w-1 bg-brand-detail" aria-hidden="true" />
        <div className="p-5 sm:p-7 lg:p-8">
          <div className="flex flex-wrap items-center gap-3">
            <span className="font-mono text-xs font-semibold text-brand-detail">01</span>
            <p className="text-xs font-semibold uppercase tracking-kicker text-content-tertiary">Performance prize</p>
            <span className="border border-brand-peach/35 bg-brand-peach/10 px-2.5 py-1 text-2xs font-semibold uppercase tracking-wider text-brand-peach">Fixed prize pool</span>
          </div>
          <h3 className="mt-5 text-2xl font-semibold leading-tight sm:text-3xl">Finish in the top {competition.prizes.length}</h3>
          <p className="mt-3 max-w-4xl text-sm leading-6 text-content-secondary sm:text-base">
            Rank among the top eligible traders after trading costs and activity checks to earn a fixed USDC prize.
          </p>
          <div className="mt-5 border-t border-brand-border/25 pt-5 sm:flex sm:items-end sm:justify-between sm:gap-8">
            <div className="shrink-0">
              <p className="text-2xs font-semibold uppercase tracking-kicker text-content-tertiary">Total prize pool</p>
              <p className="mt-1 text-2xl font-semibold tabular-nums text-brand-peach">{prizePool(competition.prizes)}</p>
            </div>
            <ol aria-label="Prize breakdown" className="mt-4 flex flex-wrap gap-2 sm:mt-0 sm:justify-end">
              {competition.prizes.map((prize) => (
                <li key={prize.place} className="flex items-center gap-2 border border-brand-detail/20 bg-brand-detail/5 px-3 py-2">
                  <span className="font-mono text-2xs font-semibold text-brand-detail">#{String(prize.place).padStart(2, '0')}</span>
                  <span className="text-sm font-semibold tabular-nums text-content-primary">{formatAssets(prize.amount).replace(/ USDG$/, '')}</span>
                </li>
              ))}
            </ol>
          </div>
        </div>
      </Panel>

      <Panel className="relative overflow-hidden border-chart-gold/35">
        <div className="absolute inset-y-0 left-0 w-1 bg-chart-gold" aria-hidden="true" />
        <div className="p-5 sm:p-7 lg:p-8">
          <div className="flex flex-wrap items-center gap-3">
            <span className="font-mono text-xs font-semibold text-chart-gold">02</span>
            <p className="text-xs font-semibold uppercase tracking-kicker text-content-tertiary">Profitability prize</p>
            <span className="border border-chart-gold/35 bg-chart-gold/10 px-2.5 py-1 text-2xs font-semibold uppercase tracking-wider text-chart-gold">Shared reward</span>
          </div>
          <h3 className="mt-5 text-2xl font-semibold leading-tight sm:text-3xl">Be profitable over five days of trading</h3>
          <p className="mt-3 max-w-4xl text-sm leading-6 text-content-secondary sm:text-base">
            Finish in the <strong className="text-content-primary">Top 1,000 P&amp;Ls</strong> with at least <strong className="text-content-primary">1 USDC in profit after fees</strong>, and you&rsquo;ll receive an equal share of <strong className="text-chart-gold">50% of all protocol fees</strong> Plether generates during its first 90 days on mainnet. Your final share depends on mainnet trading volume and the number of qualifying traders.
          </p>
          <div className="mt-5 border-t border-brand-border/25 pt-5 sm:flex sm:items-end sm:justify-between sm:gap-8">
            <div className="shrink-0">
              <p className="text-2xs font-semibold uppercase tracking-kicker text-content-tertiary">Protocol fees shared</p>
              <p className="mt-1 text-2xl font-semibold text-chart-gold">50%</p>
            </div>
            <dl className="mt-4 flex flex-wrap gap-2 sm:mt-0 sm:justify-end">
              <div className="flex items-center gap-3 border border-chart-gold/20 bg-chart-gold/5 px-3 py-2">
                <dt className="text-2xs font-semibold uppercase tracking-kicker text-content-tertiary">Mainnet period</dt>
                <dd className="text-sm font-semibold text-content-primary">90 days</dd>
              </div>
              <div className="flex items-center gap-3 border border-chart-gold/20 bg-chart-gold/5 px-3 py-2">
                <dt className="text-2xs font-semibold uppercase tracking-kicker text-content-tertiary">Split</dt>
                <dd className="text-sm font-semibold text-content-primary">Equal share</dd>
              </div>
            </dl>
          </div>
        </div>
      </Panel>

      <div className="border border-brand-border/20 bg-app-bg/30 px-5 py-4 sm:flex sm:items-center sm:gap-6">
        <p className="shrink-0 text-xs font-semibold uppercase tracking-kicker text-content-tertiary">Fair play</p>
        <p className="mt-2 text-sm leading-6 text-content-secondary sm:mt-0">One wallet per trader. Wash trading, mirrored wallets, and sybil accounts are ineligible.</p>
      </div>
    </section>
  )
}
