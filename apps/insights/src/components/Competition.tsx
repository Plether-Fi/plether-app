import type { ReactNode } from 'react'
import { Link } from 'react-router-dom'
import { MOCK_USDC } from '../competitionRules'
import { DEFAULT_COMPETITION_SLUG, useInsightsStatus, type Competition, type Standing } from '../api'
import { useUtcNow } from '../hooks/useUtcNow'
import { ARBITRUM_ONE_CHAIN_ID, ARBITRUM_SEPOLIA_CHAIN_ID, resolvePerpsChain } from '../utils/chain'
import { useMessages } from '../i18n/archive'
import { EligibilityBadge } from './CompetitionStatus'
import { EmptyState, Panel, Pnl, WalletIdentity } from './ui'

const sepolia = resolvePerpsChain(ARBITRUM_SEPOLIA_CHAIN_ID).name

export function SeptemberArchiveFallback({ address, children }: { address?: string; children: ReactNode }) {
  const { t } = useMessages()
  const status = useInsightsStatus()
  if (status.data?.chainId !== ARBITRUM_ONE_CHAIN_ID) return children

  const path = address ? `/competitions/${DEFAULT_COMPETITION_SLUG}/wallets/${address}` : '/archive/september-2026'
  return (
    <Panel className="p-5 sm:p-8">
      <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">{sepolia}</p>
      <h1 className="mt-2 text-3xl sm:text-4xl">{t('archive.title')}</h1>
      <p className="mt-3 max-w-2xl text-sm leading-6 text-content-secondary">{t('archive.fallback')}</p>
      <div className="mt-5 flex flex-wrap gap-3 text-sm font-semibold max-xs:[&_a]:w-full max-xs:[&_a]:justify-center">
        <a
          href={`https://insights.sepolia.plether.com${path}`}
          className="inline-flex items-center border primary-action px-4 py-2"
        >
          {address ? t('archive.sepolia.trader') : t('archive.sepolia.ranking')}
        </a>
        <Link
          to="/archive/september-2026/methodology"
          className="inline-flex items-center border border-brand-border/40 px-4 py-2 hover:border-brand-peach max-lg:min-h-touch"
        >
          {t('archive.rules')}
        </Link>
      </div>
    </Panel>
  )
}

export function CompetitionHero({ competition, archived = false }: { competition: Competition; archived?: boolean }) {
  const { t, fmt, locale } = useMessages()
  const now = useUtcNow()
  const target = competition.status === 'scheduled' ? competition.startsAt : competition.tradingCutoffAt
  const countdown = fmt.formatCountdown(target, now)
  const showCountdown = competition.status === 'scheduled' || competition.status === 'live'
  // Registration mutations are authorized against the backend/database clock.
  // A visitor's device clock must not hide an otherwise open server window.
  const registrationOpen = competition.registration?.status === 'open'
  const { registration } = competition
  const registrationStatus = registration
    ? t(`archive.registration.${registration.status}`, {
        time: fmt.formatUtc(registration.status === 'upcoming' ? registration.opensAt : registration.closesAt),
      })
    : t('archive.registration.details')

  return (
    <div className="relative overflow-hidden wrap-anywhere border border-brand-border/25 bg-surface-panel px-5 py-7 sm:px-8 sm:py-9">
      <div
        className="absolute -right-20 -top-28 h-72 w-72 rounded-full bg-brand-detail/10 blur-3xl"
        aria-hidden="true"
      />
      <div className="relative grid gap-8 lg:grid-cols-[1fr_auto] lg:items-end">
        <div>
          <div className="mb-4 flex flex-wrap items-center gap-3">
            <span
              className={`inline-flex items-center gap-2 rounded-full border px-3 py-1 text-xs font-semibold uppercase tracking-wider ${competition.status === 'live' ? 'border-positive/40 bg-positive/10 text-positive' : 'border-brand-yellow/40 bg-brand-yellow/10 text-brand-yellow'}`}
            >
              <span
                className={`h-1.5 w-1.5 rounded-full ${competition.status === 'live' ? 'animate-pulse bg-positive' : 'bg-brand-yellow'}`}
              />
              {t(`archive.status.${competition.status}`)}
            </span>
            <span className="text-xs uppercase tracking-kicker text-content-tertiary">{sepolia}</span>
          </div>
          <h1 className="max-w-3xl text-3xl font-semibold leading-tight sm:text-4xl lg:text-5xl">
            {locale !== 'en' && competition.slug === DEFAULT_COMPETITION_SLUG
              ? t('archive.competition')
              : competition.name}
          </h1>
          <p className="mt-4 max-w-2xl text-sm leading-6 text-content-secondary sm:text-base">{t('archive.intro')}</p>
          {archived ? null : (
            <div className="mt-5 flex flex-wrap items-center gap-3">
              <Link
                to={`/competitions/${encodeURIComponent(competition.slug)}/register`}
                className={`border px-5 py-2.5 text-sm font-semibold ${registrationOpen ? 'primary-action' : 'selected-control'}`}
              >
                {registrationOpen ? t('archive.registration.enter') : t('archive.registration.apply')}
              </Link>
              <span className="text-xs text-content-tertiary">{registrationStatus}</span>
            </div>
          )}
        </div>
        <div className="min-w-0 border-s-2 border-brand-detail ps-4 lg:min-w-64 lg:text-end">
          <p className="text-xs font-semibold uppercase tracking-kicker text-content-tertiary">
            {showCountdown
              ? competition.status === 'live'
                ? t('archive.closes')
                : t('archive.starts')
              : t('archive.status.ended')}
          </p>
          <p className="mt-1 font-mono text-base font-semibold tabular-nums text-brand-peach xs:text-xl sm:text-2xl">
            {showCountdown ? countdown : fmt.formatUtc(competition.tradingCutoffAt)}
          </p>
          {showCountdown ? (
            <p className="mt-2 text-xs text-content-tertiary">
              {t('archive.cutoff', { time: fmt.formatUtc(competition.tradingCutoffAt) })}
            </p>
          ) : null}
        </div>
      </div>
    </div>
  )
}

function prizePoolAssets(prizes: Competition['prizes']): string {
  try {
    return prizes.reduce((total, prize) => total + BigInt(prize.amount), 0n).toString()
  } catch {
    return '2000000000' // September pool of 2,000 USDC in six-decimal units.
  }
}

export function CompetitionStats({ competition }: { competition: Competition }) {
  const { t, fmt } = useMessages()
  const stats = [
    { id: 'archive.starting', value: fmt.formatAssets(competition.startingBalance, MOCK_USDC) },
    { id: 'archive.minimum', value: t('archive.days', { days: competition.minActiveDays }) },
    {
      id: 'archive.registered',
      value: competition.participantCount == null ? '—' : fmt.number(competition.participantCount),
    },
  ] as const

  return (
    <div className="grid border-x border-b border-brand-border/25 sm:grid-cols-3">
      {stats.map((stat, index) => (
        <div
          key={stat.id}
          className={`bg-app-bg/40 px-5 py-4 sm:px-8 ${index > 0 ? 'border-t border-brand-border/15 sm:border-s sm:border-t-0' : ''}`}
        >
          <div className="text-xs font-semibold uppercase tracking-kicker text-content-tertiary">{t(stat.id)}</div>
          <div className="mt-1 text-sm font-semibold tabular-nums text-content-primary sm:text-base">{stat.value}</div>
        </div>
      ))}
    </div>
  )
}

function Rank({ value, prizePlace }: { value: number | null; prizePlace: number | null }) {
  const { t, fmt } = useMessages()
  return (
    <div className="flex min-w-9 flex-col items-center gap-1 font-mono text-xs font-semibold">
      <span className="text-content-secondary" title={t('archive.rank.title')}>
        #{value == null ? '—' : fmt.number(value)}
      </span>
      {prizePlace !== null ? (
        <span
          className="bg-brand-peach px-1.5 py-0.5 text-on-accent"
          title={t('archive.rank.place', { place: prizePlace })}
        >
          {t('archive.rank.abbreviated', { place: prizePlace })}
        </span>
      ) : null}
    </div>
  )
}

function PrizeAward({ standing }: { standing: Standing }) {
  const { t, fmt } = useMessages()
  if (standing.prizePlace === null || standing.prizeAmountAssets === null) return null
  const places = standing.prizePlaces.length > 0 ? standing.prizePlaces : [standing.prizePlace]
  const placement =
    places.length > 1
      ? t('archive.rank.tied', { places: places.map((place) => fmt.number(place)).join('–') })
      : t('archive.rank.single', { place: places[0] })
  return (
    <div className="mt-1 text-xs font-semibold uppercase tracking-wide text-chart-gold">
      {t('archive.rank.award', { placement, amount: fmt.formatAssets(standing.prizeAmountAssets, 'USDC') })}
    </div>
  )
}

function DesktopTable({
  standings,
  competitionSlug,
  competitionStatus,
}: {
  standings: Standing[]
  competitionSlug: string
  competitionStatus: Competition['status']
}) {
  const { t, fmt } = useMessages()
  return (
    <div className="hidden overflow-x-auto lg:block">
      <table className="w-full min-w-4xl border-collapse [overflow-wrap:normal] text-start max-xl:[&_:is(td,th)]:px-2">
        <thead>
          <tr className="border-b border-brand-border/20 text-xs font-semibold uppercase tracking-kicker text-content-tertiary">
            <th scope="col" className="px-5 py-3 xl:w-20">
              {t('archive.rank')}
            </th>
            <th scope="col" className="px-3 py-3">
              {t('archive.trader')}
            </th>
            <th scope="col" className="px-3 py-3 text-end">
              {t('archive.pnl')}
            </th>
            <th scope="col" className="px-3 py-3 text-end">
              {t('archive.return')}
            </th>
            <th scope="col" className="px-3 py-3 text-end">
              {t('archive.volume')}
            </th>
            <th scope="col" className="px-3 py-3 text-end">
              {t('archive.trades')}
            </th>
            <th scope="col" className="px-3 py-3 text-end">
              {t('archive.active')}
            </th>
            <th scope="col" className="px-5 py-3 text-end">
              {t('archive.status')}
            </th>
          </tr>
        </thead>
        <tbody className="divide-y divide-brand-border/15">
          {standings.map((standing) => (
            <tr
              key={standing.address}
              className={`transition-colors hover:bg-brand-peach/5 ${standing.prizePlace !== null ? 'bg-chart-gold/5' : ''}`}
            >
              <td className="px-5 py-4">
                <Rank value={standing.rank} prizePlace={standing.prizePlace} />
              </td>
              <td className="px-3 py-4">
                <WalletIdentity
                  address={standing.address}
                  displayName={standing.displayName}
                  competitionSlug={competitionSlug}
                />
                <PrizeAward standing={standing} />
              </td>
              <td className="whitespace-nowrap px-3 py-4 text-end font-mono text-sm font-semibold">
                <Pnl value={standing.pnl} assetKind="mock" />
              </td>
              <td
                className={`px-3 py-4 text-end font-mono text-sm tabular-nums ${standing.roiBps == null || standing.roiBps === 0 ? 'text-content-primary' : standing.roiBps > 0 ? 'text-positive' : 'text-negative'}`}
              >
                {fmt.formatRoi(standing.roiBps)}
              </td>
              <td className="whitespace-nowrap px-3 py-4 text-end font-mono text-sm tabular-nums text-content-secondary">
                {standing.pnl === null ? '—' : fmt.formatCompactAssets(standing.volume, MOCK_USDC)}
              </td>
              <td className="px-3 py-4 text-end text-sm tabular-nums">
                {standing.pnl === null ? '—' : fmt.number(standing.trades)}
              </td>
              <td className="px-3 py-4 text-end text-sm tabular-nums">
                {standing.pnl === null ? '—' : fmt.number(standing.activeDays)}
                <span className="text-content-tertiary"> / {fmt.number(5)}</span>
              </td>
              <td className="px-5 py-4 text-end max-xl:[&>span]:max-w-28 max-xl:[&>span]:whitespace-normal max-xl:[&>span]:text-center">
                <EligibilityBadge
                  standing={standing}
                  competitionStatus={competitionStatus}
                  competitionSlug={competitionSlug}
                />
              </td>
            </tr>
          ))}
        </tbody>
      </table>
    </div>
  )
}

function MobileList({
  standings,
  competitionSlug,
  competitionStatus,
}: {
  standings: Standing[]
  competitionSlug: string
  competitionStatus: Competition['status']
}) {
  const { t } = useMessages()
  return (
    <div className="divide-y divide-brand-border/15 lg:hidden">
      {standings.map((standing) => (
        <div
          key={standing.address}
          className={`px-4 py-4 transition-colors hover:bg-brand-peach/5 ${standing.prizePlace !== null ? 'bg-chart-gold/5' : ''}`}
        >
          <div className="grid gap-3 xs:grid-cols-[minmax(0,1fr)_auto]">
            <div className="flex min-w-0 items-start gap-3">
              <Rank value={standing.rank} prizePlace={standing.prizePlace} />
              <div className="min-w-0">
                <WalletIdentity
                  address={standing.address}
                  displayName={standing.displayName}
                  competitionSlug={competitionSlug}
                />
                <PrizeAward standing={standing} />
              </div>
            </div>
            <div className="flex flex-wrap items-baseline justify-between gap-x-2 gap-y-1 xs:flex-col xs:items-end xs:justify-start">
              <span className="text-xs font-semibold uppercase tracking-label text-content-tertiary">
                {t('archive.pnl')}
              </span>
              <Pnl value={standing.pnl} assetKind="mock" className="font-mono text-sm font-semibold" />
            </div>
          </div>
          <div className="mt-3 flex flex-wrap items-center justify-between gap-2 text-xs text-content-tertiary">
            <span>
              {standing.pnl === null
                ? t('archive.updating')
                : t('archive.activity', { days: standing.activeDays, trades: standing.trades })}
            </span>
            <EligibilityBadge
              standing={standing}
              competitionStatus={competitionStatus}
              competitionSlug={competitionSlug}
            />
          </div>
        </div>
      ))}
    </div>
  )
}

export function Leaderboard({
  standings,
  search,
  competitionSlug,
  competitionStatus,
}: {
  standings: Standing[]
  search: string
  competitionSlug: string
  competitionStatus: Competition['status']
}) {
  const { t } = useMessages()
  if (standings.length === 0) {
    return (
      <EmptyState
        title={search ? t('archive.empty.noMatches') : t('archive.empty.title')}
        message={search ? t('archive.empty.hint') : t('archive.empty.intro')}
      />
    )
  }
  return (
    <>
      {standings.some((standing) => standing.pnl === null) ? (
        <p role="status" className="border-b border-brand-border/20 px-4 py-3 text-sm text-content-secondary">
          {t('archive.pending')}
        </p>
      ) : null}
      <DesktopTable standings={standings} competitionSlug={competitionSlug} competitionStatus={competitionStatus} />
      <MobileList standings={standings} competitionSlug={competitionSlug} competitionStatus={competitionStatus} />
    </>
  )
}

export function LeaderboardTitle({ count, competitionSlug }: { count: number; competitionSlug: string }) {
  const { t } = useMessages()
  const rankingScope = competitionSlug === 'testnet-trading-2026' ? t('archive.scope.inactive') : t('archive.scope.all')
  return (
    <div>
      <h2 className="text-xl font-semibold sm:text-2xl">{t('archive.leaderboard')}</h2>
      <p className="mt-1 text-sm text-content-secondary">
        {t('archive.scope.explain', { scope: rankingScope, count })}
      </p>
    </div>
  )
}

export function RulesSummary({ competition }: { competition: Competition }) {
  const { t, rich, fmt } = useMessages()
  const feeShare = fmt.percent(50, 0)
  return (
    <section aria-labelledby="prizes-title" className="space-y-3">
      <div className="flex items-end justify-between gap-4">
        <div>
          <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">{t('archive.rewards')}</p>
          <h2 id="prizes-title" className="mt-1 text-xl font-semibold sm:text-2xl">
            {t('archive.win')}
          </h2>
        </div>
        <p className="hidden text-xs uppercase tracking-kicker text-content-tertiary sm:block">{t('archive.stack')}</p>
      </div>

      <Panel className="relative overflow-hidden">
        <div className="absolute inset-y-0 start-0 w-1 bg-brand-detail" aria-hidden="true" />
        <div className="p-5 sm:p-7 lg:p-8">
          <div className="flex flex-wrap items-center gap-3">
            <span className="font-mono text-xs font-semibold text-brand-detail">
              {fmt.number(1, { minimumIntegerDigits: 2 })}
            </span>
            <p className="text-xs font-semibold uppercase tracking-kicker text-content-tertiary">
              {t('archive.performance')}
            </p>
            <span className="border border-brand-peach/35 bg-brand-peach/10 px-2.5 py-1 text-2xs font-semibold uppercase tracking-wider text-brand-peach">
              {t('archive.pool')}
            </span>
          </div>
          <h3 className="mt-5 text-2xl font-semibold leading-tight sm:text-3xl">
            {t('archive.finish', { places: competition.prizes.length })}
          </h3>
          <p className="mt-3 max-w-4xl text-sm leading-6 text-content-secondary sm:text-base">
            {t('archive.performance.explain')}
          </p>
          <div className="mt-5 border-t border-brand-border/25 pt-5 sm:flex sm:items-end sm:justify-between sm:gap-8">
            <div className="shrink-0">
              <p className="text-2xs font-semibold uppercase tracking-kicker text-content-tertiary">
                {t('archive.prize.total')}
              </p>
              <p className="mt-1 text-2xl font-semibold tabular-nums text-brand-peach">
                {fmt.formatAssets(prizePoolAssets(competition.prizes), 'USDC')}
              </p>
            </div>
            <ol aria-label={t('archive.prize.breakdown')} className="mt-4 flex flex-wrap gap-2 sm:mt-0 sm:justify-end">
              {competition.prizes.map((prize) => (
                <li
                  key={prize.place}
                  className="flex items-center gap-2 border border-brand-detail/20 bg-brand-detail/5 px-3 py-2"
                >
                  <span className="font-mono text-2xs font-semibold text-brand-detail">
                    #{fmt.number(prize.place, { minimumIntegerDigits: 2 })}
                  </span>
                  <span className="text-sm font-semibold tabular-nums text-content-primary">
                    {fmt.formatAssets(prize.amount, '')}
                  </span>
                </li>
              ))}
            </ol>
          </div>
        </div>
      </Panel>

      <Panel className="relative overflow-hidden border-chart-gold/35">
        <div className="absolute inset-y-0 start-0 w-1 bg-chart-gold" aria-hidden="true" />
        <div className="p-5 sm:p-7 lg:p-8">
          <div className="flex flex-wrap items-center gap-3">
            <span className="font-mono text-xs font-semibold text-chart-gold">
              {fmt.number(2, { minimumIntegerDigits: 2 })}
            </span>
            <p className="text-xs font-semibold uppercase tracking-kicker text-content-tertiary">
              {t('archive.profitability')}
            </p>
            <span className="border border-chart-gold/35 bg-chart-gold/10 px-2.5 py-1 text-2xs font-semibold uppercase tracking-wider text-chart-gold">
              {t('archive.shared')}
            </span>
          </div>
          <h3 className="mt-5 text-2xl font-semibold leading-tight sm:text-3xl">{t('archive.profit.title')}</h3>
          <p className="mt-3 max-w-4xl text-sm leading-6 text-content-secondary sm:text-base">
            {rich('archive.profit.explain', {
              top: <strong className="text-content-primary">{t('archive.profit.top', { count: 1000 })}</strong>,
              minimum: (
                <strong className="text-content-primary">
                  {t('archive.profit.minimum', { amount: fmt.number(1) + ' USDC' })}
                </strong>
              ),
              fees: <strong className="text-chart-gold">{t('archive.profit.share', { share: feeShare })}</strong>,
              days: 90,
            })}
          </p>
          <div className="mt-5 border-t border-brand-border/25 pt-5 sm:flex sm:items-end sm:justify-between sm:gap-8">
            <div className="shrink-0">
              <p className="text-2xs font-semibold uppercase tracking-kicker text-content-tertiary">
                {t('archive.profit.fees')}
              </p>
              <p className="mt-1 text-2xl font-semibold text-chart-gold">{feeShare}</p>
            </div>
            <dl className="mt-4 flex flex-wrap gap-2 sm:mt-0 sm:justify-end">
              <div className="flex items-center gap-3 border border-chart-gold/20 bg-chart-gold/5 px-3 py-2">
                <dt className="text-2xs font-semibold uppercase tracking-kicker text-content-tertiary">
                  {t('archive.profit.period')}
                </dt>
                <dd className="text-sm font-semibold text-content-primary">{t('archive.profit.days', { days: 90 })}</dd>
              </div>
              <div className="flex items-center gap-3 border border-chart-gold/20 bg-chart-gold/5 px-3 py-2">
                <dt className="text-2xs font-semibold uppercase tracking-kicker text-content-tertiary">
                  {t('archive.profit.split')}
                </dt>
                <dd className="text-sm font-semibold text-content-primary">{t('archive.profit.equal')}</dd>
              </div>
            </dl>
          </div>
        </div>
      </Panel>

      <div className="border border-brand-border/20 bg-app-bg/30 px-5 py-4 sm:flex sm:items-center sm:gap-6">
        <p className="shrink-0 text-xs font-semibold uppercase tracking-kicker text-content-tertiary">
          {t('archive.fair.title')}
        </p>
        <p className="mt-2 text-sm leading-6 text-content-secondary sm:mt-0">{t('archive.fair.explain')}</p>
      </div>
    </section>
  )
}
