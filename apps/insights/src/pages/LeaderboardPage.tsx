import { useState } from 'react'
import { Link, useSearchParams } from 'react-router-dom'
import { useCatalog } from '../i18n'
import messages from '../i18n/divisions/en.json'
import results from '../i18n/results/en.json'
import { AddressAvatar } from '../components/AddressAvatar'
import { EmptyState, ErrorState, LoadingState, Panel } from '../components/ui'
import { TierBadge, TierRequirement } from '../divisions/Badge'
import { CurrentBadge } from '../divisions/CurrentBadge'
import { useDivisions, useDivisionsStats, useLiveDivisions } from '../divisions/query'
import { TIERS, tradingWeek, type Tier } from '../divisions/rules'
import { useUtcNow } from '../hooks/useUtcNow'
import { shortAddress } from '../utils/format'
import { SlidingGroup } from '../components/SlidingGroup'

type LiveLeaderboardFilter = 'all' | 'qualifying' | 'discord'
type TierFilter = 'all' | 'unranked' | Tier

const TIER_FILTER_OPTIONS: TierFilter[] = ['all', ...[...TIERS].reverse(), 'unranked']
const LIVE_FILTERS: LiveLeaderboardFilter[] = ['all', 'qualifying', 'discord']

export function LeaderboardPage() {
  const { t, rich, fmt } = useCatalog(messages)
  const { t: result } = useCatalog(results)
  const query = useDivisions()
  const liveQuery = useLiveDivisions()
  const statsQuery = useDivisionsStats()
  const now = useUtcNow(10_000)
  const week = tradingWeek(now)
  const [searchParams] = useSearchParams()
  const urlQuery = searchParams.get('q') ?? ''
  const [search, setSearch] = useState(urlQuery)
  const [prevUrlQuery, setPrevUrlQuery] = useState(urlQuery)
  const [filter, setFilter] = useState<LiveLeaderboardFilter>('all')
  const [tierFilter, setTierFilter] = useState<TierFilter>('all')
  const [livePage, setLivePage] = useState(0)
  if (urlQuery !== prevUrlQuery) {
    setPrevUrlQuery(urlQuery)
    setSearch(urlQuery)
    setLivePage(0)
  }

  const publication = query.data
  // The live endpoint also determines whether this network has been archived.
  // Avoid offering live registration while that decision is still pending.
  if (liveQuery.isLoading) return <Panel><LoadingState /></Panel>

  const discontinued = liveQuery.data?.status === 'discontinued'
  const migratedTo = liveQuery.data?.migratedTo ?? 'https://insights.plether.com/divisions'
  const live = liveQuery.data?.status === 'ready' ? liveQuery.data : null
  const version = live?.scoringRelease?.version ?? 'none'
  const earnedTiers = new Map(
    publication?.standings.map((row) => [row.address.toLowerCase(), row.tier]),
  )

  const normalizedSearch = search.trim().toLowerCase()
  const liveStandings =
    live?.standings?.filter((row) => {
      if (filter === 'qualifying' && !(row.activeDays >= 2 && (row.weeklyReturnBps ?? 0) > 0)) {
        return false
      }
      if (filter === 'discord' && !row.discordUsername) {
        return false
      }
      if (tierFilter !== 'all') {
        const earned = earnedTiers.get(row.address.toLowerCase())
        if (tierFilter === 'unranked' ? earned !== undefined : earned !== tierFilter) {
          return false
        }
      }
      if (!normalizedSearch) return true
      return `${row.address} ${row.discordUsername ? `@${row.discordUsername}` : ''}`
        .toLowerCase()
        .includes(normalizedSearch)
    }) ?? []

  const livePageCount = Math.max(1, Math.ceil(liveStandings.length / 100))
  const currentLivePage = Math.min(livePage, livePageCount - 1)
  const visibleLiveStandings = liveStandings.slice(
    currentLivePage * 100,
    (currentLivePage + 1) * 100,
  )

  return (
    <div className="space-y-6 wrap-anywhere sm:space-y-8">
      {discontinued ? (
        <section
          role="status"
          className="border border-brand-peach/50 bg-brand-peach/10 p-5 sm:p-6"
        >
          <div className="flex flex-col justify-between gap-4 lg:flex-row lg:items-center">
            <div className="max-w-3xl">
              <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
                {t('divisions.archive.label')}
              </p>
              <h2 className="mt-1 text-xl font-semibold text-content-primary">
                {t('divisions.archive.heading')}
              </h2>
              <p className="mt-1.5 text-sm leading-6 text-content-secondary">
                {t('divisions.archive.intro')}
              </p>
            </div>
            <div className="flex flex-wrap gap-3 max-xs:flex-col [&_a]:inline-flex [&_a]:min-h-touch [&_a]:items-center [&_a]:justify-center lg:[&_a]:min-h-control">
              <a
                href={migratedTo}
                className="border primary-action px-4 py-2 text-xs font-semibold transition-colors"
              >
                {t('divisions.archive.open')}
              </a>
              <Link
                to="/results"
                className="border border-brand-border/40 px-4 py-2 text-xs font-semibold text-content-primary transition-colors hover:border-brand-peach"
              >
                {t('divisions.archive.browse')}
              </Link>
            </div>
          </div>
        </section>
      ) : null}

      <section className="border border-brand-border/30 bg-surface-panel p-5 sm:p-6">
        <div className="flex flex-col justify-between gap-4 xl:flex-row xl:items-end">
          <div className="max-w-3xl">
            <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
              {discontinued
                ? t('divisions.archive.kicker')
                : t('divisions.kicker', { version })}
            </p>
            <h1 className="mt-1 text-3xl font-bold tracking-tight sm:text-4xl">
              {t('divisions.title')}
            </h1>
            <p className="mt-2 max-w-2xl text-sm leading-6 text-content-secondary">
              {discontinued
                ? t('divisions.archive.description')
                : t('divisions.intro')}
            </p>
          </div>

          <div className="flex flex-wrap items-center gap-x-3 gap-y-1 text-xs font-semibold [&_a]:inline-flex [&_a]:min-h-touch [&_a]:items-center lg:[&_a]:min-h-control">
            {discontinued ? (
              <a
                href={migratedTo}
                className="border border-brand-peach/50 bg-brand-peach/10 px-3 py-1.5 text-brand-peach transition-colors hover:border-brand-peach hover:bg-brand-peach/20"
              >
                {t('divisions.archive.continue')}
              </a>
            ) : (
              <Link
                to="/register"
                className="border border-brand-peach/50 bg-brand-peach/10 px-3 py-1.5 text-brand-peach transition-colors hover:border-brand-peach hover:bg-brand-peach/20"
              >
                {t('divisions.register')}
              </Link>
            )}
            <Link to="/results" className="text-brand-peach hover:underline">
              {discontinued ? t('divisions.archive.results') : t('divisions.results')}
            </Link>
            <Link to="/referrals" className="text-brand-peach hover:underline">
              {t('divisions.referrals')}
            </Link>
            <Link
              to="/methodology"
              className="text-content-secondary hover:text-brand-peach hover:underline"
            >
              {t('divisions.rules')}
            </Link>
          </div>
        </div>

        <dl className={`mt-5 grid gap-4 border-t border-brand-border/20 pt-5 sm:grid-cols-2 ${discontinued ? '' : 'lg:grid-cols-4'}`}>
          <div>
            <dt className="text-xs text-content-tertiary">{t('divisions.registrations')}</dt>
            <dd aria-live="polite" className="mt-1.5 font-mono text-xl font-semibold text-brand-peach">
              {statsQuery.data ? fmt.number(statsQuery.data.registeredWallets) :
                (statsQuery.isError ? t('divisions.unavailable') : '…')}
            </dd>
            {statsQuery.isError ? (
              <button
                type="button"
                onClick={() => void statsQuery.refetch()}
                className="action-target mt-1 justify-start text-xs text-brand-peach underline"
                aria-label={t('divisions.retry')}
              >
                {result('results.retry')}
              </button>
            ) : null}
          </div>
          {publication && !discontinued ? (
            <>
              <div>
                <dt className="text-xs text-content-tertiary">{t('divisions.snapshot.friday')}</dt>
                <dd className="mt-1.5 font-mono text-sm font-semibold text-content-primary">
                  {fmt.formatUtc(week.closesAt)}
                </dd>
              </div>
              <div>
                <dt className="text-xs text-content-tertiary">
                  {now < Date.parse(week.closesAt) ? t('divisions.closing') : t('divisions.announcement')}
                </dt>
                <dd className="mt-1.5 font-mono text-sm font-semibold text-brand-peach">
                  {now < Date.parse(week.closesAt)
                    ? fmt.formatCountdown(week.closesAt, now)
                    : fmt.formatUtc(week.publishesAt)}
                </dd>
              </div>
              <div>
                <dt className="text-xs text-content-tertiary">{t('divisions.qualifying')}</dt>
                <dd className="mt-1.5 text-sm font-semibold text-content-primary">
                  {t('divisions.criteria')}
                </dd>
              </div>
            </>
          ) : discontinued && publication ? (
            <div>
              <dt className="text-xs text-content-tertiary">{t('divisions.archive.last')}</dt>
              <dd className="mt-1.5 font-mono text-sm font-semibold text-content-primary">
                {result('results.weekEnding', { date: fmt.formatUtc(publication.week.closesAt) })}
              </dd>
            </div>
          ) : null}
        </dl>
      </section>

      {!discontinued ? (
      <section aria-labelledby="live-leaderboard-title" className="space-y-4">
        <div className="flex flex-col justify-between gap-4 lg:flex-row lg:items-end">
          <div>
            <h2 id="live-leaderboard-title" className="text-xl font-semibold">
              {t('divisions.live.title')}
            </h2>
            <p className="mt-1 text-xs text-content-secondary">
              {t('divisions.live.explain', { version })}
            </p>
          </div>

          <div className="flex min-w-0 flex-wrap items-center gap-2 lg:justify-end">
            <SlidingGroup className="flex flex-wrap items-center gap-1 max-sm:w-full max-sm:[&_button]:grow" role="group" aria-label={t('divisions.filter.label')}>
              {LIVE_FILTERS.map((id) => {
                const active = filter === id
                return (
                  <button
                    key={id}
                    type="button"
                    aria-pressed={active}
                    onClick={() => {
                      setFilter(id)
                      setLivePage(0)
                    }}
                    className={`min-h-control min-w-touch cursor-pointer border px-2.5 py-1.5 max-lg:min-h-touch text-xs font-semibold transition-colors ${
                      active
                        ? 'border-transparent text-brand-peach'
                        : 'border-brand-border/35 text-content-secondary hover:border-brand-peach/50 hover:text-content-primary'
                    }`}
                  >
                    {t(`divisions.filter.${id}`)}
                  </button>
                )
              })}
            </SlidingGroup>

            <div className="flex min-w-0 items-center gap-1.5 max-xs:w-full">
              <label htmlFor="tier-filter" className="sr-only">
                {t('divisions.filter.tier')}
              </label>
              <select
                id="tier-filter"
                data-insights-filter="tier"
                value={tierFilter}
                onChange={(event) => {
                  setTierFilter(event.target.value as TierFilter)
                  setLivePage(0)
                }}
                className="min-h-control max-w-full border border-brand-border/35 bg-surface-panel px-2.5 max-xs:w-full py-1.5 max-lg:min-h-touch text-xs font-semibold text-content-primary focus:border-brand-peach/70 focus:outline-none"
              >
                {TIER_FILTER_OPTIONS.map((id) => (
                  <option key={id} value={id}>
                    {id === 'all' ? t('divisions.filter.allTiers')
                      : id === 'unranked' ? result('results.badgePending') : result('results.tier', { tier: id })}
                  </option>
                ))}
              </select>
            </div>

            <div className="w-full min-w-0 xs:w-auto xs:flex-1 sm:w-52 sm:flex-none">
              <label htmlFor="trader-search" className="sr-only">
                {t('divisions.search.label')}
              </label>
              <input
                id="trader-search"
                type="search"
                value={search}
                onChange={(event) => {
                  setSearch(event.target.value)
                  setLivePage(0)
                }}
                placeholder={t('divisions.search.hint')}
                className="min-h-control w-full border border-brand-border/35 bg-app-bg px-2 py-1.5 text-base max-lg:min-h-touch placeholder:text-xs placeholder:text-content-tertiary focus:border-brand-peach/70 focus:outline-none sm:text-xs"
              />
            </div>
          </div>
        </div>

        {liveQuery.isError ? (
          <ErrorState
            title={t('divisions.live.error')}
            message={result('results.loadError')}
            onRetry={() => void liveQuery.refetch()}
          />
        ) : live ? (
          <>
            <div className="space-y-1 text-xs text-content-tertiary">
              <p className="font-mono">
                {t('divisions.live.snapshot', {
                  time: fmt.formatUtc(live.snapshotAt),
                  block: fmt.block(live.snapshotBlock),
                  count: live.walletCount ?? 0,
                })}
              </p>
              <p>
                {t('divisions.live.badges', {
                  award: publication
                    ? publication.migratedFromSepolia
                      ? t('divisions.live.migrated')
                      : t('divisions.live.awarded', { time: fmt.formatUtc(publication.week.closesAt) })
                    : t('divisions.live.pending'),
                })}
              </p>
            </div>

            <Panel>
              <div className="overflow-x-auto">
                <table className="standings w-full text-start text-sm lg:min-w-3xl lg:[overflow-wrap:normal]">
                  <caption className="sr-only">
                    {t('divisions.live.caption')}
                  </caption>
                  <thead className="border-b border-brand-border/25 text-xs uppercase tracking-label text-content-tertiary">
                    <tr>
                      <th scope="col" className="px-4 py-3">{result('results.rank')}</th>
                      <th scope="col" className="px-4 py-3">{t('divisions.live.current')}</th>
                      <th scope="col" className="px-4 py-3">{result('results.wallet')}</th>
                      <th scope="col" className="px-4 py-3">{result('results.handle')}</th>
                      <th scope="col" className="px-4 py-3 text-end">{result('results.return')}</th>
                      <th scope="col" className="px-4 py-3 text-end">{result('results.days')}</th>
                      <th scope="col" className="px-4 py-3 text-end">{t('divisions.live.explorer')}</th>
                    </tr>
                  </thead>
                  <tbody className="divide-y divide-brand-border/15">
                    {visibleLiveStandings.map((row) => {
                      const retBps = row.weeklyReturnBps
                      const returnTone =
                        retBps == null
                          ? 'text-content-tertiary'
                          : retBps > 0
                            ? 'text-positive'
                            : retBps < 0
                              ? 'text-brand-orange'
                              : 'text-content-secondary'
                      return (
                        <tr key={row.address} className="hover:bg-brand-peach/[0.03]">
                          <td data-field="rank" data-label={result('results.rank')} className="px-4 py-3 font-mono text-xs tabular-nums">
                            {row.rank == null ? '—' : fmt.number(row.rank)}
                          </td>
                          <td data-field="badge" className="px-4 py-3 lg:whitespace-nowrap">
                            <CurrentBadge
                              tier={earnedTiers.get(row.address.toLowerCase())}
                              loading={query.isLoading}
                              unavailable={query.isError && !publication}
                            />
                          </td>
                          <td data-field="wallet" className="whitespace-nowrap px-4 py-3 font-mono text-xs">
                            <div className="inline-flex items-center gap-2 whitespace-nowrap">
                              <AddressAvatar address={row.address} />
                              <Link
                                to={`/divisions/wallets/${row.address}`}
                                title={row.address}
                                dir="ltr"
                                aria-label={result('results.viewTrader', { address: row.address })}
                                className="whitespace-nowrap text-brand-peach hover:underline focus-visible:underline"
                              >
                                {shortAddress(row.address)}
                              </Link>
                            </div>
                          </td>
                          <td data-field="handle" className="px-4 py-3 text-xs">
                            {row.discordUsername ? (
                              <span dir="ltr" className="break-all font-medium text-content-primary">
                                @{row.discordUsername}
                              </span>
                            ) : (
                              <span className="text-content-tertiary" aria-label={result('results.noDiscord')}>
                                —
                              </span>
                            )}
                          </td>
                          <td
                            data-field="return" data-label={result('results.return')}
                            className={`px-4 py-3 text-end font-mono text-xs font-semibold tabular-nums ${returnTone}`}
                          >
                            {fmt.formatRoi(retBps)}
                          </td>
                          <td data-field="days" data-label={result('results.days')} className="px-4 py-3 text-end font-mono text-xs tabular-nums">
                            <span
                              className={
                                row.activeDays >= 2 ? 'text-positive' : 'text-content-secondary'
                              }
                            >
                              {fmt.number(row.activeDays)}
                            </span>
                          </td>
                          <td data-field="explorer" className="px-4 py-3 text-end text-xs font-semibold">
                            <Link
                              to={`/wallets/${row.address}`}
                              className="text-content-secondary hover:text-brand-peach hover:underline"
                            >
                              {t('divisions.live.account')}
                            </Link>
                          </td>
                        </tr>
                      )
                    })}
                  </tbody>
                </table>
              </div>

              {!liveStandings.length ? (
                <EmptyState
                  title={t('divisions.live.noMatches')}
                  message={t('divisions.live.searchAgain')}
                />
              ) : null}

              {livePageCount > 1 ? (
                <div className="flex flex-wrap items-center justify-between gap-3 border-t border-brand-border/20 px-4 py-3 text-xs text-content-secondary">
                  <span className="font-mono">
                    {t('divisions.live.range', {
                      count: liveStandings.length, page: currentLivePage + 1, total: livePageCount,
                    })}
                  </span>
                  <div className="flex gap-2 [&_button]:min-h-touch lg:[&_button]:min-h-control">
                    <button
                      type="button"
                      disabled={currentLivePage === 0}
                      onClick={() => {
                        setLivePage((page) => page - 1)
                      }}
                      className="cursor-pointer border border-brand-border/40 px-3 py-1.5 font-semibold disabled:cursor-not-allowed disabled:opacity-40"
                    >
                      {t('divisions.live.previous')}
                    </button>
                    <button
                      type="button"
                      disabled={currentLivePage + 1 >= livePageCount}
                      onClick={() => {
                        setLivePage((page) => page + 1)
                      }}
                      className="cursor-pointer border border-brand-border/40 px-3 py-1.5 font-semibold disabled:cursor-not-allowed disabled:opacity-40"
                    >
                      {t('divisions.live.next')}
                    </button>
                  </div>
                </div>
              ) : null}
            </Panel>
          </>
        ) : (
          <Panel>
            <EmptyState
              title={t('divisions.live.preparing')}
              message={t('divisions.live.wait')}
            />
          </Panel>
        )}
      </section>
      ) : null}

      {publication ? (
        <section aria-labelledby="tiers-title">
          <div className="mb-3 flex flex-wrap items-baseline justify-between gap-2">
            <h2 id="tiers-title" className="text-xl font-semibold">
              {t('divisions.tiers.title')}
            </h2>
            <span className="text-xs text-content-tertiary">
              {t('divisions.tiers.diamond')}
            </span>
          </div>
          <div className="grid grid-cols-2 gap-3 sm:grid-cols-3 lg:grid-cols-6">
            {TIERS.map((tier) => (
              <Panel key={tier} className="p-4">
                <TierBadge tier={tier} size="large" showLabel />
                <p className="mt-3 text-xs leading-5 text-content-secondary">
                  <TierRequirement tier={tier} />
                </p>
                {tier === 'Silver' ? (
                  <p className="mt-2 font-mono text-xs font-semibold text-positive">
                    {t('divisions.tiers.referral')}
                  </p>
                ) : null}
              </Panel>
            ))}
          </div>
          <p className="mt-3 text-xs leading-5 text-content-secondary">
            {t('divisions.tiers.explain')}
          </p>
        </section>
      ) : null}

      <Panel className="p-5 sm:p-6">
        <div className="flex flex-col justify-between gap-3 sm:flex-row sm:items-center">
          <div>
            <h2 className="text-base font-semibold">
              {publication ? t('divisions.community.title') : t('divisions.community.connect')}
            </h2>
            <p className="mt-1.5 max-w-3xl text-xs leading-5 text-content-secondary">
              {rich(publication ? 'divisions.community.ranked' : 'divisions.community.start', {
                link: <Link to="/register" className="text-brand-peach underline">{t('divisions.community.link')}</Link>,
              })}
            </p>
            <p className="mt-1 text-xs text-content-tertiary">
              {publication
                ? t('divisions.community.announcement')
                : t('divisions.community.soon')}
            </p>
          </div>
          <Link
            to="/archive/september-2026"
            className="inline-flex items-center text-balance text-xs text-content-tertiary hover:text-brand-peach hover:underline max-lg:min-h-touch"
          >
            {t('divisions.competition')}
          </Link>
        </div>
      </Panel>
    </div>
  )
}
