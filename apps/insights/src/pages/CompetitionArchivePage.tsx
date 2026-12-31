import { useState, type SyntheticEvent } from 'react'
import { Link, useNavigate } from 'react-router-dom'
import { ManualFeeShareCategory } from '../components/FeeShare'
import { MOCK_USDC } from '../competitionRules'
import { DEFAULT_COMPETITION_SLUG, InsightsApiError, useArchivedCompetition, useLeaderboard } from '../api'
import type { Competition } from '../api'
import {
  CompetitionHero,
  CompetitionStats,
  Leaderboard,
  LeaderboardTitle,
  RulesSummary,
  SeptemberArchiveFallback,
} from '../components/Competition'
import { ErrorState, LoadingState, Panel } from '../components/ui'
import { ProvisionalNotice, IntegrityNotice } from '../components/CompetitionStatus'
import { useMessages } from '../i18n/archive'
import { useDebouncedValue } from '../utils/useDebouncedValue'
import { isWalletAddress } from '../utils/format'
import { useUtcNow } from '../hooks/useUtcNow'

function LeaderboardContent({
  slug,
  search,
  competitionStatus,
}: {
  slug: string
  search: string
  competitionStatus: Competition['status']
}) {
  const { t, rich, fmt, error } = useMessages()
  const query = useLeaderboard(slug, search)
  const standings = query.data?.pages.flatMap((page) => page.standings) ?? []
  const provisional = query.data?.pages[0]?.provisional ?? true
  const now = useUtcNow(10_000)
  const snapshotTimes = standings.flatMap((standing) => {
    const timestamp = standing.snapshotAt ? Date.parse(standing.snapshotAt) : NaN
    return Number.isFinite(timestamp) ? [timestamp] : []
  })
  const oldestSnapshot = snapshotTimes.length ? Math.min(...snapshotTimes) : null
  const delayed = competitionStatus === 'live' && oldestSnapshot !== null && now - oldestSnapshot > 180_000

  if (query.isLoading)
    return (
      <Panel>
        <LoadingState rows={7} />
      </Panel>
    )
  if (query.isError && !query.data)
    return <ErrorState message={error(query.error)} onRetry={() => void query.refetch()} />

  return (
    <div className="space-y-3">
      {provisional ? <ProvisionalNotice /> : null}
      {query.data?.pages[0]?.competition ? <IntegrityNotice competition={query.data.pages[0].competition} /> : null}
      {oldestSnapshot !== null ? (
        <div role="status" className="text-sm text-content-secondary">
          {rich('archive.snapshot', {
            time: (
              <time dateTime={new Date(oldestSnapshot).toISOString()}>
                {fmt.formatUtcWithSeconds(new Date(oldestSnapshot).toISOString())}
              </time>
            ),
          })}
          {delayed ? <span> — {t('archive.delayed')}</span> : null}
        </div>
      ) : null}
      {query.isError ? (
        <div role="status" className="text-sm text-content-secondary">
          <span>{t('archive.refresh')}</span>
          <button
            type="button"
            className="ms-2 min-h-control underline max-lg:min-h-touch"
            onClick={() => void query.refetch()}
          >
            {t('archive.retry')}
          </button>
        </div>
      ) : null}
      <div
        className="border border-brand-peach/30 bg-brand-peach/5 px-4 py-3 text-sm leading-6 text-content-secondary"
        role="note"
      >
        {rich('archive.netExplain', {
          rank: <strong className="text-content-primary">{t('archive.netRank')}</strong>,
          zero: fmt.formatAssets('0', MOCK_USDC),
        })}
      </div>
      <Panel>
        <Leaderboard
          standings={standings}
          search={search}
          competitionSlug={slug}
          competitionStatus={competitionStatus}
        />
      </Panel>
      {query.hasNextPage ? (
        <div className="text-center">
          <button
            type="button"
            onClick={() => void query.fetchNextPage()}
            disabled={query.isFetchingNextPage}
            className="min-h-touch border border-brand-border/40 px-5 py-2.5 text-sm font-semibold text-content-primary transition-colors hover:border-interactive hover:bg-interactive/10 disabled:cursor-not-allowed disabled:opacity-60"
          >
            {query.isFetchingNextPage ? t('archive.loading') : t('archive.loadMore')}
          </button>
        </div>
      ) : null}
    </div>
  )
}

export function CompetitionArchivePage() {
  const { t, error: apiError } = useMessages()
  const competition = useArchivedCompetition(DEFAULT_COMPETITION_SLUG)
  const [search, setSearch] = useState('')
  const debouncedSearch = useDebouncedValue(search.trim(), 350)
  const navigate = useNavigate()

  function submitSearch(event: SyntheticEvent<HTMLFormElement>) {
    event.preventDefault()
    const slug = competition.data?.slug
    if (slug && isWalletAddress(search)) {
      void navigate(`/competitions/${encodeURIComponent(slug)}/wallets/${search.trim()}`)
    }
  }

  if (competition.isLoading) {
    return (
      <div className="space-y-8 wrap-anywhere">
        <div className="skeleton h-64" />
        <Panel>
          <LoadingState rows={7} />
        </Panel>
      </div>
    )
  }
  if (competition.isError) {
    const error = (
      <ErrorState
        pageHeading
        title={t('archive.unavailable')}
        message={apiError(competition.error)}
        onRetry={() => void competition.refetch()}
      />
    )
    return competition.error instanceof InsightsApiError && competition.error.status === 404 ? (
      <SeptemberArchiveFallback>{error}</SeptemberArchiveFallback>
    ) : (
      error
    )
  }
  const rawCompetitionData = competition.data
  if (!rawCompetitionData) {
    return <ErrorState pageHeading title={t('archive.unavailable')} />
  }
  const competitionData = rawCompetitionData

  return (
    <div className="space-y-8 wrap-anywhere">
      <div className="flex flex-wrap items-center justify-between gap-3 border border-brand-border/25 p-4 text-sm">
        <span>{t('archive.title')}</span>
        <Link
          to="/archive/september-2026/methodology"
          className="inline-flex items-center text-brand-peach hover:underline max-lg:min-h-touch"
        >
          {t('archive.rulesLink')}
        </Link>
      </div>
      <div>
        <CompetitionHero competition={competitionData} archived />
        <CompetitionStats competition={competitionData} />
      </div>

      <RulesSummary competition={competitionData} />
      <ManualFeeShareCategory competitionSlug={competitionData.slug} />

      <section aria-labelledby="leaderboard-title" className="space-y-4">
        <div className="flex flex-col gap-4 lg:flex-row lg:items-end lg:justify-between">
          <div id="leaderboard-title">
            <LeaderboardTitle count={competitionData.participantCount ?? 0} competitionSlug={competitionData.slug} />
          </div>
          <form onSubmit={submitSearch} role="search" className="flex w-full max-w-md">
            <label htmlFor="trader-search" className="sr-only">
              {t('archive.search.label')}
            </label>
            <input
              id="trader-search"
              type="search"
              value={search}
              onChange={(event) => {
                setSearch(event.target.value)
              }}
              placeholder={t('archive.search.hint')}
              autoComplete="off"
              className="min-w-0 flex-1 border border-brand-border/35 bg-app-bg px-4 py-2.5 text-sm text-content-primary placeholder:text-content-tertiary focus:border-brand-peach focus:outline-none"
            />
            <button type="submit" className="min-h-touch border primary-action px-4 py-2.5 text-sm font-semibold">
              {t('archive.search.action')}
            </button>
          </form>
        </div>
        <LeaderboardContent
          slug={competitionData.slug}
          search={debouncedSearch}
          competitionStatus={competitionData.status}
        />
      </section>
    </div>
  )
}
