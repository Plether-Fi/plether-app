import { useDeferredValue, useMemo, useState } from 'react'
import { Link, Navigate, useSearchParams } from 'react-router-dom'
import { EmptyState, ErrorState, LoadingState, Panel } from '../components/ui'
import { Announcements, Standings } from '../divisions/PublishedResults'
import { useDivisionsHistory } from '../divisions/query'
import { useCatalog } from '../i18n'
import messages from '../i18n/results/en.json'

export function WeeklyResultsPage() {
  const { t, fmt } = useCatalog(messages)
  const [params] = useSearchParams()
  const week = params.get('week')
  const query = useDivisionsHistory(week)
  const [search, setSearch] = useState('')
  const deferredSearch = useDeferredValue(search)
  const history = query.data
  const publication = history?.publication
  const standings = useMemo(() => {
    const rows = publication?.standings ?? []
    const needle = deferredSearch.trim().toLowerCase()
    if (!needle) return rows
    return rows.filter((row) =>
      `${row.address} ${row.displayName ? `@${row.displayName}` : ''}`.toLowerCase().includes(needle),
    )
  }, [publication?.standings, deferredSearch])
  const assetKind = publication?.scoringRelease?.assetSymbol === 'USDC' ? 'mock' : undefined
  const pageLink = (cursor: string | null) => cursor === null ? '/results' : `/results?week=${cursor}`
  const buttonClass = 'action-target border border-brand-border/40 px-4 py-2 text-sm font-semibold hover:bg-brand-peach/10'

  if (params.has('releaseRouter')) return <Navigate to={pageLink(week)} replace />

  return <div className="space-y-6">
    <div>
      <h1 className="text-3xl font-semibold wrap-anywhere sm:text-4xl">
        {week === null ? t('results.latestTitle') : t('results.pastTitle')}
      </h1>
      <p className="mt-3 max-w-3xl text-sm leading-6 text-content-secondary">{t('results.description')}</p>
    </div>
    {query.isLoading ? <Panel><LoadingState /></Panel> : query.isError && !history ? <>
      <ErrorState
        title={t('results.unavailable')}
        message={week === null ? t('results.loadError') : t('results.weekError')}
        onRetry={() => void query.refetch()}
      />
      {week !== null ? <Link to={pageLink(null)} className="action-target text-sm text-interactive underline">{t('results.latest')}</Link> : null}
    </> : publication ? <>
      <nav aria-label={t('results.weeks')} className="flex flex-wrap items-center justify-between gap-3">
        {history.olderCursor
          ? <Link to={pageLink(history.olderCursor)} className={buttonClass}>{t('results.older')}</Link>
          : <button type="button" disabled className={`${buttonClass} opacity-40`}>{t('results.older')}</button>}
        <div className="flex flex-wrap gap-3">
          {week !== null ? <Link to={pageLink(null)} className={buttonClass}>{t('results.latest')}</Link> : null}
          {history.newerCursor
            ? <Link to={pageLink(history.newerCursor)} className={buttonClass}>{t('results.newer')}</Link>
            : <button type="button" disabled className={`${buttonClass} opacity-40`}>{t('results.newer')}</button>}
        </div>
      </nav>
      <section aria-labelledby="results-week-title" className="space-y-4">
        <div className="flex flex-col justify-between gap-4 sm:flex-row sm:items-end">
          <div className="min-w-0 wrap-anywhere">
            <h2 id="results-week-title" className="text-balance text-xl font-semibold">
              {publication.migratedFromSepolia
                ? t('results.migratedTitle')
                : t('results.weekEnding', { date: fmt.formatUtc(publication.week.closesAt) })}
            </h2>
            <p className="mt-1 text-xs text-content-tertiary">
              {t(publication.migratedFromSepolia ? 'results.seeded' : 'results.published', {
                date: fmt.formatUtc(publication.publishedAt),
                count: publication.standings.length,
              })}
            </p>
          </div>
          <div className="w-full sm:max-w-xs">
            <label htmlFor="results-search" className="sr-only">{t('results.searchLabel')}</label>
            <input id="results-search" type="search" value={search} onChange={(event) => { setSearch(event.target.value) }}
              placeholder={t('results.searchHint')}
              className="w-full border border-brand-border/35 bg-app-bg px-4 py-2.5 text-base placeholder:text-content-tertiary max-lg:min-h-touch sm:text-sm" />
          </div>
        </div>
        {query.isError ? (
          <p role="status" className="text-sm text-warning">
            {t('results.refreshFailed')}{' '}
            <button type="button" onClick={() => void query.refetch()} className="action-target underline">{t('results.retry')}</button>
          </p>
        ) : null}
        {publication.scoringRelease ? (
          <p className="text-xs text-content-tertiary">{t('results.contract', { version: publication.scoringRelease.version })}</p>
        ) : null}
        <p className="text-sm leading-6 text-content-secondary">
          {publication.migratedFromSepolia ? t('results.migratedDescription') : t('results.scoring')}
        </p>
        <Panel>
          {publication.standings.length
            ? <Standings standings={standings} assetKind={assetKind} />
            : <EmptyState title={t('results.emptyWeek')} message={t('results.emptyWeekDetail')} />}
        </Panel>
      </section>
      <Announcements publication={publication} />
    </> : <Panel><EmptyState title={t('results.unpublished')} message={t('results.unpublishedDetail')} /></Panel>}
  </div>
}
