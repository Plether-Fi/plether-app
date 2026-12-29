import { useDeferredValue, useMemo, useState } from 'react'
import { Link, Navigate, useSearchParams } from 'react-router-dom'
import { EmptyState, ErrorState, LoadingState, Panel } from '../components/ui'
import { Announcements, Standings } from '../divisions/PublishedResults'
import { useDivisionsHistory } from '../divisions/query'
import { formatUtc } from '../utils/format'

export function WeeklyResultsPage() {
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
  const buttonClass = 'inline-flex items-center max-lg:min-h-touch border border-brand-border/40 px-4 py-2 text-sm font-semibold hover:bg-brand-peach/10'

  if (params.has('releaseRouter')) return <Navigate to={pageLink(week)} replace />

  return <div className="space-y-6">
    <div>
      <h1 className="text-3xl font-semibold sm:text-4xl">{week === null ? 'Last week’s results' : 'Past weekly results'}</h1>
      <p className="mt-3 max-w-3xl text-sm leading-6 text-content-secondary">Final weekly rankings and awarded badges. Browse earlier weeks to see their results, promotions, and Traders of the Week.</p>
    </div>
    {query.isLoading ? <Panel><LoadingState /></Panel> : query.isError && !history ? <>
      <ErrorState title="Weekly results are unavailable" message={query.error.message} onRetry={() => void query.refetch()} />
      {week !== null ? <Link to={pageLink(null)} className="text-sm text-brand-peach underline">Latest results</Link> : null}
    </> : publication ? <>
      <nav aria-label="Results weeks" className="flex flex-wrap items-center justify-between gap-3">
        {history.olderCursor ? <Link to={pageLink(history.olderCursor)} className={buttonClass}>← Older week</Link> : <button type="button" disabled className={`${buttonClass} opacity-40`}>← Older week</button>}
        <div className="flex flex-wrap gap-3">
          {week !== null ? <Link to={pageLink(null)} className={buttonClass}>Latest results</Link> : null}
          {history.newerCursor ? <Link to={pageLink(history.newerCursor)} className={buttonClass}>Newer week →</Link> : <button type="button" disabled className={`${buttonClass} opacity-40`}>Newer week →</button>}
        </div>
      </nav>
      <section aria-labelledby="results-week-title" className="space-y-4">
        <div className="flex flex-col justify-between gap-4 sm:flex-row sm:items-end">
          <div>
            <h2 id="results-week-title" className="text-balance text-xl font-semibold">
              {publication.migratedFromSepolia
                ? 'Migrated Starting Badges (from Sepolia Dec 6)'
                : `Week ending ${formatUtc(publication.week.closesAt)}`}
            </h2>
            <p className="mt-1 text-xs text-content-tertiary">
              {publication.migratedFromSepolia
                ? `Seeded ${formatUtc(publication.publishedAt)} · ${publication.standings.length.toLocaleString()} traders carried over`
                : `Published ${formatUtc(publication.publishedAt)} · ${publication.standings.length.toLocaleString()} traders`}
            </p>
          </div>
          <div className="w-full sm:max-w-xs">
            <label htmlFor="results-search" className="sr-only">Search results</label>
            <input id="results-search" type="search" value={search} onChange={(event) => { setSearch(event.target.value) }} placeholder="Search wallet or Discord handle" className="w-full border border-brand-border/35 bg-app-bg px-4 py-2.5 text-base placeholder:text-content-tertiary max-lg:min-h-touch sm:text-sm" />
          </div>
        </div>
        {query.isError ? <p role="status" className="text-sm text-brand-yellow">Could not refresh results. Showing the saved week. <button type="button" onClick={() => void query.refetch()} className="underline">Retry</button></p> : null}
        {publication.scoringRelease ? <p className="text-xs text-content-tertiary">Contract version {publication.scoringRelease.version} · Fixed for this week</p> : null}
        <p className="text-sm leading-6 text-content-secondary">
          {publication.migratedFromSepolia
            ? 'Starting badges and Discord handles migrated from the final Arbitrum Sepolia Divisions week (Dec 6) onto Arbitrum One mainnet. Weekly rankings and P&L begin with the first mainnet trading week.'
            : 'Ranked by weekly profit as a percentage of cash-flow-adjusted equity. Badges show the tier awarded for this completed week.'}
        </p>
        <Panel>{publication.standings.length ? <Standings standings={standings} assetKind={assetKind} /> : <EmptyState title="No traders this week" message="No trading accounts were scored for this week." />}</Panel>
      </section>
      <Announcements publication={publication} />
    </> : <Panel><EmptyState title="No published results yet" message="The first completed week’s results will appear after Monday publication." /></Panel>}
  </div>
}
