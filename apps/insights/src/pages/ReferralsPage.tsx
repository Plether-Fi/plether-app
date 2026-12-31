import { useState } from 'react'
import { Link } from 'react-router-dom'
import { REFERRAL_PAGE_SIZE, useRecentReferrals, useReferralsLeaderboard, useReferralsOverview } from '../api/referrals'
import { AffiliateLinkPanel } from '../components/AffiliateLinkPanel'
import { CopyButton } from '../components/ActionButtons'
import { DataFreshnessBanner } from '../components/DataFreshnessBanner'
import { ReferralPagination } from '../components/ReferralPagination'
import { SlidingGroup } from '../components/SlidingGroup'
import { StatusPill } from '../components/StatusPill'
import { TraderIdentity } from '../components/TraderIdentity'
import { EmptyState, ErrorState, LoadingState, Panel } from '../components/ui'
import { CurrentBadge } from '../divisions/CurrentBadge'
import { usePanelSlide } from '../hooks/usePanelSlide'
import { useProtocolContext } from '../hooks/useProtocolContext'
import { resolvePerpsChain } from '../utils/chain'
import { useMessages } from '../i18n/referrals'

const views = [
  { id: 'leaderboard', label: 'referrals.top' },
  { id: 'recent', label: 'referrals.recent' },
] as const
const sites = { landing: 'plether.com', app: 'app.plether.com', insights: 'insights.plether.com' }

export function ReferralsPage() {
  const { t, rich, fmt, error } = useMessages()
  const protocol = useProtocolContext()
  const chain = resolvePerpsChain(protocol.chainId)
  const [activeTab, setActiveTab] = useState<'leaderboard' | 'recent'>('leaderboard')
  const [search, setSearch] = useState('')
  const [leaderboardPage, setLeaderboardPage] = useState(0)
  const [recentPage, setRecentPage] = useState(0)
  const tabPanel = usePanelSlide(activeTab === 'leaderboard' ? 0 : 1)

  const overviewQuery = useReferralsOverview()
  const leaderboardQuery = useReferralsLeaderboard({
    limit: REFERRAL_PAGE_SIZE,
    offset: leaderboardPage * REFERRAL_PAGE_SIZE,
    q: search,
  })
  const recentQuery = useRecentReferrals({
    limit: REFERRAL_PAGE_SIZE,
    offset: recentPage * REFERRAL_PAGE_SIZE,
  })

  const overview = overviewQuery.data
  const leaderboardData = leaderboardQuery.data
  const recentData = recentQuery.data
  const discontinued = overview?.divisionsDiscontinued ?? chain.isTestnet

  return (
    <div className="space-y-6 wrap-anywhere sm:space-y-8">
      <DataFreshnessBanner
        networkName={chain.name}
        isTestnet={chain.isTestnet}
        releaseVersion={protocol.releaseVersion}
        blockNumber={protocol.blockNumber}
        observedAt={protocol.observedAt}
        tone={overviewQuery.isError ? 'degraded' : 'live'}
        statusLabel={
          overviewQuery.isError
            ? t('referrals.status.degraded')
            : discontinued
              ? t('referrals.status.archive')
              : t('referrals.status.live')
        }
        note={t('referrals.status.note')}
      />

      <section className="border border-brand-border/25 bg-surface-panel p-5 sm:p-6">
        <div className="flex flex-col justify-between gap-4 sm:flex-row sm:items-end">
          <div>
            <p className="text-xs font-semibold uppercase tracking-[0.16em] text-brand-peach">
              {t('referrals.program')}
            </p>
            <h1 className="mt-1 text-2xl font-bold tracking-tight sm:text-3xl">{t('referrals.title')}</h1>
            <p className="mt-2 max-w-2xl text-sm leading-6 text-content-secondary">
              {rich('referrals.intro', {
                landing: (
                  <bdi dir="ltr" className="text-content-primary">
                    {sites.landing}
                  </bdi>
                ),
                app: (
                  <bdi dir="ltr" className="text-content-primary">
                    {sites.app}
                  </bdi>
                ),
                insights: (
                  <bdi dir="ltr" className="text-content-primary">
                    {sites.insights}
                  </bdi>
                ),
              })}
            </p>
          </div>
          <div className="flex flex-wrap items-center gap-3 text-xs font-semibold">
            <Link to="/divisions" className="text-brand-peach hover:underline">
              {t('referrals.live')}
            </Link>
            <Link to="/methodology" className="text-content-secondary hover:text-brand-peach hover:underline">
              {t('referrals.rules')}
            </Link>
          </div>
        </div>

        {discontinued ? (
          <div className="mt-4 flex flex-wrap items-center justify-between gap-3 border border-brand-peach/35 bg-brand-peach/5 px-4 py-3 text-xs text-content-secondary">
            <p>{t('referrals.archive')}</p>
            <a
              href="https://insights.plether.com/referrals"
              className="shrink-0 font-semibold text-brand-peach hover:underline"
            >
              {t('referrals.mainnet')}
            </a>
          </div>
        ) : null}

        <dl className="mt-5 grid gap-4 border-t border-brand-border/20 pt-5 sm:grid-cols-2 lg:grid-cols-4">
          <div>
            <dt className="text-xs text-content-tertiary">{t('referrals.referrers')}</dt>
            <dd className="mt-1.5 font-mono text-xl font-semibold text-content-primary">
              {overview
                ? fmt.number(overview.totalReferrers)
                : overviewQuery.isError
                  ? t('referrals.unavailable')
                  : '…'}
            </dd>
          </div>
          <div>
            <dt className="text-xs text-content-tertiary">{t('referrals.traders')}</dt>
            <dd className="mt-1.5 font-mono text-xl font-semibold text-positive">
              {overview
                ? fmt.number(overview.activeReferredTraders)
                : overviewQuery.isError
                  ? t('referrals.unavailable')
                  : '…'}
            </dd>
            <p className="mt-0.5 text-xs text-content-tertiary">{t('referrals.metric')}</p>
          </div>
          <div>
            <dt className="text-xs text-content-tertiary">{t('referrals.signups')}</dt>
            <dd className="mt-1.5 font-mono text-xl font-semibold text-brand-peach">
              {overview
                ? fmt.number(overview.totalReferredWallets)
                : overviewQuery.isError
                  ? t('referrals.unavailable')
                  : '…'}
            </dd>
          </div>
          <div>
            <dt className="text-xs text-content-tertiary">{t('referrals.eligible')}</dt>
            <dd className="mt-1.5 font-mono text-xl font-semibold text-content-primary">
              {overview
                ? fmt.number(overview.silverEligibleWallets)
                : overviewQuery.isError
                  ? t('referrals.unavailable')
                  : '…'}
            </dd>
          </div>
        </dl>
      </section>

      <AffiliateLinkPanel chainId={protocol.chainId} />

      <section aria-label={t('referrals.network')} className="space-y-4">
        <div className="flex flex-col justify-between gap-3 sm:flex-row sm:items-center">
          <SlidingGroup
            role="tablist"
            aria-label={t('referrals.views')}
            className="flex flex-wrap items-stretch gap-1.5"
            onKeyDown={(event) => {
              // With two views, either horizontal arrow selects the other tab in LTR and RTL.
              const next =
                event.key === 'Home'
                  ? 'leaderboard'
                  : event.key === 'End'
                    ? 'recent'
                    : event.key === 'ArrowLeft' || event.key === 'ArrowRight'
                      ? activeTab === 'leaderboard'
                        ? 'recent'
                        : 'leaderboard'
                      : null
              if (!next) return
              event.preventDefault()
              setActiveTab(next)
              event.currentTarget.querySelector<HTMLButtonElement>(`#referrals-${next}`)?.focus()
            }}
          >
            {views.map(({ id, label }) => (
              <button
                key={id}
                id={`referrals-${id}`}
                type="button"
                role="tab"
                aria-controls="referrals-panel"
                aria-selected={activeTab === id}
                tabIndex={activeTab === id ? 0 : -1}
                onClick={() => {
                  setActiveTab(id)
                }}
                className={`min-h-control min-w-touch cursor-pointer border px-3 py-1.5 text-xs font-semibold transition-colors max-lg:min-h-touch ${
                  activeTab === id
                    ? 'border-transparent text-brand-peach'
                    : 'border-brand-border/35 text-content-secondary hover:border-brand-peach/50 hover:text-content-primary'
                }`}
              >
                {t(label)}
              </button>
            ))}
          </SlidingGroup>

          {activeTab === 'leaderboard' ? (
            <div className="w-full shrink-0 sm:w-64">
              <label htmlFor="referrer-search" className="sr-only">
                {t('referrals.search')}
              </label>
              <input
                id="referrer-search"
                type="search"
                value={search}
                onChange={(event) => {
                  setSearch(event.target.value)
                  setLeaderboardPage(0)
                }}
                placeholder={t('referrals.placeholder')}
                className="min-h-control w-full border border-brand-border/35 bg-app-bg px-3 py-1.5 text-base text-content-primary placeholder:text-xs placeholder:text-content-tertiary focus:border-brand-peach/70 focus:outline-none max-lg:min-h-touch sm:text-xs"
              />
            </div>
          ) : null}
        </div>

        <div ref={tabPanel} role="tabpanel" id="referrals-panel" aria-labelledby={`referrals-${activeTab}`}>
          {activeTab === 'leaderboard' ? (
            leaderboardQuery.isLoading ? (
              <Panel className="p-6">
                <LoadingState rows={5} />
              </Panel>
            ) : leaderboardQuery.isError ? (
              <Panel className="p-6">
                <ErrorState
                  title={t('referrals.ranking.unavailable')}
                  message={error(leaderboardQuery.error, t('referrals.ranking.error'))}
                  onRetry={() => {
                    void leaderboardQuery.refetch()
                  }}
                />
              </Panel>
            ) : !leaderboardData || leaderboardData.items.length === 0 ? (
              <Panel>
                <EmptyState
                  title={t('referrals.ranking.empty')}
                  message={search.trim() ? t('referrals.ranking.noMatches') : t('referrals.ranking.onboarding')}
                />
              </Panel>
            ) : (
              <Panel>
                <div className="overflow-x-auto [overflow-wrap:normal]">
                  <table className="w-full text-start text-sm">
                    <caption className="sr-only">{t('referrals.ranking.caption')}</caption>
                    <thead className="border-b border-brand-border/25 text-xs text-content-tertiary">
                      <tr>
                        <th scope="col" className="px-4 py-3 text-start">
                          {t('referrals.rank')}
                        </th>
                        <th scope="col" className="px-4 py-3 text-start">
                          {t('referrals.referrer')}
                        </th>
                        <th scope="col" className="px-4 py-3 text-start">
                          {t('referrals.badge')}
                        </th>
                        <th scope="col" className="px-4 py-3 text-start">
                          {t('referrals.codes')}
                        </th>
                        <th scope="col" className="px-4 py-3 text-end text-positive">
                          {t('referrals.active')}
                        </th>
                        <th scope="col" className="px-4 py-3 text-end">
                          {t('referrals.total')}
                        </th>
                        <th scope="col" className="px-4 py-3 text-end">
                          {t('referrals.ranked')}
                        </th>
                        <th scope="col" className="px-4 py-3 text-end">
                          {t('referrals.latest')}
                        </th>
                      </tr>
                    </thead>
                    <tbody>
                      {leaderboardData.items.map((row) => (
                        <tr
                          key={row.tradingAccount}
                          className="border-b border-brand-border/15 last:border-0 hover:bg-surface-raised/40"
                        >
                          <td className="px-4 py-3 font-mono text-xs text-content-secondary tabular-nums">
                            #{fmt.number(row.rank)}
                          </td>
                          <td className="px-4 py-3">
                            <div className="flex flex-wrap items-center gap-2">
                              <TraderIdentity
                                address={row.tradingAccount}
                                discordUsername={row.discordUsername}
                                to={`/wallets/${row.tradingAccount}?tab=referrals`}
                              />
                              {row.partnerLabel ? (
                                <StatusPill tone="live" label={row.partnerLabel} />
                              ) : row.hasPartnerCode ? (
                                <StatusPill tone="live" label={t('referrals.partner')} />
                              ) : null}
                            </div>
                          </td>
                          <td className="whitespace-nowrap px-4 py-3">
                            <CurrentBadge tier={row.currentTier ?? undefined} loading={false} unavailable={false} />
                          </td>
                          <td className="px-4 py-3">
                            <div className="flex flex-wrap items-center gap-1.5">
                              {row.codes.map((code) => (
                                <span
                                  dir="ltr"
                                  key={code}
                                  className="inline-flex items-center gap-1 border border-brand-border/25 bg-app-bg px-2 py-0.5 font-mono text-xs text-content-primary"
                                >
                                  {code}
                                  <CopyButton value={code} />
                                </span>
                              ))}
                            </div>
                          </td>
                          <td className="px-4 py-3 text-end font-mono font-semibold text-positive tabular-nums">
                            {fmt.number(row.activeReferredCount)}
                          </td>
                          <td className="px-4 py-3 text-end font-mono text-content-primary tabular-nums">
                            {fmt.number(row.referredCount)}
                          </td>
                          <td className="px-4 py-3 text-end font-mono text-content-secondary tabular-nums">
                            {fmt.number(row.rankedReferredCount)}
                          </td>
                          <td className="whitespace-nowrap px-4 py-3 text-end font-mono text-xs text-content-tertiary">
                            {row.latestReferralAt ? fmt.formatUtc(row.latestReferralAt) : '—'}
                          </td>
                        </tr>
                      ))}
                    </tbody>
                  </table>
                </div>
                <ReferralPagination
                  page={leaderboardPage}
                  total={leaderboardData.total}
                  onChange={setLeaderboardPage}
                />
              </Panel>
            )
          ) : recentQuery.isLoading ? (
            <Panel className="p-6">
              <LoadingState rows={5} />
            </Panel>
          ) : recentQuery.isError ? (
            <Panel className="p-6">
              <ErrorState
                title={t('referrals.connections.unavailable')}
                message={error(recentQuery.error, t('referrals.connections.error'))}
                onRetry={() => {
                  void recentQuery.refetch()
                }}
              />
            </Panel>
          ) : !recentData || recentData.items.length === 0 ? (
            <Panel>
              <EmptyState title={t('referrals.connections.empty')} message={t('referrals.connections.onboarding')} />
            </Panel>
          ) : (
            <Panel>
              <div className="overflow-x-auto [overflow-wrap:normal]">
                <table className="w-full text-start text-sm">
                  <caption className="sr-only">{t('referrals.connections.caption')}</caption>
                  <thead className="border-b border-brand-border/25 text-xs text-content-tertiary">
                    <tr>
                      <th scope="col" className="px-4 py-3 text-start">
                        {t('referrals.referred')}
                      </th>
                      <th scope="col" className="px-4 py-3 text-start">
                        {t('referrals.status')}
                      </th>
                      <th scope="col" className="px-4 py-3 text-start">
                        {t('referrals.by')}
                      </th>
                      <th scope="col" className="px-4 py-3 text-start">
                        {t('referrals.code')}
                      </th>
                      <th scope="col" className="px-4 py-3 text-end">
                        {t('referrals.verified')}
                      </th>
                    </tr>
                  </thead>
                  <tbody>
                    {recentData.items.map((item) => (
                      <tr
                        key={`${item.refereeTradingAccount}-${item.code}`}
                        className="border-b border-brand-border/15 last:border-0 hover:bg-surface-raised/40"
                      >
                        <td className="px-4 py-3">
                          <div className="flex flex-wrap items-center gap-2 whitespace-nowrap">
                            <TraderIdentity
                              address={item.refereeTradingAccount}
                              discordUsername={item.refereeDiscordUsername}
                              to={`/wallets/${item.refereeTradingAccount}?tab=referrals`}
                            />
                            {item.refereeTier ? (
                              <CurrentBadge tier={item.refereeTier} loading={false} unavailable={false} />
                            ) : null}
                          </div>
                        </td>
                        <td className="px-4 py-3">
                          <StatusPill
                            tone={item.refereeHasTraded ? 'live' : 'ready'}
                            label={item.refereeHasTraded ? t('referrals.traded') : t('referrals.signed')}
                          />
                        </td>
                        <td className="px-4 py-3">
                          <div className="flex flex-wrap items-center gap-2 whitespace-nowrap">
                            <TraderIdentity
                              address={item.referrerTradingAccount}
                              discordUsername={item.referrerDiscordUsername}
                              to={`/wallets/${item.referrerTradingAccount}?tab=referrals`}
                            />
                            {item.referrerPartnerLabel ? (
                              <StatusPill tone="live" label={item.referrerPartnerLabel} />
                            ) : item.referrerTier ? (
                              <CurrentBadge tier={item.referrerTier} loading={false} unavailable={false} />
                            ) : null}
                          </div>
                        </td>
                        <td className="px-4 py-3 font-mono text-xs text-content-primary">
                          <bdi dir="ltr">{item.code}</bdi>
                        </td>
                        <td className="whitespace-nowrap px-4 py-3 text-end font-mono text-xs text-content-tertiary">
                          {fmt.formatUtc(item.assignedAt)}
                        </td>
                      </tr>
                    ))}
                  </tbody>
                </table>
              </div>
              <ReferralPagination page={recentPage} total={recentData.total} onChange={setRecentPage} />
            </Panel>
          )}
        </div>
      </section>
    </div>
  )
}
