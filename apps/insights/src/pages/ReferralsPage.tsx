import { useState } from 'react'
import { Link } from 'react-router-dom'
import {
  useRecentReferrals,
  useReferralsLeaderboard,
  useReferralsOverview,
} from '../api/referrals'
import { AffiliateLinkPanel } from '../components/AffiliateLinkPanel'
import { CopyButton } from '../components/ActionButtons'
import { DataFreshnessBanner } from '../components/DataFreshnessBanner'
import { SlidingGroup } from '../components/SlidingGroup'
import { StatusPill } from '../components/StatusPill'
import { TraderIdentity } from '../components/TraderIdentity'
import { EmptyState, ErrorState, LoadingState, Panel } from '../components/ui'
import { CurrentBadge } from '../divisions/CurrentBadge'
import { usePanelSlide } from '../hooks/usePanelSlide'
import { useProtocolContext } from '../hooks/useProtocolContext'
import { resolvePerpsChain } from '../utils/chain'
import { formatUtc } from '../utils/format'

const PAGE_SIZE = 25

export function ReferralsPage() {
  const protocol = useProtocolContext()
  const chain = resolvePerpsChain(protocol.chainId)
  const [activeTab, setActiveTab] = useState<'leaderboard' | 'recent'>('leaderboard')
  const [search, setSearch] = useState('')
  const [leaderboardPage, setLeaderboardPage] = useState(0)
  const [recentPage, setRecentPage] = useState(0)
  const tabPanel = usePanelSlide(activeTab === 'leaderboard' ? 0 : 1)

  const overviewQuery = useReferralsOverview()
  const leaderboardQuery = useReferralsLeaderboard({
    limit: PAGE_SIZE,
    offset: leaderboardPage * PAGE_SIZE,
    q: search,
  })
  const recentQuery = useRecentReferrals({
    limit: PAGE_SIZE,
    offset: recentPage * PAGE_SIZE,
  })

  const overview = overviewQuery.data
  const leaderboardData = leaderboardQuery.data
  const recentData = recentQuery.data
  const discontinued = overview?.divisionsDiscontinued ?? chain.isTestnet

  return (
    <div className="space-y-6 sm:space-y-8">
      <DataFreshnessBanner
        networkName={chain.name}
        isTestnet={chain.isTestnet}
        releaseVersion={protocol.releaseVersion}
        blockNumber={protocol.blockNumber}
        observedAt={protocol.observedAt}
        tone={overviewQuery.isError ? 'degraded' : 'live'}
        statusLabel={
          overviewQuery.isError
            ? 'Referral telemetry degraded'
            : discontinued
              ? 'Sepolia archive & staging'
              : 'Live verified attributions'
        }
        note="Only cryptographically verified (assigned) Trading Account connections are published"
      />

      <section className="border border-brand-border/25 bg-surface-panel p-5 sm:p-6">
        <div className="flex flex-col justify-between gap-4 sm:flex-row sm:items-end">
          <div>
            <p className="text-xs font-semibold uppercase tracking-[0.16em] text-brand-peach">
              Plether Referral Program
            </p>
            <h1 className="mt-1 text-2xl font-bold tracking-tight sm:text-3xl">
              Silver+ Affiliates &amp; Verified Referrals
            </h1>
            <p className="mt-2 max-w-2xl text-sm leading-6 text-content-secondary">
              Traders who earn the Silver division badge (or approved partners) can share links
              across <span className="text-content-primary">plether.com</span>,{' '}
              <span className="text-content-primary">app.plether.com</span>, and{' '}
              <span className="text-content-primary">insights.plether.com</span>. When a new user
              connects a wallet and signs Terms, the connection is verified and permanently
              displayed here.
            </p>
          </div>
          <div className="flex flex-wrap items-center gap-3 text-xs font-semibold">
            <Link to="/divisions" className="text-brand-peach hover:underline">
              Live Divisions →
            </Link>
            <Link to="/methodology" className="text-content-secondary hover:text-brand-peach hover:underline">
              Divisions rules
            </Link>
          </div>
        </div>

        {discontinued ? (
          <div className="mt-4 flex flex-wrap items-center justify-between gap-3 border border-brand-peach/35 bg-brand-peach/5 px-4 py-3 text-xs text-content-secondary">
            <p>
              Arbitrum Sepolia Divisions has been archived; no new Silver badges are awarded on
              Sepolia. Archived Week 9 Silver+ holders and partner codes remain active for testnet
              verification.
            </p>
            <a
              href="https://insights.plether.com/referrals"
              className="shrink-0 font-semibold text-brand-peach hover:underline"
            >
              Open Mainnet Referrals ↗
            </a>
          </div>
        ) : null}

        <dl className="mt-5 grid gap-4 border-t border-brand-border/20 pt-5 sm:grid-cols-2 lg:grid-cols-4">
          <div>
            <dt className="text-xs text-content-tertiary">Active Referrers</dt>
            <dd className="mt-1.5 font-mono text-xl font-semibold text-content-primary">
              {overview ? overview.totalReferrers.toLocaleString() : overviewQuery.isError ? 'Unavailable' : '…'}
            </dd>
          </div>
          <div>
            <dt className="text-xs text-content-tertiary">Active Referred Traders</dt>
            <dd className="mt-1.5 font-mono text-xl font-semibold text-positive">
              {overview ? overview.activeReferredTraders.toLocaleString() : overviewQuery.isError ? 'Unavailable' : '…'}
            </dd>
            <p className="mt-0.5 text-xs text-content-tertiary">Primary ranking metric</p>
          </div>
          <div>
            <dt className="text-xs text-content-tertiary">Total Verified Signups</dt>
            <dd className="mt-1.5 font-mono text-xl font-semibold text-brand-peach">
              {overview ? overview.totalReferredWallets.toLocaleString() : overviewQuery.isError ? 'Unavailable' : '…'}
            </dd>
          </div>
          <div>
            <dt className="text-xs text-content-tertiary">Silver+ Eligible Traders</dt>
            <dd className="mt-1.5 font-mono text-xl font-semibold text-content-primary">
              {overview ? overview.silverEligibleWallets.toLocaleString() : overviewQuery.isError ? 'Unavailable' : '…'}
            </dd>
          </div>
        </dl>
      </section>

      <AffiliateLinkPanel chainId={protocol.chainId} />

      <section aria-label="Public Referral Network" className="space-y-4">
        <div className="flex flex-col justify-between gap-3 sm:flex-row sm:items-center">
          <SlidingGroup role="tablist" aria-label="Referral views" className="flex shrink-0 items-center gap-1.5">
            <button
              type="button"
              role="tab"
              aria-selected={activeTab === 'leaderboard'}
              onClick={() => { setActiveTab('leaderboard') }}
              className={`min-h-control min-w-touch cursor-pointer whitespace-nowrap border px-3 py-1.5 text-xs font-semibold transition-colors max-lg:min-h-touch ${
                activeTab === 'leaderboard'
                  ? 'border-transparent text-brand-peach'
                  : 'border-brand-border/35 text-content-secondary hover:border-brand-peach/50 hover:text-content-primary'
              }`}
            >
              Top Referrers
            </button>
            <button
              type="button"
              role="tab"
              aria-selected={activeTab === 'recent'}
              onClick={() => { setActiveTab('recent') }}
              className={`min-h-control min-w-touch cursor-pointer whitespace-nowrap border px-3 py-1.5 text-xs font-semibold transition-colors max-lg:min-h-touch ${
                activeTab === 'recent'
                  ? 'border-transparent text-brand-peach'
                  : 'border-brand-border/35 text-content-secondary hover:border-brand-peach/50 hover:text-content-primary'
              }`}
            >
              Recent Connections
            </button>
          </SlidingGroup>

          {activeTab === 'leaderboard' ? (
            <div className="w-full shrink-0 sm:w-56 sm:max-w-56">
              <label htmlFor="referrer-search" className="sr-only">
                Search referrers
              </label>
              <input
                id="referrer-search"
                type="search"
                value={search}
                onChange={(event) => {
                  setSearch(event.target.value)
                  setLeaderboardPage(0)
                }}
                placeholder="Search wallet, @handle, or code"
                className="min-h-control w-full border border-brand-border/35 bg-app-bg px-3 py-1.5 text-base text-content-primary placeholder:text-xs placeholder:text-content-tertiary focus:border-brand-peach/70 focus:outline-none max-lg:min-h-touch sm:text-xs"
              />
            </div>
          ) : null}
        </div>

        <div ref={tabPanel} role="tabpanel">
        {activeTab === 'leaderboard' ? (
          leaderboardQuery.isLoading ? (
            <Panel className="p-6">
              <LoadingState rows={5} />
            </Panel>
          ) : leaderboardQuery.isError ? (
            <Panel className="p-6">
              <ErrorState
                title="Leaderboard unavailable"
                message="Could not load referral rankings right now."
                onRetry={() => { void leaderboardQuery.refetch() }}
              />
            </Panel>
          ) : !leaderboardData || leaderboardData.items.length === 0 ? (
            <Panel>
              <EmptyState
                title="No referrers found"
                message={
                  search.trim()
                    ? 'No referrers matched your search query.'
                    : 'Silver+ traders and partners who generate affiliate codes will appear here.'
                }
              />
            </Panel>
          ) : (
            <Panel>
              <div className="overflow-x-auto">
                <table className="w-full text-left text-sm">
                  <caption className="sr-only">
                    Top referrers ranked by active referred traders
                  </caption>
                  <thead className="border-b border-brand-border/25 text-xs text-content-tertiary">
                    <tr>
                      <th scope="col" className="px-4 py-3">Rank</th>
                      <th scope="col" className="px-4 py-3">Referrer</th>
                      <th scope="col" className="px-4 py-3">Badge</th>
                      <th scope="col" className="px-4 py-3">Code(s)</th>
                      <th scope="col" className="px-4 py-3 text-right text-positive">Active Traders</th>
                      <th scope="col" className="px-4 py-3 text-right">Total Signups</th>
                      <th scope="col" className="px-4 py-3 text-right">Divisions Ranked</th>
                      <th scope="col" className="px-4 py-3 text-right">Latest Referral</th>
                    </tr>
                  </thead>
                  <tbody>
                    {leaderboardData.items.map((row) => (
                      <tr
                        key={row.tradingAccount}
                        className="border-b border-brand-border/15 last:border-0 hover:bg-surface-raised/40"
                      >
                        <td className="px-4 py-3 font-mono text-xs text-content-secondary tabular-nums">
                          #{row.rank}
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
                              <StatusPill tone="live" label="Partner" />
                            ) : null}
                          </div>
                        </td>
                        <td className="px-4 py-3">
                          <CurrentBadge
                            tier={row.currentTier ?? undefined}
                            loading={false}
                            unavailable={false}
                          />
                        </td>
                        <td className="px-4 py-3">
                          <div className="flex flex-wrap items-center gap-1.5">
                            {row.codes.map((code) => (
                              <span
                                key={code}
                                className="inline-flex items-center gap-1 border border-brand-border/25 bg-app-bg px-2 py-0.5 font-mono text-xs text-content-primary"
                              >
                                {code}
                                <CopyButton value={code} />
                              </span>
                            ))}
                          </div>
                        </td>
                        <td className="px-4 py-3 text-right font-mono font-semibold text-positive tabular-nums">
                          {row.activeReferredCount.toLocaleString()}
                        </td>
                        <td className="px-4 py-3 text-right font-mono text-content-primary tabular-nums">
                          {row.referredCount.toLocaleString()}
                        </td>
                        <td className="px-4 py-3 text-right font-mono text-content-secondary tabular-nums">
                          {row.rankedReferredCount.toLocaleString()}
                        </td>
                        <td className="px-4 py-3 text-right font-mono text-xs text-content-tertiary">
                          {row.latestReferralAt ? formatUtc(row.latestReferralAt) : '—'}
                        </td>
                      </tr>
                    ))}
                  </tbody>
                </table>
              </div>
              {leaderboardData.total > PAGE_SIZE ? (
                <div className="flex items-center justify-between border-t border-brand-border/20 px-4 py-3 text-xs text-content-secondary">
                  <span>
                    Showing {leaderboardPage * PAGE_SIZE + 1}–
                    {Math.min((leaderboardPage + 1) * PAGE_SIZE, leaderboardData.total)} of{' '}
                    {leaderboardData.total}
                  </span>
                  <div className="flex items-center gap-2">
                    <button
                      type="button"
                      disabled={leaderboardPage === 0}
                      onClick={() => { setLeaderboardPage((p) => Math.max(0, p - 1)) }}
                      className="border border-brand-border/30 px-2.5 py-1 font-semibold hover:border-brand-peach disabled:opacity-40"
                    >
                      Previous
                    </button>
                    <button
                      type="button"
                      disabled={(leaderboardPage + 1) * PAGE_SIZE >= leaderboardData.total}
                      onClick={() => { setLeaderboardPage((p) => p + 1) }}
                      className="border border-brand-border/30 px-2.5 py-1 font-semibold hover:border-brand-peach disabled:opacity-40"
                    >
                      Next
                    </button>
                  </div>
                </div>
              ) : null}
            </Panel>
          )
        ) : recentQuery.isLoading ? (
          <Panel className="p-6">
            <LoadingState rows={5} />
          </Panel>
        ) : recentQuery.isError ? (
          <Panel className="p-6">
            <ErrorState
              title="Recent connections unavailable"
              message="Could not load recent referral connections right now."
              onRetry={() => { void recentQuery.refetch() }}
            />
          </Panel>
        ) : !recentData || recentData.items.length === 0 ? (
          <Panel>
            <EmptyState
              title="No verified connections yet"
              message="Verified permanent referral connections will appear here as new users onboard and sign Terms."
            />
          </Panel>
        ) : (
          <Panel>
            <div className="overflow-x-auto">
              <table className="w-full text-left text-sm">
                <caption className="sr-only">Recent verified referral connections</caption>
                <thead className="border-b border-brand-border/25 text-xs text-content-tertiary">
                  <tr>
                    <th scope="col" className="px-4 py-3">Referred Trader</th>
                    <th scope="col" className="px-4 py-3">Status</th>
                    <th scope="col" className="px-4 py-3">Referred By</th>
                    <th scope="col" className="px-4 py-3">Code</th>
                    <th scope="col" className="px-4 py-3 text-right">Verified At</th>
                  </tr>
                </thead>
                <tbody>
                  {recentData.items.map((item) => (
                    <tr
                      key={`${item.refereeTradingAccount}-${item.code}`}
                      className="border-b border-brand-border/15 last:border-0 hover:bg-surface-raised/40"
                    >
                      <td className="px-4 py-3">
                        <div className="flex flex-wrap items-center gap-2">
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
                          label={item.refereeHasTraded ? 'Active Trader' : 'Signed Terms'}
                        />
                      </td>
                      <td className="px-4 py-3">
                        <div className="flex flex-wrap items-center gap-2">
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
                        {item.code}
                      </td>
                      <td className="px-4 py-3 text-right font-mono text-xs text-content-tertiary">
                        {formatUtc(item.assignedAt)}
                      </td>
                    </tr>
                  ))}
                </tbody>
              </table>
            </div>
            {recentData.total > PAGE_SIZE ? (
              <div className="flex items-center justify-between border-t border-brand-border/20 px-4 py-3 text-xs text-content-secondary">
                <span>
                  Showing {recentPage * PAGE_SIZE + 1}–
                  {Math.min((recentPage + 1) * PAGE_SIZE, recentData.total)} of{' '}
                  {recentData.total}
                </span>
                <div className="flex items-center gap-2">
                  <button
                    type="button"
                    disabled={recentPage === 0}
                    onClick={() => { setRecentPage((p) => Math.max(0, p - 1)) }}
                    className="border border-brand-border/30 px-2.5 py-1 font-semibold hover:border-brand-peach disabled:opacity-40"
                  >
                    Previous
                  </button>
                  <button
                    type="button"
                    disabled={(recentPage + 1) * PAGE_SIZE >= recentData.total}
                    onClick={() => { setRecentPage((p) => p + 1) }}
                    className="border border-brand-border/30 px-2.5 py-1 font-semibold hover:border-brand-peach disabled:opacity-40"
                  >
                    Next
                  </button>
                </div>
              </div>
            ) : null}
          </Panel>
        )}
        </div>
      </section>
    </div>
  )
}
