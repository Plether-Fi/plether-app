import { Link, useParams, useSearchParams } from 'react-router-dom'
import { MOCK_USDC } from '../competitionRules'
import { useWalletReferrals } from '../api/referrals'
import { useMessages } from '../i18n/divisionWallet'
import { englishMessages as sharing } from '../i18n/sharing'
import { ArbiscanButton, CopyButton } from '../components/ActionButtons'
import { AddressAvatar } from '../components/AddressAvatar'
import {
  PageBreadcrumbBar,
  WalletPerspectiveSwitcher,
} from '../components/PageBreadcrumbBar'
import { ShareCardModal, type ShareCardOption } from '../components/ShareCardModal'
import { StatusPill } from '../components/StatusPill'
import { EmptyState, ErrorState, LoadingState, Panel, Pnl } from '../components/ui'
import { WalletMetric as Metric } from '../components/WalletMetric'
import { CurrentBadge } from '../divisions/CurrentBadge'
import { historyTierId } from '../divisions/rules'
import { SharedSelection } from '../components/SharedSelection'
import { liveDivision, publishedDivision, weekId } from '../share/divisions'
import { useDivisions, useDivisionsHistory, useLiveDivisions } from '../divisions/query'
import {
  computeLiveTierProjection,
  useDivisionsWalletContext,
  type DivisionsWeekContext,
} from '../divisions/walletContext'
import { isWalletAddress, shortAddress } from '../utils/format'

// A fixed Monday through Friday keeps the FX session order independent of the
// viewer's first day of week, local clock and daylight-saving transitions.
const sessionDays = [1, 2, 3, 4, 5].map(day => new Date(Date.UTC(2024, 0, day)))
const metricGrid = 'grid grid-cols-1 gap-px bg-brand-border/15 sm:grid-cols-2 [&>div]:row-span-2 [&>div]:grid [&>div]:grid-rows-subgrid [&>div]:bg-surface-panel'

function Rank({ rank, total }: { rank: number | null; total?: number | null }) {
  const { t, rich, fmt } = useMessages()
  if (rank == null) return '—'
  if (total == null) return '#' + fmt.number(rank)
  return rich('divisionWallet.rank', {
    rank,
    total: <span className="font-mono text-xs font-normal text-content-tertiary">
      {t('divisionWallet.rankOf', { count: total })}
    </span>,
  })
}

function FxSessionStrip({
  weekdays,
  activeDays,
}: {
  weekdays?: [boolean, boolean, boolean, boolean, boolean]
  activeDays: number
}) {
  const { t, fmt } = useMessages()
  const counts = { active: activeDays, total: sessionDays.length }
  if (!weekdays) {
    return (
      <span className="font-mono text-sm font-semibold text-content-primary">
        {fmt.ltr(t('divisionWallet.sessions.count', counts))}
      </span>
    )
  }
  // Some locales use the full weekday even for the short form. Keep the
  // five chips together and always announce the complete weekday below.
  const short = sessionDays.map(date => fmt.date(date, { weekday: 'short' }))
  const narrow = short.some(day => day.length > 3)
  return (
    <div className="space-y-1.5">
      <div className="grid max-w-fit grid-cols-5 gap-1" role="group" aria-label={t('divisionWallet.sessions.label', counts)}>
        {sessionDays.map((date, index) => {
          const day = narrow ? fmt.date(date, { weekday: 'narrow' }) : short[index]
          const active = weekdays[index]
          return (
            <span
              key={date.getUTCDay()}
              role="img"
              aria-label={t(active ? 'divisionWallet.sessions.active' : 'divisionWallet.sessions.inactive', {
                day: fmt.date(date, { weekday: 'long' }),
              })}
              className={`whitespace-nowrap border px-1 py-0.5 text-center font-mono text-2xs font-semibold uppercase lg:max-xl:px-0.5 ${
                active
                  ? 'border-positive/50 bg-positive/15 text-positive'
                  : 'border-brand-border/25 bg-app-bg text-content-tertiary'
              }`}
            >
              {day}
            </span>
          )
        })}
      </div>
      <p className="font-mono text-xs text-content-tertiary">{fmt.ltr(t('divisionWallet.sessions.summary', counts))}</p>
    </div>
  )
}

function LoadingInlineBadge({ label }: { label: string }) {
  return (
    <span
      role="status"
      aria-live="polite"
      className="inline-flex items-center gap-1.5 border border-brand-peach/35 bg-brand-peach/10 px-2 py-0.5 font-mono text-xs font-medium text-brand-peach"
    >
      <span className="h-1.5 w-1.5 animate-pulse rounded-full bg-brand-peach" aria-hidden="true" />
      {label}
    </span>
  )
}

function CutoffContextSkeleton({ mode }: { mode: 'live' | 'published' }) {
  const { t } = useMessages()
  return (
    <div className="grid gap-4 lg:grid-cols-2" aria-busy="true">
      <Panel>
        <div className="flex flex-wrap items-center justify-between gap-2 border-b border-brand-border/15 px-5 py-3">
          <span className="text-xs font-semibold uppercase tracking-wider text-content-tertiary">
            {mode === 'live' ? t('divisionWallet.bridge.live') : t('divisionWallet.bridge.published')}
          </span>
          <LoadingInlineBadge label={t('divisionWallet.bridge.loading')} />
        </div>
        <LoadingState rows={2} />
      </Panel>
      <Panel>
        <div className="flex flex-wrap items-center justify-between gap-2 border-b border-brand-border/15 px-5 py-3">
          <span className="text-xs font-semibold uppercase tracking-wider text-content-tertiary">
            {t('divisionWallet.bridge.position', { mode })}
          </span>
          <LoadingInlineBadge label={t('divisionWallet.bridge.snapshot')} />
        </div>
        <LoadingState rows={2} />
      </Panel>
    </div>
  )
}

function CutoffContextBlock({
  context,
  mode,
}: {
  context: DivisionsWeekContext
  mode: 'live' | 'published'
}) {
  const { t, rich, fmt } = useMessages()
  const isMockUsdc = context.assetSymbol === 'USDC'
  const assetKind = isMockUsdc ? 'mock' : undefined
  const bridge = context.equityBridge
  const snap = context.cutoffSnapshot
  const pos = snap?.hasPosition ? snap.position : null
  const symbol = isMockUsdc ? MOCK_USDC : context.assetSymbol
  const side = pos ? t('analytics.positionDirection', { side: pos.side }) : null
  const cutoff = fmt.block(context.cutoffBlock)
  const netFlow =
    bridge != null
      ? BigInt(bridge.depositsAssets) - BigInt(bridge.withdrawalsAssets)
      : BigInt(context.activity.depositsAssets) - BigInt(context.activity.withdrawalsAssets)

  return (
    <div className="grid gap-4 lg:grid-cols-2">
      {/* Equity Accounting Bridge & Week Activity */}
      <Panel>
        <div className="flex flex-wrap items-center justify-between gap-2 border-b border-brand-border/15 px-5 py-3">
          <span className="text-xs font-semibold uppercase tracking-wider text-content-tertiary">
            {mode === 'live' ? t('divisionWallet.bridge.live') : t('divisionWallet.bridge.published')}
          </span>
          <span dir="ltr" className="font-mono text-xs text-content-tertiary">
            #{fmt.block(context.baselineBlock)} → #{cutoff}
          </span>
        </div>

        {bridge ? (
          <dl className={metricGrid}>
            <Metric label={t('divisionWallet.bridge.start')}>
              {fmt.formatAssets(bridge.startingEquityAssets, symbol)}
            </Metric>
            <Metric label={t('divisionWallet.bridge.funding')}>
              <Pnl value={netFlow.toString()} assetKind={assetKind} />
            </Metric>
            <Metric label={t('divisionWallet.bridge.adjusted')}>
              {fmt.formatAssets(bridge.adjustedEquityAssets, symbol)}
            </Metric>
            <Metric label={t('divisionWallet.bridge.equity', { mode })}>
              {fmt.formatAssets(bridge.cutoffEquityAssets, symbol)}
            </Metric>
          </dl>
        ) : (
          <div className="px-5 py-3 text-xs text-content-secondary">
            {rich('divisionWallet.bridge.unavailable', {
              release: <bdi dir="ltr" className="font-mono text-content-primary">{context.releaseVersion}</bdi>,
            })}
          </div>
        )}

        <div className="border-t border-brand-border/15 bg-app-bg/40 px-5 py-3">
          <div className="flex flex-wrap items-center justify-between gap-x-4 gap-y-1 font-mono text-xs">
            <span className="text-content-tertiary">
              {rich('divisionWallet.bridge.activity', {
                fills: <strong className="text-content-primary">
                  {t('divisionWallet.bridge.fills', { count: context.activity.tradesCount })}
                </strong>,
                opened: context.activity.opensCount,
                closed: context.activity.closesCount,
                liquidations: context.activity.liquidationsCount,
              })}
            </span>
            <span className="text-content-secondary">
              {rich('divisionWallet.bridge.volume', {
                volume: <strong className="text-content-primary">{fmt.formatCompactAssets(context.activity.volumeAssets, symbol)}</strong>,
                pnl: <Pnl value={context.activity.realizedPnlAssets} assetKind={assetKind} />,
              })}
            </span>
          </div>
        </div>
      </Panel>

      {/* Exact Wallet Balance & Position at Cutoff Moment */}
      <Panel>
        <div className="flex flex-wrap items-center justify-between gap-2 border-b border-brand-border/15 px-5 py-3">
          <span className="text-xs font-semibold uppercase tracking-wider text-content-tertiary">
            {t('divisionWallet.bridge.position', { mode })}
          </span>
          {snap ? (
            pos ? (
              <StatusPill
                tone={pos.liquidatable ? 'blocked' : 'live'}
                label={t('divisionWallet.position.open', { side, mode })}
              />
            ) : (
              <StatusPill tone="ready" label={t('divisionWallet.position.flat', { mode })} />
            )
          ) : (
            <StatusPill tone="unknown" label={t('divisionWallet.position.unavailable')} />
          )}
        </div>

        {snap ? (
          <>
            <dl className={metricGrid}>
              <Metric label={t('divisionWallet.position.balance')}>
                {fmt.formatAssets(snap.settlementBalanceAssets, symbol)}
              </Metric>
              <Metric label={t('divisionWallet.position.free')}>
                {fmt.formatAssets(snap.freeSettlementAssets, symbol)}
              </Metric>
              {pos ? (
                <>
                  <Metric label={t('divisionWallet.position.size')}>
                    <span className={pos.side === 'short' ? 'text-chart-violet' : 'text-chart-blue'}>
                      {side}
                    </span>{' '}
                    · {fmt.ltr(fmt.formatPlxyQuantity(pos.size))}
                  </Metric>
                  <Metric label={t('divisionWallet.position.entry')}>{fmt.formatPrice(pos.entryPrice)}</Metric>
                  <Metric label={t('divisionWallet.position.locked')}>
                    {fmt.formatAssets(pos.marginAssets, symbol)}
                  </Metric>
                  <Metric label={t('divisionWallet.position.unrealized')}>
                    <Pnl value={pos.unrealizedPnlAssets} assetKind={assetKind} />
                  </Metric>
                </>
              ) : (
                <>
                  <Metric label={t('divisionWallet.position.margin')}>
                    {fmt.formatAssets(snap.activePositionMarginAssets, symbol)}
                  </Metric>
                  <Metric label={t('divisionWallet.position.claims')}>
                    {snap.pendingCarryAssets !== '0'
                      ? t('divisionWallet.position.carry', {
                          claims: fmt.formatAssets(snap.traderClaimBalanceAssets, symbol),
                          carry: fmt.formatCompactAssets(snap.pendingCarryAssets, symbol),
                        })
                      : fmt.formatAssets(snap.traderClaimBalanceAssets, symbol)}
                  </Metric>
                </>
              )}
            </dl>
            <div className="border-t border-brand-border/15 bg-app-bg/40 px-5 py-2.5 font-mono text-xs text-content-tertiary">
              {t('divisionWallet.position.state', {
                contract: 'CfdEngineAccountLens', block: cutoff, time: fmt.formatUtc(context.cutoffAt),
              })}
            </div>
          </>
        ) : (
          <div className="p-5 text-xs text-content-secondary">
            {t('divisionWallet.position.missing', { block: cutoff })}
          </div>
        )}
      </Panel>
    </div>
  )
}

function TraderDetails({ address }: { address: string }) {
  const { t, rich, fmt } = useMessages()
  const tier = (value: string) => t('results.tier', { tier: value })
  const liveQuery = useLiveDivisions()
  const [params] = useSearchParams()
  const requested = params.get('card')
  const week = params.get('week')
  const pinned = requested === 'published' && week != null
  const latest = useDivisions()
  const saved = useDivisionsHistory(week, pinned)
  const publicationQuery = pinned ? saved : latest
  const contextQuery = useDivisionsWalletContext(address)

  const live = liveQuery.data?.status === 'ready' ? liveQuery.data : null
  const walletReferralsQuery = useWalletReferrals(address, { limit: 5, offset: 0 })
  const walletReferrals = walletReferralsQuery.data
  const publication = pinned ? saved.data?.publication : latest.data
  const walletContext = contextQuery.data
  const lowerAddress = address.toLowerCase()

  const current = live?.standings?.find((row) => row.address.toLowerCase() === lowerAddress)
  const awarded = publication?.standings.find((row) => row.address.toLowerCase() === lowerAddress)
  const handle =
    current?.discordUsername ??
    awarded?.displayName ??
    walletContext?.identity.discordUsername ??
    null
  const traderLabel = handle ? `@${handle.replace(/^@/, '')}` : shortAddress(address)
  const notFound =
    live &&
    !current &&
    !awarded &&
    (walletContext?.history.length ?? 0) === 0 &&
    !liveQuery.isError &&
    !publicationQuery.isLoading &&
    !publicationQuery.isError &&
    !contextQuery.isLoading

  const liveProjection = computeLiveTierProjection(live?.standings, address)
  const isTraderOfTheWeek = Boolean(
    publication?.announcement.tradersOfTheWeek.some((a) => a.toLowerCase() === lowerAddress),
  )
  const isDiamondRoster = Boolean(
    publication?.announcement.diamondRoster.some((a) => a.toLowerCase() === lowerAddress),
  )

  const publishedRankedCount = publication
    ? publication.standings.filter((s) => s.rank != null).length
    : null

  const publishedContext = walletContext?.publishedWeek?.weekStart === weekId(publication?.week.startsAt)
    ? walletContext.publishedWeek : null
  const mockAward = (publication?.scoringRelease?.assetSymbol ?? publishedContext?.assetSymbol) === 'USDC'
  const liveCard = liveDivision(address, live, walletContext)
  const publishedCard = publishedDivision(address, publication, walletContext, pinned ? Number(week) : null)
  const shareCards: ShareCardOption[] = []
  if (liveCard) shareCards.push({ id: 'live', label: sharing.t('sharing.division.live'), data: liveCard })
  if (publishedCard) shareCards.push({ id: 'published', label: sharing.t('sharing.division.badge'), data: publishedCard })
  const selectedShare = shareCards.find(card => card.id === requested && card.data.kind === 'division' &&
    (week == null || String(card.data.weekStart) === week))

  const history = walletContext?.history ?? []
  const isStandingsLoading = liveQuery.isLoading || publicationQuery.isLoading
  const isContextLoading = contextQuery.isLoading
  const isAnyLoading = isStandingsLoading || isContextLoading

  return (
    <div className="space-y-6 wrap-anywhere sm:space-y-8">
      <PageBreadcrumbBar
        items={[
          { label: t('divisionWallet.nav.divisions'), to: '/divisions' },
          { label: t('divisionWallet.nav.live'), to: '/divisions' },
          { label: fmt.ltr(traderLabel) },
        ]}
        rightSlot={<WalletPerspectiveSwitcher address={address} active="divisions" />}
      />

      {/* Prominent Trader Header with Unmistakable Trading Account CTAs */}
      <header className="flex flex-col items-start justify-between gap-5 border border-brand-border/25 bg-surface-panel p-5 sm:flex-row sm:p-6">
        <div className="min-w-0 space-y-3">
          <div className="flex flex-wrap items-center gap-2">
            <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
              {t('divisionWallet.trader')}
            </p>
            {isAnyLoading ? (
              <LoadingInlineBadge
                label={
                  isStandingsLoading
                    ? t('divisionWallet.loading.standings')
                    : t('divisionWallet.loading.equity')
                }
              />
            ) : null}
            {isTraderOfTheWeek ? (
              <StatusPill tone="live" label={t('divisionWallet.traderOfWeek')} />
            ) : null}
            {isDiamondRoster ? (
              <StatusPill tone="ready" label={t('divisionWallet.diamond')} />
            ) : null}
          </div>

          <div className="flex items-center gap-3">
            <AddressAvatar address={address} size="detail" />
            <h1 dir="ltr" className="min-w-0 break-all text-3xl font-semibold sm:text-4xl">{traderLabel}</h1>
          </div>

          <div className="flex flex-wrap items-center gap-1.5">
            <p dir="ltr" className="break-all font-mono text-xs text-content-secondary sm:text-sm">
              {address}
            </p>
            <CopyButton value={address} />
            <ArbiscanButton kind="address" value={address} />
          </div>

          <div className="flex flex-wrap items-center gap-2.5 pt-1 max-xs:[&_a]:w-full max-xs:[&_a]:justify-center [&_a]:min-h-touch lg:[&_a]:min-h-control">
            <Link
              to={`/wallets/${address}`}
              className="inline-flex items-center gap-1.5 border primary-action px-4 py-2 text-xs font-semibold transition-colors"
            >
              {t('divisionWallet.account')}
            </Link>
            <Link
              to={`/wallets/${address}?tab=exposure`}
              className="inline-flex items-center gap-1.5 border border-brand-border/45 bg-app-bg px-4 py-2 text-xs font-semibold text-brand-peach transition-colors hover:border-brand-peach hover:bg-brand-peach/10"
            >
              {t('divisionWallet.exposure')}
            </Link>
            <Link
              to={`/wallets/${address}?tab=referrals`}
              className="inline-flex items-center gap-1.5 border border-brand-border/35 bg-app-bg px-4 py-2 text-xs font-semibold text-content-secondary transition-colors hover:border-brand-peach hover:text-brand-peach"
            >
              {t('divisionWallet.referrals', { count: walletReferrals?.affiliate.totalReferred ?? 0 })}
            </Link>
          </div>
          {walletReferrals?.referredBy ? (
            <p className="font-mono text-xs text-content-tertiary">
              {
                rich('divisionWallet.referredBy', {
                  referrer: <Link
                    to={`/wallets/${walletReferrals.referredBy.tradingAccount}?tab=referrals`}
                    className="font-semibold text-brand-peach hover:underline"
                  >
                    <bdi>{walletReferrals.referredBy.partnerLabel ??
                      (walletReferrals.referredBy.discordUsername
                        ? `@${walletReferrals.referredBy.discordUsername.replace(/^@/, '')}`
                        : shortAddress(walletReferrals.referredBy.tradingAccount))}</bdi>
                  </Link>,
                  code: <bdi dir="ltr">{walletReferrals.referredBy.code}</bdi>,
                })
              }
            </p>
          ) : null}
        </div>

        <div className="flex flex-wrap items-center justify-between gap-3 max-sm:w-full sm:flex-col sm:items-end">
          {shareCards.length > 0 ? (
            <ShareCardModal
              cards={shareCards}
              initialCardId={selectedShare?.id}
              referralCodes={walletReferrals?.affiliate.codes}
            />
          ) : null}
          <div className="flex flex-col items-start gap-1.5 sm:items-end">
            <p className="text-xs text-content-tertiary">{pinned ? t('divisionWallet.badge.awarded') : t('divisionWallet.badge.current')}</p>
            <CurrentBadge
              tier={awarded?.tier}
              loading={publicationQuery.isLoading}
              unavailable={publicationQuery.isError && !publication}
            />
            {awarded?.tier && ['Silver', 'Gold', 'Platinum', 'Diamond'].includes(awarded.tier) ? (
              <Link
                to="/referrals"
                className="font-mono text-xs font-semibold text-positive hover:underline"
              >
                {t('divisionWallet.badge.unlocked')}
              </Link>
            ) : (
              <Link
                to="/referrals"
                className="font-mono text-xs text-content-tertiary hover:text-brand-peach hover:underline"
              >
                {t('divisionWallet.badge.silver')}
              </Link>
            )}
          </div>
        </div>
      </header>
      {(requested === 'live' || requested === 'published') && (
        <SharedSelection card={selectedShare} loading={isAnyLoading}
          unavailable={t('divisionWallet.share.unavailable')} />
      )}

      <p className="text-sm text-content-secondary">
        {t('divisionWallet.badge.explain')}
      </p>

      {notFound ? (
        <Panel>
          <EmptyState
            title={t('divisionWallet.notFound')}
            message={t('divisionWallet.noResults')}
          />
        </Panel>
      ) : null}

      {/* Live Weekly Performance */}
      <section aria-labelledby="trader-live-title" className="space-y-3">
        <div className="flex flex-wrap items-baseline justify-between gap-2">
          <h2 id="trader-live-title" className="text-xl font-semibold">
            {t('divisionWallet.live.title')}
          </h2>
          {liveCard && (
            <ShareCardModal cards={shareCards} referralCodes={walletReferrals?.affiliate.codes} initialCardId="live" triggerLabel={t('divisionWallet.share.live')} triggerVariant="secondary" />
          )}
          {live?.snapshotBlock ? (
            <span className="font-mono text-xs text-content-tertiary">
              {t('divisionWallet.live.block', { block: fmt.block(live.snapshotBlock) })}
            </span>
          ) : null}
        </div>

        {liveQuery.isLoading ? (
          <Panel>
            <div className="flex items-center justify-between border-b border-brand-border/15 px-5 py-3">
              <span className="text-xs font-medium text-content-secondary">
                {t('divisionWallet.live.loading')}
              </span>
              <LoadingInlineBadge label={t('divisionWallet.syncing')} />
            </div>
            <LoadingState rows={3} />
          </Panel>
        ) : liveQuery.isError && !live ? (
          <ErrorState
            title={t('divisionWallet.live.error')}
            message={t('results.loadError')}
            onRetry={() => void liveQuery.refetch()}
          />
        ) : current && live ? (
          <div className="space-y-4">
            <p className="text-xs text-content-tertiary">
              {t('divisionWallet.live.when', { start: fmt.formatUtc(live.weekStartsAt), snapshot: fmt.formatUtc(live.snapshotAt) })}
            </p>
            {liveQuery.isError ? (
              <p role="status" className="text-sm text-brand-yellow">
                {t('divisionWallet.live.refresh')}
              </p>
            ) : null}
            <Panel>
              <dl className={`${metricGrid} lg:grid-cols-4`}>
                <Metric label={t('divisionWallet.live.rank')}>
                  <Rank rank={current.rank} total={liveProjection?.totalRanked} />
                </Metric>
                <Metric label={t('results.return')}>{fmt.formatRoi(current.weeklyReturnBps)}</Metric>
                <Metric label={t('divisionWallet.live.pace')}>
                  {liveProjection ? (
                    current.weeklyReturnBps != null && current.weeklyReturnBps > 0 ? (
                      <div className="space-y-0.5">
                        <span className="text-brand-peach">
                          {t('divisionWallet.live.tracking', { tier: tier(liveProjection.projectedTier) })}
                        </span>
                        <p className="font-mono text-xs font-normal text-content-tertiary">
                          {liveProjection.percentileAmongProfitable != null
                            ? t('divisionWallet.live.percentile', {
                                percent: fmt.percent(liveProjection.percentileAmongProfitable, 1),
                                count: liveProjection.profitableCount,
                              })
                            : null}
                          {liveProjection.nextTier && liveProjection.bpsBehindNextTier != null
                            ? ' · ' + t('divisionWallet.live.gap', {
                                gap: fmt.formatRoi(liveProjection.bpsBehindNextTier), tier: tier(liveProjection.nextTier),
                              })
                            : ''}
                        </p>
                      </div>
                    ) : (
                      <div className="space-y-0.5">
                        <span className="text-content-secondary">{t('divisionWallet.live.below')}</span>
                        {liveProjection.bpsBehindNextTier != null ? (
                          <p className="font-mono text-xs font-normal text-content-tertiary">
                            {t('divisionWallet.live.toProfit', { gap: fmt.formatRoi(liveProjection.bpsBehindNextTier) })}
                          </p>
                        ) : null}
                      </div>
                    )
                  ) : (
                    '—'
                  )}
                </Metric>
                <Metric label={t('divisionWallet.sessions')}>
                  <FxSessionStrip
                    weekdays={walletContext?.liveWeek?.activeWeekdays}
                    activeDays={current.activeDays}
                  />
                </Metric>
              </dl>
            </Panel>

            {walletContext?.liveWeek ? (
              <CutoffContextBlock context={walletContext.liveWeek} mode="live" />
            ) : isContextLoading ? (
              <CutoffContextSkeleton mode="live" />
            ) : null}
          </div>
        ) : (
          <Panel>
            <EmptyState
              title={live ? t('divisionWallet.live.empty') : t('divisionWallet.live.preparing')}
              message={
                live
                  ? t('divisionWallet.live.missing')
                  : t('divisionWallet.live.wait')
              }
            />
          </Panel>
        )}
      </section>

      {/* Last Published Week */}
      <section aria-labelledby="trader-awarded-title" className="space-y-3">
        <div className="flex flex-wrap items-baseline justify-between gap-2">
          <h2 id="trader-awarded-title" className="text-xl font-semibold">
            {pinned ? t('divisionWallet.published.title') : t('divisionWallet.published.latest')}
          </h2>
          {publishedCard && (
            <ShareCardModal cards={shareCards} referralCodes={walletReferrals?.affiliate.codes} initialCardId="published" triggerLabel={t('divisionWallet.share.badge')} triggerVariant="secondary" />
          )}
          {publication ? (
            <span className="font-mono text-xs text-content-tertiary">
              {t('divisionWallet.published.block', { block: fmt.block(publication.source.closingBlock.number) })}
              {publication.scoringRelease ? ` · ${publication.scoringRelease.version}` : ''}
            </span>
          ) : null}
        </div>

        {publicationQuery.isLoading ? (
          <Panel>
            <div className="flex items-center justify-between border-b border-brand-border/15 px-5 py-3">
              <span className="text-xs font-medium text-content-secondary">
                {t('divisionWallet.published.loading')}
              </span>
              <LoadingInlineBadge label={t('divisionWallet.syncing')} />
            </div>
            <LoadingState rows={3} />
          </Panel>
        ) : publicationQuery.isError && !publication ? (
          <ErrorState
            title={t('divisionWallet.published.error')}
            message={t(pinned ? 'results.weekError' : 'results.loadError')}
            onRetry={() => void publicationQuery.refetch()}
          />
        ) : awarded && publication ? (
          <div className="space-y-4">
            <p className="text-xs text-content-tertiary">
              {t('divisionWallet.published.when', {
                end: fmt.formatUtc(publication.week.closesAt), published: fmt.formatUtc(publication.publishedAt),
              })}
            </p>
            {publicationQuery.isError ? (
              <p role="status" className="text-sm text-brand-yellow">
                {t('divisionWallet.published.refresh')}
              </p>
            ) : null}
            <Panel>
              <dl className={`${metricGrid} sm:max-lg:[&>div:last-child]:col-span-2 lg:grid-cols-5`}>
                <Metric label={t('divisionWallet.published.rank')}>
                  <Rank rank={awarded.rank} total={publishedRankedCount} />
                </Metric>
                <Metric label={t('results.return')}>
                  {fmt.formatReturn(awarded.weeklyPnlAssets, awarded.adjustedEquityAssets)}
                </Metric>
                <Metric label={t('results.pnl')}>
                  <Pnl
                    value={awarded.weeklyPnlAssets}
                    assetKind={mockAward ? 'mock' : undefined}
                  />
                </Metric>
                <Metric label={t('divisionWallet.bridge.adjusted')}>
                  {fmt.formatAssets(awarded.adjustedEquityAssets, mockAward ? MOCK_USDC : 'USDG')}
                </Metric>
                <Metric label={t('divisionWallet.sessions')}>
                  <FxSessionStrip
                    weekdays={publishedContext?.activeWeekdays}
                    activeDays={awarded.activeDays}
                  />
                </Metric>
              </dl>
            </Panel>

            <p className="text-sm text-content-secondary">
              {awarded.movement === 'promoted' || awarded.movement === 'demoted'
                ? t(`divisionWallet.published.${awarded.movement}`, {
                    previous: tier(awarded.previousTier), tier: tier(awarded.tier),
                  })
                : t(awarded.qualifying ? 'divisionWallet.published.held' : 'divisionWallet.published.nonQualifying')}
            </p>

            {publishedContext ? (
              <CutoffContextBlock context={publishedContext} mode="published" />
            ) : isContextLoading ? (
              <CutoffContextSkeleton mode="published" />
            ) : null}
          </div>
        ) : (
          <Panel>
            <EmptyState
              title={t('divisionWallet.published.none')}
              message={t('divisionWallet.published.awaiting')}
            />
          </Panel>
        )}
      </section>

      {/* Multi-Week Divisions History */}
      {history.length > 0 ? (
        <section aria-labelledby="trader-history-title" className="space-y-3">
          <div>
            <h2 id="trader-history-title" className="text-xl font-semibold">
              {t('divisionWallet.history.title')}
            </h2>
            <p className="mt-1 text-xs text-content-tertiary">
              {t('divisionWallet.history.intro')}
            </p>
          </div>
          <Panel className="overflow-x-auto">
            <table className="w-full text-start text-sm max-lg:block lg:min-w-2xl">
              <caption className="sr-only">{t('divisionWallet.history.caption')}</caption>
              <thead className="border-b border-brand-border/25 bg-app-bg/40 text-xs font-medium text-content-secondary max-lg:sr-only">
                <tr>
                  <th scope="col" className="px-4 py-3">{t('divisionWallet.history.week')}</th>
                  <th scope="col" className="px-4 py-3">{t('results.rank')}</th>
                  <th scope="col" className="px-4 py-3">{t('divisionWallet.history.tier')}</th>
                  <th scope="col" className="px-4 py-3">{t('divisionWallet.history.movement')}</th>
                  <th scope="col" className="px-4 py-3 text-end">{t('divisionWallet.history.return')}</th>
                  <th scope="col" className="px-4 py-3 text-end">{t('results.pnl')}</th>
                  <th scope="col" className="px-4 py-3 text-end">{t('results.days')}</th>
                </tr>
              </thead>
              <tbody className="max-lg:block">
                {history.map((week) => (
                  <tr
                    key={week.weekStart}
                    className="border-b border-brand-border/15 last:border-0 hover:bg-app-bg/35 max-lg:grid max-lg:grid-cols-2 max-lg:items-center max-lg:gap-x-3 max-lg:gap-y-2 max-lg:px-4 max-lg:pb-4 max-lg:[&>td]:p-0"
                  >
                    <td className="px-4 py-3 font-mono text-xs text-content-secondary">
                      <Link
                        to={`/results?week=${String(week.weekStart)}`}
                        className="inline-flex items-center text-brand-peach hover:underline max-lg:min-h-touch"
                      >
                        {week.weekClosesAt && Number.isFinite(Date.parse(week.weekClosesAt))
                          ? fmt.date(new Date(week.weekClosesAt), { day: 'numeric', month: 'short', year: 'numeric' })
                          : t('divisionWallet.history.weekNumber', { week: String(week.weekStart) })}
                      </Link>
                    </td>
                    <td className="px-4 py-3 font-mono text-xs font-semibold max-lg:text-end">
                      <span className="font-sans font-normal text-content-tertiary lg:hidden" aria-hidden="true">{t('results.rank')}{' '}</span>
                      <Rank rank={week.rank} />
                    </td>
                    <td className="px-4 py-3 font-semibold">
                      {week.tier ? tier(historyTierId(week.tier)) : '—'}
                    </td>
                    <td className="px-4 py-3 text-xs text-content-secondary max-lg:text-end">
                      {week.movement ? t('divisionWallet.history.change', { movement: week.movement })
                        : t(week.qualifying ? 'divisionWallet.history.held' : 'results.nonQualifying')}
                    </td>
                    <td className="px-4 py-3 text-end font-mono text-xs font-semibold tabular-nums max-lg:text-start max-lg:text-sm">
                      <span className="block font-sans text-xs font-normal text-content-tertiary lg:hidden" aria-hidden="true">{t('divisionWallet.history.return')}</span>
                      {week.weeklyPnlAssets && week.adjustedEquityAssets
                        ? fmt.formatReturn(week.weeklyPnlAssets, week.adjustedEquityAssets)
                        : '—'}
                    </td>
                    <td className="px-4 py-3 text-end font-mono text-xs font-semibold tabular-nums max-lg:text-sm">
                      <span className="block font-sans text-xs font-normal text-content-tertiary lg:hidden" aria-hidden="true">{t('results.pnl')}</span>
                      {week.weeklyPnlAssets ? <Pnl
                        value={week.weeklyPnlAssets}
                        assetKind={week.weekStart === weekId(publication?.week.startsAt) && mockAward ? 'mock' : undefined}
                      /> : '—'}
                    </td>
                    <td className="col-span-2 px-4 py-3 text-end font-mono text-xs tabular-nums text-content-secondary max-lg:flex max-lg:justify-between">
                      <span className="font-sans lg:hidden" aria-hidden="true">{t('results.days')}</span>
                      {week.activeDays != null ? fmt.ltr(t('divisionWallet.sessions.count', { active: week.activeDays, total: sessionDays.length })) : '—'}
                    </td>
                  </tr>
                ))}
              </tbody>
            </table>
          </Panel>
        </section>
      ) : isContextLoading ? (
        <section aria-labelledby="trader-history-title" className="space-y-3">
          <div className="flex flex-wrap items-center justify-between gap-2">
            <div>
              <h2 id="trader-history-title" className="text-xl font-semibold">
                {t('divisionWallet.history.title')}
              </h2>
              <p className="mt-1 text-xs text-content-tertiary">
                {t('divisionWallet.history.intro')}
              </p>
            </div>
            <LoadingInlineBadge label={t('divisionWallet.history.loading')} />
          </div>
          <Panel>
            <LoadingState rows={3} />
          </Panel>
        </section>
      ) : null}
    </div>
  )
}

export function DivisionsWalletPage() {
  const { t } = useMessages()
  const { address = '' } = useParams()
  if (!isWalletAddress(address)) {
    return (
      <ErrorState
        title={t('divisionWallet.invalid.title')}
        message={t('divisionWallet.invalid.message')}
      />
    )
  }
  return <TraderDetails address={address} />
}
