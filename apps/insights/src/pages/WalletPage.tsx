import { Fragment } from 'react'
import { useParams } from 'react-router-dom'
import { manualFeeShareApproval } from '../feeShareApprovals'
import { MOCK_USDC } from '../competitionRules'
import { WalletMetric as Metric } from '../components/WalletMetric'
import { SeptemberArchiveFallback } from '../components/Competition'
import {
  DEFAULT_COMPETITION_SLUG,
  InsightsApiError,
  useWallet,
  type WalletActivity,
  type WalletDetails,
  type WalletPosition,
} from '../api'
import { useMessages, type Messages } from '../i18n/archive'
import { EligibilityBadge, IntegrityNotice } from '../components/CompetitionStatus'
import { EmptyState, ErrorState, LoadingState, Panel, Pnl } from '../components/ui'
import { eligibilityPresentation, eligibilityReason } from '../utils/eligibility'
import { isWalletAddress, shortAddress, xProfileUrl } from '../utils/format'
import { TradeFee, TradeVpi, TradeNotice } from '../components/TradeBreakdown'
import { TxHashLink } from '../components/TxHashLink'
import { ArbiscanButton, CopyButton } from '../components/ActionButtons'
import { PageBreadcrumbBar } from '../components/PageBreadcrumbBar'
import { calculatePnlBreakdown } from '../utils/pnl'

const metricGrid =
  'grid grid-cols-2 gap-px bg-brand-border/15 sm:grid-cols-3 xl:grid-cols-6 [&>div]:row-span-2 [&>div]:grid [&>div]:grid-rows-subgrid [&>div]:bg-surface-panel [&_dd]:text-balance'

function PositionPanel({ position, assetKind }: { position: WalletPosition | null; assetKind?: 'mock' }) {
  const { t, fmt, assetSymbol } = useMessages()
  const symbol = assetKind === 'mock' ? MOCK_USDC : assetSymbol
  return (
    <Panel>
      <div className="border-b border-brand-border/20 px-5 py-4">
        <div className="flex flex-wrap items-center justify-between gap-3">
          <h2 className="text-xl font-semibold">{t('archive.position')}</h2>
          {position?.liquidatable === true ? (
            <span className="text-xs font-semibold uppercase tracking-wide text-brand-orange">
              {t('archive.position.liquidatable')}
            </span>
          ) : null}
        </div>
      </div>
      {position ? (
        <dl className={metricGrid}>
          <Metric label={t('archive.position.market')}>{position.market}</Metric>
          <Metric label={t('archive.position.side')}>
            {position.side ? (
              <span className={position.side === 'long' ? 'text-chart-blue' : 'text-chart-violet'}>
                {t('analytics.positionDirection', { side: position.side })}
              </span>
            ) : (
              '—'
            )}
          </Metric>
          <Metric label={t('archive.position.notional')}>{fmt.formatCompactAssets(position.size, symbol)}</Metric>
          <Metric label={t('archive.position.margin')}>{fmt.formatAssets(position.margin, symbol)}</Metric>
          <Metric label={t('archive.position.entry')}>{fmt.formatPrice(position.entryPrice)}</Metric>
          <Metric label={t('archive.pnl.unrealized')}>
            <Pnl value={position.unrealizedPnl} assetKind={assetKind} />
          </Metric>
        </dl>
      ) : (
        <EmptyState title={t('archive.position.empty')} message={t('archive.position.flat')} />
      )}
    </Panel>
  )
}

function activityLabel(type: string, { t, code }: Messages): string {
  switch (type.toLowerCase()) {
    case 'open':
      return t('archive.event.open')
    case 'close':
      return t('archive.event.close')
    case 'increase':
      return t('archive.event.increase')
    case 'reduce':
      return t('archive.event.reduce')
    case 'add_margin':
    case 'addmargin':
      return t('archive.event.addMargin')
    case 'remove_margin':
    case 'removemargin':
      return t('archive.event.removeMargin')
    case 'withdrawal':
      return t('archive.event.withdrawal')
    case 'claim':
      return t('archive.event.claim')
    case 'activity':
      return t('archive.activity.event')
    default:
      return code(type)
  }
}

function isTradeCostActivity(type: string): boolean {
  return type.toLowerCase() === 'open' || type.toLowerCase() === 'close'
}

function ActivityTable({
  activity,
  activityStatus,
  assetKind,
}: {
  activity: WalletActivity[] | null
  activityStatus: 'live' | 'omitted_after_finalization'
  assetKind?: 'mock'
}) {
  const i18n = useMessages()
  const { t, fmt } = i18n
  const symbol = assetKind === 'mock' ? MOCK_USDC : i18n.assetSymbol
  if (activityStatus === 'omitted_after_finalization') {
    return <EmptyState title={t('archive.activity.archived')} message={t('archive.activity.final')} />
  }
  if (!activity?.length) return <EmptyState title={t('archive.activity.empty')} message={t('archive.activity.wait')} />

  return (
    <>
      <p className="px-5 py-3 text-xs leading-5 text-content-secondary">{t('archive.activity.explain')}</p>
      <div className="activity-table-desktop overflow-x-auto [overflow-wrap:normal]">
        <table className="w-full min-w-5xl border-collapse text-start">
          <thead>
            <tr className="border-b border-brand-border/20 text-xs font-semibold uppercase tracking-kicker text-content-tertiary">
              <th scope="col" className="px-5 py-3">
                {t('archive.activity.time')}
              </th>
              <th scope="col" className="px-3 py-3">
                {t('archive.activity.event')}
              </th>
              <th scope="col" className="px-3 py-3">
                {t('archive.position.market')}
              </th>
              <th scope="col" className="px-3 py-3 text-end">
                {t('archive.activity.size')}
              </th>
              <th scope="col" className="px-3 py-3 text-end">
                {t('archive.activity.price')}
              </th>
              <th scope="col" className="px-3 py-3 text-end">
                {t('archive.activity.fee')}
              </th>
              <th scope="col" className="px-3 py-3 text-end">
                {t('archive.activity.vpi')}
              </th>
              <th scope="col" className="px-5 py-3 text-end">
                {t('archive.pnl.realized')}
              </th>
            </tr>
          </thead>
          <tbody className="divide-y divide-brand-border/15">
            {activity.map((item) => {
              const showTradeCosts = isTradeCostActivity(item.type)
              return (
                <tr key={item.id} className="hover:bg-brand-peach/5">
                  <td className="whitespace-nowrap px-5 py-4 text-xs text-content-secondary">
                    {fmt.formatUtc(item.occurredAt)}
                  </td>
                  <td className="px-3 py-4">
                    <div className="text-sm font-semibold">{activityLabel(item.type, i18n)}</div>
                    {item.txHash ? (
                      <div className="mt-1">
                        <TxHashLink txHash={item.txHash} eventId={item.id} />
                      </div>
                    ) : null}
                  </td>
                  <td className="px-3 py-4 text-sm">
                    {item.market ?? '—'}
                    {item.side ? (
                      <span
                        className={`ms-2 text-xs uppercase ${item.side === 'long' ? 'text-chart-blue' : 'text-chart-violet'}`}
                      >
                        {t('analytics.positionDirection', { side: item.side })}
                      </span>
                    ) : null}
                  </td>
                  <td className="px-3 py-4 text-end text-sm tabular-nums text-content-secondary">
                    {item.size ? fmt.formatCompactAssets(item.size, symbol) : '—'}
                  </td>
                  <td className="px-3 py-4 text-end text-sm tabular-nums">{fmt.formatPrice(item.price)}</td>
                  <td className="px-3 py-4 text-end text-sm tabular-nums text-content-secondary">
                    {showTradeCosts ? (
                      <>
                        <TradeFee item={item} assetKind={assetKind} />
                        <TradeNotice item={item} />
                      </>
                    ) : (
                      '—'
                    )}
                  </td>
                  <td className="px-3 py-4 text-end text-sm font-semibold">
                    {showTradeCosts ? <TradeVpi item={item} assetKind={assetKind} /> : '—'}
                  </td>
                  <td className="px-5 py-4 text-end text-sm font-semibold">
                    <Pnl value={item.pnl} assetKind={assetKind} />
                  </td>
                </tr>
              )
            })}
          </tbody>
        </table>
      </div>
      <div className="activity-list-mobile divide-y divide-brand-border/15">
        {activity.map((item) => {
          const showTradeCosts = isTradeCostActivity(item.type)
          return (
            <div key={item.id} className="px-4 py-4">
              <div className="flex flex-wrap items-baseline justify-between gap-x-3 gap-y-1">
                <p className="text-sm font-semibold">{activityLabel(item.type, i18n)}</p>
                <Pnl
                  value={item.pnl}
                  assetKind={assetKind}
                  className="ms-auto text-end font-mono text-sm font-semibold"
                />
              </div>
              <p className="mt-1 text-xs text-content-tertiary">{fmt.formatUtc(item.occurredAt)}</p>
              <div className="mt-3 flex flex-wrap items-center justify-between gap-1 text-xs text-content-secondary">
                <span>
                  {item.market ?? t('archive.activity.account')}
                  {item.side ? ` · ${t('analytics.positionDirection', { side: item.side })}` : ''}
                </span>
                <span>{item.size ? fmt.formatCompactAssets(item.size, symbol) : ''}</span>
              </div>
              {item.txHash ? (
                <div className="mt-2">
                  <TxHashLink txHash={item.txHash} eventId={item.id} />
                </div>
              ) : null}
              {showTradeCosts ? (
                <dl className="mt-3 grid grid-cols-2 gap-3 border-t border-brand-border/15 pt-3 text-xs">
                  <div>
                    <dt className="text-content-tertiary">{t('archive.activity.fee')}</dt>
                    <dd className="mt-1 font-semibold tabular-nums text-content-secondary">
                      <TradeFee item={item} assetKind={assetKind} />
                      <TradeNotice item={item} />
                    </dd>
                  </div>
                  <div className="text-end">
                    <dt className="text-content-tertiary">{t('archive.activity.vpi')}</dt>
                    <dd className="mt-1 font-semibold">
                      <TradeVpi item={item} assetKind={assetKind} />
                    </dd>
                  </div>
                </dl>
              ) : null}
            </div>
          )
        })}
      </div>
    </>
  )
}

function PnlReconciliation({ wallet, assetKind }: { wallet: WalletDetails; assetKind?: 'mock' }) {
  const { t, rich } = useMessages()
  const breakdown = calculatePnlBreakdown(wallet)
  if (!breakdown) return null

  const items = [
    { id: 'archive.pnl.realized', value: breakdown.realized },
    { id: 'archive.pnl.unrealized', value: breakdown.unrealized },
    { id: 'archive.pnl.subtotal', value: breakdown.directional },
    { id: 'archive.pnl.costs', value: breakdown.costsAndAdjustments },
    { id: 'archive.pnl.net', value: breakdown.net },
  ] as const

  return (
    <Panel>
      <div className="border-b border-brand-border/20 px-5 py-4">
        <h2 className="text-xl font-semibold">{t('archive.pnl.title')}</h2>
        <p className="mt-1 max-w-3xl text-xs leading-5 text-content-tertiary">{t('archive.pnl.intro')}</p>
      </div>
      <dl className="grid gap-px bg-brand-border/15 sm:grid-cols-2 lg:grid-cols-5">
        {items.map((item) => (
          <div
            key={item.id}
            className={`row-span-2 grid grid-rows-subgrid gap-2 px-5 py-4 ${item.id === 'archive.pnl.net' ? 'bg-app-bg sm:max-lg:col-span-2' : 'bg-surface-panel'}`}
          >
            <dt className="text-xs font-semibold uppercase tracking-label text-content-tertiary">{t(item.id)}</dt>
            <dd className="text-balance wrap-anywhere font-mono text-base font-semibold">
              <Pnl value={item.value} assetKind={assetKind} />
            </dd>
          </div>
        ))}
      </dl>
      <div className="border-t border-brand-border/20 bg-app-bg/45 px-5 py-3 text-xs leading-5 text-content-secondary">
        {rich('archive.pnl.explain', {
          net: <strong className="text-content-primary">{t('archive.pnl.net')}</strong>,
        })}
      </div>
    </Panel>
  )
}

export function WalletPage() {
  const { t, rich, fmt, assetSymbol, error: apiError } = useMessages()
  const { slug = DEFAULT_COMPETITION_SLUG, address = '' } = useParams()
  const validAddress = isWalletAddress(address)
  const query = useWallet(slug, validAddress ? address : '')

  if (!validAddress) {
    return <ErrorState pageHeading title={t('archive.wallet.invalid')} message={t('archive.wallet.hint')} />
  }
  if (query.isLoading) {
    return (
      <div className="space-y-6 wrap-anywhere">
        <div className="skeleton h-40" />
        <Panel>
          <LoadingState rows={5} />
        </Panel>
      </div>
    )
  }
  if (query.isError) {
    const notFound = query.error instanceof InsightsApiError && query.error.status === 404
    const error = (
      <ErrorState
        pageHeading
        title={notFound ? t('archive.wallet.missing') : t('archive.wallet.error')}
        message={notFound ? t('archive.wallet.notRegistered') : apiError(query.error)}
        onRetry={notFound ? undefined : () => void query.refetch()}
      />
    )
    return notFound && slug === DEFAULT_COMPETITION_SLUG ? (
      <SeptemberArchiveFallback address={address}>{error}</SeptemberArchiveFallback>
    ) : (
      error
    )
  }
  if (!query.data) {
    return <ErrorState pageHeading title={t('archive.wallet.error')} />
  }

  const { wallet, activity, activityStatus, competition } = query.data
  const assetKind: 'mock' | undefined = competition.slug === 'testnet-trading-2026-09' ? 'mock' : undefined
  const symbol = assetKind === 'mock' ? MOCK_USDC : assetSymbol
  const eligibility = eligibilityPresentation(wallet, competition.status, competition.slug, t)
  const profileUrl = xProfileUrl(wallet.displayName)
  return (
    <div className="space-y-6 wrap-anywhere">
      <PageBreadcrumbBar
        items={[
          { label: t('archive.wallet.divisions'), to: '/divisions' },
          { label: t('archive.wallet.archive'), to: '/archive/september-2026' },
          { label: wallet.displayName ?? shortAddress(wallet.address) },
        ]}
      />
      <IntegrityNotice competition={competition} />
      <div>
        <div className="flex flex-col items-start justify-between gap-4 sm:flex-row">
          <div className="min-w-0">
            <p className="text-xs font-semibold uppercase tracking-kicker text-content-tertiary">
              {wallet.prizePlace !== null
                ? t('archive.wallet.place', { place: fmt.number(wallet.prizePlace) }) + ' · '
                : ''}
              {wallet.rank === null ? t('archive.wallet.pending') : t('archive.wallet.rank', { rank: wallet.rank })}
            </p>
            <h1 dir="auto" className="mt-2 text-3xl font-semibold sm:text-4xl">
              {profileUrl && wallet.displayName ? (
                <a
                  href={profileUrl}
                  target="_blank"
                  rel="noreferrer"
                  className="inline-flex max-w-full items-baseline gap-2 hover:text-brand-peach hover:underline"
                >
                  <span className="truncate">{wallet.displayName}</span>
                  <span aria-hidden="true" className="text-xl">
                    ↗
                  </span>
                </a>
              ) : (
                (wallet.displayName ?? shortAddress(wallet.address))
              )}
            </h1>
            <div className="mt-2 flex flex-wrap items-center gap-1.5 font-mono text-xs text-content-secondary sm:text-sm">
              <span dir="ltr" className="sm:hidden">
                {shortAddress(wallet.address)}
              </span>
              <span dir="ltr" className="hidden break-all sm:inline">
                {wallet.address}
              </span>
              <CopyButton value={wallet.address} />
              <ArbiscanButton kind="address" value={wallet.address} />
            </div>
          </div>
          <div className="max-w-sm sm:text-end">
            <EligibilityBadge
              standing={wallet}
              competitionStatus={competition.status}
              competitionSlug={competition.slug}
            />
            {eligibility.explanation ? (
              <p className="mt-2 text-sm leading-6 text-content-secondary">{eligibility.explanation}</p>
            ) : null}
          </div>
        </div>
      </div>

      {manualFeeShareApproval(competition.slug, wallet.address) ? (
        <Panel className="border-positive/30 p-5">
          <p className="text-xs font-semibold uppercase tracking-wider text-positive">{t('archive.fees.title')}</p>
          <h2 className="mt-2 text-xl font-semibold">{t('archive.eligibility.manual')}</h2>
          <p className="mt-2 text-sm leading-6 text-content-secondary">{t('archive.fees.explanation')}</p>
          <p className="mt-2 text-xs text-content-tertiary">{t('archive.fees.notice')}</p>
        </Panel>
      ) : null}

      {wallet.prizeAmountAssets !== null ? (
        <div className="border border-brand-yellow/40 bg-brand-yellow/10 px-4 py-3 text-sm text-brand-yellow">
          {rich('archive.wallet.prize', {
            places: (
              <strong>
                {wallet.prizePlaces.length > 1
                  ? t('archive.wallet.tie', { places: wallet.prizePlaces.map((place) => fmt.number(place)).join('–') })
                  : t('archive.wallet.place', {
                      place: wallet.prizePlace == null ? '—' : fmt.number(wallet.prizePlace),
                    })}
              </strong>
            ),
            amount: fmt.formatAssets(wallet.prizeAmountAssets, 'USDC'),
          })}
        </div>
      ) : null}

      {!wallet.eligible && wallet.eligibilityReasons.length > 0 ? (
        <div className="border border-brand-orange/35 bg-brand-orange/10 px-4 py-3 text-sm text-negative">
          {rich('archive.eligibility.reasons', {
            label: <strong>{t('archive.eligibility.cash')}</strong>,
            reasons: wallet.eligibilityReasons.map((reason, index) => (
              <Fragment key={typeof reason === 'string' ? reason : reason.code}>
                {index > 0 ? ' · ' : ''}
                {typeof reason === 'string' ? <bdi lang="en">{reason}</bdi> : eligibilityReason(reason, t)}
              </Fragment>
            )),
          })}
        </div>
      ) : null}

      <Panel>
        <dl className={metricGrid}>
          <Metric label={t('archive.pnl.net')}>
            <Pnl value={wallet.pnl} assetKind={assetKind} />
          </Metric>
          <Metric label={t('archive.return')}>
            <span
              className={
                wallet.roiBps == null || wallet.roiBps === 0
                  ? 'text-content-primary'
                  : wallet.roiBps > 0
                    ? 'text-positive'
                    : 'text-negative'
              }
            >
              {fmt.formatRoi(wallet.roiBps)}
            </span>
          </Metric>
          <Metric label={t('archive.wallet.equity')}>{fmt.formatAssets(wallet.equity, symbol)}</Metric>
          <Metric label={t('archive.volume')}>{fmt.formatCompactAssets(wallet.volume, symbol)}</Metric>
          <Metric label={t('archive.trades')}>{fmt.number(wallet.trades)}</Metric>
          <Metric label={t('archive.wallet.active', { minimum: competition.minActiveDays })}>
            {fmt.number(wallet.activeDays)}
          </Metric>
        </dl>
      </Panel>

      <PnlReconciliation wallet={wallet} assetKind={assetKind} />

      <PositionPanel position={wallet.position ?? null} assetKind={assetKind} />

      <Panel>
        <div className="border-b border-brand-border/20 px-5 py-4">
          <h2 className="text-xl font-semibold">{t('archive.activity.title')}</h2>
          <p className="mt-1 text-xs text-content-tertiary">{t('archive.activity.order')}</p>
        </div>
        <ActivityTable activity={activity ?? null} activityStatus={activityStatus} assetKind={assetKind} />
      </Panel>
    </div>
  )
}
