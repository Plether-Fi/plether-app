import { useMemo, useState } from 'react'
import { Link } from 'react-router-dom'
import { AddressAvatar } from '../components/AddressAvatar'
import { EmptyState, Panel, Pnl } from '../components/ui'
import { useCatalog } from '../i18n'
import messages from '../i18n/results/en.json'
import { shortAddress } from '../utils/format'
import { TierBadge } from './Badge'
import type { DivisionPublication, DivisionStanding } from './types'

const DEFAULT_STANDINGS_PAGE_SIZE = 50

export function Announcements({ publication }: { publication: DivisionPublication }) {
  const { t, locale } = useCatalog(messages)
  const namesByAddress = useMemo(() => {
    const map = new Map<string, string>()
    for (const row of publication.standings) {
      if (row.displayName) {
        map.set(row.address, row.displayName)
      }
    }
    return map
  }, [publication.standings])
  const list = useMemo(() => new Intl.ListFormat(locale, { style: 'short', type: 'unit' }), [locale])
  const names = (addresses: string[]) =>
    list.format(addresses.map((address) => namesByAddress.get(address) ?? shortAddress(address)))
  return (
    <Panel className="grid gap-6 wrap-anywhere p-5 sm:grid-cols-3 sm:p-6">
      <div>
        <h3 className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
          {t('results.tradersOfWeek')}
        </h3>
        <p className="mt-2 text-sm leading-6">
          {names(publication.announcement.tradersOfTheWeek) || t('results.noProfits')}
        </p>
        <p className="mt-1 text-xs text-content-tertiary">{t('results.topReturns')}</p>
      </div>
      <div>
        <h3 className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
          {t('results.promotions')}
        </h3>
        <ul className="mt-2 space-y-1.5 text-sm">
          {publication.announcement.promotions.map((row) => (
            <li key={row.address}>
              <bdi>{names([row.address])}</bdi> · {t('results.tier', { tier: row.tier })}
            </li>
          ))}
        </ul>
        {!publication.announcement.promotions.length ? (
          <p className="mt-2 text-sm text-content-secondary">
            {t('results.noPromotions')}
          </p>
        ) : null}
      </div>
      <div>
        <h3 className="text-xs font-semibold uppercase tracking-kicker text-chart-blue">
          {t('results.diamondRoster')}
        </h3>
        <p className="mt-2 text-sm leading-6">
          {names(publication.announcement.diamondRoster) || t('results.noDiamond')}
        </p>
      </div>
    </Panel>
  )
}

export function Standings({
  standings,
  linkToCurrentWallet = true,
  assetKind,
  pageSize = DEFAULT_STANDINGS_PAGE_SIZE,
}: {
  standings: DivisionStanding[]
  linkToCurrentWallet?: boolean
  assetKind?: 'real' | 'mock'
  pageSize?: number
}) {
  const { t, rich, fmt } = useCatalog(messages)
  const safePageSize = Math.max(1, pageSize)
  const listKey = `${String(standings.length)}:${standings[0]?.address ?? ''}:${standings[standings.length - 1]?.address ?? ''}`
  const [pageState, setPageState] = useState<{ key: string; page: number }>({
    key: listKey,
    page: 1,
  })

  const totalPages = Math.max(1, Math.ceil(standings.length / safePageSize))
  const rawPage = pageState.key === listKey ? pageState.page : 1
  const currentPage = Math.min(Math.max(1, rawPage), totalPages)
  const rangeStart = (currentPage - 1) * safePageSize
  const visibleStandings = standings.slice(rangeStart, rangeStart + safePageSize)

  if (!standings.length) {
    return (
      <EmptyState title={t('results.noMatches')} message={t('results.searchAgain')} />
    )
  }
  const headers = {
    rank: t('results.rank'),
    badge: t('results.badge'),
    wallet: t('results.wallet'),
    handle: t('results.handle'),
    return: t('results.return'),
    days: t('results.days'),
    pnl: t('results.pnl'),
    outcome: t('results.outcome'),
  }
  return (
    <div>
      <div className="overflow-x-auto">
        <table className="standings w-full text-left text-sm lg:min-w-4xl lg:max-xl:[&_:is(th,td)]:px-2.5">
          <caption className="sr-only">{t('results.standings')}</caption>
          <thead className="border-b border-brand-border/25 text-xs uppercase tracking-label text-content-tertiary">
            <tr>
              {Object.entries(headers).map(([field, label]) => (
                <th key={field} scope="col" className={`px-4 py-3 ${['return', 'days', 'pnl'].includes(field) ? 'text-right' : ''}`}>
                  {label}
                </th>
              ))}
            </tr>
          </thead>
          <tbody className="divide-y divide-brand-border/15">
            {visibleStandings.map((row) => {
              const retText = fmt.formatReturn(row.weeklyPnlAssets, row.adjustedEquityAssets)
              const signedPnl = BigInt(row.adjustedEquityAssets) > 0n ? BigInt(row.weeklyPnlAssets) : 0n
              const retTone = signedPnl > 0n ? 'text-positive' : signedPnl < 0n ? 'text-negative' : 'text-content-secondary'
              return (
                <tr key={row.address} className="hover:bg-brand-peach/[0.03]">
                  <td data-field="rank" data-label={headers.rank} className="px-4 py-3 font-mono text-xs tabular-nums">
                    {row.rank === null ? '—' : fmt.number(row.rank)}
                  </td>
                  <td data-field="badge" data-label={headers.badge} className="px-4 py-3 lg:whitespace-nowrap">
                    <TierBadge tier={row.tier} showLabel />
                  </td>
                  <td data-field="wallet" data-label={headers.wallet} className="whitespace-nowrap px-4 py-3 font-mono text-xs">
                    <div className="inline-flex items-center gap-2">
                      <AddressAvatar address={row.address} />
                      {linkToCurrentWallet ? (
                        <Link
                          to={`/divisions/wallets/${row.address}`}
                          className="text-interactive hover:underline focus-visible:underline"
                          title={row.address}
                          aria-label={t('results.viewTrader', { address: row.address })}
                        >
                          <bdi dir="ltr">{shortAddress(row.address)}</bdi>
                        </Link>
                      ) : (
                        <span title={row.address}><bdi dir="ltr">{shortAddress(row.address)}</bdi></span>
                      )}
                    </div>
                  </td>
                  <td data-field="handle" data-label={headers.handle} className="px-4 py-3 text-xs">
                    {row.displayName ? (
                      <span dir="ltr" className="break-all font-medium text-content-primary">
                        @{row.displayName.replace(/^@/, '')}
                      </span>
                    ) : (
                      <span className="text-content-tertiary" aria-label={t('results.noDiscord')}>
                        —
                      </span>
                    )}
                  </td>
                  <td data-field="return" data-label={headers.return} className={`px-4 py-3 text-right font-mono text-xs font-semibold tabular-nums ${retTone}`}>
                    {retText}
                  </td>
                  <td data-field="days" data-label={headers.days} className="px-4 py-3 text-right font-mono text-xs tabular-nums">
                    <span className="whitespace-nowrap">{fmt.number(row.activeDays)} / {fmt.number(2)}</span>
                  </td>
                  <td data-field="pnl" data-label={headers.pnl} className="px-4 py-3 text-right font-mono tabular-nums">
                    <Pnl value={row.weeklyPnlAssets} assetKind={assetKind} />
                  </td>
                  <td data-field="outcome" data-label={headers.outcome} className="px-4 py-3 text-xs">
                    <span
                      className={
                        row.movement === 'promoted'
                          ? 'font-semibold text-positive'
                          : row.movement === 'demoted'
                            ? 'text-negative'
                            : 'text-content-secondary'
                      }
                    >
                      {row.movement === 'unchanged'
                        ? row.qualifying ? t('results.held') : t('results.nonQualifying')
                        : t(row.movement === 'promoted' ? 'results.promoted' : 'results.demoted', {
                          previous: t('results.tier', { tier: row.previousTier }),
                          current: t('results.tier', { tier: row.tier }),
                        })}
                    </span>
                    {row.nonQualifyingWeeks === 1 ? (
                      <p className="mt-0.5 text-xs text-warning">
                        {t('results.atRisk')}
                      </p>
                    ) : null}
                  </td>
                </tr>
              )
            })}
          </tbody>
        </table>
      </div>
      {totalPages > 1 ? (
        <nav
          aria-label={t('results.pagination')}
          className="flex flex-wrap items-center justify-between gap-3 border-t border-brand-border/20 bg-app-bg/30 px-4 py-2.5 font-mono text-xs"
        >
          <span className="tabular-nums text-content-tertiary">
            {rich('results.range', {
              start: fmt.number(rangeStart + 1),
              end: fmt.number(rangeStart + visibleStandings.length),
              total: fmt.number(standings.length),
              page: <strong className="text-content-primary">{fmt.number(currentPage)}</strong>,
              pages: fmt.number(totalPages),
            })}
          </span>
          <div className="flex flex-wrap items-center gap-1.5 [&_button]:min-h-touch lg:[&_button]:min-h-control">
            {currentPage > 2 ? (
              <button
                type="button"
                onClick={() => {
                  setPageState({ key: listKey, page: 1 })
                }}
                className="cursor-pointer border border-brand-border/30 bg-surface-panel px-2.5 py-1 text-xs font-semibold text-content-secondary transition-colors hover:border-brand-peach/50 hover:text-content-primary"
              >
                {t('results.first')}
              </button>
            ) : null}
            <button
              type="button"
              disabled={currentPage <= 1}
              onClick={() => {
                setPageState({ key: listKey, page: Math.max(1, currentPage - 1) })
              }}
              className="cursor-pointer border border-brand-border/30 bg-surface-panel px-2.5 py-1 text-xs font-semibold text-content-secondary transition-colors hover:border-brand-peach/50 hover:text-content-primary disabled:cursor-not-allowed disabled:opacity-40"
            >
              {t('results.previous')}
            </button>
            <button
              type="button"
              disabled={currentPage >= totalPages}
              onClick={() => {
                setPageState({ key: listKey, page: Math.min(totalPages, currentPage + 1) })
              }}
              className="cursor-pointer border border-brand-border/30 bg-surface-panel px-2.5 py-1 text-xs font-semibold text-content-secondary transition-colors hover:border-brand-peach/50 hover:text-content-primary disabled:cursor-not-allowed disabled:opacity-40"
            >
              {t('results.next')}
            </button>
          </div>
        </nav>
      ) : null}
    </div>
  )
}
