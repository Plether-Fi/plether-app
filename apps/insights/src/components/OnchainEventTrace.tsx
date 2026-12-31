import { useMessages } from '../i18n/analytics'
import { useState, type ReactNode } from 'react'
import { Link } from 'react-router-dom'
import { DEFAULT_EVENTS_PAGE_SIZE, type OnchainEventItem } from '../api/events'
import { shortAddress } from '../utils/format'
import { eventBadgeClass, summarizeEventPayload } from '../utils/onchainEvents'
import { TxHashLink } from './TxHashLink'
import { EmptyState, ErrorState, LoadingState, Panel } from './ui'
import { SlidingGroup } from './SlidingGroup'

export interface EventFilterOption<T extends string = string> {
  id: T
  label: string
}

export interface OnchainEventTraceProps<TFilter extends string = string> {
  title: string
  subtitle?: string
  events: OnchainEventItem[]
  isLoading?: boolean
  isError?: boolean
  awaitingDeploy?: boolean
  errorMessage?: string
  onRetry?: () => void
  /** Hide Account column when already viewing a single wallet's page. */
  hideAccountColumn?: boolean
  /** Optional filter chips aligned with header. */
  filters?: readonly EventFilterOption<TFilter>[]
  activeFilter?: TFilter
  onFilterChange?: (next: TFilter) => void
  /** Optional secondary control slot (e.g. tranche toggle). */
  extraControls?: ReactNode
  /** Page size (defaults to 10 latest events per page). */
  pageSize?: number
  /** Server-side cursor pagination props (1-indexed page). When omitted, slices `events` client-side by `pageSize`. */
  page?: number
  hasMore?: boolean
  isFetchingPage?: boolean
  onPrevPage?: () => void
  onNextPage?: () => void
  onFirstPage?: () => void
  /** Route back-link metadata passed to TxHashLink. */
  fromPath?: string
  sourceName?: string
  emptyTitle?: string
  emptyMessage?: string
  /** Pre-expand a specific event ID (useful for Storybook). */
  initialExpandedId?: string | null
  caption?: string
}

/**
 * Reusable on-chain contract event log table shared across Protocol, Liquidity,
 * Execution, and Trading Account pages. Follows the unified Insights table rules:
 * Time (UTC) -> Tx (column #2, clickable TxHashLink) -> Event -> Contract -> [Account] -> Decoded data + JSON toggle.
 */
export function OnchainEventTrace<TFilter extends string = string>({
  title,
  subtitle,
  events,
  isLoading = false,
  isError = false,
  awaitingDeploy = false,
  errorMessage,
  onRetry,
  hideAccountColumn = false,
  filters,
  activeFilter,
  onFilterChange,
  extraControls,
  pageSize = DEFAULT_EVENTS_PAGE_SIZE,
  page,
  hasMore = false,
  isFetchingPage = false,
  onPrevPage,
  onNextPage,
  onFirstPage,
  fromPath,
  sourceName,
  emptyTitle: customEmptyTitle,
  emptyMessage: customEmptyMessage,
  initialExpandedId = null,
  caption,
}: OnchainEventTraceProps<TFilter>) {
  const i18n = useMessages()
  const emptyTitle = customEmptyTitle ?? i18n.t('analytics.noOnChainEventsRecorded')
  const emptyMessage = customEmptyMessage ?? i18n.t('analytics.indexedContractEventsMatchingTheCurrent')
  const [expandedId, setExpandedId] = useState<string | null>(initialExpandedId)
  const filterKey = activeFilter ?? ''
  const [clientPageState, setClientPageState] = useState<{ key: string; page: number }>({
    key: filterKey,
    page: 1,
  })

  const isServerPaginated =
    page != null && (onNextPage !== undefined || onPrevPage !== undefined)

  const rawClientPage = clientPageState.key === filterKey ? clientPageState.page : 1
  const totalClientPages = Math.max(1, Math.ceil(events.length / pageSize))
  const currentClientPage = Math.min(rawClientPage, totalClientPages)

  const currentPage = isServerPaginated ? page : currentClientPage
  const visibleEvents = isServerPaginated
    ? events
    : events.slice((currentClientPage - 1) * pageSize, currentClientPage * pageSize)

  const canGoPrev = isServerPaginated ? currentPage > 1 : currentClientPage > 1
  const canGoNext = isServerPaginated ? hasMore : currentClientPage < totalClientPages
  const showPagination = canGoPrev || canGoNext

  const rangeStart = (currentPage - 1) * pageSize + 1
  const rangeEnd = rangeStart + visibleEvents.length - 1

  const handlePrev = () => {
    setExpandedId(null)
    if (isServerPaginated) {
      onPrevPage?.()
    } else {
      setClientPageState({ key: filterKey, page: Math.max(1, currentClientPage - 1) })
    }
  }

  const handleNext = () => {
    setExpandedId(null)
    if (isServerPaginated) {
      onNextPage?.()
    } else {
      setClientPageState({
        key: filterKey,
        page: Math.min(totalClientPages, currentClientPage + 1),
      })
    }
  }

  const handleFirst = () => {
    setExpandedId(null)
    if (isServerPaginated) {
      onFirstPage?.()
    } else {
      setClientPageState({ key: filterKey, page: 1 })
    }
  }

  return (
    <section className="space-y-3">
      <div className="flex flex-col justify-between gap-3 sm:flex-row sm:items-end">
        <div>
          <h2 className="text-xl font-semibold text-content-primary">
            {title}
            {!isLoading && visibleEvents.length > 0 ? (
              <span className="ml-2 font-mono text-xs font-normal text-content-tertiary">
                {isServerPaginated
                  ? `(${i18n.fmt.number(rangeStart)}–${i18n.fmt.number(rangeEnd)}${hasMore ? '+' : ''})`
                  : totalClientPages > 1
                    ? i18n.t('analytics.rangestartRangeendOfCount', {
                        rangeStart: i18n.fmt.number(rangeStart),
                        rangeEnd: i18n.fmt.number(rangeEnd),
                        count: i18n.fmt.number(events.length),
                      })
                    : `(${i18n.fmt.number(events.length)}${hasMore ? '+' : ''})`}
              </span>
            ) : null}
          </h2>
          {subtitle ? <p className="mt-0.5 text-xs text-content-tertiary">{subtitle}</p> : null}
        </div>

        <div className="flex flex-wrap items-center gap-2">
          {extraControls}
          {filters && filters.length > 0 && onFilterChange ? (
            <SlidingGroup
              className="flex flex-wrap gap-1.5"
              role="group"
              aria-label={i18n.t('analytics.filter', { title })}
            >
              {filters.map((f) => {
                const active = f.id === activeFilter
                return (
                  <button
                    key={f.id}
                    type="button"
                    aria-pressed={active}
                    onClick={() => {
                      setExpandedId(null)
                      onFilterChange(f.id)
                    }}
                    className={`min-h-touch lg:min-h-control cursor-pointer border px-3 py-1.5 text-xs font-semibold transition-colors ${
                      active
                        ? 'border-transparent text-brand-peach'
                        : 'border-brand-border/30 text-content-secondary hover:border-interactive/50 hover:text-content-primary'
                    }`}
                  >
                    {f.label}
                  </button>
                )
              })}
            </SlidingGroup>
          ) : null}
        </div>
      </div>

      <Panel>
        {isLoading ? (
          <div className="p-5">
            <LoadingState rows={4} />
          </div>
        ) : awaitingDeploy ? (
          <EmptyState
            title={i18n.t('analytics.onChainEventFeedAwaitingBackend')}
            message={i18n.t('analytics.deployTheUpdatedInsightsEventsApi')}
          />
        ) : isError ? (
          <ErrorState
            title={i18n.t('analytics.unableToLoadOnChainEvents')}
            message={errorMessage ?? i18n.t('analytics.unexpectedApiError')}
            onRetry={onRetry}
          />
        ) : visibleEvents.length > 0 ? (
          <>
            <div className="overflow-x-auto">
              <table className="block w-full text-left text-xs sm:table sm:min-w-3xl">
                <caption className="sr-only">{caption ?? title}</caption>
                <thead className="max-sm:sr-only border-b border-brand-border/25 bg-app-bg/40 text-xs uppercase tracking-label text-content-tertiary">
                  <tr>
                    <th scope="col" className="whitespace-nowrap px-4 py-3">
                      {i18n.t('analytics.timeUtc')}
                    </th>
                    <th scope="col" className="whitespace-nowrap px-4 py-3">
                      {i18n.t('analytics.tx')}
                    </th>
                    <th scope="col" className="whitespace-nowrap px-4 py-3">
                      {i18n.t('analytics.event')}
                    </th>
                    <th scope="col" className="whitespace-nowrap px-4 py-3">
                      {i18n.t('analytics.contract')}
                    </th>
                    {!hideAccountColumn ? (
                      <th scope="col" className="whitespace-nowrap px-4 py-3">
                        {i18n.t('analytics.account')}
                      </th>
                    ) : null}
                    <th scope="col" className="px-4 py-3">
                      {i18n.t('analytics.decodedData')}
                    </th>
                  </tr>
                </thead>
                <tbody
                  className={`max-sm:block divide-y divide-brand-border/15 transition-opacity ${
                    isFetchingPage ? 'opacity-65' : 'opacity-100'
                  }`}
                >
                  {visibleEvents.map((ev) => {
                    const isExpanded = expandedId === ev.id
                    const eventIdForTx = ev.source === 'perps' ? `${ev.txHash}:${String(ev.logIndex)}` : undefined
                    return (
                      <tr
                        key={ev.id}
                        className="align-top transition-colors hover:bg-app-bg/35 max-sm:grid max-sm:grid-cols-[minmax(0,1fr)_auto] max-sm:gap-2 max-sm:p-4 max-sm:[&>td]:p-0 max-sm:[&>td]:whitespace-normal max-sm:[&>td]:wrap-anywhere"
                      >
                        <td className="whitespace-nowrap px-4 py-3 font-mono text-content-secondary">
                          {ev.occurredAt ? (
                            i18n.fmt.formatUtc(ev.occurredAt)
                          ) : (
                            <span className="text-content-tertiary">
                              {i18n.t('analytics.timestampUnavailable')}
                            </span>
                          )}
                          <div className="mt-0.5 text-2xs text-content-tertiary">
                            {i18n.t('analytics.blkLog', {
                              blockNumber: i18n.fmt.number(BigInt(ev.blockNumber)),
                              logIndex: ev.logIndex,
                            })}
                          </div>
                        </td>
                        <td className="whitespace-nowrap px-4 py-3 max-sm:text-right">
                          <TxHashLink
                            txHash={ev.txHash}
                            eventId={eventIdForTx}
                            state={fromPath ? { from: fromPath, sourceName } : undefined}
                          />
                        </td>
                        <td className="col-span-2 whitespace-nowrap px-4 py-3 max-sm:flex max-sm:flex-wrap max-sm:items-center max-sm:gap-2">
                          <span
                            className={`inline-block border px-2 py-0.5 font-mono text-xs font-semibold ${eventBadgeClass(ev.eventName)}`}
                          >
                            {ev.eventName}
                          </span>
                          {ev.orderId ? (
                            <div className="mt-1 font-mono text-2xs text-content-tertiary">
                              {ev.orderId.startsWith('#')
                                ? ev.orderId
                                : i18n.t('analytics.orderOrderid', { orderId: ev.orderId })}
                            </div>
                          ) : null}
                        </td>
                        <td className="whitespace-nowrap px-4 py-3 font-mono">
                          <Link
                            to={`/protocol/contracts/${ev.contractAddress.toLowerCase()}`}
                            title={`${ev.contractLabel} (${ev.contractAddress})`}
                            className="font-medium text-content-primary transition-colors hover:text-brand-peach hover:underline"
                          >
                            {ev.contractLabel}
                          </Link>
                          <div className="mt-0.5 text-2xs text-content-tertiary">
                            {shortAddress(ev.contractAddress)}
                          </div>
                        </td>
                        {!hideAccountColumn ? (
                          <td className="whitespace-nowrap px-4 py-3 font-mono max-sm:text-right">
                            {ev.account ? (
                              <Link
                                to={`/wallets/${ev.account.toLowerCase()}`}
                                title={ev.account}
                                className="text-brand-peach hover:underline"
                              >
                                {shortAddress(ev.account)}
                              </Link>
                            ) : (
                              <span className="text-content-tertiary">—</span>
                            )}
                          </td>
                        ) : null}
                        <td className="col-span-2 px-4 py-3 font-mono text-xs text-content-secondary sm:min-w-64 sm:max-w-md">
                          <div className="flex items-start justify-between gap-2">
                            <span className="min-w-0 wrap-anywhere">{summarizeEventPayload(ev.data)}</span>
                            <button
                              type="button"
                              aria-expanded={isExpanded}
                              data-insights-expand="event_json"
                              onClick={() => {
                                setExpandedId((prev) => (prev === ev.id ? null : ev.id))
                              }}
                              className="min-h-touch min-w-touch shrink-0 cursor-pointer text-xs lg:min-h-control font-semibold text-brand-peach hover:underline"
                            >
                              {isExpanded ? i18n.t('analytics.hideJson') : i18n.t('analytics.json')}
                            </button>
                          </div>
                          {isExpanded ? (
                            <pre className="mt-2 max-h-56 max-w-full overflow-auto whitespace-pre-wrap break-all border border-brand-border/20 bg-app-bg p-2.5 text-xs text-content-primary">
                              {JSON.stringify(ev.data, null, 2)}
                            </pre>
                          ) : null}
                        </td>
                      </tr>
                    )
                  })}
                </tbody>
              </table>
            </div>
            {showPagination ? (
              <nav
                aria-label={i18n.t('analytics.pagination', { title })}
                className="flex flex-wrap items-center justify-between gap-3 border-t border-brand-border/20 bg-app-bg/30 px-4 py-2.5 font-mono text-xs"
              >
                <span className="text-content-tertiary tabular-nums">
                  {i18n.rich('analytics.showingPage', {
                    rangeStart: i18n.fmt.number(rangeStart),
                    rangeEnd: i18n.fmt.number(rangeEnd),
                    state: !isServerPaginated ? i18n.t('analytics.ofCount', { count: i18n.fmt.number(events.length) }) : '',
                    strong: <strong className="text-content-primary">{i18n.fmt.number(currentPage)}</strong>,
                    state2: !isServerPaginated
                      ? i18n.t('analytics.ofTotalclientpages', { totalClientPages: i18n.fmt.number(totalClientPages) })
                      : '',
                    state3: isFetchingPage ? i18n.t('analytics.loading') : '',
                  })}
                </span>

                <div className="flex items-center gap-1.5">
                  {currentPage > 2 && (!isServerPaginated || onFirstPage) ? (
                    <button
                      type="button"
                      disabled={isFetchingPage}
                      onClick={handleFirst}
                      className="min-h-touch lg:min-h-control cursor-pointer border border-brand-border/30 bg-surface-panel px-2.5 py-1 text-xs font-semibold text-content-secondary transition-colors hover:border-brand-peach/50 hover:text-content-primary disabled:cursor-not-allowed disabled:opacity-40"
                    >
                      {i18n.t('analytics.latest')}
                    </button>
                  ) : null}
                  <button
                    type="button"
                    disabled={!canGoPrev || isFetchingPage}
                    onClick={handlePrev}
                    className="min-h-touch lg:min-h-control cursor-pointer border border-brand-border/30 bg-surface-panel px-2.5 py-1 text-xs font-semibold text-content-secondary transition-colors hover:border-brand-peach/50 hover:text-content-primary disabled:cursor-not-allowed disabled:opacity-40"
                  >
                    {i18n.t('analytics.prev')}
                  </button>
                  <button
                    type="button"
                    disabled={!canGoNext || isFetchingPage}
                    onClick={handleNext}
                    className="min-h-touch lg:min-h-control cursor-pointer border border-brand-border/30 bg-surface-panel px-2.5 py-1 text-xs font-semibold text-content-secondary transition-colors hover:border-brand-peach/50 hover:text-content-primary disabled:cursor-not-allowed disabled:opacity-40"
                  >
                    {i18n.t('analytics.next')}
                  </button>
                </div>
              </nav>
            ) : null}
          </>
        ) : (
          <EmptyState title={emptyTitle} message={emptyMessage} />
        )}
      </Panel>
    </section>
  )
}
