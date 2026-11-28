import { useState, type ReactNode } from 'react'
import { Link } from 'react-router-dom'
import type { OnchainEventItem } from '../api/events'
import { formatUtc, shortAddress } from '../utils/format'
import { eventBadgeClass, summarizeEventPayload } from '../utils/onchainEvents'
import { TxHashLink } from './TxHashLink'
import { EmptyState, ErrorState, LoadingState, Panel } from './ui'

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
  /** Optional pagination callback when more events are available. */
  hasMore?: boolean
  loadingMore?: boolean
  onLoadMore?: () => void
  /** Route back-link metadata passed to TxHashLink. */
  fromPath?: string
  fromLabel?: string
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
  hasMore = false,
  loadingMore = false,
  onLoadMore,
  fromPath,
  fromLabel,
  emptyTitle = 'No on-chain events recorded',
  emptyMessage = 'Indexed contract events matching the current filter will stream here automatically.',
  initialExpandedId = null,
  caption,
}: OnchainEventTraceProps<TFilter>) {
  const [expandedId, setExpandedId] = useState<string | null>(initialExpandedId)

  return (
    <section className="space-y-3">
      <div className="flex flex-col justify-between gap-3 sm:flex-row sm:items-end">
        <div>
          <h2 className="text-lg font-semibold text-content-primary">
            {title}
            {!isLoading && events.length > 0 ? (
              <span className="ml-2 font-mono text-xs font-normal text-content-tertiary">
                ({String(events.length)}
                {hasMore ? '+' : ''})
              </span>
            ) : null}
          </h2>
          {subtitle ? <p className="mt-0.5 text-xs text-content-tertiary">{subtitle}</p> : null}
        </div>

        <div className="flex flex-wrap items-center gap-2">
          {extraControls}
          {filters && filters.length > 0 && onFilterChange ? (
            <div className="flex flex-wrap gap-1.5" role="group" aria-label={`${title} filter`}>
              {filters.map((f) => {
                const active = f.id === activeFilter
                return (
                  <button
                    key={f.id}
                    type="button"
                    aria-pressed={active}
                    onClick={() => {
                      onFilterChange(f.id)
                    }}
                    className={`cursor-pointer border px-3 py-1.5 text-xs font-semibold transition-colors ${
                      active
                        ? 'border-brand-orange bg-brand-orange text-content-primary'
                        : 'border-brand-border/30 bg-surface-panel text-content-secondary hover:border-brand-orange/50 hover:text-content-primary'
                    }`}
                  >
                    {f.label}
                  </button>
                )
              })}
            </div>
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
            title="On-chain event feed awaiting backend deployment"
            message="Deploy the updated Insights events API endpoint to stream indexed contract logs here."
          />
        ) : isError ? (
          <ErrorState
            title="Unable to load on-chain events"
            message={errorMessage ?? 'Unexpected API error'}
            onRetry={onRetry}
          />
        ) : events.length > 0 ? (
          <>
            <div className="overflow-x-auto">
              <table className="w-full min-w-[780px] text-left text-xs">
                <caption className="sr-only">{caption ?? title}</caption>
                <thead className="border-b border-brand-border/25 bg-app-bg/40 text-[11px] uppercase tracking-[0.08em] text-content-tertiary">
                  <tr>
                    <th scope="col" className="whitespace-nowrap px-4 py-3">Time (UTC)</th>
                    <th scope="col" className="whitespace-nowrap px-4 py-3">Tx</th>
                    <th scope="col" className="whitespace-nowrap px-4 py-3">Event</th>
                    <th scope="col" className="whitespace-nowrap px-4 py-3">Contract</th>
                    {!hideAccountColumn ? (
                      <th scope="col" className="whitespace-nowrap px-4 py-3">Account</th>
                    ) : null}
                    <th scope="col" className="px-4 py-3">Decoded data</th>
                  </tr>
                </thead>
                <tbody className="divide-y divide-brand-border/15">
                  {events.map((ev) => {
                    const isExpanded = expandedId === ev.id
                    const eventIdForTx =
                      ev.source === 'perps' ? `${ev.txHash}:${String(ev.logIndex)}` : undefined
                    return (
                      <tr key={ev.id} className="align-top transition-colors hover:bg-app-bg/35">
                        <td className="whitespace-nowrap px-4 py-3 font-mono text-content-secondary">
                          {ev.occurredAt ? (
                            formatUtc(ev.occurredAt)
                          ) : (
                            <span>#{Number(ev.blockNumber).toLocaleString('en-US')}</span>
                          )}
                          <div className="mt-0.5 text-[10px] text-content-tertiary">
                            blk #{Number(ev.blockNumber).toLocaleString('en-US')} · log #{ev.logIndex}
                          </div>
                        </td>
                        <td className="whitespace-nowrap px-4 py-3">
                          <TxHashLink
                            txHash={ev.txHash}
                            eventId={eventIdForTx}
                            state={
                              fromPath
                                ? { from: fromPath, fromLabel: fromLabel ?? title }
                                : undefined
                            }
                          />
                        </td>
                        <td className="whitespace-nowrap px-4 py-3">
                          <span
                            className={`inline-block border px-2 py-0.5 font-mono text-[11px] font-semibold ${eventBadgeClass(ev.eventName)}`}
                          >
                            {ev.eventName}
                          </span>
                          {ev.orderId ? (
                            <div className="mt-1 font-mono text-[10px] text-content-tertiary">
                              {ev.orderId.startsWith('#') ? ev.orderId : `order #${ev.orderId}`}
                            </div>
                          ) : null}
                        </td>
                        <td className="whitespace-nowrap px-4 py-3 font-mono">
                          <span
                            title={ev.contractAddress}
                            className="font-medium text-content-primary"
                          >
                            {ev.contractLabel}
                          </span>
                          <div className="mt-0.5 text-[10px] text-content-tertiary">
                            {shortAddress(ev.contractAddress)}
                          </div>
                        </td>
                        {!hideAccountColumn ? (
                          <td className="whitespace-nowrap px-4 py-3 font-mono">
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
                        <td className="px-4 py-3 font-mono text-[11px] text-content-secondary">
                          <div className="flex items-start justify-between gap-2">
                            <span className="break-all">{summarizeEventPayload(ev.data)}</span>
                            <button
                              type="button"
                              onClick={() => {
                                setExpandedId((prev) => (prev === ev.id ? null : ev.id))
                              }}
                              className="shrink-0 cursor-pointer text-[10px] font-semibold text-brand-peach hover:underline"
                            >
                              {isExpanded ? 'Hide JSON' : 'JSON'}
                            </button>
                          </div>
                          {isExpanded ? (
                            <pre className="mt-2 max-h-56 overflow-auto border border-brand-border/20 bg-app-bg p-2.5 text-[11px] text-content-primary">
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
            {hasMore && onLoadMore ? (
              <div className="flex justify-center border-t border-brand-border/20 p-3">
                <button
                  type="button"
                  disabled={loadingMore}
                  onClick={onLoadMore}
                  className="cursor-pointer border border-brand-border/40 bg-app-bg px-4 py-1.5 font-mono text-xs font-semibold text-brand-peach transition-colors hover:border-brand-peach hover:bg-brand-peach/10 disabled:opacity-50"
                >
                  {loadingMore ? 'Loading older events…' : 'Load older events'}
                </button>
              </div>
            ) : null}
          </>
        ) : (
          <EmptyState title={emptyTitle} message={emptyMessage} />
        )}
      </Panel>
    </section>
  )
}
