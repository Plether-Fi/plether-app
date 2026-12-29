import { useMemo, useState } from 'react'
import { type Abi, type Address, type PublicClient } from 'viem'
import {
  InsightsApiError,
  useEventCursorPagination,
  useProtocolEvents,
  type ProtocolContractRecord,
} from '../../api'
import { shortHash } from '../../api/protocol'
import {
  stringifyAbiValue,
  type AbiEventDescriptor,
} from '../../contracts/abiUtils'
import type { AbiItemDoc } from '../../contracts/registry'
import {
  DEFAULT_RPC_LOG_SCAN_BLOCKS,
  scanContractLogs,
  type RpcLogScanResult,
} from '../../contracts/rpc'
import { CopyButton } from '../ActionButtons'
import { OnchainEventTrace } from '../OnchainEventTrace'
import { TxHashLink } from '../TxHashLink'
import { EmptyState, Panel } from '../ui'
import { SlidingGroup } from '../SlidingGroup'

const RPC_SPAN_OPTIONS = [2_500, 10_000, 25_000, 50_000] as const

export function ContractEventLogsPanel({
  contract,
  abi,
  events,
  publicClient,
  selectedEventName,
  onSelectedEventNameChange,
}: {
  contract: ProtocolContractRecord
  abi: Abi
  events: readonly AbiEventDescriptor[]
  publicClient: PublicClient
  selectedEventName: string
  onSelectedEventNameChange: (next: string) => void
}) {
  const [logSource, setLogSource] = useState<'indexed' | 'rpc'>('indexed')
  const [rpcBlockSpan, setRpcBlockSpan] = useState<number>(DEFAULT_RPC_LOG_SCAN_BLOCKS)
  const [rpcScanning, setRpcScanning] = useState(false)
  const [rpcError, setRpcError] = useState<string | null>(null)
  const [rpcResult, setRpcResult] = useState<RpcLogScanResult | null>(null)
  const [expandedRpcLogId, setExpandedRpcLogId] = useState<string | null>(null)

  const pagination = useEventCursorPagination(`${contract.address}:${selectedEventName}`)
  const indexedEventsQuery = useProtocolEvents({
    contract: contract.address,
    event: selectedEventName === 'all' ? undefined : selectedEventName,
    beforeBlock: pagination.beforeBlock,
    beforeLog: pagination.beforeLog,
    limit: pagination.pageSize,
  })

  const eventFilterOptions = useMemo(() => {
    const uniqueNames = Array.from(new Set(events.map((ev) => ev.name))).sort((a, b) =>
      a.localeCompare(b),
    )
    return [
      { id: 'all', label: 'All events' },
      ...uniqueNames.map((name) => ({ id: name, label: name })),
    ]
  }, [events])

  async function handleRpcScan() {
    setRpcScanning(true)
    setRpcError(null)
    try {
      const result = await scanContractLogs(
        publicClient,
        contract.address as Address,
        abi,
        {
          eventName: selectedEventName === 'all' ? undefined : selectedEventName,
          blockSpan: rpcBlockSpan,
        },
      )
      setRpcResult(result)
    } catch (err) {
      setRpcError(err instanceof Error ? err.message : 'RPC eth_getLogs query failed')
    } finally {
      setRpcScanning(false)
    }
  }

  return (
    <div className="space-y-6">
      {/* Mode switcher: Indexed Feed vs Live RPC Scan */}
      <div className="flex flex-wrap items-center justify-between gap-3 border border-brand-border/25 bg-surface-panel px-4 py-3">
        <div className="flex flex-wrap items-center gap-2">
          <span className="font-mono text-xs font-semibold uppercase tracking-kicker text-content-tertiary">
            Log source
          </span>
          <SlidingGroup className="flex items-center gap-1" role="group" aria-label="Event log source">
            <button
              type="button"
              aria-pressed={logSource === 'indexed'}
              onClick={() => {
                setLogSource('indexed')
              }}
              className={`min-h-touch lg:min-h-control border px-3 py-1 font-mono text-xs font-semibold transition-colors ${
                logSource === 'indexed'
                  ? 'border-transparent text-brand-peach'
                  : 'border-brand-border/30 text-content-secondary hover:border-brand-peach/60 hover:text-content-primary'
              }`}
            >
              Indexed Feed
            </button>
            <button
              type="button"
              aria-pressed={logSource === 'rpc'}
              onClick={() => {
                setLogSource('rpc')
              }}
              className={`min-h-touch lg:min-h-control border px-3 py-1 font-mono text-xs font-semibold transition-colors ${
                logSource === 'rpc'
                  ? 'border-transparent text-brand-peach'
                  : 'border-brand-border/30 text-content-secondary hover:border-brand-peach/60 hover:text-content-primary'
              }`}
            >
              Live RPC Scan (eth_getLogs)
            </button>
          </SlidingGroup>
        </div>

        {events.length > 0 ? (
          <div className="flex min-w-0 items-center gap-2 max-xs:w-full">
            <label
              htmlFor="contract-event-name-filter"
              className="font-mono text-xs text-content-tertiary"
            >
              Event
            </label>
            <select
              id="contract-event-name-filter"
              value={selectedEventName}
              onChange={(e) => {
                onSelectedEventNameChange(e.target.value)
              }}
              className="min-h-touch min-w-0 max-xs:flex-1 lg:min-h-control border border-brand-border/35 bg-app-bg px-2.5 py-1 font-mono text-xs text-content-primary focus:border-brand-peach focus:outline-none"
            >
              {eventFilterOptions.map((opt) => (
                <option key={opt.id} value={opt.id}>
                  {opt.label}
                </option>
              ))}
            </select>
          </div>
        ) : null}
      </div>

      {logSource === 'indexed' ? (
        <OnchainEventTrace
          title={`Indexed events for ${contract.name}`}
          subtitle="Canonical contract logs indexed by the Insights backend. Switch to Live RPC Scan for non-indexed contracts or custom block ranges."
          events={indexedEventsQuery.data?.events ?? []}
          isLoading={indexedEventsQuery.isLoading}
          isError={indexedEventsQuery.isError}
          awaitingDeploy={
            indexedEventsQuery.error instanceof InsightsApiError &&
            indexedEventsQuery.error.status === 404
          }
          errorMessage={indexedEventsQuery.error?.message}
          onRetry={() => void indexedEventsQuery.refetch()}
          pageSize={pagination.pageSize}
          page={pagination.page}
          hasMore={Boolean(indexedEventsQuery.data?.hasMore && indexedEventsQuery.data.nextCursor)}
          isFetchingPage={indexedEventsQuery.isFetching && !indexedEventsQuery.isLoading}
          onPrevPage={pagination.goPrev}
          onNextPage={() => {
            pagination.goNext(indexedEventsQuery.data?.nextCursor)
          }}
          onFirstPage={pagination.goFirst}
          fromPath={`/protocol/contracts/${contract.key}?tab=logs`}
          fromLabel={`Back to ${contract.name}`}
          emptyTitle={`No indexed logs for ${contract.name}`}
          emptyMessage="This contract either has not emitted matching events in the indexed perps feed or is not part of the indexed feed — try Live RPC Scan above to query eth_getLogs directly."
          caption={`Indexed on-chain events emitted by ${contract.name}`}
        />
      ) : (
        <section className="space-y-3" aria-labelledby="rpc-log-scan-title">
          <div className="flex flex-wrap items-end justify-between gap-3">
            <div>
              <h2 id="rpc-log-scan-title" className="text-xl font-semibold">
                Live RPC Log Scan
              </h2>
              <p className="mt-0.5 text-xs text-content-tertiary">
                Directly queries <code className="font-mono">eth_getLogs</code> on this contract
                address and decodes logs against its ABI.
              </p>
            </div>
            <div className="flex flex-wrap items-center gap-2">
              <label
                htmlFor="rpc-block-span"
                className="font-mono text-xs text-content-tertiary"
              >
                Window
              </label>
              <select
                id="rpc-block-span"
                value={rpcBlockSpan}
                onChange={(e) => {
                  setRpcBlockSpan(Number(e.target.value))
                }}
                className="min-h-touch lg:min-h-control border border-brand-border/35 bg-surface-panel px-2.5 py-1.5 font-mono text-xs text-content-primary focus:border-brand-peach focus:outline-none"
              >
                {RPC_SPAN_OPTIONS.map((span) => (
                  <option key={span} value={span}>
                    Last {span.toLocaleString('en-US')} blocks
                  </option>
                ))}
              </select>
              <button
                type="button"
                disabled={rpcScanning}
                onClick={() => void handleRpcScan()}
                className="min-h-touch lg:min-h-control border primary-action px-4 py-1.5 font-mono text-xs font-semibold transition-colors disabled:cursor-not-allowed disabled:opacity-50"
              >
                {rpcScanning ? 'Scanning…' : 'Scan recent logs'}
              </button>
            </div>
          </div>

          <Panel>
            {rpcError ? (
              <div className="p-5 font-mono text-xs text-brand-orange" role="alert">
                {rpcError}
              </div>
            ) : !rpcResult ? (
              <EmptyState
                title="Ready to scan live RPC logs"
                message={`Click "Scan recent logs" to query the last ${rpcBlockSpan.toLocaleString('en-US')} blocks on ${contract.name}.`}
              />
            ) : rpcResult.logs.length === 0 ? (
              <EmptyState
                title="No logs in scanned range"
                message={`Scanned blocks #${rpcResult.fromBlock.toLocaleString('en-US')} – #${rpcResult.toBlock.toLocaleString('en-US')} (0 matching logs).`}
              />
            ) : (
              <div>
                <div className="border-b border-brand-border/20 bg-app-bg/40 px-4 py-2 font-mono text-xs text-content-tertiary">
                  Blocks #{rpcResult.fromBlock.toLocaleString('en-US')} – #
                  {rpcResult.toBlock.toLocaleString('en-US')} ·{' '}
                  <strong className="text-content-primary">
                    {rpcResult.logs.length.toLocaleString('en-US')}
                  </strong>{' '}
                  log{rpcResult.logs.length === 1 ? '' : 's'}
                </div>
                <div className="overflow-x-auto">
                  <table className="w-full min-w-2xl text-left text-xs">
                    <thead className="border-b border-brand-border/25 bg-app-bg/30 text-xs uppercase tracking-label text-content-tertiary">
                      <tr>
                        <th scope="col" className="px-4 py-2.5">Block / Log</th>
                        <th scope="col" className="px-4 py-2.5">Tx</th>
                        <th scope="col" className="px-4 py-2.5">Event</th>
                        <th scope="col" className="px-4 py-2.5">Decoded arguments</th>
                      </tr>
                    </thead>
                    <tbody className="divide-y divide-brand-border/15">
                      {rpcResult.logs.slice(0, 100).map((log) => {
                        const isExpanded = expandedRpcLogId === log.id
                        const argEntries = log.decodedArgs ? Object.entries(log.decodedArgs) : []
                        return (
                          <tr key={log.id} className="align-top hover:bg-app-bg/35">
                            <td className="whitespace-nowrap px-4 py-2.5 font-mono text-content-secondary">
                              #{log.blockNumber.toLocaleString('en-US')}
                              <div className="text-2xs text-content-tertiary">
                                log #{String(log.logIndex)}
                              </div>
                            </td>
                            <td className="whitespace-nowrap px-4 py-2.5">
                              <TxHashLink
                                txHash={log.txHash}
                                state={{
                                  from: `/protocol/contracts/${contract.key}?tab=logs`,
                                  fromLabel: `Back to ${contract.name}`,
                                }}
                              />
                            </td>
                            <td className="whitespace-nowrap px-4 py-2.5">
                              <span className="inline-block border border-brand-peach/35 bg-brand-peach/10 px-2 py-0.5 font-mono text-xs font-semibold text-brand-peach">
                                {log.eventName}
                              </span>
                            </td>
                            <td className="px-4 py-2.5 font-mono text-xs text-content-secondary">
                              <div className="flex items-start justify-between gap-2">
                                <span className="break-all">
                                  {argEntries.length > 0
                                    ? argEntries
                                        .map(
                                          ([k, v]) =>
                                            `${k}=${typeof v === 'bigint' ? v.toString() : String(v)}`,
                                        )
                                        .join(' · ')
                                    : `${String(log.topics.length)} topics · ${String((log.data.length - 2) / 2)}B data`}
                                </span>
                                <button
                                  type="button"
                                  onClick={() => {
                                    setExpandedRpcLogId((prev) => (prev === log.id ? null : log.id))
                                  }}
                                  className="shrink-0 text-2xs font-semibold text-brand-peach hover:underline"
                                >
                                  {isExpanded ? 'Hide' : 'Details'}
                                </button>
                              </div>
                              {isExpanded ? (
                                <pre className="mt-2 max-h-56 overflow-auto border border-brand-border/20 bg-app-bg p-2.5 text-xs text-content-primary">
                                  {stringifyAbiValue({
                                    args: log.decodedArgs,
                                    topics: log.topics,
                                    data: log.data,
                                  })}
                                </pre>
                              ) : null}
                            </td>
                          </tr>
                        )
                      })}
                    </tbody>
                  </table>
                </div>
              </div>
            )}
          </Panel>
        </section>
      )}
    </div>
  )
}

export function ContractDeclaredEventsPanel({
  events,
  eventDocs,
  onInspectEventLogs,
}: {
  events: readonly AbiEventDescriptor[]
  eventDocs?: Record<string, AbiItemDoc>
  onInspectEventLogs?: (eventName: string) => void
}) {
  const [eventRefSearch, setEventRefSearch] = useState('')

  const filteredEventDescriptors = useMemo(() => {
    const needle = eventRefSearch.trim().toLowerCase()
    if (!needle) return events
    return events.filter((ev) => {
      const evDoc = eventDocs?.[ev.signature]
      return (
        ev.name.toLowerCase().includes(needle) ||
        ev.signature.toLowerCase().includes(needle) ||
        ev.topic0.toLowerCase().includes(needle) ||
        (evDoc?.notice?.toLowerCase().includes(needle) ?? false)
      )
    })
  }, [events, eventDocs, eventRefSearch])

  return (
    <section className="space-y-3" aria-labelledby="event-abi-ref-title">
      <div className="flex flex-wrap items-end justify-between gap-3">
        <div>
          <h2 id="event-abi-ref-title" className="text-xl font-semibold">
            Declared ABI Events{' '}
            <span className="ml-1 font-mono text-xs font-normal text-content-tertiary">
              ({String(events.length)})
            </span>
          </h2>
          <p className="mt-0.5 text-xs text-content-tertiary">
            Canonical event signatures, indexed topic parameters, NatSpec documentation, and
            keccak256 <code className="font-mono">topic0</code> hashes
          </p>
        </div>
        {events.length > 4 ? (
          <input
            type="search"
            value={eventRefSearch}
            onChange={(e) => {
              setEventRefSearch(e.target.value)
            }}
            placeholder="Filter event name or topic0…"
            aria-label="Filter declared events"
            className="min-h-touch lg:min-h-control w-full border border-brand-border/35 bg-surface-panel px-3 py-1.5 text-xs text-content-primary placeholder:text-content-tertiary focus:border-brand-peach focus:outline-none sm:w-64"
          />
        ) : null}
      </div>

      <Panel>
        {filteredEventDescriptors.length === 0 ? (
          <EmptyState
            title="No declared events"
            message={
              events.length === 0
                ? 'No events are present in the compiled ABI for this contract.'
                : 'No events match your search filter.'
            }
          />
        ) : (
          <div className="divide-y divide-brand-border/15">
            {filteredEventDescriptors.map((ev) => {
              const evDoc = eventDocs?.[ev.signature]
              return (
                <div key={ev.id} className="space-y-2 px-4 py-3">
                  <div className="flex flex-wrap items-center justify-between gap-2">
                    <div className="flex flex-wrap items-center gap-2">
                      <span className="wrap-anywhere font-mono text-sm font-semibold text-content-primary">
                        {ev.name}
                      </span>
                      {ev.anonymous ? (
                        <span className="border border-brand-yellow/40 bg-brand-yellow/10 px-1.5 py-0.5 font-mono text-2xs text-brand-yellow">
                          anonymous
                        </span>
                      ) : null}
                    </div>
                    <div className="flex flex-wrap items-center gap-2">
                      <div className="inline-flex items-center gap-1.5 font-mono text-xs text-content-tertiary">
                        <span>topic0:</span>
                        <span className="text-content-secondary" title={ev.topic0}>
                          {shortHash(ev.topic0)}
                        </span>
                        <CopyButton value={ev.topic0} ariaLabel={`Copy topic0 for ${ev.name}`} />
                      </div>
                      {onInspectEventLogs ? (
                        <button
                          type="button"
                          onClick={() => {
                            onInspectEventLogs(ev.name)
                          }}
                          className="min-h-touch lg:min-h-control border border-brand-border/30 bg-app-bg px-2 py-0.5 font-mono text-xs font-semibold text-brand-peach transition-colors hover:border-brand-peach hover:bg-surface-panel"
                        >
                          View logs →
                        </button>
                      ) : null}
                    </div>
                  </div>
                  {evDoc?.notice ? (
                    <p className="text-xs leading-5 text-content-secondary">{evDoc.notice}</p>
                  ) : null}
                  {evDoc?.details ? (
                    <p className="text-xs leading-5 text-content-tertiary">{evDoc.details}</p>
                  ) : null}
                  <p className="break-all font-mono text-xs text-content-tertiary">
                    {ev.signature}
                  </p>
                  {ev.inputs.length > 0 ? (
                    <div className="flex flex-wrap gap-1.5 pt-0.5">
                      {ev.inputs.map((inp, idx) => {
                        const paramNote = inp.name ? evDoc?.params?.[inp.name] : undefined
                        return (
                          <span
                            key={`${inp.name ?? 'param'}-${String(idx)}`}
                            title={paramNote}
                            className={`inline-flex max-w-full flex-wrap items-center gap-1 wrap-anywhere border px-2 py-0.5 font-mono text-xs ${
                              inp.indexed
                                ? 'border-brand-peach/35 bg-brand-peach/10 text-brand-peach'
                                : 'border-brand-border/25 bg-app-bg text-content-secondary'
                            }`}
                          >
                            {inp.indexed ? (
                              <span className="text-2xs uppercase tracking-label">
                                indexed
                              </span>
                            ) : null}
                            <span className="text-content-tertiary">{inp.type}</span>
                            {inp.name ? (
                              <span className="font-semibold text-content-primary">{inp.name}</span>
                            ) : null}
                          </span>
                        )
                      })}
                    </div>
                  ) : null}
                </div>
              )
            })}
          </div>
        )}
      </Panel>
    </section>
  )
}
