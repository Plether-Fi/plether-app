import { useMemo, useState } from 'react'
import type { Abi } from 'viem'
import type { InspectedContractAbi } from '../../contracts/abiUtils'
import type { ContractNatSpecDocs } from '../../contracts/registry'
import { shortHash } from '../../api/protocol'
import { CopyButton } from '../ActionButtons'
import { EmptyState, Panel } from '../ui'
import { SlidingGroup } from '../SlidingGroup'

type SelectorFilter = 'all' | 'read' | 'write' | 'event' | 'error'

interface SelectorEntry {
  kind: 'read' | 'write' | 'event' | 'error'
  name: string
  signature: string
  hash: string
  doc?: string
}

export function ContractAbiPanel({
  contractName,
  abi,
  abiSha256,
  inspected,
  docs,
}: {
  contractName: string
  abi: Abi
  abiSha256: string | null
  inspected: InspectedContractAbi
  docs?: ContractNatSpecDocs
}) {
  const [filter, setFilter] = useState<SelectorFilter>('all')
  const [search, setSearch] = useState('')
  const [showJson, setShowJson] = useState(false)
  const [copiedAbi, setCopiedAbi] = useState(false)

  const abiJsonString = useMemo(() => JSON.stringify(abi, null, 2), [abi])

  const allSelectors = useMemo<SelectorEntry[]>(() => {
    return [
      ...inspected.readFunctions.map((fn) => ({
        kind: 'read' as const,
        name: fn.name,
        signature: fn.signature,
        hash: fn.selector,
        doc: docs?.methods?.[fn.signature]?.notice ?? docs?.methods?.[fn.signature]?.details,
      })),
      ...inspected.writeFunctions.map((fn) => ({
        kind: 'write' as const,
        name: fn.name,
        signature: fn.signature,
        hash: fn.selector,
        doc: docs?.methods?.[fn.signature]?.notice ?? docs?.methods?.[fn.signature]?.details,
      })),
      ...inspected.events.map((ev) => ({
        kind: 'event' as const,
        name: ev.name,
        signature: ev.signature,
        hash: ev.topic0,
        doc: docs?.events?.[ev.signature]?.notice ?? docs?.events?.[ev.signature]?.details,
      })),
      ...inspected.errors.map((err) => ({
        kind: 'error' as const,
        name: err.name,
        signature: err.signature,
        hash: err.selector,
        doc: docs?.errors?.[err.signature]?.notice ?? docs?.errors?.[err.signature]?.details,
      })),
    ]
  }, [inspected, docs])

  const filteredSelectors = useMemo(() => {
    const needle = search.trim().toLowerCase()
    return allSelectors.filter((item) => {
      if (filter !== 'all' && item.kind !== filter) return false
      if (!needle) return true
      return (
        item.name.toLowerCase().includes(needle) ||
        item.signature.toLowerCase().includes(needle) ||
        item.hash.toLowerCase().includes(needle) ||
        (item.doc?.toLowerCase().includes(needle) ?? false)
      )
    })
  }, [allSelectors, filter, search])

  function handleCopyAbi() {
    if ('clipboard' in navigator && typeof navigator.clipboard.writeText === 'function') {
      void navigator.clipboard.writeText(abiJsonString).catch(() => undefined)
    }
    setCopiedAbi(true)
    setTimeout(() => {
      setCopiedAbi(false)
    }, 1800)
  }

  function handleDownloadAbi() {
    const blob = new Blob([abiJsonString], { type: 'application/json' })
    const url = URL.createObjectURL(blob)
    const link = document.createElement('a')
    link.href = url
    link.download = `${contractName}.abi.json`
    document.body.appendChild(link)
    link.click()
    link.remove()
    URL.revokeObjectURL(url)
  }

  const kindBadgeClass = (kind: SelectorEntry['kind']) => {
    switch (kind) {
      case 'read':
        return 'border-positive/35 bg-positive/10 text-positive'
      case 'write':
        return 'border-brand-peach/40 bg-brand-peach/10 text-brand-peach'
      case 'event':
        return 'border-chart-blue/40 bg-chart-blue/10 text-chart-blue'
      case 'error':
        return 'border-brand-orange/45 bg-brand-orange/15 text-brand-orange'
    }
  }

  return (
    <div className="space-y-6">
      {/* ABI Export Bar */}
      <Panel className="flex flex-wrap items-center justify-between gap-4 p-4 sm:p-5">
        <div className="space-y-1">
          <p className="font-mono text-xs font-semibold text-content-primary">
            Contract ABI ({String(abi.length)} items)
          </p>
          {abiSha256 ? (
            <div className="flex items-center gap-1.5 font-mono text-xs text-content-tertiary">
              <span>ABI SHA-256:</span>
              <span title={abiSha256}>{shortHash(abiSha256)}</span>
              <CopyButton value={abiSha256} ariaLabel="Copy ABI SHA-256" />
            </div>
          ) : null}
        </div>
        <div className="flex flex-wrap items-center gap-2">
          <button
            type="button"
            onClick={handleCopyAbi}
            className={`min-h-touch lg:min-h-control border px-3 py-1.5 font-mono text-xs font-semibold transition-colors ${
              copiedAbi
                ? 'border-positive/60 bg-positive/10 text-positive'
                : 'border-brand-border/35 bg-app-bg text-content-primary hover:border-brand-peach hover:text-brand-peach'
            }`}
          >
            {copiedAbi ? 'Copied JSON ABI' : 'Copy JSON ABI'}
          </button>
          <button
            type="button"
            onClick={handleDownloadAbi}
            className="min-h-touch lg:min-h-control border border-brand-border/35 bg-app-bg px-3 py-1.5 font-mono text-xs font-semibold text-content-primary transition-colors hover:border-brand-peach hover:text-brand-peach"
          >
            Download .abi.json
          </button>
          <button
            type="button"
            onClick={() => {
              setShowJson((prev) => !prev)
            }}
            className="min-h-touch lg:min-h-control border border-brand-border/35 bg-app-bg px-3 py-1.5 font-mono text-xs font-semibold text-content-secondary transition-colors hover:border-brand-peach hover:text-content-primary"
          >
            {showJson ? 'Hide JSON' : 'Inspect raw JSON'}
          </button>
        </div>
      </Panel>

      {showJson ? (
        <Panel className="p-4">
          <pre className="max-h-abi overflow-auto border border-brand-border/20 bg-app-bg p-4 font-mono text-xs leading-5 text-content-secondary">
            {abiJsonString}
          </pre>
        </Panel>
      ) : null}

      {/* Selector Directory */}
      <section className="space-y-3" aria-labelledby="selector-dir-title">
        <div className="flex flex-wrap items-end justify-between gap-3">
          <div>
            <h2 id="selector-dir-title" className="text-xl font-semibold">
              Selectors, Topics &amp; Custom Errors
            </h2>
            <p className="mt-0.5 text-xs text-content-tertiary">
              Search by function name, custom error, 4-byte selector, or 32-byte event topic0
            </p>
          </div>
          <p className="font-mono text-xs text-content-tertiary">
            Showing {String(filteredSelectors.length)} of {String(allSelectors.length)}
          </p>
        </div>

        <div className="flex flex-col gap-3 sm:flex-row sm:items-center sm:justify-between">
          <SlidingGroup className="flex flex-wrap gap-1.5" role="tablist" aria-label="Selector categories">
            {(
              [
                { id: 'all', label: 'All', count: allSelectors.length },
                { id: 'read', label: 'Read', count: inspected.readFunctions.length },
                { id: 'write', label: 'Write', count: inspected.writeFunctions.length },
                { id: 'event', label: 'Events', count: inspected.events.length },
                { id: 'error', label: 'Errors', count: inspected.errors.length },
              ] as const
            ).map((tab) => {
              const active = filter === tab.id
              return (
                <button
                  key={tab.id}
                  type="button"
                  role="tab"
                  aria-selected={active}
                  onClick={() => {
                    setFilter(tab.id)
                  }}
                  className={`min-h-touch lg:min-h-control border px-3 py-1.5 text-xs font-semibold transition-colors ${
                    active
                      ? 'border-transparent text-brand-peach'
                      : 'border-brand-border/30 text-content-secondary hover:border-brand-peach/50 hover:text-content-primary'
                  }`}
                >
                  {tab.label}{' '}
                  <span className="ml-1 font-mono">{String(tab.count)}</span>
                </button>
              )
            })}
          </SlidingGroup>

          <input
            type="search"
            value={search}
            onChange={(e) => {
              setSearch(e.target.value)
            }}
            placeholder="Search name, signature, or 0x…"
            aria-label="Filter selectors and signatures"
            className="min-h-touch lg:min-h-control w-full border border-brand-border/35 bg-surface-panel px-3 py-1.5 font-mono text-xs text-content-primary placeholder:text-content-tertiary focus:border-brand-peach focus:outline-none sm:w-72"
          />
        </div>

        <Panel>
          {filteredSelectors.length === 0 ? (
            <EmptyState
              title="No matching ABI items"
              message="Try clearing your search or switching selector categories."
            />
          ) : (
            <div className="overflow-x-auto">
              <table className="block w-full text-left text-xs sm:table sm:min-w-2xl">
                <thead className="max-sm:sr-only border-b border-brand-border/25 bg-app-bg/40 text-xs uppercase tracking-label text-content-tertiary">
                  <tr>
                    <th scope="col" className="px-4 py-2.5">Type</th>
                    <th scope="col" className="px-4 py-2.5">Selector / Topic0</th>
                    <th scope="col" className="px-4 py-2.5">Canonical signature</th>
                  </tr>
                </thead>
                <tbody className="max-sm:block divide-y divide-brand-border/15">
                  {filteredSelectors.map((item) => (
                    <tr key={`${item.kind}:${item.signature}`} className="hover:bg-app-bg/35 max-sm:grid max-sm:grid-cols-[auto_minmax(0,1fr)] max-sm:items-center max-sm:gap-2 max-sm:p-4 max-sm:[&>td]:p-0">
                      <td className="whitespace-nowrap px-4 py-2.5">
                        <span
                          className={`inline-block border px-1.5 py-0.5 font-mono text-2xs font-semibold uppercase tracking-label ${kindBadgeClass(item.kind)}`}
                        >
                          {item.kind}
                        </span>
                      </td>
                      <td className="whitespace-nowrap px-4 py-2.5 font-mono text-content-primary max-sm:text-right">
                        <span className="inline-flex items-center gap-1.5">
                          <span title={item.hash}>
                            {item.hash.length > 14 ? shortHash(item.hash) : item.hash}
                          </span>
                          <CopyButton value={item.hash} ariaLabel={`Copy selector ${item.hash}`} />
                        </span>
                      </td>
                      <td className="col-span-2 break-all px-4 py-2.5 font-mono text-content-secondary">
                        <div>{item.signature}</div>
                        {item.doc ? (
                          <p className="mt-0.5 break-normal font-sans text-xs text-content-tertiary">
                            {item.doc}
                          </p>
                        ) : null}
                      </td>
                    </tr>
                  ))}
                </tbody>
              </table>
            </div>
          )}
        </Panel>
      </section>
    </div>
  )
}
