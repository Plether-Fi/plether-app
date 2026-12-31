import { useMessages } from '../../i18n/contracts'
import { useMemo, useState } from 'react'
import type { Abi } from 'viem'
import type { InspectedContractAbi } from '../../contracts/abiUtils'
import type { ContractNatSpecDocs } from '../../contracts/registry'
import { shortHash } from '../../i18n/analytics'
import { CopyButton } from '../ActionButtons'
import { EmptyState, Panel } from '../ui'
import { SlidingGroup } from '../SlidingGroup'

const kindLabels = {
  read: 'contracts.read',
  write: 'contracts.write',
  event: 'analytics.event',
  error: 'contracts.error',
} as const

type SelectorFilter = 'all' | keyof typeof kindLabels

interface SelectorEntry {
  kind: keyof typeof kindLabels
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
  const i18n = useMessages()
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
            {i18n.t('contracts.contractAbiItems', { count: abi.length })}
          </p>
          {abiSha256 ? (
            <div className="flex items-center gap-1.5 font-mono text-xs text-content-tertiary">
              <span>{i18n.t('contracts.abiSha256')}</span>
              <span title={abiSha256}>{shortHash(abiSha256, i18n)}</span>
              <CopyButton value={abiSha256} ariaLabel={i18n.t('contracts.copyAbiSha256')} />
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
            {copiedAbi ? i18n.t('contracts.copiedJsonAbi') : i18n.t('contracts.copyJsonAbi')}
          </button>
          <button
            type="button"
            onClick={handleDownloadAbi}
            className="min-h-touch lg:min-h-control border border-brand-border/35 bg-app-bg px-3 py-1.5 font-mono text-xs font-semibold text-content-primary transition-colors hover:border-brand-peach hover:text-brand-peach"
          >
            {i18n.t('contracts.downloadAbiJson')}
          </button>
          <button
            type="button"
            onClick={() => {
              setShowJson((prev) => !prev)
            }}
            className="min-h-touch lg:min-h-control border border-brand-border/35 bg-app-bg px-3 py-1.5 font-mono text-xs font-semibold text-content-secondary transition-colors hover:border-brand-peach hover:text-content-primary"
          >
            {showJson ? i18n.t('analytics.hideJson') : i18n.t('contracts.inspectRawJson')}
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
              {i18n.t('contracts.selectorsTopicsCustomErrors')}
            </h2>
            <p className="mt-0.5 text-xs text-content-tertiary">
              {i18n.t('contracts.searchByFunctionNameCustomError')}
            </p>
          </div>
          <p className="font-mono text-xs text-content-tertiary">
            {i18n.t('analytics.showingOf', {
              count: i18n.fmt.number(filteredSelectors.length),
              count2: i18n.fmt.number(allSelectors.length),
            })}
          </p>
        </div>

        <div className="flex flex-col gap-3 sm:flex-row sm:items-center sm:justify-between">
          <SlidingGroup
            className="flex flex-wrap gap-1.5"
            role="tablist"
            aria-label={i18n.t('contracts.selectorCategories')}
          >
            {(
              [
                { id: 'all', label: i18n.t('analytics.all'), count: allSelectors.length },
                { id: 'read', label: i18n.t('contracts.read'), count: inspected.readFunctions.length },
                { id: 'write', label: i18n.t('contracts.write'), count: inspected.writeFunctions.length },
                { id: 'event', label: i18n.t('analytics.events'), count: inspected.events.length },
                { id: 'error', label: i18n.t('contracts.errors'), count: inspected.errors.length },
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
                  <span className="ml-1 font-mono">{i18n.fmt.number(tab.count)}</span>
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
            placeholder={i18n.t('contracts.searchNameSignatureOr0x')}
            aria-label={i18n.t('contracts.filterSelectorsAndSignatures')}
            className="min-h-touch lg:min-h-control w-full border border-brand-border/35 bg-surface-panel px-3 py-1.5 font-mono text-xs text-content-primary placeholder:text-content-tertiary focus:border-brand-peach focus:outline-none sm:w-72"
          />
        </div>

        <Panel>
          {filteredSelectors.length === 0 ? (
            <EmptyState
              title={i18n.t('contracts.noMatchingAbiItems')}
              message={i18n.t('contracts.tryClearingYourSearchOrSwitching')}
            />
          ) : (
            <div className="overflow-x-auto">
              <table className="block w-full text-left text-xs sm:table sm:min-w-2xl">
                <thead className="max-sm:sr-only border-b border-brand-border/25 bg-app-bg/40 text-xs uppercase tracking-label text-content-tertiary">
                  <tr>
                    <th scope="col" className="px-4 py-2.5">
                      {i18n.t('analytics.type')}
                    </th>
                    <th scope="col" className="px-4 py-2.5">
                      {i18n.t('contracts.selectorTopic0')}
                    </th>
                    <th scope="col" className="px-4 py-2.5">
                      {i18n.t('contracts.canonicalSignature')}
                    </th>
                  </tr>
                </thead>
                <tbody className="max-sm:block divide-y divide-brand-border/15">
                  {filteredSelectors.map((item) => (
                    <tr
                      key={`${item.kind}:${item.signature}`}
                      className="hover:bg-app-bg/35 max-sm:grid max-sm:grid-cols-[auto_minmax(0,1fr)] max-sm:items-center max-sm:gap-2 max-sm:p-4 max-sm:[&>td]:p-0"
                    >
                      <td className="whitespace-nowrap px-4 py-2.5">
                        <span
                          className={`inline-block border px-1.5 py-0.5 font-mono text-2xs font-semibold uppercase tracking-label ${kindBadgeClass(item.kind)}`}
                        >
                          {i18n.t(kindLabels[item.kind])}
                        </span>
                      </td>
                      <td className="whitespace-nowrap px-4 py-2.5 font-mono text-content-primary max-sm:text-right">
                        <span className="inline-flex items-center gap-1.5">
                          <span title={item.hash}>
                            {item.hash.length > 14 ? shortHash(item.hash, i18n) : item.hash}
                          </span>
                          <CopyButton
                            value={item.hash}
                            ariaLabel={i18n.t('contracts.copySelector', { hash: item.hash })}
                          />
                        </span>
                      </td>
                      <td className="col-span-2 break-all px-4 py-2.5 font-mono text-content-secondary">
                        <div dir="ltr">{item.signature}</div>
                        {item.doc ? (
                          <p lang="en" dir="ltr" className="mt-0.5 break-normal font-sans text-xs text-content-tertiary">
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
