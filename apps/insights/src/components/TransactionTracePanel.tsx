import { useMessages } from '../i18n/transaction'
import { useMemo, useState } from 'react'
import { Link } from 'react-router-dom'
import { trackInteraction } from '../analytics/client'
import { useProtocolManifest, useTransactionTrace } from '../api'
import { useContractAbiBundle } from '../contracts/registry'
import { shortAddress } from '../utils/format'
import {
  decodeTraceTree,
  type DecodedTraceCallFrame,
  type TraceKnownAddress,
} from '../utils/traceDecode'
import { RevertReasonSummary } from './RevertReasonSummary'
import { StatusPill } from './StatusPill'
import { Panel } from './ui'

function callTypeBadgeClass(callType: string): string {
  switch (callType.toUpperCase()) {
    case 'STATICCALL':
      return 'border-brand-border/40 bg-surface-panel text-content-secondary'
    case 'DELEGATECALL':
      return 'border-brand-yellow/40 bg-brand-yellow/10 text-brand-yellow'
    case 'CREATE':
    case 'CREATE2':
      return 'border-positive/40 bg-positive/10 text-positive'
    default:
      return 'border-brand-peach/35 bg-brand-peach/10 text-brand-peach'
  }
}

function collectDefaultExpanded(node: DecodedTraceCallFrame, set: Set<string>) {
  if (node.depth === 0 || node.hasErrorInSubtree) {
    set.add(node.id)
    for (const child of node.calls) {
      collectDefaultExpanded(child, set)
    }
  }
}

function collectAllIds(node: DecodedTraceCallFrame, set: Set<string>) {
  set.add(node.id)
  for (const child of node.calls) {
    collectAllIds(child, set)
  }
}

function TraceFrameRow({
  node,
  expandedTreeIds,
  expandedDetailIds,
  onToggleTree,
  onToggleDetail,
}: {
  node: DecodedTraceCallFrame
  expandedTreeIds: ReadonlySet<string>
  expandedDetailIds: ReadonlySet<string>
  onToggleTree: (id: string) => void
  onToggleDetail: (id: string) => void
}) {
  const i18n = useMessages()
  const hasChildren = node.calls.length > 0
  const isTreeOpen = expandedTreeIds.has(node.id)
  const isDetailOpen = expandedDetailIds.has(node.id) || node.isDeepestError
  const hasInspectableData =
    node.decodedInputs.length > 0 ||
    node.decodedRevertArgs.length > 0 ||
    Boolean(node.revertMessage ?? node.contractError ?? node.input ?? node.output)

  const methodLabel = node.functionName
    ? `${node.functionName}(${node.decodedInputs.map((a) => `${a.name}: ${a.value}`).join(', ')})`
    : node.functionSelector
      ? `${node.functionSelector}(…)`
      : 'fallback()'

  return (
    <div>
      <div
        className={`group flex flex-wrap items-start justify-between gap-x-2 gap-y-1 border-b border-brand-border/15 py-2 pe-3 transition-colors ${
          node.isDeepestError
            ? 'bg-brand-orange/[0.08] border-l-2 border-l-brand-orange'
            : node.isError
              ? 'bg-brand-orange/[0.04] border-l-2 border-l-brand-orange/50'
              : 'hover:bg-brand-peach/[0.03]'
        }`}
        style={{
          paddingInlineStart: `calc(var(--space-8) + ${String(Math.min(node.depth, 6))} * min(1.5vw, var(--space-16)))`,
        }}
      >
        <div className="flex min-w-0 basis-full items-start gap-2 sm:flex-1">
          {hasChildren ? (
            <button
              type="button"
              aria-expanded={isTreeOpen}
              data-insights-expand="trace_calls"
              onClick={() => {
                onToggleTree(node.id)
              }}
              aria-label={
                isTreeOpen ? i18n.t('transaction.collapseChildCalls') : i18n.t('transaction.expandChildCalls')
              }
              className="flex min-h-touch min-w-touch shrink-0 cursor-pointer lg:min-h-control lg:min-w-control items-center justify-center border border-brand-border/35 bg-app-bg font-mono text-2xs text-content-secondary hover:border-brand-peach/60 hover:text-content-primary"
            >
              {isTreeOpen ? '−' : '+'}
            </button>
          ) : (
            <span className="inline-flex shrink-0 justify-center sm:min-w-touch lg:min-w-control text-center font-mono text-2xs text-content-tertiary">
              ·
            </span>
          )}

          <div className="min-w-0 flex-1 space-y-1 wrap-anywhere">
            <div className="flex flex-wrap items-center gap-1.5 font-mono text-xs">
              <span
                className={`border px-1.5 py-0.5 text-2xs font-semibold uppercase ${callTypeBadgeClass(node.type)}`}
              >
                {node.type}
              </span>

              {node.toContractKey ? (
                <Link
                  to={`/protocol/contracts/${node.toContractKey}`}
                  className="font-semibold text-brand-peach hover:underline"
                  title={node.to ?? undefined}
                >
                  {node.toLabel}
                </Link>
              ) : (
                <span className="font-semibold text-content-primary" title={node.to ?? undefined}>
                  {node.toLabel}
                </span>
              )}

              <span className="text-content-tertiary">.</span>

              {hasInspectableData ? (
                <button
                  type="button"
                  aria-expanded={isDetailOpen}
                  data-insights-expand="trace_detail"
                  onClick={() => {
                    onToggleDetail(node.id)
                  }}
                  className="min-h-touch min-w-touch max-w-full cursor-pointer text-left wrap-anywhere lg:min-h-control lg:min-w-control text-content-primary hover:text-brand-peach"
                  title={methodLabel}
                >
                  {node.functionName ? (
                    <>
                      <span className="text-content-primary">{node.functionName}</span>
                      <span className="text-content-tertiary">
                        (
                        {node.decodedInputs.length > 0
                          ? i18n.t('transaction.args', { count: node.decodedInputs.length })
                          : ''}
                        )
                      </span>
                    </>
                  ) : (
                    <span className="text-content-secondary">
                      {node.functionSelector ?? i18n.t('transaction.fallback2')}
                    </span>
                  )}
                </button>
              ) : (
                <span className="text-content-secondary">
                  {node.functionSelector ?? i18n.t('transaction.fallback2')}
                </span>
              )}

              {node.isError ? (
                <span className="border border-brand-orange/45 bg-brand-orange/15 px-1.5 py-0.5 text-2xs font-semibold uppercase text-brand-orange">
                  {i18n.t('transaction.revert')}
                </span>
              ) : null}
            </div>
          </div>
        </div>

        <div className="ms-auto shrink-0 text-right font-mono text-xs tabular-nums text-content-tertiary">
          {node.gasUsed != null
            ? i18n.t('transaction.gasusedGas', { gasUsed: i18n.fmt.number(node.gasUsed) })
            : '—'}
        </div>
        {isDetailOpen ? (
          <div className="min-w-0 w-full space-y-2 wrap-anywhere text-xs sm:border-s sm:border-brand-border/30 sm:ps-3">
            {node.isDeepestError && (node.revertMessage || node.contractError || node.revertSelector) ? (
              <div className="space-y-2 border border-brand-orange/35 bg-brand-orange/[0.06] p-3">
                <p className="font-mono text-2xs font-semibold uppercase tracking-kicker text-brand-orange">
                  {i18n.t('transaction.revertRootCause')}
                </p>
                <RevertReasonSummary
                  contractError={node.contractError}
                  revertMessage={node.revertMessage}
                  revertSelector={node.revertSelector}
                />
                {node.decodedRevertArgs.length > 0 ? (
                  <div className="border-t border-brand-orange/20 pt-2">
                    <p className="mb-1 font-mono text-2xs uppercase tracking-label text-content-tertiary">
                      {i18n.t('transaction.decodedRevertArguments')}
                    </p>
                    <dl className="grid gap-1 font-mono text-xs">
                      {node.decodedRevertArgs.map((arg, idx) => (
                        <div key={`${arg.name}-${String(idx)}`} className="flex flex-wrap gap-x-2">
                          <dt className="text-content-tertiary">
                            {arg.name} <span className="text-2xs">({arg.type})</span>:
                          </dt>
                          <dd className="text-content-primary break-all">{arg.value}</dd>
                        </div>
                      ))}
                    </dl>
                  </div>
                ) : null}
              </div>
            ) : null}

            {node.decodedInputs.length > 0 ? (
              <div>
                <p className="mb-1 font-mono text-2xs uppercase tracking-label text-content-tertiary">
                  {i18n.t('transaction.callInputs')}
                </p>
                <dl className="grid gap-1 font-mono text-xs">
                  {node.decodedInputs.map((arg, idx) => (
                    <div key={`${arg.name}-${String(idx)}`} className="flex flex-wrap gap-x-2">
                      <dt className="text-content-tertiary">
                        {arg.name} <span className="text-2xs">({arg.type})</span>:
                      </dt>
                      <dd className="text-content-secondary break-all">{arg.value}</dd>
                    </div>
                  ))}
                </dl>
              </div>
            ) : null}

            {node.decodedInputs.length === 0 && node.input && node.input !== '0x' ? (
              <div>
                <p className="mb-1 font-mono text-2xs uppercase tracking-label text-content-tertiary">
                  {i18n.t('transaction.rawCalldata')}
                </p>
                <code
                  dir="ltr"
                  className="block break-all border border-brand-border/25 bg-surface-panel/60 px-2 py-1 font-mono text-2xs text-content-secondary"
                >
                  {node.input.length > 260 ? `${node.input.slice(0, 260)}…` : node.input}
                </code>
              </div>
            ) : null}

            {node.to ? (
              <p className="font-mono text-2xs text-content-tertiary">
                {i18n.rich('transaction.target', {
                  value: (
                    <bdi dir="ltr" className="text-content-secondary">
                      {node.to}
                    </bdi>
                  ),
                  state: node.from ? (
                    <>
                      {i18n.t('transaction.caller')}
                      <span className="text-content-secondary">{shortAddress(node.from)}</span>
                    </>
                  ) : null,
                })}
              </p>
            ) : null}
          </div>
        ) : null}
      </div>

      {hasChildren && isTreeOpen
        ? node.calls.map((child) => (
            <TraceFrameRow
              key={child.id}
              node={child}
              expandedTreeIds={expandedTreeIds}
              expandedDetailIds={expandedDetailIds}
              onToggleTree={onToggleTree}
              onToggleDetail={onToggleDetail}
            />
          ))
        : null}
    </div>
  )
}

export function TransactionTracePanel({
  txHash,
  tradingAccountAddress,
  autoLoad = false,
}: {
  txHash: string
  tradingAccountAddress?: string | null
  autoLoad?: boolean
}) {
  const i18n = useMessages()
  const [requested, setRequested] = useState(autoLoad)
  const traceQuery = useTransactionTrace(txHash, requested || autoLoad)
  const abiQuery = useContractAbiBundle()
  const manifestQuery = useProtocolManifest()
  const [customExpandedTreeIds, setCustomExpandedTreeIds] = useState<Set<string> | null>(null)
  const [expandedDetailIds, setExpandedDetailIds] = useState<Set<string>>(() => new Set())

  const knownAddresses = useMemo(() => {
    const map = new Map<string, TraceKnownAddress>()
    for (const c of manifestQuery.data?.contracts ?? []) {
      map.set(c.address.toLowerCase(), { label: c.name, contractKey: c.key })
    }
    return map
  }, [manifestQuery.data])

  const decoded = useMemo(() => {
    if (!traceQuery.data?.available || !traceQuery.data.root) return null
    return decodeTraceTree(traceQuery.data.root, {
      abiBundle: abiQuery.data ?? null,
      knownAddresses,
      tradingAccountAddress,
    })
  }, [traceQuery.data, abiQuery.data, knownAddresses, tradingAccountAddress])

  const defaultExpandedIds = useMemo(() => {
    const set = new Set<string>()
    if (decoded) {
      collectDefaultExpanded(decoded.root, set)
    }
    return set
  }, [decoded])

  const expandedTreeIds = customExpandedTreeIds ?? defaultExpandedIds

  const handleToggleTree = (id: string) => {
    setCustomExpandedTreeIds((prev) => {
      const next = new Set(prev ?? defaultExpandedIds)
      if (next.has(id)) next.delete(id)
      else next.add(id)
      return next
    })
  }

  const handleToggleDetail = (id: string) => {
    setExpandedDetailIds((prev) => {
      const next = new Set(prev)
      if (next.has(id)) next.delete(id)
      else next.add(id)
      return next
    })
  }

  const handleExpandAll = () => {
    if (!decoded) return
    trackInteraction('expand', 'trace_calls')
    const all = new Set<string>()
    collectAllIds(decoded.root, all)
    setCustomExpandedTreeIds(all)
  }

  const handleFocusRevert = () => {
    setCustomExpandedTreeIds(null)
  }

  return (
    <Panel className="space-y-4 p-4 sm:p-6">
      <div className="flex flex-wrap items-start justify-between gap-3">
        <div>
          <h2 className="text-sm font-semibold uppercase tracking-kicker text-content-secondary">
            {i18n.t('transaction.executionCallTrace')}
          </h2>
          <p className="mt-0.5 text-xs text-content-tertiary">
            {i18n.rich('transaction.archiveCallTreeDecodedAgainstPinned', {
              code: <code className="font-mono text-xs">{'debug_traceTransaction'}</code>,
            })}
          </p>
        </div>

        <div className="flex flex-wrap items-center gap-2">
          {decoded ? (
            <>
              <StatusPill
                tone={decoded.root.hasErrorInSubtree ? 'blocked' : 'live'}
                label={
                  decoded.root.hasErrorInSubtree
                    ? i18n.t('transaction.framesRevertFound', {
                        frameCount: i18n.fmt.number(traceQuery.data?.frameCount ?? 0),
                      })
                    : i18n.t('transaction.frames', { frameCount: i18n.fmt.number(traceQuery.data?.frameCount ?? 0) })
                }
              />
              {decoded.root.hasErrorInSubtree ? (
                <button
                  type="button"
                  onClick={handleFocusRevert}
                  className="min-h-touch cursor-pointer lg:min-h-control border border-brand-border/35 bg-app-bg px-2.5 py-1 font-mono text-xs text-content-secondary hover:border-brand-peach/60 hover:text-content-primary"
                >
                  {i18n.t('transaction.revertPath')}
                </button>
              ) : null}
              <button
                type="button"
                onClick={handleExpandAll}
                className="min-h-touch cursor-pointer lg:min-h-control border border-brand-border/35 bg-app-bg px-2.5 py-1 font-mono text-xs text-content-secondary hover:border-brand-peach/60 hover:text-content-primary"
              >
                {i18n.t('analytics.expandAll')}
              </button>
            </>
          ) : !requested && !autoLoad ? (
            <button
              type="button"
              onClick={() => {
                trackInteraction('expand', 'execution_trace')
                setRequested(true)
              }}
              className="min-h-touch cursor-pointer lg:min-h-control border border-brand-peach/45 bg-brand-peach/10 px-3 py-1.5 font-mono text-xs font-semibold text-brand-peach hover:bg-brand-peach/20"
            >
              {i18n.t('transaction.loadExecutionTrace')}
            </button>
          ) : null}
        </div>
      </div>

      {!requested && !autoLoad ? (
        <p className="font-mono text-xs text-content-tertiary">
          {i18n.t('transaction.replaysThisTransactionOnTheArchive')}
        </p>
      ) : traceQuery.isLoading ? (
        <p className="font-mono text-xs text-content-secondary">
          {i18n.t('transaction.replayingTransactionTraceFromArchiveRpc')}
        </p>
      ) : traceQuery.isError ? (
        <p className="font-mono text-xs text-content-tertiary">
          {i18n.t('transaction.couldNotFetchExecutionTraceRight')}
        </p>
      ) : traceQuery.data && !traceQuery.data.available ? (
        <p className="font-mono text-xs text-content-tertiary">
          {traceQuery.data.reason ?? i18n.t('transaction.executionTraceIsUnavailableForThis')}
        </p>
      ) : decoded ? (
        <div className="space-y-3">
          {decoded.revertPath.length > 0 ? (
            <div className="flex flex-wrap items-center gap-1.5 border border-brand-orange/30 bg-brand-orange/[0.05] px-3 py-2 font-mono text-xs">
              <span className="font-semibold uppercase tracking-label text-brand-orange">
                {i18n.t('transaction.failingPath')}
              </span>
              {decoded.revertPath.map((step, idx) => (
                <span key={step.id} className="inline-flex items-center gap-1.5">
                  {idx > 0 ? <span className="text-content-tertiary">→</span> : null}
                  <span className={step.isDeepestError ? 'font-semibold text-brand-orange' : 'text-content-primary'}>
                    {step.toLabel}
                    {step.functionName ? `.${step.functionName}` : ''}
                  </span>
                </span>
              ))}
            </div>
          ) : null}

          <div className="overflow-x-auto border border-brand-border/25 bg-app-bg/60">
            <TraceFrameRow
              node={decoded.root}
              expandedTreeIds={expandedTreeIds}
              expandedDetailIds={expandedDetailIds}
              onToggleTree={handleToggleTree}
              onToggleDetail={handleToggleDetail}
            />
          </div>

          {traceQuery.data?.truncated ? (
            <p className="font-mono text-xs text-content-tertiary">
              {i18n.t('transaction.traceOutputWasTruncatedAtThe')}
            </p>
          ) : null}
        </div>
      ) : null}
    </Panel>
  )
}
