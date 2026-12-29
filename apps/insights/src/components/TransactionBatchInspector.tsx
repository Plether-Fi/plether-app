import { useState } from 'react'
import { Link } from 'react-router-dom'
import {
  formatDurationCompact,
  formatSharePriceWad,
  isConcreteOracleUpdateId,
  type FinalizedOrderRecord,
  type ProtocolEventRecord,
  type TransactionBatchSummary,
  type TxLpSettlementRecord,
} from '../api'
import {
  formatAssets,
  formatCompactAssets,
  formatPrice,
  formatSignedAssets,
  formatUtc,
  shortAddress,
} from '../utils/format'
import { eventBadgeClass, summarizeEventPayload } from '../utils/onchainEvents'
import { AddressAvatar } from './AddressAvatar'
import { OraclePriceLink } from './OraclePriceLink'
import { StatusPill, type StatusTone } from './StatusPill'
import { TxHashLink } from './TxHashLink'
import { Panel } from './ui'

function orderStatusTone(status: string): StatusTone {
  const lower = status.toLowerCase()
  if (lower === 'executed') return 'ready'
  if (lower === 'expired' || lower === 'cancelled') return 'degraded'
  if (lower === 'failed' || lower === 'reverted') return 'blocked'
  return 'unknown'
}

export function BatchFinalizationPanel({
  batchSummary,
  finalizedOrders,
  activeOrderId,
  onInspectOrder,
}: {
  batchSummary: TransactionBatchSummary | null | undefined
  finalizedOrders: FinalizedOrderRecord[]
  chainId?: number | null | undefined
  activeOrderId: string | null
  excludeExternalKeys?: ReadonlySet<string>
  onInspectOrder?: (orderId: string) => void
}) {
  if (finalizedOrders.length === 0) return null

  const isBatch = finalizedOrders.length > 1
  const executed =
    batchSummary?.executedOrders ??
    finalizedOrders.filter((o) => o.terminalStatus === 'Executed').length
  const nonExecuted = finalizedOrders.length - executed

  return (
    <section aria-labelledby="tx-batch-title" className="space-y-4">
      <div className="flex flex-wrap items-center justify-between gap-2">
        <div>
          <h2 id="tx-batch-title" className="text-xl font-semibold text-content-primary">
            {isBatch
              ? `Batch finalization manifest (${String(finalizedOrders.length)} orders)`
              : 'Order finalization manifest'}
          </h2>
          <p className="mt-0.5 text-xs text-content-tertiary">
            Protocol-level OrderRouter finalization trace, commit-to-finalize latency, and Pyth
            oracle settlement window
          </p>
        </div>
        <StatusPill
          tone={nonExecuted === 0 ? 'ready' : executed > 0 ? 'degraded' : 'blocked'}
          label={
            nonExecuted === 0
              ? `${String(executed)}/${String(finalizedOrders.length)} executed`
              : `${String(executed)} executed · ${String(nonExecuted)} non-filled`
          }
        />
      </div>

      {batchSummary ? (
        <div className="grid gap-3 sm:grid-cols-2 lg:grid-cols-4">
          <Panel className="p-4">
            <p className="text-xs text-content-tertiary">Orders &amp; accounts</p>
            <p className="mt-1 font-mono text-base font-semibold tabular-nums text-content-primary">
              {batchSummary.executedOrders}/{batchSummary.totalOrders} executed
            </p>
            <p className="mt-1 font-mono text-xs text-content-secondary">
              {batchSummary.uniqueAccounts}{' '}
              {batchSummary.uniqueAccounts === 1 ? 'account' : 'accounts'} ·{' '}
              {batchSummary.failedOrExpiredOrders} expired/failed
            </p>
          </Panel>

          <Panel className="p-4">
            <p className="text-xs text-content-tertiary">Commit → Finalize latency</p>
            <p className="mt-1 font-mono text-base font-semibold tabular-nums text-content-primary">
              {batchSummary.medianLatencySeconds != null
                ? `${String(batchSummary.medianLatencySeconds)}s p50`
                : '—'}
            </p>
            <p className="mt-1 font-mono text-xs text-content-secondary">
              {batchSummary.minLatencySeconds != null && batchSummary.maxLatencySeconds != null
                ? `min ${String(batchSummary.minLatencySeconds)}s · max ${String(batchSummary.maxLatencySeconds)}s`
                : 'No commit timestamp recorded'}
            </p>
          </Panel>

          <Panel className="p-4">
            <p className="text-xs text-content-tertiary">Pyth oracle settlement</p>
            <p className="mt-1 font-mono text-base font-semibold tabular-nums text-content-primary">
              {batchSummary.oraclePrice ? (
                <OraclePriceLink updateId={batchSummary.oracleUpdateId}>
                  {formatPrice(batchSummary.oraclePrice)}
                  {isConcreteOracleUpdateId(batchSummary.oracleUpdateId) ? ' →' : ''}
                </OraclePriceLink>
              ) : (
                '—'
              )}
            </p>
            <p className="mt-1 font-mono text-xs text-content-secondary">
              {batchSummary.oracleFrozen ? 'Oracle frozen' : 'Live mark'}
              {batchSummary.oracleSpreadSeconds != null
                ? ` · ${String(batchSummary.oracleSpreadSeconds)}s feed spread`
                : ''}
            </p>
          </Panel>

          <Panel className="p-4">
            <p className="text-xs text-content-tertiary">Batch VPI collected</p>
            <p className="mt-1 font-mono text-base font-semibold tabular-nums text-content-primary">
              {formatCompactAssets(batchSummary.totalVpiAssets)}
            </p>
            <p className="mt-1 font-mono text-xs text-content-secondary">
              {batchSummary.oracleMaxPublishTime
                ? `Oracle ${formatUtc(batchSummary.oracleMaxPublishTime)}`
                : 'Protocol VPI across finalized orders'}
            </p>
          </Panel>
        </div>
      ) : null}

      <Panel className="overflow-x-auto">
        <table className="w-full min-w-4xl text-left text-xs">
          <thead className="border-b border-brand-border/25 bg-app-bg/40 text-xs uppercase tracking-label text-content-tertiary">
            <tr>
              <th scope="col" className="px-4 py-3">Order</th>
              <th scope="col" className="px-4 py-3">Account</th>
              <th scope="col" className="px-4 py-3">Side</th>
              <th scope="col" className="px-4 py-3">Outcome</th>
              <th scope="col" className="px-4 py-3">Commit → Finalize</th>
              <th scope="col" className="whitespace-nowrap px-4 py-3 text-right">Exec / Oracle price</th>
              <th scope="col" className="px-4 py-3 text-right">VPI</th>
              <th scope="col" className="px-4 py-3">Notes / Action</th>
            </tr>
          </thead>
          <tbody className="divide-y divide-brand-border/15">
            {finalizedOrders.map((order) => {
              const isSelected = activeOrderId != null && activeOrderId === order.orderId
              const reasonText =
                order.failedConstraint ?? order.failureReason ?? order.terminalReason ?? null
              return (
                <tr
                  key={order.orderId}
                  className={isSelected ? 'bg-brand-peach/10' : 'hover:bg-app-bg/35'}
                >
                  <td className="px-4 py-3 font-mono font-semibold text-content-primary">
                    #{order.orderId}
                  </td>
                  <td className="whitespace-nowrap px-4 py-3 font-mono">
                    {order.account ? (
                      <Link
                        to={`/wallets/${order.account.toLowerCase()}`}
                        className="text-brand-peach hover:underline"
                      >
                        {shortAddress(order.account)}
                      </Link>
                    ) : (
                      '—'
                    )}
                  </td>
                  <td className="px-4 py-3 font-mono uppercase">
                    {order.side ? (
                      <span
                        className={
                          order.side === 'long'
                            ? 'text-chart-blue'
                            : order.side === 'short'
                              ? 'text-chart-violet'
                              : 'text-content-secondary'
                        }
                      >
                        {order.side}
                      </span>
                    ) : (
                      '—'
                    )}
                  </td>
                  <td className="px-4 py-3">
                    <StatusPill
                      tone={orderStatusTone(order.terminalStatus)}
                      label={order.terminalStatus}
                    />
                  </td>
                  <td className="px-4 py-3 font-mono tabular-nums">
                    <div>
                      {order.latencySeconds != null ? `${String(order.latencySeconds)}s` : '—'}
                      {order.latencyBlocks != null
                        ? ` · +${String(order.latencyBlocks)} blk (~${Math.round(order.latencyBlocks * 250).toLocaleString('en-US')} ms)`
                        : ''}
                    </div>
                    {order.commitTxHash ? (
                      <div className="mt-1 flex items-center gap-1.5 text-xs text-content-tertiary">
                        <span>Commit</span>
                        <TxHashLink txHash={order.commitTxHash} className="text-xs" />
                      </div>
                    ) : null}
                  </td>
                  <td className="whitespace-nowrap px-4 py-3 text-right font-mono tabular-nums">
                    <div>{order.executionPrice ? formatPrice(order.executionPrice) : '—'}</div>
                    {order.oraclePrice ? (
                      <div className="mt-0.5 text-xs text-content-tertiary">
                        Oracle{' '}
                        <OraclePriceLink
                          updateId={order.oracleUpdateId ?? batchSummary?.oracleUpdateId}
                        >
                          {formatPrice(order.oraclePrice)}
                        </OraclePriceLink>
                      </div>
                    ) : null}
                  </td>
                  <td className="whitespace-nowrap px-4 py-3 text-right font-mono tabular-nums text-content-secondary">
                    {order.vpiAssets ? formatCompactAssets(order.vpiAssets) : '—'}
                  </td>
                  <td className="px-4 py-3">
                    <div className="flex flex-wrap items-center gap-2">
                      {reasonText && order.terminalStatus !== 'Executed' ? (
                        <span className="font-mono text-xs text-brand-yellow">
                          {reasonText}
                        </span>
                      ) : null}
                      {onInspectOrder && order.terminalStatus === 'Executed' ? (
                        <button
                          type="button"
                          onClick={() => {
                            onInspectOrder(order.orderId)
                          }}
                          title={
                            isSelected
                              ? 'Currently inspecting this fill — click to jump to breakdown above'
                              : `Switch execution breakdown above to Order #${order.orderId}`
                          }
                          className={`min-h-touch cursor-pointer whitespace-nowrap border px-2 py-0.5 text-xs font-semibold transition-colors lg:min-h-control ${
                            isSelected
                              ? 'selected-control'
                              : 'border-brand-border/35 text-brand-peach hover:border-brand-peach hover:bg-brand-peach/10'
                          }`}
                        >
                          {isSelected ? 'Viewing ↑' : 'Inspect fill'}
                        </button>
                      ) : null}
                    </div>
                  </td>
                </tr>
              )
            })}
          </tbody>
        </table>
      </Panel>
    </section>
  )
}

export function TxLpSettlementPanel({ settlement }: { settlement: TxLpSettlementRecord }) {
  const flags: string[] = []
  if (settlement.seniorBacklog) flags.push('Senior backlog')
  if (settlement.juniorBacklog) flags.push('Junior backlog')
  if (settlement.entriesDeferred) flags.push('Entries deferred')

  const snap = settlement.vaultSnapshot ?? null
  const seniorSharePct =
    snap?.seniorShareBps != null ? `${(snap.seniorShareBps / 100).toFixed(1)}%` : null
  const juniorSharePct =
    snap?.seniorShareBps != null ? `${((10000 - snap.seniorShareBps) / 100).toFixed(1)}%` : null

  return (
    <section aria-labelledby="tx-lp-settlement-title" className="space-y-4">
      <div className="flex flex-wrap items-center justify-between gap-2">
        <div>
          <h2 id="tx-lp-settlement-title" className="text-xl font-semibold text-content-primary">
            LP Epoch Settlement (#{settlement.epoch.toLocaleString('en-US')})
          </h2>
          <p className="mt-0.5 text-xs text-content-tertiary">
            HousePool epoch clearing flows, settlement latency, backlog status, and post-epoch
            tranche NAV
          </p>
        </div>
        <Link
          to={`/liquidity/epochs/${String(settlement.epoch)}`}
          className="font-mono text-xs font-semibold text-brand-peach hover:underline"
        >
          Open Epoch #{settlement.epoch.toLocaleString('en-US')} →
        </Link>
      </div>

      <Panel className="overflow-hidden">
        <div className="grid gap-4 p-5 sm:grid-cols-2 lg:grid-cols-4">
          <div>
            <p className="text-xs text-content-tertiary">Epoch &amp; status</p>
            <p className="mt-1 font-mono text-base font-bold text-content-primary">
              #{settlement.epoch.toLocaleString('en-US')}
            </p>
            <div className="mt-1.5 flex flex-wrap items-center gap-2">
              <StatusPill
                tone={settlement.status === 'confirmed_success' ? 'ready' : 'degraded'}
                label={settlement.status}
              />
              {settlement.confirmationDepth != null ? (
                <span className="font-mono text-xs text-content-tertiary">
                  {String(settlement.confirmationDepth)} conf
                </span>
              ) : null}
            </div>
          </div>

          <div>
            <p className="text-xs text-content-tertiary">Senior flows (dep / red)</p>
            <p className="mt-1 font-mono text-sm font-semibold tabular-nums text-content-primary">
              {formatCompactAssets(settlement.seniorDepositAssets)} /{' '}
              {formatCompactAssets(settlement.seniorRedeemAssets)}
            </p>
            {settlement.netSeniorFlowAssets != null ? (
              <p className="mt-1 font-mono text-xs text-content-secondary">
                Net {formatSignedAssets(settlement.netSeniorFlowAssets)}
              </p>
            ) : null}
          </div>

          <div>
            <p className="text-xs text-content-tertiary">Junior flows (dep / red)</p>
            <p className="mt-1 font-mono text-sm font-semibold tabular-nums text-content-primary">
              {formatCompactAssets(settlement.juniorDepositAssets)} /{' '}
              {formatCompactAssets(settlement.juniorRedeemAssets)}
            </p>
            {settlement.netJuniorFlowAssets != null ? (
              <p className="mt-1 font-mono text-xs text-content-secondary">
                Net {formatSignedAssets(settlement.netJuniorFlowAssets)}
              </p>
            ) : null}
          </div>

          <div>
            <p className="text-xs text-content-tertiary">Net capital &amp; flags</p>
            <p
              className={`mt-1 font-mono text-sm font-bold tabular-nums ${
                settlement.netTotalFlowAssets?.startsWith('-')
                  ? 'text-brand-orange'
                  : settlement.netTotalFlowAssets && settlement.netTotalFlowAssets !== '0'
                    ? 'text-positive'
                    : 'text-content-primary'
              }`}
            >
              {settlement.netTotalFlowAssets != null
                ? formatSignedAssets(settlement.netTotalFlowAssets)
                : flags.length > 0
                  ? flags.join(' · ')
                  : 'Clean settlement'}
            </p>
            <p className="mt-1 font-mono text-xs text-content-secondary">
              {flags.length > 0 ? flags.join(' · ') : 'Clean settlement'}
              {settlement.totalGrossFlowAssets != null
                ? ` · ${formatCompactAssets(settlement.totalGrossFlowAssets)} gross`
                : ''}
            </p>
          </div>
        </div>

        {settlement.createdAt ||
        settlement.confirmedAt ||
        settlement.settlementLatencySeconds != null ||
        settlement.signerAddress ? (
          <div className="grid gap-4 border-t border-brand-border/20 bg-app-bg/35 px-5 py-3 text-xs sm:grid-cols-2 lg:grid-cols-4">
            <div>
              <span className="text-content-tertiary">Settlement Keeper</span>
              <div className="mt-1 font-mono">
                {settlement.signerAddress ? (
                  <Link
                    to={`/keepers/${settlement.signerAddress.toLowerCase()}`}
                    className="inline-flex items-center gap-1.5 text-brand-peach hover:underline"
                  >
                    <AddressAvatar address={settlement.signerAddress} size="compact" />
                    {shortAddress(settlement.signerAddress)}
                  </Link>
                ) : (
                  '—'
                )}
              </div>
            </div>
            <div>
              <span className="text-content-tertiary">Prepared At</span>
              <div className="mt-1 font-mono text-content-primary">
                {settlement.createdAt ? formatUtc(settlement.createdAt) : '—'}
              </div>
            </div>
            <div>
              <span className="text-content-tertiary">Confirmed At</span>
              <div className="mt-1 font-mono text-content-primary">
                {settlement.confirmedAt ? formatUtc(settlement.confirmedAt) : '—'}
              </div>
            </div>
            <div>
              <span className="text-content-tertiary">Prepare → Confirm Latency</span>
              <div className="mt-1 font-mono font-semibold text-content-primary">
                {settlement.settlementLatencySeconds != null
                  ? formatDurationCompact(settlement.settlementLatencySeconds)
                  : '—'}
              </div>
            </div>
          </div>
        ) : null}
      </Panel>

      {snap ? (
        <Panel className="p-5 space-y-3">
          <div className="flex flex-wrap items-center justify-between gap-2">
            <div>
              <h3 className="text-sm font-semibold text-content-primary">
                HousePool Tranche State at Settlement
              </h3>
              <p className="text-xs text-content-tertiary">
                Vault snapshot at block #{Number(snap.blockNumber).toLocaleString('en-US')} (
                {formatUtc(snap.observedAt)})
              </p>
            </div>
            <StatusPill
              tone={snap.markFresh ? 'ready' : 'degraded'}
              label={snap.markFresh ? 'Fresh oracle mark' : 'Stale mark'}
            />
          </div>
          <div className="grid gap-3 sm:grid-cols-2 lg:grid-cols-4">
            <div className="border border-brand-border/25 bg-app-bg/60 p-4">
              <p className="text-xs uppercase tracking-label text-content-tertiary">
                Total Pool TVL
              </p>
              <p className="mt-1 font-mono text-base font-bold tabular-nums text-content-primary">
                {formatAssets(snap.totalPoolAssets)}
              </p>
              <p className="mt-0.5 font-mono text-xs text-content-tertiary">
                {seniorSharePct && juniorSharePct
                  ? `${seniorSharePct} Sr / ${juniorSharePct} Jr`
                  : 'Combined Senior + Junior'}
              </p>
            </div>
            <div className="border border-brand-border/25 bg-app-bg/60 p-4">
              <p className="text-xs uppercase tracking-label text-content-tertiary">
                Senior Tranche TVL
              </p>
              <p className="mt-1 font-mono text-base font-bold tabular-nums text-chart-gold">
                {formatAssets(snap.seniorTotalAssets)}
              </p>
              <p className="mt-0.5 font-mono text-xs text-content-tertiary">
                Share price {formatSharePriceWad(snap.seniorSharePriceWad)}
              </p>
            </div>
            <div className="border border-brand-border/25 bg-app-bg/60 p-4">
              <p className="text-xs uppercase tracking-label text-content-tertiary">
                Junior Tranche TVL
              </p>
              <p className="mt-1 font-mono text-base font-bold tabular-nums text-chart-accent">
                {formatAssets(snap.juniorTotalAssets)}
              </p>
              <p className="mt-0.5 font-mono text-xs text-content-tertiary">
                Share price {formatSharePriceWad(snap.juniorSharePriceWad)}
              </p>
            </div>
            <div className="border border-brand-border/25 bg-app-bg/60 p-4">
              <p className="text-xs uppercase tracking-label text-content-tertiary">
                Tranche Share Prices
              </p>
              <p className="mt-1 font-mono text-xs font-semibold tabular-nums text-content-primary">
                Sr: {formatSharePriceWad(snap.seniorSharePriceWad)}
              </p>
              <p className="mt-1 font-mono text-xs font-semibold tabular-nums text-content-primary">
                Jr: {formatSharePriceWad(snap.juniorSharePriceWad)}
              </p>
            </div>
          </div>
        </Panel>
      ) : null}
    </section>
  )
}

export function ProtocolEventTracePanel({
  protocolEvents,
}: {
  protocolEvents: ProtocolEventRecord[]
  chainId?: number | null | undefined
  excludeExternalKeys?: ReadonlySet<string>
}) {
  const [expandedLog, setExpandedLog] = useState<number | null>(null)
  if (protocolEvents.length === 0) return null

  return (
    <section aria-labelledby="tx-protocol-events-title" className="space-y-3">
      <div>
        <h2 id="tx-protocol-events-title" className="text-xl font-semibold text-content-primary">
          On-chain protocol event trace ({protocolEvents.length})
        </h2>
        <p className="mt-0.5 text-xs text-content-tertiary">
          Ordered contract logs emitted inside this transaction by log index
        </p>
      </div>
      <Panel className="overflow-x-auto">
        <table className="w-full min-w-3xl text-left text-xs">
          <thead className="border-b border-brand-border/25 bg-app-bg/40 text-xs uppercase tracking-label text-content-tertiary">
            <tr>
              <th scope="col" className="whitespace-nowrap px-4 py-3">Log #</th>
              <th scope="col" className="px-4 py-3">Event</th>
              <th scope="col" className="px-4 py-3">Contract</th>
              <th scope="col" className="px-4 py-3">Account</th>
              <th scope="col" className="px-4 py-3">Order</th>
              <th scope="col" className="px-4 py-3">Decoded data</th>
            </tr>
          </thead>
          <tbody className="divide-y divide-brand-border/15">
            {protocolEvents.map((ev) => {
              const isExpanded = expandedLog === ev.logIndex
              return (
                <tr key={ev.logIndex} className="align-top hover:bg-app-bg/35">
                  <td className="px-4 py-3 font-mono text-content-tertiary">#{ev.logIndex}</td>
                  <td className="whitespace-nowrap px-4 py-3">
                    <span
                      className={`inline-block border px-2 py-0.5 font-mono text-xs font-semibold ${eventBadgeClass(ev.eventName)}`}
                    >
                      {ev.eventName}
                    </span>
                  </td>
                  <td className="whitespace-nowrap px-4 py-3 font-mono text-content-secondary">
                    <Link
                      to={`/protocol/contracts/${ev.contractAddress.toLowerCase()}`}
                      title={ev.contractAddress}
                      className="text-brand-peach hover:underline"
                    >
                      {shortAddress(ev.contractAddress)}
                    </Link>
                  </td>
                  <td className="whitespace-nowrap px-4 py-3 font-mono">
                    {ev.account ? (
                      <Link
                        to={`/wallets/${ev.account.toLowerCase()}`}
                        className="text-brand-peach hover:underline"
                      >
                        {shortAddress(ev.account)}
                      </Link>
                    ) : (
                      '—'
                    )}
                  </td>
                  <td className="px-4 py-3 font-mono text-content-secondary">
                    {ev.orderId ? `#${ev.orderId}` : '—'}
                  </td>
                  <td className="px-4 py-3 font-mono text-xs text-content-secondary">
                    <div className="flex items-start justify-between gap-2">
                      <span className="break-all">{summarizeEventPayload(ev.data)}</span>
                      <button
                        type="button"
                        aria-expanded={isExpanded}
                        data-insights-expand="event_json"
                        onClick={() => {
                          setExpandedLog((prev) => (prev === ev.logIndex ? null : ev.logIndex))
                        }}
                        className="min-h-touch min-w-touch shrink-0 text-xs font-semibold text-brand-peach hover:underline lg:min-h-control lg:min-w-control"
                      >
                        {isExpanded ? 'Hide JSON' : 'JSON'}
                      </button>
                    </div>
                    {isExpanded ? (
                      <pre className="mt-2 max-h-48 overflow-auto border border-brand-border/20 bg-app-bg p-2.5 text-xs text-content-primary">
                        {JSON.stringify(ev.data, null, 2)}
                      </pre>
                    ) : null}
                  </td>
                </tr>
              )
            })}
          </tbody>
        </table>
      </Panel>
    </section>
  )
}
