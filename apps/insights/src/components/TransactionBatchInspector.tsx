import { useMessages } from '../i18n/transaction'
import { useState } from 'react'
import { Link } from 'react-router-dom'
import {
  isConcreteOracleUpdateId,
  type FinalizedOrderRecord,
  type ProtocolEventRecord,
  type TransactionBatchSummary,
  type TxLpSettlementRecord,
} from '../api'
import { shortAddress } from '../utils/format'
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
  const i18n = useMessages()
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
              ? i18n.t('transaction.batchFinalizationManifestOrders', { count: finalizedOrders.length })
              : i18n.t('transaction.orderFinalizationManifest')}
          </h2>
          <p className="mt-0.5 text-xs text-content-tertiary">
            {i18n.t('transaction.protocolLevelOrderrouterFinalizationTraceCommit')}
          </p>
        </div>
        <StatusPill
          tone={nonExecuted === 0 ? 'ready' : executed > 0 ? 'degraded' : 'blocked'}
          label={
            nonExecuted === 0
              ? i18n.t('transaction.executed', {
                  executed: i18n.fmt.number(executed),
                  count: i18n.fmt.number(finalizedOrders.length),
                })
              : i18n.t('transaction.executedNonFilled', {
                  executed: i18n.fmt.number(executed),
                  nonExecuted: i18n.fmt.number(nonExecuted),
                })
          }
        />
      </div>

      {batchSummary ? (
        <div className="grid gap-3 sm:grid-cols-2 lg:grid-cols-4">
          <Panel className="p-4">
            <p className="text-xs text-content-tertiary">{i18n.t('transaction.ordersAccounts')}</p>
            <p className="mt-1 font-mono text-base font-semibold tabular-nums text-content-primary">
              {i18n.t('transaction.executedordersTotalordersExecuted', {
                executedOrders: batchSummary.executedOrders,
                totalOrders: batchSummary.totalOrders,
              })}
            </p>
            <p className="mt-1 font-mono text-xs text-content-secondary">
              {i18n.t('transaction.affectedAccounts', {
                uniqueAccounts: batchSummary.uniqueAccounts,
                failedOrExpiredOrders: batchSummary.failedOrExpiredOrders,
              })}
            </p>
          </Panel>

          <Panel className="p-4">
            <p className="text-xs text-content-tertiary">{i18n.t('transaction.commitFinalizeLatency')}</p>
            <p className="mt-1 font-mono text-base font-semibold tabular-nums text-content-primary">
              {batchSummary.medianLatencySeconds != null
                ? i18n.t('transaction.sP50', {
                    medianLatencySeconds: i18n.fmt.number(batchSummary.medianLatencySeconds),
                  })
                : '—'}
            </p>
            <p className="mt-1 font-mono text-xs text-content-secondary">
              {batchSummary.minLatencySeconds != null && batchSummary.maxLatencySeconds != null
                ? i18n.t('transaction.minSMaxS', {
                    minLatencySeconds: i18n.fmt.number(batchSummary.minLatencySeconds),
                    maxLatencySeconds: i18n.fmt.number(batchSummary.maxLatencySeconds),
                  })
                : i18n.t('transaction.noCommitTimestampRecorded')}
            </p>
          </Panel>

          <Panel className="p-4">
            <p className="text-xs text-content-tertiary">{i18n.t('transaction.pythOracleSettlement')}</p>
            <p className="mt-1 font-mono text-base font-semibold tabular-nums text-content-primary">
              {batchSummary.oraclePrice ? (
                <OraclePriceLink updateId={batchSummary.oracleUpdateId}>
                  {i18n.fmt.formatPrice(batchSummary.oraclePrice)}
                  {isConcreteOracleUpdateId(batchSummary.oracleUpdateId) ? ' →' : ''}
                </OraclePriceLink>
              ) : (
                '—'
              )}
            </p>
            <p className="mt-1 font-mono text-xs text-content-secondary">
              {batchSummary.oracleFrozen ? i18n.t('analytics.oracleFrozen') : i18n.t('transaction.liveMark')}
              {batchSummary.oracleSpreadSeconds != null
                ? i18n.t('transaction.sFeedSpread', {
                    oracleSpreadSeconds: i18n.fmt.number(batchSummary.oracleSpreadSeconds),
                  })
                : ''}
            </p>
          </Panel>

          <Panel className="p-4">
            <p className="text-xs text-content-tertiary">{i18n.t('transaction.batchVpiCollected')}</p>
            <p className="mt-1 font-mono text-base font-semibold tabular-nums text-content-primary">
              {i18n.fmt.formatCompactAssets(batchSummary.totalVpiAssets)}
            </p>
            <p className="mt-1 font-mono text-xs text-content-secondary">
              {batchSummary.oracleMaxPublishTime
                ? i18n.t('transaction.oracleOraclemaxpublishtime', {
                    oracleMaxPublishTime: i18n.fmt.formatUtc(batchSummary.oracleMaxPublishTime),
                  })
                : i18n.t('transaction.protocolVpiAcrossFinalizedOrders')}
            </p>
          </Panel>
        </div>
      ) : null}

      <Panel className="overflow-x-auto">
        <table className="w-full min-w-4xl text-left text-xs">
          <thead className="border-b border-brand-border/25 bg-app-bg/40 text-xs uppercase tracking-label text-content-tertiary">
            <tr>
              <th scope="col" className="px-4 py-3">
                {i18n.t('analytics.order')}
              </th>
              <th scope="col" className="px-4 py-3">
                {i18n.t('analytics.account')}
              </th>
              <th scope="col" className="px-4 py-3">
                {i18n.t('analytics.side')}
              </th>
              <th scope="col" className="px-4 py-3">
                {i18n.t('analytics.outcome')}
              </th>
              <th scope="col" className="px-4 py-3">
                {i18n.t('transaction.commitFinalize')}
              </th>
              <th scope="col" className="whitespace-nowrap px-4 py-3 text-right">
                {i18n.t('transaction.execOraclePrice')}
              </th>
              <th scope="col" className="px-4 py-3 text-right">
                {i18n.t('transaction.vpi')}
              </th>
              <th scope="col" className="px-4 py-3">
                {i18n.t('transaction.notesAction')}
              </th>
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
                        {i18n.code(order.side)}
                      </span>
                    ) : (
                      '—'
                    )}
                  </td>
                  <td className="px-4 py-3">
                    <StatusPill
                      tone={orderStatusTone(order.terminalStatus)}
                      label={i18n.code(order.terminalStatus)}
                    />
                  </td>
                  <td className="px-4 py-3 font-mono tabular-nums">
                    <div>
                      {order.latencySeconds != null
                        ? i18n.t('analytics.unit.seconds', { value: i18n.fmt.number(order.latencySeconds) })
                        : '—'}
                      {order.latencyBlocks != null
                        ? i18n.t('transaction.blkMs', {
                            latencyBlocks: i18n.fmt.number(order.latencyBlocks),
                            latencyBlocks2: i18n.fmt.number(Math.round(order.latencyBlocks * 250)),
                          })
                        : ''}
                    </div>
                    {order.commitTxHash ? (
                      <div className="mt-1 flex items-center gap-1.5 text-xs text-content-tertiary">
                        <span>{i18n.t('transaction.commit')}</span>
                        <TxHashLink txHash={order.commitTxHash} className="text-xs" />
                      </div>
                    ) : null}
                  </td>
                  <td className="whitespace-nowrap px-4 py-3 text-right font-mono tabular-nums">
                    <div>{order.executionPrice ? i18n.fmt.formatPrice(order.executionPrice) : '—'}</div>
                    {order.oraclePrice ? (
                      <div className="mt-0.5 text-xs text-content-tertiary">
                        {i18n.t('transaction.oracle')}
                        <OraclePriceLink updateId={order.oracleUpdateId ?? batchSummary?.oracleUpdateId}>
                          {i18n.fmt.formatPrice(order.oraclePrice)}
                        </OraclePriceLink>
                      </div>
                    ) : null}
                  </td>
                  <td className="whitespace-nowrap px-4 py-3 text-right font-mono tabular-nums text-content-secondary">
                    {order.vpiAssets ? i18n.fmt.formatCompactAssets(order.vpiAssets) : '—'}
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
                              ? i18n.t('transaction.currentlyInspectingThisFillClickTo')
                              : i18n.t('transaction.switchExecutionBreakdownAboveToOrder', {
                                  orderId: order.orderId,
                                })
                          }
                          className={`min-h-touch cursor-pointer whitespace-nowrap border px-2 py-0.5 text-xs font-semibold transition-colors lg:min-h-control ${
                            isSelected
                              ? 'selected-control'
                              : 'border-brand-border/35 text-brand-peach hover:border-brand-peach hover:bg-brand-peach/10'
                          }`}
                        >
                          {isSelected ? i18n.t('transaction.viewing') : i18n.t('transaction.inspectFill')}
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
  const i18n = useMessages()
  const flags: string[] = []
  if (settlement.seniorBacklog) flags.push(i18n.t('analytics.seniorBacklog'))
  if (settlement.juniorBacklog) flags.push(i18n.t('analytics.juniorBacklog'))
  if (settlement.entriesDeferred) flags.push(i18n.t('analytics.entriesDeferred'))

  const snap = settlement.vaultSnapshot ?? null
  const seniorSharePct = snap?.seniorShareBps != null ? i18n.fmt.percent(snap.seniorShareBps / 100, 1) : null
  const juniorSharePct =
    snap?.seniorShareBps != null ? i18n.fmt.percent((10000 - snap.seniorShareBps) / 100, 1) : null

  return (
    <section aria-labelledby="tx-lp-settlement-title" className="space-y-4">
      <div className="flex flex-wrap items-center justify-between gap-2">
        <div>
          <h2 id="tx-lp-settlement-title" className="text-xl font-semibold text-content-primary">
            {i18n.t('transaction.lpEpochSettlementEpoch', { epoch: i18n.fmt.number(settlement.epoch) })}
          </h2>
          <p className="mt-0.5 text-xs text-content-tertiary">
            {i18n.t('transaction.housepoolEpochClearingFlowsSettlementLatency')}
          </p>
        </div>
        <Link
          to={`/liquidity/epochs/${String(settlement.epoch)}`}
          className="font-mono text-xs font-semibold text-brand-peach hover:underline"
        >
          {i18n.t('transaction.openEpoch', { epoch: i18n.fmt.number(settlement.epoch) })}
        </Link>
      </div>

      <Panel className="overflow-hidden">
        <div className="grid gap-4 p-5 sm:grid-cols-2 lg:grid-cols-4">
          <div>
            <p className="text-xs text-content-tertiary">{i18n.t('transaction.epochStatus')}</p>
            <p className="mt-1 font-mono text-base font-bold text-content-primary">
              #{i18n.fmt.number(settlement.epoch)}
            </p>
            <div className="mt-1.5 flex flex-wrap items-center gap-2">
              <StatusPill
                tone={settlement.status === 'confirmed_success' ? 'ready' : 'degraded'}
                label={i18n.code(settlement.status)}
              />
              {settlement.confirmationDepth != null ? (
                <span className="font-mono text-xs text-content-tertiary">
                  {i18n.t('transaction.conf', { confirmationDepth: i18n.fmt.number(settlement.confirmationDepth) })}
                </span>
              ) : null}
            </div>
          </div>

          <div>
            <p className="text-xs text-content-tertiary">{i18n.t('transaction.seniorFlowsDepRed')}</p>
            <p className="mt-1 font-mono text-sm font-semibold tabular-nums text-content-primary">
              {i18n.fmt.formatCompactAssets(settlement.seniorDepositAssets)} /{' '}
              {i18n.fmt.formatCompactAssets(settlement.seniorRedeemAssets)}
            </p>
            {settlement.netSeniorFlowAssets != null ? (
              <p className="mt-1 font-mono text-xs text-content-secondary">
                {i18n.t('transaction.netNetseniorflowassets', {
                  netSeniorFlowAssets: i18n.fmt.formatSignedAssets(settlement.netSeniorFlowAssets),
                })}
              </p>
            ) : null}
          </div>

          <div>
            <p className="text-xs text-content-tertiary">{i18n.t('transaction.juniorFlowsDepRed')}</p>
            <p className="mt-1 font-mono text-sm font-semibold tabular-nums text-content-primary">
              {i18n.fmt.formatCompactAssets(settlement.juniorDepositAssets)} /{' '}
              {i18n.fmt.formatCompactAssets(settlement.juniorRedeemAssets)}
            </p>
            {settlement.netJuniorFlowAssets != null ? (
              <p className="mt-1 font-mono text-xs text-content-secondary">
                {i18n.t('transaction.netNetjuniorflowassets', {
                  netJuniorFlowAssets: i18n.fmt.formatSignedAssets(settlement.netJuniorFlowAssets),
                })}
              </p>
            ) : null}
          </div>

          <div>
            <p className="text-xs text-content-tertiary">{i18n.t('transaction.netCapitalFlags')}</p>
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
                ? i18n.fmt.formatSignedAssets(settlement.netTotalFlowAssets)
                : flags.length > 0
                  ? flags.join(' · ')
                  : i18n.t('transaction.cleanSettlement')}
            </p>
            <p className="mt-1 font-mono text-xs text-content-secondary">
              {flags.length > 0 ? flags.join(' · ') : i18n.t('transaction.cleanSettlement')}
              {settlement.totalGrossFlowAssets != null
                ? i18n.t('transaction.gross', {
                    totalGrossFlowAssets: i18n.fmt.formatCompactAssets(settlement.totalGrossFlowAssets),
                  })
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
              <span className="text-content-tertiary">{i18n.t('transaction.settlementKeeper')}</span>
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
              <span className="text-content-tertiary">{i18n.t('transaction.preparedAt')}</span>
              <div className="mt-1 font-mono text-content-primary">
                {settlement.createdAt ? i18n.fmt.formatUtc(settlement.createdAt) : '—'}
              </div>
            </div>
            <div>
              <span className="text-content-tertiary">{i18n.t('transaction.confirmedAt')}</span>
              <div className="mt-1 font-mono text-content-primary">
                {settlement.confirmedAt ? i18n.fmt.formatUtc(settlement.confirmedAt) : '—'}
              </div>
            </div>
            <div>
              <span className="text-content-tertiary">{i18n.t('transaction.prepareConfirmLatency')}</span>
              <div className="mt-1 font-mono font-semibold text-content-primary">
                {settlement.settlementLatencySeconds != null
                  ? i18n.fmt.formatDurationCompact(settlement.settlementLatencySeconds)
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
                {i18n.t('transaction.housepoolTrancheStateAtSettlement')}
              </h3>
              <p className="text-xs text-content-tertiary">
                {i18n.t('transaction.vaultSnapshotAtBlock', {
                  blockNumber: i18n.fmt.number(BigInt(snap.blockNumber)),
                  observedAt: i18n.fmt.formatUtc(snap.observedAt),
                })}
              </p>
            </div>
            <StatusPill
              tone={snap.markFresh ? 'ready' : 'degraded'}
              label={snap.markFresh ? i18n.t('transaction.freshOracleMark') : i18n.t('transaction.staleMark')}
            />
          </div>
          <div className="grid gap-3 sm:grid-cols-2 lg:grid-cols-4">
            <div className="border border-brand-border/25 bg-app-bg/60 p-4">
              <p className="text-xs uppercase tracking-label text-content-tertiary">
                {i18n.t('transaction.totalPoolTvl')}
              </p>
              <p className="mt-1 font-mono text-base font-bold tabular-nums text-content-primary">
                {i18n.fmt.formatAssets(snap.totalPoolAssets)}
              </p>
              <p className="mt-0.5 font-mono text-xs text-content-tertiary">
                {seniorSharePct && juniorSharePct
                  ? i18n.t('transaction.srJr', { seniorSharePct, juniorSharePct })
                  : i18n.t('transaction.combinedSeniorJunior')}
              </p>
            </div>
            <div className="border border-brand-border/25 bg-app-bg/60 p-4">
              <p className="text-xs uppercase tracking-label text-content-tertiary">
                {i18n.t('transaction.seniorTrancheTvl')}
              </p>
              <p className="mt-1 font-mono text-base font-bold tabular-nums text-chart-gold">
                {i18n.fmt.formatAssets(snap.seniorTotalAssets)}
              </p>
              <p className="mt-0.5 font-mono text-xs text-content-tertiary">
                {i18n.t('transaction.sharePrice', {
                  seniorSharePriceWad: i18n.fmt.formatSharePriceWad(snap.seniorSharePriceWad),
                })}
              </p>
            </div>
            <div className="border border-brand-border/25 bg-app-bg/60 p-4">
              <p className="text-xs uppercase tracking-label text-content-tertiary">
                {i18n.t('transaction.juniorTrancheTvl')}
              </p>
              <p className="mt-1 font-mono text-base font-bold tabular-nums text-chart-accent">
                {i18n.fmt.formatAssets(snap.juniorTotalAssets)}
              </p>
              <p className="mt-0.5 font-mono text-xs text-content-tertiary">
                {i18n.t('transaction.sharePriceJuniorsharepricewad', {
                  juniorSharePriceWad: i18n.fmt.formatSharePriceWad(snap.juniorSharePriceWad),
                })}
              </p>
            </div>
            <div className="border border-brand-border/25 bg-app-bg/60 p-4">
              <p className="text-xs uppercase tracking-label text-content-tertiary">
                {i18n.t('transaction.trancheSharePrices')}
              </p>
              <p className="mt-1 font-mono text-xs font-semibold tabular-nums text-content-primary">
                {i18n.t('transaction.srSeniorsharepricewad', {
                  seniorSharePriceWad: i18n.fmt.formatSharePriceWad(snap.seniorSharePriceWad),
                })}
              </p>
              <p className="mt-1 font-mono text-xs font-semibold tabular-nums text-content-primary">
                {i18n.t('transaction.jrJuniorsharepricewad', {
                  juniorSharePriceWad: i18n.fmt.formatSharePriceWad(snap.juniorSharePriceWad),
                })}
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
  const i18n = useMessages()
  const [expandedLog, setExpandedLog] = useState<number | null>(null)
  if (protocolEvents.length === 0) return null

  return (
    <section aria-labelledby="tx-protocol-events-title" className="space-y-3">
      <div>
        <h2 id="tx-protocol-events-title" className="text-xl font-semibold text-content-primary">
          {i18n.t('transaction.onChainProtocolEventTrace', { count: protocolEvents.length })}
        </h2>
        <p className="mt-0.5 text-xs text-content-tertiary">
          {i18n.t('transaction.orderedContractLogsEmittedInsideThis')}
        </p>
      </div>
      <Panel className="overflow-x-auto">
        <table className="w-full min-w-3xl text-left text-xs">
          <thead className="border-b border-brand-border/25 bg-app-bg/40 text-xs uppercase tracking-label text-content-tertiary">
            <tr>
              <th scope="col" className="whitespace-nowrap px-4 py-3">
                {i18n.t('transaction.log')}
              </th>
              <th scope="col" className="px-4 py-3">
                {i18n.t('analytics.event')}
              </th>
              <th scope="col" className="px-4 py-3">
                {i18n.t('analytics.contract')}
              </th>
              <th scope="col" className="px-4 py-3">
                {i18n.t('analytics.account')}
              </th>
              <th scope="col" className="px-4 py-3">
                {i18n.t('analytics.order')}
              </th>
              <th scope="col" className="px-4 py-3">
                {i18n.t('analytics.decodedData')}
              </th>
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
                        {isExpanded ? i18n.t('analytics.hideJson') : i18n.t('analytics.json')}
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
