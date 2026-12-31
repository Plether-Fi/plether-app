import { type Messages, useMessages } from '../i18n/transaction'
import { ReceiptDetailRow as DetailRow } from './ReceiptDetailRow'
import { Link } from 'react-router-dom'
import {
  isConcreteOracleUpdateId,
  type CommittedOrderRecord,
  type FinalizedOrderRecord,
  type TxLpVaultActionRecord,
  type TxProtectionActionRecord,
  type TxSponsoredOperationRecord,
} from '../api'
import { shortAddress } from '../utils/format'
import { AddressAvatar } from './AddressAvatar'
import { OraclePriceLink } from './OraclePriceLink'
import { OrderProtectionsChecklistPanel } from './OrderProtectionsChecklist'
import { RevertReasonSummary } from './RevertReasonSummary'
import { StatusPill, type StatusTone } from './StatusPill'
import { TxHashLink } from './TxHashLink'
import { Panel } from './ui'

function orderStatusTone(status: string): StatusTone {
  const lower = status.toLowerCase()
  if (lower === 'executed') return 'ready'
  if (lower === 'committed' || lower === 'pending') return 'live'
  if (lower === 'expired' || lower === 'cancelled') return 'degraded'
  if (lower === 'failed' || lower === 'reverted') return 'blocked'
  return 'unknown'
}

function formatGasEthWei(i18n: Messages, wei: string | null | undefined): string {
  if (wei == null || !/^\d+$/.test(wei)) return '—'
  const raw = BigInt(wei)
  // The receipt distinguishes a tiny positive charge from no charge.
  if (raw > 0n && raw < 500_000_000_000n) return '<' + i18n.fmt.scaled(1n, 6, 6) + ' ETH'
  return i18n.fmt.scaled(raw, 18, 6, true) + ' ETH'
}

function computeUtilizationPct(op: TxSponsoredOperationRecord): number | null {
  if (op.gasUtilizationBps != null && Number.isFinite(op.gasUtilizationBps)) {
    return op.gasUtilizationBps / 100
  }
  if (/^\d+$/.test(op.actualGasCostWei) && /^\d+$/.test(op.maxCostWei)) {
    const actual = BigInt(op.actualGasCostWei)
    const max = BigInt(op.maxCostWei)
    if (max > 0n) {
      return Number((actual * 10000n + max / 2n) / max) / 100
    }
  }
  return null
}

/**
 * 2. Order Commit Panel — displays orders committed in this tx with forward
 * links to their finalization transaction, outcome status, and V3 intent bounds.
 */
export function CommittedOrdersPanel({ orders }: { orders: CommittedOrderRecord[] }) {
  const i18n = useMessages()
  if (orders.length === 0) return null

  const firstProtected = orders.find((o) => o.orderProtections != null)

  return (
    <section aria-labelledby="tx-committed-orders-title" className="space-y-4">
      <div className="flex flex-wrap items-center justify-between gap-2">
        <div>
          <h2 id="tx-committed-orders-title" className="text-xl font-semibold text-content-primary">
            {orders.length === 1
              ? i18n.t('transaction.orderCommitted', { orderId: orders[0].orderId })
              : i18n.t('transaction.ordersCommitted', { count: i18n.fmt.number(orders.length) })}
          </h2>
          <p className="mt-0.5 text-xs text-content-tertiary">
            {i18n.t('transaction.orderrouterCommitmentIntentDownstreamFinalizationTrace')}
          </p>
        </div>
        <StatusPill
          tone={orderStatusTone(orders[0].terminalStatus)}
          label={
            orders.length === 1
              ? i18n.code(orders[0].terminalStatus)
              : i18n.t('transaction.countCount2Executed', {
                  count: i18n.fmt.number(orders.filter((o) => o.terminalStatus === 'Executed').length),
                  count2: i18n.fmt.number(orders.length),
                })
          }
        />
      </div>

      <div className="space-y-4">
        {orders.map((order) => {
          const reason = order.failedConstraint ?? order.failureReason ?? order.terminalReason
          return (
            <Panel key={order.orderId} className="overflow-hidden">
              <div className="flex flex-wrap items-center justify-between gap-3 border-b border-brand-border/20 bg-app-bg/40 px-5 py-3">
                <div className="flex flex-wrap items-center gap-2.5">
                  <span className="font-mono text-sm font-bold text-content-primary">
                    {i18n.t('transaction.order', { orderId: order.orderId })}
                  </span>
                  {order.side ? (
                    <span
                      className={`font-mono text-xs font-semibold uppercase ${
                        order.side === 'long'
                          ? 'text-chart-blue'
                          : order.side === 'short'
                            ? 'text-chart-violet'
                            : 'text-content-secondary'
                      }`}
                    >
                      {i18n.t('transaction.plxyPerp', { side: i18n.code(order.side) })}
                    </span>
                  ) : null}
                  {order.executionMode ? (
                    <span className="border border-brand-border/25 bg-app-bg/60 px-2 py-0.5 font-mono text-xs text-content-secondary">
                      {i18n.code(order.executionMode)}
                    </span>
                  ) : null}
                </div>
                <StatusPill tone={orderStatusTone(order.terminalStatus)} label={i18n.code(order.terminalStatus)} />
              </div>

              <div className="grid gap-4 p-5 sm:grid-cols-2 lg:grid-cols-4">
                <div>
                  <p className="text-xs text-content-tertiary">{i18n.t('analytics.tradingAccount')}</p>
                  <div className="mt-1 font-mono text-sm">
                    {order.account ? (
                      <Link
                        to={`/wallets/${order.account.toLowerCase()}`}
                        className="inline-flex items-center gap-1.5 text-brand-peach hover:underline"
                      >
                        <AddressAvatar address={order.account} size="compact" />
                        {shortAddress(order.account)}
                      </Link>
                    ) : (
                      '—'
                    )}
                  </div>
                </div>

                <div>
                  <p className="text-xs text-content-tertiary">{i18n.t('transaction.finalizationTx')}</p>
                  <div className="mt-1 font-mono text-sm">
                    {order.terminalTxHash ? (
                      <TxHashLink txHash={order.terminalTxHash} />
                    ) : (
                      <span className="text-content-tertiary">{i18n.t('transaction.pendingFinalization')}</span>
                    )}
                  </div>
                  {order.terminalAt ? (
                    <p className="mt-0.5 font-mono text-xs text-content-tertiary">
                      {i18n.fmt.formatUtc(order.terminalAt)}
                    </p>
                  ) : null}
                </div>

                <div>
                  <p className="text-xs text-content-tertiary">{i18n.t('transaction.commitFinalize')}</p>
                  <p className="mt-1 font-mono text-sm font-semibold tabular-nums text-content-primary">
                    {order.latencySeconds != null ? i18n.fmt.formatDurationCompact(order.latencySeconds) : '—'}
                    {order.latencyBlocks != null ? (
                      <span className="ml-1.5 text-xs font-normal text-content-tertiary">
                        {i18n.t('transaction.latencyblocksBlk', {
                          latencyBlocks: i18n.fmt.number(order.latencyBlocks),
                        })}
                      </span>
                    ) : null}
                  </p>
                  {reason && order.terminalStatus !== 'Executed' ? (
                    <p className="mt-0.5 font-mono text-xs text-brand-yellow">{reason}</p>
                  ) : null}
                </div>

                <div>
                  <p className="text-xs text-content-tertiary">{i18n.t('transaction.settlementPrice')}</p>
                  <p className="mt-1 font-mono text-sm font-semibold tabular-nums text-content-primary">
                    {order.executionPrice ? i18n.fmt.formatPrice(order.executionPrice) : '—'}
                  </p>
                  {order.oraclePrice ? (
                    <p className="mt-0.5 font-mono text-xs text-content-tertiary">
                      {i18n.t('transaction.oracle')}
                      <OraclePriceLink updateId={order.oracleUpdateId}>
                        {i18n.fmt.formatPrice(order.oraclePrice)}
                        {isConcreteOracleUpdateId(order.oracleUpdateId) ? ' →' : ''}
                      </OraclePriceLink>
                    </p>
                  ) : null}
                </div>
              </div>
            </Panel>
          )
        })}
      </div>

      {firstProtected?.orderProtections ? (
        <OrderProtectionsChecklistPanel
          protections={firstProtected.orderProtections}
          side={firstProtected.side}
        />
      ) : null}
    </section>
  )
}

function protectionEventLabel(i18n: Messages, eventName: string): { label: string; tone: StatusTone } {
  switch (eventName) {
    case 'PositionProtectionCreated':
      return { label: i18n.t('transaction.protectionArmed'), tone: 'ready' }
    case 'PositionProtectionUpdated':
      return { label: i18n.t('transaction.protectionUpdated'), tone: 'live' }
    case 'PositionProtectionTriggered':
      return { label: i18n.t('transaction.protectionTriggered'), tone: 'blocked' }
    case 'PositionProtectionCancelled':
      return { label: i18n.t('transaction.protectionCancelled'), tone: 'degraded' }
    case 'PositionProtectionExpired':
      return { label: i18n.t('transaction.protectionExpired'), tone: 'degraded' }
    default:
      return { label: eventName, tone: 'unknown' }
  }
}

/**
 * 3. TP/SL Protection Actions Panel — renders visual SL / Entry / TP ladder,
 * trigger oracle link, keeper bounty, and origin/close order navigation.
 */
export function TxProtectionActionsPanel({ actions }: { actions: TxProtectionActionRecord[] }) {
  const i18n = useMessages()
  if (actions.length === 0) return null

  return (
    <section aria-labelledby="tx-protection-actions-title" className="space-y-4">
      <div className="flex flex-wrap items-center justify-between gap-2">
        <div>
          <h2 id="tx-protection-actions-title" className="text-xl font-semibold text-content-primary">
            {i18n.t('transaction.tpSlPositionProtection', {
              state: actions.length > 1 ? ` (${i18n.fmt.number(actions.length)})` : '',
            })}
          </h2>
          <p className="mt-0.5 text-xs text-content-tertiary">
            {i18n.t('transaction.positionprotectionbookTriggersPriceLadderLevelsKeeper')}
          </p>
        </div>
        <StatusPill
          tone={protectionEventLabel(i18n, actions[0].eventName).tone}
          label={protectionEventLabel(i18n, actions[0].eventName).label}
        />
      </div>

      <div className="space-y-4">
        {actions.map((act) => {
          const meta = protectionEventLabel(i18n, act.eventName)
          const triggeredLegLower = act.triggeredLeg?.toLowerCase() ?? ''
          const tpTriggered = triggeredLegLower.includes('take') || triggeredLegLower === 'tp'
          const slTriggered = triggeredLegLower.includes('stop') || triggeredLegLower === 'sl'

          return (
            <Panel key={`${String(act.logIndex)}-${act.protectionId}`} className="overflow-hidden">
              <div className="flex flex-wrap items-center justify-between gap-3 border-b border-brand-border/20 bg-app-bg/40 px-5 py-3">
                <div className="flex flex-wrap items-center gap-2.5">
                  <span className="font-mono text-sm font-bold text-content-primary">
                    {i18n.t('analytics.protection', { protectionId: act.protectionId })}
                  </span>
                  <StatusPill tone={meta.tone} label={meta.label} />
                  {act.parentSide ? (
                    <span
                      className={`font-mono text-xs font-semibold uppercase ${
                        act.parentSide === 'long'
                          ? 'text-chart-blue'
                          : act.parentSide === 'short'
                            ? 'text-chart-violet'
                            : 'text-content-secondary'
                      }`}
                    >
                      {i18n.t('transaction.parentsidePlxyPerp', { parentSide: i18n.code(act.parentSide) })}
                    </span>
                  ) : null}
                  {act.triggeredLeg ? (
                    <span className="border border-brand-peach/45 bg-brand-peach/10 px-2 py-0.5 font-mono text-xs font-semibold uppercase text-brand-peach">
                      {i18n.t('transaction.triggered', { triggeredLeg: i18n.code(act.triggeredLeg) })}
                    </span>
                  ) : null}
                </div>
                <span className="font-mono text-xs text-content-tertiary">
                  {i18n.t('transaction.logStatus', { logIndex: act.logIndex, status: i18n.code(act.status) })}
                </span>
              </div>

              {/* Price Ladder: Stop Loss | Entry Mark | Take Profit */}
              <div className="grid gap-3 border-b border-brand-border/20 bg-app-bg/25 p-5 sm:grid-cols-3">
                <div
                  className={`border p-4 ${
                    slTriggered
                      ? 'border-brand-orange bg-brand-orange/15'
                      : 'border-brand-border/25 bg-app-bg/60'
                  }`}
                >
                  <div className="flex items-center justify-between gap-2">
                    <span className="text-xs font-semibold uppercase tracking-kicker text-content-tertiary">
                      {i18n.t('transaction.stopLossTrigger')}
                    </span>
                    {slTriggered ? (
                      <span className="font-mono text-2xs font-semibold uppercase text-brand-orange">
                        {i18n.t('transaction.hit')}
                      </span>
                    ) : null}
                  </div>
                  <p className="mt-1.5 font-mono text-xl font-bold tabular-nums text-brand-orange">
                    {act.stopLossTriggerPrice
                      ? i18n.fmt.formatPrice(act.stopLossTriggerPrice)
                      : i18n.t('analytics.notSet')}
                  </p>
                </div>

                <div className="border border-brand-border/25 bg-app-bg/60 p-4">
                  <span className="text-xs font-semibold uppercase tracking-kicker text-content-tertiary">
                    {act.triggerMarkPrice
                      ? i18n.t('transaction.triggerOracleMark')
                      : i18n.t('transaction.parentEntryMark')}
                  </span>
                  <p className="mt-1.5 font-mono text-xl font-bold tabular-nums text-content-primary">
                    {act.triggerMarkPrice ? (
                      <OraclePriceLink updateId={act.triggerOracleUpdateId}>
                        {i18n.fmt.formatPrice(act.triggerMarkPrice)}
                        {isConcreteOracleUpdateId(act.triggerOracleUpdateId) ? ' →' : ''}
                      </OraclePriceLink>
                    ) : act.parentEntryPrice ? (
                      i18n.fmt.formatPrice(act.parentEntryPrice)
                    ) : (
                      '—'
                    )}
                  </p>
                  {act.triggerMarkPrice && act.parentEntryPrice ? (
                    <p className="mt-0.5 font-mono text-xs text-content-tertiary">
                      {i18n.t('transaction.entryParententryprice', {
                        parentEntryPrice: i18n.fmt.formatPrice(act.parentEntryPrice),
                      })}
                    </p>
                  ) : null}
                </div>

                <div
                  className={`border p-4 ${
                    tpTriggered
                      ? 'border-positive bg-positive/15'
                      : 'border-brand-border/25 bg-app-bg/60'
                  }`}
                >
                  <div className="flex items-center justify-between gap-2">
                    <span className="text-xs font-semibold uppercase tracking-kicker text-content-tertiary">
                      {i18n.t('transaction.takeProfitTrigger')}
                    </span>
                    {tpTriggered ? (
                      <span className="font-mono text-2xs font-semibold uppercase text-positive">
                        {i18n.t('transaction.hit')}
                      </span>
                    ) : null}
                  </div>
                  <p className="mt-1.5 font-mono text-xl font-bold tabular-nums text-positive">
                    {act.takeProfitTriggerPrice
                      ? i18n.fmt.formatPrice(act.takeProfitTriggerPrice)
                      : i18n.t('analytics.notSet')}
                  </p>
                </div>
              </div>

              <div className="grid gap-4 p-5 sm:grid-cols-2 lg:grid-cols-4 text-xs">
                <div>
                  <p className="text-content-tertiary">{i18n.t('analytics.tradingAccount')}</p>
                  <div className="mt-1 font-mono text-sm">
                    <Link
                      to={`/wallets/${act.account.toLowerCase()}`}
                      className="inline-flex items-center gap-1.5 text-brand-peach hover:underline"
                    >
                      <AddressAvatar address={act.account} size="compact" />
                      {shortAddress(act.account)}
                    </Link>
                  </div>
                </div>

                <div>
                  <p className="text-content-tertiary">{i18n.t('transaction.parentPositionOpen')}</p>
                  <div className="mt-1 font-mono text-sm text-content-primary">
                    {act.parentOrderTxHash ? (
                      <Link
                        to={`/tx/${act.parentOrderTxHash.toLowerCase()}`}
                        className="text-brand-peach hover:underline"
                      >
                        {act.parentOrderId
                          ? i18n.t('transaction.orderParentorderid', { parentOrderId: act.parentOrderId })
                          : shortAddress(act.parentOrderTxHash)}
                      </Link>
                    ) : act.parentOrderId ? (
                      i18n.t('transaction.orderParentorderid', { parentOrderId: act.parentOrderId })
                    ) : (
                      '—'
                    )}
                  </div>
                </div>

                <div>
                  <p className="text-content-tertiary">{i18n.t('transaction.triggeredCloseOrder')}</p>
                  <div className="mt-1 font-mono text-sm text-content-primary">
                    {act.linkedOrderTxHash ? (
                      <Link
                        to={`/tx/${act.linkedOrderTxHash.toLowerCase()}`}
                        className="text-brand-peach hover:underline"
                      >
                        {act.linkedOrderId
                          ? i18n.t('transaction.orderLinkedorderid', { linkedOrderId: act.linkedOrderId })
                          : shortAddress(act.linkedOrderTxHash)}
                      </Link>
                    ) : act.linkedOrderId ? (
                      i18n.t('transaction.orderLinkedorderid', { linkedOrderId: act.linkedOrderId })
                    ) : (
                      '—'
                    )}
                  </div>
                  {act.linkedOrderStatus ? (
                    <p className="mt-0.5 font-mono text-xs text-content-tertiary">
                      {i18n.code(act.linkedOrderStatus)}
                      {act.linkedExecutionPrice ? ` @ ${i18n.fmt.formatPrice(act.linkedExecutionPrice)}` : ''}
                    </p>
                  ) : null}
                </div>

                <div>
                  <p className="text-content-tertiary">{i18n.t('transaction.keeperTriggerBounty')}</p>
                  <p className="mt-1 font-mono text-sm font-semibold tabular-nums text-content-primary">
                    {act.triggerBountyAssets ? i18n.fmt.formatAssets(act.triggerBountyAssets) : '—'}
                  </p>
                  {act.triggerPublishTime ? (
                    <p className="mt-0.5 font-mono text-xs text-content-tertiary">
                      {i18n.t('transaction.oracleTriggerpublishtime', {
                        triggerPublishTime: i18n.fmt.formatUtc(act.triggerPublishTime),
                      })}
                    </p>
                  ) : null}
                </div>
              </div>
            </Panel>
          )
        })}
      </div>
    </section>
  )
}

function lpActionMeta(
  i18n: Messages,
  kind: TxLpVaultActionRecord['actionKind'],
): {
  label: string
  tone: StatusTone
} {
  switch (kind) {
    case 'deposit_request':
      return { label: i18n.t('transaction.depositRequest'), tone: 'info' }
    case 'redeem_request':
      return { label: i18n.t('transaction.redeemRequest'), tone: 'info' }
    case 'shares_minted':
      return { label: i18n.t('transaction.sharesMinted'), tone: 'info' }
    case 'shares_burned':
      return { label: i18n.t('transaction.sharesBurned'), tone: 'info' }
    case 'share_transfer':
      return { label: i18n.t('transaction.shareTransfer'), tone: 'info' }
  }
}

function trancheBadgeClass(tranche: TxLpVaultActionRecord['tranche']): string {
  if (tranche === 'senior') {
    return 'border-chart-gold/40 bg-chart-gold/10 text-chart-gold'
  }
  if (tranche === 'junior') {
    return 'border-chart-accent/45 bg-chart-accent/10 text-chart-accent'
  }
  return 'border-brand-border/35 bg-app-bg/60 text-content-secondary'
}

/**
 * 4. LP Vault Activity Panel — human-readable Senior/Junior ERC-7540 vault
 * requests and share mint/burn/transfer flows.
 */
export function LpVaultActivityPanel({ actions }: { actions: TxLpVaultActionRecord[] }) {
  const i18n = useMessages()
  if (actions.length === 0) return null

  return (
    <section aria-labelledby="tx-lp-vault-activity-title" className="space-y-4">
      <div className="flex flex-wrap items-center justify-between gap-2">
        <div>
          <h2 id="tx-lp-vault-activity-title" className="text-xl font-semibold text-content-primary">
            {i18n.t('transaction.lpVaultActivityCount', { count: actions.length })}
          </h2>
          <p className="mt-0.5 text-xs text-content-tertiary">
            {i18n.t('transaction.seniorAndJuniorHousepoolErc7540')}
          </p>
        </div>
        <Link to="/liquidity" className="font-mono text-xs font-semibold text-brand-peach hover:underline">
          {i18n.t('transaction.openHousepoolLiquidity')}
        </Link>
      </div>

      <div className="grid gap-4 sm:grid-cols-2">
        {actions.map((act) => {
          const meta = lpActionMeta(i18n, act.actionKind)
          const numericEpoch = act.requestId != null && /^\d+$/.test(act.requestId) ? Number(act.requestId) : null
          return (
            <Panel key={`${String(act.logIndex)}-${act.eventName}`} className="p-5 space-y-4">
              <div className="flex flex-wrap items-center justify-between gap-2">
                <div className="flex flex-wrap items-center gap-2">
                  <span
                    className={`border px-2 py-0.5 font-mono text-xs font-semibold uppercase ${trancheBadgeClass(act.tranche)}`}
                  >
                    {act.tranche === 'unknown'
                      ? i18n.t('analytics.vault')
                      : i18n.t('transaction.tranche', { tranche: i18n.code(act.tranche) })}
                  </span>
                  <StatusPill tone={meta.tone} label={meta.label} />
                </div>
                <span className="font-mono text-xs text-content-tertiary">
                  {i18n.t('transaction.logLogindex', { logIndex: act.logIndex })}
                </span>
              </div>

              <div>
                <p className="text-xs text-content-tertiary">
                  {act.assetsAmount != null
                    ? i18n.t('transaction.usdgAssets', { assetSymbol: i18n.assetSymbol })
                    : i18n.t('transaction.trancheShares')}
                </p>
                <p className="mt-1 font-mono text-2xl font-bold tabular-nums text-content-primary">
                  {act.assetsAmount != null
                    ? i18n.fmt.formatAssets(act.assetsAmount)
                    : act.sharesAmount != null
                      ? i18n.fmt.formatVaultShares(act.sharesAmount)
                      : '—'}
                </p>
              </div>

              <dl className="border-t border-brand-border/20 pt-3 text-xs">
                {act.requestId ? (
                  <DetailRow label={i18n.t('transaction.requestEpochId')}>
                    {numericEpoch != null && numericEpoch > 0 ? (
                      <Link
                        to={`/liquidity/epochs/${String(numericEpoch)}`}
                        className="font-mono text-brand-peach hover:underline"
                      >
                        {i18n.t('transaction.epoch', { numericEpoch: i18n.fmt.number(numericEpoch) })}
                      </Link>
                    ) : (
                      <span className="font-mono">#{act.requestId}</span>
                    )}
                  </DetailRow>
                ) : null}
                {act.owner ? (
                  <DetailRow label={i18n.t('transaction.lpAccount')}>
                    <Link
                      to={`/wallets/${act.owner.toLowerCase()}`}
                      className="inline-flex items-center gap-1.5 font-mono text-brand-peach hover:underline"
                    >
                      <AddressAvatar address={act.owner} size="compact" />
                      {shortAddress(act.owner)}
                    </Link>
                  </DetailRow>
                ) : null}
                {act.controller && act.controller.toLowerCase() !== act.owner?.toLowerCase() ? (
                  <DetailRow label={i18n.t('transaction.controller')}>
                    <Link
                      to={`/wallets/${act.controller.toLowerCase()}`}
                      className="font-mono text-brand-peach hover:underline"
                    >
                      {shortAddress(act.controller)}
                    </Link>
                  </DetailRow>
                ) : null}
                {act.actionKind === 'share_transfer' && act.from && act.to ? (
                  <DetailRow label={i18n.t('transaction.transferRoute')}>
                    <span className="font-mono">
                      {shortAddress(act.from)} → {shortAddress(act.to)}
                    </span>
                  </DetailRow>
                ) : null}
                <DetailRow label={i18n.t('transaction.vaultContract')}>
                  <span className="font-mono text-content-secondary" title={act.vaultAddress}>
                    {shortAddress(act.vaultAddress)}
                  </span>
                </DetailRow>
              </dl>
            </Panel>
          )
        })}
      </div>
    </section>
  )
}

/**
 * 6. Sponsored UserOperation Panel — displays paymaster gas utilization bar,
 * actual vs max ETH gas cost, and UserOp / Trading Account navigation.
 * Rendered on both standalone sponsored_tx and mixed trade/deposit txs.
 */
export function SponsoredOperationPanel({ op }: { op: TxSponsoredOperationRecord }) {
  const i18n = useMessages()
  const utilPct = computeUtilizationPct(op)
  const clampedPct = utilPct != null ? Math.min(100, Math.max(0, utilPct)) : null
  const savedWei =
    op.gasSavedWei ??
    (/^\d+$/.test(op.actualGasCostWei) && /^\d+$/.test(op.maxCostWei)
      ? (BigInt(op.maxCostWei) > BigInt(op.actualGasCostWei)
          ? BigInt(op.maxCostWei) - BigInt(op.actualGasCostWei)
          : 0n
        ).toString()
      : null)

  return (
    <Panel className="space-y-4 p-5 sm:p-6">
      <div className="flex flex-wrap items-center justify-between gap-2">
        <div>
          <h2 className="text-sm font-semibold uppercase tracking-kicker text-brand-detail">
            {i18n.t('transaction.sponsoredUseroperation')}
          </h2>
          <p className="mt-0.5 text-xs text-content-tertiary">
            {i18n.t('transaction.erc4337PaymasterGasSponsorshipBudget')}
          </p>
        </div>
        <StatusPill
          tone={op.success ? 'live' : 'blocked'}
          label={
            op.finality === 'observed'
              ? op.success
                ? i18n.t('analytics.includedAwaitingFinality')
                : i18n.t('analytics.revertedAwaitingFinality')
              : op.success
                ? i18n.t('analytics.succeeded')
                : i18n.t('analytics.reverted')
          }
        />
      </div>

      <div className="grid gap-4 sm:grid-cols-3">
        <div className="border border-brand-border/25 bg-app-bg/60 p-4">
          <p className="text-xs uppercase tracking-label text-content-tertiary">
            {i18n.t('transaction.actualGasPaid')}
          </p>
          <p className="mt-1 font-mono text-base font-bold tabular-nums text-content-primary">
            {formatGasEthWei(i18n, op.actualGasCostWei)}
          </p>
          <p className="mt-0.5 font-mono text-xs text-content-tertiary">
            {i18n.t('transaction.sponsoredByPletherPaymaster')}
          </p>
        </div>

        <div className="border border-brand-border/25 bg-app-bg/60 p-4">
          <p className="text-xs uppercase tracking-label text-content-tertiary">
            {i18n.t('transaction.authorizedGasCap')}
          </p>
          <p className="mt-1 font-mono text-base font-bold tabular-nums text-content-primary">
            {formatGasEthWei(i18n, op.maxCostWei)}
          </p>
          <p className="mt-0.5 font-mono text-xs text-content-tertiary">
            {savedWei != null
              ? i18n.t('transaction.unusedHeadroom', { savedWei: formatGasEthWei(i18n, savedWei) })
              : i18n.t('transaction.maxSignedCost')}
          </p>
        </div>

        <div className="border border-brand-border/25 bg-app-bg/60 p-4">
          <div className="flex flex-wrap items-center justify-between gap-2">
            <p className="text-xs uppercase tracking-label text-content-tertiary">
              {i18n.t('transaction.budgetUtilization')}
            </p>
            <span className="font-mono text-xs font-semibold tabular-nums text-brand-peach">
              {utilPct != null ? i18n.fmt.percent(utilPct, 1) : '—'}
            </span>
          </div>
          <div className="mt-2.5 h-2 w-full overflow-hidden bg-brand-border/20">
            <div
              className={`h-full ${
                clampedPct != null && clampedPct > 90 ? 'bg-warning' : 'bg-chart-blue'
              }`}
              style={{ width: `${String(clampedPct ?? 0)}%` }}
            />
          </div>
          <p className="mt-1.5 font-mono text-xs text-content-tertiary">
            {i18n.t('transaction.settled', { occurredAt: i18n.fmt.formatUtc(op.occurredAt) })}
          </p>
        </div>
      </div>

      <dl className="border-t border-brand-border/20 pt-2 text-xs">
        <DetailRow label={i18n.t('transaction.useroperationHash')}>
          <Link
            to={`/sponsored?op=${encodeURIComponent(op.userOpHash)}`}
            className="font-mono text-brand-peach hover:underline"
            title={op.userOpHash}
          >
            {shortAddress(op.userOpHash)} →
          </Link>
        </DetailRow>
        <DetailRow label={i18n.t('analytics.tradingAccount')}>
          <Link
            to={`/wallets/${op.sender.toLowerCase()}`}
            className="inline-flex items-center gap-1.5 font-mono text-brand-peach hover:underline"
          >
            <AddressAvatar address={op.sender} size="compact" />
            {shortAddress(op.sender)}
          </Link>
        </DetailRow>
        {!op.success && (op.revertMessage || op.contractError || op.revertSelector) ? (
          <DetailRow label={i18n.t('transaction.onchainRevert')}>
            <div className="inline-block max-w-full text-left">
              <RevertReasonSummary
                contractError={op.contractError}
                revertMessage={op.revertMessage}
                revertSelector={op.revertSelector}
              />
            </div>
          </DetailRow>
        ) : null}
      </dl>
    </Panel>
  )
}

function explainOrderFailure(
  i18n: Messages,
  order: FinalizedOrderRecord,
): {
  headline: string
  explanation: string
} {
  const code = (order.failedConstraint ?? order.failureReason ?? order.terminalReason ?? order.terminalStatus)
    .trim()
    .toUpperCase()

  if (code.includes('FROZEN')) {
    return {
      headline: i18n.t('transaction.oracleFeedWasFrozenDuringThe'),
      explanation: i18n.t('transaction.thePythBasketFeedWasPaused'),
    }
  }
  if (code.includes('SLIPPAGE') || code.includes('PRICE') || code.includes('LIMIT')) {
    return {
      headline: i18n.t('transaction.oracleMarkBreachedTheOrderPrice'),
      explanation: i18n.t('transaction.theVerifiedPlxyOraclePriceMoved'),
    }
  }
  if (code.includes('TTL') || code.includes('EXPIR')) {
    return {
      headline: i18n.t('transaction.orderExecutionWindowTtlExpiredBefore'),
      explanation: i18n.t('transaction.noValidOracleUpdateSatisfiedThe'),
    }
  }
  if (code.includes('NOTIONAL') || code.includes('OI') || code.includes('CAP') || code.includes('LIQUIDITY')) {
    return {
      headline: i18n.t('transaction.protocolExposureOrHousepoolRiskLimit'),
      explanation: i18n.t('transaction.executingThisOrderWouldHaveExceeded'),
    }
  }
  if (code.includes('MARGIN') || code.includes('BALANCE') || code.includes('COLLATERAL')) {
    return {
      headline: i18n.t('transaction.insufficientFreeMarginOrEquityAt'),
      explanation: i18n.t('transaction.accountMarginAvailableAtTheSettlement'),
    }
  }
  return {
    headline: i18n.t('transaction.orderTerminatedWithoutFill', { terminalStatus: i18n.code(order.terminalStatus) }),
    explanation: i18n.t('transaction.onChainFinalizationDidNotExecute'),
  }
}

/**
 * 7. Failed / Expired Order Diagnosis Panel — renders plain-English root cause
 * diagnosis whenever finalizedOrders contains non-executed orders.
 */
export function OrderFailureDiagnosisPanel({
  finalizedOrders,
  fallbackOracleUpdateId,
}: {
  finalizedOrders: FinalizedOrderRecord[]
  fallbackOracleUpdateId?: string | null
}) {
  const i18n = useMessages()
  const failedOrders = finalizedOrders.filter((o) => o.terminalStatus.toLowerCase() !== 'executed')
  if (failedOrders.length === 0) return null

  return (
    <section aria-labelledby="tx-order-failure-diagnosis-title" className="space-y-3">
      <div className="flex flex-wrap items-center justify-between gap-2">
        <div>
          <h2 id="tx-order-failure-diagnosis-title" className="text-xl font-semibold text-content-primary">
            {failedOrders.length === 1
              ? i18n.t('transaction.whyOrderDidNotFill', { orderId: failedOrders[0].orderId })
              : i18n.t('transaction.nonFilledOrderDiagnosisOrders', { count: failedOrders.length })}
          </h2>
          <p className="mt-0.5 text-xs text-content-tertiary">
            {i18n.t('transaction.onChainRejectionConstraintOracleWindow')}
          </p>
        </div>
        <StatusPill
          tone={failedOrders.some((o) => o.terminalStatus.toLowerCase() === 'failed') ? 'blocked' : 'degraded'}
          label={i18n.t('transaction.nonFilled', { count: i18n.fmt.number(failedOrders.length) })}
        />
      </div>

      <div className="space-y-3">
        {failedOrders.map((order) => {
          const { headline, explanation } = explainOrderFailure(i18n, order)
          const rawCode = order.failedConstraint ?? order.failureReason ?? order.terminalReason ?? null
          const oracleUpdateId = order.oracleUpdateId ?? fallbackOracleUpdateId ?? null

          return (
            <Panel key={order.orderId} className="border-brand-yellow/35 bg-brand-yellow/[0.04] p-5 space-y-3">
              <div className="flex flex-wrap items-start justify-between gap-3">
                <div className="space-y-1">
                  <div className="flex flex-wrap items-center gap-2">
                    <span className="font-mono text-sm font-bold text-content-primary">
                      {i18n.t('transaction.order', { orderId: order.orderId })}
                    </span>
                    <StatusPill
                      tone={orderStatusTone(order.terminalStatus)}
                      label={i18n.code(order.terminalStatus)}
                    />
                    {rawCode ? (
                      <span className="border border-brand-yellow/40 bg-brand-yellow/10 px-2 py-0.5 font-mono text-xs font-semibold text-brand-yellow">
                        {rawCode}
                      </span>
                    ) : null}
                  </div>
                  <p className="text-sm font-semibold text-content-primary">{headline}</p>
                  <p className="text-xs leading-5 text-content-secondary">{explanation}</p>
                </div>
              </div>

              <div className="grid gap-3 border-t border-brand-border/20 pt-3 text-xs sm:grid-cols-2 lg:grid-cols-4">
                <div>
                  <span className="text-content-tertiary">{i18n.t('transaction.commitTx')}</span>
                  <div className="mt-1 font-mono">
                    {order.commitTxHash ? <TxHashLink txHash={order.commitTxHash} /> : '—'}
                  </div>
                </div>
                <div>
                  <span className="text-content-tertiary">{i18n.t('transaction.elapsedUntilTerminal')}</span>
                  <div className="mt-1 font-mono text-content-primary">
                    {order.latencySeconds != null ? i18n.fmt.formatDurationCompact(order.latencySeconds) : '—'}
                    {order.latencyBlocks != null
                      ? i18n.t('transaction.latencyblocksBlk2', {
                          latencyBlocks: i18n.fmt.number(order.latencyBlocks),
                        })
                      : ''}
                  </div>
                </div>
                <div>
                  <span className="text-content-tertiary">{i18n.t('transaction.settlementOracleMark')}</span>
                  <div className="mt-1 font-mono text-content-primary">
                    {order.oraclePrice ? (
                      <OraclePriceLink updateId={oracleUpdateId}>
                        {i18n.fmt.formatPrice(order.oraclePrice)}
                        {isConcreteOracleUpdateId(oracleUpdateId) ? ' →' : ''}
                      </OraclePriceLink>
                    ) : order.oracleFrozen ? (
                      <span className="text-brand-yellow">{i18n.t('analytics.oracleFrozen')}</span>
                    ) : (
                      '—'
                    )}
                  </div>
                </div>
                <div>
                  <span className="text-content-tertiary">{i18n.t('transaction.collateralDisposition')}</span>
                  <div className="mt-1 font-mono text-neutral-info">
                    {i18n.t('transaction.noPositionChangeMarginUnlocked')}
                  </div>
                </div>
              </div>
            </Panel>
          )
        })}
      </div>
    </section>
  )
}
