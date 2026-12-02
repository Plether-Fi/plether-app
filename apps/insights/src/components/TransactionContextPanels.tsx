import type { ReactNode } from 'react'
import { Link } from 'react-router-dom'
import {
  formatDurationCompact,
  formatVaultShares,
  isConcreteOracleUpdateId,
  type CommittedOrderRecord,
  type FinalizedOrderRecord,
  type TxLpVaultActionRecord,
  type TxProtectionActionRecord,
  type TxSponsoredOperationRecord,
} from '../api'
import { formatAssets, formatPrice, formatUtc, shortAddress } from '../utils/format'
import { AddressAvatar } from './AddressAvatar'
import { OraclePriceLink } from './OraclePriceLink'
import { OrderProtectionsChecklistPanel } from './OrderProtectionsChecklist'
import { RevertReasonSummary } from './RevertReasonSummary'
import { StatusPill, type StatusTone } from './StatusPill'
import { TxHashLink } from './TxHashLink'
import { Panel } from './ui'

function DetailRow({ label, children }: { label: string; children: ReactNode }) {
  return (
    <div className="flex items-start justify-between gap-4 border-b border-brand-border/15 py-2.5 last:border-0">
      <dt className="text-content-secondary">{label}</dt>
      <dd className="min-w-0 text-right tabular-nums [overflow-wrap:anywhere]">{children}</dd>
    </div>
  )
}

function orderStatusTone(status: string): StatusTone {
  const lower = status.toLowerCase()
  if (lower === 'executed') return 'ready'
  if (lower === 'committed' || lower === 'pending') return 'live'
  if (lower === 'expired' || lower === 'cancelled') return 'degraded'
  if (lower === 'failed' || lower === 'reverted') return 'blocked'
  return 'unknown'
}

function formatGasEthWei(wei: string | null | undefined): string {
  if (wei == null || !/^\d+$/.test(wei)) return '—'
  const raw = BigInt(wei)
  if (raw === 0n) return '0.000000 ETH'
  const divisor = 10n ** 12n // 6 decimal places
  const scaled = (raw + divisor / 2n) / divisor
  if (scaled === 0n) return '<0.000001 ETH'
  const whole = scaled / 1_000_000n
  const frac = (scaled % 1_000_000n).toString().padStart(6, '0')
  return `${whole.toLocaleString('en-US')}.${frac} ETH`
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
  if (orders.length === 0) return null

  const firstProtected = orders.find((o) => o.orderProtections != null)

  return (
    <section aria-labelledby="tx-committed-orders-title" className="space-y-4">
      <div className="flex flex-wrap items-center justify-between gap-2">
        <div>
          <h2
            id="tx-committed-orders-title"
            className="text-lg font-semibold text-content-primary"
          >
            {orders.length === 1
              ? `Order committed (#${orders[0].orderId})`
              : `Orders committed (${String(orders.length)})`}
          </h2>
          <p className="mt-0.5 text-xs text-content-tertiary">
            OrderRouter commitment intent, downstream finalization trace, and V3 execution bounds
          </p>
        </div>
        <StatusPill
          tone={orderStatusTone(orders[0].terminalStatus)}
          label={
            orders.length === 1
              ? orders[0].terminalStatus
              : `${String(orders.filter((o) => o.terminalStatus === 'Executed').length)}/${String(orders.length)} executed`
          }
        />
      </div>

      <div className="space-y-4">
        {orders.map((order) => {
          const reason = order.failedConstraint ?? order.failureReason ?? order.terminalReason
          return (
            <Panel key={order.orderId} className="overflow-hidden">
              <div className="flex flex-wrap items-center justify-between gap-3 border-b border-brand-border/20 bg-app-bg/40 px-5 py-3.5">
                <div className="flex flex-wrap items-center gap-2.5">
                  <span className="font-mono text-sm font-bold text-content-primary">
                    Order #{order.orderId}
                  </span>
                  {order.side ? (
                    <span
                      className={`font-mono text-xs font-semibold uppercase ${
                        order.side === 'long'
                          ? 'text-positive'
                          : order.side === 'short'
                            ? 'text-brand-orange'
                            : 'text-content-secondary'
                      }`}
                    >
                      {order.side} · plDXY-PERP
                    </span>
                  ) : null}
                  {order.executionMode ? (
                    <span className="border border-brand-border/25 bg-app-bg/60 px-2 py-0.5 font-mono text-[11px] text-content-secondary">
                      {order.executionMode}
                    </span>
                  ) : null}
                </div>
                <StatusPill tone={orderStatusTone(order.terminalStatus)} label={order.terminalStatus} />
              </div>

              <div className="grid gap-4 p-5 sm:grid-cols-2 lg:grid-cols-4">
                <div>
                  <p className="text-xs text-content-tertiary">Trading Account</p>
                  <div className="mt-1 font-mono text-sm">
                    {order.account ? (
                      <Link
                        to={`/wallets/${order.account.toLowerCase()}`}
                        className="inline-flex items-center gap-1.5 text-brand-peach hover:underline"
                      >
                        <AddressAvatar address={order.account} size={16} />
                        {shortAddress(order.account)}
                      </Link>
                    ) : (
                      '—'
                    )}
                  </div>
                </div>

                <div>
                  <p className="text-xs text-content-tertiary">Finalization Tx</p>
                  <div className="mt-1 font-mono text-sm">
                    {order.terminalTxHash ? (
                      <TxHashLink txHash={order.terminalTxHash} />
                    ) : (
                      <span className="text-content-tertiary">Pending finalization</span>
                    )}
                  </div>
                  {order.terminalAt ? (
                    <p className="mt-0.5 font-mono text-[11px] text-content-tertiary">
                      {formatUtc(order.terminalAt)}
                    </p>
                  ) : null}
                </div>

                <div>
                  <p className="text-xs text-content-tertiary">Commit → Finalize</p>
                  <p className="mt-1 font-mono text-sm font-semibold tabular-nums text-content-primary">
                    {order.latencySeconds != null
                      ? formatDurationCompact(order.latencySeconds)
                      : '—'}
                    {order.latencyBlocks != null ? (
                      <span className="ml-1.5 text-xs font-normal text-content-tertiary">
                        (+{order.latencyBlocks.toLocaleString('en-US')} blk)
                      </span>
                    ) : null}
                  </p>
                  {reason && order.terminalStatus !== 'Executed' ? (
                    <p className="mt-0.5 font-mono text-[11px] text-brand-yellow">{reason}</p>
                  ) : null}
                </div>

                <div>
                  <p className="text-xs text-content-tertiary">Settlement Price</p>
                  <p className="mt-1 font-mono text-sm font-semibold tabular-nums text-content-primary">
                    {order.executionPrice ? formatPrice(order.executionPrice) : '—'}
                  </p>
                  {order.oraclePrice ? (
                    <p className="mt-0.5 font-mono text-[11px] text-content-tertiary">
                      Oracle{' '}
                      <OraclePriceLink updateId={order.oracleUpdateId}>
                        {formatPrice(order.oraclePrice)}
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

function protectionEventLabel(eventName: string): { label: string; tone: StatusTone } {
  switch (eventName) {
    case 'PositionProtectionCreated':
      return { label: 'Protection Armed', tone: 'ready' }
    case 'PositionProtectionUpdated':
      return { label: 'Protection Updated', tone: 'live' }
    case 'PositionProtectionTriggered':
      return { label: 'Protection Triggered', tone: 'blocked' }
    case 'PositionProtectionCancelled':
      return { label: 'Protection Cancelled', tone: 'degraded' }
    case 'PositionProtectionExpired':
      return { label: 'Protection Expired', tone: 'degraded' }
    default:
      return { label: eventName, tone: 'unknown' }
  }
}

/**
 * 3. TP/SL Protection Actions Panel — renders visual SL / Entry / TP ladder,
 * trigger oracle link, keeper bounty, and origin/close order navigation.
 */
export function TxProtectionActionsPanel({
  actions,
}: {
  actions: TxProtectionActionRecord[]
}) {
  if (actions.length === 0) return null

  return (
    <section aria-labelledby="tx-protection-actions-title" className="space-y-4">
      <div className="flex flex-wrap items-center justify-between gap-2">
        <div>
          <h2
            id="tx-protection-actions-title"
            className="text-lg font-semibold text-content-primary"
          >
            TP/SL Position Protection{actions.length > 1 ? ` (${String(actions.length)})` : ''}
          </h2>
          <p className="mt-0.5 text-xs text-content-tertiary">
            PositionProtectionBook triggers, price ladder levels, keeper trigger bounty, and linked
            orders
          </p>
        </div>
        <StatusPill
          tone={protectionEventLabel(actions[0].eventName).tone}
          label={protectionEventLabel(actions[0].eventName).label}
        />
      </div>

      <div className="space-y-4">
        {actions.map((act) => {
          const meta = protectionEventLabel(act.eventName)
          const triggeredLegLower = act.triggeredLeg?.toLowerCase() ?? ''
          const tpTriggered =
            triggeredLegLower.includes('take') || triggeredLegLower === 'tp'
          const slTriggered =
            triggeredLegLower.includes('stop') || triggeredLegLower === 'sl'

          return (
            <Panel key={`${String(act.logIndex)}-${act.protectionId}`} className="overflow-hidden">
              <div className="flex flex-wrap items-center justify-between gap-3 border-b border-brand-border/20 bg-app-bg/40 px-5 py-3.5">
                <div className="flex flex-wrap items-center gap-2.5">
                  <span className="font-mono text-sm font-bold text-content-primary">
                    Protection #{act.protectionId}
                  </span>
                  <StatusPill tone={meta.tone} label={meta.label} />
                  {act.parentSide ? (
                    <span
                      className={`font-mono text-xs font-semibold uppercase ${
                        act.parentSide === 'long'
                          ? 'text-positive'
                          : act.parentSide === 'short'
                            ? 'text-brand-orange'
                            : 'text-content-secondary'
                      }`}
                    >
                      {act.parentSide} · plDXY-PERP
                    </span>
                  ) : null}
                  {act.triggeredLeg ? (
                    <span className="border border-brand-orange/45 bg-brand-orange/15 px-2 py-0.5 font-mono text-[11px] font-semibold uppercase text-brand-peach">
                      Triggered: {act.triggeredLeg}
                    </span>
                  ) : null}
                </div>
                <span className="font-mono text-xs text-content-tertiary">
                  Log #{act.logIndex} · Status: {act.status}
                </span>
              </div>

              {/* Price Ladder: Stop Loss | Entry Mark | Take Profit */}
              <div className="grid gap-3 border-b border-brand-border/20 bg-app-bg/25 p-5 sm:grid-cols-3">
                <div
                  className={`border p-3.5 ${
                    slTriggered
                      ? 'border-brand-orange bg-brand-orange/15'
                      : 'border-brand-border/25 bg-app-bg/60'
                  }`}
                >
                  <div className="flex items-center justify-between gap-2">
                    <span className="text-[11px] font-semibold uppercase tracking-[0.12em] text-content-tertiary">
                      Stop Loss Trigger
                    </span>
                    {slTriggered ? (
                      <span className="font-mono text-[10px] font-semibold uppercase text-brand-orange">
                        HIT
                      </span>
                    ) : null}
                  </div>
                  <p className="mt-1.5 font-mono text-lg font-bold tabular-nums text-brand-orange">
                    {act.stopLossTriggerPrice ? formatPrice(act.stopLossTriggerPrice) : 'Not set'}
                  </p>
                </div>

                <div className="border border-brand-border/25 bg-app-bg/60 p-3.5">
                  <span className="text-[11px] font-semibold uppercase tracking-[0.12em] text-content-tertiary">
                    {act.triggerMarkPrice ? 'Trigger Oracle Mark' : 'Parent Entry Mark'}
                  </span>
                  <p className="mt-1.5 font-mono text-lg font-bold tabular-nums text-content-primary">
                    {act.triggerMarkPrice ? (
                      <OraclePriceLink updateId={act.triggerOracleUpdateId}>
                        {formatPrice(act.triggerMarkPrice)}
                        {isConcreteOracleUpdateId(act.triggerOracleUpdateId) ? ' →' : ''}
                      </OraclePriceLink>
                    ) : act.parentEntryPrice ? (
                      formatPrice(act.parentEntryPrice)
                    ) : (
                      '—'
                    )}
                  </p>
                  {act.triggerMarkPrice && act.parentEntryPrice ? (
                    <p className="mt-0.5 font-mono text-[11px] text-content-tertiary">
                      Entry {formatPrice(act.parentEntryPrice)}
                    </p>
                  ) : null}
                </div>

                <div
                  className={`border p-3.5 ${
                    tpTriggered
                      ? 'border-positive bg-positive/15'
                      : 'border-brand-border/25 bg-app-bg/60'
                  }`}
                >
                  <div className="flex items-center justify-between gap-2">
                    <span className="text-[11px] font-semibold uppercase tracking-[0.12em] text-content-tertiary">
                      Take Profit Trigger
                    </span>
                    {tpTriggered ? (
                      <span className="font-mono text-[10px] font-semibold uppercase text-positive">
                        HIT
                      </span>
                    ) : null}
                  </div>
                  <p className="mt-1.5 font-mono text-lg font-bold tabular-nums text-positive">
                    {act.takeProfitTriggerPrice
                      ? formatPrice(act.takeProfitTriggerPrice)
                      : 'Not set'}
                  </p>
                </div>
              </div>

              <div className="grid gap-4 p-5 sm:grid-cols-2 lg:grid-cols-4 text-xs">
                <div>
                  <p className="text-content-tertiary">Trading Account</p>
                  <div className="mt-1 font-mono text-sm">
                    <Link
                      to={`/wallets/${act.account.toLowerCase()}`}
                      className="inline-flex items-center gap-1.5 text-brand-peach hover:underline"
                    >
                      <AddressAvatar address={act.account} size={16} />
                      {shortAddress(act.account)}
                    </Link>
                  </div>
                </div>

                <div>
                  <p className="text-content-tertiary">Parent Position Open</p>
                  <div className="mt-1 font-mono text-sm text-content-primary">
                    {act.parentOrderTxHash ? (
                      <Link
                        to={`/tx/${act.parentOrderTxHash.toLowerCase()}`}
                        className="text-brand-peach hover:underline"
                      >
                        {act.parentOrderId
                          ? `Order #${act.parentOrderId}`
                          : shortAddress(act.parentOrderTxHash)}
                      </Link>
                    ) : act.parentOrderId ? (
                      `Order #${act.parentOrderId}`
                    ) : (
                      '—'
                    )}
                  </div>
                </div>

                <div>
                  <p className="text-content-tertiary">Triggered Close Order</p>
                  <div className="mt-1 font-mono text-sm text-content-primary">
                    {act.linkedOrderTxHash ? (
                      <Link
                        to={`/tx/${act.linkedOrderTxHash.toLowerCase()}`}
                        className="text-brand-peach hover:underline"
                      >
                        {act.linkedOrderId
                          ? `Order #${act.linkedOrderId}`
                          : shortAddress(act.linkedOrderTxHash)}
                      </Link>
                    ) : act.linkedOrderId ? (
                      `Order #${act.linkedOrderId}`
                    ) : (
                      '—'
                    )}
                  </div>
                  {act.linkedOrderStatus ? (
                    <p className="mt-0.5 font-mono text-[11px] text-content-tertiary">
                      {act.linkedOrderStatus}
                      {act.linkedExecutionPrice
                        ? ` @ ${formatPrice(act.linkedExecutionPrice)}`
                        : ''}
                    </p>
                  ) : null}
                </div>

                <div>
                  <p className="text-content-tertiary">Keeper Trigger Bounty</p>
                  <p className="mt-1 font-mono text-sm font-semibold tabular-nums text-content-primary">
                    {act.triggerBountyAssets ? formatAssets(act.triggerBountyAssets) : '—'}
                  </p>
                  {act.triggerPublishTime ? (
                    <p className="mt-0.5 font-mono text-[11px] text-content-tertiary">
                      Oracle {formatUtc(act.triggerPublishTime)}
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

function lpActionMeta(kind: TxLpVaultActionRecord['actionKind']): {
  label: string
  tone: StatusTone
} {
  switch (kind) {
    case 'deposit_request':
      return { label: 'Deposit Request', tone: 'ready' }
    case 'redeem_request':
      return { label: 'Redeem Request', tone: 'degraded' }
    case 'shares_minted':
      return { label: 'Shares Minted', tone: 'live' }
    case 'shares_burned':
      return { label: 'Shares Burned', tone: 'degraded' }
    case 'share_transfer':
      return { label: 'Share Transfer', tone: 'unknown' }
  }
}

function trancheBadgeClass(tranche: TxLpVaultActionRecord['tranche']): string {
  if (tranche === 'senior') {
    return 'border-positive/40 bg-positive/10 text-positive'
  }
  if (tranche === 'junior') {
    return 'border-brand-orange/45 bg-brand-orange/15 text-brand-peach'
  }
  return 'border-brand-border/35 bg-app-bg/60 text-content-secondary'
}

/**
 * 4. LP Vault Activity Panel — human-readable Senior/Junior ERC-7540 vault
 * requests and share mint/burn/transfer flows.
 */
export function LpVaultActivityPanel({ actions }: { actions: TxLpVaultActionRecord[] }) {
  if (actions.length === 0) return null

  return (
    <section aria-labelledby="tx-lp-vault-activity-title" className="space-y-4">
      <div className="flex flex-wrap items-center justify-between gap-2">
        <div>
          <h2
            id="tx-lp-vault-activity-title"
            className="text-lg font-semibold text-content-primary"
          >
            LP Vault Activity ({actions.length})
          </h2>
          <p className="mt-0.5 text-xs text-content-tertiary">
            Senior and Junior HousePool ERC-7540 deposit/redeem requests and tranche share flows
          </p>
        </div>
        <Link
          to="/liquidity"
          className="font-mono text-xs font-semibold text-brand-peach hover:underline"
        >
          Open HousePool liquidity →
        </Link>
      </div>

      <div className="grid gap-4 md:grid-cols-2">
        {actions.map((act) => {
          const meta = lpActionMeta(act.actionKind)
          const numericEpoch =
            act.requestId != null && /^\d+$/.test(act.requestId) ? Number(act.requestId) : null
          return (
            <Panel key={`${String(act.logIndex)}-${act.eventName}`} className="p-5 space-y-4">
              <div className="flex flex-wrap items-center justify-between gap-2">
                <div className="flex flex-wrap items-center gap-2">
                  <span
                    className={`border px-2 py-0.5 font-mono text-[11px] font-semibold uppercase ${trancheBadgeClass(act.tranche)}`}
                  >
                    {act.tranche === 'unknown' ? 'Vault' : `${act.tranche} Tranche`}
                  </span>
                  <StatusPill tone={meta.tone} label={meta.label} />
                </div>
                <span className="font-mono text-xs text-content-tertiary">
                  Log #{act.logIndex}
                </span>
              </div>

              <div>
                <p className="text-xs text-content-tertiary">
                  {act.assetsAmount != null ? 'USDG Assets' : 'Tranche Shares'}
                </p>
                <p className="mt-1 font-mono text-2xl font-bold tabular-nums text-content-primary">
                  {act.assetsAmount != null
                    ? formatAssets(act.assetsAmount)
                    : act.sharesAmount != null
                      ? formatVaultShares(act.sharesAmount)
                      : '—'}
                </p>
              </div>

              <dl className="border-t border-brand-border/20 pt-3 text-xs">
                {act.requestId ? (
                  <DetailRow label="Request / Epoch ID">
                    {numericEpoch != null && numericEpoch > 0 ? (
                      <Link
                        to={`/liquidity/epochs/${String(numericEpoch)}`}
                        className="font-mono text-brand-peach hover:underline"
                      >
                        Epoch #{numericEpoch.toLocaleString('en-US')} →
                      </Link>
                    ) : (
                      <span className="font-mono">#{act.requestId}</span>
                    )}
                  </DetailRow>
                ) : null}
                {act.owner ? (
                  <DetailRow label="LP Account">
                    <Link
                      to={`/wallets/${act.owner.toLowerCase()}`}
                      className="inline-flex items-center gap-1.5 font-mono text-brand-peach hover:underline"
                    >
                      <AddressAvatar address={act.owner} size={15} />
                      {shortAddress(act.owner)}
                    </Link>
                  </DetailRow>
                ) : null}
                {act.controller && act.controller.toLowerCase() !== act.owner?.toLowerCase() ? (
                  <DetailRow label="Controller">
                    <Link
                      to={`/wallets/${act.controller.toLowerCase()}`}
                      className="font-mono text-brand-peach hover:underline"
                    >
                      {shortAddress(act.controller)}
                    </Link>
                  </DetailRow>
                ) : null}
                {act.actionKind === 'share_transfer' && act.from && act.to ? (
                  <DetailRow label="Transfer route">
                    <span className="font-mono">
                      {shortAddress(act.from)} → {shortAddress(act.to)}
                    </span>
                  </DetailRow>
                ) : null}
                <DetailRow label="Vault contract">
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
          <h2 className="text-sm font-semibold uppercase tracking-[0.14em] text-brand-peach">
            Sponsored UserOperation
          </h2>
          <p className="mt-0.5 text-xs text-content-tertiary">
            ERC-4337 paymaster gas sponsorship budget, actual gas settled on Arbitrum, and UserOp
            audit link
          </p>
        </div>
        <StatusPill
          tone={op.success ? 'live' : 'blocked'}
          label={
            op.finality === 'observed'
              ? op.success
                ? 'Included (awaiting finality)'
                : 'Reverted (awaiting finality)'
              : op.success
                ? 'Succeeded'
                : 'Reverted'
          }
        />
      </div>

      <div className="grid gap-4 sm:grid-cols-3">
        <div className="border border-brand-border/25 bg-app-bg/60 p-3.5">
          <p className="text-[11px] uppercase tracking-[0.1em] text-content-tertiary">
            Actual Gas Paid
          </p>
          <p className="mt-1 font-mono text-base font-bold tabular-nums text-content-primary">
            {formatGasEthWei(op.actualGasCostWei)}
          </p>
          <p className="mt-0.5 font-mono text-[11px] text-content-tertiary">
            Sponsored by Plether Paymaster
          </p>
        </div>

        <div className="border border-brand-border/25 bg-app-bg/60 p-3.5">
          <p className="text-[11px] uppercase tracking-[0.1em] text-content-tertiary">
            Authorized Gas Cap
          </p>
          <p className="mt-1 font-mono text-base font-bold tabular-nums text-content-primary">
            {formatGasEthWei(op.maxCostWei)}
          </p>
          <p className="mt-0.5 font-mono text-[11px] text-content-tertiary">
            {savedWei != null ? `Unused headroom: ${formatGasEthWei(savedWei)}` : 'Max signed cost'}
          </p>
        </div>

        <div className="border border-brand-border/25 bg-app-bg/60 p-3.5">
          <div className="flex items-center justify-between gap-2">
            <p className="text-[11px] uppercase tracking-[0.1em] text-content-tertiary">
              Budget Utilization
            </p>
            <span className="font-mono text-xs font-semibold tabular-nums text-brand-peach">
              {utilPct != null ? `${utilPct.toFixed(1)}%` : '—'}
            </span>
          </div>
          <div className="mt-2.5 h-2 w-full overflow-hidden bg-brand-border/20">
            <div
              className={`h-full ${
                clampedPct != null && clampedPct > 90 ? 'bg-brand-orange' : 'bg-positive'
              }`}
              style={{ width: `${String(clampedPct ?? 0)}%` }}
            />
          </div>
          <p className="mt-1.5 font-mono text-[11px] text-content-tertiary">
            Settled {formatUtc(op.occurredAt)}
          </p>
        </div>
      </div>

      <dl className="border-t border-brand-border/20 pt-2 text-xs">
        <DetailRow label="UserOperation hash">
          <Link
            to={`/sponsored?op=${encodeURIComponent(op.userOpHash)}`}
            className="font-mono text-brand-peach hover:underline"
            title={op.userOpHash}
          >
            {shortAddress(op.userOpHash)} →
          </Link>
        </DetailRow>
        <DetailRow label="Trading Account">
          <Link
            to={`/wallets/${op.sender.toLowerCase()}`}
            className="inline-flex items-center gap-1.5 font-mono text-brand-peach hover:underline"
          >
            <AddressAvatar address={op.sender} size={16} />
            {shortAddress(op.sender)}
          </Link>
        </DetailRow>
        {!op.success && (op.revertMessage || op.contractError || op.revertSelector) ? (
          <DetailRow label="Onchain revert">
            <div className="inline-block text-left">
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

function explainOrderFailure(order: FinalizedOrderRecord): {
  headline: string
  explanation: string
} {
  const code = (
    order.failedConstraint ??
    order.failureReason ??
    order.terminalReason ??
    order.terminalStatus
  )
    .trim()
    .toUpperCase()

  if (code.includes('FROZEN')) {
    return {
      headline: 'Oracle feed was frozen during the execution window',
      explanation:
        'The Pyth basket feed was paused or stale when the keeper attempted settlement, so the contract rejected execution to protect against stale fills.',
    }
  }
  if (code.includes('SLIPPAGE') || code.includes('PRICE') || code.includes('LIMIT')) {
    return {
      headline: 'Oracle mark breached the order price or slippage bound',
      explanation:
        'The verified plDXY oracle price moved outside the trader-signed acceptable price range before finalization, so the order did not fill.',
    }
  }
  if (code.includes('TTL') || code.includes('EXPIR')) {
    return {
      headline: 'Order execution window (TTL) expired before settlement',
      explanation:
        'No valid oracle update satisfied the order bounds before its expiration deadline. Reserved margin and execution bounty are returned to the Trading Account.',
    }
  }
  if (code.includes('NOTIONAL') || code.includes('OI') || code.includes('CAP') || code.includes('LIQUIDITY')) {
    return {
      headline: 'Protocol exposure or HousePool risk limit blocked execution',
      explanation:
        'Executing this order would have exceeded the market open-interest, pool utilization, or per-order notional cap at settlement time.',
    }
  }
  if (code.includes('MARGIN') || code.includes('BALANCE') || code.includes('COLLATERAL')) {
    return {
      headline: 'Insufficient free margin or equity at finalization',
      explanation:
        'Account margin available at the settlement oracle mark could not satisfy the initial margin and fee requirement.',
    }
  }
  return {
    headline: `Order terminated without fill (${order.terminalStatus})`,
    explanation:
      'On-chain finalization did not execute a position change. Any reserved order margin is unlocked back to the Trading Account free balance.',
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
  const failedOrders = finalizedOrders.filter(
    (o) => o.terminalStatus.toLowerCase() !== 'executed',
  )
  if (failedOrders.length === 0) return null

  return (
    <section aria-labelledby="tx-order-failure-diagnosis-title" className="space-y-3">
      <div className="flex flex-wrap items-center justify-between gap-2">
        <div>
          <h2
            id="tx-order-failure-diagnosis-title"
            className="text-lg font-semibold text-content-primary"
          >
            {failedOrders.length === 1
              ? `Why Order #${failedOrders[0].orderId} did not fill`
              : `Non-filled order diagnosis (${String(failedOrders.length)} orders)`}
          </h2>
          <p className="mt-0.5 text-xs text-content-tertiary">
            On-chain rejection constraint, oracle window state, and collateral refund status
          </p>
        </div>
        <StatusPill
          tone={
            failedOrders.some((o) => o.terminalStatus.toLowerCase() === 'failed')
              ? 'blocked'
              : 'degraded'
          }
          label={`${String(failedOrders.length)} non-filled`}
        />
      </div>

      <div className="space-y-3">
        {failedOrders.map((order) => {
          const { headline, explanation } = explainOrderFailure(order)
          const rawCode =
            order.failedConstraint ?? order.failureReason ?? order.terminalReason ?? null
          const oracleUpdateId = order.oracleUpdateId ?? fallbackOracleUpdateId ?? null

          return (
            <Panel
              key={order.orderId}
              className="border-brand-yellow/35 bg-brand-yellow/[0.04] p-5 space-y-3"
            >
              <div className="flex flex-wrap items-start justify-between gap-3">
                <div className="space-y-1">
                  <div className="flex flex-wrap items-center gap-2">
                    <span className="font-mono text-sm font-bold text-content-primary">
                      Order #{order.orderId}
                    </span>
                    <StatusPill
                      tone={orderStatusTone(order.terminalStatus)}
                      label={order.terminalStatus}
                    />
                    {rawCode ? (
                      <span className="border border-brand-yellow/40 bg-brand-yellow/10 px-2 py-0.5 font-mono text-[11px] font-semibold text-brand-yellow">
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
                  <span className="text-content-tertiary">Commit Tx</span>
                  <div className="mt-1 font-mono">
                    {order.commitTxHash ? <TxHashLink txHash={order.commitTxHash} /> : '—'}
                  </div>
                </div>
                <div>
                  <span className="text-content-tertiary">Elapsed Until Terminal</span>
                  <div className="mt-1 font-mono text-content-primary">
                    {order.latencySeconds != null
                      ? formatDurationCompact(order.latencySeconds)
                      : '—'}
                    {order.latencyBlocks != null
                      ? ` (+${order.latencyBlocks.toLocaleString('en-US')} blk)`
                      : ''}
                  </div>
                </div>
                <div>
                  <span className="text-content-tertiary">Settlement Oracle Mark</span>
                  <div className="mt-1 font-mono text-content-primary">
                    {order.oraclePrice ? (
                      <OraclePriceLink updateId={oracleUpdateId}>
                        {formatPrice(order.oraclePrice)}
                        {isConcreteOracleUpdateId(oracleUpdateId) ? ' →' : ''}
                      </OraclePriceLink>
                    ) : order.oracleFrozen ? (
                      <span className="text-brand-yellow">Oracle frozen</span>
                    ) : (
                      '—'
                    )}
                  </div>
                </div>
                <div>
                  <span className="text-content-tertiary">Collateral Disposition</span>
                  <div className="mt-1 font-mono text-positive">
                    No position change · margin unlocked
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
