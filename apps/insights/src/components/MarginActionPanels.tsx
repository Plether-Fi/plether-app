import type { ReactNode } from 'react'
import { Link } from 'react-router-dom'
import {
  formatDurationCompact,
  formatPlxyQuantity,
  positionPath,
  type AddMarginContext,
  type ExpiredOrderCleanupContext,
  type FundingActionContext,
  type ProtocolTradeRecord,
} from '../api'
import { formatAssets, formatPrice, formatSignedAssets, formatUtc, shortAddress } from '../utils/format'
import { AddressAvatar } from './AddressAvatar'
import { StatusPill } from './StatusPill'
import { ExactUsdgAmount } from './TradeBreakdown'
import { TxHashLink } from './TxHashLink'
import { Panel } from './ui'

function unsigned(value: string | null | undefined): bigint | null {
  return value != null && /^\d+$/.test(value) ? BigInt(value) : null
}

function signedBigInt(value: string | null | undefined): bigint | null {
  return value != null && /^-?\d+$/.test(value) ? BigInt(value) : null
}

function formatLeverageX100(x100: number | null | undefined): string {
  if (x100 == null || !Number.isFinite(x100) || x100 <= 0) return '—'
  const val = x100 / 100
  return `${val.toFixed(val >= 100 ? 1 : 2)}×`
}

function bufferTone(bps: number | null | undefined): string {
  if (!bps) return 'text-content-primary'
  return bps > 0 ? 'text-positive' : 'text-negative'
}

function formatBufferBps(bps: number | null | undefined, signed = false): string {
  if (bps == null || !Number.isFinite(bps)) return '—'
  const sign = signed && bps > 0 ? '+' : ''
  const pct = (bps / 100).toFixed(2)
  return `${sign}${pct}% (${sign}${String(bps)} bps)`
}

function DetailRow({ label, children }: { label: string; children: ReactNode }) {
  return (
    <div className="flex items-start justify-between gap-4 border-b border-brand-border/15 py-2.5 last:border-0">
      <dt className="text-content-secondary">{label}</dt>
      <dd className="min-w-0 text-right tabular-nums [overflow-wrap:anywhere]">{children}</dd>
    </div>
  )
}

/**
 * Replaces the trade-execution hero panel for non-trade account activities
 * (Add margin, Deposit, Withdraw, Cleaned up expired order) so they never show
 * misleading "Executed Exposure" or "Execution Price: Unavailable".
 */
export function MarginActionHeroPanel({ event }: { event: ProtocolTradeRecord }) {
  const lower = event.activityType.toLowerCase()
  const action = event.marginAction ?? null

  if (lower === 'add margin') {
    const ctx: AddMarginContext | null = action?.kind === 'add_margin' ? action : null
    const addedRaw = ctx?.addedMarginAssets ?? event.amountAssets ?? null
    return (
      <Panel className="overflow-hidden">
        <div className="flex flex-wrap items-end justify-between gap-4 p-4 sm:p-6">
          <div>
            <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
              Margin Collateral Added
            </p>
            <p className="mt-1 font-mono text-3xl font-bold tracking-tight tabular-nums text-content-primary sm:text-4xl">
              {addedRaw ? formatSignedAssets(addedRaw) : 'Unavailable'}
            </p>
            <p className="mt-1 font-mono text-xs text-content-tertiary">
              {ctx
                ? `Active position margin: ${formatAssets(ctx.marginBeforeAssets)} → ${formatAssets(ctx.marginAfterAssets)}`
                : 'Transferred from free balance to locked position margin'}
            </p>
          </div>
          {ctx ? (
            <div className="text-left font-mono sm:text-right">
              <p className="text-xs text-content-tertiary">Effective Leverage</p>
              <p className="mt-1 text-2xl font-bold tabular-nums text-content-primary">
                <span>{formatLeverageX100(ctx.leverageBeforeX100)}</span>
                <span className="mx-2 text-base text-content-tertiary">→</span>
                <span className="text-neutral-info">{formatLeverageX100(ctx.leverageAfterX100)}</span>
              </p>
              <p className="mt-0.5 text-xs text-content-tertiary">
                {ctx.side.toUpperCase()} · {formatAssets(ctx.entryNotionalAssets)} notional
              </p>
            </div>
          ) : null}
        </div>

        <dl className="grid grid-cols-1 divide-y divide-brand-border/15 border-t border-brand-border/20 bg-app-bg/35 sm:grid-cols-2 sm:divide-x sm:divide-y-0">
          <div className="px-4 py-3 sm:px-6">
            <dt className="text-xs text-content-tertiary">Liquidation Price Shift</dt>
            <dd className="mt-1 font-mono text-xl font-bold tabular-nums text-content-primary">
              {ctx?.liquidationPriceBefore && ctx.liquidationPriceAfter ? (
                <>
                  <span>{formatPrice(ctx.liquidationPriceBefore)}</span>
                  <span className="mx-2 text-sm text-content-tertiary">→</span>
                  <span className="text-neutral-info">{formatPrice(ctx.liquidationPriceAfter)}</span>
                </>
              ) : (
                '—'
              )}
            </dd>
            <p className="mt-0.5 font-mono text-xs text-content-tertiary">
              {ctx?.entryPrice
                ? `Entry mark ${formatPrice(ctx.entryPrice)} · ${formatPlxyQuantity(ctx.positionSize)}`
                : 'Estimated maintenance threshold'}
            </p>
          </div>

          <div className="px-4 py-3 sm:px-6">
            <dt className="text-xs text-content-tertiary">Safety Buffer Gained</dt>
            <dd className={`mt-1 font-mono text-xl font-bold tabular-nums ${bufferTone(ctx?.liquidationBufferGainedBps)}`}>
              {ctx?.liquidationBufferGainedBps != null
                ? formatBufferBps(ctx.liquidationBufferGainedBps, true)
                : '—'}
            </dd>
            <p className="mt-0.5 font-mono text-xs text-content-tertiary">
              {ctx?.liquidationBufferBeforeBps != null && ctx.liquidationBufferAfterBps != null
                ? `Distance from entry: ${formatBufferBps(ctx.liquidationBufferBeforeBps)} → ${formatBufferBps(ctx.liquidationBufferAfterBps)}`
                : 'Additional liquidation headroom added'}
            </p>
          </div>
        </dl>
      </Panel>
    )
  }

  if (lower === 'deposit' || lower === 'withdraw') {
    const ctx: FundingActionContext | null = action?.kind === 'funding' ? action : null
    const isDeposit = lower === 'deposit'
    const amountRaw = ctx?.amountAssets ?? event.amountAssets ?? null
    const signedDisplay =
      amountRaw != null && /^\d+$/.test(amountRaw)
        ? isDeposit
          ? `+${formatAssets(amountRaw)}`
          : `-${formatAssets(amountRaw)}`
        : formatAssets(amountRaw)
    const isSponsoredPayer =
      ctx?.payer != null && ctx.payer.toLowerCase() !== event.account.toLowerCase()

    return (
      <Panel className="overflow-hidden">
        <div className="flex flex-wrap items-end justify-between gap-4 p-4 sm:p-6">
          <div>
            <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
              {isDeposit ? 'Clearinghouse Deposit' : 'Clearinghouse Withdrawal'}
            </p>
            <p
              className={`mt-1 font-mono text-3xl font-bold tracking-tight tabular-nums sm:text-4xl ${
                isDeposit ? 'text-chart-blue' : 'text-chart-violet'
              }`}
            >
              {signedDisplay}
            </p>
            <p className="mt-1 font-mono text-xs text-content-tertiary">
              {isDeposit
                ? isSponsoredPayer
                  ? `Credited via DepositFor from ${shortAddress(ctx.payer ?? '')}`
                  : 'Credited to Trading Account free margin balance'
                : 'Transferred from MarginClearinghouse to wallet'}
            </p>
          </div>

          <div className="text-left font-mono sm:text-right">
            <p className="text-xs text-content-tertiary">Net Deposits Through Tx</p>
            <p className="mt-1 text-2xl font-bold tabular-nums text-content-primary">
              {ctx ? formatSignedAssets(ctx.netDepositsThroughTxAssets) : '—'}
            </p>
            <p className="mt-0.5 text-xs text-content-tertiary">
              {ctx
                ? `${String(ctx.fundingTxCount)} cumulative funding ${ctx.fundingTxCount === 1 ? 'event' : 'events'}`
                : 'USDG settlement collateral'}
            </p>
          </div>
        </div>

        {ctx ? (
          <dl className="grid grid-cols-1 divide-y divide-brand-border/15 border-t border-brand-border/20 bg-app-bg/35 sm:grid-cols-2 sm:divide-x sm:divide-y-0">
            <div className="px-4 py-3 sm:px-6">
              <dt className="text-xs text-content-tertiary">Cumulative Deposits</dt>
              <dd className="mt-1 font-mono text-xl font-bold tabular-nums text-content-primary">
                {formatAssets(ctx.totalDepositsThroughTxAssets)}
              </dd>
              <p className="mt-0.5 font-mono text-xs text-content-tertiary">
                Total USDG deposited up to block #{Number(event.blockNumber).toLocaleString('en-US')}
              </p>
            </div>
            <div className="px-4 py-3 sm:px-6">
              <dt className="text-xs text-content-tertiary">Cumulative Withdrawals</dt>
              <dd className="mt-1 font-mono text-xl font-bold tabular-nums text-content-primary">
                {formatAssets(ctx.totalWithdrawalsThroughTxAssets)}
              </dd>
              <p className="mt-0.5 font-mono text-xs text-content-tertiary">
                Total USDG withdrawn up to block #{Number(event.blockNumber).toLocaleString('en-US')}
              </p>
            </div>
          </dl>
        ) : null}
      </Panel>
    )
  }

  // Cleaned up expired order
  const ctx: ExpiredOrderCleanupContext | null =
    action?.kind === 'expired_order_cleanup' ? action : null
  const refundedRaw = ctx?.refundedAssets ?? event.amountAssets ?? null
  const oid = ctx?.orderId ?? event.orderId ?? null

  return (
    <Panel className="overflow-hidden">
      <div className="flex flex-wrap items-end justify-between gap-4 p-4 sm:p-6">
        <div>
          <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
            Expired Order Collateral Refund
          </p>
          <p className="mt-1 font-mono text-3xl font-bold tracking-tight tabular-nums text-content-primary sm:text-4xl">
            {refundedRaw ? formatAssets(refundedRaw) : 'Refunded'}
          </p>
          <p className="mt-1 font-mono text-xs text-content-tertiary">
            {oid ? `Order #${oid} expired before execution — reserved collateral unlocked` : 'Reserved order collateral returned to free balance'}
          </p>
        </div>

        <div className="text-left font-mono sm:text-right">
          <p className="text-xs text-content-tertiary">Commit → Cleanup Elapsed</p>
          <p className="mt-1 text-2xl font-bold tabular-nums text-brand-yellow">
            {ctx?.commitToCleanupSeconds != null
              ? formatDurationCompact(ctx.commitToCleanupSeconds)
              : '—'}
          </p>
          <p className="mt-0.5 text-xs text-content-tertiary">
            {ctx?.failedConstraint ?? ctx?.failureReason ?? 'Order TTL window elapsed'}
          </p>
        </div>
      </div>
    </Panel>
  )
}

export function MarginActionBreakdownPanel({
  event,
  positionHref,
}: {
  event: ProtocolTradeRecord
  positionHref: string
}) {
  const lower = event.activityType.toLowerCase()
  const action = event.marginAction ?? null

  if (lower === 'add margin') {
    const ctx: AddMarginContext | null = action?.kind === 'add_margin' ? action : null
    const addedBig = unsigned(ctx?.addedMarginAssets ?? event.amountAssets)
    const beforeBig = unsigned(ctx?.marginBeforeAssets)
    const afterBig = unsigned(ctx?.marginAfterAssets)
    const notionalBig = unsigned(ctx?.entryNotionalAssets)
    const linkedPositionHref = ctx
      ? positionPath(event.account, ctx.positionId)
      : positionHref

    return (
      <div className="grid gap-6 lg:grid-cols-12">
        <Panel className="p-5 sm:p-6 lg:col-span-7">
          <h2 className="text-base font-semibold text-content-primary">
            Margin top-up &amp; risk reduction
          </h2>
          <p className="mt-1 text-xs leading-5 text-content-secondary">
            Exact 6-decimal USDG collateral added to the active position and resulting leverage and
            liquidation price improvement.
          </p>
          <dl className="mt-5 text-sm">
            <DetailRow label="Collateral added">
              {addedBig !== null ? (
                <ExactUsdgAmount value={addedBig} signed tone="total" />
              ) : (
                'Unavailable'
              )}
            </DetailRow>
            {beforeBig !== null ? (
              <DetailRow label="Position margin before">
                <ExactUsdgAmount value={beforeBig} />
              </DetailRow>
            ) : null}
            {afterBig !== null ? (
              <DetailRow label="Position margin after">
                <ExactUsdgAmount value={afterBig} />
              </DetailRow>
            ) : null}
            {ctx ? (
              <DetailRow label="Leverage change">
                <span className="font-mono">
                  {formatLeverageX100(ctx.leverageBeforeX100)} →{' '}
                  <span className="font-semibold text-neutral-info">
                    {formatLeverageX100(ctx.leverageAfterX100)}
                  </span>
                </span>
              </DetailRow>
            ) : null}
            {ctx?.liquidationPriceBefore && ctx.liquidationPriceAfter ? (
              <DetailRow label="Est. liquidation price">
                <span className="font-mono">
                  {formatPrice(ctx.liquidationPriceBefore)} →{' '}
                  <span className="font-semibold text-neutral-info">
                    {formatPrice(ctx.liquidationPriceAfter)}
                  </span>
                </span>
              </DetailRow>
            ) : null}
            {ctx?.liquidationBufferGainedBps != null ? (
              <DetailRow label="Liquidation buffer gained">
                <span className={`font-mono font-semibold ${bufferTone(ctx.liquidationBufferGainedBps)}`}>
                  {formatBufferBps(ctx.liquidationBufferGainedBps, true)}
                </span>
              </DetailRow>
            ) : null}
          </dl>
        </Panel>

        <Panel className="p-5 sm:p-6 lg:col-span-5">
          <h2 className="text-base font-semibold text-content-primary">Linked position</h2>
          <dl className="mt-3 text-sm">
            <DetailRow label="Action">Add margin</DetailRow>
            <DetailRow label="Market">PLXY-PERP</DetailRow>
            <DetailRow label="Position side">
              <span
                className={`font-mono font-semibold uppercase ${
                  (ctx?.side ?? event.side) === 'long'
                    ? 'text-chart-blue'
                    : (ctx?.side ?? event.side) === 'short'
                      ? 'text-chart-violet'
                      : 'text-content-primary'
                }`}
              >
                {(ctx?.side ?? event.side ?? '—').toUpperCase()}
              </span>
            </DetailRow>
            {ctx ? (
              <>
                <DetailRow label="Position size">
                  <span className="font-mono">{formatPlxyQuantity(ctx.positionSize)}</span>
                </DetailRow>
                <DetailRow label="Entry price">
                  <span className="font-mono">{formatPrice(ctx.entryPrice)}</span>
                </DetailRow>
                {notionalBig !== null ? (
                  <DetailRow label="Position notional">
                    <ExactUsdgAmount value={notionalBig} />
                  </DetailRow>
                ) : null}
                <DetailRow label="Origin open tx">
                  <Link
                    to={`/tx/${ctx.openTxHash.toLowerCase()}`}
                    className="font-mono text-brand-peach hover:underline"
                  >
                    {ctx.openOrderId ? `Order #${ctx.openOrderId}` : shortAddress(ctx.openTxHash)}
                  </Link>
                </DetailRow>
              </>
            ) : null}
          </dl>
          <div className="mt-4 flex flex-wrap items-center justify-between gap-3 border-t border-brand-border/20 pt-3">
            <Link
              to={linkedPositionHref}
              className="text-sm font-semibold text-brand-peach hover:underline"
            >
              View full position lifecycle →
            </Link>
            <Link
              to={`/wallets/${event.account.toLowerCase()}`}
              className="text-xs font-semibold text-content-secondary hover:text-content-primary hover:underline"
            >
              Inspect Trading Account →
            </Link>
          </div>
        </Panel>
      </div>
    )
  }

  if (lower === 'deposit' || lower === 'withdraw') {
    const ctx: FundingActionContext | null = action?.kind === 'funding' ? action : null
    const isDeposit = lower === 'deposit'
    const amountBig = unsigned(ctx?.amountAssets ?? event.amountAssets)
    const netBig = signedBigInt(ctx?.netDepositsThroughTxAssets)
    const depBig = unsigned(ctx?.totalDepositsThroughTxAssets)
    const wdrBig = unsigned(ctx?.totalWithdrawalsThroughTxAssets)

    return (
      <div className="grid gap-6 lg:grid-cols-12">
        <Panel className="p-5 sm:p-6 lg:col-span-7">
          <h2 className="text-base font-semibold text-content-primary">
            Clearinghouse balance movement
          </h2>
          <p className="mt-1 text-xs leading-5 text-content-secondary">
            Exact 6-decimal USDG settlement transfer in MarginClearinghouse and cumulative account
            funding through this block.
          </p>
          <dl className="mt-5 text-sm">
            <DetailRow label={isDeposit ? 'Deposit amount' : 'Withdrawal amount'}>
              {amountBig !== null ? (
                <ExactUsdgAmount
                  value={isDeposit ? amountBig : -amountBig}
                  signed
                  tone="total"
                />
              ) : (
                'Unavailable'
              )}
            </DetailRow>
            <DetailRow label="Settlement asset">{ctx?.asset ?? 'USDG'}</DetailRow>
            {depBig !== null ? (
              <DetailRow label="Cumulative deposits through tx">
                <ExactUsdgAmount value={depBig} />
              </DetailRow>
            ) : null}
            {wdrBig !== null ? (
              <DetailRow label="Cumulative withdrawals through tx">
                <ExactUsdgAmount value={wdrBig} />
              </DetailRow>
            ) : null}
            {netBig !== null ? (
              <DetailRow label="Net deposits through tx">
                <ExactUsdgAmount value={netBig} signed />
              </DetailRow>
            ) : null}
          </dl>
        </Panel>

        <Panel className="p-5 sm:p-6 lg:col-span-5">
          <h2 className="text-base font-semibold text-content-primary">Transfer details</h2>
          <dl className="mt-3 text-sm">
            <DetailRow label="Direction">
              <StatusPill
                tone="info"
                label={isDeposit ? 'Deposit' : 'Withdraw'}
              />
            </DetailRow>
            <DetailRow label="Trading Account">
              <Link
                to={`/wallets/${event.account.toLowerCase()}`}
                className="inline-flex items-center gap-1.5 font-mono text-brand-peach hover:underline"
              >
                <AddressAvatar address={event.account} size="compact" />
                {shortAddress(event.account)}
              </Link>
            </DetailRow>
            {ctx?.payer ? (
              <DetailRow label={isDeposit ? 'Source / Payer' : 'Initiator'}>
                <Link
                  to={`/wallets/${ctx.payer.toLowerCase()}`}
                  className="inline-flex items-center gap-1.5 font-mono text-brand-peach hover:underline"
                >
                  <AddressAvatar address={ctx.payer} size="compact" />
                  {shortAddress(ctx.payer)}
                  {ctx.payer.toLowerCase() === event.account.toLowerCase() ? (
                    <span className="text-xs text-content-tertiary">(self)</span>
                  ) : null}
                </Link>
              </DetailRow>
            ) : null}
            {ctx ? (
              <DetailRow label="Account funding count">
                <span className="font-mono">{ctx.fundingTxCount.toLocaleString('en-US')}</span>
              </DetailRow>
            ) : null}
          </dl>
          <div className="mt-4 border-t border-brand-border/20 pt-3">
            <Link
              to={`/wallets/${event.account.toLowerCase()}`}
              className="text-sm font-semibold text-brand-peach hover:underline"
            >
              Inspect full Trading Account →
            </Link>
          </div>
        </Panel>
      </div>
    )
  }

  // Cleaned up expired order
  const ctx: ExpiredOrderCleanupContext | null =
    action?.kind === 'expired_order_cleanup' ? action : null
  const refundedBig = unsigned(ctx?.refundedAssets ?? event.amountAssets)

  return (
    <div className="grid gap-6 lg:grid-cols-12">
      <Panel className="p-5 sm:p-6 lg:col-span-7">
        <h2 className="text-base font-semibold text-content-primary">
          Expired order cleanup &amp; refund
        </h2>
        <p className="mt-1 text-xs leading-5 text-content-secondary">
          Permissionless cleanup releases collateral and execution bounty locked when an order
          expires without filling.
        </p>
        <dl className="mt-5 text-sm">
          <DetailRow label="Order ID">
            <span className="font-mono font-semibold text-content-primary">
              {ctx?.orderId ?? event.orderId ? `#${ctx?.orderId ?? event.orderId ?? ''}` : '—'}
            </span>
          </DetailRow>
          <DetailRow label="Collateral refunded">
            {refundedBig !== null ? <ExactUsdgAmount value={refundedBig} signed /> : '—'}
          </DetailRow>
          <DetailRow label="Outcome">
            <StatusPill tone="degraded" label={ctx?.terminalStatus ?? 'Expired'} />
          </DetailRow>
          {ctx?.failedConstraint || ctx?.failureReason ? (
            <DetailRow label="Reason">
              <span className="font-mono text-brand-yellow">
                {ctx.failedConstraint ?? ctx.failureReason}
              </span>
            </DetailRow>
          ) : null}
          {ctx?.commitToCleanupSeconds != null ? (
            <DetailRow label="Commit → cleanup elapsed">
              <span className="font-mono">
                {formatDurationCompact(ctx.commitToCleanupSeconds)}
              </span>
            </DetailRow>
          ) : null}
        </dl>
      </Panel>

      <Panel className="p-5 sm:p-6 lg:col-span-5">
        <h2 className="text-base font-semibold text-content-primary">Order lifecycle links</h2>
        <dl className="mt-3 text-sm">
          <DetailRow label="Commit tx">
            {ctx?.commitTxHash ? <TxHashLink txHash={ctx.commitTxHash} /> : '—'}
          </DetailRow>
          {ctx?.commitAt ? (
            <DetailRow label="Committed at">
              <span className="font-mono text-xs">{formatUtc(ctx.commitAt)}</span>
            </DetailRow>
          ) : null}
          {ctx?.terminalTxHash ? (
            <DetailRow label="Terminal tx">
              <TxHashLink txHash={ctx.terminalTxHash} />
            </DetailRow>
          ) : null}
          {ctx?.cleanupActor ? (
            <DetailRow label="Cleanup actor">
              <Link
                to={`/keepers/${ctx.cleanupActor.toLowerCase()}`}
                className="font-mono text-brand-peach hover:underline"
              >
                {shortAddress(ctx.cleanupActor)}
              </Link>
            </DetailRow>
          ) : null}
        </dl>
      </Panel>
    </div>
  )
}
