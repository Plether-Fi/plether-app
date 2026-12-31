import { type Messages, useMessages } from '../i18n/transaction'
import { ReceiptDetailRow as DetailRow } from './ReceiptDetailRow'
import { Link } from 'react-router-dom'
import {
  positionPath,
  type AddMarginContext,
  type ExpiredOrderCleanupContext,
  type FundingActionContext,
  type ProtocolTradeRecord,
} from '../api'
import { shortAddress } from '../utils/format'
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

function formatLeverageX100(i18n: Messages, x100: number | null | undefined): string {
  if (x100 == null || !Number.isFinite(x100) || x100 <= 0) return '—'
  const val = x100 / 100
  return `${i18n.fmt.decimal(val, val >= 100 ? 1 : 2)}×`
}

function bufferTone(bps: number | null | undefined): string {
  if (!bps) return 'text-content-primary'
  return bps > 0 ? 'text-positive' : 'text-negative'
}

function formatBufferBps(i18n: Messages, bps: number | null | undefined, signed = false): string {
  if (bps == null || !Number.isFinite(bps)) return '—'
  return i18n.t('transaction.bufferPctBps', {
    pct: i18n.fmt.percent(bps / 100, 2, signed),
    bps: i18n.fmt.number(bps, { signDisplay: signed ? 'exceptZero' : 'auto' }),
  })
}

/**
 * Replaces the trade-execution hero panel for non-trade account activities
 * (Add margin, Deposit, Withdraw, Cleaned up expired order) so they never show
 * misleading "Executed Exposure" or "Execution Price: Unavailable".
 */
export function MarginActionHeroPanel({ event }: { event: ProtocolTradeRecord }) {
  const i18n = useMessages()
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
              {i18n.t('transaction.marginCollateralAdded')}
            </p>
            <p className="mt-1 font-mono text-3xl font-bold tracking-tight tabular-nums text-content-primary sm:text-4xl">
              {addedRaw ? i18n.fmt.formatSignedAssets(addedRaw) : i18n.t('analytics.unit.unavailable')}
            </p>
            <p className="mt-1 font-mono text-xs text-content-tertiary">
              {ctx
                ? i18n.t('transaction.activePositionMargin', {
                    marginBeforeAssets: i18n.fmt.formatAssets(ctx.marginBeforeAssets),
                    marginAfterAssets: i18n.fmt.formatAssets(ctx.marginAfterAssets),
                  })
                : i18n.t('transaction.transferredFromFreeBalanceToLocked')}
            </p>
          </div>
          {ctx ? (
            <div className="text-left font-mono sm:text-right">
              <p className="text-xs text-content-tertiary">{i18n.t('transaction.effectiveLeverage')}</p>
              <p className="mt-1 text-2xl font-bold tabular-nums text-content-primary">
                <span>{formatLeverageX100(i18n, ctx.leverageBeforeX100)}</span>
                <span className="mx-2 text-base text-content-tertiary">→</span>
                <span className="text-neutral-info">{formatLeverageX100(i18n, ctx.leverageAfterX100)}</span>
              </p>
              <p className="mt-0.5 text-xs text-content-tertiary">
                {i18n.t('transaction.notional', {
                  side: i18n.code(ctx.side.toUpperCase()),
                  entryNotionalAssets: i18n.fmt.formatAssets(ctx.entryNotionalAssets),
                })}
              </p>
            </div>
          ) : null}
        </div>

        <dl className="grid grid-cols-1 divide-y divide-brand-border/15 border-t border-brand-border/20 bg-app-bg/35 sm:grid-cols-2 sm:divide-x sm:divide-y-0">
          <div className="px-4 py-3 sm:px-6">
            <dt className="text-xs text-content-tertiary">{i18n.t('transaction.liquidationPriceShift')}</dt>
            <dd className="mt-1 font-mono text-xl font-bold tabular-nums text-content-primary">
              {ctx?.liquidationPriceBefore && ctx.liquidationPriceAfter ? (
                <>
                  <span>{i18n.fmt.formatPrice(ctx.liquidationPriceBefore)}</span>
                  <span className="mx-2 text-sm text-content-tertiary">→</span>
                  <span className="text-neutral-info">{i18n.fmt.formatPrice(ctx.liquidationPriceAfter)}</span>
                </>
              ) : (
                '—'
              )}
            </dd>
            <p className="mt-0.5 font-mono text-xs text-content-tertiary">
              {ctx?.entryPrice
                ? i18n.t('transaction.entryMark', {
                    entryPrice: i18n.fmt.formatPrice(ctx.entryPrice),
                    positionSize: i18n.fmt.formatPlxyQuantity(ctx.positionSize),
                  })
                : i18n.t('transaction.estimatedMaintenanceThreshold')}
            </p>
          </div>

          <div className="px-4 py-3 sm:px-6">
            <dt className="text-xs text-content-tertiary">{i18n.t('transaction.safetyBufferGained')}</dt>
            <dd
              className={`mt-1 font-mono text-xl font-bold tabular-nums ${bufferTone(ctx?.liquidationBufferGainedBps)}`}
            >
              {ctx?.liquidationBufferGainedBps != null
                ? formatBufferBps(i18n, ctx.liquidationBufferGainedBps, true)
                : '—'}
            </dd>
            <p className="mt-0.5 font-mono text-xs text-content-tertiary">
              {ctx?.liquidationBufferBeforeBps != null && ctx.liquidationBufferAfterBps != null
                ? i18n.t('transaction.distanceFromEntry', {
                    liquidationBufferBeforeBps: formatBufferBps(i18n, ctx.liquidationBufferBeforeBps),
                    liquidationBufferAfterBps: formatBufferBps(i18n, ctx.liquidationBufferAfterBps),
                  })
                : i18n.t('transaction.additionalLiquidationHeadroomAdded')}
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
          ? `+${i18n.fmt.formatAssets(amountRaw)}`
          : `-${i18n.fmt.formatAssets(amountRaw)}`
        : i18n.fmt.formatAssets(amountRaw)
    const isSponsoredPayer = ctx?.payer != null && ctx.payer.toLowerCase() !== event.account.toLowerCase()

    return (
      <Panel className="overflow-hidden">
        <div className="flex flex-wrap items-end justify-between gap-4 p-4 sm:p-6">
          <div>
            <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
              {isDeposit
                ? i18n.t('transaction.clearinghouseDeposit')
                : i18n.t('transaction.clearinghouseWithdrawal2')}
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
                  ? i18n.t('transaction.creditedViaDepositforFrom', { payer: shortAddress(ctx.payer ?? '') })
                  : i18n.t('transaction.creditedToTradingAccountFreeMargin')
                : i18n.t('transaction.transferredFromMarginclearinghouseToWallet')}
            </p>
          </div>

          <div className="text-left font-mono sm:text-right">
            <p className="text-xs text-content-tertiary">{i18n.t('transaction.netDepositsThroughTx')}</p>
            <p className="mt-1 text-2xl font-bold tabular-nums text-content-primary">
              {ctx ? i18n.fmt.formatSignedAssets(ctx.netDepositsThroughTxAssets) : '—'}
            </p>
            <p className="mt-0.5 text-xs text-content-tertiary">
              {ctx
                ? i18n.t('transaction.fundingHistory', {
                    fundingTxCount: ctx.fundingTxCount,
                  })
                : i18n.t('transaction.usdgSettlementCollateral', { assetSymbol: i18n.assetSymbol })}
            </p>
          </div>
        </div>

        {ctx ? (
          <dl className="grid grid-cols-1 divide-y divide-brand-border/15 border-t border-brand-border/20 bg-app-bg/35 sm:grid-cols-2 sm:divide-x sm:divide-y-0">
            <div className="px-4 py-3 sm:px-6">
              <dt className="text-xs text-content-tertiary">{i18n.t('transaction.cumulativeDeposits')}</dt>
              <dd className="mt-1 font-mono text-xl font-bold tabular-nums text-content-primary">
                {i18n.fmt.formatAssets(ctx.totalDepositsThroughTxAssets)}
              </dd>
              <p className="mt-0.5 font-mono text-xs text-content-tertiary">
                {i18n.t('transaction.totalUsdgDepositedUpToBlock', {
                  assetSymbol: i18n.assetSymbol,
                  blockNumber: i18n.fmt.number(BigInt(event.blockNumber)),
                })}
              </p>
            </div>
            <div className="px-4 py-3 sm:px-6">
              <dt className="text-xs text-content-tertiary">{i18n.t('transaction.cumulativeWithdrawals')}</dt>
              <dd className="mt-1 font-mono text-xl font-bold tabular-nums text-content-primary">
                {i18n.fmt.formatAssets(ctx.totalWithdrawalsThroughTxAssets)}
              </dd>
              <p className="mt-0.5 font-mono text-xs text-content-tertiary">
                {i18n.t('transaction.totalUsdgWithdrawnUpToBlock', {
                  assetSymbol: i18n.assetSymbol,
                  blockNumber: i18n.fmt.number(BigInt(event.blockNumber)),
                })}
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
            {i18n.t('transaction.expiredOrderCollateralRefund')}
          </p>
          <p className="mt-1 font-mono text-3xl font-bold tracking-tight tabular-nums text-content-primary sm:text-4xl">
            {refundedRaw ? i18n.fmt.formatAssets(refundedRaw) : i18n.t('transaction.refunded')}
          </p>
          <p className="mt-1 font-mono text-xs text-content-tertiary">
            {oid
              ? i18n.t('transaction.orderExpiredBeforeExecutionReservedCollateral', { oid })
              : i18n.t('transaction.reservedOrderCollateralReturnedToFree')}
          </p>
        </div>

        <div className="text-left font-mono sm:text-right">
          <p className="text-xs text-content-tertiary">{i18n.t('transaction.commitCleanupElapsed')}</p>
          <p className="mt-1 text-2xl font-bold tabular-nums text-brand-yellow">
            {ctx?.commitToCleanupSeconds != null ? i18n.fmt.formatDurationCompact(ctx.commitToCleanupSeconds) : '—'}
          </p>
          <p className="mt-0.5 text-xs text-content-tertiary">
            {ctx?.failedConstraint ?? ctx?.failureReason ?? i18n.t('transaction.orderTtlWindowElapsed')}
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
  const i18n = useMessages()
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
            {i18n.t('transaction.marginTopUpRiskReduction')}
          </h2>
          <p className="mt-1 text-xs leading-5 text-content-secondary">
            {i18n.t('transaction.exact6DecimalUsdgCollateralAdded', { assetSymbol: i18n.assetSymbol })}
          </p>
          <dl className="mt-5 text-sm">
            <DetailRow label={i18n.t('transaction.collateralAdded')}>
              {addedBig !== null ? (
                <ExactUsdgAmount value={addedBig} signed tone="total" />
              ) : (
                i18n.t('analytics.unit.unavailable')
              )}
            </DetailRow>
            {beforeBig !== null ? (
              <DetailRow label={i18n.t('transaction.positionMarginBefore')}>
                <ExactUsdgAmount value={beforeBig} />
              </DetailRow>
            ) : null}
            {afterBig !== null ? (
              <DetailRow label={i18n.t('transaction.positionMarginAfter')}>
                <ExactUsdgAmount value={afterBig} />
              </DetailRow>
            ) : null}
            {ctx ? (
              <DetailRow label={i18n.t('transaction.leverageChange')}>
                <span className="font-mono">
                  {formatLeverageX100(i18n, ctx.leverageBeforeX100)} →{' '}
                  <span className="font-semibold text-neutral-info">
                    {formatLeverageX100(i18n, ctx.leverageAfterX100)}
                  </span>
                </span>
              </DetailRow>
            ) : null}
            {ctx?.liquidationPriceBefore && ctx.liquidationPriceAfter ? (
              <DetailRow label={i18n.t('transaction.estLiquidationPrice')}>
                <span className="font-mono">
                  {i18n.fmt.formatPrice(ctx.liquidationPriceBefore)} →{' '}
                  <span className="font-semibold text-neutral-info">
                    {i18n.fmt.formatPrice(ctx.liquidationPriceAfter)}
                  </span>
                </span>
              </DetailRow>
            ) : null}
            {ctx?.liquidationBufferGainedBps != null ? (
              <DetailRow label={i18n.t('transaction.liquidationBufferGained')}>
                <span className={`font-mono font-semibold ${bufferTone(ctx.liquidationBufferGainedBps)}`}>
                  {formatBufferBps(i18n, ctx.liquidationBufferGainedBps, true)}
                </span>
              </DetailRow>
            ) : null}
          </dl>
        </Panel>

        <Panel className="p-5 sm:p-6 lg:col-span-5">
          <h2 className="text-base font-semibold text-content-primary">{i18n.t('transaction.linkedPosition')}</h2>
          <dl className="mt-3 text-sm">
            <DetailRow label={i18n.t('analytics.action')}>{i18n.t('analytics.addMargin')}</DetailRow>
            <DetailRow label={i18n.t('analytics.market')}>{'PLXY-PERP'}</DetailRow>
            <DetailRow label={i18n.t('analytics.positionSide')}>
              <span
                className={`font-mono font-semibold uppercase ${
                  (ctx?.side ?? event.side) === 'long'
                    ? 'text-chart-blue'
                    : (ctx?.side ?? event.side) === 'short'
                      ? 'text-chart-violet'
                      : 'text-content-primary'
                }`}
              >
                {i18n.code((ctx?.side ?? event.side ?? '—').toUpperCase())}
              </span>
            </DetailRow>
            {ctx ? (
              <>
                <DetailRow label={i18n.t('transaction.positionSize')}>
                  <span className="font-mono">{i18n.fmt.formatPlxyQuantity(ctx.positionSize)}</span>
                </DetailRow>
                <DetailRow label={i18n.t('analytics.entryPrice')}>
                  <span className="font-mono">{i18n.fmt.formatPrice(ctx.entryPrice)}</span>
                </DetailRow>
                {notionalBig !== null ? (
                  <DetailRow label={i18n.t('transaction.positionNotional')}>
                    <ExactUsdgAmount value={notionalBig} />
                  </DetailRow>
                ) : null}
                <DetailRow label={i18n.t('transaction.originOpenTx')}>
                  <Link
                    to={`/tx/${ctx.openTxHash.toLowerCase()}`}
                    className="font-mono text-brand-peach hover:underline"
                  >
                    {ctx.openOrderId
                      ? i18n.t('transaction.orderOpenorderid', { openOrderId: ctx.openOrderId })
                      : shortAddress(ctx.openTxHash)}
                  </Link>
                </DetailRow>
              </>
            ) : null}
          </dl>
          <div className="mt-4 flex flex-wrap items-center justify-between gap-3 border-t border-brand-border/20 pt-3">
            <Link to={linkedPositionHref} className="text-sm font-semibold text-brand-peach hover:underline">
              {i18n.t('transaction.viewFullPositionLifecycle')}
            </Link>
            <Link
              to={`/wallets/${event.account.toLowerCase()}`}
              className="text-xs font-semibold text-content-secondary hover:text-content-primary hover:underline"
            >
              {i18n.t('transaction.inspectTradingAccount')}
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
            {i18n.t('transaction.clearinghouseBalanceMovement')}
          </h2>
          <p className="mt-1 text-xs leading-5 text-content-secondary">
            {i18n.t('transaction.exact6DecimalUsdgSettlementTransfer', { assetSymbol: i18n.assetSymbol })}
          </p>
          <dl className="mt-5 text-sm">
            <DetailRow
              label={isDeposit ? i18n.t('transaction.depositAmount') : i18n.t('transaction.withdrawalAmount')}
            >
              {amountBig !== null ? (
                <ExactUsdgAmount value={isDeposit ? amountBig : -amountBig} signed tone="total" />
              ) : (
                i18n.t('analytics.unit.unavailable')
              )}
            </DetailRow>
            <DetailRow label={i18n.t('transaction.settlementAsset2')}>{ctx?.asset ?? i18n.assetSymbol}</DetailRow>
            {depBig !== null ? (
              <DetailRow label={i18n.t('transaction.cumulativeDepositsThroughTx')}>
                <ExactUsdgAmount value={depBig} />
              </DetailRow>
            ) : null}
            {wdrBig !== null ? (
              <DetailRow label={i18n.t('transaction.cumulativeWithdrawalsThroughTx')}>
                <ExactUsdgAmount value={wdrBig} />
              </DetailRow>
            ) : null}
            {netBig !== null ? (
              <DetailRow label={i18n.t('transaction.netDepositsThroughTx2')}>
                <ExactUsdgAmount value={netBig} signed />
              </DetailRow>
            ) : null}
          </dl>
        </Panel>

        <Panel className="p-5 sm:p-6 lg:col-span-5">
          <h2 className="text-base font-semibold text-content-primary">{i18n.t('transaction.transferDetails')}</h2>
          <dl className="mt-3 text-sm">
            <DetailRow label={i18n.t('transaction.direction')}>
              <StatusPill
                tone="info"
                label={isDeposit ? i18n.t('transaction.deposit') : i18n.t('transaction.withdraw')}
              />
            </DetailRow>
            <DetailRow label={i18n.t('analytics.tradingAccount')}>
              <Link
                to={`/wallets/${event.account.toLowerCase()}`}
                className="inline-flex items-center gap-1.5 font-mono text-brand-peach hover:underline"
              >
                <AddressAvatar address={event.account} size="compact" />
                {shortAddress(event.account)}
              </Link>
            </DetailRow>
            {ctx?.payer ? (
              <DetailRow label={isDeposit ? i18n.t('transaction.sourcePayer') : i18n.t('transaction.initiator')}>
                <Link
                  to={`/wallets/${ctx.payer.toLowerCase()}`}
                  className="inline-flex items-center gap-1.5 font-mono text-brand-peach hover:underline"
                >
                  <AddressAvatar address={ctx.payer} size="compact" />
                  {shortAddress(ctx.payer)}
                  {ctx.payer.toLowerCase() === event.account.toLowerCase() ? (
                    <span className="text-xs text-content-tertiary">{i18n.t('transaction.self')}</span>
                  ) : null}
                </Link>
              </DetailRow>
            ) : null}
            {ctx ? (
              <DetailRow label={i18n.t('transaction.accountFundingCount')}>
                <span className="font-mono">{i18n.fmt.number(ctx.fundingTxCount)}</span>
              </DetailRow>
            ) : null}
          </dl>
          <div className="mt-4 border-t border-brand-border/20 pt-3">
            <Link
              to={`/wallets/${event.account.toLowerCase()}`}
              className="text-sm font-semibold text-brand-peach hover:underline"
            >
              {i18n.t('transaction.inspectFullTradingAccount')}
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
          {i18n.t('transaction.expiredOrderCleanupRefund')}
        </h2>
        <p className="mt-1 text-xs leading-5 text-content-secondary">
          {i18n.t('transaction.permissionlessCleanupReleasesCollateralAndExecution')}
        </p>
        <dl className="mt-5 text-sm">
          <DetailRow label={i18n.t('transaction.orderId')}>
            <span className="font-mono font-semibold text-content-primary">
              {(ctx?.orderId ?? event.orderId) ? `#${ctx?.orderId ?? event.orderId ?? ''}` : '—'}
            </span>
          </DetailRow>
          <DetailRow label={i18n.t('transaction.collateralRefunded')}>
            {refundedBig !== null ? <ExactUsdgAmount value={refundedBig} signed /> : '—'}
          </DetailRow>
          <DetailRow label={i18n.t('analytics.outcome')}>
            <StatusPill tone="degraded" label={ctx?.terminalStatus ?? i18n.t('analytics.expired')} />
          </DetailRow>
          {ctx?.failedConstraint || ctx?.failureReason ? (
            <DetailRow label={i18n.t('transaction.reason')}>
              <span className="font-mono text-brand-yellow">{ctx.failedConstraint ?? ctx.failureReason}</span>
            </DetailRow>
          ) : null}
          {ctx?.commitToCleanupSeconds != null ? (
            <DetailRow label={i18n.t('transaction.commitCleanupElapsed2')}>
              <span className="font-mono">{i18n.fmt.formatDurationCompact(ctx.commitToCleanupSeconds)}</span>
            </DetailRow>
          ) : null}
        </dl>
      </Panel>

      <Panel className="p-5 sm:p-6 lg:col-span-5">
        <h2 className="text-base font-semibold text-content-primary">
          {i18n.t('transaction.orderLifecycleLinks')}
        </h2>
        <dl className="mt-3 text-sm">
          <DetailRow label={i18n.t('transaction.commitTx2')}>
            {ctx?.commitTxHash ? <TxHashLink txHash={ctx.commitTxHash} /> : '—'}
          </DetailRow>
          {ctx?.commitAt ? (
            <DetailRow label={i18n.t('transaction.committedAt')}>
              <span className="font-mono text-xs">{i18n.fmt.formatUtc(ctx.commitAt)}</span>
            </DetailRow>
          ) : null}
          {ctx?.terminalTxHash ? (
            <DetailRow label={i18n.t('transaction.terminalTx')}>
              <TxHashLink txHash={ctx.terminalTxHash} />
            </DetailRow>
          ) : null}
          {ctx?.cleanupActor ? (
            <DetailRow label={i18n.t('transaction.cleanupActor')}>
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
