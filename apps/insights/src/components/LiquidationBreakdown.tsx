import { type Messages, useMessages } from '../i18n/liquidation'
import { Link } from 'react-router-dom'
import type { LiquidationForensics } from '../api'
import { shortAddress } from '../utils/format'
import { StatusPill, type StatusTone } from './StatusPill'
import { ExactUsdgAmount } from './TradeBreakdown'

function signedBigInt(value: string | null | undefined): bigint | null {
  return value != null && /^-?\d+$/.test(value) ? BigInt(value) : null
}

function unsignedBigInt(value: string | null | undefined): bigint | null {
  return value != null && /^\d+$/.test(value) ? BigInt(value) : null
}

function formatSharePct(i18n: Messages, bps: number | null | undefined): string {
  if (bps == null || !Number.isFinite(bps)) return '—'
  return i18n.fmt.percent(bps / 100, 2)
}

function formatPolicyPct(i18n: Messages, bps: number | null | undefined): string {
  if (bps == null || !Number.isFinite(bps)) return '—'
  const pct = bps / 100
  return i18n.fmt.percent(pct, Number.isInteger(pct) ? 0 : 1)
}

function feeSourceBadge(i18n: Messages, source: string): { tone: StatusTone; label: string } {
  if (source === 'receipt_verified') return { tone: 'ready', label: i18n.t('liquidation.receiptVerified') }
  if (source === 'receipt_reconciled') return { tone: 'ready', label: i18n.t('liquidation.receiptReconciled') }
  if (source === 'policy_derived') return { tone: 'degraded', label: i18n.t('liquidation.policyDerivedSplit') }
  return { tone: 'unknown', label: i18n.t('liquidation.partialEvidence') }
}

interface WaterfallStep {
  label: string
  value: bigint
  from: number
  to: number
  isTotal: boolean
  toneOverride?: 'positive' | 'negative' | 'neutral'
}

function LiquidationSettlementWaterfall({
  activeUnlocked,
  liqReserveUnlocked,
  otherUnlocked,
  carryRealized,
  directionalPnl,
  vpiClawback,
  lpFee,
  keeperBounty,
  protocolFee,
  returnedToFree,
  freeSeized,
}: {
  activeUnlocked: bigint
  liqReserveUnlocked: bigint
  otherUnlocked: bigint
  carryRealized: bigint
  directionalPnl: bigint | null
  vpiClawback: bigint
  lpFee: bigint
  keeperBounty: bigint
  protocolFee: bigint
  returnedToFree: bigint
  freeSeized: bigint
}) {
  const i18n = useMessages()
  const rawLines: { label: string; value: bigint }[] = []
  if (activeUnlocked > 0n) rawLines.push({ label: i18n.t('liquidation.activeMargin'), value: activeUnlocked })
  if (liqReserveUnlocked > 0n) rawLines.push({ label: i18n.t('liquidation.liqReserve'), value: liqReserveUnlocked })
  if (otherUnlocked > 0n) rawLines.push({ label: i18n.t('liquidation.otherMargin'), value: otherUnlocked })
  if (carryRealized > 0n) rawLines.push({ label: i18n.t('liquidation.accruedCarry'), value: -carryRealized })
  if (directionalPnl != null && directionalPnl !== 0n) {
    rawLines.push({ label: i18n.t('analytics.tradeShort.directional'), value: directionalPnl })
  }
  if (vpiClawback > 0n) rawLines.push({ label: i18n.t('liquidation.vpiClawback'), value: -vpiClawback })
  if (lpFee > 0n) rawLines.push({ label: i18n.t('liquidation.lpFeeShare'), value: -lpFee })
  if (keeperBounty > 0n) rawLines.push({ label: i18n.t('analytics.keeperBounty2'), value: -keeperBounty })
  if (protocolFee > 0n) rawLines.push({ label: i18n.t('liquidation.treasuryFee'), value: -protocolFee })

  if (rawLines.length === 0) return null

  const steps: WaterfallStep[] = []
  let running = 0
  for (const line of rawLines) {
    const delta = Number(line.value) / 1_000_000
    const next = running + delta
    steps.push({
      label: line.label,
      value: line.value,
      from: running,
      to: next,
      isTotal: false,
    })
    running = next
  }

  const finalBalance = freeSeized > 0n ? -freeSeized : returnedToFree
  const finalNum = Number(finalBalance) / 1_000_000
  steps.push({
    label: freeSeized > 0n ? i18n.t('liquidation.freeBalSeized') : i18n.t('liquidation.returnedEquity'),
    value: finalBalance,
    from: 0,
    to: finalNum,
    isTotal: true,
    toneOverride: freeSeized > 0n ? 'negative' : returnedToFree > 0n ? 'positive' : 'neutral',
  })

  let minVal = 0
  let maxVal = 0
  for (const step of steps) {
    minVal = Math.min(minVal, step.from, step.to)
    maxVal = Math.max(maxVal, step.from, step.to)
  }
  const span = Math.max(maxVal - minVal, 1e-6)
  const toPct = (v: number) => ((v - minVal) / span) * 100
  const zeroPct = toPct(0)

  return (
    <div
      aria-label={i18n.t('liquidation.liquidationSettlementWaterfall')}
      className="border border-brand-border/20 bg-app-bg/55 p-4"
    >
      <div className="mb-3 flex flex-wrap items-center justify-between gap-2 text-xs font-semibold uppercase tracking-kicker text-content-tertiary">
        <span>{i18n.t('liquidation.collateralReleaseSettlementBridge')}</span>
        <span className="font-mono font-normal normal-case tracking-normal">
          {i18n.t('liquidation.unlockedCollateralNetReturned')}
        </span>
      </div>
      <div className="space-y-2">
        {steps.map((step) => {
          const left = Math.min(toPct(step.from), toPct(step.to))
          const rawWidth = Math.abs(toPct(step.to) - toPct(step.from))
          const width = Math.max(rawWidth, 0.9)
          const positive = step.value > 0n
          const negative = step.value < 0n
          const barClass = step.isTotal
            ? positive
              ? 'bg-positive'
              : negative
                ? 'bg-brand-orange'
                : 'bg-content-tertiary'
            : positive
              ? 'bg-brand-peach/75'
              : 'bg-brand-orange/75'

          return (
            <div
              key={`${step.label}-${step.isTotal ? 'total' : 'step'}`}
              className={`grid grid-cols-2 items-center gap-x-3 gap-y-1 text-xs xs:grid-cols-breakdown ${
                step.isTotal ? 'border-t border-brand-border/25 pt-2 font-semibold' : ''
              }`}
            >
              <span
                className={`wrap-anywhere ${
                  step.isTotal ? 'text-content-primary' : 'text-content-secondary'
                }`}
                title={step.label}
              >
                {step.label}
              </span>
              <div className="relative order-last col-span-full h-4 bg-surface-panel/70 xs:order-none xs:col-auto">
                <span
                  aria-hidden="true"
                  className="pointer-events-none absolute inset-y-0 w-px bg-brand-peach/35"
                  style={{ left: `${zeroPct.toFixed(2)}%` }}
                />
                <span
                  aria-hidden="true"
                  className={`absolute top-0.5 bottom-0.5 ${barClass}`}
                  style={{
                    left: `${Math.min(left, 99.1).toFixed(2)}%`,
                    width: `${Math.min(width, 100 - Math.min(left, 99.1)).toFixed(2)}%`,
                  }}
                />
              </div>
              <span
                className={`text-right font-mono tabular-nums ${
                  positive
                    ? 'text-positive'
                    : negative
                      ? 'text-brand-orange'
                      : 'text-content-secondary'
                }`}
              >
                {i18n.fmt.formatTradeAssets(step.value, true, false, '')}
              </span>
            </div>
          )
        })}
      </div>
    </div>
  )
}

export function LiquidationBreakdownDetails({ liquidation }: { liquidation: LiquidationForensics }) {
  const i18n = useMessages()
  const { feeShare, settlement, position } = liquidation
  const totalCharge = unsignedBigInt(feeShare.totalChargeAssets)
  const keeperBounty = unsignedBigInt(feeShare.keeperBountyAssets) ?? 0n
  const lpFee = unsignedBigInt(feeShare.lpFeeShareAssets)
  const protoFee = unsignedBigInt(feeShare.protocolTreasuryFeeAssets)

  const keeperPct = feeShare.keeperShareBps != null ? feeShare.keeperShareBps / 100 : null
  const lpPct = feeShare.lpShareBps != null ? feeShare.lpShareBps / 100 : null
  const protoPct = feeShare.protocolShareBps != null ? feeShare.protocolShareBps / 100 : null
  const hasShareSplit = keeperPct != null && lpPct != null && protoPct != null
  const sourceBadge = feeSourceBadge(i18n, feeShare.source)

  const activeUnlocked = unsignedBigInt(settlement.activeMarginUnlockedAssets)
  const liqResUnlocked = unsignedBigInt(settlement.liquidationReserveUnlockedAssets)
  const otherUnlocked = unsignedBigInt(settlement.otherLockedMarginUnlockedAssets)
  const totalUnlocked = unsignedBigInt(settlement.totalMarginUnlockedAssets)
  const carryRealized = unsignedBigInt(settlement.carryRealizedAssets)
  const carryRemaining = unsignedBigInt(settlement.remainingUnsettledCarryAssets)
  const directionalPnl = signedBigInt(settlement.directionalPnlAssets)
  const housePoolInflow = unsignedBigInt(settlement.housePoolTotalInflowAssets)
  const vpiClawback = unsignedBigInt(settlement.vpiOrOtherClawbackAssets)
  const badDebt = unsignedBigInt(settlement.badDebtAssets)
  const netAccountChange = signedBigInt(settlement.netAccountChangeAssets)
  const returnedToFree = unsignedBigInt(settlement.returnedToFreeBalanceAssets)
  const freeSeized = unsignedBigInt(settlement.freeBalanceSeizedAssets)

  const maintFloor = unsignedBigInt(position.maintenanceMarginAssets)
  const preLiqEquity = signedBigInt(position.preLiquidationEquityAssets)
  const maintShortfall = unsignedBigInt(position.maintenanceShortfallAssets)

  return (
    <div className="space-y-6 text-sm">
      {/* 1. Liquidation Fee Share Distribution */}
      <section
        aria-label={i18n.t('liquidation.liquidationFeeShareDistribution')}
        className="space-y-4 border border-brand-border/25 bg-app-bg/55 p-4"
      >
        <div className="flex flex-wrap items-start justify-between gap-2">
          <div>
            <p className="font-mono text-xs font-semibold uppercase tracking-kicker text-brand-detail">
              {i18n.t('liquidation.liquidationPenaltyFeeShare')}
            </p>
            <div className="mt-1 flex flex-wrap items-baseline gap-2">
              <span className="font-mono text-xl font-bold tabular-nums text-content-primary">
                {totalCharge != null ? (
                  <ExactUsdgAmount value={totalCharge} />
                ) : (
                  <ExactUsdgAmount value={keeperBounty} />
                )}
              </span>
              {feeShare.effectiveChargeBps != null ? (
                <span className="font-mono text-xs text-content-secondary">
                  {i18n.t('liquidation.bpsOfNotional', {
                    effectiveChargeBps: i18n.fmt.decimal(feeShare.effectiveChargeBps, 2),
                  })}
                </span>
              ) : null}
            </div>
            {feeShare.policyLiquidationChargeBps != null ? (
              <p className="mt-0.5 font-mono text-xs text-content-tertiary">
                {i18n.t('liquidation.policyBps', {
                  policyLiquidationChargeBps: i18n.fmt.number(feeShare.policyLiquidationChargeBps),
                  state: feeShare.policyMinimumChargeAssets
                    ? i18n.t('liquidation.minPolicyminimumchargeassets', {
                        policyMinimumChargeAssets: i18n.fmt.formatAssets(feeShare.policyMinimumChargeAssets),
                      })
                    : '',
                  state2:
                    liqResUnlocked != null && liqResUnlocked > 0n
                      ? i18n.t('liquidation.fundedFromLiquidationreserveBucket3')
                      : '',
                })}
              </p>
            ) : null}
          </div>
          <StatusPill tone={sourceBadge.tone} label={sourceBadge.label} />
        </div>

        {/* Stacked proportional fee-share bar */}
        {hasShareSplit ? (
          <div className="space-y-1.5">
            <div className="flex h-3 w-full overflow-hidden border border-brand-border/25 bg-app-bg">
              {keeperPct > 0 ? (
                <div
                  className="bg-chart-blue/85"
                  style={{ width: `${keeperPct.toFixed(2)}%` }}
                  title={i18n.t('liquidation.keeperBounty', { keeperPct: i18n.fmt.percent(keeperPct, 2) })}
                />
              ) : null}
              {lpPct > 0 ? (
                <div
                  className="bg-chart-violet/80"
                  style={{ width: `${lpPct.toFixed(2)}%` }}
                  title={i18n.t('liquidation.housepoolLpsLppct', { lpPct: i18n.fmt.percent(lpPct, 2) })}
                />
              ) : null}
              {protoPct > 0 ? (
                <div
                  className="bg-chart-gold/85"
                  style={{ width: `${protoPct.toFixed(2)}%` }}
                  title={i18n.t('liquidation.protocolTreasury', { protoPct: i18n.fmt.percent(protoPct, 2) })}
                />
              ) : null}
            </div>
            <div className="flex flex-wrap items-center justify-between gap-2 font-mono text-xs text-content-secondary">
              <span className="inline-flex items-center gap-1.5">
                <span aria-hidden="true" className="inline-block h-2 w-2 bg-chart-blue/85" />
                {i18n.t('liquidation.keeper', { keeperShareBps: formatSharePct(i18n, feeShare.keeperShareBps) })}
              </span>
              <span className="inline-flex items-center gap-1.5">
                <span aria-hidden="true" className="inline-block h-2 w-2 bg-chart-violet/80" />
                {i18n.t('liquidation.housepoolLpsLpsharebps', {
                  lpShareBps: formatSharePct(i18n, feeShare.lpShareBps),
                })}
              </span>
              <span className="inline-flex items-center gap-1.5">
                <span aria-hidden="true" className="inline-block h-2 w-2 bg-chart-gold/85" />
                {i18n.t('liquidation.treasuryProtocolsharebps', {
                  protocolShareBps: formatSharePct(i18n, feeShare.protocolShareBps),
                })}
              </span>
            </div>
          </div>
        ) : null}

        {/* 3-Column Recipient Split Cards */}
        <div className="grid gap-2.5 sm:grid-cols-3">
          <div className="border border-brand-border/20 bg-surface-panel/50 p-3">
            <div className="flex flex-wrap items-center justify-between gap-1">
              <p className="font-mono text-2xs font-semibold uppercase tracking-label text-chart-blue">
                {i18n.t('analytics.keeperBounty')}
              </p>
              <span className="font-mono text-xs font-semibold tabular-nums text-content-primary">
                {formatSharePct(i18n, feeShare.keeperShareBps)}
              </span>
            </div>
            <p className="mt-1.5 text-xs">
              <ExactUsdgAmount value={keeperBounty} />
            </p>
            <div className="mt-1.5 flex flex-wrap items-center justify-between gap-x-2 gap-y-1 font-mono text-2xs text-content-tertiary">
              <span>
                {i18n.t('liquidation.policy', {
                  policyKeeperShareBps: formatPolicyPct(i18n, feeShare.policyKeeperShareBps),
                })}
              </span>
              {feeShare.keeperAddress ? (
                <Link
                  to={`/keepers/${feeShare.keeperAddress.toLowerCase()}`}
                  className="text-brand-peach hover:underline"
                >
                  {shortAddress(feeShare.keeperAddress)}
                </Link>
              ) : null}
            </div>
          </div>

          <div className="border border-brand-border/20 bg-surface-panel/50 p-3">
            <div className="flex flex-wrap items-center justify-between gap-1">
              <p className="font-mono text-2xs font-semibold uppercase tracking-label text-chart-violet">
                {i18n.t('liquidation.housepoolLps')}
              </p>
              <span className="font-mono text-xs font-semibold tabular-nums text-content-primary">
                {formatSharePct(i18n, feeShare.lpShareBps)}
              </span>
            </div>
            <p className="mt-1.5 text-xs">
              {lpFee != null ? (
                <ExactUsdgAmount value={lpFee} />
              ) : (
                <span className="font-mono text-content-tertiary">{i18n.t('analytics.unit.unavailable')}</span>
              )}
            </p>
            <div className="mt-1.5 flex flex-wrap items-center justify-between gap-x-2 gap-y-1 font-mono text-2xs text-content-tertiary">
              <span>
                {i18n.t('liquidation.policyPolicylpsharebps', {
                  policyLpShareBps: formatPolicyPct(i18n, feeShare.policyLpShareBps),
                })}
              </span>
              <Link to="/liquidity" className="text-brand-peach hover:underline">
                {i18n.t('liquidation.housepool')}
              </Link>
            </div>
          </div>

          <div className="border border-brand-border/20 bg-surface-panel/50 p-3">
            <div className="flex flex-wrap items-center justify-between gap-1">
              <p className="font-mono text-2xs font-semibold uppercase tracking-label text-chart-gold">
                {i18n.t('analytics.protocolTreasury')}
              </p>
              <span className="font-mono text-xs font-semibold tabular-nums text-content-primary">
                {formatSharePct(i18n, feeShare.protocolShareBps)}
              </span>
            </div>
            <p className="mt-1.5 text-xs">
              {protoFee != null ? (
                <ExactUsdgAmount value={protoFee} />
              ) : (
                <span className="font-mono text-content-tertiary">{i18n.t('analytics.unit.unavailable')}</span>
              )}
            </p>
            <div className="mt-1.5 flex flex-wrap items-center justify-between gap-x-2 gap-y-1 font-mono text-2xs text-content-tertiary">
              <span>
                {i18n.t('liquidation.policyPolicyprotocolsharebps', {
                  policyProtocolShareBps: formatPolicyPct(i18n, feeShare.policyProtocolShareBps),
                })}
              </span>
              <Link to="/treasury" className="text-brand-peach hover:underline">
                {i18n.t('liquidation.treasury')}
              </Link>
            </div>
          </div>
        </div>
      </section>

      {/* 2. Maintenance Solvency Trigger Strip */}
      {maintFloor != null && preLiqEquity != null ? (
        <div
          aria-label={i18n.t('liquidation.maintenanceMarginBreach')}
          className="grid gap-3 border border-brand-orange/30 bg-brand-orange/5 p-4 sm:grid-cols-3"
        >
          <div>
            <p className="font-mono text-2xs uppercase tracking-label text-content-tertiary">
              {i18n.t('liquidation.preLiquidationEquity')}
            </p>
            <p className="mt-1 font-mono text-sm font-semibold tabular-nums text-content-primary">
              {i18n.fmt.formatAssets(preLiqEquity.toString())}
            </p>
          </div>
          <div>
            <p className="font-mono text-2xs uppercase tracking-label text-content-tertiary">
              {i18n.t('liquidation.maintenanceFloor', {
                state:
                  position.maintenanceMarginBps != null
                    ? i18n.t('liquidation.maintenancemarginbpsBps', {
                        maintenanceMarginBps: i18n.fmt.number(position.maintenanceMarginBps),
                      })
                    : '',
              })}
            </p>
            <p className="mt-1 font-mono text-sm font-semibold tabular-nums text-content-primary">
              {i18n.fmt.formatAssets(maintFloor.toString())}
            </p>
          </div>
          <div>
            <p className="font-mono text-2xs uppercase tracking-label text-content-tertiary">
              {i18n.t('liquidation.maintenanceBreach')}
            </p>
            <p className="mt-1 font-mono text-sm font-semibold tabular-nums text-brand-orange">
              {maintShortfall != null && maintShortfall > 0n
                ? `-${i18n.fmt.formatAssets(maintShortfall.toString())}`
                : i18n.t('liquidation.belowMaintenance')}
            </p>
          </div>
        </div>
      ) : null}

      {/* 3. Full 6-Decimal Settlement Waterfall & Reconciliation */}
      {settlement.receiptAvailable &&
      activeUnlocked != null &&
      liqResUnlocked != null &&
      totalUnlocked != null &&
      carryRealized != null &&
      returnedToFree != null &&
      freeSeized != null ? (
        <>
          <LiquidationSettlementWaterfall
            activeUnlocked={activeUnlocked}
            liqReserveUnlocked={liqResUnlocked}
            otherUnlocked={otherUnlocked ?? 0n}
            carryRealized={carryRealized}
            directionalPnl={directionalPnl}
            vpiClawback={vpiClawback ?? 0n}
            lpFee={lpFee ?? 0n}
            keeperBounty={keeperBounty}
            protocolFee={protoFee ?? 0n}
            returnedToFree={returnedToFree}
            freeSeized={freeSeized}
          />

          <dl className="divide-y divide-brand-border/15">
            <div className="flex flex-wrap items-baseline justify-between gap-x-6 gap-y-1 py-2.5">
              <dt className="text-content-secondary">{i18n.t('liquidation.activePositionMarginUnlocked')}</dt>
              <dd className="ms-auto max-w-full text-right">
                <ExactUsdgAmount value={activeUnlocked} signed />
              </dd>
            </div>
            <div className="flex flex-wrap items-baseline justify-between gap-x-6 gap-y-1 py-2.5">
              <dt className="text-content-secondary">{i18n.t('liquidation.liquidationReserveUnlockedBucket3')}</dt>
              <dd className="ms-auto max-w-full text-right">
                <ExactUsdgAmount value={liqResUnlocked} signed />
              </dd>
            </div>
            {otherUnlocked != null && otherUnlocked > 0n ? (
              <div className="flex flex-wrap items-baseline justify-between gap-x-6 gap-y-1 py-2.5">
                <dt className="text-content-secondary">{i18n.t('liquidation.otherLockedCollateralUnlocked')}</dt>
                <dd className="ms-auto max-w-full text-right">
                  <ExactUsdgAmount value={otherUnlocked} signed />
                </dd>
              </div>
            ) : null}
            <div className="flex flex-wrap items-baseline justify-between gap-x-6 gap-y-1 bg-app-bg/35 px-2 py-2.5 font-medium">
              <dt className="text-content-primary">{i18n.t('liquidation.totalLockedCollateralReleased')}</dt>
              <dd className="ms-auto max-w-full text-right">
                <ExactUsdgAmount value={totalUnlocked} />
              </dd>
            </div>

            <div className="flex flex-wrap items-baseline justify-between gap-x-6 gap-y-1 py-2.5">
              <dt className={carryRealized === 0n ? 'text-content-tertiary' : 'text-content-secondary'}>
                {i18n.t('analytics.accruedCarryRealized')}
              </dt>
              <dd className="ms-auto max-w-full text-right">
                <ExactUsdgAmount value={-carryRealized} signed />
              </dd>
            </div>
            {directionalPnl != null ? (
              <div className="flex flex-wrap items-baseline justify-between gap-x-6 gap-y-1 py-2.5">
                <dt className="text-content-secondary">{i18n.t('analytics.trade.directional')}</dt>
                <dd className="ms-auto max-w-full text-right">
                  <ExactUsdgAmount value={directionalPnl} signed />
                </dd>
              </div>
            ) : housePoolInflow != null ? (
              <div className="flex flex-wrap items-baseline justify-between gap-x-6 gap-y-1 py-2.5">
                <dt className="text-content-secondary">{i18n.t('liquidation.housepoolSettlementSeizure')}</dt>
                <dd className="ms-auto max-w-full text-right">
                  <ExactUsdgAmount value={-housePoolInflow} signed />
                </dd>
              </div>
            ) : null}
            {vpiClawback != null && vpiClawback > 0n ? (
              <div className="flex flex-wrap items-baseline justify-between gap-x-6 gap-y-1 py-2.5">
                <dt className="text-content-secondary">{i18n.t('liquidation.vpiActionChargeClawback')}</dt>
                <dd className="ms-auto max-w-full text-right">
                  <ExactUsdgAmount value={-vpiClawback} signed />
                </dd>
              </div>
            ) : null}
            {lpFee != null ? (
              <div className="flex flex-wrap items-baseline justify-between gap-x-6 gap-y-1 py-2.5">
                <dt className={lpFee === 0n ? 'text-content-tertiary' : 'text-content-secondary'}>
                  {i18n.t('liquidation.liquidationFeeHousepoolLps', {
                    state: feeShare.lpShareBps != null ? ` (${formatSharePct(i18n, feeShare.lpShareBps)})` : '',
                  })}
                </dt>
                <dd className="ms-auto max-w-full text-right">
                  <ExactUsdgAmount value={-lpFee} signed />
                </dd>
              </div>
            ) : null}
            <div className="flex flex-wrap items-baseline justify-between gap-x-6 gap-y-1 py-2.5">
              <dt className={keeperBounty === 0n ? 'text-content-tertiary' : 'text-content-secondary'}>
                {i18n.t('liquidation.liquidationFeeKeeperBounty', {
                  state:
                    feeShare.keeperShareBps != null ? ` (${formatSharePct(i18n, feeShare.keeperShareBps)})` : '',
                })}
              </dt>
              <dd className="ms-auto max-w-full text-right">
                <ExactUsdgAmount value={-keeperBounty} signed />
              </dd>
            </div>
            {protoFee != null ? (
              <div className="flex flex-wrap items-baseline justify-between gap-x-6 gap-y-1 py-2.5">
                <dt className={protoFee === 0n ? 'text-content-tertiary' : 'text-content-secondary'}>
                  {i18n.t('liquidation.liquidationFeeProtocolTreasury', {
                    state:
                      feeShare.protocolShareBps != null
                        ? ` (${formatSharePct(i18n, feeShare.protocolShareBps)})`
                        : '',
                  })}
                </dt>
                <dd className="ms-auto max-w-full text-right">
                  <ExactUsdgAmount value={-protoFee} signed />
                </dd>
              </div>
            ) : null}
            {badDebt != null && badDebt > 0n ? (
              <div className="flex flex-wrap items-baseline justify-between gap-x-6 gap-y-1 bg-brand-orange/10 px-2 py-2.5 font-medium">
                <dt className="text-brand-orange">{i18n.t('liquidation.badDebtUncollectedLossWrittenOff')}</dt>
                <dd className="ms-auto max-w-full text-right">
                  <ExactUsdgAmount value={-badDebt} signed tone="total" />
                </dd>
              </div>
            ) : null}

            {netAccountChange != null ? (
              <div className="flex flex-wrap items-baseline justify-between gap-x-6 gap-y-1 border-t border-brand-border/35 pt-3 pb-1.5 font-semibold">
                <dt className="text-content-primary">{i18n.t('liquidation.netAccountEquityChange')}</dt>
                <dd className="text-right text-base">
                  <ExactUsdgAmount value={netAccountChange} signed tone="total" />
                </dd>
              </div>
            ) : null}

            <div className="flex flex-wrap items-baseline justify-between gap-x-6 gap-y-1 py-2 font-semibold">
              <dt className="text-content-primary">
                {freeSeized > 0n
                  ? i18n.t('liquidation.additionalFreeBalanceSeized')
                  : i18n.t('liquidation.equityReturnedToFreeBalance')}
              </dt>
              <dd className="text-right text-base">
                <ExactUsdgAmount
                  value={freeSeized > 0n ? -freeSeized : returnedToFree}
                  signed
                  tone="total"
                />
              </dd>
            </div>

            {carryRemaining != null && carryRemaining > 0n ? (
              <div className="flex flex-wrap items-baseline justify-between gap-x-6 gap-y-1 py-1.5 text-xs text-content-secondary">
                <dt>{i18n.t('liquidation.remainingUnsettledCarry')}</dt>
                <dd>
                  <ExactUsdgAmount value={carryRemaining} />
                </dd>
              </div>
            ) : null}
          </dl>

          <p className="text-xs leading-5 text-content-tertiary">
            {i18n.t('liquidation.pletherRingFencesTheLiquidationPenalty', {
              state: badDebt === 0n ? i18n.t('liquidation.zeroBadDebtAccruedToHousepool') : '',
            })}
          </p>
        </>
      ) : (
        <div className="space-y-2 border border-brand-border/20 bg-app-bg/40 p-4 text-xs text-content-secondary">
          <p>{i18n.t('liquidation.fullOnChainReceiptLogsWere')}</p>
          {directionalPnl != null ? (
            <p className="font-mono text-content-primary">
              {i18n.rich('liquidation.estimatedDirectionalPLVsEntry', {
                exactUsdgAmount: <ExactUsdgAmount value={directionalPnl} signed />,
              })}
            </p>
          ) : null}
        </div>
      )}
    </div>
  )
}
