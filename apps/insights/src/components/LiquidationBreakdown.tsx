import { Link } from 'react-router-dom'
import type { LiquidationForensics } from '../api'
import { formatAssets, shortAddress } from '../utils/format'
import { formatTradeAssets } from '../utils/tradeBreakdown'
import { StatusPill, type StatusTone } from './StatusPill'
import { ExactUsdgAmount } from './TradeBreakdown'

function signedBigInt(value: string | null | undefined): bigint | null {
  return value != null && /^-?\d+$/.test(value) ? BigInt(value) : null
}

function unsignedBigInt(value: string | null | undefined): bigint | null {
  return value != null && /^\d+$/.test(value) ? BigInt(value) : null
}

function formatSharePct(bps: number | null | undefined): string {
  if (bps == null || !Number.isFinite(bps)) return '—'
  return `${(bps / 100).toFixed(2)}%`
}

function formatPolicyPct(bps: number | null | undefined): string {
  if (bps == null || !Number.isFinite(bps)) return '—'
  const pct = bps / 100
  return Number.isInteger(pct) ? `${String(pct)}%` : `${pct.toFixed(1)}%`
}

function feeSourceBadge(source: string): { tone: StatusTone; label: string } {
  if (source === 'receipt_verified') return { tone: 'ready', label: 'Receipt verified' }
  if (source === 'receipt_reconciled') return { tone: 'ready', label: 'Receipt reconciled' }
  if (source === 'policy_derived') return { tone: 'degraded', label: 'Policy-derived split' }
  return { tone: 'unknown', label: 'Partial evidence' }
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
  const rawLines: { label: string; value: bigint }[] = []
  if (activeUnlocked > 0n) rawLines.push({ label: 'Active margin', value: activeUnlocked })
  if (liqReserveUnlocked > 0n) rawLines.push({ label: 'Liq. reserve', value: liqReserveUnlocked })
  if (otherUnlocked > 0n) rawLines.push({ label: 'Other margin', value: otherUnlocked })
  if (carryRealized > 0n) rawLines.push({ label: 'Accrued carry', value: -carryRealized })
  if (directionalPnl != null && directionalPnl !== 0n) {
    rawLines.push({ label: 'Directional PnL', value: directionalPnl })
  }
  if (vpiClawback > 0n) rawLines.push({ label: 'VPI clawback', value: -vpiClawback })
  if (lpFee > 0n) rawLines.push({ label: 'LP fee share', value: -lpFee })
  if (keeperBounty > 0n) rawLines.push({ label: 'Keeper bounty', value: -keeperBounty })
  if (protocolFee > 0n) rawLines.push({ label: 'Treasury fee', value: -protocolFee })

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
    label: freeSeized > 0n ? 'Free bal. seized' : 'Returned equity',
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
      aria-label="Liquidation settlement waterfall"
      className="border border-brand-border/20 bg-app-bg/55 p-4"
    >
      <div className="mb-3 flex items-center justify-between gap-2 text-[11px] font-semibold uppercase tracking-[0.12em] text-content-tertiary">
        <span>Collateral release &amp; settlement bridge</span>
        <span className="font-mono font-normal normal-case tracking-normal">
          Unlocked collateral → net returned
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
              className={`grid grid-cols-[minmax(0,118px)_1fr_minmax(0,104px)] items-center gap-3 text-xs ${
                step.isTotal ? 'border-t border-brand-border/25 pt-2 font-semibold' : ''
              }`}
            >
              <span
                className={`truncate ${
                  step.isTotal ? 'text-content-primary' : 'text-content-secondary'
                }`}
                title={step.label}
              >
                {step.label}
              </span>
              <div className="relative h-3.5 bg-surface-panel/70">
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
                {formatTradeAssets(step.value, true, false).replace(/ USDG$/, '')}
              </span>
            </div>
          )
        })}
      </div>
    </div>
  )
}

export function LiquidationBreakdownDetails({
  liquidation,
}: {
  liquidation: LiquidationForensics
}) {
  const { feeShare, settlement, position } = liquidation
  const totalCharge = unsignedBigInt(feeShare.totalChargeAssets)
  const keeperBounty = unsignedBigInt(feeShare.keeperBountyAssets) ?? 0n
  const lpFee = unsignedBigInt(feeShare.lpFeeShareAssets)
  const protoFee = unsignedBigInt(feeShare.protocolTreasuryFeeAssets)

  const keeperPct = feeShare.keeperShareBps != null ? feeShare.keeperShareBps / 100 : null
  const lpPct = feeShare.lpShareBps != null ? feeShare.lpShareBps / 100 : null
  const protoPct = feeShare.protocolShareBps != null ? feeShare.protocolShareBps / 100 : null
  const hasShareSplit = keeperPct != null && lpPct != null && protoPct != null
  const sourceBadge = feeSourceBadge(feeShare.source)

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
        aria-label="Liquidation fee share distribution"
        className="space-y-4 border border-brand-border/25 bg-app-bg/55 p-4"
      >
        <div className="flex flex-wrap items-start justify-between gap-2">
          <div>
            <p className="font-mono text-[11px] font-semibold uppercase tracking-[0.12em] text-brand-peach">
              Liquidation Penalty &amp; Fee Share
            </p>
            <div className="mt-1 flex flex-wrap items-baseline gap-2">
              <span className="font-mono text-lg font-bold tabular-nums text-content-primary">
                {totalCharge != null ? (
                  <ExactUsdgAmount value={totalCharge} />
                ) : (
                  <ExactUsdgAmount value={keeperBounty} />
                )}
              </span>
              {feeShare.effectiveChargeBps != null ? (
                <span className="font-mono text-xs text-content-secondary">
                  ({feeShare.effectiveChargeBps.toFixed(2)} bps of notional)
                </span>
              ) : null}
            </div>
            {feeShare.policyLiquidationChargeBps != null ? (
              <p className="mt-0.5 font-mono text-[11px] text-content-tertiary">
                Policy: {String(feeShare.policyLiquidationChargeBps)} bps
                {feeShare.policyMinimumChargeAssets
                  ? ` · min ${formatAssets(feeShare.policyMinimumChargeAssets)}`
                  : ''}
                {liqResUnlocked != null && liqResUnlocked > 0n
                  ? ' · funded from LiquidationReserve (bucket #3)'
                  : ''}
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
                  className="bg-brand-peach/85"
                  style={{ width: `${keeperPct.toFixed(2)}%` }}
                  title={`Keeper Bounty: ${keeperPct.toFixed(2)}%`}
                />
              ) : null}
              {lpPct > 0 ? (
                <div
                  className="bg-positive/80"
                  style={{ width: `${lpPct.toFixed(2)}%` }}
                  title={`HousePool LPs: ${lpPct.toFixed(2)}%`}
                />
              ) : null}
              {protoPct > 0 ? (
                <div
                  className="bg-brand-yellow/85"
                  style={{ width: `${protoPct.toFixed(2)}%` }}
                  title={`Protocol Treasury: ${protoPct.toFixed(2)}%`}
                />
              ) : null}
            </div>
            <div className="flex flex-wrap items-center justify-between gap-2 font-mono text-[11px] text-content-secondary">
              <span className="inline-flex items-center gap-1.5">
                <span aria-hidden="true" className="inline-block h-2 w-2 bg-brand-peach/85" />
                Keeper {formatSharePct(feeShare.keeperShareBps)}
              </span>
              <span className="inline-flex items-center gap-1.5">
                <span aria-hidden="true" className="inline-block h-2 w-2 bg-positive/80" />
                HousePool LPs {formatSharePct(feeShare.lpShareBps)}
              </span>
              <span className="inline-flex items-center gap-1.5">
                <span aria-hidden="true" className="inline-block h-2 w-2 bg-brand-yellow/85" />
                Treasury {formatSharePct(feeShare.protocolShareBps)}
              </span>
            </div>
          </div>
        ) : null}

        {/* 3-Column Recipient Split Cards */}
        <div className="grid gap-2.5 sm:grid-cols-3">
          <div className="border border-brand-border/20 bg-surface-panel/50 p-3">
            <div className="flex items-center justify-between gap-1">
              <p className="font-mono text-[10px] font-semibold uppercase tracking-[0.08em] text-brand-peach">
                Keeper Bounty
              </p>
              <span className="font-mono text-[11px] font-semibold tabular-nums text-content-primary">
                {formatSharePct(feeShare.keeperShareBps)}
              </span>
            </div>
            <p className="mt-1.5 text-xs">
              <ExactUsdgAmount value={keeperBounty} />
            </p>
            <div className="mt-1.5 flex items-center justify-between gap-2 font-mono text-[10px] text-content-tertiary">
              <span>Policy {formatPolicyPct(feeShare.policyKeeperShareBps)}</span>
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
            <div className="flex items-center justify-between gap-1">
              <p className="font-mono text-[10px] font-semibold uppercase tracking-[0.08em] text-positive">
                HousePool LPs
              </p>
              <span className="font-mono text-[11px] font-semibold tabular-nums text-content-primary">
                {formatSharePct(feeShare.lpShareBps)}
              </span>
            </div>
            <p className="mt-1.5 text-xs">
              {lpFee != null ? (
                <ExactUsdgAmount value={lpFee} />
              ) : (
                <span className="font-mono text-content-tertiary">Unavailable</span>
              )}
            </p>
            <div className="mt-1.5 flex items-center justify-between gap-2 font-mono text-[10px] text-content-tertiary">
              <span>Policy {formatPolicyPct(feeShare.policyLpShareBps)}</span>
              <Link to="/liquidity" className="text-positive hover:underline">
                HousePool →
              </Link>
            </div>
          </div>

          <div className="border border-brand-border/20 bg-surface-panel/50 p-3">
            <div className="flex items-center justify-between gap-1">
              <p className="font-mono text-[10px] font-semibold uppercase tracking-[0.08em] text-brand-yellow">
                Protocol Treasury
              </p>
              <span className="font-mono text-[11px] font-semibold tabular-nums text-content-primary">
                {formatSharePct(feeShare.protocolShareBps)}
              </span>
            </div>
            <p className="mt-1.5 text-xs">
              {protoFee != null ? (
                <ExactUsdgAmount value={protoFee} />
              ) : (
                <span className="font-mono text-content-tertiary">Unavailable</span>
              )}
            </p>
            <div className="mt-1.5 flex items-center justify-between gap-2 font-mono text-[10px] text-content-tertiary">
              <span>Policy {formatPolicyPct(feeShare.policyProtocolShareBps)}</span>
              <Link to="/treasury" className="text-brand-yellow hover:underline">
                Treasury →
              </Link>
            </div>
          </div>
        </div>
      </section>

      {/* 2. Maintenance Solvency Trigger Strip */}
      {maintFloor != null && preLiqEquity != null ? (
        <div
          aria-label="Maintenance margin breach"
          className="grid gap-3 border border-brand-orange/30 bg-brand-orange/5 p-3.5 sm:grid-cols-3"
        >
          <div>
            <p className="font-mono text-[10px] uppercase tracking-[0.08em] text-content-tertiary">
              Pre-liquidation equity
            </p>
            <p className="mt-1 font-mono text-sm font-semibold tabular-nums text-content-primary">
              {formatAssets(preLiqEquity.toString())}
            </p>
          </div>
          <div>
            <p className="font-mono text-[10px] uppercase tracking-[0.08em] text-content-tertiary">
              Maintenance floor
              {position.maintenanceMarginBps != null
                ? ` (${String(position.maintenanceMarginBps)} bps)`
                : ''}
            </p>
            <p className="mt-1 font-mono text-sm font-semibold tabular-nums text-content-primary">
              {formatAssets(maintFloor.toString())}
            </p>
          </div>
          <div>
            <p className="font-mono text-[10px] uppercase tracking-[0.08em] text-content-tertiary">
              Maintenance breach
            </p>
            <p className="mt-1 font-mono text-sm font-semibold tabular-nums text-brand-orange">
              {maintShortfall != null && maintShortfall > 0n
                ? `-${formatAssets(maintShortfall.toString())}`
                : 'Below maintenance'}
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
            <div className="flex items-baseline justify-between gap-6 py-2.5">
              <dt className="text-content-secondary">Active position margin unlocked</dt>
              <dd className="text-right">
                <ExactUsdgAmount value={activeUnlocked} signed />
              </dd>
            </div>
            <div className="flex items-baseline justify-between gap-6 py-2.5">
              <dt className="text-content-secondary">Liquidation reserve unlocked (bucket #3)</dt>
              <dd className="text-right">
                <ExactUsdgAmount value={liqResUnlocked} signed />
              </dd>
            </div>
            {otherUnlocked != null && otherUnlocked > 0n ? (
              <div className="flex items-baseline justify-between gap-6 py-2.5">
                <dt className="text-content-secondary">Other locked collateral unlocked</dt>
                <dd className="text-right">
                  <ExactUsdgAmount value={otherUnlocked} signed />
                </dd>
              </div>
            ) : null}
            <div className="flex items-baseline justify-between gap-6 bg-app-bg/35 px-2 py-2.5 font-medium">
              <dt className="text-content-primary">Total locked collateral released</dt>
              <dd className="text-right">
                <ExactUsdgAmount value={totalUnlocked} />
              </dd>
            </div>

            <div className="flex items-baseline justify-between gap-6 py-2.5">
              <dt className={carryRealized === 0n ? 'text-content-tertiary' : 'text-content-secondary'}>
                Accrued carry realized
              </dt>
              <dd className="text-right">
                <ExactUsdgAmount value={-carryRealized} signed />
              </dd>
            </div>
            {directionalPnl != null ? (
              <div className="flex items-baseline justify-between gap-6 py-2.5">
                <dt className="text-content-secondary">Directional realized P&amp;L</dt>
                <dd className="text-right">
                  <ExactUsdgAmount value={directionalPnl} signed />
                </dd>
              </div>
            ) : housePoolInflow != null ? (
              <div className="flex items-baseline justify-between gap-6 py-2.5">
                <dt className="text-content-secondary">HousePool settlement seizure</dt>
                <dd className="text-right">
                  <ExactUsdgAmount value={-housePoolInflow} signed />
                </dd>
              </div>
            ) : null}
            {vpiClawback != null && vpiClawback > 0n ? (
              <div className="flex items-baseline justify-between gap-6 py-2.5">
                <dt className="text-content-secondary">VPI / action charge clawback</dt>
                <dd className="text-right">
                  <ExactUsdgAmount value={-vpiClawback} signed />
                </dd>
              </div>
            ) : null}
            {lpFee != null ? (
              <div className="flex items-baseline justify-between gap-6 py-2.5">
                <dt className={lpFee === 0n ? 'text-content-tertiary' : 'text-content-secondary'}>
                  Liquidation fee — HousePool LPs
                  {feeShare.lpShareBps != null ? ` (${formatSharePct(feeShare.lpShareBps)})` : ''}
                </dt>
                <dd className="text-right">
                  <ExactUsdgAmount value={-lpFee} signed />
                </dd>
              </div>
            ) : null}
            <div className="flex items-baseline justify-between gap-6 py-2.5">
              <dt className={keeperBounty === 0n ? 'text-content-tertiary' : 'text-content-secondary'}>
                Liquidation fee — Keeper bounty
                {feeShare.keeperShareBps != null
                  ? ` (${formatSharePct(feeShare.keeperShareBps)})`
                  : ''}
              </dt>
              <dd className="text-right">
                <ExactUsdgAmount value={-keeperBounty} signed />
              </dd>
            </div>
            {protoFee != null ? (
              <div className="flex items-baseline justify-between gap-6 py-2.5">
                <dt className={protoFee === 0n ? 'text-content-tertiary' : 'text-content-secondary'}>
                  Liquidation fee — Protocol treasury
                  {feeShare.protocolShareBps != null
                    ? ` (${formatSharePct(feeShare.protocolShareBps)})`
                    : ''}
                </dt>
                <dd className="text-right">
                  <ExactUsdgAmount value={-protoFee} signed />
                </dd>
              </div>
            ) : null}
            {badDebt != null && badDebt > 0n ? (
              <div className="flex items-baseline justify-between gap-6 bg-brand-orange/10 px-2 py-2.5 font-medium">
                <dt className="text-brand-orange">Bad debt / uncollected loss written off</dt>
                <dd className="text-right">
                  <ExactUsdgAmount value={-badDebt} signed tone="total" />
                </dd>
              </div>
            ) : null}

            {netAccountChange != null ? (
              <div className="flex items-baseline justify-between gap-6 border-t border-brand-border/35 pt-3.5 pb-1.5 font-semibold">
                <dt className="text-content-primary">Net account equity change</dt>
                <dd className="text-right text-base">
                  <ExactUsdgAmount value={netAccountChange} signed tone="total" />
                </dd>
              </div>
            ) : null}

            <div className="flex items-baseline justify-between gap-6 py-2 font-semibold">
              <dt className="text-content-primary">
                {freeSeized > 0n
                  ? 'Additional free balance seized'
                  : 'Equity returned to free balance'}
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
              <div className="flex items-baseline justify-between gap-6 py-1.5 text-xs text-content-secondary">
                <dt>Remaining unsettled carry</dt>
                <dd>
                  <ExactUsdgAmount value={carryRemaining} />
                </dd>
              </div>
            ) : null}
          </dl>

          <p className="text-xs leading-5 text-content-tertiary">
            Plether ring-fences the liquidation penalty upfront in the Clearinghouse
            LiquidationReserve bucket (#3) on open. Any active margin remaining after carry and
            directional loss is unlocked back to the trader&apos;s free settlement balance.
            {badDebt === 0n ? ' Zero bad debt accrued to HousePool LPs on this liquidation.' : ''}
          </p>
        </>
      ) : (
        <div className="space-y-2 border border-brand-border/20 bg-app-bg/40 p-3.5 text-xs text-content-secondary">
          <p>
            Full on-chain receipt logs were unavailable for this request. Fee-share figures above
            reflect observed on-chain keeper bounty and live CfdEngine policy parameters; missing
            settlement legs are not shown as zero.
          </p>
          {directionalPnl != null ? (
            <p className="font-mono text-content-primary">
              Estimated directional P&amp;L vs entry: <ExactUsdgAmount value={directionalPnl} signed />
            </p>
          ) : null}
        </div>
      )}
    </div>
  )
}
