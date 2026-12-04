import test from 'node:test'
import assert from 'node:assert/strict'
import { buildAttribution, effectiveSeniorRateBps, EntryLedger, isSeniorSeedOnly } from '../accounting.mjs'
function snap(block, assets = 999999n, supply = 999999000n, extra = {}) {
  return { block: BigInt(block), timestamp: BigInt(block) * 3600n, assets, supply, rawSupply: supply,
    sharePrice: (assets + 1n) * 10n ** 21n / (supply + 1000n), rawSenior: 0n,
    rawJunior: assets, highWaterMark: 0n, couponCheckpoint: 0n, seniorRateBps: 0n,
    terminalPnl: 0n, markFresh: true, ...extra }
}
const near = (actual, expected) => assert.ok(Math.abs(actual - expected) < 1e-10, `${actual} != ${expected}`)
const sumPp = report => Object.values(report.components).reduce((sum, value) => sum + value.contributionPp, 0)
const report = (start, entries) => buildAttribution(start, entries.at(-1).snapshot, entries)
test('income around a deposit uses contemporaneous supply, not average capital', () => {
  const result = report(snap(1), [
    { snapshot: snap(2, 1099999n), events: [{ sources: { netVpi: 100000n } }] },
    { snapshot: snap(3, 2199999n, 1999999000n), events: [{ shareDelta: 1000000000n, assetDelta: 1100000n }] },
    { snapshot: snap(4, 2419999n, 1999999000n), events: [{ sources: { realizedCarry: 220000n } }] },
  ])
  near(result.components.netVpi.contributionPp, 10)
  near(result.components.realizedCarry.contributionPp, 11)
  near(sumPp(result), 21)
  assert.equal(result.netReturnUsdg, '320000')
  assert.deepEqual(result.notes, [])
})
test('withdrawals are neutral; subsequent income belongs to remaining shares', () => {
  const result = report(snap(1), [
    { snapshot: snap(2, 499999n, 499999000n), events: [{ shareDelta: -500000000n, assetDelta: -500000n }] },
    { snapshot: snap(3, 549999n, 499999000n), events: [{ sources: { liquidationFees: 50000n } }] },
  ])
  near(sumPp(result), 10)
  assert.equal(result.netReturnUsdg, '50000')
})
test('same-block cash events use capital-flow log ordering', () => {
  const result = report(snap(1), [{ snapshot: snap(2, 2299999n, 1999999000n), events: [
    { sources: { netVpi: 100000n } }, { shareDelta: 1000000000n, assetDelta: 1100000n },
    { sources: { realizedCarry: 100000n } },
  ] }])
  near(result.components.netVpi.contributionPp, 10)
  near(result.components.realizedCarry.contributionPp, 5)
  near(sumPp(result), 15)
  assert.equal(result.netReturnUsdg, '200000')
})
test('issued shares already accrued in effective supply are not diluted twice', () => {
  const start = snap(1), accrued = snap(2, start.assets, 1099999000n, { rawSupply: start.rawSupply })
  const issued = snap(3, start.assets, accrued.supply)
  const result = report(start, [{ snapshot: accrued, events: [] }, { snapshot: issued, events: [] }])
  near(result.components.maintenanceDilution.contributionPp, -100 / 11)
  assert.equal(result.components.maintenanceDilution.amountUsdg, '-90909')
  near(sumPp(result), Number(issued.sharePrice - start.sharePrice) / Number(start.sharePrice) * 100)
})
test('valuation is measured independently and unknown changes remain explicit', () => {
  const result = report(snap(1), [{ snapshot: snap(2, 1049999n, 999999000n, { terminalPnl: 20000n }), events: [] }])
  near(result.components.openPositionValuation.contributionPp, 2)
  assert.equal(result.netReturnUsdg, '50000')
  assert.ok(result.notes.some(note => note.includes('reconciliation difference')))
  near(sumPp(result), 2)
})
test('ambiguous intra-block valuation timing remains in an explained residual', () => {
  const result = report(snap(1), [{ snapshot: snap(2, 2019999n, 1999999000n, { terminalPnl: 20000n }), events: [{ shareDelta: 1000000000n, assetDelta: 1000000n }] }])
  assert.equal(result.components.openPositionValuation.amountUsdg, '0')
  assert.ok(result.notes.some(note => note.includes('intra-block timing')))
})
test('coupon accrual and checkpoint payment are not charged twice', () => {
  const extra = { rawSenior: 315360000n, highWaterMark: 315360000n, seniorRateBps: 100n, couponCheckpoint: 3600n }
  const start = snap(1, 999999n, 999999000n, extra)
  const pending = snap(2, 999639n, 999999000n, { ...extra, rawJunior: 999999n })
  const paid = snap(3, 999279n, 999999000n, { ...extra, rawSenior: 315360720n, highWaterMark: 315360720n, couponCheckpoint: 10800n })
  const result = report(start, [{ snapshot: pending, events: [] }, { snapshot: paid, events: [] }])
  assert.equal(result.components.seniorCoupon.amountUsdg, '-720')
  near(result.components.seniorCoupon.contributionPp, -0.072)
})
test('seed-only senior vault accrues zero coupon across bootstrap and activates cleanly on deposit', () => {
  // Mirrors Sepolia v2.1.0 bootstrap: 1 USDG Junior & Senior seeds with 800 bps configured rate,
  // 52h at 1 USDG Junior supply, Junior deposits to 401M USDG, then Senior exits seed-only at 40M USDG.
  const seedFloor = 1_000_000_000n
  const seedExtra = {
    rawSenior: 1_000_000n, highWaterMark: 1_000_000n, seniorRateBps: 800n,
    seniorSupply: seedFloor, seniorSeedShareFloor: seedFloor,
  }
  const t0 = 1795802400n
  const tCkpt0 = 1795797523n
  const t1 = 1795989615n
  const t2 = 1796022015n
  const t3 = 1796025600n
  const expectedCoupon = 40_000_000_000_000n * 800n * (t3 - t2) / (10000n * 31536000n)
  assert.equal(expectedCoupon, 363_774_733n)

  const start = snap(1, 1_000_000n, 1_000_000_000n, { ...seedExtra, timestamp: t0, couponCheckpoint: tCkpt0 })
  const juniorDeposit = snap(2, 401_000_001_000_000n, 401_000_001_000_000_000n, {
    ...seedExtra, timestamp: t1, couponCheckpoint: t1,
  })
  const seniorDeposit = snap(3, 401_000_001_000_000n, 401_000_001_000_000_000n, {
    ...seedExtra, timestamp: t2, couponCheckpoint: t2,
    rawSenior: 40_000_000_000_000n, highWaterMark: 40_000_000_000_000n, seniorSupply: 40_000_000_000_000_000n,
  })
  const afterAccrual = snap(4, 401_000_001_000_000n - expectedCoupon, 401_000_001_000_000_000n, {
    ...seedExtra, timestamp: t3, couponCheckpoint: t2,
    rawSenior: 40_000_000_000_000n, highWaterMark: 40_000_000_000_000n, seniorSupply: 40_000_000_000_000_000n,
    rawJunior: 401_000_001_000_000n,
  })

  const result = report(start, [
    { snapshot: juniorDeposit, events: [{ shareDelta: 401_000_000_000_000_000n, assetDelta: 401_000_000_000_000n, terminalPnlBeforeFlow: 0n }] },
    { snapshot: seniorDeposit, events: [] },
    { snapshot: afterAccrual, events: [] },
  ])
  assert.equal(result.components.seniorCoupon.amountUsdg, (-expectedCoupon).toString())
  assert.equal(result.netReturnUsdg, (-expectedCoupon).toString())
  const observedPp = Number(afterAccrual.sharePrice - start.sharePrice) / Number(start.sharePrice) * 100
  near(sumPp(result), observedPp)
  assert.deepEqual(result.notes, [])
})
test('senior seed-only detection matches HousePool dust rule and return-to-seed redemptions', () => {
  const floor = 1_000_000_000n
  // Unburnable zero-payout dust: 1000 shares above floor at 1 USDG exposure ->
  // floor(1000 * 1_000_001 / (1_000_001_000 + 1000)) === 0
  const dustSnap = snap(1, 1_000_000n, 1_000_000_000n, {
    rawSenior: 1_000_000n, highWaterMark: 1_000_000n, seniorRateBps: 800n,
    seniorSupply: floor + 1000n, seniorSeedShareFloor: floor,
  })
  assert.equal(isSeniorSeedOnly(dustSnap), true)
  assert.equal(effectiveSeniorRateBps(dustSnap), 0n)

  // 1001 shares above floor yields 1 raw USDG payout -> active (not seed-only)
  const activeSnap = { ...dustSnap, seniorSupply: floor + 1001n }
  assert.equal(isSeniorSeedOnly(activeSnap), false)
  assert.equal(effectiveSeniorRateBps(activeSnap), 800n)

  // Returning to seed-only after Senior redemptions pays pre-redemption coupon once, then accrues 0.
  const start = snap(1, 999999n, 999999000n, {
    rawSenior: 315360000n, highWaterMark: 315360000n, seniorRateBps: 100n, couponCheckpoint: 3600n,
    seniorSupply: 315360000000n, seniorSeedShareFloor: floor,
  })
  const redeemedToSeed = snap(2, 999639n, 999999000n, {
    rawSenior: 1_000_000n, highWaterMark: 1_000_000n, seniorRateBps: 100n, couponCheckpoint: 7200n,
    seniorSupply: floor, seniorSeedShareFloor: floor,
  })
  const laterSeedOnly = snap(3, 999639n, 999999000n, {
    rawSenior: 1_000_000n, highWaterMark: 1_000_000n, seniorRateBps: 100n, couponCheckpoint: 7200n,
    seniorSupply: floor, seniorSeedShareFloor: floor,
  })
  const result = report(start, [{ snapshot: redeemedToSeed, events: [] }, { snapshot: laterSeedOnly, events: [] }])
  assert.equal(result.components.seniorCoupon.amountUsdg, '-360')
  near(result.components.seniorCoupon.contributionPp, -0.036)
  assert.deepEqual(result.notes, [])
})
test('impairment, stale period boundaries and missing boundaries fail closed', () => {
  const start = snap(1)
  for (const extra of [{ markFresh: false }, { rawSenior: 1n, highWaterMark: 2n }])
    assert.throws(() => report(start, [{ snapshot: snap(2, 999999n, 999999000n, extra), events: [] }]))
  assert.throws(() => buildAttribution(start, snap(3), [{ snapshot: snap(2), events: [] }]), /boundary missing/)
})
const account = '0x' + '12'.repeat(20)
const open = lots => ({ kind: 'Open', markPrice: 100n, delta: { account, sizeDelta: lots * 10n ** 20n, newPosSize: lots * 10n ** 20n, posSide: 0n, posVpiAccruedDelta: 5n } })
const close = (lots, mark = 120n, extra = {}) => ({ kind: 'Close', markPrice: mark, frozenSpreadPaid: 0n, delta: {
  account, sizeDelta: lots * 10n ** 20n, side: 0n, pricePnlClaimConsumedAssets: 0n,
  pricePnlPledgeConsumedAssets: 22n * lots, priceGainAssets: 0n, pendingCarryAssets: 0n, realizedCarryAssets: 0n,
  actionChargeWithheldAssets: 0n, actionChargeCollectedAssets: 0n, actionChargeAssessedAssets: 0n,
  vpiRebateReserveBeforeAssets: 0n, vpiRebateReserveAfterAssets: 0n, executionFeeAssets: 0n, actionRebatePaidAssets: 0n,
  closeState: { vpiDeltaAssets: 0n, executionFeeAssets: 0n, frozenSpreadAssets: 0n }, ...extra,
} })
test('entry history separates confidence from PnL across partial closes', () => {
  const ledger = new EntryLedger(); ledger.apply(open(10n))
  const first = ledger.apply(close(4n)), second = ledger.apply(close(6n))
  assert.equal(first.settledTraderPnl, 80n); assert.equal(first.oracleSpread, 8n)
  assert.equal(second.settledTraderPnl, 120n); assert.equal(second.oracleSpread, 12n)
  assert.equal(ledger.positions.size, 0)
})
test('trader gains are negative and uncollectible losses never become earnings', () => {
  const ledger = new EntryLedger(); ledger.apply(open(10n))
  const gain = ledger.apply(close(5n, 90n, { pricePnlPledgeConsumedAssets: 0n, priceGainAssets: 45n }))
  assert.equal(gain.settledTraderPnl, -50n); assert.equal(gain.oracleSpread, 5n)
  const capped = ledger.apply(close(5n, 120n, { pricePnlPledgeConsumedAssets: 20n }))
  assert.equal(capped.settledTraderPnl, 20n); assert.equal(capped.oracleSpread, 0n)
})
test('only collected frozen spread/carry are recognized, excluding prior carry realization', () => {
  const ledger = new EntryLedger()
  const opened = ledger.apply(open(1n))
  assert.equal(opened.netVpi, 0n)
  const action = close(1n, 120n, { pendingCarryAssets: 10n, realizedCarryAssets: 4n,
    actionChargeCollectedAssets: 13n, actionChargeAssessedAssets: 19n, executionFeeAssets: 2n,
    closeState: { vpiDeltaAssets: 3n, executionFeeAssets: 2n, frozenSpreadAssets: 8n } })
  action.frozenSpreadPaid = 2n
  const sources = ledger.apply(action)
  assert.equal(sources.realizedCarry, 6n); assert.equal(sources.netVpi, 8n)
  assert.equal(sources.oracleSpread, 4n)
})
test('liquidations release deferred positive VPI and net negative-VPI clawback against pool receivable', () => {
  const posLedger = new EntryLedger()
  assert.equal(posLedger.apply(open(1n)).netVpi, 0n)
  const posLiq = close(1n); posLiq.kind = 'Liquidation'; posLiq.delta.posSize = posLiq.delta.sizeDelta
  Object.assign(posLiq.delta, { pendingCarryAssets: 10n, realizedCarryAssets: 3n, actionChargeAssessedAssets: 7n,
    actionChargeCollectedAssets: 4n, lpLiquidationFeeAssets: 6n })
  const posSources = posLedger.apply(posLiq)
  assert.equal(posSources.liquidationFees, 6n); assert.equal(posSources.netVpi, 5n); assert.equal(posSources.realizedCarry, 4n)

  const negLedger = new EntryLedger()
  const negOpen = negLedger.apply({
    kind: 'Open', markPrice: 100n, openPoolOutflow: 5n,
    delta: { account, sizeDelta: 10n ** 20n, newPosSize: 10n ** 20n, posSide: 0n, posVpiAccruedDelta: -5n, poolRebatePayoutAssets: 5n },
  })
  assert.equal(negOpen.netVpi, 0n)
  const negLiq = close(1n); negLiq.kind = 'Liquidation'; negLiq.delta.posSize = negLiq.delta.sizeDelta
  Object.assign(negLiq.delta, { pendingCarryAssets: 10n, realizedCarryAssets: 3n, actionChargeAssessedAssets: 12n,
    actionChargeCollectedAssets: 9n, lpLiquidationFeeAssets: 6n })
  const negSources = negLedger.apply(negLiq)
  assert.equal(negSources.liquidationFees, 6n); assert.equal(negSources.netVpi, 0n); assert.equal(negSources.realizedCarry, 4n)
})

test('stale intermediate pool fallbacks do not turn preview changes into trading income', () => {
  const start = snap(1), intermediate = snap(2, 799999n, 999999000n, { markFresh: false })
  const end = snap(3)
  const result = report(start, [{ snapshot: intermediate, events: [] }, { snapshot: end, events: [] }])
  near(sumPp(result), 0); assert.equal(result.netReturnUsdg, '0')
  assert.ok(result.notes.some(note => note.includes('temporarily stale')))
  assert.throws(() => report(start, [{ snapshot: { ...intermediate, supply: 1099999000n }, events: [] }, { snapshot: { ...end, supply: 1099999000n }, events: [] }]), /Maintenance dilution requires fresh/)
})

test('consecutive stale previews preserve collected income without inventing a price loss', () => {
  const start = snap(1), end = snap(4, 1009999n)
  const result = report(start, [
    { snapshot: snap(2, 799999n, 999999000n, { markFresh: false }), events: [] },
    { snapshot: snap(3, 809999n, 999999000n, { markFresh: false }), events: [{ sources: { netVpi: 10000n } }] },
    { snapshot: end, events: [] },
  ])
  near(sumPp(result), 1)
  assert.equal(result.components.netVpi.amountUsdg, '10000')
  assert.equal(result.components.settledTraderPnl.amountUsdg, '0')
  assert.equal(result.components.openPositionValuation.amountUsdg, '0')
  assert.equal(result.netReturnUsdg, '10000')
  assert.equal(result.notes.length, 1)
  assert.throws(() => report({ ...start, markFresh: false }, [{ snapshot: end, events: [] }]), /fresh period boundaries/)
})

test('trace-proven valuation before a deposit uses the shares outstanding before minting', () => {
  const end = snap(2, 2199999n, 1999999000n, { terminalPnl: 100000n })
  const result = report(snap(1), [{ snapshot: end, events: [{
    shareDelta: 1000000000n, assetDelta: 1100000n, terminalPnlBeforeFlow: 100000n,
  }] }])
  near(sumPp(result), 10)
  assert.equal(result.components.openPositionValuation.amountUsdg, '100000')
  assert.equal(result.netReturnUsdg, '100000')
  assert.deepEqual(result.notes, [])
})
test('valuation after a deposit uses the larger supply and does not credit deposited capital', () => {
  const end = snap(2, 2099999n, 1999999000n, { terminalPnl: 100000n })
  const result = report(snap(1), [{ snapshot: end, events: [{
    shareDelta: 1000000000n, assetDelta: 1000000n, terminalPnlBeforeFlow: 0n,
  }] }])
  near(sumPp(result), 5)
  assert.equal(result.netReturnUsdg, '100000')
  assert.deepEqual(result.notes, [])
})
test('a valuation rise before a deposit and reversal after it can earn a holder a return with zero net pool income', () => {
  const end = snap(2, 2099999n, 1999999000n)
  const result = report(snap(1), [{ snapshot: end, events: [{
    shareDelta: 1000000000n, assetDelta: 1100000n, terminalPnlBeforeFlow: 100000n,
  }] }])
  near(sumPp(result), 5)
  assert.equal(result.components.openPositionValuation.amountUsdg, '0')
  assert.equal(result.netReturnUsdg, '0')
  assert.deepEqual(result.notes, [])
})
test('multiple deposits in one block use their own observed valuation boundaries', () => {
  const end = snap(2, 3599999n, 2999999000n, { terminalPnl: 300000n })
  const result = report(snap(1), [{ snapshot: end, events: [
    { shareDelta: 1000000000n, assetDelta: 1100000n, terminalPnlBeforeFlow: 100000n },
    { shareDelta: 1000000000n, assetDelta: 1200000n, terminalPnlBeforeFlow: 300000n },
  ] }])
  near(sumPp(result), 20)
  assert.equal(result.netReturnUsdg, '300000')
  assert.deepEqual(result.notes, [])
})

test('negative-VPI open nets receivable against pool outflow and recognizes fail-soft fee savings', () => {
  // Mirrors Arbitrum Sepolia order #9717: -67.646963 USDG gross VPI rebate,
  // 19.998032 USDG execution fee, 47.648931 USDG trader payout, 7.300688 USDG free-cash top-up.
  // Under Core v2.1.0, totalNegativeVpiAccruedAssets increases by +67.646963 while cash decreases by
  // 54.949619, leaving +12.697344 USDG net distributable gain from the forgone treasury fee top-up.
  const ledger = new EntryLedger()
  const sources = ledger.apply({
    kind: 'Open', markPrice: 94867329n, openPoolOutflow: 54949619n,
    delta: {
      account, sizeDelta: 527n * 10n ** 20n, newPosSize: 527n * 10n ** 20n, posSide: 1n,
      posVpiAccruedDelta: -67646963n, poolRebatePayoutAssets: 47648931n,
    },
  })
  assert.equal(sources.netVpi, 12697344n)

  // Full top-up on a negative-VPI open is LP-neutral (receivable offsets cash outflow).
  const fullTopUp = new EntryLedger().apply({
    kind: 'Open', markPrice: 94867329n, openPoolOutflow: 67646963n,
    delta: {
      account, sizeDelta: 527n * 10n ** 20n, newPosSize: 527n * 10n ** 20n, posSide: 1n,
      posVpiAccruedDelta: -67646963n, poolRebatePayoutAssets: 47648931n,
    },
  })
  assert.equal(fullTopUp.netVpi, 0n)

  // When |vpi| <= executionFee and top-up fails soft to 0, LP equity rises by the full uncredited receivable.
  const zeroTopUp = new EntryLedger().apply({
    kind: 'Open', markPrice: 100n, openPoolOutflow: 0n,
    delta: {
      account, sizeDelta: 10n ** 20n, newPosSize: 10n ** 20n, posSide: 0n,
      posVpiAccruedDelta: -14118532n, poolRebatePayoutAssets: 0n,
    },
  })
  assert.equal(zeroTopUp.netVpi, 14118532n)

  // Fail closed on missing or out-of-bounds outflows.
  const negOpen = extra => ({
    kind: 'Open', markPrice: 100n,
    delta: {
      account, sizeDelta: 10n ** 20n, newPosSize: 10n ** 20n, posSide: 0n,
      posVpiAccruedDelta: -67646963n, poolRebatePayoutAssets: 47648931n,
    }, ...extra,
  })
  assert.throws(() => new EntryLedger().apply(negOpen({})), /missing pool outflow/)
  assert.throws(() => new EntryLedger().apply(negOpen({ openPoolOutflow: 47648930n })), /out of bounds/)
  assert.throws(() => new EntryLedger().apply(negOpen({ openPoolOutflow: 67646964n })), /out of bounds/)
  assert.throws(() => new EntryLedger().apply({ ...open(1n), openPoolOutflow: 1n }), /cannot pay out/)
})

test('deferred positive VPI and close rebate fee top-ups reconcile across open and partial/full closes', () => {
  const ledger = new EntryLedger()
  const opened = ledger.apply({
    kind: 'Open', markPrice: 100n,
    delta: { account, sizeDelta: 10n * 10n ** 20n, newPosSize: 10n * 10n ** 20n, posSide: 0n, posVpiAccruedDelta: 100n },
  })
  assert.equal(opened.netVpi, 0n)

  // Partial close of 4/10 lots releases +40 deferred VPI, pays -15 net close rebate and 5 protocol fee top-up (net +20).
  const partial = ledger.apply(close(4n, 100n, {
    pricePnlPledgeConsumedAssets: 0n,
    posVpiAccruedReduction: 40n,
    executionFeeAssets: 0n,
    actionProtocolFeeCreditedAssets: 0n,
    protocolFeeTopUpAssets: 5n,
    actionRebatePaidAssets: 15n,
    closeState: { vpiDeltaAssets: -20n, executionFeeAssets: 5n, frozenSpreadAssets: 0n },
  }))
  assert.equal(partial.netVpi, 20n)

  // Remaining 6/10 lots close with 60 deferred VPI, -25 close VPI offsetting 10 execution fee + 20 carry:
  // actionChargeAssessed = 5, fee = 5, credited = 5, requested top-up = 5, fail-soft actual top-up = 2 -> netVpi = 60 - 2 = 58.
  const full = ledger.apply({
    ...close(6n, 100n, {
      pricePnlPledgeConsumedAssets: 0n,
      posVpiAccruedReduction: 60n,
      pendingCarryAssets: 20n,
      realizedCarryAssets: 0n,
      actionChargeAssessedAssets: 5n,
      actionChargeCollectedAssets: 5n,
      executionFeeAssets: 5n,
      actionProtocolFeeCreditedAssets: 5n,
      protocolFeeTopUpAssets: 5n,
      actionRebatePaidAssets: 0n,
      closeState: { vpiDeltaAssets: -25n, executionFeeAssets: 10n, frozenSpreadAssets: 0n },
    }),
    closeProtocolFeeTopUp: 2n,
  })
  assert.equal(full.realizedCarry, 0n)
  assert.equal(full.netVpi, 58n)

  // Reconcile end-to-end against HousePool distributable assets (start 999999 -> open +0 -> partial +20 -> full +58).
  const result = report(snap(1, 999999n), [
    { snapshot: snap(2, 999999n), events: [{ sources: opened }] },
    { snapshot: snap(3, 1000019n), events: [{ sources: partial }] },
    { snapshot: snap(4, 1000077n), events: [{ sources: full }] },
  ])
  assert.equal(result.components.netVpi.amountUsdg, '78')
  assert.equal(result.netReturnUsdg, '78')
  assert.deepEqual(result.notes, [])
})
