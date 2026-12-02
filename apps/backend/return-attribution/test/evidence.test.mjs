import fs from 'node:fs'
import test from 'node:test'
import assert from 'node:assert/strict'
import { encodeFunctionData } from 'viem'
import { settlementAbi, TOPICS, decodeActions, decodeLpValuations, capitalEvent, topic } from '../evidence.mjs'
import { EntryLedger } from '../accounting.mjs'
const address = number => '0x' + number.toString(16).padStart(40, '0')
const word = n => BigInt(n).toString(16).padStart(64, '0')
const data = values => '0x' + values.map(word).join('')
const account = address(10)
const release = { contracts: Object.fromEntries(['cfdEngine', 'cfdEngineSettlementSidecar', 'orderRouter', 'pletherOracle', 'housePool', 'juniorVault', 'marginClearinghouse', 'settlementToken'].map((key, i) => [key, { address: address(i + 1) }])) }
const defaults = input => input.type === 'tuple' ? Object.fromEntries(input.components.map(field => [field.name, defaults(field)])) : input.type === 'bool' ? false : input.type === 'address' ? address(0) : 0n
const payOutCall = (from, to, recipient, amount) => ({
  type: 'CALL', from, to,
  input: topic('payOut(address,uint256)').slice(0, 10) + word(BigInt(recipient)) + word(amount),
})
const transferLog = (token, from, to, amount, logIndex) => ({
  address: token, topics: [TOPICS.transfer, data([BigInt(from)]), data([BigInt(to)])], data: data([amount]), logIndex: '0x' + logIndex.toString(16),
})
function settlement(kind, extraDelta = {}) {
  const entry = settlementAbi.find(item => item.name === 'execute' + kind)
  const args = entry.inputs.map(defaults)
  const { closeState, ...rest } = extraDelta
  Object.assign(args[0], { account, price: 101n, sizeDelta: 10n ** 20n, posSize: 10n ** 20n, valid: true, liquidatable: true, ...rest })
  if (closeState && args[0].closeState) Object.assign(args[0].closeState, closeState)
  if (kind === 'Liquidation') args[1] = 7n
  else args[2] = 7n
  return encodeFunctionData({ abi: settlementAbi, functionName: entry.name, args })
}
function evidence(kind = 'Open', shape = 'order') {
  const c = release.contracts
  const signatures = {
    order: 'updateOrderExecutionPrice(address,bytes[],(uint64,uint256,uint8,bool,bool))',
    batch: 'updateBatchOrderExecutionPrice(address,bytes[],(uint64,uint256,uint8,bool,bool),(bool,uint64,uint256,uint256,uint64,uint64))',
    batchV210: 'updateBatchOrderExecutionPrice(address,bytes[],(uint64,uint256,uint8,bool,bool),(bool,uint64,uint256,uint256,uint64,uint64,uint256[]))',
    liquidation: 'updateLiquidationBatchPrice(address,bytes[])',
  }
  const quote = shape === 'liquidation'
    ? [101n, 99n, 100n, 7n, 0n]
    : shape === 'batchV210'
      ? [1n, 101n, 100n, 7n, 0n, 60n, 0n, 0n, 0n, 320n, 1n, 1000n, 100n, 1n, 999n, 1001n, 224n, 0n]
      : [1n, 101n, 100n, 7n, 0n, 60n, 0n, 0n, 0n, ...(shape === 'batch' ? Array(6).fill(0n) : [])]
  return {
    trace: { type: 'CALL', calls: [
      { type: 'CALL', from: c.orderRouter.address, to: c.pletherOracle.address, input: topic(signatures[shape]).slice(0, 10), output: data(quote) },
      { type: 'CALL', from: c.cfdEngine.address, to: c.cfdEngineSettlementSidecar.address, input: settlement(kind) },
    ] },
    logs: [{ address: c.cfdEngine.address, topics: [TOPICS[kind.toLowerCase()], data([10n])], data: data([0n, 10n ** 20n, 101n, 0n]), logIndex: '0x3' }],
  }
}
for (const [kind, shape] of [['Open', 'order'], ['Close', 'batch'], ['Close', 'batchV210'], ['Liquidation', 'liquidation']]) {
  test(`${kind} decodes the pinned settlement ABI and ${shape} oracle return shape`, () => {
    const e = evidence(kind, shape), [action] = decodeActions(e.trace, e.logs, release)
    assert.equal(action.kind, kind); assert.equal(action.markPrice, 100n); assert.equal(action.logIndex, 3)
  })
}
test('forged caller, reverted ancestors, unmatched receipts and unsuccessful oracle results are rejected', () => {
  for (const mutate of [
    e => { e.trace.calls[1].from = address(99) },
    e => { e.trace.error = 'revert' },
    e => { e.logs[0].topics[1] = data([11n]) },
    e => { e.logs[0].data = data([0n, 1n, 101n, 0n]) },
    e => { e.trace.calls[0].output = data([0n, 101n, 100n, 7n, 0n, 60n, 0n, 0n, 0n]) },
    e => { e.trace.calls[0].from = address(99) },
  ]) {
    const e = evidence(); mutate(e); assert.throws(() => decodeActions(e.trace, e.logs, release))
  }
})
test('failed ancillary calls do not supply neutral prices', () => {
  const e = evidence();e.trace.calls[0] = { type: 'CALL', error: 'reverted', calls: [e.trace.calls[0]] }
  assert.throws(() => decodeActions(e.trace, e.logs, release), /neutral oracle quote/)
})
test('capital includes bootstrap assignment and excludes senior and unrecognized mints', () => {
  const c = release.contracts
  const log = { address: c.housePool.address, topics: [TOPICS.seed, data([0n]), data([10n])], data: data([100n, 100000n]), logIndex: '0x5' }
  assert.deepEqual(capitalEvent(log, release), { assetDelta: 100n, shareDelta: 100000n, logIndex: 5 })
  log.topics[0] = TOPICS.assigned
  assert.equal(capitalEvent(log, release).assetDelta, 100n)
  log.topics[1] = data([1n]); assert.equal(capitalEvent(log, release), undefined)
  log.address = c.juniorVault.address;log.topics[0] = TOPICS.redeem;log.data = data([100000n, 100n])
  assert.deepEqual(capitalEvent(log, release), { assetDelta: -100n, shareDelta: -100000n, logIndex: 5 })
})

test('decodes public deployed Open, Close and Liquidation receipts without regenerating their calldata', () => {
  const live = JSON.parse(fs.readFileSync(new URL('./fixtures/sepolia-settlements.json', import.meta.url)))
  const manifest = JSON.parse(fs.readFileSync(new URL('../../../../config/perps/arbitrum-sepolia-v2.0.0.json', import.meta.url)))
  assert.equal(live.sourceCommit, manifest.release.sourceCommit)
  assert.deepEqual(live.cases.map(item => item.kind).sort(), ['Close', 'Liquidation', 'Open'])
  for (const item of live.cases) {
    const [action] = decodeActions(item.trace, item.logs, manifest)
    assert.equal(action.kind, item.kind)
    assert.equal(action.markPrice.toString(), item.expectedMarkPrice)
    assert.equal(action.delta.price.toString(), item.expectedPrice)
    assert.equal(item.logs[0].transactionHash, item.transactionHash)
    assert.equal(item.logs[0].blockHash, item.blockHash)
  }
})

const lpFixture = () => JSON.parse(fs.readFileSync(new URL('./fixtures/sepolia-lp-valuation.json', import.meta.url)))
const deployedRelease = () => JSON.parse(fs.readFileSync(new URL('../../../../config/perps/arbitrum-sepolia-v2.0.0.json', import.meta.url)))
function eachCall(node, visit) { visit(node); for (const child of node.calls ?? []) eachCall(child, visit) }
test('the actual hourly LP settlement proves the entire previously unexplained valuation occurred before the deposit', () => {
  const e = lpFixture()
  const [boundary] = decodeLpValuations(e.trace, e.logs, deployedRelease())
  assert.equal(boundary.logIndex, 2)
  assert.equal(boundary.terminalPnlBeforeFlow - BigInt(e.previousTerminalPnl), BigInt(e.expectedValuationChangeUsdg))
  const contributionPp = Number(BigInt(e.expectedValuationChangeUsdg) * 10n ** 21n * 100n)
    / Number((BigInt(e.supplyBeforeFlow) + 1000n) * BigInt(e.periodStartDilutedSharePrice))
  assert.ok(Math.abs(contributionPp - 0.0004483698100118797) < 1e-15)
})
test('LP timing evidence accepts v2.1.0 checkpointCarryIndex() selector', () => {
  const manifest = deployedRelease()
  const e = lpFixture()
  eachCall(e.trace, node => {
    if (node.to === manifest.contracts.cfdEngine.address && node.input?.slice(0, 10) === topic('checkpointCarryIndexes()').slice(0, 10)) {
      node.input = topic('checkpointCarryIndex()').slice(0, 10)
    }
  })
  const [boundary] = decodeLpValuations(e.trace, e.logs, manifest)
  assert.equal(boundary.logIndex, 2)
})
test('LP timing evidence rejects mismatched receipts, missing NAV and nested engine mutations', () => {
  const manifest = deployedRelease()
  for (const mutate of [
    e => { const receipt = e.logs.find(log => log.address === manifest.contracts.juniorVault.address && log.topics[0] === TOPICS.deposit); receipt.data = data([1n, 2n]) },
    e => eachCall(e.trace, node => { if (node.to === manifest.contracts.cfdEngine.address && node.input === topic('terminalNavSnapshot()').slice(0, 10)) node.error = 'reverted' }),
    e => eachCall(e.trace, node => { if (node.to === manifest.contracts.cfdEngine.address && node.input?.slice(0, 10) === topic('checkpointCarryIndexes()').slice(0, 10)) node.input = topic('updateMarkPrice(uint256,uint64)').slice(0, 10) + word(1n) + word(1n) }),
    e => { e.trace.error = 'reverted' },
  ]) {
    const e = lpFixture(); mutate(e)
    assert.throws(() => decodeLpValuations(e.trace, e.logs, manifest))
  }
})

test('negative-VPI open binds trace payOut calls and Transfer receipts for fail-soft protocol fee top-up', () => {
  const c = release.contracts
  const negOpen = () => {
    const e = evidence('Open', 'order')
    e.trace.calls[1].input = settlement('Open', {
      sizeDelta: 527n * 10n ** 20n, newPosSize: 527n * 10n ** 20n, posSide: 1,
      posVpiAccruedDelta: -67646963n, poolRebatePayoutAssets: 47648931n, executionFeeAssets: 19998032n,
    })
    e.trace.calls[1].calls = [
      payOutCall(c.cfdEngineSettlementSidecar.address, c.housePool.address, c.marginClearinghouse.address, 47648931n),
      { ...payOutCall(c.cfdEngineSettlementSidecar.address, c.housePool.address, c.marginClearinghouse.address, 19998032n), error: 'execution reverted' },
      payOutCall(c.cfdEngineSettlementSidecar.address, c.housePool.address, c.marginClearinghouse.address, 7300688n),
    ]
    e.logs = [
      transferLog(c.settlementToken.address, c.housePool.address, c.marginClearinghouse.address, 47648931n, 1),
      transferLog(c.settlementToken.address, c.housePool.address, c.marginClearinghouse.address, 7300688n, 2),
      { address: c.cfdEngine.address, topics: [TOPICS.open, data([10n])], data: data([1n, 527n * 10n ** 20n, 101n, 0n]), logIndex: '0x3' },
    ]
    return e
  }
  const e = negOpen()
  const [action] = decodeActions(e.trace, e.logs, release)
  assert.equal(action.openPoolOutflow, 54949619n)
  const sources = new EntryLedger().apply(action)
  assert.equal(sources.netVpi, 12697344n)

  // Verify the saved 12.697344 USDG equals the exact +0.000012355859 pp Sepolia residual at block 329855884.
  const uncreditedFee = -action.delta.posVpiAccruedDelta - action.openPoolOutflow
  assert.equal(uncreditedFee, 12697344n)
  const pp = Number(uncreditedFee * 10n ** 21n * 100n * 10n ** 18n / ((101726128620434511n + 1000n) * 1010200146067645041n)) / 1e18
  assert.ok(Math.abs(pp - 0.000012355858949366899) < 1e-15)

  // Reject missing trace children, receipt/trace mismatch, and unexpected recipients.
  for (const mutate of [
    x => { delete x.trace.calls[1].calls },
    x => { x.logs[1].data = data([7300689n]) },
    x => { x.trace.calls[1].calls[0] = payOutCall(c.cfdEngineSettlementSidecar.address, c.housePool.address, address(99), 47648931n) },
    x => { x.logs[0] = transferLog(c.settlementToken.address, c.housePool.address, address(99), 47648931n, 1) },
  ]) {
    const mutated = negOpen(); mutate(mutated)
    assert.throws(() => decodeActions(mutated.trace, mutated.logs, release))
  }
  for (const missing of ['housePool', 'marginClearinghouse', 'settlementToken']) {
    const partial = { contracts: { ...release.contracts, [missing]: undefined } }
    assert.throws(() => decodeActions(negOpen().trace, negOpen().logs, partial), /bindings/)
  }
})

test('batch Close payout before PositionClosed does not bleed into a subsequent Open interval', () => {
  const c = release.contracts
  const e = evidence('Close', 'batch')
  e.trace.calls.push({
    type: 'CALL', from: c.cfdEngine.address, to: c.cfdEngineSettlementSidecar.address,
    input: settlement('Open', { posVpiAccruedDelta: -100n, poolRebatePayoutAssets: 60n, executionFeeAssets: 40n }),
    calls: [payOutCall(c.cfdEngineSettlementSidecar.address, c.housePool.address, c.marginClearinghouse.address, 80n)],
  })
  e.logs = [
    transferLog(c.settlementToken.address, c.housePool.address, c.marginClearinghouse.address, 500n, 1),
    { address: c.cfdEngine.address, topics: [TOPICS.close, data([10n])], data: data([0n, 10n ** 20n, 101n, 0n]), logIndex: '0x2' },
    transferLog(c.settlementToken.address, c.housePool.address, c.marginClearinghouse.address, 80n, 3),
    { address: c.cfdEngine.address, topics: [TOPICS.open, data([10n])], data: data([0n, 10n ** 20n, 101n, 0n]), logIndex: '0x4' },
  ]
  const actions = decodeActions(e.trace, e.logs, release)
  assert.equal(actions.length, 2)
  assert.equal(actions[0].kind, 'Close')
  assert.equal(actions[1].kind, 'Open')
  assert.equal(actions[1].openPoolOutflow, 80n)
})

test('close binds trace payOut calls and Transfer receipts for fail-soft protocol fee top-up', () => {
  const c = release.contracts
  const closeWithTopUp = () => {
    const e = evidence('Close', 'batchV210')
    e.trace.calls[1].input = settlement('Close', {
      sizeDelta: 10n ** 20n,
      side: 0,
      price: 101n,
      posVpiAccruedReduction: 100n,
      priceGainAssets: 50n,
      pricePayoutAssets: 50n,
      actionRebatePaidAssets: 20n,
      executionFeeAssets: 0n,
      actionProtocolFeeCreditedAssets: 0n,
      protocolFeeTopUpAssets: 10n,
      closeState: { vpiDeltaAssets: -30n, executionFeeAssets: 10n, frozenSpreadAssets: 0n },
    })
    e.trace.calls[1].calls = [
      // Engine pays immediate trader price gain (from engine, excluded from sidecar top-up math)
      payOutCall(c.cfdEngine.address, c.housePool.address, c.marginClearinghouse.address, 50n),
      // Sidecar pays action rebate (20) + fail-soft fee top-up (4 of 10 requested)
      payOutCall(c.cfdEngineSettlementSidecar.address, c.housePool.address, c.marginClearinghouse.address, 20n),
      payOutCall(c.cfdEngineSettlementSidecar.address, c.housePool.address, c.marginClearinghouse.address, 4n),
    ]
    e.logs = [
      transferLog(c.settlementToken.address, c.housePool.address, c.marginClearinghouse.address, 50n, 1),
      transferLog(c.settlementToken.address, c.housePool.address, c.marginClearinghouse.address, 20n, 2),
      transferLog(c.settlementToken.address, c.housePool.address, c.marginClearinghouse.address, 4n, 3),
      { address: c.cfdEngine.address, topics: [TOPICS.close, data([10n])], data: data([0n, 10n ** 20n, 101n, 0n]), logIndex: '0x4' },
    ]
    return e
  }
  const e = closeWithTopUp()
  const [action] = decodeActions(e.trace, e.logs, release)
  assert.equal(action.closeProtocolFeeTopUp, 4n)

  const ledger = new EntryLedger()
  ledger.apply({
    kind: 'Open', markPrice: 150n,
    delta: { account, sizeDelta: 10n ** 20n, newPosSize: 10n ** 20n, posSide: 0n, posVpiAccruedDelta: 100n },
  })
  const sources = ledger.apply(action)
  assert.equal(sources.settledTraderPnl, -50n)
  assert.equal(sources.netVpi, 76n)

  for (const mutate of [
    x => { delete x.trace.calls[1].calls },
    x => { x.logs[2].data = data([5n]) },
    x => { x.trace.calls[1].calls[2] = payOutCall(c.cfdEngineSettlementSidecar.address, c.housePool.address, c.marginClearinghouse.address, 11n) },
  ]) {
    const mutated = closeWithTopUp(); mutate(mutated)
    assert.throws(() => decodeActions(mutated.trace, mutated.logs, release))
  }
})
