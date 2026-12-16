import { describe, expect, it } from 'vitest'
import { examplePosition, size, snapshot, start } from '../test/positionAttribution'
import { positionAttribution } from './positionAttribution'

describe('individual PLXY position attribution', () => {
  it('reconciles all six currencies, confidence adjustment, signed VPI and carry including commitment carry once', () => {
    const data = examplePosition()
    const { frames, warning } = positionAttribution(data)
    expect(warning).toBeNull()
    expect(frames.map(f => f.net)).toEqual([-10_250_000n, 39_750_000n, 101_000_000n])
    const final = frames[2]
    expect(final.amounts).toEqual([124_500_000n, -48_200_000n, 32_100_000n, 12_400_000n, -8_300_000n, 4_500_000n])
    expect(final.fx).toBe(117_000_000n)
    expect(final.fillImpact).toBe(-2_000_000n)
    expect(final.costs).toEqual([
      { label: 'Execution fees', value: -8_000_000n },
      { label: 'VPI charge', value: -4_000_000n },
      { label: 'Carry', value: -1_750_000n },
      { label: 'Execution rewards', value: -250_000n },
    ])
    for (const frame of frames) {
      expect(frame.costs!.reduce((sum, row) => sum + row.value, frame.fx + frame.fillImpact)).toBe(frame.net)
    }
    data.attribution!.samples = []
    expect(positionAttribution(data).frames.at(-1)).toEqual(final)
  })

  it('weights short moves by held size through increases, margin adds, and partial exits', () => {
    const data = examplePosition()
    const [open, close] = data.events
    data.position.side = 'short'
    data.position.fillCount = 4
    data.events = [
      open,
      { ...open, action: 'Add margin', activityType: 'Add margin', sizeDelta: '0', timestamp: start + 5 },
      { ...open, id: 'increase', action: 'Scale-in', orderId: '3', timestamp: start + 10, resultingSize: String(size * 2n) },
      { ...close, id: 'reduce', action: 'Partial close', orderId: '4', timestamp: start + 20, resultingSize: String(size) },
      close,
    ]
    const a = data.attribution!
    a.fills.increase = { oracle: snapshot(start + 10, 100_000), execution: null }
    a.fills.reduce = { oracle: snapshot(start + 20, 200_000), execution: null }
    a.fills.exit = { oracle: snapshot(start + 3600, 300_000), execution: null }
    a.samples = [snapshot(start + 15, 150_000)]
    const { frames } = positionAttribution(data)
    expect(frames.map(f => f.fx)).toEqual([0n, 10_000_000n, 20_000_000n, 30_000_000n, 40_000_000n])
    expect(frames.at(-1)?.net).toBeNull()
  })

  it('uses the exact open mark and shows differences from the ledger explicitly', () => {
    const data = examplePosition()
    data.events.pop()
    Object.assign(data.position, { status: 'open', currentSize: String(size), fillCount: 1, realizedPnlAssets: '0', unrealizedPnlAssets: '116000003' })
    data.attribution!.mark = data.attribution!.fills.exit!.oracle
    const latest = positionAttribution(data).frames.at(-1)!
    expect(latest.action).toBe('Latest mark')
    expect(latest.net).toBe(106_750_003n)
    expect(latest.costs).toContainEqual({ label: 'Price difference / rounding', value: 3n })
    data.markObservedAt = data.events[0].occurredAt
    expect(positionAttribution(data).warning).toContain('current mark')
  })

  it('preserves unexplained changes and does not count cash and claim moves twice', () => {
    const data = examplePosition()
    Object.assign(data.attribution!.fills.exit!.execution!.receipt, {
      postSettlementBalanceAssets: '1100000000', postTraderClaimBalanceAssets: '1000025',
    })
    const last = positionAttribution(data).frames.at(-1)!
    expect(last.net).toBe(101_000_025n)
    expect(last.costs).toContainEqual({ label: 'Unexplained settlement change', value: 25n })
  })

  it('uses receipt balances while settlement details are pending without guessing waivers', () => {
    const data = examplePosition()
    const execution = data.attribution!.fills.entry!.execution!
    execution.status = 'pending'
    execution.receipt.postSettlementBalanceAssets = '990750001'
    const last = positionAttribution(data).frames.at(-1)!
    expect(last.net).toBe(101_000_001n)
    expect(last.settlementPending).toBe(true)
    expect(last.costs).toContainEqual({ label: 'Unexplained settlement change', value: 1n })
  })

  it('withholds net when a receipt is missing or inconsistent, without hiding FX', () => {
    for (const change of ['missing', 'size']) {
      const data = examplePosition()
      const execution = data.attribution!.fills.entry!.execution!
      if (change === 'missing') delete execution.receipt.commitmentCarryAssets
      if (change === 'size') execution.receipt.postPositionSize = '1'
      expect(positionAttribution(data).frames.at(-1)).toMatchObject({ net: null, costs: null, fx: 117_000_000n })
    }
  })

  it('never substitutes an incomplete or mismatched oracle, skips invalid samples, and stops before liquidation', () => {
    const data = examplePosition()
    const a = data.attribution!
    a.samples[0].basketPrice = '100000001'
    expect(positionAttribution(data).frames).toHaveLength(2)
    data.events[1].activityType = 'Liquidated'
    expect(positionAttribution(data).warning).toMatch(/liquidation/)
    data.events[1].activityType = 'Close'
    delete a.fills.exit
    expect(positionAttribution(data).frames).toHaveLength(1)
    expect(positionAttribution(data).warning).toMatch(/missing/)
    delete a.fills.entry!.oracle.contributions['CHF/USD']
    expect(positionAttribution(data).frames).toEqual([])
    data.attribution = undefined
    expect(positionAttribution(data).frames).toEqual([])
  })
})
