import { describe, expect, it } from 'vitest'
import archive from '../../public/hedge-data/ecb.json'
import { dollar, fxScale, inUnits, referenceMarket, shockedMarket, type Market } from './basket'
import { simulationCsv } from './export'
import { indexCurrencies } from './reference'
import { offsettingMoves, parallelMove } from './scenarios'
import { backtest, compareCoverage, economics, openHedge, risingCosts, runwayDays, sensitivity, stressTest, type Inputs } from './simulation'

const rates = {
  ...referenceMarket(archive[0]).rates,
  EUR: 1_175_000_000_000n, JPY: 6_380_000_000n, GBP: 1_344_800_000_000n, CAD: 728_800_000_000n,
  SEK: 108_600_000_000n, CHF: 1_261_000_000_000n, USD: fxScale, PLN: fxScale / 4n,
}

const base = shockedMarket({ date: '2026-01-05', rates } as Market, {})
const input: Inputs = {
  treasury: 10_000n * dollar, expenses: [{ currency: 'EUR', monthly: 500n * dollar }],
  coverage: 100, leverage: 2, annualCarryBps: 500, vpiBps: 0, adverseBps: 0,
}
const plusTen = Object.fromEntries(indexCurrencies.map(c => [c, 1000]))
const quotes = archive.map(referenceMarket)

describe('FX conversion and short USD exposure', () => {
  it('converts from currency per EUR into USD per unit on one observation', () => {
    const market = referenceMarket({ ...archive[0], USD: '1.2', JPY: '150', GBP: '0.8', PLN: '4' })
    expect(market.rates.EUR).toBe(1_200_000_000_000n)
    expect(market.rates.JPY).toBe(8_000_000_000n)
    expect(market.rates.GBP).toBe(1_500_000_000_000n)
    expect(market.rates.PLN).toBe(300_000_000_000n)
    expect(market.rates.USD).toBe(fxScale)
  })

  it('floors each component and lets weights drift from the reference basket', () => {
    expect(base.raw).toBe(100_000_000n)
    expect(base.contributions).toEqual({ EUR: 57_600_000n, JPY: 13_600_000n, GBP: 11_900_000n, CAD: 9_100_000n, SEK: 4_200_000n, CHF: 3_600_000n })
    const isolated = shockedMarket(base, { EUR: 1000 })
    expect(isolated.raw).toBe(105_760_000n)
    expect(shockedMarket(base, plusTen).raw).toBe(110_000_000n)
    expect(shockedMarket(base, { PLN: 1000 }).raw).toBe(base.raw)
    expect(shockedMarket(base, { USD: 1000 }).rates.USD).toBe(fxScale)
    expect(shockedMarket(base, { JPY: 1 }).contributions.JPY).toBe(13_601_342n)
  })

  it('earns positive gross P&L on weaker USD but keeps cross-currency basis risk', () => {
    const { hedge, outcome } = stressTest(input, base, { EUR: 1000 }, 0, false)
    expect(hedge.lots).toBe(100n)
    expect(outcome.close?.gross).toBe(576n * dollar)
    expect(outcome.monthly).toBe(646_250_000n)
    expect(outcome.plain.months).toBeCloseTo(10000 / 646.25)
    expect(outcome.plain.power).toBeCloseTo(10000 / 1.2925)
    expect(outcome.hedged?.months).toBeLessThan(10000 / 587.50)
    expect(sensitivity(hedge, 'EUR')).toEqual({ spending: 100, offset: 57.6, residual: -42.4 })
    expect(sensitivity(hedge, 'JPY').spending).toBe(0)
    expect(stressTest(input, base, { EUR: -1000 }, 0, false).outcome.close?.gross).toBe(-576n * dollar)
  })

  it('only changes runway when a single monthly bill changes, even for small local amounts', () => {
    const example = (monthly: bigint) => stressTest({
      ...input, expenses: [{ currency: 'JPY', monthly }],
    }, base, { JPY: 100 }, 30, false).outcome
    const one = example(dollar)
    const two = example(2n * dollar)
    const large = example(140_000n * dollar)
    expect(one.plain.power).toBe(large.plain.power)
    expect(one.hedged?.power).toBe(large.hedged?.power)
    expect(one.plain.months).toBeCloseTo(two.plain.months * 2, 6)
    expect(runwayDays(one)).toBeCloseTo(runwayDays(two)! * 2, 6)
  })

  it('normalizes the hedge at entry, excludes USD bills and values a fixed mix at current FX', () => {
    const mixed: Inputs = { ...input, expenses: [
      { currency: 'EUR', monthly: 400n * dollar },
      { currency: 'USD', monthly: 470n * dollar },
    ] }
    const { hedge, outcome } = stressTest(mixed, base, plusTen, 0, false)
    expect(hedge.target).toBe(5000n * dollar)
    expect(hedge.monthly).toBe(940n * dollar)
    expect(outcome.monthly).toBe(987n * dollar)
    expect(outcome.close?.gross).toBe(500n * dollar)
    expect(outcome.plain.power).toBeCloseTo(10000 * 940 / 987)
    expect(outcome.hedged!.power).toBeCloseTo(10000 - inUnits(outcome.close!.cost) * 940 / 987)
    const shifted = openHedge(mixed, shockedMarket(base, plusTen))
    expect(shifted.lots * 110_000_000n).toBe(shifted.notional)
    expect(shifted.notional).toBeLessThanOrEqual(shifted.target)
    expect(shifted.target - shifted.notional).toBeLessThan(110_000_000n)
    expect(shifted.maxProfit).toBeLessThan(shifted.target)
  })

  it('never opens or charges a hedge for USD-only bills or zero coverage', () => {
    for (const settings of [{ ...input, coverage: 0 }, { ...input, expenses: [{ currency: 'USD' as const, monthly: dollar }] }]) {
      const result = backtest(settings, quotes, 365)
      expect(result.hedge.lots).toBe(0n)
      expect(result.worst).toBeNull()
      expect(result.points.every(p => p.close?.cost === 0n && runwayDays(p) === 0)).toBe(true)
      expect(result.effectiveness).toBe(settings.coverage ? null : 0)
    }
  })
})

describe('Core v2.3.0 cost and collateral assumptions', () => {
  it('uses separate entry/exit notionals, capped opening reward and bounded maximum profit for carry', () => {
    const { outcome } = stressTest(input, base, plusTen, 365, false)
    expect(outcome.close).toMatchObject({
      gross: 1000n * dollar, fees: 8_400_000n, carry: 500n * dollar,
      cost: 508_650_000n, net: 491_350_000n,
    })
    expect(outcome.hedged?.usd).toBe(10_491_350_000n)
    expect(runwayDays(outcome)).toBeCloseTo(491.35 / 646.25 * 365 / 12)
    const high = openHedge(input, shockedMarket(base, plusTen))
    expect(high.maxProfit).toBe(high.lots * 90_000_000n)
    expect(openHedge({ ...input, coverage: 10 }, base).reward).toBe(100_000n)
    expect(openHedge({ ...input, coverage: 9 }, base).belowMinimum).toBe(true)
  })

  it('prices adverse fills in opposite directions and waives the closing shift on a frozen close', () => {
    const settings = { ...input, adverseBps: 2, vpiBps: 10 }
    const live = stressTest(settings, base, {}, 0, false)
    expect(live.outcome.close).toMatchObject({
      gross: 0n, confidence: 4n * dollar, fees: 8n * dollar, vpi: 20n * dollar, cost: 32_250_000n,
    })
    expect(live.hedge.margin).toBe(4_985_997_200n)
    const frozen = stressTest(settings, base, {}, 0, true)
    expect(frozen.outcome.close).toMatchObject({ confidence: 2n * dollar, frozenSpread: 50n * dollar })
  })

  it('checks close-only and carry risk even without any change in FX', () => {
    const settings = { ...input, leverage: 50 }
    expect(stressTest(settings, base, {}, 0, false).risk?.reason).toBeNull()
    expect(stressTest(settings, base, {}, 0, true).risk?.reason).toBe('maintenance')
    const depleted = stressTest(settings, base, {}, 150, false)
    expect(depleted.risk?.reason).toBe('carry')
    expect(depleted.outcome.hedged).toBeNull()
    expect(runwayDays(depleted.outcome)).toBeNull()
    expect(economics.fadMarginBps).toBe(200)
  })

  it('stops across a publication gap and never resurrects a breached hedge', () => {
    const gap = backtest({ ...input, leverage: 50 }, [base, { ...base, date: '2026-01-09' }, { ...base, date: '2026-01-12' }], 30)
    expect(gap.breach).toMatchObject({ date: '2026-01-06', closeOnly: true })
    expect(gap.points.at(-1)?.hedged).toBeNull()
    const hit = { ...shockedMarket(base, { EUR: -1500 }), date: '2026-01-06' }
    const result = backtest({ ...input, leverage: 20 }, [base, hit, { ...base, date: '2026-01-07' }], 30)
    expect(result.breach?.date).toBe('2026-01-06')
    expect(result.points.map(p => p.hedged === null)).toEqual([false, true, true])
    expect(result.effectiveness).toBeNull()
  })

  it('spans one calendar year of dated quotes, reports variance reduction and does not rebalance', () => {
    const { points, hedge, effectiveness } = backtest(input, quotes, 365)
    expect(points.length).toBeGreaterThan(240)
    expect(points.at(-1)!.days).toBeGreaterThanOrEqual(360)
    expect(points.at(-1)!.days).toBeLessThanOrEqual(365)
    expect(Number.isFinite(effectiveness)).toBe(true)
    for (const point of points) {
      expect(point.close!.gross).toBe(hedge.lots * point.market.raw - hedge.notional)
      expect(point.close!.cost + point.close!.net).toBe(point.close!.gross)
    }
  })
})

describe('Overlapping 30-day scenarios', () => {
  const history = [
    base,
    { ...base, date: '2026-01-06' },
    { ...base, date: '2026-01-07' },
    { ...shockedMarket(base, parallelMove(200)), date: '2026-02-04' },
    { ...shockedMarket(base, offsettingMoves(base, 'EUR')), date: '2026-02-05' },
    { ...base, date: '2026-02-06' },
  ]

  it('only credits rising bills helped after costs, and replays the largest percentage rise', () => {
    const report = risingCosts(input, history)
    expect(report).toMatchObject({ total: 3, rising: 2, complete: 2, helped: 1, breached: 0, tooSmall: 0 })
    expect(report.worst?.rise).toBeCloseTo(0.05)
    expect(report.worst?.daysGained).toBeLessThan(0)
    expect(report.replay).toEqual(history.slice(1, 5))
    const replay = backtest(input, report.replay!, 365)
    expect(runwayDays(replay.points.at(-1)!)).toBe(report.worst?.daysGained)
    expect(replay.points.at(-1)?.days).toBe(30)
  })

  it('uses the first quote on or after day 30 and counts stopped windows separately', () => {
    const sparse = [base, { ...history[3], date: '2026-02-03' }, history[4]]
    expect(risingCosts(input, sparse).replay?.at(-1)?.date).toBe('2026-02-05')
    const small = risingCosts({ ...input, coverage: 8 }, history)
    const stopped = risingCosts({ ...input, leverage: 50 }, history)
    expect(small).toMatchObject({ tooSmall: 2, complete: 0, helped: 0, breached: 0 })
    expect(stopped).toMatchObject({ tooSmall: 0, complete: 0, helped: 0, breached: 2 })
    expect(stopped.worst?.daysGained).toBeNull()
    expect(risingCosts({ ...input, coverage: 0 }, history).worst?.daysGained).toBe(0)
    expect(risingCosts(input, history.slice(0, 3)).replay).toBeNull()
  })
})

describe('Same-period coverage comparison', () => {
  it('uses the selected dates and adds the custom slider level without changing the baseline', () => {
    const history = backtest({ ...input, coverage: 63 }, quotes, 90)
    const rows = compareCoverage(history)
    expect(rows.map(row => row.coverage)).toEqual([0, 25, 50, 63, 75, 100])
    expect(rows[0].cost).toBe(0n)
    expect(rows[0].end).toEqual(history.points.at(-1)?.plain)
    expect(rows[0].low?.months).toEqual(Math.min(...history.points.map(p => p.plain.months)))
    expect(rows[3].end).toEqual(history.points.at(-1)?.hedged)
    expect(rows[3].cost).toBe(history.points.at(-1)?.close?.cost)
    expect(rows[5].end).toEqual(backtest(input, quotes, 90).points.at(-1)?.hedged)
  })

  it('does not present a partial, failed or never-opened path as a full-period outcome', () => {
    const history = backtest({ ...input, leverage: 50, treasury: 1700n * dollar }, [base, { ...base, date: '2026-01-08' }], 30)
    const rows = compareCoverage(history)
    expect(rows[0].issue).toBeNull()
    expect(rows[1]).toEqual({ coverage: 25, issue: { code: 'minimum' } })
    expect(rows[4]).toEqual({ coverage: 100, issue: { code: 'stopped', date: '2026-01-06' } })
  })
})

describe('CSV audit trail', () => {
  const readLast = (csv: string) => {
    const lines = csv.trim().split('\r\n')
    const header = lines[0].split(',')
    const values = lines.at(-1)!.split(',')
    expect(values).toHaveLength(header.length)
    return Object.fromEntries(header.map((h, i) => [h, values[i]]))
  }

  it('exports baseline, exact price, fees and shocked quotes without display rounding', () => {
    const result = stressTest(input, base, plusTen, 365, false)
    const row = readLast(simulationCsv(result.hedge, [result.outcome], 'stress'))
    expect(row).toMatchObject({
      model: 'stress', days: '365', entry_usd_per_EUR: '1.175000000000', usd_per_EUR: '1.292500000000',
      lots: '100', PLXY: '0.90000000', gross_usd: '1000.000000', net_usd: '491.350000',
      fees_usd: '8.400000', carry_usd: '500.000000', result: 'modeled', frozen_exit: 'false',
    })
  })

  it('carries forward the first failed margin check and leaves exit values blank', () => {
    const result = backtest({ ...input, leverage: 50 }, [base, { ...base, date: '2026-01-12' }], 30)
    const row = readLast(simulationCsv(result.hedge, result.points, 'history'))
    expect(row).toMatchObject({ result: 'margin breach', margin_check_day: '1', breach_reason: 'Maintenance margin',
      net_usd: '', hedged_months: '', hedged_power: '', difference_days: '' })
  })
})
