import { describe, expect, it } from 'vitest'
import archive from '../../public/hedge-data/ecb.json'
import { dollar, fxScale, referenceMarket, shockedMarket, withEuroQuote, type Market } from './basket'
import { revenueCsv } from './export'
import { fundedPercent, usd } from './format'
import { closeHedge, health, openPosition } from './position'
import { compareRevenue, priceRenewal, renewalHistory, type Renewal } from './revenue'
import { basketAlternatives, initialRevenue, parity, parseRevenue, revenuePreset, stressRenewal } from './revenueForm'
import { parallelMove } from './scenarios'

const history = archive.map(referenceMarket)
const latest = history.at(-1)!
const input = parseRevenue(initialRevenue)!
const base = shockedMarket({
  date: '2026-01-05',
  rates: { ...latest.rates, EUR: 1_175_000_000_000n, JPY: 6_380_000_000n, GBP: 1_344_800_000_000n,
    CAD: 728_800_000_000n, SEK: 108_600_000_000n, CHF: 1_261_000_000_000n },
} as Market, {})
const example = stressRenewal(latest, parity, 30)!
const target = 10_000n * dollar

describe('Directional PLXY economics', () => {
  it('reverses price P&L without changing the positive fee basis', () => {
    const end = shockedMarket(base, parallelMove(-1000))
    const long = openPosition(input, base, 'longUSD', target)
    const short = openPosition(input, base, 'shortUSD', target)
    expect(long.lots).toBe(100n)
    expect(closeHedge(long, end, 365, false)).toMatchObject({
      gross: 1000n * dollar, fees: 7_600_000n, carry: 500n * dollar, cost: 507_850_000n, net: 492_150_000n,
    })
    expect(closeHedge(short, end, 365, false).gross).toBe(-1000n * dollar)
    expect(health(long, end, 0, false).equity).toBe(long.margin + 1000n * dollar)
    expect(health(long, shockedMarket(base, parallelMove(1000)), 0, false).equity).toBe(long.margin - 1000n * dollar)
  })

  it('charges LONG USD carry on entry raw notional and adverse prices in both directions', () => {
    const settings = { ...input, adverseBps: 2, vpiBps: 10 }
    const start = shockedMarket(base, parallelMove(-1000))
    const long = openPosition(settings, start, 'longUSD', 9000n * dollar)
    expect(long.entryCost).toBe(8_998_200_000n)
    expect(long.maxProfit).toBe(long.entryCost)
    expect(closeHedge(long, start, 365, false)).toMatchObject({
      carry: 449_910_000n, confidence: 3_600_000n, fees: 7_200_000n, vpi: 18n * dollar,
    })
    expect(closeHedge(long, start, 365, true)).toMatchObject({ confidence: 1_800_000n, frozenSpread: 45n * dollar })
    expect(health(long, start, 0, false).equity).toBe(long.margin - 3_600_000n)
  })
})

describe('Protecting customers paying a USD invoice', () => {
  it('reproduces the $110 plan at exact parity and isolates a euro-only move', () => {
    const result = priceRenewal(input, example)
    expect(example.start.rates.GBP).toBe(example.end.rates.GBP)
    expect(example.start.rates.EUR).toBe(11n * fxScale / 10n)
    expect(example.end.rates.EUR).toBe(fxScale)
    expect(result).toMatchObject({ entryEUR: 100n * dollar, listEUR: 110n * dollar, change: 0.1,
      cappedEUR: 100n * dollar, cappedPrice: 100n * dollar, discount: 10_000n * dollar, sales: 110_000n * dollar })
    expect(result.list.sales).toBe(result.sales)
    expect(result.list.margin).toBe(0.8)
    expect(result.capped.sales).toBe(100_000n * dollar)
    expect(result.capped.contribution).toBe(78_000n * dollar)
    expect(result.withoutHedge).toBe(114n)
    expect(result.hedged?.sales).toBe(result.capped.sales)
    expect(result.hedged?.contribution).toBe(result.capped.contribution + result.close!.net)
    expect(result.funding?.funded).toBe(result.close!.net)
    expect(result.funding!.fundedEUR).toBeGreaterThan(result.entryEUR)
    expect(result.funding!.fundedEUR).toBeLessThan(result.listEUR)
    expect(result.funding!.breakEven! * 88n * dollar).toBeGreaterThanOrEqual(result.funding!.remaining)
    expect((result.funding!.breakEven! - 1n) * 88n * dollar).toBeLessThan(result.funding!.remaining)
  })

  it('keeps lost renewals hypothetical, rounds the invoice down to cents and never raises the list price', () => {
    const settings = { ...input, lostPercent: 8 }
    const result = priceRenewal(settings, { ...example, end: withEuroQuote(latest, 1_000_093_000_000n) })
    expect(result.lost).toBe(80n)
    expect(result.list.sales).toBe(920n * input.price)
    expect(result.list.contribution).toBe(920n * (input.price - input.unitCost))
    expect(result.cappedPrice).toBe(100n * dollar)
    expect(result.cappedEUR).toBeLessThan(result.entryEUR)
    const stronger = priceRenewal(settings, { ...example, end: withEuroQuote(latest, 1_120_000_000_000n) })
    expect(stronger.discount).toBe(0n)
    expect(stronger.lost).toBe(0n)
    expect(stronger.cappedPrice).toBe(input.price)
    expect(stronger.close!.net).toBeLessThan(0n)
    expect(stronger.funding?.fraction).toBeNull()
    expect(priceRenewal({ ...input, lostPercent: 100 }, example).list.margin).toBeNull()
    expect(priceRenewal({ ...input, unitCost: input.price }, example).withoutHedge).toBeNull()
  })

  it('keeps the incremental value of discounting independent of the position', () => {
    for (const sizePercent of [0, 50, 100, 200]) {
      const row = priceRenewal({ ...input, lostPercent: 8, sizePercent }, example)
      expect(row.lostSales).toBe(8800n * dollar)
      expect(row.lostContribution).toBe(7040n * dollar)
      expect(row.capImpact).toBe(-2960n * dollar)
      expect(row.capped.contribution - row.list.contribution).toBe(row.capImpact)
      expect(row.hedged!.contribution - row.listHedged!.contribution).toBe(row.capImpact)
      expect(row.listHedged!.sales).toBe(row.list.sales)
    }
  })

  it('changes only the other five currencies for a custom EUR/USD path and preserves costs and dates', () => {
    const stress = { ...parity, start: '1.1692', end: '1.05003', frozen: true }
    const selected = priceRenewal({ ...input, vpiBps: 20 }, stressRenewal(latest, stress, 60)!)
    const [flat, follow, offset] = basketAlternatives(latest, stress, selected)
    expect(flat.selected).toBe(true)
    expect(flat.outcome?.close).toEqual(selected.close)
    for (const { outcome } of [flat, follow, offset]) {
      expect(outcome?.discount).toBe(selected.discount)
      expect(outcome?.funding).not.toBeNull()
      expect(outcome?.hedge.notional).toBe(selected.hedge.notional)
      expect(outcome?.renewal.end.rates.EUR).toBe(selected.renewal.end.rates.EUR)
      expect(outcome?.renewal.frozen).toBe(true)
      expect(outcome?.close?.carry).toBe(selected.close?.carry)
    }
    expect(follow.outcome!.close!.net).toBeGreaterThan(flat.outcome!.close!.net)
    expect(offset.outcome!.close!.net).toBeLessThan(0n)
    const large = { ...parity, end: '0.5' }
    const result = priceRenewal(input, stressRenewal(latest, large, 30)!)
    expect(basketAlternatives(latest, large, result)[1].outcome).toBeNull()
  })

  it('never represents partial funding as complete or rounds large amounts through a floating-point dollar balance', () => {
    expect(fundedPercent(0.99999)).toBe('>99.9%')
    expect(fundedPercent(0.00001)).toBe('<0.1%')
    expect(fundedPercent(1)).toBe('100.0%')
    expect(usd(999_999_999_999_990_000n * 999_999_999n)).toBe('$999,999,998,999,990,000,000.01')
    expect(usd(-4_795_000n)).toBe('−$4.80')
  })

  it('exports invoices, lost contribution, cap impact and unknown exit proceeds without guessing a payout', () => {
    const selected = priceRenewal({ ...input, lostPercent: 8 }, example)
    const stopped = priceRenewal({ ...input, leverage: 50 }, { ...example, start: example.end, end: example.start })
    const [header, ...rows] = revenueCsv([selected, stopped], selected).trim().split('\r\n')
    const keys = header.split(',')
    expect(new Set(keys).size).toBe(keys.length)
    const [modeled, unavailable] = rows.map(row => {
      const fields = row.split(',')
      expect(fields).toHaveLength(keys.length)
      return Object.fromEntries(keys.map((key, index) => [key, fields[index]]))
    })
    expect(modeled).toMatchObject({
      model: 'stress', side: 'long USD', selected: 'true', result: 'modeled',
      list_price_usd: '110.000000', capped_price_usd: '100.000000', lost_customers: '80',
      discount_usd: '10000.000000', lost_contribution_usd: '7040.000000', cap_impact_same_hedge_usd: '-2960.000000',
      entry_usd_per_EUR: '1.100000000000', exit_usd_per_EUR: '1.000000000000',
    })
    expect(unavailable).toMatchObject({
      result: 'margin breach', selected: 'false', net_usd: '', price_using_gains_usd: '', discount_funded_pct: '',
      capped_contribution_with_hedge_usd: '', list_contribution_with_hedge_usd: '', breach_reason: 'Maintenance margin',
    })
  })

  it('distinguishes weak EUR, a broad USD rally and offsetting basket moves at identical customer prices', () => {
    const [euro, broad, offset] = (['EUR −10%', 'USD rally', 'Offsetting moves'] as const).map(preset =>
      priceRenewal(input, stressRenewal(latest, { ...parity, ...revenuePreset(preset, latest) }, 30)!))
    expect(euro.discount).toBe(11_000n * dollar)
    expect(euro.discount).toBe(broad.discount)
    expect(broad.discount).toBe(offset.discount)
    expect(broad.close!.net).toBeGreaterThan(euro.close!.net)
    expect(euro.close!.net).toBeGreaterThan(0n)
    expect(offset.close!.net).toBeLessThan(0n)
    expect(offset.funding?.funded).toBe(0n)
    expect(offset.funding!.remaining).toBeGreaterThan(offset.discount)
    expect(offset.funding!.fundedEUR).toBe(offset.listEUR)
    const excess = priceRenewal({ ...input, sizePercent: 200 }, broad.renewal)
    expect(excess.funding).toMatchObject({ fraction: 1, funded: excess.discount, fundedEUR: excess.cappedEUR, breakEven: 0n })
    expect(excess.funding!.remaining).toBeLessThan(0n)
  })

  it('compares sizes without treating future billings as deposited capital', () => {
    const rows = compareRevenue(priceRenewal({ ...input, sizePercent: 88 }, example))
    expect(rows.map(r => r.input.sizePercent)).toEqual([0, 50, 88, 100, 150, 200])
    expect(rows[0].close?.cost).toBe(0n)
    expect(rows[0].hedged).toEqual(rows[0].capped)
    expect(rows[2].hedge.target).toBe(96_800n * dollar)
    expect(rows.every(r => r.discount === rows[0].discount)).toBe(true)
    const large = priceRenewal({ ...input, sizePercent: 200, leverage: 1 }, example)
    expect(large.hedge.deposit).toBeGreaterThan(large.sales)
    const small = priceRenewal({ ...input, customers: 5n }, example)
    expect(small.hedge.belowMinimum).toBe(true)
    expect(small.close?.cost).toBe(0n)
    expect(small.funding?.fraction).toBe(0)
  })

  it('suppresses hedge-dependent outcomes on a maintenance breach even if EUR later weakens', () => {
    const adverse: Renewal = { ...example, start: example.end, end: example.start }
    const stopped = priceRenewal({ ...input, leverage: 30 }, adverse)
    expect(stopped.risk?.reason).toBe('Maintenance margin')
    expect(stopped.close).toBeNull()
    expect(stopped.hedged).toBeNull()
    expect(stopped.funding).toBeNull()
    const history = renewalHistory({ ...input, leverage: 50 }, [
      base, { ...shockedMarket(base, { EUR: -500 }), date: '2026-01-12' },
    ], 7)
    expect(history).toMatchObject({ weaker: 1, helped: 0, complete: 0 })
    expect(history.largest?.risk).toMatchObject({ date: '2026-01-06', closeOnly: true })
    expect(history.largest?.funding).toBeNull()
  })

  it('replays a separate fixed order in each historical window and uses the first quote on or after the horizon', () => {
    const report = renewalHistory(input, history, 30)
    expect(report.results.length).toBeGreaterThan(220)
    expect(report.largest?.change).toBe(Math.max(...report.results.map(r => r.change)))
    expect(report.helped).toBeLessThanOrEqual(report.complete)
    for (const result of report.results) {
      const { path, start, days } = result.renewal
      expect(days).toBeGreaterThanOrEqual(30)
      expect((Date.parse(path!.at(-2)!.date) - Date.parse(start.date)) / 86400000).toBeLessThan(30)
      expect(result.hedge.target).toBe(110_000n * dollar)
      expect(result.cappedPrice).toBeLessThanOrEqual(input.price)
      expect(result.cappedEUR).toBeLessThanOrEqual(result.entryEUR)
    }
  })

  it('rejects invalid counts, costs, and impossible basket quotes without treating blanks as zero', () => {
    for (const customers of ['0', '1.25', '-4', '', '1,00']) expect(parseRevenue({ ...initialRevenue, customers })).toBeNull()
    expect(parseRevenue({ ...initialRevenue, unitCost: '0' })?.unitCost).toBe(0n)
    expect(parseRevenue({ ...initialRevenue, unitCost: '111' })).toBeNull()
    expect(parseRevenue({ ...initialRevenue, unitCost: '' })).toBeNull()
    for (const end of ['0', '1.23456789', '', '5', '-1', '1e2']) {
      expect(stressRenewal(latest, { ...parity, end }, 30)).toBeNull()
    }
    expect(stressRenewal(latest, { ...parity, end: '1,00001' }, 30)?.end.rates.EUR).toBe(1_000_010_000_000n)
  })
})
