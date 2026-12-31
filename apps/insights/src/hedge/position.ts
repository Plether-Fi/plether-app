import manifest from '../../../../config/perps/arbitrum-one-v2.3.0.json'
import { bps, cap, type Market } from './basket'
import { dayMs } from './reference'

export const { economics } = manifest
export const version = manifest.release.version

export interface PositionSettings {
  leverage: number
  annualCarryBps: number
  vpiBps: number
  adverseBps: number
}

export const initialPositionSettings: PositionSettings = {
  leverage: 25,
  annualCarryBps: economics.baseCarryBps,
  adverseBps: 0,
  vpiBps: 0,
}

const atBps = (value: bigint, rate: number) => value * BigInt(rate) / bps

function openingReward(amount: bigint) {
  if (!amount) return 0n
  const charge = atBps(amount, economics.openOrderExecutionBountyBps)
  const min = BigInt(economics.minOpenOrderExecutionBountyAssets)
  const max = BigInt(economics.maxOpenOrderExecutionBountyAssets)
  return charge < min ? min : charge > max ? max : charge
}

// The oracle's raw basket B moves in the opposite direction to PLXY = 2 − B.
// A positive change in B benefits SHORT USD. Use raw, unsigned notionals
// for margin and fees on either side.
export function openPosition(input: PositionSettings, start: Market, side: 'longUSD' | 'shortUSD',
  target: bigint, availableCash?: bigint) {
  const { leverage, adverseBps, vpiBps, annualCarryBps } = input
  if (target < 0n || (availableCash !== undefined && availableCash < target) ||
      !Number.isInteger(leverage) || leverage < 1 || leverage > 100 ||
      !Number.isInteger(annualCarryBps) || annualCarryBps < 0 || annualCarryBps > 2000 ||
      !Number.isInteger(vpiBps) || vpiBps < 0 || vpiBps > 40 ||
      !Number.isInteger(adverseBps) || adverseBps < 0 || adverseBps > 6) {
    throw new RangeError('Invalid position settings')
  }
  const direction = side === 'longUSD' ? -1n : 1n
  // 100 PLXY per lot × 8-decimal mark = mark in 6-decimal USDG per lot.
  // Never exceed requested coverage or charge fees for an ineligible size.
  const entry = start.raw + direction * atBps(start.raw, input.adverseBps)
  const minimumLots = (BigInt(economics.minimumOpenNotionalAssets) + entry - 1n) / entry
  const belowMinimum = target > 0n && target / start.raw < minimumLots
  const lots = belowMinimum ? 0n : target / start.raw
  const notional = lots * start.raw
  const entryCost = lots * entry
  const fee = atBps(entryCost, economics.executionFeeBps)
  const vpi = atBps(entryCost, input.vpiBps)
  const reward = openingReward(notional)
  const assigned = notional / BigInt(leverage)
  const deposit = availableCash !== undefined && assigned + reward > availableCash ? availableCash - reward : assigned
  const margin = deposit - fee - vpi
  const maxProfit = side === 'longUSD' ? entryCost : lots * (cap - entry)
  return { input, start, side, direction, target, lots, notional, entryCost, fee, vpi, reward, deposit, margin, maxProfit, belowMinimum }
}

export type Position = ReturnType<typeof openPosition>

// Costs and price P&L are in micro-USDG. A dollar of margin is part of the
// treasury, not a fee or additional wealth. Unassigned funds stay outside.
function carryAt(hedge: Position, days: number) {
  return hedge.maxProfit * BigInt(hedge.input.annualCarryBps) * BigInt(days) / (bps * 365n)
}

export function health(hedge: Position, mark: Market, days: number, closeOnly: boolean) {
  const carry = carryAt(hedge, days)
  const raw = mark.raw - hedge.direction * atBps(mark.raw, hedge.input.adverseBps)
  const current = hedge.lots * raw
  const equity = hedge.margin - carry + hedge.direction * (current - hedge.entryCost)
  const required = atBps(current, closeOnly ? economics.fadMarginBps : economics.maintenanceMarginBps)
  const buffer = equity - required
  const reason = carry > hedge.margin ? 'carry' as const : buffer <= 0n ? 'maintenance' as const : null
  return { date: mark.date, days, closeOnly, carry, buffer, equity, required, reason }
}
export type Health = ReturnType<typeof health>

export function closeHedge(hedge: Position, mark: Market, days: number, frozen: boolean) {
  const { input, lots } = hedge
  const raw = frozen ? mark.raw : mark.raw - hedge.direction * atBps(mark.raw, input.adverseBps)
  const exit = lots * raw
  const gross = hedge.direction * lots * (mark.raw - hedge.start.raw)
  const confidence = gross - hedge.direction * (exit - hedge.entryCost)
  const fees = hedge.fee + atBps(exit, economics.executionFeeBps)
  const vpi = hedge.vpi + atBps(exit, input.vpiBps)
  const frozenSpread = frozen ? atBps(exit, economics.frozenCloseSpreadBps) : 0n
  const carry = carryAt(hedge, days)
  const cost = fees + vpi + hedge.reward + confidence + frozenSpread + carry
  return { gross, fees, vpi, confidence, carry, frozenSpread, cost, net: gross - cost }
}

export type Close = ReturnType<typeof closeHedge>

// Check each publication date and any intervening closed days. Once
// maintenance fails we cannot infer subsequent proceeds from a later mark.
export function checkHistory(hedge: Position, markets: Market[]) {
  const start = Date.parse(hedge.start.date)
  let worst: Health | null = null
  let breach: Health | null = null
  const checks: (Health | null)[] = []
  let previous = 0
  for (const [index, market] of markets.entries()) {
    const elapsed = (Date.parse(market.date) - start) / dayMs
    let current: Health | null = null
    if (hedge.lots && !breach) {
      for (let day = previous + 1; day < elapsed && !breach; day++) {
        const check = health(hedge, markets[index - 1], day, true)
        check.date = new Date(start + day * dayMs).toISOString().slice(0, 10)
        if (!worst || check.buffer < worst.buffer) worst = check
        if (check.reason) breach = check
      }
      if (!breach) {
        current = health(hedge, market, elapsed, false)
        if (!worst || current.buffer < worst.buffer) worst = current
        if (current.reason) breach = current
      }
    }
    previous = elapsed
    checks.push(breach ?? current)
  }
  return { worst, breach, checks }
}
