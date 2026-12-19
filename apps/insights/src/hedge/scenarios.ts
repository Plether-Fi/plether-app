import { contribution, type Market, type Shocks } from './basket'
import { currencies, indexCurrencies, type Currency } from './reference'
import { expenseShare, type Hedge } from './simulation'

export interface Scenario {
  shocks: Shocks
  days: number
  frozen: boolean
}

export function relevantCurrencies(hedge: Hedge): Currency[] {
  return [...new Set<Currency>([...indexCurrencies, ...hedge.input.expenses.map(line => line.currency)])]
    .filter(code => code !== 'USD')
    .sort((a, b) => expenseShare(hedge, b) - expenseShare(hedge, a))
}

// Move one currency up, then move the other five to offset its weighted
// contribution to the raw basket. Round each shock to the nearest bp.
export function offsettingMoves(start: Market, focus: Currency, move = 500): Shocks {
  const part = contribution(start, focus)
  const rest = -Math.round(move * Number(part) / Number(start.raw - part))
  const clamped = Math.max(-3000, Math.min(3000, rest))
  return { ...Object.fromEntries(indexCurrencies.map(code => [code, clamped])), [focus]: move }
}

export function parallelMove(basisPoints: number): Shocks {
  return Object.fromEntries(currencies.filter(code => code !== 'USD').map(code => [code, basisPoints]))
}
