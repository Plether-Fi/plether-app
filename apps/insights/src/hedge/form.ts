import { parseAmount, type InputValue } from './input'
import type { Currency } from './reference'
import { initialPositionSettings } from './position'
import type { Expense, Inputs } from './simulation'

export interface Setup extends Omit<Inputs, 'treasury' | 'expenses'> {
  treasury: InputValue
  expenses: { currency: Currency; monthly: InputValue }[]
}

export const initialSetup: Setup = {
  treasury: '500000',
  expenses: [{ currency: 'EUR', monthly: '30000' }],
  coverage: 75,
  ...initialPositionSettings,
}

export function parseSetup(setup: Setup): Inputs | null {
  const treasury = parseAmount(setup.treasury)
  if (treasury === null) return null
  const expenses: Expense[] = []
  for (const line of setup.expenses) {
    const monthly = parseAmount(line.monthly)
    if (monthly === null) return null
    expenses.push({ currency: line.currency, monthly })
  }
  return { ...setup, treasury, expenses }
}
