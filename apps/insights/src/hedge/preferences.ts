import { readStored, saveStored, type Persistence } from '../utils/browserPreferences'
import { currencies, type Currency } from './reference'

export type { Persistence } from '../utils/browserPreferences'
export type Goal = 'expenses' | 'revenue'
export type SpendingCurrency = Exclude<Currency, 'USD'>
export type Focus =
  | { goal: 'expenses'; focus: SpendingCurrency }
  | { goal: 'revenue'; focus: 'prices' | 'demand' }
export type Example = 'stress' | 'history'
export type Profile = Focus & { example: Example }
export type Progress = { goal: Goal; focus?: never; example?: never } | (Focus & { example?: never }) | Profile

export interface Preferences {
  view: 'quiz' | 'guided' | 'advanced'
  answers: Progress | null
}

export const welcome: Preferences = { view: 'quiz', answers: null }
export const preferencesKey = 'plether.insights.hedge.v1'

export const spendingCurrencies = currencies.filter(code => code !== 'USD')

export function isSpendingCurrency(value: unknown): value is SpendingCurrency {
  return spendingCurrencies.some(code => code === value)
}

// Rebuild from the finite answer choices. Never load a saved position,
// wallet, amount or user-provided text as part of the starter experience.
function decode(raw: string): Preferences | null {
  const saved: unknown = JSON.parse(raw)
  if (!saved || typeof saved !== 'object' || !('view' in saved) || !('answers' in saved)) return null
  const { view, answers } = saved
  if (view !== 'quiz' && view !== 'guided' && view !== 'advanced') return null
  if (answers === null) return view === 'guided' ? null : { view, answers }
  if (!answers || typeof answers !== 'object' || !('goal' in answers)) return null
  const { goal } = answers
  if (goal !== 'expenses' && goal !== 'revenue') return null
  if (!('focus' in answers)) return view === 'guided' || 'example' in answers ? null : { view, answers: { goal } }
  const { focus } = answers
  let choice: Focus
  if (goal === 'expenses' && isSpendingCurrency(focus)) choice = { goal, focus }
  else if (goal === 'revenue' && (focus === 'prices' || focus === 'demand')) choice = { goal, focus }
  else return null
  if (!('example' in answers)) return view === 'guided' ? null : { view, answers: choice }
  const { example } = answers
  if (view === 'quiz' || (example !== 'stress' && example !== 'history')) return null
  return { view, answers: { ...choice, example } }
}

export interface Visit { preferences: Preferences; scope: Persistence }

export function readPreferences(): Visit {
  const { value, scope } = readStored(preferencesKey, decode, welcome)
  return { preferences: value, scope }
}

export function savePreferences(next: Preferences): Persistence {
  return saveStored(preferencesKey, JSON.stringify(next), next.view === 'quiz' && !next.answers)
}
