import { currencies, type Currency } from './reference'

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
export type LabTheme = 'plum' | 'white'
export const themeKey = 'plether.insights.hedge.theme.v1'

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

export type Persistence = 'browser' | 'tab' | 'memory'
export interface Visit { preferences: Preferences; scope: Persistence }

const stores = [
  { get: () => window.localStorage, scope: 'browser' },
  { get: () => window.sessionStorage, scope: 'tab' },
] as const

function readStored<T>(key: string, parse: (raw: string) => T | null, fallback: T) {
  let available: Persistence = 'memory'
  // Only a failed local write leaves a tab override. It can be more recent
  // than the local record when the browser's persistent quota is full.
  for (const { get, scope } of [...stores].reverse()) {
    try {
      const raw = get().getItem(key)
      available = scope
      const saved = raw && parse(raw)
      if (saved) return { value: saved, scope }
    } catch { /* Missing or blocked storage and older data are safe to ignore. */ }
  }
  return { value: fallback, scope: available }
}

function saveStored(key: string, value: string, clear = false): Persistence {
  for (const { get, scope } of stores) {
    try {
      const store = get()
      if (clear && scope === 'browser') store.removeItem(key)
      else store.setItem(key, value)
      if (scope === 'browser') {
        try { window.sessionStorage.removeItem(key) } catch { /* Already saved locally. */ }
      }
      return scope
    } catch { /* The quiz still works when storage is disabled. */ }
  }
  return 'memory'
}

export function readPreferences(): Visit {
  const { value, scope } = readStored(preferencesKey, decode, welcome)
  return { preferences: value, scope }
}

export function savePreferences(next: Preferences): Persistence {
  return saveStored(preferencesKey, JSON.stringify(next), next.view === 'quiz' && !next.answers)
}

// Changing or clearing quiz answers leaves the visitor's theme intact.
export function readTheme(): LabTheme {
  return readStored<LabTheme>(themeKey, raw => raw === 'white' || raw === 'plum' ? raw : null, 'plum').value
}

export function saveTheme(theme: LabTheme) {
  return saveStored(themeKey, theme)
}
