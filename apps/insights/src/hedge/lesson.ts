import { fxScale, type Market } from './basket'
import { initialSetup, type Setup } from './form'
import type { Metric } from './format'
import type { Example, Progress } from './preferences'
import { initialBusiness, type BusinessPlan } from './revenueForm'
import { parallelMove, type Scenario } from './scenarios'

export const defaultScenario: Scenario = { days: 30, frozen: false, shocks: parallelMove(500) }

// Keep both directions of the opening example within margin at 25×. The
// slider still tests the full range, including moves that need more margin.
export const spendingMoveBps = 400
export const euroMoveCents = 4

export interface Lesson {
  setup: Setup
  scenario: Scenario
  mode: Example
  metric: Metric
  period: number | 'replay'
  business: BusinessPlan
}

// Quiz choices select examples. Holdings, invoice amounts, loss assumptions
// and slider values never form part of browser preferences.
export function makeLesson(answers: Progress | null, latest: Market): Lesson {
  const defaults: Lesson = {
    setup: initialSetup, scenario: defaultScenario, mode: 'history', metric: 'months', period: 365, business: initialBusiness,
  }
  if (!answers?.focus) return defaults
  const mode = answers.example ?? 'stress'
  if (answers.goal === 'revenue') {
    const { stress } = initialBusiness
    return {
      ...defaults,
      business: {
        ...initialBusiness, mode,
        stress: { ...stress, end: (Number(stress.start) - euroMoveCents / 100).toFixed(4) },
        setup: { ...initialBusiness.setup, lostPercent: answers.focus === 'demand' ? 8 : 0 },
      },
    }
  }

  const currency = answers.focus
  // Use roughly $1,000 of monthly bills, expressed in the chosen currency,
  // so switching from euros to yen keeps the scale of the illustration.
  const rate = latest.rates[currency]
  const monthly = String((1000n * fxScale + rate / 2n) / rate || 1n)
  return {
    ...defaults, mode, period: mode === 'history' ? 'replay' : 365, metric: 'power',
    setup: { ...initialSetup, treasury: '10000', expenses: [{ currency, monthly }], coverage: 100 },
    scenario: { ...defaultScenario, shocks: { [currency]: spendingMoveBps } },
  }
}
