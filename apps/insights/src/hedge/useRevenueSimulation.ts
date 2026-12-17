import { useMemo } from 'react'
import type { Market } from './basket'
import { revenueCsv, saveCsv } from './export'
import { priceRenewal, renewalHistory } from './revenue'
import { parseRevenue, stressRenewal, type BusinessPlan } from './revenueForm'

// The persistent goal switch and its export button share the visible result.
export function useRevenueSimulation(plan: BusinessPlan, markets: Market[], enabled: boolean) {
  const { setup, mode, stress, days, selection } = plan
  const latest = markets[markets.length - 1]
  const input = useMemo(() => enabled ? parseRevenue(setup) : null, [enabled, setup])
  const report = useMemo(() => input && mode === 'history' ? renewalHistory(input, markets, days) : null,
    [input, markets, days, mode])
  if (!enabled) return null

  const renewal = mode === 'stress' ? stressRenewal(latest, stress, days) : null
  const result = report
    ? (selection === 'largest' ? report.largest : report.results.find(r => r.renewal.start.date === selection)) ?? report.results.at(-1)
    : input && renewal ? priceRenewal(input, renewal) : undefined

  return {
    plan, latest, input, report, renewal, result,
    onExport: result ? () => {
      saveCsv('plether-revenue-' + mode + '-' + latest.date, revenueCsv(report?.results ?? [result], result))
    } : undefined,
  }
}
