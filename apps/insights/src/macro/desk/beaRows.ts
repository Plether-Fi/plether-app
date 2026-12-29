import {
  estimateNames, gdpCategories, monthlyMeasures, pceCategories, quarterlyMeasures,
  type BeaReport, type GdpCategory, type GdpReport, type PceCategory, type PceMonth, type PceReport,
} from '../bea'
import { formatReferencePeriod } from '../math'
import type { MacroSeriesReleaseRow } from '../types'
import type { MonthlyPrint } from './MonthlyHistory'
import type { ReportRow } from './reportRows'

export const pceViews = ['Prices', 'Spending', 'Households', 'Revisions'] as const
export const gdpViews = ['Contributions', 'Growth & prices', 'Revisions'] as const
export type BeaView = typeof pceViews[number] | typeof gdpViews[number]

export function beaLabel(r: BeaReport) {
  const period = formatReferencePeriod(r.referencePeriod, 'short')
  return r.kind === 'gdp' ? period + ' · ' + estimateNames[r.estimate] : period
}

function row(id: string, label: string, value: number, unit: ReportRow['unit'] = 'rate'): ReportRow {
  return { id, label, value, unit }
}

export function beaFacts(r: BeaReport) {
  return r.kind === 'pce' ? [
    row('core', 'Core · m/m', r.core), row('annual', 'PCE · y/y', r.annual),
    row('coreAnnual', 'Core · y/y', r.coreAnnual), row('realSpending', 'Real spending · m/m', r.realSpending),
  ] : [
    row('priorQuarter', 'Prior quarter', r.priorQuarter), row('demand', 'Private demand', r.demand),
    row('prices', 'GDP prices', r.prices), row('corePce', 'Core PCE · ann.', r.corePce),
  ]
}

export function beaDrivers(r: BeaReport) {
  if (r.kind === 'pce') return (['durables', 'nondurables', 'services'] as const).map(id =>
    row(id, pceCategories[id], r.components[id].effect, 'contribution'))
  return (['consumption', 'investment', 'trade', 'government'] as const).map(id =>
    row(id, gdpCategories[id], r.contributions[id], 'contribution'))
}

const pceGroups: Partial<Record<PceCategory, PceCategory[]>> = {
  goods: ['durables', 'nondurables'],
  durables: ['vehicles', 'furnishings', 'recreationGoods', 'otherDurables'],
  nondurables: ['food', 'clothing', 'gasoline', 'otherGoods'],
  services: ['housingUtilities', 'health', 'transport', 'recreation', 'dining', 'finance', 'otherServices', 'nonprofits'],
}
const gdpGroups: Partial<Record<GdpCategory, GdpCategory[]>> = {
  consumption: ['goods', 'services'], goods: ['durables', 'nondurables'], investment: ['fixed', 'inventories'],
  fixed: ['business', 'residential'], business: ['structures', 'equipment', 'intellectual'], trade: ['exports', 'imports'],
  government: ['federal', 'state'], federal: ['defense', 'nondefense'],
}

function pceRows(r: PceReport, view: BeaView, metric: string): ReportRow[] {
  if (view === 'Revisions') {
    const key = Object.keys(monthlyMeasures).find(k => k === metric) as keyof PceMonth | undefined ?? 'headline'
    return r.revisions.map(({ period, before, after }, i) => ({
      ...row('prior' + String(i), ['Prior month', 'Two months earlier', 'Three months earlier'][i], after[key] - before[key], 'points'),
      revision: { period, was: before[key], now: after[key], unit: key === 'saving' ? 'percent' : 'rate' },
    }))
  }
  if (view === 'Households') {
    return (['income', 'disposable', 'realDisposable', 'spending', 'realSpending', 'saving'] as const)
      .map(id => row(id, monthlyMeasures[id], r[id], id === 'saving' ? 'percent' : 'rate'))
  }
  const field = view === 'Spending' ? 'real' : metric === 'rate' ? 'price' : 'effect'
  const category = (id: PceCategory): ReportRow => ({
    ...row(id, pceCategories[id], r.components[id][field], field === 'effect' ? 'contribution' : 'rate'),
    bar: true, children: pceGroups[id]?.map(category),
  })
  return [
    ...(['goods', 'services', 'energy', 'housing', 'coreServices'] as const).map(category),
    ...(view === 'Prices' && field === 'price' ? [row('core', 'Core PCE', r.core)] : []),
  ]
}

// Each later edition revisits three months. Preserve its own reported
// revision even when the previous edition falls outside a date filter.
export function pceHistory(month: MacroSeriesReleaseRow, editions: MacroSeriesReleaseRow[], key: keyof PceMonth) {
  const first = month.context?.report
  if (first?.kind !== 'pce') return []
  const initial: MonthlyPrint = { slug: month.slug, publishedAt: first.publishedAt, value: first[key], change: null }
  const later = editions.flatMap(({ slug, context }): MonthlyPrint[] => {
    const report = context?.report
    if (report?.kind !== 'pce' || Date.parse(report.publishedAt) <= Date.parse(first.publishedAt)) return []
    const rev = report.revisions.find(row => row.period === first.referencePeriod)
    return rev ? [{ slug, publishedAt: report.publishedAt, value: rev.after[key], change: rev.after[key] - rev.before[key] }] : []
  })
  return [initial, ...later.sort((a, b) => Date.parse(a.publishedAt) - Date.parse(b.publishedAt))]
}

function gdpRows(r: GdpReport, view: BeaView): ReportRow[] {
  const category = (id: GdpCategory): ReportRow => ({
    ...row(id, gdpCategories[id], r.contributions[id], 'contribution'), bar: true,
    children: gdpGroups[id]?.map(category),
  })
  const components = (['consumption', 'investment', 'trade', 'government'] as const).map(category)
  if (view === 'Contributions') return components
  const keys = Object.keys(quarterlyMeasures) as (keyof typeof quarterlyMeasures)[]
  if (view === 'Growth & prices') return keys.map(k => row(k, quarterlyMeasures[k], r[k]))
  const prior = r.previousEstimate
  function revision(id: string, label: string, value: number, was?: number, effect = false): ReportRow {
    return {
      id, label, value: was == null ? 'unavailable' : value - was, unit: effect ? 'contribution' : 'points',
      revision: was == null ? undefined : {
        period: r.referencePeriod, was, now: value, unit: effect ? 'contribution' : 'rate',
      },
    }
  }
  return [
    ...keys.map(k => revision(k, quarterlyMeasures[k], r[k], prior?.[k])),
    ...(Object.keys(gdpCategories) as GdpCategory[]).map(k =>
      revision(k, gdpCategories[k], r.contributions[k], prior?.contributions[k], true)),
  ]
}

export function beaRows(report: BeaReport, view: BeaView, metric: string) {
  return report.kind === 'pce' ? pceRows(report, view, metric) : gdpRows(report, view)
}
