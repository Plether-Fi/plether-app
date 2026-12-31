import type { Messages } from '../../i18n/macro'
import {
  gdpCategories, monthlyMeasures, quarterlyMeasures,
  type BeaReport, type GdpCategory, type GdpReport, type PceCategory, type PceMonth, type PceReport,
} from '../bea'
import type { MacroSeriesReleaseRow } from '../types'
import type { MonthlyPrint } from './MonthlyHistory'
import type { ReportRow } from './reportRows'

export const pceViews = ['prices', 'spending', 'households', 'revisions'] as const
export const gdpViews = ['contributions', 'growth', 'revisions'] as const
export type BeaView = typeof pceViews[number] | typeof gdpViews[number]

export function beaMeasure(kind: BeaReport['kind'], key: keyof typeof monthlyMeasures | keyof typeof quarterlyMeasures, { t }: Messages) {
  switch (key) {
    case 'headline': return t(kind === 'gdp' ? 'macro.realGdp' : 'macro.bea.pcePrices')
    case 'pce': return t('macro.bea.pcePrices')
    case 'core': return t('macro.bea.corePce')
    default: return t(`macro.bea.${key}`)
  }
}

export function beaLabel(r: BeaReport, i18n: Messages) {
  const period = i18n.period(r.referencePeriod, 'short')
  return r.kind === 'gdp' ? period + ' · ' + i18n.t(`macro.scenario.${r.estimate}`) : period
}

function row(id: string, label: string, value: number, unit: ReportRow['unit'] = 'rate'): ReportRow {
  return { id, label, value, unit }
}

export function beaFacts(r: BeaReport, i18n: Messages) {
  return r.kind === 'pce' ? [
    row('core', i18n.t('macro.bea.coreMonth'), r.core), row('annual', i18n.t('macro.bea.pceYear'), r.annual),
    row('coreAnnual', i18n.t('macro.bea.coreYear'), r.coreAnnual), row('realSpending', i18n.t('macro.bea.realSpendingMonth'), r.realSpending),
  ] : [
    row('priorQuarter', i18n.t('macro.bea.priorQuarter'), r.priorQuarter), row('demand', i18n.t('macro.bea.privateDemand'), r.demand),
    row('prices', i18n.t('macro.bea.gdpPrices'), r.prices), row('corePce', i18n.t('macro.bea.coreAnn'), r.corePce),
  ]
}

export function beaDrivers(r: BeaReport, i18n: Messages) {
  if (r.kind === 'pce') return (['durables', 'nondurables', 'services'] as const).map(id =>
    row(id, i18n.t(`macro.bea.category.${id}`), r.components[id].effect, 'contribution'))
  return (['consumption', 'investment', 'trade', 'government'] as const).map(id =>
    row(id, i18n.t(`macro.bea.category.${id}`), r.contributions[id], 'contribution'))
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

function pceRows(r: PceReport, view: BeaView, metric: string, i18n: Messages): ReportRow[] {
  if (view === 'revisions') {
    const key = Object.keys(monthlyMeasures).find(k => k === metric) as keyof PceMonth | undefined ?? 'headline'
    return r.revisions.map(({ period, before, after }, i) => ({
      ...row('prior' + String(i), [i18n.t('macro.bea.priorMonth'), i18n.t('macro.bea.priorTwo'), i18n.t('macro.bea.priorThree')][i], after[key] - before[key], 'points'),
      revision: { period, was: before[key], now: after[key], unit: key === 'saving' ? 'percent' : 'rate' },
    }))
  }
  if (view === 'households') {
    return (['income', 'disposable', 'realDisposable', 'spending', 'realSpending', 'saving'] as const)
      .map(id => row(id, i18n.t(`macro.bea.${id}`), r[id], id === 'saving' ? 'percent' : 'rate'))
  }
  const field = view === 'spending' ? 'real' : metric === 'rate' ? 'price' : 'effect'
  const category = (id: PceCategory): ReportRow => ({
    ...row(id, i18n.t(`macro.bea.category.${id}`), r.components[id][field], field === 'effect' ? 'contribution' : 'rate'),
    bar: true, children: pceGroups[id]?.map(category),
  })
  return [
    ...(['goods', 'services', 'energy', 'housing', 'coreServices'] as const).map(category),
    ...(view === 'prices' && field === 'price' ? [row('core', i18n.t('macro.bea.corePce'), r.core)] : []),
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

function gdpRows(r: GdpReport, view: BeaView, i18n: Messages): ReportRow[] {
  const category = (id: GdpCategory): ReportRow => ({
    ...row(id, i18n.t(`macro.bea.category.${id}`), r.contributions[id], 'contribution'), bar: true,
    children: gdpGroups[id]?.map(category),
  })
  const components = (['consumption', 'investment', 'trade', 'government'] as const).map(category)
  if (view === 'contributions') return components
  const keys = Object.keys(quarterlyMeasures) as (keyof typeof quarterlyMeasures)[]
  if (view === 'growth') return keys.map(k => row(k, beaMeasure('gdp', k, i18n), r[k]))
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
    ...keys.map(k => revision(k, beaMeasure('gdp', k, i18n), r[k], prior?.[k])),
    ...(Object.keys(gdpCategories) as GdpCategory[]).map(k =>
      revision(k, i18n.t(`macro.bea.category.${k}`), r.contributions[k], prior?.contributions[k], true)),
  ]
}

export function beaRows(report: BeaReport, view: BeaView, metric: string, i18n: Messages) {
  return report.kind === 'pce' ? pceRows(report, view, metric, i18n) : gdpRows(report, view, i18n)
}
