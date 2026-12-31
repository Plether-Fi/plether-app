import { englishMessages } from '../../i18n/macro'
import {
  finalDemand, finalDetails, finalExclusions, intermediateDemand, inputDetails, producerProducts, revisionSeries, serviceWatch,
  type FinalDemandId, type InputId, type ProductId, type RevisionId,
} from '../ppi'
import type { MonthlyPrint } from './MonthlyHistory'
import type { PpiReport } from '../report'
import type { MacroSeriesReleaseRow } from '../types'
import type { ReportField, ReportRow, ReportView } from './reportRows'

export const ppiViews = ['final-demand', 'products', 'services', 'inputs', 'revisions'] as const
const rates = ['monthly', 'annual'] as const
const measures = [...rates, 'weight'] as const
const revisions = Object.keys(revisionSeries) as RevisionId[]

export function ppiFields(view: 'revisions'): RevisionId[]
export function ppiFields(view: Exclude<ReportView, 'revisions'>): typeof measures | typeof rates
export function ppiFields(view: ReportView): typeof measures | typeof rates | RevisionId[]
export function ppiFields(view: ReportView) {
  if (view === 'revisions') return revisions
  return view === 'final-demand' ? measures : rates
}

type Group<Id extends string> = Partial<Record<Id, readonly [string, string]>>
function entries<Id extends string>(group: Group<Id>) {
  return Object.entries(group) as [Id, readonly [string, string]][]
}

const branches: Partial<Record<FinalDemandId, Group<FinalDemandId>>> = finalDetails
const inputBranches: Partial<Record<InputId, Group<InputId>>> = inputDetails

export function producerRows(r: PpiReport, view: ReportView, field: ReportField, i18n = englishMessages): ReportRow[] {
  if (view === 'revisions') {
    const key = revisions.find(id => id === field) ?? 'headline'
    return r.revisions.map(({ period, before, after }, i) => {
      const was = before === 'first_published' ? null : before[key]
      const now = after[key]
      return {
        id: 'lag' + String(i + 1), label: i === 0 ? i18n.t('macro.period1MonthPrior') : i18n.t('macro.monthsPrior', { months: i18n.number(i + 1) }),
        value: was === null ? 'first_published' : now - was, unit: 'points', bar: true,
        revision: { period, was, now },
      }
    })
  }
  const rate = field === 'annual' ? 'annual' : 'monthly'
  const products = (group: Group<ProductId>): ReportRow[] => entries(group).map(([id]) => {
    const product = r.products[id]
    return { id, label: i18n.t(`macro.product.${id}`), value: product[rate], bar: true, unit: 'rate',
      adjustment: rate === 'monthly' ? product.adjustment : undefined }
  })
  if (view === 'services') return products(serviceWatch)
  if (view === 'products') {
    const parents = { ...finalDetails.goods, ...finalDetails.services }
    return entries(parents).map(([id]) => ({
      id, label: i18n.t(`macro.demand.${id}`), value: r.finalDemand[id][rate], unit: 'rate', bar: true, children: products(producerProducts[id]),
    }))
  }
  if (view === 'inputs') {
    const inputs = (group: Group<InputId>): ReportRow[] => entries(group).map(([id]) => ({
      id, label: i18n.t(`macro.input.${id}`), value: r.inputs[id][rate], unit: 'rate', bar: true,
      children: inputBranches[id] && inputs(inputBranches[id]),
    }))
    return inputs(intermediateDemand)
  }
  const weight = field === 'weight'
  const groups = (group: Group<FinalDemandId>): ReportRow[] => entries(group).map(([id]) => ({
    id, label: i18n.t(`macro.demand.${id}`), value: r.finalDemand[id][weight ? 'weight' : rate], unit: weight ? 'weight' : 'rate', bar: true,
    children: branches[id] && groups(branches[id]),
  }))
  return [
    ...groups(finalDemand),
    ...groups(finalExclusions),
    { id: 'headline', label: i18n.option('final-demand'), value: weight ? 100000 : field === 'annual' ? r.annual : r.headline,
      unit: weight ? 'weight' : 'rate', bar: true },
  ]
}

export function producerFacts(r: PpiReport, i18n = englishMessages): ReportRow[] {
  const { before, after, period } = r.revisions[0]
  const was = before === 'first_published' ? null : before.headline
  return [
    { id: 'annual', label: i18n.t('macro.finalDemandYY'), value: r.annual, unit: 'rate' },
    { id: 'exFoodEnergy', label: i18n.t('macro.exFoodsAndEnergyMM'), value: r.finalDemand.exFoodEnergy.monthly, unit: 'rate' },
    { id: 'exFoodEnergyTrade', label: i18n.t('macro.exFoodsEnergyAndTradeM'), value: r.finalDemand.exFoodEnergyTrade.monthly, unit: 'rate' },
    { id: 'revision', label: i18n.t('macro.priorMonthRevision'), value: was === null ? 'first_published' : after.headline - was,
      unit: 'points', revision: { period, was, now: after.headline } },
  ]
}

// Filter the original months, never the later editions that revised them.
// Each change is against the immediately preceding BLS edition, even if an
// intermediate report isn't in the local archive.
export function ppiHistory(month: MacroSeriesReleaseRow, editions: MacroSeriesReleaseRow[], id: RevisionId) {
  const first = month.context?.report
  if (first?.kind !== 'ppi') return []
  const initial: MonthlyPrint = {
    slug: month.slug, publishedAt: first.publishedAt, change: null,
    value: id === 'headline' ? first.headline : first.finalDemand[id].monthly,
  }
  const later = editions.flatMap(({ slug, context }): MonthlyPrint[] => {
    const report = context?.report
    if (report?.kind !== 'ppi' || Date.parse(report.publishedAt) <= Date.parse(first.publishedAt)) return []
    const row = report.revisions.find(entry => entry.period === first.referencePeriod)
    if (!row || row.before === 'first_published') return []
    return [{ slug, publishedAt: report.publishedAt, value: row.after[id], change: row.after[id] - row.before[id] }]
  })
  return [initial, ...later.sort((a, b) => Date.parse(a.publishedAt) - Date.parse(b.publishedAt))]
}
