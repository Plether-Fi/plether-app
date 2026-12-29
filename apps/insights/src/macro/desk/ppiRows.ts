import {
  finalDemand, finalDetails, finalExclusions, intermediateDemand, inputDetails, producerProducts, revisionSeries, serviceWatch,
  type FinalDemandId, type InputId, type ProductId, type RevisionId,
} from '../ppi'
import type { PpiReport } from '../report'
import type { MacroSeriesReleaseRow } from '../types'
import type { ReportField, ReportRow, ReportView } from './reportRows'

export const ppiViews = ['Final demand', 'Products', 'Service watch', 'Inputs', 'Revisions'] as const
const rates = ['Monthly', 'Annual'] as const
const measures = [...rates, 'Weight'] as const
const revisions = Object.keys(revisionSeries) as RevisionId[]

export function ppiFields(view: ReportView) {
  if (view === 'Revisions') return revisions
  return view === 'Final demand' ? measures : rates
}

type Group<Id extends string> = Partial<Record<Id, readonly [string, string]>>
function entries<Id extends string>(group: Group<Id>) {
  return Object.entries(group) as [Id, readonly [string, string]][]
}

const branches: Partial<Record<FinalDemandId, Group<FinalDemandId>>> = finalDetails
const inputBranches: Partial<Record<InputId, Group<InputId>>> = inputDetails

export function producerRows(r: PpiReport, view: ReportView, field: ReportField): ReportRow[] {
  if (view === 'Revisions') {
    const key = revisions.find(id => id === field) ?? 'headline'
    return r.revisions.map(({ period, before, after }, i) => {
      const was = before === 'first_published' ? null : before[key]
      const now = after[key]
      return {
        id: 'lag' + String(i + 1), label: i === 0 ? '1 month prior' : String(i + 1) + ' months prior',
        value: was === null ? 'first_published' : now - was, unit: 'points', bar: true,
        revision: { period, was, now },
      }
    })
  }
  const rate = field === 'Annual' ? 'annual' : 'monthly'
  const products = (group: Group<ProductId>): ReportRow[] => entries(group).map(([id, [, label]]) => {
    const product = r.products[id]
    return { id, label, value: product[rate], bar: true, unit: 'rate',
      adjustment: rate === 'monthly' ? product.adjustment : undefined }
  })
  if (view === 'Service watch') return products(serviceWatch)
  if (view === 'Products') {
    const parents = { ...finalDetails.goods, ...finalDetails.services }
    return entries(parents).map(([id, [, label]]) => ({
      id, label, value: r.finalDemand[id][rate], unit: 'rate', bar: true, children: products(producerProducts[id]),
    }))
  }
  if (view === 'Inputs') {
    const inputs = (group: Group<InputId>): ReportRow[] => entries(group).map(([id, [, label]]) => ({
      id, label, value: r.inputs[id][rate], unit: 'rate', bar: true,
      children: inputBranches[id] && inputs(inputBranches[id]),
    }))
    return inputs(intermediateDemand)
  }
  const weight = field === 'Weight'
  const groups = (group: Group<FinalDemandId>): ReportRow[] => entries(group).map(([id, [, label]]) => ({
    id, label, value: r.finalDemand[id][weight ? 'weight' : rate], unit: weight ? 'weight' : 'rate', bar: true,
    children: branches[id] && groups(branches[id]),
  }))
  return [
    ...groups(finalDemand),
    ...groups(finalExclusions),
    { id: 'headline', label: 'Final demand', value: weight ? 100000 : field === 'Annual' ? r.annual : r.headline,
      unit: weight ? 'weight' : 'rate', bar: true },
  ]
}

export function producerFacts(r: PpiReport): ReportRow[] {
  const { before, after, period } = r.revisions[0]
  const was = before === 'first_published' ? null : before.headline
  return [
    { id: 'annual', label: 'Final demand · y/y', value: r.annual, unit: 'rate' },
    { id: 'exFoodEnergy', label: 'Ex foods and energy · m/m', value: r.finalDemand.exFoodEnergy.monthly, unit: 'rate' },
    { id: 'exFoodEnergyTrade', label: 'Ex foods, energy and trade · m/m', value: r.finalDemand.exFoodEnergyTrade.monthly, unit: 'rate' },
    { id: 'revision', label: 'Prior month revision', value: was === null ? 'first_published' : after.headline - was,
      unit: 'points', revision: { period, was, now: after.headline } },
  ]
}

export interface PpiPrint {
  slug: string
  publishedAt: string
  value: number
  change: number | null
}

// Filter the original months, never the later editions that revised them.
// Each change is against the immediately preceding BLS edition, even if an
// intermediate report isn't in the local archive.
export function ppiHistory(month: MacroSeriesReleaseRow, editions: MacroSeriesReleaseRow[], id: RevisionId) {
  const first = month.context?.report
  if (first?.kind !== 'ppi') return []
  const initial: PpiPrint = {
    slug: month.slug, publishedAt: first.publishedAt, change: null,
    value: id === 'headline' ? first.headline : first.finalDemand[id].monthly,
  }
  const later = editions.flatMap(({ slug, context }): PpiPrint[] => {
    const report = context?.report
    if (report?.kind !== 'ppi' || Date.parse(report.publishedAt) <= Date.parse(first.publishedAt)) return []
    const row = report.revisions.find(entry => entry.period === first.referencePeriod)
    if (!row || row.before === 'first_published') return []
    return [{ slug, publishedAt: report.publishedAt, value: row.after[id], change: row.after[id] - row.before[id] }]
  })
  return [initial, ...later.sort((a, b) => Date.parse(a.publishedAt) - Date.parse(b.publishedAt))]
}
