import type { ReleaseReport, ReleaseSource } from './report'
import type { MacroEventRecord } from './types'

export const estimates = ['advance', 'second', 'third'] as const
export type GdpEstimate = typeof estimates[number]
export const estimateNames: Record<GdpEstimate, string> = { advance: 'Advance', second: 'Second', third: 'Third' }

export const pceCategories = {
  goods: 'Goods', durables: 'Durable goods', vehicles: 'Motor vehicles and parts', furnishings: 'Furnishings',
  recreationGoods: 'Recreational goods', otherDurables: 'Other durables', nondurables: 'Nondurable goods',
  food: 'Food at home', clothing: 'Clothing and footwear', gasoline: 'Gasoline and energy goods',
  otherGoods: 'Other nondurables', services: 'Services', housingUtilities: 'Housing and utilities',
  health: 'Health care', transport: 'Transportation', recreation: 'Recreation services',
  dining: 'Dining and lodging', finance: 'Finance and insurance', otherServices: 'Other services',
  nonprofits: 'Nonprofit services', energy: 'Energy goods and services', housing: 'Housing',
  coreServices: 'Services ex energy and housing',
}
export type PceCategory = keyof typeof pceCategories

export const gdpCategories = {
  consumption: 'Consumer spending', goods: 'Goods', durables: 'Durable goods', nondurables: 'Nondurable goods',
  services: 'Services', investment: 'Private investment', fixed: 'Fixed investment', business: 'Nonresidential',
  structures: 'Structures', equipment: 'Equipment', intellectual: 'Intellectual property', residential: 'Residential',
  inventories: 'Inventory change', trade: 'Net exports', exports: 'Exports', imports: 'Imports',
  government: 'Government', federal: 'Federal', defense: 'Defense', nondefense: 'Nondefense', state: 'State and local',
}
export type GdpCategory = keyof typeof gdpCategories

// Signed tenths of a percent for rates. BEA contribution tables report
// hundredths of a percentage point, including the subtraction for imports.
export const monthlyMeasures = {
  headline: 'PCE prices', core: 'Core PCE', spending: 'Nominal spending', realSpending: 'Real spending',
  income: 'Personal income', disposable: 'Disposable income', realDisposable: 'Real disposable income', saving: 'Saving rate',
}
export type PceMonth = Record<keyof typeof monthlyMeasures, number>
type PriorRelease = Pick<ReleaseSource, 'publishedAt' | 'sourceUrl' | 'referencePeriod'>

export interface PceReport extends ReleaseSource, PceMonth {
  kind: 'pce'
  annual: number
  coreAnnual: number
  components: Record<PceCategory, { price: number; effect: number; real: number }>
  previousRelease: PriorRelease
  revisions: { period: string; before: PceMonth; after: PceMonth }[]
}

export const quarterlyMeasures = {
  headline: 'Real GDP', demand: 'Private domestic demand', prices: 'GDP price index',
  pce: 'PCE prices', corePce: 'Core PCE',
}
export type GdpPrint = Record<keyof typeof quarterlyMeasures, number> & {
  estimate: GdpEstimate
  contributions: Record<GdpCategory, number>
}
export interface GdpReport extends ReleaseSource, GdpPrint {
  kind: 'gdp'
  priorQuarter: number
  previousEstimate: (GdpPrint & PriorRelease) | null
}

export type BeaReport = PceReport | GdpReport
export function isBeaReport(report?: ReleaseReport): report is BeaReport {
  return report?.kind === 'pce' || report?.kind === 'gdp'
}

export type JointRelease = {
  slug: string
  referencePeriod: string
  effectiveAt: string
  actual: number | null
} & ({ catalyst: 'gdp'; estimate: GdpEstimate } | { catalyst: 'pce' })

// Only simultaneous releases explicitly linked in the catalog share an archive.
// A rescheduled or separately timed estimate can have its own window.
export function windowSlug(event: Pick<MacroEventRecord, 'slug' | 'sharedWindowSlug'>) {
  return event.sharedWindowSlug ?? event.slug
}

export function asCompanion(event: MacroEventRecord): JointRelease | undefined {
  const { slug, referencePeriod, catalyst, gdpEstimate, values } = event
  if (!event.effectiveAt) return
  const base = { slug, referencePeriod, effectiveAt: event.effectiveAt, actual: values.firstActual?.scaledInt ?? null }
  if (catalyst === 'gdp' && gdpEstimate) return { ...base, catalyst, estimate: gdpEstimate }
  if (catalyst === 'pce') return { ...base, catalyst }
}

export function previousQuarter(period: string) {
  const year = Number(period.slice(0, 4))
  const n = Number(period.slice(-1))
  return n === 1 ? String(year - 1) + '-Q4' : String(year) + '-Q' + String(n - 1)
}

// The release date identifies the original BEA workbook. Links in the news
// text can point at interactive tables that have since been revised.
export function nipaWorkbook(quarter: string, estimate: GdpEstimate, publishedAt: string, section: 1 | 2) {
  const month = new Date(publishedAt).toLocaleString('en-US', { month: 'long', timeZone: 'UTC' })
  return 'https://apps.bea.gov/HistData/Files/Releases/GDP_and_PI/' + quarter.replace('-', '/') + '/' +
    estimateNames[estimate] + '_' + month + '-' + publishedAt.slice(8, 10) + '-' + publishedAt.slice(0, 4) +
    '/Section' + String(section) + 'all_xls.xlsx'
}

export function beaWorkbooks(report: BeaReport, companion?: JointRelease) {
  const gdp = report.kind === 'gdp' ? report : companion?.catalyst === 'gdp' ? companion : null
  if (!gdp) return []
  const workbook = (section: 1 | 2) => ({
    url: nipaWorkbook(gdp.referencePeriod, gdp.estimate, report.publishedAt, section),
    label: section === 1 ? 'GDP tables' : 'PCE tables',
  })
  return report.kind === 'gdp' ? [workbook(1), workbook(2)] : [workbook(2)]
}
