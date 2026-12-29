import type { FinalDemandId, InputId, ProductId, RevisionId } from './ppi'

// The IDs, grouping and units below are part of the v1 publication format.
// Only disjoint rows belong in a total. A child always sits inside its parent.
export const industries = {
  mining: 'Mining and logging',
  construction: 'Construction',
  manufacturing: 'Manufacturing',
  wholesale: 'Wholesale trade',
  retail: 'Retail trade',
  transportation: 'Transportation and warehousing',
  utilities: 'Utilities',
  information: 'Information',
  finance: 'Financial activities',
  professional: 'Professional and business services',
  educationHealth: 'Private education and health services',
  leisure: 'Leisure and hospitality',
  other: 'Other services',
  government: 'Government',
} as const

export const industryDetails = {
  manufacturing: {
    durable: 'Durable goods',
    nondurable: 'Nondurable goods',
  },
  durable: { auto: 'Motor vehicles and parts' },
  professional: { temp: 'Temporary help services' },
  educationHealth: {
    education: 'Private education',
    healthSocial: 'Health care and social assistance',
  },
  healthSocial: { health: 'Health care', social: 'Social assistance' },
  health: {
    ambulatory: 'Ambulatory care',
    hospitals: 'Hospitals',
    nursing: 'Nursing and residential care',
  },
  leisure: { restaurants: 'Food services and drinking places' },
  government: {
    federal: 'Federal',
    state: 'State government',
    local: 'Local government',
  },
  state: {
    stateEducation: 'State education',
    stateOther: 'State excluding education',
  },
  local: {
    localEducation: 'Local education',
    localOther: 'Local excluding education',
  },
} as const

export const broadPrices = { food: 'Food', energy: 'Energy', core: 'Core' } as const
export const priceDetails = {
  food: { atHome: 'Food at home', away: 'Food away from home' },
  energy: { gasoline: 'Gasoline', fuelOil: 'Fuel oil', electricity: 'Electricity', gas: 'Piped gas' },
  core: { goods: 'Core goods', services: 'Services less energy' },
  goods: { newVehicles: 'New vehicles', usedVehicles: 'Used cars and trucks', apparel: 'Apparel', medicalGoods: 'Medical goods' },
  services: { shelter: 'Shelter', insurance: 'Motor vehicle insurance', airfares: 'Airline fares', medicalServices: 'Medical services' },
  shelter: { rent: 'Primary rent', oer: 'Owners’ equivalent rent', lodging: 'Lodging away from home' },
} as const

// This is an alternative partition of all items. Apparel is the same BLS row in both views.
export const spendingGroups = {
  housing: 'Housing',
  transportation: 'Transportation',
  foodBeverages: 'Food and beverages',
  medical: 'Medical care',
  education: 'Education and communication',
  recreation: 'Recreation',
  other: 'Other goods and services',
  apparel: 'Apparel',
} as const

type ChildIds<T> = { [K in keyof T]: keyof T[K] }[keyof T]
export type IndustryId = keyof typeof industries | ChildIds<typeof industryDetails>
export type PriceId = keyof typeof broadPrices | ChildIds<typeof priceDetails> | keyof typeof spendingGroups

export interface ReleaseSource {
  schemaVersion: 1
  referencePeriod: string
  publishedAt: string
  capturedAt: string
  verifiedAt: string
  sourceUrl: string
  // Same integer scale as the linked first actual. Never a replacement for it.
  headline: number
  note?: string
}

export interface PayrollRevision {
  period: string
  before: number
  after: number
}

export interface PayrollReport extends ReleaseSource {
  kind: 'nfp'
  // Employment and revisions are counts of jobs, household changes are counts of people.
  private: number
  goods: number
  services: number
  industries: Record<IndustryId, number>
  revisions: [PayrollRevision, PayrollRevision]
  threeMonthAverage: number
  // Tenths of an index point, percentage point or hour. Dollar figures are cents.
  privateDiffusion: number
  manufacturingDiffusion: number
  pay: {
    hourly: number
    previousHourly: number
    monthly: number | 'not_stated'
    annual: number
    productionHourly: number
    weekly: number
    hours: number
    previousHours: number
    aggregateHoursIndex: number
    aggregateHoursChange: number
  }
  households: {
    unemployment: number
    previousUnemployment: number
    underutilization: number
    participation: number
    previousParticipation: number
    employmentPopulation: number
    employedChange: number
    partTimeChange: number
  }
}

export interface PriceComponent {
  weight: number // preceding month's relative importance, thousandths of a percent
  monthly: number | 'unavailable' // tenths of a percent
  effect: number // published effect on all items, thousandths of a percentage point
}

export interface CpiReport extends ReleaseSource {
  kind: 'cpi'
  annual: number | 'missing_base'
  coreAnnual: number | 'missing_base'
  components: Record<PriceId, PriceComponent>
  // Separately published at the same time as CPI. Changes in tenths of a percent.
  realEarnings?: {
    sourceUrl: string
    publishedAt: string
    hourly: number
    weekly: number
    annual: number | 'missing_base'
    productionHourly: number
  }
}

interface ProducerRate {
  monthly: number // tenths of a percent, SA unless explicitly marked NSA
  annual: number // tenths of a percent, NSA
}

export interface PpiRevision {
  period: string
  before: Record<RevisionId, number> | 'first_published'
  after: Record<RevisionId, number>
}

export interface PpiReport extends ReleaseSource {
  kind: 'ppi'
  annual: number
  drivers: string // reviewed attribution from the release narrative
  weightsAsOf: string // Table 1, December relative importance in thousandths of a percent
  finalDemand: Record<FinalDemandId, ProducerRate & { weight: number }>
  inputs: Record<InputId, ProducerRate>
  products: Record<ProductId, ProducerRate & { adjustment: 'SA' | 'NSA' }>
  previousRelease: { sourceUrl: string; publishedAt: string; referencePeriod: string }
  revisions: PpiRevision[] // preceding twelve Table A months, most recent first
}

export type BlsReport = PayrollReport | CpiReport | PpiReport
export type ReleaseReport = BlsReport | import('./bea').BeaReport | import('./fomc').FomcReport | import('./ecb').EcbReport | import('./boj').BojReport

export function isBlsReport(report?: ReleaseReport): report is BlsReport {
  return report?.kind === 'nfp' || report?.kind === 'cpi' || report?.kind === 'ppi'
}

export interface CpiAtRelease {
  slug: string
  referencePeriod: string
  publishedAt: string
  monthly: number
}

// Derived companion data. Keep later CPI observations out of the payroll print.
export interface JobsDay {
  slug: string
  referencePeriod: string
  publishedAt: string
  hourlyChange: number
  monthly: PayrollReport['pay']['monthly']
}

// A single dated FRED export for series comparisons, separate from first prints.
// CPIAUCSL and CPILFESL, seasonally adjusted, in thousandths of an index point.
export interface CpiIndexes {
  asOf: string
  verifiedAt: string
  levels: Partial<Record<string, { all: number; core: number }>>
}

export function annualized(indexes: CpiIndexes, period: string, key: 'all' | 'core', months: 3 | 6) {
  const end = indexes.levels[period]
  const start = indexes.levels[priorMonth(period, months)]
  if (!start || !end) return 'unavailable'
  for (let i = 1; i < months; i++) {
    if (!indexes.levels[priorMonth(period, i)]) return 'unavailable'
  }
  // Hundredths of a percent. Round once, after compounding the index ratio.
  return Math.round(10000 * ((end[key] / start[key]) ** (12 / months) - 1))
}

export function priorMonth(period: string, months = 1) {
  const [year, month] = period.split('-').map(Number)
  return new Date(Date.UTC(year, month - 1 - months, 1)).toISOString().slice(0, 7)
}

export function netRevision(report: PayrollReport) {
  return report.revisions.reduce((sum, { before, after }) => sum + after - before, 0)
}

export function industryRounding(report: PayrollReport) {
  const rows = Object.keys(industries) as IndustryId[]
  return report.headline * 1000 - rows.reduce((total, id) => total + report.industries[id], 0)
}

export function priceBreadth(report: CpiReport) {
  const rates = (Object.keys(spendingGroups) as (keyof typeof spendingGroups)[]).map(id => report.components[id].monthly)
  const available = rates.filter(rate => typeof rate === 'number')
  return {
    up: available.filter(rate => rate > 0).length,
    down: available.filter(rate => rate < 0).length,
    flat: available.filter(rate => rate === 0).length,
    total: available.length,
  }
}
