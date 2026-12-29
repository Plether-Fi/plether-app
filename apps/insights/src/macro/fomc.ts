import type { ReleaseSource } from './report.ts'

export const statementTopics = {
  growth: 'Economic activity',
  jobs: 'Employment',
  inflation: 'Inflation',
  risks: 'Risks',
  guidance: 'Policy guidance',
  reserves: 'Reserve policy',
} as const
export type Topic = keyof typeof statementTopics
export type Statement = Record<Topic, string>

export const outlookMeasures = {
  funds: 'Fed funds rate',
  gdp: 'Real GDP growth',
  unemployment: 'Unemployment',
  pce: 'PCE inflation',
  core: 'Core PCE inflation',
} as const
export type OutlookMeasure = keyof typeof outlookMeasures
export type EconomicMeasure = Exclude<OutlookMeasure, 'funds'>

// Table 1 is printed in tenths of a percent. Keep these separate from
// Figure 2's dot levels, especially for even-sized groups and rounding ties.
export type ProjectionBand = [median: number, centralLow: number, centralHigh: number, low: number, high: number]
export type Distribution = [lowerTenths: number, count: number][]
export interface SepHorizon {
  funds: ProjectionBand
  gdp: ProjectionBand
  unemployment: ProjectionBand
  pce: ProjectionBand
  core: ProjectionBand | null
  dots: [thousandths: number, count: number][]
  // Figure 3 bins cover two consecutive tenths, e.g. 2.2% through 2.3%.
  distribution: Record<EconomicMeasure, Distribution | null>
}

export interface SepRelease {
  publishedAt: string
  sourceUrl: string
  horizons: Record<string, SepHorizon> // calendar years, then "longer"
}

export interface FomcPrior {
  statement?: { publishedAt: string; sourceUrl: string; topics: Statement }
  projections?: SepRelease
  projectionSlug?: string
}

export interface Dissent {
  name: string
  preferredChangeBp: number // relative to the pre-meeting range
  reason: 'rate' | 'guidance'
}

export interface FomcReport extends ReleaseSource {
  kind: 'fomc'
  // Rate levels are in basis points. The headline is the new upper bound.
  lower: number
  previousLower: number
  previousUpper: number
  takeaway: string
  topics: Statement
  vote: {
    inFavor: number
    dissenters: Dissent[]
    // Only names in the statement itself. Later roll calls belong in minutes.
    supporters?: string[]
  }
  implementation: {
    sourceUrl: string
    effectiveOn: string
    reserveInterest: number
    standingRepo: number
    reverseRepo: number
    reverseRepoLimitBn: number
    primaryCredit: number
    reserveVote: 'unanimous' | 'split'
    creditVote: 'unanimous' | 'split'
    purchases: string
    reinvestment: string
  }
  projections?: SepRelease
  conference?: {
    speaker: string
    sourceUrl: string
    page: number
    preliminary: boolean
    note: string
  }
  minutes?: { sourceUrl: string; releasedOn: string; supporters: string[] }
}

export function fedSource(iso: string, document: 'statement' | 'implementation' | 'projections' | 'minutes' | 'conference') {
  const date = iso.slice(0, 10).replaceAll('-', '')
  const base = 'https://www.federalreserve.gov/'
  if (document === 'conference') return base + 'mediacenter/files/FOMCpresconf' + date + '.pdf'
  if (document === 'minutes') return base + 'monetarypolicy/fomcminutes' + date + '.htm'
  if (document === 'projections') return base + 'monetarypolicy/fomcprojtabl' + date + '.htm'
  return base + 'newsevents/pressreleases/monetary' + date + (document === 'statement' ? 'a.htm' : 'a1.htm')
}

export function dotCount(horizon: SepHorizon) {
  return horizon.dots.reduce((total, [, count]) => total + count, 0)
}
