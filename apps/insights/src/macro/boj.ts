import type { ReleaseSource } from './report.ts'

export const bojTopics = {
  decision: 'Policy decision',
  activity: 'Growth and spending',
  prices: 'Inflation',
  wages: 'Wages and services',
  risks: 'Risks and exchange rates',
  guidance: 'Policy guidance',
  operations: 'Other measures',
} as const
export type BojStatement = Record<keyof typeof bojTopics, string>

export const bojMeasures = {
  cpi: 'CPI excluding fresh food',
  exEnergy: 'CPI excluding fresh food and energy',
  gdp: 'Real GDP growth',
} as const
export type BojMeasure = keyof typeof bojMeasures
// Tenths of a percentage point. April can include realized CPI for the fiscal
// year that just ended alongside a still-projected GDP figure for that year.
export interface BojBand { low: number; median: number; high: number }
export type BojValue = BojBand | { actual: number }
export type BojForecast = Record<BojMeasure, BojValue>
export type BojRisk = 'balanced' | 'upside' | 'downside'
type Source = Pick<ReleaseSource, 'publishedAt' | 'sourceUrl'>

export interface BojProjections extends Source {
  tablePage: number
  horizons: Partial<Record<string, BojForecast>>
  priceRisk: BojRisk
  growthRisk: BojRisk
  fullReport?: Source
}

export interface BojPrior {
  statement?: Source & { topics: BojStatement }
  projections?: BojProjections
  projectionSlug?: string
}

// The operating guideline is a target for the uncollateralized overnight
// call rate. Facility rates and dissenting alternatives also use basis points.
export interface BojRates {
  headline: number
  deposit: number
  lending: number
  effectiveOn: string
}

export interface BojVote {
  for: string[]
  against: { member: string; preferred: number; reason: string }[]
  absent: string[]
}

export interface BojOperations {
  // Planned monthly purchases and annual disposals in billions of yen.
  monthlyJgb: number
  quarterlyReduction: number
  planUrl: string
  plan: string
  annualEtf: number
  annualReit: number
  salesUrl: string
  nextEtf?: { from: string; annual: number }
  // Other motions apply to the same participating board, independently of
  // the guideline vote. Do not copy the rate dissenters to other votes.
  motion?: { title: string; sourceUrl: string; against: string[]; note: string }
}

export interface BojReport extends ReleaseSource, BojRates {
  kind: 'boj'
  releasePage: number
  previous: BojRates & Source
  vote: BojVote
  wording?: string
  takeaway: string
  topics: BojStatement
  operations: BojOperations
  projections?: BojProjections
  conference?: { startsAt: string; speaker: string; duration: number; transcriptOn: string; sourceUrl: string }
  opinions?: Source & { note: string }
  minutes?: Source & { note: string }
}

export function fiscalYear(day: string) {
  return Number(day.slice(0, 4)) - (Number(day.slice(5, 7)) < 4 ? 1 : 0)
}

export function tokyoDate(instant: string) {
  return new Date(Date.parse(instant) + 9 * 3600000).toISOString().slice(0, 10)
}

export function bojVote({ vote }: BojReport) {
  return String(vote.for.length) + '–' + String(vote.against.length)
}

export function bojDocument(day: string, type: 'decision' | 'view' | 'full' | 'opinions' | 'minutes') {
  const root = 'https://www.boj.or.jp/en/mopo/'
  const year = day.slice(0, 4)
  const id = day.slice(2, 10).replaceAll('-', '')
  if (type === 'decision') return root + 'mpmdeci/mpr_' + year + '/k' + id + 'a.pdf'
  if (type === 'view' || type === 'full') return root + 'outlook/gor' + id.slice(0, 4) + (type === 'view' ? 'a' : 'b') + '.pdf'
  const prefix = type === 'opinions' ? 'opinion_' + year + '/opi' : 'minu_' + year + '/g'
  return root + 'mpmsche_minu/' + prefix + id + '.pdf'
}
