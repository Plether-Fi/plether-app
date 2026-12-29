import type { ReleaseSource } from './report.ts'

export const ecbTopics = {
  decision: 'Policy decision',
  inflation: 'Inflation',
  growth: 'Economic activity',
  risks: 'Risks',
  guidance: 'Policy guidance',
  purchases: 'APP and PEPP',
  protection: 'Transmission protection',
} as const

export type EcbStatement = Record<keyof typeof ecbTopics, string>

// Staff projections use annual rates, in tenths of a percent. Technical
// assumptions use their own units. USD per EUR is in cents, oil and gas in tenths.
export const projectionMeasures = {
  hicp: 'HICP inflation',
  core: 'HICP excluding energy and food',
  gdp: 'Real GDP growth',
  energy: 'Energy',
  food: 'Food',
  goods: 'Non-energy industrial goods',
  services: 'Services',
  unemployment: 'Unemployment rate',
  employment: 'Employment growth',
  compensation: 'Compensation per employee',
  productivity: 'GDP per employee',
  costs: 'Unit labour costs',
  profits: 'Unit profits',
  oil: 'Oil · USD per barrel',
  gas: 'Natural gas · EUR per MWh',
  usd: 'USD per EUR',
  euribor: 'Three-month EURIBOR',
} as const

export const scenarioMeasures = ['hicp', 'core', 'gdp'] as const
export const scenarioNames = { milder: 'Milder', adverse: 'Adverse', severe: 'Severe' } as const
export type EcbMetric = keyof typeof projectionMeasures
export type Scenario = keyof typeof scenarioNames
export type EcbPath = Record<typeof scenarioMeasures[number], number>

// Some releases do not break out services, goods or profits. Scenario
// coverage can also differ from the baseline, including within a release.
export type EcbHorizon = Record<Exclude<EcbMetric, 'services' | 'goods' | 'profits'>, number> &
  Record<'services' | 'goods' | 'profits', number | null> & {
    scenarios?: Partial<Record<Scenario, EcbPath>>
  }

export interface EcbProjections {
  releasedOn: string
  sourceUrl: string
  assumptionsAsOf: string
  horizons: Partial<Record<string, EcbHorizon>>
  scenarioNote?: string
}

// All policy rates are in basis points. A hold retains the date the
// existing rates took effect. publishedAt is the announcement instant.
export interface EcbRates {
  headline: number // deposit facility
  refinancing: number
  lending: number
  effectiveOn: string
}

type Source = Pick<ReleaseSource, 'publishedAt' | 'sourceUrl'>

export interface EcbPrior {
  statement?: Source & { topics: EcbStatement }
  projections?: EcbProjections
  projectionSlug?: string
}

export interface EcbBriefing {
  sourceUrl: string
  startsAt: string
  support?: 'unanimous' | 'broad' | 'majority'
  note: string
  // The conference can cite a newer month for loan volumes than rates.
  ratesMonth: string
  firmRate: number
  mortgageRate: number
  growthMonth: string
  firmGrowth: number
  mortgageGrowth: number
}

export interface EcbReport extends ReleaseSource, EcbRates {
  kind: 'ecb'
  previous: EcbRates & Source
  takeaway: string
  topics: EcbStatement
  projections?: EcbProjections
  briefing?: EcbBriefing
  account?: { releasedOn: string; sourceUrl: string; note: string }
  nearby?: Source & ({ kind: 'ppi' } | { kind: 'gdp_income'; incomeUrl: string })
}

export function nearbyRelease({ nearby, publishedAt }: EcbReport) {
  if (!nearby) return
  const offset = (Date.parse(nearby.publishedAt) - Date.parse(publishedAt)) / 60_000
  const label = nearby.kind === 'ppi' ? 'US PPI' : 'US GDP and income'
  return { ...nearby, offset, label }
}

export const ecbRatesUrl = 'https://www.ecb.europa.eu/stats/policy_and_exchange_rates/key_ecb_interest_rates/html/index.en.html'

export function staffName(releasedOn: string) {
  return ['06', '12'].includes(releasedOn.slice(5, 7)) ? 'Eurosystem staff' : 'ECB staff'
}
