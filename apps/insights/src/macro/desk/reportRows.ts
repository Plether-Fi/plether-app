import { formatReferencePeriod, formatScaledValue, formatSignedPct } from '../math'
import { finalDemand, type RevisionId } from '../ppi'
import { producerFacts, producerRows, type ppiViews } from './ppiRows'
import {
  annualized, broadPrices, industries, industryDetails, netRevision, priceBreadth, priceDetails, spendingGroups,
  type CpiAtRelease, type CpiIndexes, type CpiReport, type IndustryId, type JobsDay, type PayrollReport, type PriceComponent, type PriceId, type BlsReport,
} from '../report'

export const payrollViews = ['Industries', 'Revisions', 'Pay & hours', 'Households'] as const
export const cpiViews = ['Components', 'Spending', 'Real pay'] as const
export const priceFields = ['Effect', 'Rate', 'Weight'] as const
export type ReportView = typeof payrollViews[number] | typeof cpiViews[number] | typeof ppiViews[number] | 'Trend'
export type ReportData = BlsReport & { jobsDay?: JobsDay; indexes?: CpiIndexes; cpiAtRelease?: CpiAtRelease }
export type ReportField = typeof priceFields[number] | 'Monthly' | 'Annual' | RevisionId
export type ReportValue = number | 'missing_base' | 'not_stated' | 'unavailable' | 'first_published'
type Unit = 'contribution' | 'jobs' | 'rate' | 'percent' | 'effect' | 'weight' | 'dollars' | 'payChange' | 'hours' | 'hoursChange' | 'index' | 'points' | 'pace' | 'level'

export function reportNumber(value: ReportValue, unit: Unit, difference = false) {
  if (typeof value !== 'number') return '—'
  if (unit === 'jobs') {
    return formatScaledValue(value / 100, { decimalScale: 1, unitShort: 'k' })?.replace('.0k', 'k') ?? '—'
  }
  if (unit === 'contribution') return formatSignedPct(value / 100, 2).replace('%', ' pp')
  if (unit === 'pace') {
    const rate = formatSignedPct(value / 100, 2)
    return difference ? rate.replace('%', ' pp') : rate
  }
  if (unit === 'rate' || unit === 'percent') {
    if (difference) return formatSignedPct(value / 10, 1).replace('%', ' pp')
    return unit === 'rate' ? formatSignedPct(value / 10, 1) : (value / 10).toFixed(1) + '%'
  }
  const signed = difference || unit === 'effect' || unit === 'payChange' || unit === 'hoursChange' || unit === 'points'
  const sign = value < 0 ? '−' : signed && value > 0 ? '+' : ''
  const size = Math.abs(value)
  if (unit === 'level') return sign + (size / 1000).toFixed(3)
  if (unit === 'weight' || unit === 'effect') {
    return sign + (size / 1000).toFixed(3) + (unit === 'weight' && !difference ? '%' : ' pp')
  }
  if (unit === 'dollars' || unit === 'payChange') return sign + '$' +
    (size / 100).toLocaleString('en-US', { minimumFractionDigits: 2, maximumFractionDigits: 2 })
  return sign + (size / 10).toFixed(1) + (unit === 'hours' || unit === 'hoursChange' ? ' h' : unit === 'points' ? ' pp' : '')
}

export interface ReportRow {
  id: string
  label: string
  value: ReportValue
  unit: Unit
  bar?: boolean
  children?: ReportRow[]
  price?: PriceComponent
  adjustment?: 'SA' | 'NSA'
  revision?: { period: string; was: number | null; now: number; unit?: Unit }
  detail?: string
}

export function flatten(rows: ReportRow[], expanded?: Set<string>, depth = 0): (ReportRow & { depth: number })[] {
  return rows.flatMap(row => [
    { ...row, depth },
    ...(row.children && (!expanded || expanded.has(row.id)) ? flatten(row.children, expanded, depth + 1) : []),
  ])
}

export function revisionText({ was, now, unit = 'rate' }: NonNullable<ReportRow['revision']>) {
  return (was === null ? 'First ' : reportNumber(was, unit) + ' → ') + reportNumber(now, unit)
}

function row(id: string, label: string, value: ReportValue, unit: Unit, detail?: string): ReportRow {
  return { id, label, value, unit, detail }
}

type Group<Id extends string> = Partial<Record<Id, string>>
const jobChildren: Partial<Record<IndustryId, Group<IndustryId>>> = industryDetails
const priceChildren: Partial<Record<PriceId, Group<PriceId>>> = priceDetails

function jobs(r: PayrollReport, group: Group<IndustryId>): ReportRow[] {
  return (Object.entries(group) as [IndustryId, string][]).map(([id, label]) => {
    const children = jobChildren[id]
    return { ...row(id, label, r.industries[id], 'jobs'), bar: true, children: children && jobs(r, children) }
  })
}

function prices(r: CpiReport, group: Group<PriceId>, field: ReportField): ReportRow[] {
  return (Object.entries(group) as [PriceId, string][]).map(([id, label]) => {
    const price = r.components[id]
    const children = priceChildren[id]
    const unit = field === 'Weight' ? 'weight' : field === 'Rate' ? 'rate' : 'effect'
    const name = label + (id === 'away' || id === 'medicalGoods' ? ' · NSA' : '')
    return { ...row(id, name, price[unit === 'rate' ? 'monthly' : unit], unit), bar: true, price,
      children: children && prices(r, children, field) }
  })
}

export function mainRows(r: BlsReport): ReportRow[] {
  if (r.kind === 'cpi') return prices(r, broadPrices, 'Effect')
  if (r.kind === 'ppi') return (Object.keys(finalDemand) as (keyof typeof finalDemand)[]).map(id =>
    row(id, finalDemand[id][1], r.finalDemand[id].monthly, 'rate'))
  return [
    row('goods', 'Private goods', r.goods, 'jobs'),
    row('services', 'Private services', r.services, 'jobs'),
    row('government', 'Government', r.industries.government, 'jobs'),
  ]
}

export function reportRows(r: ReportData, view: ReportView, field: ReportField): ReportRow[] {
  if (r.kind === 'ppi') return producerRows(r, view, field)
  if (r.kind === 'cpi') {
    if (view === 'Trend' && r.indexes) {
      const { indexes, referencePeriod } = r
      const level = indexes.levels[referencePeriod]
      return [
        ...([3, 6] as const).flatMap(n => (['all', 'core'] as const).map(key => ({
          ...row(key + String(n), (key === 'all' ? 'All items' : 'Core') + ' · ' + String(n) + 'm annualized',
            annualized(indexes, referencePeriod, key, n), 'pace'), bar: true,
        }))),
        row('allIndex', 'All items index', level?.all ?? 'unavailable', 'level'),
        row('coreIndex', 'Core index', level?.core ?? 'unavailable', 'level'),
      ]
    }
    if (view === 'Spending') return prices(r, spendingGroups, field)
    if (view !== 'Real pay') return prices(r, broadPrices, field)
    const real = r.realEarnings
    return [
      row('nominal', 'Hourly pay on jobs day · m/m', r.jobsDay?.monthly ?? 'unavailable', 'rate'),
      row('cents', 'Hourly pay change on jobs day', r.jobsDay?.hourlyChange ?? 'unavailable', 'payChange'),
      row('cpi', 'CPI · m/m', r.headline, 'rate'),
      row('hourly', 'Real hourly pay · m/m', real?.hourly ?? 'unavailable', 'rate'),
      row('weekly', 'Real weekly pay · m/m', real?.weekly ?? 'unavailable', 'rate'),
      row('annual', 'Real hourly pay · y/y', real?.annual ?? 'unavailable', 'rate'),
      row('production', 'Production and nonsupervisory hourly pay · m/m', real?.productionHourly ?? 'unavailable', 'rate'),
    ]
  }
  const { pay, households: hh } = r
  switch (view) {
    case 'Revisions': return [
      ...r.revisions.flatMap(({ before, after, period }, i) => {
        const name = i === 0 ? 'Two months prior' : 'One month prior'
        const month = formatReferencePeriod(period, 'short')
        const id = String(i)
        return [
          row(id + 'before', name + ' · previous', before, 'jobs', month),
          row(id + 'after', name + ' · revised', after, 'jobs'),
          { ...row(id + 'change', name + ' · revision', after - before, 'jobs'), bar: true },
        ]
      }),
      { ...row('net', 'Combined revision', netRevision(r), 'jobs'), bar: true },
      row('average', 'Three-month average', r.threeMonthAverage, 'jobs'),
    ]
    case 'Pay & hours': return [
      row('hourly', 'Average hourly pay', pay.hourly, 'dollars'),
      row('hourlyChange', 'Hourly pay change', pay.hourly - pay.previousHourly, 'payChange'),
      row('monthly', 'Hourly pay · m/m', pay.monthly, 'rate'),
      row('annual', 'Hourly pay · y/y', pay.annual, 'rate'),
      row('weekly', 'Average weekly pay', pay.weekly, 'dollars'),
      row('hours', 'Weekly hours', pay.hours, 'hours'),
      row('hoursChange', 'Workweek change', pay.hours - pay.previousHours, 'hoursChange'),
      row('aggregate', 'Aggregate hours · 2007 = 100', pay.aggregateHoursIndex, 'index'),
      row('aggregateChange', 'Aggregate hours · m/m', pay.aggregateHoursChange, 'rate'),
      row('production', 'Production and nonsupervisory hourly pay', pay.productionHourly, 'dollars'),
    ]
    case 'Households': return [
      row('unemployment', 'Unemployment · U-3', hh.unemployment, 'percent'),
      row('unemploymentChange', 'U-3 change', hh.unemployment - hh.previousUnemployment, 'points'),
      row('underutilization', 'Underutilization · U-6', hh.underutilization, 'percent'),
      row('participation', 'Participation', hh.participation, 'percent'),
      row('participationChange', 'Participation change', hh.participation - hh.previousParticipation, 'points'),
      row('employmentPopulation', 'Employment / population', hh.employmentPopulation, 'percent'),
      row('employed', 'Change in people employed', hh.employedChange, 'jobs'),
      row('partTime', 'Involuntary part-time change', hh.partTimeChange, 'jobs'),
    ]
    default: return jobs(r, industries)
  }
}

export function breadthText(r: CpiReport) {
  const { up, down, flat, total } = priceBreadth(r)
  return String(up) + ' up · ' + String(down) + ' down · ' + String(flat) + ' flat' + (total === 8 ? '' : ' (' + String(total) + ' of 8 reported)')
}

export function reportFacts(r: BlsReport): ReportRow[] {
  if (r.kind === 'ppi') return producerFacts(r)
  if (r.kind === 'nfp') return [
    row('private', 'Private jobs', r.private, 'jobs'),
    row('revisions', 'Two-month revision', netRevision(r), 'jobs'),
    row('pay', 'Hourly pay change', r.pay.hourly - r.pay.previousHourly, 'payChange'),
    row('u3', 'Unemployment', r.households.unemployment, 'percent'),
  ]
  return [
    row('core', 'Core CPI · m/m', r.components.core.monthly, 'rate'),
    row('annual', 'All items · y/y', r.annual, 'rate'),
    row('annualCore', 'Core CPI · y/y', r.coreAnnual, 'rate'),
    row('shelter', 'Shelter effect', r.components.shelter.effect, 'effect'),
  ]
}

function describeJobs(name: string, change: number) {
  if (change === 0) return name + ' saw no change in jobs'
  return name + (change > 0 ? ' added ' : ' lost ') + Math.abs(change).toLocaleString('en-US') + ' jobs'
}

export function reportSummary(r: BlsReport) {
  if (r.kind === 'ppi') return r.drivers
  if (r.kind === 'nfp') {
    const gov = r.industries.government
    if (r.private * gov < 0) {
      const local = r.industries.localEducation
      const detail = local / gov >= 0.5 ? ' ' + describeJobs('Local government education', local) + '.' : ''
      return describeJobs('Private employers', r.private) + ' while ' + describeJobs('government', gov) + '.' + detail
    }
    const [a, b] = (Object.keys(industries) as (keyof typeof industries)[])
      .sort((a, b) => Math.abs(r.industries[b]) - Math.abs(r.industries[a]))
    return describeJobs(industries[a], r.industries[a]) + '. ' + describeJobs(industries[b], r.industries[b]) + '.'
  }
  const sorted = (Object.keys(broadPrices) as (keyof typeof broadPrices)[])
    .sort((a, b) => r.components[b].effect - r.components[a].effect)
  const largest = sorted[0]
  const smallest = sorted[2]
  const describe = (value: number) => (value > 0 ? ' added ' : ' subtracted ') + (Math.abs(value) / 1000).toFixed(3) + ' pp'
  const broad = (id: keyof typeof broadPrices) => (id === 'core' ? 'Core prices' : broadPrices[id]) + describe(r.components[id].effect)
  const lead = Math.abs(r.components[largest].effect) >= Math.abs(r.components[smallest].effect) ? largest : smallest
  const effect = r.components[lead].effect
  if (effect === 0) return 'All three effects were zero at published precision.'
  const child = { energy: 'gasoline', core: 'shelter', food: 'atHome' } as const
  const example = r.components[child[lead]].effect
  const label = { energy: 'Within energy, gasoline', core: 'Within core, shelter', food: 'Within food, groceries' }
  const gas = r.components.gasoline.monthly
  const detail = lead === 'energy' && example === effect && typeof gas === 'number' && gas !== 0
    ? ' Gasoline prices ' + (gas > 0 ? 'rose ' : 'fell ') + (Math.abs(gas) / 10).toFixed(1) + '%, accounting for the full energy effect at published precision.'
    : example / effect >= 0.5 ? ' ' + label[lead] + describe(example) + '.' : ''
  if (r.components[largest].effect > 0 && r.components[smallest].effect < 0) {
    return broad(largest) + ' while ' + broad(smallest).toLowerCase() + '.' + detail
  }
  return broad(lead) + ', the largest of the three effects.' + detail
}

// Use disjoint rows for both examples. A nested category could otherwise
// displace its own parent, or double-count an effect in the same comparison.
export function comparisonSummary(first: BlsReport, second: BlsReport) {
  const describe = (r: BlsReport) => {
    const rows = r.kind === 'ppi' ? mainRows(r) : r.kind === 'nfp' ? jobs(r, industries) : prices(r, spendingGroups, 'Effect')
    const [top] = rows.sort((a, b) => Math.abs(Number(b.value)) - Math.abs(Number(a.value)))
    return { period: formatReferencePeriod(r.referencePeriod, 'short'), label: top.label, value: reportNumber(top.value, top.unit) }
  }
  const title = first.kind === 'ppi' ? 'Largest monthly sector changes' :
    first.kind === 'nfp' ? 'Largest industry changes' : 'Largest effects by spending group'
  return { title, rows: [describe(first), describe(second)] }
}
