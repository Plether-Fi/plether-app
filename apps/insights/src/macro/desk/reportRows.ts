import { englishMessages, type Messages } from '../../i18n/macro'
import { finalDemand, type RevisionId } from '../ppi'
import { producerFacts, producerRows, type ppiViews } from './ppiRows'
import {
  annualized, broadPrices, industries, industryDetails, netRevision, priceBreadth, priceDetails, spendingGroups,
  type CpiAtRelease, type CpiIndexes, type CpiReport, type IndustryId, type JobsDay, type PayrollReport, type PriceComponent, type PriceId, type BlsReport,
} from '../report'

export const payrollViews = ['industries', 'revisions', 'pay-hours', 'households'] as const
export const cpiViews = ['components', 'spending', 'real-pay'] as const
export const priceFields = ['effect', 'rate', 'weight'] as const
export type ReportView = typeof payrollViews[number] | typeof cpiViews[number] | typeof ppiViews[number] | 'trend'
export type ReportData = BlsReport & { jobsDay?: JobsDay; indexes?: CpiIndexes; cpiAtRelease?: CpiAtRelease }
export type ReportField = typeof priceFields[number] | 'monthly' | 'annual' | RevisionId
export type ReportValue = number | 'missing_base' | 'not_stated' | 'unavailable' | 'first_published'
type Unit = 'contribution' | 'jobs' | 'rate' | 'percent' | 'effect' | 'weight' | 'dollars' | 'payChange' | 'hours' | 'hoursChange' | 'index' | 'points' | 'pace' | 'level'

export function reportNumber(value: ReportValue, unit: Unit, difference = false, i18n = englishMessages) {
  if (typeof value !== 'number') return '—'
  if (unit === 'jobs') {
    const decimalScale = value % 1000 === 0 ? 0 : 1
    return i18n.scaled(value / (decimalScale ? 100 : 1000), { decimalScale, unitShort: 'k' }) ?? '—'
  }
  if (unit === 'contribution') return i18n.points(value / 100, 2)
  if (unit === 'pace') return difference ? i18n.points(value / 100, 2) : i18n.signedPct(value / 100, 2)
  if (unit === 'rate' || unit === 'percent') {
    if (difference) return i18n.points(value / 10)
    return i18n.pct(value / 10, 1, unit === 'rate')
  }
  const signed = difference || unit === 'effect' || unit === 'payChange' || unit === 'hoursChange' || unit === 'points'
  const sign = value < 0 ? '−' : signed && value > 0 ? '+' : ''
  const size = Math.abs(value)
  if (unit === 'level') return sign + i18n.decimal(size / 1000, 3)
  if (unit === 'weight' || unit === 'effect') {
    return unit === 'weight' && !difference ? i18n.pct(value / 1000, 3) : i18n.points(value / 1000, 3)
  }
  if (unit === 'dollars' || unit === 'payChange') return i18n.fmt.ltr(sign + i18n.currency(size / 100, 'USD', 2))
  const amount = sign + i18n.decimal(size / 10, 1)
  if (unit === 'hours' || unit === 'hoursChange') return i18n.t('macro.units.hours', { value: amount })
  return unit === 'points' ? i18n.points(value / 10) : amount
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

export function revisionText({ was, now, unit = 'rate' }: NonNullable<ReportRow['revision']>, i18n = englishMessages) {
  return (was === null ? i18n.t('macro.first') : reportNumber(was, unit, undefined, i18n) + ' → ') + reportNumber(now, unit, undefined, i18n)
}

function row(id: string, label: string, value: ReportValue, unit: Unit, detail?: string): ReportRow {
  return { id, label, value, unit, detail }
}

type Group<Id extends string> = Partial<Record<Id, string>>
const jobChildren: Partial<Record<IndustryId, Group<IndustryId>>> = industryDetails
const priceChildren: Partial<Record<PriceId, Group<PriceId>>> = priceDetails

function jobs(i18n: Messages, r: PayrollReport, group: Group<IndustryId>): ReportRow[] {
  return (Object.entries(group) as [IndustryId, string][]).map(([id]) => {
    const children = jobChildren[id]
    return { ...row(id, i18n.t(`macro.industry.${id}`), r.industries[id], 'jobs'), bar: true, children: children && jobs(i18n, r, children) }
  })
}

function prices(i18n: Messages, r: CpiReport, group: Group<PriceId>, field: ReportField): ReportRow[] {
  return (Object.entries(group) as [PriceId, string][]).map(([id]) => {
    const price = r.components[id]
    const children = priceChildren[id]
    const unit = field === 'weight' ? 'weight' : field === 'rate' ? 'rate' : 'effect'
    const name = i18n.t(`macro.price.${id}`) + (id === 'away' || id === 'medicalGoods' ? i18n.t('macro.nsa') : '')
    return { ...row(id, name, price[unit === 'rate' ? 'monthly' : unit], unit), bar: true, price,
      children: children && prices(i18n, r, children, field) }
  })
}

export function mainRows(r: BlsReport, i18n = englishMessages): ReportRow[] {
  if (r.kind === 'cpi') return prices(i18n, r, broadPrices, 'effect')
  if (r.kind === 'ppi') return (Object.keys(finalDemand) as (keyof typeof finalDemand)[]).map(id =>
    row(id, i18n.t(`macro.demand.${id}`), r.finalDemand[id].monthly, 'rate'))
  return [
    row('goods', i18n.t('macro.privateGoods'), r.goods, 'jobs'),
    row('services', i18n.t('macro.privateServices'), r.services, 'jobs'),
    row('government', i18n.t('macro.government'), r.industries.government, 'jobs'),
  ]
}

export function reportRows(r: ReportData, view: ReportView, field: ReportField, i18n = englishMessages): ReportRow[] {
  if (r.kind === 'ppi') return producerRows(r, view, field, i18n)
  if (r.kind === 'cpi') {
    if (view === 'trend' && r.indexes) {
      const { indexes, referencePeriod } = r
      const level = indexes.levels[referencePeriod]
      return [
        ...([3, 6] as const).flatMap(n => (['all', 'core'] as const).map(key => ({
          ...row(key + String(n), i18n.t('macro.mAnnualized', {
            state: (key === 'all' ? i18n.t('macro.allItems') : i18n.t('macro.core')),
            months: i18n.number(n),
          }),
            annualized(indexes, referencePeriod, key, n), 'pace'), bar: true,
        }))),
        row('allIndex', i18n.t('macro.allItemsIndex'), level?.all ?? 'unavailable', 'level'),
        row('coreIndex', i18n.t('macro.coreIndex'), level?.core ?? 'unavailable', 'level'),
      ]
    }
    if (view === 'spending') return prices(i18n, r, spendingGroups, field)
    if (view !== 'real-pay') return prices(i18n, r, broadPrices, field)
    const real = r.realEarnings
    return [
      row('nominal', i18n.t('macro.hourlyPayOnJobsDayM'), r.jobsDay?.monthly ?? 'unavailable', 'rate'),
      row('cents', i18n.t('macro.hourlyPayChangeOnJobsDay'), r.jobsDay?.hourlyChange ?? 'unavailable', 'payChange'),
      row('cpi', i18n.t('macro.cpiMM'), r.headline, 'rate'),
      row('hourly', i18n.t('macro.realHourlyPayMM'), real?.hourly ?? 'unavailable', 'rate'),
      row('weekly', i18n.t('macro.realWeeklyPayMM'), real?.weekly ?? 'unavailable', 'rate'),
      row('annual', i18n.t('macro.realHourlyPayYY'), real?.annual ?? 'unavailable', 'rate'),
      row('production', i18n.t('macro.productionAndNonsupervisoryHourlyPayM'), real?.productionHourly ?? 'unavailable', 'rate'),
    ]
  }
  const { pay, households: hh } = r
  switch (view) {
    case 'revisions': return [
      ...r.revisions.flatMap(({ before, after, period }, i) => {
        const name = i === 0 ? i18n.t('macro.twoMonthsPrior') : i18n.t('macro.oneMonthPrior')
        const month = i18n.period(period, 'short')
        const id = String(i)
        return [
          row(id + 'before', i18n.t('macro.namePrevious', { name }), before, 'jobs', month),
          row(id + 'after', i18n.t('macro.nameRevised', { name }), after, 'jobs'),
          { ...row(id + 'change', i18n.t('macro.revision', { name }), after - before, 'jobs'), bar: true },
        ]
      }),
      { ...row('net', i18n.t('macro.combinedRevision'), netRevision(r), 'jobs'), bar: true },
      row('average', i18n.t('macro.threeMonthAverage'), r.threeMonthAverage, 'jobs'),
    ]
    case 'pay-hours': return [
      row('hourly', i18n.t('macro.averageHourlyPay'), pay.hourly, 'dollars'),
      row('hourlyChange', i18n.t('macro.hourlyPayChange'), pay.hourly - pay.previousHourly, 'payChange'),
      row('monthly', i18n.t('macro.hourlyPayMM'), pay.monthly, 'rate'),
      row('annual', i18n.t('macro.hourlyPayYY'), pay.annual, 'rate'),
      row('weekly', i18n.t('macro.averageWeeklyPay'), pay.weekly, 'dollars'),
      row('hours', i18n.t('macro.weeklyHours'), pay.hours, 'hours'),
      row('hoursChange', i18n.t('macro.workweekChange'), pay.hours - pay.previousHours, 'hoursChange'),
      row('aggregate', i18n.t('macro.aggregateHours2007100'), pay.aggregateHoursIndex, 'index'),
      row('aggregateChange', i18n.t('macro.aggregateHoursMM'), pay.aggregateHoursChange, 'rate'),
      row('production', i18n.t('macro.productionAndNonsupervisoryHourlyPay'), pay.productionHourly, 'dollars'),
    ]
    case 'households': return [
      row('unemployment', i18n.t('macro.unemploymentU3'), hh.unemployment, 'percent'),
      row('unemploymentChange', i18n.t('macro.u3Change'), hh.unemployment - hh.previousUnemployment, 'points'),
      row('underutilization', i18n.t('macro.underutilizationU6'), hh.underutilization, 'percent'),
      row('participation', i18n.t('macro.participation'), hh.participation, 'percent'),
      row('participationChange', i18n.t('macro.participationChange'), hh.participation - hh.previousParticipation, 'points'),
      row('employmentPopulation', i18n.t('macro.employmentPopulation'), hh.employmentPopulation, 'percent'),
      row('employed', i18n.t('macro.changeInPeopleEmployed'), hh.employedChange, 'jobs'),
      row('partTime', i18n.t('macro.involuntaryPartTimeChange'), hh.partTimeChange, 'jobs'),
    ]
    default: return jobs(i18n, r, industries)
  }
}

export function breadthText(r: CpiReport, i18n = englishMessages) {
  const { up, down, flat, total } = priceBreadth(r)
  return i18n.t('macro.upDownFlat', {
    up: i18n.number(up),
    down: i18n.number(down),
    flat: i18n.number(flat),
    state: (total === 8 ? '' : i18n.t('macro.of8Reported', { total: i18n.number(total) })),
  })
}

export function reportFacts(r: BlsReport, i18n = englishMessages): ReportRow[] {
  if (r.kind === 'ppi') return producerFacts(r, i18n)
  if (r.kind === 'nfp') return [
    row('private', i18n.t('macro.privateJobs'), r.private, 'jobs'),
    row('revisions', i18n.t('macro.twoMonthRevision'), netRevision(r), 'jobs'),
    row('pay', i18n.t('macro.hourlyPayChange'), r.pay.hourly - r.pay.previousHourly, 'payChange'),
    row('u3', i18n.t('macro.unemployment'), r.households.unemployment, 'percent'),
  ]
  return [
    row('core', i18n.t('macro.coreCpiMM'), r.components.core.monthly, 'rate'),
    row('annual', i18n.t('macro.allItemsYY'), r.annual, 'rate'),
    row('annualCore', i18n.t('macro.coreCpiYY'), r.coreAnnual, 'rate'),
    row('shelter', i18n.t('macro.shelterEffect'), r.components.shelter.effect, 'effect'),
  ]
}

function describeJobs(i18n: Messages, name: string, change: number) {
  if (change === 0) return i18n.t('macro.sawNoChangeInJobs', { name })
  return i18n.t('macro.jobs', {
    name,
    direction: change > 0 ? 'added' : 'lost',
    change: Math.abs(change),
  })
}

export function reportSummary(r: BlsReport, i18n = englishMessages) {
  if (r.kind === 'ppi') return r.drivers
  if (r.kind === 'nfp') {
    const gov = r.industries.government
    if (r.private * gov < 0) {
      const local = r.industries.localEducation
      const detail = local / gov >= 0.5 ? ' ' + describeJobs(i18n, i18n.t('macro.localGovernmentEducation'), local) + '.' : ''
      return i18n.t('macro.while', {
        describeJobs: describeJobs(i18n, i18n.t('macro.privateEmployers'), r.private),
        describeJobs2: describeJobs(i18n, i18n.t('macro.government'), gov),
        detail,
      })
    }
    const [a, b] = (Object.keys(industries) as (keyof typeof industries)[]).sort(
      (a, b) => Math.abs(r.industries[b]) - Math.abs(r.industries[a]),
    )
    return (
      describeJobs(i18n, i18n.t(`macro.industry.${a}`), r.industries[a]) +
      '. ' +
      describeJobs(i18n, i18n.t(`macro.industry.${b}`), r.industries[b]) +
      '.'
    )
  }
  const sorted = (Object.keys(broadPrices) as (keyof typeof broadPrices)[]).sort(
    (a, b) => r.components[b].effect - r.components[a].effect,
  )
  const largest = sorted[0]
  const smallest = sorted[2]
  const describe = (name: string, value: number) =>
    i18n.t('macro.cpiContribution', {
      name,
      direction: value > 0 ? 'added' : 'subtracted',
      points: i18n.points(Math.abs(value) / 1000, 3, false),
    })
  const broad = (id: keyof typeof broadPrices) =>
    describe(id === 'core' ? i18n.t('macro.corePrices') : i18n.t(`macro.price.${id}`), r.components[id].effect)
  const lead = Math.abs(r.components[largest].effect) >= Math.abs(r.components[smallest].effect) ? largest : smallest
  const effect = r.components[lead].effect
  if (effect === 0) return i18n.t('macro.allThreeEffectsWereZeroAt')
  const child = { energy: 'gasoline', core: 'shelter', food: 'atHome' } as const
  const example = r.components[child[lead]].effect
  const label = {
    energy: i18n.t('macro.withinEnergyGasoline'),
    core: i18n.t('macro.withinCoreShelter'),
    food: i18n.t('macro.withinFoodGroceries'),
  }
  const gas = r.components.gasoline.monthly
  const detail =
    lead === 'energy' && example === effect && typeof gas === 'number' && gas !== 0
      ? i18n.t('macro.gasolinePricesAccountingForTheFull', {
          state: gas > 0 ? i18n.t('macro.rose') : i18n.t('macro.fell'),
          pct: i18n.pct(Math.abs(gas) / 10, 1),
        })
      : example / effect >= 0.5
        ? ' ' + describe(label[lead], example) + '.'
        : ''
  if (r.components[largest].effect > 0 && r.components[smallest].effect < 0) {
    return i18n.t('macro.broadWhileStateDetail', {
      broad: broad(largest),
      state: i18n.locale === 'en' ? broad(smallest).toLowerCase() : broad(smallest),
      detail,
    })
  }
  return i18n.t('macro.theLargestOfTheThreeEffects', { broad: broad(lead), detail })
}

// Use disjoint rows for both examples. A nested category could otherwise
// displace its own parent, or double-count an effect in the same comparison.
export function comparisonSummary(first: BlsReport, second: BlsReport, i18n = englishMessages) {
  const describe = (r: BlsReport) => {
    const rows = r.kind === 'ppi' ? mainRows(r, i18n) : r.kind === 'nfp' ? jobs(i18n, r, industries) : prices(i18n, r, spendingGroups, 'effect')
    const [top] = rows.sort((a, b) => Math.abs(Number(b.value)) - Math.abs(Number(a.value)))
    return { period: i18n.period(r.referencePeriod, 'short'), label: top.label, value: reportNumber(top.value, top.unit, undefined, i18n) }
  }
  const title = first.kind === 'ppi' ? i18n.t('macro.largestMonthlySectorChanges') :
    first.kind === 'nfp' ? i18n.t('macro.largestIndustryChanges') : i18n.t('macro.largestEffectsBySpendingGroup')
  return { title, rows: [describe(first), describe(second)] }
}
