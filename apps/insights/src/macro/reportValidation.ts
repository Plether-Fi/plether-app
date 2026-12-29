import { beaIssue, quarterPattern } from './beaValidation.ts'
import { bojIssue } from './bojValidation.ts'
import { ecbIssue } from './ecbValidation.ts'
import { fomcIssue } from './fomcValidation.ts'
import {
  finalDemand, finalDetails, finalExclusions, intermediateDemand, inputDetails, producerProducts, revisionSeries,
  type FinalDemandId, type InputId, type ProductId, type RevisionId,
} from './ppi.ts'
import {
  broadPrices, industries, industryDetails, industryRounding, priceDetails, priorMonth, spendingGroups,
  type CpiAtRelease, type CpiIndexes, type CpiReport, type IndustryId, type JobsDay, type PayrollReport,
  type PayrollRevision, type PpiReport, type PriceId, type ReleaseReport,
} from './report.ts'

const industryIds = [...Object.keys(industries), ...Object.values(industryDetails).flatMap(rows => Object.keys(rows))] as IndustryId[]
const priceIds = [...new Set([...Object.keys(broadPrices), ...Object.keys(spendingGroups),
  ...Object.values(priceDetails).flatMap(rows => Object.keys(rows))])] as PriceId[]

function datedSource(url: string, series: string, iso: string) {
  const date = iso.slice(5, 7) + iso.slice(8, 10) + iso.slice(0, 4)
  const base = 'https://www.bls.gov/news.release/archives/' + series + '_' + date
  return url === base + '.htm' || url === base + '.pdf'
}

function integer(n: unknown, min = -1_000_000_000, max = 1_000_000_000) {
  return typeof n === 'number' && Number.isSafeInteger(n) && n >= min && n <= max
}

function object(value: unknown) {
  return value !== null && typeof value === 'object' && !Array.isArray(value)
}

function isUtc(t: unknown): t is string {
  return typeof t === 'string' && /^\d{4}-\d\d-\d\dT\d\d:\d\d:\d\d(?:\.\d{3})?Z$/.test(t) && Number.isFinite(Date.parse(t))
}

export function validCpiIndexes(indexes: CpiIndexes, asOf: string) {
  return object(indexes) && isUtc(indexes.asOf) && isUtc(indexes.verifiedAt) &&
    Date.parse(indexes.asOf) <= Date.parse(indexes.verifiedAt) && Date.parse(indexes.verifiedAt) <= Date.parse(asOf) &&
    object(indexes.levels) && Object.keys(indexes.levels).length > 0 &&
    Object.entries(indexes.levels).every(([period, levels]) =>
      /^\d{4}-(0[1-9]|1[0-2])$/.test(period) && period < indexes.asOf.slice(0, 7) && object(levels) &&
      integer(levels?.all, 1) && integer(levels?.core, 1))
}

export function validJobsDay(j: JobsDay, report?: ReleaseReport) {
  return report?.kind === 'cpi' && object(j) && /^nfp-\d{4}-\d\d-\d\d$/.test(j.slug) &&
    j.referencePeriod === report.referencePeriod && isUtc(j.publishedAt) &&
    Date.parse(j.publishedAt) <= Date.parse(report.publishedAt) &&
    integer(j.hourlyChange) && (j.monthly === 'not_stated' || integer(j.monthly))
}

export function validCpiAtRelease(cpi: CpiAtRelease, report?: ReleaseReport) {
  return report?.kind === 'ppi' && object(cpi) && /^cpi-\d{4}-\d\d-\d\d$/.test(cpi.slug) &&
    isUtc(cpi.publishedAt) && Date.parse(cpi.publishedAt) <= Date.parse(report.publishedAt) &&
    /^\d{4}-(0[1-9]|1[0-2])$/.test(cpi.referencePeriod) && cpi.referencePeriod < cpi.publishedAt.slice(0, 7) &&
    integer(cpi.monthly, -1000)
}

function payrollIssue(r: PayrollReport) {
  const { industries: rows, pay, households: hh } = r
  const revisions: PayrollRevision[] = r.revisions
  if (!object(rows) || Object.keys(rows).length !== industryIds.length || !industryIds.every(id => integer(rows[id]) && rows[id] % 100 === 0) ||
      ![r.private, r.goods, r.services, r.threeMonthAverage].every(n => integer(n) && n % 1000 === 0)) {
    return 'Incomplete or invalid payroll industry counts.'
  }
  if (r.private !== r.goods + r.services || r.private + rows.government !== r.headline * 1000 ||
      rows.mining + rows.construction + rows.manufacturing !== r.goods ||
      rows.federal + rows.state + rows.local !== rows.government ||
      rows.durable + rows.nondurable !== rows.manufacturing ||
      Math.abs(rows.stateEducation + rows.stateOther - rows.state) > 1000 ||
      Math.abs(rows.localEducation + rows.localOther - rows.local) > 1000 ||
      Math.abs(rows.education + rows.healthSocial - rows.educationHealth) > 1000 ||
      rows.health + rows.social !== rows.healthSocial ||
      rows.ambulatory + rows.hospitals + rows.nursing !== rows.health) {
    return 'Payroll subtotals do not reconcile.'
  }
  // Summary B publishes six services in whole thousands and four in hundreds.
  if (Math.abs(industryRounding(r)) > 3700) return 'Industry total exceeds published rounding tolerance.'
  if (!Array.isArray(revisions) || revisions.length !== 2 ||
      revisions.some((entry, i) => !object(entry) || entry.period !== priorMonth(r.referencePeriod, 2 - i) ||
        !integer(entry.before) || !integer(entry.after) || entry.before % 1000 !== 0 || entry.after % 1000 !== 0) ||
      Math.abs(r.threeMonthAverage * 3 - revisions[0].after - revisions[1].after - r.headline * 1000) > 1500) {
    return 'Invalid revision months, job counts or three-month average.'
  }
  if (!object(hh) || ![hh.unemployment, hh.previousUnemployment, hh.underutilization, hh.participation, hh.previousParticipation,
    hh.employmentPopulation, r.privateDiffusion, r.manufacturingDiffusion].every(n => integer(n, 0, 1000)) ||
    ![hh.employedChange, hh.partTimeChange].every(n => integer(n) && n % 1000 === 0)) {
    return 'Invalid household survey or diffusion index.'
  }
  if (!object(pay) || ![pay.hourly, pay.previousHourly, pay.weekly, pay.productionHourly, pay.aggregateHoursIndex].every(n => integer(n, 1)) ||
      ![pay.hours, pay.previousHours].every(n => integer(n, 1, 1680)) || !integer(pay.aggregateHoursChange) ||
      (pay.monthly !== 'not_stated' && !integer(pay.monthly)) || !integer(pay.annual)) return 'Invalid payroll earnings or hours.'
  return null
}

function priceIssue(r: CpiReport) {
  const { components: rows, realEarnings: real } = r
  if (!object(rows) || Object.keys(rows).length !== priceIds.length || !priceIds.every(id => {
    const row = rows[id]
    return object(row) && integer(row.weight, 0, 100000) && integer(row.effect) &&
      (row.monthly === 'unavailable' || integer(row.monthly, -1000))
  })) return 'Incomplete or invalid CPI categories, weights, changes or effects.'
  // Independent rounding of the monthly headline (0.1%) and each published effect (0.001 pp).
  for (const partition of [broadPrices, spendingGroups]) {
    const ids = Object.keys(partition) as PriceId[]
    const weight = ids.reduce((sum, id) => sum + rows[id].weight, 0)
    const effect = ids.reduce((sum, id) => sum + rows[id].effect, 0)
    if (Math.abs(weight - 100000) > ids.length / 2 || Math.abs(effect - r.headline * 100) > 50 + ids.length / 2) {
      return 'CPI weights or effects do not reconcile with all items.'
    }
  }
  const annual = (v: unknown) => v === 'missing_base' || integer(v, -1000)
  if (!annual(r.annual) || !annual(r.coreAnnual)) return 'Invalid annual CPI rate or missing reason.'
  if (real !== undefined && (!object(real) || !datedSource(real.sourceUrl, 'realer', r.publishedAt) ||
      real.publishedAt !== r.publishedAt || !annual(real.annual) ||
      ![real.hourly, real.weekly, real.productionHourly].every(n => integer(n, -1000)))) {
    return 'Invalid or non-contemporaneous Real Earnings report.'
  }
  return null
}

const finalIds = [...Object.keys(finalDemand), ...Object.keys(finalExclusions),
  ...Object.values(finalDetails).flatMap(rows => Object.keys(rows))] as FinalDemandId[]
const inputIds = [...Object.keys(intermediateDemand), ...Object.values(inputDetails).flatMap(rows => Object.keys(rows))] as InputId[]
const productIds = Object.values(producerProducts).flatMap(rows => Object.keys(rows)) as ProductId[]
const revisionIds = Object.keys(revisionSeries) as RevisionId[]

function producerIssue(r: PpiReport) {
  const { finalDemand: rows, inputs, products, revisions, previousRelease: prior } = r
  const rate = (n: unknown) => integer(n, -1000)
  const rates = (v: { monthly: number; annual: number }) => object(v) && rate(v.monthly) && rate(v.annual)
  if (!rate(r.headline) || !rate(r.annual) || typeof r.drivers !== 'string' || !r.drivers.trim() ||
      r.weightsAsOf !== String(Number(r.referencePeriod.slice(0, 4)) - 1) + '-12' ||
      !object(rows) || Object.keys(rows).length !== finalIds.length ||
      !finalIds.every(id => rates(rows[id]) && integer(rows[id].weight, 0, 100000)) ||
      !object(inputs) || Object.keys(inputs).length !== inputIds.length || !inputIds.every(id => rates(inputs[id])) ||
      !object(products) || Object.keys(products).length !== productIds.length ||
      !productIds.every(id => rates(products[id]) && ['SA', 'NSA'].includes(products[id].adjustment))) {
    return 'Incomplete or invalid PPI rates, weights, products or adjustment flags.'
  }
  // Only relative importance is additive. Allow independent rounding of
  // each child and its parent at 0.001%. Never sum the published rates.
  const balanced = (weight: number, ids: FinalDemandId[]) =>
    Math.abs(weight - ids.reduce((sum, id) => sum + rows[id].weight, 0)) <= (ids.length + 1) / 2
  if (!balanced(100000, Object.keys(finalDemand) as FinalDemandId[]) ||
      !Object.entries(finalDetails).every(([parent, group]) => balanced(rows[parent as FinalDemandId].weight, Object.keys(group) as FinalDemandId[])) ||
      !balanced(100000, ['exFoodEnergy', 'foods', 'energy']) ||
      !balanced(100000, ['exFoodEnergyTrade', 'foods', 'energy', 'trade']) ||
      !balanced(100000, ['exTrade', 'trade']) || !balanced(rows.services.weight, ['servicesExTrade', 'trade'])) {
    return 'PPI relative importance does not reconcile with the published groups.'
  }
  const validRates = (values: Record<RevisionId, number>) => object(values) &&
    Object.keys(values).length === revisionIds.length && revisionIds.every(id => rate(values[id]))
  if (!object(prior) || !isUtc(prior.publishedAt) || Date.parse(prior.publishedAt) >= Date.parse(r.publishedAt) ||
      !datedSource(prior.sourceUrl, 'ppi', prior.publishedAt) || !/^\d{4}-(0[1-9]|1[0-2])$/.test(prior.referencePeriod) ||
      prior.referencePeriod >= r.referencePeriod || prior.referencePeriod >= prior.publishedAt.slice(0, 7) ||
      !Array.isArray(revisions) || revisions.length !== 12 || revisions.some((entry, i) =>
        !object(entry) || entry.period !== priorMonth(r.referencePeriod, i + 1) || !validRates(entry.after) ||
        (entry.period > prior.referencePeriod ? entry.before !== 'first_published' :
          entry.before === 'first_published' || !validRates(entry.before)))) {
    return 'Invalid previous PPI archive or Table A revision history.'
  }
  return null
}

interface ReportBinding {
  catalyst: string
  referencePeriod: string
  effectiveAt: string | null
  actual: number | null
  asOf: string
}

// Fail the build on a bad input. A client reading an incompatible optional
// block can drop it without losing a verified headline or the archived prices.
export function reportIssue(input: unknown, binding: ReportBinding): string | null {
  const header = input as { schemaVersion?: number; kind?: string } | null
  if (header?.schemaVersion !== 1 || !['nfp', 'cpi', 'ppi', 'pce', 'gdp', 'fomc', 'ecb', 'boj'].includes(header.kind ?? '')) {
    return 'Unsupported release report.'
  }
  const r = input as ReleaseReport
  if (r.kind !== binding.catalyst ||
      r.referencePeriod !== binding.referencePeriod || !(r.kind === 'gdp' ? quarterPattern : /^\d{4}-(0[1-9]|1[0-2])$/).test(r.referencePeriod) ||
      !integer(r.headline) || r.headline !== binding.actual || (r.note !== undefined && typeof r.note !== 'string')) {
    return 'Report schema, period or first actual does not match the release.'
  }
  const times = [r.publishedAt, r.capturedAt, r.verifiedAt, binding.asOf]
  if (!times.every((t, i) => isUtc(t) && (i === 0 || Date.parse(t) >= Date.parse(times[i - 1]))) ||
      r.publishedAt !== binding.effectiveAt) return 'Invalid report publication, capture or verification time.'
  if (r.kind === 'pce' || r.kind === 'gdp') return beaIssue(r)
  if (r.kind === 'fomc') return fomcIssue(r)
  if (r.kind === 'ecb') return ecbIssue(r)
  if (r.kind === 'boj') return bojIssue(r)
  if (!datedSource(r.sourceUrl, r.kind === 'nfp' ? 'empsit' : r.kind, r.publishedAt)) {
    return 'Report needs a dated BLS archive.'
  }
  if (r.kind === 'ppi') return producerIssue(r)
  return r.kind === 'nfp' ? payrollIssue(r) : priceIssue(r)
}
