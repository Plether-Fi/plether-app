import {
  estimates, gdpCategories, monthlyMeasures, pceCategories, previousQuarter, quarterlyMeasures,
  type BeaReport, type GdpPrint, type JointRelease, type PceMonth,
} from './bea.ts'
import { priorMonth } from './report.ts'
import { instant, record, whole } from './reportChecks.ts'
import type { MacroEventRecord } from './types.ts'

export const quarterPattern = /^\d{4}-Q[1-4]$/
const monthPattern = /^\d{4}-(0[1-9]|1[0-2])$/
const rate = (n: number) => whole(n, -1000, 10000)
const points = (n: number) => whole(n, -100000, 100000)

function keys<T extends object>(labels: T) {
  return Object.keys(labels) as (keyof T)[]
}

function same<T extends object>(labels: { [K in keyof T]?: string }, a: T, b: T) {
  return keys(labels).every(key => a[key] === b[key])
}

function dated(source: { publishedAt: string; sourceUrl: string; referencePeriod: string }, estimate?: string) {
  if (!instant(source.publishedAt) || typeof source.sourceUrl !== 'string' || typeof source.referencePeriod !== 'string') return false
  const prefix = 'https://www.bea.gov/news/' + source.publishedAt.slice(0, 4) + '/'
  if (!source.sourceUrl.startsWith(prefix)) return false
  const path = source.sourceUrl.slice(prefix.length)
  if (estimate) {
    const n = Number(source.referencePeriod.slice(-1))
    const ordinal = ['', '1st', '2nd', '3rd', '4th'][n]
    const year = source.referencePeriod.slice(0, 4)
    // Long third-estimate slugs end at the ordinal, before the quarter and year.
    return quarterPattern.test(source.referencePeriod) && path.startsWith('gdp-' + estimate + '-estimate-') &&
      /^[a-z0-9-]+$/.test(path) && (path.endsWith('-' + ordinal + '-quarter-' + year) ||
        (n === 4 && path.endsWith('-4th-quarter-and-year-' + year)) ||
        (estimate === 'third' && path.endsWith('-' + ordinal))) &&
      source.referencePeriod.slice(0, 4) + '-' + String(n * 3).padStart(2, '0') < source.publishedAt.slice(0, 7)
  }
  if (!monthPattern.test(source.referencePeriod) || source.referencePeriod >= source.publishedAt.slice(0, 7)) return false
  const month = new Date(source.referencePeriod + '-01').toLocaleString('en-US', { month: 'long', timeZone: 'UTC' }).toLowerCase()
  return path === 'personal-income-and-outlays-' + month + '-' + source.referencePeriod.slice(0, 4) ||
    (source.referencePeriod === '2025-11' && path === 'personal-income-and-outlays-october-and-november-2025')
}

function validMonth(m: PceMonth) {
  return record(m) && keys(monthlyMeasures).every(k => rate(m[k]))
}

function validPrint(print: GdpPrint) {
  if (!record(print) || !estimates.includes(print.estimate) || !keys(quarterlyMeasures).every(k => rate(print[k]))) return false
  const c = print.contributions
  if (!record(c) || !keys(gdpCategories).every(k => points(c[k]))) return false
  // The headline is rounded to a tenth, individual contributions to hundredths.
  return Math.abs(print.headline * 10 - c.consumption - c.investment - c.trade - c.government) <= 7 &&
    Math.abs(c.consumption - c.goods - c.services) <= 1 && Math.abs(c.goods - c.durables - c.nondurables) <= 1 &&
    Math.abs(c.investment - c.fixed - c.inventories) <= 1 && Math.abs(c.fixed - c.business - c.residential) <= 1 &&
    Math.abs(c.business - c.structures - c.equipment - c.intellectual) <= 2 &&
    Math.abs(c.trade - c.exports - c.imports) <= 1 && Math.abs(c.government - c.federal - c.state) <= 1 &&
    Math.abs(c.federal - c.defense - c.nondefense) <= 1
}

export function beaIssue(r: BeaReport) {
  if (r.kind === 'pce') {
    const c = r.components
    if (!dated(r) || !validMonth(r) || !rate(r.annual) || !rate(r.coreAnnual) || !record(c) ||
        !keys(pceCategories).every(id => record(c[id]) && rate(c[id].price) && points(c[id].effect) && rate(c[id].real)) ||
        Math.abs(r.headline * 10 - c.goods.effect - c.services.effect) > 6 ||
        Math.abs(c.goods.effect - c.durables.effect - c.nondurables.effect) > 1) {
      return 'Invalid PCE rates, dated source or contributions.'
    }
    const previous = r.previousRelease
    if (!record(previous) || !dated(previous) || previous.referencePeriod !== priorMonth(r.referencePeriod) ||
        Date.parse(previous.publishedAt) >= Date.parse(r.publishedAt) || !Array.isArray(r.revisions) ||
        r.revisions.length !== 3 || !r.revisions.every((rev, i) => record(rev) &&
          rev.period === priorMonth(r.referencePeriod, i + 1) && validMonth(rev.before) && validMonth(rev.after))) {
      return 'Expected the prior PCE edition and three revision months.'
    }
  } else {
    const prev = r.previousEstimate
    if (!validPrint(r) || !dated(r, r.estimate) || !rate(r.priorQuarter)) return 'Invalid GDP estimate, contributions or dated source.'
    if (r.estimate === 'advance' ? prev !== null : !prev || !validPrint(prev) || !dated(prev, prev.estimate) ||
        prev.referencePeriod !== r.referencePeriod || Date.parse(prev.publishedAt) >= Date.parse(r.publishedAt) ||
        estimates.indexOf(prev.estimate) !== estimates.indexOf(r.estimate) - 1) {
      return 'GDP revisions need the preceding estimate of the same quarter.'
    }
  }
  return null
}

type Timing = Pick<MacroEventRecord, 'catalyst' | 'effectiveAt'>
export function validCompanion(other: JointRelease, event: Timing) {
  return record(other) && instant(other.effectiveAt) && other.effectiveAt === event.effectiveAt &&
    other.slug === other.catalyst + '-' + other.effectiveAt.slice(0, 10) && typeof other.referencePeriod === 'string' &&
    (other.actual === null || rate(other.actual)) &&
    (event.catalyst === 'pce' && other.catalyst === 'gdp' && estimates.includes(other.estimate) &&
      quarterPattern.test(other.referencePeriod) ||
     event.catalyst === 'gdp' && other.catalyst === 'pce' && monthPattern.test(other.referencePeriod))
}

export function matchesBeaEvent(report: BeaReport, event: MacroEventRecord) {
  const { previousAsKnown: prior, firstActual } = event.values
  if (firstActual?.sourceUrl !== report.sourceUrl || firstActual.publishedAt !== report.publishedAt) return false
  if (report.kind === 'gdp' && event.gdpEstimate !== report.estimate) return false
  const prev = report.kind === 'pce' ? report.previousRelease : report.previousEstimate
  if (!prev) return true
  return prior?.sourceUrl === prev.sourceUrl && prior.publishedAt === prev.publishedAt &&
    prior.scaledInt === (report.kind === 'pce' ? report.revisions[0].before.headline : report.previousEstimate?.headline)
}

// Validate the preceding vintage rather than comparing against today's revised history.
export function beaHistoryIssue(r: BeaReport, prior: BeaReport) {
  if (r.kind === 'pce' && prior.kind === 'pce') {
    if (r.previousRelease.referencePeriod > prior.referencePeriod) return null
    if (r.previousRelease.sourceUrl !== prior.sourceUrl || r.previousRelease.publishedAt !== prior.publishedAt ||
        r.revisions.some((rev, i) => !same<PceMonth>(monthlyMeasures, rev.before, i ? prior.revisions[i - 1].after : prior))) {
      return 'PCE revisions differ from the previous published edition.'
    }
  }
  if (r.kind === 'gdp' && prior.kind === 'gdp') {
    const prev = r.previousEstimate
    if (!prev) return prior.referencePeriod > previousQuarter(r.referencePeriod) ? 'Duplicate or out-of-order GDP quarter.' : null
    if (prev.referencePeriod !== prior.referencePeriod || prev.estimate !== prior.estimate ||
        prev.sourceUrl !== prior.sourceUrl || prev.publishedAt !== prior.publishedAt ||
        !same<GdpPrint>(quarterlyMeasures, prev, prior) ||
        !same(gdpCategories, prev.contributions, prior.contributions)) return 'Prior GDP estimate differs from its archived edition.'
  }
  return null
}
