import {
  ecbTopics, nearbyRelease, projectionMeasures, scenarioMeasures, scenarioNames, type EcbHorizon, type EcbMetric,
  type EcbPrior, type EcbProjections, type EcbRates, type EcbReport, type EcbStatement, type Scenario,
} from './ecb.ts'
import { date, instant, record, text, whole } from './reportChecks.ts'
import type { MacroEventRecord } from './types.ts'

const topics = Object.keys(ecbTopics) as (keyof EcbStatement)[]
const measures = Object.keys(projectionMeasures) as EcbMetric[]
const validTopics = (values: EcbStatement) => record(values) && topics.every(id => text(values[id]))
const month = (s: string) => typeof s === 'string' && /^\d{4}-(0[1-9]|1[0-2])$/.test(s)
const ecTime = new Intl.DateTimeFormat('en-GB', { timeZone: 'Europe/Berlin', timeStyle: 'medium' })
const announcement = (s: string) => instant(s) && ecTime.format(new Date(s)) === '14:15:00'

// Verify both the publication family and the date embedded in the ECB permalink.
// The random suffix changes with each release. Never accept a generic index URL.
function source(url: string, day: string, type: 'decision' | 'statement' | 'account' | 'projections') {
  const year = day.slice(0, 4)
  const short = day.slice(2, 10).replaceAll('-', '')
  const period = year + day.slice(5, 7)
  const staff = ['06', '12'].includes(day.slice(5, 7)) ? 'eurosystemstaff' : 'ecbstaff'
  const path = {
    decision: 'pr/date/' + year + '/html/ecb.mp' + short,
    statement: 'press_conference/monetary-policy-statement/' + year + '/html/ecb.is' + short,
    account: 'accounts/' + year + '/html/ecb.mg' + short,
    projections: 'projections/html/ecb.projections' + period + '_' + staff,
  }[type]
  const prefix = 'https://www.ecb.europa.eu/press/' + path + '~'
  return typeof url === 'string' && url.startsWith(prefix) && /^[a-f0-9]{10}\.en\.html$/.test(url.slice(prefix.length))
}

function validHorizon(h?: EcbHorizon) {
  if (!h || !record(h) || !measures.every(id => {
    const value = h[id]
    if (value === null) return id === 'goods' || id === 'services' || id === 'profits'
    if (id === 'usd' || id === 'gas' || id === 'oil') return whole(value, 1, 100000)
    return whole(value, id === 'unemployment' ? 0 : -1000, 1000)
  })) return false
  if (h.scenarios === undefined) return true
  const keys = Object.keys(record(h.scenarios) ? h.scenarios : {})
  return keys.length > 0 && keys.every(id => {
    const path = h.scenarios?.[id as Scenario]
    return Object.hasOwn(scenarioNames, id) && path && record(path) &&
      scenarioMeasures.every(measure => whole(path[measure], -1000, 1000))
  })
}

export function validEcbProjections(p: EcbProjections) {
  if (!record(p) || !date(p.releasedOn) || !date(p.assumptionsAsOf) || p.assumptionsAsOf > p.releasedOn ||
      !source(p.sourceUrl, p.releasedOn, 'projections') || !record(p.horizons)) return false
  const start = Number(p.releasedOn.slice(0, 4))
  const round = p.releasedOn.slice(5, 7)
  const years = Object.keys(p.horizons)
  return ['03', '06', '09', '12'].includes(round) && years.length === (round === '12' ? 4 : 3) &&
    years.every((y, i) => y === String(start + i) && validHorizon(p.horizons[y])) &&
    (years.some(y => p.horizons[y]?.scenarios) ? text(p.scenarioNote) : p.scenarioNote === undefined)
}

export function validEcbPrior(prior: EcbPrior, before: string, asOf: string) {
  if (!record(prior) || !instant(before) || !instant(asOf)) return false
  const { statement, projections, projectionSlug } = prior
  if (statement !== undefined && (!record(statement) || !announcement(statement.publishedAt) ||
      Date.parse(statement.publishedAt) >= Date.parse(before) || Date.parse(statement.publishedAt) > Date.parse(asOf) ||
      !source(statement.sourceUrl, statement.publishedAt, 'decision') || !validTopics(statement.topics))) return false
  if (projections !== undefined && (!validEcbProjections(projections) || projections.releasedOn >= before.slice(0, 10) ||
      projections.releasedOn > asOf.slice(0, 10) ||
      (statement && projections.releasedOn > statement.publishedAt.slice(0, 10)))) return false
  return projectionSlug === undefined || (!!projections && projectionSlug === 'ecb-' + projections.releasedOn)
}

function rates(r: EcbRates) {
  return record(r) && date(r.effectiveOn) && whole(r.headline, -1000) && whole(r.refinancing, -1000) &&
    whole(r.lending, -1000) && r.headline <= r.refinancing && r.refinancing <= r.lending
}

export function matchesEcbEvent(r: EcbReport, event: MacroEventRecord) {
  const known = event.values.previousAsKnown
  const change = r.headline - r.previous.headline
  const action = change === 0 ? 'hold' : change > 0 ? 'hike' : 'cut'
  const other = nearbyRelease(r)
  if (other && other.offset >= 0 && !event.markers?.some(m =>
    m.kind === 'overlap' && m.atIso === other.publishedAt && m.offsetMinutes === other.offset)) return false
  return r.previous.headline === known?.scaledInt && (!known.publishedAt || known.publishedAt === r.previous.publishedAt) &&
    (!event.policyAction || action === event.policyAction) &&
    (event.projectionsScheduled === undefined || event.projectionsScheduled === !!r.projections) &&
    (!r.briefing || !!event.markers?.some(m => m.kind === 'press_conference' && m.atIso === r.briefing?.startsAt))
}

const usTime = new Intl.DateTimeFormat('en-GB', { timeZone: 'America/New_York', timeStyle: 'medium' })

function validNearby(r: EcbReport) {
  const other = r.nearby
  if (other === undefined) return true
  if (!record(other) || !['ppi', 'gdp_income'].includes(other.kind) || !instant(other.publishedAt) ||
      !other.publishedAt.startsWith(r.publishedAt.slice(0, 10)) ||
      Date.parse(other.publishedAt) > Date.parse(r.verifiedAt) || usTime.format(new Date(other.publishedAt)) !== '08:30:00') return false
  const [year, month, day] = other.publishedAt.slice(0, 10).split('-')
  if (other.kind === 'ppi') {
    return other.sourceUrl === 'https://www.bls.gov/news.release/archives/ppi_' + month + day + year + '.htm'
  }
  const quarter = new Map([['04', '1st'], ['07', '2nd'], ['10', '3rd']]).get(month)
  const income = new Date(Date.UTC(Number(year), Number(month) - 2, 1))
    .toLocaleString('en-US', { month: 'long', timeZone: 'UTC' }).toLowerCase()
  const bea = 'https://www.bea.gov/news/' + year + '/'
  return !!quarter &&
    other.sourceUrl === bea + 'gdp-advance-estimate-' + quarter + '-quarter-' + year &&
    other.incomeUrl === bea + 'personal-income-and-outlays-' + income + '-' + year
}

export function ecbIssue(r: EcbReport) {
  const { previous, publishedAt, projections, briefing, account } = r
  if (!announcement(publishedAt) || !instant(r.capturedAt) || !instant(r.verifiedAt) || r.referencePeriod !== publishedAt.slice(0, 7) ||
      !source(r.sourceUrl, publishedAt, 'decision') || !rates(r) || !text(r.takeaway) || !validTopics(r.topics) ||
      !rates(previous) || !announcement(previous.publishedAt) || !source(previous.sourceUrl, previous.publishedAt, 'decision') ||
      Date.parse(previous.publishedAt) >= Date.parse(publishedAt) || previous.effectiveOn > publishedAt.slice(0, 10)) {
    return 'Invalid ECB policy rates, prior decision or statement.'
  }
  const changed = previous.headline !== r.headline || previous.refinancing !== r.refinancing || previous.lending !== r.lending
  if (changed ? r.effectiveOn < publishedAt.slice(0, 10) : r.effectiveOn !== previous.effectiveOn) {
    return 'ECB holds retain the existing effective date. New rates cannot take effect before announcement.'
  }
  if (projections !== undefined && (!validEcbProjections(projections) || projections.releasedOn !== publishedAt.slice(0, 10))) {
    return 'Invalid or mismatched ECB staff projections.'
  }
  if (briefing !== undefined && (!record(briefing) || !source(briefing.sourceUrl, publishedAt, 'statement') ||
      !instant(briefing.startsAt) || Date.parse(briefing.startsAt) - Date.parse(publishedAt) !== 30 * 60_000 ||
      Date.parse(briefing.startsAt) > Date.parse(r.verifiedAt) || !text(briefing.note) ||
      (briefing.support !== undefined && !['unanimous', 'broad', 'majority'].includes(briefing.support)) ||
      !month(briefing.ratesMonth) || !month(briefing.growthMonth) ||
      briefing.ratesMonth >= r.referencePeriod || briefing.growthMonth >= r.referencePeriod ||
      ![briefing.firmRate, briefing.mortgageRate, briefing.firmGrowth, briefing.mortgageGrowth].every(v => whole(v, -1000, 1000)))) {
    return 'Invalid ECB press conference or lending observations.'
  }
  if (account !== undefined && (!record(account) || !date(account.releasedOn) || !text(account.note) ||
      !source(account.sourceUrl, account.releasedOn, 'account') || account.releasedOn <= publishedAt.slice(0, 10) ||
      account.releasedOn > r.verifiedAt.slice(0, 10))) return 'Invalid or not yet available ECB meeting account.'
  if (!validNearby(r)) return 'Invalid nearby US release time or source.'
  return null
}
