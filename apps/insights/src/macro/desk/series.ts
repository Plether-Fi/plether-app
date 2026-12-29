import { indexCurrencies } from '../../hedge/reference'
import { buildCohortComparisonFromRows, formatScaledValue, subtractUtcMonthsMs } from '../math'
import { estimateNames, estimates } from '../bea'
import { isBlsReport } from '../report'
import { matchesSummary, pairKey } from '../summary'
import type { MacroCatalyst, MacroCohortHorizonKey, MacroSeriesReleaseRow, MacroSeriesSnapshot } from '../types'
import { overlaps, releasePaths, type ReleasePath } from './analysis'
import { dateLabel, minute, percent } from './format'

export type Horizon = 1 | 15 | 60 | 90 | 'Tokyo' | 'Conference'
export interface Observation {
  row: MacroSeriesReleaseRow
  date: string
  actual: number | null
  forecast: number | null
  path?: ReleasePath
  related?: Observation
}

export function reaction(item: Observation, end: Horizon): number | null {
  const { row, path } = item
  if (end === 'Tokyo') return row.context?.session?.returnPct ?? null
  if (end === 'Conference') return row.context?.conference?.return60mPct ?? null
  if ((end === 60 && row.return60mHasGap) || (end === 90 && row.return90mHasGap)) return null
  return path?.returns[end] ?? null
}

export function horizonLabel(end: Horizon) {
  return typeof end === 'number' ? minute(end) : end === 'Tokyo' ? 'Tokyo' : 'Presser +60m'
}

export function breakdown(item: Observation, end: Horizon) {
  const { context } = item.row
  const archived = reaction(item, end)
  const data = end === 'Conference' ? context?.conference?.currencies
    : end === 'Tokyo' ? context?.session?.currencies ?? (!item.row.effectiveAt ? context?.currencies : undefined)
      : context?.currencies
  const offset = end === 'Tokyo' ? context?.session?.minutesBetween : end === 'Conference' ? 60 : end
  if (archived == null || !data || !offset || !Number.isSafeInteger(data.start) || data.start <= 0) return null
  const changes = data.changes[offset]
  if (!changes || !indexCurrencies.every(code => Number.isSafeInteger(changes[code]))) return null
  const legs = indexCurrencies.map(code => ({ code, bp: 10_000 * changes[code] / data.start }))
    .sort((a, b) => Math.abs(b.bp) - Math.abs(a.bp))
  const total = legs.reduce((sum, leg) => sum + leg.bp, 0) / 100
  const higher = legs.filter(leg => leg.bp > 0).length
  const lower = legs.filter(leg => leg.bp < 0).length
  return { legs, higher, lower, total, differs: Math.abs(archived - total) > 1e-9 }
}

// Publications from before the numeric series fields were added contain only
// formatted values. Accept a legacy number only if the publisher round-trips it.
function legacyValue(text: string | null, catalyst: MacroCatalyst) {
  if (!text?.endsWith(catalyst.unitShort)) return null
  const raw = text.slice(0, -catalyst.unitShort.length).replace('−', '-').replaceAll(',', '')
  const value = Math.round(Number(raw) * 10 ** catalyst.decimalScale)
  return formatScaledValue(value, catalyst) === text ? value : null
}

function observations(snapshot: MacroSeriesSnapshot) {
  const paths = new Map(releasePaths(snapshot).map(path => [path.row.slug, path]))
  return snapshot.releases.filter(row => row.schedulingStatus === 'released').map((row): Observation => ({
    row,
    date: row.effectiveAt ?? row.context?.session?.firstClose ?? row.originalScheduledAt,
    actual: row.context ? row.context.actual : legacyValue(row.firstActualText, snapshot.catalyst),
    forecast: row.surprise.direction === 'unclassified' ? null :
      row.context ? row.context.forecast : legacyValue(row.consensusText, snapshot.catalyst),
    path: paths.get(row.slug),
  })).filter(item => Number.isFinite(Date.parse(item.date)) && Date.parse(item.date) <= Date.parse(snapshot.asOf))
    .sort((a, b) => Date.parse(a.date) - Date.parse(b.date))
}

const policies = ['hike', 'hold', 'cut'] as const
const fedFilters = { split: 'Split votes', unanimous: 'Unanimous votes', sep: 'With projections' }
const ecbFilters = { projections: 'With projections', interim: 'Without projections' }
const bojFilters = { ...ecbFilters, split: 'Split votes', higher: 'Dissent for higher rate', lower: 'Dissent for lower rate' }
const timed: Horizon[] = [1, 15, 60]
const sessions: Horizon[] = ['Tokyo', 'Conference']
export function seriesStudy(snapshot: MacroSeriesSnapshot, params: URLSearchParams, related?: MacroSeriesSnapshot) {
  const { catalyst } = snapshot
  const hasTimed = snapshot.releases.some(r => r.effectiveAt && r.timingPrecision === 'confirmed_minute' && r.eligibleForPrice)
  const horizons: Horizon[] = catalyst.key === 'boj' ? hasTimed ? [...timed, ...sessions] : sessions :
    catalyst.windowPostMinutes === 90 ? [...timed, 90] : timed
  const end = horizons.find(value => String(value).toLowerCase() === params.get('end')) ??
    (horizons.includes(15) ? 15 : 'Tokyo')
  const months = ([12, 24, 36] as const).filter(n => snapshot.cohortsByHorizon?.[(String(n) + 'm') as MacroCohortHorizonKey].available)
  const period = months.find(n => String(n) === params.get('months')) ?? snapshot.defaultHorizonMonths ?? months.at(0) ?? 12
  const cutoff = subtractUtcMonthsMs(Date.parse(snapshot.asOf), period)
  const archive = observations(snapshot).filter(item => !months.length || Date.parse(item.date) >= cutoff)
  const count = archive.filter(item => overlaps(item.row).length).length
  const exclude = count > 0 && params.get('overlaps') === 'exclude'
  const decisions = catalyst.category === 'central_bank'
    ? policies.filter(p => archive.some(item => item.row.policyAction === p)) : []
  const policy = decisions.find(p => params.get('policy') === p)
  const filters = catalyst.key === 'fomc' ? fedFilters : catalyst.key === 'ecb' ? ecbFilters :
    catalyst.key === 'boj' ? bojFilters : undefined
  const meetingOptions = filters && archive.some(({ row }) => row.context?.report?.kind === catalyst.key)
    ? Object.entries(filters) : []
  const meeting = meetingOptions.find(([key]) => params.get('meeting') === key)?.[0]
  const estimate = catalyst.key === 'gdp' ? estimates.find(stage => stage === params.get('estimate')) : undefined
  const candidates = archive.filter(({ row }) => {
    if (estimate && row.gdpEstimate !== estimate) return false
    if ((policy && row.policyAction !== policy) || (exclude && overlaps(row).length)) return false
    if (!meeting) return true
    const r = row.context?.report
    if (r?.kind === 'ecb') return !!r.projections === (meeting === 'projections')
    if (r?.kind === 'boj') {
      if (meeting === 'split') return r.vote.against.length > 0
      if (meeting === 'higher') return r.vote.against.some(d => d.preferred > r.headline)
      if (meeting === 'lower') return r.vote.against.some(d => d.preferred < r.headline)
      return !!r.projections === (meeting === 'projections')
    }
    if (r?.kind !== 'fomc') return false
    if (meeting === 'sep') return !!r.projections
    return (r.vote.dissenters.length === 0) === (meeting === 'unanimous')
  })
  const reports = candidates.flatMap(item => {
    const report = item.row.context?.report
    return isBlsReport(report) ? [{ item, report }] : []
  })
  const opposed = reports.filter(({ report: r }) =>
    r.kind === 'nfp' ? r.private * r.headline < 0 :
      r.kind === 'ppi' ? r.finalDemand.goods.monthly * r.finalDemand.services.monthly < 0 :
        r.components.energy.effect * r.components.core.effect < 0)
    .map(({ item }) => item)
  const opposedOnly = opposed.length > 0 && params.get('mix') === 'opposed'
  const filtered = opposedOnly ? opposed : candidates
  const meaningful = (item: Observation) => item.actual != null || !!item.path || !!item.row.context?.session || !!item.row.context?.conference
  // Leave internal gaps visible, but do not produce months of leading empty plots.
  const first = filtered.findIndex(meaningful)
  const last = filtered.slice().reverse().findIndex(meaningful)
  const items = first === -1 ? [] : filtered.slice(first, filtered.length - last)
  if (related?.publicationId === snapshot.publicationId) {
    const peers = observations(related)
    for (const item of items) {
      // CPI/PPI measure the same reference month on different dates. A policy
      // spread instead requires the last Fed decision known at ECB release time.
      if (catalyst.key === 'ppi' && related.catalyst.key === 'cpi') {
        item.related = peers.find(peer => peer.row.referencePeriod === item.row.referencePeriod)
      } else if (catalyst.key === 'ecb' && related.catalyst.key === 'fomc') {
        item.related = peers.filter(peer => peer.row.effectiveAt && Date.parse(peer.date) <= Date.parse(item.date)).at(-1)
      }
    }
  }
  const stats = catalyst.supportsStatementPresserReversal
    ? buildCohortComparisonFromRows(catalyst, items.map(item => item.row)).statementPresserStats : null
  return { catalyst, archive: filtered, items, horizons, end, period, months, decisions, policy, count, exclude, stats,
    asOf: snapshot.asOf, aiComparisons: snapshot.aiComparisons,
    meeting, meetingOptions, estimate,
    monthlyEditions: catalyst.key === 'ppi' || catalyst.key === 'pce' ? archive.map(item => item.row) : undefined,
    opposedOnly, opposedCount: opposed.length, reportCount: reports.length, cpiIndexes: snapshot.cpiIndexes }
}

export type Study = ReturnType<typeof seriesStudy>

const metric = {
  nfp: 'Payroll change', cpi: 'CPI change', ppi: 'PPI change', pce: 'PCE prices', gdp: 'Real GDP',
  fomc: 'Upper bound', ecb: 'Deposit rate', boj: 'Overnight target',
}

export function comparisonBrief(study: Study, pair: readonly [Observation, Observation]) {
  const [a, b] = pair
  const key = pairKey(a.row.slug, b.row.slug)
  const summary = study.aiComparisons?.[key]
  const releases = pair.map(({ row }) => ({
    slug: row.slug, contentRevision: row.contentRevision, report: row.context?.report, companion: row.companion,
  }))
  if (a.actual == null || b.actual == null || a.row.slug === b.row.slug ||
      pair.some(({ actual, row }) => row.schedulingStatus !== 'released' || row.context?.report?.headline !== actual) ||
      !matchesSummary(summary, study.asOf, releases)) return null
  const delta = formatScaledValue(b.actual - a.actual, study.catalyst, { asDelta: true })
  if (!delta) return null
  const years = a.date.slice(0, 4) !== b.date.slice(0, 4)
  const sameQuarter = a.row.gdpEstimate && b.row.gdpEstimate && a.row.referencePeriod === b.row.referencePeriod
  const comparison = sameQuarter && a.row.gdpEstimate && b.row.gdpEstimate
    ? 'GDP revision · ' + estimateNames[b.row.gdpEstimate] + ' − ' + estimateNames[a.row.gdpEstimate]
    : null
  const difference = metric[study.catalyst.key] + ' · ' + dateLabel(b.date, years) + ' − ' +
    dateLabel(a.date, years) + ' = ' + delta.replace(/ bps$/, ' bp')
  return { summary, releases, difference: comparison ? comparison + ' = ' + delta : difference }
}

export function releaseLink({ row }: Observation, end: Horizon) {
  const path = '/macro/' + row.slug
  if (end === 'Conference' && row.context?.conference) return path + '?window=press_conference'
  if (end === 'Tokyo' && row.effectiveAt && row.context?.session) return path + '?window=tokyo'
  return path
}

// An exact comparison is determined by the economic print, never by the two
// returns. Otherwise pair the latest with a similar surprise or policy action.
export function comparePair(items: Observation[], params: URLSearchParams) {
  const latest = items.at(-1)
  if (!latest || items.length < 2) return null
  let second = latest
  let first = items[items.length - 2]
  for (let i = items.length - 1; i > 0 && !latest.row.gdpEstimate; i--) {
    const item = items[i]
    if (item.actual == null || item.forecast == null) continue
    const match = items.slice(0, i).reverse().find(peer =>
      peer.actual === item.actual && peer.forecast === item.forecast && peer.row.policyAction === item.row.policyAction)
    if (match) {
      first = match
      second = item
      break
    }
    if (i === items.length - 1) {
      const delta = item.row.surprise.deltaScaledInt
      const candidates = items.slice(0, i).reverse().filter(peer =>
        peer.row.policyAction === item.row.policyAction && peer.row.surprise.direction === item.row.surprise.direction)
      if (delta != null) candidates.sort((a, b) =>
        Math.abs((a.row.surprise.deltaScaledInt ?? Infinity) - delta) -
        Math.abs((b.row.surprise.deltaScaledInt ?? Infinity) - delta))
      first = candidates.at(0) ?? first
    }
  }
  const a = items.find(item => item.row.slug === params.get('a')) ?? first
  const b = items.find(item => item !== a && item.row.slug === params.get('b')) ??
    (a === second ? first : second)
  return [a, b] as const
}

export function seriesTakeaway({ items, end, catalyst, stats, opposedOnly, reportCount }: Study) {
  if (opposedOnly) {
    const labels = catalyst.key === 'nfp' ? 'Private and total payrolls moved in opposite directions' :
      catalyst.key === 'ppi' ? 'Goods and services prices moved in opposite directions' :
        'Energy and core prices had opposite effects on inflation'
    return labels + ' in ' + String(items.length) + ' of ' + String(reportCount) + ' reports with a breakdown.'
  }
  const priced = items.flatMap(item => {
    const value = reaction(item, end)
    return value == null ? [] : [{ item, value }]
  })
  const total = priced.length
  if (total < 2) return total ? 'One recorded PLXY reaction.' : 'No complete PLXY window for this selection.'
  const time = horizonLabel(end)
  const duration = typeof end === 'number' ? String(end) + '-minute' : time
  if (catalyst.key === 'nfp') {
    const valid = priced.filter(({ item }) => end === 1 ? !!item.row.surprise.deltaScaledInt : !!reaction(item, 1))
    const same = valid.filter(({ item, value }) =>
      (end === 1 ? item.row.surprise.deltaScaledInt ?? 0 : reaction(item, 1) ?? 0) * value > 0)
    if (valid.length) return end === 1
      ? `The first-minute PLXY move followed the payroll surprise in ${String(same.length)} of ${String(valid.length)} releases.`
      : `In ${String(same.length)} of ${String(valid.length)} releases, PLXY’s direction at ${time} matched its first minute.`
  }
  if (catalyst.key === 'ppi') {
    const matched = priced.flatMap(({ item, value }) => {
      const cpi = item.related && reaction(item.related, end)
      return cpi == null ? [] : [Math.abs(value) > Math.abs(cpi)]
    })
    if (matched.length) return `The ${duration} PLXY move was larger after PPI than CPI in ${String(matched.filter(Boolean).length)} of ${String(matched.length)} matched months.`
  }
  if (catalyst.key === 'fomc' && end === 90 && stats?.directionalStatementCount) {
    const opposite = stats.fullReversalCount + stats.fadeCount
    const n = stats.directionalStatementCount
    return `By +90m, ${String(opposite)} of ${String(n)} initial PLXY moves of at least ${String(stats.noiseFloorPct)}% faded or reversed during the press conference.`
  }
  let context = ''
  if (catalyst.key === 'ecb') {
    const latest = items.at(-1)
    if (latest?.actual != null && latest.related?.actual != null) {
      const gap = latest.related.actual - latest.actual
      context = ` On ${dateLabel(latest.date)}, the Fed upper bound was ${gap === 0 ? 'level with' : String(Math.abs(gap)) + ' bp ' + (gap > 0 ? 'above' : 'below')} the ECB deposit rate.`
    }
  }
  if (catalyst.category === 'central_bank') {
    const up = priced.filter(({ value }) => value > 0).length
    const down = priced.filter(({ value }) => value < 0).length
    const flat = total - up - down
    const window = end === 'Tokyo' ? 'during the Tokyo session' :
      end === 'Conference' ? 'in the first hour of the press conference' : 'by ' + time
    const counts = [String(up) + ' up', String(down) + ' down', ...(flat ? [String(flat) + ' flat'] : [])]
    return `PLXY ${window} · ${counts.join(', ')} across ${String(total)} recorded decisions.` + context
  }
  const biggest = priced.reduce((a, b) => Math.abs(a.value) >= Math.abs(b.value) ? a : b)
  const inline = biggest.item.row.surprise.direction === 'zero'
  return `The largest ${duration} PLXY move was ${percent(biggest.value, 3, true)} on ${dateLabel(biggest.item.date)}` +
    (inline ? `, when ${catalyst.key.toUpperCase()} matched the forecast.` : '.')
}
