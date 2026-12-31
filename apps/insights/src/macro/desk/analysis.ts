import { estimateNames, estimates } from '../bea.ts'
import { median, SAMPLE_MEDIAN_MIN } from '../math.ts'
import type { MacroSeriesReleaseRow, MacroSeriesSnapshot } from '../types'

export type Side = 'long' | 'short'
export interface TimeWindow { start: number; end: number }
export interface RiskSettings extends TimeWindow { side: Side; limit: number }

export interface ReleasePath {
  row: MacroSeriesReleaseRow
  date: string
  // Index 0 is the last close before the release. Index 1 is the first close after it.
  returns: number[]
  before: number[]
}

// The publisher has already checked the basket, reference and +15m eligibility
// and stripped provisional candles. Only use the contiguous part of each path.
// A missing +45m close must not invalidate an otherwise complete +15m study.
export function releasePaths(snapshot: Pick<MacroSeriesSnapshot, 'releases' | 'catalyst'>): ReleasePath[] {
  const paths: ReleasePath[] = []
  for (const row of snapshot.releases) {
    if (
      !row.eligibleForPrice || !row.effectiveAt || row.activeWindowRevision == null ||
      row.schedulingStatus === 'cancelled' || row.schedulingStatus === 'delayed' ||
      (row.timingPrecision && row.timingPrecision !== 'confirmed_minute')
    ) continue
    const points = new Map<number, number>()
    for (const point of row.overlayPoints) {
      const value = point.returnPct
      if (value != null && Number.isFinite(value) && value > -100) points.set(point.offsetMinutes, value)
    }
    if (points.get(0) !== 0) continue
    const returns: number[] = []
    const before: number[] = []
    for (let t = 0; t <= (snapshot.catalyst.windowPostMinutes ?? 60); t++) {
      const value = points.get(t)
      if (value == null) break
      returns.push(value)
    }
    if (returns.length <= 15 || row.return15mHasGap) continue
    for (let t = -1; t >= -2; t--) {
      const value = points.get(t)
      if (value == null) break
      before.unshift(value)
    }
    paths.push({ row, date: row.effectiveAt, returns, before })
  }
  return paths.sort((a, b) => Date.parse(b.date) - Date.parse(a.date))
}

// Rebase a percentage path using the ratio of the two prices. Subtracting
// two percentages alone would still measure the move against the pre-close.
export function move(path: ReleasePath, from: number, to: number) {
  const a = path.returns[from]
  const b = to < 0 ? path.before[path.before.length + to] : path.returns[to]
  return from === 0 ? b : (100 * (b - a)) / (100 + a)
}

export function adverse(path: ReleasePath, window: TimeWindow, side: Side, limit?: number) {
  let worst = 0
  let at = window.start
  let firstHit: number | null = null
  for (let t = window.start + 1; t <= window.end; t++) {
    const loss = (side === 'long' ? -1 : 1) * move(path, window.start, t)
    if (loss > worst) {
      worst = loss
      at = t
    }
    if (firstHit == null && limit != null && loss >= limit) firstHit = t
  }
  return { worst, at, firstHit }
}

export function measureRisk(paths: ReleasePath[], settings: RiskSettings) {
  const observations = paths
    .filter(path => path.returns.length > settings.end)
    .map(path => ({ path, ...adverse(path, settings, settings.side, settings.limit) }))
  const values = observations.map(item => item.worst)
  const hits = observations.filter(item => item.firstHit != null).length
  return {
    observations, hits,
    fraction: observations.length ? hits / observations.length : 0,
    worst: Math.max(0, ...values),
    typical: values.length >= SAMPLE_MEDIAN_MIN ? median(values) : null,
  }
}

export function rankSeries(snapshots: MacroSeriesSnapshot[], settings: RiskSettings) {
  const results = snapshots
    .map(snapshot => ({ catalyst: snapshot.catalyst, ...measureRisk(releasePaths(snapshot), settings) }))
    .filter(result => result.observations.length > 0)
    .sort((a, b) => b.fraction - a.fraction || b.worst - a.worst || a.catalyst.key.localeCompare(b.catalyst.key))
  // Collapse only truly identical samples. Unpaired, rescheduled or missing
  // releases must not cause another series' independent observations to vanish.
  const pce = results.find(item => item.catalyst.key === 'pce')
  const gdp = results.find(item => item.catalyst.key === 'gdp')
  const joint = pce && pce.observations.length === gdp?.observations.length && pce.observations.every(({ path }) =>
    gdp.observations.some(({ path: peer }) => path.row.companion?.slug === peer.row.slug &&
      peer.row.companion?.slug === path.row.slug && path.date === peer.date &&
      path.row.activeWindowRevision === peer.row.activeWindowRevision))
  return results.filter(result => !joint || result !== gdp).map(result => joint && result === pce
    ? { ...result, catalyst: { ...result.catalyst, shortTitle: 'PCE + GDP' }, paired: true } : { ...result, paired: false })
}

const GROUPS = ['all', 'positive', 'zero', 'negative', ...estimates] as const
export type Group = typeof GROUPS[number]

export function isGroup(value: string): value is Group {
  return GROUPS.some(group => value === group)
}

export function estimateAtRelease(row: MacroSeriesReleaseRow) {
  return row.gdpEstimate ?? (row.companion?.catalyst === 'gdp' ? row.companion.estimate : undefined)
}

// Without verified forecasts, compare joint release windows by GDP stage.
// A prior estimate cannot be interpreted as a market expectation.
export function groupByEstimate(paths: ReleasePath[]) {
  return paths.length > 0 && paths.every(p => !p.row.eligibleForSurprise && !!estimateAtRelease(p.row))
}

export function reactionGroups(paths: ReleasePath[]) {
  return groupByEstimate(paths) ? estimates : ['positive', 'zero', 'negative'] as const
}

export function groupPaths(paths: ReleasePath[], filter: Group) {
  if (filter === 'all') return paths
  if (Object.hasOwn(estimateNames, filter)) {
    return groupByEstimate(paths) ? paths.filter(path => estimateAtRelease(path.row) === filter) : []
  }
  return paths.filter(path => path.row.eligibleForSurprise && path.row.surprise.direction === filter)
}

export function evidenceType(row: MacroSeriesReleaseRow) {
  if (row.quality === 'unavailable') return 'unavailable'
  if (row.rangeBasis === 'reconstructed_closes') return 'reconstructed'
  if (row.quality === 'observed') return 'observed'
  if (row.quality === 'mixed') return 'mixed'
  return 'sampled'
}

export function overlaps(row: MacroSeriesReleaseRow) {
  return [...new Set([...row.overlappingReleases, ...(row.autoDetectedOverlaps ?? [])])]
}
