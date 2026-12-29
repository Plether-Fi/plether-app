import {
  fedSource, statementTopics, type Distribution, type EconomicMeasure, type FomcPrior,
  type FomcReport, type ProjectionBand, type SepHorizon, type SepRelease, type Statement, type Topic,
} from './fomc.ts'

const topics = Object.keys(statementTopics) as Topic[]
const measures: EconomicMeasure[] = ['gdp', 'unemployment', 'pce', 'core']
const record = (value: unknown) => !!value && typeof value === 'object' && !Array.isArray(value)
const text = (value: unknown) => typeof value === 'string' && value.trim().length > 0
const whole = (value: number, min = 0, max = 10000) => Number.isSafeInteger(value) && value >= min && value <= max
const date = (value: string) => typeof value === 'string' && /^\d{4}-\d\d-\d\d$/.test(value) &&
  Number.isFinite(Date.parse(value)) && new Date(value).toISOString().slice(0, 10) === value
const instant = (value: string) => typeof value === 'string' && date(value.slice(0, 10)) &&
  /^\d{4}-\d\d-\d\dT\d\d:\d\d:\d\d(?:\.\d{3})?Z$/.test(value) && Number.isFinite(Date.parse(value))
const validTopics = (data: Statement) => record(data) && topics.every(id => text(data[id]))
const tuple = (value: unknown, length: number) => Array.isArray(value) && value.length === length

function validBand(band: ProjectionBand) {
  if (!tuple(band, 5) || !band.every(v => whole(v, -1000, 1000))) return false
  const [median, a, b, low, high] = band
  return low <= a && a <= median && median <= b && b <= high
}

function validBins(bins: Distribution, band: ProjectionBand, total: number) {
  if (!Array.isArray(bins) || !bins.length) return false
  const lows: number[] = []
  let last = -Infinity
  for (const row of bins) {
    if (!tuple(row, 2) || !whole(row[0], -1000, 1000) ||
        row[0] <= last + 1 || !whole(row[1], 1, total)) return false
    last = row[0]
    for (let n = 0; n < row[1]; n++) lows.push(row[0])
  }
  if (lows.length !== total) return false
  // Figure 3 combines pairs of tenths. Table 1's central and full ranges
  // must be attainable within those bins. Even-sized medians can round.
  const mid = (lows[Math.floor((total - 1) / 2)] + lows[Math.floor(total / 2)]) / 2
  return band[0] >= Math.floor(mid) && band[0] <= Math.ceil(mid + 1) &&
    [lows[3], lows[total - 4], lows[0], last].every((v, i) => band[i + 1] >= v && band[i + 1] <= v + 1)
}

function validHorizon(h: SepHorizon, longer: boolean) {
  if (!record(h) || !validBand(h.funds) || !record(h.distribution) || !Array.isArray(h.dots)) return false
  const levels: number[] = []
  for (const row of h.dots) {
    if (!tuple(row, 2) || !whole(row[0], 0, 100000) || row[0] % 125 !== 0 ||
        row[0] <= (levels.at(-1) ?? -1) || !whole(row[1], 1, 19)) return false
    for (let n = 0; n < row[1]; n++) levels.push(row[0])
  }
  const n = levels.length
  if (n < 7 || n > 19) return false
  // The Fed trims three observations on each side for central tendency.
  // Validate to printed precision, allowing either direction on a half-tenth.
  const middle = (levels[Math.floor((n - 1) / 2)] + levels[Math.floor(n / 2)]) / 2
  const summary = [middle, levels[3], levels[n - 4], levels[0], levels[n - 1]]
  if (summary.some((value, i) => Math.abs(value - h.funds[i] * 100) > 50)) return false
  return measures.every(key => {
    const band = h[key]
    const bins = h.distribution[key]
    if (key === 'core' && longer) return band === null && bins === null
    return band !== null && bins !== null && validBand(band) && validBins(bins, band, n)
  })
}

export function validSep(release: SepRelease) {
  if (!record(release) || !instant(release.publishedAt) ||
      release.sourceUrl !== fedSource(release.publishedAt, 'projections') || !record(release.horizons)) return false
  const years = Object.keys(release.horizons).filter(y => y !== 'longer')
  const start = Number(release.publishedAt.slice(0, 4))
  return years.length >= 3 && years.length <= 4 && validHorizon(release.horizons.longer, true) &&
    years.every((y, i) => y === String(start + i) && validHorizon(release.horizons[y], false))
}

export function validFomcPrior(prior: FomcPrior, before: string, asOf = before) {
  if (!record(prior) || !instant(before) || !instant(asOf)) return false
  const known = (time: string) => Date.parse(time) < Date.parse(before) && Date.parse(time) <= Date.parse(asOf)
  const { statement, projections, projectionSlug } = prior
  if (statement !== undefined && (!record(statement) || !instant(statement.publishedAt) ||
      !known(statement.publishedAt) || !validTopics(statement.topics) ||
      statement.sourceUrl !== fedSource(statement.publishedAt, 'statement'))) return false
  if (projections !== undefined && (!validSep(projections) || !known(projections.publishedAt) ||
      (statement && Date.parse(projections.publishedAt) > Date.parse(statement.publishedAt)))) return false
  return projectionSlug === undefined || (!!projections && projectionSlug === 'fomc-' + projections.publishedAt.slice(0, 10))
}

export function fomcIssue(r: FomcReport) {
  const { publishedAt, vote, implementation: ops, minutes, conference, projections } = r
  if (!instant(publishedAt) || r.sourceUrl !== fedSource(publishedAt, 'statement') ||
      r.referencePeriod !== publishedAt.slice(0, 7) || !whole(r.lower) || !whole(r.headline) || r.lower >= r.headline ||
      !whole(r.previousLower) || !whole(r.previousUpper) || r.previousLower >= r.previousUpper ||
      !text(r.takeaway) || !validTopics(r.topics)) return 'Invalid FOMC target range or statement.'

  const change = r.headline - r.previousUpper
  if (!record(vote) || !whole(vote.inFavor, 1, 12) || !Array.isArray(vote.dissenters) ||
      vote.inFavor + vote.dissenters.length > 12 || vote.dissenters.length >= vote.inFavor ||
      !vote.dissenters.every(d => record(d) && text(d.name) && whole(d.preferredChangeBp, -10000) &&
        r.previousLower + d.preferredChangeBp >= 0 &&
        d.reason === (d.preferredChangeBp === change ? 'guidance' : 'rate'))) {
    return 'Invalid FOMC vote or dissent preference.'
  }
  const against = vote.dissenters.map(d => d.name)
  const unique = (names: string[]) => new Set(names.map(s => s.trim().toLowerCase())).size === names.length
  const validNames = (names: string[]) => Array.isArray(names) && names.length === vote.inFavor &&
    names.every(text) && unique([...names, ...against])
  if (!unique(against) || (vote.supporters !== undefined && !validNames(vote.supporters))) return 'Invalid FOMC roll call.'
  if (minutes !== undefined && (!record(minutes) || minutes.sourceUrl !== fedSource(publishedAt, 'minutes') ||
      !date(minutes.releasedOn) || minutes.releasedOn <= publishedAt.slice(0, 10) ||
      minutes.releasedOn > r.verifiedAt.slice(0, 10) || !validNames(minutes.supporters) ||
      vote.supporters?.some(name => !minutes.supporters.includes(name)))) return 'Invalid FOMC minutes or voting record.'
  if (!record(ops) || ops.sourceUrl !== fedSource(publishedAt, 'implementation') || !date(ops.effectiveOn) ||
      ops.effectiveOn < publishedAt.slice(0, 10) || !whole(ops.reserveInterest) || !whole(ops.standingRepo) ||
      !whole(ops.reverseRepo) || !whole(ops.primaryCredit) || !whole(ops.reverseRepoLimitBn, 1) ||
      ![ops.reserveVote, ops.creditVote].every(v => ['unanimous', 'split'].includes(v)) ||
      !text(ops.purchases) || !text(ops.reinvestment)) return 'Invalid FOMC implementation note.'
  if (conference !== undefined && (!record(conference) || !text(conference.speaker) || !text(conference.note) ||
      typeof conference.preliminary !== 'boolean' || !whole(conference.page, 1) ||
      conference.sourceUrl !== fedSource(publishedAt, 'conference') ||
      Date.parse(r.verifiedAt) < Date.parse(publishedAt) + 30 * 60_000)) return 'Invalid FOMC conference source or time.'
  if (projections !== undefined && (!validSep(projections) || projections.publishedAt !== publishedAt)) {
    return 'Invalid or mismatched SEP projections, distributions or dots.'
  }
  return null
}
