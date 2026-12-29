import {
  bojDocument, bojMeasures, bojTopics, fiscalYear, tokyoDate,
  type BojForecast, type BojMeasure, type BojPrior, type BojProjections, type BojRates, type BojReport,
  type BojStatement, type BojVote,
} from './boj.ts'
import { date, instant, record, text, whole } from './reportChecks.ts'
import type { MacroEventRecord, MacroWindowMetrics } from './types.ts'

const topics = Object.keys(bojTopics) as (keyof BojStatement)[]
const measures = Object.keys(bojMeasures) as BojMeasure[]
const validTopics = (t: BojStatement) => record(t) && topics.every(id => text(t[id]))
const minute = (t: string) => instant(t) && Date.parse(t) % 60000 === 0
const rate = (n: number) => whole(n, -1000, 10000)
const risk = (s: string) => ['upside', 'balanced', 'downside'].includes(s)
const rates = (r: BojRates) => record(r) && date(r.effectiveOn) && rate(r.headline) &&
  rate(r.deposit) && rate(r.lending) && r.deposit <= r.headline && r.headline <= r.lending

function validForecast(f: BojForecast | undefined, outturn: boolean) {
  return f && record(f) && measures.every(key => {
    const v = f[key]
    if (!record(v)) return false
    if (outturn && key !== 'gdp') return 'actual' in v && whole(v.actual, -1000, 1000) &&
      !('low' in v || 'median' in v || 'high' in v)
    return !('actual' in v) && [v.low, v.median, v.high].every(n => whole(n, -1000, 1000)) &&
      v.low <= v.median && v.median <= v.high
  })
}

export function validBojProjections(p: BojProjections, asOf: string) {
  if (!record(p) || !minute(p.publishedAt) || !instant(asOf) || Date.parse(p.publishedAt) > Date.parse(asOf) ||
      !record(p.horizons) || !whole(p.tablePage, 1, 100) || !risk(p.priceRisk) || !risk(p.growthRisk)) return false
  const day = tokyoDate(p.publishedAt)
  const month = day.slice(5, 7)
  const fy = fiscalYear(day)
  const full = p.fullReport
  if (full !== undefined && (!record(full) || !minute(full.publishedAt) ||
      full.sourceUrl !== bojDocument(day, 'full') || Date.parse(full.publishedAt) <= Date.parse(p.publishedAt) ||
      Date.parse(full.publishedAt) > Date.parse(asOf))) return false
  const years = Object.keys(p.horizons)
  const extra = month === '04' && years.length === 4 ? 1 : 0
  return ['01', '04', '07', '10'].includes(month) && p.sourceUrl === bojDocument(day, 'view') &&
    years.length === 3 + extra && years.every((y, i) => y === String(fy - extra + i) &&
      validForecast(p.horizons[y], Number(y) < fy))
}

export function validBojPrior(prior: BojPrior, before: string, asOf: string) {
  if (!record(prior) || !instant(before) || !instant(asOf)) return false
  const { statement, projections, projectionSlug } = prior
  if (statement !== undefined && (!record(statement) || !minute(statement.publishedAt) ||
      Date.parse(statement.publishedAt) >= Date.parse(before) || Date.parse(statement.publishedAt) > Date.parse(asOf) ||
      statement.sourceUrl !== bojDocument(tokyoDate(statement.publishedAt), 'decision') || !validTopics(statement.topics))) return false
  if (projections !== undefined && (!validBojProjections(projections, asOf) ||
      Date.parse(projections.publishedAt) >= Date.parse(before) ||
      (statement && Date.parse(projections.publishedAt) > Date.parse(statement.publishedAt)))) return false
  return projectionSlug === undefined || (!!projections && projectionSlug === 'boj-' + tokyoDate(projections.publishedAt))
}

function validVote(v: BojVote, target: number) {
  if (!record(v) || !Array.isArray(v.for) || !Array.isArray(v.against) || !Array.isArray(v.absent) ||
      v.for.length <= v.against.length || !v.against.every(d => record(d) && rate(d.preferred) &&
        d.preferred !== target && text(d.reason))) return false
  const members = [...v.for, ...v.against.map(d => d.member), ...v.absent]
  return members.length === 9 && members.every(text) &&
    new Set(members.map(s => s.trim().toLowerCase())).size === members.length
}

function policyDocument(url: string, day: string) {
  const match = typeof url === 'string' && /^https:\/\/www\.boj\.or\.jp\/en\/mopo\/mpmdeci\/mpr_(\d{4})\/(?:k|mpr)(\d{6})[a-z]\.pdf$/.exec(url)
  if (!match) return false
  const [, year, id] = match
  const published = year + '-' + id.slice(2, 4) + '-' + id.slice(4)
  return year.slice(2) === id.slice(0, 2) && date(published) && published <= day
}

function validOperations(r: BojReport, day: string) {
  const op = r.operations
  if (!record(op) || ![op.monthlyJgb, op.quarterlyReduction, op.annualEtf, op.annualReit].every(n => whole(n, 0, 100000)) ||
      !text(op.plan) || !policyDocument(op.planUrl, day) || !policyDocument(op.salesUrl, day)) return false
  const { nextEtf, motion } = op
  if (nextEtf !== undefined && (!record(nextEtf) || !date(nextEtf.from + '-01') ||
      nextEtf.from <= r.referencePeriod || !whole(nextEtf.annual, 1, 100000))) return false
  if (motion === undefined) return true
  const participants = [...r.vote.for, ...r.vote.against.map(d => d.member)]
  return record(motion) && policyDocument(motion.sourceUrl, day) && text(motion.title) && text(motion.note) &&
    Array.isArray(motion.against) && new Set(motion.against).size === motion.against.length &&
    motion.against.every(name => participants.includes(name)) && 2 * motion.against.length < participants.length
}

export function validBojSession(session: MacroWindowMetrics, event: MacroEventRecord) {
  const start = Date.parse(event.sessionWindow?.startAt ?? '') / 1000
  const end = Date.parse(event.sessionWindow?.endAt ?? '') / 1000
  return event.catalyst === 'boj' && !!event.effectiveAt && !!event.sessionWindow?.archiveRevision &&
    record(session) && session.mode === 'raw_plxy' && Array.isArray(session.points) && session.points.length > 0 &&
    session.points.every((p, i, points) => record(p) && p.timestamp === start + p.offsetMinutes * 60 &&
      p.timestamp >= start && p.endTimestamp === p.timestamp + 60 && p.endTimestamp <= end &&
      (!i || p.timestamp > points[i - 1].timestamp) &&
      Date.parse(p.utcEndIso) / 1000 === p.endTimestamp && Number.isFinite(p.displayClose))
}

export function matchesBojEvent(r: BojReport, e: MacroEventRecord) {
  const known = e.values.previousAsKnown
  const change = r.headline - r.previous.headline
  const action = change > 0 ? 'hike' : change < 0 ? 'cut' : 'hold'
  return e.timingPrecision === 'confirmed_minute' && e.effectiveAt === r.publishedAt &&
    e.values.firstActual?.publishedAt === r.publishedAt && e.values.firstActual.sourceUrl === r.sourceUrl &&
    known?.scaledInt === r.previous.headline && known.publishedAt === r.previous.publishedAt && known.sourceUrl === r.previous.sourceUrl &&
    (!e.policyAction || e.policyAction === action) &&
    (e.projectionsScheduled === undefined || e.projectionsScheduled === !!r.projections) &&
    (!r.conference || e.pressConferenceWindow?.scheduledAt === r.conference.startsAt)
}

export function bojIssue(r: BojReport) {
  const { previous, publishedAt, projections, conference, verifiedAt } = r
  if (!minute(publishedAt) || !instant(verifiedAt) || !rates(r) || !rates(previous) || !minute(previous.publishedAt) ||
      !whole(r.releasePage, 1, 100) || !text(r.takeaway) || !validTopics(r.topics) ||
      (r.wording !== undefined && !text(r.wording))) return 'Invalid BoJ rates, release time or statement.'
  const day = tokyoDate(publishedAt)
  if (day.slice(0, 7) !== r.referencePeriod || r.sourceUrl !== bojDocument(day, 'decision') ||
      previous.sourceUrl !== bojDocument(tokyoDate(previous.publishedAt), 'decision') ||
      Date.parse(previous.publishedAt) >= Date.parse(publishedAt) || previous.effectiveOn > day) {
    return 'Invalid BoJ decision source or previous meeting.'
  }
  const changed = r.headline !== previous.headline || r.deposit !== previous.deposit || r.lending !== previous.lending
  if (changed ? r.effectiveOn < day : r.effectiveOn !== previous.effectiveOn) return 'Invalid BoJ effective date.'
  if (!validVote(r.vote, r.headline)) return 'Invalid BoJ vote, alternative or attendance.'
  if (!validOperations(r, day)) return 'Invalid BoJ operations or separate motion.'
  if (projections !== undefined && (!validBojProjections(projections, verifiedAt) || projections.publishedAt !== publishedAt)) {
    return 'Invalid BoJ Outlook edition, fiscal years or forecast range.'
  }
  if (conference !== undefined) {
    if (!record(conference) || !minute(conference.startsAt) || tokyoDate(conference.startsAt) !== day ||
        Date.parse(conference.startsAt) <= Date.parse(publishedAt) || Date.parse(conference.startsAt) > Date.parse(verifiedAt) ||
        !text(conference.speaker) || !whole(conference.duration, 1, 300) || !date(conference.transcriptOn) ||
        conference.transcriptOn < day || conference.transcriptOn > tokyoDate(verifiedAt)) return 'Invalid BoJ press conference.'
    const prefix = 'https://www.boj.or.jp/about/press/kaiken_' + conference.transcriptOn.slice(0, 4) +
      '/kk' + conference.transcriptOn.slice(2).replaceAll('-', '') + 'a.'
    if (![prefix + 'pdf', prefix + 'htm'].includes(conference.sourceUrl)) return 'Invalid BoJ transcript source.'
  }
  for (const kind of ['opinions', 'minutes'] as const) {
    const item = r[kind]
    if (item === undefined) continue
    if (!record(item) || !minute(item.publishedAt) || Date.parse(item.publishedAt) <= Date.parse(publishedAt) ||
        Date.parse(item.publishedAt) > Date.parse(verifiedAt) || item.sourceUrl !== bojDocument(day, kind) ||
        !text(item.note)) return 'Invalid or unavailable BoJ meeting record.'
  }
  if (r.minutes && r.opinions && Date.parse(r.minutes.publishedAt) <= Date.parse(r.opinions.publishedAt)) {
    return 'BoJ minutes must follow the Summary of Opinions.'
  }
  return null
}
