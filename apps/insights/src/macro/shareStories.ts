import { indexCurrencies } from '../hedge/reference.ts'
import { macroCardReturnText } from './macroCardSvg.js'
import { estimateNames } from './bea.ts'
import { formatReferencePeriod, formatScaledValue, REVERSAL_NOISE_FLOOR_PCT, SAMPLE_MEDIAN_MIN } from './math.ts'
import type { MacroCatalystKey, MacroCurrencyMoves, MacroEventSnapshot, MacroHorizon, MacroSeriesReleaseRow } from './types.ts'
import {
  buildMacroMatrixCardPayload,
  buildMacroRecapCardPayload,
  type MacroEventViewModel,
  type MacroMatrixCardPayload,
  type MacroRecapCardPayload,
} from './viewModel.ts'

type HistoryPattern = 'sessions' | 'payrolls' | 'inflation' | 'inline'
interface Pair { leftLabel: string; leftValue: string; rightLabel: string; rightValue: string }
type Story = { headline: string; note?: string } & (
  | { type: 'print'; forecast: string; actual: string }
  | ({ type: 'move'; period: string; returnPct: number; path?: number[] } & (
    { surprise: string; surpriseLabel: string } | { firstPrint: string; firstPrintLabel: string; surprise?: never }
  ))
  | { type: 'breadth'; period: string; tokyo?: boolean; directions: number[] }
  | { type: 'reversal'; before: number; after: number }
  | ({ type: 'schedule' } & Pair)
  | ({ type: 'joint'; reactionUnavailable: boolean } & Pair)
  | ({ type: 'session' | 'reversal'; returns: [number, number] } & Pair)
  | { type: 'history'; matched: number; total: number; lines: [string, string]; caption: string
      pattern: HistoryPattern; from: number; to: number; overlapCount: number }
)
export type MacroCardStory = Story & { text: string }
type CardId = Story['type'] | MacroHorizon
type Payload = MacroMatrixCardPayload | MacroRecapCardPayload
interface Choice { id: CardId; label: string; data: Payload; imageOnly?: boolean }

const labels: Record<CardId, string> = {
  history: 'History', schedule: 'Schedule', print: 'Forecast vs actual', move: 'Surprise + PLXY',
  joint: 'PCE + GDP', breadth: 'Dollar breadth', reversal: 'Reversal', session: 'Sessions',
  '15m': 'PLXY +15m', '60m': 'PLXY +60m', '90m': 'PLXY +90m',
}

export function isMacroCardId(value: unknown): value is CardId {
  return typeof value === 'string' && Object.hasOwn(labels, value)
}

const titles: Record<MacroCatalystKey, string> = {
  nfp: 'US nonfarm payrolls', cpi: 'US CPI · monthly', ppi: 'US PPI · monthly',
  pce: 'US PCE prices · monthly', gdp: 'US real GDP · annualized',
  fomc: 'Fed target upper bound', ecb: 'ECB deposit rate', boj: 'BoJ policy rate',
}

const date = new Intl.DateTimeFormat('en-GB', { day: 'numeric', month: 'short', year: 'numeric', timeZone: 'UTC' })
const month = new Intl.DateTimeFormat('en-GB', { month: 'short', year: 'numeric', timeZone: 'UTC' })
const utc = (iso: string) => new Date(iso).toISOString().slice(11, 16)

function overlaps(row: { overlappingReleases?: string[]; autoDetectedOverlaps?: string[] }) {
  return Boolean(row.overlappingReleases?.length) || Boolean(row.autoDetectedOverlaps?.length)
}

// Work only with earlier releases in this snapshot's frozen comparison set.
// A directional surprise count excludes in-line prints from its denominator.
function historyStory(snapshot: MacroEventSnapshot): Story | null {
  const { event, catalyst } = snapshot
  const key = catalyst.key
  const at = Date.parse(event.effectiveAt ?? event.originalScheduledAt)
  const prior = snapshot.peers.filter(row => row.catalyst === key && row.schedulingStatus === 'released' &&
    Date.parse(row.effectiveAt ?? row.originalScheduledAt) < at)
  const priced = prior.filter(row => row.eligibleForPrice && row.eligibleForSurprise &&
    !row.return15mHasGap && Number.isFinite(row.return15mPct))
  const surprises = priced.filter(row => row.surprise.direction === 'positive' || row.surprise.direction === 'negative')
  let rows: MacroSeriesReleaseRow[]
  let matched: number
  let lines: [string, string]
  let pattern: HistoryPattern
  let basis = 'PLXY at 15 min'
  if (key === 'boj') {
    rows = prior.filter(row => Number.isFinite(row.context?.session?.returnPct) && Number.isFinite(row.context?.conference?.return60mPct))
    matched = rows.filter(({ context }) => (context?.session?.returnPct ?? 0) * (context?.conference?.return60mPct ?? 0) < 0).length
    pattern = 'sessions'
    lines = ['USD moved in opposite', 'directions across sessions.']
    basis = 'PLXY · Tokyo vs presser (60 min)'
  } else if (catalyst.category === 'data_release' && surprises.length >= SAMPLE_MEDIAN_MIN) {
    rows = surprises
    matched = rows.filter(row => (row.return15mPct ?? 0) * (row.surprise.direction === 'positive' ? 1 : -1) > 0).length
    pattern = key === 'nfp' || key === 'gdp' ? 'payrolls' : 'inflation'
    lines = pattern === 'payrolls' ? ['USD rose on a beat', 'or fell on a miss.'] : ['USD rose on hotter', 'or fell on cooler data.']
  } else {
    rows = priced.filter(row => row.surprise.direction === 'zero')
    matched = rows.filter(row => (row.return15mPct ?? 0) > 0).length
    pattern = 'inline'
    lines = ['USD rose after an', 'in-line result.']
  }
  if (rows.length < SAMPLE_MEDIAN_MIN) return null
  const dates = rows.map(row => Date.parse(row.effectiveAt ?? row.originalScheduledAt))
  const from = Math.min(...dates)
  const to = Math.max(...dates)
  const range = month.format(from) + ' – ' + month.format(to)
  const count = rows.filter(overlaps).length
  const note = count ? String(count) + (count === 1 ? ' release overlapped another event' : ' releases overlapped other events') : undefined
  return {
    type: 'history', headline: titles[key], lines, matched, total: rows.length, caption: basis + ' · ' + range,
    note, pattern, from, to, overlapCount: count,
  }
}

function surpriseFact(vm: MacroEventViewModel) {
  const { direction, formattedDelta, formattedActual } = vm.surprise
  const key = vm.catalystKey
  const subject = key === 'nfp' ? 'US payrolls' : key === 'cpi' ? 'US CPI' : key === 'ppi' ? 'US PPI' : titles[key]
  if (!formattedActual || !formattedDelta || direction === 'unclassified') return null
  if (direction === 'zero') {
    return { headline: subject + ' matched forecasts.', surprise: formattedActual, surpriseLabel: 'as forecast' }
  }
  const above = direction === 'positive'
  const surprise = formattedDelta.replace(/^[+−-]/, '')
  const surpriseLabel = above ? 'above forecast' : 'below forecast'
  const headline = key === 'nfp'
    ? subject + (above ? ' beat' : ' missed') + ' forecasts by ' + surprise + '.'
    : subject + ' was ' + surprise + ' ' + surpriseLabel + '.'
  return { headline, surprise, surpriseLabel }
}

function directions(data: MacroCurrencyMoves | undefined, offset: number) {
  const moves = data?.changes[offset]
  if (!data || !moves || !Number.isSafeInteger(data.start) || data.start <= 0 ||
    !indexCurrencies.every(code => Number.isSafeInteger(moves[code]))) return null
  return indexCurrencies.map(code => Math.sign(moves[code]))
}

function describe(story: Story) {
  const { headline } = story
  switch (story.type) {
    case 'history':
      return headline + ' · ' + String(story.matched) + ' of ' + String(story.total) + ' · ' + story.lines.join(' ') + ' ' + story.caption
    case 'print':
      return headline + ' · Forecast ' + story.forecast + ' · First print ' + story.actual
    case 'move': {
      const print = 'firstPrint' in story ? story.firstPrintLabel + ' ' + story.firstPrint : story.surprise + ' ' + story.surpriseLabel
      return headline + ' · ' + print + ' · PLXY ' +
        macroCardReturnText(story.returnPct) + (story.period === 'Tokyo session' ? ' · ' : ' after ') + story.period
    }
    case 'breadth': {
      const up = story.directions.filter(d => d > 0).length
      const down = story.directions.filter(d => d < 0).length
      const summary = up === down ? (up ? 'was mixed' : 'was flat')
        : (up > down ? 'rose' : 'fell') + ' against ' + String(Math.max(up, down)) + ' of 6 currencies'
      const legs = indexCurrencies.map((code, i) => (story.directions[i] > 0 ? '↑' : story.directions[i] < 0 ? '↓' : '–') + code)
      return headline + ' USD ' + summary + ' · ' + story.period + ' · ' + legs.join(' ')
    }
    case 'reversal':
      if ('before' in story) return headline + ' USD rose against ' + String(story.before) + ' of 6 currencies at 1 min and ' +
        String(story.after) + ' of 6 at 15 min.'
      return describePair(headline, story)
    case 'joint':
    case 'schedule':
    case 'session':
      return describePair(headline, story)
  }
}

function describePair(headline: string, story: Pair) {
  return [headline, story.leftLabel + ' ' + story.leftValue, story.rightLabel + ' ' + story.rightValue].join(' · ')
}

export function sessionSchedule(event: Pick<MacroEventSnapshot['event'], 'sessionWindow' | 'pressConferenceWindow'>, headline: string, note?: string) {
  const session = event.sessionWindow
  if (!session || !event.pressConferenceWindow) return null
  return {
    type: 'schedule' as const, headline, leftLabel: 'Tokyo window · UTC',
    leftValue: utc(session.startAt) + '–' + utc(session.endAt),
    rightLabel: 'Conference · UTC', rightValue: utc(event.pressConferenceWindow.scheduledAt), note,
  }
}

// The option order also selects the default for exported images and link previews.
// Each option owns its complete, serializable render input for freezing at open.
export function macroShareOptions(
  vm: MacroEventViewModel, snapshot: MacroEventSnapshot, network: string, origin: string, requestedCard?: string | null,
) {
  const { event, reactionContext: context } = snapshot
  const base = buildMacroMatrixCardPayload(vm, snapshot, network, origin)
  const reactionUnavailable = vm.phase === 'recap' && vm.schedulingStatus === 'released' && !vm.metrics && !snapshot.reactionContext?.session
  const schedule = { ...base, scheduleOnly: true, reactionUnavailable }
  const at = event.effectiveAt ?? event.sessionWindow?.startAt ?? event.originalScheduledAt
  const stamp = date.format(Date.parse(at))
  const title = titles[event.catalyst]
  const otherOverlap = overlaps(event) || overlaps(snapshot)
  const note = snapshot.companion ? (otherOverlap ? 'PCE + GDP · Other overlap' : 'PCE + GDP · Shared move') :
    otherOverlap ? 'Overlapping release' : undefined
  const options: Choice[] = []
  function add(id: CardId, data: Payload, story?: Story) {
    const when = id === 'history' && event.effectiveAt ? stamp + ' · ' + utc(event.effectiveAt) + ' UTC' : stamp
    const text = story && [when, describe(story), story.note].filter(Boolean).join(' · ')
    // The preview worker can only reproduce published snapshots, never a
    // just-finalized live candle. Share the event URL until the archive lands.
    const imageOnly = data.kind === 'macro_recap' && !snapshot.archivedMetrics
    options.push({ id, label: labels[id], imageOnly, data: {
      ...data,
      // Preserve only the observations needed to format this snapshot in
      // another language. Never recover a sign or a unit from publisher text.
      facts: {
        at, referencePeriod: event.referencePeriod,
        ...(snapshot.companion && { companion: snapshot.companion, gdpEstimate: event.gdpEstimate, otherOverlap }),
        actual: event.values.firstActual?.scaledInt, forecast: event.values.consensus?.scaledInt,
        delta: vm.surprise.deltaScaledInt, direction: vm.surprise.direction,
      },
      ...(story && text ? { story: { ...story, text } } : {}),
      canonicalUrl: imageOnly ? base.canonicalUrl : base.canonicalUrl + '?card=' + id,
    } })
  }

  if (vm.exportDisabledReason) return []
  const upcoming = vm.phase === 'upcoming' || vm.phase === 'live_waiting'
  // A pre-release link can still be opened after the result is out. Rebuild
  // the requested card from earlier peers only, without crowding every recap.
  if (upcoming || requestedCard === 'history') {
    const history = historyStory(snapshot)
    if (history) add('history', base, history)
  }
  function addSchedule() {
    const annotation = reactionUnavailable ? 'Past release · PLXY reaction unavailable' : undefined
    add('schedule', schedule, sessionSchedule(event, title, annotation) ?? undefined)
  }
  if (upcoming || requestedCard === 'schedule') addSchedule()
  if (upcoming) return options

  const { companion } = snapshot
  const estimate = companion?.catalyst === 'gdp' ? companion.estimate : event.gdpEstimate
  const pce = event.catalyst === 'pce' ? event : companion
  const gdp = event.catalyst === 'gdp' ? event : companion
  const otherPrint = formatScaledValue(companion?.actual, snapshot.catalyst)
  const joint = companion && pce && gdp && estimate && otherPrint && vm.firstActualText ? {
    headline: 'PCE + GDP · ' + estimateNames[estimate] + ' estimate',
    leftLabel: 'PCE · ' + formatReferencePeriod(pce.referencePeriod, 'short') + ' m/m',
    leftValue: event.catalyst === 'pce' ? vm.firstActualText : otherPrint,
    rightLabel: 'GDP · ' + formatReferencePeriod(gdp.referencePeriod, 'short') + ' ann.',
    rightValue: event.catalyst === 'gdp' ? vm.firstActualText : otherPrint,
  } : null
  const fact = surpriseFact(vm)
  const headline = fact?.headline ?? title
  const live = !snapshot.archivedMetrics
  const checkpoint = (horizon: MacroHorizon, allowed: boolean | undefined) => {
    if (!allowed || !event.effectiveAt) return null
    const end = Date.parse(event.effectiveAt) / 1000 + parseInt(horizon, 10) * 60
    if (live && (vm.finalizedThroughSec == null || vm.finalizedThroughSec < end)) return null
    return buildMacroRecapCardPayload(vm, horizon, network, origin)
  }
  const first = checkpoint('15m', vm.canExportRecap15m)
  const hour = checkpoint('60m', vm.canExportRecap60m)
  const last = checkpoint('90m', vm.canExportRecap90m)
  const session = context?.session
  const conference = context?.conference
  const fx = context?.currencies
  const after = first ? directions(fx, 15) : null
  const tokyo = session ? directions(session.currencies ?? (!event.effectiveAt ? fx : undefined), session.minutesBetween) : null
  const before = first ? directions(fx, 1) : null
  const majority = (legs: number[], sign: number) => legs.filter(d => d === sign).length > 3

  // Require opposing majorities and at least half the basket to switch sides.
  if (first && before && after && !vm.metrics?.return15m.hasInteriorGap &&
      before.filter((d, i) => d * after[i] < 0).length >= 3 &&
      ((majority(before, 1) && majority(after, -1)) || (majority(before, -1) && majority(after, 1)))) {
    add('reversal', first, { type: 'reversal', headline, note,
      before: before.filter(d => d > 0).length, after: after.filter(d => d > 0).length })
  } else if (first && hour && !vm.metrics?.return60m.hasInteriorGap &&
    Math.min(Math.abs(first.returnPct), Math.abs(hour.returnPct)) >= REVERSAL_NOISE_FLOOR_PCT &&
    first.returnPct * hour.returnPct < 0) {
    // Both values use the pre-release close. This is not a presser return.
    add('reversal', hour, { type: 'reversal', headline, note, leftLabel: 'PLXY at 15 min', rightLabel: 'PLXY at 60 min',
      returns: [first.returnPct, hour.returnPct], leftValue: first.returnText, rightValue: hour.returnText })
  }
  if (session && conference) {
    add('session', base, { type: 'session', headline, note, leftLabel: 'PLXY · Tokyo', rightLabel: 'PLXY · Presser 60m',
      returns: [session.returnPct, conference.return60mPct],
      leftValue: macroCardReturnText(session.returnPct), rightValue: macroCardReturnText(conference.return60mPct) })
  }
  if (after) {
    add('breadth', first ?? base, { type: 'breadth', headline, directions: after, period: '15 min', note })
  } else if (tokyo) {
    add('breadth', base, { type: 'breadth', headline, directions: tokyo, tokyo: true, period: 'Tokyo session', note })
  }
  function addMove(data: MacroRecapCardPayload | null) {
    if (!data) return
    const minutes = parseInt(data.horizon, 10)
    if (!fact && !joint) {
      add(data.horizon, snapshot.companion ? { ...data, catalystTitle: 'PCE + GDP · Shared PLXY window' } : data)
      return
    }
    const points = vm.metrics?.points.filter(p => p.offsetMinutes >= 0 && p.offsetMinutes <= minutes)
    const path = points?.length === minutes + 1 && points.every((p, i) =>
      p.offsetMinutes === i && !p.provisional && p.priceComplete && Number.isFinite(p.returnPct))
      ? points.map(p => Number(p.returnPct)) : undefined
    if (!fact && joint) {
      const prices = event.catalyst === 'pce'
      const paired = prices ? joint.rightLabel + ' ' + joint.rightValue : joint.leftLabel + ' ' + joint.leftValue
      add(data.horizon, data, { type: 'move', headline: 'PCE + GDP · Shared PLXY window',
        firstPrint: prices ? joint.leftValue : joint.rightValue, firstPrintLabel: prices ? joint.leftLabel : joint.rightLabel,
        note: paired + (otherOverlap ? ' · Other overlap' : ''), returnPct: data.returnPct, period: String(minutes) + ' min', path })
      return
    }
    if (!fact) return
    add(data.horizon === '15m' ? 'move' : data.horizon, data, { type: 'move', headline: title, note,
      surprise: fact.surprise, surpriseLabel: fact.surpriseLabel, returnPct: data.returnPct,
      period: String(minutes) + ' min', path })
  }
  if (fact && session) {
    if (first) add('15m', first)
    add('move', base, { type: 'move', headline: title, note, surprise: fact.surprise,
      surpriseLabel: fact.surpriseLabel, returnPct: session.returnPct, period: 'Tokyo session' })
  } else addMove(first)
  if (joint) add('joint', base, { type: 'joint', ...joint, reactionUnavailable,
    note: reactionUnavailable ? 'Released together · PLXY reaction unavailable' : 'Released together · One shared PLXY window' })
  if (fact && vm.consensusText && vm.firstActualText) {
    add('print', base, { type: 'print', headline: title, forecast: vm.consensusText, actual: vm.firstActualText })
  }
  addMove(hour)
  addMove(last)
  if (!options.length) addSchedule()
  return options
}
