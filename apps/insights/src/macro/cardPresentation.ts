import { indexCurrencies } from '../hedge/reference.ts'
import type { Messages } from '../i18n/macro'
import { GREEN, PEACH, RED, utc } from '../share/frame.ts'
import { join } from '../share/layout.ts'
import type { MacroCardStory } from './shareStories.ts'
import type { MacroMatrixCardPayload, MacroRecapCardPayload } from './viewModel.ts'

type Card = MacroMatrixCardPayload | MacroRecapCardPayload

export function macroCardReturnText(value: number, i18n?: Messages) {
  if (!Number.isFinite(value)) return '—'
  const magnitude = Math.abs(value)
  if (i18n) return i18n.percent(value, magnitude > 0 && magnitude < .005 ? 3 : 2, true)
  if (magnitude === 0) return '0.00%'
  const sign = value > 0 ? '+' : '−'
  if (magnitude < 0.0005) return sign + '<0.001%'
  return sign + magnitude.toFixed(magnitude < 0.005 ? 3 : 2) + '%'
}

// Each card has one takeaway. A magnitude has no direction, so reserve the
// green and red palette for the signed change on a completed checkpoint.
export function cardFact(data: Card & { title?: string }, i18n?: Messages) {
  const title = i18n ? data.kind === 'macro_recap' && data.facts?.companion
    ? i18n.t('macro.bea.sharedTitle') : i18n.t(`macro.title.${data.catalystKey}`)
    : (data.catalystTitle || (data.title ?? 'Macro events')).replace(' & Press Conference', '')
  const release = utc(data.effectiveAt, i18n?.fmt)
  const stamp = release ? `${release.date} · ${release.time} UTC` : ''
  if (data.kind === 'macro_recap') {
    const value = macroCardReturnText(data.returnPct, i18n)
    const accent = data.returnPct > 0 ? GREEN : data.returnPct < 0 ? RED : PEACH
    const minutes = Number.parseInt(data.horizon, 10)
    const caption = i18n
      ? join(i18n.t('macro.card.return', { minutes }), data.priceOnly && i18n.t('macro.card.priceOnly'))
      : `PLXY return after ${String(minutes)} minutes${data.priceOnly ? ' · Price only' : ''}`
    const summary = i18n ? join(caption, value) : `PLXY ${value} after ${String(minutes)} minutes${data.priceOnly ? ' (price only)' : ''}.`
    return { title, value, caption, stamp, accent, summary }
  }
  if (data.schedulingStatus === 'delayed' || data.schedulingStatus === 'cancelled') {
    const delayed = data.schedulingStatus === 'delayed'
    const value = i18n?.t(delayed ? 'macro.delayed' : 'macro.cancelled') ?? (delayed ? 'Delayed' : 'Cancelled')
    const period = data.facts?.referencePeriod ?? ''
    const caption = i18n && period ? i18n.period(period) : data.referencePeriodLabel
    return { title, value, caption, stamp: '', accent: PEACH }
  }
  const count = data.eligiblePriceCount
  if (!data.scheduleOnly && data.medianAbs15mPct != null && Number.isFinite(data.medianAbs15mPct) && count > 0) {
    const magnitude = Math.abs(data.medianAbs15mPct)
    const tiny = magnitude > 0 && magnitude < 0.005
    const value = i18n ? (tiny ? '<' : '') + i18n.fmt.percent(tiny ? .01 : magnitude)
      : tiny ? '<0.01%' : `${magnitude.toFixed(2)}%`
    const caption = i18n?.t('macro.card.median', { count })
      ?? `Median absolute 15-minute PLXY move · ${String(count)} prior releases`
    const summary = i18n ? join(caption, value)
      : `The median absolute PLXY move after 15 minutes was ${value} across ${String(count)} prior releases.`
    return { title, value, caption, stamp, accent: PEACH, summary }
  }
  const start = utc(data.sessionWindow?.startAt, i18n?.fmt)
  const end = utc(data.sessionWindow?.endAt, i18n?.fmt)
  if (start && end) {
    const value = `${start.time}–${end.time}`
    const caption = i18n?.t('macro.card.window') ?? 'Decision window in UTC'
    return { title, value, caption, stamp: start.date, accent: PEACH, summary: i18n ? join(caption, value) : `Decision window ${value} UTC.` }
  }
  if (release) {
    const value = `${release.time} UTC`
    if (data.reactionUnavailable) {
      const caption = i18n?.t('macro.card.unavailable') ?? 'Past release · PLXY reaction unavailable'
      return { title, value, caption, stamp: release.date, accent: PEACH }
    }
    const caption = i18n?.t('macro.card.scheduled') ?? 'Scheduled release'
    return { title, value, caption, stamp: release.date, accent: PEACH, summary: caption + ' ' + value }
  }
  return {
    title, value: i18n?.t('macro.timePending') ?? 'Time pending',
    caption: i18n?.t('macro.card.pending') ?? 'Release time to be confirmed', stamp: '', accent: PEACH,
  }
}

function heading({ catalystKey: key }: Card, { t }: Messages) {
  switch (key) {
    case 'nfp': return t('macro.title.nfp')
    case 'ecb': return t('macro.event.ecb')
    default: return t(`macro.card.${key}`)
  }
}

function history(story: Extract<MacroCardStory, { type: 'history' }>, { t, fmt, locale }: Messages) {
  const { pattern, from, to, overlapCount, matched, total } = story
  const month = (ms: number) => fmt.date(new Date(ms), { month: 'short', year: 'numeric' })
  const range = month(from) + ' – ' + month(to)
  const count = t('macro.card.count', { matched, total })
  // Translators choose the line break for the narrow area beside the count.
  const lines = t(`macro.card.history.${pattern}`).split('\n')
  const basis = pattern === 'sessions' ? t('macro.card.sessionBasis') : t('macro.card.at', { minutes: 15 })
  const caption = join(basis, range)
  const note = overlapCount ? t('macro.card.overlaps', { count: overlapCount }) : undefined
  const summary = join(count, lines.join(locale === 'ja-JP' || locale === 'zh-CN' ? '' : ' '), caption)
  return { count, lines, caption, note, summary }
}

function breadth(story: Extract<MacroCardStory, { type: 'breadth' }>, { t }: Messages) {
  const up = story.directions.filter(d => d > 0).length
  const down = story.directions.filter(d => d < 0).length
  const statement = up === down ? t(up ? 'macro.card.mixed' : 'macro.card.flat')
    : t(up > down ? 'macro.card.rose' : 'macro.card.fell', { count: Math.max(up, down) })
  const name = story.tokyo ? t('macro.tokyoSession') : join('USD', t('macro.card.minutes', { minutes: 15 }))
  const legs = indexCurrencies.map((code, i) => (story.directions[i] > 0 ? '↑' : story.directions[i] < 0 ? '↓' : '–') + code)
  return { statement, name, summary: join(statement, name, legs.join(' ')) }
}

// The snapshot is JSON-serializable. Bind language only while rendering so
// opening, switching styles and exporting never mutate the published facts.
export function translatedStory(data: Card, story: MacroCardStory, i18n: Messages) {
  const { fmt, t } = i18n
  const { facts, catalystKey } = data
  const date = utc(facts?.at ?? data.effectiveAt, fmt)
  const when = join(date?.date, date && story.type === 'history' && data.effectiveAt && date.time + ' UTC')
  const { scaled } = i18n
  const title = heading(data, i18n)
  const actual = scaled(facts?.actual, catalystKey) ?? '—'
  const direction = facts?.direction
  const surprise = direction === 'zero' ? actual : facts?.delta == null ? '—'
    : scaled(Math.abs(facts.delta), catalystKey, { asDelta: true, signed: false }) ?? '—'
  const surpriseLabel = direction && direction !== 'unclassified' ? t(`macro.scenario.${direction}`) : ''
  const fact = surpriseLabel && join(surpriseLabel, surprise)
  const useFact = story.type === 'breadth' || story.type === 'session' || story.type === 'reversal'
  const headline = useFact ? join(title, fact) : title
  const companion = facts?.companion
  const note = story.note && (story.type === 'schedule' ? t('macro.card.unavailable') : companion
    ? join(t('macro.bea.pair'), t(facts.otherOverlap ? 'macro.bea.otherOverlap' : 'macro.bea.sharedMove'))
    : t('macro.card.overlap'))
  const text = (summary: string) => join(when, headline, summary, note)
  const base = { headline, note }
  const at = (minutes: number) => t('macro.card.at', { minutes })
  const minutes = (minutes: number) => t('macro.card.minutes', { minutes })

  // A joint release has two first prints and one price window. The
  // companion print is not a forecast and cannot imply a surprise.
  if (story.type === 'joint' || (story.type === 'move' && 'firstPrint' in story)) {
    if (!facts || !companion) return story
    const prices = catalystKey === 'pce'
    const peer = scaled(companion.actual, companion.catalyst) ?? '—'
    const leftLabel = t('macro.bea.pceLabel', { date: i18n.period(prices ? facts.referencePeriod : companion.referencePeriod, 'short') })
    const rightLabel = t('macro.bea.gdpLabel', { date: i18n.period(prices ? companion.referencePeriod : facts.referencePeriod) })
    const leftValue = prices ? actual : peer
    const rightValue = prices ? peer : actual
    if (story.type === 'joint') {
      const stage = companion.catalyst === 'gdp' ? companion.estimate : facts.gdpEstimate
      const headline = join(t('macro.bea.pair'), stage && t(`macro.bea.estimate.${stage}`))
      const note = t(story.reactionUnavailable ? 'macro.bea.jointUnavailable' : 'macro.bea.jointAvailable')
      return { ...story, headline, leftLabel, rightLabel, leftValue, rightValue, note,
        text: join(when, headline, leftLabel + ' ' + leftValue, rightLabel + ' ' + rightValue, note) }
    }
    const headline = t('macro.bea.sharedTitle')
    const firstPrintLabel = prices ? leftLabel : rightLabel
    const note = join((prices ? rightLabel : leftLabel) + ' ' + peer, facts.otherOverlap && t('macro.bea.otherOverlap'))
    const value = macroCardReturnText(story.returnPct, i18n)
    const period = data.kind === 'macro_recap' ? minutes(parseInt(data.horizon, 10)) : story.period
    return { ...story, headline, firstPrint: actual, firstPrintLabel, period, value, note,
      text: join(when, headline, firstPrintLabel + ' ' + actual, 'PLXY', period, value, note) }
  }
  switch (story.type) {
    case 'history': {
      const details = history(story, i18n)
      return { ...story, headline, ...details, text: join(when, headline, details.summary, details.note) }
    }
    case 'print': {
      const forecast = scaled(facts?.forecast, catalystKey) ?? '—'
      const leftLabel = t('macro.forecast')
      const rightLabel = t('macro.firstPrint')
      return { ...story, ...base, leftLabel, rightLabel, forecast, actual,
        text: text(join(leftLabel + ' ' + forecast, rightLabel + ' ' + actual)) }
    }
    case 'move': {
      const period = data.kind === 'macro_recap' ? minutes(parseInt(data.horizon, 10)) : t('macro.tokyoSession')
      const value = macroCardReturnText(story.returnPct, i18n)
      return { ...story, ...base, surprise, surpriseLabel, period, value, text: text(join(fact, 'PLXY', period, value)) }
    }
    case 'breadth': {
      const details = breadth(story, i18n)
      return { ...story, ...base, ...details, text: text(details.summary) }
    }
    case 'reversal':
    case 'session':
    case 'schedule': {
      if ('before' in story) {
        const count = (matched: number) => t('macro.card.count', { matched, total: 6 })
        const label = t('macro.card.currencies')
        const before = count(story.before)
        const after = count(story.after)
        return { ...story, ...base, label, left: minutes(1), right: minutes(15), first: before, last: after,
          text: text(join(label, minutes(1) + ' ' + before, minutes(15) + ' ' + after)) }
      }
      const schedule = story.type === 'schedule'
      const session = story.type === 'session'
      const leftLabel = schedule ? t('macro.card.tokyo') : session ? t('macro.card.plxyTokyo') : at(15)
      const rightLabel = schedule ? t('macro.card.conference') : session ? t('macro.card.presser') : at(60)
      const leftValue = schedule ? story.leftValue : macroCardReturnText(story.returns[0], i18n)
      const rightValue = schedule ? story.rightValue : macroCardReturnText(story.returns[1], i18n)
      return { ...story, ...base, leftLabel, rightLabel, leftValue, rightValue,
        text: text(join(leftLabel + ' ' + leftValue, rightLabel + ' ' + rightValue)) }
    }
  }
}
