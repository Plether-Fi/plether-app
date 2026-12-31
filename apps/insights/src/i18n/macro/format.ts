import type { english, Translate } from '..'
import { evidenceType, type ReleasePath } from '../../macro/desk/analysis'
import { legacyValue } from '../../macro/desk/legacyValue'
import type {
  MacroCatalyst,
  MacroCatalystKey,
  MacroManifestEventSummary,
  MacroSeriesReleaseRow,
  MacroStatementPresserOutcome,
  MacroSurpriseDirection,
  MacroRangeBasis,
  MacroWindowMetrics,
  MacroSessionWindow,
} from '../../macro/types'
import type { bojTopics } from '../../macro/boj'
import type { statementTopics } from '../../macro/fomc'
import type { ecbTopics } from '../../macro/ecb'
import type messages from './en.json'
import { labels } from './options'

type Scale = Pick<MacroCatalyst, 'decimalScale' | 'unitShort' | 'valueDisplayMode'>
type Message = keyof typeof messages
export type Segment = keyof typeof labels | number

// Short summaries in the manifest and older snapshots carry only canonical
// publisher strings. Their schema is fixed even when the reader changes locale.
function scaleFor(key: MacroCatalystKey): Scale {
  if (key === 'nfp') return { decimalScale: 0, unitShort: 'k' }
  if (key === 'gdp' || key === 'cpi' || key === 'ppi' || key === 'pce') return { decimalScale: 1, unitShort: '%' }
  return { decimalScale: 2, unitShort: '%', valueDisplayMode: 'rate_pct_from_bps' }
}

export function macroFormatters(fmt: typeof english.fmt, t: Translate<Message>) {
  const { number, ltr } = fmt
  const decimal = (n: number, precision = 0) => fmt.decimal(n, precision).replace('-', '−')
  const sign = (n: number) => (n > 0 ? '+' : n < 0 ? '−' : '')
  const pct = (n: number, digits = 2, signed = false) => fmt.percent(n, digits, signed).replace('-', '−')
  const points = (n: number, precision = 1, signed = true) =>
    ltr(
      t('macro.units.pp', {
        value: (signed && n > 0 ? '+' : '') + decimal(n, precision),
      }),
    )

  // Preserve the publisher's sub-precision marker, including its direction.
  function percent(n: number, digits = 3, signed = false) {
    const unit = 10 ** -digits
    const magnitude = Math.abs(n)
    const tiny = magnitude > 0 && magnitude < unit / 2
    return ltr((signed ? sign(n) : '') + (tiny ? '<' : '') + pct(tiny ? unit : magnitude, digits))
  }

  function signedPct(n: number | null | undefined, digits = 2) {
    if (n == null || !Number.isFinite(n)) return '—'
    return pct(Math.abs(n) < 0.5 * 10 ** -digits ? 0 : n, digits, true)
  }

  function basisPoints(value: number) {
    const size = Math.abs(value)
    return ltr(sign(value) + (size > 0 && size < 0.005 ? '<' + decimal(0.01, 2) : decimal(size, 2)))
  }

  function scaled(
    value: number | null | undefined,
    spec: Scale | MacroCatalystKey,
    { signed = true, asDelta, shortBp }: { signed?: boolean; asDelta?: boolean; shortBp?: boolean } = {},
  ) {
    if (value == null || !Number.isSafeInteger(value)) return null
    const scale = typeof spec === 'string' ? scaleFor(spec) : spec
    const rate = scale.valueDisplayMode === 'rate_pct_from_bps'
    const prefix = signed || value < 0 ? sign(value) : ''
    if (rate && asDelta) {
      return ltr(t(shortBp ? 'macro.units.bp' : 'macro.units.bps', { value: prefix + number(Math.abs(value)) }))
    }
    const digits = rate ? 2 : scale.decimalScale
    const absolute = Math.abs(value)
      .toString()
      .padStart(digits + 1, '0')
    const fraction = digits ? absolute.slice(-digits) : ''
    const whole = BigInt(digits ? absolute.slice(0, -digits) : absolute)
    const isPercent = scale.unitShort === '%' && !asDelta
    const display =
      (rate && value > 0 ? '' : prefix) +
      fmt.fixed({ whole, fraction, sign: '' }, isPercent ? 'percent' : 'decimal', !digits)
    if (scale.unitShort === 'k') return ltr(t('macro.units.jobs', { value: display }))
    if (isPercent) return ltr(display)
    if (scale.unitShort === '%') return ltr(t('macro.units.pp', { value: display }))
    return ltr(display + scale.unitShort)
  }

  function evidenceKind(data: MacroWindowMetrics | MacroSeriesReleaseRow) {
    if ('quality' in data) return evidenceType(data)
    if (data.aggregateQuality === 'unavailable') return 'unavailable'
    if (data.sourceType === 'pyth_reconstructed') return 'reconstructed'
    return data.aggregateQuality === 'legacy_sampled' ? 'sampled' : data.aggregateQuality
  }

  function evidence(data: MacroWindowMetrics | MacroSeriesReleaseRow) {
    const kind = evidenceKind(data)
    return t(`macro.evidence.${kind === 'mixed' ? 'sampled' : kind}`)
  }

  // The secondary press-conference window predates the structured quality field.
  function conferenceEvidence(row: MacroSeriesReleaseRow) {
    switch (row.context?.conference?.evidenceLabel) {
      case 'Observed Pyth basket':
        return t('macro.evidence.observed')
      case 'Reconstructed PLXY · minute closes':
        return t('macro.evidence.reconstructed')
      case 'Sampled history':
        return t('macro.evidence.sampled')
      case 'Price data unavailable':
        return t('macro.evidence.unavailable')
      default:
        return t('macro.unavailable')
    }
  }

  function evidenceCounts(paths: ReleasePath[]) {
    const counts = new Map<ReturnType<typeof evidenceType>, number>()
    for (const { row } of paths) {
      const kind = evidenceType(row)
      counts.set(kind, (counts.get(kind) ?? 0) + 1)
    }
    return Array.from(counts, ([kind, count]) => t(`macro.evidenceCount.${kind}`, { count })).join(' · ')
  }

  function manifestValue(text: string | null, catalyst: MacroCatalystKey) {
    const scale = scaleFor(catalyst)
    return scaled(legacyValue(text, scale), scale)
  }

  // Some older reports have an unsigned unemployment rate or a signed
  // monthly change only as a secondary fact. Never parse editorial sentences.
  function secondaryValue(value: string) {
    const match = /^([+−-]?)(\d{1,15})\.(\d{1,8})%$/.exec(value)
    if (!match) return null
    const [, prefix, whole, fraction] = match
    return ltr(
      fmt.fixed({ whole: BigInt(whole), fraction, sign: prefix.replace('−', '-') }, 'percent').replace('-', '−'),
    )
  }

  function releaseValue(row: MacroSeriesReleaseRow, field: 'actual' | 'forecast' = 'actual') {
    if (row.context) return scaled(row.context[field], row.catalyst)
    return manifestValue(field === 'actual' ? row.firstActualText : row.consensusText, row.catalyst)
  }

  function surprise(key: MacroCatalystKey, direction: MacroSurpriseDirection) {
    if (direction === 'unclassified') return t('macro.unclassified')
    const group = key === 'nfp' || key === 'gdp' ? 'payrolls' : key === 'cpi' || key === 'ppi' || key === 'pce' ? 'inflation' : 'policy'
    return t(`macro.${group}.${direction}`)
  }

  function dateLabel(iso: string, year = false) {
    return fmt.date(new Date(iso), { day: 'numeric', month: 'short', year: year ? 'numeric' : undefined })
  }

  function dayMonth(iso: string) {
    const parts = fmt.dateParts(new Date(iso), { day: '2-digit', month: 'short' })
    return {
      day: parts.find(p => p.type === 'day')?.value ?? '',
      // A standalone month keeps locale-specific labels such as 3月, 3월 or Tháng 3.
      month: fmt.date(new Date(iso), { month: 'short' }),
    }
  }

  function timeLabel(iso: string) {
    return fmt.date(new Date(iso), { hour: '2-digit', minute: '2-digit', hourCycle: 'h23' })
  }

  function tokyoSession(session: MacroSessionWindow) {
    const clock = (iso: string) =>
      fmt.date(new Date(iso), {
        hour: '2-digit',
        minute: '2-digit',
        hourCycle: 'h23',
        timeZone: 'Asia/Tokyo',
      })
    return t('macro.tokyoSessionTime', { start: clock(session.startAt), end: clock(session.endAt) })
  }

  function scheduleLabel(event: MacroManifestEventSummary) {
    if (event.effectiveAt) return timeLabel(event.effectiveAt)
    const session = event.sessionWindow
    return session ? ltr(timeLabel(session.startAt) + '–' + timeLabel(session.endAt)) : t('macro.timePending')
  }

  function period(value: string, style: 'long' | 'short' = 'long') {
    if (/^\d{4}-Q[1-4]$/.test(value)) {
      return t('macro.bea.quarterDate', { year: value.slice(0, 4), quarter: value.slice(-1) })
    }
    if (!/^\d{4}-(0[1-9]|1[0-2])$/.test(value)) return value
    return fmt.date(new Date(value + '-01T00:00:00Z'), { month: style, year: 'numeric' }, 'en-US')
  }

  function minute(n: number, origin = t('macro.pre')) {
    if (n === 0) return origin
    return ltr(t('macro.units.minute', { value: sign(n) + number(Math.abs(n)) }))
  }

  function currency(value: number, code: 'EUR' | 'USD', digits: number) {
    return ltr(
      number(value, {
        style: 'currency',
        currency: code,
        maximumFractionDigits: digits,
        minimumFractionDigits: digits,
      }),
    )
  }

  return {
    number,
    decimal,
    pct,
    percent,
    points,
    basisPoints,
    currency,
    scaled,
    releaseValue,
    manifestValue,
    secondaryValue,
    dateLabel,
    dayMonth,
    timeLabel,
    tokyoSession,
    scheduleLabel,
    period,
    minute,
    surprise,
    signedPct,
    evidence,
    conferenceEvidence,
    evidenceCounts,
    basis: (key: MacroRangeBasis) => t(`macro.basis.${key}`),
    disclosure: (data: MacroWindowMetrics) => t(`macro.disclosure.${evidenceKind(data)}`),
    bojTopics: {
      decision: t('macro.bojTopics.decision'),
      activity: t('macro.bojTopics.activity'),
      prices: t('macro.bojTopics.prices'),
      wages: t('macro.bojTopics.wages'),
      risks: t('macro.bojTopics.risks'),
      guidance: t('macro.bojTopics.guidance'),
      operations: t('macro.bojTopics.operations'),
    } satisfies Record<keyof typeof bojTopics, string>,
    statementTopics: {
      growth: t('macro.statementTopics.growth'),
      jobs: t('macro.statementTopics.jobs'),
      inflation: t('macro.statementTopics.inflation'),
      risks: t('macro.statementTopics.risks'),
      guidance: t('macro.statementTopics.guidance'),
      reserves: t('macro.statementTopics.reserves'),
    } satisfies Record<keyof typeof statementTopics, string>,
    ecbTopics: {
      decision: t('macro.ecbTopics.decision'),
      inflation: t('macro.ecbTopics.inflation'),
      growth: t('macro.ecbTopics.growth'),
      risks: t('macro.ecbTopics.risks'),
      guidance: t('macro.ecbTopics.guidance'),
      purchases: t('macro.ecbTopics.purchases'),
      protection: t('macro.ecbTopics.protection'),
    } satisfies Record<keyof typeof ecbTopics, string>,
    shortTitle: ({ key }: MacroCatalyst) => t(`macro.short.${key}`),
    eventTitle: ({ key }: MacroCatalyst) => t(`macro.event.${key}`),
    outcome: (key: MacroStatementPresserOutcome) => t(`macro.outcome.${key}`),
    option: (key: Segment) => (typeof key === 'number' ? minute(key) : t(labels[key])),
    policyRate: (bp: number) => pct(bp / 100),
    rateChange: (bp: number) =>
      bp === 0 ? t('macro.hold') : ltr(t('macro.units.bp', { value: sign(bp) + number(Math.abs(bp)) })),
    forecastRate: (tenths: number) => pct(tenths / 10, 1),
    forecastChange: (a: number, b: number) => points((b - a) / 10),
    tradeLabel: (testnet: boolean) => t(testnet ? 'macro.tradeTest' : 'macro.trade'),
  }
}
