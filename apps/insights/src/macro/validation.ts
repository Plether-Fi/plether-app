import { isDeepStrictEqual } from 'node:util'
import { matchesBojEvent, validBojPrior } from './bojValidation.ts'
import { alignBojSession } from './bojWindow.ts'
import { isMinuteAlignedIso, parseBigIntStrict } from './math.ts'
import { matchesEcbEvent, validEcbPrior } from './ecbValidation.ts'
import { validFomcPrior } from './fomcValidation.ts'
import { estimates, isBeaReport, windowSlug, type BeaReport } from './bea.ts'
import { beaHistoryIssue, matchesBeaEvent, quarterPattern } from './beaValidation.ts'
import { revisionSeries, type RevisionId } from './ppi.ts'
import type { PpiReport } from './report.ts'
import { reportIssue, validCpiIndexes } from './reportValidation.ts'
import type {
  MacroCatalyst,
  MacroCatalystsCatalog,
  MacroEventRecord,
  MacroEventsCatalog,
  MacroMinuteCandle,
  MacroNetworkTarget,
  MacroWindowFile,
  MacroWindowPart,
} from './types.ts'

export interface MacroValidationIssue {
  severity: 'error' | 'warning'
  code: string
  path: string
  message: string
}

const SLUG_PATTERN = /^[a-z0-9]+(?:-[a-z0-9]+)*$/
const PERIOD_PATTERN = /^\d{4}-(?:0[1-9]|1[0-2])$/
const VALID_STATUSES = new Set(['scheduled', 'released', 'delayed', 'rescheduled', 'cancelled'])
const VALID_QUALITIES = new Set(['observed', 'legacy_sampled', 'mixed'])
const VALID_SOURCE_TYPES = new Set(['published_candles', 'pyth_reconstructed'])
const VALID_CATALYST_KEYS = new Set(['nfp', 'cpi', 'ppi', 'pce', 'gdp', 'fomc', 'ecb', 'boj'])
const VALID_CURRENCIES = new Set(['USD', 'EUR', 'JPY'])
const VALID_CATEGORIES = new Set(['data_release', 'central_bank'])
const VALID_IMPORTANCES = new Set(['tier1', 'tier2'])
const VALID_VALUE_DISPLAY_MODES = new Set(['signed_change', 'rate_pct_from_bps'])
const VALID_EXPECTATION_METHODS = new Set(['economist_survey', 'cme_fedwatch', 'ois_modal'])
const VALID_TIMING_PRECISIONS = new Set(['confirmed_minute', 'tentative', 'day_only'])
const VALID_MARKER_KINDS = new Set(['press_conference', 'statement', 'overlap'])

const APPROVED_SOURCE_HOSTS = new Set([
  'www.bls.gov',
  'bls.gov',
  'fred.stlouisfed.org',
  'www.federalreserve.gov',
  'federalreserve.gov',
  'www.ecb.europa.eu',
  'ecb.europa.eu',
  'www.boj.or.jp',
  'boj.or.jp',
  'www.bea.gov',
  'www.census.gov',
  'app.plether.com',
  'app.sepolia.plether.com',
  'insights.plether.com',
  'insights.sepolia.plether.com',
  'www.reuters.com',
  'www.bloomberg.com',
  'www.wsj.com',
  'www.cmegroup.com',
  'cmegroup.com',
  'www.clevelandfed.org',
  'www.philadelphiafed.org',
])

export function isApprovedHttpsSourceUrl(raw: unknown): boolean {
  if (typeof raw !== 'string' || raw.trim() !== raw || raw.length === 0) return false
  try {
    const parsed = new URL(raw)
    if (parsed.protocol !== 'https:') return false
    if (parsed.username !== '' || parsed.password !== '') return false
    return APPROVED_SOURCE_HOSTS.has(parsed.hostname.toLowerCase())
  } catch {
    return false
  }
}

export function isValidIsoTimestamp(raw: unknown): raw is string {
  if (typeof raw !== 'string' || raw.trim() !== raw) return false
  if (!/^\d{4}-\d{2}-\d{2}T\d{2}:\d{2}:\d{2}(?:\.\d{3})?Z$/.test(raw)) return false
  return Number.isFinite(Date.parse(raw))
}

export function validateCatalystsCatalog(catalog: MacroCatalystsCatalog): MacroValidationIssue[] {
  const issues: MacroValidationIssue[] = []
  if ((catalog.schemaVersion as number) !== 1) {
    issues.push({
      severity: 'error',
      code: 'invalid_schema_version',
      path: 'catalysts.schemaVersion',
      message: 'Catalysts catalog schemaVersion must be 1.',
    })
  }
  const requiredReserved = new Set<string>(['methodology', ...catalog.catalysts.map((c) => c.key)])
  for (const key of requiredReserved) {
    if (!catalog.reservedSlugs.includes(key)) {
      issues.push({
        severity: 'error',
        code: 'missing_reserved_slug',
        path: 'catalysts.reservedSlugs',
        message: `Reserved slug "${key}" must be declared in catalysts.json.`,
      })
    }
  }
  const seenKeys = new Set<string>()
  for (let i = 0; i < catalog.catalysts.length; i += 1) {
    const c = catalog.catalysts[i]
    const p = `catalysts[${String(i)}]`
    if (!VALID_CATALYST_KEYS.has(c.key)) {
      issues.push({
        severity: 'error',
        code: 'invalid_catalyst_key',
        path: `${p}.key`,
        message: `Unsupported catalyst key "${c.key}".`,
      })
    }
    if (seenKeys.has(c.key)) {
      issues.push({
        severity: 'error',
        code: 'duplicate_catalyst_key',
        path: `${p}.key`,
        message: `Duplicate catalyst key "${c.key}".`,
      })
    }
    seenKeys.add(c.key)
    if (!VALID_CURRENCIES.has(c.currency)) {
      issues.push({
        severity: 'error',
        code: 'invalid_catalyst_currency',
        path: `${p}.currency`,
        message: `Unsupported currency "${c.currency}" for ${c.key}.`,
      })
    }
    if (c.category !== undefined && !VALID_CATEGORIES.has(c.category)) {
      issues.push({
        severity: 'error',
        code: 'invalid_catalyst_category',
        path: `${p}.category`,
        message: `Unsupported category "${c.category}" for ${c.key}.`,
      })
    }
    if (c.importance !== undefined && !VALID_IMPORTANCES.has(c.importance)) {
      issues.push({
        severity: 'error',
        code: 'invalid_catalyst_importance',
        path: `${p}.importance`,
        message: `Unsupported importance "${c.importance}" for ${c.key}.`,
      })
    }
    if (c.valueDisplayMode !== undefined && !VALID_VALUE_DISPLAY_MODES.has(c.valueDisplayMode)) {
      issues.push({
        severity: 'error',
        code: 'invalid_value_display_mode',
        path: `${p}.valueDisplayMode`,
        message: `Unsupported valueDisplayMode "${c.valueDisplayMode}" for ${c.key}.`,
      })
    }
    if (c.expectationMethod !== undefined && !VALID_EXPECTATION_METHODS.has(c.expectationMethod)) {
      issues.push({
        severity: 'error',
        code: 'invalid_expectation_method',
        path: `${p}.expectationMethod`,
        message: `Unsupported expectationMethod "${c.expectationMethod}" for ${c.key}.`,
      })
    }
    const postMinutes = c.windowPostMinutes as number | undefined
    if (postMinutes !== undefined && postMinutes !== 60 && postMinutes !== 90) {
      issues.push({
        severity: 'error',
        code: 'invalid_window_post_minutes',
        path: `${p}.windowPostMinutes`,
        message: `windowPostMinutes must be 60 or 90 for ${c.key}.`,
      })
    }
    const cohortMonths = c.defaultCohortMonths as number | undefined
    if (cohortMonths !== undefined && cohortMonths !== 12 && cohortMonths !== 24 && cohortMonths !== 36) {
      issues.push({
        severity: 'error',
        code: 'invalid_default_cohort_months',
        path: `${p}.defaultCohortMonths`,
        message: `defaultCohortMonths must be 12, 24, or 36 for ${c.key}.`,
      })
    }
    if (!Number.isSafeInteger(c.decimalScale) || c.decimalScale < 0 || c.decimalScale > 6) {
      issues.push({
        severity: 'error',
        code: 'invalid_decimal_scale',
        path: `${p}.decimalScale`,
        message: `Invalid decimalScale for ${c.key}.`,
      })
    }
    if (!isApprovedHttpsSourceUrl(c.officialScheduleUrl)) {
      issues.push({
        severity: 'error',
        code: 'unapproved_source_url',
        path: `${p}.officialScheduleUrl`,
        message: `Unapproved officialScheduleUrl for ${c.key}: ${c.officialScheduleUrl}`,
      })
    }
    if (!isApprovedHttpsSourceUrl(c.archiveUrl)) {
      issues.push({
        severity: 'error',
        code: 'unapproved_source_url',
        path: `${p}.archiveUrl`,
        message: `Unapproved archiveUrl for ${c.key}: ${c.archiveUrl}`,
      })
    }
  }
  return issues
}

export function validateWindowFile(
  win: MacroWindowFile,
  event: MacroEventRecord,
  expectedBasket: { seriesId: string; configurationHash: string; displayPriceCap: string },
  options?: { catalyst?: MacroCatalyst; windowPart?: MacroWindowPart },
): MacroValidationIssue[] {
  const issues: MacroValidationIssue[] = []
  const windowPart: MacroWindowPart = options?.windowPart ?? win.windowPart ?? 'decision'
  const prefix =
    windowPart === 'press_conference'
      ? `windows/${win.slug}/presser-${String(win.revision)}.json`
      : `windows/${win.slug}/${String(win.revision)}.json`

  if (win.slug !== windowSlug(event)) {
    issues.push({
      severity: 'error',
      code: 'window_slug_mismatch',
      path: prefix,
      message: `Window slug "${win.slug}" does not match event "${event.slug}".`,
    })
  }
  if (!Number.isSafeInteger(win.revision) || win.revision < 1) {
    issues.push({
      severity: 'error',
      code: 'invalid_window_revision',
      path: `${prefix}.revision`,
      message: 'Window revision must be a positive integer.',
    })
  }
  if ((win.intervalSeconds as number) !== 60) {
    issues.push({
      severity: 'error',
      code: 'invalid_interval',
      path: `${prefix}.intervalSeconds`,
      message: 'Macro window intervalSeconds must be 60.',
    })
  }
  if (!VALID_SOURCE_TYPES.has(win.sourceType)) {
    issues.push({
      severity: 'error',
      code: 'invalid_source_type',
      path: `${prefix}.sourceType`,
      message: `Invalid sourceType "${win.sourceType}".`,
    })
  }

  let isRawSessionWindow = false
  let anchorSec: number | null = null

  if (windowPart === 'press_conference') {
    const pcw = event.pressConferenceWindow
    if (!pcw) {
      issues.push({
        severity: 'error',
        code: 'missing_press_conference_window_spec',
        path: prefix,
        message: `Event "${event.slug}" has a press conference window archive without pressConferenceWindow metadata.`,
      })
    } else {
      const expectedStart = Math.floor(Date.parse(pcw.startAt) / 1000)
      const expectedEnd = Math.floor(Date.parse(pcw.endAt) / 1000)
      const expectedScheduled = Math.floor(Date.parse(pcw.scheduledAt) / 1000)
      anchorSec = expectedScheduled
      if (!isValidIsoTimestamp(win.effectiveAt) || win.effectiveAt !== pcw.scheduledAt) {
        issues.push({
          severity: 'error',
          code: 'window_effective_time_mismatch',
          path: `${prefix}.effectiveAt`,
          message: `Press conference window effectiveAt "${String(win.effectiveAt)}" must match pressConferenceWindow.scheduledAt "${pcw.scheduledAt}".`,
        })
      }
      if (win.windowStart !== expectedStart || win.windowEnd !== expectedEnd) {
        issues.push({
          severity: 'error',
          code: 'invalid_window_bounds',
          path: prefix,
          message: `Press conference window bounds [${String(win.windowStart)}, ${String(win.windowEnd)}) must equal [${String(expectedStart)}, ${String(expectedEnd)}).`,
        })
      }
    }
  } else if (event.timingPrecision === 'day_only' && event.effectiveAt === null) {
    isRawSessionWindow = true
    const sw = event.sessionWindow
    if (win.effectiveAt !== null) {
      issues.push({
        severity: 'error',
        code: 'window_effective_time_mismatch',
        path: `${prefix}.effectiveAt`,
        message: `day_only session window "${win.slug}" must have effectiveAt=null when no verified release timestamp exists.`,
      })
    }
    if (!sw) {
      issues.push({
        severity: 'error',
        code: 'missing_session_window_spec',
        path: prefix,
        message: `day_only event "${event.slug}" requires sessionWindow bounds for its decision archive.`,
      })
    } else {
      const expectedStart = Math.floor(Date.parse(sw.startAt) / 1000)
      const expectedEnd = Math.floor(Date.parse(sw.endAt) / 1000)
      if (win.windowStart !== expectedStart || win.windowEnd !== expectedEnd) {
        issues.push({
          severity: 'error',
          code: 'invalid_window_bounds',
          path: prefix,
          message: `Session window bounds [${String(win.windowStart)}, ${String(win.windowEnd)}) must equal [${String(expectedStart)}, ${String(expectedEnd)}).`,
        })
      }
    }
  } else {
    if (!isValidIsoTimestamp(win.effectiveAt) || (event.effectiveAt && win.effectiveAt !== event.effectiveAt)) {
      issues.push({
        severity: 'error',
        code: 'window_effective_time_mismatch',
        path: `${prefix}.effectiveAt`,
        message: `Window effectiveAt "${String(win.effectiveAt)}" does not match event effectiveAt "${String(event.effectiveAt)}".`,
      })
    }
    const tSec = win.effectiveAt ? Math.floor(Date.parse(win.effectiveAt) / 1000) : Number.NaN
    anchorSec = Number.isFinite(tSec) ? tSec : null
    const postSeconds = (options?.catalyst?.windowPostMinutes ?? 60) * 60
    if (Number.isFinite(tSec) && (win.windowStart !== tSec - 960 || win.windowEnd !== tSec + postSeconds)) {
      issues.push({
        severity: 'error',
        code: 'invalid_window_bounds',
        path: prefix,
        message: `Window bounds [${String(win.windowStart)}, ${String(win.windowEnd)}) must equal [T-960, T+${String(postSeconds)}).`,
      })
    }
  }
  const cap = parseBigIntStrict(win.displayPriceCap)
  if (cap == null || cap <= 0n) {
    issues.push({
      severity: 'error',
      code: 'invalid_display_cap',
      path: `${prefix}.displayPriceCap`,
      message: 'displayPriceCap must be a positive integer string.',
    })
  }
  if (!/^sha256:[0-9a-f]{64}$/.test(win.inputDigest)) {
    issues.push({
      severity: 'error',
      code: 'invalid_input_digest',
      path: `${prefix}.inputDigest`,
      message: 'inputDigest must be a sha256:<64-hex> digest.',
    })
  }
  if (
    win.seriesId !== expectedBasket.seriesId ||
    win.configurationHash !== expectedBasket.configurationHash ||
    win.displayPriceCap !== expectedBasket.displayPriceCap
  ) {
    issues.push({
      severity: 'warning',
      code: 'window_basket_mismatch',
      path: prefix,
      message: `Window basket metadata differs from expected active basket (${expectedBasket.seriesId}); event will be excluded from active cohort comparisons.`,
    })
  }

  const seenTimestamps = new Set<number>()
  let prevTs = -Infinity
  for (let i = 0; i < win.candles.length; i += 1) {
    const c: MacroMinuteCandle = win.candles[i]
    if (c.timestamp % 60 !== 0) {
      issues.push({
        severity: 'error',
        code: 'unaligned_candle_timestamp',
        path: `${prefix}.candles[${String(i)}]`,
        message: `Candle timestamp ${String(c.timestamp)} is not minute-aligned.`,
      })
    }
    if (c.timestamp < win.windowStart || c.timestamp >= win.windowEnd) {
      issues.push({
        severity: 'error',
        code: 'out_of_bounds_candle',
        path: `${prefix}.candles[${String(i)}]`,
        message: `Candle timestamp ${String(c.timestamp)} is outside [${String(win.windowStart)}, ${String(win.windowEnd)}).`,
      })
    }
    if (seenTimestamps.has(c.timestamp) || c.timestamp <= prevTs) {
      issues.push({
        severity: 'error',
        code: 'duplicate_or_unsorted_candle',
        path: `${prefix}.candles[${String(i)}]`,
        message: `Duplicate or out-of-order timestamp ${String(c.timestamp)}.`,
      })
    }
    seenTimestamps.add(c.timestamp)
    prevTs = c.timestamp

    const expectedOffset = isRawSessionWindow
      ? Math.round((c.timestamp - win.windowStart) / 60)
      : anchorSec !== null
        ? Math.round((c.timestamp + 60 - anchorSec) / 60)
        : c.offsetMinutes
    if (c.offsetMinutes !== expectedOffset) {
      issues.push({
        severity: 'error',
        code: 'offset_mismatch',
        path: `${prefix}.candles[${String(i)}]`,
        message: `offsetMinutes ${String(c.offsetMinutes)} != expected ${String(expectedOffset)}.`,
      })
    }
    if (!VALID_QUALITIES.has(c.quality)) {
      issues.push({
        severity: 'error',
        code: 'invalid_candle_quality',
        path: `${prefix}.candles[${String(i)}]`,
        message: `Invalid quality "${c.quality}".`,
      })
    }
    if (!Number.isSafeInteger(c.sampleCount) || c.sampleCount < 0) {
      issues.push({
        severity: 'error',
        code: 'invalid_sample_count',
        path: `${prefix}.candles[${String(i)}]`,
        message: `Invalid sampleCount ${String(c.sampleCount)}.`,
      })
    }
    if (cap != null) {
      for (const field of ['rawOpenPrice', 'rawHighPrice', 'rawLowPrice', 'rawClosePrice'] as const) {
        const val = parseBigIntStrict(c[field])
        if (val == null || val <= 0n || val >= cap) {
          issues.push({
            severity: 'error',
            code: 'malformed_candle_price',
            path: `${prefix}.candles[${String(i)}].${field}`,
            message: `Invalid raw price "${c[field]}".`,
          })
        }
      }
    }
    if (c.priceComplete && win.finalizedThrough !== null && c.timestamp + 60 > win.finalizedThrough) {
      issues.push({
        severity: 'error',
        code: 'unfinalized_candle_in_archive',
        path: `${prefix}.candles[${String(i)}]`,
        message: `Archived candle ending at ${String(c.timestamp + 60)} exceeds finalizedThrough ${String(win.finalizedThrough)}.`,
      })
    }
  }

  return issues
}

export interface ValidateCatalogOptions {
  targetNetwork?: MacroNetworkTarget
  nowIso?: string
}

// Compare the previous columns of Table A with the actual dated edition.
// The first local report, or a gap in coverage, can reference an external archive.
function ppiEditionIssue(current: PpiReport, previous: PpiReport): string | null {
  const source = current.previousRelease
  if (source.referencePeriod > previous.referencePeriod) return null
  if (source.referencePeriod !== previous.referencePeriod || Date.parse(source.publishedAt) !== Date.parse(previous.publishedAt)) {
    return 'Previous PPI edition does not match the archived publication for ' + previous.referencePeriod + '.'
  }
  for (const { period, before } of current.revisions) {
    if (before === 'first_published') continue
    const earlier = previous.revisions.find(row => row.period === period)
    for (const key of Object.keys(revisionSeries) as RevisionId[]) {
      const expected = period === previous.referencePeriod
        ? key === 'headline' ? previous.headline : previous.finalDemand[key].monthly
        : earlier?.after[key]
      if (before[key] !== expected) return 'Previous Table A differs from the archive for ' + period + ' (' + key + ').'
    }
  }
  return null
}

export function validateMacroCatalog(
  catalystsCatalog: MacroCatalystsCatalog,
  eventsCatalog: MacroEventsCatalog,
  windowsByKey: ReadonlyMap<string, MacroWindowFile>,
  options: ValidateCatalogOptions = {},
): MacroValidationIssue[] {
  const issues: MacroValidationIssue[] = []
  issues.push(...validateCatalystsCatalog(catalystsCatalog))

  const catalystByKey = new Map<string, MacroCatalyst>(
    catalystsCatalog.catalysts.map((c) => [c.key, c]),
  )
  const reserved = new Set([...catalystsCatalog.reservedSlugs, 'risk-scanner'])
  const asOfMs = Date.parse(options.nowIso ?? eventsCatalog.asOf)

  if ((eventsCatalog.schemaVersion as number) !== 1) {
    issues.push({
      severity: 'error',
      code: 'invalid_schema_version',
      path: 'events.schemaVersion',
      message: 'Events catalog schemaVersion must be 1.',
    })
  }
  if (!isValidIsoTimestamp(eventsCatalog.asOf)) {
    issues.push({
      severity: 'error',
      code: 'invalid_as_of',
      path: 'events.asOf',
      message: 'events.asOf must be a valid UTC ISO timestamp.',
    })
  }

  if (eventsCatalog.cpiIndexes !== undefined && !validCpiIndexes(eventsCatalog.cpiIndexes, eventsCatalog.asOf)) {
    issues.push({ severity: 'error', code: 'invalid_cpi_indexes', path: 'events.cpiIndexes',
      message: 'CPI trends require dated, verified, positive index levels for prior months.' })
  }
  const targetNetwork = options.targetNetwork ?? eventsCatalog.network
  const baseline = eventsCatalog.fomcBaseline
  const earliestFed = eventsCatalog.events.flatMap(e =>
    e.catalyst === 'fomc' && e.published && e.effectiveAt ? [e.effectiveAt] : []).sort().at(0)
  if (baseline !== undefined && !validFomcPrior(baseline, earliestFed ?? eventsCatalog.asOf, eventsCatalog.asOf)) {
    issues.push({ severity: 'error', code: 'invalid_fomc_baseline', path: 'events.fomcBaseline',
      message: 'The statement and SEP baseline must predate the first FOMC meeting.' })
  }
  const meetings = (key: 'ecb' | 'boj') => eventsCatalog.events.filter(e => e.catalyst === key && e.published && e.effectiveAt &&
    e.schedulingStatus !== 'cancelled' && (e.network === 'all' || e.network === targetNetwork))
    .sort((a, b) => Date.parse(a.effectiveAt ?? '') - Date.parse(b.effectiveAt ?? ''))
  const ecbMeetings = meetings('ecb')
  const bojMeetings = meetings('boj')
  const bojBaseline = eventsCatalog.bojBaseline
  if (bojBaseline !== undefined && !validBojPrior(bojBaseline, bojMeetings[0]?.effectiveAt ?? eventsCatalog.asOf, eventsCatalog.asOf)) {
    issues.push({ severity: 'error', code: 'invalid_boj_baseline', path: 'events.bojBaseline',
      message: 'The BoJ statement and Outlook baseline must predate the first meeting.' })
  }
  const ecbBaseline = eventsCatalog.ecbBaseline
  if (ecbBaseline !== undefined && !validEcbPrior(ecbBaseline, ecbMeetings[0]?.effectiveAt ?? eventsCatalog.asOf, eventsCatalog.asOf)) {
    issues.push({ severity: 'error', code: 'invalid_ecb_baseline', path: 'events.ecbBaseline',
      message: 'The ECB statement and projection baseline must predate the first meeting.' })
  }
  const beaEditions: { report: BeaReport; path: string }[] = []
  const ppiEditions: { report: PpiReport; path: string }[] = []
  const seenSlugs = new Set<string>()
  const eventBySlug = new Map<string, MacroEventRecord>()
  for (const e of eventsCatalog.events) {
    eventBySlug.set(e.slug, e)
  }

  for (let i = 0; i < eventsCatalog.events.length; i += 1) {
    const e = eventsCatalog.events[i]
    const p = `events[${String(i)}](${e.slug})`

    if (!SLUG_PATTERN.test(e.slug)) {
      issues.push({
        severity: 'error',
        code: 'invalid_slug',
        path: `${p}.slug`,
        message: `Slug "${e.slug}" must be lowercase kebab-case.`,
      })
    }
    if (reserved.has(e.slug)) {
      issues.push({
        severity: 'error',
        code: 'reserved_slug_collision',
        path: `${p}.slug`,
        message: `Event slug "${e.slug}" collides with a reserved route key.`,
      })
    }
    if (seenSlugs.has(e.slug)) {
      issues.push({
        severity: 'error',
        code: 'duplicate_slug',
        path: `${p}.slug`,
        message: `Duplicate event slug "${e.slug}".`,
      })
    }
    seenSlugs.add(e.slug)

    if (!catalystByKey.has(e.catalyst)) {
      issues.push({
        severity: 'error',
        code: 'unknown_catalyst',
        path: `${p}.catalyst`,
        message: `Unknown catalyst "${e.catalyst}".`,
      })
    }
    const periodPattern = e.catalyst === 'gdp' ? quarterPattern : PERIOD_PATTERN
    if (e.catalyst === 'gdp' ? !e.gdpEstimate || !estimates.includes(e.gdpEstimate) : e.gdpEstimate !== undefined) {
      issues.push({ severity: 'error', code: 'invalid_gdp_estimate', path: p, message: 'Specify the estimate only for GDP.' })
    }
    const simultaneous = e.catalyst === 'gdp' && e.effectiveAt && e.schedulingStatus !== 'cancelled'
      ? eventsCatalog.events.find(o => o.catalyst === 'pce' && o.effectiveAt === e.effectiveAt &&
        o.published === e.published && o.network === e.network && o.schedulingStatus !== 'cancelled') : undefined
    if (e.sharedWindowSlug !== simultaneous?.slug || (simultaneous &&
        (simultaneous.activeWindowRevision !== e.activeWindowRevision ||
         windowsByKey.has(e.slug + '/' + String(e.activeWindowRevision)) ||
         catalystByKey.get('gdp')?.windowPostMinutes !== catalystByKey.get('pce')?.windowPostMinutes))) {
      issues.push({ severity: 'error', code: 'invalid_shared_window', path: p,
        message: 'Simultaneous GDP and PCE must reference the same PCE archive and revision.' })
    }
    if (!periodPattern.test(e.referencePeriod)) {
      issues.push({
        severity: 'error',
        code: 'invalid_reference_period',
        path: `${p}.referencePeriod`,
        message: `referencePeriod "${e.referencePeriod}" must be ${e.catalyst === 'gdp' ? 'YYYY-Qn' : 'YYYY-MM'}.`,
      })
    }
    if (!VALID_STATUSES.has(e.schedulingStatus)) {
      issues.push({
        severity: 'error',
        code: 'invalid_scheduling_status',
        path: `${p}.schedulingStatus`,
        message: `Invalid schedulingStatus "${e.schedulingStatus}".`,
      })
    }
    if (!isValidIsoTimestamp(e.originalScheduledAt)) {
      issues.push({
        severity: 'error',
        code: 'invalid_original_scheduled_at',
        path: `${p}.originalScheduledAt`,
        message: 'originalScheduledAt must be a valid UTC ISO timestamp.',
      })
    }
    if (e.effectiveAt !== null && !isValidIsoTimestamp(e.effectiveAt)) {
      issues.push({
        severity: 'error',
        code: 'invalid_effective_at',
        path: `${p}.effectiveAt`,
        message: 'effectiveAt must be a valid UTC ISO timestamp or null.',
      })
    }
    if (e.effectiveAt !== null && e.schedulingStatus === 'scheduled' && !isMinuteAlignedIso(e.effectiveAt)) {
      issues.push({
        severity: 'error',
        code: 'unaligned_effective_at',
        path: `${p}.effectiveAt`,
        message: 'Scheduled effectiveAt must be aligned to an exact UTC minute.',
      })
    }
    if (!isValidIsoTimestamp(e.checkedAt)) {
      issues.push({
        severity: 'error',
        code: 'invalid_checked_at',
        path: `${p}.checkedAt`,
        message: 'checkedAt must be a valid UTC ISO timestamp.',
      })
    }
    if (!isApprovedHttpsSourceUrl(e.scheduleSource.url)) {
      issues.push({
        severity: 'error',
        code: 'unapproved_source_url',
        path: `${p}.scheduleSource.url`,
        message: `Unapproved schedule source URL: ${e.scheduleSource.url}`,
      })
    }
    if (!Number.isSafeInteger(e.contentRevision) || e.contentRevision < 1) {
      issues.push({
        severity: 'error',
        code: 'invalid_content_revision',
        path: `${p}.contentRevision`,
        message: 'contentRevision must be an integer >= 1.',
      })
    }
    if (
      e.supersededRevision !== null &&
      (!Number.isSafeInteger(e.supersededRevision) || e.supersededRevision >= e.contentRevision)
    ) {
      issues.push({
        severity: 'error',
        code: 'invalid_superseded_revision',
        path: `${p}.supersededRevision`,
        message: 'supersededRevision must be strictly less than contentRevision.',
      })
    }

    // Rehearsal/Sepolia isolation check for mainnet builds
    if (targetNetwork === 'mainnet' && e.published && e.network === 'sepolia') {
      issues.push({
        severity: 'error',
        code: 'sepolia_fixture_in_mainnet',
        path: `${p}.network`,
        message: `Sepolia-scoped event "${e.slug}" cannot be published in a mainnet build.`,
      })
    }

    // Validate release values
    if (e.projectionsScheduled !== undefined && (!['fomc', 'ecb', 'boj'].includes(e.catalyst) || typeof e.projectionsScheduled !== 'boolean')) {
      issues.push({ severity: 'error', code: 'invalid_projection_schedule', path: p + '.projectionsScheduled',
        message: 'Only central bank meetings can specify whether projections are scheduled.' })
    }
    const { previousAsKnown, consensus, firstActual, revisions, corrections, secondaryContext, report } = e.values
    if (report !== undefined) {
      const problem = reportIssue(report, {
        catalyst: e.catalyst, referencePeriod: e.referencePeriod, effectiveAt: e.effectiveAt,
        actual: firstActual?.scaledInt ?? null, asOf: eventsCatalog.asOf,
      })
      if (problem || e.schedulingStatus !== 'released' ||
          (isBeaReport(report) && !matchesBeaEvent(report, e)) ||
          (report.kind === 'boj' && !matchesBojEvent(report, e)) ||
          (report.kind === 'ecb' && !matchesEcbEvent(report, e)) ||
          (report.kind === 'fomc' && (report.previousUpper !== previousAsKnown?.scaledInt ||
            (e.projectionsScheduled !== undefined && e.projectionsScheduled !== !!report.projections))) ||
          (report.kind === 'nfp' && previousAsKnown && report.revisions[1].before !== previousAsKnown.scaledInt * 1000) ||
          (report.kind === 'ppi' && (report.revisions[0].before === 'first_published' ? previousAsKnown !== null :
            report.revisions[0].before.headline !== previousAsKnown?.scaledInt))) {
        issues.push({
          severity: 'error', code: 'invalid_release_report', path: `${p}.values.report`,
          message: problem ?? 'The release must be published and revisions must start from the known previous value.',
        })
      } else if (report.kind === 'boj' && bojMeetings.includes(e)) {
        const index = bojMeetings.indexOf(e)
        const prior = bojMeetings[index - 1]?.values.report
        const statement = index === 0 ? bojBaseline?.statement : prior?.kind === 'boj' ? prior : undefined
        if ((statement && (report.previous.sourceUrl !== statement.sourceUrl || report.previous.publishedAt !== statement.publishedAt)) ||
            (prior?.kind === 'boj' && (['headline', 'deposit', 'lending', 'effectiveOn'] as const)
              .some(key => report.previous[key] !== prior[key]))) {
          issues.push({ severity: 'error', code: 'invalid_boj_history', path: p + '.values.report.previous',
            message: 'Previous BoJ rates and source must match the preceding decision.' })
        }
      } else if (report.kind === 'ecb' && ecbMeetings.includes(e)) {
        const index = ecbMeetings.indexOf(e)
        const prior = ecbMeetings[index - 1]?.values.report
        const statement = index === 0 ? ecbBaseline?.statement : prior?.kind === 'ecb' ? prior : undefined
        if ((statement && (report.previous.sourceUrl !== statement.sourceUrl || report.previous.publishedAt !== statement.publishedAt)) ||
            (prior?.kind === 'ecb' && (['headline', 'refinancing', 'lending', 'effectiveOn'] as const)
              .some(key => report.previous[key] !== prior[key]))) {
          issues.push({ severity: 'error', code: 'invalid_ecb_history', path: p + '.values.report.previous',
            message: 'Previous ECB rates and source must match the preceding decision.' })
        }
      } else if (isBeaReport(report) && e.published && (e.network === 'all' || e.network === targetNetwork)) {
        beaEditions.push({ report, path: p + '.values.report' })
      } else if (report.kind === 'ppi' && e.published && (e.network === 'all' || e.network === targetNetwork)) {
        ppiEditions.push({ report, path: p + '.values.report' })
      }
    }
    const seenPrints = new Set<number>()
    for (const prior of e.priorPrints ?? []) {
      if (!Number.isSafeInteger(prior.contentRevision) || prior.contentRevision < 1 ||
          prior.contentRevision >= e.contentRevision || seenPrints.has(prior.contentRevision) ||
          (prior.referencePeriod !== undefined && !periodPattern.test(prior.referencePeriod)) ||
          (prior.policyAction != null && !['hike', 'hold', 'cut'].includes(prior.policyAction)) ||
          (prior.effectiveAt !== null && !isValidIsoTimestamp(prior.effectiveAt)) ||
          !Array.isArray(prior.overlappingReleases) || !prior.overlappingReleases.every(label => typeof label === 'string') ||
          typeof prior.values !== 'object' || Object.is(prior.values, null) ||
          [prior.values.firstActual, prior.values.previousAsKnown, prior.values.consensus].some(
            v => v !== null && (typeof v !== 'object' || !Number.isSafeInteger(v.scaledInt) || !isApprovedHttpsSourceUrl(v.sourceUrl)),
          )) {
        issues.push({ severity: 'error', code: 'invalid_prior_print', path: `${p}.priorPrints`, message: 'Invalid pinned print.' })
      }
      seenPrints.add(prior.contentRevision)
    }
    if (previousAsKnown) {
      if (!Number.isSafeInteger(previousAsKnown.scaledInt)) {
        issues.push({
          severity: 'error',
          code: 'invalid_scaled_int',
          path: `${p}.values.previousAsKnown.scaledInt`,
          message: 'previousAsKnown.scaledInt must be a safe integer.',
        })
      }
      if (!isApprovedHttpsSourceUrl(previousAsKnown.sourceUrl)) {
        issues.push({
          severity: 'error',
          code: 'unapproved_source_url',
          path: `${p}.values.previousAsKnown.sourceUrl`,
          message: `Unapproved source URL: ${previousAsKnown.sourceUrl}`,
        })
      }
    }

    if (consensus) {
      if (!Number.isSafeInteger(consensus.scaledInt)) {
        issues.push({
          severity: 'error',
          code: 'invalid_scaled_int',
          path: `${p}.values.consensus.scaledInt`,
          message: 'consensus.scaledInt must be a safe integer.',
        })
      }
      if (!isApprovedHttpsSourceUrl(consensus.sourceUrl)) {
        issues.push({
          severity: 'error',
          code: 'unapproved_source_url',
          path: `${p}.values.consensus.sourceUrl`,
          message: `Unapproved consensus source URL: ${consensus.sourceUrl}`,
        })
      }
      if (!isValidIsoTimestamp(consensus.vintageAt)) {
        issues.push({
          severity: 'error',
          code: 'invalid_consensus_vintage',
          path: `${p}.values.consensus.vintageAt`,
          message: 'consensus.vintageAt must be a valid UTC ISO timestamp.',
        })
      } else if (e.effectiveAt && Date.parse(consensus.vintageAt) >= Date.parse(e.effectiveAt)) {
        issues.push({
          severity: 'error',
          code: 'post_release_consensus',
          path: `${p}.values.consensus.vintageAt`,
          message: 'Consensus estimate vintageAt must strictly precede effectiveAt.',
        })
      }
      if (consensus.lockedAt !== null && e.effectiveAt && Date.parse(consensus.lockedAt) > Date.parse(e.effectiveAt)) {
        issues.push({
          severity: 'error',
          code: 'post_release_consensus_lock',
          path: `${p}.values.consensus.lockedAt`,
          message: 'Consensus lockedAt must not be after effectiveAt.',
        })
      }
    }

    if (firstActual) {
      if (!Number.isSafeInteger(firstActual.scaledInt)) {
        issues.push({
          severity: 'error',
          code: 'invalid_scaled_int',
          path: `${p}.values.firstActual.scaledInt`,
          message: 'firstActual.scaledInt must be a safe integer.',
        })
      }
      if (!isApprovedHttpsSourceUrl(firstActual.sourceUrl)) {
        issues.push({
          severity: 'error',
          code: 'unapproved_source_url',
          path: `${p}.values.firstActual.sourceUrl`,
          message: `Unapproved firstActual source URL: ${firstActual.sourceUrl}`,
        })
      }
      if (!isValidIsoTimestamp(firstActual.verifiedAt)) {
        issues.push({
          severity: 'error',
          code: 'invalid_verified_at',
          path: `${p}.values.firstActual.verifiedAt`,
          message: 'firstActual.verifiedAt must be a valid UTC ISO timestamp.',
        })
      }
      // Reject future actuals
      if (Number.isFinite(asOfMs)) {
        if (e.effectiveAt && Date.parse(e.effectiveAt) > asOfMs) {
          issues.push({
            severity: 'error',
            code: 'future_actual',
            path: `${p}.values.firstActual`,
            message: `Event "${e.slug}" has a firstActual before its effectiveAt (${e.effectiveAt} > ${new Date(asOfMs).toISOString()}).`,
          })
        }
        if (firstActual.publishedAt && Date.parse(firstActual.publishedAt) > asOfMs) {
          issues.push({
            severity: 'error',
            code: 'future_actual_published_at',
            path: `${p}.values.firstActual.publishedAt`,
            message: `firstActual.publishedAt cannot be in the future.`,
          })
        }
      }
    }

    for (let r = 0; r < revisions.length; r += 1) {
      const rev = revisions[r]
      if (!Number.isSafeInteger(rev.scaledInt) || !isApprovedHttpsSourceUrl(rev.sourceUrl) || !isValidIsoTimestamp(rev.revisedAt)) {
        issues.push({
          severity: 'error',
          code: 'invalid_economic_revision',
          path: `${p}.values.revisions[${String(r)}]`,
          message: 'Economic revision must have safe scaledInt, valid revisedAt, and approved HTTPS sourceUrl.',
        })
      }
    }

    for (let c = 0; c < corrections.length; c += 1) {
      const corr = corrections[c]
      if (corr.revision <= corr.previousRevision || corr.revision > e.contentRevision) {
        issues.push({
          severity: 'error',
          code: 'invalid_correction_order',
          path: `${p}.values.corrections[${String(c)}]`,
          message: 'Correction revision must be > previousRevision and <= contentRevision.',
        })
      }
    }

    for (let s = 0; s < secondaryContext.length; s += 1) {
      if (!isApprovedHttpsSourceUrl(secondaryContext[s].sourceUrl)) {
        issues.push({
          severity: 'error',
          code: 'unapproved_source_url',
          path: `${p}.values.secondaryContext[${String(s)}].sourceUrl`,
          message: `Unapproved secondary context URL: ${secondaryContext[s].sourceUrl}`,
        })
      }
    }

    if (e.timingPrecision !== undefined && !VALID_TIMING_PRECISIONS.has(e.timingPrecision)) {
      issues.push({
        severity: 'error',
        code: 'invalid_timing_precision',
        path: `${p}.timingPrecision`,
        message: `Invalid timingPrecision "${e.timingPrecision}".`,
      })
    }
    if (e.sessionWindow) {
      if (
        !isValidIsoTimestamp(e.sessionWindow.startAt) ||
        !isValidIsoTimestamp(e.sessionWindow.endAt) ||
        !isMinuteAlignedIso(e.sessionWindow.startAt) ||
        !isMinuteAlignedIso(e.sessionWindow.endAt) ||
        Date.parse(e.sessionWindow.endAt) <= Date.parse(e.sessionWindow.startAt)
      ) {
        issues.push({
          severity: 'error',
          code: 'invalid_session_window',
          path: `${p}.sessionWindow`,
          message: 'sessionWindow startAt/endAt must be minute-aligned UTC timestamps with endAt > startAt.',
        })
      }
    }
    if (e.pressConferenceWindow) {
      const pcw = e.pressConferenceWindow
      const startMs = Date.parse(pcw.startAt)
      const endMs = Date.parse(pcw.endAt)
      const schedMs = Date.parse(pcw.scheduledAt)
      if (
        !isValidIsoTimestamp(pcw.startAt) ||
        !isValidIsoTimestamp(pcw.endAt) ||
        !isValidIsoTimestamp(pcw.scheduledAt) ||
        !isMinuteAlignedIso(pcw.startAt) ||
        !isMinuteAlignedIso(pcw.endAt) ||
        !isMinuteAlignedIso(pcw.scheduledAt) ||
        endMs <= startMs ||
        schedMs < startMs ||
        schedMs >= endMs
      ) {
        issues.push({
          severity: 'error',
          code: 'invalid_press_conference_window',
          path: `${p}.pressConferenceWindow`,
          message: 'pressConferenceWindow must have minute-aligned UTC bounds with startAt <= scheduledAt < endAt.',
        })
      }
    }
    if (e.markers && e.markers.length > 0) {
      const catalyst = catalystByKey.get(e.catalyst)
      let boundStartMs: number | null = null
      let boundEndMs: number | null = null
      if (e.effectiveAt && isValidIsoTimestamp(e.effectiveAt)) {
        const effMs = Date.parse(e.effectiveAt)
        const postMs = (catalyst?.windowPostMinutes ?? 60) * 60_000
        boundStartMs = effMs - 960_000
        boundEndMs = effMs + postMs
      } else if (e.sessionWindow && isValidIsoTimestamp(e.sessionWindow.startAt) && isValidIsoTimestamp(e.sessionWindow.endAt)) {
        boundStartMs = Date.parse(e.sessionWindow.startAt)
        boundEndMs = Date.parse(e.sessionWindow.endAt)
      }
      for (let m = 0; m < e.markers.length; m += 1) {
        const marker = e.markers[m]
        if (!VALID_MARKER_KINDS.has(marker.kind)) {
          issues.push({
            severity: 'error',
            code: 'invalid_marker_kind',
            path: `${p}.markers[${String(m)}].kind`,
            message: `Invalid marker kind "${marker.kind}".`,
          })
        }
        if (!isValidIsoTimestamp(marker.atIso)) {
          issues.push({
            severity: 'error',
            code: 'invalid_marker_timestamp',
            path: `${p}.markers[${String(m)}].atIso`,
            message: 'Marker atIso must be a valid UTC ISO timestamp.',
          })
          continue
        }
        const markerMs = Date.parse(marker.atIso)
        if (boundStartMs !== null && boundEndMs !== null && (markerMs < boundStartMs || markerMs >= boundEndMs)) {
          issues.push({
            severity: 'error',
            code: 'marker_out_of_window_bounds',
            path: `${p}.markers[${String(m)}]`,
            message: `Marker "${marker.label}" at ${marker.atIso} falls outside the event window bounds.`,
          })
        }
      }
    }

    // Validate linked window file if activeWindowRevision is set
    if (e.activeWindowRevision !== null) {
      const key = `${windowSlug(e)}/${String(e.activeWindowRevision)}`
      const win = windowsByKey.get(key)
      if (!win) {
        issues.push({
          severity: 'error',
          code: 'missing_window_file',
          path: `${p}.activeWindowRevision`,
          message: `Missing window archive file windows/${key}.json.`,
        })
      } else {
        issues.push(
          ...validateWindowFile(win, e, eventsCatalog.expectedBasket, {
            catalyst: catalystByKey.get(e.catalyst),
            windowPart: 'decision',
          }),
        )
      }
    }

    // The retained session is the source of a verified BoJ decision revision.
    const revision = e.sessionWindow?.archiveRevision
    if (revision !== undefined) {
      const session = windowsByKey.get(e.slug + '/' + String(revision))
      const decision = windowsByKey.get(e.slug + '/' + String(e.activeWindowRevision))
      if (session) issues.push(...validateWindowFile(session, { ...e, effectiveAt: null, timingPrecision: 'day_only' },
        eventsCatalog.expectedBasket, { catalyst: catalystByKey.get(e.catalyst), windowPart: 'decision' }))
      if (e.catalyst !== 'boj' || !e.effectiveAt || e.timingPrecision !== 'confirmed_minute' ||
          session?.revision !== revision || !decision || !e.activeWindowRevision ||
          !isDeepStrictEqual(decision, alignBojSession(session, e.effectiveAt, e.activeWindowRevision))) {
        issues.push({ severity: 'error', code: 'invalid_boj_alignment', path: p + '.sessionWindow.archiveRevision',
          message: 'The BoJ decision must match the original session at the verified release minute.' })
      }
    }

    // Validate linked press-conference window file if activePressConferenceWindowRevision is set
    if (e.activePressConferenceWindowRevision != null) {
      const pcKey = `${e.slug}/presser-${String(e.activePressConferenceWindowRevision)}`
      const pcWin = windowsByKey.get(pcKey)
      if (!pcWin) {
        issues.push({
          severity: 'error',
          code: 'missing_press_conference_window_file',
          path: `${p}.activePressConferenceWindowRevision`,
          message: `Missing press conference window archive file windows/${pcKey}.json.`,
        })
      } else {
        issues.push(
          ...validateWindowFile(pcWin, e, eventsCatalog.expectedBasket, {
            catalyst: catalystByKey.get(e.catalyst),
            windowPart: 'press_conference',
          }),
        )
      }
    }

    // Validate frozen comparison set references strictly prior same-catalyst events
    if (e.frozenComparisonSet) {
      const seenPeers = new Set<string>()
      for (const peerRef of e.frozenComparisonSet.peers) {
        if (peerRef.slug === e.slug) {
          issues.push({
            severity: 'error',
            code: 'self_in_comparison_set',
            path: `${p}.frozenComparisonSet`,
            message: `Event "${e.slug}" cannot include itself in its frozen comparison set.`,
          })
          continue
        }
        if (seenPeers.has(peerRef.slug)) {
          issues.push({
            severity: 'error',
            code: 'duplicate_peer_in_comparison_set',
            path: `${p}.frozenComparisonSet`,
            message: `Duplicate peer "${peerRef.slug}" in frozen comparison set for "${e.slug}".`,
          })
          continue
        }
        seenPeers.add(peerRef.slug)
        const target = eventBySlug.get(peerRef.slug)
        if (!target) {
          issues.push({
            severity: 'error',
            code: 'missing_peer_in_comparison_set',
            path: `${p}.frozenComparisonSet`,
            message: `Frozen comparison peer "${peerRef.slug}" not found in events catalog.`,
          })
          continue
        }
        if (target.catalyst !== e.catalyst) {
          issues.push({
            severity: 'error',
            code: 'cross_catalyst_peer',
            path: `${p}.frozenComparisonSet`,
            message: `Frozen comparison peer "${peerRef.slug}" has catalyst "${target.catalyst}" != "${e.catalyst}".`,
          })
        }
        if (e.effectiveAt && target.effectiveAt && Date.parse(target.effectiveAt) >= Date.parse(e.effectiveAt)) {
          issues.push({
            severity: 'error',
            code: 'future_peer_in_comparison_set',
            path: `${p}.frozenComparisonSet`,
            message: `Frozen comparison peer "${peerRef.slug}" is not strictly prior to "${e.slug}".`,
          })
        }
        if (peerRef.windowRevision !== null) {
          const pinnedKey = `${windowSlug(target)}/${String(peerRef.windowRevision)}`
          const pinnedWin = windowsByKey.get(pinnedKey)
          if (!pinnedWin) {
            issues.push({
              severity: 'error',
              code: 'missing_frozen_peer_window',
              path: `${p}.frozenComparisonSet`,
              message: `Frozen comparison peer "${peerRef.slug}" pins missing window archive windows/${pinnedKey}.json.`,
            })
          } else if (target.activeWindowRevision !== peerRef.windowRevision) {
            issues.push(
              ...validateWindowFile(pinnedWin, target, eventsCatalog.expectedBasket, {
                catalyst: catalystByKey.get(target.catalyst),
                windowPart: 'decision',
              }),
            )
          }
        }
      }
    }
  }

  for (const kind of ['pce', 'gdp']) {
    const reports = beaEditions.filter(e => e.report.kind === kind)
      .sort((a, b) => Date.parse(a.report.publishedAt) - Date.parse(b.report.publishedAt))
    for (let i = 1; i < reports.length; i++) {
      const { report, path } = reports[i]
      const message = beaHistoryIssue(report, reports[i - 1].report)
      if (message) issues.push({ severity: 'error', code: 'invalid_release_report', path, message })
    }
  }
  ppiEditions.sort((a, b) => Date.parse(a.report.publishedAt) - Date.parse(b.report.publishedAt))
  for (let i = 1; i < ppiEditions.length; i++) {
    const { report, path } = ppiEditions[i]
    const message = ppiEditionIssue(report, ppiEditions[i - 1].report)
    if (message) issues.push({ severity: 'error', code: 'invalid_release_report', path, message })
  }
  return issues
}
