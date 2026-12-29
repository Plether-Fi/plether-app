// @vitest-environment node

import { readFileSync } from 'node:fs'
import { join } from 'node:path'
import { afterEach, describe, expect, it, vi } from 'vitest'
import { getMacroEventSnapshot, getMacroSeriesSnapshot } from '../api/macro'
import { nearbyRelease, projectionMeasures, staffName, type EcbMetric, type EcbReport } from './ecb'
import { matchesEcbEvent, validEcbPrior, validEcbProjections } from './ecbValidation'
import { reportIssue } from './reportValidation'
import type { MacroCatalystsCatalog, MacroEventsCatalog, MacroEventSnapshot, MacroManifest, MacroSeriesSnapshot } from './types'
import { validateMacroCatalog } from './validation'

const load = <T>(path: string): T => JSON.parse(readFileSync(path, 'utf8')) as T
const manifest = load<MacroManifest>('public/macro/current.json')
const eventPath = (day: string) => manifest.events.find(e => e.slug === 'ecb-' + day)!.assetPath
const snapshot = (day: string) => load<MacroEventSnapshot>(join('public', eventPath(day)))
const series = () => load<MacroSeriesSnapshot>(join('public', manifest.seriesAssets.ecb!))
const archive = ['02-05', '03-19', '04-30', '06-11', '07-23', '09-10', '10-29', '12-17']

function decision(day: string) {
  const r = snapshot('2026-' + day).event.values.report
  if (r?.kind !== 'ecb') throw new Error('Missing ECB report')
  return r
}

function check(r: EcbReport) {
  return reportIssue(r, {
    catalyst: 'ecb', referencePeriod: r.referencePeriod, effectiveAt: r.publishedAt,
    actual: r.headline, asOf: manifest.asOf,
  })
}

afterEach(() => vi.unstubAllGlobals())

describe('ECB decisions and dated staff projections', () => {
  it('backfills all three rates and preserves actual effective dates, even across holds', () => {
    const rows = series().releases.filter(row => row.effectiveAt?.startsWith('2026-'))
    expect(rows).toHaveLength(8)
    expect(rows.filter(r => r.eligibleForPrice)).toHaveLength(6)
    expect(rows.filter(r => r.eligibleForSurprise)).toHaveLength(6)
    let previous = 200
    for (const [i, day] of archive.entries()) {
      const r = decision(day)
      expect(check(r)).toBeNull()
      const row = rows.find(row => row.slug === 'ecb-2026-' + day)!
      expect(r).toEqual(row.context?.report)
      expect(r.previous).toMatchObject({ headline: previous, refinancing: previous + 15, lending: previous + 40 })
      const level = [200, 200, 200, 225, 225, 250, 250, 275][i]
      expect(r).toMatchObject({ headline: level, refinancing: level + 15, lending: level + 40,
        effectiveOn: ['2025-06-11', '2026-06-17', '2026-09-16', '2026-12-23'][(level - 200) / 25] })
      expect(row.context?.actual).toBe(level)
      expect(row.policyAction).toBe(level === previous ? 'hold' : 'hike')
      expect(r.briefing?.support).toBe(i < 7 ? 'unanimous' : undefined)
      expect(r.account !== undefined).toBe(i < 7)
      if (i < 2) {
        expect(row.context?.forecast).toBeNull()
        expect(row.surprise).toMatchObject({ direction: 'unclassified', deltaScaledInt: null })
        expect(row.eligibleForPrice).toBe(false)
      }
      previous = level
    }
    const next = snapshot('2027-02-04')
    expect(next.peers).toHaveLength(8)
    expect(next.peers.slice(-2).every(p => p.firstActualText === null && p.policyAction === null)).toBe(true)
    expect(next.cohort.eligiblePriceCount).toBe(6)
    expect(next.event.projectionsScheduled).toBe(false)
    expect(snapshot('2027-03-18').event.projectionsScheduled).toBe(true)
    expect(snapshot('2027-03-18').event.values.report).toBeUndefined()
  })

  it('advances statements each meeting and projections only on a new edition', () => {
    let previous = '2025-12-18'
    let round = previous
    for (const day of archive) {
      const { event, ecbPrior } = snapshot('2026-' + day)
      expect(validEcbPrior(ecbPrior!, event.effectiveAt!, manifest.asOf)).toBe(true)
      expect(ecbPrior?.statement?.publishedAt.slice(0, 10)).toBe(previous)
      expect(ecbPrior?.projections?.releasedOn).toBe(round)
      expect(ecbPrior?.projectionSlug).toBe(round.startsWith('2025') ? undefined : 'ecb-' + round)
      const r = decision(day)
      expect(r.previous.sourceUrl).toBe(ecbPrior?.statement?.sourceUrl)
      expect(!!r.projections).toBe(event.projectionsScheduled)
      previous = '2026-' + day
      if (r.projections) round = previous
    }
    expect(snapshot('2027-03-18').ecbPrior?.projections?.releasedOn).toBe('2026-12-17')
    expect(decision('04-30').briefing).toMatchObject({ ratesMonth: '2026-02', growthMonth: '2026-03' })
    expect(decision('10-29').briefing).toMatchObject({ ratesMonth: '2026-08', growthMonth: '2026-09' })
  })

  it('retains the original annual values, varying availability, units and scenario horizons', () => {
    const releases = archive.flatMap(day => decision(day).projections ?? [])
    expect(releases.map(p => staffName(p.releasedOn))).toEqual(['ECB staff', 'Eurosystem staff', 'ECB staff', 'Eurosystem staff'])
    expect(releases.map(p => p.horizons['2027']?.hicp)).toEqual([20, 23, 25, 31])
    expect(releases.map(p => p.horizons['2027']?.core)).toEqual([22, 25, 26, 28])
    expect(releases.map(p => p.horizons['2027']?.gdp)).toEqual([13, 12, 14, 14])
    const horizons = releases.flatMap(p => Object.values(p.horizons))
    const measures = Object.keys(projectionMeasures) as EcbMetric[]
    expect(horizons.flatMap(h => measures.filter(m => h?.[m] != null))).toHaveLength(212)
    expect(horizons.flatMap(h => Object.values(h?.scenarios ?? {}))).toHaveLength(33)
    const march = releases[0].horizons['2026']!
    expect(march).toMatchObject({ goods: null, services: null, profits: null, oil: 813, gas: 464, usd: 116, euribor: 23 })
    expect(march.scenarios?.milder).toBeUndefined()
    expect(march.scenarios?.severe).toEqual({ hicp: 44, gdp: 4, core: 26 })
    const december = releases[3].horizons
    expect(december['2026']?.scenarios).toBeUndefined()
    expect(december['2027']).toMatchObject({ energy: 51, services: 33, productivity: 9, usd: 110, oil: 830, gas: 678 })
    expect(december['2027']?.scenarios?.severe).toEqual({ hicp: 55, core: 35, gdp: 5 })
    expect(december['2029']).toMatchObject({ hicp: 20, core: 23, gdp: 14, energy: -3 })
  })

  it('keeps the autumn clock change separate from same-window US releases', () => {
    const october = decision('10-29')
    expect(nearbyRelease(october)?.offset).toBe(-45)
    expect(snapshot('2026-10-29').event.markers?.some(m => m.kind === 'overlap')).toBe(false)
    for (const day of ['04-30', '06-11', '09-10']) {
      const { event } = snapshot('2026-' + day)
      const r = decision(day)
      expect(nearbyRelease(r)?.offset).toBe(15)
      expect(event.markers?.find(m => m.kind === 'overlap')?.atIso).toBe(r.nearby?.publishedAt)
      expect(matchesEcbEvent(r, { ...event, markers: event.markers?.slice(0, 1) })).toBe(false)
    }
    expect(check({ ...october, nearby: decision('04-30').nearby })).toMatch(/US release/)
    expect(check({ ...october, nearby: { ...october.nearby!, sourceUrl: 'https://example.com' } })).toMatch(/US release/)
  })

  it('rejects invalid rate sequences, dates, source substitutions and future information', () => {
    const r = decision('12-17')
    const hold = decision('10-29')
    const older = decision('09-10')
    expect(check({ ...r, lending: 288 })).toMatch(/policy rates/)
    expect(check({ ...hold, effectiveOn: '2026-10-29' })).toMatch(/holds/)
    expect(check({ ...r, effectiveOn: '2026-12-16' })).toMatch(/take effect/)
    expect(check({ ...r, sourceUrl: older.sourceUrl })).toMatch(/statement/)
    expect(check({ ...r, sourceUrl: r.sourceUrl + '?url=https://example.com' })).toMatch(/statement/)
    expect(check({ ...r, previous: undefined! })).toMatch(/prior/)
    expect(check({ ...r, projections: older.projections })).toMatch(/projections/)
    expect(check({ ...r, briefing: { ...r.briefing!, growthMonth: '2027-01' } })).toMatch(/lending/)
    expect(check({ ...r, briefing: { ...r.briefing!, startsAt: r.publishedAt } })).toMatch(/conference/)
    expect(check({ ...r, account: older.account })).toMatch(/account/)
    expect(check({ ...hold, verifiedAt: hold.publishedAt, capturedAt: hold.publishedAt, briefing: undefined })).toMatch(/account/)
    const p = r.projections!
    expect(validEcbProjections({ ...p, assumptionsAsOf: '2026-12-18' })).toBe(false)
    expect(validEcbProjections({ ...p, sourceUrl: p.sourceUrl.replace('eurosystemstaff', 'ecbstaff') })).toBe(false)
    expect(validEcbProjections({ ...p, horizons: { ...p.horizons, '2030': p.horizons['2029'] } })).toBe(false)
    expect(validEcbProjections({ ...p, scenarioNote: undefined })).toBe(false)
    const bad = (edits: object) => validEcbProjections({ ...p,
      horizons: { ...p.horizons, '2027': { ...p.horizons['2027']!, ...edits } } })
    for (const field of [{ core: null }, { usd: 1.1 }, { scenarios: null }, { scenarios: { severe: { gdp: 5 } } }]) {
      expect(bad(field)).toBe(false)
    }
    expect(validEcbPrior({ projections: p }, r.publishedAt, manifest.asOf)).toBe(false)
    const { event, ecbPrior } = snapshot('2026-12-17')
    expect(validEcbPrior({ ...ecbPrior, projectionSlug: 'ecb-2026-03-19' }, r.publishedAt, manifest.asOf)).toBe(false)
    expect(matchesEcbEvent(r, { ...event, policyAction: 'hold' })).toBe(false)
    expect(matchesEcbEvent(r, { ...event, projectionsScheduled: false })).toBe(false)
    expect(matchesEcbEvent(r, { ...event, markers: [] })).toBe(false)
  })

  it('checks prior rates against the previous archived decision independently of the deposit headline', () => {
    const catalog = load<MacroEventsCatalog>('data/macro/events.json')
    const catalysts = load<MacroCatalystsCatalog>('data/macro/catalysts.json')
    const r = catalog.events.find(e => e.slug === 'ecb-2026-12-17')!.values.report
    if (r?.kind !== 'ecb') throw new Error('Missing ECB report')
    const historyIssues = () => validateMacroCatalog(catalysts, catalog, new Map()).filter(issue => issue.code === 'invalid_ecb_history')
    expect(historyIssues()).toEqual([])
    r.previous.lending++
    expect(historyIssues()).toHaveLength(1)
  })

  it('discards incompatible optional blocks while retaining the headline, prices and other meetings', async () => {
    const path = eventPath('2026-12-17')
    const data = snapshot('2026-12-17')
    const timeline = series()
    data.ecbPrior!.projections!.sourceUrl = 'https://example.com/future'
    vi.stubGlobal('fetch', vi.fn(async (url: string) => Response.json(url === path ? data : timeline)))
    const clean = await getMacroEventSnapshot(path)
    expect(clean.ecbPrior).toBeUndefined()
    expect(clean.event.values.report).toBeDefined()
    data.event.projectionsScheduled = false
    expect((await getMacroEventSnapshot(path)).event.values.report).toBeUndefined()
    const item = timeline.releases.find(row => row.slug === data.event.slug)!
    item.context!.report!.sourceUrl = 'https://example.com/'
    const result = await getMacroSeriesSnapshot(manifest.seriesAssets.ecb!)
    const december = result.releases.find(row => row.slug === data.event.slug)!
    expect(december.context?.report).toBeUndefined()
    expect(december.context?.actual).toBe(275)
    expect(december.return15mPct).toBe(item.return15mPct)
    expect(result.releases.filter(r => r.context?.report)).toHaveLength(7)
  })
})
