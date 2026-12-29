// @vitest-environment node

import { readFileSync } from 'node:fs'
import { join } from 'node:path'
import { afterEach, describe, expect, it, vi } from 'vitest'
import { getMacroEventSnapshot, getMacroSeriesSnapshot } from '../api/macro'
import { annualized, industries, industryRounding, netRevision, priceBreadth, priorMonth, spendingGroups } from './report'
import { revisionSeries, type RevisionId } from './ppi'
import { reportIssue, validCpiAtRelease, validCpiIndexes, validJobsDay } from './reportValidation'
import type { MacroEventSnapshot, MacroManifest, MacroSeriesSnapshot } from './types'

const load = <T>(path: string): T => JSON.parse(readFileSync(join('public', path), 'utf8')) as T
const manifest = load<MacroManifest>('/macro/current.json')
const eventPath = (slug: string) => manifest.events.find(e => e.slug === slug)!.assetPath
const snapshot = (slug: string) => load<MacroEventSnapshot>(eventPath(slug))
const series = (key: 'nfp' | 'cpi' | 'ppi') => load<MacroSeriesSnapshot>(manifest.seriesAssets[key]!)

function check({ asOf, event }: MacroEventSnapshot, report: unknown) {
  return reportIssue(report, {
    catalyst: event.catalyst, referencePeriod: event.referencePeriod, effectiveAt: event.effectiveAt,
    actual: event.values.firstActual?.scaledInt ?? null, asOf,
  })
}

afterEach(() => vi.unstubAllGlobals())

describe('First reports in the 2026 BLS archive', () => {
  it('uses the last published report for later previews and keeps actuals and surprises in separate units', () => {
    expect(snapshot('ppi-2027-02-12').previousEventSlug).toBe('ppi-2026-12-15')
    for (const key of ['cpi', 'ppi'] as const) {
      for (const row of series(key).releases.filter(row => row.eligibleForSurprise)) {
        expect(row.firstActualText).toMatch(/%$/)
        expect(row.surprise.formattedDelta).toMatch(/ pp$/)
        expect(row.surprise.formattedDelta).toBe(snapshot(row.slug).surprise.formattedDelta)
      }
    }
  })

  it('preserves tiny nonzero moves in both PLXY recap formats', () => {
    expect(snapshot('ppi-2026-12-15').archivedMetrics?.takeaway).toContain('rose 0.002%')
    expect(snapshot('ecb-2026-07-23').archivedMetrics?.takeaway).not.toContain('fell 0.00%')
    expect(snapshot('ecb-2026-12-17').archivedMetrics?.takeaway).toContain('−0.002%')
  })

  it.each(['nfp', 'cpi', 'ppi'] as const)('publishes the same dated %s rows even without a forecast or price window', key => {
    const rows = series(key).releases.filter(row => row.effectiveAt?.startsWith('2026-'))
    expect(rows).toHaveLength(key === 'ppi' ? 13 : 12)
    expect(new Set(rows.map(r => r.referencePeriod)).size).toBe(rows.length)
    expect(Object.keys(industries)).toHaveLength(14)
    expect(Object.keys(spendingGroups)).toHaveLength(8)
    for (const row of rows) {
      const snap = snapshot(row.slug)
      const r = snap.event.values.report!
      expect(check(snap, r), row.slug).toBeNull()
      expect(r.kind).toBe(key)
      expect(r).toEqual(row.context?.report)
      expect(r.headline).toBe(row.context?.actual)
      if (r.kind === 'nfp') {
        expect(Object.keys(r.industries)).toHaveLength(33)
        expect(Math.abs(industryRounding(r))).toBeLessThanOrEqual(3700)
        expect(r.revisions[1].before).toBe(snap.event.values.previousAsKnown!.scaledInt * 1000)
      } else if (r.kind === 'ppi') {
        expect(Object.keys(r.finalDemand)).toHaveLength(29)
        expect(Object.keys(r.inputs)).toHaveLength(13)
        expect(Object.keys(r.products)).toHaveLength(52)
        expect(r.revisions).toHaveLength(12)
        expect(r.products.portfolio.adjustment).toBe('NSA')
        expect(r.products.airPassengers.adjustment).toBe('SA')
        expect(snap.cpiAtRelease).toEqual(row.context?.cpiAtRelease)
        expect(validCpiAtRelease(snap.cpiAtRelease!, r)).toBe(true)
      } else {
        expect(Object.keys(r.components)).toHaveLength(29)
        expect(priceBreadth(r).total).toBe(8)
        expect(r.realEarnings?.publishedAt).toBe(row.effectiveAt)
      }
      if (row.effectiveAt! < '2026-04-01') {
        expect(snap.archivedWindow).toBeNull()
        expect(snap.event.values.consensus).toBeNull()
        expect(row.context?.forecast).toBeNull()
        expect(row.surprise.direction).toBe('unclassified')
        expect(row.eligibleForPrice || row.eligibleForSurprise).toBe(false)
      }
    }
  })

  it('aligns the previous PPI edition by month across all ten Table A series and retains the original print', () => {
    const reports = series('ppi').releases.flatMap(row => {
      const report = row.context?.report
      return report?.kind === 'ppi' ? [report] : []
    }).sort((a, b) => a.referencePeriod.localeCompare(b.referencePeriod))
    expect(reports.map(r => r.headline)).toEqual([2, 5, 5, 7, 5, 14, 11, -3, 0, 4, 13, 3, -1])
    expect(reports[0].previousRelease.referencePeriod).toBe('2025-09')
    expect(reports[0].revisions[0]).toMatchObject({ period: '2025-10', before: 'first_published', after: { headline: 1 } })
    expect(reports[0].revisions[1]).toMatchObject({ period: '2025-09', before: { headline: 3 }, after: { headline: 6 } })
    expect(reports[2].revisions[11]).toMatchObject({ period: '2025-01', before: { headline: 7 }, after: { headline: 6 } })
    expect(reports[7].revisions[0]).toMatchObject({ period: '2026-05', before: { headline: 11 }, after: { headline: 6 } })
    expect(reports.at(-1)?.revisions[0]).toMatchObject({ period: '2026-10', before: { headline: 3, trade: -2 }, after: { headline: 1, trade: -13 } })
    const changes = reports.flatMap(r => r.revisions).filter(v => v.before !== 'first_published' && v.before.headline !== v.after.headline)
    expect(changes).toHaveLength(30)
    for (const [i, report] of reports.slice(1).entries()) {
      const previous = reports[i]
      expect(report.previousRelease).toEqual({
        sourceUrl: previous.sourceUrl, referencePeriod: previous.referencePeriod, publishedAt: previous.publishedAt,
      })
      const firstRates = (Object.keys(revisionSeries) as RevisionId[]).map(id => [
        id, id === 'headline' ? previous.headline : previous.finalDemand[id].monthly,
      ])
      expect(report.revisions[0].before).toEqual(Object.fromEntries(firstRates))
      for (const revision of report.revisions.slice(1)) {
        expect(revision.before).toEqual(previous.revisions.find(v => v.period === revision.period)?.after)
      }
    }
  })

  it('preserves frozen PPI peers through the delayed January publications and corrected February and March dates', () => {
    const first = snapshot('ppi-2026-01-14').event
    expect(first.referencePeriod).toBe('2025-11')
    expect(first.values.previousAsKnown).toBeNull()
    expect(snapshot('ppi-2026-01-30').previousEventSlug).toBe(first.slug)
    expect(snapshot('ppi-2026-02-12').event.effectiveAt).toBe('2026-02-27T13:30:00Z')
    expect(snapshot('ppi-2026-03-12').event.effectiveAt).toBe('2026-03-18T12:30:00Z')
    expect(snapshot('ppi-2026-04-14').event.values.previousAsKnown?.sourceUrl).toContain('ppi_03182026.htm')
    const pinned = snapshot('ppi-2027-01-14')
    expect(pinned.peers).toHaveLength(12)
    expect(pinned.peers.find(p => p.slug === first.slug)).toMatchObject({ referencePeriod: '2025-12', firstActualText: null })
    expect(pinned.peers.find(p => p.slug === 'ppi-2026-01-30')).toBeUndefined()
    expect(pinned.peers.find(p => p.slug === 'ppi-2026-03-12')).toMatchObject({ effectiveAt: '2026-03-12T12:30:00Z', firstActualText: null })
    expect(pinned.cpiAtRelease).toBeUndefined()
  })

  it('keeps PPI rates, weights, trade margins and inputs distinct and rejects malformed observations and dates', () => {
    const snap = snapshot('ppi-2026-12-15')
    const r = snap.event.values.report
    if (r?.kind !== 'ppi') throw new Error('Expected PPI')
    expect(r).toMatchObject({
      headline: -1, annual: 57, weightsAsOf: '2025-12',
      finalDemand: {
        goods: { monthly: -14, weight: 29028 }, services: { monthly: 5, weight: 68338 }, construction: { monthly: 1, weight: 2634 },
      },
      products: { gasoline: { monthly: -156, annual: 385 }, fuelMargins: { monthly: 274, annual: 224 } },
      inputs: { processed: { monthly: 0 }, unprocessed: { monthly: -62 }, inputServices: { monthly: 10 } },
    })
    expect(snapshot('ppi-2026-05-13').event.values.report).toMatchObject({
      headline: 14, finalDemand: { exFoodEnergy: { monthly: 10 }, exFoodEnergyTrade: { monthly: 6 } },
    })
    for (const change of [
      { weightsAsOf: '2026-10' }, { products: null }, { inputs: {} }, { drivers: '' }, { annual: 5.7 },
      { previousRelease: { ...r.previousRelease, publishedAt: r.publishedAt } }, { revisions: r.revisions.slice(0, 4) },
      { revisions: r.revisions.slice().reverse() }, { sourceUrl: r.previousRelease.sourceUrl },
      ...[{ before: 'first_published' }, { after: { headline: 3 } }, { period: '2026-11' }].map(patch =>
        ({ revisions: [{ ...r.revisions[0], ...patch }, ...r.revisions.slice(1)] })),
      ...[{ monthly: 0.1 }, { annual: -1001 }, { adjustment: 'unknown' }].map(patch =>
        ({ products: { ...r.products, gasoline: { ...r.products.gasoline, ...patch } } })),
      ...['services', 'exFoodEnergyTrade', 'passengers'].map(id =>
        ({ finalDemand: { ...r.finalDemand, [id]: { ...r.finalDemand.services, weight: 1 } } })),
    ]) expect(check(snap, { ...r, ...change })).toBeTruthy()
  })

  it('never sends a later CPI to a PPI event and drops invalid optional data in both clients', async () => {
    const slug = 'ppi-2026-09-10'
    const snap = snapshot(slug)
    const data = series('ppi')
    expect(snap.cpiAtRelease).toMatchObject({ slug: 'cpi-2026-08-12', referencePeriod: '2026-07', monthly: 1 })
    snap.cpiAtRelease!.publishedAt = '2026-09-11T12:30:00Z'
    data.releases.find(row => row.slug === slug)!.context!.report!.sourceUrl = 'https://www.bls.gov/ppi/'
    vi.stubGlobal('fetch', vi.fn(async (path: string) => Response.json(path === eventPath(slug) ? snap : data)))
    const event = await getMacroEventSnapshot(eventPath(slug))
    expect(event.cpiAtRelease).toBeUndefined()
    expect(event.event.values.report?.headline).toBe(4)
    const { releases } = await getMacroSeriesSnapshot(manifest.seriesAssets.ppi!)
    const row = releases.find(r => r.slug === slug)!
    expect(row.context?.report).toBeUndefined()
    expect(row.context?.cpiAtRelease).toBeUndefined()
    expect(row.context?.actual).toBe(4)
    expect(releases.find(row => row.slug === 'ppi-2026-12-15')?.context?.report).toBeDefined()
  })

  it('links each CPI report to pay already published for its own month, with no look-ahead on jobs day', () => {
    const payrolls = series('nfp')
    expect(payrolls.cpiIndexes).toBeUndefined()
    for (const row of series('cpi').releases.filter(r => r.context?.report)) {
      const snap = snapshot(row.slug)
      const linked = snap.jobsDay!
      const report = row.context!.report!
      expect(linked).toEqual(row.context?.jobsDay)
      expect(validJobsDay(linked, report)).toBe(true)
      const jobs = snapshot(linked.slug)
      const r = jobs.event.values.report!
      if (r.kind !== 'nfp') throw new Error('Expected payrolls')
      expect(linked).toEqual({ slug: jobs.event.slug, publishedAt: r.publishedAt, referencePeriod: r.referencePeriod,
        hourlyChange: r.pay.hourly - r.pay.previousHourly, monthly: r.pay.monthly })
      expect(validJobsDay({ ...linked, publishedAt: snap.asOf }, report)).toBe(false)
      expect(validJobsDay({ ...linked, referencePeriod: '2021-01' }, report)).toBe(false)
      expect(jobs.jobsDay).toBeUndefined()
      expect(jobs).not.toHaveProperty('cpiIndexes')
    }
    expect(snapshot('cpi-2027-01-13').jobsDay).toBeUndefined()
    expect(snapshot('cpi-2026-02-13').jobsDay?.slug).toBe('nfp-2026-02-06')
    expect(snapshot('cpi-2026-08-12').jobsDay).toMatchObject({ hourlyChange: 2, monthly: 'not_stated' })
  })

  it('compounds one dated index series, checking both monthly changes and every intervening observation', () => {
    const cpi = series('cpi')
    const indexes = cpi.cpiIndexes!
    expect(validCpiIndexes(indexes, cpi.asOf)).toBe(true)
    expect(validCpiIndexes(indexes, '2026-12-01T10:00:00Z')).toBe(false)
    expect(validCpiIndexes({ ...indexes, levels: { '2026-02': { all: 0, core: 1 } } }, cpi.asOf)).toBe(false)
    expect(validCpiIndexes({ ...indexes, levels: { '2027-02': { all: 1, core: 1 } } }, cpi.asOf)).toBe(false)
    for (const row of cpi.releases) {
      const r = row.context?.report
      if (r?.kind !== 'cpi' || !row.effectiveAt?.startsWith('2026-')) continue
      const first = indexes.levels[priorMonth(r.referencePeriod)]!
      const last = indexes.levels[r.referencePeriod]!
      expect(Math.round(1000 * (last.all / first.all - 1))).toBe(r.headline)
      expect(Math.round(1000 * (last.core / first.core - 1)) || 0).toBe(r.components.core.monthly)
    }
    expect(annualized(indexes, '2026-11', 'all', 3)).toBe(372)
    expect(annualized(indexes, '2026-11', 'core', 6)).toBe(276)
    expect(annualized(indexes, '2026-04', 'all', 6)).toBe('unavailable')
    delete indexes.levels['2026-09']
    expect(annualized(indexes, '2026-11', 'all', 3)).toBe('unavailable')
  })

  it('uses the rescheduled publication date and keeps the pre-backfill inputs in frozen cohorts', () => {
    const feb = snapshot('nfp-2026-02-06').event
    expect(feb.effectiveAt).toBe('2026-02-11T13:30:00Z')
    expect(feb.values.report?.sourceUrl).toContain('empsit_02112026.htm')
    const nfp = snapshot('nfp-2027-01-08')
    expect(nfp.event.values.report).toBeUndefined()
    expect(nfp.peers.find(p => p.slug === feb.slug)).toMatchObject({
      effectiveAt: '2026-02-06T13:30:00Z', contentRevision: 1, firstActualText: null,
    })
    expect(snapshot('cpi-2026-01-13').event.values.previousAsKnown).toBeNull()
    const cpi = snapshot('cpi-2027-01-13')
    expect(cpi.event.overlappingReleases).toEqual([])
    expect(cpi.catalyst.eventBrief?.companionReleases).toContain('BLS Real Earnings')
    expect(cpi.peers.find(p => p.slug === 'cpi-2026-12-10')?.overlappingReleases).toEqual(['BLS Real Earnings (Nov 2026)'])
    expect(snapshot('cpi-2026-12-10').event.overlappingReleases).toEqual([])
  })

  it('preserves both prior estimates, independent surveys and the two-cent pay rise', () => {
    const snap = snapshot('nfp-2026-08-07')
    const r = snap.event.values.report
    if (r?.kind !== 'nfp') throw new Error('Missing payroll report')
    expect(r.revisions).toEqual([
      { period: '2026-05', before: 129000, after: 63000 },
      { period: '2026-06', before: 57000, after: 20000 },
    ])
    expect(netRevision(r)).toBe(-103000)
    expect(r).toMatchObject({ headline: -23, goods: 25000, services: 5000, private: 30000,
      industries: { government: -53000, localEducation: -49600, retail: -19400 },
      households: { unemployment: 41, employedChange: -87000 }, pay: { hourly: 3762, monthly: 'not_stated' } })
    for (const change of [
      { headline: -126 }, { private: 30 }, { privateDiffusion: 1001 }, { industries: { ...r.industries, localEducation: 0 } },
      { revisions: r.revisions.slice().reverse() }, { pay: null }, { households: [] }, { threeMonthAverage: 0 },
    ]) expect(check(snap, { ...r, ...change })).toBeTruthy()
  })

  it('retains independently published effects, true zeros and missing annual or monthly rates', () => {
    const snap = snapshot('cpi-2026-12-10')
    const r = snap.event.values.report
    if (r?.kind !== 'cpi') throw new Error('Missing CPI report')
    expect(r.components).toMatchObject({ gasoline: { effect: -347, monthly: -86 }, core: { effect: 193 },
      shelter: { effect: 144 }, medical: { monthly: 0, effect: -3 }, transportation: { weight: 17273, effect: -356 } })
    expect(priceBreadth(r)).toEqual({ up: 5, down: 2, flat: 1, total: 8 })
    expect(snapshot('cpi-2026-11-10').event.values.report).toMatchObject({
      annual: 'missing_base', coreAnnual: 'missing_base', realEarnings: { annual: 'missing_base' },
    })
    expect(snapshot('cpi-2026-01-13').event.values.report).toMatchObject({
      components: { insurance: { monthly: 'unavailable', effect: -12 } },
    })
    for (const change of [
      { schemaVersion: 2 }, { kind: 'nfp' }, { headline: 0 }, { referencePeriod: '2026-12' }, { annual: null },
      { verifiedAt: '2027-01-10T00:00:00Z' }, { capturedAt: '2026-11-01T00:00:00Z' },
      { sourceUrl: 'https://www.bls.gov/news.release/cpi.htm' }, { realEarnings: { ...r.realEarnings, publishedAt: snap.asOf } },
      { components: null }, { components: { ...r.components, housing: undefined } },
      ...[{ monthly: 0.1 }, { weight: 0 }, { effect: 0 }].map(patch =>
        ({ components: { ...r.components, energy: { ...r.components.energy, ...patch } } })),
    ]) expect(check(snap, { ...r, ...change })).toBeTruthy()
  })

  it('drops just an incompatible optional report and keeps the headline and valid neighbors', async () => {
    const slug = 'cpi-2026-12-10'
    const snap = snapshot(slug)
    const data = series('cpi')
    snap.event.values.report!.sourceUrl = 'https://www.bls.gov/news.release/archives/cpi_11102026.htm'
    data.cpiIndexes!.levels['2026-03']!.core = 0
    data.releases.find(row => row.slug === slug)!.context!.report!.headline = 0
    vi.stubGlobal('fetch', vi.fn(async (path: string) => Response.json(path === eventPath(slug) ? snap : data)))
    const event = await getMacroEventSnapshot(eventPath(slug))
    expect(event.event.values.report).toBeUndefined()
    expect(event.jobsDay).toBeUndefined()
    expect(event.event.values.firstActual?.scaledInt).toBe(-1)
    expect(event.archivedMetrics).toEqual(snap.archivedMetrics)
    const { releases, cpiIndexes } = await getMacroSeriesSnapshot(manifest.seriesAssets.cpi!)
    expect(cpiIndexes).toBeUndefined()
    expect(releases.find(row => row.slug === slug)?.context?.report).toBeUndefined()
    expect(releases.find(row => row.slug === slug)?.context?.jobsDay).toBeUndefined()
    expect(releases.find(row => row.slug === 'cpi-2026-11-10')?.context?.report).toBeDefined()
  })
})
