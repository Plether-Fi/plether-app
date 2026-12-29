// @vitest-environment node

import { readFileSync } from 'node:fs'
import { describe, expect, it } from 'vitest'
// @ts-expect-error -- CLI scripts are pure ESM .mjs modules
import { loadMacroInputs } from '../../scripts/macro-io.mjs'
// @ts-expect-error -- CLI scripts are pure ESM .mjs modules
import { readNipa } from '../../scripts/prepare-bea-report.mjs'
import { beaWorkbooks, estimates, gdpCategories, pceCategories, previousQuarter, type GdpReport, type PceReport } from './bea'
import { beaHistoryIssue, beaIssue, matchesBeaEvent, validCompanion } from './beaValidation'
import { rankSeries } from './desk/analysis'
import { pceHistory } from './desk/beaRows'
import type {
  MacroCatalystsCatalog, MacroEventSnapshot, MacroEventsCatalog, MacroManifest, MacroSeriesSnapshot, MacroWindowFile,
} from './types'
import { validateMacroCatalog } from './validation'

const read = <T>(path: string) => JSON.parse(readFileSync('public' + path, 'utf8')) as T
const manifest = read<MacroManifest>('/macro/current.json')
const event = (slug: string) => read<MacroEventSnapshot>(manifest.events.find(e => e.slug === slug)!.assetPath)
const series = (key: 'pce' | 'gdp') => read<MacroSeriesSnapshot>(manifest.seriesAssets[key]!)
const pce = (day: string) => event('pce-2026-' + day).event.values.report as PceReport
const gdp = (day: string) => event('gdp-2026-' + day).event.values.report as GdpReport

describe('BEA release vintages', () => {
  it('keeps the original quarterly growth figures and isolates same-quarter revisions', () => {
    const dates = ['02-20', '03-13', '04-09', '04-30', '05-28', '06-25', '07-30', '08-26', '09-30', '10-29', '11-25', '12-23']
    const estimatesByDate = dates.map(gdp)
    expect(estimatesByDate.map(r => r.headline)).toEqual([14, 7, 5, 20, 16, 21, 15, 15, 22, 34, 43, 43])
    expect(dates.map(date => pce(date).headline)).toEqual([4, 3, 4, 7, 4, 4, -1, 2, 3, 5, 3, 1])
    for (const [i, report] of estimatesByDate.entries()) {
      expect(report.estimate).toBe(estimates[i % 3])
      expect(Object.keys(report.contributions)).toEqual(Object.keys(gdpCategories))
      expect(Object.keys(pce(dates[i]).components)).toEqual(Object.keys(pceCategories))
      if (i % 3 === 0) expect(report.previousEstimate).toBeNull()
      else expect(report.previousEstimate).toMatchObject({
        referencePeriod: report.referencePeriod, estimate: estimates[(i % 3) - 1],
        headline: estimatesByDate[i - 1].headline, contributions: estimatesByDate[i - 1].contributions,
      })
    }
    expect(previousQuarter('2026-Q1')).toBe('2025-Q4')
    // September's annual revision restated Q1 without rewriting the June release.
    expect(gdp('09-30').priorQuarter).toBe(25)
    expect(gdp('06-25').headline).toBe(21)
    expect(gdp('12-23').contributions).toMatchObject({ consumption: 264, trade: -314, exports: -60, imports: -254 })
    expect(pce('12-23').components.goods).toEqual({ price: -6, effect: -17, real: 8 })
  })

  it('traces an individual month through subsequent releases, keeping zero changes distinct from missing', () => {
    const rows = series('pce').releases.filter(row => row.slug.includes('-2026-'))
    const october = rows.find(row => row.referencePeriod === '2026-10')!
    expect(pceHistory(october, rows, 'realSpending')).toMatchObject([
      { slug: 'pce-2026-11-25', value: 0, change: null }, { slug: 'pce-2026-12-23', value: -1, change: -1 },
    ])
    expect(pceHistory(october, rows, 'headline').at(-1)?.change).toBe(0)
    expect(pceHistory(rows.find(row => row.referencePeriod === '2026-11')!, rows, 'headline')).toHaveLength(1)
    expect(pceHistory(rows.find(row => row.referencePeriod === '2025-12')!, rows, 'core')).toHaveLength(4)
  })

  it('rejects broken contribution totals, off-vintage values, missing fields and misleading source dates', () => {
    const last = gdp('12-23')
    const october = pce('11-25')
    const preceding = gdp('11-25')
    expect(beaIssue({ ...last, sourceUrl: preceding.sourceUrl })).toBeTruthy()
    expect(beaIssue({ ...last, previousEstimate: null })).toBeTruthy()
    expect(beaIssue({ ...last, previousEstimate: { ...last.previousEstimate!, referencePeriod: '2025-Q3' } })).toBeTruthy()
    expect(beaIssue({ ...last, contributions: { ...last.contributions, imports: 254 } })).toBeTruthy()
    expect(beaIssue({ ...october, revisions: october.revisions.slice(1) })).toBeTruthy()
    expect(beaIssue({ ...october, coreAnnual: Number.NaN })).toBeTruthy()
    expect(beaIssue({ ...october, headline: 88 })).toBeTruthy()
    const prior = last.previousEstimate!
    prior.demand++
    expect(beaHistoryIssue(last, preceding)).toMatch(/Prior GDP/)
    october.revisions[2].before.disposable++
    expect(beaHistoryIssue(october, pce('10-29'))).toMatch(/PCE revisions/)
    expect(matchesBeaEvent(last, event('gdp-2026-10-29').event)).toBe(false)
  })

  it('requires the named worksheet, publication date, line code, period and exact input precision', () => {
    const date = '2026-12-23T13:30:00Z'
    const tsv = 'Table 2.8.8. Contributions\nData published December 23, 2026\nLine\t\t\t2026M10\t2026M11\n2\tGoods\tCE000885\t0.13\t−0.17'
    const parse = (s: string) => readNipa(s, 'T20808-M', date, '2026-11') as
      (line: number, period: string, scale: number, code: string) => number
    expect(parse(tsv)(2, '2026-11', 100, 'CE000885')).toBe(-17)
    expect(() => parse(tsv)(2, '2026-11', 100, 'CE000886')).toThrow(/Invalid/)
    expect(() => parse(tsv)(2, '2026-11', 10, 'CE000885')).toThrow(/Invalid/)
    expect(() => parse(tsv.replace('December', 'March'))).toThrow(/Wrong/)
    expect(() => parse(tsv.replace('2026M11', '2026M12'))).toThrow(/Wrong/)
    expect(() => parse(tsv.replace('2.8.8.', '2.8.7.'))).toThrow(/Wrong/)
    expect(() => parse(tsv + '\n2\tGoods')).toThrow(/Duplicate/)
  })
})

describe('Joint PLXY release windows', () => {
  it('links each original report to a single price archive without fabricating a forecast or early prices', () => {
    const personal = series('pce').releases.filter(row => row.slug.startsWith('pce-2026-'))
    const output = series('gdp').releases
    expect(personal.filter(row => row.eligibleForPrice)).toHaveLength(10)
    for (const p of personal) {
      const g = output.find(row => row.effectiveAt === p.effectiveAt)!
      const a = event(p.slug)
      const b = event(g.slug)
      expect(a.companion).toMatchObject({ slug: g.slug, estimate: g.gdpEstimate, actual: g.context?.actual })
      expect(b.companion).toMatchObject({ slug: p.slug, actual: p.context?.actual })
      expect(b.event.sharedWindowSlug).toBe(p.slug)
      expect(b.nextEventSlug).toEqual(a.nextEventSlug)
      expect(a.nextEventSlug).not.toBe(g.slug)
      expect(g.overlayPoints).toEqual(p.overlayPoints)
      expect(g.context?.currencies).toEqual(p.context?.currencies)
      expect(b.archivedWindow).toEqual(a.archivedWindow)
      expect(g.eligibleForSurprise || p.eligibleForSurprise).toBe(false)
      if (p.slug < 'pce-2026-04') {
        expect(a.archivedWindow).toBeNull()
        expect(p.eligibleForPrice).toBe(false)
      } else {
        expect(g.overlayPoints).toHaveLength(76)
        expect(g.context?.currencies).toBeDefined()
        expect(b.archivedWindow?.slug).toBe(p.slug)
      }
    }
    const last = personal.find(r => r.slug === 'pce-2026-12-23')!
    expect(validCompanion({ ...last.companion!, slug: 'gdp-2026-12-24' }, last)).toBe(false)
    expect(beaWorkbooks(pce('12-23'), last.companion)[0].url)
      .toBe('https://apps.bea.gov/HistData/Files/Releases/GDP_and_PI/2026/Q3/Third_December-23-2026/Section2all_xls.xlsx')
    expect(personal.filter(r => r.overlappingReleases?.length).map(r => r.slug).sort())
      .toEqual(['pce-2026-04-30', 'pce-2026-10-29'])
  })

  it('counts exact pairs once in risk rankings and preserves independent samples', () => {
    const p = series('pce')
    const g = series('gdp')
    const rank = () => rankSeries([p, g], { start: 0, end: 15, side: 'long', limit: 0.1 })
    expect(rank()).toMatchObject([{ paired: true, catalyst: { shortTitle: 'PCE + GDP' } }])
    const row = g.releases.find(r => r.eligibleForPrice)!
    delete row.companion
    expect(rank()).toHaveLength(2)
  })

  it('rejects split window revisions, unrelated aliases and duplicate recordings', () => {
    const { catalysts, events, windowsByKey } = loadMacroInputs() as {
      events: MacroEventsCatalog
      catalysts: MacroCatalystsCatalog
      windowsByKey: Map<string, MacroWindowFile>
    }
    const invalid = () => validateMacroCatalog(catalysts, events, windowsByKey).some(issue => issue.code === 'invalid_shared_window')
    const entry = events.events.find(e => e.slug === 'gdp-2026-12-23')!
    expect(invalid()).toBe(false)
    entry.sharedWindowSlug = 'pce-2026-11-25'
    expect(invalid()).toBe(true)
    entry.sharedWindowSlug = 'pce-2026-12-23'
    const revision = entry.activeWindowRevision!
    entry.activeWindowRevision = revision + 1
    expect(invalid()).toBe(true)
    entry.activeWindowRevision = revision
    windowsByKey.set(entry.slug + '/' + String(revision), windowsByKey.get(entry.sharedWindowSlug + '/' + String(revision))!)
    expect(invalid()).toBe(true)
  })

  it('completes the first-quarter calendar and follows the US daylight saving change', () => {
    for (const slug of ['nfp-2027-02-05', 'nfp-2027-03-05', 'cpi-2027-02-11', 'cpi-2027-03-10', 'ppi-2027-03-12']) {
      const { event: record } = event(slug)
      expect(record.effectiveAt).toBe(slug.slice(4) + 'T13:30:00Z')
      expect(record.referencePeriod).toBe(slug.includes('2027-02') ? '2027-01' : '2027-02')
    }
    for (const [i, date] of ['01-28', '02-25', '03-31'].entries()) {
      const g = event('gdp-2027-' + date)
      expect(g.event.gdpEstimate).toBe(estimates[i])
      expect(g.event.referencePeriod).toBe('2026-Q4')
      expect(g.companion?.referencePeriod).toBe(['2026-12', '2027-01', '2027-02'][i])
      expect(g.companion?.effectiveAt).toBe('2027-' + date + (i === 2 ? 'T12:30:00Z' : 'T13:30:00Z'))
    }
  })
})
