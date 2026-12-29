// @vitest-environment node

import { readFileSync } from 'node:fs'
import { join } from 'node:path'
import { afterEach, describe, expect, it, vi } from 'vitest'
// @ts-expect-error -- CLI scripts are pure ESM .mjs modules
import { loadMacroInputs } from '../../scripts/macro-io.mjs'
// @ts-expect-error -- CLI scripts are pure ESM .mjs modules
import { prepareBojReport, readBojDecision, readBojOutlook } from '../../scripts/prepare-boj-report.mjs'
import { getMacroEventSnapshot, getMacroSeriesSnapshot } from '../api/macro'
import { bojVote, tokyoDate, type BojReport } from './boj'
import { matchesBojEvent, validBojPrior, validBojProjections } from './bojValidation'
import { alignBojSession } from './bojWindow'
import { reportIssue } from './reportValidation'
import type { MacroEventSnapshot, MacroManifest, MacroSeriesSnapshot, MacroWindowFile } from './types'
import { validateMacroCatalog } from './validation'

const load = <T>(path: string): T => JSON.parse(readFileSync(path, 'utf8')) as T
const manifest = load<MacroManifest>('public/macro/current.json')
const eventPath = (day: string) => manifest.events.find(e => e.slug === 'boj-' + day)!.assetPath
const snapshot = (day: string) => load<MacroEventSnapshot>(join('public', eventPath(day)))
const series = () => load<MacroSeriesSnapshot>(join('public', manifest.seriesAssets.boj!))
const archive = ['01-23', '03-19', '04-28', '06-16', '07-31', '09-18', '10-30', '12-18']

function decision(day: string) {
  const r = snapshot('2026-' + day).event.values.report
  if (r?.kind !== 'boj') throw new Error('Missing BoJ report')
  return r
}

function check(r: BojReport) {
  return reportIssue(r, {
    catalyst: 'boj', referencePeriod: r.referencePeriod, effectiveAt: r.publishedAt,
    actual: r.headline, asOf: manifest.asOf,
  })
}

afterEach(() => vi.unstubAllGlobals())

describe('BoJ decisions', () => {
  it('pins the minute from each release, three rates, effective dates and named votes', () => {
    const rows = series().releases.filter(row => row.effectiveAt?.startsWith('2026-'))
    expect(rows).toHaveLength(8)
    expect(rows.filter(row => row.eligibleForPrice)).toHaveLength(6)
    expect(rows.filter(row => row.eligibleForSurprise)).toHaveLength(6)
    let previous = 75
    for (const [i, day] of archive.entries()) {
      const row = rows.find(row => row.slug === 'boj-2026-' + day)!
      const r = decision(day)
      expect(r).toEqual(row.context?.report)
      expect(check(r)).toBeNull()
      const minute = ['03:07', '02:46', '03:04', '03:19', '03:11', '02:54', '03:02', '02:53'][i]
      const headline = [75, 75, 75, 100, 100, 125, 125, 150][i]
      expect(r).toMatchObject({
        publishedAt: '2026-' + day + 'T' + minute + ':00Z', releasePage: [2, 3, 2, 6, 2, 6, 3, 6][i],
        headline, deposit: headline, lending: headline + 25,
        effectiveOn: ['2025-12-22', '2026-06-17', '2026-09-24', '2026-12-21'][(headline - 75) / 25],
        previous: { headline: previous, deposit: previous, lending: previous + 25 },
      })
      expect(row.effectiveAt).toBe(r.publishedAt)
      expect(row.policyAction).toBe(previous === headline ? 'hold' : 'hike')
      expect(bojVote(r)).toBe(['8–1', '8–1', '6–3', '7–1', '8–1', '7–2', '8–1', '7–2'][i])
      expect(r.vote.against.every(d => d.preferred === (previous === headline ? headline + 25 : previous))).toBe(true)
      expect(r.vote.absent).toEqual(i === 3 ? ['Ueda Kazuo'] : [])
      expect(r.conference?.startsAt).toBe('2026-' + day + 'T06:30:00Z')
      expect(r.conference?.speaker).toBe(i === 3 ? 'Deputy Governor Uchida Shinichi' : 'Governor Ueda Kazuo')
      expect(!!r.opinions).toBe(true)
      expect(!!r.minutes).toBe(i < 7)
      if (i < 2) {
        expect(row.context?.forecast).toBeNull()
        expect(row.surprise.direction).toBe('unclassified')
        expect(row.eligibleForPrice).toBe(false)
        expect(row.overlayPoints).toEqual([])
      }
      previous = headline
    }
    const june = decision('06-16')
    expect(june.vote.against.map(d => d.member)).toEqual(['Asada Toichiro'])
    expect(june.operations.motion?.against).toEqual(['Tamura Naoki'])
    expect(june.vote.for).toContain('Tamura Naoki')
    expect(june.wording).toContain('Takata')
    expect(decision('09-18').operations.motion?.against).toEqual([])
    expect(decision('10-30').operations.nextEtf).toEqual({ from: '2027-01', annual: 860 })
    expect(tokyoDate(decision('12-18').opinions!.publishedAt)).toBe('2026-12-28')
  })

  it('advances statements each meeting but only compares forecasts across Outlook rounds', () => {
    let previous = '2025-12-19'
    let outlook = '2025-10-30'
    for (const day of archive) {
      const { event, bojPrior } = snapshot('2026-' + day)
      expect(validBojPrior(bojPrior!, event.effectiveAt!, manifest.asOf)).toBe(true)
      expect(bojPrior?.statement?.publishedAt.slice(0, 10)).toBe(previous)
      expect(bojPrior?.projections?.publishedAt.slice(0, 10)).toBe(outlook)
      expect(bojPrior?.projectionSlug).toBe(outlook.startsWith('2025') ? undefined : 'boj-' + outlook)
      const r = decision(day)
      expect(r.previous.sourceUrl).toBe(bojPrior?.statement?.sourceUrl)
      expect(!!r.projections).toBe(event.projectionsScheduled)
      previous = '2026-' + day
      if (r.projections) outlook = previous
    }
    const editions = archive.flatMap(day => decision(day).projections ?? [])
    expect(editions.map(p => p.tablePage)).toEqual([9, 10, 10, 10])
    expect(editions.map(p => p.horizons['2026'])).toMatchObject([
      { gdp: { median: 10 }, cpi: { median: 19 }, exEnergy: { median: 22 } },
      { gdp: { median: 5 }, cpi: { median: 28 }, exEnergy: { median: 26 } },
      { gdp: { median: 6 }, cpi: { median: 25 }, exEnergy: { median: 25 } },
      { gdp: { median: 7 }, cpi: { median: 25 }, exEnergy: { median: 24 } },
    ])
    expect(editions[1].horizons['2025']).toEqual({ gdp: { low: 10, median: 10, high: 10 },
      cpi: { actual: 27 }, exEnergy: { actual: 30 } })
    for (const day of ['2027-01-22', '2027-03-18']) {
      const next = snapshot(day)
      expect(next.event.timingPrecision).toBe('day_only')
      expect(next.event.effectiveAt).toBeNull()
      expect(next.event.values.report).toBeUndefined()
      expect(next.bojPrior?.projectionSlug).toBe('boj-2026-10-30')
      expect(next.cohort.eligiblePriceCount).toBe(6)
    }
  })

  it('reconstructs exact decision windows from immutable first revisions and retains both independent baselines', () => {
    // Pre-implementation calculations from the archive audit, in 0.0001%.
    const returns = [[-597, -670, -608, 679], [25, 588, 857, -900], [498, 12, 365, 584],
      [464, 178, -21, 425], [-464, 194, 147, -234], [112, 276, 351, 1389]]
    for (const [i, day] of archive.slice(2).entries()) {
      const s = snapshot('2026-' + day)
      const raw = load<MacroWindowFile>('data/macro/windows/' + s.event.slug + '/1.json')
      const at = s.event.effectiveAt!
      const win = alignBojSession(raw, at, 2)!
      expect(s.event.sessionWindow?.archiveRevision).toBe(1)
      expect(s.archivedWindow).toEqual(win)
      expect(win.candles).toHaveLength(76)
      expect(win.candles[15].timestamp + 60).toBe(Date.parse(at) / 1000)
      expect(win.candles[15].offsetMinutes).toBe(0)
      expect(win.inputDigest).toBe(raw.inputDigest)
      expect(s.archivedSessionMetrics?.points).toHaveLength(120)
      expect(s.reactionContext?.session?.minutesBetween).toBe(119)
      expect(s.reactionContext?.session?.currencies?.changes[119]).toBeDefined()
      expect(s.reactionContext?.conference?.currencies?.changes[60]).toBeDefined()
      const actual = [s.archivedMetrics?.return15m.returnPct, s.archivedMetrics?.return60m.returnPct,
        s.reactionContext?.session?.returnPct, s.reactionContext?.conference?.return60mPct]
      expect(actual.map(v => Math.round(v! * 10000))).toEqual(returns[i])
      expect(alignBojSession(raw, at, 1)).toBeNull()
      expect(alignBojSession({ ...raw, missingOffsets: [45] }, at, 2)).toBeNull()
      expect(alignBojSession({ ...raw, finalizedThrough: win.windowEnd - 60 }, at, 2)).toBeNull()
      expect(alignBojSession({ ...raw, candles: raw.candles.filter(c => c.offsetMinutes !== 45) }, at, 2)).toBeNull()
    }
  })
})

describe('BoJ validation and offline preparation', () => {
  it('rejects invalid votes, records from the future, wrong editions and invented outturns', () => {
    const r = decision('06-16')
    const { vote } = r
    expect(check({ ...r, deposit: r.headline + 1 })).toMatch(/rates/)
    expect(check({ ...r, previous: { ...r.previous, deposit: 0, lending: 50 } })).toMatch(/rates/)
    expect(check({ ...r, vote: { ...vote, absent: [] } })).toMatch(/attendance/)
    expect(check({ ...r, vote: { ...vote, absent: [vote.for[0]] } })).toMatch(/vote/)
    expect(check({ ...r, vote: { ...vote, against: [{ ...vote.against[0], preferred: 100 }] } })).toMatch(/alternative/)
    expect(check({ ...r, operations: { ...r.operations, motion: { ...r.operations.motion!, against: vote.absent } } })).toMatch(/motion/)
    expect(check({ ...r, operations: { ...r.operations, salesUrl: decision('10-30').operations.salesUrl } })).toMatch(/operations/)
    expect(check({ ...r, effectiveOn: r.previous.effectiveOn })).toMatch(/effective/)
    expect(check({ ...r, previous: { ...r.previous, sourceUrl: r.sourceUrl } })).toMatch(/previous/)
    expect(check({ ...r, sourceUrl: r.sourceUrl + '?redirect=external' })).toMatch(/source/)
    expect(check({ ...r, conference: { ...r.conference!, startsAt: r.publishedAt } })).toMatch(/conference/)
    expect(check({ ...r, opinions: decision('04-28').opinions })).toMatch(/record/)
    expect(check({ ...r, capturedAt: r.publishedAt, verifiedAt: r.publishedAt, conference: undefined })).toMatch(/record/)
    const p = decision('04-28').projections!
    expect(validBojProjections(p, p.publishedAt)).toBe(false)
    expect(validBojProjections({ ...p, sourceUrl: r.sourceUrl }, manifest.asOf)).toBe(false)
    expect(validBojProjections({ ...p, horizons: { ...p.horizons, '2025': p.horizons['2026'] } }, manifest.asOf)).toBe(false)
    const valid = (field: object) => validBojProjections({ ...p,
      horizons: { ...p.horizons, '2026': { ...p.horizons['2026']!, ...field } } }, manifest.asOf)
    for (const bad of [{ cpi: { actual: 28 } }, { exEnergy: { low: 25, median: 26, high: 24 } }, { gdp: null }]) {
      expect(valid(bad)).toBe(false)
    }
    const { event, bojPrior } = snapshot('2026-06-16')
    expect(validBojPrior({ ...bojPrior, projectionSlug: 'boj-2026-01-23' }, r.publishedAt, manifest.asOf)).toBe(false)
    expect(validBojPrior({ statement: r }, r.publishedAt, manifest.asOf)).toBe(false)
    expect(matchesBojEvent(r, { ...event, policyAction: 'hold' })).toBe(false)
    expect(matchesBojEvent(r, { ...event, timingPrecision: 'day_only' })).toBe(false)
    expect(matchesBojEvent(r, { ...event, projectionsScheduled: true })).toBe(false)
  })

  it('rejects a changed session alignment or a previous facility rate inconsistent with the preceding decision', () => {
    const { catalysts, events, windowsByKey } = loadMacroInputs()
    const issues = () => validateMacroCatalog(catalysts, events, windowsByKey).map(i => i.code)
    expect(issues()).toEqual([])
    const slug = 'boj-2026-12-18'
    const win: MacroWindowFile = windowsByKey.get(slug + '/2')
    win.candles[14].sampleCount++
    const report = events.events.find((e: { slug: string }) => e.slug === slug).values.report
    report.previous.lending++
    expect(issues()).toEqual(expect.arrayContaining(['invalid_boj_alignment', 'invalid_boj_history']))
  })

  it('drops a damaged optional report without losing a verified headline, session or the other decisions', async () => {
    const path = eventPath('2026-06-16')
    const data = snapshot('2026-06-16')
    const timeline = series()
    data.bojPrior!.projections!.sourceUrl = 'https://example.com/future'
    vi.stubGlobal('fetch', vi.fn(async (url: string) => Response.json(url === path ? data : timeline)))
    const clean = await getMacroEventSnapshot(path)
    expect(clean.bojPrior).toBeUndefined()
    expect(clean.event.values.report).toBeDefined()
    expect(clean.archivedSessionMetrics?.points).toHaveLength(120)
    data.archivedSessionMetrics!.points[0].timestamp++
    const damaged = await getMacroEventSnapshot(path)
    expect(damaged.archivedSessionMetrics).toBeUndefined()
    expect(damaged.archivedMetrics?.return15m).toEqual(clean.archivedMetrics?.return15m)
    data.event.projectionsScheduled = true
    expect((await getMacroEventSnapshot(path)).event.values.report).toBeUndefined()
    const item = timeline.releases.find(row => row.slug === data.event.slug)!
    item.context!.report!.sourceUrl = 'https://example.com/'
    const result = await getMacroSeriesSnapshot(manifest.seriesAssets.boj!)
    const june = result.releases.find(row => row.slug === data.event.slug)!
    expect(june.context?.report).toBeUndefined()
    expect(june.context?.actual).toBe(100)
    expect(june.return15mPct).toBe(item.return15mPct)
    expect(june.context?.session).toEqual(item.context?.session)
    expect(result.releases.filter(r => r.context?.report)).toHaveLength(7)
  })

  it('parses the dated tally, absence and facility changes and verifies the reviewed meeting records', () => {
    const event = snapshot('2026-06-16').event
    const r = decision('06-16')
    const text = [
      'June 16, 2026 Bank of Japan Change in the Guideline for Money Market Operations',
      '7-1 majority vote overnight call rate to remain at around 1.0 percent',
      '7-1 majority vote, to change the interest rates applied to its measures',
      'reserve balances) will be 1.0 percent. under the complementary lending facility will be 1.25 percent.',
      'effective from June 17, 2026. effective from June 17, 2026.',
      'Voting for the action: HIMINO Ryozo, UCHIDA Shinichi, NAKAGAWA Junko, TAKATA Hajime,',
      'TAMURA Naoki, KOEDA Junko, and MASU Kazuyuki. Voting against the action: ASADA Toichiro.',
      'Absent: UEDA Kazuo. Preferred to maintain the guideline.\f\f\f\f\fPolicy Board members present:',
      'HIMINO Ryozo, Chairman (Deputy Governor)\nUCHIDA Shinichi\nNAKAGAWA Junko\nTAKATA Hajime',
      'TAMURA Naoki\nKOEDA Junko\nMASU Kazuyuki\nASADA Toichiro\n[Others present]\nRelease dates and times:',
      'Change in the Guideline for Money Market Operations -- Tuesday, June 16 at 12:19',
      'Summary of Opinions -- Wednesday, June 24 at 8:50',
      'Minutes of the Monetary Policy Meeting -- Wednesday, August 5 at 8:50',
    ].join('\n')
    const prepare = (decision: string) => prepareBojReport({ event, review: { ...r, against: r.vote.against }, decision, now: manifest.asOf })
    expect(prepare(text)).toEqual(r)
    for (const bad of ['12:19', '1.25 percent', '7-1', 'UEDA Kazuo', 'June 24', 'June 17', 'TAKATA Hajime']) {
      expect(() => prepare(text.replace(bad, 'invalid')), bad).toThrow()
    }
    const unanimous = text.replaceAll('7-1 majority vote', 'unanimous vote').replace(/Voting for[^]*?guideline\.\f/, '\f')
    expect(() => readBojDecision(unanimous, r.previous, [])).toThrow(/attendance/)
    const all = unanimous.replace('members present:', 'members present:\nUEDA Kazuo')
    expect(readBojDecision(all, r.previous, []).vote.for).toHaveLength(9)
  })

  it('reads the majority bands and ignores the earlier round printed between forecast rows', () => {
    const p = decision('04-28').projections!
    const table = [
      'April 28, 2026 Bank of Japan' + '\f'.repeat(9) + 'Forecasts of the Majority of the Policy Board Members',
      '+1.0 to +1.0', 'Fiscal 2025 +2.7 +3.0', '[+1.0]',
      '+0.8 to +0.9 +2.7 to +2.8 +2.9 to +3.1', 'Forecasts made in January 2026', '[+0.9] [+2.7] [+3.0]',
      '+0.4 to +0.7 +2.8 to +3.0 +2.5 to +2.7', 'Fiscal 2026', '[+0.5] [+2.8] [+2.6]',
      '+0.6 to +0.8 +2.3 to +2.4 +2.6 to +2.7', 'Fiscal 2027', '[+0.7] [+2.3] [+2.6]',
      '+0.7 to +0.8 +2.0 to +2.2 +2.1 to +2.4', 'Fiscal 2028', '[+0.8] [+2.0] [+2.2]',
    ].join('\n')
    const parse = (input: string) => readBojOutlook(input, p.publishedAt, p)
    expect(parse(table)).toEqual(p)
    expect(() => parse(table.replace('Fiscal 2027', 'Fiscal 2026'))).toThrow()
    expect(() => parse(table.replace('[+0.5]', '[+1.5]'))).toThrow()
    expect(() => parse(table.replace('April 28', 'April 27'))).toThrow()
  })
})
