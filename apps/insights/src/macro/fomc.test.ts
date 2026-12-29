// @vitest-environment node

import { readFileSync } from 'node:fs'
import { join } from 'node:path'
import { afterEach, describe, expect, it, vi } from 'vitest'
import { getMacroEventSnapshot, getMacroSeriesSnapshot } from '../api/macro'
import { dotCount, fedSource, type FomcReport } from './fomc'
import { validFomcPrior, validSep } from './fomcValidation'
import { reportIssue } from './reportValidation'
import type { MacroEventSnapshot, MacroManifest, MacroSeriesSnapshot } from './types'

const load = <T>(path: string): T => JSON.parse(readFileSync(join('public', path), 'utf8')) as T
const manifest = load<MacroManifest>('/macro/current.json')
const eventPath = (day: string) => manifest.events.find(e => e.slug === 'fomc-' + day)!.assetPath
const snapshot = (day: string) => load<MacroEventSnapshot>(eventPath(day))
const series = () => load<MacroSeriesSnapshot>(manifest.seriesAssets.fomc!)
const archive = ['01-28', '03-18', '04-29', '06-17', '07-29', '09-16', '10-28', '12-09']
function decision(day: string) {
  const report = snapshot('2026-' + day).event.values.report
  if (report?.kind !== 'fomc') throw new Error('Missing FOMC report')
  return report
}

function check(r: FomcReport) {
  return reportIssue(r, {
    catalyst: 'fomc', referencePeriod: r.referencePeriod, effectiveAt: r.publishedAt,
    actual: r.headline, asOf: manifest.asOf,
  })
}

afterEach(() => vi.unstubAllGlobals())

describe('FOMC decisions and dated forecasts', () => {
  it('backfills eight matching event and series reports without expanding the forecast or PLXY sample', () => {
    const rows = series().releases.filter(row => row.effectiveAt?.startsWith('2026-'))
    expect(rows).toHaveLength(8)
    expect(rows.filter(r => r.eligibleForPrice)).toHaveLength(6)
    expect(rows.filter(r => r.eligibleForSurprise)).toHaveLength(6)
    let upper = 375
    for (const [index, day] of archive.entries()) {
      const r = decision(day)
      expect(check(r)).toBeNull()
      const row = rows.find(row => row.slug === 'fomc-2026-' + day)!
      expect(r).toEqual(row.context?.report)
      expect(row.context?.actual).toBe(r.headline)
      expect(r.previousUpper).toBe(upper)
      expect(r.previousLower).toBe(upper - 25)
      upper = [375, 375, 375, 375, 375, 400, 400, 425][index]
      expect(r.headline).toBe(upper)
      expect(r.lower).toBe(upper - 25)
      expect(r.vote.inFavor).toBe([10, 11, 8, 12, 9, 12, 10, 12][index])
      expect(r.vote.inFavor + r.vote.dissenters.length).toBe(12)
      expect(r.vote.supporters !== undefined).toBe(index < 3)
      expect(r.minutes !== undefined).toBe(index < 7)
      expect(r.conference?.preliminary).toBe(index === 7)
      expect(r.implementation.sourceUrl).toBe(fedSource(r.publishedAt, 'implementation'))
      if (index < 2) {
        expect(row.context?.forecast).toBeNull()
        expect(row.surprise).toMatchObject({ direction: 'unclassified', deltaScaledInt: null })
        expect(row.eligibleForPrice).toBe(false)
      }
    }
    const next = snapshot('2027-01-27')
    expect(next.peers).toHaveLength(8)
    expect(next.peers.slice(-2).every(p => p.firstActualText === null && p.policyAction === null)).toBe(true)
    expect(next.cohort.eligiblePriceCount).toBe(6)
    expect(next.event.projectionsScheduled).toBe(false)
    expect(snapshot('2027-03-17').event.projectionsScheduled).toBe(true)
  })

  it('separates support for a hold from support for its wording, and Board votes from policy votes', () => {
    const april = decision('04-29')
    expect(april.vote.dissenters.map(d => [d.name, d.preferredChangeBp, d.reason])).toEqual([
      ['Stephen I. Miran', -25, 'rate'], ['Beth M. Hammack', 0, 'guidance'],
      ['Neel Kashkari', 0, 'guidance'], ['Lorie K. Logan', 0, 'guidance'],
    ])
    expect(april.implementation).toMatchObject({ reserveVote: 'unanimous', creditVote: 'unanimous' })
    const july = decision('07-29')
    expect(july.vote.dissenters.map(d => d.name)).toEqual(april.vote.dissenters.slice(1).map(d => d.name))
    expect(july.vote.dissenters.every(d => d.preferredChangeBp === 25 && d.reason === 'rate')).toBe(true)
    expect(decision('12-09').implementation).toMatchObject({
      effectiveOn: '2026-12-10', reverseRepo: 400, reserveInterest: 415, standingRepo: 425, primaryCredit: 425,
    })
  })

  it('uses the immediately preceding statement and last actual SEP, including the 2025 baseline', () => {
    let previous = '2025-12-10'
    let sep = previous
    for (const day of archive) {
      const { event, fomcPrior } = snapshot('2026-' + day)
      expect(validFomcPrior(fomcPrior!, event.effectiveAt!)).toBe(true)
      expect(fomcPrior?.statement?.publishedAt.slice(0, 10)).toBe(previous)
      expect(fomcPrior?.projections?.publishedAt.slice(0, 10)).toBe(sep)
      expect(fomcPrior?.projectionSlug).toBe(sep.startsWith('2025') ? undefined : 'fomc-' + sep)
      previous = '2026-' + day
      const r = decision(day)
      expect(!!r.projections).toBe(event.projectionsScheduled)
      if (r.projections) sep = previous
    }
    expect(snapshot('2027-03-17').fomcPrior?.statement?.publishedAt).toBe(decision('12-09').publishedAt)
    expect(snapshot('2027-01-27').event.values.report).toBeUndefined()
  })

  it('retains the printed medians and exact dots, with different counts by horizon', () => {
    const editions = archive.flatMap(day => decision(day).projections ?? [])
    expect(editions).toHaveLength(4)
    expect(editions.map(r => Object.values(r.horizons).map(dotCount))).toEqual([
      [19, 19, 19, 19], [18, 18, 17, 18], [18, 18, 17, 17, 18], [18, 18, 17, 17, 18],
    ])
    expect(editions.map(r => r.horizons['2027'].funds[0])).toEqual([31, 36, 41, 46])
    expect(editions.map(r => r.horizons['2026'].core?.[0])).toEqual([27, 33, 34, 33])
    expect(editions[3].horizons['2027'].dots).toEqual([[3625, 1], [4625, 9], [4875, 8]])
    expect(editions[1].horizons['2029']).toBeUndefined()
    expect(editions[2].horizons.longer.core).toBeNull()
    expect(editions[2].horizons.longer.funds[0]).toBe(32)
    for (const release of editions) {
      expect(validSep(release)).toBe(true)
      for (const horizon of Object.values(release.horizons)) {
        for (const bins of Object.values(horizon.distribution)) {
          if (bins) expect(bins.reduce((total, [, count]) => total + count, 0)).toBe(dotCount(horizon))
        }
      }
    }
  })

  it('rejects inconsistent rates, voters, times, quantiles, participant counts and links', () => {
    const r = decision('04-29')
    const vote = r.vote
    expect(check({ ...r, lower: 375 })).toMatch(/range/)
    expect(check({ ...r, vote: { ...vote, inFavor: 9 } })).toMatch(/vote/)
    expect(check({ ...r, vote: { ...vote, supporters: [...vote.supporters!.slice(1), vote.dissenters[0].name] } })).toMatch(/roll call/)
    expect(check({ ...r, minutes: { ...r.minutes!, releasedOn: '2026-04-28' } })).toMatch(/minutes/)
    expect(check({ ...r, implementation: { ...r.implementation, effectiveOn: '2026-02-31' } })).toMatch(/implementation/)
    expect(check({ ...r, conference: { ...r.conference!, sourceUrl: r.sourceUrl } })).toMatch(/conference/)
    vote.dissenters[1].preferredChangeBp = 25
    expect(check(r)).toMatch(/preference/)
    const prior = snapshot('2026-12-09').fomcPrior!
    expect(validFomcPrior(prior, '2026-09-16T18:00:00Z')).toBe(false)
    expect(validFomcPrior(prior, '2027-01-27T19:00:00Z', '2026-09-10T18:00:00Z')).toBe(false)
    expect(validFomcPrior({ ...prior, projectionSlug: 'fomc-2026-10-28' }, decision('12-09').publishedAt)).toBe(false)
    const release = decision('12-09').projections!
    const h = release.horizons['2027']
    const bad = (data: unknown) => validSep({ ...release, horizons: { ...release.horizons, '2027': data } } as typeof release)
    expect(bad({ ...h, dots: [[3625, 1], [4625, 8], [4875, 8]] })).toBe(false)
    expect(bad({ ...h, dots: [[3625, 1], [4600, 9], [4875, 8]] })).toBe(false)
    expect(bad({ ...h, funds: [47, 46, 49, 36, 49] })).toBe(false)
    expect(bad({ ...h, core: [27, 22, 30, 22, 30] })).toBe(false)
    expect(bad({ ...h, distribution: { ...h.distribution, gdp: [[15, 17]] } })).toBe(false)
    expect(bad({ ...h, distribution: null })).toBe(false)
  })

  it('discards malformed optional detail independently of the archived headline and other meetings', async () => {
    const asset = eventPath('2026-12-09')
    const event = snapshot('2026-12-09')
    const data = series()
    event.fomcPrior!.projections!.sourceUrl = 'https://example.com/future'
    vi.stubGlobal('fetch', vi.fn(async (path: string) => Response.json(path === asset ? event : data)))
    const clean = await getMacroEventSnapshot(asset)
    expect(clean.fomcPrior).toBeUndefined()
    expect(clean.event.values.report).toBeDefined()
    event.event.values.report!.sourceUrl = 'https://example.com/'
    expect((await getMacroEventSnapshot(asset)).event.values.report).toBeUndefined()
    data.releases.find(row => row.slug === event.event.slug)!.context!.report = event.event.values.report
    const result = await getMacroSeriesSnapshot(manifest.seriesAssets.fomc!)
    const december = result.releases.find(row => row.slug === event.event.slug)!
    expect(december.context?.report).toBeUndefined()
    expect(december.context?.actual).toBe(425)
    expect(result.releases.filter(r => r.context?.report)).toHaveLength(7)
  })
})
