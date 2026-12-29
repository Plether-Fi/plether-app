import { readFileSync } from 'node:fs'
import { join } from 'node:path'
import { describe, expect, it } from 'vitest'
import type { MacroEventSnapshot, MacroManifest, MacroSeriesSnapshot } from '../types'
import { median, SAMPLE_MEDIAN_MIN } from '../math'
import { adverse, groupPaths, measureRisk, move, rankSeries, releasePaths } from './analysis'
import { percent } from './format'
import { LIMITS, readRisk, readWindow, scannerLink } from './selection'

function published<T>(path: string): T {
  return JSON.parse(readFileSync(join('public', path), 'utf8')) as T
}

const manifest = published<MacroManifest>('/macro/current.json')
const series = Object.values(manifest.seriesAssets).map(path => published<MacroSeriesSnapshot>(path))
const payrolls = series.find(snapshot => snapshot.catalyst.key === 'nfp')!
const dec = releasePaths(payrolls).find(path => path.row.slug === 'nfp-2026-12-04')!
const defaults = { side: 'long', start: 0, end: 15, limit: 0.15 } as const

describe('PLXY release studies', () => {
  it('reproduces the published 15-minute scenario counts and medians for every timed release', () => {
    for (const entry of manifest.events) {
      const { catalyst, peers, cohort } = published<MacroEventSnapshot>(entry.assetPath)
      const paths = releasePaths({ catalyst, releases: peers })
      if (entry.timingPrecision === 'day_only') {
        expect(entry.effectiveAt).toBeNull()
        expect(paths.every(p => p.row.timingPrecision === 'confirmed_minute' && p.row.slug !== entry.slug)).toBe(true)
      }
      expect(paths, entry.slug).toHaveLength(cohort.eligiblePriceCount)
      const sizes = paths.map(path => Math.abs(move(path, 0, 15)))
      expect(sizes.length >= SAMPLE_MEDIAN_MIN ? median(sizes) : null, entry.slug).toEqual(cohort.medianAbs15mPct)
      for (const scenario of cohort.scenarios) {
        const values = groupPaths(paths, scenario.direction).map(path => move(path, 0, 15))
        expect(values, entry.slug).toHaveLength(scenario.eligibleReturnCount)
        expect(values.filter(v => v > 0), entry.slug).toHaveLength(scenario.usdUpCount)
        expect(values.filter(v => v < 0), entry.slug).toHaveLength(scenario.usdDownCount)
        expect(values.length >= SAMPLE_MEDIAN_MIN ? median(values) : null, entry.slug).toEqual(scenario.median15mPct)
      }
    }
  })

  it('matches the source candle closes for every eligible path and selectable window', () => {
    let compared = 0
    for (const snapshot of series) {
      for (const path of releasePaths(snapshot)) {
        const summary = manifest.events.find(event => event.slug === path.row.slug)!
        const archive = published<MacroEventSnapshot>(summary.assetPath).archivedWindow!
        const closes = new Map(archive.candles.map(c => [
          c.offsetMinutes, Number(BigInt(archive.displayPriceCap) - BigInt(c.rawClosePrice)),
        ]))
        for (const end of [1, 5, 15, 30, 60, 90].filter(t => t < path.returns.length)) {
          for (let start = 0; start < end; start++) {
            const price = closes.get(start)!
            const change = (t: number) => 100 * (closes.get(t)! / price - 1)
            const moves = Array.from({ length: end - start + 1 }, (_, idx) => change(start + idx))
            expect(move(path, start, end)).toBeCloseTo(change(end), 10)
            for (const side of ['long', 'short'] as const) {
              const losses = moves.map(v => side === 'short' ? v : -v)
              const result = adverse(path, { start, end }, side, 0.15)
              expect(result.worst).toBeCloseTo(Math.max(...losses), 10)
              expect(result.at).toBe(start + losses.indexOf(Math.max(...losses)))
              const first = losses.findIndex(v => v >= 0.15)
              expect(result.firstHit).toBe(first < 0 ? null : first + start)
            }
            compared++
          }
        }
      }
    }
    expect(compared).toBeGreaterThan(0)
  })

  it('rebases at the selected close and preserves the initial denominator across each comparison', () => {
    expect(move(dec, 0, 15)).toBeCloseTo(-0.368165, 6)
    expect(move(dec, 5, 15)).toBeCloseTo(0.023913, 6)
    expect(groupPaths([dec], 'negative')).toEqual([dec])
    expect(groupPaths([dec], 'positive')).toEqual([])
    expect(groupPaths([{ ...dec, row: { ...dec.row, eligibleForSurprise: false } }], 'negative')).toEqual([])
  })

  it('does not bridge gaps, substitute missing prices or treat a Tokyo session as a timed event', () => {
    const omit = (offset: number) => ({
      ...dec.row, overlayPoints: dec.row.overlayPoints.filter(p => p.offsetMinutes !== offset),
    })
    const paths = releasePaths({ ...payrolls, releases: [
      omit(0), omit(6), omit(45),
      { ...dec.row, timingPrecision: 'day_only' },
      { ...dec.row, schedulingStatus: 'cancelled' },
      { ...dec.row, eligibleForPrice: false },
      { ...dec.row, timingPrecision: 'tentative' },
    ] })
    expect(paths).toHaveLength(1)
    expect(measureRisk(paths, defaults).observations).toHaveLength(1)
    expect(measureRisk(paths, { ...defaults, end: 60 }).observations).toHaveLength(0)
  })

  it('counts exact threshold hits, reports the first hit and keeps the worst minute separate', () => {
    const path = { ...dec, returns: [0, -0.15, 0.2, -0.3, -0.3, 0] }
    const window = { start: 0, end: 5 }
    expect(adverse(path, window, 'long', 0.15)).toEqual({ firstHit: 1, worst: 0.3, at: 3 })
    expect(adverse(path, window, 'short', 0.15)).toEqual({ firstHit: 2, worst: 0.2, at: 2 })
    expect(adverse(path, window, 'short', 0.25).firstHit).toBeNull()
    expect(adverse(path, { start: 0, end: 1 }, 'short', 0.15).worst).toBe(0)
    expect(measureRisk([path], { ...defaults, end: 5 }).typical).toBeNull()
    expect(percent(-0.00001, 3, true)).toBe('−<0.001%')
  })

  it('sorts by hit fraction then worst adverse move and leaves empty series unranked', () => {
    for (const limit of LIMITS) {
      const results = rankSeries(series, { ...defaults, limit })
      expect(results.length).toBeGreaterThan(0)
      for (const [i, result] of results.entries()) {
        expect(result.observations.length).toBeGreaterThan(0)
        expect(result.fraction).toBe(result.hits / result.observations.length)
        if (!i) continue
        expect(result.fraction).toBeLessThanOrEqual(results[i - 1].fraction)
        if (result.fraction === results[i - 1].fraction) expect(result.worst).toBeLessThanOrEqual(results[i - 1].worst)
      }
    }
  })

  it('round-trips an inspection URL and bounds invalid time or threshold parameters', () => {
    const settings = { start: 12, end: 60, limit: 0.2, side: 'short' } as const
    const inspect = new URL(scannerLink('fomc', settings, true), 'https://test.invalid')
    expect(inspect.searchParams.get('scan')).toBe('1')
    expect(readRisk(inspect.searchParams)).toEqual(settings)
    expect(readRisk(new URLSearchParams('start=15&end=15&limit=-1&side=invalid'))).toEqual(defaults)
    expect(readWindow(new URLSearchParams('start=3.5&end=90'), [15, 60])).toEqual({ start: 0, end: 15 })
  })
})
