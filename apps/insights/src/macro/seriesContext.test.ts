// @vitest-environment node

import { readFileSync } from 'node:fs'
import { describe, expect, it } from 'vitest'
// @ts-expect-error -- CLI scripts are pure ESM .mjs modules
import { decomposeWindow, weighted } from '../../scripts/macro-currencies.mjs'
// @ts-expect-error -- CLI scripts are pure ESM .mjs modules
import { loadMacroInputs } from '../../scripts/macro-io.mjs'
import { indexCurrencies } from '../hedge/reference'
import { buildMacroArtifacts } from './builder'
import type { CurrencyArchive } from './seriesContext'
import type { MacroCurrencyMoves, MacroWindowFile } from './types'

const slug = 'cpi-2026-10-14'
const windowKey = slug + '/1'
const fixture = (key = windowKey) =>
  JSON.parse(readFileSync('data/macro/windows/' + key + '.json', 'utf8')) as MacroWindowFile

// Allocate each real archived basket to one changing component and five fixed
// ones to isolate the sign, the reference minute and the exact sum.
function legsFor(win: MacroWindowFile) {
  return Object.fromEntries(indexCurrencies.map(code => [
    code, win.candles.map(point => code === 'EUR' ? Number(point.rawClosePrice) - 5_000_000 : 1_000_000),
  ]))
}

function build(archive?: CurrencyArchive) {
  const { catalysts, events, windowsByKey } = loadMacroInputs()
  return buildMacroArtifacts(catalysts, events, windowsByKey, { currencyMoves: archive })
    .seriesSnapshots.cpi?.releases.find(row => row.slug === slug)?.context
}

describe('Macro currency attribution', () => {
  it('uses the protocol weights and inverts USD-base quotes before rounding each leg', () => {
    expect(weighted('EUR', 1.175)).toBe(57_600_000)
    expect(weighted('JPY', 160)).toBe(Math.floor(625_000 * 1360 * 10_000 / 638_000))
    expect(weighted('JPY', 160)).toBeLessThan(weighted('JPY', 159))
    expect(() => weighted('JPY', 0)).toThrow('Invalid FX precision')
    expect(() => weighted('EUR', 1.000000001)).toThrow('Invalid FX precision')
  })

  it('uses the final pre-release close and reconciles every single minute of reconstructed history', () => {
    const win = fixture()
    const legs = legsFor(win)
    const series = decomposeWindow(win, legs) as MacroCurrencyMoves
    const base = win.candles.find(point => point.offsetMinutes === 0)!
    expect(series.start).toBe(Number(win.displayPriceCap) - Number(base.rawClosePrice))
    expect(series.changes[15]?.EUR).toBeGreaterThan(0)
    expect(series.changes[15]?.JPY).toBe(0)
    expect(series.changes[90]).toBeUndefined()
    legs.EUR[3]++
    expect(() => decomposeWindow(win, legs)).toThrow('Reconstructed basket differs at minute 3')
    legs.EUR.pop()
    expect(() => decomposeWindow(win, legs)).toThrow('Unsupported or incomplete window')
    expect(() => decomposeWindow({ ...win, configurationHash: 'unverified' }, legsFor(win))).toThrow('Unsupported')
  })

  it('keeps the first Tokyo close separate from a timed conference baseline', () => {
    const session = fixture('boj-2026-12-18/1')
    const conference = fixture('boj-2026-12-18/presser-1')
    const first = decomposeWindow(session, legsFor(session)) as MacroCurrencyMoves
    const second = decomposeWindow(conference, legsFor(conference)) as MacroCurrencyMoves
    expect(first.start).toBe(Number(session.displayPriceCap) - Number(session.candles[0].rawClosePrice))
    expect(Object.keys(first.changes)).toEqual(['119'])
    expect(Object.keys(second.changes)).toEqual(['1', '15', '60'])
  })

  it('ignores stale input digests, preserves the economic data, and rejects tampered changes', () => {
    const win = fixture()
    const moves = decomposeWindow(win, legsFor(win)) as MacroCurrencyMoves & { inputDigest: string }
    const archive = { [windowKey]: moves }
    expect(build(archive)?.currencies?.start).toBe(moves.start)
    expect(build({ [windowKey]: { ...moves, inputDigest: 'stale' } })).toMatchObject({
      actual: 6, forecast: 6, currencies: undefined,
    })
    expect(build()?.currencies).toBeUndefined()
    moves.changes[15]!.EUR++
    expect(() => build(archive)).toThrow('Invalid FX contributions')
  })
})
