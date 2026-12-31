import { readFileSync } from 'node:fs'
import { join } from 'node:path'
import { describe, expect, it } from 'vitest'
import { buildOgCardSvg, ogCardText, selectMacroEventOgCardData, selectMacroHubOgCardData, selectMacroSeriesOgCardData } from '../og/ogCardSvg.js'
import { ARBITRUM_ONE_CHAIN_ID, ARBITRUM_SEPOLIA_CHAIN_ID, resolvePerpsChain } from '../utils/chain'
import { buildShareTweetUrl, shareCardFilename, shareCardUrl } from '../utils/shareCard'
import { buildMacroMatrixCardSvg, buildMacroRecapCardSvg, macroCardText } from './macroCardSvg.js'
import { isMacroCardId, macroShareOptions } from './shareStories'
import type { MacroEventSnapshot, MacroManifest } from './types'
import { buildMacroEventViewModel } from './viewModel'

const load = <T>(path: string) => JSON.parse(readFileSync(join('public', path), 'utf8')) as T
const manifest = load<MacroManifest>('/macro/current.json')
const event = (slug: string) => load<MacroEventSnapshot>(manifest.events.find(row => row.slug === slug)!.assetPath)
const sepolia = manifest.network === 'sepolia'
const origin = sepolia ? 'https://insights.sepolia.plether.com' : 'https://insights.plether.com'
const chain = resolvePerpsChain(sepolia ? ARBITRUM_SEPOLIA_CHAIN_ID : ARBITRUM_ONE_CHAIN_ID)
const options = (snapshot: MacroEventSnapshot, nowMs = Date.parse(snapshot.asOf)) =>
  macroShareOptions(buildMacroEventViewModel({ snapshot, nowMs }), snapshot, chain.name, origin)

describe('Macro share stories', () => {
  it('uses the same frozen inputs for every published release, selected image, link preview and X caption', () => {
    for (const summary of manifest.events) {
      const snapshot = load<MacroEventSnapshot>(summary.assetPath)
      const choices = options(snapshot)
      if (['cancelled', 'delayed'].includes(summary.schedulingStatus)) {
        expect(choices).toHaveLength(0)
        continue
      }
      expect(choices.length, summary.slug).toBeGreaterThan(0)
      expect(new Set(choices.map(c => shareCardFilename(c.data))).size).toBe(choices.length)
      expect(new Set(choices.map(c => c.id)).size).toBe(choices.length)
      const published = JSON.parse(JSON.stringify(snapshot))
      expect(selectMacroEventOgCardData(published, origin)?.canonicalUrl).toBe(choices[0].data.canonicalUrl)
      for (const { id, data } of choices) {
        expect(isMacroCardId(id)).toBe(true)
        expect(data.canonicalUrl).toBe(origin + '/macro/' + summary.slug + '?card=' + id)
        const text = macroCardText(data)
        const params = new URL(buildShareTweetUrl(data, data.canonicalUrl)).searchParams
        expect(params.get('text')).toBe(text)
        expect(params.get('url')).toBe(data.canonicalUrl)
        const svg = data.kind === 'macro_matrix' ? buildMacroMatrixCardSvg(data) : buildMacroRecapCardSvg(data)
        const preview = selectMacroEventOgCardData(published, origin, id)
        expect(svg).toBe(buildOgCardSvg(preview))
        expect(svg).toContain('<rect width="1200" height="630" fill="#ff572d"/>')
        const plum = data.kind === 'macro_matrix' ? buildMacroMatrixCardSvg(data, '', 'plum') : buildMacroRecapCardSvg(data, '', 'plum')
        expect(plum).toBe(buildOgCardSvg(preview, 'plum'))
        expect(plum).toContain('<rect width="1200" height="630" fill="#200b18"/>')
        expect(shareCardUrl(data, origin, 'plum')).toBe(data.canonicalUrl + '&style=plum')
        expect(svg.includes('Sepolia')).toBe(sepolia)
        expect(svg).not.toMatch(/NaN|undefined|Infinity|localhost/)
      }
    }
  })

  it.each(['pce', 'gdp'])('labels both BEA prints and shared prices on %s cards without inferring a surprise', key => {
    const choices = options(event(key + '-2026-12-23'))
    const joint = choices.find(c => c.id === 'joint')!
    expect(joint.data.story).toMatchObject({
      leftLabel: 'PCE · Nov 2026 m/m', leftValue: '+0.1%', rightLabel: 'GDP · Q3 2026 ann.', rightValue: '+4.3%',
    })
    for (const [id, length] of [['15m', 16], ['60m', 61]] as const) {
      const card = choices.find(c => c.id === id)!
      const text = macroCardText(card.data)
      expect(text).toContain('PCE + GDP · Shared PLXY window')
      expect(text).toContain('Nov 2026 m/m +0.1%')
      expect(text).toContain('Q3 2026 ann. +4.3%')
      expect(text).not.toMatch(/forecast|surprise/i)
      const story = card.data.story
      expect(story?.type === 'move' && story.path).toHaveLength(length)
    }
    const early = options(event(key + '-2026-02-20'))
    expect(early.map(c => c.id)).toEqual(['joint'])
    expect(macroCardText(early[0].data)).toContain('PLXY reaction unavailable')
    expect(options(event(key + '-2027-01-28')).some(c => c.id === 'joint')).toBe(false)
  })

  it('distinguishes past releases without a reaction from future schedules, including the Tokyo session', () => {
    for (const slug of ['nfp-2026-01-09', 'boj-2026-01-23']) {
      const [card] = options(event(slug))
      expect(card.id).toBe('schedule')
      expect(macroCardText(card.data)).toContain('Past release · PLXY reaction unavailable')
      expect(buildOgCardSvg(card.data)).not.toContain('Scheduled release')
    }
    const next = options(event('nfp-2027-01-08')).find(option => option.id === 'schedule')!
    expect(macroCardText(next.data)).toContain('Scheduled release')
    expect(macroCardText(next.data)).not.toContain('unavailable')
    const tokyo = selectMacroSeriesOgCardData(manifest, 'boj', origin)
    expect(ogCardText(tokyo)).toContain('Tokyo window · UTC')
    expect(ogCardText(tokyo)).toContain('Conference · UTC')
    expect(ogCardText(selectMacroHubOgCardData(manifest, origin))).toContain('Next release ·')
  })

  it('uses locked surprises, excluding in-line reports, missing returns and later peers', () => {
    const next = event('nfp-2027-01-08')
    expect(options(next).map(card => card.id)).toEqual(['history', 'schedule'])
    expect(options(next)[0].data.story).toMatchObject({ type: 'history', matched: 8, total: 9 })
    const ppi = options(event('ppi-2027-01-14'))[0].data.story
    expect(ppi).toMatchObject({ matched: 4, total: 8, note: expect.stringMatching(/overlap/) })
    next.peers[0].effectiveAt = '2027-02-01T13:30:00Z'
    next.peers[1].return15mHasGap = true
    expect(options(next)[0].data.story).toMatchObject({ total: 7 })
    next.peers = next.peers.slice(0, 4)
    expect(options(next).map(card => card.id)).toEqual(['schedule'])
  })

  it('preserves the first release, surprise units and the published path, independent of later revisions', () => {
    const nfp = options(event('nfp-2026-12-04'))
    expect(nfp[0].data.story).toMatchObject({ type: 'breadth', directions: [-1, -1, -1, -1, -1, -1] })
    expect(nfp.find(c => c.id === 'print')?.data.story).toMatchObject({ forecast: '+90k', actual: '−6k' })
    const story = nfp.find(c => c.id === 'move')!.data.story
    expect(story?.type).toBe('move')
    if (story?.type === 'move') {
      expect(story.surprise).toBe('96k')
      expect(story.path).toHaveLength(16)
      expect(story.path?.at(-1)).toBe(story.returnPct)
    }
    const ppi = options(event('ppi-2026-10-15'))
    expect(ppi.find(c => c.id === 'move')?.data.story).toMatchObject({ surprise: '0.8 pp', surpriseLabel: 'above forecast' })
    const fed = options(event('fomc-2026-12-09'))
    expect(fed.find(c => c.id === 'move')?.data.story).toMatchObject({ surprise: '4.25%', surpriseLabel: 'as forecast' })
    expect(fed[0].data.story).toMatchObject({ type: 'reversal', leftValue: '+0.42%', rightValue: '−0.07%' })
  })

  it('preserves pre-release history and schedule links after publication', () => {
    const snapshot = event('nfp-2026-12-04')
    const published = JSON.parse(JSON.stringify(snapshot))
    for (const id of ['history', 'schedule']) {
      const before = options(snapshot, Date.parse(snapshot.event.effectiveAt!) - 3600_000).find(card => card.id === id)
      expect(before).toBeDefined()
      const selected = selectMacroEventOgCardData(published, origin, id)
      expect(selected?.canonicalUrl).toBe(before?.data.canonicalUrl)
      expect(buildOgCardSvg(selected)).toBe(buildOgCardSvg(before!.data))
    }
  })

  it('requires full FX observations at both checkpoints for a breadth reversal', () => {
    const cpi = event('cpi-2026-08-12')
    expect(options(cpi)[0].data.story).toMatchObject({ type: 'reversal', before: 6, after: 0 })
    delete cpi.reactionContext!.currencies!.changes[1]
    expect(options(cpi)[0].id).toBe('breadth')
    cpi.reactionContext!.currencies!.changes[15]!.JPY = Number.NaN
    expect(options(cpi).map(card => card.id)).not.toContain('breadth')
  })

  it('keeps BoJ session stories separate from verified decision checkpoints', () => {
    const next = options(event('boj-2027-01-22'))
    expect(next[0].data.story).toMatchObject({ type: 'history', matched: 4, total: 6 })
    expect(next[1].data.story).toMatchObject({ leftValue: '02:30–04:30', rightValue: '06:30' })
    const replay = options(event('boj-2026-12-18'))
    expect(replay.map(card => card.id)).toEqual(['session', 'breadth', '15m', 'move', 'print', '60m'])
    expect(replay[1].data.story).toMatchObject({ period: 'Tokyo session' })
    expect(replay[2].data).toMatchObject({ horizon: '15m', returnPct: expect.closeTo(0.01116, 5) })
    expect(replay[3].data.story).toMatchObject({ period: 'Tokyo session', surprise: '1.50%' })
    for (const card of next) expect(macroCardText(card.data)).not.toContain('15 min')
  })

  it('switches from forecast versus actual to completed checkpoints and blocks unpublished or stale inputs', () => {
    const snapshot = event('nfp-2026-12-04')
    const nowMs = Date.parse(snapshot.event.effectiveAt!) + 900_000
    const vm = buildMacroEventViewModel({ snapshot, nowMs })
    snapshot.archivedMetrics = null
    snapshot.reactionContext = undefined
    const live = (through: number) => macroShareOptions({ ...vm, finalizedThroughSec: through }, snapshot, chain.name, origin)
    expect(live(nowMs / 1000 - 1).map(card => card.id)).toEqual(['print'])
    expect(live(nowMs / 1000).map(card => card.id)).toEqual(['move', 'print'])
    expect(live(nowMs / 1000)[0]).toMatchObject({ imageOnly: true, data: { canonicalUrl: origin + '/macro/nfp-2026-12-04' } })
    expect(live(nowMs / 1000)[1].imageOnly).toBe(false)
    expect(macroShareOptions({ ...vm, exportDisabledReason: 'stale' }, snapshot, chain.name, origin)).toEqual([])
    const late = event('nfp-2026-12-04')
    late.event.values.consensus!.vintageAt = late.event.effectiveAt!
    const unclassified = options(late)
    expect(unclassified.map(c => c.id)).not.toContain('print')
    expect(unclassified.map(c => c.id)).not.toContain('move')
    expect(unclassified[0].data.story?.headline).not.toMatch(/beat|miss|forecast/)
    const missing = event('nfp-2026-01-09')
    expect(options(missing).map(card => card.id)).toEqual(['schedule'])
  })
})
