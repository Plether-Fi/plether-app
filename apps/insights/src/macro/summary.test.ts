// @vitest-environment node

import { cpSync, existsSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs'
import { tmpdir } from 'node:os'
import { join } from 'node:path'
import { describe, expect, it, vi } from 'vitest'
// @ts-expect-error -- CLI scripts are pure ESM .mjs modules
import { requestDraft, runSummaries } from '../../scripts/macro-summaries.mjs'
import { comparisonBrief, seriesStudy } from './desk/series'
import { matchesSummary, pairKey } from './summary'
import { summaryFacts, type SummaryFacts } from './summaryFacts'
import { compileSummaries, renderDraft, summaryBasis, type SummaryArchive } from './summaryPublication'
import type { MacroEventSnapshot, MacroEventsCatalog, MacroManifest, MacroSeriesSnapshot } from './types'
import type { MacroValidationIssue } from './validation'

const read = <T>(path: string) => JSON.parse(readFileSync(path, 'utf8')) as T
const manifest = read<MacroManifest>('public/macro/current.json')
const archive = read<SummaryArchive>('data/macro/summaries.json')
const event = (slug: string) => read<MacroEventSnapshot>('public' + manifest.events.find(x => x.slug === slug)!.assetPath)
const facts = (slug: string) => summaryFacts(event(slug))!
const payroll = 'nfp-2026-08-07'
const cpi = 'cpi-2026-12-10'
const ppi = 'ppi-2026-12-15'
const ecb = 'ecb-2026-12-17'
const backfilled = (slug: string) => slug.includes('-2026-')

describe('Published AI release summaries', () => {
  it('covers the entire historical archive including reports without prices, in either column order', () => {
    let count = 0
    let comparisons = 0
    for (const catalyst of manifest.catalysts) {
      const file = read<MacroSeriesSnapshot>('public' + manifest.seriesAssets[catalyst.key])
      const rows = file.releases.filter(r => r.context?.report && backfilled(r.slug))
      // Audit every backfilled pair even after a release ages out of the default horizon.
      const study = seriesStudy({ ...file, releases: rows, cohortsByHorizon: undefined }, new URLSearchParams())
      for (const [i, row] of rows.entries()) {
        const snapshot = event(row.slug)
        const inputs = [summaryFacts(snapshot)!]
        const draft = archive.entries[row.slug]
        expect(renderDraft(draft, inputs, snapshot.asOf)).toEqual(snapshot.aiSummary)
        expect(snapshot.aiSummary!.text).not.toMatch(/[{}]|PLXY|consensus|transcript|minutes/i)
        const a = study.items.find(item => item.row.slug === row.slug)!
        count++
        for (const other of rows.slice(0, i)) {
          const b = study.items.find(item => item.row.slug === other.slug)!
          const key = pairKey(row.slug, other.slug)
          const chronological = [inputs[0], facts(other.slug)].sort((x, y) => x.publishedAt.localeCompare(y.publishedAt))
          const expected = renderDraft(archive.entries[key], chronological, file.asOf)
          expect(comparisonBrief(study, [a, b])?.summary).toEqual(expected)
          expect(comparisonBrief(study, [b, a])?.summary).toEqual(expected)
          for (const packet of chronological) expect(expected.text).toContain(packet.values.date)
          comparisons++
        }
      }
    }
    expect({ count, comparisons }).toEqual({ count: 61, comparisons: 294 })
    for (const row of manifest.events.filter(x => x.schedulingStatus !== 'released')) {
      const snapshot = event(row.slug)
      expect(summaryFacts(snapshot)).toBeNull()
      expect(snapshot.aiSummary).toBeUndefined()
    }
  })

  it('keeps observations tied to first reports, distinguishing missing values, zeros, fiscal years and votes', () => {
    expect(facts('cpi-2026-11-10').values).not.toHaveProperty('annual')
    expect(facts('cpi-2026-01-13').values).not.toHaveProperty('insurance')
    expect(facts('ppi-2026-01-14').values).not.toHaveProperty('priorFirst')
    expect(facts('ppi-2026-08-13').values.headline).toBe('were unchanged')
    expect(facts(ppi).values).toMatchObject({ priorFirst: '0.3%', priorRevised: '0.1%', gasoline: 'fell 15.6%' })
    expect(facts(cpi).values.energyEffect).toBe('subtracted 0.347 percentage points')
    expect(facts(payroll).values).toMatchObject({ headline: 'fell by 23,000', localEducation: 'fell by 49,600' })
    expect(facts('fomc-2026-04-29').values).toMatchObject({ vote: '8–4', alternative: '3.25–3.50%' })
    expect(facts(ecb).values).not.toHaveProperty('vote')
    expect(facts(ecb).values).toMatchObject({ year2027: '2027', hicp2027: '3.1%', prior_hicp2027: '2.5%' })
    const boj = facts('boj-2026-04-28')
    expect(boj.values).toMatchObject({ vote: '6–3', year2026: 'FY2026' })
    expect(boj.values).not.toHaveProperty('cpi2025')
    expect(facts('boj-2026-06-16').values.vote).toBe('7–1')
  })

  it('omits a changed release and only its affected pair even if the revision number was not bumped', () => {
    const changed = event(payroll)
    const report = changed.event.values.report!
    if (report.kind !== 'nfp') throw new Error('Bad fixture')
    report.industries.localEducation += 100
    const newer = 'nfp-2026-12-04'
    const id = pairKey(payroll, newer)
    const selected = [payroll, newer, id]
    const entries = Object.fromEntries(selected.map(key => [key, archive.entries[key]]))
    const issues: MacroValidationIssue[] = []
    const result = compileSummaries({ schemaVersion: 1, entries },
      new Map([[payroll, summaryFacts(changed)!], [newer, facts(newer)]]), manifest.asOf, issues)
    expect([...result.releases.keys()]).toEqual([newer])
    expect(result.comparisons.size).toBe(0)
    expect(issues.map(issue => [issue.path, issue.code])).toEqual([[payroll, 'summary_omitted'], [id, 'summary_omitted']])
  })

  it('requires the cited projection vintage, rendered text, source identity and publication cutoff', () => {
    const { aiSummary, event: row, ecbPrior, asOf } = event(ecb)
    const source = { slug: row.slug, contentRevision: row.contentRevision, report: row.values.report }
    const releases = [{ ...source, priorProjections: ecbPrior!.projections!.sourceUrl }]
    expect(matchesSummary(aiSummary, asOf, releases)).toBe(true)
    expect(matchesSummary(aiSummary, asOf, [source])).toBe(false)
    expect(matchesSummary(aiSummary, '2026-12-18T18:00:00Z', releases)).toBe(false)
    expect(matchesSummary({ ...aiSummary!, text: '{headline}' }, asOf, releases)).toBe(false)
    expect(matchesSummary(aiSummary, asOf, [{ ...releases[0], slug: cpi }])).toBe(false)
    expect(matchesSummary(aiSummary, asOf, [{ ...releases[0], report: undefined }])).toBe(false)
  })

  it('rejects future, stale, fabricated, malformed or incorrectly scoped drafts', () => {
    const base = archive.entries[payroll]
    const inputs = [facts(payroll)]
    for (const patch of [
      { model: '' }, { generatedAt: '2026-02-31T12:00:00Z' }, { generatedAt: '2026-07-01T12:00:00Z' },
      { generatedAt: '2034-01-01T12:00:00Z' }, { basis: 'other' },
      ...['{headline} with 42 jobs in {goods}.', 'Payrolls {headline} as {unknown} jobs {private}.',
        'Payrolls {headline} along with {a.private}.', 'Payrolls {headline} as PLXY moved with {goods}.',
        'Payrolls {headline}. See <a>jobs</a> and {private}.', 'Payrolls {headline} in the month of {date}.',
        'Payrolls {headline}. Private jobs {constructor}.'].map(template => ({ template })),
    ]) expect(() => renderDraft({ ...base, ...patch }, inputs, manifest.asOf)).toThrow()
    const newer = facts('nfp-2026-12-04')
    const pair = [inputs[0], newer]
    const template = 'Payrolls {a.headline} in {a.date} and {b.headline} in the later report.'
    expect(() => renderDraft({ ...base, template, basis: summaryBasis(pair) }, pair, manifest.asOf)).toThrow(/each date/)
    for (const bad of [[newer, inputs[0]], [inputs[0], inputs[0]], [inputs[0], facts(cpi)]]) {
      expect(() => renderDraft(base, bad, manifest.asOf)).toThrow(/chronological/)
    }
    expect(() => renderDraft({ ...archive.entries[ecb], template: 'The deposit rate {headline} as inflation was projected at {hicp2027}.' },
      [facts(ecb)], manifest.asOf)).toThrow(/projection year/)
  })
})

describe('Summary publication workflow', () => {
  it('sends only release evidence to the model and validates the structured response', async () => {
    const packet = facts('boj-2026-06-16')
    const template = archive.entries[packet.slug].template
    const reply = (type: string, value: string) => new Response(JSON.stringify({
      model: 'test-model', status: 'completed', output: [
        { type: 'reasoning' }, { type: 'message', content: [{ type, text: JSON.stringify({ template: value }) }] },
      ],
    }))
    const fetcher = vi.fn<(url: string, init: RequestInit) => Promise<Response>>(async () => reply('output_text', template))
    const options = { fetcher, apiKey: 'publisher-secret', model: 'test-model' }
    const result = await requestDraft([packet], options)
    expect(result).toMatchObject({ template, model: 'test-model', basis: summaryBasis([packet]) })
    const [url, init] = fetcher.mock.calls[0]
    expect(url).toBe('https://api.openai.com/v1/responses')
    const body = JSON.parse(String(init.body))
    expect(body).toMatchObject({ store: false, text: { format: { strict: true, type: 'json_schema' } } })
    expect(body.input).not.toMatch(/consensus|archivedWindow|conference|opinions|minutes|PLXY|https|publisher-secret/i)
    expect(body.input).toContain('7–1')
    expect(JSON.stringify(result)).not.toContain('publisher-secret')
    await expect(requestDraft([packet], { ...options, apiKey: '' })).rejects.toThrow(/OPENAI_API_KEY/)
    expect(fetcher).toHaveBeenCalledOnce()
    fetcher.mockResolvedValueOnce(reply('refusal', 'no'))
    await expect(requestDraft([packet], options)).rejects.toThrow(/refusal/)
    fetcher.mockResolvedValueOnce(reply('output_text', 'The rate {headline} in a 9–0 vote with {vote}.'))
    await expect(requestDraft([packet], options)).rejects.toThrow(/numbers/)
    fetcher.mockResolvedValueOnce(new Response('provider detail', { status: 429 }))
    await expect(requestDraft([packet], options)).rejects.toThrow(/^Summary generation failed with HTTP 429$/)
  })

  it('checks, stages and reviews one release and all its pairs offline before applying local inputs', async () => {
    const root = mkdtempSync(join(tmpdir(), 'summary-review-'))
    const dataDir = join(root, 'macro')
    const file = join(root, 'drafts.json')
    const staged = join(dataDir, 'summaries.json')
    const catalog = join(dataDir, 'events.json')
    cpSync('data/macro', dataDir, { recursive: true })
    const generate = vi.fn(async (inputs: SummaryFacts[]) => {
      const id = inputs.map(f => f.slug).join('|')
      return { ...archive.entries[id], model: 'review-test' }
    })
    try {
      // New reports can arrive before their summaries. Keep the strict
      // completeness check confined to the historical set under test.
      const baseline = read<MacroEventsCatalog>(catalog)
      baseline.events = baseline.events.filter(row => backfilled(row.slug))
      const entries = Object.fromEntries(Object.entries(archive.entries).filter(([id]) => id.split('|').every(backfilled)))
      writeFileSync(catalog, JSON.stringify(baseline))
      writeFileSync(staged, JSON.stringify({ schemaVersion: 1, entries }))
      const now = new Date(Date.parse(baseline.asOf) + 60_000).toISOString()
      const run = (...args: string[]) => runSummaries(args, { dataDir, generate, now })
      expect(await run('--check')).toContain('61 releases and 294 comparisons')
      const first = 'ecb-2026-09-10'
      const pair = pairKey(ecb, first)
      const exported = JSON.parse(await run('--facts', ecb, '--compare', first))
      expect(exported.id).toBe(pair)
      expect(exported.basis).toBe(archive.entries[pair].basis)
      await expect(run('--draft', cpi, '--compare', payroll, '--out', file)).rejects.toThrow(/same series/)
      await expect(run('--draft', 'nfp-2027-01-08', '--out', file)).rejects.toThrow(/published release/)
      await expect(run('--draft', ecb, '--out', staged)).rejects.toThrow(/new file/)
      expect(generate).not.toHaveBeenCalled()
      expect(existsSync(file)).toBe(false)
      const original = readFileSync(staged, 'utf8')
      const before = read<Record<string, unknown>>(catalog)
      await run('--draft', ecb, '--with-comparisons', '--out', file)
      expect(generate).toHaveBeenCalledTimes(8)
      const preview = JSON.parse(await run('--review', file))
      expect(preview).toHaveLength(8)
      expect(preview[0].text).toContain('2.75%')
      expect(readFileSync(staged, 'utf8')).toBe(original)
      await run('--apply', file)
      expect(read<SummaryArchive>(staged).entries[pair].model).toBe('review-test')
      const after = read<Record<string, unknown>>(catalog)
      expect(after.events).toEqual(before.events)
      expect(after.manifestRevision).toBe(Number(before.manifestRevision) + 1)
      expect(await run('--apply', file)).toContain('already current')
      expect(await run('--check')).toContain('294 comparisons')
      const outdated = read<SummaryArchive>(file)
      outdated.entries[ecb].basis = 'old'
      writeFileSync(file, JSON.stringify(outdated))
      await expect(run('--apply', file)).rejects.toThrow(/Source revision/)
      expect(read(catalog)).toEqual(after)
      const incomplete = read<SummaryArchive>(staged)
      delete incomplete.entries[pair]
      writeFileSync(staged, JSON.stringify(incomplete))
      await expect(run('--check')).rejects.toThrow(/Missing summaries/)
    } finally {
      rmSync(root, { recursive: true, force: true })
    }
  })
})
