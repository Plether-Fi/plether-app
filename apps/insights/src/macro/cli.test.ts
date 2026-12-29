// @vitest-environment node

import { existsSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs'
import { tmpdir } from 'node:os'
import { join, resolve } from 'node:path'
import { afterEach, describe, expect, it } from 'vitest'
// @ts-expect-error -- CLI scripts are pure ESM .mjs modules
import { runMacroBuild } from '../../scripts/build-macro.mjs'
// @ts-expect-error -- CLI scripts are pure ESM .mjs modules
import { runMacroCheck } from '../../scripts/check-macro.mjs'
// @ts-expect-error -- CLI scripts are pure ESM .mjs modules
import { runMacroImport } from '../../scripts/import-macro.mjs'
// @ts-expect-error -- CLI scripts are pure ESM .mjs modules
import { preparePpiReport } from '../../scripts/prepare-ppi-report.mjs'
// @ts-expect-error -- CLI scripts are pure ESM .mjs modules
import { prepareFomcReport, readSep } from '../../scripts/prepare-fomc-report.mjs'
// @ts-expect-error -- CLI scripts are pure ESM .mjs modules
import { prepareEcbReport, readProjections } from '../../scripts/prepare-ecb-report.mjs'
// @ts-expect-error -- CLI scripts are pure ESM .mjs modules
import { buildMacroExportManifest } from '../../scripts/export-macro-manifest.mjs'
// @ts-expect-error -- CLI scripts are pure ESM .mjs modules
import {
  clearR2ManifestOverride,
  LiveVerificationError,
  loadExistingR2State,
  loadR2RollbackSnapshot,
  preparePublishedActualManifest,
  promoteManifestToR2,
  R2PreconditionFailedError,
  StaleLocalCatalogError,
  verifyLivePublishedMacro,
} from '../../scripts/publish-macro-actual.mjs'
// @ts-expect-error -- CLI scripts are pure ESM .mjs modules
import { renderMacroCardToPng } from '../../scripts/render-macro-card.mjs'
// @ts-expect-error -- CLI scripts are pure ESM .mjs modules
import { runMacroPhase2Rehearsal } from '../../scripts/rehearse-macro-p2.mjs'
import { buildShareCardSvg, buildShareTweetUrl } from '../utils/shareCard'
import { buildOgCardSvg, selectMacroEventOgCardData } from '../og/ogCardSvg.js'
import type { MacroEventsCatalog, MacroEventSnapshot } from './types'

const seed = JSON.parse(readFileSync(resolve(import.meta.dirname, '../../data/macro/events.json'), 'utf8')) as MacroEventsCatalog
const firstId = 'macro-2027-01-08-r' + String(seed.manifestRevision + 1)
const batchId = 'macro-2027-01-13-r' + String(seed.manifestRevision + 2)
const tempDirs: string[] = []
function makeTempDir(prefix: string): string {
  const dir = mkdtempSync(join(tmpdir(), prefix))
  tempDirs.push(dir)
  return dir
}

afterEach(() => {
  while (tempDirs.length > 0) {
    const dir = tempDirs.pop()
    if (dir) rmSync(dir, { recursive: true, force: true })
  }
})

function readPngDimensions(buf: Uint8Array): { width: number; height: number } {
  const view = new DataView(buf.buffer, buf.byteOffset, buf.byteLength)
  return {
    width: view.getUint32(16, false),
    height: view.getUint32(20, false),
  }
}

function makeInMemoryR2Client(bucket = 'plether-macro') {
  const store = new Map<string, { text: string; etag: string }>()
  let seq = 0
  const putOrder: string[] = []
  return {
    bucket,
    store,
    putOrder,
    async getObject(key: string) {
      const entry = store.get(key)
      if (!entry) return { exists: false, etag: null, text: null }
      return { exists: true, etag: entry.etag, text: entry.text }
    },
    async putObject(
      key: string,
      body: string,
      opts?: { ifMatch?: string | null; ifNoneMatch?: string | null },
    ) {
      const current = store.get(key)
      if (opts?.ifNoneMatch === '*' && current) {
        throw new R2PreconditionFailedError(`412 If-None-Match failed for ${key}`)
      }
      if (opts?.ifMatch && (!current || current.etag !== opts.ifMatch)) {
        throw new R2PreconditionFailedError(`412 If-Match failed for ${key}`)
      }
      seq += 1
      const etag = `"etag-${String(seq)}"`
      store.set(key, { text: body, etag })
      putOrder.push(key)
      return { etag }
    },
    async deleteObject(key: string, opts?: { ifMatch?: string | null }) {
      const current = store.get(key)
      if (opts?.ifMatch && (!current || current.etag !== opts.ifMatch)) {
        throw new R2PreconditionFailedError(`412 DELETE If-Match failed for ${key}`)
      }
      store.delete(key)
      return { deleted: true }
    },
  }
}

describe('Plether Macro CLI workflows (check, build, import, R2 publish-actual, card)', () => {
  it('validates checked-in catalog, builds deterministic hashed assets + sitemap, and excludes testnet routes from sitemap', () => {
    const outPublic = makeTempDir('macro-build-')
    const checked = runMacroCheck({ targetNetwork: 'mainnet' })
    expect(checked.coverageReport.series.nfp.totalInventoried).toBe(12)
    expect(checked.coverageReport.series.cpi.totalInventoried).toBe(12)

    const built = runMacroBuild({ publicDir: outPublic, targetNetwork: 'mainnet' })
    expect(existsSync(join(outPublic, 'macro/current.json'))).toBe(true)
    expect(existsSync(join(outPublic, 'sitemap.xml'))).toBe(true)

    const sitemap = readFileSync(join(outPublic, 'sitemap.xml'), 'utf8')
    expect(sitemap).toContain('https://insights.plether.com/macro')
    expect(sitemap).toContain('https://insights.plether.com/macro/risk-scanner')
    expect(sitemap).toContain('https://insights.plether.com/macro/nfp-2027-01-08')
    expect(sitemap).toContain('https://insights.plether.com/macro/cpi-2027-01-13')
    expect(sitemap).toContain('https://insights.plether.com/macro/ppi-2027-01-14')
    expect(sitemap).toContain('https://insights.plether.com/macro/fomc-2027-01-27')
    expect(sitemap).toContain('https://insights.plether.com/macro/ecb-2027-02-04')
    expect(sitemap).toContain('https://insights.plether.com/macro/boj-2027-01-22')

    const sepoliaPublic = makeTempDir('macro-sepolia-')
    runMacroBuild({ publicDir: sepoliaPublic, targetNetwork: 'sepolia' })
    const sepoliaSitemap = readFileSync(join(sepoliaPublic, 'sitemap.xml'), 'utf8')
    expect(sepoliaSitemap).not.toContain('/macro/nfp-2027-01-08')

    expect(() =>
      runMacroCheck({ publicDir: outPublic, targetNetwork: 'mainnet', verifyBuilt: true }),
    ).not.toThrow()
    expect(built.manifest.catalysts.length).toBe(8)
    expect(built.manifest.events.length).toBe(106)
    expect(sitemap).toContain('https://insights.plether.com/macro/ppi-2026-01-30')
  })

  it.each(['07-23', '12-17'])('imports the %s ECB decision with the correct effective date and historic baseline', day => {
    const event = seed.events.find(e => e.slug === 'ecb-2026-' + day)!
    const report = event.values.report
    if (report?.kind !== 'ecb') throw new Error('Missing ECB report')
    const hike = day === '12-17'
    const projections = hike ? readFileSync(resolve(import.meta.dirname, '__fixtures__/ecb-2026-12-17.tsv'), 'utf8') : undefined
    const terms = hike ? 'be increased to 2.75%, 2.90% and 3.15% respectively, with effect from 23 December 2026.'
      : 'remain unchanged at 2.25%, 2.40% and 2.65% respectively.'
    const decision = [
      'Monetary policy decisions', hike ? '17 December 2026' : '23 July 2026',
      'The interest rates on the deposit facility, the main refinancing operations and the marginal lending facility will',
      terms, 'A press conference starting at 14:45 follows.',
    ].join('\n')
    const input = { event, decision, review: report, projections, now: seed.asOf }
    expect(prepareEcbReport(input)).toEqual(report)
    const bad = (edits: Partial<typeof input>) => () => prepareEcbReport({ ...input, ...edits })
    expect(bad({ decision: decision.replace('14:45', '15:45') })).toThrow(/publication date/)
    expect(bad({ decision: decision.replace('2026', '2027') })).toThrow(/publication date/)
    expect(bad({ decision: decision.replace('deposit facility', 'another rate') })).toThrow(/policy rates/)
    expect(bad({ decision: decision.replace(hike ? '3.15%' : '2.65%', '2.55%') })).toThrow(/direction/)
    expect(bad({ event: { ...event, projectionsScheduled: !hike } })).toThrow(/meeting calendar/)
    if (projections) {
      const read = (tsv: string) => () => readProjections(tsv, report.publishedAt, report.projections)
      expect(read(projections.replace('1.10', '1.1'))).toThrow(/precision/)
      expect(read(projections.replace('2028', '2027'))).toThrow(/calendar years/)
      expect(read(projections.replace('5.5', 'NA'))).toThrow(/incomplete scenarios/)
      expect(read(projections.replace('oil\t', 'gas\t'))).toThrow(/Duplicate/)
      expect(bad({ decision: decision.replace('2.75%', '2.70%') })).toThrow(/first actual/)
      expect(bad({ decision: 'Members agreed to raise the three key ECB interest rates by 25 basis points. ' +
        decision.replace('3.15%', '3.16%') })).toThrow(/announced change/)
    }
  })

  it.each(['04-29', '12-09'])('imports the %s Fed template and rejects inconsistent votes, terms and dates', day => {
    const event = seed.events.find(e => e.slug === 'fomc-2026-' + day)!
    const report = event.values.report
    if (report?.kind !== 'fomc') throw new Error('Missing Fed report')
    const { vote, implementation: ops } = report
    const { purchases, reinvestment } = ops
    const review = { ...report, purchases, reinvestment }
    const date = day === '12-09' ? 'December 9, 2026' : 'April 29, 2026'
    const start = day === '12-09' ? 'December 10, 2026' : 'April 30, 2026'
    const rates = day === '12-09' ? '4 to 4-1/4' : '3‑1/2 to 3‑3/4'
    const sep = day === '12-09' ? readFileSync(resolve(import.meta.dirname, '__fixtures__/fomc-2026-12-09.tsv'), 'utf8') : undefined
    // Abbreviated, synthetic notices exercising the two layouts.
    const roll = vote.supporters ?
      'Voting for this action were ' + vote.supporters.join('; ') + '. Voting against this action were Stephen I. Miran, ' +
      'who preferred to lower the target range today by 1/4 percentage point; and Beth M. Hammack, Neel Kashkari, and Lorie K. Logan, ' +
      'who supported maintaining the target range today but did not support easing language.' : 'Adopted by a 12 – 0 vote.'
    const statement = date + ' For release at 2:00 p.m. ' + (sep ? 'EST' : 'EDT') + ' Target range of ' + rates + ' percent. ' + roll
    const implementation = [
      date, 'Target range of ' + rates + ' percent.',
      'Board voted unanimously to set reserve balances at ' + String(ops.reserveInterest / 100) + ' percent, effective ' + start,
      'Effective ' + start + ', the Federal Open Market Committee directs the following.',
      'standing overnight repurchase agreement operations at a rate of ' + String(ops.standingRepo / 100) + ' percent.',
      'overnight reverse repurchase agreement operations at an offering rate of ' + String(ops.reverseRepo / 100) +
        ' percent and with a per-counterparty limit of $160 billion.',
      'Board voted unanimously to approve a primary credit rate to ' + String(ops.primaryCredit / 100) + ' percent.',
    ].join('\n')
    const input = { event, statement, implementation, sep, review, now: seed.asOf }
    expect(prepareFomcReport(input)).toEqual(report)
    const bad = (edits: Partial<typeof input>) => () => prepareFomcReport({ ...input, ...edits })
    expect(bad({ statement: statement.replace('2:00', '2:30') })).toThrow(/publication date/)
    expect(bad({ implementation: implementation.replace(rates, '2 to 3') })).toThrow(/Target differs/)
    expect(bad({ implementation: implementation.replace('unanimously ', '') })).toThrow(/Board vote/)
    expect(bad({ sep: sep ? undefined : 'extra' })).toThrow(/meeting calendar/)
    if (sep) {
      expect(bad({ statement: statement.replace('12 – 0', '11 - 1') })).toThrow(/tally/)
      expect(() => readSep(sep.replace('4.625\t0\t9', '4.625\t0\t8'), report.publishedAt)).toThrow(/SEP dots/)
      expect(() => readSep(sep.replace('Figure 3.D', 'Figure 3.X'), report.publishedAt)).toThrow(/Figure/)
      expect(() => readSep(sep.replace('4.875', '4.9'), report.publishedAt)).toThrow(/precision/)
    } else {
      expect(bad({ statement: statement.replace('lower', 'raise') })).toThrow(/preferred/)
      expect(bad({ statement: statement.replace('John C. Williams', 'Another member') })).toThrow(/supporters/)
      expect(bad({ statement: statement.replace('Neel Kashkari, ', '') })).toThrow(/voter/)
    }
  })

  it('reproduces PPI from the two offline BLS editions and refuses incomplete or inconsistent tables', () => {
    const event = seed.events.find(e => e.slug === 'ppi-2026-12-15')!
    const r = event.values.report
    if (r?.kind !== 'ppi') throw new Error('Missing PPI report')
    const { sourceUrl, capturedAt, verifiedAt, drivers, weightsAsOf, previousRelease } = r
    const read = (file: string) => readFileSync(resolve(import.meta.dirname, '__fixtures__', file), 'utf8')
    const current = read('ppi-2026-12-15.tsv')
    const previous = read('ppi-2026-11-13-a.tsv')
    const args = { event, current, previous, review: { sourceUrl, capturedAt, verifiedAt, drivers, weightsAsOf, previousRelease, unadjustedProductCount: 19 }, now: seed.asOf }
    expect(preparePpiReport(args)).toEqual(r)
    expect(preparePpiReport({ ...args, current: current.replaceAll('\t', ' | ').replaceAll('-', '−') })).toEqual(r)
    for (const bad of [
      current.replace('2025\n', '2024\n'), current.replace('gasoline\t05', 'gasoline\t5'),
      current.replace('38.5\t-3.4', '38.5\t\t-3.4'), current.replace('portfolio(2)', 'portfolio'),
      current.replace('trade\tFD\t423\t5.1', 'trade\tFD\t423\t5.2'),
      current.replace('100.000\t5.7\t0.2', '100.000\t5.7\t0.1'),
      current.replace('100.000\t5.7', '100.000\t5.6'), current.replace('-15.6', '—'),
    ]) expect(() => preparePpiReport({ ...args, current: bad })).toThrow()
    expect(() => preparePpiReport({ ...args, previous: current })).toThrow(/Table A months/)
    expect(() => preparePpiReport({ ...args, event: { ...event, schedulingStatus: 'scheduled' } })).toThrow(/first actual/)
  })

  it('rejects PPI revisions that misstate the previous edition or any of its earlier Table A values', () => {
    const slug = 'ppi-2026-12-15'
    const event = seed.events.find(e => e.slug === slug)!
    const report = structuredClone(event.values.report)
    if (report?.kind !== 'ppi') throw new Error('Missing PPI report')
    report.verifiedAt = '2026-12-30T01:00:00Z'
    const publish = () => preparePublishedActualManifest({
      slug, report, expectedRevision: event.contentRevision, nowIso: '2026-12-30T01:01:00Z',
    })
    for (const i of [0, 5, 11]) {
      const { before } = report.revisions[i]
      if (before === 'first_published') throw new Error('Expected previous Table A values')
      before.trade++
      expect(publish).toThrow(/Previous Table A differs.*trade/)
      before.trade--
    }
    report.previousRelease.publishedAt = '2026-11-13T12:30:00Z'
    expect(publish).toThrow(/Previous PPI edition/)
  })

  it('imports an offline fixture window into a reviewable candidate without overwriting published revisions', async () => {
    const tmpDir = makeTempDir('macro-import-')
    const fixtureSrc = resolve(import.meta.dirname, '__fixtures__/dec4-nfp-page-1796400000.json')
    writeFileSync(join(tmpDir, 'candles-1796400000.json'), readFileSync(fixtureSrc, 'utf8'))
    const candidateOut = join(tmpDir, 'candidate.json')

    const res = await runMacroImport({
      slug: 'nfp-2026-12-04',
      fixtureDir: tmpDir,
      outPath: candidateOut,
      nowSec: 1798023000,
    })

    expect(existsSync(candidateOut)).toBe(true)
    expect(res.candidateWindow.candles).toHaveLength(76)
    expect(res.candidateWindow.missingOffsets).toEqual([])
    expect(res.comparison?.provenanceChanged).toBe(false)
    expect(res.comparison?.next15m?.toFixed(2)).toBe('-0.37')
  })

  it.each([
    ['nfp-2026-08-07', 'nfp-2027-01-08'], ['ppi-2026-12-15', 'ppi-2027-01-14'],
    ['fomc-2026-12-09', 'fomc-2027-01-27'],
  ])('publishes %s detail independently and rejects a competing write from the same revision', async (slug, upcoming) => {
    const before = seed.events.find(e => e.slug === slug)!
    const report = { ...before.values.report!, note: 'Verified against the archived tables.', verifiedAt: '2026-12-30T01:00:00Z' }
    const args = { slug, report, expectedRevision: before.contentRevision, nowIso: '2026-12-30T01:01:00Z' }
    const candidate = preparePublishedActualManifest(args)
    const next = candidate.built.eventSnapshots[slug] as MacroEventSnapshot
    expect(candidate.action).toBe('publish_report')
    expect(next.event).toEqual({ ...before, values: { ...before.values, report }, checkedAt: args.nowIso,
      supersededRevision: before.contentRevision, contentRevision: before.contentRevision + 1 })
    const previous = preparePublishedActualManifest({ nowIso: args.nowIso })
    expect(next.archivedMetrics).toEqual(previous.built.eventSnapshots[slug].archivedMetrics)
    expect(next.surprise).toEqual(previous.built.eventSnapshots[slug].surprise)
    expect(candidate.built.eventSnapshots[upcoming].peers).toEqual(previous.built.eventSnapshots[upcoming].peers)
    const r2Client = makeInMemoryR2Client()
    const promote = { manifest: candidate.manifest, files: candidate.built.files, r2Client, targetNetwork: 'mainnet', expectedEtag: null }
    await promoteManifestToR2(promote)
    const writes = r2Client.putOrder.length
    await expect(promoteManifestToR2(promote)).rejects.toThrow(StaleLocalCatalogError)
    expect(r2Client.putOrder).toHaveLength(writes)
    const state = await loadExistingR2State({ r2Client, targetNetwork: 'mainnet', localEvents: seed.events })
    expect(preparePublishedActualManifest({ ...args, ...state })).toMatchObject({ action: 'unchanged', changedEvents: [] })
    expect(() => preparePublishedActualManifest({ ...args, ...state, report: { ...report, note: 'Competing edit.' } }))
      .toThrow(StaleLocalCatalogError)
    expect(() => preparePublishedActualManifest({ ...args, report: { ...report, headline: 123 } })).toThrow(/invalid_release_report/)
    expect(() => preparePublishedActualManifest({ ...args, expectedRevision: 1 })).toThrow(StaleLocalCatalogError)
    expect(() => preparePublishedActualManifest({ ...args, slug: upcoming })).toThrow(/published first actual/)
    expect(() => preparePublishedActualManifest({ ...args, actualInt: 10 })).toThrow(/separately from headline/)
    expect(() => preparePublishedActualManifest({ ...args, report: { ...report, verifiedAt: before.values.report!.verifiedAt } }))
      .toThrow(StaleLocalCatalogError)
  })

  it('clears incompatible details on headline correction and pins the original first print for existing comparisons', () => {
    const nowIso = '2026-12-30T00:00:00Z'
    const slug = 'nfp-2026-08-07'
    const before = preparePublishedActualManifest({ nowIso })
    const updated = preparePublishedActualManifest({
      slug, nowIso, actualInt: -24, correctionReason: 'Test correction', sourceUrl: 'https://www.bls.gov/news.release/archives/empsit_08072026.htm',
    })
    expect(updated.built.eventSnapshots[slug].event.values.report).toBeUndefined()
    expect(updated.built.eventSnapshots[slug].event.values.firstActual.scaledInt).toBe(-24)
    expect(updated.built.eventSnapshots['nfp-2027-01-08'].peers).toEqual(before.built.eventSnapshots['nfp-2027-01-08'].peers)
  })

  it('hot-publishes to R2 with conditional writes, uploads assets before manifest pointer swap, enforces revision ordering, and supports rollback & cleanup', async () => {
    const r2 = makeInMemoryR2Client()

    // 1. Initial hot-publish at T
    const first = preparePublishedActualManifest({
      slug: 'nfp-2027-01-08',
      actualInt: 185,
      sourceUrl: 'https://www.bls.gov/bls/news-release/empsit.htm',
      nowIso: '2027-01-08T13:30:20Z',
      targetNetwork: 'mainnet',
    })
    expect(first.manifest.publicationId).toBe(firstId)
    expect(first.manifest.manifestRevision).toBe(seed.manifestRevision + 1)

    const res1 = await promoteManifestToR2({
      manifest: first.manifest,
      files: first.built.files,
      targetNetwork: 'mainnet',
      r2Client: r2,
    })
    expect(res1.promoted).toBe(true)
    expect(res1.etag).toBeTruthy()
    expect(res1.uploadedAssets.length).toBeGreaterThan(0)
    // Pointer swap current.json MUST happen AFTER all hashed assets are uploaded, followed by immutable audit record
    const pointerIdx = r2.putOrder.indexOf('macro/mainnet/current.json')
    const lastAssetIdx = Math.max(
      ...r2.putOrder
        .map((k, idx) => (k.startsWith('macro/mainnet/assets/') ? idx : -1))
        .filter((idx) => idx >= 0),
    )
    expect(pointerIdx).toBeGreaterThan(lastAssetIdx)
    expect(r2.putOrder.at(-1)).toBe(res1.auditKey)
    expect(res1.auditKey).toMatch(/^macro\/mainnet\/audit\//)
    expect(res1.auditKey.endsWith(firstId + '.json')).toBe(true)

    // 2. Non-advancing / stale revision publish is rejected before writing
    await expect(
      promoteManifestToR2({
        manifest: first.manifest,
        files: first.built.files,
        targetNetwork: 'mainnet',
        r2Client: r2,
      }),
    ).rejects.toThrow(/non-advancing R2 publish/i)

    // 3. Sequential publish from unchanged local events.json:
    // 3a. Without merging live R2 snapshots, publishing CPI MUST fail closed (never erasing NFP's live actual)
    expect(() =>
      preparePublishedActualManifest({
        slug: 'cpi-2027-01-13',
        actualInt: 3,
        sourceUrl: 'https://www.bls.gov/bls/news-release/cpi.htm',
        existingR2Manifest: first.manifest,
        nowIso: '2027-01-13T13:30:20Z',
        targetNetwork: 'mainnet',
      }),
    ).toThrow(StaleLocalCatalogError)

    // 3b. Even if someone bypasses prepare and passes a stale manifest directly to promoteManifestToR2,
    // promoteManifestToR2 MUST refuse to erase NFP's confirmed actual
    const staleCpiOnly = preparePublishedActualManifest({
      slug: 'cpi-2027-01-13',
      actualInt: 3,
      sourceUrl: 'https://www.bls.gov/bls/news-release/cpi.htm',
      nowIso: '2027-01-13T13:30:20Z',
      targetNetwork: 'mainnet',
    })
    await expect(
      promoteManifestToR2({
        manifest: staleCpiOnly.manifest,
        files: staleCpiOnly.built.files,
        targetNetwork: 'mainnet',
        r2Client: r2,
      }),
    ).rejects.toThrow(StaleLocalCatalogError)

    // 3c. With loadExistingR2State (normal CLI flow), publishing CPI from an unchanged local catalog
    // automatically merges live NFP state from R2 so BOTH NFP and CPI actuals are preserved!
    const liveState = await loadExistingR2State({
      r2Client: r2,
      targetNetwork: 'mainnet',
      localEvents: first.eventsCatalog.events.map((ev: { slug: string }) =>
        ev.slug === 'nfp-2027-01-08'
          ? { ...ev, contentRevision: 1, schedulingStatus: 'scheduled', values: { firstActual: null } }
          : ev,
      ),
    })
    const cpiMerged = preparePublishedActualManifest({
      slug: 'cpi-2027-01-13',
      actualInt: 3,
      sourceUrl: 'https://www.bls.gov/bls/news-release/cpi.htm',
      existingR2Manifest: liveState.existingR2Manifest,
      existingR2SnapshotsBySlug: liveState.existingR2SnapshotsBySlug,
      nowIso: '2027-01-13T13:30:20Z',
      targetNetwork: 'mainnet',
    })
    expect(cpiMerged.mergedSlugs).toContain('nfp-2027-01-08')
    const nfpAfterCpi = cpiMerged.manifest.events.find((e: { slug: string }) => e.slug === 'nfp-2027-01-08')
    const cpiAfterCpi = cpiMerged.manifest.events.find((e: { slug: string }) => e.slug === 'cpi-2027-01-13')
    expect(nfpAfterCpi?.hasFirstActual).toBe(true)
    expect(nfpAfterCpi?.valuesSummary.firstActualText).toBe('+185k')
    expect(cpiAfterCpi?.hasFirstActual).toBe(true)
    expect(cpiAfterCpi?.valuesSummary.firstActualText).toBe('+0.3%')

    // 4. Concurrent write race triggers 412 Precondition Failed
    const second = preparePublishedActualManifest({
      slug: null,
      actualInt: undefined,
      sourceUrl: null,
      disableLive: true,
      existingR2Manifest: liveState.existingR2Manifest,
      existingR2SnapshotsBySlug: liveState.existingR2SnapshotsBySlug,
      nowIso: '2027-01-08T13:32:00Z',
      targetNetwork: 'mainnet',
    })
    expect(second.manifest.manifestRevision).toBe(seed.manifestRevision + 2)
    expect(second.manifest.features.liveEnabled).toBe(false)

    // Simulate concurrent writer mutating current.json between read and conditional put
    const racingClient = {
      ...r2,
      async getObject(key: string) {
        const res = await r2.getObject(key)
        if (key === 'macro/mainnet/current.json') {
          return { ...res, etag: '"stale-etag-from-earlier-read"' }
        }
        return res
      },
    }
    await expect(
      promoteManifestToR2({
        manifest: second.manifest,
        files: second.built.files,
        targetNetwork: 'mainnet',
        r2Client: racingClient,
      }),
    ).rejects.toBeInstanceOf(R2PreconditionFailedError)

    // With fresh ETag, conditional write succeeds
    const res2 = await promoteManifestToR2({
      manifest: second.manifest,
      files: second.built.files,
      targetNetwork: 'mainnet',
      r2Client: r2,
    })
    expect(res2.promoted).toBe(true)
    expect(res2.previousEtag).toBe(res1.etag)

    // Rollback from a saved manifest bumps manifestRevision & publicationId cleanly
    const rollbackFile = join(makeTempDir('macro-rollback-'), 'prev.json')
    writeFileSync(rollbackFile, JSON.stringify(first.manifest, null, 2))
    const rolled = preparePublishedActualManifest({
      rollbackManifestPath: rollbackFile,
      existingR2Manifest: second.manifest,
      nowIso: '2027-01-08T13:35:00Z',
      targetNetwork: 'mainnet',
    })
    expect(rolled.manifest.manifestRevision).toBe(seed.manifestRevision + 3)
    expect(rolled.manifest.publicationId).toBe('macro-2027-01-08-r' + String(seed.manifestRevision + 3))

    // Post-Git-deploy R2 cleanup
    const cleared = await clearR2ManifestOverride({ targetNetwork: 'mainnet', r2Client: r2 })
    expect(cleared.cleared).toBe(true)
    expect(r2.store.has('macro/mainnet/current.json')).toBe(false)
  })

  it('pairs each selected PLXY horizon with its published surprise and honors explicit price-only exports', async () => {
    const outPublic = makeTempDir('macro-pub-')
    const outDir = makeTempDir('macro-cards-')
    runMacroBuild({ publicDir: outPublic, targetNetwork: 'mainnet' })

    // 1. Default source is the built published manifest (no --actual / --source-url required!)
    const recap15 = await renderMacroCardToPng({
      slug: 'cpi-2026-12-10',
      horizon: '15m',
      variant: 'recap',
      publicDir: outPublic,
      outPath: join(outDir, 'cpi-15m.png'),
      nowIso: '2026-12-23T12:00:00Z',
    })
    expect(recap15.sourceKind).toBe('local_manifest')
    expect(readPngDimensions(recap15.pngBytes)).toEqual({ width: 2400, height: 1260 })
    expect(recap15.payload.returnText).toBe('+0.10%')

    // One release value and one return, with the same path as the browser.
    const browserSvg = buildShareCardSvg(recap15.payload)
    expect(browserSvg).toContain('+0.10%')
    for (const svg of [browserSvg, recap15.svg]) {
      expect(svg).toContain('PLXY · 15 min')
      expect(svg).toContain('as forecast')
      expect(svg).toContain('<polyline')
      expect(svg).not.toMatch(/INDICATIVE GROSS|×|liquidation|data-chart=|60m|100% @|100% distance/)
      expect(svg.match(/<text [^>]+>[^<]*%<\/text>/g)).toHaveLength(2)
    }

    // 2. Remote published manifest (e.g. R2-backed /macro/current.json after macro:publish-actual)
    const publishedActual = preparePublishedActualManifest({
      slug: 'nfp-2027-01-08',
      actualInt: 185,
      sourceUrl: 'https://www.bls.gov/bls/news-release/empsit.htm',
      nowIso: '2027-01-08T13:30:20Z',
      targetNetwork: 'mainnet',
    })
    const nfpWindowFixture = resolve(import.meta.dirname, '../../data/macro/windows/nfp-2026-12-04/1.json')
    const baseWindow = JSON.parse(readFileSync(nfpWindowFixture, 'utf8'))
    const tSec = Math.floor(Date.parse('2027-01-08T13:30:00Z') / 1000)
    const liveFixtureFile = join(outDir, 'live-nfp-jan.json')
    writeFileSync(
      liveFixtureFile,
      JSON.stringify({
        data: {
          slug: 'nfp-2027-01-08',
          effectiveAt: '2027-01-08T13:30:00Z',
          asOf: '2027-01-08T13:45:10Z',
          publicationId: publishedActual.manifest.publicationId,
          seriesId: baseWindow.seriesId,
          configurationHash: baseWindow.configurationHash,
          displayPriceCap: baseWindow.displayPriceCap,
          datasetGeneration: baseWindow.datasetGeneration,
          coverageStart: tSec - 3600,
          coverageEnd: tSec + 900,
          finalizedThrough: tSec + 900,
          sourceType: 'published_candles',
          archived: false,
          finalizedMinutes: baseWindow.candles.slice(0, 31).map((c: Record<string, unknown>, idx: number) => ({
            ...c,
            timestamp: tSec - 960 + idx * 60,
            offsetMinutes: idx - 15,
          })),
          currentMinute: null,
          missingOffsets: [],
        },
      }),
    )

    const remoteCard = await renderMacroCardToPng({
      slug: 'nfp-2027-01-08',
      horizon: '15m',
      manifestSource: 'https://insights.plether.com/macro/current.json',
      fixtureWindowPath: liveFixtureFile,
      outPath: join(outDir, 'nfp-jan-remote.png'),
      nowIso: '2027-01-08T13:45:10Z',
      fetchImpl: async (url: string) => {
        if (url === 'https://insights.plether.com/macro/current.json') {
          return new Response(JSON.stringify(publishedActual.manifest), {
            status: 200,
            headers: { 'Content-Type': 'application/json' },
          })
        }
        const ev = publishedActual.manifest.events.find((e: { slug: string }) => e.slug === 'nfp-2027-01-08')
        if (ev && url.endsWith(ev.assetPath)) {
          return new Response(JSON.stringify(publishedActual.built.eventSnapshots['nfp-2027-01-08']), {
            status: 200,
            headers: { 'Content-Type': 'application/json' },
          })
        }
        return new Response('not found', { status: 404 })
      },
    })
    expect(remoteCard.sourceKind).toBe('remote_manifest')
    expect(remoteCard.payload.priceOnly).toBe(false)
    expect(remoteCard.payload.firstActualText).toBe('+185k')
    expect(remoteCard.svg).toContain(remoteCard.payload.returnText)
    expect(remoteCard.svg).not.toContain('+185k')

    // 3. Recap without published actual & without --price-only fails closed
    await expect(
      renderMacroCardToPng({
        slug: 'nfp-2027-01-08',
        horizon: '15m',
        publicDir: outPublic,
        fixtureWindowPath: liveFixtureFile,
        nowIso: '2027-01-08T13:45:10Z',
      }),
    ).rejects.toThrow(/--price-only/i)

    // 4. Explicit --price-only succeeds with price-only card & filename, and rejects combining with --actual
    const priceOnlyCard = await renderMacroCardToPng({
      slug: 'nfp-2027-01-08',
      horizon: '15m',
      priceOnly: true,
      publicDir: outPublic,
      fixtureWindowPath: liveFixtureFile,
      outPath: join(outDir, 'nfp-jan-price-only.png'),
      nowIso: '2027-01-08T13:45:10Z',
    })
    expect(priceOnlyCard.payload.priceOnly).toBe(true)
    expect(priceOnlyCard.svg).toContain('PLXY return after 15 minutes · Price only')
    expect(priceOnlyCard.svg).not.toContain('100% @')

    await expect(
      renderMacroCardToPng({
        slug: 'nfp-2027-01-08',
        horizon: '15m',
        priceOnly: true,
        actualInt: 185,
        sourceUrl: 'https://www.bls.gov/bls/news-release/empsit.htm',
        publicDir: outPublic,
      }),
    ).rejects.toThrow(/Cannot combine --price-only with --actual/i)

    // 5. The pre-release card describes prior surprises, never a forecast.
    const matrix = await renderMacroCardToPng({
      slug: 'nfp-2027-01-08',
      horizon: '15m',
      variant: 'matrix',
      publicDir: outPublic,
      outPath: join(outDir, 'nfp-matrix.png'),
      nowIso: '2026-12-23T12:00:00Z',
    })
    expect(readPngDimensions(matrix.pngBytes)).toEqual({ width: 2400, height: 1260 })
    expect(matrix.svg).toContain('US nonfarm payrolls')
    expect(matrix.svg).toContain('>8 of 9</text>')
    expect(matrix.svg).toContain('PLXY at 15 min')
    expect(matrix.svg).not.toMatch(/×|consensus|scenario|matrix|localhost|127\.0\.0\.1|100% @/i)
    const tweet = new URL(buildShareTweetUrl(matrix.payload, matrix.payload.canonicalUrl))
    expect(tweet.searchParams.get('text')).toContain('8 of 9')
    const manifest = JSON.parse(readFileSync(join(outPublic, 'macro/current.json'), 'utf8'))
    const payroll = manifest.events.find((e: { slug: string }) => e.slug === 'nfp-2027-01-08')
    const snapshot = JSON.parse(readFileSync(join(outPublic, payroll.assetPath), 'utf8'))
    expect(buildOgCardSvg(selectMacroEventOgCardData(snapshot))).toBe(matrix.svg)

    // 6. Rejects --horizon 90m on 60m catalysts (CPI/NFP)
    await expect(
      renderMacroCardToPng({
        slug: 'cpi-2026-12-10',
        horizon: '90m',
        variant: 'recap',
        publicDir: outPublic,
        nowIso: '2026-12-23T12:00:00Z',
      }),
    ).rejects.toThrow(/only supported for 90-minute catalysts/i)

    // 7. The underlying reversal stays verified. Only the return goes on the image.
    const fomcDataDir = makeTempDir('macro-fomc-data-')
    const fomcPublicDir = makeTempDir('macro-fomc-pub-')
    const fomcT = Math.floor(Date.parse('2026-12-16T19:00:00Z') / 1000)
    const cap = 200_000_000n
    const fomcCandles = Array.from({ length: 106 }, (_, idx) => {
      const off = idx - 15
      const pct =
        off <= 0
          ? 0
          : off <= 15
            ? (0.3 * off) / 15
            : off <= 30
              ? 0.3 - (0.02 * (off - 15)) / 15
              : 0.28 - (0.5 * (off - 30)) / 60
      const dClose = BigInt(Math.round(1e8 * (1 + pct / 100)))
      const raw = (cap - dClose).toString()
      return {
        timestamp: fomcT + (off - 1) * 60,
        offsetMinutes: off,
        rawOpenPrice: raw,
        rawHighPrice: (cap - dClose + 20_000n).toString(),
        rawLowPrice: (cap - dClose - 20_000n).toString(),
        rawClosePrice: raw,
        sampleCount: 15,
        quality: 'observed',
        revision: 15,
        priceComplete: true,
        volumeComplete: true,
        tradeCount: 0,
      }
    })
    writeFileSync(
      join(fomcDataDir, 'catalysts.json'),
      JSON.stringify({
        schemaVersion: 1,
        reservedSlugs: ['nfp', 'cpi', 'ppi', 'fomc', 'ecb', 'boj', 'methodology'],
        catalysts: [
          {
            key: 'fomc',
            title: 'FOMC Rate Decision & Press Conference',
            shortTitle: 'FOMC Rate Decision',
            currency: 'USD',
            category: 'central_bank',
            importance: 'tier1',
            valueDisplayMode: 'rate_pct_from_bps',
            windowPostMinutes: 90,
            secondaryHorizon: '90m',
            defaultCohortMonths: 24,
            expectationMethod: 'cme_fedwatch',
            supportsStatementPresserReversal: true,
            reporter: 'Federal Reserve',
            seriesDefinition: 'FOMC target federal funds upper-bound rate in bps.',
            reportingUnit: 'basis points',
            unitShort: '%',
            decimalScale: 2,
            comparisonRuleVersion: 'macro-compare-v1',
            officialScheduleUrl: 'https://www.federalreserve.gov/monetarypolicy/fomccalendars.htm',
            archiveUrl: 'https://www.federalreserve.gov/monetarypolicy/fomccalendars.htm',
            surpriseLabels: { positive: 'Higher than expected', zero: 'As expected', negative: 'Lower than expected' },
            consensusPolicy: 'Requires dated CME FedWatch modal target rate before T.',
          },
        ],
      }),
    )
    writeFileSync(
      join(fomcDataDir, 'events.json'),
      JSON.stringify({
        schemaVersion: 1,
        publicationId: 'macro-fomc-card-r1',
        asOf: '2026-12-23T12:00:00Z',
        network: 'mainnet',
        features: { enabled: true, liveEnabled: true, exportsEnabled: true },
        expectedBasket: {
          seriesId: 'dxy-v1',
          configurationHash: 'sha256:test',
          displayPriceCap: '200000000',
        },
        events: [
          {
            slug: 'fomc-2026-12-16',
            catalyst: 'fomc',
            referencePeriod: '2026-12',
            originalScheduledAt: '2026-12-16T19:00:00Z',
            effectiveAt: '2026-12-16T19:00:00Z',
            timingPrecision: 'confirmed_minute',
            markers: [
              { offsetMinutes: 30, atIso: '2026-12-16T19:30:00Z', kind: 'press_conference', label: 'Presser (+30m)' },
            ],
            schedulingStatus: 'released',
            scheduleNotice: null,
            scheduleHistory: [],
            scheduleSource: { label: 'Federal Reserve', url: 'https://www.federalreserve.gov/monetarypolicy/fomccalendars.htm' },
            checkedAt: '2026-12-23T11:00:00Z',
            contentRevision: 1,
            supersededRevision: null,
            published: true,
            network: 'all',
            liveEnabled: false,
            overlappingReleases: [],
            values: {
              previousAsKnown: {
                scaledInt: 450,
                sourceLabel: 'Federal Reserve',
                sourceUrl: 'https://www.federalreserve.gov/monetarypolicy/fomccalendars.htm',
                publishedAt: '2026-12-15T12:00:00Z',
                capturedAt: '2026-12-15T12:00:00Z',
              },
              consensus: {
                scaledInt: 425,
                sourceLabel: 'CME FedWatch',
                sourceUrl: 'https://www.cmegroup.com/markets/interest-rates/cme-fedwatch-tool.html',
                publishedAt: '2026-12-15T18:00:00Z',
                capturedAt: '2026-12-15T18:00:00Z',
                pollDefinition: 'CME FedWatch modal target rate',
                vintageAt: '2026-12-15T18:00:00Z',
                lockedAt: '2026-12-16T19:00:00Z',
                expectationMethod: 'cme_fedwatch',
              },
              firstActual: {
                scaledInt: 425,
                sourceLabel: 'Federal Reserve',
                sourceUrl: 'https://www.federalreserve.gov/monetarypolicy/fomccalendars.htm',
                publishedAt: '2026-12-16T19:00:00Z',
                capturedAt: '2026-12-16T19:00:00Z',
                verifiedAt: '2026-12-16T19:00:00Z',
              },
              revisions: [],
              corrections: [],
              secondaryContext: [],
            },
            activeWindowRevision: 1,
            frozenComparisonSet: null,
          },
        ],
      }),
    )
    const fomcWinDir = join(fomcDataDir, 'windows', 'fomc-2026-12-16')
    const { mkdirSync } = await import('node:fs')
    mkdirSync(fomcWinDir, { recursive: true })
    writeFileSync(
      join(fomcWinDir, '1.json'),
      JSON.stringify({
        slug: 'fomc-2026-12-16',
        revision: 1,
        effectiveAt: '2026-12-16T19:00:00Z',
        windowStart: fomcT - 960,
        windowEnd: fomcT + 5400,
        intervalSeconds: 60,
        chainId: 42161,
        seriesId: 'dxy-v1',
        configurationHash: 'sha256:test',
        displayPriceCap: '200000000',
        sourceType: 'published_candles',
        datasetGeneration: 10,
        coverageStart: fomcT - 86400,
        coverageEnd: fomcT + 86400,
        finalizedThrough: fomcT + 7200,
        collectedAt: '2026-12-23T11:00:00Z',
        inputCursors: [],
        inputDigest: `sha256:${'d'.repeat(64)}`,
        calculationVersion: 'macro-calc-v1',
        candles: fomcCandles,
        missingOffsets: [],
      }),
    )
    runMacroBuild({ dataDir: fomcDataDir, publicDir: fomcPublicDir, targetNetwork: 'mainnet' })
    const fomc90Card = await renderMacroCardToPng({
      slug: 'fomc-2026-12-16',
      horizon: '90m',
      variant: 'recap',
      publicDir: fomcPublicDir,
      outPath: join(outDir, 'fomc-90m.png'),
      nowIso: '2026-12-23T12:00:00Z',
    })
    expect(readPngDimensions(fomc90Card.pngBytes)).toEqual({ width: 2400, height: 1260 })
    expect(fomc90Card.payload.horizon).toBe('90m')
    expect(fomc90Card.payload.reversalOutcomeLabel).toBe('Full reversal')
    const fomcBrowserSvg = buildShareCardSvg(fomc90Card.payload)
    for (const svg of [fomc90Card.svg, fomcBrowserSvg]) {
      expect(svg).toContain(fomc90Card.payload.returnText)
      expect(svg).toContain('PLXY · 90 min')
      expect(svg).not.toMatch(/Full reversal|Presser|INDICATIVE|100% @/)
    }
  }, 20_000)

  it('builds P2.0 Pyth 6-feed export manifests for missing historical windows and optional overlap parity checks', () => {
    const missingOnly = buildMacroExportManifest({ includeExisting: false })
    expect(missingOnly.chainId).toBe(42161)
    // The twelve joint BEA releases add ten priced windows and two pre-coverage gaps.
    expect(missingOnly.requests).toHaveLength(20)
    const gdp = buildMacroExportManifest({ catalystFilter: 'gdp' })
    expect(gdp.requests.map((r: { slug: string }) => r.slug)).toEqual(['pce-2026-02-20', 'pce-2026-03-13'])
    expect(missingOnly.requests).toContainEqual(expect.objectContaining({ slug: 'ppi-2026-01-30', effectiveAt: '2026-01-30T13:30:00Z' }))
    expect(missingOnly.requests).toContainEqual(expect.objectContaining({ slug: 'ppi-2026-03-12', effectiveAt: '2026-03-18T12:30:00Z' }))
    expect(missingOnly.requests.some((r: { slug: string }) => r.slug === 'nfp-2026-12-04')).toBe(false)
    expect(missingOnly.requests.some((r: { slug: string }) => r.slug === 'cpi-2026-12-10')).toBe(false)
    expect(missingOnly.requests.some((r: { slug: string }) => r.slug === 'nfp-2026-04-03')).toBe(false)
    expect(missingOnly.requests.some((r: { slug: string }) => r.slug === 'fomc-2026-12-09')).toBe(false)
    expect(missingOnly.requests.some((r: { slug: string }) => r.slug === 'ecb-2026-12-17')).toBe(false)
    expect(missingOnly.requests.some((r: { slug: string }) => r.slug === 'boj-2026-12-18')).toBe(false)
    expect(missingOnly.requests.some((r: { slug: string }) => r.slug === 'nfp-2026-01-09')).toBe(true)
    expect(missingOnly.requests.some((r: { slug: string }) => r.slug === 'nfp-2027-01-08')).toBe(false)

    const withOverlap = buildMacroExportManifest({ includeExisting: true })
    expect(withOverlap.requests).toHaveLength(81)
    expect(withOverlap.requests.some((r: { slug: string }) => r.slug.startsWith('gdp-'))).toBe(false)
    const decNfp = withOverlap.requests.find((r: { slug: string }) => r.slug === 'nfp-2026-12-04')
    expect(decNfp).toEqual({
      slug: 'nfp-2026-12-04',
      revision: 2,
      effectiveAt: '2026-12-04T13:30:00Z',
      windowStart: 1796390040,
      windowEnd: 1796394600,
      windowPart: null,
    })
  })

  it('hardens R2 publishing with atomic --batch promotion, pre-write rollback snapshots, --rollback-id restore, immutable audit logs, and live HTTP verification', async () => {
    const r2 = makeInMemoryR2Client('plether-macro-sepolia')

    // 1. Seed initial NFP actual into R2
    const step1 = preparePublishedActualManifest({
      slug: 'nfp-2027-01-08',
      actualInt: 180,
      sourceUrl: 'https://www.bls.gov/bls/news-release/empsit.htm',
      nowIso: '2027-01-08T13:30:15Z',
      targetNetwork: 'sepolia',
    })
    const promo1 = await promoteManifestToR2({
      manifest: step1.manifest,
      files: step1.built.files,
      targetNetwork: 'sepolia',
      r2Client: r2,
      actor: 'editor-a',
      mode: 'cli',
      action: step1.action,
      changedEvents: step1.changedEvents,
      recordedAtIso: '2027-01-08T13:30:15Z',
    })
    expect(promo1.promoted).toBe(true)
    expect(promo1.rollbackSnapshotKey).toBeNull() // first write has no prior R2 manifest
    expect(promo1.auditRecord).toMatchObject({
      actor: 'editor-a',
      mode: 'cli',
      action: 'publish_actual',
      previousPublicationId: null,
      nextPublicationId: firstId,
    })
    expect(promo1.auditRecord.changedEvents).toEqual([
      {
        slug: 'nfp-2027-01-08',
        previousRevision: 1,
        nextRevision: 2,
        previousActualScaledInt: null,
        nextActualScaledInt: 180,
        correctionReason: null,
      },
    ])

    // 2. Atomic --batch promotion (correction on NFP + first actual on CPI in ONE revision bump & swap)
    const liveBeforeBatch = await loadExistingR2State({
      r2Client: r2,
      targetNetwork: 'sepolia',
      localEvents: step1.eventsCatalog.events.map((ev: { slug: string }) =>
        ev.slug === 'nfp-2027-01-08'
          ? { ...ev, contentRevision: 1, schedulingStatus: 'scheduled', values: { firstActual: null } }
          : ev,
      ),
    })

    // Duplicate slugs in a batch MUST fail
    expect(() =>
      preparePublishedActualManifest({
        batchUpdates: [
          { slug: 'cpi-2027-01-13', actualInt: 3, sourceUrl: 'https://www.bls.gov/bls/news-release/cpi.htm' },
          { slug: 'cpi-2027-01-13', actualInt: 4, sourceUrl: 'https://www.bls.gov/bls/news-release/cpi.htm' },
        ],
        existingR2Manifest: liveBeforeBatch.existingR2Manifest,
        existingR2SnapshotsBySlug: liveBeforeBatch.existingR2SnapshotsBySlug,
        nowIso: '2027-01-13T13:30:10Z',
        targetNetwork: 'sepolia',
      }),
    ).toThrow(/Duplicate slug/i)

    const batchPrep = preparePublishedActualManifest({
      batchUpdates: [
        {
          slug: 'nfp-2027-01-08',
          actualInt: 185,
          sourceUrl: 'https://www.bls.gov/bls/news-release/empsit.htm',
          correctionReason: 'Corrected headline transcription from BLS table B-1',
        },
        {
          slug: 'cpi-2027-01-13',
          actual: 3,
          sourceUrl: 'https://www.bls.gov/bls/news-release/cpi.htm',
        },
      ],
      existingR2Manifest: liveBeforeBatch.existingR2Manifest,
      existingR2SnapshotsBySlug: liveBeforeBatch.existingR2SnapshotsBySlug,
      nowIso: '2027-01-13T13:30:20Z',
      targetNetwork: 'sepolia',
    })
    expect(batchPrep.action).toBe('batch_publish')
    expect(batchPrep.manifest.manifestRevision).toBe(seed.manifestRevision + 2)
    expect(batchPrep.manifest.publicationId).toBe(batchId)
    expect(batchPrep.changedEvents).toHaveLength(2)

    const promo2 = await promoteManifestToR2({
      manifest: batchPrep.manifest,
      files: batchPrep.built.files,
      targetNetwork: 'sepolia',
      r2Client: r2,
      actor: 'backup-editor',
      mode: 'github_actions',
      action: batchPrep.action,
      changedEvents: batchPrep.changedEvents,
      recordedAtIso: '2027-01-13T13:30:20Z',
    })

    // Pre-write rollback snapshot MUST exist in R2 under the previous publicationId
    expect(promo2.rollbackSnapshotKey).toBe('macro/sepolia/snapshots/' + firstId + '.json')
    expect(r2.store.has('macro/sepolia/snapshots/' + firstId + '.json')).toBe(true)
    expect(promo2.previousPublicationId).toBe(firstId)

    // Audit entry MUST be stored immutably in R2 with full batch diff metadata
    expect(r2.store.has(promo2.auditKey)).toBe(true)
    const persistedAudit = JSON.parse(r2.store.get(promo2.auditKey)!.text) as {
      mode: string
      action: string
      actor: string
      previousPublicationId: string
      nextPublicationId: string
      rollbackSnapshotKey: string
      changedEvents: { slug: string }[]
    }
    expect(persistedAudit.mode).toBe('github_actions')
    expect(persistedAudit.action).toBe('batch_publish')
    expect(persistedAudit.actor).toBe('backup-editor')
    expect(persistedAudit.previousPublicationId).toBe(firstId)
    expect(persistedAudit.nextPublicationId).toBe(batchId)
    expect(persistedAudit.rollbackSnapshotKey).toBe('macro/sepolia/snapshots/' + firstId + '.json')
    expect(persistedAudit.changedEvents.map((c) => c.slug)).toEqual(['nfp-2027-01-08', 'cpi-2027-01-13'])

    // 3. Post-publish live HTTP verification hook
    let calls = 0
    const verifyOk = await verifyLivePublishedMacro({
      origin: 'https://insights.sepolia.plether.com',
      expectedManifest: batchPrep.manifest,
      changedSlugs: ['nfp-2027-01-08', 'cpi-2027-01-13'],
      previousPublicationId: promo2.previousPublicationId,
      r2Bucket: 'plether-macro-sepolia',
      retryDelayMs: 0,
      fetchImpl: async (url: string) => {
        calls += 1
        // Simulate transient 503 on first attempt, then healthy R2 responses
        if (calls === 1) {
          return new Response('temporary edge error', { status: 503 })
        }
        if (url === 'https://insights.sepolia.plether.com/macro/current.json') {
          return new Response(JSON.stringify(batchPrep.manifest), {
            status: 200,
            headers: {
              'Content-Type': 'application/json',
              'X-Plether-Macro-Source': 'r2',
            },
          })
        }
        const relPath = new URL(url).pathname.slice(1)
        const content = batchPrep.built.files[relPath]
        if (content) {
          return new Response(content, {
            status: 200,
            headers: { 'Content-Type': 'application/json' },
          })
        }
        return new Response('not found', { status: 404 })
      },
    })
    expect(verifyOk.verified).toBe(true)
    expect(verifyOk.attempts).toBe(2)
    // Checks current.json + 2 changed event assets + 2 series assets = 5 URLs
    expect(verifyOk.checkedUrls).toHaveLength(5)

    // Verification failure prints exact one-command --rollback-id hint
    await expect(
      verifyLivePublishedMacro({
        origin: 'https://insights.sepolia.plether.com',
        expectedManifest: batchPrep.manifest,
        changedSlugs: ['cpi-2027-01-13'],
        previousPublicationId: promo2.previousPublicationId,
        r2Bucket: 'plether-macro-sepolia',
        maxAttempts: 1,
        retryDelayMs: 0,
        fetchImpl: async () =>
          new Response(JSON.stringify(step1.manifest), {
            status: 200,
            headers: {
              'Content-Type': 'application/json',
              'X-Plether-Macro-Source': 'assets',
            },
          }),
      }),
    ).rejects.toThrow('--rollback-id ' + firstId)
    await expect(
      verifyLivePublishedMacro({
        origin: 'https://insights.sepolia.plether.com',
        expectedManifest: batchPrep.manifest,
        changedSlugs: ['cpi-2027-01-13'],
        previousPublicationId: promo2.previousPublicationId,
        r2Bucket: 'plether-macro-sepolia',
        maxAttempts: 1,
        retryDelayMs: 0,
        fetchImpl: async () =>
          new Response(JSON.stringify(step1.manifest), {
            status: 200,
            headers: {
              'Content-Type': 'application/json',
              'X-Plether-Macro-Source': 'assets',
            },
          }),
      }),
    ).rejects.toBeInstanceOf(LiveVerificationError)

    // 4. One-command R2-native --rollback-id restores the original publication cleanly with bumped revision
    const loadedSnap = await loadR2RollbackSnapshot({
      r2Client: r2,
      targetNetwork: 'sepolia',
      publicationId: firstId,
    })
    expect(loadedSnap.snapshotKey).toBe('macro/sepolia/snapshots/' + firstId + '.json')
    const rollbackPrep = preparePublishedActualManifest({
      rollbackManifest: loadedSnap.manifest,
      existingR2Manifest: batchPrep.manifest,
      nowIso: '2027-01-13T13:32:00Z',
      targetNetwork: 'sepolia',
    })
    expect(rollbackPrep.action).toBe('rollback')
    expect(rollbackPrep.manifest.manifestRevision).toBe(seed.manifestRevision + 3)
    expect(rollbackPrep.manifest.publicationId).toBe('macro-2027-01-13-r' + String(seed.manifestRevision + 3))
    const promoRollback = await promoteManifestToR2({
      manifest: rollbackPrep.manifest,
      targetNetwork: 'sepolia',
      r2Client: r2,
      allowRollback: true,
      action: 'rollback',
      recordedAtIso: '2027-01-13T13:32:00Z',
    })
    expect(promoRollback.promoted).toBe(true)
    expect(promoRollback.rollbackSnapshotKey).toBe('macro/sepolia/snapshots/' + batchId + '.json')
    // Restored manifest reverts NFP back to +180k and CPI back to pending
    const currentAfterRollback = JSON.parse(r2.store.get('macro/sepolia/current.json')!.text) as {
      events: { slug: string; valuesSummary: { firstActualText: string | null } }[]
    }
    expect(
      currentAfterRollback.events.find((e) => e.slug === 'nfp-2027-01-08')?.valuesSummary.firstActualText,
    ).toBe('+180k')
    expect(
      currentAfterRollback.events.find((e) => e.slug === 'cpi-2027-01-13')?.valuesSummary.firstActualText,
    ).toBeNull()

    // 5. Backup GitHub Actions workflow exists with master-only guard, concurrency lock, and safe dry_run default
    const workflowPath = resolve(process.cwd(), '../../.github/workflows/macro-publish-actual.yml')
    expect(existsSync(workflowPath)).toBe(true)
    const workflowYaml = readFileSync(workflowPath, 'utf8')
    expect(workflowYaml).toContain('refs/heads/master')
    expect(workflowYaml).toContain('macro-publish-actual-${{ inputs.environment }}')
    expect(workflowYaml).toContain('insights-admin-${{ inputs.environment }}')
    expect(workflowYaml).toContain('scripts/publish-macro-actual.mjs')
    expect(workflowYaml).toContain('--verify-origin')
  })

  it('executes the full P2.5 Phase 2 rehearsal harness (90m FOMC card, overlapping ECB+PPI batch, BoJ dual-window promotion, rollback & disable-live)', async () => {
    const outDir = makeTempDir('macro-p25-cards-')
    const result = await runMacroPhase2Rehearsal({ outDir })
    expect(result.ok).toBe(true)
    expect(result.checks.map((c: { id: string }) => c.id)).toEqual([
      'fomc_90m_reversal_and_card',
      'overlapping_batch_publish',
      'boj_dual_window_and_promotion',
      'rollback_and_disable_live',
    ])
    expect(result.auditKeys.length).toBeGreaterThanOrEqual(4)
    expect(result.snapshotKeys.length).toBeGreaterThanOrEqual(3)
    expect(existsSync(result.cardPath)).toBe(true)
  })
})
