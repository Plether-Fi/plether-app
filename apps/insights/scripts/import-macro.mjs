import { createHash } from 'node:crypto';
import { existsSync, mkdirSync, readFileSync, writeFileSync } from 'node:fs';
import { dirname, join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { CALCULATION_VERSION, computeWindowMetrics } from '../src/macro/math.ts';
import { computeWindowBounds, fetchLiveMacroWindow } from '../src/macro/windowAdapter.js';
import { loadMacroInputs, MACRO_DATA_DIR, parseCliArgs } from './macro-io.mjs';

export async function runMacroImport({
  slug,
  dataDir = MACRO_DATA_DIR,
  baseUrl = 'https://app.plether.com/api/perps/v1',
  fixtureDir = null,
  outPath = null,
  nowSec = Math.floor(Date.now() / 1000),
  fetchImpl = globalThis.fetch,
}) {
  if (!slug || typeof slug !== 'string') {
    throw new Error('Usage: npm run macro:import -- --slug <slug> [--base-url <url>] [--fixture-dir <dir>] [--out <path>]');
  }
  const { catalysts, events } = loadMacroInputs(dataDir);
  const event = events.events.find((e) => e.slug === slug);
  if (!event) {
    throw new Error(`Event "${slug}" not found in data/macro/events.json.`);
  }
  if (event.sharedWindowSlug) throw new Error('Import the shared PLXY window once with --slug ' + event.sharedWindowSlug);
  const catalyst = catalysts.catalysts.find((c) => c.key === event.catalyst);
  const windowPostMinutes = catalyst?.windowPostMinutes === 90 ? 90 : 60;
  if (!event.effectiveAt) {
    throw new Error(`Event "${slug}" does not have a confirmed effectiveAt instant.`);
  }
  const bounds = computeWindowBounds(event.effectiveAt, windowPostMinutes);
  if (!bounds) {
    throw new Error(`Event "${slug}" effectiveAt "${event.effectiveAt}" is not minute-aligned.`);
  }

  const rawPayloads = [];
  const cursors = [];

  const fetchJson = async (apiPath) => {
    const parsed = new URL(apiPath, 'https://placeholder.local');
    const cursorParam = parsed.searchParams.get('cursor');
    if (cursorParam) cursors.push(Number(cursorParam));

    if (fixtureDir) {
      const candidateNames = cursorParam
        ? [`candles-${cursorParam}.json`, `page-${cursorParam}.json`]
        : ['current.json'];
      for (const name of candidateNames) {
        const p = join(fixtureDir, name);
        if (existsSync(p)) {
          const text = readFileSync(p, 'utf8');
          rawPayloads.push(text);
          return { ok: true, status: 200, body: JSON.parse(text) };
        }
      }
      return { ok: false, status: 404, code: 'fixture_missing', message: `Missing fixture for ${apiPath}` };
    }

    const cleanBase = baseUrl.replace(/\/+$/, '');
    const targetUrl = `${cleanBase}${apiPath.replace(/^\/api\/perps/, '/perps')}`;
    const res = await fetchImpl(targetUrl, {
      headers: { Accept: 'application/json' },
    });
    if (!res.ok) {
      return {
        ok: false,
        status: res.status,
        code: 'upstream_http_error',
        message: `Upstream returned HTTP ${String(res.status)} for ${targetUrl}`,
      };
    }
    const text = await res.text();
    rawPayloads.push(text);
    return { ok: true, status: 200, body: JSON.parse(text) };
  };

  const result = await fetchLiveMacroWindow({
    slug,
    effectiveAt: event.effectiveAt,
    publicationId: events.publicationId,
    nowSec,
    includeCurrent: false,
    expectedBasket: events.expectedBasket,
    windowPostMinutes,
    fetchJson,
  });

  if (!result.ok) {
    throw new Error(`Import failed (${result.code}): ${result.message}`);
  }

  const payload = result.body.data;
  const nextRevision = (event.activeWindowRevision ?? 0) + 1;
  const inputDigest =
    'sha256:' + createHash('sha256').update(rawPayloads.join('\n')).digest('hex');

  const candidateWindow = {
    slug,
    revision: nextRevision,
    effectiveAt: event.effectiveAt,
    windowStart: bounds.windowStart,
    windowEnd: bounds.windowEnd,
    intervalSeconds: 60,
    chainId: result.body.meta?.chainId ?? 42161,
    seriesId: payload.seriesId,
    configurationHash: payload.configurationHash,
    displayPriceCap: payload.displayPriceCap,
    sourceType: 'published_candles',
    datasetGeneration: payload.datasetGeneration,
    coverageStart: payload.coverageStart,
    coverageEnd: payload.coverageEnd,
    finalizedThrough: payload.finalizedThrough,
    collectedAt: new Date(nowSec * 1000).toISOString().replace('.000Z', 'Z'),
    inputCursors: [...new Set(cursors)].sort((a, b) => a - b),
    inputDigest,
    calculationVersion: CALCULATION_VERSION,
    candles: payload.finalizedMinutes,
    missingOffsets: payload.missingOffsets,
  };

  // Never overwrite a published revision; always emit into candidates/ unless explicit safe outPath
  const publishedPath = join(dataDir, 'windows', slug, `${String(event.activeWindowRevision ?? 0)}.json`);
  const targetPath = outPath
    ? resolve(outPath)
    : join(dataDir, 'candidates', `${slug}-r${String(nextRevision)}.json`);

  if (resolve(targetPath) === resolve(publishedPath)) {
    throw new Error(`Refusing to overwrite published revision at ${publishedPath}.`);
  }

  mkdirSync(dirname(targetPath), { recursive: true });
  writeFileSync(targetPath, JSON.stringify(candidateWindow, null, 2) + '\n', 'utf8');

  // Compare against previous published revision if present
  let comparison = null;
  if (event.activeWindowRevision !== null && existsSync(publishedPath)) {
    const prev = JSON.parse(readFileSync(publishedPath, 'utf8'));
    const prevMetrics = computeWindowMetrics({
      effectiveAt: prev.effectiveAt,
      displayPriceCap: prev.displayPriceCap,
      sourceType: prev.sourceType,
      finalizedCandles: prev.candles,
    });
    const nextMetrics = computeWindowMetrics({
      effectiveAt: candidateWindow.effectiveAt,
      displayPriceCap: candidateWindow.displayPriceCap,
      sourceType: candidateWindow.sourceType,
      finalizedCandles: candidateWindow.candles,
    });
    comparison = {
      previousRevision: prev.revision,
      previousQuality: prevMetrics.aggregateQuality,
      nextQuality: nextMetrics.aggregateQuality,
      previous15m: prevMetrics.return15m.returnPct,
      next15m: nextMetrics.return15m.returnPct,
      previous60m: prevMetrics.return60m.returnPct,
      next60m: nextMetrics.return60m.returnPct,
      provenanceChanged: prevMetrics.aggregateQuality !== nextMetrics.aggregateQuality,
    };
  }

  return { targetPath, candidateWindow, comparison };
}

if (process.argv[1] && resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  const { flags } = parseCliArgs(process.argv.slice(2));
  const slug = typeof flags.get('slug') === 'string' ? flags.get('slug') : '';
  const dataDir = typeof flags.get('data-dir') === 'string' ? resolve(flags.get('data-dir')) : MACRO_DATA_DIR;
  const baseUrl = typeof flags.get('base-url') === 'string' ? flags.get('base-url') : 'https://app.plether.com/api/perps/v1';
  const fixtureDir = typeof flags.get('fixture-dir') === 'string' ? resolve(flags.get('fixture-dir')) : null;
  const outPath = typeof flags.get('out') === 'string' ? resolve(flags.get('out')) : null;
  const nowSec = typeof flags.get('now') === 'string'
    ? Math.floor(Date.parse(flags.get('now')) / 1000)
    : Math.floor(Date.now() / 1000);

  const res = await runMacroImport({ slug, dataDir, baseUrl, fixtureDir, outPath, nowSec });
  console.log(
    `Imported reviewable candidate ${res.targetPath} (${String(res.candidateWindow.candles.length)} finalized minutes, ${String(res.candidateWindow.missingOffsets.length)} missing)`,
  );
  if (res.comparison) {
    console.log('Comparison against published revision:', JSON.stringify(res.comparison));
  }
}
