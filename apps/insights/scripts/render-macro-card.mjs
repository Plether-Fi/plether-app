import { existsSync, mkdirSync, readFileSync, writeFileSync } from 'node:fs';
import { dirname, join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { Resvg, initWasm } from '@resvg/resvg-wasm';
import { CARD_STYLES, DEFAULT_CARD_STYLE } from '../src/share/style.ts';
import { buildMacroArtifacts } from '../src/macro/builder.ts';
import { macroShareOptions } from '../src/macro/shareStories.ts';
import {
  buildMacroMatrixCardSvg,
  buildMacroRecapCardSvg,
} from '../src/macro/macroCardSvg.js';
import {
  buildMacroEventViewModel,
  buildMacroMatrixCardPayload,
  buildMacroRecapCardPayload,
} from '../src/macro/viewModel.ts';
import { fetchLiveMacroWindow, isValidMacroManifest } from '../src/macro/windowAdapter.js';
import { decodeWoff1ToSfnt } from './build-worker.mjs';
import {
  INSIGHTS_ROOT,
  loadMacroInputs,
  MACRO_DATA_DIR,
  parseCliArgs,
  resolveTargetNetwork,
} from './macro-io.mjs';

let wasmReady = false;
let cachedFonts = null;

async function ensureResvgAndFonts() {
  if (!wasmReady) {
    const wasmPath = resolve(INSIGHTS_ROOT, 'node_modules/@resvg/resvg-wasm/index_bg.wasm');
    await initWasm(readFileSync(wasmPath));
    wasmReady = true;
  }
  if (!cachedFonts) {
    const fontPaths = [
      resolve(INSIGHTS_ROOT, 'node_modules/@fontsource/uncut-sans/files/uncut-sans-latin-500-normal.woff'),
      resolve(INSIGHTS_ROOT, 'node_modules/@fontsource/uncut-sans/files/uncut-sans-latin-700-normal.woff'),
      resolve(INSIGHTS_ROOT, 'node_modules/@fontsource/jetbrains-mono/files/jetbrains-mono-latin-700-normal.woff'),
    ];
    cachedFonts = fontPaths.map((p) => decodeWoff1ToSfnt(readFileSync(p)));
  }
  return cachedFonts;
}

function isHttpUrl(value) {
  return typeof value === 'string' && /^https?:\/\//i.test(value.trim());
}

async function fetchJsonStrict(url, fetchImpl, label) {
  const res = await fetchImpl(url, { headers: { Accept: 'application/json' } });
  if (!res.ok) {
    throw new Error(`Failed to fetch ${label} from ${url} (HTTP ${String(res.status)}).`);
  }
  const ctype = res.headers.get('content-type')?.toLowerCase() ?? '';
  if (ctype.includes('text/html')) {
    throw new Error(`${label} returned HTML instead of JSON from ${url}.`);
  }
  const text = await res.text();
  if (text.trimStart().startsWith('<')) {
    throw new Error(`${label} returned HTML instead of JSON from ${url}.`);
  }
  return JSON.parse(text);
}

/**
 * Loads the published manifest and referenced event snapshot from either an HTTPS URL
 * (e.g. https://insights.plether.com/macro/current.json backed by R2) or a local built
 * manifest file (defaulting to public/macro/current.json).
 */
async function loadPublishedEventSnapshot({
  slug,
  manifestSource,
  publicDir,
  fetchImpl,
}) {
  if (isHttpUrl(manifestSource)) {
    const manifest = await fetchJsonStrict(manifestSource, fetchImpl, 'published Macro manifest');
    if (!isValidMacroManifest(manifest)) {
      throw new Error(`Published manifest at ${manifestSource} failed schema validation.`);
    }
    const eventSummary = manifest.events.find((e) => e.slug === slug);
    if (!eventSummary) {
      throw new Error(`Event "${slug}" not found in published manifest at ${manifestSource}.`);
    }
    const assetUrl = new URL(eventSummary.assetPath, manifestSource).toString();
    const snapshot = await fetchJsonStrict(assetUrl, fetchImpl, `event snapshot (${slug})`);
    return { manifest, snapshot, sourceKind: 'remote_manifest' };
  }

  const defaultCandidates = [
    join(publicDir, 'macro', 'current.json'),
    join(publicDir, 'current.json'),
  ];
  const manifestPath = manifestSource
    ? resolve(manifestSource)
    : (defaultCandidates.find((p) => existsSync(p)) ?? defaultCandidates[0]);

  if (!existsSync(manifestPath)) {
    return null;
  }

  const rawManifest = JSON.parse(readFileSync(manifestPath, 'utf8'));
  if (!isValidMacroManifest(rawManifest)) {
    throw new Error(`Local manifest at ${manifestPath} failed schema validation.`);
  }
  const eventSummary = rawManifest.events.find((e) => e.slug === slug);
  if (!eventSummary) {
    throw new Error(`Event "${slug}" not found in published manifest at ${manifestPath}.`);
  }

  // Resolve /macro/assets/... relative to either the manifest's root dir or publicDir
  const relAsset = eventSummary.assetPath.replace(/^\/+/, '');
  const candidateDirs = [
    dirname(dirname(manifestPath)),
    dirname(manifestPath),
    publicDir,
  ];
  for (const baseDir of candidateDirs) {
    const assetPath = join(baseDir, relAsset);
    if (existsSync(assetPath)) {
      const snapshot = JSON.parse(readFileSync(assetPath, 'utf8'));
      return { manifest: rawManifest, snapshot, sourceKind: 'local_manifest' };
    }
  }

  return null;
}

export async function renderMacroCardToPng({
  slug,
  horizon = '15m',
  variant = 'recap',
  style = DEFAULT_CARD_STYLE,
  priceOnly = false,
  manifestSource = null,
  actualInt = undefined,
  sourceUrl = null,
  sourceLabel = null,
  writeEvent = false,
  dataDir = MACRO_DATA_DIR,
  publicDir = resolve(INSIGHTS_ROOT, 'public'),
  fixtureWindowPath = null,
  baseUrl = null,
  outPath = null,
  targetNetwork = null,
  nowIso = null,
  fetchImpl = globalThis.fetch,
}) {
  if (!slug) {
    throw new Error(
      'Usage: npm run macro:card -- --slug <slug> [--horizon 15m|60m|90m] [--variant recap|matrix] [--style orange|plum] [--price-only] [--manifest <path-or-url>] [--actual <int> --source-url <url>] [--write-event] [--out <file.png>]',
    );
  }
  if (horizon !== '15m' && horizon !== '60m' && horizon !== '90m') {
    throw new Error(`Invalid --horizon "${String(horizon)}". Expected 15m, 60m, or 90m.`);
  }
  if (!CARD_STYLES.includes(style)) {
    throw new Error('Invalid --style. Expected orange or plum.');
  }
  if (variant !== 'recap' && variant !== 'matrix') {
    throw new Error(`Invalid --variant "${String(variant)}". Expected recap or matrix.`);
  }
  if (priceOnly && actualInt !== undefined) {
    throw new Error('Cannot combine --price-only with --actual.');
  }
  if (priceOnly && variant === 'matrix') {
    throw new Error('--price-only applies only to recap cards (--variant recap).');
  }

  const effectiveNowIso = nowIso ?? new Date().toISOString().replace(/\.\d{3}Z$/, 'Z');
  const nowMs = Date.parse(effectiveNowIso);
  const nowSec = Math.floor(nowMs / 1000);

  let snapshot = null;
  let activeManifest = null;
  let workingCatalog = null;
  let sourceKind = 'local_data';
  let resolvedNetwork = targetNetwork ?? 'mainnet';

  // Published manifest is the default source unless the caller supplies a local --actual override
  // or requests --write-event against dataDir.
  const usePublishedDefault = actualInt === undefined && !writeEvent;
  if (usePublishedDefault) {
    const published = await loadPublishedEventSnapshot({
      slug,
      manifestSource,
      publicDir,
      fetchImpl,
    });
    if (published) {
      if (targetNetwork && published.manifest.network !== targetNetwork) {
        throw new Error(
          `Published manifest network "${published.manifest.network}" does not match requested --network "${targetNetwork}".`,
        );
      }
      activeManifest = published.manifest;
      snapshot = published.snapshot;
      sourceKind = published.sourceKind;
      resolvedNetwork = published.manifest.network;
    } else if (manifestSource) {
      throw new Error(`Unable to load published manifest or snapshot from "${manifestSource}".`);
    }
  }

  // Fall back to building from dataDir when --actual / --write-event is used or no built manifest exists
  if (!snapshot) {
    const { catalysts, events, windowsByKey, currencyMoves, summaries } = loadMacroInputs(dataDir);
    workingCatalog = structuredClone(events);
    const event = workingCatalog.events.find((e) => e.slug === slug);
    if (!event) {
      throw new Error(`Event "${slug}" not found in events.json.`);
    }

    if (actualInt !== undefined) {
      if (!Number.isSafeInteger(actualInt)) {
        throw new Error(`--actual must be an integer; got "${String(actualInt)}".`);
      }
      if (!sourceUrl) {
        throw new Error('--source-url is required when supplying --actual.');
      }
      const prevRev = event.contentRevision;
      event.supersededRevision = prevRev;
      event.contentRevision = prevRev + 1;
      event.schedulingStatus = 'released';
      event.checkedAt = effectiveNowIso;
      event.values.firstActual = {
        scaledInt: actualInt,
        sourceLabel: sourceLabel || `${event.catalyst.toUpperCase()} Official Release`,
        sourceUrl,
        publishedAt: event.effectiveAt || effectiveNowIso,
        capturedAt: effectiveNowIso,
        verifiedAt: effectiveNowIso,
      };
      workingCatalog.asOf = effectiveNowIso;
    }

    const built = buildMacroArtifacts(catalysts, workingCatalog, windowsByKey, {
      currencyMoves,
      summaries,
      targetNetwork: resolvedNetwork,
      nowIso: effectiveNowIso,
    });
    snapshot = built.eventSnapshots[slug];
    activeManifest = built.manifest;
    if (!snapshot) {
      throw new Error(`Event "${slug}" is not published for network "${resolvedNetwork}".`);
    }
  }

  const event = snapshot.event;
  const catalystWindowPostMinutes = snapshot.catalyst?.windowPostMinutes === 90 ? 90 : 60;
  if (variant === 'recap' && horizon === '90m' && catalystWindowPostMinutes !== 90) {
    throw new Error(
      `Horizon "90m" is only supported for 90-minute catalysts (e.g. FOMC, ECB); "${slug}" uses a 60m window.`,
    );
  }

  // Enforce explicit --price-only when exporting a recap card without a verified official result
  if (variant === 'recap' && !priceOnly && event.values.firstActual === null) {
    throw new Error(
      `Event "${slug}" has no verified firstActual in the published manifest. Publish the actual first (macro:publish-actual), pass --actual <int> --source-url <url>, or pass --price-only to export an explicit price-only card.`,
    );
  }

  let liveWindow = null;
  if (fixtureWindowPath) {
    const raw = JSON.parse(readFileSync(resolve(fixtureWindowPath), 'utf8'));
    liveWindow = raw.data ?? raw;
  } else if (!snapshot.archivedWindow && baseUrl && event.effectiveAt) {
    const cleanBase = baseUrl.replace(/\/+$/, '');
    const res = await fetchLiveMacroWindow({
      slug,
      effectiveAt: event.effectiveAt,
      windowPostMinutes: catalystWindowPostMinutes,
      publicationId: activeManifest.publicationId,
      nowSec,
      includeCurrent: false,
      expectedBasket: activeManifest.expectedBasket,
      fetchJson: async (apiPath) => {
        const targetUrl = `${cleanBase}${apiPath.replace(/^\/api\/perps/, '/perps')}`;
        const response = await fetchImpl(targetUrl, { headers: { Accept: 'application/json' } });
        if (!response.ok) {
          return {
            ok: false,
            status: response.status,
            code: 'upstream_error',
            message: `HTTP ${String(response.status)}`,
          };
        }
        return { ok: true, status: 200, body: await response.json() };
      },
    });
    if (!res.ok) {
      throw new Error(`Failed to fetch live window (${res.code}): ${res.message}`);
    }
    liveWindow = res.body.data;
  }

  // Verify price finality for recap cards before rendering
  if (variant === 'recap') {
    const activeFinalizedThrough =
      liveWindow?.finalizedThrough ?? snapshot.archivedWindow?.finalizedThrough ?? null;
    const effectiveSec = event.effectiveAt ? Math.floor(Date.parse(event.effectiveAt) / 1000) : null;
    const horizonSeconds = horizon === '15m' ? 900 : horizon === '90m' ? 5400 : 3600;
    const requiredEndSec = effectiveSec !== null ? effectiveSec + horizonSeconds : null;
    if (
      requiredEndSec !== null &&
      activeFinalizedThrough !== null &&
      activeFinalizedThrough < requiredEndSec
    ) {
      throw new Error(
        `Cannot render ${horizon} recap card: finalizedThrough (${String(activeFinalizedThrough)}) is before required horizon end (${String(requiredEndSec)}).`,
      );
    }
  }

  const networkName = resolvedNetwork === 'sepolia' ? 'Arbitrum Sepolia' : 'Arbitrum One';
  const pageOrigin =
    resolvedNetwork === 'sepolia' ? 'https://insights.sepolia.plether.com' : 'https://insights.plether.com';

  const vm = buildMacroEventViewModel({
    snapshot,
    liveWindow,
    nowMs: variant === 'matrix' ? Date.parse(activeManifest.asOf) : nowMs,
    exportsEnabled: true,
  });

  let svg;
  let payload;
  if (variant === 'matrix') {
    const choices = macroShareOptions(vm, snapshot, networkName, pageOrigin);
    payload = choices.find(card => card.id === 'history' || card.id === 'schedule')?.data ??
      buildMacroMatrixCardPayload(vm, snapshot, networkName, pageOrigin);
    svg = buildMacroMatrixCardSvg(payload, '', style);
  } else {
    // Keep an explicit horizon and --price-only override. Otherwise pair
    // the selected move with the same verified surprise as the dialog.
    const paired = !priceOnly && macroShareOptions(vm, snapshot, networkName, pageOrigin)
      .find(({ data }) => data.kind === 'macro_recap' && data.horizon === horizon && data.story?.type === 'move');
    payload = paired?.data ?? buildMacroRecapCardPayload(vm, horizon, networkName, pageOrigin, {
      forcePriceOnly: priceOnly,
    });
    if (!payload) {
      throw new Error(
        `Finalized +${horizon} price path is incomplete or unavailable for "${slug}". Verify priceComplete and finalizedThrough.`,
      );
    }
    svg = buildMacroRecapCardSvg(payload, '', style);
  }

  const fontBuffers = await ensureResvgAndFonts();
  const resvg = new Resvg(svg, {
    fitTo: { mode: 'width', value: 2400 },
    font: {
      fontBuffers,
      loadSystemFonts: false,
      defaultFontFamily: 'Uncut Sans',
      sansSerifFamily: 'Uncut Sans',
      monospaceFamily: 'JetBrains Mono',
    },
  });
  const pngBytes = resvg.render().asPng();

  const priceOnlySuffix = variant === 'recap' && payload.priceOnly ? '-price-only' : '';
  const suffix = style === 'plum' ? '-plum.png' : '.png';
  const defaultFilename =
    variant === 'matrix'
      ? `plether-macro-matrix-${slug}-r${String(event.contentRevision)}${suffix}`
      : `plether-macro-recap-${slug}-r${String(event.contentRevision)}-${horizon}${priceOnlySuffix}${suffix}`;
  const finalOutPath = outPath ? resolve(outPath) : resolve(INSIGHTS_ROOT, 'dist', 'cards', defaultFilename);
  mkdirSync(dirname(finalOutPath), { recursive: true });
  writeFileSync(finalOutPath, pngBytes);

  if (writeEvent && actualInt !== undefined && workingCatalog) {
    writeFileSync(join(dataDir, 'events.json'), JSON.stringify(workingCatalog, null, 2) + '\n', 'utf8');
  }

  return { outPath: finalOutPath, svg, payload, pngBytes, viewModel: vm, sourceKind };
}

if (process.argv[1] && resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  const { flags } = parseCliArgs(process.argv.slice(2));
  const slug = typeof flags.get('slug') === 'string' ? flags.get('slug') : '';
  const horizon = typeof flags.get('horizon') === 'string' ? flags.get('horizon') : '15m';
  const variant = typeof flags.get('variant') === 'string' ? flags.get('variant') : 'recap';
  const priceOnly = flags.get('price-only') === true;
  const manifestSource =
    typeof flags.get('manifest') === 'string'
      ? flags.get('manifest')
      : typeof flags.get('manifest-url') === 'string'
        ? flags.get('manifest-url')
        : process.env.MACRO_MANIFEST_URL ?? null;
  const rawActual = flags.get('actual');
  const actualInt = typeof rawActual === 'string' && /^-?\d+$/.test(rawActual) ? Number(rawActual) : undefined;
  if (rawActual !== undefined && actualInt === undefined) {
    throw new Error(`Invalid integer for --actual: "${String(rawActual)}"`);
  }
  const sourceUrl = typeof flags.get('source-url') === 'string' ? flags.get('source-url') : null;
  const sourceLabel = typeof flags.get('source-label') === 'string' ? flags.get('source-label') : null;
  const writeEvent = flags.get('write-event') === true;
  const dataDir = typeof flags.get('data-dir') === 'string' ? resolve(flags.get('data-dir')) : MACRO_DATA_DIR;
  const publicDir = typeof flags.get('public-dir') === 'string' ? resolve(flags.get('public-dir')) : resolve(INSIGHTS_ROOT, 'public');
  const fixtureWindowPath = typeof flags.get('fixture') === 'string' ? flags.get('fixture') : null;
  const baseUrl = typeof flags.get('base-url') === 'string' ? flags.get('base-url') : 'https://app.plether.com/api/perps/v1';
  const outPath = typeof flags.get('out') === 'string' ? flags.get('out') : null;
  const nowIso = typeof flags.get('now') === 'string' ? flags.get('now') : null;
  const targetNetwork = flags.has('network') ? resolveTargetNetwork(flags) : null;

  const res = await renderMacroCardToPng({
    slug,
    horizon,
    variant,
    style: flags.get('style') ?? DEFAULT_CARD_STYLE,
    priceOnly,
    manifestSource,
    actualInt,
    sourceUrl,
    sourceLabel,
    writeEvent,
    dataDir,
    publicDir,
    fixtureWindowPath,
    baseUrl,
    outPath,
    targetNetwork,
    nowIso,
  });

  console.log(
    `Rendered ${variant}${res.payload.priceOnly ? ' (price-only)' : ''} 2400x1260 PNG from ${res.sourceKind} (${String(res.pngBytes.byteLength)} bytes) -> ${res.outPath}`,
  );
}
