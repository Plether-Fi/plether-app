import { existsSync, readFileSync } from 'node:fs';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { buildMacroArtifacts } from '../src/macro/builder.ts';
import { isValidMacroManifest } from '../src/macro/windowAdapter.js';
import { INSIGHTS_ROOT, loadMacroInputs, MACRO_DATA_DIR, parseCliArgs, resolveTargetNetwork } from './macro-io.mjs';

export function runMacroCheck({
  dataDir = MACRO_DATA_DIR,
  publicDir = resolve(INSIGHTS_ROOT, 'public'),
  targetNetwork = 'mainnet',
  verifyBuilt = false,
  nowIso,
} = {}) {
  const { catalysts, events, windowsByKey, currencyMoves, summaries } = loadMacroInputs(dataDir);
  const built = buildMacroArtifacts(catalysts, events, windowsByKey, {
    currencyMoves,
    summaries,
    targetNetwork,
    nowIso,
  });

  if (!isValidMacroManifest(built.manifest)) {
    throw new Error('Generated Macro manifest failed runtime schema check.');
  }

  // Verify checked-in December reference fixtures reproduce expected offline returns
  const decNfp = built.eventSnapshots['nfp-2026-12-04'];
  if (decNfp?.archivedMetrics) {
    const r15 = decNfp.archivedMetrics.return15m.returnPct;
    const r60 = decNfp.archivedMetrics.return60m.returnPct;
    if (r15 === null || r60 === null || r15.toFixed(2) !== '-0.37' || r60.toFixed(2) !== '-0.17') {
      throw new Error(
        `Dec 4 NFP fixture drift detected: expected -0.37% / -0.17%, got ${String(r15)} / ${String(r60)}`,
      );
    }
    if (decNfp.archivedMetrics.aggregateQuality !== 'legacy_sampled') {
      throw new Error(`Dec 4 NFP fixture quality changed to ${decNfp.archivedMetrics.aggregateQuality}`);
    }
  }

  const decCpi = built.eventSnapshots['cpi-2026-12-10'];
  if (decCpi?.archivedMetrics) {
    const r15 = decCpi.archivedMetrics.return15m.returnPct;
    const r60 = decCpi.archivedMetrics.return60m.returnPct;
    if (r15 === null || r60 === null || r15.toFixed(2) !== '0.10' || r60.toFixed(2) !== '0.23') {
      throw new Error(
        `Dec 10 CPI fixture drift detected: expected +0.10% / +0.23%, got ${String(r15)} / ${String(r60)}`,
      );
    }
    if (decCpi.archivedMetrics.aggregateQuality !== 'observed') {
      throw new Error(`Dec 10 CPI fixture quality changed to ${decCpi.archivedMetrics.aggregateQuality}`);
    }
    if (decCpi.archivedMetrics.tradeCountInHour !== 1) {
      throw new Error(`Dec 10 CPI trade count changed to ${String(decCpi.archivedMetrics.tradeCountInHour)}`);
    }
  }

  // Check frozen published outputs for unexplained drift when requested or already present
  if (verifyBuilt) {
    const currentPath = join(publicDir, 'macro', 'current.json');
    if (!existsSync(currentPath)) {
      throw new Error(`Missing built manifest at ${currentPath}. Run npm run macro:build.`);
    }
    const existing = readFileSync(currentPath, 'utf8');
    if (existing !== built.files['macro/current.json']) {
      throw new Error(
        'Built public/macro/current.json differs from deterministic build output. Run npm run macro:build and review changes.',
      );
    }
    for (const [relPath, expectedContent] of Object.entries(built.files)) {
      const target = join(publicDir, relPath);
      if (!existsSync(target) || readFileSync(target, 'utf8') !== expectedContent) {
        throw new Error(`Built asset ${relPath} is missing or stale. Run npm run macro:build.`);
      }
    }
  }

  return built;
}

if (process.argv[1] && resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  const { flags } = parseCliArgs(process.argv.slice(2));
  const targetNetwork = resolveTargetNetwork(flags);
  const dataDir = typeof flags.get('data-dir') === 'string' ? resolve(flags.get('data-dir')) : MACRO_DATA_DIR;
  const publicDir = typeof flags.get('public-dir') === 'string' ? resolve(flags.get('public-dir')) : resolve(INSIGHTS_ROOT, 'public');
  const verifyBuilt = flags.get('verify-built') === true;

  const built = runMacroCheck({ dataDir, publicDir, targetNetwork, verifyBuilt });
  const warnings = built.issues.filter((i) => i.severity === 'warning');
  console.log(`Macro check passed (${built.manifest.publicationId}, network=${targetNetwork}, warnings=${String(warnings.length)})`);
  for (const issue of warnings.filter(w => w.code === 'summary_omitted')) {
    console.warn(`  ${issue.path} · summary omitted · ${issue.message}`);
  }
  for (const cat of built.manifest.catalysts) {
    const s = built.coverageReport.series[cat.key];
    if (!s) continue;
    console.log(
      `  ${cat.key.toUpperCase()} coverage: ${String(s.totalInventoried)} inventoried | price=${String(s.priceSupported)} | surprise=${String(s.surpriseSupported)} | excursion=${String(s.excursionSupported)}`,
    );
  }
}
