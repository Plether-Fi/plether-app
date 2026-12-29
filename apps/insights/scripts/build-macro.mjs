import { mkdirSync, readdirSync, rmSync, writeFileSync } from 'node:fs';
import { dirname, join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { buildMacroArtifacts } from '../src/macro/builder.ts';
import { INSIGHTS_ROOT, loadMacroInputs, MACRO_DATA_DIR, parseCliArgs, resolveTargetNetwork } from './macro-io.mjs';

export function runMacroBuild({
  dataDir = MACRO_DATA_DIR,
  publicDir = resolve(INSIGHTS_ROOT, 'public'),
  targetNetwork = 'mainnet',
  siteOrigin,
  nowIso,
} = {}) {
  const { catalysts, events, windowsByKey, currencyMoves, summaries } = loadMacroInputs(dataDir);
  const built = buildMacroArtifacts(catalysts, events, windowsByKey, {
    currencyMoves,
    summaries,
    targetNetwork,
    siteOrigin,
    nowIso,
  });

  const assetsDir = join(publicDir, 'macro', 'assets');
  mkdirSync(assetsDir, { recursive: true });
  for (const stale of readdirSync(assetsDir)) {
    if (stale.endsWith('.json')) {
      rmSync(join(assetsDir, stale));
    }
  }

  for (const [relPath, content] of Object.entries(built.files)) {
    const absPath = join(publicDir, relPath);
    mkdirSync(dirname(absPath), { recursive: true });
    writeFileSync(absPath, content, 'utf8');
  }

  writeFileSync(join(publicDir, 'sitemap.xml'), built.sitemapXml, 'utf8');
  return built;
}

if (process.argv[1] && resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  const { flags } = parseCliArgs(process.argv.slice(2));
  const targetNetwork = resolveTargetNetwork(flags);
  const dataDir = typeof flags.get('data-dir') === 'string' ? resolve(flags.get('data-dir')) : MACRO_DATA_DIR;
  const publicDir = typeof flags.get('public-dir') === 'string' ? resolve(flags.get('public-dir')) : resolve(INSIGHTS_ROOT, 'public');
  const built = runMacroBuild({ dataDir, publicDir, targetNetwork });
  console.log(
    `Built Macro publication ${built.manifest.publicationId} (${targetNetwork}): ${String(built.manifest.events.length)} events, ${String(Object.keys(built.files).length)} assets, sitemap.xml`,
  );
}
