import { mkdirSync, writeFileSync } from 'node:fs';
import { dirname, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { computeWindowBounds } from '../src/macro/windowAdapter.js';
import { loadMacroInputs, MACRO_DATA_DIR, parseCliArgs } from './macro-io.mjs';

export function buildMacroExportManifest({
  dataDir = MACRO_DATA_DIR,
  chainId = 42161,
  includeExisting = false,
  catalystFilter = null,
  nowIso = null,
} = {}) {
  const { catalysts, events } = loadMacroInputs(dataDir);
  const catalystByKey = new Map(catalysts.catalysts.map((c) => [c.key, c]));
  const cutoffMs = Date.parse(nowIso ?? events.asOf);
  const requests = [];

  for (const ev of events.events) {
    if (!ev.published || ev.sharedWindowSlug) continue;
    if (catalystFilter && ev.catalyst !== catalystFilter &&
        !events.events.some(other => other.published && other.catalyst === catalystFilter && other.sharedWindowSlug === ev.slug)) continue;
    if (ev.schedulingStatus !== 'released') continue;
    const cat = catalystByKey.get(ev.catalyst);
    const windowPostMinutes = cat?.windowPostMinutes === 90 ? 90 : 60;

    // Decision window (minute-aligned OR BoJ day_only session window)
    if (includeExisting || ev.activeWindowRevision === null) {
      if (ev.effectiveAt) {
        if (!Number.isFinite(cutoffMs) || Date.parse(ev.effectiveAt) <= cutoffMs) {
          const bounds = computeWindowBounds(ev.effectiveAt, windowPostMinutes);
          if (bounds) {
            requests.push({
              slug: ev.slug,
              revision: (ev.activeWindowRevision ?? 0) + 1,
              effectiveAt: ev.effectiveAt,
              windowStart: bounds.windowStart,
              windowEnd: bounds.windowEnd,
              windowPart: null,
            });
          }
        }
      } else if (ev.timingPrecision === 'day_only' && ev.sessionWindow) {
        const startMs = Date.parse(ev.sessionWindow.startAt);
        const endMs = Date.parse(ev.sessionWindow.endAt);
        if (
          Number.isFinite(startMs) &&
          Number.isFinite(endMs) &&
          endMs > startMs &&
          (!Number.isFinite(cutoffMs) || endMs <= cutoffMs)
        ) {
          requests.push({
            slug: ev.slug,
            revision: (ev.activeWindowRevision ?? 0) + 1,
            effectiveAt: null,
            windowStart: Math.floor(startMs / 1000),
            windowEnd: Math.floor(endMs / 1000),
            windowPart: 'decision',
          });
        }
      }
    }

    // Optional separate BoJ Press Conference Window (minute-aligned to scheduledAt)
    if (ev.pressConferenceWindow && (includeExisting || ev.activePressConferenceWindowRevision == null)) {
      const startMs = Date.parse(ev.pressConferenceWindow.startAt);
      const endMs = Date.parse(ev.pressConferenceWindow.endAt);
      if (
        Number.isFinite(startMs) &&
        Number.isFinite(endMs) &&
        endMs > startMs &&
        (!Number.isFinite(cutoffMs) || endMs <= cutoffMs)
      ) {
        requests.push({
          slug: ev.slug,
          revision: (ev.activePressConferenceWindowRevision ?? 0) + 1,
          effectiveAt: ev.pressConferenceWindow.scheduledAt,
          windowStart: Math.floor(startMs / 1000),
          windowEnd: Math.floor(endMs / 1000),
          windowPart: 'press_conference',
        });
      }
    }
  }

  requests.sort((a, b) => a.windowStart - b.windowStart);
  return { chainId, requests };
}

if (process.argv[1] && resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  const { flags } = parseCliArgs(process.argv.slice(2));
  const dataDir = typeof flags.get('data-dir') === 'string' ? resolve(flags.get('data-dir')) : MACRO_DATA_DIR;
  const outPath = typeof flags.get('out') === 'string' ? resolve(flags.get('out')) : null;
  const catalystFilter = typeof flags.get('catalyst') === 'string' ? flags.get('catalyst') : null;
  const includeExisting = flags.get('include-existing') === true;
  const chainId = typeof flags.get('chain-id') === 'string' ? Number(flags.get('chain-id')) : 42161;
  const nowIso = typeof flags.get('now') === 'string' ? flags.get('now') : null;

  const manifest = buildMacroExportManifest({
    dataDir,
    chainId,
    includeExisting,
    catalystFilter,
    nowIso,
  });
  const serialized = JSON.stringify(manifest, null, 2) + '\n';
  if (outPath) {
    mkdirSync(dirname(outPath), { recursive: true });
    writeFileSync(outPath, serialized, 'utf8');
    console.log(`Wrote Pyth export manifest to ${outPath} (${String(manifest.requests.length)} windows)`);
  } else {
    process.stdout.write(serialized);
  }
}
