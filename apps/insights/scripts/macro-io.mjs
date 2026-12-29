import { readdirSync, readFileSync, existsSync } from 'node:fs';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { parsePublicationIdParts } from '../src/macro/windowAdapter.js';

const __dirname = resolve(fileURLToPath(new URL('.', import.meta.url)));
export const INSIGHTS_ROOT = resolve(__dirname, '..');
export const MACRO_DATA_DIR = resolve(INSIGHTS_ROOT, 'data/macro');
export const MACRO_PUBLIC_DIR = resolve(INSIGHTS_ROOT, 'public/macro');

export function bumpPublicationId(currentId, nowIso, existingR2Id = null) {
  const datePart = nowIso.slice(0, 10);
  const currentRev = parsePublicationIdParts(currentId).rev;
  const r2Rev = existingR2Id ? parsePublicationIdParts(existingR2Id).rev : 0;
  const nextRev = Math.max(currentRev, r2Rev, 1) + 1;
  return `macro-${datePart}-r${String(nextRev)}`;
}

export function loadMacroInputs(dataDir = MACRO_DATA_DIR) {
  const catalysts = JSON.parse(readFileSync(join(dataDir, 'catalysts.json'), 'utf8'));
  const events = JSON.parse(readFileSync(join(dataDir, 'events.json'), 'utf8'));
  const windowsByKey = new Map();
  const windowsRoot = join(dataDir, 'windows');
  if (existsSync(windowsRoot)) {
    for (const slug of readdirSync(windowsRoot)) {
      const slugDir = join(windowsRoot, slug);
      let entries;
      try {
        entries = readdirSync(slugDir);
      } catch {
        continue;
      }
      for (const file of entries) {
        const decisionMatch = /^(\d+)\.json$/.exec(file);
        if (decisionMatch) {
          const win = JSON.parse(readFileSync(join(slugDir, file), 'utf8'));
          windowsByKey.set(`${slug}/${decisionMatch[1]}`, win);
          continue;
        }
        const presserMatch = /^presser-(\d+)\.json$/.exec(file);
        if (presserMatch) {
          const win = JSON.parse(readFileSync(join(slugDir, file), 'utf8'));
          windowsByKey.set(`${slug}/presser-${presserMatch[1]}`, win);
        }
      }
    }
  }
  const moves = join(dataDir, 'currency-moves.json');
  const currencyMoves = existsSync(moves) ? JSON.parse(readFileSync(moves, 'utf8')) : {};
  const archive = join(dataDir, 'summaries.json');
  const summaries = existsSync(archive) ? JSON.parse(readFileSync(archive, 'utf8')) : undefined;
  return { catalysts, events, windowsByKey, currencyMoves, summaries };
}

export function parseCliArgs(argv) {
  const flags = new Map();
  const positional = [];
  for (let i = 0; i < argv.length; i += 1) {
    const token = argv[i];
    if (token === '--') continue;
    if (token.startsWith('--')) {
      const eq = token.indexOf('=');
      if (eq !== -1) {
        flags.set(token.slice(2, eq), token.slice(eq + 1));
      } else {
        const key = token.slice(2);
        const next = argv[i + 1];
        if (next !== undefined && !next.startsWith('--')) {
          flags.set(key, next);
          i += 1;
        } else {
          flags.set(key, true);
        }
      }
    } else {
      positional.push(token);
    }
  }
  return { flags, positional };
}

export function resolveTargetNetwork(flags) {
  const explicit = flags.get('network');
  if (explicit === 'mainnet' || explicit === 'sepolia') return explicit;
  const envChain = Number(process.env.VITE_DEFAULT_CHAIN_ID);
  if (envChain === 421614) return 'sepolia';
  return 'mainnet';
}
