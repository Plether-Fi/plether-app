#!/usr/bin/env node
// Headless 2400x1260 retina PNG (or SVG) generator for Plether Insights social cards.
// Uses the same ogCardSvg.js renderer, bundled Uncut Sans / JetBrains Mono fonts,
// and @resvg/resvg-wasm pipeline as scripts/build-worker.mjs.
//
// Examples:
//   node scripts/render-social-card.mjs --preset timelock-queued --out /tmp/timelock.png
//   node scripts/render-social-card.mjs --preset partnership-pyth --out /tmp/pyth.png
//   node scripts/render-social-card.mjs --preset trading-summary --out /tmp/tape.svg
//   node scripts/render-social-card.mjs --json card.json --out card.png --width 2400
import { existsSync, readFileSync, writeFileSync } from 'node:fs';
import { dirname, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { inflateSync } from 'node:zlib';
import { buildOgCardSvg } from '../src/og/ogCardSvg.js';

const __dirname = dirname(fileURLToPath(import.meta.url));
const appRoot = resolve(__dirname, '..');

export const SOCIAL_CARD_PRESETS = {
  'timelock-queued': {
    kind: 'protocol_timelock',
    networkName: 'Arbitrum One',
    releaseVersion: 'v2.3.0',
    phase: 'queued',
    parameterName: 'Execution Fee',
    oldValue: '0.04%',
    newValue: '0.02%',
    contractName: 'CfdEngine',
    contractId: 'cfdEngine',
    delayLabel: '48h timelock',
    effectiveAt: '2026-12-22T14:00:00Z',
    rationale: 'Isolated 30-day execution fee test to lower round-trip cost at 333x intraday leverage.',
  },
  'timelock-executed': {
    kind: 'protocol_timelock',
    networkName: 'Arbitrum One',
    releaseVersion: 'v2.3.0',
    phase: 'executed',
    parameterName: 'Execution Fee',
    oldValue: '0.04%',
    newValue: '0.02%',
    contractName: 'CfdEngine',
    contractId: 'cfdEngine',
    delayLabel: '48h timelock',
    effectiveAt: '2026-12-22T14:00:00Z',
    blockNumber: '334120450',
    rationale: 'Executed on Arbitrum One after the 48-hour public timelock.',
  },
  'trading-summary': {
    kind: 'trading_summary',
    networkName: 'Arbitrum One',
    releaseVersion: 'v2.3.0',
    badgeLabel: 'WEEKLY TAPE',
    periodLabel: '7D NOTIONAL VOLUME',
    headlineMetricAssets: '2450000000000',
    deltaBps: 1840,
    peakOiAssets: '420000000000',
    longOiAssets: '231000000000',
    shortOiAssets: '189000000000',
    executedFills: 318,
    medianLatencySeconds: 2.4,
    activeTraders: 46,
    badDebtAssets: '0',
    dailyActivitySeries: [12, 24, 19, 38, 44, 51, 68],
    observedAt: '2026-12-19T21:00:00Z',
  },
  'partnership-pyth': {
    kind: 'partnership_lockup',
    networkName: 'Arbitrum One',
    releaseVersion: 'v2.3.0',
    badgeLabel: '#POWEREDBYPYTH',
    partnerName: 'Pyth Network',
    headline: 'Six Pyth FX Feeds Powering Up to 333x Onchain Dollar Perps',
    subline: 'Atomic EUR, JPY, GBP, CAD, SEK and CHF basket admission with live confidence telemetry.',
    metrics: [
      { label: 'FX Feeds', value: '6 Pyth Currencies', accent: '#93c5fd' },
      { label: 'Network', value: 'Arbitrum One' },
      { label: 'Settlement', value: 'USDG' },
      { label: 'Risk Engine', value: 'Zero ADL', accent: '#00ff99' },
    ],
  },
  'partnership-arbitrum': {
    kind: 'partnership_lockup',
    networkName: 'Arbitrum One',
    releaseVersion: 'v2.3.0',
    badgeLabel: 'ECOSYSTEM',
    partnerName: 'Arbitrum',
    headline: 'Onchain Macro Risk — Live on Arbitrum One',
    subline: 'Trade the US Dollar index against 6 major currencies with O(1) solvency gating and zero ADL.',
    metrics: [
      { label: 'Chain', value: 'Arbitrum One', accent: '#93c5fd' },
      { label: 'Intraday Cap', value: 'Up to 333x' },
      { label: 'Settlement', value: 'USDG' },
      { label: 'Audits', value: 'Cantina · SCAudit', accent: '#00ff99' },
    ],
  },
  'partnership-usdg': {
    kind: 'partnership_lockup',
    networkName: 'Arbitrum One',
    releaseVersion: 'v2.3.0',
    badgeLabel: 'SETTLEMENT',
    partnerName: 'USDG',
    headline: 'High-Velocity FX Perpetual Settlement in USDG',
    subline: 'Native USDG clearinghouse margin, built-in bridge and Junior/Senior liquidity vaults.',
    metrics: [
      { label: 'Asset', value: 'USDG', accent: '#93c5fd' },
      { label: 'Network', value: 'Arbitrum One' },
      { label: 'Solvency', value: 'O(1) Bounded', accent: '#00ff99' },
      { label: 'Market', value: 'PLXY-PERP (24/5)' },
    ],
  },
};

function decodeWoff1ToSfnt(woff) {
  if (woff.length < 44 || woff.readUInt32BE(0) !== 0x774f4646) {
    throw new Error('Expected a valid WOFF 1.0 font buffer');
  }
  const flavor = woff.readUInt32BE(4);
  const numTables = woff.readUInt16BE(12);
  const totalSfntSize = woff.readUInt32BE(16);
  const tables = [];
  for (let i = 0; i < numTables; i += 1) {
    const entryOffset = 44 + i * 20;
    const tag = woff.subarray(entryOffset, entryOffset + 4);
    const offset = woff.readUInt32BE(entryOffset + 4);
    const compLength = woff.readUInt32BE(entryOffset + 8);
    const origLength = woff.readUInt32BE(entryOffset + 12);
    const origChecksum = woff.readUInt32BE(entryOffset + 16);
    const rawSlice = woff.subarray(offset, offset + compLength);
    const data = compLength < origLength ? inflateSync(rawSlice) : Buffer.from(rawSlice);
    tables.push({ tag, data, origLength, origChecksum });
  }
  let searchRange = 16;
  let entrySelector = 0;
  while (searchRange * 2 <= numTables * 16) {
    searchRange *= 2;
    entrySelector += 1;
  }
  const rangeShift = numTables * 16 - searchRange;
  const out = Buffer.alloc(totalSfntSize);
  out.writeUInt32BE(flavor, 0);
  out.writeUInt16BE(numTables, 4);
  out.writeUInt16BE(searchRange, 6);
  out.writeUInt16BE(entrySelector, 8);
  out.writeUInt16BE(rangeShift, 10);
  let dataOffset = 12 + numTables * 16;
  for (let i = 0; i < tables.length; i += 1) {
    const t = tables[i];
    const dirOffset = 12 + i * 16;
    t.tag.copy(out, dirOffset);
    out.writeUInt32BE(t.origChecksum, dirOffset + 4);
    out.writeUInt32BE(dataOffset, dirOffset + 8);
    out.writeUInt32BE(t.origLength, dirOffset + 12);
    t.data.copy(out, dataOffset);
    dataOffset += (t.origLength + 3) & ~3;
  }
  return new Uint8Array(out.buffer, out.byteOffset, out.byteLength);
}

function loadFontBuffers() {
  const candidates = [
    {
      ttf: resolve(appRoot, 'dist/og/uncut-sans-500.ttf'),
      woff: resolve(appRoot, 'node_modules/@fontsource/uncut-sans/files/uncut-sans-latin-500-normal.woff'),
    },
    {
      ttf: resolve(appRoot, 'dist/og/uncut-sans-700.ttf'),
      woff: resolve(appRoot, 'node_modules/@fontsource/uncut-sans/files/uncut-sans-latin-700-normal.woff'),
    },
    {
      ttf: resolve(appRoot, 'dist/og/jetbrains-mono-700.ttf'),
      woff: resolve(appRoot, 'node_modules/@fontsource/jetbrains-mono/files/jetbrains-mono-latin-700-normal.woff'),
    },
  ];
  const buffers = [];
  for (const item of candidates) {
    if (existsSync(item.ttf)) {
      buffers.push(new Uint8Array(readFileSync(item.ttf)));
    } else if (existsSync(item.woff)) {
      buffers.push(decodeWoff1ToSfnt(readFileSync(item.woff)));
    }
  }
  return buffers;
}

function parseArgs(argv) {
  const opts = { preset: null, json: null, out: null, width: 2400 };
  for (let i = 0; i < argv.length; i += 1) {
    const arg = argv[i];
    if (arg === '--preset') opts.preset = argv[++i];
    else if (arg === '--json') opts.json = argv[++i];
    else if (arg === '--out') opts.out = argv[++i];
    else if (arg === '--width') opts.width = Number(argv[++i]) || 2400;
  }
  return opts;
}

async function main() {
  const opts = parseArgs(process.argv.slice(2));
  if (!opts.out || (!opts.preset && !opts.json)) {
    console.error('Usage: node scripts/render-social-card.mjs (--preset <name> | --json <path>) --out <out.png|out.svg> [--width 2400]');
    console.error('Available presets:', Object.keys(SOCIAL_CARD_PRESETS).join(', '));
    process.exit(1);
  }

  let data;
  if (opts.json) {
    data = JSON.parse(readFileSync(resolve(opts.json), 'utf8'));
  } else {
    data = SOCIAL_CARD_PRESETS[opts.preset];
    if (!data) {
      console.error(`Unknown preset "${opts.preset}". Available: ${Object.keys(SOCIAL_CARD_PRESETS).join(', ')}`);
      process.exit(1);
    }
  }

  const svg = buildOgCardSvg(data);
  const outPath = resolve(opts.out);
  if (outPath.toLowerCase().endsWith('.svg')) {
    writeFileSync(outPath, svg, 'utf8');
    console.log(`Rendered ${data.kind} SVG (${String(svg.length)} bytes) -> ${outPath}`);
    return;
  }

  let resvgModule;
  try {
    resvgModule = await import('@resvg/resvg-wasm');
  } catch {
    console.error('Missing @resvg/resvg-wasm. Run `npm install` in apps/insights for PNG output, or pass an `.svg` path to `--out`.');
    process.exit(1);
  }
  const { Resvg, initWasm } = resvgModule;
  const wasmBytes = readFileSync(resolve(appRoot, 'node_modules/@resvg/resvg-wasm/index_bg.wasm'));
  await initWasm(wasmBytes);

  const fontBuffers = loadFontBuffers();
  const resvg = new Resvg(svg, {
    fitTo: { mode: 'width', value: opts.width },
    font: {
      fontBuffers,
      loadSystemFonts: fontBuffers.length === 0,
      defaultFontFamily: 'Uncut Sans',
      sansSerifFamily: 'Uncut Sans',
      monospaceFamily: 'JetBrains Mono',
    },
  });
  const pngBytes = resvg.render().asPng();
  writeFileSync(outPath, pngBytes);
  console.log(`Rendered ${data.kind} (${String(opts.width)}px wide, ${String(pngBytes.byteLength)} bytes) -> ${outPath}`);
}

main().catch((err) => {
  console.error(err);
  process.exit(1);
});
