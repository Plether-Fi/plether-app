import { mkdirSync, mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { buildMacroArtifacts } from '../src/macro/builder.ts';
import { runMacroBuild } from './build-macro.mjs';
import { INSIGHTS_ROOT, parseCliArgs } from './macro-io.mjs';
import {
  clearR2ManifestOverride,
  loadExistingR2State,
  loadR2RollbackSnapshot,
  preparePublishedActualManifest,
  promoteManifestToR2,
  R2PreconditionFailedError,
  verifyLivePublishedMacro,
} from './publish-macro-actual.mjs';
import { renderMacroCardToPng } from './render-macro-card.mjs';

function makeInMemoryR2(bucket = 'plether-macro-sepolia') {
  const store = new Map();
  let seq = 0;
  return {
    bucket,
    store,
    async getObject(key) {
      const entry = store.get(key);
      if (!entry) return { exists: false, etag: null, text: null };
      return { exists: true, etag: entry.etag, text: entry.text };
    },
    async putObject(key, body, opts = {}) {
      const current = store.get(key);
      if (opts.ifNoneMatch === '*' && current) {
        throw new R2PreconditionFailedError(`412 If-None-Match failed for ${key}`);
      }
      if (opts.ifMatch && (!current || current.etag !== opts.ifMatch)) {
        throw new R2PreconditionFailedError(`412 If-Match failed for ${key}`);
      }
      seq += 1;
      const etag = `"rehearsal-etag-${String(seq)}"`;
      store.set(key, { text: body, etag });
      return { etag };
    },
    async deleteObject(key, opts = {}) {
      const current = store.get(key);
      if (opts.ifMatch && (!current || current.etag !== opts.ifMatch)) {
        throw new R2PreconditionFailedError(`412 DELETE If-Match failed for ${key}`);
      }
      store.delete(key);
      return { deleted: true };
    },
  };
}

function makeRehearsalCandles(effectiveAt, maxOffset, shapeFn) {
  const tSec = Math.floor(Date.parse(effectiveAt) / 1000);
  const cap = 200_000_000n;
  const out = [];
  for (let off = -15; off <= maxOffset; off += 1) {
    const pct = shapeFn(off);
    const dClose = BigInt(Math.round(1e8 * (1 + pct / 100)));
    const raw = (cap - dClose).toString();
    out.push({
      timestamp: tSec + (off - 1) * 60,
      offsetMinutes: off,
      rawOpenPrice: raw,
      rawHighPrice: (cap - dClose + 25_000n).toString(),
      rawLowPrice: (cap - dClose - 25_000n).toString(),
      rawClosePrice: raw,
      sampleCount: 16,
      quality: 'observed',
      revision: 16,
      priceComplete: true,
      volumeComplete: true,
      tradeCount: off === 1 ? 2 : 0,
    });
  }
  return out;
}

function makeRawSessionCandles(startSec, minutes) {
  const cap = 200_000_000n;
  return Array.from({ length: minutes }, (_, i) => {
    const dClose = BigInt(Math.round(1.04e8 * (1 - 0.002 * (i / minutes))));
    const raw = (cap - dClose).toString();
    return {
      timestamp: startSec + i * 60,
      offsetMinutes: i,
      rawOpenPrice: raw,
      rawHighPrice: (cap - dClose + 18_000n).toString(),
      rawLowPrice: (cap - dClose - 18_000n).toString(),
      rawClosePrice: raw,
      sampleCount: 14,
      quality: 'observed',
      revision: 14,
      priceComplete: true,
      volumeComplete: true,
      tradeCount: 0,
    };
  });
}

function readPngDimensions(buf) {
  const view = new DataView(buf.buffer, buf.byteOffset, buf.byteLength);
  return {
    width: view.getUint32(16, false),
    height: view.getUint32(20, false),
  };
}

function buildRehearsalSeedFiles(dataDir) {
  const fomcAt = '2027-01-27T19:00:00Z';
  const fomcT = Math.floor(Date.parse(fomcAt) / 1000);
  const bojStart = Math.floor(Date.parse('2026-12-18T02:30:00Z') / 1000);
  const bojEnd = Math.floor(Date.parse('2026-12-18T04:30:00Z') / 1000);
  const bojPresserAt = '2026-12-18T06:30:00Z';
  const bojPresserT = Math.floor(Date.parse(bojPresserAt) / 1000);

  const catalysts = {
    schemaVersion: 1,
    reservedSlugs: ['nfp', 'cpi', 'ppi', 'fomc', 'ecb', 'boj', 'methodology'],
    catalysts: [
      {
        key: 'ppi',
        title: 'US Producer Price Index (PPI)',
        shortTitle: 'US PPI',
        currency: 'USD',
        category: 'data_release',
        importance: 'tier2',
        valueDisplayMode: 'signed_change',
        windowPostMinutes: 60,
        secondaryHorizon: '60m',
        defaultCohortMonths: 12,
        expectationMethod: 'economist_survey',
        supportsStatementPresserReversal: false,
        reporter: 'BLS',
        seriesDefinition: 'First reported SA monthly change in Final Demand PPI.',
        reportingUnit: 'tenths of a percentage point',
        unitShort: '%',
        decimalScale: 1,
        comparisonRuleVersion: 'macro-compare-v1',
        officialScheduleUrl: 'https://www.bls.gov/schedule/2027/02_sched.htm',
        archiveUrl: 'https://www.bls.gov/ppi/',
        surpriseLabels: { positive: 'Hotter', zero: 'In line', negative: 'Cooler' },
        consensusPolicy: 'Requires dated pre-release survey estimate.',
      },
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
        consensusPolicy: 'Requires dated CME FedWatch modal target rate.',
      },
      {
        key: 'ecb',
        title: 'ECB Deposit Rate & Press Conference',
        shortTitle: 'ECB Rate Decision',
        currency: 'EUR',
        category: 'central_bank',
        importance: 'tier1',
        valueDisplayMode: 'rate_pct_from_bps',
        windowPostMinutes: 90,
        secondaryHorizon: '90m',
        defaultCohortMonths: 24,
        expectationMethod: 'ois_modal',
        supportsStatementPresserReversal: true,
        reporter: 'ECB',
        seriesDefinition: 'ECB Governing Council deposit facility rate in bps.',
        reportingUnit: 'basis points',
        unitShort: '%',
        decimalScale: 2,
        comparisonRuleVersion: 'macro-compare-v1',
        officialScheduleUrl: 'https://www.ecb.europa.eu/press/calendars/mgcgc/html/index.en.html',
        archiveUrl: 'https://www.ecb.europa.eu/press/govcdec/mopo/html/index.en.html',
        surpriseLabels: { positive: 'Higher than expected', zero: 'As expected', negative: 'Lower than expected' },
        consensusPolicy: 'Requires dated pre-release OIS modal rate.',
      },
      {
        key: 'boj',
        title: 'Bank of Japan Policy Decision',
        shortTitle: 'BoJ Rate Decision',
        currency: 'JPY',
        category: 'central_bank',
        importance: 'tier1',
        valueDisplayMode: 'rate_pct_from_bps',
        windowPostMinutes: 60,
        secondaryHorizon: '60m',
        defaultCohortMonths: 24,
        expectationMethod: 'ois_modal',
        supportsStatementPresserReversal: false,
        reporter: 'BoJ',
        seriesDefinition: 'BoJ overnight policy target rate in bps.',
        reportingUnit: 'basis points',
        unitShort: '%',
        decimalScale: 2,
        comparisonRuleVersion: 'macro-compare-v1',
        officialScheduleUrl: 'https://www.boj.or.jp/en/mopo/mpmsche_minu/index.htm',
        archiveUrl: 'https://www.boj.or.jp/en/mopo/mpmdeci/index.htm',
        surpriseLabels: { positive: 'Higher than expected', zero: 'As expected', negative: 'Lower than expected' },
        consensusPolicy: 'Requires dated 02:00 UTC OIS modal rate.',
      },
    ],
  };

  const events = {
    schemaVersion: 1,
    publicationId: 'macro-rehearsal-sepolia-r1',
    manifestRevision: 1,
    asOf: '2027-01-20T12:00:00Z',
    network: 'sepolia',
    features: { enabled: true, liveEnabled: true, exportsEnabled: true },
    expectedBasket: {
      seriesId: 'dxy-v1',
      configurationHash: 'sha256:7a8c27411ae4bbc7f82a392ac7788d8d356ff4d05c43a50b4332d1446769ad4c',
      displayPriceCap: '200000000',
    },
    events: [
      {
        slug: 'fomc-2027-01-27',
        catalyst: 'fomc',
        referencePeriod: '2027-01',
        originalScheduledAt: fomcAt,
        effectiveAt: fomcAt,
        timingPrecision: 'confirmed_minute',
        markers: [
          { offsetMinutes: 30, atIso: '2027-01-27T19:30:00Z', kind: 'press_conference', label: 'Presser (+30m)' },
        ],
        schedulingStatus: 'scheduled',
        scheduleNotice: 'Sepolia Phase 2 rehearsal fixture (90m window + statement-vs-presser reversal).',
        scheduleHistory: [],
        scheduleSource: { label: 'Federal Reserve', url: 'https://www.federalreserve.gov/monetarypolicy/fomccalendars.htm' },
        checkedAt: '2027-01-20T12:00:00Z',
        contentRevision: 1,
        supersededRevision: null,
        published: true,
        network: 'sepolia',
        liveEnabled: true,
        overlappingReleases: [],
        values: {
          previousAsKnown: {
            scaledInt: 450,
            sourceLabel: 'Federal Reserve',
            sourceUrl: 'https://www.federalreserve.gov/monetarypolicy/fomccalendars.htm',
            publishedAt: '2026-12-16T19:00:00Z',
            capturedAt: '2027-01-20T12:00:00Z',
          },
          consensus: {
            scaledInt: 425,
            sourceLabel: 'CME FedWatch (Rehearsal)',
            sourceUrl: 'https://www.cmegroup.com/markets/interest-rates/cme-fedwatch-tool.html',
            publishedAt: '2027-01-27T17:00:00Z',
            capturedAt: '2027-01-27T17:00:00Z',
            pollDefinition: 'CME FedWatch modal target rate',
            vintageAt: '2027-01-27T17:00:00Z',
            lockedAt: fomcAt,
            expectationMethod: 'cme_fedwatch',
          },
          firstActual: null,
          revisions: [],
          corrections: [],
          secondaryContext: [],
        },
        activeWindowRevision: 1,
        frozenComparisonSet: null,
      },
      {
        slug: 'ecb-2027-02-04',
        catalyst: 'ecb',
        referencePeriod: '2027-02',
        originalScheduledAt: '2027-02-04T13:15:00Z',
        effectiveAt: '2027-02-04T13:15:00Z',
        timingPrecision: 'confirmed_minute',
        markers: [
          { offsetMinutes: 30, atIso: '2027-02-04T13:45:00Z', kind: 'press_conference', label: 'Presser (+30m)' },
        ],
        schedulingStatus: 'scheduled',
        scheduleNotice: 'Sepolia Phase 2 rehearsal fixture (overlaps US PPI at 13:30 UTC).',
        scheduleHistory: [],
        scheduleSource: { label: 'ECB', url: 'https://www.ecb.europa.eu/press/calendars/mgcgc/html/index.en.html' },
        checkedAt: '2027-01-20T12:00:00Z',
        contentRevision: 1,
        supersededRevision: null,
        published: true,
        network: 'sepolia',
        liveEnabled: true,
        overlappingReleases: [],
        values: {
          previousAsKnown: {
            scaledInt: 250,
            sourceLabel: 'ECB',
            sourceUrl: 'https://www.ecb.europa.eu/press/govcdec/mopo/html/index.en.html',
            publishedAt: '2026-12-17T13:15:00Z',
            capturedAt: '2027-01-20T12:00:00Z',
          },
          consensus: {
            scaledInt: 225,
            sourceLabel: 'OIS Modal (Rehearsal)',
            sourceUrl: 'https://www.ecb.europa.eu/press/govcdec/mopo/html/index.en.html',
            publishedAt: '2027-02-04T11:15:00Z',
            capturedAt: '2027-02-04T11:15:00Z',
            pollDefinition: 'EUR OIS modal deposit rate',
            vintageAt: '2027-02-04T11:15:00Z',
            lockedAt: '2027-02-04T13:15:00Z',
            expectationMethod: 'ois_modal',
          },
          firstActual: null,
          revisions: [],
          corrections: [],
          secondaryContext: [],
        },
        activeWindowRevision: null,
        frozenComparisonSet: null,
      },
      {
        slug: 'ppi-2027-02-04',
        catalyst: 'ppi',
        referencePeriod: '2027-01',
        originalScheduledAt: '2027-02-04T13:30:00Z',
        effectiveAt: '2027-02-04T13:30:00Z',
        timingPrecision: 'confirmed_minute',
        schedulingStatus: 'scheduled',
        scheduleNotice: 'Sepolia Phase 2 rehearsal fixture (overlaps ECB decision window).',
        scheduleHistory: [],
        scheduleSource: { label: 'BLS', url: 'https://www.bls.gov/schedule/2027/02_sched.htm' },
        checkedAt: '2027-01-20T12:00:00Z',
        contentRevision: 1,
        supersededRevision: null,
        published: true,
        network: 'sepolia',
        liveEnabled: true,
        overlappingReleases: [],
        values: {
          previousAsKnown: {
            scaledInt: 2,
            sourceLabel: 'BLS',
            sourceUrl: 'https://www.bls.gov/ppi/',
            publishedAt: '2027-01-14T13:30:00Z',
            capturedAt: '2027-01-20T12:00:00Z',
          },
          consensus: {
            scaledInt: 3,
            sourceLabel: 'Survey (Rehearsal)',
            sourceUrl: 'https://www.bls.gov/ppi/',
            publishedAt: '2027-02-03T18:00:00Z',
            capturedAt: '2027-02-03T18:00:00Z',
            pollDefinition: 'Median economist PPI forecast',
            vintageAt: '2027-02-03T18:00:00Z',
            lockedAt: '2027-02-04T13:30:00Z',
            expectationMethod: 'economist_survey',
          },
          firstActual: null,
          revisions: [],
          corrections: [],
          secondaryContext: [],
        },
        activeWindowRevision: null,
        frozenComparisonSet: null,
      },
      {
        slug: 'boj-2026-12-18',
        catalyst: 'boj',
        referencePeriod: '2026-12',
        originalScheduledAt: '2026-12-18T03:00:00Z',
        effectiveAt: null,
        timingPrecision: 'day_only',
        sessionWindow: {
          startAt: '2026-12-18T02:30:00Z',
          endAt: '2026-12-18T04:30:00Z',
          label: 'Tokyo session (02:30–04:30 UTC)',
        },
        pressConferenceWindow: {
          scheduledAt: bojPresserAt,
          startAt: '2026-12-18T06:14:00Z',
          endAt: '2026-12-18T07:30:00Z',
          label: 'BoJ Press Conference (06:30 UTC)',
        },
        activePressConferenceWindowRevision: 1,
        schedulingStatus: 'released',
        scheduleNotice: 'Sepolia Phase 2 rehearsal fixture (dual-window BoJ decision + presser).',
        scheduleHistory: [],
        scheduleSource: { label: 'BoJ', url: 'https://www.boj.or.jp/en/mopo/mpmsche_minu/index.htm' },
        checkedAt: '2026-12-23T11:00:00Z',
        contentRevision: 1,
        supersededRevision: null,
        published: true,
        network: 'sepolia',
        liveEnabled: false,
        overlappingReleases: [],
        values: {
          previousAsKnown: {
            scaledInt: 50,
            sourceLabel: 'BoJ',
            sourceUrl: 'https://www.boj.or.jp/en/mopo/mpmdeci/index.htm',
            publishedAt: '2026-10-30T03:15:00Z',
            capturedAt: '2026-12-17T12:00:00Z',
          },
          consensus: null,
          firstActual: {
            scaledInt: 75,
            sourceLabel: 'BoJ',
            sourceUrl: 'https://www.boj.or.jp/en/mopo/mpmdeci/index.htm',
            publishedAt: '2026-12-18T03:12:00Z',
            capturedAt: '2026-12-18T03:15:00Z',
            verifiedAt: '2026-12-18T03:15:00Z',
          },
          revisions: [],
          corrections: [],
          secondaryContext: [],
        },
        activeWindowRevision: 1,
        frozenComparisonSet: null,
      },
    ],
  };

  mkdirSync(join(dataDir, 'windows', 'fomc-2027-01-27'), { recursive: true });
  mkdirSync(join(dataDir, 'windows', 'boj-2026-12-18'), { recursive: true });

  writeFileSync(join(dataDir, 'catalysts.json'), JSON.stringify(catalysts, null, 2) + '\n');
  writeFileSync(join(dataDir, 'events.json'), JSON.stringify(events, null, 2) + '\n');

  // FOMC 90m window exhibiting Statement (+0.30%) -> Presser (-0.52%) Full Reversal (-0.22%)
  writeFileSync(
    join(dataDir, 'windows', 'fomc-2027-01-27', '1.json'),
    JSON.stringify({
      slug: 'fomc-2027-01-27',
      revision: 1,
      effectiveAt: fomcAt,
      windowStart: fomcT - 960,
      windowEnd: fomcT + 5400,
      intervalSeconds: 60,
      chainId: 421614,
      seriesId: 'dxy-v1',
      configurationHash: events.expectedBasket.configurationHash,
      displayPriceCap: '200000000',
      sourceType: 'published_candles',
      datasetGeneration: 10,
      coverageStart: fomcT - 86400,
      coverageEnd: fomcT + 86400,
      finalizedThrough: fomcT + 5400,
      collectedAt: '2027-01-27T20:32:00Z',
      inputCursors: [],
      inputDigest: `sha256:${'1'.repeat(64)}`,
      calculationVersion: 'macro-calc-v1',
      candles: makeRehearsalCandles(fomcAt, 90, (off) => {
        if (off <= 0) return 0;
        if (off <= 15) return (0.3 * off) / 15;
        if (off <= 30) return 0.3 - (0.02 * (off - 15)) / 15;
        return 0.28 - (0.5 * (off - 30)) / 60;
      }),
      missingOffsets: [],
    }),
  );

  // BoJ Decision (120m raw_plxy session) + separate Press Conference (76m minute-aligned)
  writeFileSync(
    join(dataDir, 'windows', 'boj-2026-12-18', '1.json'),
    JSON.stringify({
      slug: 'boj-2026-12-18',
      revision: 1,
      windowPart: 'decision',
      effectiveAt: null,
      windowStart: bojStart,
      windowEnd: bojEnd,
      intervalSeconds: 60,
      chainId: 421614,
      seriesId: 'dxy-v1',
      configurationHash: events.expectedBasket.configurationHash,
      displayPriceCap: '200000000',
      sourceType: 'published_candles',
      datasetGeneration: 10,
      coverageStart: bojStart - 3600,
      coverageEnd: bojEnd + 3600,
      finalizedThrough: bojEnd,
      collectedAt: '2026-12-18T04:35:00Z',
      inputCursors: [],
      inputDigest: `sha256:${'2'.repeat(64)}`,
      calculationVersion: 'macro-calc-v1',
      candles: makeRawSessionCandles(bojStart, 120),
      missingOffsets: [],
    }),
  );
  writeFileSync(
    join(dataDir, 'windows', 'boj-2026-12-18', 'presser-1.json'),
    JSON.stringify({
      slug: 'boj-2026-12-18',
      revision: 1,
      windowPart: 'press_conference',
      effectiveAt: bojPresserAt,
      windowStart: bojPresserT - 960,
      windowEnd: bojPresserT + 3600,
      intervalSeconds: 60,
      chainId: 421614,
      seriesId: 'dxy-v1',
      configurationHash: events.expectedBasket.configurationHash,
      displayPriceCap: '200000000',
      sourceType: 'published_candles',
      datasetGeneration: 10,
      coverageStart: bojPresserT - 3600,
      coverageEnd: bojPresserT + 7200,
      finalizedThrough: bojPresserT + 3600,
      collectedAt: '2026-12-18T07:35:00Z',
      inputCursors: [],
      inputDigest: `sha256:${'3'.repeat(64)}`,
      calculationVersion: 'macro-calc-v1',
      candles: makeRehearsalCandles(bojPresserAt, 60, (off) =>
        off <= 0 ? 0 : (-0.22 * Math.min(off, 15)) / 15,
      ),
      missingOffsets: [],
    }),
  );

  return { catalysts, events };
}

/**
 * Executes the complete P2.5 Phase 2 rehearsal sequence offline against an isolated
 * workspace + in-memory R2 store + simulated edge verification fetch:
 *   1. FOMC 90m actual publish + Statement-vs-Presser Reversal + 2400x1260 90m PNG export
 *   2. Atomic --batch promotion of overlapping ECB + US PPI + auto-detected overlap check
 *   3. BoJ dual-window separation + session-to-verified-minute transition
 *   4. R2-native --rollback-id restore + --disable-live + R2 cleanup
 */
export async function runMacroPhase2Rehearsal({
  outDir = null,
  keepTemp = false,
} = {}) {
  const workDir = mkdtempSync(join(tmpdir(), 'plether-macro-p25-'));
  const dataDir = join(workDir, 'data');
  const publicDir = join(workDir, 'public');
  const cardOutDir = outDir ? resolve(outDir) : join(workDir, 'cards');
  mkdirSync(dataDir, { recursive: true });
  mkdirSync(publicDir, { recursive: true });
  mkdirSync(cardOutDir, { recursive: true });

  const checks = [];
  const r2 = makeInMemoryR2('plether-macro-sepolia');
  const makeEdgeFetch = () => async (url) => {
    const pathname = new URL(url).pathname;
    const key =
      pathname === '/macro/current.json'
        ? 'macro/sepolia/current.json'
        : pathname.startsWith('/macro/assets/')
          ? `macro/sepolia/assets/${pathname.slice('/macro/assets/'.length)}`
          : null;
    const obj = key ? r2.store.get(key) : null;
    if (!obj) return new Response('not found', { status: 404 });
    return new Response(obj.text, {
      status: 200,
      headers: {
        'Content-Type': 'application/json',
        'X-Plether-Macro-Source': 'r2',
      },
    });
  };

  try {
    const seed = buildRehearsalSeedFiles(dataDir);
    const baselineBuild = runMacroBuild({ dataDir, publicDir, targetNetwork: 'sepolia' });

    // Drill 1: FOMC 90m publish + live verify + 90m PNG card export
    const fomcPrep = preparePublishedActualManifest({
      slug: 'fomc-2027-01-27',
      actualInt: 425,
      sourceUrl: 'https://www.federalreserve.gov/monetarypolicy/fomccalendars.htm',
      sourceLabel: 'Federal Reserve FOMC Statement',
      dataDir,
      targetNetwork: 'sepolia',
      nowIso: '2027-01-27T19:00:25Z',
    });
    const fomcPromo = await promoteManifestToR2({
      manifest: fomcPrep.manifest,
      files: fomcPrep.built.files,
      targetNetwork: 'sepolia',
      r2Client: r2,
      actor: 'rehearsal-operator',
      mode: 'cli',
      action: fomcPrep.action,
      changedEvents: fomcPrep.changedEvents,
      recordedAtIso: '2027-01-27T19:00:25Z',
    });
    const fomcVerify = await verifyLivePublishedMacro({
      origin: 'https://insights.sepolia.plether.com',
      expectedManifest: fomcPrep.manifest,
      changedSlugs: ['fomc-2027-01-27'],
      previousPublicationId: fomcPromo.previousPublicationId,
      r2Bucket: r2.bucket,
      retryDelayMs: 0,
      fetchImpl: makeEdgeFetch(),
    });
    const fomcCard = await renderMacroCardToPng({
      slug: 'fomc-2027-01-27',
      horizon: '90m',
      variant: 'recap',
      manifestSource: 'https://insights.sepolia.plether.com/macro/current.json',
      outPath: join(cardOutDir, 'rehearsal-fomc-90m.png'),
      nowIso: '2027-01-27T20:32:00Z',
      targetNetwork: 'sepolia',
      fetchImpl: makeEdgeFetch(),
    });
    const dims = readPngDimensions(fomcCard.pngBytes);
    if (
      dims.width !== 2400 ||
      dims.height !== 1260 ||
      fomcCard.payload.reversalOutcomeLabel !== 'Full reversal' ||
      fomcCard.payload.story?.type !== 'move' ||
      !fomcCard.svg.includes('PLXY · 90 min') ||
      !fomcCard.svg.includes(fomcCard.payload.returnText) ||
      fomcCard.svg.includes('INDICATIVE GROSS') ||
      fomcCard.svg.includes('100% @')
    ) {
      throw new Error('Drill 1 failed: FOMC 90m card verification mismatch.');
    }
    checks.push({
      id: 'fomc_90m_reversal_and_card',
      ok: true,
      detail: `Promoted ${fomcPrep.manifest.publicationId}, live-verified ${String(fomcVerify.checkedUrls.length)} URLs, rendered 2400x1260 90m PNG (Full reversal).`,
    });

    // Drill 2: Atomic --batch publish for overlapping ECB + US PPI cluster (merging live FOMC state!)
    const liveBeforeBatch = await loadExistingR2State({
      r2Client: r2,
      targetNetwork: 'sepolia',
      localEvents: seed.events.events,
    });
    const batchPrep = preparePublishedActualManifest({
      batchUpdates: [
        {
          slug: 'ecb-2027-02-04',
          actualInt: 225,
          sourceUrl: 'https://www.ecb.europa.eu/press/govcdec/mopo/html/index.en.html',
          sourceLabel: 'ECB Governing Council',
        },
        {
          slug: 'ppi-2027-02-04',
          actualInt: 4,
          sourceUrl: 'https://www.bls.gov/ppi/',
          sourceLabel: 'BLS Final Demand PPI',
        },
      ],
      dataDir,
      targetNetwork: 'sepolia',
      existingR2Manifest: liveBeforeBatch.existingR2Manifest,
      existingR2SnapshotsBySlug: liveBeforeBatch.existingR2SnapshotsBySlug,
      nowIso: '2027-02-04T13:30:20Z',
    });
    const ecbEv = batchPrep.manifest.events.find((e) => e.slug === 'ecb-2027-02-04');
    const ppiEv = batchPrep.manifest.events.find((e) => e.slug === 'ppi-2027-02-04');
    const fomcPreserved = batchPrep.manifest.events.find((e) => e.slug === 'fomc-2027-01-27');
    if (
      !ecbEv?.overlappingReleases?.some((label) => label.includes('US PPI')) ||
      !ppiEv?.overlappingReleases?.some((label) => label.includes('ECB Rate Decision')) ||
      !fomcPreserved?.hasFirstActual
    ) {
      throw new Error('Drill 2 failed: overlap detection or live FOMC merge check failed.');
    }
    const batchPromo = await promoteManifestToR2({
      manifest: batchPrep.manifest,
      files: batchPrep.built.files,
      targetNetwork: 'sepolia',
      r2Client: r2,
      actor: 'rehearsal-operator',
      mode: 'cli',
      action: batchPrep.action,
      changedEvents: batchPrep.changedEvents,
      recordedAtIso: '2027-02-04T13:30:20Z',
    });
    await verifyLivePublishedMacro({
      origin: 'https://insights.sepolia.plether.com',
      expectedManifest: batchPrep.manifest,
      changedSlugs: ['ecb-2027-02-04', 'ppi-2027-02-04'],
      previousPublicationId: batchPromo.previousPublicationId,
      r2Bucket: r2.bucket,
      retryDelayMs: 0,
      fetchImpl: makeEdgeFetch(),
    });
    checks.push({
      id: 'overlapping_batch_publish',
      ok: true,
      detail: `Atomic batch promoted ${batchPrep.manifest.publicationId}, saved snapshot ${batchPromo.rollbackSnapshotKey}, preserved FOMC actual, flagged ECB<->PPI overlap.`,
    });

    // Drill 3: BoJ dual-window separation + session-to-verified-minute transition
    const bojBefore = baselineBuild.eventSnapshots['boj-2026-12-18'];
    if (
      bojBefore.archivedMetrics?.mode !== 'raw_plxy' ||
      bojBefore.archivedPressConferenceMetrics?.mode !== 'relative' ||
      !bojBefore.archivedPressConferenceMetrics?.return15m.complete
    ) {
      throw new Error('Drill 3 failed: BoJ initial dual-window modes did not match expectations.');
    }
    // Promote BoJ decision from day_only -> verified minute timestamp 03:12 UTC with 76m window
    const bojVerifiedAt = '2026-12-18T03:12:00Z';
    const bojVerifiedT = Math.floor(Date.parse(bojVerifiedAt) / 1000);
    const promotedCatalog = structuredClone(seed.events);
    const bojRecord = promotedCatalog.events.find((e) => e.slug === 'boj-2026-12-18');
    bojRecord.effectiveAt = bojVerifiedAt;
    bojRecord.timingPrecision = 'confirmed_minute';
    bojRecord.contentRevision = 2;
    bojRecord.supersededRevision = 1;
    bojRecord.activeWindowRevision = 2;

    const promotedWindows = new Map([
      [
        'boj-2026-12-18/2',
        {
          slug: 'boj-2026-12-18',
          revision: 2,
          windowPart: 'decision',
          effectiveAt: bojVerifiedAt,
          windowStart: bojVerifiedT - 960,
          windowEnd: bojVerifiedT + 3600,
          intervalSeconds: 60,
          chainId: 421614,
          seriesId: 'dxy-v1',
          configurationHash: seed.events.expectedBasket.configurationHash,
          displayPriceCap: '200000000',
          sourceType: 'published_candles',
          datasetGeneration: 10,
          coverageStart: bojVerifiedT - 3600,
          coverageEnd: bojVerifiedT + 7200,
          finalizedThrough: bojVerifiedT + 3600,
          collectedAt: '2026-12-18T05:00:00Z',
          inputCursors: [],
          inputDigest: `sha256:${'4'.repeat(64)}`,
          calculationVersion: 'macro-calc-v1',
          candles: makeRehearsalCandles(bojVerifiedAt, 60, (off) =>
            off <= 0 ? 0 : (-0.28 * Math.min(off, 15)) / 15,
          ),
          missingOffsets: [],
        },
      ],
      [
        'boj-2026-12-18/presser-1',
        bojBefore.archivedPressConferenceWindow,
      ],
      [
        'fomc-2027-01-27/1',
        baselineBuild.eventSnapshots['fomc-2027-01-27'].archivedWindow,
      ],
    ]);
    const promotedBuilt = buildMacroArtifacts(seed.catalysts, promotedCatalog, promotedWindows, {
      targetNetwork: 'sepolia',
      nowIso: '2026-12-23T12:00:00Z',
    });
    const bojAfter = promotedBuilt.eventSnapshots['boj-2026-12-18'];
    if (
      bojAfter.archivedMetrics?.mode !== 'relative' ||
      !bojAfter.archivedMetrics.return15m.complete ||
      bojAfter.archivedPressConferenceMetrics?.mode !== 'relative'
    ) {
      throw new Error('Drill 3 failed: BoJ verified-minute promotion did not yield relative decision metrics.');
    }
    checks.push({
      id: 'boj_dual_window_and_promotion',
      ok: true,
      detail: 'Verified BoJ day_only (raw_plxy) + 06:30 UTC presser separation and clean promotion to confirmed_minute (03:12 UTC).',
    });

    // Drill 4: R2-native --rollback-id restore, --disable-live emergency switch, and R2 cleanup
    const snap = await loadR2RollbackSnapshot({
      r2Client: r2,
      targetNetwork: 'sepolia',
      publicationId: fomcPrep.manifest.publicationId,
    });
    const rollbackPrep = preparePublishedActualManifest({
      rollbackManifest: snap.manifest,
      existingR2Manifest: batchPrep.manifest,
      dataDir,
      targetNetwork: 'sepolia',
      nowIso: '2027-02-04T13:33:00Z',
    });
    await promoteManifestToR2({
      manifest: rollbackPrep.manifest,
      targetNetwork: 'sepolia',
      r2Client: r2,
      allowRollback: true,
      action: 'rollback',
      actor: 'rehearsal-operator',
      mode: 'cli',
      recordedAtIso: '2027-02-04T13:33:00Z',
    });
    const afterRollback = JSON.parse(r2.store.get('macro/sepolia/current.json').text);
    const ecbRolledBack = afterRollback.events.find((e) => e.slug === 'ecb-2027-02-04');
    const fomcStillConfirmed = afterRollback.events.find((e) => e.slug === 'fomc-2027-01-27');
    if (ecbRolledBack?.hasFirstActual !== false || fomcStillConfirmed?.hasFirstActual !== true) {
      throw new Error('Drill 4 failed: rollback did not restore pre-batch state accurately.');
    }

    const liveAfterRollback = await loadExistingR2State({
      r2Client: r2,
      targetNetwork: 'sepolia',
      localEvents: seed.events.events,
    });
    const disableLivePrep = preparePublishedActualManifest({
      disableLive: true,
      dataDir,
      targetNetwork: 'sepolia',
      existingR2Manifest: liveAfterRollback.existingR2Manifest,
      existingR2SnapshotsBySlug: liveAfterRollback.existingR2SnapshotsBySlug,
      nowIso: '2027-02-04T13:35:00Z',
    });
    await promoteManifestToR2({
      manifest: disableLivePrep.manifest,
      files: disableLivePrep.built.files,
      targetNetwork: 'sepolia',
      r2Client: r2,
      actor: 'rehearsal-operator',
      mode: 'cli',
      action: disableLivePrep.action,
      recordedAtIso: '2027-02-04T13:35:00Z',
    });
    const disabledManifest = JSON.parse(r2.store.get('macro/sepolia/current.json').text);
    if (disabledManifest.features.liveEnabled !== false || !disabledManifest.features.enabled) {
      throw new Error('Drill 4 failed: disable-live switch did not keep static Macro enabled.');
    }

    const cleared = await clearR2ManifestOverride({
      targetNetwork: 'sepolia',
      r2Client: r2,
    });
    if (!cleared.cleared) {
      throw new Error('Drill 4 failed: clearR2ManifestOverride did not clear active pointer.');
    }
    checks.push({
      id: 'rollback_and_disable_live',
      ok: true,
      detail: `Restored ${fomcPrep.manifest.publicationId}, verified --disable-live static fallback, and cleared R2 override.`,
    });

    return {
      ok: true,
      checks,
      cardPath: fomcCard.outPath,
      auditKeys: [...r2.store.keys()].filter((k) => k.startsWith('macro/sepolia/audit/')),
      snapshotKeys: [...r2.store.keys()].filter((k) => k.startsWith('macro/sepolia/snapshots/')),
    };
  } finally {
    if (!keepTemp) {
      rmSync(workDir, { recursive: true, force: true });
    }
  }
}

if (process.argv[1] && resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  const { flags } = parseCliArgs(process.argv.slice(2));
  const outDir =
    typeof flags.get('out-dir') === 'string'
      ? resolve(flags.get('out-dir'))
      : resolve(INSIGHTS_ROOT, 'dist', 'rehearsal');
  const result = await runMacroPhase2Rehearsal({ outDir });
  console.log('Plether Macro Phase 2 (P2.5) Rehearsal PASSED:');
  for (const check of result.checks) {
    console.log(`  [PASS] ${check.id}: ${check.detail}`);
  }
  console.log(`  Sample 90m FOMC PNG: ${result.cardPath}`);
  console.log(
    `  R2 artifacts written: ${String(result.auditKeys.length)} audit logs, ${String(result.snapshotKeys.length)} rollback snapshots`,
  );
}
