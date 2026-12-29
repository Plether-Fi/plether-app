import { createHash, createHmac } from 'node:crypto';
import { mkdirSync, readFileSync, writeFileSync } from 'node:fs';
import { dirname, join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { isDeepStrictEqual } from 'node:util';
import { buildMacroArtifacts } from '../src/macro/builder.ts';
import {
  compareMacroManifestPrecedence,
  isValidMacroManifest,
  parsePublicationIdParts,
} from '../src/macro/windowAdapter.js';
import { loadMacroInputs, MACRO_DATA_DIR, parseCliArgs, resolveTargetNetwork } from './macro-io.mjs';

export class R2PreconditionFailedError extends Error {
  constructor(message) {
    super(message);
    this.name = 'R2PreconditionFailedError';
  }
}

export class StaleLocalCatalogError extends Error {
  constructor(message) {
    super(message);
    this.name = 'StaleLocalCatalogError';
  }
}

export class LiveVerificationError extends Error {
  constructor(message, { rollbackCommand = null, failures = [] } = {}) {
    super(message);
    this.name = 'LiveVerificationError';
    this.rollbackCommand = rollbackCommand;
    this.failures = failures;
  }
}

const PUBLICATION_ID_SAFE_RE = /^[a-z0-9][a-z0-9._-]{2,80}$/i;

function sanitizeTimestampForKey(iso) {
  return String(iso).replace(/[:.]/g, '-');
}

export function buildRollbackCommand({ targetNetwork, r2Bucket = null, publicationId }) {
  const bucketFlag = r2Bucket ? ` --r2-bucket ${r2Bucket}` : '';
  return `npm run macro:publish-actual -- --network ${targetNetwork}${bucketFlag} --rollback-id ${publicationId}`;
}

export function resolveDefaultVerifyOrigin(targetNetwork) {
  return targetNetwork === 'sepolia'
    ? 'https://insights.sepolia.plether.com'
    : 'https://insights.plether.com';
}

export function parseBatchUpdatesInput(rawInput) {
  const list = Array.isArray(rawInput)
    ? rawInput
    : rawInput && typeof rawInput === 'object' && Array.isArray(rawInput.updates)
      ? rawInput.updates
      : null;
  if (!list || list.length === 0) {
    throw new Error('Batch updates must be a non-empty JSON array (or { updates: [...] }).');
  }
  const seenSlugs = new Set();
  const normalized = [];
  for (let i = 0; i < list.length; i += 1) {
    const item = list[i];
    if (!item || typeof item !== 'object') {
      throw new Error(`Batch entry [${String(i)}] must be an object.`);
    }
    const slug = typeof item.slug === 'string' ? item.slug.trim() : '';
    if (!slug) {
      throw new Error(`Batch entry [${String(i)}] is missing a valid "slug".`);
    }
    if (seenSlugs.has(slug)) {
      throw new Error(`Duplicate slug "${slug}" in batch updates.`);
    }
    seenSlugs.add(slug);
    const rawActual = item.actualInt !== undefined ? item.actualInt : item.actual;
    const actualInt =
      typeof rawActual === 'number'
        ? rawActual
        : typeof rawActual === 'string' && /^-?\d+$/.test(rawActual.trim())
          ? Number(rawActual.trim())
          : NaN;
    if (!Number.isSafeInteger(actualInt)) {
      throw new Error(`Batch entry [${String(i)}] ("${slug}") requires an integer "actualInt" (or "actual").`);
    }
    const sourceUrl = typeof item.sourceUrl === 'string' ? item.sourceUrl.trim() : '';
    if (!sourceUrl) {
      throw new Error(`Batch entry [${String(i)}] ("${slug}") requires "sourceUrl".`);
    }
    normalized.push({
      slug,
      actualInt,
      sourceUrl,
      sourceLabel: typeof item.sourceLabel === 'string' && item.sourceLabel.trim() ? item.sourceLabel.trim() : null,
      publishedAtIso: typeof item.publishedAt === 'string' && item.publishedAt.trim() ? item.publishedAt.trim() : null,
      correctionReason:
        typeof item.correctionReason === 'string' && item.correctionReason.trim()
          ? item.correctionReason.trim()
          : null,
    });
  }
  return normalized;
}

export async function loadR2RollbackSnapshot({ r2Client, targetNetwork, publicationId }) {
  if (!r2Client) {
    throw new Error('--rollback-id requires an R2 client (--r2-bucket + R2 credentials).');
  }
  if (!publicationId || !PUBLICATION_ID_SAFE_RE.test(publicationId)) {
    throw new Error(`Invalid rollback publicationId "${String(publicationId)}".`);
  }
  const snapshotKey = `macro/${targetNetwork}/snapshots/${publicationId}.json`;
  const obj = await r2Client.getObject(snapshotKey);
  if (!obj.exists || !obj.text) {
    throw new Error(`R2 rollback snapshot not found at ${snapshotKey}.`);
  }
  let parsed;
  try {
    parsed = JSON.parse(obj.text);
  } catch {
    throw new Error(`R2 rollback snapshot at ${snapshotKey} contains invalid JSON.`);
  }
  if (!isValidMacroManifest(parsed)) {
    throw new Error(`R2 rollback snapshot at ${snapshotKey} failed manifest schema validation.`);
  }
  if (parsed.network !== targetNetwork) {
    throw new Error(
      `R2 rollback snapshot at ${snapshotKey} belongs to network "${parsed.network}", expected "${targetNetwork}".`,
    );
  }
  return { snapshotKey, manifest: parsed };
}

function sha256Hex(data) {
  return createHash('sha256').update(data).digest('hex');
}

function hmacSha256(key, data) {
  return createHmac('sha256', key).update(data).digest();
}

function encodeR2Path(bucket, key) {
  const encodedKey = key
    .split('/')
    .map((segment) => encodeURIComponent(segment))
    .join('/');
  return `/${encodeURIComponent(bucket)}/${encodedKey}`;
}

/**
 * Minimal zero-dependency AWS SigV4 client for Cloudflare R2 S3-compatible API.
 * Uses strongly consistent GET + ETag reads and conditional If-Match / If-None-Match PUTs.
 */
export function createR2S3Client({
  accountId,
  accessKeyId,
  secretAccessKey,
  bucket,
  endpoint = null,
  fetchImpl = globalThis.fetch,
}) {
  if (!bucket) throw new Error('R2 bucket name is required.');
  if (!accessKeyId || !secretAccessKey) {
    throw new Error('R2_ACCESS_KEY_ID and R2_SECRET_ACCESS_KEY are required for conditional R2 writes.');
  }
  const baseEndpoint =
    endpoint ??
    (accountId ? `https://${accountId}.r2.cloudflarestorage.com` : null);
  if (!baseEndpoint) {
    throw new Error('CLOUDFLARE_ACCOUNT_ID (or --r2-endpoint) is required for conditional R2 writes.');
  }
  const endpointUrl = new URL(baseEndpoint);

  async function signedRequest(method, key, body = '', extraHeaders = {}) {
    const canonicalUri = encodeR2Path(bucket, key);
    const url = new URL(canonicalUri, endpointUrl);
    const now = new Date();
    const amzDate = now.toISOString().replace(/[:-]|\.\d{3}/g, '');
    const dateStamp = amzDate.slice(0, 8);
    const payloadHash = sha256Hex(body);

    const headerEntries = {
      host: endpointUrl.host,
      'x-amz-content-sha256': payloadHash,
      'x-amz-date': amzDate,
      ...extraHeaders,
    };
    const sortedNames = Object.keys(headerEntries)
      .map((k) => k.toLowerCase())
      .sort();
    const lowerMap = Object.fromEntries(
      Object.entries(headerEntries).map(([k, v]) => [k.toLowerCase(), String(v).trim()]),
    );
    const canonicalHeaders = sortedNames.map((k) => `${k}:${lowerMap[k]}\n`).join('');
    const signedHeaders = sortedNames.join(';');

    const canonicalRequest = [
      method,
      canonicalUri,
      '',
      canonicalHeaders,
      signedHeaders,
      payloadHash,
    ].join('\n');

    const credentialScope = `${dateStamp}/auto/s3/aws4_request`;
    const stringToSign = [
      'AWS4-HMAC-SHA256',
      amzDate,
      credentialScope,
      sha256Hex(canonicalRequest),
    ].join('\n');

    const kDate = hmacSha256(`AWS4${secretAccessKey}`, dateStamp);
    const kRegion = hmacSha256(kDate, 'auto');
    const kService = hmacSha256(kRegion, 's3');
    const kSigning = hmacSha256(kService, 'aws4_request');
    const signature = createHmac('sha256', kSigning).update(stringToSign).digest('hex');

    const headers = new Headers(lowerMap);
    headers.delete('host');
    headers.set(
      'Authorization',
      `AWS4-HMAC-SHA256 Credential=${accessKeyId}/${credentialScope}, SignedHeaders=${signedHeaders}, Signature=${signature}`,
    );

    return fetchImpl(url, {
      method,
      headers,
      body: method === 'GET' || method === 'HEAD' || method === 'DELETE' ? undefined : body,
    });
  }

  return {
    bucket,
    async getObject(key) {
      const res = await signedRequest('GET', key);
      if (res.status === 404) {
        return { exists: false, etag: null, text: null };
      }
      if (!res.ok) {
        throw new Error(`R2 GET ${key} failed with HTTP ${String(res.status)}`);
      }
      return {
        exists: true,
        etag: res.headers.get('etag'),
        text: await res.text(),
      };
    },
    async putObject(key, body, { contentType = 'application/json; charset=utf-8', ifMatch = null, ifNoneMatch = null } = {}) {
      const extra = { 'content-type': contentType };
      if (ifMatch) extra['if-match'] = ifMatch;
      if (ifNoneMatch) extra['if-none-match'] = ifNoneMatch;
      const res = await signedRequest('PUT', key, body, extra);
      if (res.status === 412) {
        throw new R2PreconditionFailedError(
          `R2 conditional write rejected (HTTP 412 Precondition Failed) for ${key}. Another publication updated this object concurrently.`,
        );
      }
      if (!res.ok) {
        throw new Error(`R2 PUT ${key} failed with HTTP ${String(res.status)}`);
      }
      return { etag: res.headers.get('etag') };
    },
    async deleteObject(key, { ifMatch = null } = {}) {
      const extra = ifMatch ? { 'if-match': ifMatch } : {};
      const res = await signedRequest('DELETE', key, '', extra);
      if (res.status === 412) {
        throw new R2PreconditionFailedError(
          `R2 conditional delete rejected (HTTP 412 Precondition Failed) for ${key}.`,
        );
      }
      if (!res.ok && res.status !== 404) {
        throw new Error(`R2 DELETE ${key} failed with HTTP ${String(res.status)}`);
      }
      return { deleted: true };
    },
  };
}

function bumpPublicationId(currentId, nowIso, existingR2Id = null) {
  const datePart = nowIso.slice(0, 10);
  const currentRev = parsePublicationIdParts(currentId).rev;
  const r2Rev = existingR2Id ? parsePublicationIdParts(existingR2Id).rev : 0;
  const nextRev = Math.max(currentRev, r2Rev, 1) + 1;
  return `macro-${datePart}-r${String(nextRev)}`;
}

/**
 * Loads the live R2 manifest and any full event snapshots for events whose live R2 state
 * is ahead of local events.json so sequential hot-publishes (e.g. NFP then CPI) never erase
 * previously published live actuals.
 */
export async function loadExistingR2State({ r2Client, targetNetwork, localEvents = [] }) {
  if (!r2Client) {
    return { existingR2Manifest: null, existingR2SnapshotsBySlug: new Map(), etag: null };
  }
  const r2Key = `macro/${targetNetwork}/current.json`;
  const existingObj = await r2Client.getObject(r2Key);
  if (!existingObj.exists || !existingObj.text) {
    return { existingR2Manifest: null, existingR2SnapshotsBySlug: new Map(), etag: null };
  }
  let parsed;
  try {
    parsed = JSON.parse(existingObj.text);
  } catch {
    return { existingR2Manifest: null, existingR2SnapshotsBySlug: new Map(), etag: existingObj.etag };
  }
  if (!isValidMacroManifest(parsed)) {
    return { existingR2Manifest: null, existingR2SnapshotsBySlug: new Map(), etag: existingObj.etag };
  }

  const localBySlug = new Map(localEvents.map((ev) => [ev.slug, ev]));
  const existingR2SnapshotsBySlug = new Map();

  for (const r2Ev of parsed.events) {
    const localEv = localBySlug.get(r2Ev.slug);
    const r2Ahead =
      !localEv ||
      r2Ev.contentRevision > localEv.contentRevision ||
      (r2Ev.hasFirstActual && localEv.values.firstActual === null) ||
      (r2Ev.schedulingStatus === 'released' && localEv.schedulingStatus !== 'released');
    if (!r2Ahead) continue;

    if (typeof r2Ev.assetPath === 'string' && r2Ev.assetPath.startsWith('/macro/assets/')) {
      const filename = r2Ev.assetPath.slice('/macro/assets/'.length);
      const assetObj = await r2Client.getObject(`macro/${targetNetwork}/assets/${filename}`);
      if (assetObj.exists && assetObj.text) {
        try {
          const snap = JSON.parse(assetObj.text);
          if (snap?.event && snap.event.slug === r2Ev.slug) {
            existingR2SnapshotsBySlug.set(r2Ev.slug, snap);
          }
        } catch {
          // Leave absent so preparePublishedActualManifest fails closed
        }
      }
    }
  }

  return { existingR2Manifest: parsed, existingR2SnapshotsBySlug, etag: existingObj.etag };
}

function mergeLiveR2EventsIntoCatalog(updatedCatalog, existingR2Manifest, existingR2SnapshotsBySlug, skipSlugs) {
  if (!existingR2Manifest || !isValidMacroManifest(existingR2Manifest)) return [];
  const snapshotsMap =
    existingR2SnapshotsBySlug instanceof Map
      ? existingR2SnapshotsBySlug
      : new Map(Object.entries(existingR2SnapshotsBySlug ?? {}));

  const mergedSlugs = [];
  for (const r2Ev of existingR2Manifest.events) {
    if (skipSlugs.has(r2Ev.slug)) continue;
    const localIdx = updatedCatalog.events.findIndex((e) => e.slug === r2Ev.slug);
    if (localIdx === -1) {
      throw new StaleLocalCatalogError(
        `Local events.json is missing event "${r2Ev.slug}" present in live R2 manifest (${existingR2Manifest.publicationId}). Sync local events.json before publishing.`,
      );
    }
    const localEv = updatedCatalog.events[localIdx];
    const r2Ahead =
      r2Ev.contentRevision > localEv.contentRevision ||
      (r2Ev.hasFirstActual && localEv.values.firstActual === null) ||
      (r2Ev.schedulingStatus === 'released' && localEv.schedulingStatus !== 'released');
    if (!r2Ahead) continue;

    const liveSnap = snapshotsMap.get(r2Ev.slug);
    if (
      liveSnap?.event &&
      liveSnap.event.slug === r2Ev.slug &&
      liveSnap.event.contentRevision >= r2Ev.contentRevision &&
      (!r2Ev.hasFirstActual || liveSnap.event.values?.firstActual !== null)
    ) {
      updatedCatalog.events[localIdx] = structuredClone(liveSnap.event);
      mergedSlugs.push(r2Ev.slug);
    } else {
      throw new StaleLocalCatalogError(
        `Refusing to publish from stale local events.json: live R2 (${existingR2Manifest.publicationId}) has newer state for "${r2Ev.slug}" (R2 rev ${String(r2Ev.contentRevision)}, hasFirstActual=${String(r2Ev.hasFirstActual)}) than local catalog (rev ${String(localEv.contentRevision)}, hasFirstActual=${String(localEv.values.firstActual !== null)}). Merge live R2 snapshots or sync local events.json first.`,
      );
    }
  }
  return mergedSlugs;
}

export function preparePublishedActualManifest({
  slug = null,
  report = undefined,
  expectedRevision = undefined,
  actualInt = undefined,
  sourceUrl = null,
  sourceLabel = null,
  publishedAtIso = null,
  batchUpdates = null,
  nowIso = new Date().toISOString().replace(/\.\d{3}Z$/, 'Z'),
  correctionReason = null,
  disableLive = false,
  rollbackManifestPath = null,
  rollbackManifest = null,
  existingR2Manifest = null,
  existingR2SnapshotsBySlug = null,
  dataDir = MACRO_DATA_DIR,
  targetNetwork = 'mainnet',
}) {
  if (report !== undefined && (!slug || !report || !Number.isSafeInteger(expectedRevision) || expectedRevision < 1 ||
      actualInt !== undefined || correctionReason || sourceUrl || sourceLabel || publishedAtIso || disableLive ||
      batchUpdates || rollbackManifestPath || rollbackManifest)) {
    throw new Error('Use --report with --slug and --expected-revision only, separately from headline or rollback operations.');
  }
  if (report === undefined && expectedRevision !== undefined) throw new Error('--expected-revision requires --report.');
  if (rollbackManifestPath && rollbackManifest) {
    throw new Error('Cannot specify both rollbackManifestPath and rollbackManifest.');
  }
  if ((rollbackManifestPath || rollbackManifest) && (slug || batchUpdates)) {
    throw new Error('Cannot combine rollback with single or batch event updates.');
  }
  if (batchUpdates && (slug || actualInt !== undefined)) {
    throw new Error('Cannot combine --batch with --slug or --actual.');
  }

  if (rollbackManifestPath || rollbackManifest) {
    const raw = rollbackManifest ?? JSON.parse(readFileSync(resolve(rollbackManifestPath), 'utf8'));
    if (!isValidMacroManifest(raw)) {
      throw new Error('Rollback manifest failed schema validation.');
    }
    const baseRev = Math.max(
      raw.manifestRevision ?? 1,
      existingR2Manifest?.manifestRevision ?? 0,
    );
    const bumped = {
      ...raw,
      publicationId: bumpPublicationId(raw.publicationId, nowIso, existingR2Manifest?.publicationId),
      manifestRevision: baseRev + 1,
      asOf: nowIso,
      features: disableLive ? { ...raw.features, liveEnabled: false } : raw.features,
    };
    return {
      manifest: bumped,
      eventsCatalog: null,
      built: null,
      mergedSlugs: [],
      changedEvents: [],
      action: 'rollback',
    };
  }

  const normalizedUpdates = batchUpdates
    ? parseBatchUpdatesInput(batchUpdates)
    : slug && actualInt !== undefined && actualInt !== null
      ? [
          {
            slug,
            actualInt,
            sourceUrl,
            sourceLabel,
            publishedAtIso,
            correctionReason,
          },
        ]
      : [];

  if (!batchUpdates && slug && (actualInt === undefined || actualInt === null)) {
    // Allow dry-run / metadata sync for a verified slug without changing actual
  }

  const targetSlugs = new Set(normalizedUpdates.map((u) => u.slug));
  const { catalysts, events, windowsByKey, currencyMoves } = loadMacroInputs(dataDir);
  const updatedCatalog = structuredClone(events);
  const mergedSlugs = mergeLiveR2EventsIntoCatalog(
    updatedCatalog,
    existingR2Manifest,
    existingR2SnapshotsBySlug,
    targetSlugs,
  );

  // Preserve live R2 revisions for target slugs themselves so corrections advance cleanly
  if (existingR2Manifest && targetSlugs.size > 0) {
    const snapshotsMap =
      existingR2SnapshotsBySlug instanceof Map
        ? existingR2SnapshotsBySlug
        : new Map(Object.entries(existingR2SnapshotsBySlug ?? {}));
    for (const targetSlug of targetSlugs) {
      const r2Target = existingR2Manifest.events.find((e) => e.slug === targetSlug);
      const localIdx = updatedCatalog.events.findIndex((e) => e.slug === targetSlug);
      if (!r2Target || localIdx === -1) continue;
      const localEv = updatedCatalog.events[localIdx];
      const r2Ahead =
        r2Target.contentRevision > localEv.contentRevision ||
        (r2Target.hasFirstActual && localEv.values.firstActual === null);
      if (!r2Ahead) continue;
      const liveSnap = snapshotsMap.get(targetSlug);
      if (liveSnap?.event && liveSnap.event.contentRevision >= r2Target.contentRevision) {
        updatedCatalog.events[localIdx] = structuredClone(liveSnap.event);
      } else {
        throw new StaleLocalCatalogError(
          `Live R2 already has a newer revision for "${targetSlug}" (R2 rev ${String(r2Target.contentRevision)} vs local rev ${String(localEv.contentRevision)}). Sync live state before modifying "${targetSlug}".`,
        );
      }
    }
  }

  const baseRevision = Math.max(
    events.manifestRevision ?? 1,
    existingR2Manifest?.manifestRevision ?? 0,
  );
  updatedCatalog.asOf = nowIso;
  updatedCatalog.manifestRevision = baseRevision + 1;
  updatedCatalog.publicationId = bumpPublicationId(
    events.publicationId,
    nowIso,
    existingR2Manifest?.publicationId,
  );
  updatedCatalog.network = targetNetwork;
  if (disableLive) {
    updatedCatalog.features.liveEnabled = false;
  }

  const changedEvents = [];
  if (report !== undefined) {
    const target = updatedCatalog.events.find(e => e.slug === slug);
    if (!target?.values.firstActual || target.schedulingStatus !== 'released') {
      throw new Error('A breakdown requires a published first actual for ' + slug);
    }
    if (isDeepStrictEqual(report, target.values.report)) {
      return { action: 'unchanged', eventsCatalog: null, changedEvents, mergedSlugs, built: null, manifest: existingR2Manifest };
    }
    if (target.contentRevision !== expectedRevision || Date.parse(nowIso) < Date.parse(target.checkedAt) ||
        Date.parse(nowIso) < Date.parse(events.asOf) ||
        (existingR2Manifest && Date.parse(nowIso) < Date.parse(existingR2Manifest.asOf)) ||
        (target.values.report && Date.parse(report.verifiedAt) <= Date.parse(target.values.report.verifiedAt))) {
      throw new StaleLocalCatalogError('Stale breakdown for ' + slug + '. Check the current content revision and verification time.');
    }
    target.supersededRevision = target.contentRevision;
    target.contentRevision += 1;
    target.checkedAt = nowIso;
    target.values.report = report;
    changedEvents.push({ slug, previousRevision: expectedRevision, nextRevision: target.contentRevision,
      sourceUrl: report.sourceUrl, verifiedAt: report.verifiedAt });
  }
  for (const upd of normalizedUpdates) {
    const target = updatedCatalog.events.find((e) => e.slug === upd.slug);
    if (!target) {
      throw new Error(`Event "${upd.slug}" not found in events.json.`);
    }
    if (!Number.isSafeInteger(upd.actualInt)) {
      throw new Error(`--actual must be an integer in the series scale; got "${String(upd.actualInt)}".`);
    }
    if (!upd.sourceUrl || typeof upd.sourceUrl !== 'string') {
      throw new Error(`--source-url is required when publishing an actual for "${upd.slug}".`);
    }
    const prevRev = target.contentRevision;
    const nextRev = prevRev + 1;
    const previousActualScaledInt = target.values.firstActual?.scaledInt ?? null;
    const hadActual = previousActualScaledInt !== null;
    if (hadActual && !upd.correctionReason) {
      throw new Error(
        `Event "${upd.slug}" already has a verified firstActual; pass --correction-reason to publish a correction revision.`,
      );
    }
    // A later correction must not rewrite comparisons frozen before it.
    for (const event of updatedCatalog.events) {
      const ref = event.frozenComparisonSet?.peers.find(peer => peer.slug === target.slug);
      if (!ref || target.priorPrints?.some(p => p.contentRevision === ref.contentRevision)) continue;
      const { firstActual, previousAsKnown, consensus } = target.values;
      (target.priorPrints ??= []).push({ contentRevision: ref.contentRevision, referencePeriod: target.referencePeriod, effectiveAt: target.effectiveAt,
        policyAction: target.policyAction, overlappingReleases: target.overlappingReleases, values: { firstActual, previousAsKnown, consensus } });
    }
    if (previousActualScaledInt !== upd.actualInt) delete target.values.report;
    target.supersededRevision = prevRev;
    target.contentRevision = nextRev;
    target.schedulingStatus = 'released';
    target.checkedAt = nowIso;
    if (hadActual && upd.correctionReason) {
      target.values.corrections.push({
        revision: nextRev,
        previousRevision: prevRev,
        correctedAt: nowIso,
        reason: upd.correctionReason,
        summary: `Corrected firstActual from ${String(previousActualScaledInt)} to ${String(upd.actualInt)}.`,
      });
    }
    target.values.firstActual = {
      scaledInt: upd.actualInt,
      sourceLabel: upd.sourceLabel || `${target.catalyst.toUpperCase()} Official Release`,
      sourceUrl: upd.sourceUrl,
      publishedAt: upd.publishedAtIso || target.effectiveAt || nowIso,
      capturedAt: nowIso,
      verifiedAt: nowIso,
    };
    changedEvents.push({
      slug: upd.slug,
      previousRevision: prevRev,
      nextRevision: nextRev,
      previousActualScaledInt,
      nextActualScaledInt: upd.actualInt,
      correctionReason: upd.correctionReason ?? null,
    });
  }

  if (slug && normalizedUpdates.length === 0) {
    const target = updatedCatalog.events.find((e) => e.slug === slug);
    if (!target) {
      throw new Error(`Event "${slug}" not found in events.json.`);
    }
  }

  const built = buildMacroArtifacts(catalysts, updatedCatalog, windowsByKey, {
    currencyMoves,
    targetNetwork,
    nowIso,
  });

  if (!isValidMacroManifest(built.manifest)) {
    throw new Error('Prepared manifest failed runtime validation.');
  }

  const action = report !== undefined ? 'publish_report' : batchUpdates
    ? 'batch_publish'
    : normalizedUpdates.length > 0
      ? 'publish_actual'
      : disableLive
        ? 'disable_live'
        : 'sync_manifest';

  return {
    manifest: built.manifest,
    eventsCatalog: updatedCatalog,
    built,
    mergedSlugs,
    changedEvents,
    action,
  };
}

/**
 * Strongly consistent Cloudflare R2 promotion with:
 * 1. Pre-write revision & event-level non-regression verification
 * 2. Automated pre-write rollback snapshot (`macro/<env>/snapshots/<prevPubId>.json`)
 * 3. Content-hashed immutable asset uploads before swapping pointer
 * 4. Conditional ETag (`If-Match` / `If-None-Match`) pointer swap on `current.json`
 * 5. Immutable per-publish audit log entry (`macro/<env>/audit/<ts>-<pubId>.json`)
 */
export async function promoteManifestToR2({
  manifest,
  files = {},
  targetNetwork,
  r2Client = null,
  outPath = null,
  dryRun = false,
  allowRollback = false,
  actor = null,
  mode = null,
  action = null,
  changedEvents = [],
  mergedSlugs = [],
  recordedAtIso = null,
  expectedEtag = undefined,
}) {
  if (!isValidMacroManifest(manifest)) {
    throw new Error('Refusing to promote invalid Macro manifest to R2.');
  }
  if (manifest.network !== targetNetwork) {
    throw new Error(
      `Manifest network "${manifest.network}" does not match target network "${targetNetwork}".`,
    );
  }

  const serialized = JSON.stringify(manifest, null, 2) + '\n';
  const r2Key = `macro/${targetNetwork}/current.json`;

  if (outPath) {
    const abs = resolve(outPath);
    mkdirSync(dirname(abs), { recursive: true });
    writeFileSync(abs, serialized, 'utf8');
  }

  if (dryRun || !r2Client) {
    return {
      promoted: false,
      target: r2Client ? `r2:${r2Client.bucket}/${r2Key}` : outPath ?? 'dry-run',
      r2Key,
      etag: null,
      previousEtag: null,
      previousPublicationId: null,
      rollbackSnapshotKey: null,
      auditKey: null,
      auditRecord: null,
      uploadedAssets: [],
      serialized,
    };
  }

  // 1. Read existing R2 manifest + ETag strongly consistently
  const existing = await r2Client.getObject(r2Key);
  if (expectedEtag !== undefined && (existing.etag ?? null) !== expectedEtag) {
    throw new StaleLocalCatalogError('The live manifest changed while preparing the breakdown. Refresh before publishing.');
  }
  let existingManifest = null;
  if (existing.exists && existing.text) {
    try {
      existingManifest = JSON.parse(existing.text);
    } catch {
      existingManifest = null;
    }
    if (isValidMacroManifest(existingManifest)) {
      if (existingManifest.network !== targetNetwork) {
        throw new Error(
          `Existing R2 manifest at ${r2Key} belongs to network "${existingManifest.network}", expected "${targetNetwork}".`,
        );
      }
      if (compareMacroManifestPrecedence(manifest, existingManifest) <= 0) {
        throw new Error(
          `Refusing non-advancing R2 publish: candidate (${manifest.publicationId}, rev ${String(manifest.manifestRevision ?? 1)}, asOf ${manifest.asOf}) is not strictly newer than live R2 (${existingManifest.publicationId}, rev ${String(existingManifest.manifestRevision ?? 1)}, asOf ${existingManifest.asOf}).`,
        );
      }
      if (!allowRollback) {
        const nextBySlug = new Map(manifest.events.map((ev) => [ev.slug, ev]));
        for (const prevEv of existingManifest.events) {
          const nextEv = nextBySlug.get(prevEv.slug);
          if (!nextEv) {
            throw new StaleLocalCatalogError(
              `Refusing R2 publish: candidate manifest drops event "${prevEv.slug}" present in live R2 (${existingManifest.publicationId}).`,
            );
          }
          if (prevEv.hasFirstActual && !nextEv.hasFirstActual) {
            throw new StaleLocalCatalogError(
              `Refusing R2 publish: candidate manifest would erase confirmed firstActual for "${prevEv.slug}" present in live R2 (${existingManifest.publicationId}).`,
            );
          }
          if (nextEv.contentRevision < prevEv.contentRevision) {
            throw new StaleLocalCatalogError(
              `Refusing R2 publish: candidate manifest regresses contentRevision for "${prevEv.slug}" from ${String(prevEv.contentRevision)} to ${String(nextEv.contentRevision)}.`,
            );
          }
        }
      }
    } else {
      existingManifest = null;
    }
  }

  // 2. Archive pre-write rollback snapshot of the live R2 manifest before mutating current.json
  let rollbackSnapshotKey = null;
  if (existing.exists && existing.text && existingManifest) {
    rollbackSnapshotKey = `macro/${targetNetwork}/snapshots/${existingManifest.publicationId}.json`;
    try {
      await r2Client.putObject(rollbackSnapshotKey, existing.text, {
        contentType: 'application/json; charset=utf-8',
        ifNoneMatch: '*',
      });
    } catch (err) {
      // Immutable snapshot already archived under this publicationId -> safe idempotent skip
      if (!(err instanceof R2PreconditionFailedError)) {
        throw err;
      }
    }
  }

  // 3. Upload content-hashed snapshot assets BEFORE swapping current.json (atomic read visibility)
  const uploadedAssets = [];
  for (const [relPath, content] of Object.entries(files)) {
    if (!relPath.startsWith('macro/assets/') || !relPath.endsWith('.json')) continue;
    const filename = relPath.slice('macro/assets/'.length);
    const assetR2Key = `macro/${targetNetwork}/assets/${filename}`;
    try {
      await r2Client.putObject(assetR2Key, content, {
        contentType: 'application/json; charset=utf-8',
        ifNoneMatch: '*',
      });
      uploadedAssets.push(assetR2Key);
    } catch (err) {
      // Content-addressed immutable asset already exists in R2 -> safe idempotent skip
      if (!(err instanceof R2PreconditionFailedError)) {
        throw err;
      }
    }
  }

  // 4. Conditional write on current.json using If-Match (existing ETag) or If-None-Match: *
  const putCondition = existing.exists
    ? existing.etag
      ? { ifMatch: existing.etag }
      : {}
    : { ifNoneMatch: '*' };

  if (existing.exists && !existing.etag) {
    throw new Error(`Existing R2 object ${r2Key} did not return an ETag; aborting conditional write.`);
  }

  const putResult = await r2Client.putObject(r2Key, serialized, {
    contentType: 'application/json; charset=utf-8',
    ...putCondition,
  });

  // 5. Write immutable per-publish audit log record
  const recordedAt = recordedAtIso ?? manifest.asOf ?? new Date().toISOString().replace(/\.\d{3}Z$/, 'Z');
  const resolvedMode = mode ?? (process.env.GITHUB_ACTIONS === 'true' ? 'github_actions' : 'cli');
  const resolvedActor = actor ?? process.env.GITHUB_ACTOR ?? process.env.USER ?? 'unknown';
  const resolvedAction = action ?? (allowRollback ? 'rollback' : 'publish_actual');
  const auditKey = `macro/${targetNetwork}/audit/${sanitizeTimestampForKey(recordedAt)}-${manifest.publicationId}.json`;
  const auditRecord = {
    schemaVersion: 1,
    recordedAt,
    network: targetNetwork,
    actor: resolvedActor,
    mode: resolvedMode,
    action: resolvedAction,
    previousPublicationId: existingManifest?.publicationId ?? null,
    nextPublicationId: manifest.publicationId,
    previousManifestRevision: existingManifest?.manifestRevision ?? null,
    nextManifestRevision: manifest.manifestRevision ?? 1,
    previousEtag: existing.etag ?? null,
    nextEtag: putResult.etag ?? null,
    rollbackSnapshotKey,
    mergedSlugs,
    changedEvents,
    uploadedAssets,
  };
  await r2Client.putObject(auditKey, JSON.stringify(auditRecord, null, 2) + '\n', {
    contentType: 'application/json; charset=utf-8',
    ifNoneMatch: '*',
  });

  return {
    promoted: true,
    target: `r2:${r2Client.bucket}/${r2Key}`,
    r2Key,
    etag: putResult.etag ?? null,
    previousEtag: existing.etag ?? null,
    previousPublicationId: existingManifest?.publicationId ?? null,
    rollbackSnapshotKey,
    auditKey,
    auditRecord,
    uploadedAssets,
    serialized,
  };
}

/**
 * Automatic post-publish live HTTP verification hook.
 * Fetches https://<origin>/macro/current.json (no-store) and every newly referenced
 * event/series asset for changed slugs, asserting HTTP 200, matching publicationId
 * and manifestRevision, and X-Plether-Macro-Source: r2.
 */
export async function verifyLivePublishedMacro({
  origin,
  expectedManifest,
  changedSlugs = [],
  expectedSource = 'r2',
  previousPublicationId = null,
  r2Bucket = null,
  fetchImpl = globalThis.fetch,
  maxAttempts = 3,
  retryDelayMs = 500,
}) {
  const cleanOrigin = String(origin ?? '').replace(/\/+$/, '');
  if (!cleanOrigin.startsWith('https://') && !cleanOrigin.startsWith('http://127.0.0.1') && !cleanOrigin.startsWith('http://localhost')) {
    throw new Error(`Invalid verification origin "${cleanOrigin}". Expected https://<insights-origin>.`);
  }

  const assetPathsToCheck = new Set();
  const affectedCatalysts = new Set();
  for (const slug of changedSlugs) {
    const ev = expectedManifest.events.find((e) => e.slug === slug);
    if (ev) {
      assetPathsToCheck.add(ev.assetPath);
      affectedCatalysts.add(ev.catalyst);
    }
  }
  for (const catKey of affectedCatalysts) {
    const seriesPath = expectedManifest.seriesAssets?.[catKey];
    if (seriesPath) assetPathsToCheck.add(seriesPath);
  }

  const rollbackCommand = previousPublicationId
    ? buildRollbackCommand({
        targetNetwork: expectedManifest.network,
        r2Bucket,
        publicationId: previousPublicationId,
      })
    : null;

  let lastFailures = [];
  for (let attempt = 1; attempt <= Math.max(1, maxAttempts); attempt += 1) {
    const failures = [];
    const checkedUrls = [];

    // 1. Verify /macro/current.json
    const manifestUrl = `${cleanOrigin}/macro/current.json`;
    checkedUrls.push(manifestUrl);
    try {
      const res = await fetchImpl(manifestUrl, {
        cache: 'no-store',
        headers: { Accept: 'application/json' },
      });
      if (res.status !== 200) {
        failures.push(`GET ${manifestUrl} returned HTTP ${String(res.status)}`);
      } else {
        const sourceHeader = res.headers.get('x-plether-macro-source');
        if (expectedSource && sourceHeader !== expectedSource) {
          failures.push(
            `Expected X-Plether-Macro-Source="${expectedSource}" at ${manifestUrl}, got "${String(sourceHeader)}"`,
          );
        }
        let body;
        try {
          body = await res.json();
        } catch {
          failures.push(`GET ${manifestUrl} returned invalid JSON`);
          body = null;
        }
        if (body && !isValidMacroManifest(body)) {
          failures.push(`GET ${manifestUrl} returned a manifest that failed schema validation`);
        } else if (body) {
          if (body.publicationId !== expectedManifest.publicationId) {
            failures.push(
              `Live publicationId mismatch: expected "${expectedManifest.publicationId}", got "${body.publicationId}"`,
            );
          }
          if ((body.manifestRevision ?? 1) !== (expectedManifest.manifestRevision ?? 1)) {
            failures.push(
              `Live manifestRevision mismatch: expected ${String(expectedManifest.manifestRevision ?? 1)}, got ${String(body.manifestRevision ?? 1)}`,
            );
          }
          if (body.network !== expectedManifest.network) {
            failures.push(
              `Live network mismatch: expected "${expectedManifest.network}", got "${body.network}"`,
            );
          }
        }
      }
    } catch (err) {
      failures.push(`GET ${manifestUrl} threw: ${err instanceof Error ? err.message : String(err)}`);
    }

    // 2. Verify every newly referenced asset path
    for (const assetPath of assetPathsToCheck) {
      const assetUrl = `${cleanOrigin}${assetPath}`;
      checkedUrls.push(assetUrl);
      try {
        const res = await fetchImpl(assetUrl, {
          cache: 'no-store',
          headers: { Accept: 'application/json' },
        });
        if (res.status !== 200) {
          failures.push(`GET ${assetUrl} returned HTTP ${String(res.status)}`);
        } else {
          let body;
          try {
            body = await res.json();
          } catch {
            failures.push(`GET ${assetUrl} returned invalid JSON`);
            body = null;
          }
          if (body && body.publicationId !== expectedManifest.publicationId) {
            failures.push(
              `Asset ${assetUrl} publicationId "${String(body.publicationId)}" !== "${expectedManifest.publicationId}"`,
            );
          }
        }
      } catch (err) {
        failures.push(`GET ${assetUrl} threw: ${err instanceof Error ? err.message : String(err)}`);
      }
    }

    if (failures.length === 0) {
      return {
        verified: true,
        attempts: attempt,
        origin: cleanOrigin,
        publicationId: expectedManifest.publicationId,
        manifestRevision: expectedManifest.manifestRevision ?? 1,
        checkedUrls,
      };
    }

    lastFailures = failures;
    if (attempt < maxAttempts && retryDelayMs > 0) {
      await new Promise((resolveDelay) => setTimeout(resolveDelay, retryDelayMs));
    }
  }

  const rollbackHint = rollbackCommand
    ? `\nRollback immediately with:\n  ${rollbackCommand}`
    : '';
  throw new LiveVerificationError(
    `Post-publish live verification failed for ${expectedManifest.publicationId} at ${cleanOrigin}:\n- ${lastFailures.join('\n- ')}${rollbackHint}`,
    { rollbackCommand, failures: lastFailures },
  );
}

export async function clearR2ManifestOverride({ targetNetwork, r2Client }) {
  const r2Key = `macro/${targetNetwork}/current.json`;
  const existing = await r2Client.getObject(r2Key);
  if (!existing.exists) {
    return { cleared: false, r2Key };
  }
  await r2Client.deleteObject(r2Key, { ifMatch: existing.etag ?? undefined });
  return { cleared: true, r2Key };
}

if (process.argv[1] && resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  const { flags } = parseCliArgs(process.argv.slice(2));
  const slug = typeof flags.get('slug') === 'string' ? flags.get('slug') : null;
  if (flags.has('report') && (typeof flags.get('report') !== 'string' || flags.has('clear-r2'))) {
    throw new Error('--report requires a JSON file and cannot be combined with --clear-r2.');
  }
  const report = flags.has('report') ? JSON.parse(readFileSync(resolve(flags.get('report')), 'utf8')) : undefined;
  const expectedRevision = flags.has('expected-revision') ? Number(String(flags.get('expected-revision'))) : undefined;
  const rawActual = flags.get('actual');
  const actualInt = typeof rawActual === 'string' && /^-?\d+$/.test(rawActual) ? Number(rawActual) : undefined;
  if (rawActual !== undefined && actualInt === undefined) {
    throw new Error(`Invalid integer for --actual: "${String(rawActual)}"`);
  }
  const sourceUrl = typeof flags.get('source-url') === 'string' ? flags.get('source-url') : null;
  const sourceLabel = typeof flags.get('source-label') === 'string' ? flags.get('source-label') : null;
  const publishedAtIso = typeof flags.get('published-at') === 'string' ? flags.get('published-at') : null;
  const correctionReason = typeof flags.get('correction-reason') === 'string' ? flags.get('correction-reason') : null;
  const disableLive = flags.get('disable-live') === true;
  const clearR2 = flags.get('clear-r2') === true;
  const batchPath = typeof flags.get('batch') === 'string' ? flags.get('batch') : null;
  const rollbackManifestPath = typeof flags.get('rollback') === 'string' ? flags.get('rollback') : null;
  const rollbackId = typeof flags.get('rollback-id') === 'string' ? flags.get('rollback-id') : null;
  const actor = typeof flags.get('actor') === 'string' ? flags.get('actor') : null;
  const mode = typeof flags.get('mode') === 'string' ? flags.get('mode') : null;
  const skipVerify = flags.get('skip-verify') === true;
  const writeEvent = flags.get('write-event') === true;
  const dryRun = flags.get('dry-run') === true;
  const targetNetwork = resolveTargetNetwork(flags);
  const dataDir = typeof flags.get('data-dir') === 'string' ? resolve(flags.get('data-dir')) : MACRO_DATA_DIR;
  const nowIso = typeof flags.get('now') === 'string' ? flags.get('now') : new Date().toISOString().replace(/\.\d{3}Z$/, 'Z');
  const r2Bucket = typeof flags.get('r2-bucket') === 'string' ? flags.get('r2-bucket') : process.env.MACRO_MANIFEST_R2_BUCKET ?? null;
  const r2Endpoint = typeof flags.get('r2-endpoint') === 'string' ? flags.get('r2-endpoint') : process.env.MACRO_MANIFEST_R2_ENDPOINT ?? null;
  const verifyOrigin =
    typeof flags.get('verify-origin') === 'string'
      ? flags.get('verify-origin')
      : process.env.MACRO_VERIFY_ORIGIN ?? resolveDefaultVerifyOrigin(targetNetwork);
  const outPath = typeof flags.get('out') === 'string' ? flags.get('out') : null;

  const r2Client =
    r2Bucket && !dryRun
      ? createR2S3Client({
          accountId: process.env.CLOUDFLARE_ACCOUNT_ID ?? null,
          accessKeyId: process.env.R2_ACCESS_KEY_ID ?? null,
          secretAccessKey: process.env.R2_SECRET_ACCESS_KEY ?? null,
          bucket: r2Bucket,
          endpoint: r2Endpoint,
        })
      : null;

  if (clearR2) {
    if (!r2Client) {
      throw new Error('--clear-r2 requires --r2-bucket (or MACRO_MANIFEST_R2_BUCKET) and R2 credentials.');
    }
    const cleared = await clearR2ManifestOverride({ targetNetwork, r2Client });
    console.log(
      cleared.cleared
        ? `Cleared R2 manifest override ${cleared.r2Key}`
        : `No R2 manifest override present at ${cleared.r2Key}`,
    );
    process.exit(0);
  }

  const batchUpdates = batchPath ? JSON.parse(readFileSync(resolve(batchPath), 'utf8')) : null;
  const { events: localEventsCatalog } = loadMacroInputs(dataDir);
  const { existingR2Manifest, existingR2SnapshotsBySlug, etag } = await loadExistingR2State({
    r2Client,
    targetNetwork,
    localEvents: localEventsCatalog.events,
  });

  const rollbackSnapshot = rollbackId
    ? await loadR2RollbackSnapshot({ r2Client, targetNetwork, publicationId: rollbackId })
    : null;

  const { manifest, eventsCatalog, built, mergedSlugs, changedEvents, action } =
    preparePublishedActualManifest({
      slug,
      report,
      expectedRevision,
      actualInt,
      sourceUrl,
      sourceLabel,
      publishedAtIso,
      batchUpdates,
      nowIso,
      correctionReason,
      disableLive,
      rollbackManifestPath,
      rollbackManifest: rollbackSnapshot?.manifest ?? null,
      existingR2Manifest,
      existingR2SnapshotsBySlug,
      dataDir,
      targetNetwork,
    });

  if (action === 'unchanged') {
    console.log('Breakdown already recorded for ' + slug + '. No changes.');
    process.exit(0);
  }

  const outcome = await promoteManifestToR2({
    manifest,
    files: built?.files ?? {},
    targetNetwork,
    r2Client,
    outPath,
    dryRun,
    allowRollback: Boolean(rollbackManifestPath || rollbackSnapshot),
    actor,
    mode,
    action,
    changedEvents,
    mergedSlugs,
    recordedAtIso: nowIso,
    expectedEtag: report !== undefined ? etag ?? null : undefined,
  });

  if (writeEvent && eventsCatalog) {
    writeFileSync(join(dataDir, 'events.json'), JSON.stringify(eventsCatalog, null, 2) + '\n', 'utf8');
  }

  console.log(
    `Prepared Macro manifest ${manifest.publicationId} (rev ${String(manifest.manifestRevision ?? 1)}, ${targetNetwork}, action=${action}) -> ${outcome.target}${outcome.promoted ? ` [promoted to R2, ${String(outcome.uploadedAssets.length)} asset(s), audit=${String(outcome.auditKey)}]` : ' [local/dry-run]'}`,
  );
  if (outcome.rollbackSnapshotKey) {
    console.log(`Archived pre-write rollback snapshot: ${outcome.rollbackSnapshotKey}`);
  }

  if (outcome.promoted && !skipVerify && verifyOrigin) {
    const verification = await verifyLivePublishedMacro({
      origin: verifyOrigin,
      expectedManifest: manifest,
      changedSlugs: changedEvents.map((c) => c.slug),
      expectedSource: 'r2',
      previousPublicationId: outcome.previousPublicationId,
      r2Bucket,
    });
    console.log(
      `Live HTTP verification passed at ${verification.origin} (${String(verification.checkedUrls.length)} URL(s), attempt ${String(verification.attempts)})`,
    );
  }
}
