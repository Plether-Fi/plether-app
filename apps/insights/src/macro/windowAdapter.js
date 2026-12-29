const INTERVAL_SECONDS = 60;
const PAGE_BUCKETS = 500;
const PAGE_SPAN_SECONDS = INTERVAL_SECONDS * PAGE_BUCKETS; // 30,000s
const WINDOW_PRE_SECONDS = 960; // 16m -> offsets -15..0
const WINDOW_POST_SECONDS_DEFAULT = 3600; // 60m -> offsets +1..+60
const VALID_QUALITIES = new Set(['observed', 'legacy_sampled', 'mixed']);
const VALID_CATALYST_KEYS = new Set(['nfp', 'cpi', 'ppi', 'pce', 'gdp', 'fomc', 'ecb', 'boj']);
const VALID_WINDOW_PARTS = new Set(['decision', 'press_conference']);
const SLUG_RE = /^[a-z0-9]+(?:-[a-z0-9]+)*$/;

function resolvePostSeconds(windowPostMinutes) {
  return windowPostMinutes === 90 ? 5400 : WINDOW_POST_SECONDS_DEFAULT;
}

/**
 * Validates query parameters on /api/insights/v1/macro/events/<slug>/window.
 * Rejects arbitrary query overrides while allowing only the explicit
 * ?window=decision|press_conference selector.
 */
export function parseMacroWindowPartParam(searchParams) {
  const entries = [...searchParams.entries()];
  if (entries.length === 0) {
    return { ok: true, windowPart: 'decision' };
  }
  if (entries.length !== 1 || entries[0][0] !== 'window') {
    return {
      ok: false,
      code: 'macro_query_not_allowed',
      message: 'Only the optional ?window=decision|press_conference parameter is allowed.',
    };
  }
  const value = entries[0][1];
  if (!VALID_WINDOW_PARTS.has(value)) {
    return {
      ok: false,
      code: 'macro_query_not_allowed',
      message: `Unsupported window selector "${value}". Expected "decision" or "press_conference".`,
    };
  }
  return { ok: true, windowPart: value };
}

function isPlainObject(value) {
  return typeof value === 'object' && value !== null && !Array.isArray(value);
}

function parsePositiveBigInt(value) {
  if (typeof value !== 'string' || !/^\d+$/.test(value)) return null;
  try {
    const n = BigInt(value);
    return n > 0n ? n : null;
  } catch {
    return null;
  }
}

export function isValidMacroSlug(slug) {
  return typeof slug === 'string' && slug.length > 0 && slug.length <= 80 && SLUG_RE.test(slug);
}

export function computeWindowBounds(effectiveAtIso, windowPostMinutes = 60) {
  if (typeof effectiveAtIso !== 'string') return null;
  const ms = Date.parse(effectiveAtIso);
  if (!Number.isFinite(ms) || ms % 60_000 !== 0) return null;
  const effectiveSec = Math.floor(ms / 1000);
  const postSeconds = resolvePostSeconds(windowPostMinutes);
  return {
    effectiveSec,
    windowStart: effectiveSec - WINDOW_PRE_SECONDS,
    windowEnd: effectiveSec + postSeconds,
  };
}

/**
 * Computes clipped range cursor plan for an arbitrary minute-aligned [windowStart, windowEnd)
 * interval (supports 60m/90m minute-anchored releases and day_only session windows).
 */
export function computeRangeCursorPlan(windowStart, windowEnd, nowSec) {
  const clippedEnd = Math.min(windowEnd, Math.floor(nowSec / INTERVAL_SECONDS) * INTERVAL_SECONDS);
  if (clippedEnd <= windowStart) {
    return {
      windowStart,
      windowEnd,
      clippedEnd,
      initialCursor: null,
      needsSecondPage: false,
    };
  }
  const initialCursor = Math.ceil(clippedEnd / PAGE_SPAN_SECONDS) * PAGE_SPAN_SECONDS;
  const pageStart = initialCursor - PAGE_SPAN_SECONDS;
  return {
    windowStart,
    windowEnd,
    clippedEnd,
    initialCursor,
    needsSecondPage: pageStart > windowStart,
  };
}

/**
 * Computes E = min(T + postSeconds, floor(now / 60) * 60) and starting exclusive page cursor
 * ceil(E / 30000) * 30000.
 */
export function computeCursorPlan(effectiveSec, nowSec, windowPostMinutes = 60) {
  const windowStart = effectiveSec - WINDOW_PRE_SECONDS;
  const windowEnd = effectiveSec + resolvePostSeconds(windowPostMinutes);
  return computeRangeCursorPlan(windowStart, windowEnd, nowSec);
}

function validateCandleRecord(candle, capBigInt) {
  if (!isPlainObject(candle)) return { ok: false, message: 'Malformed candle object.' };
  const ts = candle.timestamp;
  if (!Number.isSafeInteger(ts) || ts <= 0 || ts % INTERVAL_SECONDS !== 0) {
    return { ok: false, message: 'Candle timestamp must be a positive 60s-aligned integer.' };
  }
  if (!VALID_QUALITIES.has(candle.quality)) {
    return { ok: false, message: `Invalid candle quality "${String(candle.quality)}".` };
  }
  if (!Number.isSafeInteger(candle.sampleCount) || candle.sampleCount < 0) {
    return { ok: false, message: 'Invalid candle sampleCount.' };
  }
  if (!Number.isSafeInteger(candle.revision) || candle.revision < 0) {
    return { ok: false, message: 'Invalid candle revision.' };
  }
  if (typeof candle.priceComplete !== 'boolean') {
    return { ok: false, message: 'Candle priceComplete must be boolean.' };
  }
  const volumeComplete = typeof candle.volumeComplete === 'boolean' ? candle.volumeComplete : false;
  const tradeCount =
    candle.tradeCount === null || candle.tradeCount === undefined
      ? null
      : Number.isSafeInteger(candle.tradeCount) && candle.tradeCount >= 0
        ? candle.tradeCount
        : NaN;
  if (Number.isNaN(tradeCount)) {
    return { ok: false, message: 'Invalid candle tradeCount.' };
  }

  const rawOpen = parsePositiveBigInt(candle.rawOpenPrice);
  const rawHigh = parsePositiveBigInt(candle.rawHighPrice);
  const rawLow = parsePositiveBigInt(candle.rawLowPrice);
  const rawClose = parsePositiveBigInt(candle.rawClosePrice);
  if (
    rawOpen === null ||
    rawHigh === null ||
    rawLow === null ||
    rawClose === null ||
    rawOpen >= capBigInt ||
    rawHigh >= capBigInt ||
    rawLow >= capBigInt ||
    rawClose >= capBigInt ||
    rawHigh < rawLow
  ) {
    return { ok: false, message: 'Malformed or out-of-bounds candle prices.' };
  }

  return {
    ok: true,
    candle: {
      timestamp: ts,
      rawOpenPrice: candle.rawOpenPrice,
      rawHighPrice: candle.rawHighPrice,
      rawLowPrice: candle.rawLowPrice,
      rawClosePrice: candle.rawClosePrice,
      sampleCount: candle.sampleCount,
      quality: candle.quality,
      revision: candle.revision,
      priceComplete: candle.priceComplete,
      volumeComplete,
      tradeCount,
    },
  };
}

function validateBasketMetadata(envelope, expectedCursor = null) {
  if (!isPlainObject(envelope) || !isPlainObject(envelope.data)) {
    return { ok: false, code: 'malformed_upstream', message: 'Upstream response missing data envelope.' };
  }
  const data = envelope.data;
  const meta = isPlainObject(envelope.meta) ? envelope.meta : {};

  if (data.intervalSeconds !== INTERVAL_SECONDS) {
    return { ok: false, code: 'invalid_interval', message: 'Upstream intervalSeconds must be 60.' };
  }
  if (expectedCursor !== null) {
    if (
      !Number.isSafeInteger(data.cursor) ||
      data.cursor !== expectedCursor ||
      data.cursor % PAGE_SPAN_SECONDS !== 0
    ) {
      return { ok: false, code: 'invalid_cursor', message: 'Upstream cursor mismatch.' };
    }
  }
  if (typeof data.seriesId !== 'string' || data.seriesId.trim() === '') {
    return { ok: false, code: 'invalid_metadata', message: 'Missing seriesId.' };
  }
  if (typeof data.configurationHash !== 'string' || data.configurationHash.trim() === '') {
    return { ok: false, code: 'invalid_metadata', message: 'Missing configurationHash.' };
  }
  const cap = parsePositiveBigInt(data.displayPriceCap);
  if (cap === null) {
    return { ok: false, code: 'invalid_metadata', message: 'Invalid displayPriceCap.' };
  }
  if (!Number.isSafeInteger(data.datasetGeneration) || data.datasetGeneration < 0) {
    return { ok: false, code: 'invalid_metadata', message: 'Invalid datasetGeneration.' };
  }
  if (typeof data.coverageComplete !== 'boolean') {
    return { ok: false, code: 'invalid_metadata', message: 'Missing coverageComplete.' };
  }
  const coverageStart = data.coverageStart === null ? null : Number(data.coverageStart);
  const coverageEnd = data.coverageEnd === null ? null : Number(data.coverageEnd);
  const finalizedThrough = data.finalizedThrough === null ? null : Number(data.finalizedThrough);
  if (
    (coverageStart !== null && !Number.isSafeInteger(coverageStart)) ||
    (coverageEnd !== null && !Number.isSafeInteger(coverageEnd)) ||
    (finalizedThrough !== null && !Number.isSafeInteger(finalizedThrough))
  ) {
    return { ok: false, code: 'invalid_bounds', message: 'Invalid coverage bounds.' };
  }
  if (coverageStart !== null && coverageEnd !== null && coverageEnd < coverageStart) {
    return { ok: false, code: 'invalid_bounds', message: 'coverageEnd precedes coverageStart.' };
  }
  const chainId = Number.isSafeInteger(meta.chainId)
    ? meta.chainId
    : Number.isSafeInteger(data.volumeChainId)
      ? data.volumeChainId
      : null;
  const blockNumber = Number.isSafeInteger(meta.blockNumber) ? meta.blockNumber : null;

  return {
    ok: true,
    cap,
    meta: { chainId, blockNumber },
    identity: {
      chainId,
      intervalSeconds: data.intervalSeconds,
      seriesId: data.seriesId,
      configurationHash: data.configurationHash,
      displayPriceCap: data.displayPriceCap,
      datasetGeneration: data.datasetGeneration,
    },
    coverage: {
      coverageStart,
      coverageEnd,
      coverageComplete: data.coverageComplete,
      finalizedThrough,
    },
    data,
  };
}

export function validateCandlePageEnvelope(envelope, expectedCursor) {
  const base = validateBasketMetadata(envelope, expectedCursor);
  if (!base.ok) return base;
  if (!Array.isArray(base.data.candles)) {
    return { ok: false, code: 'malformed_upstream', message: 'Candles page missing candles array.' };
  }
  const pageStart = expectedCursor - PAGE_SPAN_SECONDS;
  const candles = [];
  let prevTs = -Infinity;
  for (const item of base.data.candles) {
    const validated = validateCandleRecord(item, base.cap);
    if (!validated.ok) {
      return { ok: false, code: 'malformed_candle', message: validated.message };
    }
    const ts = validated.candle.timestamp;
    if (ts < pageStart || ts >= expectedCursor) {
      return { ok: false, code: 'out_of_page_bounds', message: 'Candle outside requested page bounds.' };
    }
    if (ts <= prevTs) {
      return { ok: false, code: 'duplicate_or_unsorted', message: 'Candles must be strictly ascending.' };
    }
    prevTs = ts;
    candles.push(validated.candle);
  }
  const previousCursor =
    base.data.previousCursor === null || base.data.previousCursor === undefined
      ? null
      : Number(base.data.previousCursor);
  if (
    previousCursor !== null &&
    (!Number.isSafeInteger(previousCursor) ||
      previousCursor <= 0 ||
      previousCursor % PAGE_SPAN_SECONDS !== 0 ||
      previousCursor >= expectedCursor)
  ) {
    return { ok: false, code: 'invalid_previous_cursor', message: 'Invalid previousCursor.' };
  }

  return {
    ok: true,
    ...base,
    previousCursor,
    candles,
  };
}

export function validateCurrentCandleEnvelope(envelope) {
  const base = validateBasketMetadata(envelope, null);
  if (!base.ok) return base;
  let candle = null;
  if (base.data.candle !== null && base.data.candle !== undefined) {
    const validated = validateCandleRecord(base.data.candle, base.cap);
    if (!validated.ok) {
      return { ok: false, code: 'malformed_candle', message: validated.message };
    }
    candle = validated.candle;
  }
  return {
    ok: true,
    ...base,
    candle,
  };
}

function identitiesMatch(a, b) {
  if (a.intervalSeconds !== b.intervalSeconds) return { ok: false, generationChanged: false };
  if (a.seriesId !== b.seriesId) return { ok: false, generationChanged: false };
  if (a.configurationHash !== b.configurationHash) return { ok: false, generationChanged: false };
  if (a.displayPriceCap !== b.displayPriceCap) return { ok: false, generationChanged: false };
  if (a.chainId !== null && b.chainId !== null && a.chainId !== b.chainId) {
    return { ok: false, generationChanged: false };
  }
  if (a.datasetGeneration !== b.datasetGeneration) {
    return { ok: false, generationChanged: true };
  }
  return { ok: true, generationChanged: false };
}

function resolveAssemblyBounds({ effectiveAt, windowPostMinutes = 60, windowBoundsOverride = null }) {
  if (windowBoundsOverride) {
    const { windowStart, windowEnd } = windowBoundsOverride;
    if (
      !Number.isSafeInteger(windowStart) ||
      !Number.isSafeInteger(windowEnd) ||
      windowStart % INTERVAL_SECONDS !== 0 ||
      windowEnd % INTERVAL_SECONDS !== 0 ||
      windowEnd <= windowStart
    ) {
      return null;
    }
    const effectiveIso = windowBoundsOverride.effectiveAt ?? effectiveAt ?? null;
    if (effectiveIso === null) {
      return {
        mode: 'raw_plxy',
        effectiveAt: null,
        effectiveSec: null,
        windowStart,
        windowEnd,
      };
    }
    const ms = Date.parse(effectiveIso);
    if (!Number.isFinite(ms) || ms % 60_000 !== 0) return null;
    return {
      mode: 'relative',
      effectiveAt: effectiveIso,
      effectiveSec: Math.floor(ms / 1000),
      windowStart,
      windowEnd,
    };
  }

  const bounds = computeWindowBounds(effectiveAt, windowPostMinutes);
  if (!bounds) return null;
  return {
    mode: 'relative',
    effectiveAt,
    effectiveSec: bounds.effectiveSec,
    windowStart: bounds.windowStart,
    windowEnd: bounds.windowEnd,
  };
}

export function assembleMacroWindow({
  slug,
  effectiveAt,
  publicationId,
  nowSec,
  pages,
  currentResponse = null,
  expectedBasket = null,
  windowPostMinutes = 60,
  windowPart = 'decision',
  windowBoundsOverride = null,
}) {
  const bounds = resolveAssemblyBounds({ effectiveAt, windowPostMinutes, windowBoundsOverride });
  if (!bounds) {
    return { ok: false, retryableGenerationChange: false, code: 'invalid_effective_at', message: 'Event effectiveAt or window bounds are invalid or off-grid.' };
  }

  const allResponses = [...pages, ...(currentResponse ? [currentResponse] : [])];
  if (allResponses.length === 0) {
    return { ok: false, retryableGenerationChange: false, code: 'empty_upstream', message: 'No candle responses available.' };
  }

  const baseline = allResponses[0].identity;
  if (expectedBasket) {
    if (
      baseline.seriesId !== expectedBasket.seriesId ||
      baseline.configurationHash !== expectedBasket.configurationHash ||
      baseline.displayPriceCap !== expectedBasket.displayPriceCap
    ) {
      return {
        ok: false,
        retryableGenerationChange: false,
        code: 'basket_config_mismatch',
        message: 'Upstream basket configuration does not match published manifest.',
      };
    }
  }

  for (let i = 1; i < allResponses.length; i += 1) {
    const cmp = identitiesMatch(baseline, allResponses[i].identity);
    if (!cmp.ok) {
      return {
        ok: false,
        retryableGenerationChange: cmp.generationChanged,
        code: cmp.generationChanged ? 'generation_changed' : 'identity_conflict',
        message: cmp.generationChanged
          ? 'Candle dataset generation changed during read.'
          : 'Inconsistent basket metadata across candle responses.',
      };
    }
  }

  const trustedCoverage = allResponses.every((r) => r.coverage.coverageComplete === true);
  let coverageStart = null;
  let coverageEnd = null;
  let finalizedThrough = null;
  for (const r of allResponses) {
    if (r.coverage.coverageStart !== null) {
      coverageStart =
        coverageStart === null ? r.coverage.coverageStart : Math.max(coverageStart, r.coverage.coverageStart);
    }
    if (r.coverage.coverageEnd !== null) {
      coverageEnd =
        coverageEnd === null ? r.coverage.coverageEnd : Math.min(coverageEnd, r.coverage.coverageEnd);
    }
    if (r.coverage.finalizedThrough !== null) {
      finalizedThrough =
        finalizedThrough === null
          ? r.coverage.finalizedThrough
          : Math.min(finalizedThrough, r.coverage.finalizedThrough);
    }
  }

  const { effectiveSec, windowStart, windowEnd, mode } = bounds;
  const clippedEnd = Math.min(windowEnd, Math.floor(nowSec / INTERVAL_SECONDS) * INTERVAL_SECONDS);
  const offsetFor = (ts) =>
    mode === 'raw_plxy' || effectiveSec === null
      ? Math.round((ts - windowStart) / INTERVAL_SECONDS)
      : Math.round((ts + INTERVAL_SECONDS - effectiveSec) / INTERVAL_SECONDS);

  const finalizedByTs = new Map();
  if (trustedCoverage && finalizedThrough !== null) {
    for (const page of pages) {
      for (const c of page.candles) {
        if (c.timestamp < windowStart || c.timestamp >= clippedEnd) continue;
        if (!c.priceComplete || c.sampleCount <= 0) continue;
        if (c.timestamp + INTERVAL_SECONDS > finalizedThrough) continue;
        if (coverageStart !== null && c.timestamp < coverageStart) continue;
        if (finalizedByTs.has(c.timestamp)) {
          return {
            ok: false,
            retryableGenerationChange: false,
            code: 'duplicate_timestamp',
            message: `Duplicate candle timestamp ${String(c.timestamp)} across pages.`,
          };
        }
        finalizedByTs.set(c.timestamp, { ...c, offsetMinutes: offsetFor(c.timestamp) });
      }
    }
  }

  const finalizedMinutes = [...finalizedByTs.values()].sort((a, b) => a.timestamp - b.timestamp);

  // Missing offsets computed only through the last expected finalized minute <= clippedEnd
  const missingOffsets = [];
  for (let ts = windowStart; ts < clippedEnd; ts += INTERVAL_SECONDS) {
    if (!finalizedByTs.has(ts)) {
      missingOffsets.push(offsetFor(ts));
    }
  }

  // Mutable current minute kept strictly separate from finalizedMinutes
  let currentMinute = null;
  if (currentResponse?.candle) {
    const cm = currentResponse.candle;
    if (
      cm.sampleCount > 0 &&
      cm.timestamp >= windowStart &&
      cm.timestamp < windowEnd &&
      !finalizedByTs.has(cm.timestamp)
    ) {
      currentMinute = {
        ...cm,
        offsetMinutes: offsetFor(cm.timestamp),
        priceComplete: false,
      };
    }
  }

  const metaChainId = baseline.chainId;
  const metaBlock = allResponses.find((r) => r.meta.blockNumber !== null)?.meta.blockNumber ?? null;

  return {
    ok: true,
    response: {
      data: {
        slug,
        windowPart,
        mode,
        effectiveAt: bounds.effectiveAt,
        windowStart,
        windowEnd,
        windowPostMinutes: windowPostMinutes === 90 ? 90 : 60,
        asOf: new Date(nowSec * 1000).toISOString().replace('.000Z', 'Z'),
        publicationId,
        seriesId: baseline.seriesId,
        configurationHash: baseline.configurationHash,
        displayPriceCap: baseline.displayPriceCap,
        datasetGeneration: baseline.datasetGeneration,
        coverageStart,
        coverageEnd,
        finalizedThrough,
        sourceType: 'published_candles',
        archived: false,
        finalizedMinutes,
        currentMinute,
        missingOffsets,
      },
      meta: {
        ...(metaChainId !== null ? { chainId: metaChainId } : {}),
        ...(metaBlock !== null && metaBlock > 0 ? { blockNumber: metaBlock } : {}),
      },
    },
  };
}

/**
 * Fetches live 60s candle pages + optional current candle via supplied `fetchJson`,
 * verifies consistency across all responses, and retries ONCE on datasetGeneration rollover.
 */
export async function fetchLiveMacroWindow({
  slug,
  effectiveAt,
  publicationId,
  nowSec,
  includeCurrent = true,
  expectedBasket = null,
  windowPostMinutes = 60,
  windowPart = 'decision',
  windowBoundsOverride = null,
  fetchJson,
}) {
  const bounds = resolveAssemblyBounds({ effectiveAt, windowPostMinutes, windowBoundsOverride });
  if (!bounds) {
    return {
      ok: false,
      status: 400,
      code: 'invalid_effective_at',
      message: 'Release timestamp or window bounds are not aligned to the minute grid.',
    };
  }

  const plan = computeRangeCursorPlan(bounds.windowStart, bounds.windowEnd, nowSec);

  for (let attempt = 1; attempt <= 2; attempt += 1) {
    const validatedPages = [];
    let validatedCurrent = null;

    if (plan.initialCursor !== null) {
      const firstPath = `/api/perps/basket/candles?interval=60&cursor=${String(plan.initialCursor)}`;
      const firstRaw = await fetchJson(firstPath);
      if (!firstRaw.ok) return firstRaw;
      const page1 = validateCandlePageEnvelope(firstRaw.body, plan.initialCursor);
      if (!page1.ok) {
        return { ok: false, status: 502, code: page1.code, message: page1.message };
      }
      validatedPages.push(page1);

      if (plan.needsSecondPage && page1.previousCursor !== null) {
        const secondPath = `/api/perps/basket/candles?interval=60&cursor=${String(page1.previousCursor)}`;
        const secondRaw = await fetchJson(secondPath);
        if (!secondRaw.ok) return secondRaw;
        const page2 = validateCandlePageEnvelope(secondRaw.body, page1.previousCursor);
        if (!page2.ok) {
          return { ok: false, status: 502, code: page2.code, message: page2.message };
        }
        validatedPages.unshift(page2);
      }
    }

    if (includeCurrent) {
      const curRaw = await fetchJson('/api/perps/basket/candles/current?interval=60');
      if (!curRaw.ok) {
        // If we already have finalized pages and current endpoint fails transiently, fail closed during live reads
        return curRaw;
      }
      const cur = validateCurrentCandleEnvelope(curRaw.body);
      if (!cur.ok) {
        return { ok: false, status: 502, code: cur.code, message: cur.message };
      }
      validatedCurrent = cur;
    }

    if (validatedPages.length === 0 && !validatedCurrent) {
      return {
        ok: true,
        status: 200,
        body: {
          data: {
            slug,
            windowPart,
            mode: bounds.mode,
            effectiveAt: bounds.effectiveAt,
            windowStart: bounds.windowStart,
            windowEnd: bounds.windowEnd,
            windowPostMinutes: windowPostMinutes === 90 ? 90 : 60,
            asOf: new Date(nowSec * 1000).toISOString().replace('.000Z', 'Z'),
            publicationId,
            seriesId: expectedBasket?.seriesId ?? 'dxy-v1',
            configurationHash: expectedBasket?.configurationHash ?? '',
            displayPriceCap: expectedBasket?.displayPriceCap ?? '200000000',
            datasetGeneration: null,
            coverageStart: null,
            coverageEnd: null,
            finalizedThrough: null,
            sourceType: 'published_candles',
            archived: false,
            finalizedMinutes: [],
            currentMinute: null,
            missingOffsets: [],
          },
          meta: {},
        },
      };
    }

    const assembled = assembleMacroWindow({
      slug,
      effectiveAt,
      publicationId,
      nowSec,
      pages: validatedPages,
      currentResponse: validatedCurrent,
      expectedBasket,
      windowPostMinutes,
      windowPart,
      windowBoundsOverride,
    });

    if (assembled.ok) {
      return { ok: true, status: 200, body: assembled.response };
    }

    if (assembled.retryableGenerationChange && attempt === 1) {
      continue;
    }

    return {
      ok: false,
      status: 502,
      code: assembled.code,
      message: assembled.message,
    };
  }

  return {
    ok: false,
    status: 502,
    code: 'generation_rollover_exhausted',
    message: 'Candle generation rolled over repeatedly during read.',
  };
}

/**
 * Strict validator for /macro/current.json shared by the Cloudflare Worker
 * (R2 and static asset reads) and the browser client. Rejects HTML or malformed objects.
 */
export function isValidMacroManifest(raw) {
  if (!isPlainObject(raw)) return false;
  if (raw.schemaVersion !== 1) return false;
  if (typeof raw.publicationId !== 'string' || raw.publicationId.trim() === '') return false;
  if (
    raw.manifestRevision !== undefined &&
    (!Number.isSafeInteger(raw.manifestRevision) || raw.manifestRevision < 1)
  ) {
    return false;
  }
  if (typeof raw.asOf !== 'string' || !Number.isFinite(Date.parse(raw.asOf))) return false;
  if (raw.network !== 'mainnet' && raw.network !== 'sepolia') return false;
  if (!isPlainObject(raw.features)) return false;
  if (
    typeof raw.features.enabled !== 'boolean' ||
    typeof raw.features.liveEnabled !== 'boolean' ||
    typeof raw.features.exportsEnabled !== 'boolean'
  ) {
    return false;
  }
  if (!isPlainObject(raw.expectedBasket)) return false;
  if (
    typeof raw.expectedBasket.seriesId !== 'string' ||
    typeof raw.expectedBasket.configurationHash !== 'string' ||
    parsePositiveBigInt(raw.expectedBasket.displayPriceCap) === null
  ) {
    return false;
  }
  if (!Array.isArray(raw.reservedSlugs) || !Array.isArray(raw.catalysts) || !Array.isArray(raw.events)) {
    return false;
  }
  if (!isPlainObject(raw.seriesAssets) || !isPlainObject(raw.hubSummaries)) return false;
  for (const ev of raw.events) {
    if (!isPlainObject(ev) || !isValidMacroSlug(ev.slug)) return false;
    if (!VALID_CATALYST_KEYS.has(ev.catalyst)) return false;
    if (typeof ev.assetPath !== 'string' || !ev.assetPath.startsWith('/macro/assets/')) return false;
    if (!Number.isSafeInteger(ev.contentRevision) || ev.contentRevision < 1) return false;
  }
  return true;
}

export function parsePublicationIdParts(publicationId) {
  const match = /^macro-(\d{4}-\d{2}-\d{2})-r(\d+)$/.exec(String(publicationId ?? ''));
  if (!match) return { dateStr: '', rev: 0 };
  return { dateStr: match[1], rev: Number(match[2]) };
}

/**
 * Deterministic ordering between two valid MacroManifest objects.
 * Returns > 0 when candidate is strictly newer than baseline, < 0 when older, 0 when equal.
 * Order: UTC asOf timestamp, then explicit manifestRevision, then publicationId date & -rN suffix.
 */
export function compareMacroManifestPrecedence(candidate, baseline) {
  const aMs = Date.parse(candidate?.asOf ?? '');
  const bMs = Date.parse(baseline?.asOf ?? '');
  if (Number.isFinite(aMs) && Number.isFinite(bMs) && aMs !== bMs) {
    return aMs > bMs ? 1 : -1;
  }

  const aRev = Number.isSafeInteger(candidate?.manifestRevision) ? candidate.manifestRevision : 0;
  const bRev = Number.isSafeInteger(baseline?.manifestRevision) ? baseline.manifestRevision : 0;
  if (aRev !== bRev) {
    return aRev > bRev ? 1 : -1;
  }

  const aPub = parsePublicationIdParts(candidate?.publicationId);
  const bPub = parsePublicationIdParts(baseline?.publicationId);
  if (aPub.dateStr !== bPub.dateStr) {
    return aPub.dateStr > bPub.dateStr ? 1 : -1;
  }
  if (aPub.rev !== bPub.rev) {
    return aPub.rev > bPub.rev ? 1 : -1;
  }
  return 0;
}

/**
 * Resolves the active manifest between an optional Cloudflare R2 hot-published object
 * and the Git-deployed static ASSETS bundle.
 *
 * Guarantees an older or equal R2 manifest can NEVER override a newer Git deployment,
 * and rejects cross-network R2 objects.
 */
export function selectWinningMacroManifest(r2Manifest, assetsManifest) {
  const validR2 = isValidMacroManifest(r2Manifest) ? r2Manifest : null;
  const validAssets = isValidMacroManifest(assetsManifest) ? assetsManifest : null;

  if (!validR2 && !validAssets) return null;
  if (!validR2) {
    return { manifest: validAssets, source: 'assets', r2Superseded: false };
  }
  if (!validAssets) {
    return { manifest: validR2, source: 'r2', r2Superseded: false };
  }

  if (validR2.network !== validAssets.network) {
    return {
      manifest: validAssets,
      source: 'assets',
      r2Superseded: true,
      supersededReason: 'network_mismatch',
    };
  }

  if (compareMacroManifestPrecedence(validR2, validAssets) > 0) {
    return { manifest: validR2, source: 'r2', r2Superseded: false };
  }

  return {
    manifest: validAssets,
    source: 'assets',
    r2Superseded: true,
    supersededReason: 'superseded_by_git_deploy',
  };
}

export function archivedSnapshotToLiveWindow(eventSnapshot, nowSec, windowPart = 'decision') {
  const win =
    windowPart === 'press_conference'
      ? eventSnapshot?.archivedPressConferenceWindow
      : eventSnapshot?.archivedWindow;
  if (!win) return null;
  const mode = win.effectiveAt === null ? 'raw_plxy' : 'relative';
  const postMin =
    eventSnapshot?.catalyst?.windowPostMinutes === 90 && windowPart === 'decision' ? 90 : 60;
  return {
    data: {
      // Keep the API keyed by the requested report. A paired GDP snapshot
      // carries the PCE recording without renaming the archived evidence.
      slug: eventSnapshot.event?.sharedWindowSlug === win.slug ? eventSnapshot.event?.slug ?? win.slug : win.slug,
      windowPart,
      mode,
      effectiveAt: win.effectiveAt,
      windowStart: win.windowStart,
      windowEnd: win.windowEnd,
      windowPostMinutes: postMin,
      asOf: new Date(nowSec * 1000).toISOString().replace('.000Z', 'Z'),
      publicationId: eventSnapshot.publicationId,
      seriesId: win.seriesId,
      configurationHash: win.configurationHash,
      displayPriceCap: win.displayPriceCap,
      datasetGeneration: win.datasetGeneration,
      coverageStart: win.coverageStart,
      coverageEnd: win.coverageEnd,
      finalizedThrough: win.finalizedThrough,
      sourceType: win.sourceType,
      archived: true,
      finalizedMinutes: win.candles,
      currentMinute: null,
      missingOffsets: win.missingOffsets,
    },
    meta: {
      chainId: win.chainId,
    },
  };
}
