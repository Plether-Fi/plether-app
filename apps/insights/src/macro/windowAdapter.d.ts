import type {
  MacroEventSnapshot,
  MacroExpectedBasket,
  MacroLiveWindowResponse,
  MacroManifest,
  MacroWindowPart,
} from './types.ts'

export interface WindowBounds {
  effectiveSec: number
  windowStart: number
  windowEnd: number
}

export interface WindowBoundsOverride {
  windowStart: number
  windowEnd: number
  effectiveAt: string | null
}

export interface CursorPlan {
  windowStart: number
  windowEnd: number
  clippedEnd: number
  initialCursor: number | null
  needsSecondPage: boolean
}

export interface UpstreamFetchResult {
  ok: boolean
  status: number
  body?: unknown
  code?: string
  message?: string
  retryAfter?: string | null
}

export type FetchLiveMacroWindowResult =
  | { ok: true; status: 200; body: MacroLiveWindowResponse }
  | { ok: false; status: number; code: string; message: string; retryAfter?: string | null }

export type ParseMacroWindowPartResult =
  | { ok: true; windowPart: MacroWindowPart }
  | { ok: false; code: 'macro_query_not_allowed'; message: string }

export declare function isValidMacroSlug(slug: unknown): slug is string
export declare function parseMacroWindowPartParam(
  searchParams: URLSearchParams,
): ParseMacroWindowPartResult
export declare function computeWindowBounds(
  effectiveAtIso: string,
  windowPostMinutes?: 60 | 90,
): WindowBounds | null
export declare function computeRangeCursorPlan(
  windowStart: number,
  windowEnd: number,
  nowSec: number,
): CursorPlan
export declare function computeCursorPlan(
  effectiveSec: number,
  nowSec: number,
  windowPostMinutes?: 60 | 90,
): CursorPlan
export declare function validateCandlePageEnvelope(
  envelope: unknown,
  expectedCursor: number,
): Record<string, unknown>
export declare function validateCurrentCandleEnvelope(envelope: unknown): Record<string, unknown>
export declare function assembleMacroWindow(options: {
  slug: string
  effectiveAt: string | null
  publicationId: string
  nowSec: number
  pages: Record<string, unknown>[]
  currentResponse?: Record<string, unknown> | null
  expectedBasket?: MacroExpectedBasket | null
  windowPostMinutes?: 60 | 90
  windowPart?: MacroWindowPart
  windowBoundsOverride?: WindowBoundsOverride | null
}):
  | { ok: true; response: MacroLiveWindowResponse }
  | { ok: false; retryableGenerationChange: boolean; code: string; message: string }

export declare function fetchLiveMacroWindow(options: {
  slug: string
  effectiveAt: string | null
  publicationId: string
  nowSec: number
  includeCurrent?: boolean
  expectedBasket?: MacroExpectedBasket | null
  windowPostMinutes?: 60 | 90
  windowPart?: MacroWindowPart
  windowBoundsOverride?: WindowBoundsOverride | null
  fetchJson: (path: string) => Promise<UpstreamFetchResult>
}): Promise<FetchLiveMacroWindowResult>

export declare function isValidMacroManifest(raw: unknown): raw is MacroManifest
export declare function parsePublicationIdParts(publicationId: string): {
  dateStr: string
  rev: number
}
export declare function compareMacroManifestPrecedence(
  candidate: MacroManifest | null | undefined,
  baseline: MacroManifest | null | undefined,
): number
export declare function selectWinningMacroManifest(
  r2Manifest: unknown,
  assetsManifest: unknown,
): {
  manifest: MacroManifest
  source: 'r2' | 'assets'
  r2Superseded: boolean
  supersededReason?: 'network_mismatch' | 'superseded_by_git_deploy'
} | null
export declare function archivedSnapshotToLiveWindow(
  eventSnapshot: MacroEventSnapshot,
  nowSec: number,
  windowPart?: MacroWindowPart,
): MacroLiveWindowResponse | null
