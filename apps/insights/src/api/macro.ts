import { useContext, useEffect, useState } from 'react'
import { keepPreviousData, queryOptions, QueryClient, QueryClientContext, useQuery } from '@tanstack/react-query'
import { isValidMacroManifest } from '../macro/windowAdapter.js'
import { reportIssue, validCpiAtRelease, validCpiIndexes, validJobsDay } from '../macro/reportValidation'
import { isBeaReport } from '../macro/bea'
import { matchesBeaEvent, validCompanion } from '../macro/beaValidation'
import { matchesBojEvent, validBojPrior, validBojSession } from '../macro/bojValidation'
import { matchesEcbEvent, validEcbPrior } from '../macro/ecbValidation'
import { validFomcPrior } from '../macro/fomcValidation'
import type {
  MacroCatalystKey,
  MacroEventSnapshot,
  MacroLiveWindowResponse,
  MacroManifest,
  MacroManifestEventSummary,
  MacroSeriesSnapshot,
  MacroWindowPart,
} from '../macro/types.ts'

export interface MacroManifestQueryResult {
  manifest: MacroManifest
  serverClockOffsetMs: number
  fetchedAtMs: number
}

const MANIFEST_NORMAL_POLL_MS = 5 * 60_000
const MANIFEST_ACTIVE_POLL_MS = 30_000
const LIVE_WINDOW_POLL_MS = 5_000
const FINALIZING_POLL_MS = 30_000
const LIVE_PRE_MS = 15 * 60_000

async function parseJsonNonHtml(response: Response, label: string): Promise<unknown> {
  const ctype = response.headers.get('Content-Type')?.toLowerCase() ?? ''
  if (ctype.includes('text/html')) {
    throw new Error(`${label} returned HTML instead of JSON.`)
  }
  const text = await response.text()
  if (text.trimStart().startsWith('<')) {
    throw new Error(`${label} returned HTML instead of JSON.`)
  }
  try {
    return JSON.parse(text) as unknown
  } catch {
    throw new Error(`${label} returned invalid JSON.`)
  }
}

export async function getMacroManifest(signal?: AbortSignal): Promise<MacroManifestQueryResult> {
  const res = await fetch('/macro/current.json', {
    signal,
    cache: 'no-store',
    headers: { Accept: 'application/json' },
  })
  if (!res.ok) {
    throw new Error(`Macro schedule is unavailable (HTTP ${String(res.status)})`)
  }
  const parsed = await parseJsonNonHtml(res, 'Macro manifest')
  if (!isValidMacroManifest(parsed)) {
    throw new Error('Macro manifest failed schema validation.')
  }
  for (const event of parsed.events) {
    const other = event.companion
    if (other === undefined) continue
    const peer = validCompanion(other, event) && parsed.events.find(e => e.slug === other.slug)
    if (!peer || peer.companion?.slug !== event.slug || peer.effectiveAt !== event.effectiveAt ||
        peer.catalyst !== other.catalyst || peer.referencePeriod !== other.referencePeriod ||
        (other.catalyst === 'gdp' && other.estimate !== peer.gdpEstimate)) delete event.companion
  }
  const localNowMs = Date.now()
  const serverDateHeader = res.headers.get('Date')
  const serverMs = serverDateHeader ? Date.parse(serverDateHeader) : Number.NaN
  const serverClockOffsetMs = Number.isFinite(serverMs) ? serverMs - localNowMs : 0
  return {
    manifest: parsed,
    serverClockOffsetMs,
    fetchedAtMs: localNowMs,
  }
}

export async function getMacroSeriesSnapshot(
  assetPath: string,
  signal?: AbortSignal,
): Promise<MacroSeriesSnapshot> {
  if (!assetPath.startsWith('/macro/assets/')) {
    throw new Error('Invalid Macro series asset path.')
  }
  const res = await fetch(assetPath, {
    signal,
    headers: { Accept: 'application/json' },
  })
  if (!res.ok) {
    throw new Error(`Macro series snapshot unavailable (HTTP ${String(res.status)})`)
  }
  const parsed = (await parseJsonNonHtml(res, 'Macro series snapshot')) as Partial<MacroSeriesSnapshot> | null
  if (
    parsed?.schemaVersion !== 1 ||
    typeof parsed.publicationId !== 'string' ||
    !parsed.catalyst ||
    !Array.isArray(parsed.releases)
  ) {
    throw new Error('Macro series snapshot failed validation.')
  }
  if (parsed.cpiIndexes !== undefined &&
      (parsed.catalyst.key !== 'cpi' || !validCpiIndexes(parsed.cpiIndexes, parsed.asOf ?? ''))) delete parsed.cpiIndexes
  for (const row of parsed.releases) {
    const context = row.context
    if (context?.report !== undefined && reportIssue(context.report, {
      catalyst: row.catalyst, referencePeriod: row.referencePeriod, effectiveAt: row.effectiveAt,
      actual: context.actual, asOf: parsed.asOf ?? '',
    })) delete context.report
    if (row.companion !== undefined && !validCompanion(row.companion, row)) delete row.companion
    if (context?.report?.kind === 'gdp' && context.report.estimate !== row.gdpEstimate) delete context.report
    if (context?.jobsDay !== undefined && !validJobsDay(context.jobsDay, context.report)) delete context.jobsDay
    if (context?.cpiAtRelease !== undefined && !validCpiAtRelease(context.cpiAtRelease, context.report)) delete context.cpiAtRelease
  }
  return parsed as MacroSeriesSnapshot
}

export async function getMacroEventSnapshot(
  assetPath: string,
  signal?: AbortSignal,
): Promise<MacroEventSnapshot> {
  if (!assetPath.startsWith('/macro/assets/')) {
    throw new Error('Invalid Macro event asset path.')
  }
  const res = await fetch(assetPath, {
    signal,
    headers: { Accept: 'application/json' },
  })
  if (!res.ok) {
    throw new Error(`Macro event snapshot unavailable (HTTP ${String(res.status)})`)
  }
  const parsed = (await parseJsonNonHtml(res, 'Macro event snapshot')) as Partial<MacroEventSnapshot> | null
  if (
    parsed?.schemaVersion !== 1 ||
    typeof parsed.publicationId !== 'string' ||
    !parsed.event ||
    !parsed.catalyst
  ) {
    throw new Error('Macro event snapshot failed validation.')
  }
  const { event } = parsed
  if (parsed.archivedSessionMetrics !== undefined && !validBojSession(parsed.archivedSessionMetrics, event)) {
    delete parsed.archivedSessionMetrics
  }
  if (!['fomc', 'ecb', 'boj'].includes(event.catalyst) || typeof event.projectionsScheduled !== 'boolean') delete event.projectionsScheduled
  if (parsed.bojPrior !== undefined && (event.catalyst !== 'boj' ||
      !validBojPrior(parsed.bojPrior, event.effectiveAt ?? event.sessionWindow?.startAt ?? '', parsed.asOf ?? ''))) delete parsed.bojPrior
  if (parsed.ecbPrior !== undefined && (event.catalyst !== 'ecb' ||
      !validEcbPrior(parsed.ecbPrior, event.effectiveAt ?? '', parsed.asOf ?? ''))) delete parsed.ecbPrior
  if (parsed.fomcPrior !== undefined && (event.catalyst !== 'fomc' ||
      !validFomcPrior(parsed.fomcPrior, event.effectiveAt ?? '', parsed.asOf ?? ''))) delete parsed.fomcPrior
  if (event.values.report !== undefined && reportIssue(event.values.report, {
    catalyst: event.catalyst, referencePeriod: event.referencePeriod, effectiveAt: event.effectiveAt,
    actual: event.values.firstActual?.scaledInt ?? null, asOf: parsed.asOf ?? '',
  })) delete event.values.report
  if (parsed.companion !== undefined && (!validCompanion(parsed.companion, event) ||
      (event.catalyst === 'gdp' && parsed.companion.slug !== event.sharedWindowSlug))) delete parsed.companion
  if (isBeaReport(event.values.report) && !matchesBeaEvent(event.values.report, event)) delete event.values.report
  if (event.values.report?.kind === 'fomc' && (event.values.report.previousUpper !== event.values.previousAsKnown?.scaledInt ||
      (event.projectionsScheduled !== undefined && event.projectionsScheduled !== !!event.values.report.projections))) delete event.values.report
  if (event.values.report?.kind === 'boj') {
    const r = event.values.report
    if (!matchesBojEvent(r, event)) delete event.values.report
    const statement = parsed.bojPrior?.statement
    if (statement && (r.previous.sourceUrl !== statement.sourceUrl || r.previous.publishedAt !== statement.publishedAt)) {
      delete parsed.bojPrior
    }
  }
  if (event.values.report?.kind === 'ecb') {
    const r = event.values.report
    if (!matchesEcbEvent(r, event)) delete event.values.report
    const statement = parsed.ecbPrior?.statement
    if (statement && (r.previous.sourceUrl !== statement.sourceUrl || r.previous.publishedAt !== statement.publishedAt)) {
      delete parsed.ecbPrior
    }
  }
  if (parsed.jobsDay !== undefined && !validJobsDay(parsed.jobsDay, event.values.report)) delete parsed.jobsDay
  if (parsed.cpiAtRelease !== undefined && !validCpiAtRelease(parsed.cpiAtRelease, event.values.report)) delete parsed.cpiAtRelease
  return parsed as MacroEventSnapshot
}

export async function getMacroEventWindow(
  slug: string,
  signal?: AbortSignal,
  windowPart: MacroWindowPart = 'decision',
): Promise<MacroLiveWindowResponse> {
  const suffix = windowPart === 'press_conference' ? '?window=press_conference' : ''
  const res = await fetch(
    `/api/insights/v1/macro/events/${encodeURIComponent(slug)}/window${suffix}`,
    {
      signal,
      cache: 'no-store',
      headers: { Accept: 'application/json' },
    },
  )
  if (!res.ok) {
    throw new Error(`Macro price window unavailable (HTTP ${String(res.status)})`)
  }
  const parsed = (await parseJsonNonHtml(res, 'Macro window')) as Partial<MacroLiveWindowResponse> | null
  if (
    parsed?.data?.slug !== slug ||
    !Array.isArray(parsed.data.finalizedMinutes)
  ) {
    throw new Error('Macro window payload failed validation.')
  }
  return parsed as MacroLiveWindowResponse
}

export function usePageVisibility(): boolean {
  const [visible, setVisible] = useState(() =>
    typeof document === 'undefined' ? true : document.visibilityState !== 'hidden',
  )

  useEffect(() => {
    if (typeof document === 'undefined') return
    const handleVisibility = () => {
      setVisible(document.visibilityState !== 'hidden')
    }
    document.addEventListener('visibilitychange', handleVisibility)
    return () => {
      document.removeEventListener('visibilitychange', handleVisibility)
    }
  }, [])

  return visible
}

export function computeManifestPollIntervalMs(
  manifest: MacroManifest | undefined,
  nowMs: number,
  isVisible: boolean,
): number | false {
  if (!isVisible) return false
  if (!manifest) return MANIFEST_NORMAL_POLL_MS
  for (const ev of manifest.events) {
    if (!ev.effectiveAt || ev.schedulingStatus === 'cancelled' || ev.schedulingStatus === 'delayed') {
      continue
    }
    const tMs = Date.parse(ev.effectiveAt)
    if (!Number.isFinite(tMs)) continue
    const postMs = (ev.windowPostMinutes === 90 ? 90 : 60) * 60_000
    const backoffMs = postMs + 30 * 60_000
    const inLiveWindow = nowMs >= tMs - LIVE_PRE_MS && nowMs < tMs + postMs
    const awaitingActual =
      !ev.hasFirstActual && nowMs >= tMs && nowMs < tMs + backoffMs
    if (inLiveWindow || awaitingActual) {
      return MANIFEST_ACTIVE_POLL_MS
    }
  }
  return MANIFEST_NORMAL_POLL_MS
}

export interface PrimaryMacroEventSelection {
  kind: 'live' | 'upcoming' | 'replay'
  event: MacroManifestEventSummary
}

function parseEventEffectiveMs(ev: MacroManifestEventSummary): number {
  const iso = ev.effectiveAt ?? ev.sessionWindow?.startAt ?? ev.originalScheduledAt
  const parsed = Date.parse(iso)
  return Number.isFinite(parsed) ? parsed : 0
}

/**
 * Selects the headline Macro event: live event takes precedence over next scheduled
 * countdown; if no confirmed upcoming release exists, falls back to latest replay.
 */
export function selectPrimaryMacroEvent(
  manifest: MacroManifest | undefined,
  nowMs: number,
  eventsOverride?: readonly MacroManifestEventSummary[],
): PrimaryMacroEventSelection | null {
  const sourceEvents = eventsOverride ?? manifest?.events ?? []
  if (!manifest?.features.enabled || sourceEvents.length === 0) return null

  const activeEvents = sourceEvents.filter((ev) => ev.schedulingStatus !== 'cancelled')

  // 1. Live window takes highest precedence (confirmed minute window or unscheduled session window)
  const liveEvent = activeEvents
    .filter((ev) => {
      if (ev.schedulingStatus === 'delayed') return false
      if (ev.effectiveAt) {
        const t = Date.parse(ev.effectiveAt)
        const postMs = (ev.windowPostMinutes === 90 ? 90 : 60) * 60_000
        return Number.isFinite(t) && nowMs >= t - LIVE_PRE_MS && nowMs < t + postMs
      }
      if (ev.sessionWindow) {
        const start = Date.parse(ev.sessionWindow.startAt)
        const end = Date.parse(ev.sessionWindow.endAt)
        return Number.isFinite(start) && Number.isFinite(end) && nowMs >= start && nowMs < end
      }
      return false
    })
    .sort((a, b) => parseEventEffectiveMs(a) - parseEventEffectiveMs(b))
    .at(0)
  if (liveEvent) return { kind: 'live', event: liveEvent }

  // 2. Next scheduled release (confirmed minute, tentative, or day_only Tokyo session)
  const upcomingEvent = activeEvents
    .filter((ev) => {
      if (ev.schedulingStatus !== 'scheduled' && ev.schedulingStatus !== 'rescheduled') return false
      const t = parseEventEffectiveMs(ev)
      return t > nowMs
    })
    .sort((a, b) => parseEventEffectiveMs(a) - parseEventEffectiveMs(b))
    .at(0)
  if (upcomingEvent) return { kind: 'upcoming', event: upcomingEvent }

  // 3. Fallback to latest replay with price data (or newest past release)
  const latestWithPrice = [...activeEvents]
    .filter((ev) => ev.activeWindowRevision !== null)
    .sort((a, b) => parseEventEffectiveMs(b) - parseEventEffectiveMs(a))
    .at(0)
  if (latestWithPrice) return { kind: 'replay', event: latestWithPrice }

  const latestPast = [...activeEvents]
    .sort((a, b) => parseEventEffectiveMs(b) - parseEventEffectiveMs(a))
    .at(0)
  return latestPast ? { kind: 'replay', event: latestPast } : null
}

const fallbackQueryClient = new QueryClient({
  defaultOptions: {
    queries: {
      enabled: false,
      retry: false,
    },
  },
})

export const macroManifestOptions = queryOptions({
  queryKey: ['insights', 'macro', 'manifest'],
  queryFn: ({ signal }) => getMacroManifest(signal),
  staleTime: 15_000,
})

function useMacroManifestInternal(enabled: boolean) {
  const queryClient = useContext(QueryClientContext)
  const visible = usePageVisibility()
  return useQuery(
    {
      ...macroManifestOptions,
      enabled: enabled && Boolean(queryClient),
      placeholderData: keepPreviousData,
      refetchOnWindowFocus: true,
      refetchOnReconnect: true,
      refetchInterval: (query) => {
        const data = query.state.data
        const correctedNow = Date.now() + (data?.serverClockOffsetMs ?? 0)
        return computeManifestPollIntervalMs(data?.manifest, correctedNow, visible)
      },
    },
    queryClient ?? fallbackQueryClient,
  )
}

/**
 * Safe hook for Layout/Overview/Macro pages that degrades cleanly if rendered
 * outside a QueryClientProvider (e.g., isolated layout unit tests).
 */
export function useMacroManifest(): {
  data: MacroManifestQueryResult | undefined
  isLoading: boolean
  isError: boolean
  error: Error | null
  isStaleData: boolean
  refetch: () => void
} {
  const query = useMacroManifestInternal(true)
  return {
    data: query.data,
    isLoading: query.isLoading,
    isError: query.isError,
    error: query.error,
    isStaleData: query.isError && query.data !== undefined,
    refetch: () => {
      void query.refetch()
    },
  }
}

export function macroSeriesOptions(manifest: MacroManifest | undefined, catalystKey: MacroCatalystKey | null) {
  const assetPath = catalystKey && manifest ? manifest.seriesAssets[catalystKey] : undefined
  return queryOptions({
    queryKey: ['insights', 'macro', 'series', catalystKey, assetPath],
    queryFn: async ({ signal }) => {
      if (!assetPath) {
        throw new Error('Missing Macro series asset path.')
      }
      const snapshot = await getMacroSeriesSnapshot(assetPath, signal)
      if (snapshot.catalyst.key !== catalystKey) throw new Error('Unexpected Macro series.')
      return snapshot
    },
    enabled: Boolean(catalystKey && assetPath && manifest?.features.enabled),
    staleTime: Infinity,
    refetchOnWindowFocus: false,
  })
}

export function useMacroSeriesSnapshot(catalystKey: MacroCatalystKey | null) {
  const manifestQuery = useMacroManifestInternal(catalystKey !== null)
  const manifest = manifestQuery.data?.manifest
  const seriesQuery = useQuery(macroSeriesOptions(manifest, catalystKey))

  return {
    manifestQuery,
    seriesQuery,
    manifest,
    snapshot: seriesQuery.data,
    serverClockOffsetMs: manifestQuery.data?.serverClockOffsetMs ?? 0,
    isStaleNotice:
      (manifestQuery.isError && manifestQuery.data !== undefined) ||
      (seriesQuery.isError && seriesQuery.data !== undefined),
  }
}

export function macroEventOptions(slug: string | null, assetPath: string | undefined) {
  return queryOptions({
    queryKey: ['insights', 'macro', 'event', slug, assetPath],
    queryFn: async ({ signal }) => {
      if (!assetPath) {
        throw new Error('Missing Macro event asset path.')
      }
      const snapshot = await getMacroEventSnapshot(assetPath, signal)
      if (snapshot.event.slug !== slug) throw new Error('Unexpected Macro event.')
      return snapshot
    },
    staleTime: Infinity,
    refetchOnWindowFocus: false,
  })
}

export function useMacroEventSnapshot(slug: string | null) {
  const manifestQuery = useMacroManifestInternal(slug !== null)
  const manifest = manifestQuery.data?.manifest
  const eventSummary =
    slug && manifest ? manifest.events.find((item) => item.slug === slug) : undefined
  const assetPath = eventSummary?.assetPath

  const eventQuery = useQuery({
    ...macroEventOptions(slug, assetPath),
    enabled: Boolean(slug && assetPath && manifest?.features.enabled),
    placeholderData: keepPreviousData,
  })

  return {
    manifestQuery,
    eventQuery,
    manifest,
    eventSummary,
    snapshot: eventQuery.data,
    serverClockOffsetMs: manifestQuery.data?.serverClockOffsetMs ?? 0,
    isStaleNotice:
      (manifestQuery.isError && manifestQuery.data !== undefined) ||
      (eventQuery.isError && eventQuery.data !== undefined),
  }
}

export function computeLiveWindowPollIntervalMs(options: {
  effectiveAt: string | null
  isArchived: boolean
  liveEnabled: boolean
  nowMs: number
  isVisible: boolean
  return60mComplete: boolean
  windowPostMinutes?: 60 | 90
}): { intervalMs: number | false; manualRefreshOnly: boolean } {
  if (!options.isVisible || options.isArchived || !options.liveEnabled || !options.effectiveAt) {
    return { intervalMs: false, manualRefreshOnly: false }
  }
  const tMs = Date.parse(options.effectiveAt)
  if (!Number.isFinite(tMs)) {
    return { intervalMs: false, manualRefreshOnly: false }
  }
  const postMs = (options.windowPostMinutes === 90 ? 90 : 60) * 60_000
  const backoffMs = postMs + 30 * 60_000
  if (options.nowMs < tMs - LIVE_PRE_MS) {
    return { intervalMs: false, manualRefreshOnly: false }
  }
  if (options.nowMs < tMs + postMs) {
    return { intervalMs: LIVE_WINDOW_POLL_MS, manualRefreshOnly: false }
  }
  if (options.return60mComplete) {
    return { intervalMs: false, manualRefreshOnly: false }
  }
  if (options.nowMs < tMs + backoffMs) {
    return { intervalMs: FINALIZING_POLL_MS, manualRefreshOnly: false }
  }
  return { intervalMs: false, manualRefreshOnly: true }
}

export function useMacroEventWindow(
  slug: string | null,
  options: {
    effectiveAt: string | null
    isArchived: boolean
    liveEnabled: boolean
    serverClockOffsetMs: number
    return60mComplete: boolean
    windowPostMinutes?: 60 | 90
    windowPart?: MacroWindowPart
    nowMs?: number
  },
) {
  const visible = usePageVisibility()
  const [fallbackNowMs] = useState(() => Date.now())
  const nowMs = options.nowMs ?? fallbackNowMs + options.serverClockOffsetMs
  const tMs = options.effectiveAt ? Date.parse(options.effectiveAt) : Number.NaN
  const windowPart: MacroWindowPart = options.windowPart ?? 'decision'
  const shouldFetch =
    Boolean(slug) &&
    !options.isArchived &&
    options.liveEnabled &&
    Number.isFinite(tMs) &&
    nowMs >= tMs - LIVE_PRE_MS

  const pollPlan = computeLiveWindowPollIntervalMs({
    effectiveAt: options.effectiveAt,
    isArchived: options.isArchived,
    liveEnabled: options.liveEnabled,
    nowMs,
    isVisible: visible,
    return60mComplete: options.return60mComplete,
    windowPostMinutes: options.windowPostMinutes,
  })

  const query = useQuery({
    queryKey: ['insights', 'macro', 'window', slug, windowPart],
    queryFn: ({ signal }) => {
      if (!slug) {
        throw new Error('Missing Macro event slug.')
      }
      return getMacroEventWindow(slug, signal, windowPart)
    },
    enabled: shouldFetch,
    staleTime: 2_000,
    placeholderData: keepPreviousData,
    refetchOnWindowFocus: true,
    refetchOnReconnect: true,
    refetchInterval: () => {
      const currentNow = Date.now() + options.serverClockOffsetMs
      return computeLiveWindowPollIntervalMs({
        effectiveAt: options.effectiveAt,
        isArchived: options.isArchived,
        liveEnabled: options.liveEnabled,
        nowMs: currentNow,
        isVisible: visible,
        return60mComplete: options.return60mComplete,
        windowPostMinutes: options.windowPostMinutes,
      }).intervalMs
    },
  })

  return {
    ...query,
    manualRefreshOnly: pollPlan.manualRefreshOnly,
    shouldFetch,
  }
}
