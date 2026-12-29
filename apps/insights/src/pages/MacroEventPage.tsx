import { useEffect, useLayoutEffect, useMemo, useState } from 'react'
import { Link, useSearchParams } from 'react-router-dom'
import { useMacroEventSnapshot, useMacroEventWindow } from '../api/macro'
import { ShareCardModal } from '../components/ShareCardModal'
import { ErrorState, LoadingState, Panel } from '../components/ui'
import { useProtocolContext } from '../hooks/useProtocolContext'
import { EventHeader, EventNavigation, EventSources } from '../macro/EventHeader'
import { EventPlaybook, SessionPlaybook } from '../macro/desk/EventPlaybook'
import { InsideRelease } from '../macro/desk/InsideRelease'
import { changeParams } from '../macro/desk/selection'
import type { MacroEventSnapshot, MacroManifest } from '../macro/types'
import { macroShareOptions } from '../macro/shareStories'
import { buildMacroEventViewModel } from '../macro/viewModel'
import { resolveMacroTradeCta, resolvePerpsChain } from '../utils/chain'
import { formatUtc, formatUtcWithSeconds } from '../utils/format'
import '../macro/desk/desk.css'
import '../macro/desk/playbook.css'

export interface MacroEventPageProps { slug: string }

function priceTime(seconds: number) {
  return formatUtcWithSeconds(new Date(seconds * 1000).toISOString())
}

function ReleaseDetail({ snapshot, manifest, offset, stale }: {
  snapshot: MacroEventSnapshot
  manifest: MacroManifest
  offset: number
  stale: boolean
}) {
  const { chainId } = useProtocolContext()
  const { catalyst, event, archivedMetrics } = snapshot
  const [params, setParams] = useSearchParams()
  const setPart = (part: string) => {
    setParams(changeParams(params, { window: part === 'decision' ? null : part }), { replace: true })
  }
  const [clock, setClock] = useState(() => Date.now())
  const nowMs = clock + offset
  const session = !event.effectiveAt && event.timingPrecision === 'day_only'
  const suspended = event.schedulingStatus === 'delayed' || event.schedulingStatus === 'cancelled'
  const liveEnabled = manifest.features.liveEnabled && event.liveEnabled && !suspended
  const end = catalyst.windowPostMinutes ?? 60
  const priceSlug = snapshot.companion?.catalyst === 'pce' ? snapshot.companion.slug : event.slug
  const prices = useMacroEventWindow(priceSlug, {
    effectiveAt: event.effectiveAt,
    isArchived: !!snapshot.archivedWindow,
    liveEnabled,
    serverClockOffsetMs: offset,
    return60mComplete: !!(end === 90 ? archivedMetrics?.return90m?.complete : archivedMetrics?.return60m.complete),
    windowPostMinutes: end,
    nowMs,
  })
  // Timed releases have a countdown for exact phase changes. Also advance
  // day-only sessions and manual-refresh states that don't have a timer.
  useEffect(() => {
    if (snapshot.archivedWindow || suspended) return
    const timer = window.setInterval(() => { setClock(Date.now()); }, 30_000)
    return () => { window.clearInterval(timer); }
  }, [snapshot.archivedWindow, suspended])

  const vm = useMemo(() => buildMacroEventViewModel({
    snapshot,
    liveWindow: prices.data?.data.slug === priceSlug && prices.shouldFetch ? prices.data.data : null,
    nowMs,
    exportsEnabled: manifest.features.exportsEnabled,
  }), [snapshot, prices.data, prices.shouldFetch, priceSlug, nowMs, manifest.features.exportsEnabled])

  const origin = typeof window !== 'undefined' && window.location.origin.startsWith('http')
    ? window.location.origin : 'https://insights.plether.com'
  const requestedCard = params.get('card')
  const options = useMemo(() => macroShareOptions(vm, snapshot, resolvePerpsChain(chainId).name, origin, requestedCard),
    [chainId, origin, snapshot, vm, requestedCard])
  const trade = resolveMacroTradeCta({ confirmedChainId: chainId, manifestNetwork: snapshot.network, macroTag: catalyst.key })
  const next = manifest.events.find(item => item.slug === snapshot.nextEventSlug)
  const press = params.get('window') === 'press_conference' && snapshot.archivedPressConferenceMetrics
    ? snapshot.archivedPressConferenceWindow : null
  const tokyo = params.get('window') === 'tokyo' ? snapshot.archivedSessionMetrics : undefined
  const part = press ? 'press_conference' : tokyo ? 'tokyo' : 'decision'
  const metrics = press ? snapshot.archivedPressConferenceMetrics : tokyo ?? vm.metrics
  const latest = press ? press.candles.at(-1)?.timestamp : tokyo ? tokyo.points.at(-1)?.timestamp : vm.newestBucketStartSec
  const finalized = press ? press.finalizedThrough : tokyo ? tokyo.points.at(-1)?.endTimestamp : vm.finalizedThroughSec
  const archivedWithoutPrices = vm.phase === 'recap' && !liveEnabled && !vm.metrics && !suspended
  const outage = prices.shouldFetch && prices.isError
  const unavailable = vm.isLiveWindow && (!prices.shouldFetch || outage)
  const historyOnly = vm.phase === 'upcoming' || suspended || archivedWithoutPrices || (!vm.metrics && (outage || unavailable))
  const disabledReason = vm.exportDisabledReason ?? (outage ? 'Live prices are unavailable.' : null)
  const share = (
    <ShareCardModal cards={options} initialCardId={requestedCard ?? undefined}
      shareUrl={origin + vm.canonicalPath} disabledReason={disabledReason} />
  )

  return (
    <div className="macro-desk">
      <EventNavigation snapshot={snapshot} next={next} share={share} />
      <article className="md-playbook" data-insights-filter="macro_view" aria-label={{
        upcoming: 'Upcoming release playbook', live_waiting: 'Live waiting for release',
        live_reaction: 'Live release reaction', recap: 'Release replay recap',
      }[vm.phase]}>
        <EventHeader snapshot={snapshot} vm={vm} offset={offset} unavailable={unavailable}
          onBoundary={time => { setClock(time - offset); }} />
        <div className="md-live-notices" role="status">
          {stale && <p>Refresh failed. Showing the last verified Macro snapshot.</p>}
          {vm.isPriceStale && <p><strong>Price delayed.</strong> {latest != null && 'Latest bucket started ' + priceTime(latest) + '.'}</p>}
          {vm.awaitingOfficialResult && !archivedWithoutPrices && <p><strong>Awaiting official result.</strong></p>}
          {vm.finalizingPrices && prices.shouldFetch && !outage && <p><strong>Finalizing prices.</strong> Waiting for complete minute candles.</p>}
          {unavailable && !outage && <p>Live PLXY tracking is unavailable for this release.</p>}
          {outage && <p>Live price stream temporarily unavailable. The historical playbook remains available.</p>}
          {(outage || (prices.manualRefreshOnly && vm.finalizingPrices)) && (
            <button type="button" className="md-btn" onClick={() => void prices.refetch()}>Refresh prices</button>
          )}
        </div>
        <InsideRelease snapshot={snapshot} vm={vm} />
        {archivedWithoutPrices && snapshot.cohort.eligiblePriceCount > 0 && (
          <p className="md-takeaway">No PLXY window is available for this release. The comparison uses earlier releases only.</p>
        )}
        {(session || !!snapshot.archivedSessionMetrics || !!snapshot.archivedPressConferenceMetrics) && (
          <SessionPlaybook snapshot={snapshot} vm={vm} manifest={manifest} part={part} setPart={setPart} />
        )}
        {!session && part === 'decision' && <EventPlaybook snapshot={snapshot} vm={vm} historyOnly={historyOnly} />}
        <EventSources snapshot={snapshot} />
      </article>
      <footer className="md-publication">
        <span title={vm.publicationId}>PLXY · {metrics?.evidenceLabel ?? manifest.expectedBasket.seriesId} · As of {formatUtc(vm.asOfIso)}</span>
        <Link className="action-target" to="/macro/methodology">Methodology &amp; formulas</Link>
        {trade && <a className="md-link action-target" href={trade.href} target="_blank" rel="noopener noreferrer">{trade.label} ↗</a>}
      </footer>
      {metrics && (
        <aside className="md-note" aria-label="Evidence provenance and notes">
          {metrics.evidenceDisclosure && <p>{metrics.evidenceDisclosure}</p>}
          {latest != null && <>Latest bucket start {priceTime(latest)} </>}
          {finalized != null && <>· Finalized through {priceTime(finalized)}</>}
        </aside>
      )}
    </div>
  )
}

export function MacroEventPage({ slug }: MacroEventPageProps) {
  const { manifest, snapshot, manifestQuery, eventQuery, serverClockOffsetMs, isStaleNotice } = useMacroEventSnapshot(slug)
  useLayoutEffect(() => {
    if (window.scrollY > 0) window.scrollTo({ top: 0, behavior: 'instant' })
  }, [slug])
  if (snapshot?.event.slug !== slug && (manifestQuery.isError || eventQuery.isError)) {
    return (
      <ErrorState title="Unable to load Macro event" message={eventQuery.error?.message ?? manifestQuery.error?.message}
        onRetry={() => {
          void manifestQuery.refetch()
          void eventQuery.refetch()
        }} />
    )
  }
  if (!manifest || snapshot?.event.slug !== slug) return <Panel><LoadingState rows={5} /></Panel>
  return (
    <ReleaseDetail key={slug} snapshot={snapshot} manifest={manifest} offset={serverClockOffsetMs} stale={isStaleNotice} />
  )
}
