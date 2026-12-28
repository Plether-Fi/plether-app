import { useEffect, useLayoutEffect, useMemo, useState } from 'react'
import { Link } from 'react-router-dom'
import { useMacroEventSnapshot, useMacroEventWindow } from '../api/macro'
import { ShareCardModal, type ShareCardOption } from '../components/ShareCardModal'
import { ErrorState, LoadingState, Panel } from '../components/ui'
import { useProtocolContext } from '../hooks/useProtocolContext'
import { EventHeader, EventNavigation, EventSources } from '../macro/EventHeader'
import { EventPlaybook, SessionPlaybook } from '../macro/desk/EventPlaybook'
import type { MacroEventSnapshot, MacroManifest, MacroWindowPart } from '../macro/types'
import {
  buildMacroEventViewModel, buildMacroMatrixCardPayload, buildMacroRecapCardPayload,
  type MacroEventViewModel,
} from '../macro/viewModel'
import { resolveMacroTradeCta, resolvePerpsChain } from '../utils/chain'
import { formatUtc, formatUtcWithSeconds } from '../utils/format'
import '../macro/desk/desk.css'
import '../macro/desk/playbook.css'

export interface MacroEventPageProps { slug: string }

function shareOptions(vm: MacroEventViewModel, snapshot: MacroEventSnapshot, chain: string, origin: string) {
  const options: ShareCardOption[] = []
  const horizons = [
    ['15m', vm.canExportRecap15m],
    ['60m', vm.canExportRecap60m],
    ['90m', vm.canExportRecap90m],
  ] as const
  for (const [horizon, allowed] of horizons) {
    if (!allowed) continue
    const data = buildMacroRecapCardPayload(vm, horizon, chain, origin)
    if (data) options.push({
      id: 'recap-' + horizon + '-r' + String(vm.contentRevision),
      label: '+' + horizon + (data.priceOnly ? ' Price-Only' : horizon === '15m' ? ' Snapshot' : ' Recap'),
      data,
    })
  }
  if (vm.canExportMatrix || options.length === 0) {
    const data = buildMacroMatrixCardPayload(vm, snapshot, chain, origin)
    options.push({
      id: 'matrix-r' + String(vm.contentRevision),
      label: data.scheduleOnly ? 'Release time' : 'Typical move',
      data,
    })
  }
  return options
}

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
  const [part, setPart] = useState<MacroWindowPart>('decision')
  const [clock, setClock] = useState(() => Date.now())
  const nowMs = clock + offset
  const session = !event.effectiveAt && event.timingPrecision === 'day_only'
  const suspended = event.schedulingStatus === 'delayed' || event.schedulingStatus === 'cancelled'
  const liveEnabled = manifest.features.liveEnabled && event.liveEnabled && !suspended
  const end = catalyst.windowPostMinutes ?? 60
  const prices = useMacroEventWindow(event.slug, {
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
    liveWindow: prices.data?.data.slug === event.slug && prices.shouldFetch ? prices.data.data : null,
    nowMs,
    exportsEnabled: manifest.features.exportsEnabled,
  }), [snapshot, prices.data, prices.shouldFetch, event.slug, nowMs, manifest.features.exportsEnabled])

  const origin = typeof window !== 'undefined' && window.location.origin.startsWith('http')
    ? window.location.origin : 'https://insights.plether.com'
  const options = useMemo(() => shareOptions(vm, snapshot, resolvePerpsChain(chainId).name, origin),
    [chainId, origin, snapshot, vm])
  const trade = resolveMacroTradeCta({ confirmedChainId: chainId, manifestNetwork: snapshot.network, macroTag: catalyst.key })
  const next = manifest.events.find(item => item.slug === snapshot.nextEventSlug)
  const press = part === 'press_conference' ? snapshot.archivedPressConferenceWindow : null
  const metrics = press ? snapshot.archivedPressConferenceMetrics : vm.metrics
  const latest = press ? press.candles.at(-1)?.timestamp : vm.newestBucketStartSec
  const finalized = press ? press.finalizedThrough : vm.finalizedThroughSec
  const archivedWithoutPrices = vm.phase === 'recap' && !liveEnabled && !vm.metrics && !suspended
  const outage = prices.shouldFetch && prices.isError
  const unavailable = vm.isLiveWindow && (!prices.shouldFetch || outage)
  const historyOnly = vm.phase === 'upcoming' || suspended || archivedWithoutPrices || (!vm.metrics && (outage || unavailable))
  const disabledReason = vm.exportDisabledReason ?? (outage ? 'Live prices are unavailable.' : null)
  const share = (
    <ShareCardModal cards={options} initialCardId={options.at(-1)?.id} triggerLabel="Share" triggerVariant="secondary"
      shareUrl={origin + vm.canonicalPath} disabledReason={disabledReason} />
  )

  return (
    <div className="macro-desk">
      <EventNavigation snapshot={snapshot} next={next} share={share} />
      <article className="md-playbook" aria-label={{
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
        {archivedWithoutPrices && snapshot.cohort.eligiblePriceCount > 0 && (
          <p className="md-takeaway">No PLXY window is available for this release. The comparison uses earlier releases only.</p>
        )}
        {session ? (
          <SessionPlaybook snapshot={snapshot} vm={vm} manifest={manifest} part={part} setPart={setPart} />
        ) : <EventPlaybook snapshot={snapshot} vm={vm} historyOnly={historyOnly} />}
        <EventSources snapshot={snapshot} />
      </article>
      <footer className="md-publication">
        <span title={vm.publicationId}>PLXY · {metrics?.evidenceLabel ?? manifest.expectedBasket.seriesId} · As of {formatUtc(vm.asOfIso)}</span>
        <Link to="/macro/methodology">Methodology &amp; formulas</Link>
        {trade && <a className="md-link" href={trade.href} target="_blank" rel="noopener noreferrer">{trade.label} ↗</a>}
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
