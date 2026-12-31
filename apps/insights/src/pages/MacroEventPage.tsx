import { type Messages, useMessages } from '../i18n/macro'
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
import '../macro/desk/desk.css'
import '../macro/desk/playbook.css'

export interface MacroEventPageProps { slug: string }

function priceTime(i18n: Messages, seconds: number) {
  return i18n.fmt.formatUtcWithSeconds(new Date(seconds * 1000).toISOString())
}

function ReleaseDetail({
  snapshot,
  manifest,
  offset,
  stale,
}: {
  snapshot: MacroEventSnapshot
  manifest: MacroManifest
  offset: number
  stale: boolean
}) {
  const i18n = useMessages()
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
    const timer = window.setInterval(() => {
      setClock(Date.now())
    }, 30_000)
    return () => {
      window.clearInterval(timer)
    }
  }, [snapshot.archivedWindow, suspended])

  const vm = useMemo(
    () =>
      buildMacroEventViewModel({
        snapshot,
        liveWindow: prices.data?.data.slug === priceSlug && prices.shouldFetch ? prices.data.data : null,
        nowMs,
        exportsEnabled: manifest.features.exportsEnabled,
      }),
    [snapshot, prices.data, prices.shouldFetch, priceSlug, nowMs, manifest.features.exportsEnabled],
  )

  const origin =
    typeof window !== 'undefined' && window.location.origin.startsWith('http')
      ? window.location.origin
      : 'https://insights.plether.com'
  const requestedCard = params.get('card')
  const options = useMemo(
    () => macroShareOptions(vm, snapshot, resolvePerpsChain(chainId).name, origin, requestedCard),
    [chainId, origin, snapshot, vm, requestedCard],
  )
  const trade = resolveMacroTradeCta({ confirmedChainId: chainId, manifestNetwork: snapshot.network, macroTag: catalyst.key })
  const next = manifest.events.find(item => item.slug === snapshot.nextEventSlug)
  const press =
    params.get('window') === 'press_conference' && snapshot.archivedPressConferenceMetrics
      ? snapshot.archivedPressConferenceWindow
      : null
  const tokyo = params.get('window') === 'tokyo' ? snapshot.archivedSessionMetrics : undefined
  const part = press ? 'press_conference' : tokyo ? 'tokyo' : 'decision'
  const metrics = press ? snapshot.archivedPressConferenceMetrics : (tokyo ?? vm.metrics)
  const latest = press ? press.candles.at(-1)?.timestamp : tokyo ? tokyo.points.at(-1)?.timestamp : vm.newestBucketStartSec
  const finalized = press ? press.finalizedThrough : tokyo ? tokyo.points.at(-1)?.endTimestamp : vm.finalizedThroughSec
  const archivedWithoutPrices = vm.phase === 'recap' && !liveEnabled && !vm.metrics && !suspended
  const outage = prices.shouldFetch && prices.isError
  const unavailable = vm.isLiveWindow && (!prices.shouldFetch || outage)
  const historyOnly = vm.phase === 'upcoming' || suspended || archivedWithoutPrices || (!vm.metrics && (outage || unavailable))
  const disabledReason = vm.exportDisabledReason
    ? i18n.t(`macro.export.${vm.exportDisabledReason}`)
    : outage ? i18n.t('macro.livePricesAreUnavailable') : null
  const share = (
    <ShareCardModal
      cards={options}
      macroMessages={i18n}
      initialCardId={requestedCard ?? undefined}
      shareUrl={origin + vm.canonicalPath}
      disabledReason={disabledReason}
    />
  )

  return (
    <div className="macro-desk">
      <EventNavigation snapshot={snapshot} next={next} share={share} />
      <article
        className="md-playbook"
        data-insights-filter="macro_view"
        aria-label={
          {
            upcoming: i18n.t('macro.upcomingReleasePlaybook'),
            live_waiting: i18n.t('macro.liveWaitingForRelease'),
            live_reaction: i18n.t('macro.liveReleaseReaction'),
            recap: i18n.t('macro.releaseReplayRecap'),
          }[vm.phase]
        }
      >
        <EventHeader
          snapshot={snapshot}
          vm={vm}
          offset={offset}
          unavailable={unavailable}
          onBoundary={time => {
            setClock(time - offset)
          }}
        />
        <div className="md-live-notices" role="status">
          {stale && <p>{i18n.t('macro.refreshFailedShowingTheLastVerified')}</p>}
          {vm.isPriceStale && (
            <p>
              <strong>{i18n.t('macro.priceDelayed')}</strong>{' '}
              {latest != null && i18n.t('macro.latestBucketStarted', { priceTime: priceTime(i18n, latest) })}
            </p>
          )}
          {vm.awaitingOfficialResult && !archivedWithoutPrices && (
            <p>
              <strong>{i18n.t('macro.awaitingOfficialResult')}</strong>
            </p>
          )}
          {vm.finalizingPrices && prices.shouldFetch && !outage && (
            <p>
              {i18n.rich('macro.waitingForCompleteMinuteCandles', {
                strong: <strong>{i18n.t('macro.finalizingPrices')}</strong>,
              })}
            </p>
          )}
          {unavailable && !outage && <p>{i18n.t('macro.livePlxyTrackingIsUnavailableFor')}</p>}
          {outage && <p>{i18n.t('macro.livePriceStreamTemporarilyUnavailableThe')}</p>}
          {(outage || (prices.manualRefreshOnly && vm.finalizingPrices)) && (
            <button type="button" className="md-btn" onClick={() => void prices.refetch()}>
              {i18n.t('macro.refreshPrices')}
            </button>
          )}
        </div>
        <InsideRelease snapshot={snapshot} vm={vm} />
        {archivedWithoutPrices && snapshot.cohort.eligiblePriceCount > 0 && (
          <p className="md-takeaway">{i18n.t('macro.noPlxyWindowIsAvailableFor')}</p>
        )}
        {(session || !!snapshot.archivedSessionMetrics || !!snapshot.archivedPressConferenceMetrics) && (
          <SessionPlaybook snapshot={snapshot} vm={vm} manifest={manifest} part={part} setPart={setPart} />
        )}
        {!session && part === 'decision' && <EventPlaybook snapshot={snapshot} vm={vm} historyOnly={historyOnly} />}
        <EventSources snapshot={snapshot} />
      </article>
      <footer className="md-publication">
        <span title={vm.publicationId}>
          {i18n.t('macro.plxyEvidencelabelAsOfAsofiso', {
            evidenceLabel: metrics ? i18n.evidence(metrics) : manifest.expectedBasket.seriesId,
            asOfIso: i18n.fmt.formatUtc(vm.asOfIso),
          })}
        </span>
        <Link className="action-target" to="/macro/methodology">{i18n.t('macro.methodologyFormulas')}</Link>
        {trade && (
          <a className="md-link action-target" href={trade.href} target="_blank" rel="noopener noreferrer">
            {i18n.tradeLabel(trade.isTestnet)} ↗
          </a>
        )}
      </footer>
      {metrics && (
        <aside className="md-note" aria-label={i18n.t('macro.evidenceProvenanceAndNotes')}>
          {metrics.evidenceDisclosure && <p>{i18n.disclosure(metrics)}</p>}
          {latest != null && <>{i18n.t('macro.latestBucketStart', { priceTime: priceTime(i18n, latest) })}</>}
          {finalized != null && <>{i18n.t('macro.finalizedThrough', { priceTime: priceTime(i18n, finalized) })}</>}
        </aside>
      )}
    </div>
  )
}

export function MacroEventPage({ slug }: MacroEventPageProps) {
  const i18n = useMessages()
  const { manifest, snapshot, manifestQuery, eventQuery, serverClockOffsetMs, isStaleNotice } = useMacroEventSnapshot(slug)
  useLayoutEffect(() => {
    if (window.scrollY > 0) window.scrollTo({ top: 0, behavior: 'instant' })
  }, [slug])
  if (snapshot?.event.slug !== slug && (manifestQuery.isError || eventQuery.isError)) {
    return (
      <ErrorState title={i18n.t('macro.unableToLoadMacroEvent')} message={i18n.t('macro.requestError')}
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
