import { useMemo, useState } from 'react'
import { Link } from 'react-router-dom'
import { useMacroEventSnapshot, useMacroEventWindow } from '../api/macro'
import { BreadcrumbActionLink, PageBreadcrumbBar } from '../components/PageBreadcrumbBar'
import { ShareCardModal, type ShareCardOption } from '../components/ShareCardModal'
import { ErrorState, LoadingState, Panel } from '../components/ui'
import { useProtocolContext } from '../hooks/useProtocolContext'
import { EventHeader } from '../macro/EventHeader'
import { EvidenceNote } from '../macro/EvidenceNote'
import { LeverageScaleStrip } from '../macro/LeverageScaleStrip'
import {
  buildCohortComparisonFromRows,
  formatReferencePeriod,
  formatSignedPct,
  formatUnsignedPct,
} from '../macro/math.ts'
import { ReactionChart } from '../macro/ReactionChart'
import { ReleaseTable } from '../macro/ReleaseTable'
import { ScenarioMatrix } from '../macro/ScenarioMatrix'
import { StatementPresserRecapCallout } from '../macro/StatementPresserCard'
import type {
  MacroEventMarker,
  MacroHorizon,
  MacroPolicyAction,
  MacroSeriesReleaseRow,
  MacroSurpriseDirection,
  MacroWindowPart,
} from '../macro/types.ts'
import {
  buildMacroEventViewModel,
  buildMacroMatrixCardPayload,
  buildMacroRecapCardPayload,
} from '../macro/viewModel.ts'
import { resolvePerpsChain } from '../utils/chain'

export interface MacroEventPageProps {
  slug: string
}

function PeerMiniChartCard({
  peer,
  windowPostMinutes = 60,
}: {
  peer: MacroSeriesReleaseRow
  windowPostMinutes?: 60 | 90
}) {
  const spanMinutes = 15 + windowPostMinutes
  const pts = peer.overlayPoints.filter(
    (p): p is { offsetMinutes: number; returnPct: number } =>
      p.returnPct != null && p.offsetMinutes <= windowPostMinutes,
  )
  const vals = pts.map((p) => p.returnPct)
  const minV = Math.min(0, ...(vals.length ? vals : [0]))
  const maxV = Math.max(0, ...(vals.length ? vals : [0]))
  const span = Math.max(maxV - minV, 0.08)
  const pathD = pts
    .map((p, idx) => {
      const x = 6 + ((p.offsetMinutes + 15) / spanMinutes) * 168
      const y = 8 + (1 - (p.returnPct - minV) / span) * 44
      return `${idx === 0 ? 'M' : 'L'}${x.toFixed(1)},${y.toFixed(1)}`
    })
    .join(' ')
  const stroke =
    (peer.return15mPct ?? 0) > 0
      ? '#00ff99'
      : (peer.return15mPct ?? 0) < 0
        ? '#ff572d'
        : '#ffab96'

  return (
    <Link
      to={`/macro/${peer.slug}`}
      className="block border border-brand-border/25 bg-app-bg/55 p-3 transition-colors hover:border-brand-peach"
    >
      <div className="flex items-center justify-between gap-2 font-mono text-[11px]">
        <span className="font-semibold text-content-primary">
          {peer.effectiveAt?.slice(0, 10) ?? peer.slug}
        </span>
        <span
          className={
            (peer.return15mPct ?? 0) > 0
              ? 'font-semibold text-positive'
              : (peer.return15mPct ?? 0) < 0
                ? 'font-semibold text-brand-orange'
                : 'text-content-secondary'
          }
        >
          {formatSignedPct(peer.return15mPct)}
        </span>
      </div>
      {pts.length >= 2 ? (
        <svg viewBox="0 0 180 60" className="mt-2 h-14 w-full" aria-hidden="true">
          <line
            x1={6 + (15 / spanMinutes) * 168}
            y1={4}
            x2={6 + (15 / spanMinutes) * 168}
            y2={56}
            stroke="#f7d977"
            strokeOpacity={0.5}
            strokeDasharray="2 2"
          />
          {windowPostMinutes === 90 ? (
            <line
              x1={6 + (45 / spanMinutes) * 168}
              y1={4}
              x2={6 + (45 / spanMinutes) * 168}
              y2={56}
              stroke="#6ee7ff"
              strokeOpacity={0.45}
              strokeDasharray="2 2"
            />
          ) : null}
          <path d={pathD} fill="none" stroke={stroke} strokeWidth={2} />
        </svg>
      ) : (
        <div className="mt-2 flex h-14 items-center justify-center text-[11px] text-content-tertiary">
          No price window
        </div>
      )}
      <p
        className="mt-1 truncate font-mono text-[10px] text-content-tertiary"
        title={`${peer.surprise.direction === 'unclassified' ? 'Unclassified' : peer.surprise.label} · ${peer.evidenceLabel}`}
      >
        {peer.surprise.direction === 'unclassified' ? 'Unclassified' : peer.surprise.label} ·{' '}
        {peer.evidenceLabel.startsWith('Observed')
          ? 'Observed'
          : peer.evidenceLabel.startsWith('Reconstructed')
            ? 'Reconstructed'
            : peer.evidenceLabel.startsWith('Sampled')
              ? 'Sampled'
              : peer.evidenceLabel}
      </p>
    </Link>
  )
}

export function MacroEventPage({ slug }: MacroEventPageProps) {
  const protocol = useProtocolContext()
  const { manifest, snapshot, manifestQuery, eventQuery, serverClockOffsetMs, isStaleNotice } =
    useMacroEventSnapshot(slug)

  const [phaseClockMs, setPhaseClockMs] = useState(() => Date.now())
  const [selectedDirection, setSelectedDirection] = useState<
    Exclude<MacroSurpriseDirection, 'unclassified'> | null
  >(null)
  const [excludeOverlaps, setExcludeOverlaps] = useState(false)
  const [policyActionFilter, setPolicyActionFilter] = useState<MacroPolicyAction | null>(null)
  const [isolatedPeerSlug, setIsolatedPeerSlug] = useState<string | null>(null)
  const [selectedLeverageHorizon, setSelectedLeverageHorizon] = useState<MacroHorizon>('15m')
  const [activeWindowPart, setActiveWindowPart] = useState<MacroWindowPart>('decision')

  const isArchived = snapshot?.archivedWindow != null
  const liveEnabled = Boolean(manifest?.features.liveEnabled && snapshot?.event.liveEnabled)

  const correctedNowMs = phaseClockMs + serverClockOffsetMs

  const windowQuery = useMacroEventWindow(snapshot?.event.slug ?? null, {
    effectiveAt: snapshot?.event.effectiveAt ?? null,
    isArchived,
    liveEnabled,
    serverClockOffsetMs,
    return60mComplete: Boolean(
      snapshot?.catalyst.windowPostMinutes === 90
        ? snapshot.archivedMetrics?.return90m?.complete
        : snapshot?.archivedMetrics?.return60m.complete,
    ),
    windowPostMinutes: snapshot?.catalyst.windowPostMinutes ?? 60,
    nowMs: correctedNowMs,
  })

  const viewModel = useMemo(() => {
    if (!snapshot) return null
    return buildMacroEventViewModel({
      snapshot,
      liveWindow: windowQuery.data?.data ?? null,
      nowMs: correctedNowMs,
      exportsEnabled: manifest?.features.exportsEnabled ?? true,
    })
  }, [correctedNowMs, manifest?.features.exportsEnabled, snapshot, windowQuery.data])

  const activeCohort = useMemo(() => {
    if (!snapshot) return null
    if (!excludeOverlaps && !policyActionFilter) return snapshot.cohort
    return buildCohortComparisonFromRows(snapshot.catalyst, snapshot.peers, {
      excludeOverlaps,
      policyActionFilter,
      fallbackReferenceDisplayClose: snapshot.cohort.referenceDisplayClose,
    })
  }, [excludeOverlaps, policyActionFilter, snapshot])

  const filteredPeers = useMemo(() => {
    if (!snapshot) return []
    return snapshot.peers.filter((p) => {
      if (excludeOverlaps && p.overlappingReleases.length > 0) return false
      if (policyActionFilter && p.policyAction !== policyActionFilter) return false
      if (selectedDirection && p.surprise.direction !== selectedDirection) return false
      return true
    })
  }, [excludeOverlaps, policyActionFilter, selectedDirection, snapshot])

  const shareCards: ShareCardOption[] = useMemo(() => {
    if (!snapshot || !viewModel) return []
    const chain = resolvePerpsChain(protocol.chainId)
    const origin =
      typeof window !== 'undefined' && window.location.origin.startsWith('http')
        ? window.location.origin
        : 'https://insights.plether.com'
    const options: ShareCardOption[] = []

    if (viewModel.canExportRecap90m) {
      const p90 = buildMacroRecapCardPayload(viewModel, '90m', chain.name, origin)
      if (p90) {
        options.push({
          id: `recap-90m-r${String(viewModel.contentRevision)}`,
          label: p90.priceOnly ? '+90m Price-Only' : '+90m Recap',
          data: p90,
        })
      }
    }
    if (viewModel.canExportRecap60m) {
      const p60 = buildMacroRecapCardPayload(viewModel, '60m', chain.name, origin)
      if (p60) {
        options.push({
          id: `recap-60m-r${String(viewModel.contentRevision)}`,
          label: p60.priceOnly ? '+60m Price-Only' : '+60m Recap',
          data: p60,
        })
      }
    }
    if (viewModel.canExportRecap15m) {
      const p15 = buildMacroRecapCardPayload(viewModel, '15m', chain.name, origin)
      if (p15) {
        options.push({
          id: `recap-15m-r${String(viewModel.contentRevision)}`,
          label: p15.priceOnly ? '+15m Price-Only' : '+15m Snapshot',
          data: p15,
        })
      }
    }
    if (viewModel.canExportMatrix || options.length === 0) {
      const matrix = buildMacroMatrixCardPayload(viewModel, snapshot, chain.name, origin)
      options.push({
        id: `matrix-r${String(viewModel.contentRevision)}`,
        label: matrix.scheduleOnly ? 'Schedule Card' : 'Scenario Matrix',
        data: matrix,
      })
    }
    return options
  }, [protocol.chainId, snapshot, viewModel])

  if ((manifestQuery.isLoading || eventQuery.isLoading) && !snapshot) {
    return (
      <Panel>
        <LoadingState rows={5} />
      </Panel>
    )
  }

  if ((manifestQuery.isError || eventQuery.isError) && !snapshot) {
    return (
      <ErrorState
        title="Unable to load Macro event"
        message={eventQuery.error?.message ?? manifestQuery.error?.message}
        onRetry={() => {
          void manifestQuery.refetch()
          void eventQuery.refetch()
        }}
      />
    )
  }

  if (!snapshot || !viewModel || !manifest || !activeCohort) return null

  const { catalyst, nextEventSlug } = snapshot
  const windowPostMinutes: 60 | 90 = catalyst.windowPostMinutes === 90 ? 90 : 60
  const isCentralBank = catalyst.category === 'central_bank'
  const supportsReversal = catalyst.supportsStatementPresserReversal === true
  const secondaryHorizon: '60m' | '90m' =
    catalyst.secondaryHorizon ?? (windowPostMinutes === 90 ? '90m' : '60m')

  const hasSeparatePresserWindow = snapshot.archivedPressConferenceMetrics != null
  const presserUtcHhMm = snapshot.event.pressConferenceWindow?.scheduledAt.slice(11, 16) ?? null
  const displayMetrics =
    activeWindowPart === 'press_conference' && snapshot.archivedPressConferenceMetrics
      ? snapshot.archivedPressConferenceMetrics
      : viewModel.metrics
  const activePresserWindow =
    activeWindowPart === 'press_conference' ? (snapshot.archivedPressConferenceWindow ?? null) : null
  const activeEvidenceLabel = activePresserWindow && displayMetrics ? displayMetrics.evidenceLabel : viewModel.evidenceLabel
  const activeEvidenceDisclosure = activePresserWindow && displayMetrics ? displayMetrics.evidenceDisclosure : viewModel.evidenceDisclosure
  const activeNewestBucketStartSec = activePresserWindow
    ? (activePresserWindow.candles.at(-1)?.timestamp ?? null)
    : viewModel.newestBucketStartSec
  const activeFinalizedThroughSec = activePresserWindow
    ? activePresserWindow.finalizedThrough
    : viewModel.finalizedThroughSec

  const hasReference = displayMetrics?.referenceValid === true
  const isUnscheduledRawSession =
    displayMetrics?.mode === 'raw_plxy' ||
    (activeWindowPart === 'decision' &&
      snapshot.event.timingPrecision === 'day_only' &&
      snapshot.event.effectiveAt === null)
  const chartMode =
    isUnscheduledRawSession ||
    viewModel.phase === 'live_waiting' ||
    (viewModel.phase === 'live_reaction' && !hasReference)
      ? 'raw_plxy'
      : 'relative'

  const chartMarkers: MacroEventMarker[] =
    activeWindowPart === 'press_conference'
      ? []
      : snapshot.event.markers && snapshot.event.markers.length > 0
        ? snapshot.event.markers
        : supportsReversal
          ? [{ offsetMinutes: 30, atIso: '', kind: 'press_conference', label: 'Presser (+30m)' }]
          : []

  const verifiedScenarioDirection =
    viewModel.surprise.direction !== 'unclassified' && viewModel.schedulingStatus !== 'delayed'
      ? viewModel.surprise.direction
      : null

  const pageOrigin =
    typeof window !== 'undefined' && window.location.origin.startsWith('http')
      ? window.location.origin
      : 'https://insights.plether.com'
  const canonicalUrl = `${pageOrigin}/macro/${snapshot.event.slug}`

  const shareAction = (
    <ShareCardModal
      cards={shareCards}
      triggerLabel="Share"
      triggerVariant="secondary"
      shareUrl={canonicalUrl}
      disabledReason={viewModel.exportDisabledReason}
    />
  )

  const recentMiniPeers = filteredPeers.slice(0, 6)
  const hasMiniPeerFilter =
    selectedDirection !== null || policyActionFilter !== null || excludeOverlaps
  const miniPeerFilterLabelParts: string[] = []
  if (selectedDirection) miniPeerFilterLabelParts.push(catalyst.surpriseLabels[selectedDirection])
  if (policyActionFilter) miniPeerFilterLabelParts.push(`Decision: ${policyActionFilter.toUpperCase()}`)
  if (excludeOverlaps) miniPeerFilterLabelParts.push('Overlaps excluded')
  const availableLeverageHorizons: MacroHorizon[] = []
  if (displayMetrics?.return15m.returnPct != null) availableLeverageHorizons.push('15m')
  if (displayMetrics?.return60m.returnPct != null) availableLeverageHorizons.push('60m')
  if (displayMetrics?.return90m?.returnPct != null) availableLeverageHorizons.push('90m')

  const effectiveLeverageHorizon: MacroHorizon = availableLeverageHorizons.includes(
    selectedLeverageHorizon,
  )
    ? selectedLeverageHorizon
    : (availableLeverageHorizons.at(0) ?? '15m')

  const activeLeverageScale =
    displayMetrics == null
      ? null
      : effectiveLeverageHorizon === '90m' && displayMetrics.leverage90m
        ? displayMetrics.leverage90m
        : effectiveLeverageHorizon === '60m'
          ? displayMetrics.leverage60m
          : displayMetrics.leverage15m

  const use90mCard = windowPostMinutes === 90 && activeWindowPart === 'decision'
  const secondaryMetric = use90mCard ? (displayMetrics?.return90m ?? null) : (displayMetrics?.return60m ?? null)

  return (
    <div className="space-y-6">
      <PageBreadcrumbBar
        items={[
          { label: 'Macro', to: '/macro' },
          { label: catalyst.shortTitle, to: `/macro/${catalyst.key}` },
          { label: formatReferencePeriod(snapshot.event.referencePeriod) },
        ]}
        rightSlot={
          <>
            <BreadcrumbActionLink to={`/macro/${catalyst.key}`}>
              All {catalyst.key.toUpperCase()} releases
            </BreadcrumbActionLink>
            {nextEventSlug ? (
              <BreadcrumbActionLink to={`/macro/${nextEventSlug}`}>
                Next release →
              </BreadcrumbActionLink>
            ) : null}
          </>
        }
      />

      <EventHeader
        snapshot={snapshot}
        viewModel={viewModel}
        confirmedChainId={protocol.chainId}
        serverClockOffsetMs={serverClockOffsetMs}
        onPhaseBoundary={(now) => {
          setPhaseClockMs(now - serverClockOffsetMs)
        }}
        shareAction={shareAction}
        takeaway={viewModel.phase === 'recap' ? (displayMetrics?.takeaway ?? null) : null}
      />

      {/* Main Panel changes IN PLACE based on phase */}
      {viewModel.phase === 'upcoming' ? (
        <section aria-label="Upcoming release playbook" className="space-y-6">
          <ScenarioMatrix
            cohort={activeCohort}
            selectedDirection={selectedDirection}
            onSelectDirection={(dir) => {
              setSelectedDirection(dir)
              setIsolatedPeerSlug(null)
            }}
            definitionNote={catalyst.consensusPolicy}
            overlapCount={snapshot.cohort.overlapCount ?? 0}
            excludeOverlaps={excludeOverlaps}
            onToggleExcludeOverlaps={(next) => {
              setExcludeOverlaps(next)
              setIsolatedPeerSlug(null)
            }}
            showPolicyActionFilter={isCentralBank}
            policyActionFilter={policyActionFilter}
            onSelectPolicyAction={(action) => {
              setPolicyActionFilter(action)
              setIsolatedPeerSlug(null)
            }}
          />

          <Panel className="space-y-4 p-5">
            <div data-testid="upcoming-peer-mini-charts" className="space-y-4">
              <div className="flex flex-wrap items-center justify-between gap-2">
                <div>
                  <h2 className="text-base font-semibold text-content-primary">
                    {hasMiniPeerFilter
                      ? `Filtered Releases — ${miniPeerFilterLabelParts.join(' · ')} (${String(filteredPeers.length)})`
                      : 'Previous Six Releases — PLXY Reaction Paths'}
                  </h2>
                  <p className="text-xs text-content-tertiary">
                    {hasMiniPeerFilter
                      ? `Showing ${String(recentMiniPeers.length)} of ${String(filteredPeers.length)} matching prior release${filteredPeers.length === 1 ? '' : 's'}. Click any card to inspect its full ${windowPostMinutes === 90 ? '106-minute' : '76-minute'} replay.`
                      : `Click any prior release to inspect its full ${windowPostMinutes === 90 ? '106-minute' : '76-minute'} replay and early excursion.`}
                  </p>
                </div>
                <div className="flex flex-wrap items-center gap-2">
                  {hasMiniPeerFilter ? (
                    <button
                      type="button"
                      onClick={() => {
                        setSelectedDirection(null)
                        setPolicyActionFilter(null)
                        setExcludeOverlaps(false)
                        setIsolatedPeerSlug(null)
                      }}
                      className="border border-brand-peach/50 bg-app-bg px-2.5 py-1 font-mono text-[11px] font-semibold text-brand-peach transition-colors hover:bg-brand-peach hover:text-app-bg"
                    >
                      Reset filter
                    </button>
                  ) : null}
                  <span className="font-mono text-xs text-content-secondary">
                    Basis: {activeCohort.rangeBasisLabel}
                  </span>
                </div>
              </div>

              {recentMiniPeers.length > 0 ? (
                <div className="grid grid-cols-1 gap-3 sm:grid-cols-2 lg:grid-cols-3">
                  {recentMiniPeers.map((peer) => (
                    <PeerMiniChartCard
                      key={peer.slug}
                      peer={peer}
                      windowPostMinutes={windowPostMinutes}
                    />
                  ))}
                </div>
              ) : (
                <p className="text-xs text-content-tertiary">
                  {hasMiniPeerFilter
                    ? 'No prior releases match the active filter.'
                    : 'No prior releases recorded yet.'}
                </p>
              )}
            </div>
          </Panel>
        </section>
      ) : (
        <section
          aria-label={
            viewModel.phase === 'live_waiting'
              ? 'Live waiting for release'
              : viewModel.phase === 'live_reaction'
                ? 'Live release reaction'
                : 'Release replay recap'
          }
          className="space-y-6"
        >
          {/* Status notices for overdue actual / late candles / manual refresh */}
          {viewModel.awaitingOfficialResult || viewModel.finalizingPrices || windowQuery.isError ? (
            <div className="flex flex-wrap items-center justify-between gap-3 border border-brand-yellow/40 bg-brand-yellow/10 px-4 py-3 text-xs text-brand-yellow">
              <div className="space-y-0.5">
                {viewModel.awaitingOfficialResult ? (
                  <p>
                    <strong>Awaiting official result.</strong> Price tracking continues independently
                    and can produce a price-only replay.
                  </p>
                ) : null}
                {viewModel.finalizingPrices ? (
                  <p>
                    <strong>Finalizing prices.</strong> Waiting for complete finalized 60-second
                    basket candles.
                  </p>
                ) : null}
                {windowQuery.isError ? (
                  <p>
                    <strong>Live price stream temporarily unavailable.</strong> The historical
                    playbook and scenario matrix remain available below.
                  </p>
                ) : null}
              </div>
              {windowQuery.manualRefreshOnly || windowQuery.isError ? (
                <button
                  type="button"
                  onClick={() => {
                    void windowQuery.refetch()
                  }}
                  className="border border-brand-yellow bg-app-bg px-3 py-1 font-mono text-xs font-semibold text-brand-yellow hover:bg-brand-yellow hover:text-app-bg"
                >
                  Refresh prices
                </button>
              ) : null}
            </div>
          ) : null}

          {/* Primary Chart & Recap KPIs */}
          <Panel className="space-y-4 p-5">
            <div className="flex flex-wrap items-center justify-between gap-2">
              <div>
                <h2 className="text-base font-semibold text-content-primary">
                  {isUnscheduledRawSession
                    ? `${snapshot.event.sessionWindow?.label ?? 'PLXY Decision Session'} (Absolute PLXY)`
                    : chartMode === 'raw_plxy'
                      ? 'Pre-Release PLXY Basket Price (Reference Close Pending)'
                      : activeWindowPart === 'press_conference'
                        ? 'Press Conference PLXY Replay (−15m to +60m)'
                        : viewModel.phase === 'live_reaction'
                          ? 'Live PLXY Relative Reaction Overlay'
                          : `Frozen PLXY Release Replay (−15m to +${String(windowPostMinutes)}m)`}
                </h2>
                <p className="text-xs text-content-tertiary">
                  {isUnscheduledRawSession
                    ? 'Decision announcement time is not minute-pinned; showing absolute PLXY across the session without a fabricated 0m anchor.'
                    : chartMode === 'raw_plxy'
                      ? 'Showing raw displayed PLXY prior to 0m reference close finalization.'
                      : 'Zero line is the prior minute close [T−1m, T). Missing minutes appear as line breaks.'}
                </p>
              </div>
              <div className="flex flex-wrap items-center gap-2">
                {hasSeparatePresserWindow ? (
                  <div className="flex items-center gap-1 font-mono text-xs">
                    {(
                      [
                        { part: 'decision', label: 'Decision window' },
                        {
                          part: 'press_conference',
                          label: presserUtcHhMm ? `Press conference (${presserUtcHhMm} UTC)` : 'Press conference',
                        },
                      ] as const
                    ).map((tab) => (
                      <button
                        key={tab.part}
                        type="button"
                        aria-pressed={activeWindowPart === tab.part}
                        onClick={() => {
                          setActiveWindowPart(tab.part)
                        }}
                        className={`border px-2.5 py-1 font-semibold ${
                          activeWindowPart === tab.part
                            ? 'border-brand-peach bg-brand-peach text-app-bg'
                            : 'border-brand-border/35 bg-app-bg text-content-secondary hover:border-brand-peach hover:text-brand-peach'
                        }`}
                      >
                        {tab.label}
                      </button>
                    ))}
                  </div>
                ) : null}
                {viewModel.rank15m && activeWindowPart === 'decision' ? (
                  <span className="border border-brand-peach/45 bg-app-bg px-2.5 py-1 font-mono text-xs font-semibold text-brand-peach">
                    {viewModel.rank15m.label}
                  </span>
                ) : null}
              </div>
            </div>

            <ReactionChart
              mode={chartMode}
              activePoints={displayMetrics?.points ?? []}
              activeLabel={`${catalyst.shortTitle} ${formatReferencePeriod(snapshot.event.referencePeriod)}`}
              peers={chartMode === 'relative' && activeWindowPart === 'decision' ? filteredPeers : []}
              pointwiseBand={
                chartMode === 'relative' && activeWindowPart === 'decision' && !selectedDirection
                  ? activeCohort.pointwiseBand
                  : null
              }
              isolatedPeerSlug={isolatedPeerSlug}
              onClearIsolation={() => {
                setIsolatedPeerSlug(null)
              }}
              maxOffset={activeWindowPart === 'press_conference' ? 60 : windowPostMinutes}
              markers={chartMarkers}
              hideReleaseMarker={isUnscheduledRawSession}
            />

            {/* Independent +15m, +60m/+90m, and first-5m excursion metrics */}
            {displayMetrics && !isUnscheduledRawSession ? (
              <dl className="grid grid-cols-1 gap-px border border-brand-border/20 bg-brand-border/20 sm:grid-cols-3">
                <div className="bg-app-bg/70 px-4 py-3">
                  <dt className="text-[11px] uppercase tracking-[0.1em] text-content-tertiary">
                    +15m PLXY Return
                  </dt>
                  <dd
                    className={`mt-1 font-mono text-xl font-bold tabular-nums ${
                      (displayMetrics.return15m.returnPct ?? 0) > 0
                        ? 'text-positive'
                        : (displayMetrics.return15m.returnPct ?? 0) < 0
                          ? 'text-brand-orange'
                          : 'text-content-primary'
                    }`}
                  >
                    {displayMetrics.return15m.returnPct != null
                      ? formatSignedPct(displayMetrics.return15m.returnPct)
                      : viewModel.phase === 'live_waiting'
                        ? 'Pending T+15m'
                        : 'Finalizing prices'}
                  </dd>
                  <p className="mt-0.5 text-[11px] text-content-tertiary">
                    {displayMetrics.return15m.hasInteriorGap
                      ? 'Includes interior minute gap (excluded from aggregates)'
                      : displayMetrics.return15m.complete
                        ? 'Finalized 15m window'
                        : 'Awaiting finalized buckets'}
                  </p>
                </div>

                <div className="bg-app-bg/70 px-4 py-3">
                  <dt className="text-[11px] uppercase tracking-[0.1em] text-content-tertiary">
                    {use90mCard ? '+90m PLXY Return' : '+60m PLXY Return'}
                  </dt>
                  <dd
                    className={`mt-1 font-mono text-xl font-bold tabular-nums ${
                      (secondaryMetric?.returnPct ?? 0) > 0
                        ? 'text-positive'
                        : (secondaryMetric?.returnPct ?? 0) < 0
                          ? 'text-brand-orange'
                          : 'text-content-primary'
                    }`}
                  >
                    {secondaryMetric?.returnPct != null
                      ? formatSignedPct(secondaryMetric.returnPct)
                      : viewModel.phase === 'recap'
                        ? 'Finalizing prices'
                        : use90mCard
                          ? 'Pending T+90m'
                          : 'Pending T+60m'}
                  </dd>
                  <p className="mt-0.5 text-[11px] text-content-tertiary">
                    {secondaryMetric?.hasInteriorGap
                      ? 'Includes interior minute gap'
                      : secondaryMetric?.complete
                        ? use90mCard
                          ? `Finalized 90m window${displayMetrics.return60m.returnPct != null ? ` · +60m ${formatSignedPct(displayMetrics.return60m.returnPct)}` : ''}`
                          : 'Finalized 60m window'
                        : 'Tracked independently of +15m'}
                  </p>
                </div>

                <div className="bg-app-bg/70 px-4 py-3">
                  <dt className="text-[11px] uppercase tracking-[0.1em] text-content-tertiary">
                    First 5m Excursion
                  </dt>
                  <dd className="mt-1 font-mono text-base font-bold tabular-nums text-content-primary">
                    {displayMetrics.earlyExcursion.complete
                      ? `Range ${formatUnsignedPct(displayMetrics.earlyExcursion.rangeWidthPct)}`
                      : 'Unavailable'}
                  </dd>
                  <p className="mt-0.5 font-mono text-[11px] text-content-secondary">
                    {displayMetrics.earlyExcursion.complete
                      ? `Long adverse ${formatUnsignedPct(displayMetrics.earlyExcursion.downsideLongUsdPct)} · Short adverse ${formatUnsignedPct(displayMetrics.earlyExcursion.upsideShortUsdPct)}`
                      : 'Requires 5 complete minutes after T'}
                  </p>
                  <p className="mt-0.5 text-[10px] text-content-tertiary">
                    Basis: {displayMetrics.earlyExcursion.basisLabel}
                  </p>
                </div>
              </dl>
            ) : null}

            {/* Indicative linear leverage sensitivity strip */}
            {activeLeverageScale && availableLeverageHorizons.length > 0 && !isUnscheduledRawSession ? (
              <div className="space-y-2">
                {availableLeverageHorizons.length > 1 ? (
                  <div className="flex items-center gap-1.5 font-mono text-xs">
                    <span className="text-content-tertiary">Scale horizon:</span>
                    {availableLeverageHorizons.map((h) => (
                      <button
                        key={h}
                        type="button"
                        onClick={() => {
                          setSelectedLeverageHorizon(h)
                        }}
                        className={`border px-2.5 py-0.5 font-semibold ${
                          effectiveLeverageHorizon === h
                            ? 'border-brand-peach bg-brand-peach text-app-bg'
                            : 'border-brand-border/30 bg-app-bg text-content-secondary'
                        }`}
                      >
                        +{h}
                      </button>
                    ))}
                  </div>
                ) : null}
                <LeverageScaleStrip scale={activeLeverageScale} />
              </div>
            ) : null}
          </Panel>

          {/* Statement vs. Press Conference Reversal callout (FOMC & ECB) */}
          {supportsReversal &&
          activeWindowPart === 'decision' &&
          displayMetrics?.statementPresserReversal ? (
            <StatementPresserRecapCallout
              reversal={displayMetrics.statementPresserReversal}
              stats={activeCohort.statementPresserStats}
              catalystShortTitle={catalyst.shortTitle}
            />
          ) : null}

          {/* Keep Scenario Matrix & Peers accessible through live tracking and recap */}
          <ScenarioMatrix
            cohort={activeCohort}
            selectedDirection={selectedDirection}
            highlightedDirection={verifiedScenarioDirection}
            onSelectDirection={(dir) => {
              setSelectedDirection(dir)
              setIsolatedPeerSlug(null)
            }}
            overlapCount={snapshot.cohort.overlapCount ?? 0}
            excludeOverlaps={excludeOverlaps}
            onToggleExcludeOverlaps={(next) => {
              setExcludeOverlaps(next)
              setIsolatedPeerSlug(null)
            }}
            showPolicyActionFilter={isCentralBank}
            policyActionFilter={policyActionFilter}
            onSelectPolicyAction={(action) => {
              setPolicyActionFilter(action)
              setIsolatedPeerSlug(null)
            }}
          />

          <ReleaseTable
            releases={filteredPeers}
            rangeBasis={activeCohort.rangeBasis}
            selectedSlug={isolatedPeerSlug}
            onSelectSlug={(peerSlug) => {
              setIsolatedPeerSlug(peerSlug)
            }}
            secondaryHorizon={secondaryHorizon}
            showPolicyAction={isCentralBank}
            showReversalColumn={supportsReversal}
            caption={`Comparable prior ${catalyst.shortTitle} releases`}
          />
        </section>
      )}

      <EvidenceNote
        evidenceLabel={activeEvidenceLabel}
        disclosure={activeEvidenceDisclosure}
        isPriceStale={activePresserWindow ? false : viewModel.isPriceStale}
        newestBucketStartSec={activeNewestBucketStartSec}
        finalizedThroughSec={activeFinalizedThroughSec}
        staleNotice={isStaleNotice}
      />
    </div>
  )
}
