import { useMemo, useState } from 'react'
import { Link } from 'react-router-dom'
import { useMacroSeriesSnapshot } from '../api/macro'
import { BreadcrumbActionLink, PageBreadcrumbBar } from '../components/PageBreadcrumbBar'
import { ErrorState, LoadingState, Panel } from '../components/ui'
import { useProtocolContext } from '../hooks/useProtocolContext'
import { EvidenceNote } from '../macro/EvidenceNote'
import { MacroCountdown } from '../macro/MacroCountdown'
import {
  buildCohortComparisonFromRows,
  formatReferencePeriod,
  subtractUtcMonthsMs,
} from '../macro/math.ts'
import { ReactionChart } from '../macro/ReactionChart'
import { ReleaseTable } from '../macro/ReleaseTable'
import { ScenarioMatrix } from '../macro/ScenarioMatrix'
import { StatementPresserSeriesPanel } from '../macro/StatementPresserCard'
import type {
  MacroCatalystKey,
  MacroCohortHorizonKey,
  MacroCohortHorizonMonths,
  MacroEventMarker,
  MacroPolicyAction,
  MacroSurpriseDirection,
} from '../macro/types.ts'
import { resolveMacroTradeCta } from '../utils/chain'
import { formatUtc } from '../utils/format'

export interface MacroSeriesPageProps {
  catalystKey: MacroCatalystKey
}

const HORIZON_OPTIONS: readonly {
  key: MacroCohortHorizonKey
  months: MacroCohortHorizonMonths
  label: string
}[] = [
  { key: '12m', months: 12, label: '12m' },
  { key: '24m', months: 24, label: '24m' },
  { key: '36m', months: 36, label: '36m' },
]

function defaultHorizonKeyFor(months: MacroCohortHorizonMonths | undefined): MacroCohortHorizonKey {
  if (months === 36) return '36m'
  if (months === 24) return '24m'
  return '12m'
}

export function MacroSeriesPage({ catalystKey }: MacroSeriesPageProps) {
  const protocol = useProtocolContext()
  const { manifest, snapshot, seriesQuery, manifestQuery, serverClockOffsetMs, isStaleNotice } =
    useMacroSeriesSnapshot(catalystKey)

  const [horizonOverride, setHorizonOverride] = useState<MacroCohortHorizonKey | null>(null)
  const [selectedDirection, setSelectedDirection] = useState<
    Exclude<MacroSurpriseDirection, 'unclassified'> | null
  >(null)
  const [excludeOverlaps, setExcludeOverlaps] = useState(false)
  const [policyActionFilter, setPolicyActionFilter] = useState<MacroPolicyAction | null>(null)
  const [isolatedSlug, setIsolatedSlug] = useState<string | null>(null)

  const preferredDefaultKey = defaultHorizonKeyFor(
    snapshot?.defaultHorizonMonths ??
      (snapshot?.catalyst.category === 'central_bank' ? 24 : 12),
  )
  const defaultHorizonKey: MacroCohortHorizonKey =
    snapshot?.cohortsByHorizon && !snapshot.cohortsByHorizon[preferredDefaultKey].available
      ? (HORIZON_OPTIONS.find((opt) => snapshot.cohortsByHorizon?.[opt.key].available)?.key ?? '12m')
      : preferredDefaultKey
  const activeHorizonKey: MacroCohortHorizonKey =
    horizonOverride && snapshot?.cohortsByHorizon?.[horizonOverride].available
      ? horizonOverride
      : defaultHorizonKey
  const activeHorizonMonths: MacroCohortHorizonMonths =
    activeHorizonKey === '36m' ? 36 : activeHorizonKey === '24m' ? 24 : 12

  const selectedHorizonEntry = snapshot?.cohortsByHorizon?.[activeHorizonKey] ?? null
  const baseCohort = selectedHorizonEntry?.cohort ?? snapshot?.cohort ?? null

  const { horizonPastReleases, upcomingReleases } = useMemo(() => {
    if (!snapshot) return { horizonPastReleases: [], upcomingReleases: [] }
    const asOfMs = Date.parse(snapshot.asOf)
    const cutoffMs = subtractUtcMonthsMs(asOfMs, activeHorizonMonths)
    const past: typeof snapshot.releases = []
    const upcoming: typeof snapshot.releases = []
    for (const row of snapshot.releases) {
      const t = Date.parse(row.effectiveAt ?? row.originalScheduledAt)
      const isPast = row.schedulingStatus === 'released' || (Number.isFinite(t) && t <= asOfMs)
      if (!isPast) {
        upcoming.push(row)
      } else if (!snapshot.cohortsByHorizon || (Number.isFinite(t) && t >= cutoffMs)) {
        past.push(row)
      }
    }
    return { horizonPastReleases: past, upcomingReleases: upcoming }
  }, [activeHorizonMonths, snapshot])

  const activeCohort = useMemo(() => {
    if (!snapshot || !baseCohort) return null
    if (!excludeOverlaps && !policyActionFilter) return baseCohort
    return buildCohortComparisonFromRows(snapshot.catalyst, horizonPastReleases, {
      excludeOverlaps,
      policyActionFilter,
      horizonMonths: activeHorizonMonths,
      fallbackReferenceDisplayClose: baseCohort.referenceDisplayClose,
    })
  }, [
    activeHorizonMonths,
    baseCohort,
    excludeOverlaps,
    horizonPastReleases,
    policyActionFilter,
    snapshot,
  ])

  const filteredOverlayPeers = useMemo(() => {
    return horizonPastReleases.filter((r) => {
      if (excludeOverlaps && r.overlappingReleases.length > 0) return false
      if (policyActionFilter && r.policyAction !== policyActionFilter) return false
      if (selectedDirection && r.surprise.direction !== selectedDirection) return false
      return true
    })
  }, [excludeOverlaps, horizonPastReleases, policyActionFilter, selectedDirection])

  const filteredTableReleases = useMemo(() => {
    const includeUpcoming = !selectedDirection && !policyActionFilter && !excludeOverlaps
    return includeUpcoming ? [...upcomingReleases, ...filteredOverlayPeers] : filteredOverlayPeers
  }, [
    excludeOverlaps,
    filteredOverlayPeers,
    policyActionFilter,
    selectedDirection,
    upcomingReleases,
  ])

  if ((manifestQuery.isLoading || seriesQuery.isLoading) && !snapshot) {
    return (
      <Panel>
        <LoadingState rows={5} />
      </Panel>
    )
  }

  if ((manifestQuery.isError || seriesQuery.isError) && !snapshot) {
    return (
      <ErrorState
        title="Unable to load Macro series"
        message={seriesQuery.error?.message ?? manifestQuery.error?.message}
        onRetry={() => {
          void manifestQuery.refetch()
          void seriesQuery.refetch()
        }}
      />
    )
  }

  if (!snapshot || !manifest || !activeCohort) return null

  const { catalyst } = snapshot
  const windowPostMinutes: 60 | 90 = catalyst.windowPostMinutes === 90 ? 90 : 60
  const isCentralBank = catalyst.category === 'central_bank'
  const supportsReversal = catalyst.supportsStatementPresserReversal === true
  const secondaryHorizon: '60m' | '90m' =
    catalyst.secondaryHorizon ?? (windowPostMinutes === 90 ? '90m' : '60m')

  const defaultSeriesMarkers: MacroEventMarker[] = supportsReversal
    ? [{ offsetMinutes: 30, atIso: '', kind: 'press_conference', label: 'Presser (+30m)' }]
    : []

  const nowMs = (manifestQuery.data?.fetchedAtMs ?? Date.parse(manifest.asOf)) + serverClockOffsetMs
  const nextScheduled =
    [...snapshot.releases]
      .filter(
        (r) =>
          (r.schedulingStatus === 'scheduled' || r.schedulingStatus === 'rescheduled') &&
          r.effectiveAt &&
          Date.parse(r.effectiveAt) > nowMs,
      )
      .sort((a, b) => Date.parse(a.effectiveAt ?? '') - Date.parse(b.effectiveAt ?? ''))
      .at(0) ?? null

  const tradeCta = resolveMacroTradeCta({
    confirmedChainId: protocol.chainId,
    manifestNetwork: manifest.network,
    macroTag: catalystKey,
  })

  const filterSummaryParts: string[] = []
  if (selectedDirection) filterSummaryParts.push(catalyst.surpriseLabels[selectedDirection])
  if (policyActionFilter) filterSummaryParts.push(`Decision: ${policyActionFilter.toUpperCase()}`)
  if (excludeOverlaps) filterSummaryParts.push('Overlaps excluded')

  return (
    <div className="space-y-6">
      <PageBreadcrumbBar
        items={[
          { label: 'Macro', to: '/macro' },
          { label: catalyst.title },
        ]}
        rightSlot={
          <>
            <BreadcrumbActionLink to="/macro/methodology">Methodology</BreadcrumbActionLink>
            {tradeCta ? (
              <a
                href={tradeCta.href}
                target="_blank"
                rel="noopener noreferrer"
                className="inline-flex h-7 items-center gap-1 border border-brand-peach bg-brand-peach px-3 font-mono text-xs font-semibold text-app-bg transition-colors hover:border-content-primary hover:bg-content-primary hover:text-app-bg"
              >
                {tradeCta.label} ↗
              </a>
            ) : null}
          </>
        }
      />

      <header className="space-y-2">
        <p className="font-mono text-xs font-semibold uppercase tracking-kicker text-interactive">
          {catalyst.reporter} · {catalyst.currency}
        </p>
        <h1 className="text-2xl font-bold tracking-tight text-content-primary sm:text-3xl">
          {catalyst.title}
        </h1>
        <p className="max-w-3xl text-sm leading-6 text-content-secondary">
          {catalyst.eventBrief?.whatItMeasures ?? catalyst.seriesDefinition}{' '}
          {catalyst.eventBrief ? catalyst.eventBrief.whyItMovesUsd : ''}{' '}
          <a
            href={catalyst.archiveUrl}
            target="_blank"
            rel="noopener noreferrer"
            className="font-mono text-xs text-interactive hover:underline"
          >
            Official {catalyst.reporter} archive{'\u00A0↗'}
          </a>
        </p>
      </header>

      {nextScheduled ? (
        <Panel className="flex flex-wrap items-center justify-between gap-4 border-brand-peach/40 p-5">
          <div className="space-y-1">
            <p className="font-mono text-xs font-semibold uppercase tracking-kicker text-interactive">
              Next Confirmed Release · {formatReferencePeriod(nextScheduled.referencePeriod)}
            </p>
            <p className="font-mono text-sm font-semibold text-content-primary">
              {nextScheduled.effectiveAt ? formatUtc(nextScheduled.effectiveAt) : 'TBA'}
            </p>
          </div>
          <div className="flex flex-wrap items-center gap-3">
            <MacroCountdown
              effectiveAt={nextScheduled.effectiveAt}
              schedulingStatus={nextScheduled.schedulingStatus}
              timingPrecision={nextScheduled.timingPrecision}
              windowPostMinutes={windowPostMinutes}
              serverClockOffsetMs={serverClockOffsetMs}
              compact
            />
            <Link
              to={`/macro/${nextScheduled.slug}`}
              className="border border-brand-peach bg-brand-peach px-3 py-2 text-xs font-semibold text-app-bg transition-colors hover:border-content-primary hover:bg-content-primary hover:text-app-bg"
            >
              Open playbook →
            </Link>
          </div>
        </Panel>
      ) : null}

      {/* Explicit 12m / 24m / 36m cohort horizon + central-bank decision filter bar */}
      {snapshot.cohortsByHorizon ? (
        <div
          className="flex flex-wrap items-center justify-between gap-3 border border-brand-border/25 bg-surface-panel px-4 py-3"
          data-testid="horizon-cohort-tabs"
        >
          <div className="flex flex-wrap items-center gap-x-5 gap-y-2">
            <div className="flex flex-wrap items-center gap-2">
              <span className="font-mono text-xs font-semibold uppercase tracking-kicker text-content-tertiary">
                Historical window
              </span>
              <div className="flex flex-wrap items-center gap-1.5" role="group" aria-label="Cohort history horizon">
                {HORIZON_OPTIONS.map((opt) => {
                  const entry = snapshot.cohortsByHorizon?.[opt.key]
                  const available = entry?.available === true
                  const active = activeHorizonKey === opt.key
                  const countLabel = entry
                    ? `${String(entry.eligiblePriceCount)}/${String(entry.totalInventoriedInHorizon)}`
                    : '0/0'
                  return (
                    <button
                      key={opt.key}
                      type="button"
                      disabled={!available}
                      aria-pressed={active}
                      data-horizon-tab={opt.key}
                      title={
                        available
                          ? `${opt.label} cohort: ${countLabel} priced releases`
                          : `Insufficient historical coverage beyond shorter horizons for ${opt.label}`
                      }
                      onClick={() => {
                        setHorizonOverride(opt.key)
                        setIsolatedSlug(null)
                      }}
                      className={`action-target gap-1 border px-3 py-1 font-mono text-xs font-semibold transition-colors ${
                        active
                          ? 'border-interactive bg-interactive text-on-accent'
                          : available
                            ? 'border-brand-border/35 bg-app-bg text-content-secondary hover:border-interactive hover:text-interactive'
                            : 'cursor-not-allowed border-brand-border/15 bg-app-bg/40 text-content-tertiary/60'
                      }`}
                    >
                      <span>{opt.label}</span>{' '}
                      <span className="text-2xs opacity-80">
                        {available ? `(${countLabel})` : '(No deeper data)'}
                      </span>
                    </button>
                  )
                })}
              </div>
            </div>

            {isCentralBank ? (
              <div className="flex flex-wrap items-center gap-1.5 font-mono text-xs" role="group" aria-label="Filter series by policy action">
                <span className="text-xs font-semibold uppercase tracking-kicker text-content-tertiary">
                  Decision
                </span>
                {(
                  [
                    { value: null, label: 'All' },
                    { value: 'hike', label: 'Hike' },
                    { value: 'hold', label: 'Hold' },
                    { value: 'cut', label: 'Cut' },
                  ] as const
                ).map((opt) => {
                  const active = policyActionFilter === opt.value
                  return (
                    <button
                      key={opt.label}
                      type="button"
                      aria-pressed={active}
                      onClick={() => {
                        setPolicyActionFilter(opt.value)
                        setIsolatedSlug(null)
                      }}
                      className={`action-target border px-2.5 py-1 font-semibold transition-colors ${
                        active
                          ? 'border-interactive bg-interactive text-on-accent'
                          : 'border-brand-border/35 bg-app-bg text-content-secondary hover:border-interactive hover:text-interactive'
                      }`}
                    >
                      {opt.label}
                    </button>
                  )
                })}
              </div>
            ) : null}
          </div>
          <span className="font-mono text-xs text-content-tertiary">
            {activeCohort.dateRange
              ? `${activeCohort.dateRange.start.slice(0, 10)} → ${activeCohort.dateRange.end.slice(0, 10)}`
              : 'No priced releases in horizon'}
          </span>
        </div>
      ) : null}

      <Panel className="space-y-3 p-5">
        <div className="flex flex-wrap items-center justify-between gap-2">
          <div>
            <h2 className="text-base font-semibold text-content-primary">
              Normalized PLXY Reaction Overlay (−15m to +{String(windowPostMinutes)}m)
            </h2>
            <p className="text-xs text-content-tertiary">
              {activeCohort.pointwiseBand
                ? `Showing pointwise median & 25th–75th percentile band across ${String(activeCohort.completeOverlayCount)} complete paths.`
                : `Showing individual comparable paths (${String(activeCohort.completeOverlayCount)} complete; pointwise band requires 6+).`}
            </p>
          </div>
          <span className="font-mono text-xs text-content-secondary">
            {filterSummaryParts.length > 0
              ? `Filtered: ${filterSummaryParts.join(' · ')}`
              : `All ${activeHorizonKey} historical paths`}
          </span>
        </div>

        <ReactionChart
          mode="relative"
          peers={filteredOverlayPeers}
          pointwiseBand={selectedDirection ? null : activeCohort.pointwiseBand}
          isolatedPeerSlug={isolatedSlug}
          onClearIsolation={() => {
            setIsolatedSlug(null)
          }}
          maxOffset={windowPostMinutes}
          markers={defaultSeriesMarkers}
        />
      </Panel>

      {supportsReversal && activeCohort.statementPresserStats ? (
        <StatementPresserSeriesPanel
          stats={activeCohort.statementPresserStats}
          catalystShortTitle={catalyst.shortTitle}
        />
      ) : null}

      <ScenarioMatrix
        cohort={activeCohort}
        selectedDirection={selectedDirection}
        onSelectDirection={(dir) => {
          setSelectedDirection(dir)
          setIsolatedSlug(null)
        }}
        definitionNote={catalyst.consensusPolicy}
        overlapCount={baseCohort?.overlapCount ?? activeCohort.overlapCount ?? 0}
        excludeOverlaps={excludeOverlaps}
        onToggleExcludeOverlaps={(next) => {
          setExcludeOverlaps(next)
          setIsolatedSlug(null)
        }}
        showPolicyActionFilter={isCentralBank}
        policyActionFilter={policyActionFilter}
        onSelectPolicyAction={(action) => {
          setPolicyActionFilter(action)
          setIsolatedSlug(null)
        }}
      />

      <ReleaseTable
        releases={filteredTableReleases}
        rangeBasis={activeCohort.rangeBasis}
        selectedSlug={isolatedSlug}
        onSelectSlug={(slug) => {
          setIsolatedSlug(slug)
        }}
        secondaryHorizon={secondaryHorizon}
        showPolicyAction={isCentralBank}
        showReversalColumn={supportsReversal}
        caption={`${catalyst.title} historical release reactions`}
      />

      <EvidenceNote
        evidenceLabel={`${catalyst.shortTitle} · ${activeCohort.rangeBasisLabel}`}
        disclosure={catalyst.consensusPolicy}
        staleNotice={isStaleNotice}
      />
    </div>
  )
}
