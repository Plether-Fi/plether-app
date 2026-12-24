import { useMemo, useState } from 'react'
import { Link } from 'react-router-dom'
import { selectPrimaryMacroEvent, useMacroManifest } from '../api/macro'
import { StatusPill } from '../components/StatusPill'
import { EmptyState, ErrorState, LoadingState, Panel } from '../components/ui'
import { useProtocolContext } from '../hooks/useProtocolContext'
import { EvidenceNote } from '../macro/EvidenceNote'
import { MacroCountdown } from '../macro/MacroCountdown'
import { formatReferencePeriod, formatSignedPct, formatUnsignedPct } from '../macro/math.ts'
import type { MacroCurrency, MacroManifestEventSummary } from '../macro/types.ts'
import { resolveMacroTradeCta } from '../utils/chain'
import { formatUtc } from '../utils/format'

const QUARTER_HORIZON_MS = 90 * 24 * 3600_000

const UTC_MONTH_NAMES = [
  'January',
  'February',
  'March',
  'April',
  'May',
  'June',
  'July',
  'August',
  'September',
  'October',
  'November',
  'December',
] as const

function eventSortTimestampMs(ev: MacroManifestEventSummary): number {
  const iso = ev.effectiveAt ?? ev.sessionWindow?.startAt ?? ev.originalScheduledAt
  const parsed = Date.parse(iso)
  return Number.isFinite(parsed) ? parsed : 0
}

function formatMonthBucketLabel(ev: MacroManifestEventSummary): { key: string; label: string } {
  const iso = ev.effectiveAt ?? ev.sessionWindow?.startAt ?? ev.originalScheduledAt
  const d = new Date(iso)
  if (Number.isNaN(d.getTime())) return { key: 'unknown', label: 'Unscheduled' }
  const year = d.getUTCFullYear()
  const monthIdx = d.getUTCMonth()
  const key = `${String(year)}-${String(monthIdx + 1).padStart(2, '0')}`
  const label = `${UTC_MONTH_NAMES[monthIdx]} ${String(year)}`
  return { key, label }
}

function formatEventScheduleStamp(ev: MacroManifestEventSummary): string {
  if (ev.effectiveAt) return formatUtc(ev.effectiveAt)
  if (ev.sessionWindow) {
    const startUtc = formatUtc(ev.sessionWindow.startAt)
    const endTime = ev.sessionWindow.endAt.slice(11, 16)
    if (startUtc.endsWith(' UTC')) {
      return `${startUtc.slice(0, -4)}–${endTime} UTC`
    }
    return `${startUtc} – ${endTime} UTC`
  }
  const datePart = formatUtc(ev.originalScheduledAt).split(',')[0]
  return `${datePart} · Time TBA`
}

export function MacroHubPage() {
  const protocol = useProtocolContext()
  const manifestQuery = useMacroManifest()
  const [clockTickMs, setClockTickMs] = useState(() => Date.now())
  const [currencyFilter, setCurrencyFilter] = useState<'ALL' | MacroCurrency>('ALL')
  const [importanceFilter, setImportanceFilter] = useState<'all' | 'tier1'>('all')
  const [scheduleView, setScheduleView] = useState<'next' | 'quarter'>('next')

  const manifest = manifestQuery.data?.manifest

  const availableCurrencies = useMemo(() => {
    if (!manifest) return [] as MacroCurrency[]
    const order: MacroCurrency[] = ['USD', 'EUR', 'JPY']
    const present = new Set(manifest.catalysts.map((c) => c.currency))
    return order.filter((c) => present.has(c))
  }, [manifest])

  const hasTier2 = useMemo(
    () => Boolean(manifest?.catalysts.some((c) => c.importance === 'tier2')),
    [manifest],
  )

  const catalystMap = useMemo(
    () => new Map((manifest?.catalysts ?? []).map((c) => [c.key, c])),
    [manifest],
  )

  const filteredCatalysts = useMemo(() => {
    if (!manifest) return []
    return manifest.catalysts.filter((cat) => {
      if (currencyFilter !== 'ALL' && cat.currency !== currencyFilter) return false
      if (importanceFilter === 'tier1' && cat.importance === 'tier2') return false
      return true
    })
  }, [currencyFilter, importanceFilter, manifest])

  const filteredCatalystKeys = useMemo(
    () => new Set(filteredCatalysts.map((c) => c.key)),
    [filteredCatalysts],
  )

  const filteredEvents = useMemo(() => {
    if (!manifest) return []
    return manifest.events.filter((ev) => filteredCatalystKeys.has(ev.catalyst))
  }, [filteredCatalystKeys, manifest])

  if (manifestQuery.isLoading && !manifestQuery.data) {
    return (
      <Panel>
        <LoadingState rows={4} />
      </Panel>
    )
  }

  if (manifestQuery.isError && !manifestQuery.data) {
    return (
      <ErrorState
        title="Unable to load Plether Macro schedule"
        message={manifestQuery.error?.message}
        onRetry={manifestQuery.refetch}
      />
    )
  }

  if (!manifest?.features.enabled) {
    return (
      <Panel>
        <EmptyState
          title="Plether Macro is currently offline"
          message="The USD Event Lab schedule is not enabled on this deployment."
        />
      </Panel>
    )
  }

  const offsetMs = manifestQuery.data?.serverClockOffsetMs ?? 0
  const correctedNowMs = clockTickMs + offsetMs
  const primary = selectPrimaryMacroEvent(manifest, correctedNowMs, filteredEvents)

  const allUpcomingFiltered = filteredEvents
    .filter((ev) => {
      if (ev.schedulingStatus !== 'scheduled' && ev.schedulingStatus !== 'rescheduled') return false
      return eventSortTimestampMs(ev) > correctedNowMs
    })
    .sort((a, b) => eventSortTimestampMs(a) - eventSortTimestampMs(b))

  const upcomingEvents = allUpcomingFiltered.filter((ev) => ev.slug !== primary?.event.slug)

  const quarterEvents = allUpcomingFiltered.filter(
    (ev) => eventSortTimestampMs(ev) <= correctedNowMs + QUARTER_HORIZON_MS,
  )

  const quarterMonthGroups: { key: string; label: string; events: MacroManifestEventSummary[] }[] =
    []
  for (const ev of quarterEvents) {
    const bucket = formatMonthBucketLabel(ev)
    const existing = quarterMonthGroups.find((g) => g.key === bucket.key)
    if (existing) {
      existing.events.push(ev)
    } else {
      quarterMonthGroups.push({ key: bucket.key, label: bucket.label, events: [ev] })
    }
  }

  const latestReplays = filteredEvents
    .filter((ev) => ev.activeWindowRevision !== null)
    .sort((a, b) => eventSortTimestampMs(b) - eventSortTimestampMs(a))
    .slice(0, 6)

  const tradeCta = resolveMacroTradeCta({
    confirmedChainId: protocol.chainId,
    manifestNetwork: manifest.network,
    macroTag: 'hub',
  })

  const isMultiCurrency = availableCurrencies.length > 1
  const hasExtendedWindows = manifest.catalysts.some(
    (c) => c.windowPostMinutes === 90 || c.category === 'central_bank',
  )
  const showFilterBar = isMultiCurrency || hasTier2 || allUpcomingFiltered.length > 1
  const seriesGridClass =
    filteredCatalysts.length >= 3
      ? 'grid grid-cols-1 gap-6 md:grid-cols-2 xl:grid-cols-3'
      : 'grid grid-cols-1 gap-6 md:grid-cols-2'

  return (
    <div className="space-y-6">
      <header className="flex flex-wrap items-start justify-between gap-4">
        <div className="max-w-2xl">
          <p className="font-mono text-xs font-semibold uppercase tracking-[0.16em] text-brand-peach">
            Plether Macro · The USD Event Lab
          </p>
          <h1 className="mt-1 text-2xl font-bold tracking-tight text-content-primary sm:text-3xl">
            {isMultiCurrency
              ? 'How the dollar reacts to global macro catalysts.'
              : 'How the dollar reacts to US macro prints.'}
          </h1>
          <p className="mt-2 text-sm leading-6 text-content-secondary">
            {isMultiCurrency || hasExtendedWindows
              ? 'Measured PLXY surprise reactions, central-bank statement-vs-presser reversals, early adverse range, and live oracle replays.'
              : 'Prior NFP and CPI surprise outcomes, early adverse range, and live PLXY minute replays from published oracle candles.'}
          </p>
        </div>
        <div className="flex flex-wrap items-center gap-2.5 text-sm font-semibold">
          <Link
            to="/macro/methodology"
            className="border border-brand-border/35 bg-app-bg px-3.5 py-2 text-content-secondary transition-colors hover:border-brand-peach hover:text-content-primary"
          >
            Methodology
          </Link>
          {tradeCta ? (
            <a
              href={tradeCta.href}
              target="_blank"
              rel="noopener noreferrer"
              className="border border-brand-border/35 bg-surface-panel px-3.5 py-2 text-brand-peach transition-colors hover:border-brand-peach hover:bg-brand-orange hover:text-content-primary"
            >
              {tradeCta.label} ↗
            </a>
          ) : null}
        </div>
      </header>

      {/* Inline Hub Filter Bar (Currency, Importance, and Schedule View) */}
      {showFilterBar ? (
        <div
          className="flex flex-wrap items-center justify-between gap-3 border border-brand-border/25 bg-surface-panel px-4 py-3 text-xs"
          data-testid="macro-hub-filters"
        >
          <div className="flex flex-wrap items-center gap-4">
            {isMultiCurrency ? (
              <div className="flex flex-wrap items-center gap-1.5 font-mono text-[11px]" role="group" aria-label="Filter by currency">
                <span className="text-content-tertiary">Currency:</span>
                {(['ALL', ...availableCurrencies] as const).map((cur) => {
                  const active = currencyFilter === cur
                  return (
                    <button
                      key={cur}
                      type="button"
                      aria-pressed={active}
                      data-currency-filter={cur}
                      onClick={() => {
                        setCurrencyFilter(cur)
                      }}
                      className={`border px-2.5 py-0.5 font-semibold transition-colors ${
                        active
                          ? 'border-brand-peach bg-brand-peach text-app-bg'
                          : 'border-brand-border/30 bg-app-bg text-content-secondary hover:border-brand-peach hover:text-brand-peach'
                      }`}
                    >
                      {cur === 'ALL' ? 'All' : cur}
                    </button>
                  )
                })}
              </div>
            ) : null}

            {hasTier2 ? (
              <div className="flex flex-wrap items-center gap-1.5 font-mono text-[11px]" role="group" aria-label="Filter by importance">
                <span className="text-content-tertiary">Importance:</span>
                {(
                  [
                    { value: 'all', label: 'All' },
                    { value: 'tier1', label: 'Tier 1 only' },
                  ] as const
                ).map((opt) => {
                  const active = importanceFilter === opt.value
                  return (
                    <button
                      key={opt.value}
                      type="button"
                      aria-pressed={active}
                      data-importance-filter={opt.value}
                      onClick={() => {
                        setImportanceFilter(opt.value)
                      }}
                      className={`border px-2.5 py-0.5 font-semibold transition-colors ${
                        active
                          ? 'border-brand-peach bg-brand-peach text-app-bg'
                          : 'border-brand-border/30 bg-app-bg text-content-secondary hover:border-brand-peach hover:text-brand-peach'
                      }`}
                    >
                      {opt.label}
                    </button>
                  )
                })}
              </div>
            ) : null}
          </div>

          {allUpcomingFiltered.length > 0 ? (
            <div className="flex items-center gap-1.5 font-mono text-[11px]" role="group" aria-label="Schedule view">
              <span className="text-content-tertiary">Schedule:</span>
              {(
                [
                  { value: 'next', label: 'Next up' },
                  { value: 'quarter', label: `Upcoming quarter (${String(quarterEvents.length)})` },
                ] as const
              ).map((opt) => {
                const active = scheduleView === opt.value
                return (
                  <button
                    key={opt.value}
                    type="button"
                    aria-pressed={active}
                    data-schedule-view={opt.value}
                    onClick={() => {
                      setScheduleView(opt.value)
                    }}
                    className={`border px-2.5 py-0.5 font-semibold transition-colors ${
                      active
                        ? 'border-brand-peach bg-brand-peach text-app-bg'
                        : 'border-brand-border/30 bg-app-bg text-content-secondary hover:border-brand-peach hover:text-brand-peach'
                    }`}
                  >
                    {opt.label}
                  </button>
                )
              })}
            </div>
          ) : null}
        </div>
      ) : null}

      {/* Unified Schedule Panel: Featured Live/Next Catalyst + Following Queue or Upcoming Quarter */}
      {primary ? (() => {
        const cat = catalystMap.get(primary.event.catalyst)
        const ctaText =
          primary.kind === 'live'
            ? 'Watch live'
            : primary.kind === 'upcoming'
              ? 'View playbook'
              : 'View latest replay'
        return (
          <Panel className="overflow-hidden border-brand-peach/45">
            <div className="flex flex-col justify-between gap-5 p-5 sm:flex-row sm:items-center sm:p-6">
              <div className="space-y-2">
                <div className="flex flex-wrap items-center gap-2">
                  <StatusPill
                    tone={primary.kind === 'live' ? 'live' : primary.kind === 'upcoming' ? 'ready' : 'unknown'}
                    label={
                      primary.kind === 'live'
                        ? 'Live event window'
                        : primary.kind === 'upcoming'
                          ? `Next ${cat?.currency ?? 'USD'} catalyst`
                          : 'Latest replay · no upcoming event scheduled'
                    }
                  />
                  {cat ? (
                    <span className="border border-brand-border/30 bg-app-bg px-1.5 py-0.5 font-mono text-[10px] font-semibold uppercase text-content-secondary">
                      {cat.currency}
                    </span>
                  ) : null}
                  {primary.event.timingPrecision === 'day_only' ? (
                    <span className="border border-brand-yellow/45 bg-brand-yellow/10 px-1.5 py-0.5 font-mono text-[10px] font-semibold uppercase text-brand-yellow">
                      Tokyo window
                    </span>
                  ) : primary.event.timingPrecision === 'tentative' ? (
                    <span className="border border-brand-yellow/45 bg-brand-yellow/10 px-1.5 py-0.5 font-mono text-[10px] font-semibold uppercase text-brand-yellow">
                      Tentative
                    </span>
                  ) : null}
                  {(primary.event.overlappingReleases?.length ?? 0) > 0 ? (
                    <span
                      title={`Overlaps: ${(primary.event.overlappingReleases ?? []).join(', ')}`}
                      className="border border-brand-yellow/45 bg-brand-yellow/10 px-1.5 py-0.5 font-mono text-[10px] font-semibold uppercase text-brand-yellow"
                    >
                      Overlap
                    </span>
                  ) : null}
                  <span className="font-mono text-xs text-content-secondary">
                    {formatReferencePeriod(primary.event.referencePeriod)}
                  </span>
                </div>
                <h2 className="text-xl font-bold text-content-primary sm:text-2xl">
                  {cat?.title ?? primary.event.catalyst.toUpperCase()}
                </h2>
                <p className="font-mono text-sm text-content-secondary">
                  {formatEventScheduleStamp(primary.event)}
                  {primary.event.valuesSummary.previousText
                    ? ` · Prev ${primary.event.valuesSummary.previousText}`
                    : ''}
                  {primary.event.valuesSummary.consensusText
                    ? ` · Est ${primary.event.valuesSummary.consensusText}`
                    : ''}
                </p>
              </div>

              <div className="flex flex-wrap items-center gap-3">
                {primary.kind !== 'replay' ? (
                  <div className="border border-brand-border/30 bg-app-bg px-4 py-2.5">
                    <MacroCountdown
                      effectiveAt={primary.event.effectiveAt}
                      schedulingStatus={primary.event.schedulingStatus}
                      timingPrecision={primary.event.timingPrecision}
                      sessionWindowLabel={primary.event.sessionWindow?.label}
                      windowPostMinutes={primary.event.windowPostMinutes ?? cat?.windowPostMinutes ?? 60}
                      serverClockOffsetMs={offsetMs}
                      onPhaseBoundary={(now) => {
                        setClockTickMs(now - offsetMs)
                      }}
                    />
                  </div>
                ) : null}
                <Link
                  to={`/macro/${primary.event.slug}`}
                  className="inline-flex items-center gap-2 border border-brand-orange bg-brand-orange px-4 py-2.5 text-sm font-semibold text-content-primary transition-colors hover:bg-brand-peach hover:text-app-bg"
                >
                  <span>{ctaText}</span>
                  <span aria-hidden="true">→</span>
                </Link>
              </div>
            </div>

            {scheduleView === 'quarter' && quarterMonthGroups.length > 0 ? (
              <div
                className="border-t border-brand-border/25 bg-app-bg/35"
                data-testid="upcoming-quarter-calendar"
              >
                <div className="flex flex-wrap items-center justify-between gap-2 px-5 pt-3 pb-2 sm:px-6">
                  <p className="font-mono text-[11px] font-semibold uppercase tracking-[0.14em] text-brand-peach">
                    Upcoming Quarter (Next 90 Days)
                  </p>
                  <span className="font-mono text-[11px] text-content-tertiary">
                    {String(quarterEvents.length)} scheduled release{quarterEvents.length === 1 ? '' : 's'}
                  </span>
                </div>
                <div className="divide-y divide-brand-border/20">
                  {quarterMonthGroups.map((group) => (
                    <div key={group.key}>
                      <div className="bg-surface-panel/50 px-5 py-1.5 font-mono text-[10px] font-semibold uppercase tracking-[0.14em] text-content-tertiary sm:px-6">
                        {group.label}
                      </div>
                      <ul className="divide-y divide-brand-border/15">
                        {group.events.map((ev) => {
                          const nextCat = catalystMap.get(ev.catalyst)
                          const overlaps = ev.overlappingReleases ?? []
                          return (
                            <li key={ev.slug}>
                              <Link
                                to={`/macro/${ev.slug}`}
                                className="flex flex-wrap items-center justify-between gap-3 px-5 py-3 transition-colors hover:bg-app-bg/55 sm:px-6"
                              >
                                <div className="flex min-w-0 flex-wrap items-center gap-2">
                                  {nextCat ? (
                                    <span className="border border-brand-border/30 bg-app-bg px-1.5 py-0.5 font-mono text-[10px] font-semibold text-content-secondary">
                                      {nextCat.currency}
                                    </span>
                                  ) : null}
                                  <span className="font-semibold text-content-primary">
                                    {nextCat?.title ?? ev.catalyst.toUpperCase()}
                                  </span>
                                  <span className="font-mono text-xs text-content-tertiary">
                                    {formatReferencePeriod(ev.referencePeriod)}
                                  </span>
                                  {nextCat?.importance === 'tier2' ? (
                                    <span className="border border-brand-border/25 px-1.5 py-0.5 font-mono text-[9px] uppercase text-content-tertiary">
                                      Tier 2
                                    </span>
                                  ) : null}
                                  {ev.timingPrecision === 'day_only' ? (
                                    <span className="border border-brand-yellow/45 bg-brand-yellow/10 px-1.5 py-0.5 font-mono text-[9px] font-semibold uppercase text-brand-yellow">
                                      Tokyo window
                                    </span>
                                  ) : ev.timingPrecision === 'tentative' ? (
                                    <span className="border border-brand-yellow/45 bg-brand-yellow/10 px-1.5 py-0.5 font-mono text-[9px] font-semibold uppercase text-brand-yellow">
                                      Tentative
                                    </span>
                                  ) : null}
                                  {overlaps.length > 0 ? (
                                    <span
                                      title={`Overlaps: ${overlaps.join(', ')}`}
                                      className="border border-brand-yellow/45 bg-brand-yellow/10 px-1.5 py-0.5 font-mono text-[9px] font-semibold uppercase text-brand-yellow"
                                    >
                                      Overlap
                                    </span>
                                  ) : null}
                                </div>
                                <div className="flex flex-wrap items-center gap-3 font-mono text-xs">
                                  <span className="text-content-secondary">
                                    {formatEventScheduleStamp(ev)}
                                  </span>
                                  {ev.valuesSummary.consensusText ? (
                                    <span className="text-content-tertiary">
                                      Est {ev.valuesSummary.consensusText}
                                    </span>
                                  ) : null}
                                  <span className="font-semibold text-brand-peach">Playbook →</span>
                                </div>
                              </Link>
                            </li>
                          )
                        })}
                      </ul>
                    </div>
                  ))}
                </div>
              </div>
            ) : upcomingEvents.length > 0 ? (
              <div className="border-t border-brand-border/25 bg-app-bg/35">
                <div className="px-5 pt-3 pb-1 sm:px-6">
                  <p className="font-mono text-[11px] font-semibold uppercase tracking-[0.14em] text-content-tertiary">
                    Following on schedule
                  </p>
                </div>
                <ul className="divide-y divide-brand-border/15">
                  {upcomingEvents.slice(0, 6).map((ev) => {
                    const nextCat = catalystMap.get(ev.catalyst)
                    const overlaps = ev.overlappingReleases ?? []
                    return (
                      <li key={ev.slug}>
                        <Link
                          to={`/macro/${ev.slug}`}
                          className="flex flex-wrap items-center justify-between gap-3 px-5 py-3 transition-colors hover:bg-app-bg/55 sm:px-6"
                        >
                          <div className="flex min-w-0 flex-wrap items-center gap-2">
                            {isMultiCurrency && nextCat ? (
                              <span className="border border-brand-border/30 bg-app-bg px-1.5 py-0.5 font-mono text-[10px] font-semibold text-content-secondary">
                                {nextCat.currency}
                              </span>
                            ) : null}
                            <span className="font-semibold text-content-primary">
                              {nextCat?.title ?? ev.catalyst.toUpperCase()}
                            </span>
                            <span className="font-mono text-xs text-content-tertiary">
                              {formatReferencePeriod(ev.referencePeriod)}
                            </span>
                            {ev.timingPrecision === 'day_only' ? (
                              <span className="border border-brand-yellow/45 bg-brand-yellow/10 px-1.5 py-0.5 font-mono text-[9px] font-semibold uppercase text-brand-yellow">
                                Tokyo window
                              </span>
                            ) : ev.timingPrecision === 'tentative' ? (
                              <span className="border border-brand-yellow/45 bg-brand-yellow/10 px-1.5 py-0.5 font-mono text-[9px] font-semibold uppercase text-brand-yellow">
                                Tentative
                              </span>
                            ) : null}
                            {overlaps.length > 0 ? (
                              <span
                                title={`Overlaps: ${overlaps.join(', ')}`}
                                className="border border-brand-yellow/45 bg-brand-yellow/10 px-1.5 py-0.5 font-mono text-[9px] font-semibold uppercase text-brand-yellow"
                              >
                                Overlap
                              </span>
                            ) : null}
                          </div>
                          <div className="flex flex-wrap items-center gap-3 font-mono text-xs">
                            <span className="text-content-secondary">
                              {formatEventScheduleStamp(ev)}
                            </span>
                            {ev.valuesSummary.consensusText ? (
                              <span className="text-content-tertiary">
                                Est {ev.valuesSummary.consensusText}
                              </span>
                            ) : null}
                            <span className="font-semibold text-brand-peach">Playbook →</span>
                          </div>
                        </Link>
                      </li>
                    )
                  })}
                </ul>
              </div>
            ) : null}
          </Panel>
        )
      })() : (
        <Panel>
          <EmptyState
            title="No scheduled Macro releases"
            message="No releases match the active filters yet. Reset filters or check back once upcoming dates are verified."
          />
        </Panel>
      )}

      {/* Series Summaries (scales cleanly from 2-col to 3-col 6-card grid) */}
      <section aria-label="Series summaries" className={seriesGridClass}>
        {filteredCatalysts.map((cat) => {
          const summary = manifest.hubSummaries[cat.key]
          const cov = manifest.coverageSummary[cat.key]
          if (!summary || !cov) return null
          const defaultHorizonLabel = `${String(cat.defaultCohortMonths ?? (cat.category === 'central_bank' ? 24 : 12))}m`
          const secondaryIs90m = cat.secondaryHorizon === '90m'
          const inverseUsd = cat.currency !== 'USD'
          const archivedSessions = manifest.events
            .filter((e) => e.catalyst === cat.key && e.activeWindowRevision !== null)
            .sort((a, b) => eventSortTimestampMs(b) - eventSortTimestampMs(a))
          const archivedPresserCount = archivedSessions.filter(
            (e) => e.activePressConferenceWindowRevision != null,
          ).length
          const latestSession = archivedSessions.at(0) ?? null
          const isDayOnlySessionSeries =
            summary.medianAbs15mPct === null &&
            !summary.sparseFallback &&
            latestSession !== null
          return (
            <Panel key={cat.key} className="flex flex-col justify-between p-5">
              <div>
                <div className="flex items-start justify-between gap-3">
                  <div>
                    <div className="flex flex-wrap items-center gap-1.5 font-mono text-[10px]">
                      <span className="font-semibold uppercase tracking-[0.14em] text-brand-peach">
                        {cat.key.toUpperCase()} Series
                      </span>
                      <span className="border border-brand-border/30 bg-app-bg px-1.5 py-0.5 text-content-secondary">
                        {cat.currency}
                      </span>
                      <span className="border border-brand-border/25 bg-app-bg/60 px-1.5 py-0.5 text-content-tertiary">
                        {defaultHorizonLabel} cohort
                      </span>
                      {cat.importance === 'tier2' ? (
                        <span className="border border-brand-border/25 px-1.5 py-0.5 uppercase text-content-tertiary">
                          Tier 2
                        </span>
                      ) : null}
                    </div>
                    <h2 className="mt-1 text-lg font-bold text-content-primary">{cat.title}</h2>
                  </div>
                  <Link
                    to={`/macro/${cat.key}`}
                    className="shrink-0 font-mono text-xs font-semibold text-brand-peach hover:underline"
                  >
                    Series →
                  </Link>
                </div>
                <p className="mt-2 text-xs leading-5 text-content-secondary">
                  {cat.eventBrief?.whatItMeasures ?? cat.seriesDefinition}
                </p>
                {cat.eventBrief ? (
                  <p className="mt-1.5 text-xs leading-5 text-content-tertiary">
                    <strong className="font-semibold text-content-secondary">
                      {inverseUsd ? `Why ${cat.currency} moves PLXY (inverse USD):` : 'Why it moves USD:'}
                    </strong>{' '}
                    {cat.eventBrief.whyItMovesUsd}
                  </p>
                ) : null}

                {summary.medianAbs15mPct !== null ? (
                  <dl className="mt-4 grid grid-cols-3 gap-2 border-t border-brand-border/15 pt-4 font-mono">
                    <div>
                      <dt className="text-[10px] uppercase text-content-tertiary">Comparable</dt>
                      <dd className="mt-1 text-base font-bold text-content-primary">
                        {String(summary.comparableReleaseCount)}
                      </dd>
                    </div>
                    <div>
                      <dt className="text-[10px] uppercase text-content-tertiary">Med |15m|</dt>
                      <dd className="mt-1 text-base font-bold text-content-primary">
                        {formatUnsignedPct(summary.medianAbs15mPct)}
                      </dd>
                    </div>
                    <div>
                      <dt className="text-[10px] uppercase text-content-tertiary">Med 5m range</dt>
                      <dd className="mt-1 text-base font-bold text-content-primary">
                        {formatUnsignedPct(summary.medianFirst5mRangePct)}
                      </dd>
                    </div>
                  </dl>
                ) : summary.sparseFallback ? (
                  <div className="mt-4 border border-brand-border/20 bg-app-bg/50 p-3.5 text-xs">
                    <div className="flex items-center justify-between gap-2">
                      <span className="font-mono text-[10px] uppercase tracking-[0.1em] text-brand-yellow">
                        Sparse history ({String(summary.comparableReleaseCount)} comparable) · Latest replay
                      </span>
                      <Link
                        to={`/macro/${summary.sparseFallback.slug}`}
                        className="font-mono font-semibold text-brand-peach hover:underline"
                      >
                        {summary.sparseFallback.effectiveAt?.slice(0, 10) ?? summary.sparseFallback.slug} →
                      </Link>
                    </div>
                    <dl className="mt-2 grid grid-cols-3 gap-2 font-mono">
                      <div>
                        <dt className="text-[10px] text-content-tertiary">+15m PLXY</dt>
                        <dd className="mt-0.5 font-bold text-content-primary">
                          {formatSignedPct(summary.sparseFallback.return15mPct)}
                        </dd>
                      </div>
                      <div>
                        <dt className="text-[10px] text-content-tertiary">
                          {secondaryIs90m ? '+90m PLXY' : '+60m PLXY'}
                        </dt>
                        <dd className="mt-0.5 font-bold text-content-primary">
                          {formatSignedPct(
                            secondaryIs90m
                              ? (summary.sparseFallback.return90mPct ?? summary.sparseFallback.return60mPct)
                              : summary.sparseFallback.return60mPct,
                          )}
                        </dd>
                      </div>
                      <div>
                        <dt className="text-[10px] text-content-tertiary">1st 5m range</dt>
                        <dd className="mt-0.5 font-bold text-content-primary">
                          {formatUnsignedPct(summary.sparseFallback.rangeWidthPct)}
                        </dd>
                      </div>
                    </dl>
                    <p className="mt-1.5 text-[11px] text-content-tertiary">
                      Basis: {summary.sparseFallback.rangeBasisLabel} · {summary.sparseFallback.evidenceLabel}
                    </p>
                  </div>
                ) : latestSession ? (
                  <dl className="mt-4 grid grid-cols-3 gap-2 border-t border-brand-border/15 pt-4 font-mono">
                    <div>
                      <dt className="text-[10px] uppercase text-content-tertiary">Session replays</dt>
                      <dd className="mt-1 text-base font-bold text-content-primary">
                        {String(archivedSessions.length)}
                      </dd>
                    </div>
                    <div>
                      <dt className="text-[10px] uppercase text-content-tertiary">Presser replays</dt>
                      <dd className="mt-1 text-base font-bold text-content-primary">
                        {String(archivedPresserCount)}
                      </dd>
                    </div>
                    <div>
                      <dt className="text-[10px] uppercase text-content-tertiary">Latest rate</dt>
                      <dd className="mt-1 text-base font-bold text-content-primary">
                        <Link
                          to={`/macro/${latestSession.slug}`}
                          className="text-brand-peach hover:underline"
                        >
                          {latestSession.valuesSummary.firstActualText ?? 'Replay'} →
                        </Link>
                      </dd>
                    </div>
                  </dl>
                ) : (
                  <p className="mt-4 border-t border-brand-border/15 pt-3 text-xs text-content-tertiary">
                    No comparable minute-aligned price paths imported yet.
                  </p>
                )}
              </div>

              <div className="mt-4 flex flex-wrap items-center justify-between gap-2 border-t border-brand-border/15 pt-3 font-mono text-[11px] text-content-tertiary">
                <span>
                  {isDayOnlySessionSeries
                    ? 'Window: Raw PLXY session + 06:30 UTC presser'
                    : `Range basis: ${summary.rangeBasisLabel}`}
                </span>
                <span>
                  {isDayOnlySessionSeries
                    ? `Coverage: ${String(archivedSessions.length)}/${String(cov.total)} dual-window · day_only`
                    : `Coverage: ${String(cov.price)}/${String(cov.total)} price · ${String(cov.surprise)} surprise`}
                </span>
              </div>
            </Panel>
          )
        })}
      </section>

      {/* Latest Replays */}
      <Panel className="overflow-hidden">
        <div className="flex flex-wrap items-center justify-between gap-2 border-b border-brand-border/20 px-5 py-3.5">
          <h2 className="text-sm font-semibold uppercase tracking-[0.12em] text-brand-peach">
            Latest Replays
          </h2>
          <span className="font-mono text-[11px] text-content-tertiary">
            {hasExtendedWindows ? 'Frozen PLXY release windows' : 'Frozen 76-minute PLXY windows'}
          </span>
        </div>
        {latestReplays.length > 0 ? (
          <ul className="divide-y divide-brand-border/15">
            {latestReplays.map((ev) => {
              const cat = catalystMap.get(ev.catalyst)
              const use90m = ev.windowPostMinutes === 90 || cat?.windowPostMinutes === 90
              const isDayOnly = ev.timingPrecision === 'day_only' && ev.effectiveAt === null
              return (
                <li key={ev.slug}>
                  <Link
                    to={`/macro/${ev.slug}`}
                    className="flex flex-wrap items-center justify-between gap-3 px-5 py-3.5 transition-colors hover:bg-app-bg/40"
                  >
                    <div>
                      <div className="flex flex-wrap items-center gap-2">
                        {isMultiCurrency && cat ? (
                          <span className="border border-brand-border/30 bg-app-bg px-1.5 py-0.5 font-mono text-[10px] font-semibold text-content-secondary">
                            {cat.currency}
                          </span>
                        ) : null}
                        <span className="font-semibold text-content-primary">
                          {cat?.shortTitle ?? ev.catalyst.toUpperCase()}
                        </span>
                        <span className="font-mono text-xs text-content-tertiary">
                          {(ev.effectiveAt ?? ev.originalScheduledAt).slice(0, 10)} ({formatReferencePeriod(ev.referencePeriod)})
                        </span>
                      </div>
                      <p className="mt-0.5 text-[11px] text-content-tertiary">
                        {ev.evidenceLabel}
                        {ev.valuesSummary.firstActualText
                          ? ` · First actual ${ev.valuesSummary.firstActualText}`
                          : ''}
                      </p>
                    </div>
                    <div className="flex items-center gap-4 font-mono text-xs">
                      {isDayOnly ? (
                        <span className="text-content-secondary">Session replay</span>
                      ) : (
                        <>
                          <span>
                            +15m{' '}
                            <strong
                              className={
                                (ev.return15mPct ?? 0) > 0
                                  ? 'text-positive'
                                  : (ev.return15mPct ?? 0) < 0
                                    ? 'text-brand-orange'
                                    : 'text-content-primary'
                              }
                            >
                              {formatSignedPct(ev.return15mPct)}
                            </strong>
                          </span>
                          <span>
                            {use90m ? '+90m' : '+60m'}{' '}
                            <strong className="text-content-primary">
                              {formatSignedPct(use90m ? (ev.return90mPct ?? ev.return60mPct) : ev.return60mPct)}
                            </strong>
                          </span>
                        </>
                      )}
                      <span className="text-brand-peach">Replay →</span>
                    </div>
                  </Link>
                </li>
              )
            })}
          </ul>
        ) : (
          <EmptyState
            title="No archived replays yet"
            message="Completed release windows will appear here after archival."
          />
        )}
      </Panel>

      <EvidenceNote
        evidenceLabel={`Publication ${manifest.publicationId}`}
        disclosure={`As of ${formatUtc(manifest.asOf)} · Basket ${manifest.expectedBasket.seriesId}`}
        staleNotice={manifestQuery.isStaleData}
        showPlxyPrimer
      />
    </div>
  )
}
