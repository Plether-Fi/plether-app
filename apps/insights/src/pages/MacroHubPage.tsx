import { useMemo, useState } from 'react'
import { Link } from 'react-router-dom'
import { selectPrimaryMacroEvent, useMacroManifest } from '../api/macro'
import { StatusPill } from '../components/StatusPill'
import { EmptyState, ErrorState, LoadingState, Panel } from '../components/ui'
import { useProtocolContext } from '../hooks/useProtocolContext'
import { EvidenceNote } from '../macro/EvidenceNote'
import { MacroCountdown } from '../macro/MacroCountdown'
import { formatSignedPct, formatUnsignedPct } from '../macro/math.ts'
import type {
  MacroHubSparklinePoint,
  MacroManifestEventSummary,
} from '../macro/types.ts'
import { resolveMacroTradeCta } from '../utils/chain'
import { formatUtc } from '../utils/format'

function signedReturnClass(val: number | null | undefined): string {
  if (val == null || val === 0) return 'text-content-secondary'
  return val > 0 ? 'text-positive' : 'text-brand-orange'
}

function MiniReactionSparkline({
  points,
  windowPostMinutes = 60,
  showPresserMarker,
  endReturnPct,
  heightClass = 'h-12',
  wide = false,
  ariaLabel,
}: {
  points: readonly MacroHubSparklinePoint[]
  windowPostMinutes?: 60 | 90
  showPresserMarker?: boolean
  endReturnPct: number | null | undefined
  heightClass?: string
  wide?: boolean
  ariaLabel: string
}) {
  if (points.length < 2) return null

  const width = wide ? 560 : 220
  const height = wide ? 74 : 52
  const padX = wide ? 8 : 6
  const padTop = wide ? 8 : 6
  const padBottom = wide ? 18 : 14
  const plotW = width - padX * 2
  const plotH = height - padTop - padBottom
  const spanMinutes = 15 + windowPostMinutes
  const labelFontSize = wide ? '10' : '8.5'

  const vals = points.map((p) => p.returnPct)
  const minV = Math.min(0, ...vals)
  const maxV = Math.max(0, ...vals)
  const span = Math.max(maxV - minV, 0.08)

  const toX = (offset: number) => padX + ((offset + 15) / spanMinutes) * plotW
  const toY = (val: number) => padTop + (1 - (val - minV) / span) * plotH

  const zeroY = toY(0)
  const tX = toX(0)
  const x15 = wide ? toX(15) : null
  const presserX = showPresserMarker ?? windowPostMinutes === 90 ? toX(30) : null

  const pathD = points
    .map((pt, idx) => `${idx === 0 ? 'M' : 'L'}${toX(pt.offsetMinutes).toFixed(1)},${toY(pt.returnPct).toFixed(1)}`)
    .join(' ')

  const endPt = points[points.length - 1]
  const endX = toX(endPt.offsetMinutes)
  const endY = toY(endPt.returnPct)
  const refVal = endReturnPct ?? endPt.returnPct
  const stroke =
    refVal > 0
      ? 'var(--color-positive)'
      : refVal < 0
        ? 'var(--color-brand-orange)'
        : 'var(--color-brand-peach)'

  return (
    <svg
      viewBox={`0 0 ${String(width)} ${String(height)}`}
      className={`block w-full ${heightClass}`}
      role="img"
      aria-label={ariaLabel}
    >
      <line
        x1={padX}
        y1={zeroY.toFixed(1)}
        x2={width - padX}
        y2={zeroY.toFixed(1)}
        stroke="var(--color-brand-border)"
        strokeOpacity={0.28}
        strokeWidth={1}
        strokeDasharray="3 3"
      />
      <line
        x1={tX.toFixed(1)}
        y1={padTop - 2}
        x2={tX.toFixed(1)}
        y2={padTop + plotH + 2}
        stroke="var(--color-brand-yellow)"
        strokeOpacity={0.55}
        strokeWidth={1}
        strokeDasharray="2 2"
      />
      {presserX !== null ? (
        <line
          x1={presserX.toFixed(1)}
          y1={padTop - 2}
          x2={presserX.toFixed(1)}
          y2={padTop + plotH + 2}
          stroke="var(--color-chart-blue, #7cc4fa)"
          strokeOpacity={0.5}
          strokeWidth={1}
          strokeDasharray="2 2"
        />
      ) : null}
      <path
        d={pathD}
        fill="none"
        stroke={stroke}
        strokeWidth={2}
        strokeLinecap="round"
        strokeLinejoin="round"
      />
      <circle cx={endX.toFixed(1)} cy={endY.toFixed(1)} r={4.5} fill={stroke} fillOpacity={0.22} />
      <circle cx={endX.toFixed(1)} cy={endY.toFixed(1)} r={2.3} fill={stroke} />
      <text
        x={padX}
        y={height - 3}
        fill="var(--color-content-tertiary, #c4a9b5)"
        fontSize={labelFontSize}
        fontFamily="ui-monospace, SFMono-Regular, Menlo, monospace"
      >
        −15m
      </text>
      <text
        x={tX.toFixed(1)}
        y={height - 3}
        textAnchor="middle"
        fill="var(--color-brand-yellow)"
        fontSize={labelFontSize}
        fontFamily="ui-monospace, SFMono-Regular, Menlo, monospace"
      >
        T
      </text>
      {x15 !== null ? (
        <text
          x={x15.toFixed(1)}
          y={height - 3}
          textAnchor="middle"
          fill="var(--color-content-tertiary, #c4a9b5)"
          fontSize={labelFontSize}
          fontFamily="ui-monospace, SFMono-Regular, Menlo, monospace"
        >
          +15m
        </text>
      ) : null}
      {wide && presserX !== null ? (
        <text
          x={presserX.toFixed(1)}
          y={height - 3}
          textAnchor="middle"
          fill="var(--color-chart-blue, #7cc4fa)"
          fontSize={labelFontSize}
          fontFamily="ui-monospace, SFMono-Regular, Menlo, monospace"
        >
          Presser (+30m)
        </text>
      ) : null}
      <text
        x={width - padX}
        y={height - 3}
        textAnchor="end"
        fill="var(--color-content-tertiary, #c4a9b5)"
        fontSize={labelFontSize}
        fontFamily="ui-monospace, SFMono-Regular, Menlo, monospace"
      >
        +{String(windowPostMinutes)}m
      </text>
    </svg>
  )
}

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

type SeriesSortKey = 'schedule' | 'move15m' | 'range5m'

export function MacroHubPage() {
  const protocol = useProtocolContext()
  const manifestQuery = useMacroManifest()
  const [clockTickMs, setClockTickMs] = useState(() => Date.now())
  const [scheduleView, setScheduleView] = useState<'next' | 'quarter'>('next')
  const [seriesSort, setSeriesSort] = useState<SeriesSortKey>('schedule')
  const [expandedBriefs, setExpandedBriefs] = useState<ReadonlySet<string>>(() => new Set())

  const manifest = manifestQuery.data?.manifest

  const catalystMap = useMemo(
    () => new Map((manifest?.catalysts ?? []).map((c) => [c.key, c])),
    [manifest],
  )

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
  const primary = selectPrimaryMacroEvent(manifest, correctedNowMs, manifest.events)

  const allUpcoming = manifest.events
    .filter((ev) => {
      if (ev.schedulingStatus !== 'scheduled' && ev.schedulingStatus !== 'rescheduled') return false
      return eventSortTimestampMs(ev) > correctedNowMs
    })
    .sort((a, b) => eventSortTimestampMs(a) - eventSortTimestampMs(b))

  const upcomingEvents = allUpcoming.filter((ev) => ev.slug !== primary?.event.slug)

  const quarterEvents = allUpcoming.filter(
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

  const nextTimestampByCatalyst = new Map<string, number>()
  for (const ev of allUpcoming) {
    if (!nextTimestampByCatalyst.has(ev.catalyst)) {
      nextTimestampByCatalyst.set(ev.catalyst, eventSortTimestampMs(ev))
    }
  }

  const sortedCatalysts = [...manifest.catalysts].sort((a, b) => {
    if (seriesSort === 'move15m') {
      const av = manifest.hubSummaries[a.key]?.medianAbs15mPct ?? -1
      const bv = manifest.hubSummaries[b.key]?.medianAbs15mPct ?? -1
      if (bv !== av) return bv - av
    } else if (seriesSort === 'range5m') {
      const av = manifest.hubSummaries[a.key]?.medianFirst5mRangePct ?? -1
      const bv = manifest.hubSummaries[b.key]?.medianFirst5mRangePct ?? -1
      if (bv !== av) return bv - av
    }
    const at = nextTimestampByCatalyst.get(a.key) ?? Number.POSITIVE_INFINITY
    const bt = nextTimestampByCatalyst.get(b.key) ?? Number.POSITIVE_INFINITY
    return at - bt
  })

  const latestReplays = manifest.events
    .filter((ev) => ev.activeWindowRevision !== null)
    .sort((a, b) => eventSortTimestampMs(b) - eventSortTimestampMs(a))
    .slice(0, 6)

  const tradeCta = resolveMacroTradeCta({
    confirmedChainId: protocol.chainId,
    manifestNetwork: manifest.network,
    macroTag: 'hub',
  })

  const isMultiCurrency = new Set(manifest.catalysts.map((c) => c.currency)).size > 1
  const hasExtendedWindows = manifest.catalysts.some(
    (c) => c.windowPostMinutes === 90 || c.category === 'central_bank',
  )
  const seriesGridClass =
    sortedCatalysts.length >= 3
      ? 'grid grid-cols-1 items-start gap-6 md:grid-cols-2 xl:grid-cols-3'
      : 'grid grid-cols-1 items-start gap-6 md:grid-cols-2'

  const discovery = manifest.featuredDiscovery ?? null
  const primaryCat = primary ? catalystMap.get(primary.event.catalyst) : undefined
  const primarySummary = primary ? manifest.hubSummaries[primary.event.catalyst] : undefined
  const primaryLatestReplay = primarySummary?.latestReplay ?? null
  const primaryHeroUse90m =
    primaryLatestReplay?.windowPostMinutes === 90 || primaryCat?.secondaryHorizon === '90m'
  const primaryLatestEndReturn = primaryLatestReplay
    ? primaryHeroUse90m
      ? (primaryLatestReplay.return90mPct ?? primaryLatestReplay.return60mPct)
      : primaryLatestReplay.return60mPct
    : null
  const heroPreviewSummary =
    primarySummary != null &&
    (primarySummary.medianAbs15mPct !== null || primaryLatestReplay !== null)
      ? primarySummary
      : null

  return (
    <div className="space-y-6">
      {/* Compact utility header so the Discovery + Next Catalyst split sits cleanly above the fold */}
      <header className="flex flex-wrap items-center justify-between gap-2">
        <p className="font-mono text-xs font-semibold uppercase tracking-[0.16em] text-brand-peach">
          Plether Macro · The USD Event Lab
        </p>
        <div className="flex flex-wrap items-center gap-2 text-xs font-semibold">
          <Link
            to="/macro/methodology"
            className="border border-brand-border/35 bg-app-bg px-3 py-1.5 text-content-secondary transition-colors hover:border-brand-peach hover:text-content-primary"
          >
            Methodology
          </Link>
          {tradeCta ? (
            <a
              href={tradeCta.href}
              target="_blank"
              rel="noopener noreferrer"
              className="border border-brand-border/35 bg-surface-panel px-3 py-1.5 text-brand-peach transition-colors hover:border-brand-peach hover:bg-brand-peach hover:text-app-bg"
            >
              {tradeCta.label} ↗
            </a>
          ) : null}
        </div>
      </header>

      {/* Above-the-Fold Split Hero: Featured Discovery (left) + Next Catalyst Countdown (right) */}
      <section aria-label="Featured macro finding and next catalyst" className="grid grid-cols-1 gap-4 lg:grid-cols-12">
        {discovery ? (
          <Panel className="overflow-hidden border-brand-peach/45 lg:col-span-7">
            <Link
              to={`/macro/${discovery.slug}`}
              data-testid="featured-discovery-card"
              className="group flex h-full flex-col justify-between gap-4 p-5 transition-colors hover:bg-app-bg/55 focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-inset focus-visible:ring-brand-peach sm:p-6"
            >
              <div className="space-y-3">
                <div className="flex flex-wrap items-center gap-2 font-mono text-[11px]">
                  <span className="border border-brand-peach/50 bg-brand-peach/15 px-2 py-0.5 font-semibold uppercase tracking-[0.12em] text-brand-peach">
                    Featured replay · {discovery.catalyst.toUpperCase()}
                  </span>
                </div>

                <h1 className="text-2xl font-bold leading-snug tracking-tight text-content-primary transition-colors group-hover:text-brand-peach sm:text-[28px]">
                  {discovery.headline}
                </h1>

                <p className="flex flex-wrap items-baseline gap-x-2 gap-y-1 font-mono text-xs text-content-secondary sm:text-sm">
                  <span className="text-content-tertiary">{discovery.dateLabel}</span>
                  {discovery.return1mPct !== null ? (
                    <>
                      <span aria-hidden="true" className="text-content-tertiary">
                        ·
                      </span>
                      <span>
                        <strong className={`font-bold tabular-nums ${signedReturnClass(discovery.return1mPct)}`}>
                          {formatSignedPct(discovery.return1mPct)}
                        </strong>{' '}
                        <span className="text-content-tertiary">at 1m</span>
                      </span>
                    </>
                  ) : null}
                  <span aria-hidden="true" className="text-content-tertiary">
                    ·
                  </span>
                  <span>
                    <strong className={`font-bold tabular-nums ${signedReturnClass(discovery.return15mPct)}`}>
                      {formatSignedPct(discovery.return15mPct)}
                    </strong>{' '}
                    <span className="text-content-tertiary">at 15m</span>
                  </span>
                  {discovery.return60mPct !== null ? (
                    <>
                      <span aria-hidden="true" className="text-content-tertiary">
                        ·
                      </span>
                      <span>
                        <strong className={`font-bold tabular-nums ${signedReturnClass(discovery.return60mPct)}`}>
                          {formatSignedPct(discovery.return60mPct)}
                        </strong>{' '}
                        <span className="text-content-tertiary">at 60m</span>
                      </span>
                    </>
                  ) : null}
                </p>
              </div>

              <div className="space-y-3">
                {discovery.sparklinePoints.length >= 2 ? (
                  <div className="border border-brand-border/20 bg-app-bg/55 px-3 py-2 transition-colors group-hover:border-brand-peach/50">
                    <MiniReactionSparkline
                      points={discovery.sparklinePoints}
                      windowPostMinutes={60}
                      showPresserMarker={discovery.windowPostMinutes === 90}
                      endReturnPct={discovery.return60mPct ?? discovery.return15mPct}
                      heightClass="h-16 sm:h-[74px]"
                      wide
                      ariaLabel={`${discovery.catalystShortTitle} ${discovery.dateLabel} PLXY reaction path`}
                    />
                  </div>
                ) : null}

                <span className="inline-flex items-center gap-1.5 font-mono text-xs font-semibold text-brand-peach group-hover:underline">
                  <span>Replay the move</span>
                  <span aria-hidden="true">→</span>
                </span>
              </div>
            </Link>
          </Panel>
        ) : (
          <Panel className="flex flex-col justify-center p-5 sm:p-6 lg:col-span-7">
            <h1 className="text-2xl font-bold tracking-tight text-content-primary sm:text-3xl">
              {isMultiCurrency
                ? 'How the dollar reacts to global macro catalysts.'
                : 'How the dollar reacts to US macro prints.'}
            </h1>
            <p className="mt-2 text-sm leading-6 text-content-secondary">
              {isMultiCurrency || hasExtendedWindows
                ? 'Measured PLXY surprise reactions, central-bank statement-vs-presser reversals, early adverse range, and live oracle replays.'
                : 'Prior NFP and CPI surprise outcomes, early adverse range, and live PLXY minute replays from published oracle candles.'}
            </p>
          </Panel>
        )}

        {primary ? (
          <Panel className="flex flex-col justify-between overflow-hidden border-brand-border/35 lg:col-span-5">
            <Link
              to={`/macro/${primary.event.slug}`}
              data-testid="primary-macro-event-link"
              className="group flex flex-1 flex-col justify-between gap-4 p-5 transition-colors hover:bg-app-bg/55 focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-inset focus-visible:ring-brand-peach sm:p-6"
            >
              <div className="space-y-2">
                <div className="flex flex-wrap items-center gap-2">
                  <StatusPill
                    tone={primary.kind === 'live' ? 'live' : primary.kind === 'upcoming' ? 'ready' : 'unknown'}
                    label={
                      primary.kind === 'live'
                        ? 'Live event window'
                        : primary.kind === 'upcoming'
                          ? `Next ${primaryCat?.currency ?? 'USD'} catalyst`
                          : 'Latest replay · no upcoming event scheduled'
                    }
                  />
                  {primaryCat ? (
                    <span className="border border-brand-border/30 bg-app-bg px-1.5 py-0.5 font-mono text-[10px] font-semibold uppercase text-content-secondary">
                      {primaryCat.currency}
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
                </div>

                <h2 className="text-xl font-bold text-content-primary transition-colors group-hover:text-brand-peach sm:text-2xl">
                  {primaryCat?.title ?? primary.event.catalyst.toUpperCase()}
                </h2>

                <p className="font-mono text-xs text-content-secondary sm:text-sm">
                  {formatEventScheduleStamp(primary.event)}
                  {primary.event.valuesSummary.previousText
                    ? ` · Prev ${primary.event.valuesSummary.previousText}`
                    : ''}
                  {primary.event.valuesSummary.consensusText
                    ? ` · Est ${primary.event.valuesSummary.consensusText}`
                    : ''}
                </p>
              </div>

              {primary.kind !== 'replay' ? (
                <div className="border border-brand-border/30 bg-app-bg px-4 py-2.5 transition-colors group-hover:border-brand-peach/60">
                  <MacroCountdown
                    effectiveAt={primary.event.effectiveAt}
                    schedulingStatus={primary.event.schedulingStatus}
                    timingPrecision={primary.event.timingPrecision}
                    sessionWindowLabel={primary.event.sessionWindow?.label}
                    windowPostMinutes={primary.event.windowPostMinutes ?? primaryCat?.windowPostMinutes ?? 60}
                    serverClockOffsetMs={offsetMs}
                    onPhaseBoundary={(now) => {
                      setClockTickMs(now - offsetMs)
                    }}
                  />
                </div>
              ) : null}
            </Link>

            {heroPreviewSummary ? (
              <div
                data-testid="hero-historical-preview"
                className="space-y-1 border-t border-brand-border/20 bg-app-bg/45 px-5 py-3.5 font-mono text-xs sm:px-6"
              >
                {heroPreviewSummary.medianAbs15mPct !== null ? (
                  <p className="flex flex-wrap items-baseline gap-x-2 gap-y-0.5 text-content-secondary">
                    <span>
                      Median 15m{' '}
                      <strong className="font-bold tabular-nums text-content-primary">
                        {formatUnsignedPct(heroPreviewSummary.medianAbs15mPct)}
                      </strong>
                    </span>
                    <span aria-hidden="true" className="text-content-tertiary">
                      ·
                    </span>
                    <span>
                      5m range{' '}
                      <strong className="font-bold tabular-nums text-content-primary">
                        {formatUnsignedPct(heroPreviewSummary.medianFirst5mRangePct)}
                      </strong>
                    </span>
                    <span className="text-[11px] text-content-tertiary">
                      (n={String(heroPreviewSummary.comparableReleaseCount)})
                    </span>
                  </p>
                ) : null}

                {primaryLatestReplay ? (
                  <p className="flex flex-wrap items-baseline gap-x-1.5 gap-y-0.5 text-content-secondary">
                    <span>
                      Last release{' '}
                      <Link
                        to={`/macro/${primaryLatestReplay.slug}`}
                        className="text-brand-peach underline-offset-2 hover:underline"
                      >
                        ({primaryLatestReplay.effectiveAt?.slice(0, 10) ?? primaryLatestReplay.slug})
                      </Link>
                    </span>
                    <span className="inline-flex items-baseline gap-1 font-bold tabular-nums">
                      <span className={signedReturnClass(primaryLatestReplay.return15mPct)}>
                        {formatSignedPct(primaryLatestReplay.return15mPct)}
                      </span>
                      {primaryLatestEndReturn !== null ? (
                        <>
                          <span className="font-normal text-content-tertiary" aria-hidden="true">
                            →
                          </span>
                          <span className={signedReturnClass(primaryLatestEndReturn)}>
                            {formatSignedPct(primaryLatestEndReturn)}
                          </span>
                        </>
                      ) : null}
                    </span>
                  </p>
                ) : null}
              </div>
            ) : null}
          </Panel>
        ) : (
          <Panel className="lg:col-span-5">
            <EmptyState
              title="No scheduled Macro releases"
              message="Check back once upcoming release dates are verified."
            />
          </Panel>
        )}
      </section>

      {/* High-priority Replays & Upcoming Schedule directly below the hero */}
      {latestReplays.length > 0 || upcomingEvents.length > 0 || (scheduleView === 'quarter' && quarterMonthGroups.length > 0) ? (
        <div
          className={
            upcomingEvents.length > 0 || (scheduleView === 'quarter' && quarterMonthGroups.length > 0)
              ? 'grid grid-cols-1 items-start gap-6 lg:grid-cols-12'
              : 'grid grid-cols-1 gap-6'
          }
        >
          {/* Left (first on mobile): Latest Replays — surfaces measured proof right under the hero */}
          <Panel
            className={`overflow-hidden ${
              upcomingEvents.length > 0 || (scheduleView === 'quarter' && quarterMonthGroups.length > 0)
                ? 'lg:col-span-7'
                : ''
            }`}
          >
            <div className="flex flex-wrap items-center justify-between gap-2 border-b border-brand-border/20 px-5 py-3.5">
              <h2 className="text-xs font-semibold uppercase tracking-[0.14em] text-brand-peach">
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
                        className="group flex flex-wrap items-center justify-between gap-3 px-5 py-3 transition-colors hover:bg-app-bg/55"
                      >
                        <div>
                          <div className="flex flex-wrap items-center gap-2">
                            {isMultiCurrency && cat ? (
                              <span className="border border-brand-border/30 bg-app-bg px-1.5 py-0.5 font-mono text-[10px] font-semibold text-content-secondary">
                                {cat.currency}
                              </span>
                            ) : null}
                            <span className="font-semibold text-content-primary transition-colors group-hover:text-brand-peach">
                              {cat?.shortTitle ?? ev.catalyst.toUpperCase()}
                            </span>
                            <span className="font-mono text-xs text-content-tertiary">
                              {(ev.effectiveAt ?? ev.originalScheduledAt).slice(0, 10)}
                            </span>
                          </div>
                          <p className="mt-0.5 text-[11px] text-content-tertiary">
                            {ev.valuesSummary.firstActualText
                              ? `Actual ${ev.valuesSummary.firstActualText}`
                              : ev.evidenceLabel}
                            {ev.surpriseLabel ? ` · ${ev.surpriseLabel}` : ''}
                          </p>
                        </div>
                        <div className="flex items-center gap-3 font-mono text-xs">
                          {isDayOnly ? (
                            <span className="text-content-secondary">Session replay</span>
                          ) : (
                            <>
                              <span>
                                +15m{' '}
                                <strong className={signedReturnClass(ev.return15mPct)}>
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

          {/* Right: Following on Schedule / Inline 90-day Calendar */}
          {scheduleView === 'quarter' && quarterMonthGroups.length > 0 ? (
            <Panel className="overflow-hidden lg:col-span-5">
              <div data-testid="upcoming-quarter-calendar">
                <div className="flex flex-wrap items-center justify-between gap-2 border-b border-brand-border/20 px-5 py-3.5">
                  <p className="font-mono text-xs font-semibold uppercase tracking-[0.14em] text-brand-peach">
                    Upcoming Quarter ({String(quarterEvents.length)})
                  </p>
                  <button
                    type="button"
                    data-schedule-view="next"
                    onClick={() => {
                      setScheduleView('next')
                    }}
                    className="font-mono text-[11px] font-semibold text-content-secondary transition-colors hover:text-brand-peach"
                  >
                    Compact queue
                  </button>
                </div>
                <div className="divide-y divide-brand-border/20">
                  {quarterMonthGroups.map((group) => (
                    <div key={group.key}>
                      <div className="bg-app-bg/45 px-5 py-1.5 font-mono text-[10px] font-semibold uppercase tracking-[0.14em] text-content-tertiary">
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
                                className="group flex flex-wrap items-center justify-between gap-2 px-5 py-3 transition-colors hover:bg-app-bg/55"
                              >
                                <div className="flex min-w-0 flex-wrap items-center gap-1.5">
                                  {nextCat ? (
                                    <span className="border border-brand-border/30 bg-app-bg px-1.5 py-0.5 font-mono text-[10px] font-semibold text-content-secondary">
                                      {nextCat.currency}
                                    </span>
                                  ) : null}
                                  <span className="text-sm font-semibold text-content-primary transition-colors group-hover:text-brand-peach">
                                    {nextCat?.shortTitle ?? ev.catalyst.toUpperCase()}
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
                                <span className="font-mono text-xs text-content-secondary">
                                  {formatEventScheduleStamp(ev)}
                                </span>
                              </Link>
                            </li>
                          )
                        })}
                      </ul>
                    </div>
                  ))}
                </div>
              </div>
            </Panel>
          ) : upcomingEvents.length > 0 ? (
            <Panel className="overflow-hidden lg:col-span-5">
              <div className="flex flex-wrap items-center justify-between gap-2 border-b border-brand-border/20 px-5 py-3.5">
                <p className="font-mono text-xs font-semibold uppercase tracking-[0.14em] text-content-tertiary">
                  Following on schedule
                </p>
                {quarterEvents.length > 1 ? (
                  <button
                    type="button"
                    data-schedule-view="quarter"
                    onClick={() => {
                      setScheduleView('quarter')
                    }}
                    className="font-mono text-[11px] font-semibold text-brand-peach transition-colors hover:underline"
                  >
                    Full quarter ({String(quarterEvents.length)}) →
                  </button>
                ) : null}
              </div>
              <ul className="divide-y divide-brand-border/15">
                {upcomingEvents.slice(0, 6).map((ev) => {
                  const nextCat = catalystMap.get(ev.catalyst)
                  const overlaps = ev.overlappingReleases ?? []
                  return (
                    <li key={ev.slug}>
                      <Link
                        to={`/macro/${ev.slug}`}
                        className="group flex flex-wrap items-center justify-between gap-2 px-5 py-3 transition-colors hover:bg-app-bg/55"
                      >
                        <div className="flex min-w-0 flex-wrap items-center gap-1.5">
                          {isMultiCurrency && nextCat ? (
                            <span className="border border-brand-border/30 bg-app-bg px-1.5 py-0.5 font-mono text-[10px] font-semibold text-content-secondary">
                              {nextCat.currency}
                            </span>
                          ) : null}
                          <span className="text-sm font-semibold text-content-primary transition-colors group-hover:text-brand-peach">
                            {nextCat?.shortTitle ?? ev.catalyst.toUpperCase()}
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
                        <span className="font-mono text-xs text-content-secondary">
                          {formatEventScheduleStamp(ev)}
                        </span>
                      </Link>
                    </li>
                  )
                })}
              </ul>
            </Panel>
          ) : null}
        </div>
      ) : null}

      {/* Series Summaries (ranked by schedule, median |15m| move, or opening 5m range) */}
      <section aria-label="Series summaries" className="space-y-3">
        {sortedCatalysts.length >= 3 ? (
          <div className="flex flex-wrap items-center justify-between gap-2">
            <h2 className="font-mono text-xs font-semibold uppercase tracking-[0.14em] text-content-tertiary">
              Catalyst Playbooks ({String(sortedCatalysts.length)})
            </h2>
            <div className="flex flex-wrap items-center gap-1.5 font-mono text-[11px]" role="group" aria-label="Sort catalyst playbooks">
              <span className="text-content-tertiary">Sort:</span>
              {(
                [
                  { value: 'schedule', label: 'Next up' },
                  { value: 'move15m', label: 'Biggest |15m|' },
                  { value: 'range5m', label: 'Widest 5m range' },
                ] as const
              ).map((opt) => {
                const active = seriesSort === opt.value
                return (
                  <button
                    key={opt.value}
                    type="button"
                    aria-pressed={active}
                    data-series-sort={opt.value}
                    onClick={() => {
                      setSeriesSort(opt.value)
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
          </div>
        ) : null}

        <div className={seriesGridClass}>
          {sortedCatalysts.map((cat) => {
          const summary = manifest.hubSummaries[cat.key]
          const cov = manifest.coverageSummary[cat.key]
          if (!summary || !cov) return null
          const activeHorizonLabel = `${String(summary.activeHorizonMonths ?? cat.defaultCohortMonths ?? (cat.category === 'central_bank' ? 24 : 12))}m`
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
          const latestReplay = summary.latestReplay ?? null
          const latestEndReturn = latestReplay
            ? secondaryIs90m
              ? (latestReplay.return90mPct ?? latestReplay.return60mPct)
              : latestReplay.return60mPct
            : null
          const briefOpen = expandedBriefs.has(cat.key)
          const briefToggleLabel = inverseUsd
            ? `Why ${cat.currency} moves PLXY (inverse USD)`
            : 'Why it moves USD'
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
                        {activeHorizonLabel} cohort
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

                {summary.medianAbs15mPct !== null ? (
                  <dl className="mt-4 grid grid-cols-3 gap-2 border-t border-brand-border/15 pt-4 font-mono">
                    <div>
                      <dt className="text-[10px] uppercase text-content-tertiary">Comparable</dt>
                      <dd className="mt-1 text-lg font-bold tabular-nums text-content-primary">
                        {String(summary.comparableReleaseCount)}
                      </dd>
                    </div>
                    <div>
                      <dt className="text-[10px] uppercase text-content-tertiary">Med |15m|</dt>
                      <dd className="mt-1 text-lg font-bold tabular-nums text-content-primary">
                        {formatUnsignedPct(summary.medianAbs15mPct)}
                      </dd>
                    </div>
                    <div>
                      <dt className="text-[10px] uppercase text-content-tertiary">Med 5m range</dt>
                      <dd className="mt-1 text-lg font-bold tabular-nums text-content-primary">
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
                        <dd className="mt-0.5 text-base font-bold tabular-nums text-content-primary">
                          {formatSignedPct(summary.sparseFallback.return15mPct)}
                        </dd>
                      </div>
                      <div>
                        <dt className="text-[10px] text-content-tertiary">
                          {secondaryIs90m ? '+90m PLXY' : '+60m PLXY'}
                        </dt>
                        <dd className="mt-0.5 text-base font-bold tabular-nums text-content-primary">
                          {formatSignedPct(
                            secondaryIs90m
                              ? (summary.sparseFallback.return90mPct ?? summary.sparseFallback.return60mPct)
                              : summary.sparseFallback.return60mPct,
                          )}
                        </dd>
                      </div>
                      <div>
                        <dt className="text-[10px] text-content-tertiary">1st 5m range</dt>
                        <dd className="mt-0.5 text-base font-bold tabular-nums text-content-primary">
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
                      <dd className="mt-1 text-lg font-bold tabular-nums text-content-primary">
                        {String(archivedSessions.length)}
                      </dd>
                    </div>
                    <div>
                      <dt className="text-[10px] uppercase text-content-tertiary">Presser replays</dt>
                      <dd className="mt-1 text-lg font-bold tabular-nums text-content-primary">
                        {String(archivedPresserCount)}
                      </dd>
                    </div>
                    <div>
                      <dt className="text-[10px] uppercase text-content-tertiary">Latest rate</dt>
                      <dd className="mt-1 text-lg font-bold tabular-nums text-content-primary">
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

                {latestReplay && latestReplay.sparklinePoints.length >= 2 ? (
                  <Link
                    to={`/macro/${latestReplay.slug}`}
                    className="mt-4 block border border-brand-border/20 bg-app-bg/50 px-3 py-2.5 transition-colors hover:border-brand-peach"
                  >
                    <div className="mb-1.5 flex items-baseline justify-between gap-2 font-mono text-[11px]">
                      <span className="text-content-tertiary">
                        Last · {latestReplay.effectiveAt?.slice(0, 10) ?? latestReplay.slug}
                      </span>
                      <span className="font-semibold tabular-nums">
                        <span className={signedReturnClass(latestReplay.return15mPct)}>
                          {formatSignedPct(latestReplay.return15mPct)}
                        </span>
                        {latestEndReturn !== null ? (
                          <>
                            <span className="mx-1 text-content-tertiary">→</span>
                            <span className={signedReturnClass(latestEndReturn)}>
                              {formatSignedPct(latestEndReturn)}
                            </span>
                          </>
                        ) : null}
                      </span>
                    </div>
                    <MiniReactionSparkline
                      points={latestReplay.sparklinePoints}
                      windowPostMinutes={latestReplay.windowPostMinutes}
                      endReturnPct={latestEndReturn ?? latestReplay.return15mPct}
                      heightClass="h-12"
                      ariaLabel={`${cat.shortTitle} latest PLXY reaction sparkline`}
                    />
                  </Link>
                ) : null}

                <div className="mt-3">
                  <button
                    type="button"
                    aria-expanded={briefOpen}
                    data-series-brief-toggle={cat.key}
                    onClick={() => {
                      setExpandedBriefs((prev) => {
                        const next = new Set(prev)
                        if (next.has(cat.key)) next.delete(cat.key)
                        else next.add(cat.key)
                        return next
                      })
                    }}
                    className="inline-flex items-center gap-1.5 font-mono text-[11px] font-semibold text-brand-peach transition-colors hover:text-content-primary focus-visible:outline-none focus-visible:underline"
                  >
                    <span>{briefToggleLabel}</span>
                    <span aria-hidden="true">{briefOpen ? '▴' : '▾'}</span>
                  </button>
                  {briefOpen ? (
                    <div className="mt-2 space-y-1.5 border-l-2 border-brand-border/35 pl-3 text-xs leading-5">
                      <p className="text-content-secondary">
                        {cat.eventBrief?.whatItMeasures ?? cat.seriesDefinition}
                      </p>
                      {cat.eventBrief ? (
                        <p className="text-content-tertiary">{cat.eventBrief.whyItMovesUsd}</p>
                      ) : null}
                    </div>
                  ) : null}
                </div>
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
        </div>
      </section>

      <EvidenceNote
        evidenceLabel={`Publication ${manifest.publicationId}`}
        disclosure={`As of ${formatUtc(manifest.asOf)} · Basket ${manifest.expectedBasket.seriesId}`}
        staleNotice={manifestQuery.isStaleData}
      />
    </div>
  )
}
