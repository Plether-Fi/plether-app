import { useState, type ReactNode } from 'react'
import { StatusPill, type StatusTone } from '../components/StatusPill'
import { Panel } from '../components/ui'
import { resolveMacroTradeCta } from '../utils/chain'
import { formatUtc } from '../utils/format'
import { MacroCountdown } from './MacroCountdown'
import type { MacroEventSnapshot } from './types.ts'
import type { MacroEventViewModel } from './viewModel.ts'

export interface EventHeaderProps {
  snapshot: MacroEventSnapshot
  viewModel: MacroEventViewModel
  confirmedChainId: number | null | undefined
  serverClockOffsetMs: number
  onPhaseBoundary?: (nowMs: number) => void
  shareAction?: ReactNode
  takeaway?: string | null
}

function formatLocalSecondary(iso: string | null): string | null {
  if (!iso) return null
  const date = new Date(iso)
  if (Number.isNaN(date.getTime())) return null
  try {
    return new Intl.DateTimeFormat(undefined, {
      weekday: 'short',
      day: 'numeric',
      month: 'short',
      hour: '2-digit',
      minute: '2-digit',
      timeZoneName: 'short',
    }).format(date)
  } catch {
    return null
  }
}

function phaseStatusPill(vm: MacroEventViewModel): { tone: StatusTone; label: string } {
  if (vm.schedulingStatus === 'cancelled') return { tone: 'blocked', label: 'Cancelled' }
  if (vm.schedulingStatus === 'delayed') return { tone: 'degraded', label: 'Delayed' }
  if (vm.phase === 'live_waiting') return { tone: 'live', label: 'Live · Waiting for release' }
  if (vm.phase === 'live_reaction') return { tone: 'live', label: 'Live · Reaction' }
  if (vm.phase === 'recap') {
    if (vm.awaitingOfficialResult) return { tone: 'degraded', label: 'Awaiting official result' }
    if (vm.finalizingPrices) return { tone: 'degraded', label: 'Finalizing prices' }
    return { tone: 'ready', label: 'Recap · Replay' }
  }
  return { tone: 'unknown', label: 'Upcoming' }
}

export function EventHeader({
  snapshot,
  viewModel: vm,
  confirmedChainId,
  serverClockOffsetMs,
  onPhaseBoundary,
  shareAction,
  takeaway = null,
}: EventHeaderProps) {
  const [briefExpanded, setBriefExpanded] = useState(false)
  const pill = phaseStatusPill(vm)
  const localTime = formatLocalSecondary(vm.effectiveAt)
  const tradeCta = resolveMacroTradeCta({
    confirmedChainId,
    manifestNetwork: snapshot.network,
    macroTag: vm.catalystKey,
  })
  const { catalyst, event } = snapshot
  const brief = catalyst.eventBrief
  const latestCorrection = event.values.corrections.at(-1) ?? null

  return (
    <Panel className="overflow-hidden">
      {/* Primary identity, key takeaway (above the fold on mobile), & actions */}
      <div className="space-y-3 p-4 sm:p-6">
        <div className="flex flex-col justify-between gap-3 lg:flex-row lg:items-start">
          <div className="min-w-0 max-w-2xl space-y-1.5">
            <div className="flex flex-wrap items-center gap-2">
              <span className="font-mono text-[11px] font-semibold uppercase tracking-[0.14em] text-brand-peach">
                {vm.catalystKey.toUpperCase()} · {vm.referencePeriodLabel}
              </span>
              <StatusPill tone={pill.tone} label={pill.label} />
              {vm.surprise.direction !== 'unclassified' ? (
                <StatusPill
                  tone={
                    vm.surprise.direction === 'positive'
                      ? 'live'
                      : vm.surprise.direction === 'negative'
                        ? 'blocked'
                        : 'degraded'
                  }
                  label={vm.surprise.label}
                />
              ) : null}
              {(snapshot.policyAction ?? event.policyAction) ? (
                <span className="border border-brand-border/35 bg-app-bg px-2 py-0.5 font-mono text-[10px] font-semibold uppercase tracking-[0.08em] text-content-primary">
                  {(snapshot.policyAction ?? event.policyAction) ?? ''}
                </span>
              ) : null}
              {event.overlappingReleases.length > 0 ? (
                <span className="font-mono text-[11px] text-content-secondary">
                  · Overlap: {event.overlappingReleases.join(', ')}
                </span>
              ) : null}
            </div>

            <h1 className="text-xl font-bold tracking-tight text-content-primary sm:text-3xl">
              {vm.catalystTitle}
            </h1>

            <div className="flex flex-wrap items-baseline gap-x-3 gap-y-0.5 text-xs sm:text-sm">
              <span className="font-mono font-semibold text-content-primary">
                {vm.effectiveAt
                  ? formatUtc(vm.effectiveAt)
                  : event.sessionWindow
                    ? `${formatUtc(event.sessionWindow.startAt).replace(/ UTC$/, '')}–${event.sessionWindow.endAt.slice(11, 16)} UTC · ${event.sessionWindow.label}`
                    : 'Time to be confirmed'}
              </span>
              {localTime ? (
                <span className="text-xs text-content-tertiary">Local: {localTime}</span>
              ) : null}
              {event.scheduleHistory.length > 0 ? (
                <span className="font-mono text-xs text-brand-yellow">
                  Originally {formatUtc(event.originalScheduledAt)}
                </span>
              ) : null}
            </div>

            {takeaway ? (
              <p
                data-testid="macro-takeaway"
                className="mt-2 border-l-2 border-brand-peach bg-app-bg/60 px-3 py-2 text-sm font-medium leading-5 text-content-primary"
              >
                {takeaway}
              </p>
            ) : null}
          </div>

          <div className="flex shrink-0 flex-wrap items-center gap-2.5">
            {vm.phase !== 'recap' ? (
              <div className="bg-app-bg/75 px-3.5 py-2">
                <MacroCountdown
                  effectiveAt={vm.effectiveAt}
                  schedulingStatus={vm.schedulingStatus}
                  timingPrecision={event.timingPrecision}
                  sessionWindowLabel={event.sessionWindow?.label}
                  windowPostMinutes={catalyst.windowPostMinutes ?? 60}
                  serverClockOffsetMs={serverClockOffsetMs}
                  onPhaseBoundary={onPhaseBoundary}
                />
              </div>
            ) : null}
            {shareAction}
            {tradeCta ? (
              <a
                href={tradeCta.href}
                target="_blank"
                rel="noopener noreferrer"
                className="inline-flex items-center gap-1.5 border border-brand-peach bg-brand-peach px-3.5 py-2 text-sm font-semibold text-app-bg transition-colors hover:border-content-primary hover:bg-content-primary hover:text-app-bg focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-brand-peach focus-visible:ring-offset-2 focus-visible:ring-offset-app-bg"
              >
                <span>{tradeCta.label}</span>
                <span aria-hidden="true">↗</span>
              </a>
            ) : null}
          </div>
        </div>

        {vm.scheduleNotice ? (
          <p
            role="status"
            className="border-l-2 border-brand-yellow/70 pl-3 text-xs leading-5 text-brand-yellow/90"
          >
            <strong className="font-semibold">Schedule note:</strong> {vm.scheduleNotice}
          </p>
        ) : null}

        {latestCorrection ? (
          <p
            role="status"
            className="border-l-2 border-brand-orange pl-3 text-xs leading-5 text-brand-peach"
          >
            <strong className="font-semibold">Correction (rev {String(latestCorrection.revision)}):</strong>{' '}
            {latestCorrection.summary} — {latestCorrection.reason} ({formatUtc(latestCorrection.correctedAt)})
          </p>
        ) : null}
      </div>

      {/* Flush 3-column release numbers strip (stays 3-col horizontal even on 390px phones) */}
      <dl className="grid grid-cols-3 divide-x divide-brand-border/15 border-t border-brand-border/20 bg-app-bg/25">
        <div className="px-3 py-2.5 sm:px-6 sm:py-3.5">
          <dt className="font-mono text-[10px] uppercase tracking-[0.1em] text-content-tertiary">
            Previous
          </dt>
          <dd className="mt-0.5 font-mono text-base font-bold tabular-nums text-content-primary sm:mt-1 sm:text-xl">
            {vm.previousText ?? 'Unavailable'}
          </dd>
        </div>
        <div className="px-3 py-2.5 sm:px-6 sm:py-3.5">
          <dt className="font-mono text-[10px] uppercase tracking-[0.1em] text-content-tertiary">
            Consensus
          </dt>
          <dd className="mt-0.5 font-mono text-base font-bold tabular-nums text-content-primary sm:mt-1 sm:text-xl">
            {vm.consensusText ??
              (vm.schedulingStatus === 'cancelled'
                ? 'Unavailable'
                : vm.phase === 'upcoming' || vm.phase === 'live_waiting'
                  ? 'Awaiting consensus'
                  : 'Unclassified')}
          </dd>
          {event.values.consensus ? (
            <p className="mt-0.5 hidden text-[11px] text-content-tertiary sm:block">
              {event.values.consensus.pollDefinition}
            </p>
          ) : null}
        </div>
        <div className="px-3 py-2.5 sm:px-6 sm:py-3.5">
          <dt className="font-mono text-[10px] uppercase tracking-[0.1em] text-content-tertiary">
            First Actual
          </dt>
          <dd className="mt-0.5 font-mono text-base font-bold tabular-nums text-content-primary sm:mt-1 sm:text-xl">
            {vm.firstActualText ??
              (vm.awaitingOfficialResult ? 'Awaiting official result' : 'Pending')}
          </dd>
          {vm.surprise.formattedDelta ? (
            <p className="mt-0.5 font-mono text-[10px] text-brand-peach sm:text-[11px]">
              {vm.surprise.formattedDelta} ({vm.surprise.label})
            </p>
          ) : null}
        </div>
      </dl>

      {event.values.secondaryContext.length > 0 || event.values.revisions.length > 0 ? (
        <div className="flex flex-wrap items-center gap-x-4 gap-y-1.5 border-t border-brand-border/15 bg-app-bg/25 px-5 py-2.5 text-xs text-content-secondary sm:px-6">
          <span className="font-mono text-[10px] uppercase tracking-[0.1em] text-content-tertiary">
            Companion figures:
          </span>
          {event.values.secondaryContext.map((item) => (
            <span key={item.label}>
              <span className="text-content-tertiary">{item.label}:</span>{' '}
              <strong className="font-mono text-content-primary">{item.value}</strong>
            </span>
          ))}
          {event.values.revisions.map((rev, idx) => (
            <span key={`${rev.revisedAt}-${String(idx)}`} className="font-mono text-content-tertiary">
              Later economic revision ({rev.revisedAt.slice(0, 10)}): {String(rev.scaledInt)}
            </span>
          ))}
        </div>
      ) : null}

      {/* Quiet metadata & expandable macro briefing bar */}
      <div className="border-t border-brand-border/20 bg-app-bg/45">
        <div className="flex flex-wrap items-center justify-between gap-x-4 gap-y-2 px-5 py-2.5 text-xs sm:px-6">
          {brief ? (
            <button
              type="button"
              aria-expanded={briefExpanded}
              onClick={() => {
                setBriefExpanded((prev) => !prev)
              }}
              className="inline-flex items-center gap-1.5 font-mono text-[11px] font-semibold text-brand-peach transition-colors hover:text-content-primary focus-visible:outline-none focus-visible:underline"
            >
              <span>Why {vm.catalystKey.toUpperCase()} moves USD &amp; what causes whipsaws</span>
              <span aria-hidden="true">{briefExpanded ? '▴' : '▾'}</span>
            </button>
          ) : (
            <span />
          )}

          <div className="flex flex-wrap items-center gap-x-2.5 gap-y-1 font-mono text-[11px] text-content-tertiary">
            <a
              href={event.values.firstActual?.sourceUrl ?? event.scheduleSource.url}
              target="_blank"
              rel="noopener noreferrer"
              className="text-content-secondary hover:text-brand-peach hover:underline"
            >
              {event.values.firstActual?.sourceLabel ?? event.scheduleSource.label}
              {'\u00A0↗'}
            </a>
            <span aria-hidden="true">·</span>
            <span>Rev {String(event.contentRevision)}</span>
            <span aria-hidden="true">·</span>
            <span>Checked {formatUtc(event.checkedAt)}</span>
          </div>
        </div>

        {brief && briefExpanded ? (
          <div className="space-y-3 border-t border-brand-border/15 px-5 py-4 sm:px-6">
            <p className="text-xs leading-5 text-content-secondary">{brief.whatItMeasures}</p>
            <div className="grid grid-cols-1 gap-5 md:grid-cols-2">
              <div className="space-y-1">
                <p className="font-mono text-[10px] font-semibold uppercase tracking-[0.12em] text-content-tertiary">
                  Dollar (PLXY) impact
                </p>
                <p className="text-xs leading-5 text-content-secondary">{brief.whyItMovesUsd}</p>
              </div>
              <div className="space-y-1">
                <p className="font-mono text-[10px] font-semibold uppercase tracking-[0.12em] text-content-tertiary">
                  Whipsaw drivers
                </p>
                <p className="text-xs leading-5 text-content-secondary">
                  {brief.whipsawDrivers}
                  {brief.companionReleases.length > 0
                    ? ` Also released at T: ${brief.companionReleases.join(', ')}.`
                    : ''}
                </p>
              </div>
            </div>
          </div>
        ) : null}
      </div>
    </Panel>
  )
}
