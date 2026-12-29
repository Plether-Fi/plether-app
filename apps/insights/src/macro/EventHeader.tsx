import type { ReactNode } from 'react'
import { Link } from 'react-router-dom'
import { formatUtc } from '../utils/format'
import { dateLabel, eventTime, eventTitle, symbol, timeLabel } from './desk/format'
import { seriesLink } from './desk/selection'
import { estimateNames } from './bea'
import { EventMeta } from './EventBrief'
import { MacroCountdown } from './MacroCountdown'
import { formatReferencePeriod, formatScaledValue } from './math'
import type { MacroEventSnapshot, MacroManifestEventSummary } from './types'
import type { MacroEventViewModel } from './viewModel'

export function EventNavigation({ snapshot, next, share }: {
  snapshot: MacroEventSnapshot
  next?: MacroManifestEventSummary
  share: ReactNode
}) {
  const { key } = snapshot.catalyst
  return (
    <nav className="md-release-nav" aria-label="Release navigation">
      <Link to={seriesLink(key)} className="md-link">← Events</Link>
      <Link to={'/macro/' + key}>{symbol(key)} history</Link>
      {next && (
        <Link className="md-next" to={'/macro/' + next.slug}>
          Next {symbol(next.catalyst)}<span> · {dateLabel(eventTime(next))}</span> →
        </Link>
      )}
      {share}
    </nav>
  )
}

function phaseLabel(vm: MacroEventViewModel) {
  if (vm.schedulingStatus === 'cancelled') return 'Cancelled'
  if (vm.schedulingStatus === 'delayed') return 'Delayed'
  if (vm.phase === 'live_waiting') return 'Live · Waiting for release'
  if (vm.phase === 'live_reaction') return 'Live · Reaction'
  if (vm.phase === 'recap') return vm.metrics ? 'Replay' : 'Released'
  return 'Upcoming'
}

function localTime(iso: string) {
  const date = new Date(iso)
  const changesDate = date.getDate() !== date.getUTCDate()
  return date.toLocaleString('en-GB', {
    ...(changesDate && { day: 'numeric', month: 'short' }),
    hour: '2-digit', minute: '2-digit', timeZoneName: 'short',
  })
}

export function EventHeader({ snapshot, vm, offset, onBoundary, unavailable }: {
  snapshot: MacroEventSnapshot
  vm: MacroEventViewModel
  offset: number
  unavailable: boolean
  onBoundary: (now: number) => void
}) {
  const { event, catalyst } = snapshot
  const { sessionWindow, schedulingStatus: status, overlappingReleases } = event
  const correction = event.values.corrections.at(-1)
  const companions = event.values.report ? [] : event.values.secondaryContext
  const suspended = status === 'delayed' || status === 'cancelled'
  const hasTime = !suspended && vm.effectiveAt
  const sessionTime = !suspended && sessionWindow
  const action = snapshot.policyAction ?? event.policyAction
  const historical = vm.phase === 'recap'
  const periodKind = event.gdpEstimate ? estimateNames[event.gdpEstimate] + ' estimate' : catalyst.category === 'central_bank' ? 'meeting' : 'report'
  const note = (!!vm.scheduleNotice || event.scheduleHistory.length > 0) && (
    <>
      {vm.scheduleNotice && <p>{vm.scheduleNotice}</p>}
      {event.scheduleHistory.length > 0 && <p>Originally {formatUtc(event.originalScheduledAt)}</p>}
    </>
  )
  const figures = (
    <dl className="md-print">
      <div>
        <dt>{event.gdpEstimate ? event.gdpEstimate === 'advance' ? 'Prior quarter' : 'Prior estimate' : 'Previous'}</dt>
        <dd>{vm.previousText ?? '—'}</dd>
      </div>
      <div>
        <dt>Forecast</dt>
        <dd>{vm.consensusText ?? (historical ? '—' : <small>Pending</small>)}</dd>
      </div>
      <div>
        <dt>{event.gdpEstimate ? 'GDP · ann.' : event.catalyst === 'pce' ? 'PCE · m/m' : 'Actual'}</dt>
        <dd>{vm.firstActualText ?? (status === 'cancelled' || (historical && (!event.liveEnabled || !vm.awaitingOfficialResult))
          ? '—' : <small>Pending</small>)}</dd>
      </div>
    </dl>
  )
  return (
    <header className="md-release-head">
      <div className="md-release-title">
        <h1>{eventTitle(catalyst)}</h1>
        <span className={suspended || unavailable ? 'md-warning' : vm.isLiveWindow ? 'md-up' : 'md-muted'} role="status">
          {unavailable ? 'Release window' : phaseLabel(vm)}
        </span>
      </div>
      <EventMeta key={event.slug} catalyst={catalyst} figures={figures} note={note}
        showNote={status === 'rescheduled' || suspended}>
        <strong>
          {hasTime ? <time dateTime={hasTime}>{dateLabel(hasTime, true)} · {timeLabel(hasTime)} UTC</time>
            : sessionTime
              ? dateLabel(sessionTime.startAt, true) + ' · ' + timeLabel(sessionTime.startAt) + '–' + timeLabel(sessionTime.endAt) + ' UTC'
              : suspended ? 'Originally ' + formatUtc(event.originalScheduledAt) : 'Time to be confirmed'}
        </strong>
        {hasTime && <span className="md-local">Local · {localTime(hasTime)}</span>}
        {hasTime && !historical && (!unavailable || vm.phase === 'live_waiting') && (
          <MacroCountdown effectiveAt={hasTime} schedulingStatus={status} timingPrecision={event.timingPrecision}
            windowPostMinutes={catalyst.windowPostMinutes} serverClockOffsetMs={offset} onPhaseBoundary={onBoundary} compact />
        )}
        <span className="md-period">
          <span className="sr-only">{vm.referencePeriodLabel} {periodKind}</span>
          <span aria-hidden="true">{formatReferencePeriod(event.referencePeriod, 'short')} <span className="md-period-kind">{periodKind}</span></span>
        </span>
      </EventMeta>

      {(action != null || vm.surprise.direction !== 'unclassified' || overlappingReleases.length > 0 ||
        companions.length > 0 || event.values.revisions.length > 0) && (
        <div className="md-companions">
          {action && <b className="capitalize">{action}</b>}
          {vm.surprise.direction !== 'unclassified' && (
            <b>{vm.surprise.label}{vm.surprise.formattedDelta && ' · ' + vm.surprise.formattedDelta}
              {vm.surprise.formattedDelta && (event.catalyst === 'cpi' || event.catalyst === 'ppi' || event.catalyst === 'pce' || event.catalyst === 'gdp') && ' vs forecast'}</b>
          )}
          {overlappingReleases.length > 0 && <span className="md-warning">Overlap · {overlappingReleases.join(', ')}</span>}
          {companions.map(item => <span key={item.label}>{item.label} <strong>{item.value}</strong></span>)}
          {event.values.revisions.map(revision => (
            <span key={revision.revisedAt}>Revised {dateLabel(revision.revisedAt, true)} <strong>{formatScaledValue(revision.scaledInt, catalyst)}</strong></span>
          ))}
        </div>
      )}
      {correction && (
        <p role="status" className="md-warning">
          <strong>Correction (rev {correction.revision})</strong> · {correction.summary} — {correction.reason} ({formatUtc(correction.correctedAt)})
        </p>
      )}
    </header>
  )
}

export function EventSources({ snapshot }: { snapshot: MacroEventSnapshot }) {
  const { catalyst, event, cohort } = snapshot
  const { firstActual, consensus } = event.values
  const brief = catalyst.eventBrief
  const source = firstActual ? { label: firstActual.sourceLabel, url: firstActual.sourceUrl } : event.scheduleSource
  return (
    <div className="md-sources md-event-sources">
      <a className="md-link action-target" href={source.url} target="_blank" rel="noopener noreferrer">{source.label} ↗</a>
      <details>
        <summary>Data and sources</summary>
        {brief && brief.companionReleases.length > 0 && <p>Related releases · {brief.companionReleases.join(', ')}</p>}
        <p>{catalyst.consensusPolicy}</p>
        {consensus && (
          <p>Recorded forecast · {consensus.pollDefinition}{' '}
            <a className="md-link" href={consensus.sourceUrl} target="_blank" rel="noopener noreferrer">{consensus.sourceLabel} ↗</a>
            {consensus.vintageAt && <> · As of {formatUtc(consensus.vintageAt)}</>}
            {!consensus.publishedAt && <> · Source publication time unavailable</>}
          </p>
        )}
        {event.effectiveAt && <p>Local time · {localTime(event.effectiveAt)}</p>}
        {event.timingPrecision !== 'day_only' && (
          <p>
            {cohort.eligiblePriceCount} of {cohort.totalPriors} prior releases have an eligible 15-minute move.
            {' '}{cohort.eligibleSurpriseCount} have a recorded forecast and actual.
            {' '}Comparisons require complete minute closes through the selected end. Medians require five observations.
          </p>
        )}
        <p>Revision {event.contentRevision} · Checked {formatUtc(event.checkedAt)}</p>
      </details>
    </div>
  )
}
