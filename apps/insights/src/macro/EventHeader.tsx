import { SourceLanguage } from './SourceLanguage'
import { type Messages, useMessages } from '../i18n/macro'
import type { ReactNode } from 'react'
import { Link } from 'react-router-dom'
import { eventTime, symbol } from './desk/format'
import { seriesLink } from './desk/selection'
import { EventMeta } from './EventBrief'
import { MacroCountdown } from './MacroCountdown'
import type { MacroEventSnapshot, MacroManifestEventSummary } from './types'
import type { MacroEventViewModel } from './viewModel'

export function EventNavigation({ snapshot, next, share }: {
  snapshot: MacroEventSnapshot
  next?: MacroManifestEventSummary
  share: ReactNode
}) {
  const i18n = useMessages()
  const { key } = snapshot.catalyst
  return (
    <nav className="md-release-nav" aria-label={i18n.t('macro.releaseNavigation')}>
      <Link to={seriesLink(key)} className="md-link">{i18n.t('macro.events')}</Link>
      <Link to={'/macro/' + key}>{i18n.t('macro.history', { symbol: symbol(key) })}</Link>
      {next && (
        <Link className="md-next" to={'/macro/' + next.slug}>
          {i18n.rich('macro.nextSymbolValue', {
            symbol: symbol(next.catalyst),
            value: <span> · {i18n.dateLabel(eventTime(next))}</span>,
          })}
        </Link>
      )}
      {share}
    </nav>
  )
}

function phaseLabel(i18n: Messages, vm: MacroEventViewModel) {
  if (vm.schedulingStatus === 'cancelled') return i18n.t('macro.cancelled')
  if (vm.schedulingStatus === 'delayed') return i18n.t('macro.delayed')
  if (vm.phase === 'live_waiting') return i18n.t('macro.liveWaitingForRelease2')
  if (vm.phase === 'live_reaction') return i18n.t('macro.liveReaction')
  if (vm.phase === 'recap') return vm.metrics ? i18n.t('macro.replay') : i18n.t('macro.released')
  return i18n.t('macro.upcoming')
}

function localTime(i18n: Messages, iso: string) {
  const date = new Date(iso)
  const changesDate = date.getDate() !== date.getUTCDate()
  return i18n.fmt.date(date, {
    timeZone: Intl.DateTimeFormat().resolvedOptions().timeZone,
    ...(changesDate && { day: 'numeric', month: 'short' }),
    hour: '2-digit', minute: '2-digit', timeZoneName: 'short',
  })
}

export function EventHeader({
  snapshot,
  vm,
  offset,
  onBoundary,
  unavailable,
}: {
  snapshot: MacroEventSnapshot
  vm: MacroEventViewModel
  offset: number
  unavailable: boolean
  onBoundary: (now: number) => void
}) {
  const i18n = useMessages()
  const { event, catalyst } = snapshot
  const { sessionWindow, schedulingStatus: status, overlappingReleases } = event
  const correction = event.values.corrections.at(-1)
  const companions = event.values.report ? [] : event.values.secondaryContext
  const suspended = status === 'delayed' || status === 'cancelled'
  const hasTime = !suspended && vm.effectiveAt
  const sessionTime = !suspended && sessionWindow
  const action = snapshot.policyAction ?? event.policyAction
  const historical = vm.phase === 'recap'
  const periodKind = event.gdpEstimate ? i18n.t(`macro.bea.estimate.${event.gdpEstimate}`)
    : catalyst.category === 'central_bank' ? i18n.t('macro.periodMeeting') : i18n.t('macro.periodReport')
  const note = (!!vm.scheduleNotice || event.scheduleHistory.length > 0) && (
    <>
      {vm.scheduleNotice && (
        <p>
          <span lang="en" dir="ltr">
            {vm.scheduleNotice}
          </span>
        </p>
      )}
      {event.scheduleHistory.length > 0 && (
        <p>
          {i18n.t('macro.originally', {
            originalScheduledAt: i18n.fmt.formatUtc(event.originalScheduledAt),
          })}
        </p>
      )}
    </>
  )
  const delta = i18n.scaled(vm.surprise.deltaScaledInt, catalyst, { asDelta: true })
  const figures = (
    <dl className="md-print">
      <div>
        <dt>{i18n.t(event.gdpEstimate ? event.gdpEstimate === 'advance'
          ? 'macro.bea.priorQuarter' : 'macro.bea.priorEstimate' : 'macro.previous')}</dt>
        <dd>{i18n.scaled(event.values.previousAsKnown?.scaledInt, catalyst) ?? '—'}</dd>
      </div>
      <div>
        <dt>{i18n.t('macro.forecast')}</dt>
        <dd>
          {i18n.scaled(event.values.consensus?.scaledInt, catalyst) ??
            (historical ? '—' : <small>{i18n.t('macro.pending')}</small>)}
        </dd>
      </div>
      <div>
        <dt>{i18n.t(event.gdpEstimate ? 'macro.bea.gdpAnn' : event.catalyst === 'pce' ? 'macro.bea.pceMonth' : 'macro.actual')}</dt>
        <dd>
          {i18n.scaled(event.values.firstActual?.scaledInt, catalyst) ??
            (status === 'cancelled' || (historical && (!event.liveEnabled || !vm.awaitingOfficialResult)) ? (
              '—'
            ) : (
              <small>{i18n.t('macro.pending')}</small>
            ))}
        </dd>
      </div>
    </dl>
  )
  return (
    <header className="md-release-head">
      <div className="md-release-title">
        <h1>{i18n.eventTitle(catalyst)}</h1>
        <span className={suspended || unavailable ? 'md-warning' : vm.isLiveWindow ? 'md-up' : 'md-muted'} role="status">
          {unavailable ? i18n.t('macro.releaseWindow') : phaseLabel(i18n, vm)}
        </span>
      </div>
      <EventMeta
        key={event.slug}
        catalyst={catalyst}
        figures={figures}
        note={note}
        showNote={status === 'rescheduled' || suspended}
      >
        <strong>
          {hasTime ? (
            <time dateTime={hasTime}>
              {i18n.dateLabel(hasTime, true)} · {i18n.timeLabel(hasTime)} UTC
            </time>
          ) : sessionTime ? (
            i18n.t('macro.datelabelTimelabelTimelabel2Utc', {
              dateLabel: i18n.dateLabel(sessionTime.startAt, true),
              timeLabel: i18n.timeLabel(sessionTime.startAt),
              timeLabel2: i18n.timeLabel(sessionTime.endAt),
            })
          ) : suspended ? (
            i18n.t('macro.originally', {
              originalScheduledAt: i18n.fmt.formatUtc(event.originalScheduledAt),
            })
          ) : (
            i18n.t('macro.timeToBeConfirmed')
          )}
        </strong>
        {hasTime && <span className="md-local">{i18n.t('macro.local', { localTime: localTime(i18n, hasTime) })}</span>}
        {hasTime && !historical && (!unavailable || vm.phase === 'live_waiting') && (
          <MacroCountdown
            effectiveAt={hasTime}
            schedulingStatus={status}
            timingPrecision={event.timingPrecision}
            windowPostMinutes={catalyst.windowPostMinutes}
            serverClockOffsetMs={offset}
            onPhaseBoundary={onBoundary}
            compact
          />
        )}
        <span className="md-period">
          <span className="sr-only">
            {i18n.period(event.referencePeriod)} {periodKind}
          </span>
          <span aria-hidden="true">
            {i18n.period(event.referencePeriod, 'short')} <span className="md-period-kind">{periodKind}</span>
          </span>
        </span>
      </EventMeta>

      {(action != null ||
        vm.surprise.direction !== 'unclassified' ||
        overlappingReleases.length > 0 ||
        companions.length > 0 ||
        event.values.revisions.length > 0) && (
        <div className="md-companions">
          {action && <b className="capitalize">{i18n.t(`macro.policyAction.${action}`)}</b>}
          {vm.surprise.direction !== 'unclassified' && (
            <b>
              {i18n.surprise(catalyst.key, vm.surprise.direction)}
              {delta && ' · ' + delta}
              {delta && ['cpi', 'ppi', 'pce', 'gdp'].includes(event.catalyst) && i18n.t('macro.vsForecast')}
            </b>
          )}
          {overlappingReleases.length > 0 && (
            <span className="md-warning">
              {i18n.t('macro.overlap', { overlappingReleases: overlappingReleases.join(', ') })}
            </span>
          )}
          {companions.map(item => {
            const value = i18n.secondaryValue(item.value)
            return (
              <span key={item.label}>
                <span lang="en" dir="ltr">
                  {item.label}
                </span>{' '}
                {value ? (
                  <strong>{value}</strong>
                ) : (
                  <strong lang="en" dir="ltr">
                    {item.value}
                  </strong>
                )}
              </span>
            )
          })}
          {event.values.revisions.map(revision => (
            <span key={revision.revisedAt}>
              {i18n.t('macro.revised', { dateLabel: i18n.dateLabel(revision.revisedAt, true) })}
              <strong>{i18n.scaled(revision.scaledInt, catalyst)}</strong>
            </span>
          ))}
        </div>
      )}
      {correction && (
        <p role="status" className="md-warning">
          <strong>{i18n.t('macro.correctionRev', { revision: correction.revision })}</strong> ·{' '}
          <span lang="en" dir="ltr">
            {correction.summary} — {correction.reason}
          </span>{' '}
          <SourceLanguage /> ({i18n.fmt.formatUtc(correction.correctedAt)})
        </p>
      )}
    </header>
  )
}

export function EventSources({ snapshot }: { snapshot: MacroEventSnapshot }) {
  const i18n = useMessages()
  const { catalyst, event, cohort } = snapshot
  const { firstActual, consensus } = event.values
  const brief = catalyst.eventBrief
  const source = firstActual ? { label: firstActual.sourceLabel, url: firstActual.sourceUrl } : event.scheduleSource
  return (
    <div className="md-sources md-event-sources">
      <a className="md-link action-target" href={source.url} target="_blank" rel="noopener noreferrer" lang="en" dir="ltr">
        {source.label} ↗
      </a>
      <details>
        <summary>{i18n.t('macro.dataAndSources')}</summary>
        {brief && brief.companionReleases.length > 0 && (
          <p>{i18n.t('macro.relatedReleases', { companionReleases: brief.companionReleases.join(', ') })}</p>
        )}
        <p lang="en" dir="ltr">
          {catalyst.consensusPolicy}
        </p>
        <SourceLanguage />
        {consensus && (
          <p>
            {i18n.rich('macro.recordedForecast', {
              value: (
                <span lang="en" dir="ltr">
                  {consensus.pollDefinition}
                </span>
              ),
              link: (
                <a className="md-link" href={consensus.sourceUrl} target="_blank" rel="noopener noreferrer" lang="en" dir="ltr">
                  {consensus.sourceLabel} ↗
                </a>
              ),
              vintageAt: consensus.vintageAt && (
                <>{i18n.t('macro.asOf', { vintageAt: i18n.fmt.formatUtc(consensus.vintageAt) })}</>
              ),
              value2: !consensus.publishedAt && <>{i18n.t('macro.sourcePublicationTimeUnavailable')}</>,
            })}
          </p>
        )}
        {event.effectiveAt && <p>{i18n.t('macro.localTime', { localTime: localTime(i18n, event.effectiveAt) })}</p>}
        {event.timingPrecision !== 'day_only' && (
          <p>
            {i18n.t('macro.ofPriorReleasesHaveAnEligible', {
              eligiblePriceCount: cohort.eligiblePriceCount,
              totalPriors: cohort.totalPriors,
              eligibleSurpriseCount: cohort.eligibleSurpriseCount,
            })}
          </p>
        )}
        <p>
          {i18n.t('macro.revisionChecked', {
            contentRevision: event.contentRevision,
            checkedAt: i18n.fmt.formatUtc(event.checkedAt),
          })}
        </p>
      </details>
    </div>
  )
}
