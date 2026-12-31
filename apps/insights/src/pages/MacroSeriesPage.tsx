import { SourceLanguage } from '../macro/SourceLanguage'
import { type Messages, useMessages } from '../i18n/macro'
import { useMemo, useState } from 'react'
import { useQuery } from '@tanstack/react-query'
import { Link, useSearchParams } from 'react-router-dom'
import { macroSeriesOptions, selectPrimaryMacroEvent, useMacroSeriesSnapshot } from '../api/macro'
import { SlidingGroup } from '../components/SlidingGroup'
import { EmptyState, ErrorState, LoadingState, Panel } from '../components/ui'
import { overlaps } from '../macro/desk/analysis'
import { EventBrief } from '../macro/EventBrief'
import { Choice, Move, Segments } from '../macro/desk/Controls'
import { eventTime, symbol } from '../macro/desk/format'
import { changeParams, seriesLink, type ParamChanges } from '../macro/desk/selection'
import { SeriesChart } from '../macro/desk/SeriesChart'
import { SeriesCompare } from '../macro/desk/SeriesCompare'
import { SeriesDetail } from '../macro/desk/SeriesDetail'
import { estimates } from '../macro/bea'
import { horizonLabel, reaction, releaseLink, seriesStudy, seriesTakeaway, type Study } from '../macro/desk/series'
import type { MacroCatalystKey, MacroManifest, MacroSeriesSnapshot } from '../macro/types'
import '../macro/desk/desk.css'
import '../macro/desk/playbook.css'
import '../macro/desk/series.css'

function getSubjects(i18n: Messages) {
  return {
    nfp: i18n.t('macro.usPayrolls'),
    cpi: i18n.t('macro.usCpi'),
    ppi: i18n.t('macro.usPpi'),
    pce: i18n.t('macro.short.pce'),
    gdp: i18n.t('macro.short.gdp'),
    fomc: i18n.t('macro.fedDecisions'),
    ecb: i18n.t('macro.ecbDecisions'),
    boj: i18n.t('macro.bojDecisions'),
  }
}

function SeriesNav({ manifest, active, now }: { manifest: MacroManifest; active: MacroCatalystKey; now: number }) {
  const i18n = useMessages()
  const events = manifest.events.filter(event => event.catalyst === active)
  const next = selectPrimaryMacroEvent(manifest, now, events)
  return (
    <div className="series-nav">
      <Link to={seriesLink(active)} className="md-link">{i18n.t('macro.events')}</Link>
      <SlidingGroup as="nav" className="md-segments" aria-label={i18n.t('macro.eventCategories')}>
        {manifest.catalysts.filter(cat => manifest.seriesAssets[cat.key]).map(cat => (
          <Link key={cat.key} to={'/macro/' + cat.key} aria-current={active === cat.key ? 'page' : undefined}>
            {symbol(cat.key)}
          </Link>
        ))}
      </SlidingGroup>
      {next && next.kind !== 'replay' && (
        <Link to={'/macro/' + next.event.slug} className="md-link">
          {next.kind === 'live' ? i18n.t('macro.live') : i18n.t('macro.next')} {symbol(active)} · {i18n.dateLabel(eventTime(next.event))} →
        </Link>
      )}
    </div>
  )
}

function SeriesFilters({ study, change }: { study: Study; change: (update: ParamChanges) => void }) {
  const i18n = useMessages()
  const { months, period, decisions, policy, count, exclude, items } = study
  const from = items.at(0)
  const to = items.at(-1)
  return (
    <div className="series-filters">
      {months.length > 1 ? (
        <SlidingGroup
          role="group"
          data-insights-filter="macro_period"
          className="md-segments"
          aria-label={i18n.t('macro.historyPeriod')}
        >
          {months.map(n => (
            <button
              type="button"
              key={n}
              aria-pressed={n === period}
              onClick={() => {
                change({ months: n, policy: null })
              }}
            >
              {i18n.t('macro.units.minute', { value: n })}
            </button>
          ))}
        </SlidingGroup>
      ) : from && to ? (
        <span className="md-label">
          {from !== to && i18n.dateLabel(from.date, from.date.slice(0, 4) !== to.date.slice(0, 4)) + ' – '}
          {i18n.dateLabel(to.date, true)} · {i18n.t('macro.releaseCount', { count: items.length })}
        </span>
      ) : null}
      {decisions.length > 1 && (
        <SlidingGroup
          role="group"
          data-insights-filter="macro_policy"
          className="md-segments"
          aria-label={i18n.t('macro.policyAction')}
        >
          <button
            type="button"
            aria-pressed={!policy}
            onClick={() => {
              change({ policy: null })
            }}
          >
            {i18n.t('macro.all')}
          </button>
          {decisions.map(action => (
            <button
              type="button"
              className="capitalize"
              key={action}
              aria-pressed={action === policy}
              onClick={() => {
                change({ policy: action })
              }}
            >
              {i18n.t(`macro.policyAction.${action}`)}
            </button>
          ))}
        </SlidingGroup>
      )}
      {study.catalyst.key === 'gdp' && (
        <Choice label={i18n.t('macro.gdpEstimate')} value={study.estimate ?? ''} onChange={value => {
          change({ estimate: value || null, a: null, b: null })
        }}>
          <option value="">{i18n.t('macro.bea.allEstimates')}</option>
          {estimates.map(key => <option value={key} key={key}>{i18n.t(`macro.bea.estimates.${key}`)}</option>)}
        </Choice>
      )}
      {study.meetingOptions.length > 0 && (
        <Choice
          label={i18n.t('macro.meetingType')}
          value={study.meeting ?? ''}
          onChange={value => {
            change({ meeting: value || null })
          }}
        >
          <option value="">{i18n.t('macro.allMeetings')}</option>
          {study.meetingOptions.map(key => (
            <option value={key} key={key}>
              {i18n.t(`macro.filter.${key}`)}
            </option>
          ))}
        </Choice>
      )}
      {study.opposedCount > 0 && (
        <label>
          <input
            type="checkbox"
            checked={study.opposedOnly}
            onChange={() => {
              change({ mix: study.opposedOnly ? null : 'opposed' })
            }}
          />
          {i18n.t('macro.stateOpposedcountOfReportcount', {
            state:
              study.catalyst.key === 'nfp'
                ? i18n.t('macro.privateAndTotalJobsMovedIn')
                : study.catalyst.key === 'ppi'
                  ? i18n.t('macro.goodsAndServicesMovedInOpposite')
                  : i18n.t('macro.energyAndCoreOffsetEachOther'),
            opposedCount: study.opposedCount,
            reportCount: study.reportCount,
          })}
        </label>
      )}
      {count > 0 && (
        <label>
          <input
            type="checkbox"
            checked={exclude}
            onChange={() => {
              change({ overlaps: exclude ? null : 'exclude' })
            }}
          />
          {i18n.t('macro.excludeOverlaps', { count })}
        </label>
      )}
    </div>
  )
}

function Archive({ study }: { study: Study }) {
  const i18n = useMessages()
  const { archive, end, catalyst } = study
  if (!archive.length) return null
  return (
    <details className="series-archive md-priors">
      <summary data-insights-expand="macro_history">
        {i18n.t('macro.releaseHistory')} <span className="md-muted">· {i18n.number(archive.length)}</span>
        <i className="md-chevron" />
      </summary>
      <table>
        <caption className="sr-only">{i18n.t('macro.archiveByReleaseDate', { symbol: symbol(catalyst.key) })}</caption>
        <thead>
          <tr>
            <th scope="col">{i18n.t('macro.release2')}</th>
            <th scope="col">{i18n.t('macro.actual')}</th>
            <th scope="col">{i18n.t('macro.forecast')}</th>
            <th scope="col">{i18n.t('macro.plxy', { horizonLabel: horizonLabel(end, i18n) })}</th>
            <th className="md-table-extra" scope="col">
              {i18n.t('macro.priceSource')}
            </th>
          </tr>
        </thead>
        <tbody>
          {archive
            .slice()
            .reverse()
            .map(item => {
              const { row } = item
              const value = reaction(item, end)
              return (
                <tr key={row.slug}>
                  <th scope="row">
                    <Link to={releaseLink(item, end)}>
                      {i18n.dateLabel(item.date, true)}
                      {overlaps(row).length > 0 && '*'}
                      {row.gdpEstimate && <span className="md-label bea-stage">
                        {i18n.period(row.referencePeriod)} · {i18n.t(`macro.scenario.${row.gdpEstimate}`)}
                      </span>}
                    </Link>
                  </th>
                  <td className="md-mono">{i18n.releaseValue(row) ?? '—'}</td>
                  <td className="md-mono">{item.forecast == null ? '—' : i18n.releaseValue(row, 'forecast')}</td>
                  <td>{value == null ? '—' : <Move value={value} />}</td>
                  <td className="md-table-extra md-muted">
                    {end === 'Conference' ? i18n.conferenceEvidence(row) : i18n.evidence(row)}
                  </td>
                </tr>
              )
            })}
        </tbody>
      </table>
      <p className="md-note">
        {i18n.t('macro.aDashMarksMissingOrUnverified', {
          note: study.count > 0 && !study.exclude && i18n.t('macro.overlappingReleases'),
        })}
      </p>
    </details>
  )
}

function SeriesSources({ study }: { study: Study }) {
  const i18n = useMessages()
  const { catalyst, stats } = study
  return (
    <div className="md-sources md-event-sources">
      <details>
        <summary>{i18n.t('macro.dataAndSources')}</summary>
        <p lang="en" dir="ltr">
          {catalyst.eventBrief && catalyst.seriesDefinition} {catalyst.consensusPolicy}
        </p>
        <SourceLanguage />
        <p>
          {i18n.t('macro.datesArePublicationDatesInUtc')}
          {catalyst.key === 'boj'
            ? i18n.t('macro.timedReturnsUseTheOfficialDecision')
            : i18n.t('macro.plxyChangesAreMeasuredFromThe')}
        </p>
        {(catalyst.key === 'gdp' || catalyst.key === 'pce') && <p>{i18n.t('macro.bea.seriesSource')}</p>}
        {catalyst.key === 'ppi' && <p>{i18n.t('macro.ppiTracksPricesReceivedByDomestic')}</p>}
        {catalyst.key === 'ecb' && <p>{i18n.t('macro.thePolicyGapSubtractsTheAnnounced')}</p>}
        {stats && (
          <p>
            {i18n.t('macro.acrossComplete90MinuteWindowsFull', {
              eligibleCount: stats.eligibleCount,
              fullReversalCount: stats.fullReversalCount,
              noiseFloorPct: i18n.pct(stats.noiseFloorPct),
            })}
          </p>
        )}
        <p>{i18n.t('macro.currencyContributionsUseSixSynchronizedPyth')}</p>
        <a className="md-link" href={catalyst.archiveUrl} target="_blank" rel="noopener noreferrer">
          {i18n.t('macro.officialArchive', { reporter: catalyst.reporter })}
        </a>
      </details>
      <Link className="md-link" to="/macro/methodology">
        {i18n.t('macro.methodology')}
      </Link>
    </div>
  )
}

function History({
  snapshot,
  manifest,
  now,
  stale,
}: {
  snapshot: MacroSeriesSnapshot
  manifest: MacroManifest
  now: number
  stale: boolean
}) {
  const i18n = useMessages()
  const { key } = snapshot.catalyst
  const related = key === 'ppi' ? 'cpi' : key === 'ecb' ? 'fomc' : null
  const benchmark = useQuery(macroSeriesOptions(manifest, related))
  const [params, setParams] = useSearchParams()
  const [cursor, setCursor] = useState<string>()
  const study = useMemo(() => seriesStudy(snapshot, params, benchmark.data), [snapshot, params, benchmark.data])
  const { items, end } = study
  const current = items.findIndex(item => item.row.slug === cursor)
  const index = current < 0 ? items.length - 1 : current
  const select = (i: number | null) => {
    setCursor(i == null ? undefined : items[i].row.slug)
  }
  const change = (update: ParamChanges) => {
    setParams(changeParams(params, update), { replace: true })
  }
  const filter = (update: ParamChanges) => {
    setCursor(undefined)
    change({ a: null, b: null, ...update })
  }

  return (
    <div className="macro-desk">
      <SeriesNav manifest={manifest} active={key} now={now} />
      <article className="md-playbook series-page" data-insights-filter="macro_view">
        <header className="series-heading">
          <div>
            <h1>{i18n.t('macro.theDollar', { subjects: getSubjects(i18n)[key] })}</h1>
            {items.length > 0 && <p>{seriesTakeaway(study, i18n)}</p>}
          </div>
          <div className="series-window" data-insights-filter="macro_window">
            <span className="md-label">{i18n.t('macro.plxyWindow')}</span>
            <Segments
              label={i18n.t('macro.plxyWindow')}
              value={end}
              options={study.horizons}
              onChange={value => {
                change({ end: String(value).toLowerCase() })
              }}
            />
          </div>
          <EventBrief catalyst={snapshot.catalyst} />
        </header>
        <div className="md-live-notices" role="status">
          {stale && <p>{i18n.t('macro.refreshFailedShowingTheLastVerified')}</p>}
          {benchmark.isError && related && (
            <p>
              {i18n.t('macro.comparisonIsUnavailable', { symbol: symbol(related) })}
              <button
                className="md-link"
                type="button"
                onClick={() => {
                  void benchmark.refetch()
                }}
              >
                {i18n.t('macro.retry')}
              </button>
            </p>
          )}
        </div>
        <div className="series-main">
          <div className="series-plots">
            {items.length ? (
              <SeriesChart study={study} index={index} select={select} />
            ) : (
              <p className="md-no-chart" role="status">
                {study.policy || study.exclude || study.meeting || study.estimate
                  ? i18n.t('macro.noMatchingReleases')
                  : i18n.t('macro.noPublishedResultsOrPriceHistory')}
              </p>
            )}
          </div>
          {items.length > 0 && <SeriesDetail study={study} index={index} select={select} />}
          <SeriesFilters study={study} change={filter} />
        </div>
        {items.length > 0 && <SeriesCompare study={study} params={params} change={change} selected={items[index]} />}
        <Archive study={study} />
        <SeriesSources study={study} />
      </article>
      <footer className="md-publication">
        <span>{i18n.t('macro.plxyPythFxUpdated', { asOf: i18n.fmt.formatUtc(snapshot.asOf) })}</span>
        <Link to="/macro/risk-scanner" className="md-link action-target">
          {i18n.t('macro.riskScanner')}
        </Link>
      </footer>
    </div>
  )
}

export function MacroSeriesPage({ catalystKey }: { catalystKey: MacroCatalystKey }) {
  const i18n = useMessages()
  const { manifest, snapshot, seriesQuery, manifestQuery, serverClockOffsetMs, isStaleNotice } =
    useMacroSeriesSnapshot(catalystKey)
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
        pageHeading
        title={i18n.t('macro.unableToLoadMacroSeries')}
        message={i18n.t('macro.requestError')}
        onRetry={() => {
          if (!manifest || manifestQuery.isError) void manifestQuery.refetch()
          if (seriesQuery.isError) void seriesQuery.refetch()
        }}
      />
    )
  }
  if (!snapshot || !manifest)
    return (
      <EmptyState pageHeading title={i18n.t('macro.seriesUnavailable')} message={i18n.t('macro.noArchiveIsPublishedForThis')} />
    )
  return (
    <History
      key={catalystKey}
      snapshot={snapshot}
      manifest={manifest}
      stale={isStaleNotice}
      now={(manifestQuery.data?.fetchedAtMs ?? Date.parse(manifest.asOf)) + serverClockOffsetMs}
    />
  )
}
