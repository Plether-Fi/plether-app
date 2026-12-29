import { useMemo, useState } from 'react'
import { useQuery } from '@tanstack/react-query'
import { Link, useSearchParams } from 'react-router-dom'
import { macroSeriesOptions, selectPrimaryMacroEvent, useMacroSeriesSnapshot } from '../api/macro'
import { SlidingGroup } from '../components/SlidingGroup'
import { EmptyState, ErrorState, LoadingState, Panel } from '../components/ui'
import { formatUtc } from '../utils/format'
import { overlaps } from '../macro/desk/analysis'
import { EventBrief } from '../macro/EventBrief'
import { Choice, Move, Segments } from '../macro/desk/Controls'
import { dateLabel, eventTime, symbol } from '../macro/desk/format'
import { estimateNames, estimates } from '../macro/bea'
import { formatReferencePeriod } from '../macro/math'
import { changeParams, seriesLink, type ParamChanges } from '../macro/desk/selection'
import { SeriesChart } from '../macro/desk/SeriesChart'
import { SeriesCompare } from '../macro/desk/SeriesCompare'
import { SeriesDetail } from '../macro/desk/SeriesDetail'
import { horizonLabel, reaction, releaseLink, seriesStudy, seriesTakeaway, type Study } from '../macro/desk/series'
import type { MacroCatalystKey, MacroManifest, MacroSeriesSnapshot } from '../macro/types'
import '../macro/desk/desk.css'
import '../macro/desk/playbook.css'
import '../macro/desk/series.css'

const subjects = {
  nfp: 'US payrolls', cpi: 'US CPI', ppi: 'US PPI', pce: 'US PCE', gdp: 'US GDP',
  fomc: 'Fed decisions', ecb: 'ECB decisions', boj: 'BoJ decisions',
}

function SeriesNav({ manifest, active, now }: { manifest: MacroManifest; active: MacroCatalystKey; now: number }) {
  const events = manifest.events.filter(event => event.catalyst === active)
  const next = selectPrimaryMacroEvent(manifest, now, events)
  return (
    <div className="series-nav">
      <Link to={seriesLink(active)} className="md-link">← Events</Link>
      <SlidingGroup as="nav" className="md-segments" aria-label="Event categories">
        {manifest.catalysts.filter(cat => manifest.seriesAssets[cat.key]).map(cat => (
          <Link key={cat.key} to={'/macro/' + cat.key} aria-current={active === cat.key ? 'page' : undefined}>
            {symbol(cat.key)}
          </Link>
        ))}
      </SlidingGroup>
      {next && next.kind !== 'replay' && (
        <Link to={'/macro/' + next.event.slug} className="md-link">
          {next.kind === 'live' ? 'Live' : 'Next'} {symbol(active)} · {dateLabel(eventTime(next.event))} →
        </Link>
      )}
    </div>
  )
}

function SeriesFilters({ study, change }: { study: Study; change: (update: ParamChanges) => void }) {
  const { months, period, decisions, policy, count, exclude, items } = study
  const from = items.at(0)
  const to = items.at(-1)
  return (
    <div className="series-filters">
      {months.length > 1 ? (
        <SlidingGroup role="group" data-insights-filter="macro_period" className="md-segments" aria-label="History period">
          {months.map(n => (
            <button type="button" key={n} aria-pressed={n === period}
              onClick={() => { change({ months: n, policy: null }) }}>{n}m</button>
          ))}
        </SlidingGroup>
      ) : from && to ? (
        <span className="md-label">{from !== to && dateLabel(from.date, from.date.slice(0, 4) !== to.date.slice(0, 4)) + ' – '}
          {dateLabel(to.date, true)} · {items.length} {items.length === 1 ? 'release' : 'releases'}</span>
      ) : null}
      {decisions.length > 1 && (
        <SlidingGroup role="group" data-insights-filter="macro_policy" className="md-segments" aria-label="Policy action">
          <button type="button" aria-pressed={!policy} onClick={() => { change({ policy: null }) }}>All</button>
          {decisions.map(action => (
            <button type="button" className="capitalize" key={action} aria-pressed={action === policy}
              onClick={() => { change({ policy: action }) }}>{action}</button>
          ))}
        </SlidingGroup>
      )}
      {study.catalyst.key === 'gdp' && (
        <Choice label="GDP estimate" value={study.estimate ?? ''} onChange={value => {
          change({ estimate: value || null, a: null, b: null })
        }}>
          <option value="">All estimates</option>
          {estimates.map(key => <option value={key} key={key}>{estimateNames[key]} estimates</option>)}
        </Choice>
      )}
      {study.meetingOptions.length > 0 && (
        <Choice label="Meeting type" value={study.meeting ?? ''} onChange={value => { change({ meeting: value || null }) }}>
          <option value="">All meetings</option>
          {study.meetingOptions.map(([key, label]) => <option value={key} key={key}>{label}</option>)}
        </Choice>
      )}
      {study.opposedCount > 0 && (
        <label>
          <input type="checkbox" checked={study.opposedOnly} onChange={() => { change({ mix: study.opposedOnly ? null : 'opposed' }) }} />
          {study.catalyst.key === 'nfp' ? 'Private and total jobs moved in opposite directions' :
            study.catalyst.key === 'ppi' ? 'Goods and services moved in opposite directions' :
              'Energy and core offset each other'} ({study.opposedCount} of {study.reportCount})
        </label>
      )}
      {count > 0 && (
        <label>
          <input type="checkbox" checked={exclude} onChange={() => { change({ overlaps: exclude ? null : 'exclude' }) }} />
          Exclude overlaps ({count})
        </label>
      )}
    </div>
  )
}

function Archive({ study }: { study: Study }) {
  const { archive, end, catalyst } = study
  if (!archive.length) return null
  return (
    <details className="series-archive md-priors">
      <summary data-insights-expand="macro_history">Release history <span className="md-muted">· {archive.length}</span><i className="md-chevron" /></summary>
      <table>
        <caption className="sr-only">{symbol(catalyst.key)} archive by release date</caption>
        <thead><tr>
          <th scope="col">Release</th><th scope="col">Actual</th><th scope="col">Forecast</th>
          <th scope="col">PLXY · {horizonLabel(end)}</th><th className="md-table-extra" scope="col">Price source</th>
        </tr></thead>
        <tbody>
          {archive.slice().reverse().map(item => {
            const { row } = item
            const value = reaction(item, end)
            return (
              <tr key={row.slug}>
                <th scope="row">
                  <Link to={releaseLink(item, end)}>{dateLabel(item.date, true)}{overlaps(row).length > 0 && '*'}
                    {row.gdpEstimate && <span className="md-label bea-stage">{formatReferencePeriod(row.referencePeriod)} · {estimateNames[row.gdpEstimate]}</span>}
                  </Link>
                </th>
                <td className="md-mono">{row.firstActualText ?? '—'}</td>
                <td className="md-mono">{item.forecast == null ? '—' : row.consensusText}</td>
                <td>{value == null ? '—' : <Move value={value} />}</td>
                <td className="md-table-extra md-muted">{end === 'Conference'
                  ? row.context?.conference?.evidenceLabel ?? 'Unavailable' : row.evidenceLabel}</td>
              </tr>
            )
          })}
        </tbody>
      </table>
      <p className="md-note">{study.count > 0 && !study.exclude && '* Overlapping releases. '}
        A dash marks missing or unverified data. Select a date for the full release.</p>
    </details>
  )
}

function SeriesSources({ study }: { study: Study }) {
  const { catalyst, stats } = study
  return (
    <div className="md-sources md-event-sources">
      <details>
        <summary>Data and sources</summary>
        <p>{catalyst.eventBrief && catalyst.seriesDefinition} {catalyst.consensusPolicy}</p>
        <p>Dates are publication dates in UTC. Actuals are the first published figures.
          {' '}{catalyst.key === 'boj'
            ? 'Timed returns use the official decision minute. The Tokyo session compares its first and last minute closes. Its range uses the highest and lowest closes relative to the first. The press conference has a separate 60-minute window.'
            : 'PLXY changes are measured from the last close before release. Missing minutes break the comparison.'}</p>
        {(catalyst.key === 'gdp' || catalyst.key === 'pce') && <p>BEA publishes PCE prices monthly and updates quarterly GDP
          in successive estimates. Simultaneous releases share the same PLXY move. Other overlaps are marked separately.</p>}
        {catalyst.key === 'ppi' && <p>PPI tracks prices received by domestic producers. CPI tracks prices paid by urban consumers.
          The latest CPI at release uses only figures already public. The same-month comparison looks back at both reports, even when CPI came later.</p>}
        {catalyst.key === 'ecb' && <p>The policy gap subtracts the announced deposit rate from the latest Fed upper bound
          published by that decision. Forecast comparisons match calendar years across staff projection rounds.</p>}
        {stats && <p>Across {stats.eligibleCount} complete 90-minute windows, {stats.fullReversalCount} full reversals.
          {' '}Statement moves use the first 15 minutes. Conference moves run from +30 to +90 minutes.
          {' '}The directional threshold is {stats.noiseFloorPct}%.</p>}
        <p>Currency contributions use six synchronized Pyth FX minute closes and Plether basket weights.
          Positive values lift PLXY. A basis point (bp) is 0.01%. The sum can differ from observed or sampled returns.
          These are historical reference prices. Trading costs are excluded.</p>
        <a className="md-link" href={catalyst.archiveUrl} target="_blank" rel="noopener noreferrer">Official {catalyst.reporter} archive ↗</a>
      </details>
      <Link className="md-link" to="/macro/methodology">Methodology →</Link>
    </div>
  )
}

function History({ snapshot, manifest, now, stale }: {
  snapshot: MacroSeriesSnapshot
  manifest: MacroManifest
  now: number
  stale: boolean
}) {
  const { key } = snapshot.catalyst
  const related = key === 'ppi' ? 'cpi' : key === 'ecb' ? 'fomc' : null
  const benchmark = useQuery(macroSeriesOptions(manifest, related))
  const [params, setParams] = useSearchParams()
  const [cursor, setCursor] = useState<string>()
  const study = useMemo(() => seriesStudy(snapshot, params, benchmark.data), [snapshot, params, benchmark.data])
  const { items, end } = study
  const current = items.findIndex(item => item.row.slug === cursor)
  const index = current < 0 ? items.length - 1 : current
  const select = (i: number | null) => { setCursor(i == null ? undefined : items[i].row.slug) }
  const change = (update: ParamChanges) => { setParams(changeParams(params, update), { replace: true }) }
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
            <h1>{subjects[key]} &amp; the dollar</h1>
            {items.length > 0 && <p>{seriesTakeaway(study)}</p>}
          </div>
          <div className="series-window" data-insights-filter="macro_window">
            <span className="md-label">PLXY window</span>
            <Segments label="PLXY window" value={end} options={study.horizons}
              onChange={value => { change({ end: String(value).toLowerCase() }) }} />
          </div>
          <EventBrief catalyst={snapshot.catalyst} />
        </header>
        <div className="md-live-notices" role="status">
          {stale && <p>Refresh failed. Showing the last verified Macro snapshot.</p>}
          {benchmark.isError && related && <p>{symbol(related)} comparison is unavailable. <button className="md-link" type="button"
            onClick={() => { void benchmark.refetch() }}>Retry</button></p>}
        </div>
        <div className="series-main">
          <div className="series-plots">
            {items.length ? <SeriesChart study={study} index={index} select={select} /> :
              <p className="md-no-chart" role="status">{study.policy || study.exclude || study.meeting || study.estimate ? 'No matching releases.' : 'No published results or price history yet.'}</p>}
          </div>
          {items.length > 0 && <SeriesDetail study={study} index={index} select={select} />}
          <SeriesFilters study={study} change={filter} />
        </div>
        {items.length > 0 && <SeriesCompare study={study} params={params} change={change} selected={items[index]} />}
        <Archive study={study} />
        <SeriesSources study={study} />
      </article>
      <footer className="md-publication">
        <span>PLXY · Pyth FX · Updated {formatUtc(snapshot.asOf)}</span>
        <Link to="/macro/risk-scanner" className="md-link action-target">Risk scanner →</Link>
      </footer>
    </div>
  )
}

export function MacroSeriesPage({ catalystKey }: { catalystKey: MacroCatalystKey }) {
  const { manifest, snapshot, seriesQuery, manifestQuery, serverClockOffsetMs, isStaleNotice } =
    useMacroSeriesSnapshot(catalystKey)
  if ((manifestQuery.isLoading || seriesQuery.isLoading) && !snapshot) {
    return <Panel><LoadingState rows={5} /></Panel>
  }
  if ((manifestQuery.isError || seriesQuery.isError) && !snapshot) {
    return <ErrorState pageHeading title="Unable to load Macro series" message={seriesQuery.error?.message ?? manifestQuery.error?.message}
      onRetry={() => {
        if (!manifest || manifestQuery.isError) void manifestQuery.refetch()
        if (seriesQuery.isError) void seriesQuery.refetch()
      }} />
  }
  if (!snapshot || !manifest) return <EmptyState pageHeading title="Series unavailable" message="No archive is published for this category." />
  return <History key={catalystKey} snapshot={snapshot} manifest={manifest} stale={isStaleNotice}
    now={(manifestQuery.data?.fetchedAtMs ?? Date.parse(manifest.asOf)) + serverClockOffsetMs} />
}
