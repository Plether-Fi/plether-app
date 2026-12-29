import type { CSSProperties } from 'react'
import { useQueries } from '@tanstack/react-query'
import { Link, useSearchParams } from 'react-router-dom'
import { trackInteraction } from '../../analytics/client'
import { macroSeriesOptions } from '../../api/macro'
import { SlidingGroup } from '../../components/SlidingGroup'
import { EmptyState, LoadingState } from '../../components/ui'
import type { MacroManifest } from '../types'
import { overlaps, rankSeries, type RiskSettings } from './analysis'
import type { Calendar } from './calendar'
import { Choice, Segments, StartPicker } from './Controls'
import { dateLabel, eventTime, minute, percent, scheduleLabel, shortTitle, symbol } from './format'
import { changeParams, LIMITS, readRisk, SCAN_ENDS, scannerLink } from './selection'

type RankedResult = ReturnType<typeof rankSeries>[number]

function ReleaseBars({ result, settings }: { result: RankedResult; settings: RiskSettings }) {
  const { observations, catalyst, typical, worst } = result
  const byTime = [...observations].reverse()
  const years = [...new Set(byTime.map(item => item.path.date.slice(0, 4)))]
  const overlapCount = byTime.filter(item => overlaps(item.path.row).length > 0).length
  return (
    <section className="md-inspect" aria-label="Adverse moves by release">
      <div className="md-between">
        <h2>{shortTitle(catalyst)} · worst move against <span className={settings.side === 'long' ? 'text-chart-blue' : 'text-chart-violet'}>{settings.side}</span></h2>
        <Link className="md-link action-target shrink-0" to={scannerLink(catalyst.key, settings, true)}>See paths →</Link>
      </div>
      <p className="md-bar-summary">
        {typical == null ? 'Small sample' : 'Median adverse ' + percent(typical)}
        {' · '}{years.length > 1 ? years[0] + '–' + years[years.length - 1] : years[0]}
        {result.paired && ' · Each shared release counts once'}
        {overlapCount > 0 && ' · ' + String(overlapCount) + ' with overlapping releases'}
      </p>
      <div className={'md-bars' + (byTime.length > 12 ? ' md-bars-many' : '')}>
        {byTime.map(({ path, worst: value, at, firstHit }) => {
          const label = dateLabel(path.date, true) + ' · ' + percent(value) + (value ? ' at ' + minute(at) : '')
          return (
            <Link className={'md-bar' + (firstHit == null ? '' : ' md-hit')} key={path.row.slug}
              onClick={() => { trackInteraction('replay', 'risk_release') }}
              to={scannerLink(catalyst.key, settings, true, path.row.slug)}
              title={label} aria-label={'Replay ' + label + (firstHit == null ? '' : ' · reached threshold at ' + minute(firstHit))}>
              <b className="md-mono">{percent(value)}</b>
              <span><i style={{ '--md-size': String(100 * value / (worst || 1)) + '%' } as CSSProperties} /></span>
              <small>{dateLabel(path.date, years.length > 1)}</small>
            </Link>
          )
        })}
      </div>
      <p className="md-note">
        Select a bar to replay its release. Highlighted bars reached {percent(settings.limit, 2)} at a minute close.
        {' '}Brief spikes between closes and actual stop fills are outside this measure.
      </p>
    </section>
  )
}

export function RiskScanner({ manifest, calendar }: { manifest: MacroManifest; calendar: Calendar }) {
  const [params, setParams] = useSearchParams()
  const settings = readRisk(params)
  const { side, start, end, limit } = settings
  const timed = manifest.catalysts.filter(cat =>
    manifest.events.some(event => event.catalyst === cat.key && event.activeWindowRevision != null &&
      event.effectiveAt && (!event.timingPrecision || event.timingPrecision === 'confirmed_minute')),
  )
  const queries = useQueries({ queries: timed.map(cat => macroSeriesOptions(manifest, cat.key)) })
  const failed = timed.filter((cat, i) => queries[i].isError || !manifest.seriesAssets[cat.key])
  const loading = queries.some(query => query.isLoading)
  const ranked = rankSeries(queries.flatMap(query => query.data ? [query.data] : []), settings)
  const covers = (item: RankedResult, key: string | null) => item.catalyst.key === key || (item.paired && key === 'gdp')
  const selected = ranked.find(item => covers(item, params.get('series'))) ?? ranked.at(0)
  const missing = timed.filter(cat => !failed.includes(cat) && !ranked.some(result => covers(result, cat.key)))
  const sessions = manifest.catalysts.filter(cat => !timed.includes(cat) &&
    manifest.events.some(event => event.catalyst === cat.key && event.timingPrecision === 'day_only'))
  const update = (changes: Partial<RiskSettings>) => { setParams(changeParams(params, changes), { replace: true }); }

  return (
    <section className="md-scanner" aria-label="Risk scanner">
      <h1>How often did PLXY move against a <span className={side === 'long' ? 'text-chart-blue' : 'text-chart-violet'}>{side}</span>?</h1>
      <p className="md-intro">
        PLXY {side === 'long' ? 'fell' : 'rose'} <strong>{percent(limit, 2)} or more</strong>
        {' '}from {minute(start, 'the pre-release close')} at any minute close through {minute(end)}.
      </p>
      <div className="md-scan-controls" data-insights-filter="risk_window">
        <div data-insights-filter="risk_side">
          <span className="md-label">USD exposure</span>
          <SlidingGroup className="md-segments" role="group" aria-label="USD exposure" data-direction={side}
            indicatorClassName={side === 'long' ? 'border border-chart-blue/75 bg-chart-blue/10' : 'border border-chart-violet/75 bg-chart-violet/10'}>
            <button type="button" aria-pressed={side === 'long'} onClick={() => { update({ side: 'long' }); }}>Long</button>
            <button type="button" aria-pressed={side === 'short'} onClick={() => { update({ side: 'short' }); }}>Short</button>
          </SlidingGroup>
        </div>
        <div>
          <span className="md-label">Start</span>
          <StartPicker window={settings} onChange={value => { update({ start: value }); }} />
        </div>
        <div>
          <span className="md-label">End</span>
          <Segments label="Risk window end" options={SCAN_ENDS} value={end}
            onChange={value => { update({ start: start < value ? start : 0, end: value }); }} />
        </div>
        <div data-insights-filter="risk_threshold">
          <span className="md-label">Adverse move</span>
          <Choice label="Adverse move threshold" value={limit} onChange={value => { update({ limit: Number(value) }); }}>
            {LIMITS.map(value => <option value={value} key={value}>{percent(value, 2)}</option>)}
          </Choice>
        </div>
      </div>
      {failed.length > 0 && (
        <p className="md-warning" role="alert">
          Incomplete comparison. Unavailable series · {failed.map(cat => symbol(cat.key)).join(', ')}.
          {' '}<button type="button" className="md-link" onClick={() => {
            for (const query of queries) if (query.isError) void query.refetch()
          }}>Retry</button>
        </p>
      )}
      {loading ? <LoadingState rows={5} /> : selected ? (
        <>
          <div className="md-ranking" role="group" aria-label="Events ranked by fraction reaching threshold">
            <div className="md-scan-row md-columns">
              <span>Event</span><span className="md-extra">Next · UTC</span>
              <span>Reached {percent(limit, 2)}</span><span className="md-extra">Median adverse</span><span>Worst</span><span />
            </div>
            {ranked.map(result => {
              const { catalyst, hits, observations, typical, worst } = result
              const next = calendar.entries.find(entry => entry.catalyst.key === catalyst.key)?.next
              const date = next ? dateLabel(eventTime(next)) + ' · ' + scheduleLabel(next) : 'Unscheduled'
              const active = result === selected
              return (
                <button key={catalyst.key} type="button" aria-pressed={active} className="md-scan-row"
                  onClick={() => {
                    if (!active) trackInteraction('filter', 'risk_series')
                    setParams(changeParams(params, { series: catalyst.key }), { replace: true })
                  }}>
                  <span><strong>{shortTitle(catalyst)}</strong><small>{date}</small></span>
                  <span className="md-extra md-muted">{date}</span>
                  <span className="md-meter">
                    <b className="md-mono">{hits} / {observations.length}</b>
                    <i aria-hidden="true">
                      {[...observations].reverse().map(({ path, firstHit }) => (
                        <span key={path.row.slug} className={firstHit == null ? '' : 'md-hit'} />
                      ))}
                    </i>
                  </span>
                  <span className="md-extra md-mono">{typical == null ? 'Small sample' : percent(typical)}</span>
                  <span className={'md-mono' + (worst >= limit ? ' md-down' : '')}>{percent(worst)}</span>
                  <span aria-hidden="true" className="md-chevron" />
                </button>
              )
            })}
          </div>
          <div role="status" className="sr-only">
            {selected.catalyst.shortTitle} reached {percent(limit, 2)} in {selected.hits} of {selected.observations.length} releases.
          </div>
          <ReleaseBars settings={settings} result={selected} />
        </>
      ) : (
        <EmptyState title="No complete paths in this window" message="Try a shorter window or check the published series history." />
      )}
      <p className="md-note">
        Ranked by the share of past releases that reached the threshold. Ties use the worst adverse move.
        {' '}All complete paths are included, even with overlapping releases. Historical counts are not forecasts.
        {sessions.map(cat => <span key={cat.key}> <Link to={'/macro/' + cat.key}>{cat.shortTitle}</Link> has no verified release minute.</span>)}
        {!loading && missing.length > 0 && ' No complete paths through ' + minute(end) + ' for ' + missing.map(cat => symbol(cat.key)).join(', ') + '.'}
      </p>
    </section>
  )
}
