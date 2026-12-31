import { useMessages } from '../../i18n/macro'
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
import { eventTime, symbol } from './format'
import { changeParams, LIMITS, readRisk, SCAN_ENDS, scannerLink } from './selection'

type RankedResult = ReturnType<typeof rankSeries>[number]

function ReleaseBars({ result, settings }: { result: RankedResult; settings: RiskSettings }) {
  const i18n = useMessages()
  const { observations, catalyst, typical, worst } = result
  const byTime = [...observations].reverse()
  const years = [...new Set(byTime.map(item => item.path.date.slice(0, 4)))]
  const overlapCount = byTime.filter(item => overlaps(item.path.row).length > 0).length
  return (
    <section className="md-inspect" aria-label={i18n.t('macro.adverseMovesByRelease')}>
      <div className="md-between">
        <h2>
          {i18n.rich('macro.worstMoveAgainst', {
            shortTitle: result.paired ? i18n.t('macro.bea.pair') : i18n.shortTitle(catalyst),
            value: (
              <span className={settings.side === 'long' ? 'text-chart-blue' : 'text-chart-violet'}>
                {i18n.t(`macro.side.${settings.side}`)}
              </span>
            ),
          })}
        </h2>
        <Link className="md-link action-target shrink-0" to={scannerLink(catalyst.key, settings, true)}>
          {i18n.t('macro.seePaths')}
        </Link>
      </div>
      <p className="md-bar-summary">
        {typical == null ? i18n.t('macro.smallSample2') : i18n.t('macro.medianAdverse', { typical: i18n.percent(typical) })}
        {' · '}
        {years.length > 1 ? years[0] + '–' + years[years.length - 1] : years[0]}
        {result.paired && ' · ' + i18n.t('macro.bea.countOnce')}
        {overlapCount > 0 && i18n.t('macro.withOverlappingReleases', { overlapCount: i18n.number(overlapCount) })}
      </p>
      <div className={'md-bars' + (byTime.length > 12 ? ' md-bars-many' : '')}>
        {byTime.map(({ path, worst: value, at, firstHit }) => {
          const label =
            i18n.dateLabel(path.date, true) +
            ' · ' +
            i18n.percent(value) +
            (value ? i18n.t('macro.atMinute', { minute: i18n.minute(at) }) : '')
          return (
            <Link
              className={'md-bar' + (firstHit == null ? '' : ' md-hit')}
              key={path.row.slug}
              onClick={() => {
                trackInteraction('replay', 'risk_release')
              }}
              to={scannerLink(catalyst.key, settings, true, path.row.slug)}
              title={label}
              aria-label={i18n.t('macro.replayLabelState', {
                label,
                state: firstHit == null ? '' : i18n.t('macro.reachedThresholdAt', { minute: i18n.minute(firstHit) }),
              })}
            >
              <b className="md-mono">{i18n.percent(value)}</b>
              <span>
                <i style={{ '--md-size': String((100 * value) / (worst || 1)) + '%' } as CSSProperties} />
              </span>
              <small>{i18n.dateLabel(path.date, years.length > 1)}</small>
            </Link>
          )
        })}
      </div>
      <p className="md-note">{i18n.t('macro.selectABarToReplayIts', { limit: i18n.percent(settings.limit, 2) })}</p>
    </section>
  )
}

export function RiskScanner({ manifest, calendar }: { manifest: MacroManifest; calendar: Calendar }) {
  const i18n = useMessages()
  const [params, setParams] = useSearchParams()
  const settings = readRisk(params)
  const { side, start, end, limit } = settings
  const timed = manifest.catalysts.filter(cat =>
    manifest.events.some(
      event =>
        event.catalyst === cat.key &&
        event.activeWindowRevision != null &&
        event.effectiveAt &&
        (!event.timingPrecision || event.timingPrecision === 'confirmed_minute'),
    ),
  )
  const queries = useQueries({ queries: timed.map(cat => macroSeriesOptions(manifest, cat.key)) })
  const failed = timed.filter((cat, i) => queries[i].isError || !manifest.seriesAssets[cat.key])
  const loading = queries.some(query => query.isLoading)
  const ranked = rankSeries(
    queries.flatMap(query => (query.data ? [query.data] : [])),
    settings,
  )
  const covers = (item: RankedResult, key: string | null) => item.catalyst.key === key || (item.paired && key === 'gdp')
  const selected = ranked.find(item => covers(item, params.get('series'))) ?? ranked.at(0)
  const missing = timed.filter(cat => !failed.includes(cat) && !ranked.some(result => covers(result, cat.key)))
  const sessions = manifest.catalysts.filter(
    cat =>
      !timed.includes(cat) && manifest.events.some(event => event.catalyst === cat.key && event.timingPrecision === 'day_only'),
  )
  const update = (changes: Partial<RiskSettings>) => {
    setParams(changeParams(params, changes), { replace: true })
  }

  return (
    <section className="md-scanner" aria-label={i18n.t('macro.riskScanner2')}>
      <h1>
        {i18n.rich('macro.howOftenDidPlxyMoveAgainst', {
          value: (
            <span className={side === 'long' ? 'text-chart-blue' : 'text-chart-violet'}>{i18n.t(`macro.side.${side}`)}</span>
          ),
        })}
      </h1>
      <p className="md-intro">
        {i18n.rich('macro.plxyFromAtAnyMinuteClose', {
          state: side === 'long' ? i18n.t('macro.fell2') : i18n.t('macro.rose2'),
          strong: <strong>{i18n.t('macro.orMore', { limit: i18n.percent(limit, 2) })}</strong>,
          minute: i18n.minute(start, i18n.t('macro.thePreClose')),
          minute2: i18n.minute(end),
        })}
      </p>
      <div className="md-scan-controls" data-insights-filter="risk_window">
        <div data-insights-filter="risk_side">
          <span className="md-label">{i18n.t('macro.usdExposure')}</span>
          <SlidingGroup
            className="md-segments"
            role="group"
            aria-label={i18n.t('macro.usdExposure')}
            data-direction={side}
            indicatorClassName={
              side === 'long'
                ? 'border border-chart-blue/75 bg-chart-blue/10'
                : 'border border-chart-violet/75 bg-chart-violet/10'
            }
          >
            <button
              type="button"
              aria-pressed={side === 'long'}
              onClick={() => {
                update({ side: 'long' })
              }}
            >
              {i18n.t('macro.long')}
            </button>
            <button
              type="button"
              aria-pressed={side === 'short'}
              onClick={() => {
                update({ side: 'short' })
              }}
            >
              {i18n.t('macro.short')}
            </button>
          </SlidingGroup>
        </div>
        <div>
          <span className="md-label">{i18n.t('macro.start')}</span>
          <StartPicker
            window={settings}
            onChange={value => {
              update({ start: value })
            }}
          />
        </div>
        <div>
          <span className="md-label">{i18n.t('macro.end')}</span>
          <Segments
            label={i18n.t('macro.riskWindowEnd')}
            options={SCAN_ENDS}
            value={end}
            onChange={value => {
              update({ start: start < value ? start : 0, end: value })
            }}
          />
        </div>
        <div data-insights-filter="risk_threshold">
          <span className="md-label">{i18n.t('macro.adverseMove')}</span>
          <Choice
            label={i18n.t('macro.adverseMoveThreshold')}
            value={limit}
            onChange={value => {
              update({ limit: Number(value) })
            }}
          >
            {LIMITS.map(value => (
              <option value={value} key={value}>
                {i18n.percent(value, 2)}
              </option>
            ))}
          </Choice>
        </div>
      </div>
      {failed.length > 0 && (
        <p className="md-warning" role="alert">
          {i18n.t('macro.incompleteComparisonUnavailableSeries', { failed: failed.map(cat => symbol(cat.key)).join(', ') })}
          <button
            type="button"
            className="md-link"
            onClick={() => {
              for (const query of queries) if (query.isError) void query.refetch()
            }}
          >
            {i18n.t('macro.retry')}
          </button>
        </p>
      )}
      {loading ? (
        <LoadingState rows={5} />
      ) : selected ? (
        <>
          <div className="md-ranking" role="group" aria-label={i18n.t('macro.eventsRankedByFractionReachingThreshold')}>
            <div className="md-scan-row md-columns">
              <span>{i18n.t('macro.event')}</span>
              <span className="md-extra">{i18n.t('macro.nextUtc')}</span>
              <span>{i18n.t('macro.reached', { limit: i18n.percent(limit, 2) })}</span>
              <span className="md-extra">{i18n.t('macro.medianAdverse2')}</span>
              <span>{i18n.t('macro.worst')}</span>
              <span />
            </div>
            {ranked.map(result => {
              const { catalyst, hits, observations, typical, worst } = result
              const next = calendar.entries.find(entry => entry.catalyst.key === catalyst.key)?.next
              const date = next
                ? i18n.dateLabel(eventTime(next)) + ' · ' + i18n.scheduleLabel(next)
                : i18n.t('macro.unscheduled')
              const active = result === selected
              return (
                <button
                  key={catalyst.key}
                  type="button"
                  aria-pressed={active}
                  className="md-scan-row"
                  onClick={() => {
                    if (!active) trackInteraction('filter', 'risk_series')
                    setParams(changeParams(params, { series: catalyst.key }), { replace: true })
                  }}
                >
                  <span>
                    <strong>{result.paired ? i18n.t('macro.bea.pair') : i18n.shortTitle(catalyst)}</strong>
                    <small>{date}</small>
                  </span>
                  <span className="md-extra md-muted">{date}</span>
                  <span className="md-meter">
                    <b className="md-mono">
                      {hits} / {observations.length}
                    </b>
                    <i aria-hidden="true">
                      {[...observations].reverse().map(({ path, firstHit }) => (
                        <span key={path.row.slug} className={firstHit == null ? '' : 'md-hit'} />
                      ))}
                    </i>
                  </span>
                  <span className="md-extra md-mono">
                    {typical == null ? i18n.t('macro.smallSample2') : i18n.percent(typical)}
                  </span>
                  <span className={'md-mono' + (worst >= limit ? ' md-down' : '')}>{i18n.percent(worst)}</span>
                  <span aria-hidden="true" className="md-chevron" />
                </button>
              )
            })}
          </div>
          <div role="status" className="sr-only">
            {i18n.t('macro.reachedInOfReleases', {
              label: i18n.t(`macro.title.${selected.catalyst.key}`),
              limit: i18n.percent(limit, 2),
              hits: selected.hits,
              count: selected.observations.length,
            })}
          </div>
          <ReleaseBars settings={settings} result={selected} />
        </>
      ) : (
        <EmptyState title={i18n.t('macro.noCompletePathsInThisWindow')} message={i18n.t('macro.tryAShorterWindowOrCheck')} />
      )}
      <p className="md-note">
        {i18n.rich('macro.rankedByTheShareOfPast', {
          sessions: sessions.map(cat => (
            <span key={cat.key}>
              {i18n.rich('macro.hasNoVerifiedReleaseMinute', {
                link: <Link to={'/macro/' + cat.key}>{i18n.shortTitle(cat)}</Link>,
              })}
            </span>
          )),
          value:
            !loading &&
            missing.length > 0 &&
            i18n.t('macro.noCompletePathsThroughFor', {
              minute: i18n.minute(end),
              missing: missing.map(cat => symbol(cat.key)).join(', '),
            }),
        })}
      </p>
    </section>
  )
}
