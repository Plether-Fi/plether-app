import { type Messages, useMessages } from '../../i18n/macro'
import { Link } from 'react-router-dom'
import { median, SAMPLE_MEDIAN_MIN } from '../math'
import type { MacroCatalyst, MacroEarlyExcursion, MacroPolicyAction, MacroSurpriseDirection } from '../types'
import { groupByEstimate, reactionGroups, groupPaths, move, type Group, type ReleasePath, type TimeWindow } from './analysis'
import { Move } from './Controls'
import { scannerLink } from './selection'

function Outcome({ label, paths, window, selected, matched, onSelect }: {
  label: string
  paths: ReleasePath[]
  window: TimeWindow
  selected: boolean
  matched: boolean
  onSelect?: () => void
}) {
  const i18n = useMessages()
  const values = paths.map(p => move(p, window.start, window.end))
  const up = values.filter(v => v > 0).length
  const down = values.filter(v => v < 0).length
  const flat = values.length - up - down
  const typical = values.length >= SAMPLE_MEDIAN_MIN ? median(values) : null
  return (
    <button className="md-outcome" type="button" aria-pressed={selected} disabled={!onSelect} onClick={onSelect}>
      <span>{label} <small>{i18n.number(values.length)}</small>{matched && <em>{i18n.t('macro.actual')}</em>}</span>
      <span className={up ? 'md-up' : 'md-muted'}>{i18n.number(up)}<span className="sr-only">{i18n.t('macro.up')}</span></span>
      <span className={down ? 'md-down' : 'md-muted'}>{i18n.number(down)}<span className="sr-only">{i18n.t('macro.down2')}</span></span>
      <span>{typical == null ? <small>{i18n.t('macro.smallSample2')}</small> : <Move value={typical} />}</span>
      {flat > 0 && <small className="md-flat">{i18n.t('macro.flat', { flat: i18n.number(flat) })}</small>}
    </button>
  )
}

function getLabels(i18n: Messages) {
  return { hike: i18n.t('macro.hikes'), hold: i18n.t('macro.holds'), cut: i18n.t('macro.cuts') }
}

export function HistoricalOutcomes({
  paths,
  window,
  group,
  onSelect,
  actual,
  byPolicy,
  policy,
  onPolicy,
  action,
}: {
  paths: ReleasePath[]
  window: TimeWindow
  group: Group
  onSelect: (group: Group) => void
  actual: MacroSurpriseDirection
  byPolicy: boolean
  policy?: MacroPolicyAction
  action?: MacroPolicyAction | null
  onPolicy: (policy: MacroPolicyAction | null) => void
}) {
  const i18n = useMessages()
  // When rate decisions all met forecasts, the decision itself is the
  // meaningful split. Keep the forecast match visible alongside the counts.
  const estimates = groupByEstimate(paths)
  const rows = (
    byPolicy
      ? (['hike', 'hold', 'cut'] as const).map(key => ({
          key,
          label: getLabels(i18n)[key],
          matches: paths.filter(path => path.row.policyAction === key),
          matched: action === key,
          selected: key === policy,
          select: () => {
            onPolicy(key === policy ? null : key)
          },
        }))
      : reactionGroups(paths).map(key => ({
          key,
          label: i18n.t(`macro.scenario.${key}`),
          matches: groupPaths(paths, key),
          matched: key === actual,
          selected: key === group,
          select: () => {
            onSelect(key === group ? 'all' : key)
          },
        }))
  ).filter(row => row.matches.length)
  const only = rows.length === 1 && rows[0].matches.length === paths.length ? rows[0] : null
  return (
    <section className="md-outcomes" aria-label={i18n.t('macro.historicalOutcomes')}>
      <div className="md-between">
        <h2>{i18n.t('macro.pastReactions')}</h2>
        <span className="md-label">
          {i18n.t('macro.plxyMinuteMinute2', {
            minute: i18n.minute(window.start),
            minute2: i18n.minute(window.end),
          })}
        </span>
      </div>
      {paths.length > 0 ? (
        <div role="group" aria-label={byPolicy ? i18n.t('macro.policyDecisions') : i18n.t(estimates ? 'macro.gdpEstimate' : 'macro.actualVersusForecast')}>
          <div className="md-outcome md-columns">
            <span>{byPolicy ? i18n.t('macro.decision') : i18n.t(estimates ? 'macro.gdpEstimate' : 'macro.actualVsForecast')}</span>
            <span>{i18n.t('macro.up2')}</span>
            <span>{i18n.t('macro.down3')}</span>
            <span>{i18n.t('macro.median')}</span>
          </div>
          <Outcome
            label={only?.label ?? (byPolicy ? i18n.t('macro.allDecisions') : i18n.t('macro.allReleases'))}
            paths={paths}
            window={window}
            selected={byPolicy ? !policy : group === 'all'}
            matched={false}
            onSelect={
              only || rows.length === 0
                ? undefined
                : () => {
                    if (byPolicy) onPolicy(null)
                    else onSelect('all')
                  }
            }
          />
          {!only &&
            rows.map(({ key, label, matches, matched, selected, select }) => (
              <Outcome
                key={key}
                label={label}
                paths={matches}
                selected={selected}
                window={window}
                matched={matched}
                onSelect={select}
              />
            ))}
          {byPolicy && (
            <p className="md-note">
              {paths.length === 1
                ? i18n.t('macro.theDecisionMatchedTheForecast')
                : i18n.t('macro.allDecisionsMatchedForecasts', { count: i18n.number(paths.length) })}
            </p>
          )}
          {estimates && <p className="md-note">{i18n.t('macro.bea.noForecasts')}</p>}
          {!byPolicy && !rows.length && <p className="md-note">{i18n.t('macro.noRecordedForecastsForTheseReleases')}</p>}
        </div>
      ) : (
        <p className="md-note">{i18n.t('macro.noPriorReleasesWithAComplete')}</p>
      )}
    </section>
  )
}

export function EarlyRisk({
  catalyst,
  paths,
  current,
  basis,
  window,
  conference = false,
}: {
  conference?: boolean
  catalyst: MacroCatalyst
  paths: ReleasePath[]
  current?: MacroEarlyExcursion | null
  basis: string
  window: TimeWindow
}) {
  const i18n = useMessages()
  const historical = current === undefined
  const rows = paths.map(p => p.row).filter(row => row.eligibleForExcursion)
  const risk = (side: 'long' | 'short') => {
    const values = rows.flatMap(row => {
      const loss = side === 'long' ? row.first5mDownsideLongPct : row.first5mUpsideShortPct
      return loss == null ? [] : [loss]
    })
    const worst = historical
      ? values.length
        ? Math.max(...values)
        : null
      : current?.complete
        ? side === 'long'
          ? current.downsideLongUsdPct
          : current.upsideShortUsdPct
        : null
    const typical = historical && values.length >= SAMPLE_MEDIAN_MIN ? median(values) : null
    return (
      <div>
        <dt>
          {i18n.t('macro.against3')}
          <span className={side === 'long' ? 'text-chart-blue' : 'text-chart-violet'}>{i18n.t(`macro.side.${side}`)} USD</span>
        </dt>
        <dd>{worst == null ? '—' : i18n.percent(worst)}</dd>
        {typical != null && <dd>{i18n.t('macro.medianTypical', { typical: i18n.percent(typical) })}</dd>}
      </div>
    )
  }
  const end = window.end === 15 ? 15 : 60
  const start = window.start < end ? window.start : 0
  return (
    <section className="md-early-risk" aria-label={i18n.t('macro.firstFiveMinutes')}>
      <div className="md-between">
        <h2>{historical ? i18n.t('macro.worstFirst5m') : i18n.t('macro.first5mRisk')}</h2>
        {!conference && (
          <Link className="md-link action-target" to={scannerLink(catalyst.key, { side: 'long', start, end, limit: 0.15 })}>
            {i18n.t('macro.riskScanner')}
          </Link>
        )}
      </div>
      <dl>
        {risk('long')}
        {risk('short')}
      </dl>
      <p className="md-label">
        {historical ? (
          <>
            {i18n.t('macro.releaseCount', { count: rows.length })} · {basis}
          </>
        ) : current?.complete && current.rangeWidthPct != null ? (
          <>
            {i18n.t('macro.range', {
              rangeWidthPct: i18n.percent(current.rangeWidthPct),
              basisLabel: i18n.basis(current.basis),
            })}
          </>
        ) : (
          i18n.t('macro.requiresFiveCompleteMinutes')
        )}
      </p>
    </section>
  )
}
