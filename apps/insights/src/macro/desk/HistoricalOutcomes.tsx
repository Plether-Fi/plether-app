import { Link } from 'react-router-dom'
import { median, SAMPLE_MEDIAN_MIN } from '../math'
import type { MacroCatalyst, MacroEarlyExcursion, MacroPolicyAction, MacroSurpriseDirection } from '../types'
import { GROUPS, groupByEstimate, groupPaths, move, reactionGroups, type Group, type ReleasePath, type TimeWindow } from './analysis'
import { Move } from './Controls'
import { minute, percent } from './format'
import { scannerLink } from './selection'

function Outcome({ label, paths, window, selected, matched, onSelect }: {
  label: string
  paths: ReleasePath[]
  window: TimeWindow
  selected: boolean
  matched: boolean
  onSelect?: () => void
}) {
  const values = paths.map(p => move(p, window.start, window.end))
  const up = values.filter(v => v > 0).length
  const down = values.filter(v => v < 0).length
  const flat = values.length - up - down
  const typical = values.length >= SAMPLE_MEDIAN_MIN ? median(values) : null
  return (
    <button className="md-outcome" type="button" aria-pressed={selected} disabled={!onSelect} onClick={onSelect}>
      <span>{label} <small>{values.length}</small>{matched && <em>Actual</em>}</span>
      <span className={up ? 'md-up' : 'md-muted'}>{up}<span className="sr-only"> up</span></span>
      <span className={down ? 'md-down' : 'md-muted'}>{down}<span className="sr-only"> down</span></span>
      <span>{typical == null ? <small>Small sample</small> : <Move value={typical} />}</span>
      {flat > 0 && <small className="md-flat">{flat} flat</small>}
    </button>
  )
}

const labels = { hike: 'Hikes', hold: 'Holds', cut: 'Cuts' }

export function HistoricalOutcomes({ paths, window, group, onSelect, actual, byPolicy, policy, onPolicy, action }: {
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
  // When rate decisions all met forecasts, the decision itself is the
  // meaningful split. Keep the forecast match visible alongside the counts.
  const estimates = groupByEstimate(paths)
  const rows = (byPolicy
    ? (['hike', 'hold', 'cut'] as const).map(key => ({
      label: labels[key], matches: paths.filter(path => path.row.policyAction === key),
      matched: action === key, selected: key === policy, select: () => { onPolicy(key === policy ? null : key); },
    }))
    : reactionGroups(paths).map(key => ({
      label: GROUPS[key], matches: groupPaths(paths, key), matched: key === actual,
      selected: key === group, select: () => { onSelect(key === group ? 'all' : key); },
    }))).filter(row => row.matches.length)
  const only = rows.length === 1 && rows[0].matches.length === paths.length ? rows[0] : null
  return (
    <section className="md-outcomes" aria-label="Historical outcomes">
      <div className="md-between">
        <h2>Past reactions</h2>
        <span className="md-label">PLXY · {minute(window.start)} → {minute(window.end)}</span>
      </div>
      {paths.length > 0 ? (
        <div role="group" aria-label={byPolicy ? 'Policy decisions' : estimates ? 'GDP estimate' : 'Actual versus forecast'}>
          <div className="md-outcome md-columns">
            <span>{byPolicy ? 'Decision' : estimates ? 'GDP estimate' : 'Actual vs forecast'}</span><span>Up</span><span>Down</span><span>Median</span>
          </div>
          <Outcome label={only?.label ?? (byPolicy ? 'All decisions' : 'All releases')} paths={paths} window={window}
            selected={byPolicy ? !policy : group === 'all'} matched={false}
            onSelect={only || rows.length === 0 ? undefined : () => { if (byPolicy) onPolicy(null); else onSelect('all'); }} />
          {!only && rows.map(({ label, matches, matched, selected, select }) => (
            <Outcome key={label} label={label} paths={matches} selected={selected} window={window}
              matched={matched} onSelect={select} />
          ))}
          {byPolicy && <p className="md-note">{paths.length === 1
            ? 'The decision matched the forecast.' : 'All ' + String(paths.length) + ' decisions matched forecasts.'}</p>}
          {estimates && <p className="md-note">Grouped by GDP estimate. No verified forecasts in this sample.</p>}
          {!byPolicy && !rows.length && <p className="md-note">No recorded forecasts for these releases.</p>}
        </div>
      ) : <p className="md-note">No prior releases with a complete price path for this window.</p>}
    </section>
  )
}

export function EarlyRisk({ catalyst, paths, current, basis, window, conference = false }: {
  conference?: boolean
  catalyst: MacroCatalyst
  paths: ReleasePath[]
  current?: MacroEarlyExcursion | null
  basis: string
  window: TimeWindow
}) {
  const historical = current === undefined
  const rows = paths.map(p => p.row).filter(row => row.eligibleForExcursion)
  const risk = (side: 'long' | 'short') => {
    const values = rows.flatMap(row => {
      const loss = side === 'long' ? row.first5mDownsideLongPct : row.first5mUpsideShortPct
      return loss == null ? [] : [loss]
    })
    const worst = historical
      ? values.length ? Math.max(...values) : null
      : current?.complete ? side === 'long' ? current.downsideLongUsdPct : current.upsideShortUsdPct : null
    const typical = historical && values.length >= SAMPLE_MEDIAN_MIN ? median(values) : null
    return (
      <div>
        <dt>Against <span className={side === 'long' ? 'text-chart-blue' : 'text-chart-violet'}>{side} USD</span></dt>
        <dd>{worst == null ? '—' : percent(worst)}</dd>
        {typical != null && <dd>Median {percent(typical)}</dd>}
      </div>
    )
  }
  const end = window.end === 15 ? 15 : 60
  const start = window.start < end ? window.start : 0
  return (
    <section className="md-early-risk" aria-label="First five minutes">
      <div className="md-between">
        <h2>{historical ? 'Worst first 5m' : 'First 5m risk'}</h2>
        {!conference && (
          <Link className="md-link action-target" to={scannerLink(catalyst.key, { side: 'long', start, end, limit: 0.15 })}>Risk scanner →</Link>
        )}
      </div>
      <dl>{risk('long')}{risk('short')}</dl>
      <p className="md-label">
        {historical ? <>{rows.length} {rows.length === 1 ? 'release' : 'releases'} · {basis}</>
          : current?.complete && current.rangeWidthPct != null
            ? <>Range {percent(current.rangeWidthPct)} · {current.basisLabel}</>
            : 'Requires five complete minutes'}
      </p>
    </section>
  )
}
