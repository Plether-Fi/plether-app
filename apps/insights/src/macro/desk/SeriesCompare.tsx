import { useLayoutEffect, useRef, type ReactNode } from 'react'
import { indexCurrencies } from '../../hedge/reference'
import { Link, useLocation } from 'react-router-dom'
import { estimateNames, isBeaReport, previousQuarter } from '../bea'
import { beaFacts } from './beaRows'
import { bojVote } from '../boj'
import { nearbyRelease } from '../ecb'
import { formatReferencePeriod, formatStatementPresserOutcomeLabel } from '../math'
import { isBlsReport, priorMonth } from '../report'
import { PathsChart } from './PathsChart'
import { ReportSummary } from './ReportSummary'
import { SeriesReports } from './SeriesReports'
import { comparisonSummary, reportFacts, reportNumber } from './reportRows'
import { Choice, Move } from './Controls'
import { asDecision, target, voteTally } from './fedFormat'
import { policyRate, rateChange } from './policyFormat'
import { move, overlaps } from './analysis'
import { basisPoints, dateLabel, minute, pathColor, percent, symbol, timeLabel, tone } from './format'
import { breakdown, comparePair, comparisonBrief, horizonLabel, reaction, releaseLink, type Horizon, type Observation, type Study } from './series'
import type { ParamChanges } from './selection'

type Field = [label: string, value: (item: Observation) => ReactNode]

function price(item: Observation, end: Horizon) {
  const value = reaction(item, end)
  return value == null ? '—' : <Move value={value} />
}

// Read the old text list only for snapshots that predate structured reports.
function legacyDetail(item: Observation, label: string) {
  const value = item.row.context?.details.find(field => field.label === label)?.value
  return value?.startsWith('Omitted (') ? 'Omitted*' : value ?? '—'
}

function conferenceFields(end: Horizon) {
  const fields: Field[] = []
  if (end !== 15) fields.push(['Statement · +15m', item => price(item, 15)])
  fields.push(['Before press · +15 to +30m', ({ path, row }) => {
    const drift = row.statementPresserReversal?.prePresserDriftPct
    return path && path.returns.length > 30 && drift != null ? <Move value={drift} /> : '—'
  }], ['Presser · +30 to +90m', ({ row, path }) => {
    const rev = row.statementPresserReversal
    return path && rev?.eligibleForAggregate && rev.presserReturnPct != null ? <Move value={rev.presserReturnPct} /> : '—'
  }])
  if (end !== 90) fields.push(['Net · +90m', item => price(item, 90)])
  fields.push(['Outcome at +90m', ({ row, path }) => path && row.statementPresserReversal?.eligibleForAggregate
    ? formatStatementPresserOutcomeLabel(row.statementPresserReversal.outcome) : '—'])
  return fields
}

function ecbReport(item: Observation) {
  const report = item.row.context?.report
  return report?.kind === 'ecb' ? report : undefined
}

function bojReport(item: Observation) {
  const report = item.row.context?.report
  return report?.kind === 'boj' ? report : undefined
}

function comparisonFields({ catalyst, end }: Study, pair: readonly Observation[]): Field[] {
  const fields: Field[] = [
    ['Actual', item => item.row.firstActualText ?? '—'],
    ['PLXY · ' + horizonLabel(end), item => price(item, end)],
  ]
  if ((catalyst.key !== 'gdp' && catalyst.key !== 'pce') || pair.some(item => item.forecast != null)) {
    fields.splice(1, 0, ['Forecast', item => item.forecast == null ? '—' : item.row.consensusText])
  }
  const report = pair.find(item => item.row.context?.report)?.row.context?.report
  if (isBlsReport(report)) {
    fields.unshift(['Report month', item => formatReferencePeriod(item.row.referencePeriod, 'short')])
    for (const fact of reportFacts(report)) {
      fields.push([fact.label, item => {
        const other = item.row.context?.report
        const match = isBlsReport(other) && reportFacts(other).find(row => row.id === fact.id && row.unit === fact.unit)
        if (!match) {
          if (fact.id === 'u3') return legacyDetail(item, 'Unemployment rate')
          if (fact.id === 'core') return legacyDetail(item, 'Core CPI-U (m/m SA)')
          if (fact.id === 'annual') return legacyDetail(item, catalyst.key === 'ppi' ? 'Final demand 12-month (NSA)' : 'All-items 12-month (NSA)')
          return '—'
        }
        if (match.value === 'first_published') return 'First print'
        return match.value === 'missing_base' ? 'Omitted*' : reportNumber(match.value, match.unit)
      }])
    }
  }
  if (catalyst.key === 'gdp' || catalyst.key === 'pce') {
    const gdp = catalyst.key === 'gdp'
    fields.unshift([gdp ? 'Quarter' : 'Report month', item => formatReferencePeriod(item.row.referencePeriod, 'short')])
    if (gdp) fields.splice(1, 0, ['Estimate', ({ row }) => row.gdpEstimate ? estimateNames[row.gdpEstimate] : '—'])
    if (isBeaReport(report)) {
      for (const fact of beaFacts(report)) fields.push([fact.label, ({ row }) => {
        const r = row.context?.report
        const match = isBeaReport(r) && beaFacts(r).find(item => item.id === fact.id)
        return match ? reportNumber(match.value, match.unit) : '—'
      }])
      fields.push([gdp ? 'GDP revision' : 'Prior month revision', ({ row }) => {
        const r = row.context?.report
        if (r?.kind === 'pce') return reportNumber(r.revisions[0].after.headline - r.revisions[0].before.headline, 'points')
        if (r?.kind === 'gdp') return r.previousEstimate ? reportNumber(r.headline - r.previousEstimate.headline, 'points') : 'First estimate'
        return '—'
      }])
    }
    if (pair.some(item => item.row.companion)) fields.push([gdp ? 'PCE · m/m' : 'GDP · ann.', ({ row }) => {
      const other = row.companion
      return other && <Link className="series-related" to={'/macro/' + other.slug}>
        {other.actual == null ? '—' : reportNumber(other.actual, 'rate')} ↗
      </Link>
    }])
  }
  switch (catalyst.key) {
    case 'cpi':
      if (!report) fields.push(['Core CPI · m/m', item => legacyDetail(item, 'Core CPI-U (m/m SA)')],
        ['CPI · y/y', item => legacyDetail(item, 'All-items 12-month (NSA)')])
      break
    case 'nfp':
      if (report) {
        for (const [key, label] of [['goods', 'Private goods'], ['services', 'Private services'], ['government', 'Government jobs']] as const) {
          fields.push([label, item => {
            const r = item.row.context?.report
            return r?.kind === 'nfp' ? reportNumber(key === 'government' ? r.industries.government : r[key], 'jobs') : '—'
          }])
        }
      }
      if (end !== 1) fields.push(['PLXY · +1m', item => price(item, 1)])
      fields.push(['PLXY · +5 to +15m', ({ path }) => path ? <Move value={move(path, 5, 15)} /> : '—'])
      if (!report) fields.push(['Unemployment', item => legacyDetail(item, 'Unemployment rate')])
      break
    case 'ppi':
      if (report) fields.push(['Latest CPI at release', item => {
        const cpi = item.row.context?.cpiAtRelease
        return cpi ? <Link className="series-related" to={'/macro/' + cpi.slug}>
          <span>{reportNumber(cpi.monthly, 'rate')}<small>{formatReferencePeriod(cpi.referencePeriod, 'short')}</small></span>
        </Link> : '—'
      }])
      fields.push(['CPI · same month', item => {
        const cpi = item.related
        return cpi?.row.firstActualText ? <>{cpi.row.firstActualText}<small>
          {dateLabel(cpi.date)}{Date.parse(cpi.date) > Date.parse(item.date) && ' · Later'}
        </small></> : '—'
      }],
        ['CPI reaction · ' + horizonLabel(end), item => item.related ? (
          <Link className="series-related" to={'/macro/' + item.related.row.slug}>
            {price(item.related, end)} <span className="md-muted">↗</span>
          </Link>
        ) : '—'])
      break
    case 'fomc':
      if (report) fields.push(
        ['Target range', item => {
          const r = asDecision(item.row.context?.report)
          return r ? <>{target(r)}<small>{rateChange(r.headline - r.previousUpper)}</small></> : '—'
        }],
        ['Vote · for / against', item => {
          const r = asDecision(item.row.context?.report)
          return r ? voteTally(r) : '—'
        }],
        ['New projections', item => {
          const r = asDecision(item.row.context?.report)
          return r ? r.projections ? 'Yes' : 'No' : '—'
        }])
      fields.push(...conferenceFields(end))
      break
    case 'ecb':
      fields.push(['Refinancing rate', item => {
        const r = ecbReport(item)
        return r ? policyRate(r.refinancing) : legacyDetail(item, 'MRO rate')
      }])
      if (report) fields.push(
        ['Marginal lending', item => {
          const r = ecbReport(item)
          return r ? policyRate(r.lending) : '—'
        }],
        ['Deposit change', item => {
          const r = ecbReport(item)
          return r ? rateChange(r.headline - r.previous.headline) : '—'
        }],
        ['In effect from', item => {
          const r = ecbReport(item)
          return r ? dateLabel(r.effectiveOn, true) : '—'
        }],
        ['New projections', item => {
          const r = ecbReport(item)
          return r ? r.projections ? 'Yes' : 'No' : '—'
        }])
      fields.push(['Fed upper bound', item => item.related?.actual != null ? (
        <Link className="series-related" to={'/macro/' + item.related.row.slug}>
          {item.related.row.firstActualText} <span className="md-muted">↗</span>
        </Link>
      ) : '—'], ['Fed minus ECB', ({ actual, related }) => actual != null && related?.actual != null
        ? String(related.actual - actual).replace('-', '−') + ' bp' : '—'],
      ['EUR contribution · ' + horizonLabel(end), item => {
        const euro = breakdown(item, end)?.legs.find(leg => leg.code === 'EUR')
        return euro ? basisPoints(euro.bp) + ' bp' : '—'
      }], ...conferenceFields(end))
      if (pair.some(item => ecbReport(item)?.nearby)) fields.push(['Nearby US data', item => {
        const r = ecbReport(item)
        const other = r && nearbyRelease(r)
        return other ? <>{other.label}<small>{minute(other.offset)}</small></> : '—'
      }])
      break
    case 'boj':
      if (report) fields.push(
        ['Decision · UTC', ({ row }) => row.effectiveAt ? timeLabel(row.effectiveAt) : '—'],
        ['Target change', item => {
          const r = bojReport(item)
          return r ? rateChange(r.headline - r.previous.headline) : '—'
        }],
        ['Vote · for / against', item => {
          const r = bojReport(item)
          return r ? <>{bojVote(r)}{r.vote.absent.length > 0 && <small>{r.vote.absent.length} absent</small>}</> : '—'
        }],
        ['Dissenting rate', item => {
          const r = bojReport(item)
          return r?.vote.against.length ? [...new Set(r.vote.against.map(d => policyRate(d.preferred)))].join(', ') : '—'
        }],
        ['New Outlook', item => {
          const r = bojReport(item)
          return r ? r.projections ? 'Yes' : 'No' : '—'
        }])
      if (report && end !== 15) fields.push(['Decision · +15m', item => price(item, 15)])
      if (end !== 'Tokyo') fields.push(['Tokyo session', item => price(item, 'Tokyo')])
      if (end !== 'Conference') fields.push(['Presser · +60m', item => price(item, 'Conference')])
      fields.push(['Tokyo range', ({ row }) => row.context?.session ? percent(row.context.session.rangePct) : '—'])
      if (pair.some(item => breakdown(item, end))) fields.push(['JPY contribution · ' + horizonLabel(end), item => {
        const yen = breakdown(item, end)?.legs.find(leg => leg.code === 'JPY')
        return yen ? basisPoints(yen.bp) + ' bp' : '—'
      }])
  }
  if (pair.some(item => overlaps(item.row).length)) fields.push(['Overlap', item => overlaps(item.row).length ? 'Yes' : 'None'])
  return fields
}

function PairBreadth({ pair, end, years }: { pair: readonly Observation[]; end: Horizon; years: boolean }) {
  const groups = pair.map(item => ({ date: item.date, data: breakdown(item, end) }))
  if (groups.some(group => !group.data)) return null
  return (
    <section className="series-breadth" aria-label="Dollar breadth">
      <h3>Dollar breadth <span className="md-label">· {horizonLabel(end)}</span></h3>
      {groups.map(({ date, data }) => data && (
        <div key={date}>
          <div className="md-between">
            <strong>{dateLabel(date, years)}</strong>
            <span>USD up vs <b>{data.higher} of {data.legs.length}</b></span>
          </div>
          <ul>
            {indexCurrencies.map(code => {
              const bp = data.legs.find(leg => leg.code === code)?.bp ?? 0
              const direction = bp > 0 ? 'up' : bp < 0 ? 'down' : 'flat'
              return <li key={code} className={tone(bp)} aria-label={'USD ' + direction + ' vs ' + code}>
                <span>{code}</span>
                <b aria-hidden="true">{bp > 0 ? '↑' : bp < 0 ? '↓' : '–'}</b>
              </li>
            })}
          </ul>
        </div>
      ))}
      <p className="md-label">USD direction against each currency, from Pyth minute closes.</p>
    </section>
  )
}

function PairReaction({ pair, end, years }: { pair: readonly Observation[]; end: Horizon; years: boolean }) {
  if (typeof end !== 'number') return null
  const paths = pair.flatMap(item => item.path && reaction(item, end) != null ? [item.path] : [])
  const both = pair.every(item => item.row.companion)
  return (
    <section className="report-leaders" aria-label="PLXY comparison">
      <h3>{both && 'PCE + GDP · '}PLXY reaction</h3>
      <p className="md-label">From the pre-release close through {minute(end)}.</p>
      {paths.length > 0 && <PathsChart paths={paths} start={0} end={end} rebase={false} presser={false} />}
      <dl>
        {pair.map((item, index) => (
          <div key={item.row.slug}>
            <dt>{paths.length === 2 && <i className="md-dot" style={{ backgroundColor: pathColor(index) }} />}
              {dateLabel(item.date, years)}</dt>
            <dd className="md-mono">{reaction(item, end) == null ? 'Unavailable' : price(item, end)}</dd>
          </div>
        ))}
      </dl>
      {both && <p className="md-note">The releases share one PLXY window per date. Their individual effects cannot be separated.</p>}
    </section>
  )
}

function comparisonLink(item: Observation) {
  return item.row.context?.report && !item.path ? 'Report' : 'Replay'
}

export function SeriesCompare({ study, params, change, selected }: {
  study: Study
  params: URLSearchParams
  change: (params: ParamChanges) => void
  selected: Observation
}) {
  const { items, catalyst } = study
  const container = useRef<HTMLElement>(null)
  const decision = useRef<HTMLElement>(null)
  const { hash } = useLocation()
  useLayoutEffect(() => {
    if (hash === '#compare') container.current?.scrollIntoView({ block: 'start' })
    if (hash === '#decision') decision.current?.scrollIntoView({ block: 'start' })
  }, [hash])
  const pair = comparePair(items, params)
  if (!pair) return <SeriesReports study={study} pair={null} history change={change} anchor={decision} />
  const [a, b] = pair
  const brief = comparisonBrief(study, pair)
  const first = a.row.context?.report
  const second = b.row.context?.report
  const mix = isBlsReport(first) && isBlsReport(second) && first.kind === second.kind ? comparisonSummary(first, second) : null
  const fed = first?.kind === 'fomc' && second?.kind === 'fomc'
  const ecb = first?.kind === 'ecb' && second?.kind === 'ecb'
  const boj = first?.kind === 'boj' && second?.kind === 'boj'
  const policy = fed || ecb || boj
  const projections = items.filter(item => (bojReport(item) ?? ecbReport(item) ?? asDecision(item.row.context?.report))?.projections).slice(-2)
  const latest = items[items.length - 1]
  const previous = items[items.length - 2]
  const match = a.actual != null && a.actual === b.actual && a.forecast != null && a.forecast === b.forecast
  const custom = params.has('a') || params.has('b')
  const sameAction = !!a.row.policyAction && a.row.policyAction === b.row.policyAction
  const similar = a.forecast != null && b.forecast != null &&
    a.row.surprise.direction === b.row.surprise.direction && a.row.policyAction === b.row.policyAction
  const earlierStage = b.row.gdpEstimate && items.find(item =>
    item.row.referencePeriod === previousQuarter(b.row.referencePeriod) && item.row.gdpEstimate === b.row.gdpEstimate)
  const sameQuarter = b.row.gdpEstimate && a.row.referencePeriod === b.row.referencePeriod
  const reason = sameQuarter ? 'Same quarter · different estimates' :
    b.row.gdpEstimate && a.row.gdpEstimate === b.row.gdpEstimate ? 'Same estimate across quarters' : match ? 'Matching prints and forecasts' : custom ? null :
    sameAction ? 'Same policy action' : similar ? 'Closest surprise in the same direction' : 'Latest two releases'
  const swap = () => { change({ a: b.row.slug, b: a.row.slug }) }
  const years = items[0].date.slice(0, 4) !== items[items.length - 1].date.slice(0, 4)
  return (
    <section className="series-compare" aria-label="Compare releases" id="compare" ref={container}>
      <div className="series-pair">
        <div className="md-between series-compare-heading">
          <h2>Compare releases{reason && <span className="md-label">{reason}</span>}</h2>
          <div className="series-compare-actions">
            {earlierStage && earlierStage !== a && <button className="md-link" type="button" onClick={() => {
              change({ a: earlierStage.row.slug, b: b.row.slug, history: null })
            }}>Same estimate last quarter</button>}
            {projections.length === 2 && <button className="md-link" type="button" onClick={() => {
              change({ a: projections[0].row.slug, b: projections[1].row.slug, breakdown: catalyst.key === 'fomc' ? 'dots' : 'projections', history: null })
            }}>{catalyst.key === 'fomc' ? 'Latest two SEPs' : 'Latest two projections'}</button>}
            {(a !== previous || b !== latest) && (
              <button className="md-link" type="button" onClick={() => { change({ a: previous.row.slug, b: latest.row.slug }) }}>
                {catalyst.category === 'central_bank' ? 'Latest decisions' : 'Latest two'}
              </button>
            )}
            <button className="md-link" type="button" onClick={swap}>Swap dates</button>
            {custom && <button className="md-link" type="button" onClick={() => { change({ a: null, b: null }) }}>Reset</button>}
          </div>
        </div>
        {brief && <ReportSummary {...brief} />}
        <table>
          <caption className="sr-only">{symbol(catalyst.key)} comparison by release date</caption>
          <colgroup><col /><col /><col /></colgroup>
          <thead><tr>
            <th scope="col">Release{!years && ' · ' + a.date.slice(0, 4)}</th>
            {pair.map((item, i) => <th key={i} scope="col">
              <Choice label={i ? 'Second release' : 'First release'} value={item.row.slug} onChange={value => {
                if (value === pair[1 - i].row.slug) swap()
                else change({ a: i ? a.row.slug : value, b: i ? value : b.row.slug })
              }}>
                {items.slice().reverse().map(option => <option key={option.row.slug} value={option.row.slug}>
                  {dateLabel(option.date, years)}
                </option>)}
              </Choice>
            </th>)}
          </tr></thead>
          <tbody>
            {comparisonFields(study, pair).map(([label, render]) => (
              <tr key={label}>
                <th scope="row">{label}</th>
                {pair.map(item => <td key={item.row.slug} className="md-mono">{render(item)}</td>)}
              </tr>
            ))}
          </tbody>
          <tfoot><tr>
            <th scope="row">
              {!pair.includes(selected) && <button type="button" className="md-link"
                aria-label={'Use ' + dateLabel(selected.date, true) + ' for the second release'} onClick={() => {
                change({ a: a.row.slug, b: selected.row.slug })
              }}>Use {dateLabel(selected.date)}</button>}
            </th>
            {pair.map(item => <td key={item.row.slug}>
              <Link to={releaseLink(item, study.end)} className="md-link"
                aria-label={'Open ' + dateLabel(item.date, true) + ' ' + comparisonLink(item).toLowerCase()}>
                {comparisonLink(item)} →
              </Link>
            </td>)}
          </tr></tfoot>
        </table>
        {pair.some(item => item.row.companion) && <p className="md-note">GDP is annualized quarterly growth. Monthly PCE measures the change in prices.</p>}
        {catalyst.key === 'boj' && <p className="md-note">Actual and forecast use the overnight target. The Tokyo session includes the decision.
          Each window uses its own starting price. JPY measures the yen’s contribution to PLXY where available.</p>}
        {catalyst.key === 'ecb' && <p className="md-note">Actual and forecast use the deposit rate. The Fed gap uses the latest
          announced upper bound. EUR shows its signed contribution to PLXY from Pyth minute closes. Each interval starts at its own price.</p>}
        {catalyst.key === 'fomc' && <p className="md-note">Actual and forecast use the upper bound. The statement covers the first 15 minutes.
          Each interval uses its own starting price. Net PLXY uses the pre-release close.</p>}
        {catalyst.key === 'ppi' && <p className="md-note">The same-month CPI and its PLXY reaction are retrospective.
          “Later” marks CPI published after PPI.</p>}
        {catalyst.key === 'cpi' && pair.map(item => {
          const r = item.row.context?.report
          if (r?.kind === 'cpi') return (r.annual === 'missing_base' || r.coreAnnual === 'missing_base') &&
            <p key={item.row.slug} className="md-note">* {dateLabel(item.date, years)} · BLS lacks the{' '}
              {formatReferencePeriod(priorMonth(r.referencePeriod, 12), 'short')} base for annual comparisons.</p>
          const omitted = item.row.context?.details.find(field => field.value.startsWith('Omitted ('))
          return omitted && <p key={item.row.slug} className="md-note">
            * {dateLabel(item.date, years)} · {omitted.label} · {omitted.value}
          </p>
        })}
      </div>
      {policy ? (
        <aside className="series-companion">
          <section className="report-leaders fed-leaders" aria-live="polite">
            <h3>{brief ? 'Risks in the statements' : 'What changed'}</h3>
            {brief && first.topics.risks === second.topics.risks
              ? <p><b>Both dates</b> · {first.topics.risks}</p>
              : [first, second].map(r => <p key={r.publishedAt}>
                <b>{dateLabel(r.publishedAt, years)}</b> · {brief ? r.topics.risks : r.takeaway}
              </p>)}
          </section>
          <PairBreadth pair={pair} end={study.end} years={years} />
        </aside>
      ) : mix ? (
        <aside className="series-companion">
          <section className="report-leaders" aria-live="polite">
            <h3>{mix.title}</h3>
            <dl>{mix.rows.map(({ period, label, value }) => (
              <div key={period}>
                <dt><span className="md-label">{period}</span>{label}</dt>
                <dd className="md-mono">{value}</dd>
              </div>
            ))}</dl>
          </section>
          <PairBreadth pair={pair} end={study.end} years={years} />
        </aside>
      ) : isBeaReport(first) && isBeaReport(second) ? (
        <aside className="series-companion">
          <PairReaction pair={pair} end={study.end} years={years} />
          <PairBreadth pair={pair} end={study.end} years={years} />
        </aside>
      ) : <PairBreadth pair={pair} end={study.end} years={years} />}
      <SeriesReports study={study} pair={pair} history={params.has('history')} change={change} anchor={decision} />
    </section>
  )
}
