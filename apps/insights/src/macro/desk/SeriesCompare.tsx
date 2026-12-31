import { SourceLanguage } from '../SourceLanguage'
import { type Messages, useMessages } from '../../i18n/macro'
import { useLayoutEffect, useRef, type ReactNode } from 'react'
import { indexCurrencies } from '../../hedge/reference'
import { Link, useLocation } from 'react-router-dom'
import { isBeaReport, previousQuarter } from '../bea'
import { beaFacts } from './beaRows'
import { bojVote } from '../boj'
import { nearbyRelease } from '../ecb'
import { isBlsReport, priorMonth } from '../report'
import { PathsChart } from './PathsChart'
import { ReportSummary } from './ReportSummary'
import { SeriesReports } from './SeriesReports'
import { comparisonSummary, reportFacts, reportNumber } from './reportRows'
import { Choice, Move } from './Controls'
import { asDecision, target, voteTally } from './fedFormat'
import { move, overlaps } from './analysis'
import { pathColor, symbol, tone } from './format'
import { breakdown, comparePair, comparisonBrief, horizonLabel, reaction, releaseLink, type Horizon, type Observation, type Study } from './series'
import type { ParamChanges } from './selection'

type Field = [label: string, value: (item: Observation) => ReactNode]

function price(item: Observation, end: Horizon) {
  const value = reaction(item, end)
  return value == null ? '—' : <Move value={value} />
}

// Read the old text list only for snapshots that predate structured reports.
function legacyDetail(i18n: Messages, item: Observation, label: string) {
  const value = item.row.context?.details.find(field => field.label === label)?.value
  if (value == null) return '—'
  if (value.startsWith('Omitted (')) return i18n.t('macro.omitted')
  return i18n.secondaryValue(value) ?? <span lang="en" dir="ltr">{value}</span>
}

function conferenceFields(i18n: Messages, end: Horizon) {
  const fields: Field[] = []
  if (end !== 15) fields.push([i18n.t('macro.statement15m'), item => price(item, 15)])
  fields.push([i18n.t('macro.beforePress15To30m'), ({ path, row }) => {
    const drift = row.statementPresserReversal?.prePresserDriftPct
    return path && path.returns.length > 30 && drift != null ? <Move value={drift} /> : '—'
  }], [i18n.t('macro.presser30To90m'), ({ row, path }) => {
    const rev = row.statementPresserReversal
    return path && rev?.eligibleForAggregate && rev.presserReturnPct != null ? <Move value={rev.presserReturnPct} /> : '—'
  }])
  if (end !== 90) fields.push([i18n.t('macro.net90m2'), item => price(item, 90)])
  fields.push([i18n.t('macro.outcomeAt90m'), ({ row, path }) => path && row.statementPresserReversal?.eligibleForAggregate
    ? i18n.outcome(row.statementPresserReversal.outcome) : '—'])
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

function comparisonFields(i18n: Messages, { catalyst, end }: Study, pair: readonly Observation[]): Field[] {
  const fields: Field[] = [
    [i18n.t('macro.actual'), item => i18n.releaseValue(item.row) ?? '—'],
    [i18n.t('macro.plxy', { horizonLabel: horizonLabel(end, i18n) }), item => price(item, end)],
  ]
  if ((catalyst.key !== 'gdp' && catalyst.key !== 'pce') || pair.some(item => item.forecast != null)) {
    fields.splice(1, 0, [i18n.t('macro.forecast'), item => item.forecast == null ? '—' : i18n.releaseValue(item.row, 'forecast')])
  }
  const report = pair.find(item => item.row.context?.report)?.row.context?.report
  if (isBlsReport(report)) {
    fields.unshift([i18n.t('macro.reportMonth'), item => i18n.period(item.row.referencePeriod, 'short')])
    for (const fact of reportFacts(report, i18n)) {
      fields.push([
        fact.label,
        item => {
          const other = item.row.context?.report
          const match = isBlsReport(other) && reportFacts(other, i18n).find(row => row.id === fact.id && row.unit === fact.unit)
          if (!match) {
            if (fact.id === 'u3') return legacyDetail(i18n, item, 'Unemployment rate')
            if (fact.id === 'core') return legacyDetail(i18n, item, 'Core CPI-U (m/m SA)')
            if (fact.id === 'annual')
              return legacyDetail(
                i18n,
                item,
                catalyst.key === 'ppi' ? 'Final demand 12-month (NSA)' : 'All-items 12-month (NSA)',
              )
            return '—'
          }
          if (match.value === 'first_published') return i18n.t('macro.firstPrint')
          return match.value === 'missing_base'
            ? i18n.t('macro.omitted')
            : reportNumber(match.value, match.unit, undefined, i18n)
        },
      ])
    }
  }
  if (catalyst.key === 'gdp' || catalyst.key === 'pce') {
    const gdp = catalyst.key === 'gdp'
    fields.unshift([i18n.t(gdp ? 'macro.bea.quarter' : 'macro.reportMonth'), item => i18n.period(item.row.referencePeriod, 'short')])
    if (gdp) fields.splice(1, 0, [i18n.t('macro.bea.stage'), ({ row }) => row.gdpEstimate ? i18n.t(`macro.scenario.${row.gdpEstimate}`) : '—'])
    if (isBeaReport(report)) {
      for (const fact of beaFacts(report, i18n)) fields.push([fact.label, ({ row }) => {
        const r = row.context?.report
        const match = isBeaReport(r) && beaFacts(r, i18n).find(item => item.id === fact.id)
        return match ? reportNumber(match.value, match.unit, undefined, i18n) : '—'
      }])
      fields.push([i18n.t(gdp ? 'macro.bea.revision' : 'macro.bea.priorRevision'), ({ row }) => {
        const r = row.context?.report
        if (r?.kind === 'pce') return reportNumber(r.revisions[0].after.headline - r.revisions[0].before.headline, 'points', undefined, i18n)
        if (r?.kind === 'gdp') return r.previousEstimate ? reportNumber(r.headline - r.previousEstimate.headline, 'points', undefined, i18n) : i18n.t('macro.bea.firstEstimate')
        return '—'
      }])
    }
    if (pair.some(item => item.row.companion)) fields.push([i18n.t(gdp ? 'macro.bea.pceMonth' : 'macro.bea.gdpAnn'), ({ row }) => {
      const other = row.companion
      return other && <Link className="series-related" to={'/macro/' + other.slug}>
        {other.actual == null ? '—' : reportNumber(other.actual, 'rate', undefined, i18n)} ↗
      </Link>
    }])
  }
  switch (catalyst.key) {
    case 'cpi':
      if (!report)
        fields.push(
          [i18n.t('macro.coreCpiMM'), item => legacyDetail(i18n, item, 'Core CPI-U (m/m SA)')],
          [i18n.t('macro.cpiYY'), item => legacyDetail(i18n, item, 'All-items 12-month (NSA)')],
        )
      break
    case 'nfp':
      if (report) {
        for (const [key, label] of [
          ['goods', i18n.t('macro.privateGoods')],
          ['services', i18n.t('macro.privateServices')],
          ['government', i18n.t('macro.governmentJobs')],
        ] as const) {
          fields.push([
            label,
            item => {
              const r = item.row.context?.report
              return r?.kind === 'nfp'
                ? reportNumber(key === 'government' ? r.industries.government : r[key], 'jobs', undefined, i18n)
                : '—'
            },
          ])
        }
      }
      if (end !== 1) fields.push([i18n.t('macro.plxy1m'), item => price(item, 1)])
      fields.push([i18n.t('macro.plxy5To15m'), ({ path }) => (path ? <Move value={move(path, 5, 15)} /> : '—')])
      if (!report) fields.push([i18n.t('macro.unemployment'), item => legacyDetail(i18n, item, 'Unemployment rate')])
      break
    case 'ppi':
      if (report)
        fields.push([
          i18n.t('macro.latestCpiAtRelease2'),
          item => {
            const cpi = item.row.context?.cpiAtRelease
            return cpi ? (
              <Link className="series-related" to={'/macro/' + cpi.slug}>
                <span>
                  {reportNumber(cpi.monthly, 'rate', undefined, i18n)}
                  <small>{i18n.period(cpi.referencePeriod, 'short')}</small>
                </span>
              </Link>
            ) : (
              '—'
            )
          },
        ])
      fields.push(
        [
          i18n.t('macro.cpiSameMonth'),
          item => {
            const cpi = item.related
            return cpi?.actual != null ? (
              <>
                {i18n.releaseValue(cpi.row)}
                <small>
                  {i18n.dateLabel(cpi.date)}
                  {Date.parse(cpi.date) > Date.parse(item.date) && i18n.t('macro.later')}
                </small>
              </>
            ) : (
              '—'
            )
          },
        ],
        [
          i18n.t('macro.cpiReaction', { horizonLabel: horizonLabel(end, i18n) }),
          item =>
            item.related ? (
              <Link className="series-related" to={'/macro/' + item.related.row.slug}>
                {price(item.related, end)} <span className="md-muted">↗</span>
              </Link>
            ) : (
              '—'
            ),
        ],
      )
      break
    case 'fomc':
      if (report)
        fields.push(
          [
            i18n.t('macro.targetRange'),
            item => {
              const r = asDecision(item.row.context?.report)
              return r ? (
                <>
                  {target(r, undefined, i18n)}
                  <small>{i18n.rateChange(r.headline - r.previousUpper)}</small>
                </>
              ) : (
                '—'
              )
            },
          ],
          [
            i18n.t('macro.voteForAgainst'),
            item => {
              const r = asDecision(item.row.context?.report)
              return r ? voteTally(r, i18n) : '—'
            },
          ],
          [
            i18n.t('macro.newProjections'),
            item => {
              const r = asDecision(item.row.context?.report)
              return r ? (r.projections ? i18n.t('macro.yes') : i18n.t('macro.no')) : '—'
            },
          ],
        )
      fields.push(...conferenceFields(i18n, end))
      break
    case 'ecb':
      fields.push([
        i18n.t('macro.refinancingRate'),
        item => {
          const r = ecbReport(item)
          return r ? i18n.policyRate(r.refinancing) : legacyDetail(i18n, item, 'MRO rate')
        },
      ])
      if (report)
        fields.push(
          [
            i18n.t('macro.marginalLending'),
            item => {
              const r = ecbReport(item)
              return r ? i18n.policyRate(r.lending) : '—'
            },
          ],
          [
            i18n.t('macro.depositChange'),
            item => {
              const r = ecbReport(item)
              return r ? i18n.rateChange(r.headline - r.previous.headline) : '—'
            },
          ],
          [
            i18n.t('macro.inEffectFrom'),
            item => {
              const r = ecbReport(item)
              return r ? i18n.dateLabel(r.effectiveOn, true) : '—'
            },
          ],
          [
            i18n.t('macro.newProjections'),
            item => {
              const r = ecbReport(item)
              return r ? (r.projections ? i18n.t('macro.yes') : i18n.t('macro.no')) : '—'
            },
          ],
        )
      fields.push(
        [
          i18n.t('macro.fedUpperBound'),
          item =>
            item.related?.actual != null ? (
              <Link className="series-related" to={'/macro/' + item.related.row.slug}>
                {i18n.releaseValue(item.related.row)} <span className="md-muted">↗</span>
              </Link>
            ) : (
              '—'
            ),
        ],
        [
          i18n.t('macro.fedMinusEcb'),
          ({ actual, related }) =>
            actual != null && related?.actual != null
              ? i18n.t('macro.actualBp', { actual: i18n.number(related.actual - actual).replace('-', '−') })
              : '—',
        ],
        [
          i18n.t('macro.eurContribution', { horizonLabel: horizonLabel(end, i18n) }),
          item => {
            const euro = breakdown(item, end)?.legs.find(leg => leg.code === 'EUR')
            return euro ? i18n.t('macro.basispointsBp', { basisPoints: i18n.basisPoints(euro.bp) }) : '—'
          },
        ],
        ...conferenceFields(i18n, end),
      )
      if (pair.some(item => ecbReport(item)?.nearby))
        fields.push([
          i18n.t('macro.nearbyUsData'),
          item => {
            const r = ecbReport(item)
            const other = r && nearbyRelease(r)
            return other ? (
              <>
                {i18n.t(other.kind === 'ppi' ? 'macro.usPpi' : 'macro.usGdpAndIncome')}
                <small>{i18n.minute(other.offset)}</small>
              </>
            ) : (
              '—'
            )
          },
        ])
      break
    case 'boj':
      if (report)
        fields.push(
          [i18n.t('macro.decisionUtc'), ({ row }) => (row.effectiveAt ? i18n.timeLabel(row.effectiveAt) : '—')],
          [
            i18n.t('macro.targetChange'),
            item => {
              const r = bojReport(item)
              return r ? i18n.rateChange(r.headline - r.previous.headline) : '—'
            },
          ],
          [
            i18n.t('macro.voteForAgainst'),
            item => {
              const r = bojReport(item)
              return r ? (
                <>
                  {bojVote(r)}
                  {r.vote.absent.length > 0 && <small>{i18n.t('macro.countAbsent', { count: r.vote.absent.length })}</small>}
                </>
              ) : (
                '—'
              )
            },
          ],
          [
            i18n.t('macro.dissentingRate'),
            item => {
              const r = bojReport(item)
              return r?.vote.against.length
                ? [...new Set(r.vote.against.map(d => i18n.policyRate(d.preferred)))].join(', ')
                : '—'
            },
          ],
          [
            i18n.t('macro.newOutlook'),
            item => {
              const r = bojReport(item)
              return r ? (r.projections ? i18n.t('macro.yes') : i18n.t('macro.no')) : '—'
            },
          ],
        )
      if (report && end !== 15) fields.push([i18n.t('macro.decision15m'), item => price(item, 15)])
      if (end !== 'Tokyo') fields.push([i18n.t('macro.tokyoSession'), item => price(item, 'Tokyo')])
      if (end !== 'Conference') fields.push([i18n.t('macro.presser60m2'), item => price(item, 'Conference')])
      fields.push([
        i18n.t('macro.tokyoRange'),
        ({ row }) => (row.context?.session ? i18n.percent(row.context.session.rangePct) : '—'),
      ])
      if (pair.some(item => breakdown(item, end)))
        fields.push([
          i18n.t('macro.jpyContribution', { horizonLabel: horizonLabel(end, i18n) }),
          item => {
            const yen = breakdown(item, end)?.legs.find(leg => leg.code === 'JPY')
            return yen ? i18n.t('macro.basispointsBp', { basisPoints: i18n.basisPoints(yen.bp) }) : '—'
          },
        ])
  }
  if (pair.some(item => overlaps(item.row).length))
    fields.push([i18n.t('macro.overlap2'), item => (overlaps(item.row).length ? i18n.t('macro.yes') : i18n.t('macro.none'))])
  return fields
}

function PairReaction({ pair, end, years }: { pair: readonly Observation[]; end: Horizon; years: boolean }) {
  const i18n = useMessages()
  if (typeof end !== 'number') return null
  const paths = pair.flatMap(item => item.path && reaction(item, end) != null ? [item.path] : [])
  const both = pair.every(item => item.row.companion)
  return (
    <section className="report-leaders" aria-label={i18n.t('macro.bea.plxyComparison')}>
      <h3>{both && i18n.t('macro.bea.pair') + ' · '}{i18n.t('macro.bea.plxyReaction')}</h3>
      <p className="md-label">{i18n.t('macro.bea.fromClose', { minute: i18n.minute(end) })}</p>
      {paths.length > 0 && <PathsChart paths={paths} start={0} end={end} rebase={false} presser={false} />}
      <dl>
        {pair.map((item, index) => (
          <div key={item.row.slug}>
            <dt>{paths.length === 2 && <i className="md-dot" style={{ backgroundColor: pathColor(index) }} />}
              {i18n.dateLabel(item.date, years)}</dt>
            <dd className="md-mono">{reaction(item, end) == null ? i18n.t('macro.unavailable') : price(item, end)}</dd>
          </div>
        ))}
      </dl>
      {both && <p className="md-note">{i18n.t('macro.bea.singleWindow')}</p>}
    </section>
  )
}

function PairBreadth({ pair, end, years }: { pair: readonly Observation[]; end: Horizon; years: boolean }) {
  const i18n = useMessages()
  const groups = pair.map(item => ({ date: item.date, data: breakdown(item, end) }))
  if (groups.some(group => !group.data)) return null
  return (
    <section className="series-breadth" aria-label={i18n.t('macro.dollarBreadth')}>
      <h3>{i18n.t('macro.dollarBreadth2')}<span className="md-label">· {horizonLabel(end, i18n)}</span></h3>
      {groups.map(({ date, data }) => data && (
        <div key={date}>
          <div className="md-between">
            <strong>{i18n.dateLabel(date, years)}</strong>
            <span>{i18n.rich('macro.usdUpVs', {
              value: <b>{i18n.t('macro.higherOfCount', { higher: data.higher, count: data.legs.length })}</b>,
            })}</span>
          </div>
          <ul>
            {indexCurrencies.map(code => {
              const bp = data.legs.find(leg => leg.code === code)?.bp ?? 0
              const direction = i18n.t(bp > 0 ? 'macro.up3' : bp < 0 ? 'macro.down4' : 'macro.unchanged')
              return <li key={code} className={tone(bp)} aria-label={i18n.t('macro.usdVs', { direction, code })}>
                <span>{code}</span>
                <b aria-hidden="true">{bp > 0 ? '↑' : bp < 0 ? '↓' : '–'}</b>
              </li>
            })}
          </ul>
        </div>
      ))}
      <p className="md-label">{i18n.t('macro.usdDirectionAgainstEachCurrencyFrom')}</p>
    </section>
  )
}

function comparisonLink(i18n: Messages, item: Observation) {
  return item.row.context?.report && !item.path ? i18n.t('macro.report') : i18n.t('macro.replay')
}

export function SeriesCompare({
  study,
  params,
  change,
  selected,
}: {
  study: Study
  params: URLSearchParams
  change: (params: ParamChanges) => void
  selected: Observation
}) {
  const i18n = useMessages()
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
  const brief = comparisonBrief(study, pair, i18n)
  const first = a.row.context?.report
  const second = b.row.context?.report
  const mix =
    isBlsReport(first) && isBlsReport(second) && first.kind === second.kind ? comparisonSummary(first, second, i18n) : null
  const fed = first?.kind === 'fomc' && second?.kind === 'fomc'
  const ecb = first?.kind === 'ecb' && second?.kind === 'ecb'
  const boj = first?.kind === 'boj' && second?.kind === 'boj'
  const policy = fed || ecb || boj
  const projections = items
    .filter(item => (bojReport(item) ?? ecbReport(item) ?? asDecision(item.row.context?.report))?.projections)
    .slice(-2)
  const latest = items[items.length - 1]
  const previous = items[items.length - 2]
  const match = a.actual != null && a.actual === b.actual && a.forecast != null && a.forecast === b.forecast
  const custom = params.has('a') || params.has('b')
  const sameAction = !!a.row.policyAction && a.row.policyAction === b.row.policyAction
  const similar =
    a.forecast != null &&
    b.forecast != null &&
    a.row.surprise.direction === b.row.surprise.direction &&
    a.row.policyAction === b.row.policyAction
  const earlierStage = b.row.gdpEstimate && items.find(item =>
    item.row.referencePeriod === previousQuarter(b.row.referencePeriod) && item.row.gdpEstimate === b.row.gdpEstimate)
  const sameQuarter = b.row.gdpEstimate && a.row.referencePeriod === b.row.referencePeriod
  const reason = sameQuarter ? i18n.t('macro.bea.sameQuarter')
    : b.row.gdpEstimate && a.row.gdpEstimate === b.row.gdpEstimate ? i18n.t('macro.bea.sameEstimate')
    : match
    ? i18n.t('macro.matchingPrintsAndForecasts')
    : custom
      ? null
      : sameAction
        ? i18n.t('macro.samePolicyAction')
        : similar
          ? i18n.t('macro.closestSurpriseInTheSameDirection')
          : i18n.t('macro.latestTwoReleases')
  const swap = () => {
    change({ a: b.row.slug, b: a.row.slug })
  }
  const years = items[0].date.slice(0, 4) !== items[items.length - 1].date.slice(0, 4)
  return (
    <section className="series-compare" aria-label={i18n.t('macro.compareReleases')} id="compare" ref={container}>
      <div className="series-pair">
        <div className="md-between series-compare-heading">
          <h2>
            {i18n.rich('macro.compareReleasesReason', {
              reason: reason && <span className="md-label">{reason}</span>,
            })}
          </h2>
          <div className="series-compare-actions">
            {earlierStage && earlierStage !== a && (
              <button className="md-link" type="button" onClick={() => {
                change({ a: earlierStage.row.slug, b: b.row.slug, history: null })
              }}>{i18n.t('macro.bea.lastQuarter')}</button>
            )}
            {projections.length === 2 && (
              <button
                className="md-link"
                type="button"
                onClick={() => {
                  change({
                    a: projections[0].row.slug,
                    b: projections[1].row.slug,
                    breakdown: catalyst.key === 'fomc' ? 'dots' : 'projections',
                    history: null,
                  })
                }}
              >
                {catalyst.key === 'fomc' ? i18n.t('macro.latestTwoSeps') : i18n.t('macro.latestTwoProjections')}
              </button>
            )}
            {(a !== previous || b !== latest) && (
              <button
                className="md-link"
                type="button"
                onClick={() => {
                  change({ a: previous.row.slug, b: latest.row.slug })
                }}
              >
                {catalyst.category === 'central_bank' ? i18n.t('macro.latestDecisions') : i18n.t('macro.latestTwo')}
              </button>
            )}
            <button className="md-link" type="button" onClick={swap}>
              {i18n.t('macro.swapDates')}
            </button>
            {custom && (
              <button
                className="md-link"
                type="button"
                onClick={() => {
                  change({ a: null, b: null })
                }}
              >
                {i18n.t('macro.reset')}
              </button>
            )}
          </div>
        </div>
        {brief && <ReportSummary {...brief} />}
        <table>
          <caption className="sr-only">{i18n.t('macro.comparisonByReleaseDate', { symbol: symbol(catalyst.key) })}</caption>
          <colgroup>
            <col />
            <col />
            <col />
          </colgroup>
          <thead>
            <tr>
              <th scope="col">{i18n.t('macro.comparisonHeader', { year: !years && ' · ' + a.date.slice(0, 4) })}</th>
              {pair.map((item, i) => (
                <th key={i} scope="col">
                  <Choice
                    label={i ? i18n.t('macro.secondRelease') : i18n.t('macro.firstRelease')}
                    value={item.row.slug}
                    onChange={value => {
                      if (value === pair[1 - i].row.slug) swap()
                      else change({ a: i ? a.row.slug : value, b: i ? value : b.row.slug })
                    }}
                  >
                    {items
                      .slice()
                      .reverse()
                      .map(option => (
                        <option key={option.row.slug} value={option.row.slug}>
                          {i18n.dateLabel(option.date, years)}
                        </option>
                      ))}
                  </Choice>
                </th>
              ))}
            </tr>
          </thead>
          <tbody>
            {comparisonFields(i18n, study, pair).map(([label, render]) => (
              <tr key={label}>
                <th scope="row">{label}</th>
                {pair.map(item => (
                  <td key={item.row.slug} className="md-mono">
                    {render(item)}
                  </td>
                ))}
              </tr>
            ))}
          </tbody>
          <tfoot>
            <tr>
              <th scope="row">
                {!pair.includes(selected) && (
                  <button
                    type="button"
                    className="md-link"
                    aria-label={i18n.t('macro.useForTheSecondRelease', { dateLabel: i18n.dateLabel(selected.date, true) })}
                    onClick={() => {
                      change({ a: a.row.slug, b: selected.row.slug })
                    }}
                  >
                    {i18n.t('macro.useDatelabel', { dateLabel: i18n.dateLabel(selected.date) })}
                  </button>
                )}
              </th>
              {pair.map(item => (
                <td key={item.row.slug}>
                  <Link
                    to={releaseLink(item, study.end)}
                    className="md-link"
                    aria-label={i18n.t('macro.open', {
                      dateLabel: i18n.dateLabel(item.date, true),
                      comparisonLink: comparisonLink(i18n, item).toLowerCase(),
                    })}
                  >
                    {comparisonLink(i18n, item)} →
                  </Link>
                </td>
              ))}
            </tr>
          </tfoot>
        </table>
        {pair.some(item => item.row.companion) && <p className="md-note">{i18n.t('macro.bea.pairUnits')}</p>}
        {catalyst.key === 'boj' && <p className="md-note">{i18n.t('macro.actualAndForecastUseTheOvernight')}</p>}
        {catalyst.key === 'ecb' && <p className="md-note">{i18n.t('macro.actualAndForecastUseTheDeposit')}</p>}
        {catalyst.key === 'fomc' && <p className="md-note">{i18n.t('macro.actualAndForecastUseTheUpper')}</p>}
        {catalyst.key === 'ppi' && <p className="md-note">{i18n.t('macro.theSameMonthCpiAndIts')}</p>}
        {catalyst.key === 'cpi' &&
          pair.map(item => {
            const r = item.row.context?.report
            if (r?.kind === 'cpi')
              return (
                (r.annual === 'missing_base' || r.coreAnnual === 'missing_base') && (
                  <p key={item.row.slug} className="md-note">
                    {i18n.t('macro.datelabelBlsLacksThePeriodBaseForAnnual', {
                      dateLabel: i18n.dateLabel(item.date, years),
                      period: i18n.period(priorMonth(r.referencePeriod, 12), 'short'),
                    })}
                  </p>
                )
              )
            const omitted = item.row.context?.details.find(field => field.value.startsWith('Omitted ('))
            return (
              omitted && (
                <p key={item.row.slug} className="md-note">
                  * {i18n.dateLabel(item.date, years)} ·{' '}
                  <span lang="en" dir="ltr">
                    {omitted.label} · {omitted.value}
                  </span>
                </p>
              )
            )
          })}
      </div>
      {policy ? (
        <aside className="series-companion">
          <section className="report-leaders fed-leaders" aria-live="polite">
            <h3>{brief ? i18n.t('macro.risksInTheStatements') : i18n.t('macro.whatChanged')}</h3>
            <SourceLanguage />
            {brief && first.topics.risks === second.topics.risks ? (
              <p>
                <b>{i18n.t('macro.bothDates')}</b> ·{' '}
                <span lang="en" dir="ltr">
                  {first.topics.risks}
                </span>
              </p>
            ) : (
              [first, second].map(r => (
                <p key={r.publishedAt}>
                  <b>{i18n.dateLabel(r.publishedAt, years)}</b> ·{' '}
                  <span lang="en" dir="ltr">
                    {brief ? r.topics.risks : r.takeaway}
                  </span>
                </p>
              ))
            )}
          </section>
          <PairBreadth pair={pair} end={study.end} years={years} />
        </aside>
      ) : isBeaReport(first) && isBeaReport(second) ? (
        <aside className="series-companion">
          <PairReaction pair={pair} end={study.end} years={years} />
          <PairBreadth pair={pair} end={study.end} years={years} />
        </aside>
      ) : mix ? (
        <aside className="series-companion">
          <section className="report-leaders" aria-live="polite">
            <h3>{mix.title}</h3>
            <dl>
              {mix.rows.map(({ period, label, value }) => (
                <div key={period}>
                  <dt>
                    <span className="md-label">{period}</span>
                    {label}
                  </dt>
                  <dd className="md-mono">{value}</dd>
                </div>
              ))}
            </dl>
          </section>
          <PairBreadth pair={pair} end={study.end} years={years} />
        </aside>
      ) : (
        <PairBreadth pair={pair} end={study.end} years={years} />
      )}
      <SeriesReports study={study} pair={pair} history={params.has('history')} change={change} anchor={decision} />
    </section>
  )
}
