import { useMessages } from '../i18n/sandbox'
import { AmountField } from './Fields'
import { SlidingGroup } from '../components/SlidingGroup'
import { AnalysisDetails } from './LabShell'
import { shockedMarket, type Market } from './basket'
import { color } from './format'
import { basketAlternatives, fxPresets, fxText, otherComponents, quote, revenuePreset, type RevenueStress } from './revenueForm'
import type { RenewalHistory, RevenueResult } from './revenue'
import { ShockControls } from './StressPanel'

interface Props {
  latest: Market
  stress: RevenueStress
  valid: boolean
  change: (patch: Partial<RevenueStress>) => void
}

export function RevenueStressTest({ latest, stress, valid, change }: Props) {
  const i18n = useMessages()
  const { others, frozen } = stress
  const uniform = otherComponents.every(code => (others[code] ?? 0) === (others.JPY ?? 0))
  const summary = uniform
    ? others.JPY
      ? i18n.t('sandbox.signedEach', { signed: i18n.percent(others.JPY / 100, 2, true) })
      : i18n.t('sandbox.basket.flat')
    : i18n.t('sandbox.custom')
  function field(key: 'start' | 'end', label: string) {
    return (
      <label className="min-w-0">
        <span className="lab-label block">{label}</span>
        <span className="lab-field">
          <AmountField
            quote
            label={label}
            value={stress[key]}
            invalid={!quote(stress[key])}
            update={value => {
              change({ [key]: value })
            }}
          />
        </span>
      </label>
    )
  }
  return (
    <div className="lab-inset revenue-stress">
      <SlidingGroup
        indicatorClassName="lab-chip-indicator"
        className="lab-presets"
        role="group"
        aria-label={i18n.t('sandbox.fxPresets')}
      >
        {fxPresets.map(id => {
          const preset = revenuePreset(id, latest)
          const active =
            quote(preset.start) === quote(stress.start) &&
            quote(preset.end) === quote(stress.end) &&
            otherComponents.every(code => (others[code] ?? 0) === (preset.others[code] ?? 0))
          return (
            <button
              type="button"
              className="lab-chip"
              key={id}
              aria-pressed={active}
              onClick={() => {
                change(preset)
              }}
            >
              {i18n.t(`sandbox.preset.${id}`)}
            </button>
          )
        })}
      </SlidingGroup>
      <div className="revenue-quotes">
        {field('start', i18n.t('sandbox.eurUsdAtEntry'))}
        <span aria-hidden="true" className="text-brand-peach">
          →
        </span>
        {field('end', i18n.t('sandbox.eurUsdAtRenewal'))}
      </div>
      {!valid && (
        <p role="alert" className="mt-2 text-sm text-brand-yellow">
          {quote(stress.start) && quote(stress.end)
            ? i18n.t('sandbox.thisCombinationIsOutsideThePlxy')
            : i18n.t('sandbox.enterAUsdPriceOfAt')}
        </p>
      )}
      <details className="lab-adjust">
        <summary className="lab-summary">
          {i18n.rich('sandbox.otherPlxyCurrencies', {
            value: (
              <span>
                {summary}
                {frozen ? i18n.t('sandbox.frozenExit') : ''}
              </span>
            ),
          })}
        </summary>
        <div className="pb-4">
          <p className="lab-note mb-1">
            {i18n.t('sandbox.changeInUsdPerUnitFrom', { prettyDate: i18n.prettyDate(latest.date) })}
          </p>
          <ShockControls
            codes={otherComponents}
            start={latest}
            end={shockedMarket(latest, others)}
            shocks={others}
            move={next => {
              change({ others: next })
            }}
          />
          <label className="mt-2 flex items-center justify-between gap-2 text-sm text-content-secondary">
            {i18n.t('sandbox.exit')}
            <select
              className="lab-select"
              value={frozen ? 'frozen' : 'live'}
              onChange={e => {
                change({ frozen: e.target.value === 'frozen' })
              }}
            >
              <option value="live">{i18n.t('sandbox.normalMarket')}</option>
              <option value="frozen">{i18n.t('sandbox.frozenMarket')}</option>
            </select>
          </label>
          {frozen && <p className="lab-note mt-2">{i18n.t('sandbox.frozenExitAssumes2MaintenanceAnd')}</p>}
        </div>
      </details>
    </div>
  )
}

export function BasketComparison({ result, latest, stress, change }: Omit<Props, 'valid'> & { result: RevenueResult }) {
  const i18n = useMessages()
  if (!result.discount || !result.hedge.lots) return null
  const rows = basketAlternatives(latest, stress, result)
  return (
    <AnalysisDetails
      className="revenue-basket"
      title={i18n.t('sandbox.sameEuroDifferentOutcomes')}
      hint={i18n.t('sandbox.seeHowTheOtherFiveCurrencies')}
    >
      <p className="lab-note mt-1">
        {i18n.t('sandbox.eurUsdFallsFromToIn', {
          start: i18n.formatInput(stress.start),
          end: i18n.formatInput(stress.end),
          usd: i18n.usd(result.discount),
        })}
      </p>
      <div className="overflow-x-auto">
        <table className="revenue-table" aria-label={i18n.t('sandbox.sameEuroDifferentOutcomes')}>
          <thead>
            <tr>
              <th>{i18n.t('sandbox.otherFive')}</th>
              <th>{i18n.t('sandbox.each2')}</th>
              <th>{i18n.t('sandbox.netPL')}</th>
              <th>{i18n.t('sandbox.funded2')}</th>
            </tr>
          </thead>
          <tbody>
            {rows.map(({ id, move, others, selected, outcome }) => (
              <tr key={id}>
                <th scope="row">
                  <button
                    type="button"
                    className="lab-chip"
                    disabled={!outcome}
                    aria-pressed={selected}
                    onClick={() => {
                      change({ others })
                    }}
                  >
                    {i18n.t(`sandbox.basket.${id}`)}
                  </button>
                </th>
                <td>{i18n.percent(move / 100, 2, true)}</td>
                <td className={outcome?.close === null ? 'font-medium text-brand-yellow' : color(outcome?.close?.net ?? 0n)}>
                  {!outcome
                    ? i18n.t('sandbox.outOfRange')
                    : outcome.close
                      ? i18n.usd(outcome.close.net, true)
                      : i18n.t('sandbox.marginRisk')}
                </td>
                <td>{outcome?.funding?.fraction == null ? '—' : i18n.fundedPercent(outcome.funding.fraction)}</td>
              </tr>
            ))}
          </tbody>
        </table>
      </div>
      <p className="lab-note mt-3">{i18n.t('sandbox.offsetEurMovesTheOtherCurrencies')}</p>
    </AnalysisDetails>
  )
}

interface HistoryProps {
  result: RevenueResult
  report: RenewalHistory
  select: (date: string) => void
}

export function RevenueHistory({ result, report, select }: HistoryProps) {
  const i18n = useMessages()
  const { weaker, helped, complete, results, largest, worstGap, full, failed, other } = report
  const { worstLoss, firstStop } = other
  const { start, end, days } = result.renewal
  const skipped = weaker - complete - failed
  const outcomes = [
    { label: i18n.t('sandbox.fullyFunded'), count: full, tone: 'full' },
    { label: i18n.t('sandbox.partlyFunded'), count: helped - full, tone: 'partial' },
    { label: i18n.t('sandbox.noGain'), count: complete - helped, tone: 'loss' },
    { label: i18n.t('sandbox.marginBreach'), count: failed, tone: 'failed' },
    { label: i18n.t('sandbox.noPosition'), count: skipped, tone: 'empty' },
  ].filter(item => item.count > 0)
  const shortcuts = [
    ['sandbox.largestRise', largest],
    ['sandbox.largestGap', worstGap],
    ['sandbox.latest', results.at(-1)],
  ] as const
  return (
    <div className="lab-pad revenue-history">
      <h2 className="lab-heading">{i18n.t('sandbox.whenTheEuroWeakened')}</h2>
      <p className="lab-note mt-1">{i18n.t('sandbox.usdInvoicesCostMoreInEuros', { weaker, count: results.length })}</p>
      {weaker > 0 && (
        <div className="revenue-frequency">
          <p>
            {i18n.rich('sandbox.sawANetGainOnThe', {
              strong: (
                <strong className={helped > 0 ? 'text-positive' : ''}>
                  {i18n.t('sandbox.helpedOfWeaker', { helped: i18n.number(helped), weaker: i18n.number(weaker) })}
                </strong>
              ),
            })}
          </p>
          <div className="revenue-track" aria-hidden="true">
            {outcomes.map(item => (
              <span className={'revenue-' + item.tone} key={item.tone} style={{ flex: item.count }} />
            ))}
          </div>
          <ul className="lab-note flex flex-wrap gap-x-4 gap-y-1">
            {outcomes.map(item => (
              <li key={item.tone} className="flex items-center gap-1.5">
                <span className={'revenue-key revenue-' + item.tone} />
                {item.label} {i18n.number(item.count)}
              </li>
            ))}
          </ul>
        </div>
      )}
      {(other.complete > 0 || firstStop) && (
        <div className="lab-note mb-4">
          {other.complete > 0 ? (
            <>{i18n.t('sandbox.whenTheEuroHeldOrRose', { losses: other.losses, complete: other.complete })}</>
          ) : (
            i18n.t('sandbox.whenTheEuroHeldOrRoseNoPosition')
          )}
          {worstLoss?.close && (
            <button
              type="button"
              className="revenue-link"
              aria-pressed={worstLoss === result}
              onClick={() => {
                select(worstLoss.renewal.start.date)
              }}
            >
              {i18n.t('sandbox.largestLoss', { usd: i18n.usd(worstLoss.close.net) })}
            </button>
          )}
          {firstStop && (
            <button
              type="button"
              className="revenue-link"
              aria-pressed={firstStop === result}
              onClick={() => {
                select(firstStop.renewal.start.date)
              }}
            >
              {i18n.t('sandbox.hitTheMarginLimit', { stopped: other.stopped })}
            </button>
          )}
        </div>
      )}
      <SlidingGroup
        indicatorClassName="lab-chip-indicator"
        className="flex flex-wrap gap-1.5"
        role="group"
        aria-label={i18n.t('sandbox.chooseARenewalWindow')}
      >
        {shortcuts.map(
          ([key, row]) =>
            row && (
              <button
                type="button"
                key={key}
                className="lab-chip"
                aria-pressed={row === result}
                onClick={() => {
                  select(row.renewal.start.date)
                }}
              >
                {i18n.t(key)}
              </button>
            ),
        )}
      </SlidingGroup>
      <select
        className="lab-select mt-3 max-w-full"
        value={start.date}
        aria-label={i18n.t('sandbox.renewalWindow')}
        onChange={e => {
          select(e.target.value)
        }}
      >
        {results.map(r => (
          <option value={r.renewal.start.date} key={r.renewal.start.date}>
            {i18n.windowDate(r.renewal.start.date)} → {i18n.windowDate(r.renewal.end.date)}
          </option>
        ))}
      </select>
      <p className="lab-note mt-2">
        {i18n.t('sandbox.eurUsdDays', {
          fxText: i18n.formatInput(fxText(start.rates.EUR)),
          fxText2: i18n.formatInput(fxText(end.rates.EUR)),
          days,
        })}
      </p>
    </div>
  )
}
