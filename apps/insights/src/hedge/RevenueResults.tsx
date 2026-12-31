import { useMessages } from '../i18n/sandbox'
import { Panel } from '../components/ui'
import { CostLines } from './Breakdown'
import { PercentField } from './Fields'
import { AnalysisDetails } from './LabShell'
import { cap, inUnits, priceScale } from './basket'
import { color } from './format'
import { compareRevenue, type RevenueResult } from './revenue'

export function CustomerPrices({ result }: { result: RevenueResult }) {
  const i18n = useMessages()
  const { entryEUR, listEUR, input, cappedPrice, discount, change, funding, close } = result
  const long = i18n.euro(listEUR).length > 8 || i18n.euro(entryEUR).length > 8
  const needsCut = discount > 0n
  const loss = close && close.net < 0n
  const excess = funding && funding.remaining < 0n
  return (
    <div aria-live="polite">
      <div className="lab-pad revenue-prices">
        <h2 className="lab-heading">{i18n.t('sandbox.whatCustomersPay')}</h2>
        <dl className={'lab-comparison' + (long ? ' lab-long' : '')}>
          <div>
            <dt>{i18n.t('sandbox.atEntry')}</dt>
            <dd>{i18n.euro(entryEUR)}</dd>
            <dd className="lab-caption">{i18n.t('sandbox.bill', { usd: i18n.usd(input.price) })}</dd>
          </div>
          <div>
            <dt>{i18n.t('sandbox.keepUsdPrice')}</dt>
            <dd className={needsCut ? 'lab-needed' : ''}>{i18n.euro(listEUR)}</dd>
            <dd className="lab-caption">{i18n.t('sandbox.inEur', { signed: i18n.percent(change * 100, 1, true) })}</dd>
          </div>
          <div>
            <dt>{i18n.t('sandbox.useHedgeGains')}</dt>
            <dd className={funding?.funded ? 'text-positive' : ''}>{funding ? i18n.euro(funding.fundedEUR) : '—'}</dd>
            <dd className="lab-caption">
              {funding ? i18n.t('sandbox.bill', { usd: i18n.usd(funding.fundedPrice) }) : i18n.t('sandbox.unknown')}
            </dd>
          </div>
        </dl>
      </div>
      <div className="lab-pad revenue-funding">
        <div className="lab-pair">
          <h2 className="lab-heading">
            {needsCut ? i18n.t('sandbox.holdThePriceAt', { euro: i18n.euro(entryEUR) }) : i18n.t('sandbox.noDiscountNeeded')}
          </h2>
          {funding?.fraction != null && (
            <span className={'revenue-share ' + (funding.funded ? 'text-positive' : 'lab-needed')}>
              {i18n.t('sandbox.funded', { fundedPercent: i18n.fundedPercent(funding.fraction) })}
            </span>
          )}
        </div>
        <p className="lab-note mt-1">
          {needsCut ? (
            <>
              {i18n.rich('sandbox.chargePerRenewalThatCostsAcross', {
                strong: <strong>{i18n.usd(cappedPrice)}</strong>,
                strong2: <strong>{i18n.usd(discount)}</strong>,
                customers: i18n.number(input.customers),
              })}
            </>
          ) : (
            i18n.t('sandbox.theUsdListPriceAlreadyKeeps')
          )}
        </p>
        {funding?.fraction != null && (
          <div className="revenue-track" aria-hidden="true">
            <span className="revenue-full" style={{ width: String(100 * funding.fraction) + '%' }} />
            <span className="revenue-gap grow" />
          </div>
        )}
        <dl className="revenue-payout">
          <div>
            <dt>{loss ? i18n.t('sandbox.netHedgeLoss') : i18n.t('sandbox.netHedgePL')}</dt>
            <dd className={color(close?.net ?? 0n)}>{close ? i18n.usd(close.net, true) : i18n.t('sandbox.unknown')}</dd>
          </div>
          <div>
            <dt>
              {excess
                ? i18n.t('sandbox.excessGain')
                : needsCut && !loss
                  ? i18n.t('sandbox.youCover')
                  : i18n.t('sandbox.totalCostToYou')}
            </dt>
            <dd>{funding ? i18n.usd(excess ? -funding.remaining : funding.remaining) : i18n.t('sandbox.unknown')}</dd>
          </div>
        </dl>
        {needsCut && loss && <p className="lab-note mt-2">{i18n.t('sandbox.theHedgeLossAddsToThe')}</p>}
        {excess && needsCut && <p className="lab-note mt-2">{i18n.t('sandbox.onceTheDiscountIsCoveredThe')}</p>}
      </div>
    </div>
  )
}

interface DecisionProps {
  result: RevenueResult
  setLoss: (percent: number) => void
}

export function PricingDecision({ result, setLoss }: DecisionProps) {
  const i18n = useMessages()
  const {
    input,
    discount,
    list,
    listHedged,
    capped,
    hedged,
    lost,
    funding,
    withoutHedge,
    lostSales,
    lostContribution,
    capImpact,
  } = result
  const { customers, unitCost, lostPercent } = input
  const scenarios = [
    [i18n.t('sandbox.keepUsdPrice'), list],
    [i18n.t('sandbox.keepHedge'), listHedged],
    [i18n.t('sandbox.capEurPrice'), capped],
    [i18n.t('sandbox.capHedge'), hedged],
  ] as const
  const gap = result.close ? lostContribution - result.close.net : null
  const threshold = (value: bigint | null) =>
    value === null || value > customers
      ? i18n.t('sandbox.outOfReach')
      : i18n.t('sandbox.numberOfCustomers2', {
          number: i18n.number(value),
          customers: i18n.number(customers),
        })

  return (
    <Panel className="lab-pad revenue-decision">
      <h2 className="lab-heading">{i18n.t('sandbox.whatIfCustomersLeave')}</h2>
      {discount > 0n ? (
        <>
          <div className="revenue-loss-field mt-4">
            <label htmlFor="renewals-lost" className="text-sm">
              {i18n.t('sandbox.lostRenewalsAtTheUsdList')}
            </label>
            <PercentField
              id="lost-percent"
              label={i18n.t('sandbox.lostRenewalRateInPercent')}
              value={lostPercent}
              min={0}
              max={100}
              change={setLoss}
            />
          </div>
          <input
            id="renewals-lost"
            className="lab-slider"
            type="range"
            min="0"
            max="100"
            step="0.01"
            value={lostPercent}
            aria-valuetext={i18n.percentInput(lostPercent)}
            onChange={e => {
              setLoss(e.target.valueAsNumber)
            }}
          />
          <p className="lab-note">
            {i18n.t('sandbox.assumeOfCustomersLeaveIfThe', { lost: i18n.number(lost), customers: i18n.number(customers) })}
          </p>
          {lost > 0n && (
            <div className="revenue-demand">
              <dl className="space-y-2 text-sm">
                <div className="lab-pair">
                  <dt>{i18n.t('sandbox.lostSalesAtListPrice')}</dt>
                  <dd>{i18n.usd(lostSales)}</dd>
                </div>
                <div className="lab-pair">
                  <dt>{i18n.t('sandbox.lostContribution')}</dt>
                  <dd>{i18n.usd(lostContribution)}</dd>
                </div>
                <div className="lab-pair font-semibold">
                  <dt>{gap !== null && gap < 0n ? i18n.t('sandbox.surplusAfterHedge') : i18n.t('sandbox.gapAfterHedge')}</dt>
                  <dd>{gap === null ? i18n.t('sandbox.unknown') : i18n.usd(gap < 0n ? -gap : gap)}</dd>
                </div>
              </dl>
            </div>
          )}
        </>
      ) : (
        <p className="lab-note mt-2">{i18n.t('sandbox.withNoIncreaseInTheEuro')}</p>
      )}
      <div className="overflow-x-auto">
        <table className="revenue-table" aria-label={i18n.t('sandbox.pricingStrategies')}>
          <thead>
            <tr>
              <th>{i18n.t('sandbox.strategy')}</th>
              <th>{i18n.t('sandbox.sales')}</th>
              <th>{i18n.t('sandbox.contribution')}</th>
              <th>{i18n.t('sandbox.margin')}</th>
            </tr>
          </thead>
          <tbody>
            {scenarios.map(([label, row]) => (
              <tr key={label}>
                <th scope="row">{label}</th>
                <td>{row ? i18n.usd(row.sales, false, 0) : '—'}</td>
                <td>{row ? i18n.usd(row.contribution, false, 0) : '—'}</td>
                <td>{row?.margin != null ? i18n.percent(row.margin * 100) : '—'}</td>
              </tr>
            ))}
          </tbody>
        </table>
      </div>
      <p className="lab-note mt-3">{i18n.t('sandbox.contributionIsSalesLessPerRenewal', { usd: i18n.usd(unitCost) })}</p>
      {discount > 0n && (
        <div className="revenue-threshold">
          <h3 className="font-semibold">{i18n.t('sandbox.doesTheDiscountPayForItself')}</h3>
          <div className="revenue-impact" aria-live="polite">
            <strong className={color(capImpact)}>{i18n.usd(capImpact, true)}</strong>
            <p>
              {i18n.t('sandbox.savingRenewalsRecoversInContributionAgainst', {
                lost: i18n.number(lost),
                usd: i18n.usd(lostContribution),
                usd2: i18n.usd(discount),
              })}
            </p>
          </div>
          <h4 className="mt-4 text-sm font-semibold">{i18n.t('sandbox.renewalsNeededToBreakEven')}</h4>
          <dl className="mt-3 space-y-2 text-sm">
            <div className="lab-pair">
              <dt>{i18n.t('sandbox.capVsListSameHedge')}</dt>
              <dd>{threshold(withoutHedge)}</dd>
            </div>
            <div className="lab-pair">
              <dt>{i18n.t('sandbox.capHedgeVsUnhedgedList')}</dt>
              <dd>{funding ? threshold(funding.breakEven) : i18n.t('sandbox.unknown')}</dd>
            </div>
          </dl>
        </div>
      )}
    </Panel>
  )
}

interface SizeProps {
  result: RevenueResult
  select: (sizePercent: number) => void
}

export function SizeComparison({ result, select }: SizeProps) {
  const i18n = useMessages()
  const rows = compareRevenue(result)
  return (
    <AnalysisDetails
      className="revenue-sizes"
      title={i18n.t('sandbox.compareLongUsdSizes')}
      hint={i18n.t('sandbox.currentSizeOfPlannedBillings', { sizePercent: i18n.percent(result.input.sizePercent, 0) })}
    >
      <p className="lab-note mt-1">{i18n.t('sandbox.selectASizeAsAShare')}</p>
      <div className="overflow-x-auto">
        <table className="revenue-table" aria-label={i18n.t('sandbox.longUsdSizes')}>
          <thead>
            <tr>
              <th>{i18n.t('sandbox.size')}</th>
              <th>{i18n.t('sandbox.cashToOpen')}</th>
              <th>{i18n.t('sandbox.netPL')}</th>
              <th>{result.discount ? i18n.t('sandbox.funded2') : i18n.t('sandbox.costs')}</th>
            </tr>
          </thead>
          <tbody>
            {rows.map(row => {
              const { input, hedge, close, funding } = row
              return (
                <tr key={input.sizePercent}>
                  <th scope="row">
                    <button
                      type="button"
                      className="lab-chip"
                      aria-pressed={row === result}
                      onClick={() => {
                        select(input.sizePercent)
                      }}
                    >
                      {i18n.percent(input.sizePercent, 0)}
                    </button>
                  </th>
                  <td>{i18n.usd(hedge.deposit + hedge.reward, false, 0)}</td>
                  <td className={close ? color(close.net) : 'font-medium text-brand-yellow'}>
                    {!close
                      ? row.renewal.path
                        ? i18n.t('sandbox.marginBreach')
                        : i18n.t('sandbox.marginRisk')
                      : hedge.belowMinimum
                        ? i18n.t('sandbox.tooSmall')
                        : i18n.usd(close.net, true, 0)}
                  </td>
                  <td>
                    {funding?.fraction != null
                      ? i18n.fundedPercent(funding.fraction)
                      : close
                        ? i18n.usd(close.cost, false, 0)
                        : '—'}
                  </td>
                </tr>
              )
            })}
          </tbody>
        </table>
      </div>
    </AnalysisDetails>
  )
}

export function RevenueCosts({ result }: { result: RevenueResult }) {
  const i18n = useMessages()
  const { hedge, close, renewal, risk } = result
  const { start, end, days, path } = renewal
  const display = (market: typeof start) => i18n.number(inUnits(cap - market.raw, priceScale), 5)
  const eur = (start.contributions.EUR - end.contributions.EUR) * hedge.lots
  return (
    <AnalysisDetails
      className="revenue-costs"
      title={i18n.t('sandbox.insideTheLongUsdHedge')}
      hint={close ? i18n.t('sandbox.inTotalCosts', { usd: i18n.usd(close.cost) }) : i18n.t('sandbox.finalCostsUnknown')}
    >
      <p className="lab-note mt-1">{i18n.t('sandbox.plxyTracksSixCurrenciesTheOther')}</p>
      <dl className="mt-4 space-y-2.5 text-sm">
        <div className="lab-pair">
          <dt>PLXY</dt>
          <dd>
            {display(start)} → {display(end)}
          </dd>
        </div>
        <div className="lab-pair">
          <dt>{i18n.t('sandbox.positionSize')}</dt>
          <dd>{i18n.usd(hedge.notional)}</dd>
        </div>
        <div className="lab-pair">
          <dt>{i18n.t('sandbox.marginDeposit')}</dt>
          <dd>{i18n.usd(hedge.deposit)}</dd>
        </div>
        <div className="lab-pair">
          <dt>{i18n.t('sandbox.cashToOpen')}</dt>
          <dd>{i18n.usd(hedge.deposit + hedge.reward)}</dd>
        </div>
        <div className="lab-pair">
          <dt>{path ? i18n.t('sandbox.lowestMarginBuffer') : i18n.t('sandbox.marginBufferAtExit')}</dt>
          <dd className={risk?.reason ? 'text-brand-yellow' : ''}>
            {risk ? i18n.usd(risk.buffer) : i18n.t('sandbox.noPosition')}
          </dd>
        </div>
      </dl>
      <p className="lab-note mt-3">
        {i18n.t('sandbox.cashToOpenIncludesTheDeposit', {
          state: path
            ? i18n.t('sandbox.dailyMarginChecks', {
                state: risk ? i18n.t('sandbox.tightestOn', { prettyDate: i18n.prettyDate(risk.date) }) : '',
              })
            : i18n.t('sandbox.onlyTheFinalPriceIsChecked'),
        })}
      </p>
      {close && hedge.lots > 0n && (
        <dl className="revenue-attribution space-y-2.5 text-sm">
          <div className="lab-pair">
            <dt>{i18n.t('sandbox.euroEffect')}</dt>
            <dd className={color(eur)}>{i18n.usd(eur, true)}</dd>
          </div>
          <div className="lab-pair">
            <dt>{i18n.t('sandbox.otherFiveCurrencies')}</dt>
            <dd className={color(close.gross - eur)}>{i18n.usd(close.gross - eur, true)}</dd>
          </div>
        </dl>
      )}
      <dl className="mt-4 space-y-2.5 text-sm">
        <CostLines hedge={hedge} close={close} days={days} />
      </dl>
    </AnalysisDetails>
  )
}
