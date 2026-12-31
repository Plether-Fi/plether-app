import { type Messages, useMessages } from '../i18n/position'
import { useMemo, useState } from 'react'
import type { PositionDetailResponse } from '../api/positions'
import { currencies, positionAttribution } from '../utils/positionAttribution'
import { OraclePriceLink } from './OraclePriceLink'
import { VpiImpact } from './VpiImpact'
import { Panel } from './ui'

const stepStyle =
  'action-target shrink-0 border border-brand-border/35 px-2 text-sm text-interactive enabled:hover:bg-interactive/10 disabled:opacity-40'
function getNames(i18n: Messages) {
  return {
    EUR: i18n.t('position.euro'),
    JPY: i18n.t('position.japaneseYen'),
    GBP: i18n.t('position.britishPound'),
    CAD: i18n.t('position.canadianDollar'),
    SEK: i18n.t('position.swedishKrona'),
    CHF: i18n.t('position.swissFranc'),
  }
}

function Amount({ value }: { value: bigint }) {
  const i18n = useMessages()
  const tone = value > 0n ? 'text-positive' : value < 0n ? 'text-negative' : 'text-content-primary'
  return (
    <span className={`break-all font-mono tabular-nums ${tone}`}>{i18n.fmt.formatTradeAssets(value, true)}</span>
  )
}

export function PositionAttributionSection({ data }: { data: PositionDetailResponse }) {
  const i18n = useMessages()
  const { frames, warning: reason } = useMemo(() => positionAttribution(data), [data])
  const warning = reason && i18n.t(`position.warning.${reason}`)
  const [selected, setSelected] = useState<number | null>(null)
  const last = frames.length - 1
  const index = Math.min(selected ?? last, last)
  const frame = frames.at(index)
  const { position } = data
  if (!frame) {
    return (
      <Panel className="p-4 sm:p-6">
        <h2 id="currency-pnl" className="scroll-mt-24 font-semibold">
          {i18n.t('position.pLByCurrency')}
        </h2>
        <p className="mt-1 text-sm text-content-secondary">
          {i18n.t('position.breakdownUnavailable', { warning })}
        </p>
      </Panel>
    )
  }
  const time = i18n.fmt.formatUtcWithSeconds(new Date(frame.timestamp * 1000).toISOString())
  const peak = frame.amounts.reduce((max, v) => (v > max ? v : -v > max ? -v : max), 0n)
  const lines = [
    { label: i18n.t('position.currencyMovement'), value: frame.fx },
    { label: i18n.t('position.fillVsOraclePrice'), value: frame.fillImpact },
    ...(frame.costs ?? []).map((line) => ({
      ...line,
      label: i18n.t(`position.cost.${line.kind}`),
    })),
  ]
  function select(step: number) {
    setSelected(step === last ? null : step)
  }

  return (
    <Panel>
      <div className="border-b border-brand-border/20 p-4 sm:px-6">
        <h2 id="currency-pnl" className="scroll-mt-24 text-xl font-semibold">
          {i18n.t('position.pLByCurrency')}
        </h2>
        <p className="mt-1 text-sm text-content-secondary">
          {i18n.t('position.eachBarShowsItsCumulativeImpact', {
            state:
              position.side === 'long'
                ? i18n.t('position.aWeakerCurrencyHelpsALong')
                : i18n.t('position.aStrongerCurrencyHelpsAShort'),
          })}
        </p>
      </div>
      {warning && (
        <p role="status" className="border-b border-warning/25 bg-warning/5 px-4 py-3 text-sm text-warning sm:px-6">
          {warning}
        </p>
      )}
      <div className="grid gap-6 p-4 sm:p-6 lg:grid-cols-[1.25fr_1fr]">
        <div className="min-w-0">
          <div className="mb-3 flex items-center justify-between text-xs font-semibold uppercase tracking-wider text-content-tertiary">
            <span>{i18n.t('position.currency')}</span>
            <span>{i18n.t('analytics.contribution')}</span>
          </div>
          <ul aria-label={i18n.t('position.currencyContributions')}>
            {currencies.map((code, i) => {
              const amount = frame.amounts[i]
              const width = peak ? Number((amount < 0n ? -amount : amount) * 5000n / peak) / 100 : 0
              return (
                <li key={code} className="flex items-center gap-3 border-t border-brand-border/10 py-2.5 text-xs sm:text-sm">
                  <div className="w-9 shrink-0 sm:w-28">
                    <strong className="font-mono">{code}</strong>
                    <span className="hidden text-xs text-content-tertiary sm:block">{getNames(i18n)[code]}</span>
                  </div>
                  <div aria-hidden="true" className="relative h-6 flex-1 bg-app-bg/40">
                    <span className="absolute inset-y-0 left-1/2 w-px bg-content-tertiary" />
                    <span
                      className={`absolute inset-y-1 motion-safe:transition-[width] ${amount < 0n ? 'right-1/2 bg-negative' : 'left-1/2 bg-positive'}`}
                      style={{ width: String(width) + '%', minWidth: amount !== 0n ? 1 : 0 }}
                    />
                  </div>
                  <span className="w-28 text-right sm:w-36"><Amount value={amount} /></span>
                </li>
              )
            })}
          </ul>
        </div>
        <div className="min-w-0 bg-app-bg/45 p-4 sm:p-5">
          <h3 className="mb-2 text-xs font-semibold uppercase tracking-wider text-brand-detail">
            {i18n.t('position.fromFxToNetPL')}
          </h3>
          <dl className="text-xs sm:text-sm">
            {lines.map((line) => (
              <div key={line.label} className="flex flex-wrap justify-between gap-1 py-1.5">
                <dt className="text-content-secondary">{line.label}</dt>
                <dd className="ml-auto text-right font-mono tabular-nums">
                  {'kind' in line && line.kind === 'vpi' ? (
                    <VpiImpact vpiAssets={String(-line.value)} />
                  ) : (
                    <Amount value={line.value} />
                  )}
                </dd>
              </div>
            ))}
            <div className="mt-2 flex flex-wrap justify-between gap-2 border-t border-brand-border/30 pt-3 text-base font-semibold">
              <dt>{frame.action === 'Close' ? i18n.t('position.netPL') : i18n.t('position.markedPL')}</dt>
              <dd className="ml-auto text-right">
                {frame.net == null ? i18n.t('analytics.unit.unavailable') : <Amount value={frame.net} />}
              </dd>
            </div>
          </dl>
          <p className="mt-3 text-xs leading-relaxed text-content-tertiary">
            {frame.net == null
              ? i18n.t('position.completeSettlementReceiptsAreNeededTo')
              : i18n.t('position.includesFillCostsAndCarryRecorded')}
          </p>
          {frame.settlementPending && frame.net != null && (
            <p className="mt-2 text-xs text-warning">{i18n.t('position.netPLUsesReceiptBalances')}</p>
          )}
        </div>
      </div>
      <div className="space-y-3 border-t border-brand-border/20 bg-app-bg/30 p-4 sm:px-6">
        <div className="flex flex-wrap items-center justify-between gap-2 text-xs">
          <span className="text-content-secondary">
            <strong className="me-1 text-sm text-content-primary">{i18n.activity(frame.action)}</strong>{' '}
            {time}
          </span>
          <OraclePriceLink updateId={frame.oracle.updateId} className="action-target font-mono">
            PLXY {i18n.fmt.formatPrice(frame.oracle.basketPrice)}
            {frame.oracle.updateId && i18n.t('position.oracle') + frame.oracle.updateId}
          </OraclePriceLink>
        </div>
        {last > 0 && (
          <div className="flex items-center gap-2">
            <button
              type="button"
              className={stepStyle}
              disabled={index === 0}
              onClick={() => {
                select(index - 1)
              }}
              aria-label={i18n.t('position.previousSnapshot')}
            >
              ←
            </button>
            <input
              type="range"
              dir="ltr"
              min={0}
              max={last}
              step={1}
              value={index}
              aria-label={i18n.t('position.replayCurrencyContributions')}
              aria-valuetext={
                i18n.activity(frame.action) +
                ', ' +
                time +
                ', ' +
                (frame.net == null
                  ? i18n.t('position.netUnavailable')
                  : i18n.fmt.formatTradeAssets(frame.net, true))
              }
              className="h-touch min-w-0 flex-1 cursor-pointer touch-pan-y accent-interactive lg:h-control"
              onChange={(e) => {
                select(e.target.valueAsNumber)
              }}
            />
            <button
              type="button"
              className={stepStyle}
              disabled={index === last}
              onClick={() => {
                select(index + 1)
              }}
              aria-label={i18n.t('position.nextSnapshot')}
            >
              →
            </button>
            <button
              type="button"
              className={stepStyle}
              disabled={index === last}
              onClick={() => {
                select(last)
              }}
            >
              {i18n.t('analytics.latest')}
            </button>
          </div>
        )}
        <details className="text-xs leading-relaxed text-content-tertiary">
          <summary className="min-h-touch cursor-pointer content-center text-content-secondary hover:text-interactive lg:min-h-control">
            {i18n.t('position.howThisBreakdownWorks')}
          </summary>
          <p className="mt-2">{i18n.t('position.eachCurrencySWeightedChangeIs')}</p>
        </details>
      </div>
    </Panel>
  )
}
