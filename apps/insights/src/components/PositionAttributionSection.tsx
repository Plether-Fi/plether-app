import { useMemo, useState } from 'react'
import type { PositionDetailResponse } from '../api/positions'
import { formatPrice, formatUtcWithSeconds } from '../utils/format'
import { currencies, positionAttribution } from '../utils/positionAttribution'
import { formatTradeAssets } from '../utils/tradeBreakdown'
import { OraclePriceLink } from './OraclePriceLink'
import { VpiImpact } from './VpiImpact'
import { Panel } from './ui'

const stepStyle = 'action-target shrink-0 border border-brand-border/35 px-2 text-sm text-interactive enabled:hover:bg-interactive/10 disabled:opacity-40'
const names = { EUR: 'Euro', JPY: 'Japanese yen', GBP: 'British pound', CAD: 'Canadian dollar', SEK: 'Swedish krona', CHF: 'Swiss franc' }

function Amount({ value }: { value: bigint }) {
  const tone = value > 0n ? 'text-positive' : value < 0n ? 'text-negative' : 'text-content-primary'
  return (
    <span className={`break-all font-mono tabular-nums ${tone}`}>
      {formatTradeAssets(value, true)}
    </span>
  )
}

export function PositionAttributionSection({ data }: { data: PositionDetailResponse }) {
  const { frames, warning } = useMemo(() => positionAttribution(data), [data])
  const [selected, setSelected] = useState<number | null>(null)
  const last = frames.length - 1
  const index = Math.min(selected ?? last, last)
  const frame = frames.at(index)
  const { position } = data
  if (!frame) {
    return (
      <Panel className="p-4 sm:p-6">
        <h2 id="currency-pnl" className="scroll-mt-24 font-semibold">P&amp;L by currency</h2>
        <p className="mt-1 text-sm text-content-secondary">Breakdown unavailable. {warning}</p>
      </Panel>
    )
  }
  const time = formatUtcWithSeconds(new Date(frame.timestamp * 1000).toISOString())
  const peak = frame.amounts.reduce((max, v) => v > max ? v : -v > max ? -v : max, 0n)
  const lines = [
    { label: 'Currency movement', value: frame.fx },
    { label: 'Fill vs. oracle price', value: frame.fillImpact },
    ...(frame.costs ?? []),
  ]
  function select(step: number) {
    setSelected(step === last ? null : step)
  }

  return (
    <Panel>
      <div className="border-b border-brand-border/20 p-4 sm:px-6">
        <h2 id="currency-pnl" className="scroll-mt-24 text-xl font-semibold">P&amp;L by currency</h2>
        <p className="mt-1 text-sm text-content-secondary">
          {position.side === 'long' ? 'A weaker currency helps a long PLXY position.' : 'A stronger currency helps a short PLXY position.'}
          {' '}Each bar shows its cumulative impact since entry.
        </p>
      </div>
      {warning && <p role="status" className="border-b border-warning/25 bg-warning/5 px-4 py-3 text-sm text-warning sm:px-6">{warning}</p>}
      <div className="grid gap-6 p-4 sm:p-6 lg:grid-cols-[1.25fr_1fr]">
        <div className="min-w-0">
          <div className="mb-3 flex items-center justify-between text-xs font-semibold uppercase tracking-wider text-content-tertiary">
            <span>Currency</span>
            <span>Contribution</span>
          </div>
          <ul aria-label="Currency contributions">
            {currencies.map((code, i) => {
              const amount = frame.amounts[i]
              const width = peak ? Number((amount < 0n ? -amount : amount) * 5000n / peak) / 100 : 0
              return (
                <li key={code} className="flex items-center gap-3 border-t border-brand-border/10 py-2.5 text-xs sm:text-sm">
                  <div className="w-9 shrink-0 sm:w-28">
                    <strong className="font-mono">{code}</strong>
                    <span className="hidden text-xs text-content-tertiary sm:block">{names[code]}</span>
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
          <h3 className="mb-2 text-xs font-semibold uppercase tracking-wider text-brand-detail">From FX to net P&amp;L</h3>
          <dl className="text-xs sm:text-sm">
            {lines.map(line => (
              <div key={line.label} className="flex flex-wrap justify-between gap-1 py-1.5">
                <dt className="text-content-secondary">{line.label}</dt>
                <dd className="ml-auto text-right font-mono tabular-nums">
                  {line.label === 'VPI'
                    ? <VpiImpact vpiAssets={String(-line.value)} />
                    : <Amount value={line.value} />}
                </dd>
              </div>
            ))}
            <div className="mt-2 flex flex-wrap justify-between gap-2 border-t border-brand-border/30 pt-3 text-base font-semibold">
              <dt>{frame.action === 'Close' ? 'Net P&L' : 'Marked P&L'}</dt>
              <dd className="ml-auto text-right">{frame.net == null ? 'Unavailable' : <Amount value={frame.net} />}</dd>
            </div>
          </dl>
          <p className="mt-3 text-xs leading-relaxed text-content-tertiary">
            {frame.net == null
              ? 'Complete settlement receipts are needed to calculate costs and net P&L.'
              : 'Includes fill costs and carry recorded on executed orders. Excludes unrelated account movements and uncollected carry.'}
          </p>
          {frame.settlementPending && frame.net != null && (
            <p className="mt-2 text-xs text-warning">Net P&amp;L uses receipt balances. Settlement details are pending.</p>
          )}
        </div>
      </div>
      <div className="space-y-3 border-t border-brand-border/20 bg-app-bg/30 p-4 sm:px-6">
        <div className="flex flex-wrap items-center justify-between gap-2 text-xs">
          <span className="text-content-secondary">
            <strong className="mr-2 text-sm text-content-primary">{frame.action}</strong>{time}
          </span>
          <OraclePriceLink updateId={frame.oracle.updateId} className="action-target font-mono">
            PLXY {formatPrice(frame.oracle.basketPrice)}{frame.oracle.updateId && ' · Oracle #' + frame.oracle.updateId}
          </OraclePriceLink>
        </div>
        {last > 0 && (
          <div className="flex items-center gap-2">
            <button type="button" className={stepStyle} disabled={index === 0} onClick={() => { select(index - 1); }} aria-label="Previous snapshot">←</button>
            <input
              type="range" min={0} max={last} step={1} value={index} aria-label="Replay currency contributions"
              aria-valuetext={frame.action + ', ' + time + ', ' + (frame.net == null ? 'Net unavailable' : formatTradeAssets(frame.net, true))}
              className="h-touch min-w-0 flex-1 cursor-pointer touch-pan-y accent-interactive lg:h-control"
              onChange={e => { select(e.target.valueAsNumber); }}
            />
            <button type="button" className={stepStyle} disabled={index === last} onClick={() => { select(index + 1); }} aria-label="Next snapshot">→</button>
            <button type="button" className={stepStyle} disabled={index === last} onClick={() => { select(last); }}>Latest</button>
          </div>
        )}
        <details className="text-xs leading-relaxed text-content-tertiary">
          <summary className="min-h-touch cursor-pointer content-center text-content-secondary hover:text-interactive lg:min-h-control">How this breakdown works</summary>
          <p className="mt-2">
            Each currency’s weighted change is multiplied by the size held between fills. PLXY moves opposite to the raw basket.
            Fill impact measures execution prices against neutral oracle prices. The replay steps through fills and sampled market updates.
            Open size is valued at the selected mark. The latest point uses reported unrealized P&amp;L.
            Differences between those valuations and the reconstructed move appear separately, along with any unexplained receipt changes.
          </p>
        </details>
      </div>
    </Panel>
  )
}
