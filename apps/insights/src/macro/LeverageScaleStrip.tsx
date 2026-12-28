import { useState } from 'react'
import { Move, Segments } from './desk/Controls'
import type { MacroIndicativeLeverageScale, MacroWindowMetrics } from './types'

export function LeverageScaleStrip({ metrics }: { metrics: MacroWindowMetrics }) {
  const [leverage, setLeverage] = useState(50)
  const scales = [metrics.leverage15m, metrics.leverage60m, metrics.leverage90m].filter(
    (scale): scale is MacroIndicativeLeverageScale => scale?.returnPct != null && scale.notionalScaleFactor != null,
  )
  if (!scales.length) return null
  const first = scales[0]
  return (
    <details className="md-leverage">
      <summary>Leverage sensitivity</summary>
      <div className="md-between">
        <h2>Gross move on margin</h2>
        <Segments label="Raw notional leverage" options={first.tiers.map(tier => String(tier.leverage) + '×')}
          value={String(leverage) + '×'} onChange={value => { setLeverage(Number.parseInt(value, 10)); }} />
      </div>
      <table>
        <thead><tr>
          <th scope="col">Time</th><th scope="col">PLXY</th>
          <th scope="col"><span className="text-chart-blue">Long USD</span></th>
          <th scope="col"><span className="text-chart-violet">Short USD</span></th>
        </tr></thead>
        <tbody>
          {scales.map(scale => {
            const gross = scale.tiers.find(tier => tier.leverage === leverage)?.indicativeGrossMovePct
            const value = scale.returnPct
            if (value == null || gross == null) return null
            // The archive stores an unsigned magnitude. Keep both sides fixed across horizons.
            const long = Math.sign(value) * gross
            return (
              <tr key={scale.horizon}>
                <th scope="row">+{scale.horizon}</th>
                <td><Move value={value} /></td>
                <td><Move value={long} digits={1} /></td>
                <td><Move value={-long} digits={1} /></td>
              </tr>
            )
          })}
        </tbody>
      </table>
      <p className="md-note">
        {first.referenceDisplayClose != null && <>Reference PLXY {first.referenceDisplayClose.toFixed(4)} · </>}
        {first.disclosure}
      </p>
    </details>
  )
}
