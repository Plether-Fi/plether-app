import { useMessages } from '../i18n/macro'
import { useState } from 'react'
import { Move, Segments } from './desk/Controls'
import type { MacroIndicativeLeverageScale, MacroWindowMetrics } from './types'

export function LeverageScaleStrip({ metrics }: { metrics: MacroWindowMetrics }) {
  const i18n = useMessages()
  const [leverage, setLeverage] = useState(50)
  const scales = [metrics.leverage15m, metrics.leverage60m, metrics.leverage90m].filter(
    (scale): scale is MacroIndicativeLeverageScale => scale?.returnPct != null && scale.notionalScaleFactor != null,
  )
  if (!scales.length) return null
  const first = scales[0]
  return (
    <details className="md-leverage">
      <summary>{i18n.t('macro.leverageSensitivity')}</summary>
      <div className="md-between">
        <h2>{i18n.t('macro.grossMoveOnMargin')}</h2>
        <Segments label={i18n.t('macro.rawNotionalLeverage')} options={first.tiers.map(tier => tier.leverage)}
          renderOption={value => i18n.number(value) + '×'} value={leverage} onChange={setLeverage} />
      </div>
      <table>
        <thead><tr>
          <th scope="col">{i18n.t('macro.time')}</th><th scope="col">PLXY</th>
          <th scope="col"><span className="text-chart-blue">{i18n.t('macro.longUsd')}</span></th>
          <th scope="col"><span className="text-chart-violet">{i18n.t('macro.shortUsd')}</span></th>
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
                <th scope="row">{i18n.minute(parseInt(scale.horizon, 10))}</th>
                <td><Move value={value} /></td>
                <td><Move value={long} digits={1} /></td>
                <td><Move value={-long} digits={1} /></td>
              </tr>
            )
          })}
        </tbody>
      </table>
      <p className="md-note">
        {first.referenceDisplayClose != null && <>{i18n.t('macro.referencePlxy', {
          referenceDisplayClose: i18n.decimal(first.referenceDisplayClose, 4),
        })}</>}
        {i18n.t('macro.leverageDisclosure')}
      </p>
    </details>
  )
}
