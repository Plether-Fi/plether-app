import { PERPS_SETTLEMENT_TOKEN_LABEL } from '../contracts/perpsAddresses'
import { formatLiquidationPrice } from '../utils/perpsRisk'
import { useId, useState } from 'react'
import { formatUnits } from 'viem'
import { hasProtectionPositionBasis, protectionParamsFromInputs, protectionReturnPercent, type ProtectionDraft, type PositionProtectionParams } from '../contracts/positionProtection'
import { formatPerpsNumber } from '../utils/perps'
import { protectionDistance, protectionPrice, type ProtectionPriceContext } from '../utils/positionProtection'
import { formatQuantityInput, unformatQuantityInput } from '../utils/quantityInput'
import { InfoTooltip } from './ui/InfoTooltip'
import { TokenAmount } from './ui/TokenAmount'
import { TokenLabel } from './ui/TokenLabel'

interface ProtectionInputsProps extends ProtectionPriceContext {
  value: ProtectionDraft
  onChange: (draft: ProtectionDraft) => void
  disabled?: boolean
}

export function ProtectionInputs({ value, onChange, disabled = false, direction, rawMark, cap, position, liquidationPrice, liquidationThreshold }: ProtectionInputsProps) {
  const id = useId()
  const [focusedField, setFocusedField] = useState<string | null>(null)
  const context = { direction, rawMark, cap, position, liquidationPrice, liquidationThreshold }
  const marketReady = rawMark !== undefined && cap !== undefined && rawMark > 0n && rawMark < cap

  return <fieldset disabled={disabled} className="min-w-0 space-y-4 disabled:opacity-60">
    <legend className="sr-only">Take profit / Stop loss</legend>
    <div className="flex flex-wrap items-center justify-between gap-3">
      <p className="text-xs text-content-secondary">{direction === 'long' ? 'Long' : 'Short'} · Current price <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={protectionPrice(rawMark, cap)} className="font-medium tabular-nums text-content-primary" /></p>
      <InfoTooltip title="Take profit / stop loss" ariaLabel="How take profit and stop loss work" content="Set either trigger or both. The first one reached queues a full close and cancels the other. Gain/Loss % is gross PnL from entry divided by position margin, accounting for position size and leverage. It excludes fees, carry and VPI. Negative Loss % locks in a gain; negative Gain % targets a loss. Calculated percentages are truncated to four decimals. Stop loss must trigger before the estimated liquidation price. The final execution price may differ." />
    </div>
    <p className="text-xs text-content-secondary">Gain/Loss % is return on position margin from entry, before fees and carry.</p>
    {liquidationPrice !== undefined ? <p className="text-xs text-content-secondary">Liquidation price <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={formatLiquidationPrice(liquidationPrice, cap ?? 200_000_000n)} className="tabular-nums text-[#FFAB96]" /></p> : null}
    {liquidationThreshold?.status === 'unavailable' ? <p className="text-xs text-content-secondary">Waiting for current account risk data to validate a stop loss.</p> : null}
    {liquidationThreshold?.status === 'out-of-range' ? <p className="text-xs text-content-secondary">No price liquidation threshold in range. Carry and reserve requirements still apply.</p> : null}
    {!marketReady ? <p className="text-xs text-content-secondary">Waiting for the current price to validate triggers.</p> : null}
    {!hasProtectionPositionBasis(position) ? <p className="text-xs text-content-secondary">Waiting for position entry price, size and margin to calculate return percentages. You can enter a trigger price instead.</p> : null}
    <div className="grid grid-cols-[repeat(auto-fit,minmax(min(100%,18rem),1fr))] gap-3">
      {(['takeProfit', 'stopLoss'] as const).map(key => {
        const isProfit = key === 'takeProfit'
        const label = isProfit ? 'Take profit' : 'Stop loss'
        const goesUp = (direction === 'long') === isProfit
        const modeKey = isProfit ? 'takeProfitMode' : 'stopLossMode'
        const inputMode = value[modeKey] ?? value.mode
        let trigger: bigint | undefined
        let error: string | undefined
        if (value[key].trim() && marketReady) {
          try {
            const params = protectionParamsFromInputs({ takeProfit: '', stopLoss: '', ...context, rawMark, cap, mode: inputMode, [key]: value[key] })
            trigger = isProfit ? params.takeProfitTriggerPrice : params.stopLossTriggerPrice
          } catch (cause) { error = cause instanceof Error ? cause.message : 'Check this trigger' }
        }
        const hint = error ?? `${goesUp ? 'Above' : 'Below'} the current price`
        const price = inputMode === 'price' ? value[key] : trigger && cap !== undefined ? formatUnits(cap - trigger, 8) : ''
        const returnPercent = trigger ? protectionReturnPercent(trigger, direction, position) : undefined
        const percent = inputMode === 'percent' ? value[key] : returnPercent !== undefined ? formatUnits(isProfit ? returnPercent : -returnPercent, 4) : ''
        return <div key={key} className="min-w-0 border border-brand-border/20 bg-app-bg p-3">
          <div className="mb-3 flex items-center justify-between gap-2 text-sm font-medium">
            <span className={isProfit ? 'text-positive' : 'text-[#FFAB96]'}>{label}</span>
            <span className="text-[10px] font-normal uppercase tracking-wider text-content-secondary">Optional</span>
          </div>
          <div className="grid grid-cols-[minmax(0,1.3fr)_minmax(0,1fr)] gap-3">
          {(['price', 'percent'] as const).map(mode => {
            const fieldKey = `${key}-${mode}`
            const rawValue = mode === 'price' ? price : percent
            const displayedValue = focusedField === fieldKey && !disabled
              ? unformatQuantityInput(rawValue)
              : formatQuantityInput(rawValue)
            return <div key={mode} className="min-w-0">
              <label htmlFor={`${id}-${key}-${mode}`} className="sr-only">{mode === 'price' ? 'Price' : isProfit ? 'Gain' : 'Loss'}</label>
              <div className={`flex items-center border-b pb-2 focus-within:border-[#FFAB96] ${error ? 'border-brand-orange' : 'border-brand-border/40'}`}>
              <input
                id={`${id}-${key}-${mode}`} inputMode="decimal" autoComplete="off" aria-label={`${label} (${mode === 'percent' ? '%' : PERPS_SETTLEMENT_TOKEN_LABEL})`}
                aria-invalid={Boolean(error)} aria-describedby={`${id}-${key}-hint`}
                value={displayedValue} placeholder={mode === 'price' ? 'Price' : isProfit ? 'Gain' : 'Loss'}
                onFocus={() => { setFocusedField(fieldKey) }}
                onBlur={() => { setFocusedField(current => (current === fieldKey ? null : current)) }}
                onChange={event => { onChange({ ...value, [modeKey]: mode, [key]: unformatQuantityInput(event.target.value) }) }}
                className="min-w-0 w-full bg-transparent text-lg tabular-nums text-content-primary placeholder:text-content-secondary/40 focus:outline-none"
              />
              <span className="ml-2 shrink-0 text-xs text-content-secondary">{mode === 'percent' ? '%' : <TokenLabel token={PERPS_SETTLEMENT_TOKEN_LABEL} />}</span>
              </div>
            </div>
          })}
          </div>
          <p id={`${id}-${key}-hint`} className={`mt-2 text-xs leading-5 ${error ? 'text-brand-orange' : 'text-content-secondary'}`}>{hint}</p>
          {value[key] ? <button type="button" className="mt-2 text-xs text-content-secondary underline underline-offset-4 hover:text-content-primary" onClick={() => { onChange({ ...value, [key]: '' }) }}>Remove {label.toLowerCase()}</button> : null}
        </div>
      })}
    </div>
  </fieldset>
}

export function ProtectionPriceSummary({ params, cap, rawMark, position, direction }: { params: Pick<PositionProtectionParams, 'takeProfitTriggerPrice' | 'stopLossTriggerPrice'> } & Partial<ProtectionPriceContext>) {
  return <dl className="grid grid-cols-1 gap-3 sm:grid-cols-2">
    {([
      ['Take profit', params.takeProfitTriggerPrice, 'text-positive', 'border-t-positive/50'],
      ['Stop loss', params.stopLossTriggerPrice, 'text-[#FFAB96]', 'border-t-[#FFAB96]/50'],
    ] as const).map(([label, price, tone, accentBorder]) => {
      const percent = price && direction ? protectionReturnPercent(price, direction, position) : undefined
      return <div
        key={label}
        className={`min-w-0 border border-brand-border/15 bg-[#250917]/45 px-3.5 py-3 sm:px-4 sm:py-3.5 ${price ? `border-t-2 ${accentBorder}` : ''}`}
      >
        <dt className={`text-[11px] font-medium uppercase tracking-wider ${tone}`}>{label}</dt>
        <dd>
          <p className={`mt-1.5 break-words font-semibold tabular-nums ${price ? 'text-xl text-content-primary sm:text-2xl' : 'text-lg font-medium text-content-secondary'}`}>
            {price ? <TokenAmount token={PERPS_SETTLEMENT_TOKEN_LABEL} amount={protectionPrice(price, cap)} wrap /> : 'Not set'}
          </p>
          <div className="mt-1.5 flex flex-wrap items-center gap-x-3 gap-y-0.5 text-xs tabular-nums">
            {percent !== undefined ? (
              <span className={percent >= 0n ? 'font-medium text-positive' : 'font-medium text-[#FFAB96]'}>
                {formatPerpsNumber(Number(percent) / 10_000, 2)}% return on margin
              </span>
            ) : null}
            <span className="text-content-secondary">
              {price ? protectionDistance(price, rawMark, cap) : `No ${label.toLowerCase()} trigger`}
            </span>
          </div>
        </dd>
      </div>
    })}
  </dl>
}
