import { useMessages } from '../i18n/sandbox'
import { useLayoutEffect, useRef, useState } from 'react'
import { formatInput, parseAmount, parseInput, type Draft, type InputValue } from './input'
import { version, type PositionSettings } from './position'

export function AmountField({
  value,
  label,
  update,
  invalid = parseAmount(value) === null,
  whole = false,
  quote = false,
  describedBy,
}: {
  value: InputValue
  label: string
  update: (next: InputValue) => void
  invalid?: boolean
  whole?: boolean
  quote?: boolean
  describedBy?: string
}) {
  const i18n = useMessages()
  const { locale } = i18n
  const [editing, setEditing] = useState<Draft | null>(null)
  const field = useRef<HTMLInputElement>(null)
  const focused = editing !== null
  const draft = editing ?? (typeof value !== 'string' ? value : null)
  const editHint =
    draft?.text && draft.locale !== locale && !whole
      ? i18n.t('sandbox.input.editFormat', { separator: formatInput('0.1', draft.locale)[1] })
      : undefined
  const kind = whole ? 'customers' : quote ? 'quote' : 'amount'
  useLayoutEffect(() => {
    if (focused) field.current?.select()
  }, [focused])
  return (
    <input
      ref={field}
      className="lab-amount"
      type="text"
      dir="ltr"
      inputMode={whole ? 'numeric' : 'decimal'}
      autoComplete="off"
      spellCheck={false}
      aria-label={label}
      aria-invalid={invalid}
      aria-describedby={describedBy}
      title={editHint}
      aria-description={editHint}
      value={draft?.text ?? formatInput(value, locale, !quote)}
      onFocus={() => {
        setEditing(draft ?? { text: formatInput(value, locale, false), locale })
      }}
      onBlur={() => {
        setEditing(null)
      }}
      onChange={event => {
        const text = event.target.value
        const edit = { text, locale: text && draft?.text ? draft.locale : locale }
        if (focused) setEditing(edit)
        update(parseInput(text, kind, edit.locale) ?? edit)
      }}
    />
  )
}

interface PercentProps {
  id: string
  label: string
  min: number
  max: number
  value: number
  change: (value: number) => void
}

export function PercentField({ id, label, min, max, value, change }: PercentProps) {
  const i18n = useMessages()
  const { fmt, locale, percent, percentInput } = i18n
  const [draft, setDraft] = useState<(Draft & { model: number; invalid: boolean }) | null>(null)
  const active = draft?.model === value ? draft : null
  const error = !!active?.invalid
  const display = formatInput(min < 0 ? (value > 0 ? '+' : '') + value.toFixed(2) : String(value), locale, false)
  return (
    <>
      <label className="lab-shock-input" dir="ltr">
        <input
          type="text"
          inputMode="decimal"
          dir="ltr"
          aria-label={label}
          autoComplete="off"
          aria-invalid={error}
          aria-describedby={error ? id + '-error' : undefined}
          value={active?.text ?? display}
          onFocus={e => {
            e.target.select()
            setDraft(active ?? { text: display, locale, model: value, invalid: false })
          }}
          onBlur={() => {
            if (!error) setDraft(null)
          }}
          onChange={event => {
            const text = event.target.value
            const editLocale = text && active?.text ? active.locale : locale
            const parsed = parseInput(text, 'percent', editLocale)
            const next = parsed === null ? NaN : Number(parsed)
            const valid = next >= min && next <= max
            setDraft({ text, locale: editLocale, model: valid ? next : value, invalid: !valid })
            if (valid) change(next)
          }}
        />
        <span>%</span>
      </label>
      {error && (
        <span className="col-span-full text-xs text-brand-yellow" id={id + '-error'} role="alert">
          {i18n.t('sandbox.input.percent', {
            min: fmt.number(min),
            max: fmt.number(max),
            value: min < 0 ? percent(value, 2, true) : percentInput(value),
          })}
          {active.text &&
            active.locale !== locale &&
            ' ' +
              i18n.t('sandbox.input.editFormat', {
                separator: formatInput('0.1', active.locale)[1],
              })}
        </span>
      )}
    </>
  )
}

function CostAssumption({
  label,
  max,
  value,
  suffix,
  step = 1,
  update,
}: {
  label: string
  max: number
  value: number
  suffix: string
  step?: number
  update: (value: number) => void
}) {
  const i18n = useMessages()
  const display = suffix === 'bp' ? i18n.t('sandbox.unit.bps', { value: i18n.number(value) }) : i18n.percent(value, 2)
  return (
    <label className="mt-3 block text-sm">
      <span className="flex items-center justify-between gap-2 text-content-secondary">
        {label}
        <span className="font-mono text-content-primary">{display}</span>
      </span>
      <input
        type="range"
        className="lab-slider"
        min={0}
        max={max}
        step={step}
        value={value}
        aria-label={label}
        aria-valuetext={display}
        onChange={e => {
          update(e.target.valueAsNumber)
        }}
      />
    </label>
  )
}

interface SettingsProps {
  setup: PositionSettings
  change: (patch: Partial<PositionSettings>) => void
}

export function CostAssumptions({ setup, change }: SettingsProps) {
  const i18n = useMessages()
  return (
    <details className="group border-t border-brand-border/20">
      <summary className="lab-summary">{i18n.t('sandbox.costAssumptions')}</summary>
      <div className="lab-inset pb-5">
        <p className="lab-note">{i18n.t('sandbox.core004ExecutionFeeOn', { version })}</p>
        <CostAssumption
          label={i18n.t('sandbox.annualCarry')}
          value={setup.annualCarryBps / 100}
          max={20}
          step={0.25}
          suffix="%"
          update={value => {
            change({ annualCarryBps: Math.round(value * 100) })
          }}
        />
        <CostAssumption
          label={i18n.t('sandbox.vpiCostPerFill')}
          value={setup.vpiBps}
          max={40}
          suffix="bp"
          update={value => {
            change({ vpiBps: value })
          }}
        />
        <CostAssumption
          label={i18n.t('sandbox.adversePriceShiftPerFill')}
          value={setup.adverseBps}
          max={6}
          suffix="bp"
          update={value => {
            change({ adverseBps: value })
          }}
        />
        <p className="lab-note mt-2">{i18n.t('sandbox.period1Bp001HistoricalPool')}</p>
      </div>
    </details>
  )
}

export function Leverage({ setup, change, disabled }: SettingsProps & { disabled: boolean }) {
  const i18n = useMessages()
  const { leverage } = setup
  return (
    <div className="lab-terms mt-4 flex items-center justify-between gap-3">
      <label htmlFor="hedge-leverage" className="text-sm text-content-secondary">
        {i18n.t('sandbox.leverage')}
      </label>
      <select
        id="hedge-leverage"
        className="lab-select font-mono"
        value={leverage}
        disabled={disabled}
        onChange={e => {
          change({ leverage: Number(e.target.value) })
        }}
      >
        {[1, 2, 3, 5, 10, 15, 20, 25, 30, 40, 50, 75, 100].map(level => (
          <option value={level} key={level}>
            {i18n.number(level)}×
          </option>
        ))}
      </select>
    </div>
  )
}
