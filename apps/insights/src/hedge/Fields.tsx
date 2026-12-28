import { useLayoutEffect, useRef, useState } from 'react'
import { formatInput, number, parseAmount, signed } from './format'
import { version, type PositionSettings } from './position'

export function AmountField({ value, label, update, invalid = parseAmount(value) === null, whole = false, describedBy }: {
  value: string; label: string; update: (next: string) => void; invalid?: boolean; whole?: boolean; describedBy?: string
}) {
  const [editing, setEditing] = useState(false)
  const field = useRef<HTMLInputElement>(null)
  // Select after removing display-only separators. Selecting the formatted
  // value before React updates the field can leave the caret at the end.
  useLayoutEffect(() => {
    if (editing) field.current?.select()
  }, [editing])
  return (
    <input
      ref={field}
      className="lab-amount"
      type="text"
      inputMode={whole ? 'numeric' : 'decimal'}
      autoComplete="off"
      spellCheck={false}
      aria-label={label}
      aria-invalid={invalid}
      aria-describedby={describedBy}
      value={editing ? value : formatInput(value)}
      onFocus={() => { setEditing(true); }}
      onBlur={() => {
        setEditing(false)
        if (!invalid && value.includes(',')) update(value.replaceAll(',', ''))
      }}
      onChange={event => { update(event.target.value); }}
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
  const [text, setText] = useState<string | null>(null)
  const valid = (next: string) => /^[+-]?(?:\d{1,3}(?:\.\d{0,2})?|\.\d{1,2})$/.test(next)
    && Number(next) >= min && Number(next) <= max
  const error = text !== null && !valid(text)
  const display = min < 0 ? signed(value, 2).replace('−', '-') : String(value)
  return (
    <>
      <label className="lab-shock-input">
        <input type="text" inputMode="decimal" aria-label={label} autoComplete="off"
          aria-invalid={error} aria-describedby={error ? id + '-error' : undefined}
          value={text ?? display} onFocus={e => { e.target.select(); }}
          onBlur={() => { setText(null); }}
          onChange={event => {
            const next = event.target.value.replace(',', '.').replace('−', '-')
            setText(next)
            if (valid(next)) change(Number(next))
          }} />
        <span>%</span>
      </label>
      {error && <span className="col-span-full text-xs text-brand-yellow" id={id + '-error'} role="alert">
        Enter {min} to {max} with up to two decimals. The model still uses {min < 0 ? signed(value, 2) : display}%.
      </span>}
    </>
  )
}

function CostAssumption({ label, max, value, suffix, step = 1, update }: {
  label: string; max: number; value: number; suffix: string; step?: number; update: (value: number) => void
}) {
  return (
    <label className="mt-3 block text-sm">
      <span className="flex items-center justify-between gap-2 text-content-secondary">
        {label}<span className="font-mono text-content-primary">{number(value, step === 1 ? 0 : 2)}{suffix}</span>
      </span>
      <input type="range" className="lab-slider" min={0} max={max} step={step} value={value} aria-label={label}
        onChange={e => { update(e.target.valueAsNumber); }} />
    </label>
  )
}

interface SettingsProps {
  setup: PositionSettings
  change: (patch: Partial<PositionSettings>) => void
}

export function CostAssumptions({ setup, change }: SettingsProps) {
  return (
    <details className="group border-t border-brand-border/20">
      <summary className="lab-summary">Cost assumptions</summary>
      <div className="lab-inset pb-5">
        <p className="lab-note">Core {version} · 0.04% execution fee on each leg plus an opening reward.</p>
        <CostAssumption label="Annual carry" value={setup.annualCarryBps / 100} max={20} step={0.25} suffix="%"
          update={value => { change({ annualCarryBps: Math.round(value * 100) }); }} />
        <CostAssumption label="VPI cost per fill" value={setup.vpiBps} max={40} suffix=" bp"
          update={value => { change({ vpiBps: value }); }} />
        <CostAssumption label="Adverse price shift per fill" value={setup.adverseBps} max={6} suffix=" bp"
          update={value => { change({ adverseBps: value }); }} />
        <p className="lab-note mt-2">1 bp = 0.01%. Historical pool skew and oracle confidence are unknown. Both start at zero.</p>
      </div>
    </details>
  )
}

export function Leverage({ setup, change, disabled }: SettingsProps & { disabled: boolean }) {
  const { leverage } = setup
  return (
    <div className="lab-terms mt-4 flex items-center justify-between gap-3">
      <label htmlFor="hedge-leverage" className="text-sm text-content-secondary">Leverage</label>
      <select id="hedge-leverage" className="lab-select font-mono" value={leverage} disabled={disabled}
        onChange={e => { change({ leverage: Number(e.target.value) }); }}>
        {[1, 2, 3, 5, 10, 15, 20, 25, 30, 40, 50, 75, 100].map(level => <option value={level} key={level}>{level}×</option>)}
      </select>
    </div>
  )
}
