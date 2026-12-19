import { useId, useLayoutEffect, useRef, useState } from 'react'
import { AmountField } from './Fields'
import { parseAmount } from './format'
import type { Lesson } from './lesson'
import type { Profile } from './preferences'
import { revenueFields } from './revenueForm'

interface Props {
  profile: Profile
  lesson: Lesson
  personalized: boolean
  apply: (next: Lesson) => void
  restore: () => void
}

interface NumberField {
  label: string
  value: string
  unit?: string
  error?: string
  update: (next: string) => void
}

// Work on a private draft so an empty field or a cancelled edit can never
// affect the current result. The quiz's saved preferences have no amounts.
function NumbersForm({ profile, lesson, apply, cancel }: Pick<Props, 'profile' | 'lesson' | 'apply'> & { cancel: () => void }) {
  const id = useId()
  const { setup, business } = lesson
  const [treasury, setTreasury] = useState(setup.treasury)
  const [monthly, setMonthly] = useState(setup.expenses[0].monthly)
  const [sales, setSales] = useState(() => {
    const { customers, price, unitCost } = business.setup
    return { customers, price, unitCost }
  })
  const { customers, price, unitCost } = revenueFields({ ...business.setup, ...sales })
  const editBusiness = (key: 'customers' | 'price' | 'unitCost', value: string) => {
    setSales({ ...sales, [key]: value })
  }
  const amountError = 'Use a positive amount with up to 12 whole digits and two decimals.'
  const fields: NumberField[] = profile.goal === 'expenses' ? [
    {
      label: 'USD balance', value: treasury, unit: '$',
      error: parseAmount(treasury) === null ? amountError : undefined,
      update: setTreasury,
    },
    {
      label: 'Monthly bills in ' + profile.focus, value: monthly, unit: profile.focus,
      error: parseAmount(monthly) === null ? amountError : undefined,
      update: setMonthly,
    },
  ] : [
    {
      label: 'Number of customers', value: sales.customers,
      error: customers === null ? 'Enter a whole number from 1 to 999,999,999.' : undefined,
      update: value => { editBusiness('customers', value); },
    },
    {
      label: 'Price per customer', value: sales.price, unit: '$',
      error: price === null ? amountError : undefined,
      update: value => { editBusiness('price', value); },
    },
    {
      label: 'Cost per customer', value: sales.unitCost, unit: '$',
      error: unitCost === null ? 'Enter zero or a cost up to the price, with at most two decimals.' : undefined,
      update: value => { editBusiness('unitCost', value); },
    },
  ]
  const valid = fields.every(field => !field.error)
  return (
    <form className="guide-form" aria-label="Your numbers" autoComplete="off"
      onKeyDown={event => { if (event.key === 'Escape') cancel() }}
      onSubmit={event => {
        event.preventDefault()
        if (!valid) return
        // A visitor can still adjust the rate while the editor is open.
        apply(profile.goal === 'expenses'
          ? { ...lesson, setup: { ...setup, treasury, expenses: [{ currency: profile.focus, monthly }] } }
          : { ...lesson, business: { ...business, setup: { ...business.setup, ...sales } } })
      }}>
      <div className="guide-fields">
        {fields.map(({ label, value, unit, error, update }, index) => (
          <label key={label}>
            <span className="lab-label block">{label}</span>
            <span className="lab-field">
              {unit && <span className="pl-3 font-mono text-brand-peach">{unit}</span>}
              <AmountField value={value} label={label} whole={!unit} invalid={!!error} update={update}
                describedBy={error ? id + String(index) : undefined} />
            </span>
            {error && <span className="guide-error" id={id + String(index)} role="alert">{error}</span>}
          </label>
        ))}
      </div>
      <p className="lab-note">{profile.goal === 'revenue'
        ? 'Use the dollar cost of serving one customer.'
        : 'Your monthly bills determine how long your balance lasts.'}{' '}
        Applied amounts carry into Advanced mode and clear on reload.</p>
      <div className="guide-form-actions">
        <button type="button" className="lab-button" onClick={cancel}><span className="insights-label">Cancel</span></button>
        <button type="submit" className="lab-button lab-export" disabled={!valid}><span className="insights-label">Apply numbers</span></button>
      </div>
    </form>
  )
}

export function GuidedNumbers({ profile, lesson, personalized, apply, restore }: Props) {
  const [open, setOpen] = useState(false)
  const trigger = useRef<HTMLButtonElement>(null)
  const form = useRef<HTMLDivElement>(null)
  const id = useId()
  useLayoutEffect(() => {
    if (open) form.current?.querySelector('input')?.focus()
  }, [open])

  function finish() {
    setOpen(false)
    trigger.current?.focus()
  }

  return (
    <div className="guide-numbers">
      <div className="guide-form-actions">
        <button ref={trigger} type="button" className="lab-button lab-export" aria-expanded={open}
          aria-controls={id} onClick={() => { setOpen(!open); }}>
          <svg width="15" height="15" viewBox="0 0 18 18" aria-hidden="true">
            <path d="m3 11 9.5-9.5 4 4L7 15l-5 1zM10.5 3.5l4 4"/>
          </svg>
          <span className="insights-label">{personalized ? 'Edit my numbers' : 'Use my numbers'}</span>
        </button>
        {personalized && !open && <button type="button" className="guide-link" onClick={() => {
          restore()
          trigger.current?.focus()
        }}><span className="insights-label">Reset example</span></button>}
      </div>
      <div id={id} ref={form}>
        {open && <NumbersForm profile={profile} lesson={lesson} cancel={finish}
          apply={next => { apply(next); finish(); }} />}
      </div>
    </div>
  )
}
