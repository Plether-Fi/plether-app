import { useMessages } from '../i18n/sandbox'
import { useId, useLayoutEffect, useRef, useState } from 'react'
import type { InputValue } from './input'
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
  value: InputValue
  unit?: string
  error?: string
  update: (next: InputValue) => void
}

// Work on a private draft so an empty field or a cancelled edit can never
// affect the current result. The quiz's saved preferences have no amounts.
function NumbersForm({ profile, lesson, apply, cancel }: Pick<Props, 'profile' | 'lesson' | 'apply'> & { cancel: () => void }) {
  const i18n = useMessages()
  const id = useId()
  const { setup, business } = lesson
  const [treasury, setTreasury] = useState(setup.treasury)
  const [monthly, setMonthly] = useState(setup.expenses[0].monthly)
  const [sales, setSales] = useState(() => {
    const { customers, price, unitCost } = business.setup
    return { customers, price, unitCost }
  })
  const { customers, price, unitCost } = revenueFields({ ...business.setup, ...sales })
  const editBusiness = (key: 'customers' | 'price' | 'unitCost', value: InputValue) => {
    setSales({ ...sales, [key]: value })
  }
  const amountError = i18n.t('sandbox.useAPositiveAmountWithUp')
  const fields: NumberField[] =
    profile.goal === 'expenses'
      ? [
          {
            label: i18n.t('sandbox.usdBalance'),
            value: treasury,
            unit: '$',
            error: parseAmount(treasury) === null ? amountError : undefined,
            update: setTreasury,
          },
          {
            label: i18n.t('sandbox.monthlyBillsIn', { focus: profile.focus }),
            value: monthly,
            unit: profile.focus,
            error: parseAmount(monthly) === null ? amountError : undefined,
            update: setMonthly,
          },
        ]
      : [
          {
            label: i18n.t('sandbox.numberOfCustomers'),
            value: sales.customers,
            error: customers === null ? i18n.t('sandbox.enterAWholeNumberFrom1') : undefined,
            update: value => {
              editBusiness('customers', value)
            },
          },
          {
            label: i18n.t('sandbox.pricePerCustomer'),
            value: sales.price,
            unit: '$',
            error: price === null ? amountError : undefined,
            update: value => {
              editBusiness('price', value)
            },
          },
          {
            label: i18n.t('sandbox.costPerCustomer'),
            value: sales.unitCost,
            unit: '$',
            error: unitCost === null ? i18n.t('sandbox.enterZeroOrACostUp') : undefined,
            update: value => {
              editBusiness('unitCost', value)
            },
          },
        ]
  const valid = fields.every(field => !field.error)
  return (
    <form
      className="guide-form"
      aria-label={i18n.t('sandbox.yourNumbers')}
      autoComplete="off"
      onKeyDown={event => {
        if (event.key === 'Escape') cancel()
      }}
      onSubmit={event => {
        event.preventDefault()
        if (!valid) return
        // A visitor can still adjust the rate while the editor is open.
        apply(
          profile.goal === 'expenses'
            ? { ...lesson, setup: { ...setup, treasury, expenses: [{ currency: profile.focus, monthly }] } }
            : { ...lesson, business: { ...business, setup: { ...business.setup, ...sales } } },
        )
      }}
    >
      <div className="guide-fields">
        {fields.map(({ label, value, unit, error, update }, index) => (
          <label key={index}>
            <span className="lab-label block">{label}</span>
            <span className="lab-field">
              {unit && <span className="pl-3 font-mono text-brand-peach">{unit}</span>}
              <AmountField
                value={value}
                label={label}
                whole={!unit}
                invalid={!!error}
                update={update}
                describedBy={error ? id + String(index) : undefined}
              />
            </span>
            {error && (
              <span className="guide-error" id={id + String(index)} role="alert">
                {error}
              </span>
            )}
          </label>
        ))}
      </div>
      <p className="lab-note">
        {i18n.t('sandbox.appliedAmountsCarryIntoAdvancedMode', {
          state:
            profile.goal === 'revenue'
              ? i18n.t('sandbox.useTheDollarCostOfServing')
              : i18n.t('sandbox.yourMonthlyBillsDetermineHowLong'),
        })}
      </p>
      <div className="guide-form-actions">
        <button type="button" className="lab-button" onClick={cancel}>
          <span className="insights-label">{i18n.t('sandbox.cancel')}</span>
        </button>
        <button type="submit" className="lab-button lab-export" disabled={!valid}>
          <span className="insights-label">{i18n.t('sandbox.applyNumbers')}</span>
        </button>
      </div>
    </form>
  )
}

export function GuidedNumbers({ profile, lesson, personalized, apply, restore }: Props) {
  const i18n = useMessages()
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
          <svg className="size-4" viewBox="0 0 18 18" aria-hidden="true">
            <path d="m3 11 9.5-9.5 4 4L7 15l-5 1zM10.5 3.5l4 4"/>
          </svg>
          <span className="insights-label">{personalized ? i18n.t('sandbox.editMyNumbers') : i18n.t('sandbox.useMyNumbers')}</span>
        </button>
        {personalized && !open && <button type="button" className="guide-link" onClick={() => {
          restore()
          trigger.current?.focus()
        }}><span className="insights-label">{i18n.t('sandbox.resetExample')}</span></button>}
      </div>
      <div id={id} ref={form}>
        {open && <NumbersForm profile={profile} lesson={lesson} cancel={finish}
          apply={next => { apply(next); finish(); }} />}
      </div>
    </div>
  )
}
