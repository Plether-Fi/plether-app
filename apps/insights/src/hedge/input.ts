import { dollar } from './basket'
import type { Locale } from '../i18n'

// Only complete, validated syntax enters the model as ASCII. Carry unfinished
// edits with their original separators, even if a different tab remounts the field.
export interface Draft {
  text: string
  locale: Locale
}
export type InputValue = string | Draft
export type FieldKind = 'amount' | 'customers' | 'quote' | 'percent'

function symbols(locale: string) {
  const format = new Intl.NumberFormat(locale, { useGrouping: true })
  const parts = format.formatToParts(12345.6)
  return {
    decimal: parts.find(p => p.type === 'decimal')?.value ?? '.',
    group: parts.find(p => p.type === 'group')?.value ?? ',',
    digits: Array.from({ length: 10 }, (_, n) => format.format(n)),
  }
}

const cache = new Map<string, ReturnType<typeof symbols>>()
function alphabet(locale: string) {
  let result = cache.get(locale)
  if (!result) {
    result = symbols(locale)
    cache.set(locale, result)
  }
  return result
}

export function parseInput(text: string, kind: FieldKind, locale: string): string | null {
  const { decimal, group, digits } = alphabet(locale)
  let raw = text.trim()
  if (!raw || raw.length > 32) return null
  if (digits[0] !== '0') raw = raw.replace(/\p{Nd}/gu, d => (digits.includes(d) ? String(digits.indexOf(d)) : d))
  let sign = ''
  if (kind === 'percent' || kind === 'quote') {
    // Preserve the English keypad shortcut. These fields have no grouping
    // and accept a comma shortcut only where it cannot denote thousands.
    if (decimal === '.' && /^[+\-−]?\d*,(?:\d{1,2}|\d{4,6})$/.test(raw)) raw = raw.replace(',', '.')
    if (kind === 'percent' && /^[+\-−]/.test(raw)) {
      sign = raw.startsWith('+') ? '+' : '-'
      raw = raw.slice(1)
    }
  }
  const parts = raw.split(decimal)
  const whole = parts[0]
  const fraction = parts.at(1)
  const places = kind === 'quote' ? 6 : kind === 'customers' ? 0 : 2
  if (parts.length > 2 || (fraction !== undefined && (!/^\d+$/.test(fraction) || fraction.length > places))) return null

  let integer = whole
  if (kind === 'amount' || kind === 'customers') {
    // French keyboards and pasted amounts also use a regular or nonbreaking
    // space for the narrow nonbreaking separator. Still require full groups.
    const groups = group.trim() === '' ? whole.split(/[ \u00a0\u202f]/) : whole.split(group)
    if (groups.length > 1 && (!/^[1-9]\d{0,2}$/.test(groups[0]) || groups.slice(1).some(part => !/^\d{3}$/.test(part))))
      return null
    integer = groups.join('')
  } else if (integer === '' && fraction !== undefined) integer = '0'
  const limit = { amount: 12, customers: 9, quote: 1, percent: 3 }[kind]
  if (!/^\d+$/.test(integer) || integer.length > limit) return null
  return sign + integer.replace(/^0+(?=\d)/, '') + (fraction === undefined ? '' : '.' + fraction)
}

export function formatInput(value: InputValue, locale = 'en', groupThousands = true): string {
  if (typeof value !== 'string') return value.text
  const { digits, decimal, group } = alphabet(locale)
  const parts = value.split('.')
  const integer = parts[0]
  const fraction = parts.at(1)
  const whole = groupThousands ? integer.replace(/\B(?=(\d{3})+(?!\d))/g, group) : integer
  return (whole + (fraction === undefined ? '' : decimal + fraction)).replace(/\d/g, d => digits[Number(d)])
}

export function parseAmount(text: InputValue, locale = 'en', allowZero = false): bigint | null {
  const cleaned = typeof text === 'string' && parseInput(text, 'amount', locale)
  if (!cleaned) return null
  const [whole, fraction = ''] = cleaned.split('.')
  const amount = BigInt(whole) * dollar + BigInt(fraction.padEnd(6, '0'))
  return allowZero || amount > 0n ? amount : null
}
