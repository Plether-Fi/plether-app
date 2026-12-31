import { formatScaledValue } from '../math'
import type { MacroCatalyst } from '../types'

// Publications from before the numeric series fields were added contain only
// formatted values. Accept a legacy number only if the publisher round-trips it.
export function legacyValue(text: string | null, catalyst: Pick<MacroCatalyst, 'decimalScale' | 'unitShort' | 'valueDisplayMode'>) {
  if (!text?.endsWith(catalyst.unitShort)) return null
  const raw = text.slice(0, -catalyst.unitShort.length).replace('−', '-').replaceAll(',', '')
  const value = Math.round(Number(raw) * 10 ** catalyst.decimalScale)
  return formatScaledValue(value, catalyst) === text ? value : null
}
