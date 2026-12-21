import { type FocusEvent, type FocusEventHandler, useState } from 'react'
import { formatQuantityInput, unformatQuantityInput } from '../utils/quantityInput'

interface UseQuantityInputFormatOptions<TValue> {
  enabled?: boolean
  value: TValue
  disabled?: boolean
  onFocus?: FocusEventHandler<HTMLInputElement>
  onBlur?: FocusEventHandler<HTMLInputElement>
}

export function useQuantityInputFormat<TValue>({
  enabled = true,
  value,
  disabled,
  onFocus,
  onBlur,
}: UseQuantityInputFormatOptions<TValue>) {
  const [isFocused, setIsFocused] = useState(false)
  const isSelected = isFocused && !disabled

  const displayValue = enabled && typeof value === 'string'
    ? (isSelected ? unformatQuantityInput(value) : formatQuantityInput(value))
    : value

  const handleFocus: FocusEventHandler<HTMLInputElement> | undefined = enabled
    ? (event: FocusEvent<HTMLInputElement>) => {
        setIsFocused(true)
        onFocus?.(event)
      }
    : onFocus

  const handleBlur: FocusEventHandler<HTMLInputElement> | undefined = enabled
    ? (event: FocusEvent<HTMLInputElement>) => {
        setIsFocused(false)
        onBlur?.(event)
      }
    : onBlur

  return {
    displayValue,
    handleFocus,
    handleBlur,
  }
}
