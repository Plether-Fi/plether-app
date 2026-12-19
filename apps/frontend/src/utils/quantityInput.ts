const PLAIN_QUANTITY_PATTERN = /^(-?)(\d*)(?:\.(\d*))?$/
const COMMA_GROUPED_QUANTITY_PATTERN = /^(-?)(\d{1,3}(?:,\d{3})+)(?:\.(\d*))?$/
const SPACE_GROUPED_QUANTITY_PATTERN = /^(-?)(\d{1,3}(?:[ \u00A0\u202F]\d{3})+)(?:\.(\d*))?$/

function insertCommas(digits: string): string {
  if (digits.length <= 3) return digits
  const firstGroupLength = digits.length % 3 || 3
  let formatted = digits.slice(0, firstGroupLength)
  for (let index = firstGroupLength; index < digits.length; index += 3) {
    formatted += `,${digits.slice(index, index + 3)}`
  }
  return formatted
}

function matchGroupedQuantity(value: string): {
  sign: string
  integerDigits: string
  fraction: string | undefined
} | null {
  const trimmed = value.trim()
  if (!trimmed) return null

  const commaMatch = COMMA_GROUPED_QUANTITY_PATTERN.exec(trimmed)
  if (commaMatch) {
    const [, sign = '', groupedInteger = '', fraction] = commaMatch
    return {
      sign,
      integerDigits: groupedInteger.replaceAll(',', ''),
      fraction,
    }
  }

  const spaceMatch = SPACE_GROUPED_QUANTITY_PATTERN.exec(trimmed)
  if (spaceMatch) {
    const [, sign = '', groupedInteger = '', fraction] = spaceMatch
    return {
      sign,
      integerDigits: groupedInteger.replaceAll(/[ \u00A0\u202F]/g, ''),
      fraction,
    }
  }

  return null
}

/**
 * Strip valid thousands separators (commas or spaces) from a quantity input value
 * for editing or parsing while leaving non-numeric or ambiguous values untouched.
 */
export function unformatQuantityInput(value: string): string {
  const grouped = matchGroupedQuantity(value)
  if (!grouped) return value
  return `${grouped.sign}${grouped.integerDigits}${grouped.fraction !== undefined ? `.${grouped.fraction}` : ''}`
}

/**
 * Format a numeric quantity input value with comma thousands separators while
 * preserving exact decimal precision, trailing zeros, and leading/trailing dots.
 * Non-numeric or incomplete values without digits are returned unchanged.
 */
export function formatQuantityInput(value: string): string {
  const trimmed = value.trim()
  if (!trimmed) return value

  const grouped = matchGroupedQuantity(trimmed)
  let sign: string
  let integerDigits: string
  let fraction: string | undefined

  if (grouped) {
    sign = grouped.sign
    integerDigits = grouped.integerDigits
    fraction = grouped.fraction
  } else {
    const plainMatch = PLAIN_QUANTITY_PATTERN.exec(trimmed)
    if (!plainMatch) return value
    const [, matchedSign = '', matchedInteger = '', matchedFraction] = plainMatch
    if (!matchedInteger && !matchedFraction) return value
    sign = matchedSign
    integerDigits = matchedInteger
    fraction = matchedFraction
  }

  const normalizedInteger = integerDigits ? integerDigits.replace(/^0+(?=\d)/, '') : ''
  const formattedInteger = insertCommas(normalizedInteger)
  return `${sign}${formattedInteger}${fraction !== undefined ? `.${fraction}` : ''}`
}
