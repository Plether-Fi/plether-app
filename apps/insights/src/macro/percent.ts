// Preserve the direction of sub-precision PLXY moves on charts, cards and in prose.
export function percent(n: number, digits = 3, signed = false) {
  const sign = !signed || n === 0 ? '' : n < 0 ? '−' : '+'
  const value = Math.abs(n)
  const unit = 10 ** -digits
  return sign + (value > 0 && value < unit / 2 ? '<' + unit.toFixed(digits) : value.toFixed(digits)) + '%'
}
