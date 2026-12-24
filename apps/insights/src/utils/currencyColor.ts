// The basket, its components and their individual feeds share the same legend.
const palette: Record<string, string> = {
  'EUR/USD': 'var(--color-chart-amber)',
  'JPY/USD': 'var(--color-chart-blue)',
  'GBP/USD': 'var(--color-chart-mint)',
  'CAD/USD': 'var(--color-chart-gold)',
  'SEK/USD': 'var(--color-chart-violet)',
  'CHF/USD': 'var(--color-chart-rose)',
}
const fallback = Object.values(palette)

export function currencyColor(symbol: string, index = 0): string {
  return palette[symbol] ?? fallback[index % fallback.length]
}
