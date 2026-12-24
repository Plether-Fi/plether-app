// ECB observations are foreign currency units per euro. EUR itself is always 1.
export const indexCurrencies = ['EUR', 'JPY', 'GBP', 'CAD', 'SEK', 'CHF'] as const
export const currencies = [...indexCurrencies, 'USD', 'AUD', 'BRL', 'CNY', 'DKK', 'HKD', 'INR', 'MXN', 'NOK', 'NZD', 'PLN', 'SGD'] as const
export type Currency = typeof currencies[number]
export type IndexCurrency = typeof indexCurrencies[number]
export type ReferenceDay = { date: string } & Record<Exclude<Currency, 'EUR'>, string>

export const referencePath = '/hedge-data/ecb.json'
export const ecbPage = 'https://www.ecb.europa.eu/stats/policy_and_exchange_rates/euro_reference_exchange_rates/html/index.en.html'
export const dayMs = 86_400_000

function isDay(row: unknown): row is ReferenceDay {
  if (!row || typeof row !== 'object') return false
  const fields = row as Record<string, unknown>
  const date = fields.date
  if (typeof date !== 'string' || !/^\d{4}-\d{2}-\d{2}$/.test(date) ||
      !Number.isFinite(Date.parse(date)) || new Date(date).toISOString().slice(0, 10) !== date) return false
  return currencies.every(code => {
    if (code === 'EUR') return true
    const rate = fields[code]
    return typeof rate === 'string' && /^\d{1,5}(?:\.\d{1,8})?$/.test(rate) && Number(rate) > 0
  })
}

// Refuse a partial, malformed or out-of-order series instead of backfilling FX
// quotes or silently presenting a short interval as a one-year comparison.
export function readReferenceDays(input: unknown): ReferenceDay[] {
  if (!Array.isArray(input) || input.length < 240 || input.length > 300 || !input.every(isDay)) {
    throw new Error('Incomplete ECB reference rates')
  }
  for (let i = 1; i < input.length; i++) {
    const gap = Date.parse(input[i].date) - Date.parse(input[i - 1].date)
    if (gap <= 0 || gap > 7 * dayMs) throw new Error('Unexpected gap in ECB reference dates')
  }
  const last = Date.parse(input[input.length - 1].date)
  if (last > Date.now() || last - Date.parse(input[0].date) < 365 * dayMs) {
    throw new Error('Invalid ECB reference window')
  }
  return input
}
