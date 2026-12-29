export const record = (value: unknown) => !!value && typeof value === 'object' && !Array.isArray(value)
export const text = (value: unknown) => typeof value === 'string' && value.trim().length > 0
export const whole = (value: number, min = 0, max = 10000) => Number.isSafeInteger(value) && value >= min && value <= max
export const date = (value: string) => typeof value === 'string' && /^\d{4}-\d\d-\d\d$/.test(value) &&
  Number.isFinite(Date.parse(value)) && new Date(value).toISOString().slice(0, 10) === value
export const instant = (value: string) => typeof value === 'string' && date(value.slice(0, 10)) &&
  /^\d{4}-\d\d-\d\dT\d\d:\d\d:\d\d(?:\.\d{3})?Z$/.test(value) && Number.isFinite(Date.parse(value))
