import { shortAddress } from './format'

export function eventBadgeClass(eventName: string): string {
  const lower = eventName.toLowerCase()
  if (
    lower.includes('liquidat') ||
    lower.includes('seized') ||
    lower.includes('failed') ||
    lower.includes('burned') ||
    lower.includes('cancelled')
  ) {
    return 'border-brand-orange/45 bg-brand-orange/15 text-brand-orange'
  }
  if (
    lower.includes('opened') ||
    lower.includes('executed') ||
    lower.includes('minted') ||
    lower.includes('triggered') ||
    lower.includes('rebate') ||
    lower.includes('deposit') ||
    lower.includes('inflow')
  ) {
    return 'border-positive/40 bg-positive/10 text-positive'
  }
  if (
    lower.includes('frozen') ||
    lower.includes('expired') ||
    lower.includes('redeem') ||
    lower.includes('updated') ||
    lower.includes('carry') ||
    lower.includes('unlocked') ||
    lower.includes('reserved')
  ) {
    return 'border-brand-yellow/40 bg-brand-yellow/10 text-brand-yellow'
  }
  return 'border-brand-border/35 bg-app-bg text-content-primary'
}

export function summarizeEventPayload(data: Record<string, unknown>): string {
  const entries = Object.entries(data).slice(0, 4)
  if (entries.length === 0) return '—'
  return entries
    .map(([k, v]) => {
      const rendered =
        typeof v === 'string'
          ? v.length > 26 && v.startsWith('0x')
            ? shortAddress(v)
            : v.length > 26
              ? `${v.slice(0, 12)}…${v.slice(-6)}`
              : v
          : typeof v === 'number' || typeof v === 'boolean'
            ? String(v)
            : v == null
              ? 'null'
              : '{…}'
      return `${k}=${rendered}`
    })
    .join(' · ')
}
