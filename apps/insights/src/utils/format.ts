const ASSET_DECIMALS = 6
const PERPS_PRICE_DECIMALS = 8
const PLXY_PRICE_CAP = 200_000_000n
const ADDRESS_PATTERN = /^0x[a-fA-F0-9]{40}$/
const TX_HASH_PATTERN = /^0x[a-fA-F0-9]{64}$/
const X_USERNAME_PATTERN = /^[A-Za-z0-9_]{1,15}$/

export function parseUnits(value: string): bigint | null {
  if (!/^-?\d+$/.test(value)) return null
  try {
    return BigInt(value)
  } catch {
    return null
  }
}

const compactScales = [
  { units: 1_000_000_000_000_000n, suffix: 'B' },
  { units: 1_000_000_000_000n, suffix: 'M' },
  { units: 1_000_000_000n, suffix: 'K' },
] as const

// Keep rounding identical for the browser, share cards and English-only exports.
export function assetParts(value: string | null | undefined, signed: boolean, compact: boolean) {
  const units = value == null ? null : parseUnits(value)
  if (units == null) return null
  const magnitude = units < 0n ? -units : units
  const sign = units < 0n ? '-' : signed && units > 0n ? '+' : ''
  // Signed settlement amounts must not turn a nonzero gain or loss into ±0.00.
  if (signed && magnitude > 0n && magnitude < 10_000n) {
    const fraction = magnitude.toString().padStart(ASSET_DECIMALS, '0').replace(/0+$/, '')
    return { sign, whole: 0n, fraction, suffix: '' }
  }
  const threshold = compact ? compactScales.find(item => magnitude >= item.units) : undefined
  const scale = threshold?.units ?? 1_000_000n
  const hundredths = (magnitude * 100n + scale / 2n) / scale
  return {
    sign,
    whole: hundredths / 100n,
    fraction: (hundredths % 100n).toString().padStart(2, '0'),
    suffix: threshold?.suffix ?? '',
  }
}

const wholeFormat = new Intl.NumberFormat('en-US', { maximumFractionDigits: 0 })

function englishAssets(value: string | null | undefined, signed: boolean, compact: boolean): string {
  const parts = assetParts(value, signed, compact)
  if (!parts) return '—'
  const { sign, whole, fraction, suffix } = parts
  return `${sign}${suffix ? whole.toString() : wholeFormat.format(whole)}.${fraction}${suffix} USDG`
}

export function formatAssets(value: string | null | undefined): string {
  return englishAssets(value, false, false)
}

export function formatSignedAssets(value: string | null | undefined): string {
  return englishAssets(value, true, false)
}

export function formatCompactAssets(value: string | null | undefined): string {
  return englishAssets(value, false, true)
}

export function formatSignedCompactAssets(value: string | null | undefined): string {
  return englishAssets(value, true, true)
}

export function formatRoi(roiBps: number | null | undefined): string {
  if (roiBps == null || !Number.isFinite(roiBps)) return '—'
  const percent = roiBps / 100
  const sign = percent > 0 ? '+' : ''
  return `${sign}${percent.toFixed(2)}%`
}

export function shortAddress(address: string): string {
  if (address.length < 12) return address
  return `${address.slice(0, 6)}…${address.slice(-4)}`
}

export function isWalletAddress(value: string): boolean {
  return ADDRESS_PATTERN.test(value.trim())
}

export function isTxHash(value: string): boolean {
  return TX_HASH_PATTERN.test(value.trim())
}

export function xProfileUrl(value: string | null | undefined): string | null {
  if (!value) return null
  const username = value.trim().replace(/^@/, '')
  if (!X_USERNAME_PATTERN.test(username)) return null
  return `https://x.com/${username}`
}

export function formatUtc(value: string | null | undefined): string {
  if (!value) return 'Not available'
  const date = new Date(value)
  if (Number.isNaN(date.getTime())) return 'Not available'
  return new Intl.DateTimeFormat('en-GB', {
    day: 'numeric',
    month: 'short',
    year: 'numeric',
    hour: '2-digit',
    minute: '2-digit',
    timeZone: 'UTC',
    timeZoneName: 'short',
  }).format(date)
}

export function formatUtcWithSeconds(value: string | null | undefined): string {
  if (!value) return 'Not available'
  const date = new Date(value)
  if (Number.isNaN(date.getTime())) return 'Not available'
  return new Intl.DateTimeFormat('en-GB', {
    day: 'numeric',
    month: 'short',
    year: 'numeric',
    hour: '2-digit',
    minute: '2-digit',
    second: '2-digit',
    timeZone: 'UTC',
    timeZoneName: 'short',
  }).format(date)
}

export function formatTimeSecondsUtc(value: string | null | undefined): string {
  if (!value) return '—'
  const date = new Date(value)
  if (Number.isNaN(date.getTime())) return '—'
  return new Intl.DateTimeFormat('en-GB', {
    hour: '2-digit',
    minute: '2-digit',
    second: '2-digit',
    timeZone: 'UTC',
  }).format(date)
}

export function formatTimeAgo(value: string | null | undefined, nowMs = Date.now()): string {
  if (!value) return '—'
  const ts = new Date(value).getTime()
  if (Number.isNaN(ts)) return '—'
  const diffSeconds = Math.max(0, Math.floor((nowMs - ts) / 1_000))
  if (diffSeconds < 5) return 'just now'
  if (diffSeconds < 60) return `${String(diffSeconds)}s ago`
  const diffMinutes = Math.floor(diffSeconds / 60)
  if (diffMinutes < 60) return `${String(diffMinutes)}m ago`
  const diffHours = Math.floor(diffMinutes / 60)
  if (diffHours < 24) return `${String(diffHours)}h ago`
  const diffDays = Math.floor(diffHours / 24)
  if (diffDays < 30) return `${String(diffDays)}d ago`
  return new Intl.DateTimeFormat('en-GB', {
    day: 'numeric',
    month: 'short',
    timeZone: 'UTC',
  }).format(new Date(ts))
}

export function countdownParts(target: string, now: number) {
  const targetTime = new Date(target).getTime()
  const remaining = Number.isFinite(targetTime) ? Math.max(0, targetTime - now) : 0
  const seconds = Math.floor(remaining / 1_000)
  const days = Math.floor(seconds / 86_400)
  const hours = Math.floor((seconds % 86_400) / 3_600)
  const minutes = Math.floor((seconds % 3_600) / 60)
  const finalSeconds = seconds % 60
  return { days, hours, minutes, finalSeconds }
}

export function formatCountdown(target: string, now: number): string {
  const { days, hours, minutes, finalSeconds } = countdownParts(target, now)
  return `${String(days)}d ${hours.toString().padStart(2, '0')}h ${minutes.toString().padStart(2, '0')}m ${finalSeconds.toString().padStart(2, '0')}s`
}

export function formatPrice(
  value: string | null | undefined,
  format = (n: number, options: Intl.NumberFormatOptions) => n.toLocaleString('en-US', options),
): string {
  if (!value) return '—'
  const trimmed = value.trim()
  if (/^\d+$/.test(trimmed)) {
    const raw = BigInt(trimmed)
    if (raw > 0n && raw < PLXY_PRICE_CAP) {
      const display = Number(PLXY_PRICE_CAP - raw) / 10 ** PERPS_PRICE_DECIMALS
      return format(display, { minimumFractionDigits: 4, maximumFractionDigits: 5 })
    }
  }
  const parsed = Number(trimmed)
  if (!Number.isFinite(parsed)) return value
  return format(parsed, { minimumFractionDigits: 2, maximumFractionDigits: 5 })
}
