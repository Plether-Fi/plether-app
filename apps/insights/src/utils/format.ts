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

function formatWhole(value: bigint): string {
  return new Intl.NumberFormat('en-US', { maximumFractionDigits: 0 }).format(value)
}

export function formatAssets(value: string | null | undefined): string {
  if (value == null) return '—'
  const units = parseUnits(value)
  if (units == null) return '—'

  const negative = units < 0n
  const absolute = negative ? -units : units
  const divisor = 10n ** BigInt(ASSET_DECIMALS - 2)
  const rounded = (absolute + divisor / 2n) / divisor
  const scale = 100n
  const whole = rounded / scale
  const fraction = rounded % scale
  const fractionText = `.${fraction.toString().padStart(2, '0')}`
  return `${negative ? '-' : ''}${formatWhole(whole)}${fractionText} USDG`
}

// Signed settlement amounts must not turn a nonzero gain or loss into ±0.00.
function formatSignedAmount(value: string | null | undefined, compact: boolean): string {
  const units = value == null ? null : parseUnits(value)
  if (units == null) return '—'
  const magnitude = units < 0n ? -units : units
  const sign = units < 0n ? '-' : units > 0n ? '+' : ''
  if (magnitude > 0n && magnitude < 10_000n) {
    return sign + '0.' + magnitude.toString().padStart(ASSET_DECIMALS, '0').replace(/0+$/, '') + ' USDG'
  }
  return sign + (compact ? formatCompactAssets : formatAssets)(String(magnitude))
}

export function formatSignedAssets(value: string | null | undefined): string {
  return formatSignedAmount(value, false)
}

export function formatCompactAssets(value: string | null | undefined): string {
  if (value == null) return '—'
  const units = parseUnits(value)
  if (units == null) return '—'
  const absolute = units < 0n ? -units : units
  const thresholds = [
    { units: 1_000_000_000_000_000n, suffix: 'B' },
    { units: 1_000_000_000_000n, suffix: 'M' },
    { units: 1_000_000_000n, suffix: 'K' },
  ]
  const threshold = thresholds.find((item) => absolute >= item.units)
  if (!threshold) return formatAssets(value)

  const hundredths = (absolute * 100n + threshold.units / 2n) / threshold.units
  const sign = units < 0n ? '-' : ''
  const whole = hundredths / 100n
  const fraction = hundredths % 100n
  return `${sign}${whole.toString()}.${fraction.toString().padStart(2, '0')}${threshold.suffix} USDG`
}

export function formatSignedCompactAssets(value: string | null | undefined): string {
  return formatSignedAmount(value, true)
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

export function formatCountdown(target: string, now: number): string {
  const targetTime = new Date(target).getTime()
  const remaining = Number.isFinite(targetTime) ? Math.max(0, targetTime - now) : 0
  const seconds = Math.floor(remaining / 1_000)
  const days = Math.floor(seconds / 86_400)
  const hours = Math.floor((seconds % 86_400) / 3_600)
  const minutes = Math.floor((seconds % 3_600) / 60)
  const finalSeconds = seconds % 60
  return `${String(days)}d ${hours.toString().padStart(2, '0')}h ${minutes.toString().padStart(2, '0')}m ${finalSeconds.toString().padStart(2, '0')}s`
}

export function formatPrice(value: string | null | undefined): string {
  if (!value) return '—'
  const trimmed = value.trim()
  if (/^\d+$/.test(trimmed)) {
    const raw = BigInt(trimmed)
    if (raw > 0n && raw < PLXY_PRICE_CAP) {
      const display = Number(PLXY_PRICE_CAP - raw) / 10 ** PERPS_PRICE_DECIMALS
      return display.toLocaleString('en-US', { minimumFractionDigits: 4, maximumFractionDigits: 5 })
    }
  }
  const parsed = Number(trimmed)
  if (!Number.isFinite(parsed)) return value
  return parsed.toLocaleString('en-US', { minimumFractionDigits: 2, maximumFractionDigits: 5 })
}
