export function formatLeverageX100(levX100: number | null | undefined): string {
  if (levX100 == null || !Number.isFinite(levX100) || levX100 <= 0) return '—'
  const val = levX100 / 100
  return val >= 100 ? `${val.toFixed(0)}×` : `${val.toFixed(val < 10 ? 2 : 1)}×`
}

export function formatDurationCompact(seconds: number | null | undefined): string {
  if (seconds == null || !Number.isFinite(seconds) || seconds < 0) return '—'
  const total = Math.floor(seconds)
  if (total < 60) return `${String(total)}s`
  const days = Math.floor(total / 86_400)
  const hours = Math.floor((total % 86_400) / 3_600)
  const mins = Math.floor((total % 3_600) / 60)
  if (days > 0) return hours > 0 ? `${String(days)}d ${String(hours)}h` : `${String(days)}d`
  if (hours > 0) return mins > 0 ? `${String(hours)}h ${String(mins)}m` : `${String(hours)}h`
  return `${String(mins)}m`
}
