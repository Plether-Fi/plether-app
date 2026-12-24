export const PERPS_CANDLE_PAGE_BUCKETS = 500
export const PERPS_CANDLE_CURRENT_POLL_INTERVAL_MS = 5_000
export const PERPS_CANDLE_CURRENT_FRESHNESS_SLO_MS = 10_000

// Leave explicit overloads to normal polling backoff. An immediate Query
// retry would undo the Worker's decision to stop origin work.
export function retryChartReadOnce(failureCount: number, error: unknown): boolean {
  if (failureCount > 0) return false
  if (typeof error !== 'object' || error === null) return true
  if ('name' in error && error.name === 'AbortError') return false
  if (!('status' in error) || typeof error.status !== 'number') return true
  return error.status !== 503 && (error.status < 400 || error.status >= 500)
}
