import type { MacroCatalystKey } from '../types'
import type { RiskSettings, TimeWindow } from './analysis'

export const LIMITS = [0.05, 0.1, 0.15, 0.2, 0.25, 0.3, 0.5]
export const SCAN_ENDS = [15, 60]
export const CHECKPOINTS = [1, 5, 15, 30, 60, 90]

export function readWindow(params: URLSearchParams, ends: number[], defaultStart: number, replay = false): TimeWindow {
  const endParam = Number(params.get(replay ? 'until' : 'end'))
  const end = ends.includes(endParam) ? endParam : ends[replay ? ends.length - 1 : 0]
  const startParam = Number(params.get(replay ? 'from' : 'start') ?? defaultStart)
  const start = Number.isInteger(startParam) && startParam >= 0 && startParam < end ? startParam : 0
  return { start, end }
}

export function readRisk(params: URLSearchParams): RiskSettings {
  const limit = Number(params.get('limit'))
  return {
    ...readWindow(params, SCAN_ENDS, 0),
    limit: LIMITS.includes(limit) ? limit : 0.15,
    side: params.get('side') === 'short' ? 'short' : 'long',
  }
}

export function scannerLink(key: MacroCatalystKey, settings: RiskSettings, inspect = false, replay?: string) {
  const params = new URLSearchParams({
    series: key, side: settings.side, start: String(settings.start), end: String(settings.end),
    limit: settings.limit.toFixed(2),
  })
  if (inspect) params.set('scan', '1')
  if (replay) {
    params.set('replay', replay)
    params.set('from', String(settings.start))
    params.set('until', String(settings.end))
    params.set('replayBase', 'start')
  }
  return (inspect ? '/macro?' : '/macro/risk-scanner?') + params.toString()
}

export function seriesLink(key: MacroCatalystKey, replay?: string) {
  const params = new URLSearchParams({ series: key, group: 'all' })
  if (replay) params.set('replay', replay)
  return '/macro?' + params.toString()
}

export type ParamChanges = Record<string, string | number | null>

export function changeParams(current: URLSearchParams, changes: ParamChanges) {
  const next = new URLSearchParams(current)
  for (const [key, value] of Object.entries(changes)) {
    if (value == null) next.delete(key)
    else next.set(key, String(value))
  }
  return next
}
