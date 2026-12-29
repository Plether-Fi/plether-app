import type { Dissent, FomcReport } from '../fomc'
import type { ReleaseReport } from '../report'

export interface Meeting {
  report: FomcReport
  slug: string
}

export function asDecision(report?: ReleaseReport) {
  return report?.kind === 'fomc' ? report : undefined
}

export function voteTally({ vote }: FomcReport) {
  return String(vote.inFavor) + '–' + String(vote.dissenters.length)
}

export function policyRate(bp: number) {
  return (bp / 100).toFixed(2) + '%'
}

export function target(r: FomcReport, previous = false) {
  const lower = previous ? r.previousLower : r.lower
  return (lower / 100).toFixed(2) + '–' + policyRate(previous ? r.previousUpper : r.headline)
}

export function rateChange(bp: number) {
  return bp === 0 ? 'Hold' : (bp > 0 ? '+' : '−') + String(Math.abs(bp)) + ' bp'
}

export function preference(d: Dissent) {
  return rateChange(d.preferredChangeBp) + (d.reason === 'guidance' ? ' · Opposed guidance' : '')
}

export function dissentGroups(r: FomcReport) {
  const groups = new Map<string, string[]>()
  for (const d of r.vote.dissenters) {
    const key = preference(d)
    const group = groups.get(key) ?? []
    group.push(d.name)
    groups.set(key, group)
  }
  return [...groups]
}

export function forecastRate(tenths: number) {
  return (tenths / 10).toFixed(1).replace('-', '−') + '%'
}

export function forecastChange(a: number, b: number) {
  const delta = b - a
  return (delta > 0 ? '+' : '') + (delta / 10).toFixed(1).replace('-', '−') + ' pp'
}

export function dotLevel(thousandths: number) {
  return (thousandths / 1000).toFixed(3) + '%'
}
