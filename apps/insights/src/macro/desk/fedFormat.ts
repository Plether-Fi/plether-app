import { policyRate, rateChange } from './policyFormat'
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

export function target(r: FomcReport, previous = false) {
  const lower = previous ? r.previousLower : r.lower
  return (lower / 100).toFixed(2) + '–' + policyRate(previous ? r.previousUpper : r.headline)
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

export function dotLevel(thousandths: number) {
  return (thousandths / 1000).toFixed(3) + '%'
}
