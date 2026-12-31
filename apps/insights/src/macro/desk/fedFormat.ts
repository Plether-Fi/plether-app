import { englishMessages } from '../../i18n/macro'
import type { Dissent, FomcReport } from '../fomc'
import type { ReleaseReport } from '../report'

export interface Meeting {
  report: FomcReport
  slug: string
}

export function asDecision(report?: ReleaseReport) {
  return report?.kind === 'fomc' ? report : undefined
}

export function voteTally({ vote }: FomcReport, i18n = englishMessages) {
  return i18n.number(vote.inFavor) + '–' + i18n.number(vote.dissenters.length)
}

export function target(r: FomcReport, previous = false, i18n = englishMessages) {
  const lower = previous ? r.previousLower : r.lower
  return i18n.decimal(lower / 100, 2) + '–' + i18n.policyRate(previous ? r.previousUpper : r.headline)
}

export function preference(d: Dissent, i18n = englishMessages) {
  return i18n.rateChange(d.preferredChangeBp) + (d.reason === 'guidance' ? i18n.t('macro.opposedGuidance') : '')
}

export function dissentGroups(r: FomcReport, i18n = englishMessages) {
  const groups = new Map<string, string[]>()
  for (const d of r.vote.dissenters) {
    const key = preference(d, i18n)
    const group = groups.get(key) ?? []
    group.push(d.name)
    groups.set(key, group)
  }
  return [...groups]
}

export function dotLevel(thousandths: number, i18n = englishMessages) {
  return i18n.pct(thousandths / 1000, 3)
}
