import { createHash } from 'node:crypto'
import { pairKey, validSummaryTime, type MacroSummary } from './summary.ts'
import type { SummaryFacts } from './summaryFacts.ts'
import type { MacroCatalystKey } from './types.ts'
import type { MacroValidationIssue } from './validation.ts'

export interface SummaryDraft {
  basis: string
  template: string
  model: string
  generatedAt: string
}

export interface SummaryArchive {
  schemaVersion: 1
  entries: Record<string, SummaryDraft>
}

export function summaryBasis(inputs: SummaryFacts[]) {
  return createHash('sha256').update(inputs.map(f => f.digest).join('|')).digest('hex')
}

const slot = /\{(?:(a|b)\.)?([a-zA-Z][\w]*)\}/g

// The model supplies prose and keys only. Values, signs, units, dates and
// source links come from the release. Reject a draft instead of repairing it.
export function renderDraft(draft: SummaryDraft, inputs: SummaryFacts[], asOf: string): MacroSummary {
  const { template, model, generatedAt, basis } = draft
  if (inputs.length < 1 || inputs.length > 2 || inputs.some((source, i) =>
    source.catalyst !== inputs[0].catalyst || (i && Date.parse(source.publishedAt) <= Date.parse(inputs[0].publishedAt)))) {
    throw new Error('Expected one release or two distinct chronological releases from the same series.')
  }
  if (basis !== summaryBasis(inputs)) throw new Error('Source revision changed.')
  if (typeof model !== 'string' || !/^[\w. ()-]{1,80}$/.test(model) || !model.trim() ||
      !validSummaryTime(generatedAt) ||
      !(Date.parse(generatedAt) <= Date.parse(asOf) && Date.parse(generatedAt) >= Date.parse(inputs[inputs.length - 1].publishedAt))) {
    throw new Error('Invalid model or generation date.')
  }
  if (typeof template !== 'string' || template.length > 450 || template !== template.trim() ||
      /[\p{N}{}<>[\]$%:;=#@\r\n]|https?|www\.|\b(?:PLXY|trade signal|buy|sell|minutes|conference|consensus|FedWatch|guarantees?)\b/iu.test(template.replace(slot, ''))) {
    throw new Error('Use plain release-only prose and insert numbers via fact keys.')
  }
  const used = inputs.map(() => new Set<string>())
  const pair = inputs.length === 2
  const text = template.replace(slot, (_, side: string | undefined, key: string) => {
    const index = side === 'b' ? 1 : 0
    const values = inputs.at(index)?.values
    if (pair !== !!side || !values || !Object.hasOwn(values, key) || (pair && key.startsWith('prior_'))) {
      throw new Error('Unknown or mis-scoped fact ' + key)
    }
    used[index].add(key)
    return values[key]
  })
  if (text.length < 35 || text.length > (pair ? 330 : 420) || !text.endsWith('.') ||
      used.some(keys => !keys.has(pair ? 'date' : 'headline') ||
        ![...keys].some(key => !/^(?:date|year\d{4}|priorMonth)$/.test(key) && (pair || !['headline', 'level'].includes(key))))) {
    throw new Error('Include the headline and supporting facts, or each date with its own facts.')
  }
  const allKeys = new Set(used.flatMap(keys => [...keys]))
  for (const key of allKeys) {
    const year = /(\d{4})$/.exec(key)?.[1]
    if (year && !allKeys.has('year' + year)) throw new Error('Name each projection year.')
    if (key.startsWith('prior_') && !allKeys.has(key.slice(6))) throw new Error('Include the matching current projection.')
  }
  const sources = inputs.map(({ slug, revision, publishedAt }, i) => ({
    slug, revision, publishedAt,
    projections: [...used[i]].some(key => /\d{4}$/.test(key)),
    priorRelease: ['priorFirst', 'priorRevised', 'priorDemand', 'priorTrade', 'priorSpending', 'revisedSpending'].some(key => used[i].has(key)),
    priorProjections: [...used[i]].some(key => key.startsWith('prior_')),
  }))
  return { text, sources, model, generatedAt }
}

export function isSummaryArchive(raw: unknown): raw is SummaryArchive {
  if (!raw || typeof raw !== 'object' || !('schemaVersion' in raw) || raw.schemaVersion !== 1 || !('entries' in raw)) return false
  return !!raw.entries && typeof raw.entries === 'object' && !Array.isArray(raw.entries)
}

export function compileSummaries(archive: unknown, facts: Map<string, SummaryFacts>,
  asOf: string, issues: MacroValidationIssue[]) {
  const releases = new Map<string, MacroSummary>()
  const comparisons = new Map<MacroCatalystKey, Record<string, MacroSummary>>()
  if (archive !== undefined) {
    if (!isSummaryArchive(archive)) {
      throw new Error('Invalid Macro summary archive.')
    }
    for (const [id, draft] of Object.entries(archive.entries)) {
      const inputs = id.split('|').map(slug => facts.get(slug))
      try {
        const [first, second] = inputs
        if (!first || inputs.length > 2 || (inputs.length === 2 && !second)) throw new Error('Missing release facts.')
        const summary = renderDraft(draft, second ? [first, second] : [first], asOf)
        if (!second) releases.set(first.slug, summary)
        else {
          const index = comparisons.get(first.catalyst) ?? {}
          index[pairKey(first.slug, second.slug)] = summary
          comparisons.set(first.catalyst, index)
        }
      } catch (error) {
        // An optional stale draft must never prevent an official correction.
        issues.push({ severity: 'warning', code: 'summary_omitted', path: id,
          message: error instanceof Error ? error.message : 'Invalid AI summary.' })
      }
    }
  }
  return { releases, comparisons }
}
