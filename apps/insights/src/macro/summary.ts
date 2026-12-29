import type { JointRelease } from './bea'
import type { ReleaseReport } from './report'

export interface SummarySource {
  slug: string
  revision: number
  publishedAt: string
  projections: boolean
  priorRelease: boolean
  priorProjections: boolean
}

export interface MacroSummary {
  text: string
  generatedAt: string
  model: string
  sources: SummarySource[]
}

// Pair copy is chronological and names both periods. Swapping the columns
// only reverses the signed comparison that accompanies the copy.
export function pairKey(first: string, second: string) {
  return [first, second].sort().join('|')
}

export interface SummaryRelease {
  slug: string
  contentRevision: number
  report?: ReleaseReport
  companion?: JointRelease
  priorProjections?: string
}

export function validSummaryTime(value: unknown): value is string {
  if (typeof value !== 'string' || !/^\d{4}-\d\d-\d\dT\d\d:\d\d:\d\d(?:\.\d{3})?Z$/.test(value)) return false
  const ms = Date.parse(value)
  return Number.isFinite(ms) && new Date(ms).toISOString() === value.replace(/(\d\d:\d\d:\d\d)Z$/, '$1.000Z')
}

export function matchesSummary(summary: MacroSummary | undefined, asOf: string, releases: SummaryRelease[]): summary is MacroSummary {
  if (!summary || typeof summary.text !== 'string' || !summary.text.trim() || /[{}<>\r\n]/.test(summary.text) || summary.text.length > 420 ||
      typeof summary.model !== 'string' || !/^[\w. ()-]{1,80}$/.test(summary.model) ||
      !validSummaryTime(summary.generatedAt) ||
      !(Date.parse(summary.generatedAt) <= Date.parse(asOf)) ||
      !Array.isArray(summary.sources) || summary.sources.length !== releases.length) return false
  return releases.every(({ slug, contentRevision, report, priorProjections }) => {
    const source = summary.sources.find((s: SummarySource | null) => s?.slug === slug)
    if (!source || !report || source.revision !== contentRevision || source.publishedAt !== report.publishedAt ||
        !(Date.parse(report.publishedAt) <= Date.parse(summary.generatedAt))) return false
    return typeof source.projections === 'boolean' && typeof source.priorProjections === 'boolean' &&
      typeof source.priorRelease === 'boolean' &&
      (!source.projections || ('projections' in report && !!report.projections)) &&
      (!source.priorProjections || (source.projections && !!priorProjections)) &&
      (!source.priorRelease || report.kind === 'ppi' || report.kind === 'pce' ||
        (report.kind === 'gdp' && !!report.previousEstimate))
  })
}
