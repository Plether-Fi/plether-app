import { SourceLanguage } from '../SourceLanguage'
import { useMessages } from '../../i18n/macro'
import { beaWorkbooks, isBeaReport } from '../bea'
import { matchesSummary, type MacroSummary, type SummaryRelease } from '../summary'
import type { MacroEventSnapshot } from '../types'
import { symbol } from './format'
import { Source } from './StatementComparison'

function Sources({ summary, releases }: { summary: MacroSummary; releases: SummaryRelease[] }) {
  const i18n = useMessages()
  // Resolve every link from the validated release, never from model output.
  const links = new Map<string, string>()
  for (const { slug, report, priorProjections, companion } of releases) {
    const source = summary.sources.find(item => item.slug === slug)
    if (!source || !report) continue
    const date = i18n.dateLabel(report.publishedAt, true)
    links.set(report.sourceUrl, symbol(report.kind) + ' · ' + date)
    if (isBeaReport(report)) {
      for (const { url, section } of beaWorkbooks(report, companion)) {
        const label = i18n.t(section === 1 ? 'macro.bea.gdpTables' : 'macro.bea.pceTables')
        links.set(url, label + ' · ' + date + ' · XLSX')
      }
    }
    if (source.projections && 'projections' in report && report.projections) {
      links.set(report.projections.sourceUrl, i18n.t('macro.projectionsDate', { date }))
    }
    if (source.priorProjections && priorProjections) links.set(priorProjections, i18n.t('macro.priorProjections'))
    const previous = report.kind === 'ppi' || report.kind === 'pce' ? report.previousRelease :
      report.kind === 'gdp' ? report.previousEstimate : null
    if (source.priorRelease && previous) {
      links.set(previous.sourceUrl, symbol(report.kind) + ' · ' + i18n.dateLabel(previous.publishedAt, true))
    }
  }
  return (
    <details className="report-attribution">
      <summary className="md-link">{i18n.t('macro.sourcesAndMethod')}<i aria-hidden="true" className="md-chevron" /></summary>
      <div className="md-label">
        {i18n.t('macro.generatedByUsesFiguresAvailableAt', {
          model: summary.model,
          generatedAt: i18n.fmt.formatUtc(summary.generatedAt),
        })}
      </div>
      <div className="report-citations">
        {Array.from(links, ([url, label]) => <Source key={url} url={url}>{label}</Source>)}
      </div>
    </details>
  )
}

export function ReportSummary({ summary, releases, difference }: {
  summary: MacroSummary
  releases: SummaryRelease[]
  difference?: string
}) {
  const i18n = useMessages()
  const title = difference ? i18n.t('macro.aiComparison') : i18n.t('macro.aiSummary')
  return (
    <section className="report-brief" aria-label={title}>
      <p aria-live="polite"><strong>{title}</strong> <span lang="en" dir="ltr">{summary.text}</span></p>
      <div className="report-byline">
        {difference && <span className="md-label" aria-live="polite">{difference}</span>}
        <SourceLanguage />
        <Sources summary={summary} releases={releases} />
      </div>
    </section>
  )
}

export function ReleaseSummary({ snapshot, fallback }: { snapshot: MacroEventSnapshot; fallback: string }) {
  const { event, aiSummary, asOf, fomcPrior, ecbPrior, bojPrior } = snapshot
  const report = event.values.report
  const prior = report?.kind === 'fomc' ? fomcPrior : report?.kind === 'ecb' ? ecbPrior : bojPrior
  const releases = [{
    slug: event.slug, contentRevision: event.contentRevision, report, companion: snapshot.companion,
    priorProjections: prior?.projections?.sourceUrl,
  }]
  if (event.schedulingStatus !== 'released' || !report || report.headline !== event.values.firstActual?.scaledInt ||
      !matchesSummary(aiSummary, asOf, releases)) return (
    <p aria-live="polite">
      {report?.kind === 'nfp' || report?.kind === 'cpi' ? fallback : <><span lang="en" dir="ltr">{fallback}</span> <SourceLanguage /></>}
    </p>
  )
  return <ReportSummary summary={aiSummary} releases={releases} key={event.slug} />
}
