import { useLayoutEffect } from 'react'
import { Link, useSearchParams } from 'react-router-dom'
import { useMacroManifest } from '../api/macro'
import { EmptyState, ErrorState, LoadingState, Panel } from '../components/ui'
import { useProtocolContext } from '../hooks/useProtocolContext'
import { useUtcNow } from '../hooks/useUtcNow'
import { buildCalendar } from '../macro/desk/calendar'
import { Events } from '../macro/desk/Events'
import { RiskScanner } from '../macro/desk/RiskScanner'
import { resolveMacroTradeCta } from '../utils/chain'
import { formatUtc } from '../utils/format'
import '../macro/desk/desk.css'

export function MacroHubPage({ view = 'events' }: { view?: 'events' | 'risk' }) {
  const protocol = useProtocolContext()
  const query = useMacroManifest()
  const now = useUtcNow(15_000)
  const manifest = query.data?.manifest
  const offset = query.data?.serverClockOffsetMs ?? 0
  const calendar = manifest?.features.enabled ? buildCalendar(manifest, now + offset) : null
  const [params] = useSearchParams()
  const selection = view === 'events'
    ? params.get('replay') ?? params.get('series') ?? calendar?.primary?.event.catalyst
    : null
  useLayoutEffect(() => {
    // A replay can open from the last row of a long history on a phone.
    // Bring the new chart into view without jumping on window or filter edits.
    if (window.scrollY > 0) window.scrollTo({ top: 0, behavior: 'instant' })
  }, [selection, view])
  if (query.isLoading && !manifest) return <Panel><LoadingState rows={6} /></Panel>
  if (query.isError && !manifest) {
    return <ErrorState title="Unable to load Plether Macro schedule" message={query.error?.message} onRetry={query.refetch} />
  }
  if (!manifest || !calendar) {
    return (
      <Panel>
        <EmptyState title="Plether Macro is currently offline" message="The Macro schedule is not enabled on this deployment." />
      </Panel>
    )
  }
  const trade = resolveMacroTradeCta({
    confirmedChainId: protocol.chainId, manifestNetwork: manifest.network, macroTag: 'hub',
  })
  return (
    <div className="macro-desk">
      {query.isStaleData && <p className="md-warning" role="status">Refresh failed. Showing the last verified Macro snapshot.</p>}
      {view === 'risk' ? <RiskScanner manifest={manifest} calendar={calendar} /> : (
        <Events manifest={manifest} calendar={calendar} offset={offset} />
      )}
      <footer className="md-publication">
        <span title={manifest.publicationId}>PLXY · {manifest.expectedBasket.seriesId} · As of {formatUtc(manifest.asOf)}</span>
        <Link className="action-target" to="/macro/methodology">Methodology &amp; formulas</Link>
        {trade && <a className="md-link action-target" href={trade.href} target="_blank" rel="noopener noreferrer">{trade.label} ↗</a>}
      </footer>
    </div>
  )
}
