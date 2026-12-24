import { Link } from 'react-router-dom'
import { formatUtcWithSeconds } from '../utils/format'

export interface EvidenceNoteProps {
  evidenceLabel: string
  disclosure: string | null
  isPriceStale?: boolean
  newestBucketStartSec?: number | null
  finalizedThroughSec?: number | null
  staleNotice?: boolean
  showPlxyPrimer?: boolean
}

export function EvidenceNote({
  evidenceLabel,
  disclosure,
  isPriceStale = false,
  newestBucketStartSec = null,
  finalizedThroughSec = null,
  staleNotice = false,
  showPlxyPrimer = false,
}: EvidenceNoteProps) {
  const newestIso =
    newestBucketStartSec != null ? new Date(newestBucketStartSec * 1000).toISOString() : null
  const finalizedIso =
    finalizedThroughSec != null ? new Date(finalizedThroughSec * 1000).toISOString() : null

  return (
    <aside aria-label="Evidence provenance and notes" className="space-y-3">
      {isPriceStale ? (
        <div
          role="status"
          className="border border-brand-yellow/45 bg-brand-yellow/10 px-4 py-3 text-xs leading-5 text-brand-yellow"
        >
          <strong>Price delayed.</strong> Latest valid bucket start{' '}
          <span className="font-mono">
            {newestIso ? formatUtcWithSeconds(newestIso) : 'unknown'}
          </span>
          {finalizedIso ? (
            <>
              {' '}
              · finalized through <span className="font-mono">{formatUtcWithSeconds(finalizedIso)}</span>
            </>
          ) : null}
          . Historical playbook remains usable while price updates catch up.
        </div>
      ) : null}

      {staleNotice ? (
        <div
          role="status"
          className="border border-brand-border/35 bg-surface-raised/60 px-4 py-2.5 text-xs text-content-secondary"
        >
          Refresh failed — displaying the last verified Macro snapshot.
        </div>
      ) : null}

      <div className="border border-brand-border/20 bg-app-bg/45 px-4 py-3 text-xs leading-5 text-content-secondary">
        <div className="flex flex-wrap items-center justify-between gap-2">
          <span className="font-mono font-semibold text-brand-peach">{evidenceLabel}</span>
          <Link to="/macro/methodology" className="font-mono text-brand-peach hover:underline">
            Methodology &amp; formulas →
          </Link>
        </div>
        {disclosure ? <p className="mt-1 text-content-tertiary">{disclosure}</p> : null}
        {newestIso || finalizedIso ? (
          <p className="mt-1 font-mono text-[11px] text-content-tertiary">
            {newestIso ? `Latest bucket start: ${formatUtcWithSeconds(newestIso)}` : null}
            {newestIso && finalizedIso ? ' · ' : null}
            {finalizedIso ? `Finalized through: ${formatUtcWithSeconds(finalizedIso)}` : null}
          </p>
        ) : null}
      </div>

      {showPlxyPrimer ? (
        <div className="border border-brand-border/20 bg-surface-panel/70 px-4 py-3 text-xs leading-5 text-content-secondary">
          <strong className="text-content-primary">What is PLXY?</strong> PLXY is Plether&apos;s
          6-currency USD index basket (EUR, JPY, GBP, CAD, SEK, CHF via Pyth Hermes). Higher
          displayed PLXY means a stronger US dollar. Macro charts track reference basket closes,
          which are distinct from perpetual contract fill prices.
        </div>
      ) : null}
    </aside>
  )
}
