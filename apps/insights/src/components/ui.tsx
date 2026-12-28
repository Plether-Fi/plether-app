import { manualFeeShareApproval } from '../feeShareApprovals'
import type { ReactNode } from 'react'
import { Link } from 'react-router-dom'
import type { Competition, Standing } from '../api/types'
import { formatSignedAssets, shortAddress, xProfileUrl } from '../utils/format'
import { eligibilityPresentation } from '../utils/eligibility'

export function DashboardHeading({ label, title, children }: {
  label: ReactNode
  title: string
  children: ReactNode
}) {
  return (
    <div className="min-w-0 max-w-3xl space-y-3">
      <p className="text-balance text-xs font-semibold uppercase tracking-kicker text-brand-detail">{label}</p>
      <h1 className="text-balance text-3xl font-semibold tracking-tight sm:text-4xl">{title}</h1>
      <p className="text-sm leading-6 text-content-secondary">{children}</p>
    </div>
  )
}

export function Panel({ children, className = '' }: { children: ReactNode; className?: string }) {
  return <section className={`min-w-0 border border-brand-border/30 bg-surface-panel ${className}`}>{children}</section>
}

export function StatusBadge({ eligible, label, neutral = false, title }: { eligible: boolean; label?: string; neutral?: boolean; title?: string }) {
  return (
    <span title={title} className={`inline-flex whitespace-nowrap items-center gap-1.5 rounded-full border px-2.5 py-1 text-xs font-semibold ${neutral ? 'border-brand-border/35 bg-surface-panel text-content-secondary' : eligible ? 'border-positive/35 bg-positive/10 text-positive' : 'border-negative/40 bg-negative/10 text-negative'}`}>
      <span className={`h-1.5 w-1.5 rounded-full ${neutral ? 'bg-content-secondary' : eligible ? 'bg-positive' : 'bg-negative'}`} />
      {label ?? (eligible ? 'Eligible' : 'Not eligible')}
    </span>
  )
}

export function EligibilityBadge({ standing, competitionStatus, competitionSlug }: { standing: Pick<Standing, 'address' | 'eligible' | 'eligibilityStatus'>; competitionStatus: Competition['status']; competitionSlug: string }) {
  const presentation = eligibilityPresentation(standing, competitionStatus, competitionSlug)
  return <StatusBadge eligible={standing.eligible || !!manualFeeShareApproval(competitionSlug, standing.address)} label={presentation.label} neutral={presentation.neutral} title={presentation.explanation ?? undefined} />
}

export function ProvisionalNotice() {
  return (
    <div className="flex gap-3 border border-warning/40 bg-warning/10 px-4 py-3 text-sm text-warning" role="status">
      <span aria-hidden="true">●</span>
      <p><strong>Provisional standings.</strong> Registered traders have completed their entry. Prize eligibility is reviewed after the competition ends.</p>
    </div>
  )
}

export function IntegrityNotice({ competition }: { competition: Pick<Competition, 'integrityStatus'> }) {
  if (competition.integrityStatus !== 'pending' && competition.integrityStatus !== 'stale') return null
  return (
    <div className="border border-warning/40 bg-warning/10 px-4 py-3 text-sm text-warning" role="status">
      <strong>Integrity checks updating.</strong> P&amp;L and trading rank remain available. Provisional prize eligibility will update when checks finish.
    </div>
  )
}

export function Pnl({ value, className = '', assetKind }: { value: string | null | undefined; className?: string; assetKind?: 'real' | 'mock' }) {
  const positive = value != null && /^\+?[1-9]\d*$/.test(value)
  const negative = value?.startsWith('-') === true
  const formatted = formatSignedAssets(value)
  return (
    <span className={`tabular-nums ${positive ? 'text-positive' : negative ? 'text-negative' : 'text-content-primary'} ${className}`}>
      {assetKind ? formatted.replace(/ USDG$/, assetKind === 'mock' ? ' mock USDC' : ' USDC') : formatted}
    </span>
  )
}

export function WalletIdentity({ address, displayName, competitionSlug }: { address: string; displayName: string | null; competitionSlug: string }) {
  const publicXProfile = competitionSlug === 'testnet-trading-2026-09' ? xProfileUrl(displayName) : null
  return (
    <div className="min-w-0">
      {displayName ? publicXProfile ? (
        <a href={publicXProfile} target="_blank" rel="noreferrer" className="block truncate font-semibold text-content-primary hover:text-brand-peach hover:underline">
          @{displayName.replace(/^@/, '')} ↗
        </a>
      ) : <div className="truncate font-semibold text-content-primary">{displayName}</div> : null}
      <Link to={`/competitions/${encodeURIComponent(competitionSlug)}/wallets/${address}`} className={`whitespace-nowrap font-mono text-xs text-brand-peach hover:underline ${displayName ? '' : 'text-sm'}`}>
        {shortAddress(address)}
      </Link>
    </div>
  )
}

export function LoadingState({ rows = 5 }: { rows?: number }) {
  return (
    <div className="space-y-3 p-5" aria-label="Loading" aria-busy="true">
      {Array.from({ length: rows }, (_, index) => (
        <div key={index} className="skeleton h-14 w-full" />
      ))}
    </div>
  )
}

export function ErrorState({
  title = 'Unable to load data', message, onRetry, pageHeading = false,
}: { title?: string; message?: string; onRetry?: () => void; pageHeading?: boolean }) {
  const Heading = pageHeading ? 'h1' : 'h2'
  return (
    <Panel className="p-8 text-center">
      <div className="mx-auto mb-4 flex h-10 w-10 items-center justify-center rounded-full border border-negative/40 bg-negative/10 text-negative" aria-hidden="true">!</div>
      <Heading className={pageHeading ? 'text-2xl sm:text-3xl' : 'text-xl font-semibold'}>{title}</Heading>
      <p className="mx-auto mt-2 max-w-lg wrap-anywhere text-sm text-content-secondary">{message ?? 'The Insights API did not respond. Please try again in a moment.'}</p>
      {onRetry ? <button type="button" onClick={onRetry} className="mt-5 border primary-action px-4 py-2 text-sm font-semibold">Try again</button> : null}
    </Panel>
  )
}

export function EmptyState({ title, message, pageHeading = false }: { title: string; message: string; pageHeading?: boolean }) {
  const Heading = pageHeading ? 'h1' : 'p'
  return (
    <div className="px-5 py-14 text-center">
      <Heading className={pageHeading ? 'text-2xl sm:text-3xl' : 'text-base font-semibold text-content-primary'}>{title}</Heading>
      <p className="mx-auto mt-2 max-w-md wrap-anywhere text-sm text-content-secondary">{message}</p>
    </div>
  )
}
