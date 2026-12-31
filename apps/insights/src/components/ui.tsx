import { useContext, type ReactNode } from 'react'
import { MOCK_USDC } from '../competitionRules'
import { SettlementSymbol } from '../i18n/analytics/settlement'
import { Link } from 'react-router-dom'
import { parseUnits, shortAddress, xProfileUrl } from '../utils/format'
import { useI18n } from '../i18n'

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

export function Pnl({ value, className = '', assetKind }: { value: string | null | undefined; className?: string; assetKind?: 'real' | 'mock' }) {
  const units = value == null ? null : parseUnits(value)
  const positive = units !== null && units > 0n
  const negative = units !== null && units < 0n
  const { fmt } = useI18n()
  const settlement = useContext(SettlementSymbol)
  const symbol = assetKind === 'mock' ? MOCK_USDC : assetKind === 'real' ? 'USDC' : settlement
  return (
    <span dir="ltr" className={`tabular-nums ${positive ? 'text-positive' : negative ? 'text-negative' : 'text-content-primary'} ${className}`}>
      {fmt.formatSignedAssets(value, symbol)}
    </span>
  )
}

export function WalletIdentity({ address, displayName, competitionSlug }: { address: string; displayName: string | null; competitionSlug: string }) {
  const publicXProfile = competitionSlug === 'testnet-trading-2026-09' ? xProfileUrl(displayName) : null
  return (
    <div className="min-w-0">
      {displayName ? publicXProfile ? (
        <a dir="ltr" href={publicXProfile} target="_blank" rel="noreferrer" className="block truncate font-semibold text-content-primary hover:text-brand-peach hover:underline">
          @{displayName.replace(/^@/, '')} ↗
        </a>
      ) : <div dir="auto" className="truncate font-semibold text-content-primary">{displayName}</div> : null}
      <Link dir="ltr" to={`/competitions/${encodeURIComponent(competitionSlug)}/wallets/${address}`} className={`whitespace-nowrap font-mono text-xs text-brand-peach hover:underline ${displayName ? '' : 'text-sm'}`}>
        {shortAddress(address)}
      </Link>
    </div>
  )
}

export function LoadingState({ rows = 5 }: { rows?: number }) {
  const { t } = useI18n()
  return (
    <div className="space-y-3 p-5" aria-label={t('shared.loading')} aria-busy="true">
      {Array.from({ length: rows }, (_, index) => (
        <div key={index} className="skeleton h-14 w-full" />
      ))}
    </div>
  )
}

export function ErrorState({
  title, message, onRetry, pageHeading = false,
}: { title?: string; message?: string; onRetry?: () => void; pageHeading?: boolean }) {
  const { t } = useI18n()
  const Heading = pageHeading ? 'h1' : 'h2'
  return (
    <Panel className="p-8 text-center">
      <div className="mx-auto mb-4 flex h-10 w-10 items-center justify-center rounded-full border border-negative/40 bg-negative/10 text-negative" aria-hidden="true">!</div>
      <Heading className={pageHeading ? 'text-2xl sm:text-3xl' : 'text-xl font-semibold'}>{title ?? t('shared.error')}</Heading>
      <p className="mx-auto mt-2 max-w-lg wrap-anywhere text-sm text-content-secondary">{message ?? t('shared.offline')}</p>
      {onRetry ? <button type="button" onClick={onRetry} className="mt-5 border primary-action px-4 py-2 text-sm font-semibold">{t('shared.retry')}</button> : null}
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
