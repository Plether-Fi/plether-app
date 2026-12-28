import type { ReactNode } from 'react'

export function WalletMetric({ label, children }: { label: string; children: ReactNode }) {
  return (
    <div className="min-w-0 wrap-anywhere border-brand-border/20 p-4 sm:px-5">
      <dt className="text-xs font-semibold uppercase tracking-kicker text-content-tertiary">{label}</dt>
      <dd className="mt-1 text-base font-semibold tabular-nums sm:text-xl">{children}</dd>
    </div>
  )
}
