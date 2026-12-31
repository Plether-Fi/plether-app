import type { ReactNode } from 'react'

/** Let long values take a second line without splitting an exact amount from its unit. */
export function ReceiptDetailRow({ label, children }: { label: string; children: ReactNode }) {
  return (
    <div className="flex flex-wrap items-baseline justify-between gap-x-4 gap-y-1 border-b border-brand-border/15 py-2.5 last:border-0">
      <dt className="min-w-0 wrap-anywhere text-content-secondary">{label}</dt>
      <dd className="ms-auto max-w-full text-right tabular-nums wrap-anywhere">{children}</dd>
    </div>
  )
}
