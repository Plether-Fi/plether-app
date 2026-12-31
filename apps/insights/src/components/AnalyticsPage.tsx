import type { ReactNode, RefObject } from 'react'
import { SettlementSymbol } from '../i18n/analytics/settlement'

interface AnalyticsPageProps {
  assetSymbol: string
  className: string
  children: ReactNode
  ref?: RefObject<HTMLDivElement | null>
}

export function AnalyticsPage({ assetSymbol, className, children, ref }: AnalyticsPageProps) {
  return (
    <SettlementSymbol value={assetSymbol}>
      <div ref={ref} className={className}>{children}</div>
    </SettlementSymbol>
  )
}
