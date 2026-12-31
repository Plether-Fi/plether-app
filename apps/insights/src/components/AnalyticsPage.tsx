import type { ComponentProps } from 'react'
import { SettlementSymbol } from '../i18n/analytics/settlement'

export function AnalyticsPage({ assetSymbol, ...props }: ComponentProps<'div'> & { assetSymbol: string }) {
  return (
    <SettlementSymbol value={assetSymbol}>
      <div {...props} />
    </SettlementSymbol>
  )
}
