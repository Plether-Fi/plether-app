import { parseUnits } from '../utils/format'
import { formatTradeAssets } from '../utils/tradeBreakdown'

interface VpiImpactProps {
  vpiAssets?: string | null
  frozenCloseSpreadAssets?: string | null
}

function ImpactLine({ label, impact }: { label: string; impact: bigint }) {
  const tone = impact < 0n ? 'text-negative' : impact > 0n ? 'text-positive' : 'text-content-primary'
  return (
    <span className={`block ${tone}`} title={formatTradeAssets(impact, true, true)}>
      {label && `${label} `}{formatTradeAssets(impact, true)}
    </span>
  )
}

/** Receipts record charges as positive. Show each assessed amount from the trader's perspective. */
export function VpiImpact({ vpiAssets, frozenCloseSpreadAssets }: VpiImpactProps) {
  const vpi = vpiAssets == null ? null : parseUnits(vpiAssets)
  const spread = frozenCloseSpreadAssets == null ? null : parseUnits(frozenCloseSpreadAssets)
  const hasSpread = spread != null && spread > 0n
  if (vpi == null && !hasSpread) {
    return spread === 0n ? <ImpactLine label="Spread" impact={0n} /> : <>—</>
  }

  return (
    <>
      {vpi != null && (vpi !== 0n || !hasSpread) ? (
        <ImpactLine label={vpi > 0n ? 'Charge' : vpi < 0n ? 'Rebate' : ''} impact={-vpi} />
      ) : null}
      {hasSpread ? <ImpactLine label="Spread" impact={-spread} /> : null}
    </>
  )
}
