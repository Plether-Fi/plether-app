import { useMessages } from '../i18n/analytics'
import { parseUnits } from '../utils/format'

interface VpiImpactProps {
  vpiAssets?: string | null
  frozenCloseSpreadAssets?: string | null
}

function ImpactLine({ label, impact }: { label: string; impact: bigint }) {
  const i18n = useMessages()
  const tone = impact < 0n ? 'text-negative' : impact > 0n ? 'text-positive' : 'text-content-primary'
  return (
    <span className={`block ${tone}`} title={i18n.fmt.formatTradeAssets(impact, true, true)}>
      {label && `${label} `}
      {i18n.fmt.formatTradeAssets(impact, true)}
    </span>
  )
}

/** Receipts record charges as positive. Show each assessed amount from the trader's perspective. */
export function VpiImpact({ vpiAssets, frozenCloseSpreadAssets }: VpiImpactProps) {
  const i18n = useMessages()
  const vpi = vpiAssets == null ? null : parseUnits(vpiAssets)
  const spread = frozenCloseSpreadAssets == null ? null : parseUnits(frozenCloseSpreadAssets)
  const hasSpread = spread != null && spread > 0n
  if (vpi == null && !hasSpread) {
    return spread === 0n ? <ImpactLine label={i18n.t('analytics.spread')} impact={0n} /> : <>—</>
  }

  return (
    <>
      {vpi != null && (vpi !== 0n || !hasSpread) ? (
        <ImpactLine
          label={vpi > 0n ? i18n.t('analytics.charge2') : vpi < 0n ? i18n.t('analytics.rebate2') : ''}
          impact={-vpi}
        />
      ) : null}
      {hasSpread ? <ImpactLine label={i18n.t('analytics.spread')} impact={-spread} /> : null}
    </>
  )
}
