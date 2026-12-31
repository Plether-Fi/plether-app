import { useMessages } from '../i18n/analytics'

// The right gutter fits about twelve monospaced characters. Long localized
// compact units and release symbols get a second line inside the same row.
export function ChartAmountTick({ x, y, raw }: { x: number; y: number; raw: string }) {
  const { fmt, assetSymbol } = useMessages()
  const amount = fmt.formatCompactAssets(raw, '')
  const stacked = Array.from(amount + ' ' + assetSymbol).length > 12
  return (
    <text x={x} y={y + (stacked ? -3 : 3.5)} textAnchor="start" className="fill-content-tertiary font-mono text-2xs">
      {amount}
      {stacked ? <tspan x={x} dy="11">{assetSymbol}</tspan> : ' ' + assetSymbol}
    </text>
  )
}
