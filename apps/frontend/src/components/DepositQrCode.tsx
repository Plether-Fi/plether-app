import { useMemo } from 'react'
import { encodeQrCode } from '../bridge/qrcode'

export interface DepositQrCodeProps {
  value: string
  size?: number
  label?: string
}

export function DepositQrCode({
  value,
  size = 148,
  label = 'Deposit address QR code',
}: DepositQrCodeProps) {
  const qr = useMemo(() => {
    try {
      return encodeQrCode(value)
    } catch {
      return null
    }
  }, [value])

  if (!qr) return null

  const quietZone = 2
  const viewSize = qr.size + quietZone * 2
  const rects: string[] = []
  for (let r = 0; r < qr.size; r += 1) {
    for (let c = 0; c < qr.size; c += 1) {
      if (qr.modules[r][c]) {
        rects.push(`M${String(c + quietZone)},${String(r + quietZone)}h1v1h-1z`)
      }
    }
  }

  return (
    <div className="inline-flex shrink-0 items-center justify-center border border-brand-border/30 bg-white p-1.5">
      <svg
        role="img"
        aria-label={label}
        width={size}
        height={size}
        viewBox={`0 0 ${String(viewSize)} ${String(viewSize)}`}
        shapeRendering="crispEdges"
      >
        <rect width={viewSize} height={viewSize} fill="#FFFFFF" />
        <path d={rects.join('')} fill="#1A0E14" />
      </svg>
    </div>
  )
}
