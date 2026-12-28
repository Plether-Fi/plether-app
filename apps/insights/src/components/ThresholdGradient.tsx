interface ThresholdGradientProps {
  id: string
  top: number
  bottom: number
  baseline: number
  inverted?: boolean
}

// Two stops at the same plot coordinate change color precisely where a
// segment crosses the reference, even if neither endpoint is on the line.
export function ThresholdGradient({ id, top, bottom, baseline, inverted = false }: ThresholdGradientProps) {
  const split = Math.max(0, Math.min(1, (baseline - top) / (bottom - top)))
  const above = inverted ? 'var(--color-brand-orange)' : 'var(--color-positive-dark)'
  const below = inverted ? 'var(--color-positive-dark)' : 'var(--color-brand-orange)'
  const axis = { gradientUnits: 'userSpaceOnUse', x1: 0, x2: 0, y1: top, y2: bottom } as const
  return (
    <defs>
      <linearGradient id={id + '-stroke'} {...axis}>
        <stop offset="0" stopColor={above} />
        <stop offset={split} stopColor={above} />
        <stop offset={split} stopColor={below} />
        <stop offset="1" stopColor={below} />
      </linearGradient>
      <linearGradient id={id + '-fill'} {...axis}>
        <stop offset="0" stopColor={above} stopOpacity="0.22" />
        <stop offset={split} stopColor={above} stopOpacity="0.02" />
        <stop offset={split} stopColor={below} stopOpacity="0.02" />
        <stop offset="1" stopColor={below} stopOpacity="0.24" />
      </linearGradient>
    </defs>
  )
}
