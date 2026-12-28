export function percentScale(values: number[], compact: boolean) {
  const min = Math.min(0, ...values)
  const max = Math.max(0, ...values)
  const raw = Math.max(0.002, max - min) / (compact ? 3.5 : 4.7)
  const unit = 10 ** Math.floor(Math.log10(raw))
  const step = ([1, 1.5, 2, 2.5, 3, 4, 5, 6, 8, 10].find(n => n * unit >= raw) ?? 10) * unit
  const low = Math.min(min - step * 0.17, -step * 0.26)
  const high = Math.max(max + step * 0.17, step * 0.26)
  const ticks = []
  for (let i = Math.ceil(low / step); i <= Math.floor(high / step); i++) ticks.push(i * step)
  return { low, high, ticks, digits: step < 0.01 ? 3 : 2 }
}
