import { chartTextColumns } from '../../utils/chartText'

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

interface Tick { offset: number; label: string }

// The two axes use the same monospace font. Reserve room for the end and
// release instant first. Keep every data point available for inspection.
export function timelineTicks(ticks: Tick[], x: (offset: number) => number, start?: number, end?: number) {
  function bounds({ offset, label }: Tick) {
    const width = chartTextColumns(label) * 7.5
    const left = x(offset) - (offset === start ? 0 : offset === end ? width : width / 2)
    return { left, right: left + width }
  }
  const visible: Tick[] = []
  function add(tick: Tick) {
    const { left, right } = bounds(tick)
    if (visible.every(other => {
      const area = bounds(other)
      return area.right + 5 <= left || area.left >= right + 5
    })) visible.push(tick)
  }
  const last = ticks.at(-1)
  if (last) add(last)
  const release = ticks.find(tick => tick.offset === 0)
  if (release) add(release)
  ticks.forEach(add)
  return visible.sort((a, b) => a.offset - b.offset)
}
