import { useMessages } from '../i18n/analytics'
import type { KeyboardEvent, PointerEvent } from 'react'

interface IntervalTimelineProps<T> {
  label: string
  intervals: readonly T[]
  index: number
  onSelect: (index: number) => void
  describe: (interval: T) => string
  color: (interval: T) => string
  inspectOnHover?: boolean
  onClear?: () => void
}

const stepClass =
  'grid size-touch shrink-0 place-items-center border border-brand-border/35 text-base text-interactive enabled:hover:bg-interactive/10 disabled:opacity-40 lg:size-control'

/** One hit area for the entire strip. The buttons give touch users precise single-step control. */
export function IntervalTimeline<T extends { bucketStart: string }>({
  label,
  intervals,
  index,
  onSelect,
  describe,
  color,
  inspectOnHover,
  onClear,
}: IntervalTimelineProps<T>) {
  const i18n = useMessages()
  const last = intervals.length - 1
  if (last < 0) return null
  const clamp = (value: number) => Math.max(0, Math.min(last, value))
  const current = clamp(index)
  const value = describe(intervals[current])

  function selectAt(event: PointerEvent<HTMLDivElement>) {
    const { left, width } = event.currentTarget.getBoundingClientRect()
    if (!width) return
    onSelect(clamp(Math.floor(((event.clientX - left) / width) * intervals.length)))
  }

  function handleKey(event: KeyboardEvent<HTMLDivElement>) {
    const steps: Record<string, number> = {
      ArrowLeft: current - 1, ArrowDown: current - 1,
      ArrowRight: current + 1, ArrowUp: current + 1,
      Home: 0, End: last,
    }
    if (Object.hasOwn(steps, event.key)) {
      event.preventDefault()
      onSelect(clamp(steps[event.key]))
    } else if (event.key === 'Escape' && onClear) {
      event.preventDefault()
      onClear()
    }
  }

  return (
    <div dir="ltr" className="flex items-center gap-2">
      <button
        type="button"
        aria-label={i18n.t('analytics.previousInterval', { label })}
        disabled={current === 0}
        onClick={() => {
          onSelect(current - 1)
        }}
        className={stepClass}
      >
        ←
      </button>
      <div
        role="slider"
        tabIndex={0}
        aria-label={label}
        aria-valuemin={1}
        aria-valuemax={intervals.length}
        aria-valuenow={current + 1}
        aria-valuetext={value}
        className="flex h-touch min-w-0 flex-1 touch-pan-y cursor-crosshair gap-px py-1.5 select-none focus-visible:outline-2 focus-visible:outline-offset-2 focus-visible:outline-interactive lg:h-control"
        onKeyDown={handleKey}
        onPointerDown={(event) => {
          if (event.button !== 0) return
          event.currentTarget.setPointerCapture(event.pointerId)
          // Wait for a tap or horizontal movement so vertical scrolling can cancel a touch.
          if (event.pointerType !== 'touch') selectAt(event)
        }}
        onPointerMove={(event) => {
          const dragging = (event.buttons & 1) !== 0
          if (event.pointerType === 'touch' && Math.abs(event.movementX) <= Math.abs(event.movementY)) return
          if (dragging || (inspectOnHover && event.pointerType === 'mouse')) selectAt(event)
        }}
        onPointerUp={(event) => {
          if (event.pointerType === 'touch') selectAt(event)
        }}
      >
        {intervals.map((interval, i) => (
          <span
            key={interval.bucketStart}
            aria-hidden="true"
            title={describe(interval)}
            className={`flex-1 ${color(interval)} ${
              i === current ? 'z-10 ring-2 ring-content-primary ring-offset-1 ring-offset-app-bg' : ''
            }`}
          />
        ))}
      </div>
      <button
        type="button"
        aria-label={i18n.t('analytics.nextInterval', { label })}
        disabled={current === last}
        onClick={() => {
          onSelect(current + 1)
        }}
        className={stepClass}
      >
        →
      </button>
      <span className="sr-only" role="status">
        {i18n.rich('analytics.currentOfCountValue', { current: current + 1, count: intervals.length, value })}
      </span>
    </div>
  )
}
