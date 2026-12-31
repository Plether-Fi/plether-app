import { useLayoutEffect, useRef, type HTMLAttributes } from 'react'

interface SlidingGroupProps extends HTMLAttributes<HTMLElement> {
  as?: 'div' | 'nav'
  indicatorClassName?: string
}

const selected = '[aria-selected="true"], [aria-pressed="true"], [aria-current="page"], [aria-current="location"]'

// Measure in the group's scrollable coordinate system, including fractional
// widths. Wrapped filters can change both rows and columns when labels resize.
function position(marker: HTMLElement, group: HTMLElement, item: HTMLElement, animate: boolean) {
  const box = group.getBoundingClientRect()
  const { left, top, width, height } = item.getBoundingClientRect()
  if (!width || !height) {
    marker.hidden = true
    return
  }
  const x = left - box.left - group.clientLeft + group.scrollLeft
  const y = top - box.top - group.clientTop + group.scrollTop
  const viewport = group.clientWidth
  if (viewport && group.scrollWidth > viewport && (x < group.scrollLeft || x + width > group.scrollLeft + viewport)) {
    // Reveal a deep-linked or partially visible tab without scrolling the page.
    group.scrollTo({ left: x + (width - viewport) / 2, behavior: animate ? 'auto' : 'instant' })
  }

  // A resize delivery can follow a selection change in the very same frame.
  // Leave the slide alone if its destination has not moved.
  const geometry = [x, y, width, height].join(',')
  if (!marker.hidden && marker.dataset.geometry === geometry) return
  marker.dataset.geometry = geometry
  marker.style.transition = animate && !marker.hidden ? '' : 'none'
  marker.hidden = false
  marker.style.transform = `translate3d(${String(x)}px, ${String(y)}px, 0)`
  marker.style.width = `${String(width)}px`
  marker.style.height = `${String(height)}px`
}

// Keep the native links/buttons and their ARIA state as the source of truth.
export function SlidingGroup({
  as: Container = 'div',
  indicatorClassName = 'border selected-control',
  className = '',
  children,
  ...props
}: SlidingGroupProps) {
  const marker = useRef<HTMLSpanElement>(null)
  const activeItem = useRef<HTMLElement | null>(null)
  const observed = useRef<Element[]>([])
  const observer = useRef<ResizeObserver | null>(null)

  useLayoutEffect(() => {
    const indicator = marker.current
    const group = indicator?.parentElement
    if (!indicator || !group || typeof ResizeObserver === 'undefined') return
    const resize = new ResizeObserver(() => {
      if (activeItem.current) position(indicator, group, activeItem.current, false)
    })
    observer.current = resize
    return () => {
      resize.disconnect()
      observed.current = []
    }
  }, [])

  useLayoutEffect(() => {
    const indicator = marker.current
    const group = indicator?.parentElement
    if (!indicator || !group) return
    const items = Array.from(group.children).filter((el): el is HTMLElement => el !== indicator && el instanceof HTMLElement)
    const active = items.find(el => el.matches(selected)) ?? null
    if (!active) indicator.hidden = true
    else if (active !== activeItem.current) position(indicator, group, active, activeItem.current !== null)
    activeItem.current = active

    // Only rebind for actual DOM changes, not chart hover or live data renders.
    const resize = observer.current
    if (!resize || (items.length === observed.current.length && items.every((el, i) => el === observed.current[i]))) return
    if (observed.current.length) resize.disconnect()
    resize.observe(group)
    for (const item of items) resize.observe(item)
    observed.current = items
  })

  return (
    <Container className={`insights-tabs ${className}`} {...props}>
      <span ref={marker} aria-hidden="true" className={`insights-indicator ${indicatorClassName}`} />
      {children}
    </Container>
  )
}
