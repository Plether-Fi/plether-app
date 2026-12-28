import { useLayoutEffect, useRef } from 'react'

const easing = 'cubic-bezier(0.22, 1, 0.36, 1)'

// Animate the existing panel in place. Keys would reset form state and focus.
export function usePanelSlide<T extends HTMLElement = HTMLDivElement>(
  index: number,
  { resize = false }: { resize?: boolean } = {},
) {
  const panel = useRef<T>(null)
  const previous = useRef({ index, height: 0 })

  useLayoutEffect(() => {
    const from = previous.current
    const next = { index, height: 0 }
    previous.current = next
    const element = panel.current
    if (!element?.animate || index < 0) return

    // Live data and responsive changes update the baseline without animating.
    // Only an explicit switch between panels animates their height difference.
    let observer: ResizeObserver | undefined
    if (resize && typeof ResizeObserver !== 'undefined') {
      next.height = element.offsetHeight
      observer = new ResizeObserver(() => { next.height = element.offsetHeight })
      observer.observe(element)
    }

    const motion = window.matchMedia('(prefers-reduced-motion: reduce)')
    if (index === from.index || from.index < 0 || motion.matches) {
      return () => { observer?.disconnect() }
    }

    const slide = element.animate([
      { opacity: 0.01, transform: `translate3d(${index > from.index ? '6px' : '-6px'}, 0, 0)` },
      { opacity: 1, transform: 'translate3d(0, 0, 0)' },
    ], { duration: 220, easing })
    const animations = [slide]
    if (from.height && next.height && from.height !== next.height) {
      animations.push(element.animate([
        { height: `${String(from.height)}px`, overflow: 'clip' },
        { height: `${String(next.height)}px`, overflow: 'clip' },
      ], { duration: 240, easing }))
    }

    const cancel = () => { for (const animation of animations) animation.cancel() }
    const release = () => { motion.removeEventListener('change', cancel) }
    motion.addEventListener('change', cancel)
    // An interrupted animation rejects its finished promise.
    void Promise.allSettled(animations.map(a => a.finished)).then(release)
    return () => {
      observer?.disconnect()
      release()
      cancel()
    }
  }, [index, resize])

  return panel
}
