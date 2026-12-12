import { type ReactNode, useCallback, useEffect, useLayoutEffect, useRef } from 'react'

export interface ModalDisclosureProps {
  summary: ReactNode
  children: ReactNode
  defaultOpen?: boolean
  open?: boolean
  onToggle?: (open: boolean) => void
  className?: string
  contentClassName?: string
}

const DISCLOSURE_ANIMATION_CLEANUP_MS = 280
const HEIGHT_EPSILON_PX = 1

function prefersReducedMotion(): boolean {
  return (
    typeof window !== 'undefined' &&
    typeof window.matchMedia === 'function' &&
    window.matchMedia('(prefers-reduced-motion: reduce)').matches
  )
}

function getBorderY(element: HTMLElement): number {
  const style = window.getComputedStyle(element)
  return (parseFloat(style.borderTopWidth) || 0) + (parseFloat(style.borderBottomWidth) || 0)
}

function clearDisclosureInlineStyles(details: HTMLDetailsElement | null, content: HTMLDivElement | null): void {
  if (details) {
    details.style.height = ''
    details.style.overflow = ''
    details.style.transition = ''
    delete details.dataset.closing
  }
  if (content) {
    content.style.opacity = ''
    content.style.transform = ''
    content.style.transition = ''
  }
}

function startHeightAndContentTransition(
  details: HTMLDetailsElement,
  content: HTMLDivElement,
  params: {
    fromHeight: number
    toHeight: number
    fromOpacity: string
    toOpacity: string
    fromTransform: string
    toTransform: string
  },
): void {
  details.style.overflow = 'hidden'
  details.style.transition = 'none'
  details.style.height = `${String(params.fromHeight)}px`
  content.style.transition = 'none'
  content.style.opacity = params.fromOpacity
  content.style.transform = params.fromTransform
  details.getBoundingClientRect()

  details.style.transition = ''
  content.style.transition = ''
  details.style.height = `${String(params.toHeight)}px`
  content.style.opacity = params.toOpacity
  content.style.transform = params.toTransform
}

export function ModalDisclosure({
  summary,
  children,
  defaultOpen = false,
  open,
  onToggle,
  className = '',
  contentClassName = '',
}: ModalDisclosureProps) {
  const detailsRef = useRef<HTMLDetailsElement>(null)
  const summaryRef = useRef<HTMLElement>(null)
  const contentRef = useRef<HTMLDivElement>(null)
  const cleanupTimerRef = useRef<number | undefined>(undefined)
  const animationModeRef = useRef<'idle' | 'opening' | 'closing'>('idle')
  const lastReportedOpenRef = useRef<boolean>(open ?? defaultOpen)
  const prevControlledOpenRef = useRef<boolean | undefined>(open)

  const clearCleanupTimer = useCallback(() => {
    if (cleanupTimerRef.current !== undefined) {
      window.clearTimeout(cleanupTimerRef.current)
      cleanupTimerRef.current = undefined
    }
  }, [])

  const notifyToggle = useCallback(
    (nextOpen: boolean) => {
      if (lastReportedOpenRef.current === nextOpen) return
      lastReportedOpenRef.current = nextOpen
      onToggle?.(nextOpen)
    },
    [onToggle],
  )

  const finishAnimation = useCallback(() => {
    clearCleanupTimer()
    const details = detailsRef.current
    const content = contentRef.current
    const mode = animationModeRef.current
    animationModeRef.current = 'idle'

    if (mode === 'closing' && details) {
      details.open = false
      clearDisclosureInlineStyles(details, content)
      notifyToggle(false)
      return
    }

    clearDisclosureInlineStyles(details, content)
  }, [clearCleanupTimer, notifyToggle])

  const animateOpen = useCallback(
    (details: HTMLDetailsElement, fromHeightOverride?: number) => {
      const summaryEl = summaryRef.current
      const contentEl = contentRef.current
      if (!summaryEl || !contentEl) return

      const borderY = getBorderY(details)
      const collapsedHeight = borderY + summaryEl.getBoundingClientRect().height
      const expandedHeight = collapsedHeight + contentEl.getBoundingClientRect().height
      const fromHeight = fromHeightOverride ?? collapsedHeight

      if (expandedHeight <= fromHeight + HEIGHT_EPSILON_PX || prefersReducedMotion()) {
        clearDisclosureInlineStyles(details, contentEl)
        animationModeRef.current = 'idle'
        return
      }

      clearCleanupTimer()
      animationModeRef.current = 'opening'
      delete details.dataset.closing

      startHeightAndContentTransition(details, contentEl, {
        fromHeight,
        toHeight: expandedHeight,
        fromOpacity: fromHeightOverride !== undefined ? window.getComputedStyle(contentEl).opacity : '0',
        toOpacity: '1',
        fromTransform: 'translate3d(0, -4px, 0)',
        toTransform: 'translate3d(0, 0, 0)',
      })

      cleanupTimerRef.current = window.setTimeout(finishAnimation, DISCLOSURE_ANIMATION_CLEANUP_MS)
    },
    [clearCleanupTimer, finishAnimation],
  )

  const animateClose = useCallback(
    (details: HTMLDetailsElement) => {
      const summaryEl = summaryRef.current
      const contentEl = contentRef.current
      if (!summaryEl || !contentEl) {
        details.open = false
        notifyToggle(false)
        return
      }

      const borderY = getBorderY(details)
      const startHeight = details.getBoundingClientRect().height
      const targetHeight = borderY + summaryEl.getBoundingClientRect().height

      if (startHeight <= targetHeight + HEIGHT_EPSILON_PX || prefersReducedMotion()) {
        clearCleanupTimer()
        animationModeRef.current = 'idle'
        details.open = false
        clearDisclosureInlineStyles(details, contentEl)
        notifyToggle(false)
        return
      }

      clearCleanupTimer()
      animationModeRef.current = 'closing'
      details.dataset.closing = 'true'

      startHeightAndContentTransition(details, contentEl, {
        fromHeight: startHeight,
        toHeight: targetHeight,
        fromOpacity: window.getComputedStyle(contentEl).opacity,
        toOpacity: '0',
        fromTransform: 'translate3d(0, 0, 0)',
        toTransform: 'translate3d(0, -4px, 0)',
      })

      cleanupTimerRef.current = window.setTimeout(finishAnimation, DISCLOSURE_ANIMATION_CLEANUP_MS)
    },
    [clearCleanupTimer, finishAnimation, notifyToggle],
  )

  useEffect(() => {
    const details = detailsRef.current
    const summaryEl = summaryRef.current
    if (!details || !summaryEl) return undefined

    const handleTransitionEnd = (event: TransitionEvent) => {
      if (event.target !== details || event.propertyName !== 'height') return
      if (animationModeRef.current !== 'idle') {
        finishAnimation()
      }
    }

    const handleSummaryClick = (event: MouseEvent) => {
      event.preventDefault()

      if (open !== undefined) {
        onToggle?.(!open)
        return
      }

      if (details.open && animationModeRef.current !== 'closing') {
        animateClose(details)
        return
      }

      const fromHeight = animationModeRef.current === 'closing' ? details.getBoundingClientRect().height : undefined
      clearCleanupTimer()
      details.open = true
      notifyToggle(true)
      animateOpen(details, fromHeight)
    }

    details.addEventListener('transitionend', handleTransitionEnd)
    summaryEl.addEventListener('click', handleSummaryClick)
    return () => {
      details.removeEventListener('transitionend', handleTransitionEnd)
      summaryEl.removeEventListener('click', handleSummaryClick)
      clearCleanupTimer()
    }
  }, [animateClose, animateOpen, clearCleanupTimer, finishAnimation, notifyToggle, onToggle, open])

  useLayoutEffect(() => {
    const prev = prevControlledOpenRef.current
    prevControlledOpenRef.current = open
    if (open === undefined) return
    lastReportedOpenRef.current = open
    const details = detailsRef.current
    if (!details) return

    if (prev === false && open) {
      animateOpen(details)
    } else if (prev === true && !open) {
      clearCleanupTimer()
      animationModeRef.current = 'idle'
      clearDisclosureInlineStyles(details, contentRef.current)
    }
  }, [animateOpen, clearCleanupTimer, open])

  return (
    <details
      ref={detailsRef}
      open={open ?? (defaultOpen ? true : undefined)}
      onToggle={(event) => {
        if (animationModeRef.current === 'closing') return
        notifyToggle(event.currentTarget.open)
      }}
      className={`modal-disclosure group border border-brand-border/20 bg-app-bg motion-reduce:transition-none ${className}`}
    >
      <summary
        ref={summaryRef}
        className="flex min-h-11 cursor-pointer list-none items-center justify-between gap-3 px-4 py-2.5 text-sm font-semibold text-content-primary transition-colors hover:text-brand-peach focus-visible:outline-2 focus-visible:outline-offset-[-2px] focus-visible:outline-brand-peach [&::-webkit-details-marker]:hidden"
      >
        <span className="min-w-0">{summary}</span>
        <svg
          viewBox="0 0 16 16"
          fill="none"
          aria-hidden="true"
          className="h-4 w-4 shrink-0 text-brand-peach transition-transform duration-200 group-open:rotate-180 group-data-[closing=true]:rotate-0 motion-reduce:transition-none"
        >
          <path
            d="M4 6l4 4 4-4"
            stroke="currentColor"
            strokeWidth="1.75"
            strokeLinecap="square"
            strokeLinejoin="miter"
          />
        </svg>
      </summary>
      <div
        ref={contentRef}
        className={`modal-disclosure-content border-t border-brand-border/15 px-4 py-3 motion-reduce:transition-none ${contentClassName}`}
      >
        {children}
      </div>
    </details>
  )
}
