import {
  type CSSProperties,
  type FocusEvent,
  type ReactNode,
  useCallback,
  useEffect,
  useId,
  useLayoutEffect,
  useRef,
  useState,
} from 'react'
import { createPortal } from 'react-dom'
import { usePresence } from '../../hooks/usePresence'
import { DocsLink } from './DocsLink'

export interface TooltipDocsLink {
  href: string
  title: string
}

interface TooltipProps {
  content: ReactNode
  children: ReactNode
  position?: 'top' | 'bottom' | 'bottom-end' | 'left' | 'right'
  className?: string
  docsLink?: TooltipDocsLink
}

type ResolvedTooltipPlacement = 'top' | 'bottom' | 'left' | 'right'

interface TooltipLayout {
  left: number
  top: number
  placement: ResolvedTooltipPlacement
}

function defaultTooltipPlacement(position: NonNullable<TooltipProps['position']>): ResolvedTooltipPlacement {
  return position === 'bottom' || position === 'bottom-end' ? 'bottom' : position
}

const TOOLTIP_GAP_PX = 8
const TOOLTIP_HIDE_DELAY_MS = 300
const TOOLTIP_EXIT_DURATION_MS = 120
const TOOLTIP_OPEN_EVENT = 'plether:tooltip-open'
const VIEWPORT_MARGIN_PX = 8

export function Tooltip({
  content,
  children,
  position = 'top',
  className = '',
  docsLink,
}: TooltipProps) {
  const whitespaceClass = className.includes('whitespace-') ? '' : 'whitespace-normal'
  const tooltipId = useId()
  const triggerRef = useRef<HTMLDivElement>(null)
  const tooltipRef = useRef<HTMLDivElement>(null)
  const hideTimerRef = useRef<number | undefined>(undefined)
  const [isVisible, setIsVisible] = useState(false)
  const { isMounted, isExiting } = usePresence(isVisible, TOOLTIP_EXIT_DURATION_MS)
  const [layout, setLayout] = useState<TooltipLayout>(() => ({
    left: VIEWPORT_MARGIN_PX,
    top: VIEWPORT_MARGIN_PX,
    placement: defaultTooltipPlacement(position),
  }))

  const clearHideTimer = useCallback(() => {
    if (hideTimerRef.current === undefined) return
    window.clearTimeout(hideTimerRef.current)
    hideTimerRef.current = undefined
  }, [])

  const showTooltip = useCallback(() => {
    clearHideTimer()
    document.dispatchEvent(new CustomEvent<string>(TOOLTIP_OPEN_EVENT, { detail: tooltipId }))
    setIsVisible(true)
  }, [clearHideTimer, tooltipId])

  const scheduleHideTooltip = useCallback(() => {
    clearHideTimer()
    hideTimerRef.current = window.setTimeout(() => {
      hideTimerRef.current = undefined
      setIsVisible(false)
    }, TOOLTIP_HIDE_DELAY_MS)
  }, [clearHideTimer])

  const handleBlur = useCallback((event: FocusEvent<HTMLElement>) => {
    const nextTarget = event.relatedTarget
    if (
      nextTarget instanceof Node
      && (triggerRef.current?.contains(nextTarget) || tooltipRef.current?.contains(nextTarget))
    ) {
      return
    }
    if (nextTarget instanceof Node) {
      clearHideTimer()
      setIsVisible(false)
      return
    }
    scheduleHideTooltip()
  }, [clearHideTimer, scheduleHideTooltip])

  const updatePosition = useCallback(() => {
    const triggerElement = triggerRef.current
    const tooltipElement = tooltipRef.current
    if (!triggerElement || !tooltipElement) return

    const triggerRect = triggerElement.getBoundingClientRect()
    const tooltipRect = tooltipElement.getBoundingClientRect()
    const viewportWidth = window.innerWidth
    const viewportHeight = window.innerHeight

    let left = triggerRect.left + (triggerRect.width - tooltipRect.width) / 2
    let top = triggerRect.top - tooltipRect.height - TOOLTIP_GAP_PX
    let placement: ResolvedTooltipPlacement = defaultTooltipPlacement(position)

    if (position === 'bottom') {
      top = triggerRect.bottom + TOOLTIP_GAP_PX
    } else if (position === 'bottom-end') {
      left = triggerRect.right - tooltipRect.width
      top = triggerRect.bottom + TOOLTIP_GAP_PX
    } else if (position === 'left') {
      left = triggerRect.left - tooltipRect.width - TOOLTIP_GAP_PX
      top = triggerRect.top + (triggerRect.height - tooltipRect.height) / 2
    } else if (position === 'right') {
      left = triggerRect.right + TOOLTIP_GAP_PX
      top = triggerRect.top + (triggerRect.height - tooltipRect.height) / 2
    }

    if (top < VIEWPORT_MARGIN_PX && position === 'top') {
      top = triggerRect.bottom + TOOLTIP_GAP_PX
      placement = 'bottom'
    } else if (top + tooltipRect.height > viewportHeight - VIEWPORT_MARGIN_PX && (position === 'bottom' || position === 'bottom-end')) {
      top = triggerRect.top - tooltipRect.height - TOOLTIP_GAP_PX
      placement = 'top'
    }

    if (left < VIEWPORT_MARGIN_PX && position === 'left') {
      left = triggerRect.right + TOOLTIP_GAP_PX
      placement = 'right'
    } else if (left + tooltipRect.width > viewportWidth - VIEWPORT_MARGIN_PX && position === 'right') {
      left = triggerRect.left - tooltipRect.width - TOOLTIP_GAP_PX
      placement = 'left'
    }

    const maxLeft = Math.max(VIEWPORT_MARGIN_PX, viewportWidth - tooltipRect.width - VIEWPORT_MARGIN_PX)
    const maxTop = Math.max(VIEWPORT_MARGIN_PX, viewportHeight - tooltipRect.height - VIEWPORT_MARGIN_PX)

    setLayout({
      left: Math.min(Math.max(left, VIEWPORT_MARGIN_PX), maxLeft),
      top: Math.min(Math.max(top, VIEWPORT_MARGIN_PX), maxTop),
      placement,
    })
  }, [position])

  useLayoutEffect(() => {
    if (!isVisible) return
    updatePosition()
  }, [isVisible, updatePosition, content, className])

  useEffect(() => {
    const handleOtherTooltipOpen = (event: Event) => {
      if ((event as CustomEvent<string>).detail === tooltipId) return
      clearHideTimer()
      setIsVisible(false)
    }

    document.addEventListener(TOOLTIP_OPEN_EVENT, handleOtherTooltipOpen)
    return () => {
      document.removeEventListener(TOOLTIP_OPEN_EVENT, handleOtherTooltipOpen)
    }
  }, [clearHideTimer, tooltipId])

  useEffect(() => {
    if (!isVisible) return undefined

    const handleUpdate = () => {
      updatePosition()
    }

    window.addEventListener('resize', handleUpdate)
    window.addEventListener('scroll', handleUpdate, true)

    return () => {
      window.removeEventListener('resize', handleUpdate)
      window.removeEventListener('scroll', handleUpdate, true)
    }
  }, [isVisible, updatePosition])

  useEffect(() => clearHideTimer, [clearHideTimer])

  const tooltipStyle: CSSProperties = {
    left: layout.left,
    maxHeight: `calc(100vh - ${(VIEWPORT_MARGIN_PX * 2).toString()}px)`,
    maxWidth: `calc(100vw - ${(VIEWPORT_MARGIN_PX * 2).toString()}px)`,
    top: layout.top,
  }

  return (
    <div
      ref={triggerRef}
      className="relative inline-flex"
      aria-describedby={isVisible ? tooltipId : undefined}
      onBlur={handleBlur}
      onFocus={showTooltip}
      onMouseEnter={showTooltip}
      onMouseLeave={scheduleHideTooltip}
    >
      {children}
      {isMounted
        ? createPortal(
          <div
            ref={tooltipRef}
            id={isExiting ? undefined : tooltipId}
            role={isExiting ? undefined : 'tooltip'}
            aria-hidden={isExiting || undefined}
            data-tooltip-placement={layout.placement}
            data-tooltip-state={isExiting ? 'exiting' : 'open'}
            style={tooltipStyle}
            onBlur={isExiting ? undefined : handleBlur}
            onFocus={isExiting ? undefined : showTooltip}
            onMouseEnter={isExiting ? undefined : showTooltip}
            onMouseLeave={isExiting ? undefined : scheduleHideTooltip}
            className={`
              ${isExiting ? 'popover-exit pointer-events-none' : 'popover-enter pointer-events-auto'} popover-enter-${layout.placement} motion-reduce:animate-none
              fixed z-[1000] box-border min-w-0 overflow-y-auto break-words border border-brand-border/50 ${whitespaceClass}
              bg-app-bg px-3 py-2 text-sm normal-case text-content-primary
              ${className}
            `}
          >
            <div>{content}</div>
            {docsLink ? (
              <DocsLink
                href={docsLink.href}
                title={docsLink.title}
                className="mt-2 inline-block"
              >
                <span>Read: </span>
                <span className="italic">{docsLink.title}</span>
              </DocsLink>
            ) : null}
          </div>,
          document.body
        )
        : null}
    </div>
  )
}
