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
import { externalLinkRel } from '../../utils/firstPartyLink'
import { usePresence } from '../../hooks/usePresence'
import {
  decrementActiveTooltips,
  incrementActiveTooltips,
  isTooltipGroupWarm,
} from './tooltipGroup'

export interface TooltipDocsLink {
  href: string
  title: string
}

export type TooltipPosition = 'top' | 'bottom' | 'bottom-end' | 'left' | 'right'

export interface TooltipProps {
  content: ReactNode
  title?: ReactNode
  children: ReactNode
  position?: TooltipPosition
  className?: string
  docsLink?: TooltipDocsLink
}

type ResolvedTooltipPlacement = 'top' | 'bottom' | 'left' | 'right'

interface TooltipLayout {
  left: number
  top: number
  placement: ResolvedTooltipPlacement
  arrowOffset: number
}

function defaultTooltipPlacement(position: TooltipPosition): ResolvedTooltipPlacement {
  return position === 'bottom' || position === 'bottom-end' ? 'bottom' : position
}

function prefersReducedMotion(): boolean {
  return (
    typeof window !== 'undefined' &&
    typeof window.matchMedia === 'function' &&
    window.matchMedia('(prefers-reduced-motion: reduce)').matches
  )
}

const TOOLTIP_GAP_PX = 10
const TOOLTIP_OPEN_DELAY_MS = 300
const TOOLTIP_WARM_OPEN_DELAY_MS = 80
const TOOLTIP_HIDE_DELAY_MS = 180
const TOOLTIP_EXIT_DURATION_MS = 120
const TOOLTIP_OPEN_EVENT = 'plether:tooltip-open'
const VIEWPORT_MARGIN_PX = 8
const ARROW_EDGE_INSET_PX = 14

const CARET_POSITION_CLASSES: Record<ResolvedTooltipPlacement, string> = {
  top: '-bottom-[4.5px] -translate-x-1/2 border-r border-b border-brand-border/50',
  bottom: '-top-[4.5px] -translate-x-1/2 border-t border-l border-t-[#FFAB96]/45 border-l-[#FFAB96]/45',
  left: '-right-[4.5px] -translate-y-1/2 border-t border-r border-brand-border/50',
  right: '-left-[4.5px] -translate-y-1/2 border-b border-l border-brand-border/50',
}

/* Strictly <= TOOLTIP_GAP_PX - 3px entrance offset so the bridge never overlaps the trigger icon on frame 0. */
const BRIDGE_POSITION_CLASSES: Record<ResolvedTooltipPlacement, string> = {
  top: 'inset-x-0 top-full h-[7px]',
  bottom: 'inset-x-0 bottom-full h-[7px]',
  left: 'inset-y-0 left-full w-[7px]',
  right: 'inset-y-0 right-full w-[7px]',
}

export function Tooltip({
  content,
  title,
  children,
  position = 'top',
  className = '',
  docsLink,
}: TooltipProps) {
  const whitespaceClass = className.includes('whitespace-') ? '' : 'whitespace-normal'
  const defaultMaxWidthClass = /\bmax-w-/.test(className) ? '' : 'max-w-[min(20rem,calc(100vw-1rem))]'
  const tooltipId = useId()
  const triggerRef = useRef<HTMLDivElement>(null)
  const tooltipRef = useRef<HTMLDivElement>(null)
  const openTimerRef = useRef<number | undefined>(undefined)
  const hideTimerRef = useRef<number | undefined>(undefined)
  const isCountedOpenRef = useRef(false)
  const [isVisible, setIsVisible] = useState(false)
  const { isMounted, isExiting } = usePresence(isVisible, TOOLTIP_EXIT_DURATION_MS)
  const [layout, setLayout] = useState<TooltipLayout>(() => ({
    left: VIEWPORT_MARGIN_PX,
    top: VIEWPORT_MARGIN_PX,
    placement: defaultTooltipPlacement(position),
    arrowOffset: ARROW_EDGE_INSET_PX,
  }))

  const clearOpenTimer = useCallback(() => {
    if (openTimerRef.current === undefined) return
    window.clearTimeout(openTimerRef.current)
    openTimerRef.current = undefined
  }, [])

  const clearHideTimer = useCallback(() => {
    if (hideTimerRef.current === undefined) return
    window.clearTimeout(hideTimerRef.current)
    hideTimerRef.current = undefined
  }, [])

  const markClosedInGroup = useCallback(() => {
    if (!isCountedOpenRef.current) return
    isCountedOpenRef.current = false
    decrementActiveTooltips()
  }, [])

  const closeTooltipNow = useCallback(() => {
    clearOpenTimer()
    clearHideTimer()
    markClosedInGroup()
    setIsVisible(false)
  }, [clearHideTimer, clearOpenTimer, markClosedInGroup])

  const showTooltipNow = useCallback(() => {
    clearOpenTimer()
    clearHideTimer()
    if (!isCountedOpenRef.current) {
      isCountedOpenRef.current = true
      incrementActiveTooltips()
    }
    document.dispatchEvent(new CustomEvent<string>(TOOLTIP_OPEN_EVENT, { detail: tooltipId }))
    setIsVisible(true)
  }, [clearHideTimer, clearOpenTimer, tooltipId])

  const scheduleOpenTooltip = useCallback(() => {
    clearHideTimer()
    if (isVisible) return
    if (prefersReducedMotion()) {
      showTooltipNow()
      return
    }
    const delayMs = isTooltipGroupWarm() ? TOOLTIP_WARM_OPEN_DELAY_MS : TOOLTIP_OPEN_DELAY_MS
    clearOpenTimer()
    openTimerRef.current = window.setTimeout(() => {
      openTimerRef.current = undefined
      showTooltipNow()
    }, delayMs)
  }, [clearHideTimer, clearOpenTimer, isVisible, showTooltipNow])

  const scheduleHideTooltip = useCallback(() => {
    clearOpenTimer()
    clearHideTimer()
    hideTimerRef.current = window.setTimeout(() => {
      hideTimerRef.current = undefined
      if (
        triggerRef.current?.matches(':hover') ||
        tooltipRef.current?.matches(':hover')
      ) {
        return
      }
      markClosedInGroup()
      setIsVisible(false)
    }, TOOLTIP_HIDE_DELAY_MS)
  }, [clearHideTimer, clearOpenTimer, markClosedInGroup])

  const handleBlur = useCallback((event: FocusEvent<HTMLElement>) => {
    const nextTarget = event.relatedTarget
    if (
      nextTarget instanceof Node
      && (triggerRef.current?.contains(nextTarget) || tooltipRef.current?.contains(nextTarget))
    ) {
      return
    }
    if (nextTarget instanceof Node) {
      closeTooltipNow()
      return
    }
    scheduleHideTooltip()
  }, [closeTooltipNow, scheduleHideTooltip])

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
    const clampedLeft = Math.min(Math.max(left, VIEWPORT_MARGIN_PX), maxLeft)
    const clampedTop = Math.min(Math.max(top, VIEWPORT_MARGIN_PX), maxTop)

    let arrowOffset = ARROW_EDGE_INSET_PX
    if (placement === 'top' || placement === 'bottom') {
      const triggerCenterX = triggerRect.left + triggerRect.width / 2
      const rawOffset = triggerCenterX - clampedLeft
      arrowOffset =
        tooltipRect.width > ARROW_EDGE_INSET_PX * 2
          ? Math.min(Math.max(rawOffset, ARROW_EDGE_INSET_PX), tooltipRect.width - ARROW_EDGE_INSET_PX)
          : tooltipRect.width / 2
    } else {
      const triggerCenterY = triggerRect.top + triggerRect.height / 2
      const rawOffset = triggerCenterY - clampedTop
      arrowOffset =
        tooltipRect.height > ARROW_EDGE_INSET_PX * 2
          ? Math.min(Math.max(rawOffset, ARROW_EDGE_INSET_PX), tooltipRect.height - ARROW_EDGE_INSET_PX)
          : tooltipRect.height / 2
    }

    setLayout({
      left: clampedLeft,
      top: clampedTop,
      placement,
      arrowOffset: Math.round(arrowOffset),
    })
  }, [position])

  useLayoutEffect(() => {
    if (!isVisible) return
    updatePosition()
  }, [isVisible, updatePosition, content, title, className])

  useEffect(() => {
    const handleOtherTooltipOpen = (event: Event) => {
      if ((event as CustomEvent<string>).detail === tooltipId) return
      closeTooltipNow()
    }

    document.addEventListener(TOOLTIP_OPEN_EVENT, handleOtherTooltipOpen)
    return () => {
      document.removeEventListener(TOOLTIP_OPEN_EVENT, handleOtherTooltipOpen)
    }
  }, [closeTooltipNow, tooltipId])

  useEffect(() => {
    if (!isVisible) return undefined

    const handleUpdate = () => {
      updatePosition()
    }
    const handleKeyDown = (event: KeyboardEvent) => {
      if (event.key === 'Escape') {
        closeTooltipNow()
      }
    }

    window.addEventListener('resize', handleUpdate)
    window.addEventListener('scroll', handleUpdate, true)
    document.addEventListener('keydown', handleKeyDown)

    return () => {
      window.removeEventListener('resize', handleUpdate)
      window.removeEventListener('scroll', handleUpdate, true)
      document.removeEventListener('keydown', handleKeyDown)
    }
  }, [closeTooltipNow, isVisible, updatePosition])

  useEffect(
    () => () => {
      clearOpenTimer()
      clearHideTimer()
      markClosedInGroup()
    },
    [clearHideTimer, clearOpenTimer, markClosedInGroup],
  )

  const originX =
    layout.placement === 'left'
      ? '100%'
      : layout.placement === 'right'
        ? '0%'
        : `${String(layout.arrowOffset)}px`
  const originY =
    layout.placement === 'top'
      ? '100%'
      : layout.placement === 'bottom'
        ? '0%'
        : `${String(layout.arrowOffset)}px`

  const tooltipStyle = {
    left: layout.left,
    top: layout.top,
    '--tooltip-origin-x': originX,
    '--tooltip-origin-y': originY,
  } as CSSProperties

  const caretStyle: CSSProperties =
    layout.placement === 'top' || layout.placement === 'bottom'
      ? { left: layout.arrowOffset }
      : { top: layout.arrowOffset }

  return (
    <div
      ref={triggerRef}
      data-tooltip-open={isVisible ? 'true' : 'false'}
      className="group/tooltip relative inline-flex"
      aria-describedby={isVisible ? tooltipId : undefined}
      onBlur={handleBlur}
      onFocus={showTooltipNow}
      onMouseEnter={scheduleOpenTooltip}
      onMouseMove={isVisible ? clearHideTimer : undefined}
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
            onFocus={isExiting ? undefined : showTooltipNow}
            onMouseEnter={isExiting ? undefined : showTooltipNow}
            onMouseMove={isExiting ? undefined : clearHideTimer}
            onMouseLeave={isExiting ? undefined : scheduleHideTooltip}
            className={`
              tooltip-surface ${isExiting ? 'popover-exit pointer-events-none' : 'popover-enter pointer-events-auto'} popover-enter-${layout.placement} motion-reduce:animate-none
              fixed z-[1000] box-border min-w-0 overflow-visible break-words border border-brand-border/50 ${whitespaceClass} ${defaultMaxWidthClass}
              bg-[#210A16]/95 px-3.5 py-2.5 text-[12.5px] leading-[1.55] normal-case text-content-primary/95 backdrop-blur-md
              shadow-[0_14px_34px_-8px_rgba(0,0,0,0.72),0_4px_12px_-2px_rgba(0,0,0,0.45),inset_0_1px_0_rgba(255,171,150,0.16)]
              ${className}
            `}
          >
            {/* Subtle top peach leading-edge highlight */}
            <span
              aria-hidden="true"
              className="pointer-events-none absolute inset-x-0 -top-px h-px bg-gradient-to-r from-[#FFAB96]/0 via-[#FFAB96]/55 to-[#FFAB96]/0"
            />
            {/* Dynamic sharp-edged caret anchored to trigger center */}
            <span
              aria-hidden="true"
              data-tooltip-caret={layout.placement}
              style={caretStyle}
              className={`pointer-events-none absolute h-[8px] w-[8px] rotate-45 bg-[#210A16] ${CARET_POSITION_CLASSES[layout.placement]}`}
            />
            {/* Invisible hover bridge spanning the gap to the trigger */}
            <span
              aria-hidden="true"
              className={`absolute ${BRIDGE_POSITION_CLASSES[layout.placement]}`}
            />
            <div className="max-h-[calc(100vh-2rem)] overflow-y-auto pb-0.5">
              {title ? (
                <div className="mb-1.5 text-[10px] font-semibold uppercase tracking-[0.12em] text-[#FFAB96]">
                  {title}
                </div>
              ) : null}
              <div>{content}</div>
              {docsLink ? (
                <div className="mt-2.5 border-t border-brand-border/20 pt-2">
                  <a
                    href={docsLink.href}
                    aria-label={`Read: ${docsLink.title}`}
                    target="_blank"
                    rel={externalLinkRel(docsLink.href)}
                    className="group inline-flex w-full items-start justify-between gap-2 text-xs font-medium leading-snug text-[#FFAB96] transition-colors hover:text-content-primary focus-visible:outline focus-visible:outline-2 focus-visible:outline-offset-2 focus-visible:outline-[#FFAB96]"
                  >
                    <span className="button-underline-label inline-block min-w-0">
                      <span>Read: </span>
                      <span className="italic">{docsLink.title}</span>
                    </span>
                    <span
                      aria-hidden="true"
                      className="material-symbols-outlined mt-[1px] shrink-0 !text-[13px] !leading-none opacity-75 transition-opacity group-hover:opacity-100"
                    >
                      open_in_new
                    </span>
                  </a>
                </div>
              ) : null}
            </div>
          </div>,
          document.body
        )
        : null}
    </div>
  )
}
