import { memo, type ReactNode, type RefObject, useCallback, useEffect, useId, useLayoutEffect, useRef, useState } from 'react'
import { createPortal } from 'react-dom'
import { trackPerpsModalClosed, trackPerpsModalOpened, type PerpsCloseReason } from '../../analytics/perps'
import type { AnalyticsProperties } from '../../analytics/client'
import { useModalBackButton } from '../../hooks/useModalBackButton'
import { useAnimatedHeight } from '../../hooks/useAnimatedHeight'
import { usePresence } from '../../hooks/usePresence'
import {
  getModalLayerZIndex,
  isTopModalLayer,
  registerModalLayer,
  subscribeModalStack,
  updateModalLayer,
} from './modalStack'

export type ModalSize = 'sm' | 'md' | 'lg' | 'xl' | '2xl'

export interface ModalProps {
  isOpen: boolean
  onClose: (reason?: PerpsCloseReason) => void
  title?: string
  subtitle?: ReactNode
  headerActions?: ReactNode
  headerContent?: ReactNode
  dismissible?: boolean
  busy?: boolean
  closeOnBackdrop?: boolean
  closeOnEscape?: boolean
  children: ReactNode
  footer?: ReactNode
  size?: ModalSize
  contentClassName?: string
  bodyClassName?: string
  footerClassName?: string
  scrollResetKey?: string | number
  analyticsId?: string
  analyticsSurface?: string
  analyticsProperties?: AnalyticsProperties
  ariaLabel?: string
  inertBackground?: boolean
  initialFocus?: 'auto' | 'first-focusable' | 'dialog'
}

const sizeStyles: Record<ModalSize, string> = {
  sm: 'max-w-sm',
  md: 'max-w-md',
  lg: 'max-w-lg',
  xl: 'max-w-3xl',
  '2xl': 'max-w-4xl',
}

const FOCUSABLE_SELECTOR =
  'a[href], button:not([disabled]), input:not([disabled]), select:not([disabled]), textarea:not([disabled]), [tabindex]:not([tabindex="-1"])'

const MODAL_EXIT_MS = 150

interface ModalInnerContentProps {
  freeze: boolean
  hasHeader: boolean
  hasTitleRow: boolean
  hasFooter: boolean
  title?: string
  subtitle?: ReactNode
  titleId: string
  subtitleId: string
  headerActions?: ReactNode
  headerContent?: ReactNode
  bodyClassName: string
  footerClassName: string
  footer?: ReactNode
  headerRef: RefObject<HTMLElement | null>
  bodyScrollRef: RefObject<HTMLDivElement | null>
  bodyContentRef: RefObject<HTMLDivElement | null>
  footerRef: RefObject<HTMLDivElement | null>
  children: ReactNode
}

const ModalInnerContent = memo(
  function ModalInnerContent({
    hasHeader,
    hasTitleRow,
    hasFooter,
    title,
    subtitle,
    titleId,
    subtitleId,
    headerActions,
    headerContent,
    bodyClassName,
    footerClassName,
    footer,
    headerRef,
    bodyScrollRef,
    bodyContentRef,
    footerRef,
    children,
  }: ModalInnerContentProps) {
    return (
      <>
        {hasHeader ? (
          <header ref={headerRef} className="shrink-0 bg-surface-panel">
            {hasTitleRow ? (
              <div
                className={`flex min-w-0 items-start justify-between gap-3 panel-padding-x pt-4 sm:pt-6 ${
                  headerContent ? 'pb-3' : 'pb-0'
                }`}
              >
                <div className="min-w-0 flex-1">
                  {title ? (
                    <h2 id={titleId} className="text-lg font-semibold leading-6 text-content-primary">
                      {title}
                    </h2>
                  ) : null}
                  {subtitle ? (
                    <p id={subtitleId} className={`${title ? 'mt-0.5' : ''} text-xs leading-5 text-content-secondary`}>
                      {subtitle}
                    </p>
                  ) : null}
                </div>
                {headerActions ? (
                  <div className="flex shrink-0 items-center gap-2">
                    {headerActions}
                  </div>
                ) : null}
              </div>
            ) : null}
            {headerContent ? (
              <div
                className={
                  hasTitleRow
                    ? 'panel-padding-x pb-0'
                    : 'panel-padding-x pt-4 pb-0 sm:pt-6'
                }
              >
                {headerContent}
              </div>
            ) : null}
          </header>
        ) : null}

        {/* Body */}
        <div
          ref={bodyScrollRef}
          className={`min-h-0 flex-1 overflow-y-auto overscroll-contain ${
            hasFooter ? '' : 'pb-[env(safe-area-inset-bottom)] sm:pb-0'
          }`}
        >
          <div ref={bodyContentRef} className={bodyClassName}>{children}</div>
        </div>

        {/* Sticky Footer */}
        {hasFooter ? (
          <div
            ref={footerRef}
            className={`shrink-0 border-t border-brand-border/25 bg-surface-panel panel-padding-x pt-4 pb-[calc(1rem+env(safe-area-inset-bottom))] sm:py-4 ${footerClassName}`}
          >
            {footer}
          </div>
        ) : null}
      </>
    )
  },
  (_prev, next) => next.freeze,
)

export function Modal({
  isOpen,
  onClose,
  title,
  subtitle,
  headerActions,
  headerContent,
  dismissible = true,
  busy = false,
  closeOnBackdrop,
  closeOnEscape,
  children,
  footer,
  size = 'md',
  contentClassName = '',
  bodyClassName = 'panel-padding',
  footerClassName = '',
  scrollResetKey,
  analyticsId,
  analyticsSurface = 'perps',
  analyticsProperties,
  ariaLabel,
  inertBackground = true,
  initialFocus = 'auto',
}: ModalProps) {
  const modalId = useId()
  const titleId = useId()
  const subtitleId = useId()
  const overlayRef = useRef<HTMLDivElement>(null)
  const modalRef = useRef<HTMLDivElement>(null)
  const headerRef = useRef<HTMLElement>(null)
  const bodyScrollRef = useRef<HTMLDivElement>(null)
  const bodyContentRef = useRef<HTMLDivElement>(null)
  const footerRef = useRef<HTMLDivElement>(null)
  const previousActiveElementRef = useRef<HTMLElement | null>(null)
  const openedAtRef = useRef<number | undefined>(undefined)
  const closeReasonRef = useRef<PerpsCloseReason>('state_change')
  const analyticsPropertiesRef = useRef<AnalyticsProperties | undefined>(analyticsProperties)
  const [zIndex, setZIndex] = useState(50)
  const { isMounted, isExiting } = usePresence(isOpen, MODAL_EXIT_MS)
  const [renderedSize, setRenderedSize] = useState(size)
  const [renderedContentClassName, setRenderedContentClassName] = useState(contentClassName)

  if (isOpen && renderedSize !== size) {
    setRenderedSize(size)
  }
  if (isOpen && renderedContentClassName !== contentClassName) {
    setRenderedContentClassName(contentClassName)
  }

  const effectiveCloseOnBackdrop = (closeOnBackdrop ?? dismissible) && !busy
  const effectiveCloseOnEscape = (closeOnEscape ?? dismissible) && !busy
  const hasTitleRow =
    title !== undefined ||
    subtitle !== undefined ||
    headerActions !== undefined
  const hasHeader = hasTitleRow || headerContent !== undefined
  const hasFooter = footer !== undefined && footer !== null && footer !== false

  const measureModalHeight = useCallback(() => {
    const modal = modalRef.current
    const bodyScroll = bodyScrollRef.current
    const bodyContent = bodyContentRef.current
    if (!modal || !bodyScroll || !bodyContent) return null

    const modalStyle = window.getComputedStyle(modal)
    const borderY =
      (parseFloat(modalStyle.borderTopWidth) || 0) +
      (parseFloat(modalStyle.borderBottomWidth) || 0)
    const bodyScrollStyle = window.getComputedStyle(bodyScroll)
    const bodyScrollPaddingY =
      (parseFloat(bodyScrollStyle.paddingTop) || 0) +
      (parseFloat(bodyScrollStyle.paddingBottom) || 0)

    const headerHeight = headerRef.current?.getBoundingClientRect().height ?? 0
    const bodyHeight = bodyContent.getBoundingClientRect().height
    const footerHeight = footerRef.current?.getBoundingClientRect().height ?? 0

    const natural = borderY + headerHeight + bodyScrollPaddingY + bodyHeight + footerHeight
    if (natural <= 0) return null

    const parsedMaxHeight = parseFloat(modalStyle.maxHeight)
    const maxHeight = Number.isFinite(parsedMaxHeight) && parsedMaxHeight > 0 ? parsedMaxHeight : natural
    return {
      targetHeight: Math.min(maxHeight, Math.ceil(natural)),
      suppressOverflow: natural <= maxHeight + 1,
    }
  }, [])

  useAnimatedHeight({
    containerRef: modalRef,
    observeRefs: [headerRef, bodyContentRef, footerRef],
    measure: measureModalHeight,
    enabled: isOpen,
    observeKey: `${String(hasHeader)}-${String(hasFooter)}`,
    triggerKey: `${String(hasHeader)}-${String(hasFooter)}-${String(scrollResetKey ?? '')}`,
    animateOnResize: true,
    overflowTargetRef: bodyScrollRef,
    overflowAxis: 'y',
    preservedTransitionProperty: 'max-width',
    resetOnWindowResize: true,
    cleanupDelayMs: 360,
  })

  useEffect(() => {
    analyticsPropertiesRef.current = analyticsProperties
  }, [analyticsProperties])

  useEffect(() => {
    if (!isOpen || !analyticsId) return undefined

    openedAtRef.current = performance.now()
    closeReasonRef.current = 'state_change'
    trackPerpsModalOpened(analyticsId, {
      surface: analyticsSurface,
      ...analyticsPropertiesRef.current,
    })

    return () => {
      const openedAt = openedAtRef.current
      openedAtRef.current = undefined
      if (openedAt === undefined) return

      trackPerpsModalClosed(analyticsId, {
        surface: analyticsSurface,
        close_reason: closeReasonRef.current,
        duration_ms: Math.max(0, Math.round(performance.now() - openedAt)),
        ...analyticsPropertiesRef.current,
      })
    }
  }, [analyticsId, analyticsSurface, isOpen])

  const handleClose = useCallback((reason: PerpsCloseReason) => {
    closeReasonRef.current = reason
    onClose(reason)
  }, [onClose])

  useModalBackButton(isOpen, () => {
    if (!effectiveCloseOnEscape) return false
    handleClose('browser_back')
  })

  useLayoutEffect(() => {
    if (!isOpen) return undefined
    const unregister = registerModalLayer({
      id: modalId,
      getOverlay: () => overlayRef.current,
      inertBackground,
    })
    const syncZ = () => { setZIndex(getModalLayerZIndex(modalId)) }
    syncZ()
    const unsubscribe = subscribeModalStack(syncZ)
    return () => {
      unsubscribe()
      unregister()
    }
  }, [inertBackground, isOpen, modalId])

  useLayoutEffect(() => {
    if (!isOpen || scrollResetKey === undefined) return
    if (bodyScrollRef.current) {
      bodyScrollRef.current.scrollTop = 0
    }
  }, [isOpen, scrollResetKey])

  useEffect(() => {
    if (!isOpen) return
    updateModalLayer(modalId, { inertBackground })
  }, [inertBackground, isOpen, modalId])

  useEffect(() => {
    if (!isOpen) return undefined

    const handleKeyDown = (event: KeyboardEvent) => {
      if (!isTopModalLayer(modalId)) return

      if (event.key === 'Escape') {
        if (effectiveCloseOnEscape) {
          event.stopPropagation()
          handleClose('escape')
        }
        return
      }

      if (event.key !== 'Tab') return

      const modal = modalRef.current
      if (!modal) return

      const focusableElements = Array.from(
        modal.querySelectorAll<HTMLElement>(FOCUSABLE_SELECTOR)
      ).filter((element) => element.getAttribute('aria-hidden') !== 'true')

      if (focusableElements.length === 0) {
        event.preventDefault()
        modal.focus()
        return
      }

      const firstElement = focusableElements[0]
      const lastElement = focusableElements[focusableElements.length - 1]
      const activeElement = document.activeElement

      if (event.shiftKey && (activeElement === modal || activeElement === firstElement || !modal.contains(activeElement))) {
        event.preventDefault()
        lastElement.focus()
      } else if (!event.shiftKey && (activeElement === modal || activeElement === lastElement || !modal.contains(activeElement))) {
        event.preventDefault()
        firstElement.focus()
      }
    }

    document.addEventListener('keydown', handleKeyDown)
    return () => {
      document.removeEventListener('keydown', handleKeyDown)
    }
  }, [effectiveCloseOnEscape, handleClose, isOpen, modalId])

  useEffect(() => {
    if (!isOpen) return undefined

    const modal = modalRef.current
    const activeBeforeFocus = document.activeElement instanceof HTMLElement
      ? document.activeElement
      : null
    previousActiveElementRef.current =
      activeBeforeFocus && !modal?.contains(activeBeforeFocus)
        ? activeBeforeFocus
        : null

    if (modal) {
      if (initialFocus === 'dialog') {
        modal.focus()
      } else if (initialFocus === 'first-focusable') {
        const firstFocusable = modal.querySelector<HTMLElement>(FOCUSABLE_SELECTOR)
        ;(firstFocusable ?? modal).focus()
      } else {
        // 'auto': preserve focus if a descendant (such as an autoFocus input) already claimed it;
        // otherwise focus the dialog container itself instead of jumping straight to the close button.
        const activeInside =
          document.activeElement instanceof HTMLElement && modal.contains(document.activeElement)
        if (!activeInside) {
          const explicitAutoFocus = modal.querySelector<HTMLElement>('[autofocus]:not([disabled])')
          ;(explicitAutoFocus ?? modal).focus()
        }
      }
    }

    return () => {
      const previousActiveElement = previousActiveElementRef.current
      previousActiveElementRef.current = null
      if (previousActiveElement?.isConnected) {
        previousActiveElement.focus()
      }
    }
  }, [initialFocus, isOpen])

  if (!isMounted) return null

  return createPortal(
    <div
      ref={overlayRef}
      style={{ zIndex }}
      aria-hidden={isExiting || undefined}
      className={`fixed inset-0 flex items-end justify-center p-0 sm:items-center sm:p-4 ${
        isExiting ? 'pointer-events-none' : ''
      }`}
    >
      {/* Backdrop */}
      <div
        data-modal-backdrop={isExiting ? undefined : 'true'}
        className={`${isExiting ? 'modal-backdrop-exit' : 'modal-backdrop-enter'} absolute inset-0 bg-app-bg/80 backdrop-blur-sm ${
          effectiveCloseOnBackdrop && !isExiting ? 'cursor-pointer' : ''
        }`}
        onClick={effectiveCloseOnBackdrop && !isExiting ? () => { handleClose('backdrop') } : undefined}
      />

      {/* Modal Content */}
      <div
        ref={modalRef}
        className={`
          ${isExiting ? 'modal-panel-exit' : 'modal-panel-enter'} modal-panel-resizable relative flex max-h-[92dvh] w-full ${sizeStyles[renderedSize]} flex-col overflow-hidden
          border-t border-brand-border/40 bg-surface-panel shadow-2xl shadow-black/50
          focus:outline-none sm:max-h-[calc(100dvh-2rem)] sm:border
          ${renderedContentClassName}
        `}
        role={isExiting ? undefined : 'dialog'}
        aria-modal={isExiting ? undefined : 'true'}
        aria-busy={!isExiting && busy ? true : undefined}
        aria-labelledby={!isExiting && title && !ariaLabel ? titleId : undefined}
        aria-label={isExiting ? undefined : (ariaLabel ?? (title ? undefined : 'Dialog'))}
        aria-describedby={!isExiting && subtitle ? subtitleId : undefined}
        tabIndex={isExiting ? undefined : -1}
      >
        <ModalInnerContent
          freeze={isExiting}
          hasHeader={hasHeader}
          hasTitleRow={hasTitleRow}
          hasFooter={hasFooter}
          title={title}
          subtitle={subtitle}
          titleId={titleId}
          subtitleId={subtitleId}
          headerActions={headerActions}
          headerContent={headerContent}
          bodyClassName={bodyClassName}
          footerClassName={footerClassName}
          footer={footer}
          headerRef={headerRef}
          bodyScrollRef={bodyScrollRef}
          bodyContentRef={bodyContentRef}
          footerRef={footerRef}
        >
          {children}
        </ModalInnerContent>
      </div>
    </div>,
    document.body
  )
}
