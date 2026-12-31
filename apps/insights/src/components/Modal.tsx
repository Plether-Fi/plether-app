import { memo, type ReactNode, useEffect, useId, useLayoutEffect, useRef, useState } from 'react'
import { createPortal } from 'react-dom'
import { usePresence } from '../hooks/usePresence'
import { useI18n } from '../i18n'
import {
  getModalLayerZIndex,
  isTopModalLayer,
  registerModalLayer,
  subscribeModalStack,
} from './modalStack'

export type ModalSize = 'sm' | 'md' | 'lg' | 'xl' | '2xl'

export interface ModalProps {
  isOpen: boolean
  onClose: () => void
  title?: string
  subtitle?: ReactNode
  headerActions?: ReactNode
  headerContent?: ReactNode
  dismissible?: boolean
  busy?: boolean
  ariaLabel?: string
  size?: ModalSize
  children: ReactNode
  footer?: ReactNode
  bodyClassName?: string
  inertBackground?: boolean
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

// Callers can clear their data as soon as the dialog closes.
const ModalBody = memo(function ModalBody({ children }: { children: ReactNode; exiting: boolean }) {
  return children
}, (_, next) => next.exiting)

export function Modal({
  isOpen,
  onClose,
  title,
  subtitle,
  headerActions,
  headerContent,
  dismissible = true,
  busy = false,
  ariaLabel,
  size = 'md',
  children,
  footer,
  bodyClassName = 'p-4 sm:p-6',
  inertBackground = true,
}: ModalProps) {
  const { t } = useI18n()
  const { mounted, exiting } = usePresence(isOpen, 150)
  const modalId = useId()
  const titleId = useId()
  const subtitleId = useId()
  const overlayRef = useRef<HTMLDivElement>(null)
  const modalRef = useRef<HTMLDivElement>(null)
  const previousActiveElementRef = useRef<HTMLElement | null>(null)
  const onCloseRef = useRef(onClose)
  const [zIndex, setZIndex] = useState(50)

  useLayoutEffect(() => {
    onCloseRef.current = onClose
  }, [onClose])

  const canDismiss = isOpen && dismissible && !busy
  const hasTitleRow =
    title !== undefined || subtitle !== undefined || headerActions !== undefined
  const hasHeader = hasTitleRow || headerContent !== undefined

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
    if (!isOpen) return undefined

    const handleKeyDown = (event: KeyboardEvent) => {
      if (!isTopModalLayer(modalId)) return

      if (event.key === 'Escape') {
        if (canDismiss) {
          event.stopPropagation()
          onCloseRef.current()
        }
        return
      }

      if (event.key !== 'Tab') return

      const modal = modalRef.current
      if (!modal) return

      const focusableElements = Array.from(
        modal.querySelectorAll<HTMLElement>(FOCUSABLE_SELECTOR),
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
  }, [canDismiss, isOpen, modalId])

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
      const activeInside =
        document.activeElement instanceof HTMLElement && modal.contains(document.activeElement)
      if (!activeInside) {
        const explicitAutoFocus = modal.querySelector<HTMLElement>('[autofocus]:not([disabled])')
        ;(explicitAutoFocus ?? modal).focus()
      }
    }

    return () => {
      const previousActiveElement = previousActiveElementRef.current
      previousActiveElementRef.current = null
      if (previousActiveElement?.isConnected) {
        previousActiveElement.focus()
      }
    }
  }, [isOpen])

  if (!mounted) return null

  return createPortal(
    <div
      ref={overlayRef}
      style={{ zIndex }}
      inert={exiting}
      aria-hidden={exiting || undefined}
      className="fixed inset-0 flex items-end justify-center p-0 sm:items-center sm:p-4"
    >
      <div
        data-modal-backdrop={isOpen ? 'true' : undefined}
        className={`${exiting ? 'modal-backdrop-exit' : 'modal-backdrop-enter'} absolute inset-0 bg-app-bg/80 backdrop-blur-sm ${
          canDismiss ? 'cursor-pointer' : ''
        }`}
        onClick={canDismiss ? () => { onCloseRef.current() } : undefined}
      />

      <div
        ref={modalRef}
        className={`${exiting ? 'modal-panel-exit' : 'modal-panel-enter'} relative flex max-h-modal-mobile w-full ${sizeStyles[size]} flex-col overflow-hidden border-t border-brand-border/40 bg-surface-panel text-content-primary shadow-2xl shadow-black/50 focus:outline-none sm:max-h-modal-height sm:border`}
        role={exiting ? undefined : 'dialog'}
        aria-modal={isOpen || undefined}
        aria-busy={busy || undefined}
        aria-labelledby={title && !ariaLabel ? titleId : undefined}
        aria-label={ariaLabel ?? (title ? undefined : t('shared.dialog'))}
        aria-describedby={subtitle ? subtitleId : undefined}
        tabIndex={-1}
      >
        {hasHeader ? (
          <header className="shrink-0 bg-surface-panel">
            {hasTitleRow ? (
              <div
                className={`flex min-w-0 items-start justify-between gap-3 px-4 pt-4 sm:px-6 sm:pt-6 ${
                  headerContent ? 'pb-3' : 'pb-0'
                }`}
              >
                <div className="min-w-0 flex-1">
                  {title ? (
                    <h2 id={titleId} className="text-xl font-semibold leading-6 text-content-primary">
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
              <div className={hasTitleRow ? 'px-4 pb-0 sm:px-6' : 'px-4 pt-4 pb-0 sm:px-6 sm:pt-6'}>
                {headerContent}
              </div>
            ) : null}
          </header>
        ) : null}

        <div
          className={`min-h-0 flex-1 overflow-y-auto overscroll-contain ${
            footer ? '' : 'pb-[env(safe-area-inset-bottom)] sm:pb-0'
          }`}
        >
          <div className={bodyClassName}>
            <ModalBody exiting={exiting}>{children}</ModalBody>
          </div>
        </div>

        {footer ? (
          <div className="shrink-0 border-t border-brand-border/25 bg-surface-panel px-4 pt-4 pb-safe-bottom sm:px-6 sm:py-4">
            {footer}
          </div>
        ) : null}
      </div>
    </div>,
    document.body,
  )
}
