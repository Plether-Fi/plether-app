import type { ReactNode } from 'react'
import { useAnimatedDisclosure } from '../../hooks/useAnimatedDisclosure'

export interface DisclosureChevronProps {
  size?: 'sm' | 'md'
  className?: string
}

export function DisclosureChevron({ size = 'md', className = '' }: DisclosureChevronProps) {
  const sizeClass = size === 'sm' ? 'h-3.5 w-3.5' : 'h-4 w-4'
  return (
    <svg
      viewBox="0 0 16 16"
      fill="none"
      aria-hidden="true"
      className={`${sizeClass} shrink-0 text-brand-peach transition-transform duration-200 group-open:rotate-180 group-data-[closing=true]:rotate-0 motion-reduce:transition-none ${className}`}
    >
      <path
        d="M4 6l4 4 4-4"
        stroke="currentColor"
        strokeWidth="1.75"
        strokeLinecap="square"
        strokeLinejoin="miter"
      />
    </svg>
  )
}

export interface DisclosureProps {
  summary: ReactNode
  children: ReactNode
  defaultOpen?: boolean
  open?: boolean
  onToggle?: (open: boolean) => void
  className?: string
  summaryClassName?: string
  contentClassName?: string
  ariaLive?: 'off' | 'polite' | 'assertive'
}

export function Disclosure({
  summary,
  children,
  defaultOpen = false,
  open,
  onToggle,
  className = '',
  summaryClassName = '',
  contentClassName = '',
  ariaLive,
}: DisclosureProps) {
  const { detailsRef, summaryRef, contentRef, isOpen, handleToggle } = useAnimatedDisclosure({
    defaultOpen,
    open,
    onToggle,
  })

  return (
    <details
      ref={detailsRef}
      open={isOpen}
      onToggle={handleToggle}
      aria-live={ariaLive}
      className={`modal-disclosure group motion-reduce:transition-none ${className}`}
    >
      <summary
        ref={summaryRef}
        className={`cursor-pointer list-none [&::-webkit-details-marker]:hidden ${summaryClassName}`}
      >
        {summary}
      </summary>
      <div
        ref={contentRef}
        className={`modal-disclosure-content motion-reduce:transition-none ${contentClassName}`}
      >
        {children}
      </div>
    </details>
  )
}
