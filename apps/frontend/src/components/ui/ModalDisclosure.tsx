import type { ReactNode } from 'react'

export interface ModalDisclosureProps {
  summary: ReactNode
  children: ReactNode
  defaultOpen?: boolean
  open?: boolean
  onToggle?: (open: boolean) => void
  className?: string
  contentClassName?: string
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
  return (
    <details
      open={open ?? (defaultOpen ? true : undefined)}
      onToggle={onToggle ? (event) => { onToggle(event.currentTarget.open) } : undefined}
      className={`group border border-brand-border/20 bg-app-bg ${className}`}
    >
      <summary className="flex min-h-11 cursor-pointer list-none items-center justify-between gap-3 px-4 py-2.5 text-sm font-semibold text-content-primary transition-colors hover:text-brand-peach focus-visible:outline-2 focus-visible:outline-offset-[-2px] focus-visible:outline-brand-peach [&::-webkit-details-marker]:hidden">
        <span className="min-w-0">{summary}</span>
        <svg
          viewBox="0 0 16 16"
          fill="none"
          aria-hidden="true"
          className="h-4 w-4 shrink-0 text-brand-peach transition-transform duration-150 group-open:rotate-180 motion-reduce:transition-none"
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
      <div className={`border-t border-brand-border/15 px-4 py-3 ${contentClassName}`}>
        {children}
      </div>
    </details>
  )
}
