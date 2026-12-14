import type { ReactNode } from 'react'
import { Disclosure, DisclosureChevron } from './Disclosure'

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
    <Disclosure
      defaultOpen={defaultOpen}
      open={open}
      onToggle={onToggle}
      className={`border border-brand-border/20 bg-app-bg ${className}`}
      summaryClassName="flex min-h-11 items-center justify-between gap-3 px-4 py-2.5 text-sm font-semibold text-content-primary transition-colors hover:text-brand-peach focus-visible:outline-2 focus-visible:outline-offset-[-2px] focus-visible:outline-brand-peach"
      contentClassName={`border-t border-brand-border/15 px-4 py-3 ${contentClassName}`}
      summary={
        <>
          <span className="min-w-0">{summary}</span>
          <DisclosureChevron />
        </>
      }
    >
      {children}
    </Disclosure>
  )
}
