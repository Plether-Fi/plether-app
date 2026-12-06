import type { ReactNode } from 'react'

export interface ModalSectionProps {
  title?: string
  headerRight?: ReactNode
  children: ReactNode
  className?: string
  as?: 'section' | 'div'
}

export function ModalSection({
  title,
  headerRight,
  children,
  className = '',
  as = 'section',
}: ModalSectionProps) {
  const Tag = as
  return (
    <Tag className={`border border-brand-border/20 bg-app-bg p-4 ${className}`}>
      {title || headerRight ? (
        <div className="mb-3 flex items-center justify-between gap-2">
          {title ? (
            <h3 className="text-[11px] font-semibold uppercase tracking-[0.12em] text-content-secondary">
              {title}
            </h3>
          ) : null}
          {headerRight ? <div className="shrink-0 text-xs font-medium text-content-primary">{headerRight}</div> : null}
        </div>
      ) : null}
      {children}
    </Tag>
  )
}
