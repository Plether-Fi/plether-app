import type { ReactNode } from 'react'

export interface ModalActionsProps {
  secondary?: ReactNode
  primary?: ReactNode
  above?: ReactNode
  below?: ReactNode
  layout?: 'pair' | 'single' | 'split'
  children?: ReactNode
  className?: string
}

export function ModalActions({
  secondary,
  primary,
  above,
  below,
  layout,
  children,
  className = '',
}: ModalActionsProps) {
  const resolvedLayout = layout ?? (secondary && primary ? 'pair' : 'single')

  return (
    <div className={`space-y-3 ${className}`}>
      {above}
      {children ? (
        <div className="flex flex-col gap-2.5 [&>*]:min-h-11 [&>*]:w-full">{children}</div>
      ) : resolvedLayout === 'split' ? (
        <div className="flex flex-col-reverse gap-2.5 sm:flex-row sm:items-center sm:justify-between sm:gap-3">
          {secondary ? <div className="flex flex-wrap items-center gap-2.5 [&>*]:min-h-11">{secondary}</div> : <div />}
          {primary ? <div className="flex flex-wrap items-center gap-2.5 [&>*]:min-h-11 [&>*]:w-full sm:[&>*]:w-auto">{primary}</div> : null}
        </div>
      ) : resolvedLayout === 'pair' && secondary && primary ? (
        <div className="flex flex-col-reverse gap-2.5 sm:grid sm:grid-cols-2 sm:gap-3 [&>*]:min-h-11 [&>*]:w-full">
          {secondary}
          {primary}
        </div>
      ) : (
        <div className="flex flex-col gap-2.5 [&>*]:min-h-11 [&>*]:w-full">
          {primary ?? secondary}
        </div>
      )}
      {below}
    </div>
  )
}
