import type { ReactNode } from 'react'

type AlertVariant = 'info' | 'warning' | 'success' | 'error'

const variantStyles: Record<AlertVariant, { container: string; icon: string }> = {
  info: {
    container: 'bg-brand-peach/10 border-brand-peach/30 text-brand-peach',
    icon: 'info',
  },
  warning: {
    container: 'bg-warning-bg border-warning/40 text-warning',
    icon: 'warning',
  },
  success: {
    container: 'bg-positive/10 border-positive/30 text-positive',
    icon: 'check_circle',
  },
  error: {
    container: 'bg-brand-orange/10 border-brand-orange/30 text-brand-orange',
    icon: 'error',
  },
}

export interface AlertProps {
  variant?: AlertVariant
  title?: string
  children: ReactNode
  icon?: string
  hideIcon?: boolean
  role?: 'alert' | 'status' | 'note'
  className?: string
}

export function Alert({
  variant = 'info',
  title,
  children,
  icon,
  hideIcon = false,
  role,
  className = '',
}: AlertProps) {
  const styles = variantStyles[variant]
  const iconName = icon ?? styles.icon
  const resolvedRole = role ?? (variant === 'error' ? 'alert' : undefined)

  return (
    <div
      role={resolvedRole}
      className={`flex min-w-0 items-start gap-3 border p-3 sm:p-4 ${styles.container} ${className}`}
    >
      {!hideIcon ? (
        <span className="material-symbols-outlined mt-0.5 shrink-0 !text-[20px]" aria-hidden="true">
          {iconName}
        </span>
      ) : null}
      <div className="min-w-0 flex-1 [overflow-wrap:anywhere]">
        {title ? <h3 className="text-sm font-semibold leading-5">{title}</h3> : null}
        <div className={`text-sm leading-5 ${title ? 'mt-1 text-content-secondary' : ''}`}>{children}</div>
      </div>
    </div>
  )
}
