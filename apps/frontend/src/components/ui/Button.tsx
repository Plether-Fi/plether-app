import { type ButtonHTMLAttributes, type MouseEvent, type ReactNode } from 'react'
import { trackPerpsButtonClicked } from '../../analytics/perps'
import type { AnalyticsProperties } from '../../analytics/client'

type ButtonVariant = 'primary' | 'accent' | 'secondary' | 'danger' | 'ghost'
type ButtonSize = 'sm' | 'md' | 'lg'

export interface ButtonProps extends ButtonHTMLAttributes<HTMLButtonElement> {
  variant?: ButtonVariant
  size?: ButtonSize
  isLoading?: boolean
  analyticsId?: string
  analyticsSurface?: string
  analyticsProperties?: AnalyticsProperties
  children: ReactNode
}

const variantStyles: Record<ButtonVariant, string> = {
  primary:
    'border border-positive bg-positive text-app-bg enabled:hover:border-[#00CC77] enabled:hover:bg-[#00CC77] enabled:hover:shadow-[0_0_18px_-4px_rgba(0,255,153,0.45)]',
  accent:
    'border border-brand-peach bg-brand-peach text-app-bg enabled:hover:border-brand-orange enabled:hover:bg-brand-orange enabled:hover:text-content-primary enabled:hover:shadow-[0_0_18px_-4px_rgba(255,87,45,0.45)]',
  secondary:
    'border border-brand-border/40 bg-app-bg text-content-primary enabled:hover:border-brand-peach enabled:hover:bg-surface-panel enabled:hover:shadow-[0_0_14px_-4px_rgba(255,171,150,0.28)]',
  danger:
    'border border-brand-orange bg-brand-orange text-content-primary enabled:hover:border-[#E84A24] enabled:hover:bg-[#E84A24] enabled:hover:shadow-[0_0_18px_-4px_rgba(255,87,45,0.45)]',
  ghost:
    'border border-transparent bg-transparent text-content-secondary enabled:hover:border-brand-border/25 enabled:hover:bg-[#3B212D] enabled:hover:text-content-primary',
}

const sizeStyles: Record<ButtonSize, string> = {
  sm: 'px-3 py-1.5 text-sm',
  md: 'px-4 py-2 text-base',
  lg: 'px-6 py-3 text-lg',
}

export function Button({
  variant = 'primary',
  size = 'md',
  isLoading = false,
  disabled,
  children,
  className = '',
  onClick,
  analyticsId,
  analyticsSurface = 'perps',
  analyticsProperties,
  ...props
}: ButtonProps) {
  function handleClick(event: MouseEvent<HTMLButtonElement>) {
    if (analyticsId) {
      trackPerpsButtonClicked(analyticsId, {
        surface: analyticsSurface,
        ...analyticsProperties,
      })
    }
    onClick?.(event)
  }

  return (
    <button
      disabled={disabled === true || isLoading}
      onClick={handleClick}
      className={`
        group inline-flex items-center justify-center gap-2 font-medium cursor-pointer
        transition-[color,background-color,border-color,box-shadow,filter] duration-[260ms] ease-[cubic-bezier(0.22,1,0.36,1)]
        enabled:active:brightness-95
        motion-reduce:transition-none
        disabled:opacity-50 disabled:cursor-not-allowed
        ${variantStyles[variant]}
        ${sizeStyles[size]}
        ${className}
      `}
      {...props}
    >
      {isLoading && (
        <div className="relative h-4 w-4 shrink-0">
          <div className="absolute inset-0 rounded-full border-2 border-current/30 border-t-current animate-spin" />
        </div>
      )}
      {/* Keep a stable element anchor when translation replaces label text. */}
      <span className="button-underline-label inline-flex items-center justify-center gap-2">{children}</span>
    </button>
  )
}
