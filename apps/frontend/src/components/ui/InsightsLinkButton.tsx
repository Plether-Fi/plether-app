import type { ReactNode } from 'react'
import { externalLinkRel } from '../../utils/firstPartyLink'

export type InsightsLinkButtonSize = 'xs' | 'sm' | 'md'

export interface InsightsLinkButtonProps {
  href: string
  children?: ReactNode
  size?: InsightsLinkButtonSize
  ariaLabel?: string
  title?: string
  className?: string
}

const SIZE_CLASSES: Record<InsightsLinkButtonSize, string> = {
  xs: 'h-6 gap-1 px-2 text-[11px]',
  sm: 'h-7 gap-1.5 px-2.5 text-xs',
  md: 'h-9 gap-2 px-3.5 text-sm',
}

const ICON_CLASSES: Record<InsightsLinkButtonSize, string> = {
  xs: '!text-[13px]',
  sm: '!text-[14px]',
  md: '!text-[16px]',
}

/**
 * Reusable bordered external link button for Plether Insights URLs across the
 * main trading app (transactions, wallets, trading accounts, contracts, ops).
 */
export function InsightsLinkButton({
  href,
  children = 'Insights',
  size = 'sm',
  ariaLabel,
  title,
  className = '',
}: InsightsLinkButtonProps) {
  return (
    <a
      href={href}
      target="_blank"
      rel={externalLinkRel(href)}
      aria-label={ariaLabel}
      title={title ?? ariaLabel ?? 'Open on Plether Insights'}
      className={[
        'inline-flex shrink-0 items-center justify-center whitespace-nowrap border border-brand-border/35 bg-surface-muted font-medium leading-none text-content-primary transition-[color,background-color,border-color,box-shadow] duration-[240ms] ease-[cubic-bezier(0.22,1,0.36,1)] hover:border-[#FFAB96] hover:bg-[#3B212D] hover:text-[#FFAB96] hover:shadow-[0_0_12px_-3px_rgba(255,171,150,0.32)] motion-reduce:transition-none focus-visible:outline focus-visible:outline-2 focus-visible:outline-offset-2 focus-visible:outline-[#FFAB96]',
        SIZE_CLASSES[size],
        className,
      ]
        .filter(Boolean)
        .join(' ')}
    >
      <span>{children}</span>
      <span
        aria-hidden="true"
        className={`material-symbols-outlined !leading-none ${ICON_CLASSES[size]}`}
      >
        open_in_new
      </span>
    </a>
  )
}
