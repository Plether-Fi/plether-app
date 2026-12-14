import { type ReactNode } from 'react'
import { Tooltip, type TooltipDocsLink, type TooltipPosition } from './Tooltip'

interface InfoTooltipProps {
  content: ReactNode
  title?: ReactNode
  ariaLabel?: string
  position?: TooltipPosition
  docsLink?: TooltipDocsLink
}

export const INFO_TOOLTIP_PANEL_CLASS_NAME =
  'w-[320px] max-w-[calc(100vw-2rem)] whitespace-normal p-3.5 text-left leading-[1.55]'

export const INFO_TOOLTIP_TRIGGER_CLASS_NAME =
  "relative inline-flex h-4 w-4 shrink-0 cursor-help items-center justify-center rounded-full border border-brand-border/55 bg-surface-muted/60 text-[10px] font-semibold leading-none text-content-secondary transition-[color,background-color,border-color,box-shadow] duration-[200ms] ease-[cubic-bezier(0.22,1,0.36,1)] motion-reduce:transition-none after:absolute after:-inset-1.5 after:content-[''] hover:border-[#FFAB96]/80 hover:bg-[#FFAB96]/15 hover:text-[#FFAB96] focus-visible:border-[#FFAB96] focus-visible:bg-[#FFAB96]/15 focus-visible:text-[#FFAB96] focus-visible:outline-none focus-visible:shadow-[0_0_10px_-2px_rgba(255,171,150,0.45)] group-data-[tooltip-open=true]/tooltip:border-[#FFAB96] group-data-[tooltip-open=true]/tooltip:bg-[#FFAB96]/18 group-data-[tooltip-open=true]/tooltip:text-[#FFAB96] group-data-[tooltip-open=true]/tooltip:shadow-[0_0_12px_-2px_rgba(255,171,150,0.5)]"

export function InfoTooltip({
  content,
  title,
  ariaLabel = 'More information',
  position = 'top',
  docsLink,
}: InfoTooltipProps) {
  return (
    <Tooltip
      content={content}
      title={title}
      position={position}
      className={INFO_TOOLTIP_PANEL_CLASS_NAME}
      docsLink={docsLink}
    >
      <span
        className={INFO_TOOLTIP_TRIGGER_CLASS_NAME}
        aria-label={ariaLabel}
        tabIndex={0}
      >
        i
      </span>
    </Tooltip>
  )
}
