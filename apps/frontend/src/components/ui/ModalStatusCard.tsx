import type { MouseEvent, ReactNode } from 'react'
import { SuccessIcon } from './SuccessIcon'

export type ModalStatusTone = 'pending' | 'success' | 'error'

export interface ModalStatusCardProps {
  tone: ModalStatusTone
  title: ReactNode
  description?: ReactNode
  icon?: ReactNode
  progressPercent?: number
  progressLabel?: string
  backgroundEffect?: ReactNode
  children?: ReactNode
  onClick?: (event: MouseEvent<HTMLButtonElement>) => void
  interactiveAriaLabel?: string
  className?: string
  descriptionAlign?: 'center' | 'left'
}

function PendingRing({
  progressPercent,
  progressLabel = 'Progress',
}: {
  progressPercent?: number
  progressLabel?: string
}) {
  if (progressPercent === undefined) {
    return (
      <div className="relative h-14 w-14 shrink-0">
        <div className="absolute inset-0 rounded-full border-4 border-brand-peach/20 border-t-brand-peach animate-spin" />
      </div>
    )
  }

  const radius = 22
  const circumference = 2 * Math.PI * radius
  const normalizedProgress = Math.max(0, Math.min(100, progressPercent))
  const strokeDashoffset = circumference * (1 - normalizedProgress / 100)

  return (
    <div
      className="relative h-14 w-14 shrink-0"
      role="progressbar"
      aria-label={progressLabel}
      aria-valuemin={0}
      aria-valuemax={100}
      aria-valuenow={Math.round(normalizedProgress)}
    >
      <svg className="h-14 w-14 -rotate-90" viewBox="0 0 56 56" aria-hidden="true">
        <circle
          className="fill-none stroke-brand-peach/20"
          cx="28"
          cy="28"
          r={radius}
          strokeWidth="4"
        />
        <circle
          className="fill-none stroke-brand-peach"
          cx="28"
          cy="28"
          r={radius}
          strokeWidth="4"
          strokeLinecap="round"
          style={{
            strokeDasharray: circumference,
            strokeDashoffset,
            transition: 'stroke-dashoffset 200ms linear',
          }}
        />
      </svg>
    </div>
  )
}

function ErrorIcon() {
  return (
    <span
      className="flex h-14 w-14 shrink-0 items-center justify-center rounded-full border border-brand-orange/45 bg-brand-orange/15 text-brand-orange"
      aria-hidden="true"
    >
      <span className="material-symbols-outlined text-3xl">close</span>
    </span>
  )
}

export function ModalStatusCard({
  tone,
  title,
  description,
  icon,
  progressPercent,
  progressLabel,
  backgroundEffect,
  children,
  onClick,
  interactiveAriaLabel,
  className = '',
  descriptionAlign = 'center',
}: ModalStatusCardProps) {
  const frameClass =
    tone === 'error'
      ? 'border-brand-orange/40 bg-brand-orange/10'
      : 'border-brand-border/20 bg-app-bg'
  const titleToneClass = tone === 'error' ? 'text-brand-orange' : 'text-content-primary'
  const baseClass = `relative isolate flex min-h-48 min-w-0 flex-col items-center justify-center overflow-hidden border px-5 py-7 text-center sm:px-6 sm:py-8 ${frameClass} ${className}`

  const resolvedIcon =
    icon ??
    (tone === 'success' ? (
      <SuccessIcon className="relative z-10" />
    ) : tone === 'error' ? (
      <ErrorIcon />
    ) : (
      <PendingRing progressPercent={progressPercent} progressLabel={progressLabel} />
    ))

  const content = (
    <>
      {backgroundEffect}
      {resolvedIcon}
      <div className={`relative z-10 mt-5 max-w-full text-xl font-semibold leading-7 ${titleToneClass}`}>
        {title}
      </div>
      {description ? (
        <div
          className={`relative z-10 mt-2 w-full min-w-0 max-w-xl whitespace-pre-line [overflow-wrap:anywhere] text-sm leading-6 text-content-secondary ${
            descriptionAlign === 'left' ? 'text-left' : 'text-center'
          }`}
        >
          {description}
        </div>
      ) : null}
      {children ? <div className="relative z-10 mt-4 w-full min-w-0 max-w-xl">{children}</div> : null}
    </>
  )

  if (onClick) {
    return (
      <button
        type="button"
        onClick={onClick}
        aria-label={interactiveAriaLabel}
        className={`${baseClass} w-full cursor-pointer focus-visible:outline-2 focus-visible:outline-offset-2 focus-visible:outline-positive`}
      >
        {content}
      </button>
    )
  }

  return <div className={baseClass}>{content}</div>
}
