import { useEffect, useRef, useState } from 'react'

export type CopyButtonSize = 'xs' | 'sm'

export interface CopyButtonProps {
  value: string
  ariaLabel: string
  title?: string
  copiedLabel?: string
  size?: CopyButtonSize
  disabled?: boolean
  onCopy?: () => Promise<boolean> | boolean
  className?: string
}

const SIZE_CLASSES: Record<CopyButtonSize, string> = {
  xs: 'h-6 w-6',
  sm: 'h-7 w-7',
}

const ICON_CLASSES: Record<CopyButtonSize, string> = {
  xs: '!text-[13px]',
  sm: '!text-[14px]',
}

const COPIED_RESET_MS = 1_800

/**
 * Compact sharp-edged copy icon button aligned with InsightsLinkButton sizing
 * and Plether's palette, with transient green checkmark feedback.
 */
export function CopyButton({
  value,
  ariaLabel,
  title,
  copiedLabel = 'Copied',
  size = 'xs',
  disabled = false,
  onCopy,
  className = '',
}: CopyButtonProps) {
  const [copied, setCopied] = useState(false)
  const [copySequence, setCopySequence] = useState(0)
  const timerRef = useRef<number | null>(null)
  const mountedRef = useRef(true)

  useEffect(() => {
    mountedRef.current = true
    return () => {
      mountedRef.current = false
      if (timerRef.current !== null) {
        window.clearTimeout(timerRef.current)
        timerRef.current = null
      }
    }
  }, [])

  function showCopiedFeedback() {
    if (!mountedRef.current) return
    setCopied(true)
    setCopySequence((current) => current + 1)
    if (timerRef.current !== null) {
      window.clearTimeout(timerRef.current)
    }
    timerRef.current = window.setTimeout(() => {
      setCopied(false)
      timerRef.current = null
    }, COPIED_RESET_MS)
  }

  function handleCopy() {
    if (disabled) return
    if (onCopy) {
      void Promise.resolve(onCopy())
        .then(ok => {
          if (ok) showCopiedFeedback()
        })
        .catch(() => undefined)
      return
    }
    if (typeof navigator !== 'undefined' && 'clipboard' in navigator && typeof navigator.clipboard.writeText === 'function') {
      void navigator.clipboard.writeText(value).catch(() => undefined)
    }
    showCopiedFeedback()
  }

  return (
    <button
      type="button"
      disabled={disabled}
      data-copied={copied ? 'true' : 'false'}
      aria-label={copied ? `${ariaLabel} (${copiedLabel})` : ariaLabel}
      title={copied ? copiedLabel : (title ?? ariaLabel)}
      onClick={handleCopy}
      className={[
        'relative inline-flex shrink-0 items-center justify-center border transition-[color,background-color,border-color,box-shadow] duration-[240ms] ease-[cubic-bezier(0.22,1,0.36,1)] motion-reduce:transition-none focus-visible:outline focus-visible:outline-2 focus-visible:outline-offset-2 focus-visible:outline-[#FFAB96] disabled:cursor-not-allowed disabled:opacity-50',
        copied
          ? 'border-positive/60 bg-positive/10 text-positive'
          : 'border-brand-border/35 bg-surface-muted text-content-secondary enabled:hover:border-[#FFAB96] enabled:hover:bg-[#3B212D] enabled:hover:text-[#FFAB96] enabled:hover:shadow-[0_0_12px_-3px_rgba(255,171,150,0.32)]',
        SIZE_CLASSES[size],
        className,
      ]
        .filter(Boolean)
        .join(' ')}
    >
      {copied ? (
        <>
          <span
            key={`check-${String(copySequence)}`}
            aria-hidden="true"
            className={`copy-button-check-enter material-symbols-outlined !leading-none motion-reduce:animate-none ${ICON_CLASSES[size]}`}
          >
            check
          </span>
          <span
            key={`ring-${String(copySequence)}`}
            aria-hidden="true"
            className="copy-button-ring motion-reduce:hidden"
          />
        </>
      ) : (
        <span
          aria-hidden="true"
          className={`${copySequence > 0 ? 'copy-button-icon-return ' : ''}material-symbols-outlined !leading-none motion-reduce:animate-none ${ICON_CLASSES[size]}`}
        >
          content_copy
        </span>
      )}
    </button>
  )
}
