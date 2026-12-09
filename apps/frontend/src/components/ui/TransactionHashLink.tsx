import { useEffect, useRef, useState } from 'react'
import { getInsightsTxUrl } from '../../utils/insights'

export type TransactionHashLinkSize = 'xs' | 'sm' | 'md'
export type TransactionHashLinkTone = 'secondary' | 'primary'

export interface TransactionHashLinkProps {
  hash: string
  href?: string
  ariaLabel?: string
  title?: string
  copyAriaLabel?: string
  size?: TransactionHashLinkSize
  tone?: TransactionHashLinkTone
  className?: string
  linkClassName?: string
}

const SIZE_CLASSES: Record<TransactionHashLinkSize, string> = {
  xs: 'text-[11px]',
  sm: 'text-xs',
  md: 'text-sm',
}

const TONE_CLASSES: Record<TransactionHashLinkTone, string> = {
  secondary: 'text-content-secondary',
  primary: 'text-content-primary',
}

const COPIED_RESET_MS = 1_800

function formatShortHash(hash: string): string {
  if (hash.length <= 12) return hash
  return `${hash.slice(0, 6)}…${hash.slice(-4)}`
}

/**
 * Standardized transaction hash UI element across the app:
 * - Shortened monospace hash rendered as an underlined external link to Plether Insights
 *   (matching the Perps History table style, without a separate Insights button).
 * - Inline borderless copy icon beside the hash (matching the confirmation modal)
 *   with transient checkmark feedback.
 */
export function TransactionHashLink({
  hash,
  href,
  ariaLabel = 'Open transaction on Plether Insights',
  title,
  copyAriaLabel = 'Copy tx hash',
  size = 'xs',
  tone = 'secondary',
  className = '',
  linkClassName = '',
}: TransactionHashLinkProps) {
  const [copied, setCopied] = useState(false)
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

  function handleCopy() {
    if (
      typeof navigator !== 'undefined' &&
      'clipboard' in navigator &&
      typeof navigator.clipboard.writeText === 'function'
    ) {
      void navigator.clipboard.writeText(hash).catch(() => undefined)
    }
    if (!mountedRef.current) return
    setCopied(true)
    if (timerRef.current !== null) {
      window.clearTimeout(timerRef.current)
    }
    timerRef.current = window.setTimeout(() => {
      setCopied(false)
      timerRef.current = null
    }, COPIED_RESET_MS)
  }

  const resolvedHref = href ?? getInsightsTxUrl(hash)
  const resolvedTitle = title ?? `Open ${hash} on Plether Insights`

  return (
    <span
      className={[
        'inline-flex min-w-0 max-w-full items-center gap-1.5 whitespace-nowrap',
        className,
      ]
        .filter(Boolean)
        .join(' ')}
    >
      <a
        href={resolvedHref}
        target="_blank"
        rel="noopener noreferrer"
        aria-label={ariaLabel}
        title={resolvedTitle}
        className={[
          'min-w-0 truncate font-mono underline decoration-brand-border/40 underline-offset-4 transition-colors hover:text-[#FFAB96] hover:decoration-[#FFAB96] focus-visible:outline focus-visible:outline-2 focus-visible:outline-offset-2 focus-visible:outline-[#FFAB96]',
          TONE_CLASSES[tone],
          SIZE_CLASSES[size],
          linkClassName,
        ]
          .filter(Boolean)
          .join(' ')}
      >
        {formatShortHash(hash)}
      </a>
      <button
        type="button"
        aria-label={copied ? `${copyAriaLabel} (Copied)` : copyAriaLabel}
        title={copied ? 'Copied' : copyAriaLabel}
        onClick={handleCopy}
        className={[
          'inline-flex h-4 w-4 shrink-0 items-center justify-center transition-colors focus-visible:outline focus-visible:outline-2 focus-visible:outline-offset-2 focus-visible:outline-[#FFAB96]',
          copied ? 'text-positive' : 'text-content-secondary/70 hover:text-[#FFAB96]',
        ].join(' ')}
      >
        <span aria-hidden="true" className="material-symbols-outlined !text-[14px] !leading-none">
          {copied ? 'check' : 'content_copy'}
        </span>
      </button>
    </span>
  )
}
