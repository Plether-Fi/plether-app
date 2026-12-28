import { getInsightsTxUrl } from '../../utils/insights'
import { externalLinkRel } from '../../utils/firstPartyLink'
import { CopyButton } from './CopyButton'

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

function formatShortHash(hash: string): string {
  if (hash.length <= 12) return hash
  return `${hash.slice(0, 6)}…${hash.slice(-4)}`
}

/**
 * Standardized transaction hash UI element across the app:
 * - Shortened monospace external link to Plether Insights with the shared
 *   animated left-to-right hover underline.
 * - Bordered CopyButton beside the hash with hover glow, checkmark pop, and pulse ring.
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
        rel={externalLinkRel(resolvedHref)}
        aria-label={ariaLabel}
        title={resolvedTitle}
        className={[
          'group inline-flex min-w-0 items-center truncate py-[3px] font-mono transition-colors hover:text-[#FFAB96] focus-visible:outline focus-visible:outline-2 focus-visible:outline-offset-2 focus-visible:outline-[#FFAB96]',
          TONE_CLASSES[tone],
          SIZE_CLASSES[size],
          linkClassName,
        ]
          .filter(Boolean)
          .join(' ')}
      >
        <span className="button-underline-label">{formatShortHash(hash)}</span>
      </a>
      <CopyButton value={hash} ariaLabel={copyAriaLabel} size="xs" />
    </span>
  )
}
