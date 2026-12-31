import { useMessages } from '../i18n/analytics'
import type { ReactNode } from 'react'
import { Link, useInRouterContext } from 'react-router-dom'
import { isConcreteOracleUpdateId, oracleUpdatePath } from '../api'

export interface OraclePriceLinkProps {
  /** Specific numeric oracle publication ID (or `'latest'` when explicitly desired). */
  updateId?: string | null
  children: ReactNode
  className?: string
  /** Keep the caller's text color (e.g. green/orange hero mark) instead of default peach link styling. */
  preserveColor?: boolean
  /**
   * Allow falling back to `/oracle/updates/latest` when `updateId` is absent or invalid.
   * Keep `false` (default) for historical execution prices so an unresolved update ID
   * renders plain text instead of linking to an unrelated current price update.
   */
  allowLatestFallback?: boolean
  title?: string
}

const BASE_LINK_CLASS =
  'underline decoration-brand-peach/55 underline-offset-2 transition-colors hover:text-brand-peach hover:decoration-brand-peach'

const DEFAULT_COLOR_CLASS = 'text-brand-peach'

/**
 * Links a displayed PLXY oracle price to its dedicated Oracle Publication
 * detail page (`/oracle/updates/:id`). For historical prices without a resolved
 * publication ID, renders plain text unless `allowLatestFallback` is explicitly set.
 */
export function OraclePriceLink({
  updateId,
  children,
  className,
  preserveColor = false,
  allowLatestFallback = false,
  title,
}: OraclePriceLinkProps) {
  const i18n = useMessages()
  const inRouter = useInRouterContext()
  const trimmedId = updateId?.trim()
  const concreteId = isConcreteOracleUpdateId(trimmedId) ? trimmedId : null
  const explicitLatest = trimmedId?.toLowerCase() === 'latest'
  const shouldLink = concreteId !== null || explicitLatest || allowLatestFallback

  if (!shouldLink) {
    return (
      <span className={className} title={title}>
        {children}
      </span>
    )
  }

  const to = oracleUpdatePath(concreteId ?? 'latest')
  const resolvedTitle =
    title ??
    (concreteId !== null
      ? i18n.t('analytics.inspectOraclePublication', { concreteId })
      : i18n.t('analytics.inspectLatestOraclePublication'))
  const mergedClass = [BASE_LINK_CLASS, preserveColor ? '' : DEFAULT_COLOR_CLASS, className ?? '']
    .filter(Boolean)
    .join(' ')

  if (!inRouter) {
    return (
      <a href={to} className={mergedClass} title={resolvedTitle}>
        {children}
      </a>
    )
  }

  return (
    <Link to={to} className={mergedClass} title={resolvedTitle}>
      {children}
    </Link>
  )
}
