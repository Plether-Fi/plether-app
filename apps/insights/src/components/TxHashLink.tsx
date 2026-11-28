import { Link } from 'react-router-dom'
import { transactionPath, type TransactionRouteState } from '../api'
import { shortAddress } from '../utils/format'

export interface TxHashLinkProps {
  txHash: string
  /** Optional activity/event ID (`0x...:<logIndex>`) to deep-link to a specific execution log. */
  eventId?: string | null
  state?: TransactionRouteState | { from?: string; fromLabel?: string }
  className?: string
}

/**
 * Unified single-line transaction hash link for all Insights tables.
 * Always navigates directly to the internal `/tx/:txHash` breakdown page
 * without row-level Arbiscan or Copy icons (those live on the detail header).
 */
export function TxHashLink({ txHash, eventId, state, className }: TxHashLinkProps) {
  const normalized = txHash.trim().toLowerCase()
  const to = eventId ? transactionPath(normalized, eventId) : `/tx/${normalized}`
  return (
    <Link
      to={to}
      state={state}
      title={txHash}
      className={[
        'inline-block whitespace-nowrap font-mono text-xs text-brand-peach transition-colors hover:underline focus-visible:underline',
        className,
      ]
        .filter(Boolean)
        .join(' ')}
    >
      {shortAddress(txHash)}
    </Link>
  )
}
