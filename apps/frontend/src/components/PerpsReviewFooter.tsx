import { PERPS_SETTLEMENT_TOKEN_LABEL } from '../contracts/perpsAddresses'
import type { PerpsAnalyticsProperties } from '../analytics/perps'
import type { PerpsReviewChange } from '../utils/perpsReviewChanges'
import { Button, ModalActions } from './ui'
import type { ReactNode } from 'react'

interface PerpsReviewFooterProps {
  commitmentCarryAssets?: string
  recoveringOracle?: boolean
  preparing: boolean
  refreshing: boolean
  slow: boolean
  error?: string
  changes: PerpsReviewChange[]
  canConfirm: boolean
  direction: 'long' | 'short'
  onConfirm: () => void
  onCancel: () => void
  onRetry?: () => void
  gasReview?: ReactNode
  analyticsProperties?: PerpsAnalyticsProperties
}

export function PerpsReviewFooter({
  commitmentCarryAssets,
  recoveringOracle = false,
  preparing,
  refreshing,
  slow,
  error,
  changes,
  canConfirm,
  direction,
  onConfirm,
  onCancel,
  onRetry,
  gasReview,
  analyticsProperties,
}: PerpsReviewFooterProps) {
  const statusBanner = (
    <>
      <div role="status" aria-live="polite" aria-atomic="true" className="text-sm text-content-secondary">
        {preparing ? (
          <p>
            {recoveringOracle
              ? 'Updating market price…'
              : slow
                ? 'Network is taking longer than usual.'
                : refreshing
                  ? 'Updating review. Previous values remain visible until checks finish.'
                  : 'Checking your order before confirmation.'}
          </p>
        ) : error ? (
          <p className="whitespace-pre-line [overflow-wrap:anywhere] text-brand-orange">
            {error.split('\n\n').map((part) => (
              <span key={part} className="block">{part}</span>
            ))}
          </p>
        ) : changes.length > 0 ? (
          <>
            <p className="font-semibold text-content-primary">
              Order updated. Review the changes before confirming.
            </p>
            <ul tabIndex={0} aria-label="Updated order terms" className="mt-2 max-h-40 space-y-1 overflow-y-auto">
              {changes.map((change) => (
                <li key={change.label} className="break-words">
                  {change.label}: {change.before} → {change.after}
                </li>
              ))}
            </ul>
          </>
        ) : null}
      </div>
      {gasReview}
      {commitmentCarryAssets ? (
        <p className="text-sm text-content-secondary">
          Carry collected when the order is committed: {commitmentCarryAssets} {PERPS_SETTLEMENT_TOKEN_LABEL}.
        </p>
      ) : null}
      {!preparing && error && onRetry ? (
        <div>
          <Button size="sm" variant="secondary" onClick={onRetry}>
            Retry review
          </Button>
        </div>
      ) : null}
    </>
  )

  return (
    <ModalActions
      above={statusBanner}
      secondary={
        <Button
          variant="secondary"
          analyticsId="cancel_review"
          analyticsProperties={analyticsProperties}
          onClick={onCancel}
        >
          Cancel
        </Button>
      }
      primary={
        <Button
          variant={direction === 'short' ? 'danger' : 'primary'}
          isLoading={preparing}
          aria-busy={preparing}
          disabled={!canConfirm || !!error}
          analyticsId="confirm_commit"
          analyticsProperties={analyticsProperties}
          onClick={onConfirm}
        >
          {preparing
            ? recoveringOracle
              ? 'Updating market price…'
              : refreshing
                ? 'Updating review…'
                : 'Checking order…'
            : changes.length > 0
              ? 'Confirm updated order'
              : 'Confirm commit'}
        </Button>
      }
    />
  )
}
