import { useAccount } from 'wagmi'
import { Alert, Button, Modal, ModalActions, ModalStepList } from './ui'
import { getLoadingProgress } from './ui/loadingProgress'
import { useTransactionModal, useCurrentTransaction } from '../hooks/useTransactionModal'
import { useTransactionStore } from '../stores/transactionStore'
import { getExplorerTxUrl } from '../utils/explorer'

function TransactionNavigator({
  currentIndex,
  total,
  onPrev,
  onNext,
}: {
  currentIndex: number
  total: number
  onPrev: () => void
  onNext: () => void
}) {
  if (total <= 1) return null

  return (
    <div className="flex items-center gap-1 border border-brand-border/25 bg-app-bg px-1 text-xs text-content-secondary">
      <button
        type="button"
        aria-label="Previous transaction"
        onClick={onPrev}
        disabled={currentIndex === 0}
        className="inline-flex h-8 w-8 items-center justify-center text-content-secondary transition-colors enabled:hover:text-brand-peach disabled:cursor-not-allowed disabled:opacity-30"
      >
        <span className="material-symbols-outlined text-base" aria-hidden="true">chevron_left</span>
      </button>
      <span className="px-1 font-mono tabular-nums">
        {currentIndex + 1}/{total}
      </span>
      <button
        type="button"
        aria-label="Next transaction"
        onClick={onNext}
        disabled={currentIndex === total - 1}
        className="inline-flex h-8 w-8 items-center justify-center text-content-secondary transition-colors enabled:hover:text-brand-peach disabled:cursor-not-allowed disabled:opacity-30"
      >
        <span className="material-symbols-outlined text-base" aria-hidden="true">chevron_right</span>
      </button>
    </div>
  )
}

export function TransactionModal() {
  const { chainId } = useAccount()
  const {
    isOpen,
    currentIndex,
    getRetryCallback,
    close,
    reset,
    navigatePrev,
    navigateNext,
  } = useTransactionModal()

  const transactions = useTransactionStore((s) => s.transactions)
  const currentTx = useCurrentTransaction()

  if (!isOpen || !currentTx) return null

  const retryCallback = getRetryCallback(currentTx.id)
  const canRetry = currentTx.status === 'failed' && Boolean(retryCallback)

  const handleRetry = () => {
    reset()
    retryCallback?.()
  }

  const transactionUrl = currentTx.hash
    ? getExplorerTxUrl(currentTx.chainId ?? chainId, currentTx.hash)
    : undefined

  const { hasError, isComplete, progress } = getLoadingProgress(
    currentTx.steps,
    currentTx.errorMessage,
  )

  const hasFooterActions = Boolean(
    (hasError && canRetry) || ((isComplete || hasError) && transactionUrl),
  )

  return (
    <Modal
      isOpen
      onClose={close}
      title={currentTx.title}
      size="md"
      headerActions={
        <TransactionNavigator
          currentIndex={currentIndex}
          total={transactions.length}
          onPrev={navigatePrev}
          onNext={navigateNext}
        />
      }
      headerContent={
        <div className="h-1 w-full bg-brand-border/25">
          <div
            className={`h-full transition-all duration-500 ${
              hasError ? 'bg-brand-orange' : isComplete ? 'bg-positive' : 'bg-warning'
            }`}
            style={{ width: `${String(progress)}%` }}
          />
        </div>
      }
      footer={
        hasFooterActions ? (
          <ModalActions
            secondary={
              hasError && canRetry && transactionUrl ? (
                <a
                  href={transactionUrl}
                  target="_blank"
                  rel="noopener noreferrer"
                  className="inline-flex min-h-11 w-full items-center justify-center gap-2 border border-brand-border/40 bg-app-bg px-4 py-2 text-base font-medium text-content-primary transition-all duration-200 hover:border-brand-peach hover:bg-surface-panel hover:underline hover:underline-offset-4"
                >
                  Show transaction
                  <span className="material-symbols-outlined text-lg" aria-hidden="true">open_in_new</span>
                </a>
              ) : undefined
            }
            primary={
              hasError && canRetry ? (
                <Button variant="accent" onClick={handleRetry}>Try again</Button>
              ) : isComplete && transactionUrl ? (
                <a
                  href={transactionUrl}
                  target="_blank"
                  rel="noopener noreferrer"
                  className="inline-flex min-h-11 w-full items-center justify-center gap-2 border border-positive bg-positive px-4 py-2 text-base font-medium text-app-bg transition-all duration-200 hover:border-[#00CC77] hover:bg-[#00CC77] hover:underline hover:underline-offset-4"
                >
                  Show transaction
                  <span className="material-symbols-outlined text-lg" aria-hidden="true">open_in_new</span>
                </a>
              ) : hasError && transactionUrl ? (
                <a
                  href={transactionUrl}
                  target="_blank"
                  rel="noopener noreferrer"
                  className="inline-flex min-h-11 w-full items-center justify-center gap-2 border border-brand-peach bg-brand-peach px-4 py-2 text-base font-medium text-app-bg transition-all duration-200 hover:border-brand-orange hover:bg-brand-orange hover:text-content-primary hover:underline hover:underline-offset-4"
                >
                  Show transaction
                  <span className="material-symbols-outlined text-lg" aria-hidden="true">open_in_new</span>
                </a>
              ) : undefined
            }
          />
        ) : undefined
      }
    >
      <div className="space-y-4">
        <ModalStepList steps={currentTx.steps} numbered dimAfterError />
        {hasError && currentTx.errorMessage ? (
          <Alert variant="error" hideIcon>
            <p className="whitespace-pre-line">{currentTx.errorMessage}</p>
            {currentTx.errorCode ? (
              <p className="mt-2 text-xs text-content-secondary">Reason code: {currentTx.errorCode}</p>
            ) : null}
            {currentTx.supportReference ? (
              <p className="mt-2 text-xs text-content-secondary">
                Support reference:{' '}
                <code className="select-all [overflow-wrap:anywhere]">{currentTx.supportReference}</code>
              </p>
            ) : null}
          </Alert>
        ) : null}
      </div>
    </Modal>
  )
}
