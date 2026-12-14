import { useAccount } from 'wagmi'
import { Alert, Button, Modal, ModalActions, ModalStepList, TransactionHashLink } from './ui'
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

  const isVisible = Boolean(isOpen && currentTx)

  const retryCallback = currentTx ? getRetryCallback(currentTx.id) : undefined
  const canRetry = currentTx?.status === 'failed' && Boolean(retryCallback)

  const handleRetry = () => {
    reset()
    retryCallback?.()
  }

  const transactionUrl = currentTx?.hash
    ? getExplorerTxUrl(currentTx.chainId ?? chainId, currentTx.hash)
    : undefined

  const { hasError, isComplete, progress } = currentTx
    ? getLoadingProgress(currentTx.steps, currentTx.errorMessage)
    : { hasError: false, isComplete: false, progress: 0 }

  const showTransactionLink = Boolean((isComplete || hasError) && currentTx?.hash && transactionUrl)
  const hasFooterActions = hasError && canRetry

  return (
    <Modal
      isOpen={isVisible}
      onClose={close}
      title={currentTx?.title}
      size="md"
      headerActions={
        currentTx ? (
          <TransactionNavigator
            currentIndex={currentIndex}
            total={transactions.length}
            onPrev={navigatePrev}
            onNext={navigateNext}
          />
        ) : undefined
      }
      headerContent={
        currentTx ? (
          <div className="h-1 w-full bg-brand-border/25">
            <div
              className={`h-full transition-all duration-500 ${
                hasError ? 'bg-brand-orange' : isComplete ? 'bg-positive' : 'bg-warning'
              }`}
              style={{ width: `${String(progress)}%` }}
            />
          </div>
        ) : undefined
      }
      footer={
        hasFooterActions ? (
          <ModalActions
            primary={<Button variant="accent" onClick={handleRetry}>Try again</Button>}
          />
        ) : undefined
      }
    >
      {currentTx ? (
        <div className="space-y-4">
          <ModalStepList steps={currentTx.steps} numbered dimAfterError />
          {showTransactionLink && currentTx.hash && transactionUrl ? (
            <div className="flex flex-wrap items-center justify-between gap-3 border border-brand-border/20 bg-app-bg px-3.5 py-2.5 text-sm">
              <span className="text-content-secondary">Transaction</span>
              <TransactionHashLink
                hash={currentTx.hash}
                href={transactionUrl}
                size="md"
                tone="primary"
                className="justify-end"
              />
            </div>
          ) : null}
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
      ) : null}
    </Modal>
  )
}
