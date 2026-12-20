import { Alert } from './Alert'
import { Button } from './Button'
import { ModalActions } from './ModalActions'
import { ModalStepList } from './ModalStepList'
import { getLoadingProgress, type LoadingStep } from './loadingProgress'
import { externalLinkRel } from '../../utils/firstPartyLink'

export type { LoadingStep }

export interface LoadingScreenProps {
  title?: string
  steps: LoadingStep[]
  errorMessage?: string
  supportReference?: string
  errorCode?: string
  onClose?: () => void
  onRetry?: () => void
  transactionUrl?: string
}

export function LoadingScreen({
  title = 'Your request is being processed.',
  steps,
  errorMessage,
  supportReference,
  errorCode,
  onRetry,
  transactionUrl,
}: LoadingScreenProps) {
  const { hasError, isComplete, progress } = getLoadingProgress(steps, errorMessage)
  const hasFooterActions = (hasError && Boolean(onRetry)) || ((isComplete || hasError) && Boolean(transactionUrl))

  return (
    <div className="flex min-h-0 w-full flex-col">
      <div className="shrink-0 h-1 w-full bg-brand-border/25">
        <div
          className={`h-full transition-all duration-500 ${
            hasError ? 'bg-brand-orange' : isComplete ? 'bg-positive' : 'bg-warning'
          }`}
          style={{ width: `${String(progress)}%` }}
        />
      </div>

      <div className="flex min-w-0 shrink-0 items-start justify-between gap-3 panel-padding-x pt-4 pb-0 sm:pt-6">
        <h2 className="min-w-0 text-lg font-semibold leading-6 text-content-primary">{title}</h2>
      </div>

      <div className="min-h-0 space-y-4 overflow-y-auto overscroll-contain panel-padding">
        <ModalStepList steps={steps} numbered dimAfterError />
        {hasError && errorMessage ? (
          <Alert variant="error" hideIcon>
            <p className="whitespace-pre-line">{errorMessage}</p>
            {errorCode ? <p className="mt-2 text-xs text-content-secondary">Reason code: {errorCode}</p> : null}
            {supportReference ? (
              <p className="mt-2 text-xs text-content-secondary">
                Support reference: <code className="select-all [overflow-wrap:anywhere]">{supportReference}</code>
              </p>
            ) : null}
          </Alert>
        ) : null}
      </div>

      {hasFooterActions ? (
        <div className="shrink-0 border-t border-brand-border/25 bg-surface-panel panel-padding-x py-4">
          <ModalActions
            secondary={
              hasError && onRetry && transactionUrl ? (
                <Button variant="secondary" onClick={onRetry}>Try again</Button>
              ) : undefined
            }
            primary={
              (isComplete || hasError) && transactionUrl ? (
                <a
                  href={transactionUrl}
                  target="_blank"
                  rel={externalLinkRel(transactionUrl)}
                  className="group inline-flex min-h-11 w-full items-center justify-center gap-2 border border-positive bg-positive px-4 py-2 text-base font-medium text-app-bg transition-[color,background-color,border-color,box-shadow] duration-[260ms] ease-[cubic-bezier(0.22,1,0.36,1)] hover:border-[#00CC77] hover:bg-[#00CC77] hover:shadow-[0_0_18px_-4px_rgba(0,255,153,0.45)] motion-reduce:transition-none"
                >
                  <span className="button-underline-label">Show transaction</span>
                  <span className="material-symbols-outlined text-lg" aria-hidden="true">open_in_new</span>
                </a>
              ) : hasError && onRetry ? (
                <Button variant="accent" onClick={onRetry}>Try again</Button>
              ) : undefined
            }
          />
        </div>
      ) : null}
    </div>
  )
}
