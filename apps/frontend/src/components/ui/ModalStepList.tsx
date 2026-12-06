import { Spinner } from './Spinner'

export interface ModalStepItem {
  label: string
  detail?: string
  status: 'pending' | 'in_progress' | 'confirming' | 'completed' | 'error'
}

export interface ModalStepListProps {
  steps: readonly ModalStepItem[]
  numbered?: boolean
  dimAfterError?: boolean
  framed?: boolean
  className?: string
}

function ModalStepIndicator({ status }: { status: ModalStepItem['status'] }) {
  if (status === 'completed') {
    return (
      <span className="flex h-6 w-6 shrink-0 items-center justify-center rounded-full bg-positive text-app-bg">
        <span className="material-symbols-outlined text-base font-bold">check</span>
      </span>
    )
  }

  if (status === 'error') {
    return (
      <span className="flex h-6 w-6 shrink-0 items-center justify-center rounded-full bg-brand-orange text-app-bg">
        <span className="material-symbols-outlined text-base font-bold">close</span>
      </span>
    )
  }

  if (status === 'in_progress') {
    return <Spinner size="md" />
  }

  if (status === 'confirming') {
    return <Spinner size="md" variant="confirming" />
  }

  return <span className="h-6 w-6 shrink-0 rounded-full border-2 border-content-secondary/45" />
}

export function ModalStepList({
  steps,
  numbered = false,
  dimAfterError = false,
  framed = true,
  className = '',
}: ModalStepListProps) {
  const errorIndex = steps.findIndex((step) => step.status === 'error')

  return (
    <ol
      className={`space-y-4 ${framed ? 'border border-brand-border/20 bg-app-bg p-4' : ''} ${className}`}
    >
      {steps.map((step, index) => {
        const isAfterError = dimAfterError && errorIndex !== -1 && index > errorIndex
        const textTone =
          step.status === 'error'
            ? 'text-brand-orange'
            : step.status === 'confirming'
              ? 'text-positive'
              : step.status === 'in_progress' || step.status === 'completed'
                ? 'text-content-primary'
                : 'text-content-secondary'

        const labelText = numbered ? `${String(index + 1)}. ${step.label}` : step.label

        return (
          <li
            key={`${step.label}-${String(index)}`}
            className={`flex items-center gap-3.5 ${isAfterError ? 'opacity-25' : ''}`}
          >
            <ModalStepIndicator status={step.status} />
            {step.detail ? (
              <div className="min-w-0">
                <p className={`text-sm font-medium ${textTone}`}>{labelText}</p>
                <p className="mt-0.5 text-xs text-content-secondary">{step.detail}</p>
              </div>
            ) : (
              <span className={`min-w-0 text-sm font-medium ${textTone}`}>{labelText}</span>
            )}
          </li>
        )
      })}
    </ol>
  )
}
