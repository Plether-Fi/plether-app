export interface ModalStepperItem {
  id: string
  label: string
}

export interface ModalStepperProps {
  steps: readonly ModalStepperItem[]
  currentStepId: string
  className?: string
}

export function ModalStepper({ steps, currentStepId, className = '' }: ModalStepperProps) {
  const currentIndex = steps.findIndex((step) => step.id === currentStepId)
  const count = steps.length

  return (
    <div className={`relative ${className}`}>
      {count > 1
        ? Array.from({ length: count - 1 }, (_, index) => {
            const segmentWidth = 100 / count
            const leftPercent = segmentWidth * (index + 0.5)
            return (
              <div
                key={`connector-${String(index)}`}
                aria-hidden="true"
                className="absolute top-[7px] h-px bg-brand-border/35"
                style={{
                  left: `calc(${String(leftPercent)}% + 0.5rem)`,
                  width: `calc(${String(segmentWidth)}% - 1rem)`,
                }}
              />
            )
          })
        : null}
      <ol
        className="relative grid gap-2"
        style={{ gridTemplateColumns: `repeat(${String(Math.max(count, 1))}, minmax(0, 1fr))` }}
      >
        {steps.map((step, index) => {
          const isCurrent = index === currentIndex
          const isFuture = index > currentIndex
          const dotClassName = isCurrent
            ? 'border-brand-peach bg-brand-peach'
            : isFuture
              ? 'border-brand-border/30 bg-surface-panel'
              : 'border-content-secondary/50 bg-content-secondary/50'
          const labelClassName = isCurrent
            ? 'text-brand-peach'
            : isFuture
              ? 'text-content-secondary/50'
              : 'text-content-secondary'

          return (
            <li
              key={step.id}
              className="relative min-w-0 text-center"
              aria-current={isCurrent ? 'step' : undefined}
            >
              <div className="flex justify-center">
                <span className={`relative z-10 h-3.5 w-3.5 rounded-full border-2 ${dotClassName}`} />
              </div>
              <div className="mt-2.5 min-w-0">
                <div className={`text-xs font-semibold sm:text-sm ${labelClassName}`}>{step.label}</div>
              </div>
            </li>
          )
        })}
      </ol>
    </div>
  )
}
