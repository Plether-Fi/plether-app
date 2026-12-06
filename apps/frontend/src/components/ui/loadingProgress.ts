import type { ModalStepItem } from './ModalStepList'

export type LoadingStep = Pick<ModalStepItem, 'label' | 'status'>

export function getLoadingProgress(steps: readonly LoadingStep[], errorMessage?: string) {
  const errorIndex = steps.findIndex((s) => s.status === 'error')
  const hasError = errorIndex !== -1 || Boolean(errorMessage)
  const isComplete = steps.length > 0 && steps.every((s) => s.status === 'completed')
  const completedCount = steps.filter((s) => s.status === 'completed').length
  const progress = hasError || isComplete
    ? 100
    : ((1 + completedCount) / (steps.length + 1)) * 100
  return { hasError, isComplete, progress }
}
