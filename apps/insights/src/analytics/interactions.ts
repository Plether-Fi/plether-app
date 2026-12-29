import { trackInteraction } from './client'
import { isInteraction, type InteractionAction } from './interactionTypes'

function record(action: InteractionAction, target: string) {
  if (isInteraction(action, target)) trackInteraction(action, target)
}

// Inspect the pre-click state, before React updates the selected/expanded
// attributes. This covers keyboard activation as well as pointer input.
function onClick(event: MouseEvent) {
  if (!(event.target instanceof Element)) return
  const control = event.target.closest<HTMLElement>('button, summary')
  if (!control || control.matches(':disabled, [aria-disabled="true"]')) return

  if (control.matches('.insights-tabs[role="tablist"] > [aria-selected="false"]')) {
    record('tab', control.dataset.insightsTab ?? 'section')
  } else if (control.matches('.insights-tabs[role="group"] > [aria-pressed="false"]')) {
    record('filter', control.closest<HTMLElement>('[data-insights-filter]')?.dataset.insightsFilter ?? 'group')
  } else if (control.matches('main button[aria-expanded="false"]')) {
    record('expand', control.dataset.insightsExpand ?? 'section')
  } else if (control.matches('main details:not([open]) > summary')) {
    record('expand', control.dataset.insightsExpand ?? 'details')
  }
}

function onChange(event: Event) {
  const input = event.target
  if (input instanceof HTMLSelectElement || (input instanceof HTMLInputElement && input.type === 'checkbox')) {
    const filter = input.closest<HTMLElement>('[data-insights-filter]')?.dataset.insightsFilter
    if (filter) record('filter', filter)
  } else if (input instanceof HTMLInputElement && input.matches('main input[type="search"]') && !input.form) {
    // Native change fires on commit rather than per keystroke. Search forms
    // classify their own successful submissions in the routing handlers.
    trackInteraction('search', 'list_search')
  }
}

export function installInteractions(): () => void {
  document.addEventListener('click', onClick, true)
  document.addEventListener('change', onChange, true)
  return () => {
    document.removeEventListener('click', onClick, true)
    document.removeEventListener('change', onChange, true)
  }
}
