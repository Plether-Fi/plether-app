import { useMemo } from 'react'
import { useCatalog } from '..'
import { sandboxFormatters, type Metric } from '../../hedge/format'
import type { Hedge } from '../../hedge/simulation'
import messages from './en.json'

export function useMessages() {
  const { t, rich, locale, fmt } = useCatalog(messages)
  return useMemo(() => {
    function unit(hedge: Hedge, metric: Metric) {
      if (metric === 'months') return t('sandbox.unit.months')
      const { expenses } = hedge.input
      return expenses.length === 1 ? expenses[0].currency : t('sandbox.unit.start')
    }
    return { t, rich, locale, fmt, unit, ...sandboxFormatters({ locale, fmt }) }
  }, [t, rich, locale, fmt])
}

export type Messages = ReturnType<typeof useMessages>
