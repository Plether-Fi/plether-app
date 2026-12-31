import { analyticsBundle } from '../analytics/bundle'
import results from '../results/en.json'
import messages from './en.json'

export const { useMessages } = /* @__PURE__ */ analyticsBundle({ ...results, ...messages })
