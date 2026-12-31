import { analyticsBundle } from '../analytics/bundle'
import results from '../results/en.json'
import messages from './en.json'

export const { useMessages, englishMessages } = /* @__PURE__ */ analyticsBundle({ ...messages, 'results.tier': results['results.tier'] })
export type Messages = typeof englishMessages
