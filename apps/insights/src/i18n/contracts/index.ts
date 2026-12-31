import { analyticsBundle } from '../analytics/bundle'
import messages from './en.json'

export const { useMessages, englishMessages } = /* @__PURE__ */ analyticsBundle(messages)
export type Messages = typeof englishMessages
