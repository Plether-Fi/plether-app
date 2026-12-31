import { analyticsBundle } from '../analytics/bundle'
import messages from './en.json'

export const { useMessages } = /* @__PURE__ */ analyticsBundle(messages)
export type Messages = ReturnType<typeof useMessages>
