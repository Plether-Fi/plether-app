import { create } from 'zustand'
import {
  gasPaymentPreferenceScopeKey,
  isGasPaymentPreferenceChosen,
  useGasPaymentPreference,
  type GasPaymentPreferenceScope,
} from '../perps-aa/gasPaymentPreference'

interface SponsoredTransactionsPromptState {
  isOpen: boolean
  sessionResolvedScopes: Partial<Record<string, true>>
  setOpen: (isOpen: boolean) => void
  markScopeSessionResolved: (scopeKey: string) => void
  reset: () => void
}

export const useSponsoredTransactionsPromptStore = create<SponsoredTransactionsPromptState>((set) => ({
  isOpen: false,
  sessionResolvedScopes: {},

  setOpen: (isOpen) => {
    set((state) => (state.isOpen === isOpen ? state : { isOpen }))
  },

  markScopeSessionResolved: (scopeKey) => {
    set((state) => (
      state.sessionResolvedScopes[scopeKey]
        ? state
        : {
            sessionResolvedScopes: {
              ...state.sessionResolvedScopes,
              [scopeKey]: true,
            },
          }
    ))
  },

  reset: () => {
    set({
      isOpen: false,
      sessionResolvedScopes: {},
    })
  },
}))

export function useSponsoredTransactionsChoicePending(
  scope: GasPaymentPreferenceScope | undefined,
): boolean {
  const gasPreference = useGasPaymentPreference(scope)
  const scopeKey = scope ? gasPaymentPreferenceScopeKey(scope) : undefined
  const sessionResolved = useSponsoredTransactionsPromptStore((state) => (
    scopeKey !== undefined && state.sessionResolvedScopes[scopeKey] === true
  ))

  if (scope === undefined) return false
  if (sessionResolved) return false
  return !isGasPaymentPreferenceChosen(gasPreference)
}
