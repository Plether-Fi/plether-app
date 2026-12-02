import { create } from 'zustand'
import { devtools, persist } from 'zustand/middleware'
import {
  setAnalyticsConsentPreference,
  type AnalyticsConsentPreference,
} from '../analytics/client'
import { STORAGE_KEYS, DEFAULT_SLIPPAGE, MAX_SLIPPAGE, DEFAULT_MAX_PRICE_IMPACT, MAX_PRICE_IMPACT } from '../config/constants'

export const CURRENT_LEGAL_VERSION = '2026-12-mainnet-v1'

interface SettingsState {
  slippage: number
  maxPriceImpact: number
  riskAccepted: boolean
  legalAcceptedVersion: string | null
  legalAcceptedAt: string | null
  analyticsConsent: AnalyticsConsentPreference
  sepoliaWelcomeDismissed: boolean
  setSlippage: (slippage: number) => void
  setMaxPriceImpact: (maxPriceImpact: number) => void
  acceptRisk: () => void
  setAnalyticsConsent: (consent: 'granted' | 'denied') => void
  dismissSepoliaWelcome: () => void
  openSepoliaWelcome: () => void
}

export function hasAcceptedCurrentLegal(
  state: Pick<SettingsState, 'riskAccepted' | 'legalAcceptedVersion'>
): boolean {
  return state.riskAccepted && state.legalAcceptedVersion === CURRENT_LEGAL_VERSION
}

export const useSettingsStore = create<SettingsState>()(
  devtools(
    persist(
      (set) => ({
        slippage: DEFAULT_SLIPPAGE,
        maxPriceImpact: DEFAULT_MAX_PRICE_IMPACT,
        riskAccepted: false,
        legalAcceptedVersion: null,
        legalAcceptedAt: null,
        analyticsConsent: 'unset',
        sepoliaWelcomeDismissed: false,

        setSlippage: (slippage) =>
          set({ slippage: Math.min(slippage, MAX_SLIPPAGE) }),

        setMaxPriceImpact: (maxPriceImpact) =>
          set({ maxPriceImpact: Math.min(maxPriceImpact, MAX_PRICE_IMPACT) }),

        acceptRisk: () =>
          set({
            riskAccepted: true,
            legalAcceptedVersion: CURRENT_LEGAL_VERSION,
            legalAcceptedAt: new Date().toISOString(),
          }),

        setAnalyticsConsent: (analyticsConsent) => {
          set({ analyticsConsent })
          setAnalyticsConsentPreference(analyticsConsent)
        },

        dismissSepoliaWelcome: () => set({ sepoliaWelcomeDismissed: true }),

        openSepoliaWelcome: () => set({ sepoliaWelcomeDismissed: false }),
      }),
      {
        name: STORAGE_KEYS.SETTINGS,
      }
    ),
    { name: 'SettingsStore' }
  )
)
