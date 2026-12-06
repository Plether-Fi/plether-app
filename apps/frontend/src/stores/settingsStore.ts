import { create } from 'zustand'
import { devtools, persist } from 'zustand/middleware'
import {
  setAnalyticsConsentPreference,
  type AnalyticsConsentPreference,
} from '../analytics/client'
import { STORAGE_KEYS } from '../config/constants'

export const CURRENT_LEGAL_VERSION = 'december-2026'

interface SettingsState {
  riskAccepted: boolean
  legalAcceptedVersion: string | null
  legalAcceptedAt: string | null
  analyticsConsent: AnalyticsConsentPreference
  sepoliaWelcomeDismissed: boolean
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
        riskAccepted: false,
        legalAcceptedVersion: null,
        legalAcceptedAt: null,
        analyticsConsent: 'unset',
        sepoliaWelcomeDismissed: false,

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
    { name: 'SettingsStore', enabled: import.meta.env.DEV }
  )
)
