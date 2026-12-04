import { describe, it, expect, beforeEach, vi } from 'vitest'

let useSettingsStore: typeof import('../settingsStore')['useSettingsStore']
let CURRENT_LEGAL_VERSION: typeof import('../settingsStore')['CURRENT_LEGAL_VERSION']
let hasAcceptedCurrentLegal: typeof import('../settingsStore')['hasAcceptedCurrentLegal']

describe('settingsStore', () => {
  beforeEach(async () => {
    // Observe the real initializer before any setter or test reset can hide it.
    localStorage.clear()
    vi.resetModules()
    ;({ useSettingsStore, CURRENT_LEGAL_VERSION, hasAcceptedCurrentLegal } = await import('../settingsStore'))
  })

  describe('initial state', () => {
    it('tracks risk and Sepolia welcome acceptance separately', () => {
      const state = useSettingsStore.getState()
      expect(state.riskAccepted).toBe(false)
      expect(state.sepoliaWelcomeDismissed).toBe(false)
    })
  })

  it('restores saved settings after a fresh module load without replacing independent disclaimers', async () => {
    useSettingsStore.getState().acceptRisk()

    vi.resetModules()
    const { useSettingsStore: restored } = await import('../settingsStore')
    expect(restored.getState()).toMatchObject({
      riskAccepted: true, sepoliaWelcomeDismissed: false,
    })
  })

  describe('disclaimers', () => {
    it('accepts mainnet risk without dismissing Sepolia welcome', () => {
      const { acceptRisk } = useSettingsStore.getState()
      acceptRisk()

      const state = useSettingsStore.getState()
      expect(state.riskAccepted).toBe(true)
      expect(state.sepoliaWelcomeDismissed).toBe(false)
    })

    it('dismisses Sepolia welcome without accepting mainnet risk', () => {
      const { dismissSepoliaWelcome } = useSettingsStore.getState()
      dismissSepoliaWelcome()

      const state = useSettingsStore.getState()
      expect(state.sepoliaWelcomeDismissed).toBe(true)
      expect(state.riskAccepted).toBe(false)
    })

    it('reopens the Sepolia welcome modal', () => {
      const { dismissSepoliaWelcome, openSepoliaWelcome } = useSettingsStore.getState()
      dismissSepoliaWelcome()
      openSepoliaWelcome()

      expect(useSettingsStore.getState().sepoliaWelcomeDismissed).toBe(false)
    })

    it('records the current legal version and requires re-acceptance for legacy booleans', () => {
      expect(hasAcceptedCurrentLegal({ riskAccepted: true, legalAcceptedVersion: null })).toBe(false)
      expect(hasAcceptedCurrentLegal({ riskAccepted: true, legalAcceptedVersion: '2026-03-legacy' })).toBe(false)

      useSettingsStore.getState().acceptRisk()
      const state = useSettingsStore.getState()
      expect(state.legalAcceptedVersion).toBe(CURRENT_LEGAL_VERSION)
      expect(state.legalAcceptedAt).toMatch(/^\d{4}-\d{2}-\d{2}T/)
      expect(hasAcceptedCurrentLegal(state)).toBe(true)
    })

    it('persists PostHog analytics consent choices and defaults to unset', async () => {
      expect(useSettingsStore.getState().analyticsConsent).toBe('unset')
      useSettingsStore.getState().setAnalyticsConsent('granted')
      expect(useSettingsStore.getState().analyticsConsent).toBe('granted')

      vi.resetModules()
      const { useSettingsStore: restored } = await import('../settingsStore')
      expect(restored.getState().analyticsConsent).toBe('granted')

      restored.getState().setAnalyticsConsent('denied')
      expect(restored.getState().analyticsConsent).toBe('denied')
    })
  })
})
