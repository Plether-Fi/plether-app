import { describe, it, expect, beforeEach, vi } from 'vitest'
import {
  DEFAULT_SLIPPAGE,
  MAX_SLIPPAGE,
  DEFAULT_MAX_PRICE_IMPACT,
  MAX_PRICE_IMPACT,
} from '../../config/constants'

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
    it('has correct default slippage', () => {
      const { slippage } = useSettingsStore.getState()
      expect(slippage).toBe(DEFAULT_SLIPPAGE)
    })

    it('has correct default maxPriceImpact', () => {
      const { maxPriceImpact } = useSettingsStore.getState()
      expect(maxPriceImpact).toBe(DEFAULT_MAX_PRICE_IMPACT)
    })

    it('tracks risk and Sepolia welcome acceptance separately', () => {
      const state = useSettingsStore.getState()
      expect(state.riskAccepted).toBe(false)
      expect(state.sepoliaWelcomeDismissed).toBe(false)
    })
  })

  it('restores saved settings after a fresh module load without replacing independent disclaimers', async () => {
    useSettingsStore.getState().setSlippage(0.75)
    useSettingsStore.getState().setMaxPriceImpact(3)
    useSettingsStore.getState().acceptRisk()

    vi.resetModules()
    const { useSettingsStore: restored } = await import('../settingsStore')
    expect(restored.getState()).toMatchObject({
      slippage: 0.75, maxPriceImpact: 3,
      riskAccepted: true, sepoliaWelcomeDismissed: false,
    })
  })

  describe('setSlippage', () => {
    it('sets slippage to a valid value', () => {
      const { setSlippage } = useSettingsStore.getState()
      setSlippage(0.75)

      const { slippage } = useSettingsStore.getState()
      expect(slippage).toBe(0.75)
    })

    it('clamps slippage to MAX_SLIPPAGE when exceeded', () => {
      const { setSlippage } = useSettingsStore.getState()
      setSlippage(5.0)

      const { slippage } = useSettingsStore.getState()
      expect(slippage).toBe(MAX_SLIPPAGE)
    })

    it('allows setting slippage to exactly MAX_SLIPPAGE', () => {
      const { setSlippage } = useSettingsStore.getState()
      setSlippage(MAX_SLIPPAGE)

      const { slippage } = useSettingsStore.getState()
      expect(slippage).toBe(MAX_SLIPPAGE)
    })

    it('allows setting slippage to 0', () => {
      const { setSlippage } = useSettingsStore.getState()
      setSlippage(0)

      const { slippage } = useSettingsStore.getState()
      expect(slippage).toBe(0)
    })

    it('allows setting slippage to values below MAX_SLIPPAGE', () => {
      const { setSlippage } = useSettingsStore.getState()
      setSlippage(0.5)

      const { slippage } = useSettingsStore.getState()
      expect(slippage).toBe(0.5)
    })
  })

  describe('setMaxPriceImpact', () => {
    it('sets maxPriceImpact to a valid value', () => {
      const { setMaxPriceImpact } = useSettingsStore.getState()
      setMaxPriceImpact(3.0)

      const { maxPriceImpact } = useSettingsStore.getState()
      expect(maxPriceImpact).toBe(3.0)
    })

    it('clamps maxPriceImpact to MAX_PRICE_IMPACT when exceeded', () => {
      const { setMaxPriceImpact } = useSettingsStore.getState()
      setMaxPriceImpact(10.0)

      const { maxPriceImpact } = useSettingsStore.getState()
      expect(maxPriceImpact).toBe(MAX_PRICE_IMPACT)
    })

    it('allows setting maxPriceImpact to exactly MAX_PRICE_IMPACT', () => {
      const { setMaxPriceImpact } = useSettingsStore.getState()
      setMaxPriceImpact(MAX_PRICE_IMPACT)

      const { maxPriceImpact } = useSettingsStore.getState()
      expect(maxPriceImpact).toBe(MAX_PRICE_IMPACT)
    })

    it('allows setting maxPriceImpact to 0', () => {
      const { setMaxPriceImpact } = useSettingsStore.getState()
      setMaxPriceImpact(0)

      const { maxPriceImpact } = useSettingsStore.getState()
      expect(maxPriceImpact).toBe(0)
    })

    it('allows setting maxPriceImpact to values below MAX_PRICE_IMPACT', () => {
      const { setMaxPriceImpact } = useSettingsStore.getState()
      setMaxPriceImpact(1.5)

      const { maxPriceImpact } = useSettingsStore.getState()
      expect(maxPriceImpact).toBe(1.5)
    })
  })

  describe('multiple updates', () => {
    it('updates slippage and maxPriceImpact independently', () => {
      const { setSlippage, setMaxPriceImpact } = useSettingsStore.getState()

      setSlippage(0.8)
      setMaxPriceImpact(4.0)

      const state = useSettingsStore.getState()
      expect(state.slippage).toBe(0.8)
      expect(state.maxPriceImpact).toBe(4.0)
    })

    it('preserves other state when updating one field', () => {
      const { setSlippage, setMaxPriceImpact } = useSettingsStore.getState()

      setMaxPriceImpact(3.5)
      const afterPriceImpact = useSettingsStore.getState().slippage

      setSlippage(0.9)
      const afterSlippage = useSettingsStore.getState().maxPriceImpact

      expect(afterPriceImpact).toBe(DEFAULT_SLIPPAGE)
      expect(afterSlippage).toBe(3.5)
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
