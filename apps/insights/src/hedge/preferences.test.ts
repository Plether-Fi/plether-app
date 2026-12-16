import { afterEach, describe, expect, it, vi } from 'vitest'
import {
  preferencesKey, readPreferences, readTheme, savePreferences, saveTheme, spendingCurrencies, themeKey, welcome, type Preferences,
} from './preferences'
import { makeLesson } from './lesson'
import { referenceMarket } from './basket'
import archive from '../../public/hedge-data/ecb.json'

const latest = referenceMarket(archive.at(-1)!)
const seller: Preferences = { view: 'guided', answers: { goal: 'revenue', focus: 'demand', example: 'history' } }

afterEach(() => {
  vi.restoreAllMocks()
  sessionStorage.removeItem(preferencesKey)
  sessionStorage.removeItem(themeKey)
})

describe('Hedge Lab quiz preferences', () => {
  it('rejects unknown themes and uses a tab override when local writes fail', () => {
    localStorage.setItem(themeKey, 'unknown')
    expect(readTheme()).toBe('plum')
    const blocked = vi.spyOn(localStorage, 'setItem').mockImplementation(() => { throw new Error('Storage full') })
    expect(saveTheme('white')).toBe('tab')
    expect(readTheme()).toBe('white')
    blocked.mockRestore()
    savePreferences(welcome)
    expect(readTheme()).toBe('white')
    expect(saveTheme('plum')).toBe('browser')
    expect(sessionStorage.getItem(themeKey)).toBeNull()
    expect(readTheme()).toBe('plum')
  })

  it('saves backtracking, both completed paths and the advanced shortcut independently of financial inputs', () => {
    const sequence: Preferences[] = [
      { view: 'quiz', answers: { goal: 'expenses' } },
      { view: 'quiz', answers: { goal: 'expenses', focus: 'JPY' } },
      { view: 'advanced', answers: { goal: 'expenses', focus: 'JPY' } },
      { view: 'guided', answers: { goal: 'expenses', focus: 'JPY', example: 'stress' } },
      seller,
      { view: 'advanced', answers: null },
    ]
    localStorage.setItem('elsewhere', 'keep')
    for (const preferences of sequence) {
      expect(savePreferences(preferences)).toBe('browser')
      expect(readPreferences()).toEqual({ preferences, scope: 'browser' })
      expect(sessionStorage.getItem(preferencesKey)).toBeNull()
      expect(JSON.parse(localStorage.getItem(preferencesKey)!)).toEqual(preferences)
    }
    savePreferences(welcome)
    expect(localStorage.getItem(preferencesKey)).toBeNull()
    expect(localStorage.getItem('elsewhere')).toBe('keep')
  })

  it('rejects broken, mismatched and incomplete profiles and strips unrelated data', () => {
    for (const raw of [
      '', 'null', '1', '[]', 'wrong', '{}',
      '{"view":"trial","answers":null}',
      '{"view":"guided","answers":null}',
      '{"view":"guided","answers":{"goal":"expenses"}}',
      '{"view":"guided","answers":{"goal":"revenue","focus":"prices"}}',
      '{"view":"guided","answers":{"goal":"expenses","focus":"USD","example":"stress"}}',
      '{"view":"guided","answers":{"goal":"expenses","focus":"demand","example":"history"}}',
      '{"view":"guided","answers":{"goal":"revenue","focus":"GBP","example":"history"}}',
      '{"view":"quiz","answers":{"goal":"revenue","focus":"prices","example":"history"}}',
      '{"view":"advanced","answers":{"goal":"expenses","example":"stress"}}',
    ]) {
      localStorage.setItem(preferencesKey, raw)
      expect(readPreferences().preferences).toEqual(welcome)
    }
    localStorage.setItem(preferencesKey, JSON.stringify({ ...seller, answers: { ...seller.answers, price: '130' } }))
    expect(readPreferences().preferences).toEqual(seller)
  })

  it('resumes the latest tab answer when local storage is full and recovers after writes become available', () => {
    savePreferences({ view: 'advanced', answers: null })
    const blocked = vi.spyOn(localStorage, 'setItem').mockImplementation(() => { throw new Error('Storage full') })
    expect(savePreferences(seller)).toBe('tab')
    expect(readPreferences()).toEqual({ preferences: seller, scope: 'tab' })
    blocked.mockRestore()
    expect(savePreferences(welcome)).toBe('browser')
    expect(readPreferences()).toEqual({ preferences: welcome, scope: 'browser' })
    expect(sessionStorage.getItem(preferencesKey)).toBeNull()
  })

  it('keeps the form usable without storage', () => {
    for (const store of [localStorage, sessionStorage]) {
      vi.spyOn(store, 'getItem').mockImplementation(() => { throw new Error('Blocked') })
      vi.spyOn(store, 'setItem').mockImplementation(() => { throw new Error('Blocked') })
    }
    expect(readPreferences()).toEqual({ preferences: welcome, scope: 'memory' })
    expect(savePreferences(seller)).toBe('memory')
    expect(readTheme()).toBe('plum')
    expect(saveTheme('white')).toBe('memory')
  })

  it('uses the selected currency in the expense example, scenario and advanced display', () => {
    for (const focus of spendingCurrencies) {
      const lesson = makeLesson({ goal: 'expenses', focus, example: 'stress' }, latest)
      expect(lesson.mode).toBe('stress')
      expect(lesson.metric).toBe('power')
      expect(lesson.setup.expenses[0].currency).toBe(focus)
      expect(lesson.scenario.shocks).toEqual({ [focus]: 1000 })
      expect(Number(lesson.setup.expenses[0].monthly)).toBeGreaterThan(0)
    }
    expect(makeLesson({ goal: 'expenses', focus: 'JPY', example: 'history' }, latest).period).toBe('replay')
    expect(makeLesson(seller.answers, latest).business).toMatchObject({ mode: 'history', setup: { lostPercent: 8 } })
  })
})
