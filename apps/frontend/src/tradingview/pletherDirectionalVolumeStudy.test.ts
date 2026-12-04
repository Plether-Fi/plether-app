import { describe, expect, it, vi } from 'vitest'
import { PLDXY_DIRECTIONAL_VOLUME_SYMBOL } from './pletherDatafeed'
import {
  PLETHER_DIRECTIONAL_VOLUME_STUDY_NAME,
  createPletherDirectionalVolumeStudy,
} from './pletherDirectionalVolumeStudy'
import type { TradingViewPineContext, TradingViewPineJs } from './types'

describe('Plether directional-volume study', () => {
  it('plots flow toward long above zero and flow toward short below zero', () => {
    const newSymbol = vi.fn()
    const context: TradingViewPineContext = {
      symbol: { time: 1_000 },
      new_sym: newSymbol,
      select_sym: (index) => {
        context.symbol.time = index === 0 ? 1_000 : 1_000
      },
      new_var: (value) => ({ adopt: () => value }),
    }
    const pineJs: TradingViewPineJs = {
      Std: {
        period: () => '5',
        close: () => 12,
        volume: () => 5,
      },
    }
    const definition = createPletherDirectionalVolumeStudy(pineJs)
    const indicator = new definition.constructor()

    indicator.init(context, () => undefined)

    expect(newSymbol).toHaveBeenCalledWith(PLDXY_DIRECTIONAL_VOLUME_SYMBOL, '5')
    expect(indicator.main(context, () => undefined)).toEqual([12, -5])
    expect(definition.name).toBe(PLETHER_DIRECTIONAL_VOLUME_STUDY_NAME)
    expect(definition.metainfo.shortDescription).toBe(
      'Directional flow · Long + / Short −'
    )
    expect(definition.metainfo.defaults).toMatchObject({
      styles: {
        long_flow: { plottype: 5 },
        short_flow: { plottype: 5 },
      },
    })
  })

  it('skips adopt when directional volume has not reached the live price candle', () => {
    const adopt = vi.fn(() => 99)
    const context: TradingViewPineContext = {
      symbol: { time: 1_000 },
      new_sym: vi.fn(),
      select_sym: (index) => {
        context.symbol.time = index === 0 ? 1_000 : 995
      },
      new_var: () => ({ adopt }),
    }
    const pineJs: TradingViewPineJs = {
      Std: {
        period: () => '5',
        close: () => 12,
        volume: () => 5,
      },
    }
    const definition = createPletherDirectionalVolumeStudy(pineJs)
    const indicator = new definition.constructor()

    const [longFlow, shortFlow] = indicator.main(context, () => undefined)

    expect(adopt).not.toHaveBeenCalled()
    expect(Number.isNaN(longFlow)).toBe(true)
    expect(Number.isNaN(shortFlow)).toBe(true)
  })
})
