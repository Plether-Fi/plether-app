import { describe, expect, it } from 'vitest'
import {
  adverseConfidenceBasketPrice,
  confidenceAdjustedBasketPrice,
  displayDxyPriceToOraclePrice,
  formatDisplayDxyPrice,
  formatPerpsPositionSize,
  formatPerpsSummaryAssets,
  formatSignedPerpsSummaryAssets,
  getOpenSlippageOptions,
  notionalAssetsToQuantizedSizeDelta,
  oraclePriceToDisplayDxyPrice,
  parsePerpsPositionSize,
  perpsOracleFreshnessFromTimestamp,
  PERPS_DXY_PRICE_CAP,
  quantizePerpsPositionSize,
  sizeDeltaToNotionalAssets,
} from '../perps'
import { PERPS_POSITION_SIZE_QUANTUM } from '../../contracts/perpsConstants'

describe('perps summary USDG formatting', () => {
  it('keeps fractional precision below 100 000 USDG', () => {
    expect(formatPerpsSummaryAssets(99_999_990_000n)).toBe('99 999.99')
  })

  it('uses whole USDG for six-figure and larger values', () => {
    expect(formatPerpsSummaryAssets(100_000_490_000n)).toBe('100 000')
    expect(formatPerpsSummaryAssets(4_073_013_780_000n)).toBe('4 073 014')
    expect(formatSignedPerpsSummaryAssets(-4_073_013_780_000n)).toBe('-4 073 014')
  })
})

describe('perps position quantity formatting', () => {
  it('formats 18-decimal contract quantities without a currency unit', () => {
    expect(formatPerpsPositionSize(2_000n * 10n ** 18n)).toBe('2 000')
    expect(formatPerpsPositionSize(1_234_567_000_000_000_000n)).toBe('1.23')
  })
})

describe('DXY display price helpers', () => {
  it('reverses raw basket oracle price around the 2.0 cap', () => {
    expect(oraclePriceToDisplayDxyPrice(98_310_000n)).toBe(101_690_000n)
    expect(formatDisplayDxyPrice(98_310_000n)).toBe('1.0169')
  })

  it('keeps 1.0 unchanged at the midpoint', () => {
    expect(oraclePriceToDisplayDxyPrice(100_000_000n)).toBe(100_000_000n)
    expect(formatDisplayDxyPrice(100_000_000n)).toBe('1.0000')
  })

  it('treats zero and undefined as unavailable display values', () => {
    expect(oraclePriceToDisplayDxyPrice(0n)).toBeUndefined()
    expect(oraclePriceToDisplayDxyPrice(undefined)).toBeUndefined()
    expect(formatDisplayDxyPrice(0n)).toBe('--')
    expect(formatDisplayDxyPrice(undefined)).toBe('--')
  })

  it('can convert a display DXY price back to raw oracle price for future inputs', () => {
    expect(displayDxyPriceToOraclePrice(101_690_000n)).toBe(98_310_000n)
    expect(displayDxyPriceToOraclePrice(PERPS_DXY_PRICE_CAP)).toBe(0n)
  })
})

describe('perps position size quantum', () => {
  it('parses a formatted PLXY quantity at position-size precision', () => {
    expect(parsePerpsPositionSize('4 900')).toBe(4_900n * 10n ** 18n)
    expect(parsePerpsPositionSize('4,900')).toBe(4_900n * 10n ** 18n)
    expect(parsePerpsPositionSize('3 389 329.5585835346486935')).toBe(
      3_389_329_558_583_534_648_693_500n
    )
    expect(parsePerpsPositionSize('3,389,329.5585835346486935')).toBe(
      3_389_329_558_583_534_648_693_500n
    )
  })

  it('treats incomplete or invalid PLXY quantity input as zero', () => {
    expect(parsePerpsPositionSize('')).toBe(0n)
    expect(parsePerpsPositionSize('.')).toBe(0n)
    expect(parsePerpsPositionSize('1,5')).toBe(0n)
    expect(parsePerpsPositionSize('not a number')).toBe(0n)
  })

  it('rounds the requested exposure down to a 100 PLXY increment', () => {
    const displayPrice = 101_420_000n
    const sizeDelta = notionalAssetsToQuantizedSizeDelta(5_000_000_000n, displayPrice)

    expect(sizeDelta).toBe(4_900n * 10n ** 18n)
    expect(sizeDelta % PERPS_POSITION_SIZE_QUANTUM).toBe(0n)
    expect(sizeDeltaToNotionalAssets(sizeDelta, displayPrice)).toBe(4_969_580_000n)
  })

  it('can round minimum requirements up to the next valid increment', () => {
    const justOverOneQuantum = PERPS_POSITION_SIZE_QUANTUM + 1n

    expect(quantizePerpsPositionSize(justOverOneQuantum, 'up')).toBe(
      2n * PERPS_POSITION_SIZE_QUANTUM
    )
    expect(quantizePerpsPositionSize(justOverOneQuantum, 'down')).toBe(
      PERPS_POSITION_SIZE_QUANTUM
    )
  })
})

describe('oracle confidence adjustment helpers', () => {
  const revealedComponents = [
    {
      rawPrice: '114019',
      confidence: '10',
      exponent: -5,
      inverted: false,
      weightBps: 5760,
      basePrice: '117500000',
    },
    {
      rawPrice: '161820',
      confidence: '40',
      exponent: -3,
      inverted: true,
      weightBps: 1360,
      basePrice: '638000',
    },
    {
      rawPrice: '132134',
      confidence: '16',
      exponent: -5,
      inverted: false,
      weightBps: 1190,
      basePrice: '134480000',
    },
    {
      rawPrice: '141891',
      confidence: '69',
      exponent: -5,
      inverted: true,
      weightBps: 910,
      basePrice: '72880000',
    },
    {
      rawPrice: '971291',
      confidence: '408',
      exponent: -5,
      inverted: true,
      weightBps: 420,
      basePrice: '10860000',
    },
    {
      rawPrice: '80896',
      confidence: '33',
      exponent: -5,
      inverted: true,
      weightBps: 360,
      basePrice: '126100000',
    },
  ]

  it('computes the adverse upper basket bound from Pyth confidence values', () => {
    expect(confidenceAdjustedBasketPrice(revealedComponents, 'basketUp')).toBe(97_086_667n)
  })

  it('chooses the upper basket bound for a short open', () => {
    expect(adverseConfidenceBasketPrice({
      components: revealedComponents,
      direction: 'short',
      isClose: false,
    })).toBe(97_086_667n)
  })
})

describe('perps oracle freshness helper', () => {
  it('marks recent on-chain oracle updates as fresh', () => {
    expect(perpsOracleFreshnessFromTimestamp({
      publishTime: 1_000n,
      isChecking: false,
      nowSeconds: 1_030,
      freshSeconds: 60,
    })).toEqual({
      freshness: 'fresh',
      publishTime: 1_000,
    })
  })

  it('marks old on-chain oracle updates as stale', () => {
    expect(perpsOracleFreshnessFromTimestamp({
      publishTime: 1_000,
      isChecking: false,
      nowSeconds: 1_061,
      freshSeconds: 60,
    })).toEqual({
      freshness: 'stale',
      publishTime: 1_000,
    })
  })

  it('reports checking while the on-chain read has not resolved', () => {
    expect(perpsOracleFreshnessFromTimestamp({
      publishTime: undefined,
      isChecking: true,
      nowSeconds: 1_000,
    })).toEqual({
      freshness: 'checking',
    })
  })

  it('does not treat zero as a real unix publish time', () => {
    expect(perpsOracleFreshnessFromTimestamp({
      publishTime: 0n,
      isChecking: false,
      nowSeconds: 1_000,
    })).toEqual({})
  })
})

describe('getOpenSlippageOptions', () => {
  it('keeps default presets up to 1% without Infinity when the protocol minimum is zero or 0.25%', () => {
    expect(getOpenSlippageOptions(0)).toEqual([0.25, 0.5, 1])
    expect(getOpenSlippageOptions(0.25)).toEqual([0.25, 0.5, 1])
  })

  it('drops presets below a raised protocol minimum, prepends custom minimums, and never includes Infinity', () => {
    expect(getOpenSlippageOptions(0.05)).toEqual([0.05, 0.25, 0.5, 1])
    expect(getOpenSlippageOptions(0.5)).toEqual([0.5, 1])
    expect(getOpenSlippageOptions(0.75)).toEqual([0.75, 1])
    expect(getOpenSlippageOptions(2)).toEqual([2])
    expect(getOpenSlippageOptions(5)).toEqual([5])
  })
})
