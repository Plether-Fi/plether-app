import { describe, expect, it } from 'vitest'
import { formatQuantityInput, unformatQuantityInput } from '../quantityInput'

describe('formatQuantityInput', () => {
  it('formats integers with comma thousands separators', () => {
    expect(formatQuantityInput('0')).toBe('0')
    expect(formatQuantityInput('1')).toBe('1')
    expect(formatQuantityInput('999')).toBe('999')
    expect(formatQuantityInput('1000')).toBe('1,000')
    expect(formatQuantityInput('10000')).toBe('10,000')
    expect(formatQuantityInput('100000')).toBe('100,000')
    expect(formatQuantityInput('1000000')).toBe('1,000,000')
  })

  it('preserves exact decimal precision, trailing zeros, and boundary dots', () => {
    expect(formatQuantityInput('1000.5')).toBe('1,000.5')
    expect(formatQuantityInput('1000.50')).toBe('1,000.50')
    expect(formatQuantityInput('200056.366789')).toBe('200,056.366789')
    expect(formatQuantityInput('9007199254.740993')).toBe('9,007,199,254.740993')
    expect(formatQuantityInput('1000.000000000000000001')).toBe('1,000.000000000000000001')
    expect(formatQuantityInput('.01')).toBe('.01')
    expect(formatQuantityInput('0.01')).toBe('0.01')
    expect(formatQuantityInput('1000.')).toBe('1,000.')
  })

  it('normalizes leading zeros and supports negative and pre-grouped values', () => {
    expect(formatQuantityInput('01000')).toBe('1,000')
    expect(formatQuantityInput('000')).toBe('0')
    expect(formatQuantityInput('00.5')).toBe('0.5')
    expect(formatQuantityInput('-1000')).toBe('-1,000')
    expect(formatQuantityInput('-1000.25')).toBe('-1,000.25')
    expect(formatQuantityInput('1,000')).toBe('1,000')
    expect(formatQuantityInput('10 000')).toBe('10,000')
    expect(formatQuantityInput('1 080.000001')).toBe('1,080.000001')
    expect(formatQuantityInput('10\u00A0000')).toBe('10,000')
    expect(formatQuantityInput(' 1000 ')).toBe('1,000')
  })

  it('leaves empty, incomplete, invalid, and ambiguous strings unchanged', () => {
    expect(formatQuantityInput('')).toBe('')
    expect(formatQuantityInput('   ')).toBe('   ')
    expect(formatQuantityInput('.')).toBe('.')
    expect(formatQuantityInput('-')).toBe('-')
    expect(formatQuantityInput('-.')).toBe('-.')
    expect(formatQuantityInput('abc')).toBe('abc')
    expect(formatQuantityInput('1.2.3')).toBe('1.2.3')
    expect(formatQuantityInput('1e5')).toBe('1e5')
    expect(formatQuantityInput('0x1000')).toBe('0x1000')
    expect(formatQuantityInput('1,5')).toBe('1,5')
    expect(formatQuantityInput('1,00')).toBe('1,00')
  })
})

describe('unformatQuantityInput', () => {
  it('strips valid comma and space thousands separators', () => {
    expect(unformatQuantityInput('1,000')).toBe('1000')
    expect(unformatQuantityInput('1,000,000.50')).toBe('1000000.50')
    expect(unformatQuantityInput('-1,000.25')).toBe('-1000.25')
    expect(unformatQuantityInput('1,000.')).toBe('1000.')
    expect(unformatQuantityInput(' 1,000 ')).toBe('1000')
    expect(unformatQuantityInput('10 000')).toBe('10000')
    expect(unformatQuantityInput('1 080.000001')).toBe('1080.000001')
    expect(unformatQuantityInput('10\u202F000')).toBe('10000')
  })

  it('leaves plain, invalid, and ambiguous comma strings unchanged', () => {
    expect(unformatQuantityInput('')).toBe('')
    expect(unformatQuantityInput('1000')).toBe('1000')
    expect(unformatQuantityInput('.01')).toBe('.01')
    expect(unformatQuantityInput('01000')).toBe('01000')
    expect(unformatQuantityInput('1,5')).toBe('1,5')
    expect(unformatQuantityInput('1,00')).toBe('1,00')
    expect(unformatQuantityInput('abc')).toBe('abc')
  })
})
