import { expect, it } from 'vitest'
import { retryChartReadOnce } from './candlePolicy'

it('leaves chart throttling and overload to the polling backoff', () => {
  for (const status of [400, 429, 503]) {
    expect(retryChartReadOnce(0, { status })).toBe(false)
  }
  expect(retryChartReadOnce(0, new DOMException('Cancelled', 'AbortError'))).toBe(false)
  for (const error of [new TypeError('Network unavailable'), { status: 502 }]) {
    expect(retryChartReadOnce(0, error)).toBe(true)
    expect(retryChartReadOnce(1, error)).toBe(false)
  }
})
