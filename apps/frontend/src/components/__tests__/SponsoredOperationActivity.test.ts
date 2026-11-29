import { describe, expect, it } from 'vitest'
import { sponsoredOperationActionLabel } from '../../utils/sponsoredOperation'

describe('sponsoredOperationActionLabel', () => {
  it('formats Kernel Trading Account action labels', () => {
    expect(sponsoredOperationActionLabel('deposit')).toBe('Deposit margin')
    expect(sponsoredOperationActionLabel('place-order')).toBe('Commit order')
    expect(sponsoredOperationActionLabel('place-protected-order')).toBe('Open with TP/SL')
    expect(sponsoredOperationActionLabel('withdraw-to-owner')).toBe('Withdraw to Owner Wallet')
    expect(sponsoredOperationActionLabel('settle-claim')).toBe('Settle trader claim')
  })
})
