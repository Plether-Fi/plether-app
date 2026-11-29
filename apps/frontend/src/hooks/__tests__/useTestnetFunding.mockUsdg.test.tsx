import { act, renderHook } from '@testing-library/react'
import { Result } from 'better-result'
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'

const mocks = vi.hoisted(() => ({
  start: vi.fn(), status: vi.fn(), refresh: vi.fn(),
  identity: {
    accountAddress: '0x2222222222222222222222222222222222222222',
    ownerAddress: '0x1111111111111111111111111111111111111111',
    chainId: 421614, status: 'ready', isAaManifestConfigured: true, sponsorshipEnabled: true,
    manifest: {
      smartAccountMode: 'kernel',
      settlementToken: '0x3333333333333333333333333333333333333333',
      marginClearinghouse: '0x4444444444444444444444444444444444444444',
      settlementTokenSupportsEip3009: false,
    },
  },
}))
const account = mocks.identity.accountAddress as `0x${string}`
const amount = 100_000_000_000n
const hash = `0x${'a'.repeat(64)}`

vi.mock('../../api', () => ({
  perpsApi: { claimMarginFunding: mocks.start, getMarginFunding: mocks.status },
  testnetFaucetErrorMessage: (error: { message: string }) => error.message,
}))
vi.mock('../../contracts/perpsAddresses', () => ({
  PERPS_RELEASE_IS_DEPLOYED: true,
  PERPS_ARBITRUM_SEPOLIA_CHAIN_ID: 421614,
  PERPS_ARBITRUM_SEPOLIA: { settlementToken: '0x3333333333333333333333333333333333333333', marginClearinghouse: '0x4444444444444444444444444444444444444444' },
  PERPS_SETTLEMENT_TOKEN: { name: 'Mock USDG', symbol: 'USDG', decimals: 6, isMock: true },
  PERPS_SETTLEMENT_TOKEN_LABEL: 'USDG',
}))
vi.mock('../../perps-aa', () => ({ usePerpsIdentity: () => mocks.identity }))
vi.mock('../usePerpsTrading', () => ({ usePerpsTrading: () => ({ refreshAccount: mocks.refresh }) }))
import { useTestnetFunding } from '../useTestnetFunding'

beforeEach(() => {
  vi.resetAllMocks()
  mocks.identity.status = 'ready'
  mocks.identity.chainId = 421614
  mocks.identity.sponsorshipEnabled = true
  mocks.identity.manifest.smartAccountMode = 'kernel'
  mocks.start.mockResolvedValue(Result.ok({ data: { version: 1, destination: 'wallet', status: 'legacy_wallet', address: account, token: mocks.identity.manifest.settlementToken }, meta: { chainId: 421614 } }))
})
afterEach(() => vi.useRealTimers())

const fundingId = 'a6415ba2-5668-4ba5-a058-f627bd1b938d'
function marginResponse(status = 'pending', phase = 'mint', overrides = {}) {
  return Result.ok({
    data: {
      version: 1, destination: 'margin', claimId: fundingId, address: account,
      token: mocks.identity.manifest.settlementToken,
      clearinghouse: mocks.identity.manifest.marginClearinghouse,
      amount: amount.toString(), phase, status, reason: null,
      depositTxHash: status === 'funded' ? hash : null, ...overrides,
    },
    meta: { chainId: 421614, blockNumber: 1, cached: false },
  })
}

describe('direct margin funding', () => {
  it('credits a verified Kernel account while sponsorship changes', async () => {
    vi.useFakeTimers()
    mocks.identity.sponsorshipEnabled = false
    mocks.start.mockResolvedValue(marginResponse())
    mocks.status.mockResolvedValue(marginResponse('funded', 'deposit'))

    const { result, rerender } = renderHook(() => useTestnetFunding(account, true))
    let pending!: Promise<void>
    await act(async () => { pending = result.current.requestFunds(account) })
    expect(mocks.start).toHaveBeenCalledExactlyOnceWith(mocks.identity.ownerAddress, account)
    expect(result.current.phase).toBe('claiming')

    mocks.identity.sponsorshipEnabled = true
    rerender()
    await act(async () => { await vi.advanceTimersByTimeAsync(5_000); await pending })

    expect(result.current.phase).toBe('deposited')
    expect(mocks.status).toHaveBeenCalledExactlyOnceWith(fundingId)
  })

  it('rejects a legacy wallet response without falling back to a user-paid deposit', async () => {
    const { result } = renderHook(() => useTestnetFunding(account, true))
    await act(async () => { await result.current.requestFunds(account) })

    expect(result.current.phase).toBe('idle')
    expect(result.current.error).toContain('Direct margin funding is unavailable')
  })

  it('follows all three backend phases without a wallet mint or sponsored user deposit', async () => {
    vi.useFakeTimers()
    mocks.start.mockResolvedValue(marginResponse())
    mocks.status.mockResolvedValueOnce(marginResponse('pending', 'approval'))
      .mockResolvedValueOnce(marginResponse('pending', 'deposit'))
      .mockResolvedValueOnce(marginResponse('funded', 'deposit'))
    const { result } = renderHook(() => useTestnetFunding(account, true))
    let pending!: Promise<void>
    await act(async () => { pending = result.current.requestFunds(account) })
    expect(mocks.start).toHaveBeenCalledExactlyOnceWith(mocks.identity.ownerAddress, account)
    expect(result.current.phase).toBe('claiming')
    await act(async () => { await vi.advanceTimersByTimeAsync(5_000) })
    expect(result.current.phase).toBe('approving')
    await act(async () => { await vi.advanceTimersByTimeAsync(5_000) })
    expect(result.current.phase).toBe('depositing')
    await act(async () => { await vi.advanceTimersByTimeAsync(5_000); await pending })
    expect(result.current.phase).toBe('deposited')
    expect(result.current.claim).toMatchObject({ destination: 'margin', status: 'margin_funded', txHash: hash })
    expect(mocks.refresh).toHaveBeenCalledOnce()
    expect(mocks.status).toHaveBeenCalledTimes(3)
  })

  it('recovers completed funding after reload without another deposit', async () => {
    mocks.start.mockResolvedValue(marginResponse('funded', 'deposit'))
    const { result } = renderHook(() => useTestnetFunding(account, true))
    await act(async () => { await result.current.requestFunds(account) })
    await act(async () => { await result.current.requestFunds(account) })
    expect(mocks.start).toHaveBeenCalledOnce()
    expect(result.current.phase).toBe('deposited')
  })

  it('resumes a known failed phase only after an explicit retry', async () => {
    mocks.start.mockResolvedValueOnce(marginResponse('failed', 'deposit'))
    const { result } = renderHook(() => useTestnetFunding(account, true))
    await act(async () => { await result.current.requestFunds(account) })
    expect(result.current.error).toContain('resume the same allocation')
    expect(mocks.status).not.toHaveBeenCalled()
    mocks.start.mockResolvedValue(marginResponse('funded', 'deposit'))
    await act(async () => { await result.current.requestFunds(account) })
    expect(result.current.phase).toBe('deposited')
  })

  it('does not fall back when the direct endpoint is unavailable', async () => {
    mocks.start.mockResolvedValue(Result.err(new Error('Direct funding unavailable.')))
    const { result } = renderHook(() => useTestnetFunding(account, true))
    await act(async () => { await result.current.requestFunds(account) })
    expect(result.current.phase).toBe('idle')
  })

  it('rejects a different recipient or wrong chain before calling the API', async () => {
    const { result, rerender } = renderHook(() => useTestnetFunding(account, true))
    await act(async () => { await result.current.requestFunds('0x5555555555555555555555555555555555555555') })
    expect(result.current.error).toContain('canonical Plether Trading Account')
    expect(mocks.start).not.toHaveBeenCalled()

    mocks.identity.chainId = 1
    rerender()
    await act(async () => { await result.current.requestFunds(account) })
    expect(result.current.error).toContain('funding is unavailable')
    expect(mocks.start).not.toHaveBeenCalled()
  })

  it.each([
    { address: '0x5555555555555555555555555555555555555555' },
    { token: '0x5555555555555555555555555555555555555555' },
    { clearinghouse: '0x5555555555555555555555555555555555555555' },
    { amount: '200000000000' }, { claimId: 'invalid' }, { depositTxHash: null },
  ])('rejects an invalid credit response %j', async override => {
    mocks.start.mockResolvedValue(marginResponse('funded', 'deposit', override))
    const { result } = renderHook(() => useTestnetFunding(account, true))
    await act(async () => { await result.current.requestFunds(account) })
    expect(result.current.phase).toBe('idle')
    expect(result.current.error).toContain('could not be verified')
    expect(mocks.refresh).not.toHaveBeenCalled()
  })

  it('checks the beneficiary again when polling a previously verified claim', async () => {
    vi.useFakeTimers()
    mocks.start.mockResolvedValue(marginResponse())
    mocks.status.mockResolvedValue(marginResponse('funded', 'deposit', { address: '0x5555555555555555555555555555555555555555' }))
    const { result } = renderHook(() => useTestnetFunding(account, true))
    let pending!: Promise<void>
    await act(async () => { pending = result.current.requestFunds(account) })
    await act(async () => { await vi.advanceTimersByTimeAsync(5_000); await pending })
    expect(result.current.phase).toBe('idle')
    expect(mocks.refresh).not.toHaveBeenCalled()
  })

  it('stops polling after disconnect while backend funding continues independently', async () => {
    vi.useFakeTimers()
    mocks.start.mockResolvedValue(marginResponse())
    const { result, rerender } = renderHook(({ enabled }) => useTestnetFunding(account, enabled), { initialProps: { enabled: true } })
    let pending!: Promise<void>
    await act(async () => { pending = result.current.requestFunds(account) })
    rerender({ enabled: false })
    await act(async () => { await pending; await vi.advanceTimersByTimeAsync(10_000) })
    expect(mocks.status).not.toHaveBeenCalled()
    expect(mocks.refresh).not.toHaveBeenCalled()
  })
})
