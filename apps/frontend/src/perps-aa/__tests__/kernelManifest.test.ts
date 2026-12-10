import { afterEach, describe, expect, it, vi } from 'vitest'
import { PERPS_ARBITRUM_SEPOLIA, PERPS_RELEASE } from '../../contracts/perpsAddresses'
import { kernelSepoliaCanaryProfile } from '../kernelDeploymentPins'
import { buildFallbackKernelManifest, loadKernelTradingManifest } from '../kernelManifest'
import { KernelRpcError } from '../kernelRpc'

const { fetchManifest } = vi.hoisted(() => ({
  fetchManifest: vi.fn(),
}))

vi.mock('../kernelRpc', async importOriginal => {
  const actual = await importOriginal<typeof import('../kernelRpc')>()
  return {
    ...actual,
    fetchKernelManifest: fetchManifest,
  }
})

afterEach(() => {
  vi.clearAllMocks()
})

describe('loadKernelTradingManifest', () => {
  it('falls back to compiled pins for Pay-from-wallet during unplanned gateway outages', async () => {
    for (const outage of [
      new KernelRpcError('SERVICE_UNAVAILABLE', 'Gateway unavailable', true),
      new TypeError('Failed to fetch'),
      new DOMException('Request timed out', 'TimeoutError'),
    ]) {
      fetchManifest.mockRejectedValueOnce(outage)
      const controller = new AbortController()
      const loaded = await loadKernelTradingManifest(kernelSepoliaCanaryProfile.deployment, controller.signal)
      expect(loaded.sponsorshipEnabled).toBe(false)
      expect(loaded.kernel).toEqual(buildFallbackKernelManifest(kernelSepoliaCanaryProfile.deployment))
      expect(loaded.kernel.gatewayUnavailable).toBe(true)
      expect(loaded.kernel.readiness).toEqual({ eth: false, sponsored: false, wallet: true })
      expect(loaded.kernel.protectionCommitsEnabled).toBe(false)
      expect(loaded.kernel.paymaster).toBeNull()
      expect(loaded.orderRouter).toBe(PERPS_ARBITRUM_SEPOLIA.orderRouter)
      expect(loaded.kernel.perpsRelease).toBe(PERPS_RELEASE.release.version)
    }
  })

  it('fails closed on invalid gateway responses or caller aborts instead of falling back', async () => {
    const invalid = new KernelRpcError('INVALID_RESPONSE', 'Bad payload', false)
    fetchManifest.mockRejectedValueOnce(invalid)
    await expect(
      loadKernelTradingManifest(kernelSepoliaCanaryProfile.deployment, new AbortController().signal),
    ).rejects.toBe(invalid)

    const aborted = new AbortController()
    aborted.abort()
    fetchManifest.mockRejectedValueOnce(new TypeError('Failed to fetch'))
    await expect(
      loadKernelTradingManifest(kernelSepoliaCanaryProfile.deployment, aborted.signal),
    ).rejects.toThrow('Failed to fetch')
  })
})
