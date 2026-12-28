import { StrictMode } from 'react'
import { render, screen, waitFor } from '@testing-library/react'
import { Result } from 'better-result'
import { afterEach, describe, expect, it, vi } from 'vitest'
import { bridgeClient } from '../../bridge/client'
import { BridgeNetworkError, type BridgeRuntimeConfig } from '../../bridge/types'
import { resetBridgeConfigCacheForTests, useBridgeConfig } from '../useBridgeConfig'

const ENABLED_CONFIG: BridgeRuntimeConfig = {
  enabled: true,
  provider: 'lifi',
  depositMode: 'owner_wallet',
  depositAdapterAddress: null,
  depositAddressEnabled: true,
  depositAddressProvider: 'relay',
  allowedDepositAddressChainIds: [42161, 8453, 792703809],
  destinationChainId: 42161,
  destinationToken: '0x004B506865409877C9fA29bfb1ebA929984B9bbC',
  allowedOriginChainIds: [42161, 8453],
  defaultSlippageBps: 25,
  maxSlippageBps: 50,
  priceImpactWarningBps: 30,
  priceImpactConfirmBps: 100,
  priceImpactBlockBps: 200,
  quoteTtlMs: 30_000,
}

function Probe({ enabled = true, buildEnabled = true }: { enabled?: boolean; buildEnabled?: boolean }) {
  const state = useBridgeConfig({ enabled, forceBuildEnabled: buildEnabled })
  return (
    <div>
      <span data-testid="enabled">{String(state.isEnabled)}</span>
      <span data-testid="deposit-address">{String(state.config?.depositAddressEnabled ?? false)}</span>
      <span data-testid="loading">{String(state.isLoading)}</span>
    </div>
  )
}

describe('useBridgeConfig', () => {
  afterEach(() => {
    resetBridgeConfigCacheForTests()
    vi.restoreAllMocks()
  })

  it('only loads when both the caller and the build permit bridge deposits', async () => {
    const getConfigSpy = vi.spyOn(bridgeClient, 'getConfig').mockResolvedValue(Result.ok(ENABLED_CONFIG))
    const { rerender } = render(<Probe enabled={false} />)
    expect(screen.getByTestId('loading')).toHaveTextContent('false')
    rerender(<Probe buildEnabled={false} />)
    expect(getConfigSpy).not.toHaveBeenCalled()

    rerender(<Probe />)
    expect(screen.getByTestId('loading')).toHaveTextContent('true')
    await waitFor(() => expect(screen.getByTestId('enabled')).toHaveTextContent('true'))
    expect(getConfigSpy).toHaveBeenCalledTimes(1)

    rerender(<Probe enabled={false} />)
    expect(screen.getByTestId('enabled')).toHaveTextContent('false')
    expect(screen.getByTestId('deposit-address')).toHaveTextContent('false')
    rerender(<Probe />)
    await waitFor(() => expect(screen.getByTestId('enabled')).toHaveTextContent('true'))
    expect(getConfigSpy).toHaveBeenCalledTimes(1)
  })

  it('loads runtime config cleanly under React StrictMode without aborting the shared fetch', async () => {
    const getConfigSpy = vi.spyOn(bridgeClient, 'getConfig').mockImplementation(async (signal) => {
      await new Promise((resolve) => setTimeout(resolve, 15))
      if (signal?.aborted) {
        return Result.err(new BridgeNetworkError({ message: 'Aborted' }))
      }
      return Result.ok(ENABLED_CONFIG)
    })

    render(
      <StrictMode>
        <Probe />
      </StrictMode>,
    )

    await waitFor(() => {
      expect(screen.getByTestId('loading')).toHaveTextContent('false')
    })
    expect(screen.getByTestId('enabled')).toHaveTextContent('true')
    expect(screen.getByTestId('deposit-address')).toHaveTextContent('true')
    expect(getConfigSpy).toHaveBeenCalledTimes(1)
  })

  it('does not poison the cache after a transient network failure', async () => {
    const getConfigSpy = vi
      .spyOn(bridgeClient, 'getConfig')
      .mockResolvedValueOnce(Result.err(new BridgeNetworkError({ message: 'Temporary outage' })))
      .mockResolvedValueOnce(Result.ok(ENABLED_CONFIG))

    const first = render(<Probe />)
    await waitFor(() => {
      expect(screen.getByTestId('loading')).toHaveTextContent('false')
    })
    expect(screen.getByTestId('enabled')).toHaveTextContent('false')
    first.unmount()

    render(<Probe />)
    await waitFor(() => {
      expect(screen.getByTestId('enabled')).toHaveTextContent('true')
    })
    expect(getConfigSpy).toHaveBeenCalledTimes(2)
  })
})
