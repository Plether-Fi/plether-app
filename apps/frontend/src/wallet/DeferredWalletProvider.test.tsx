import { StrictMode, useSyncExternalStore, type ReactNode } from 'react'
import { QueryClient } from '@tanstack/react-query'
import { act, cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react'
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'
import { WagmiContext } from 'wagmi'
import { config } from '../config/wagmi'
import { DeferredWalletProvider } from './DeferredWalletProvider'
import { unavailableWalletActions, useWalletActions, WalletActionsContext } from './useWalletActions'
import { selectionKey } from './walletConfig'

const sdk = vi.hoisted(() => ({
  configured: true,
  ready: false,
  connect: vi.fn(),
  events: vi.fn(),
  listeners: new Set<() => void>(),
}))

vi.mock('./walletConfig', () => ({
  get appId() { return sdk.configured ? 'test' : undefined },
  selectionKey: 'plether.privy.test.owner',
}))
vi.mock('../analytics/client', () => ({ captureAnalyticsEvent: sdk.events }))
vi.mock('./WalletProvider', () => ({
  WalletProvider({ children }: { children: ReactNode }) {
    const ready = useSyncExternalStore(listener => {
      sdk.listeners.add(listener)
      return () => { sdk.listeners.delete(listener) }
    }, () => sdk.ready)
    const actions = { ...unavailableWalletActions, configured: true, ready, connectionPending: !ready, connect: sdk.connect }
    return (
      <WagmiContext value={config}>
        <WalletActionsContext value={actions}>{children}</WalletActionsContext>
      </WagmiContext>
    )
  },
}))

function Connect() {
  const { configured, connect, ready, connectionPending } = useWalletActions()
  return <button disabled={!configured || !ready || connectionPending} onClick={connect}>Connect</button>
}

function mount() {
  render(<StrictMode><DeferredWalletProvider queryClient={new QueryClient()}><Connect /></DeferredWalletProvider></StrictMode>)
  return screen.getByRole('button', { name: 'Connect' })
}

function setReady(ready: boolean) {
  act(() => {
    sdk.ready = ready
    sdk.listeners.forEach(listener => { listener() })
  })
}

beforeEach(() => {
  sdk.configured = true
  sdk.ready = false
  vi.clearAllMocks()
  sessionStorage.clear()
  window.history.replaceState({}, '', '/')
})
afterEach(() => {
  cleanup()
  vi.restoreAllMocks()
})

describe('DeferredWalletProvider', () => {
  it('starts on the first click and opens once after the wallet becomes ready', async () => {
    const button = mount()
    expect(button).toBeEnabled()
    expect(sdk.listeners.size).toBe(0)
    expect(sdk.events).not.toHaveBeenCalled()
    fireEvent.click(button)
    expect(button).toBeDisabled()
    await waitFor(() => { expect(sdk.listeners.size).toBe(1) })
    expect(sdk.connect).not.toHaveBeenCalled()
    setReady(true)
    expect(sdk.connect).toHaveBeenCalledTimes(1)
    setReady(false)
    setReady(true)
    expect(sdk.connect).toHaveBeenCalledTimes(1)
  })

  it.each([
    ['session owner', () => { sessionStorage.setItem(selectionKey, '0x1111111111111111111111111111111111111111') }],
    ['Privy login', () => { localStorage.setItem('privy:refresh_token', 'test') }],
    ['external wallet', () => { localStorage.setItem('privy:connections', 'test') }],
    ['pending login', () => { sessionStorage.setItem(`${selectionKey}.google-login`, '{}') }],
    ['OAuth error', () => { window.history.replaceState({}, '', '/?privy_oauth_code=error') }],
    ['blocked storage', () => { vi.spyOn(localStorage, 'getItem').mockImplementation(() => { throw new Error('blocked') }) }],
  ] as const)('starts immediately without prompting for %s', async (_name, prepare) => {
    prepare()
    const button = mount()
    expect(button).toBeDisabled()
    await waitFor(() => { expect(sdk.listeners.size).toBe(1) })
    setReady(true)
    expect(button).toBeEnabled()
    expect(sdk.connect).not.toHaveBeenCalled()
  })

  it('leaves login disabled without an app ID even when session data is present', () => {
    sdk.configured = false
    localStorage.setItem('privy:token', 'test')
    expect(mount()).toBeDisabled()
    expect(sdk.listeners.size).toBe(0)
  })
})
