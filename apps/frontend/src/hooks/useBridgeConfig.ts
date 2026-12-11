import { useEffect, useState } from 'react'
import { Result } from 'better-result'
import { bridgeClient } from '../bridge/client'
import { isBridgeDepositBuildEnabled } from '../bridge/registry'
import type { BridgeRuntimeConfig } from '../bridge/types'

const CONFIG_CACHE_TTL_MS = 60_000

let cachedConfig: { value: BridgeRuntimeConfig | null; fetchedAtMs: number } | undefined
let inflightConfigPromise: Promise<BridgeRuntimeConfig | null> | undefined

async function fetchBridgeConfigCached(signal?: AbortSignal): Promise<BridgeRuntimeConfig | null> {
  if (cachedConfig && Date.now() - cachedConfig.fetchedAtMs < CONFIG_CACHE_TTL_MS) {
    return cachedConfig.value
  }
  inflightConfigPromise ??= bridgeClient.getConfig(signal)
    .then((result) => {
      const value = Result.isOk(result) ? result.value : null
      cachedConfig = { value, fetchedAtMs: Date.now() }
      return value
    })
    .finally(() => {
      inflightConfigPromise = undefined
    })
  return inflightConfigPromise
}

export interface UseBridgeConfigResult {
  buildEnabled: boolean
  config: BridgeRuntimeConfig | undefined
  isEnabled: boolean
  isLoading: boolean
}

export function useBridgeConfig(options?: { forceBuildEnabled?: boolean }): UseBridgeConfigResult {
  const buildEnabled = options?.forceBuildEnabled ?? isBridgeDepositBuildEnabled()
  const [config, setConfig] = useState<BridgeRuntimeConfig | undefined>(() =>
    buildEnabled && cachedConfig && Date.now() - cachedConfig.fetchedAtMs < CONFIG_CACHE_TTL_MS
      ? (cachedConfig.value ?? undefined)
      : undefined,
  )
  const [isLoading, setIsLoading] = useState<boolean>(() =>
    buildEnabled && !(cachedConfig && Date.now() - cachedConfig.fetchedAtMs < CONFIG_CACHE_TTL_MS),
  )

  useEffect(() => {
    if (!buildEnabled) return undefined
    let cancelled = false
    const controller = new AbortController()
    void fetchBridgeConfigCached(controller.signal).then((loaded) => {
      if (cancelled) return
      setConfig(loaded ?? undefined)
      setIsLoading(false)
    })
    return () => {
      cancelled = true
      controller.abort()
    }
  }, [buildEnabled])

  return {
    buildEnabled,
    config,
    isEnabled: buildEnabled && config?.enabled === true,
    isLoading: buildEnabled && isLoading,
  }
}

export function resetBridgeConfigCacheForTests(): void {
  cachedConfig = undefined
  inflightConfigPromise = undefined
}
