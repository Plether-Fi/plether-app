import { useQuery } from '@tanstack/react-query'
import type { Abi } from 'viem'

export type ContractAbiCoverage = 'full' | 'subset'

export interface ContractCompilerInfo {
  compilerVersion?: string
  evmVersion?: string
  optimizerRuns?: number
  viaIR?: boolean
  runtimeBytecodeBytes?: number
}

export interface AbiItemDoc {
  notice?: string
  details?: string
  params?: Record<string, string>
  returns?: Record<string, string>
}

export interface ContractNatSpecDocs {
  title?: string
  notice?: string
  details?: string
  methods?: Record<string, AbiItemDoc>
  events?: Record<string, AbiItemDoc>
  errors?: Record<string, AbiItemDoc>
}

export interface BundledContractAbiEntry {
  artifactName: string
  coverage: ContractAbiCoverage
  readCount: number
  writeCount: number
  eventCount: number
  errorCount: number
  abiSha256: string
  compiler?: ContractCompilerInfo
  docs?: ContractNatSpecDocs
  abi: Abi
}

export interface ContractAbiBundle {
  schemaVersion: number
  releaseVersion: string | null
  sourceCommit: string | null
  bundleSha256: string | null
  sourceMode: 'release-bundle' | 'foundry-artifacts' | 'repo-fixtures'
  totalManifestContracts: number
  bundledContracts: number
  contracts: Record<string, BundledContractAbiEntry>
}

interface RawDeduplicatedContractAbiBundle extends Omit<ContractAbiBundle, 'contracts'> {
  contracts: Record<string, string | BundledContractAbiEntry>
  artifacts?: Record<string, BundledContractAbiEntry>
}

export function normalizeContractAbiBundle(raw: unknown): ContractAbiBundle {
  const parsed = raw as RawDeduplicatedContractAbiBundle
  const resolved: Record<string, BundledContractAbiEntry> = {}

  for (const [key, value] of Object.entries(parsed.contracts)) {
    if (typeof value === 'string') {
      const artifact = parsed.artifacts?.[value]
      if (artifact) {
        resolved[key] = artifact
      }
    } else {
      resolved[key] = value
    }
  }

  return {
    schemaVersion: parsed.schemaVersion,
    releaseVersion: parsed.releaseVersion,
    sourceCommit: parsed.sourceCommit,
    bundleSha256: parsed.bundleSha256,
    sourceMode: parsed.sourceMode,
    totalManifestContracts: parsed.totalManifestContracts,
    bundledContracts: parsed.bundledContracts,
    contracts: resolved,
  }
}

let cachedBundlePromise: Promise<ContractAbiBundle> | null = null

export function loadContractAbiBundle(): Promise<ContractAbiBundle> {
  cachedBundlePromise ??= import('./generated/perpsContractAbis.json').then((mod) =>
    normalizeContractAbiBundle(mod.default),
  )
  return cachedBundlePromise
}

/**
 * Collects every custom Solidity error definition across all bundled protocol
 * contracts (deduplicated by canonical name + input types) so write simulations
 * can decode reverts thrown by downstream callee contracts.
 */
export function collectProtocolErrorAbi(bundle: ContractAbiBundle): Abi {
  const seen = new Set<string>()
  const errors: Abi[number][] = []

  for (const entry of Object.values(bundle.contracts)) {
    for (const item of entry.abi) {
      if (item.type !== 'error') continue
      const key = `${item.name}(${item.inputs.map((i) => i.type).join(',')})`
      if (seen.has(key)) continue
      seen.add(key)
      errors.push(item)
    }
  }

  return errors
}

export function useContractAbiBundle() {
  return useQuery({
    queryKey: ['insights', 'contracts', 'abi-bundle'] as const,
    queryFn: () => loadContractAbiBundle(),
    staleTime: Infinity,
    gcTime: Infinity,
  })
}

export function useContractAbi(contractKey: string | undefined) {
  const bundleQuery = useContractAbiBundle()
  const entry =
    contractKey && bundleQuery.data
      ? (bundleQuery.data.contracts[contractKey] ?? null)
      : null

  return {
    ...bundleQuery,
    entry,
    bundle: bundleQuery.data ?? null,
    protocolErrorAbi: bundleQuery.data ? collectProtocolErrorAbi(bundleQuery.data) : ([] as Abi),
  }
}
