import { existsSync, readFileSync } from 'node:fs'
import { resolve } from 'node:path'
import { describe, expect, it } from 'vitest'
import { collectProtocolErrorAbi, loadContractAbiBundle } from './registry'
import { inspectContractAbi } from './abiUtils'

function canonicalAbiType(input: { type: string; components?: readonly { type: string; components?: readonly unknown[] }[] }): string {
  if (input.type.startsWith('tuple') && input.components) {
    const inner = input.components.map((c) => canonicalAbiType(c as { type: string; components?: readonly { type: string }[] })).join(',')
    return `(${inner})${input.type.slice('tuple'.length)}`
  }
  return input.type
}

describe('contract ABI bundle (plether-core v2.2.0)', () => {
  it('bundles full compiled ABIs and NatSpec metadata for all 31 manifest contracts', async () => {
    const bundle = await loadContractAbiBundle()

    expect(bundle.releaseVersion).toBe('v2.2.0')
    expect(bundle.bundledContracts).toBe(31)
    expect(bundle.totalManifestContracts).toBe(31)

    const entries = Object.entries(bundle.contracts)
    expect(entries).toHaveLength(31)

    for (const [, entry] of entries) {
      expect(entry.coverage).toBe('full')
      expect(entry.abi.length).toBeGreaterThan(0)
      expect(entry.compiler?.compilerVersion).toMatch(/^0\.8\./)
      expect(entry.compiler?.runtimeBytecodeBytes).toBeGreaterThan(0)
      expect(entry.compiler?.runtimeBytecodeBytes).toBeLessThanOrEqual(24_576)

      const inspected = inspectContractAbi(entry.abi)
      expect(inspected.readFunctions.length).toBe(entry.readCount)
      expect(inspected.writeFunctions.length).toBe(entry.writeCount)
      expect(inspected.events.length).toBe(entry.eventCount)
      expect(inspected.errors.length).toBe(entry.errorCount)
    }

    // Spot-check key contracts have NatSpec docs
    expect(bundle.contracts.orderRouter.docs?.notice).toBeTruthy()
    expect(bundle.contracts.cfdEngine.docs?.notice).toBeTruthy()
    expect(bundle.contracts.housePool.docs?.notice).toBeTruthy()
    expect(bundle.contracts.emergencyPauseCoordinator.docs?.notice).toBeTruthy()

    const allErrors = collectProtocolErrorAbi(bundle)
    expect(allErrors.length).toBeGreaterThan(100)
  })

  it('stays in sync with backend Plether.AA.ContractErrorsGenerated', async () => {
    const backendGeneratedPath = resolve(
      process.cwd(),
      '../backend/src/Plether/AA/ContractErrorsGenerated.hs',
    )
    if (!existsSync(backendGeneratedPath)) return

    const bundle = await loadContractAbiBundle()
    const hsSource = readFileSync(backendGeneratedPath, 'utf8')
    const allErrors = collectProtocolErrorAbi(bundle)
    const missing: string[] = []

    for (const item of allErrors) {
      if (item.type !== 'error') continue
      const sig = `${item.name}(${item.inputs.map((inp) => canonicalAbiType(inp as { type: string; components?: readonly { type: string }[] })).join(',')})`
      if (!hsSource.includes(`"${sig}"`)) {
        missing.push(sig)
      }
    }

    expect(missing).toEqual([])
  })
})
