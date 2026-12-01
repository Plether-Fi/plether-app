import { describe, expect, it } from 'vitest'
import { collectProtocolErrorAbi, loadContractAbiBundle } from './registry'
import { inspectContractAbi } from './abiUtils'

describe('contract ABI bundle (plether-core v2.1.0)', () => {
  it('bundles full compiled ABIs and NatSpec metadata for all 31 manifest contracts', async () => {
    const bundle = await loadContractAbiBundle()

    expect(bundle.releaseVersion).toBe('v2.1.0')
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
})
