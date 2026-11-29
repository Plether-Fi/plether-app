import { readFileSync } from 'node:fs'
import path from 'node:path'
import { describe, expect, it } from 'vitest'
import release from '../../../../../config/perps/arbitrum-sepolia-v2.1.0.json'
import { kernelSepoliaCanaryPaymaster, kernelSepoliaCanaryProfile } from '../../perps-aa/kernelDeploymentPins'
import { PERPS_ARBITRUM_SEPOLIA, PERPS_ARBITRUM_SEPOLIA_DEPLOYMENT_BLOCK, PERPS_RELEASE, PERPS_RELEASE_IS_DEPLOYED } from '../perpsAddresses'

const root = path.resolve(process.cwd(), '../..')
describe('v2.1.0 canonical release', () => {
  it('selects the complete deployed MockUSDG graph', () => {
    expect(PERPS_RELEASE_IS_DEPLOYED).toBe(true)
    expect(PERPS_RELEASE.release.version).toBe('v2.1.0')
    expect(PERPS_ARBITRUM_SEPOLIA_DEPLOYMENT_BLOCK).toBe(333192048)
    expect(PERPS_ARBITRUM_SEPOLIA.settlementToken).toBe('0x66705F56f2c88C9474d021D9C6AFE134205a63CE')
    expect(PERPS_ARBITRUM_SEPOLIA.cfdEnginePlanningReader).toBe(release.contracts.cfdEnginePlanningReader.address)
    expect(PERPS_ARBITRUM_SEPOLIA.cfdOrderAdmissionValidator).toBe(release.contracts.cfdOrderAdmissionValidator.address)
    expect(Object.keys(PERPS_RELEASE.contracts)).toHaveLength(31)
    for (const [key, pin] of Object.entries(release.contracts)) {
      expect(PERPS_RELEASE.contracts[key]).toMatchObject({ address: pin.address, runtimeCodeHash: pin.runtimeCodeHash })
    }
  })
  it('pins the reviewed Kernel v4 EntryPoint v0.9 deployment and paymaster', () => {
    expect(kernelSepoliaCanaryProfile.deployment).toBe('kernel-sepolia-direct-v1')
    expect(kernelSepoliaCanaryProfile.chainId).toBe(421614)
    expect(kernelSepoliaCanaryProfile.entryPointVersion).toBe('0.9')
    expect(kernelSepoliaCanaryProfile.accountVersion).toBe('kernel-v4-uups')
    expect(kernelSepoliaCanaryPaymaster?.address).toBe('0x9ff288e30489c4e29b13d6ba960612b5d6db8d50')
  })
  it('retains historical deployment artifacts without selecting them', () => {
    const historical = JSON.parse(readFileSync(path.join(root, 'config/perps/arbitrum-sepolia-v3.json'), 'utf8')) as { release: { version: string; sourceCommit: string } }
    expect(historical.release.version).toBe('v1.3.1')
    expect(historical.release.sourceCommit).toBe('cf86189bcca4813f39d6405a338b77176783eb42')
    const registry = readFileSync(path.join(root, 'apps/frontend/src/contracts/perpsAddresses.ts'), 'utf8')
    expect(registry).toContain('arbitrum-sepolia-v2.1.0.json')
    expect(registry).not.toContain('arbitrum-sepolia-v3.json')
  })
})
