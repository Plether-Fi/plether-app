import test from 'node:test'
import assert from 'node:assert/strict'
import fs from 'node:fs'
import os from 'node:os'
import path from 'node:path'
import { prepareRelease, validateCoreRelease, writeCandidate, terraformBindings } from './prepare-perps-release.mjs'

const read = name => JSON.parse(fs.readFileSync(new URL(`../${name}`, import.meta.url)))
const legacy = read('config/perps/arbitrum-sepolia-v3.json')
const sha = 'a'.repeat(64)
const profile = () => ({ integration: { orderInterfaceVersion: 3, aaManifestVersion: 'perps-aa-arbitrum-sepolia-mock-usdg-v2', volumeHistoryStartTimestamp: 1800000000 }, bundleSha256: sha })
function mockRelease() {
  // Pure unit-test data. No invented address is emitted to an active release.
  return read('apps/frontend/src/contracts/__tests__/fixtures/perps-canonical-release.json')
}

test('one canonical token binds release manifest, backend, indexer and Terraform candidates', () => {
  const manifest = mockRelease()
  const before = JSON.stringify(manifest)
  const candidates = prepareRelease(manifest, profile(), sha)
  const token = manifest.contracts.settlementToken
  assert.equal(candidates['perps-aa-manifest.json'], undefined)
  assert.equal(candidates['perps-core.tfvars.json'].perps_settlement_token, token.address)
  assert.equal(candidates['perps-backend.env.json'].PERPS_SETTLEMENT_TOKEN, token.address)
  assert.equal(candidates['activation-review.json'].settlementToken.runtimeCodeHash, token.runtimeCodeHash)
  const app = candidates['arbitrum-sepolia-v9.0.0-test.json']
  assert.deepEqual(app.contracts, manifest.contracts)
  assert.equal(app.release.manifestSha256, sha)
  assert.equal(app.release.bundleSha256, sha)
  assert.equal(app.integration.orderInterfaceVersion, 3)
  assert.equal(app.integration.aaManifestVersion, 'perps-aa-arbitrum-sepolia-mock-usdg-v2')
  for (const [key, name] of Object.entries(terraformBindings)) assert.equal(candidates['perps-core.tfvars.json'][key], manifest.contracts[name].address)
  assert.equal(candidates['perps-backend.env.json'].PERPS_INDEXER_START_BLOCK, String(manifest.release.deploymentBlock))
  assert.equal(candidates['perps-backend.env.json'].VAULT_HISTORY_DEPLOYMENT_BLOCK, String(manifest.release.deploymentBlock))
  assert.equal(JSON.stringify(manifest), before)
})

test('historical manifests cannot be consumed by current release tooling', () => {
  assert.throws(() => validateCoreRelease(legacy), /schema 4/)
  assert.throws(() => prepareRelease(legacy, profile(), sha), /schema 4/)
})

test('prepared, missing, unverified, or mismatched deployment data cannot be staged', () => {
  const mutations = [
    release => { delete release.orderInterfaceVersion },
    release => { release.orderInterfaceVersion = 2 },
    release => { release.release.phase = 'prepared' },
    release => { release.verification.deployedPhase.passed = false },
    release => { release.release.deploymentBlock = null },
    release => { release.contracts.settlementToken.address = null },
    release => { release.contracts.settlementToken.address = `0x${'0'.repeat(40)}` },
    release => { release.contracts.settlementToken.runtimeCodeHash = null },
    release => { release.contracts.settlementToken.runtimeCodeHash = `0x${'0'.repeat(64)}` },
    release => { release.contracts.settlementToken.artifact = 'MockUSDC' },
    release => { release.contracts.mockUsdc = legacy.contracts.mockUsdc },
    release => { release.contracts.mockUsdc = release.contracts.settlementToken; delete release.contracts.settlementToken },
    release => { release.settlementToken.supportsReceiveWithAuthorization = true },
    release => { release.settlementToken.supportsBridgeFunding = true },
    release => { release.settlementToken.decimals = 18 },
    release => { release.rewards.payoutAddress = mockRelease().contracts.settlementToken.address },
    release => { release.contracts.orderRouter.address = null },
    release => { release.contracts.cfdEnginePlanner.runtimeCodeHash = null },
    release => { release.release.pyth = null },
  ]
  for (const mutate of mutations) {
    const release = mockRelease(); mutate(release)
    assert.throws(() => prepareRelease(release, profile(), sha))
  }
})

test('profile template rejects missing or malformed integration fields', () => {
  assert.throws(() => prepareRelease(mockRelease(), read('config/perps/mock-usdg-integration-profile.example.json'), sha))
  for (const version of ['unit-test-mock-usdg', 'perps-aa-test-v1', '', 42]) {
    const invalid = profile(); invalid.integration.aaManifestVersion = version
    assert.throws(() => prepareRelease(mockRelease(), invalid, sha), /manifest version/)
  }
  for (const version of [undefined, 2, 4]) {
    const invalid = profile(); invalid.integration.orderInterfaceVersion = version
    assert.throws(() => prepareRelease(mockRelease(), invalid, sha), /orderInterfaceVersion 3/)
  }
  const incompleteGraph = mockRelease(); delete incompleteGraph.contracts.cfdClosePreview
  assert.throws(() => prepareRelease(incompleteGraph, profile(), sha), /canonical contract graph|cfdClosePreview/)
  const timestamp = profile(); timestamp.integration.volumeHistoryStartTimestamp += 1
  assert.throws(() => prepareRelease(mockRelease(), timestamp, sha), /first whole minute/)
})

test('candidate writing refuses existing paths and leaves active release bytes untouched', () => {
  const temp = fs.mkdtempSync(path.join(os.tmpdir(), 'perps-usdg-candidate-test-'))
  const activePath = new URL('../config/perps/arbitrum-sepolia-v2.2.0.json', import.meta.url)
  const before = fs.readFileSync(activePath)
  try {
    const target = path.join(temp, 'candidate')
    const files = prepareRelease(mockRelease(), profile(), sha)
    writeCandidate(target, files)
    assert.deepEqual(JSON.parse(fs.readFileSync(path.join(target, 'arbitrum-sepolia-v9.0.0-test.json'))), files['arbitrum-sepolia-v9.0.0-test.json'])
    assert.throws(() => writeCandidate(target, files), /EEXIST/)
    assert.throws(() => writeCandidate(new URL('../config/perps/', import.meta.url), files), /EEXIST/)
    assert.deepEqual(fs.readFileSync(activePath), before)
  } finally { fs.rmSync(temp, { recursive: true, force: true }) }
})

test('Arbitrum One (42161) canonical USDG release prepares manifest, Terraform overlay with manifest path, and backend env', () => {
  const mainnet = mockRelease()
  mainnet.network = { name: 'arbitrum-one', chainId: 42161 }
  mainnet.release.version = 'v2.3.0'
  mainnet.contracts.settlementToken = {
    external: true,
    address: '0x004B506865409877C9fA29bfb1ebA929984B9bbC',
    runtimeCodeHash: mainnet.contracts.settlementToken.runtimeCodeHash,
  }
  mainnet.settlementToken = {
    name: 'Global Dollar',
    symbol: 'USDG',
    decimals: 6,
    isMock: false,
    supportsReceiveWithAuthorization: true,
    supportsBridgeFunding: false,
  }
  mainnet.rewards = {
    status: 'pending_onboarding',
    holdingContracts: ['marginClearinghouse', 'housePool'],
    payoutAddress: null,
    payoutController: null,
  }
  mainnet.verification.authenticatedPythDryRun = { timestamp: '2026-12-08T11:11:40Z', passed: true }
  const mainnetProfile = {
    integration: { orderInterfaceVersion: 3, aaManifestVersion: 'perps-aa-arbitrum-one-usdg-230-v2', volumeHistoryStartTimestamp: 1800000000 },
    bundleSha256: sha,
  }
  const candidates = prepareRelease(mainnet, mainnetProfile, sha)
  assert.equal(candidates['arbitrum-one-v2.3.0.json'].network.chainId, 42161)
  assert.equal(candidates['perps-core.tfvars.json'].perps_release_manifest_path, '../../config/perps/arbitrum-one-v2.3.0.json')
  assert.equal(candidates['perps-core.tfvars.json'].perps_chain_id, '42161')
  assert.equal(candidates['perps-backend.env.json'].PERPS_CHAIN_ID, '42161')
  assert.equal(candidates['perps-backend.env.json'].PERPS_RELEASE_MANIFEST_PATH, undefined)

  for (const mutate of [
    value => { value.settlementToken.isMock = true },
    value => { value.contracts.settlementToken.external = false },
    value => { value.settlementToken.supportsBridgeFunding = true },
    value => { value.verification.authenticatedPythDryRun.passed = false },
    value => { value.rewards.status = 'not_applicable' },
    value => { value.network.name = 'arbitrum-sepolia' },
  ]) {
    const invalid = structuredClone(mainnet); mutate(invalid)
    assert.throws(() => validateCoreRelease(invalid))
  }
})
