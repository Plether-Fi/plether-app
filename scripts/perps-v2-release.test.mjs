import test from 'node:test'
import assert from 'node:assert/strict'
import fs from 'node:fs'
import { createHash } from 'node:crypto'
import { prepareRelease, terraformBindings, validateCoreRelease } from './prepare-perps-release.mjs'
import { validateBackendDeployment } from './validate-perps-deployment.mjs'

const read = file => fs.readFileSync(new URL('../' + file, import.meta.url))
const json = file => JSON.parse(read(file))
const sha = bytes => createHash('sha256').update(bytes).digest('hex')
const evidence = 'config/perps/evidence/v2.2.0/'
const core = json(evidence + 'manifest.json')
const release = json('config/perps/arbitrum-sepolia-v2.2.0.json')

test('published v2 asset and app consumer inventory retain exact checksums', () => {
  assert.equal(sha(read(evidence + 'manifest.json')), '9d4423e68e94f84d2094773c466e6ca5163a8cef6d8f25305c57b13adfa5696d')
  const bundle = json(evidence + 'consumer-bundle.json')
  assert.equal(bundle.sourceCommit, core.release.sourceCommit)
  assert.equal(release.release.bundleSha256, sha(read(evidence + 'consumer-bundle.json')))
  for (const [file, digest] of Object.entries(bundle.files)) assert.equal(sha(read(file)), digest, file)
  const sdk = json(evidence + 'sdk-compatibility.json')
  assert.equal(sdk.artifactSourceCommit, json('config/perps-aa-client-release.json').sourceCommit)
  assert.equal(sdk.protocolSourceCommit, core.release.sourceCommit)
  assert.equal(sdk.runtimeSourcePath, 'packages/perps-aa-client/src')
})

test('one evidence/profile pair reproduces release manifest, backend and Terraform configurations', () => {
  const candidate = prepareRelease(core, json(evidence + 'integration-profile.json'), sha(read(evidence + 'manifest.json')))
  assert.deepEqual(candidate['arbitrum-sepolia-v2.2.0.json'], release)
  assert.equal(candidate['perps-aa-manifest.json'], undefined)
  assert.deepEqual(candidate['perps-core.tfvars.json'], json('infra/terraform/sepolia-core-v2.2.0.tfvars.json'))
  assert.deepEqual(candidate['perps-backend.env.json'], json(evidence + 'backend.env.json'))
})

test('new history begins at the observed deployment block and first following whole minute', () => {
  const block = json(evidence + 'deployment-block.json')
  assert.equal(Number(BigInt(block.number)), release.release.deploymentBlock)
  assert.equal((Number(BigInt(block.timestamp)) - Number(BigInt(block.timestamp)) % 60) + 60, release.integration.volumeHistoryStartTimestamp)
  const previous = json('config/perps/arbitrum-sepolia-v2.1.0.json')
  assert.notEqual(release.contracts.orderRouter.address, previous.contracts.orderRouter.address)
  assert.notEqual(release.integration.aaManifestVersion, previous.integration.aaManifestVersion)
})

test('complete v2.2 graph agrees with observed runtimes and includes the planning reader and admission validator', () => {
  validateCoreRelease(core)
  assert.equal(Object.keys(core.contracts).length, 31)
  const observed = json(evidence + 'runtime-verification.json')
  assert.equal(observed.chainId, release.network.chainId)
  for (const [name, pin] of Object.entries(core.contracts)) {
    assert.deepEqual(observed.contracts[name], { address: pin.address, runtimeCodeHash: pin.runtimeCodeHash })
  }
  assert.equal(observed.bindings.planningReader, core.contracts.cfdEnginePlanningReader.address)
  assert.equal(observed.bindings.orderAdmissionValidator, core.contracts.cfdOrderAdmissionValidator.address)
  assert.equal(observed.bindings.settlementTokenDecimals, 6)
  const incomplete = structuredClone(core)
  delete incomplete.contracts.cfdOrderAdmissionValidator
  assert.throws(() => validateCoreRelease(incomplete), /contract graph/)
})

const mainnetEvidence = 'config/perps/evidence/v2.3.0/'
const mainnetCore = json(mainnetEvidence + 'manifest.json')
const mainnetRelease = json('config/perps/arbitrum-one-v2.3.0.json')

test('published Arbitrum One v2.3.0 asset and app consumer inventory retain exact checksums', () => {
  assert.equal(sha(read(mainnetEvidence + 'manifest.json')), '389edf22bb81f173bb1d3ac02bbc38670a2d413014c969e192478ec5569886a5')
  const bundle = json(mainnetEvidence + 'consumer-bundle.json')
  assert.equal(bundle.sourceCommit, mainnetCore.release.sourceCommit)
  assert.equal(mainnetRelease.release.bundleSha256, sha(read(mainnetEvidence + 'consumer-bundle.json')))
  for (const [file, digest] of Object.entries(bundle.files)) assert.equal(sha(read(file)), digest, file)
  const sdk = json(mainnetEvidence + 'sdk-compatibility.json')
  assert.equal(sdk.artifactSourceCommit, json('config/perps-aa-client-release.json').sourceCommit)
  assert.equal(sdk.protocolSourceCommit, mainnetCore.release.sourceCommit)
  assert.equal(sdk.runtimeSourcePath, 'packages/perps-aa-client/src')
})

test('Arbitrum One v2.3.0 evidence reproduces mainnet manifest, backend env, Terraform overlay and deployment validation', () => {
  const candidate = prepareRelease(mainnetCore, json(mainnetEvidence + 'integration-profile.json'), sha(read(mainnetEvidence + 'manifest.json')))
  assert.deepEqual(candidate['arbitrum-one-v2.3.0.json'], mainnetRelease)
  assert.deepEqual(candidate['perps-core.tfvars.json'], json('infra/terraform/mainnet-core-v2.3.0.tfvars.json'))
  assert.deepEqual(candidate['perps-backend.env.json'], json(mainnetEvidence + 'backend.env.json'))

  const canonicalTask = {
    containerDefinitions: [{
      name: 'plether-api',
      environment: [
        ...Object.entries(terraformBindings).map(([key, name]) => ({ name: key.toUpperCase(), value: mainnetRelease.contracts[name].address })),
        { name: 'PERPS_CHAIN_ID', value: '42161' },
        { name: 'PERPS_INDEXER_START_BLOCK', value: String(mainnetRelease.release.deploymentBlock) },
        { name: 'VAULT_HISTORY_DEPLOYMENT_BLOCK', value: String(mainnetRelease.release.deploymentBlock) },
      ],
    }],
  }
  assert.doesNotThrow(() => validateBackendDeployment(mainnetRelease, canonicalTask, canonicalTask))
})

test('Arbitrum One v2.3.0 history boundary and 31-contract runtime graph agree with observed chain state', () => {
  validateCoreRelease(mainnetCore)
  assert.equal(mainnetRelease.network.chainId, 42161)
  assert.equal(mainnetRelease.release.phase, 'active')
  assert.equal(mainnetRelease.settlementToken.isMock, false)
  assert.equal(mainnetRelease.settlementToken.supportsReceiveWithAuthorization, true)
  assert.equal(Object.keys(mainnetCore.contracts).length, 31)
  const block = json(mainnetEvidence + 'deployment-block.json')
  assert.equal(Number(BigInt(block.number)), mainnetRelease.release.deploymentBlock)
  assert.equal((Number(BigInt(block.timestamp)) - Number(BigInt(block.timestamp)) % 60) + 60, mainnetRelease.integration.volumeHistoryStartTimestamp)
  const observed = json(mainnetEvidence + 'runtime-verification.json')
  assert.equal(observed.chainId, mainnetRelease.network.chainId)
  for (const [name, pin] of Object.entries(mainnetCore.contracts)) {
    assert.deepEqual(observed.contracts[name], { address: pin.address, runtimeCodeHash: pin.runtimeCodeHash })
  }
  assert.equal(observed.bindings.planningReader, mainnetCore.contracts.cfdEnginePlanningReader.address)
  assert.equal(observed.bindings.orderAdmissionValidator, mainnetCore.contracts.cfdOrderAdmissionValidator.address)
  assert.equal(observed.bindings.settlementTokenDecimals, 6)
})
