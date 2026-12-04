#!/usr/bin/env node
import assert from 'node:assert/strict'
import { createHash } from 'node:crypto'
import { execFileSync } from 'node:child_process'
import { existsSync, mkdirSync, readFileSync, writeFileSync } from 'node:fs'
import { homedir } from 'node:os'
import { dirname, resolve } from 'node:path'
import { fileURLToPath } from 'node:url'

const root = resolve(dirname(fileURLToPath(import.meta.url)), '..')
const project = resolve(root, 'apps/frontend/contracts/max-open')
const check = process.argv.includes('--check')
assert.ok(process.argv.slice(2).every(arg => arg === '--check'), 'Usage: node scripts/generate-perps-review-helpers.mjs [--check]')

const compilerVersion = '0.8.39+commit.ce47f2c8'
const svmCompiler = resolve(homedir(), '.svm/0.8.39/solc-0.8.39')
const solc = process.env.SOLC_BINARY ?? (existsSync(svmCompiler) ? svmCompiler : 'solc')
assert.ok(execFileSync(solc, ['--version'], { encoding: 'utf8' }).includes(`Version: ${compilerVersion}`),
  `Use solc ${compilerVersion}; set SOLC_BINARY to its executable`)

const sources = {
  'FullPrecisionMath.sol': { content: readFileSync(resolve(project, 'FullPrecisionMath.sol'), 'utf8') },
  'PerpsStandaloneOpenFunding.sol': { content: readFileSync(resolve(project, 'PerpsStandaloneOpenFunding.sol'), 'utf8') },
  'PerpsMaxOpenQuoter.sol': { content: readFileSync(resolve(project, 'PerpsMaxOpenQuoter.sol'), 'utf8') },
  'PerpsOrderReviewHelper.sol': { content: readFileSync(resolve(project, 'PerpsOrderReviewHelper.sol'), 'utf8') },
  'KernelAccountReviewHelper.sol': { content: readFileSync(resolve(project, 'KernelAccountReviewHelper.sol'), 'utf8') },
  'KernelGatewayAttestationHelper.sol': { content: readFileSync(resolve(project, 'KernelGatewayAttestationHelper.sol'), 'utf8') },
}
const settings = {
  optimizer: { enabled: true, runs: 1 }, viaIR: true, evmVersion: 'cancun',
  metadata: { bytecodeHash: 'none', appendCBOR: false },
  outputSelection: { '*': { '*': ['abi', 'evm.bytecode.object'] } },
}
const compiled = JSON.parse(execFileSync(solc, ['--standard-json'], {
  input: JSON.stringify({ language: 'Solidity', sources, settings }), encoding: 'utf8', maxBuffer: 16 * 1024 * 1024,
}))
const errors = compiled.errors?.filter(error => error.severity === 'error') ?? []
assert.equal(errors.length, 0, errors.map(error => error.formattedMessage).join('\n'))

const stripInternalType = value => Array.isArray(value) ? value.map(stripInternalType)
  : value && typeof value === 'object'
    ? Object.fromEntries(Object.entries(value).filter(([key]) => key !== 'internalType').map(([key, child]) => [key, stripInternalType(child)]))
    : value

const perpsSource = readFileSync(resolve(root, 'apps/frontend/src/contracts/abis/Perps.ts'), 'utf8')
const closePreviewSource = readFileSync(resolve(root, 'apps/frontend/src/contracts/abis/CfdClosePreview.ts'), 'utf8')
function extractAbi(source, exportName) {
  const marker = `export const ${exportName} = `
  const start = source.indexOf(marker) + marker.length
  assert.ok(start >= marker.length, `Missing ${exportName}`)
  return JSON.parse(source.slice(start, source.indexOf('] as const', start) + 1))
}

function checkInterfaceParity(localContract, localFile, canonicalAbi, functionNames) {
  const localAbi = compiled.contracts[localFile][localContract].abi
  for (const name of functionNames) {
    const candidates = canonicalAbi.filter(item => item.type === 'function' && item.name === name)
    const actuals = localAbi.filter(item => item.type === 'function' && item.name === name)
    assert.ok(candidates.length > 0 && actuals.length > 0, `Missing ABI function ${name} on ${localContract}`)
    for (const actual of actuals) {
      const strippedActual = stripInternalType(actual)
      const matched = candidates.some(expected => {
        try {
          assert.deepEqual(strippedActual, stripInternalType(expected))
          return true
        } catch {
          return false
        }
      })
      assert.ok(matched, `Local ${localContract}.${name} differs from canonical ABI`)
    }
  }
}

checkInterfaceParity('IReviewOrderRouter', 'PerpsOrderReviewHelper.sol', extractAbi(perpsSource, 'PERPS_ORDER_ROUTER_ABI'), [
  'engine', 'lifecycleBook', 'policyEvaluator', 'positionProtectionBook', 'maxExecutionWindowSeconds',
  'openOrderExecutionBountyBps', 'minOpenOrderExecutionBountyAssets', 'maxOpenOrderExecutionBountyAssets', 'maxPendingOrders',
])
checkInterfaceParity('IReviewLifecycleBook', 'PerpsOrderReviewHelper.sol', extractAbi(perpsSource, 'PERPS_ORDER_LIFECYCLE_BOOK_ABI'), [
  'ROUTER', 'ENGINE', 'CLEARINGHOUSE', 'HOUSE_POOL', 'INTENT_TYPEHASH', 'currentExecutionConfigHash', 'clientIntent',
])
checkInterfaceParity('IReviewEngine', 'PerpsOrderReviewHelper.sol', extractAbi(perpsSource, 'PERPS_CFD_ENGINE_ABI'), [
  'clearinghouse', 'pool', 'lastMarkPrice', 'CAP_PRICE', 'minOpenSlippageToleranceBps', 'isFadWindow', 'riskParams',
])
checkInterfaceParity('IReviewPublicLens', 'PerpsOrderReviewHelper.sol', extractAbi(perpsSource, 'PERPS_PUBLIC_LENS_ABI'), [
  'ENGINE', 'ORDER_ROUTER', 'HOUSE_POOL', 'getPosition', 'getPendingOrders',
])
checkInterfaceParity('IReviewProtectionBook', 'PerpsOrderReviewHelper.sol', extractAbi(perpsSource, 'PERPS_POSITION_PROTECTION_BOOK_ABI'), [
  'ROUTER', 'activePositionProtectionId', 'getPositionProtection',
])
checkInterfaceParity('IReviewClearinghouse', 'PerpsOrderReviewHelper.sol', extractAbi(perpsSource, 'PERPS_MARGIN_CLEARINGHOUSE_ABI'), [
  'getFreeBuyingPowerAssets',
])
checkInterfaceParity('IReviewHousePool', 'PerpsOrderReviewHelper.sol', extractAbi(perpsSource, 'PERPS_HOUSE_POOL_ABI'), [
  'totalAssets',
])
checkInterfaceParity('IReviewOracle', 'PerpsOrderReviewHelper.sol', extractAbi(perpsSource, 'PERPS_PLETHER_ORACLE_ABI'), [
  'getLatestPrice',
])
checkInterfaceParity('IReviewPolicyEvaluator', 'PerpsOrderReviewHelper.sol', extractAbi(perpsSource, 'PERPS_ORDER_POLICY_EVALUATOR_ABI'), [
  'assessOrder',
])
checkInterfaceParity('IReviewClosePreview', 'PerpsOrderReviewHelper.sol', extractAbi(closePreviewSource, 'PERPS_CFD_CLOSE_PREVIEW_ABI'), [
  'previewClose',
])
checkInterfaceParity('IKernelEngineReview', 'KernelAccountReviewHelper.sol', extractAbi(perpsSource, 'PERPS_CFD_ENGINE_ABI'), [
  'positions',
])
checkInterfaceParity('IKernelProtectionBookReview', 'KernelAccountReviewHelper.sol', extractAbi(perpsSource, 'PERPS_POSITION_PROTECTION_BOOK_ABI'), [
  'activePositionProtectionId', 'getPositionProtection',
])
checkInterfaceParity('IKernelLifecycleBookReview', 'KernelAccountReviewHelper.sol', extractAbi(perpsSource, 'PERPS_ORDER_LIFECYCLE_BOOK_ABI'), [
  'clientIntent',
])
checkInterfaceParity('IKernelOrderRouterReview', 'KernelAccountReviewHelper.sol', extractAbi(perpsSource, 'PERPS_ORDER_ROUTER_ABI'), [
  'maxExecutionWindowSeconds',
])

const sha256 = value => createHash('sha256').update(value).digest('hex')

function emitArtifact({ contractFile, contractName, outputAbiFrom, exportPrefix, outputFile, sourceSubset }) {
  const contract = compiled.contracts[contractFile][contractName]
  const bytecode = `0x${contract.evm.bytecode.object}`
  assert.ok(bytecode.length > 2 && !bytecode.includes('_'), `Missing or unlinked bytecode for ${contractName}`)
  const byteSize = (bytecode.length - 2) / 2
  // PublicRpc limits HTTP JSON-RPC request bodies to 65,536 bytes (~32 KB hex).
  assert.ok(byteSize < 24_000, `${contractName} creation bytecode (${byteSize} bytes) exceeds safe public RPC body margin`)
  const provenance = {
    compiler: compilerVersion,
    settings,
    sourceSha256: sha256(JSON.stringify(sourceSubset)),
    creationBytecodeSha256: sha256(bytecode),
  }
  let extraExports = ''
  if (outputAbiFrom) {
    const abiContract = compiled.contracts[contractFile][outputAbiFrom.contractName]
    const fn = abiContract.abi.find(item => item.type === 'function' && item.name === outputAbiFrom.functionName)
    assert.ok(fn && Array.isArray(fn.outputs), `Missing ${outputAbiFrom.contractName}.${outputAbiFrom.functionName} outputs`)
    extraExports = `\nexport const ${exportPrefix}_OUTPUT_ABI = ${JSON.stringify(stripInternalType(fn.outputs), null, 2)} as const\n`
  }
  const output = `// Generated by scripts/generate-perps-review-helpers.mjs. Do not edit.\n` +
    `// Deployless creation bytecode; it is only executed inside eth_call.\n` +
    `export const ${exportPrefix}_PROVENANCE = ${JSON.stringify(provenance, null, 2)} as const\n\n` +
    `export const ${exportPrefix}_ABI = ${JSON.stringify(stripInternalType(contract.abi), null, 2)} as const\n` +
    extraExports +
    `\nexport const ${exportPrefix}_BYTECODE = '${bytecode}' as const\n`
  const outputPath = resolve(root, outputFile)
  if (check) {
    assert.equal(readFileSync(outputPath, 'utf8'), output, `Generated ${contractName} is stale; rerun this script without --check`)
  } else {
    mkdirSync(dirname(outputPath), { recursive: true })
    writeFileSync(outputPath, output)
  }
  console.log(`${check ? 'Verified' : 'Generated'} ${contractName} (${byteSize} creation bytes)`)
}

emitArtifact({
  contractFile: 'PerpsOrderReviewHelper.sol',
  contractName: 'PerpsOrderReviewHelper',
  outputAbiFrom: { contractName: 'PerpsOrderReviewHelperCallable', functionName: 'reviewOrder' },
  exportPrefix: 'PERPS_ORDER_REVIEW_HELPER',
  outputFile: 'apps/frontend/src/contracts/generated/perpsOrderReviewHelper.ts',
  sourceSubset: {
    'FullPrecisionMath.sol': sources['FullPrecisionMath.sol'],
    'PerpsStandaloneOpenFunding.sol': sources['PerpsStandaloneOpenFunding.sol'],
    'PerpsMaxOpenQuoter.sol': sources['PerpsMaxOpenQuoter.sol'],
    'PerpsOrderReviewHelper.sol': sources['PerpsOrderReviewHelper.sol'],
  },
})

emitArtifact({
  contractFile: 'KernelAccountReviewHelper.sol',
  contractName: 'KernelAccountReviewHelper',
  exportPrefix: 'KERNEL_ACCOUNT_REVIEW_HELPER',
  outputFile: 'apps/frontend/src/contracts/generated/kernelAccountReviewHelper.ts',
  sourceSubset: {
    'KernelAccountReviewHelper.sol': sources['KernelAccountReviewHelper.sol'],
  },
})

function emitHaskellArtifact({ contractFile, contractName, moduleName, outputFile, sourceSubset }) {
  const contract = compiled.contracts[contractFile][contractName]
  const rawHex = contract.evm.bytecode.object.toLowerCase()
  const bytecode = `0x${rawHex}`
  assert.ok(rawHex.length > 0 && rawHex.length % 2 === 0 && /^[0-9a-f]+$/.test(rawHex),
    `Missing or unlinked bytecode for ${contractName}`)
  const byteSize = rawHex.length / 2
  assert.ok(byteSize < 24_000, `${contractName} creation bytecode (${byteSize} bytes) exceeds safe RPC body margin`)
  const sourceHash = sha256(JSON.stringify(sourceSubset))
  const bytecodeHash = sha256(bytecode)
  const chunkSize = 120
  const hexChunks = []
  for (let i = 0; i < rawHex.length; i += chunkSize) {
    hexChunks.push(`  "${rawHex.slice(i, i + chunkSize)}"`)
  }
  const output = `{-# LANGUAGE OverloadedStrings #-}\n\n` +
    `-- | Auto-generated by scripts/generate-perps-review-helpers.mjs. Do not edit.\n` +
    `-- Deployless creation bytecode for ${contractName} (${byteSize} bytes); executed only inside eth_call.\n` +
    `-- Compiler: solc ${compilerVersion} (viaIR=true, optimizer runs=1, evmVersion=cancun).\n` +
    `module ${moduleName}\n` +
    `  ( kernelGatewayAttestationHelperBytecodeHex\n` +
    `  , kernelGatewayAttestationHelperSourceSha256\n` +
    `  , kernelGatewayAttestationHelperBytecodeSha256\n` +
    `  ) where\n\n` +
    `import Data.Text (Text)\n` +
    `import qualified Data.Text as T\n\n` +
    `kernelGatewayAttestationHelperSourceSha256 :: Text\n` +
    `kernelGatewayAttestationHelperSourceSha256 = "${sourceHash}"\n\n` +
    `kernelGatewayAttestationHelperBytecodeSha256 :: Text\n` +
    `kernelGatewayAttestationHelperBytecodeSha256 = "${bytecodeHash}"\n\n` +
    `kernelGatewayAttestationHelperBytecodeHex :: Text\n` +
    `kernelGatewayAttestationHelperBytecodeHex = T.concat\n` +
    `  [\n${hexChunks.join(',\n')}\n  ]\n`
  const outputPath = resolve(root, outputFile)
  if (check) {
    assert.equal(readFileSync(outputPath, 'utf8'), output, `Generated ${contractName} is stale; rerun this script without --check`)
  } else {
    mkdirSync(dirname(outputPath), { recursive: true })
    writeFileSync(outputPath, output)
  }
  console.log(`${check ? 'Verified' : 'Generated'} ${contractName} (${byteSize} creation bytes)`)
}

emitHaskellArtifact({
  contractFile: 'KernelGatewayAttestationHelper.sol',
  contractName: 'KernelGatewayAttestationHelper',
  moduleName: 'Plether.AA.KernelAttestationHelperGenerated',
  outputFile: 'apps/backend/src/Plether/AA/KernelAttestationHelperGenerated.hs',
  sourceSubset: {
    'KernelGatewayAttestationHelper.sol': sources['KernelGatewayAttestationHelper.sol'],
  },
})
