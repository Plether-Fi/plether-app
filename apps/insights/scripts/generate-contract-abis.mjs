#!/usr/bin/env node
/**
 * Generate the full per-contract ABI + NatSpec documentation bundle for
 * Plether Insights smart contract pages.
 *
 * Supported input modes (choose one):
 *   1. --bundle <path/to/perps-<version>-<network>.tar.gz>
 *      Extracts full compiled ABIs for every contract in the pinned release manifest,
 *      verifying the tarball SHA-256 against `release.bundleSha256` (unless `--skip-checksum`).
 *
 *   2. --artifacts-dir <path/to/foundry-out>
 *      Reads Foundry JSON build artifacts compiled from plether-core (including full ABIs,
 *      NatSpec userdoc/devdoc, compiler settings, and runtime bytecode sizes).
 *
 *   3. --from-repo-fixtures
 *      Seeds the registry from compiled consumer ABIs already checked into this repo
 *      (apps/frontend/src/contracts/__tests__/fixtures/perps-canonical-source-abis.json)
 *      plus standard ERC-20 / EIP-2612 metadata for settlementToken.
 *
 * Options:
 *   --manifest <path>   Manifest JSON path (default: ../../config/perps/arbitrum-sepolia-v2.2.0.json)
 *   --output <path>     Output JSON path (default: src/contracts/generated/perpsContractAbis.json)
 *   --skip-checksum     Skip release.bundleSha256 check when loading a local tarball
 *   --check             Verify existing output file matches regenerated JSON without writing
 */

import { execFileSync } from 'node:child_process'
import { createHash } from 'node:crypto'
import { existsSync, mkdirSync, readdirSync, readFileSync, statSync, writeFileSync } from 'node:fs'
import { dirname, join, resolve } from 'node:path'
import { fileURLToPath } from 'node:url'

const scriptDir = dirname(fileURLToPath(import.meta.url))
const insightsRoot = resolve(scriptDir, '..')
const repoRoot = resolve(insightsRoot, '../..')

const args = process.argv.slice(2)
const option = (name) => {
  const idx = args.indexOf(name)
  return idx >= 0 ? args[idx + 1] : undefined
}
const hasFlag = (name) => args.includes(name)

const bundlePath = option('--bundle')
const artifactsDir = option('--artifacts-dir')
const fromRepoFixtures = hasFlag('--from-repo-fixtures')
const manifestPath = resolve(
  insightsRoot,
  option('--manifest') ?? '../../config/perps/arbitrum-sepolia-v2.2.0.json',
)
const outputPath = resolve(
  insightsRoot,
  option('--output') ?? 'src/contracts/generated/perpsContractAbis.json',
)
const skipChecksum = hasFlag('--skip-checksum')
const checkOnly = hasFlag('--check')

const modes = [Boolean(bundlePath), Boolean(artifactsDir), fromRepoFixtures].filter(Boolean).length
if (modes !== 1) {
  console.error(
    'Usage: node scripts/generate-contract-abis.mjs ' +
      '(--bundle <tar.gz> | --artifacts-dir <foundry-out> | --from-repo-fixtures) ' +
      '[--manifest <path>] [--output <path>] [--skip-checksum] [--check]',
  )
  process.exit(1)
}

const sha256 = (data) => createHash('sha256').update(data).digest('hex')

/**
 * Canonical Solidity contract name candidates for every manifest contract key.
 * When a manifest entry specifies `artifact: "path/File.sol:ContractName"`, that
 * name is tried first, followed by the canonical fallback list below.
 */
const CANONICAL_CONTRACT_NAMES = {
  settlementToken: ['MockUSDG', 'USDG', 'ERC20'],
  marginClearinghouse: ['MarginClearinghouse'],
  cfdEngine: ['ArbitrumSepoliaReleaseEngine', 'CfdEngine'],
  cfdEnginePlanningReader: ['CfdEnginePlanningReader'],
  terminalNavBookV2: ['TerminalNavBookV2'],
  cfdEnginePlanner: ['CfdEnginePlanner'],
  cfdEngineSettlementSidecar: ['CfdEngineSettlementSidecar'],
  cfdEngineAdmin: ['CfdEngineAdmin'],
  housePoolRedemptionMathSidecar: ['HousePoolRedemptionMathSidecar'],
  housePool: ['ArbitrumSepoliaReleaseHousePool', 'HousePool'],
  cfdEngineProtocolLens: ['CfdEngineProtocolLens'],
  seniorVault: ['TrancheVault'],
  juniorVault: ['TrancheVault'],
  cfdEngineAccountLens: ['CfdEngineAccountLens'],
  cfdEngineLens: ['CfdEngineLens'],
  cfdEngineOpenQuoter: ['CfdEngineOpenQuoter'],
  cfdOrderAdmissionValidator: ['CfdOrderAdmissionValidator'],
  cfdOrderPolicyEvaluator: ['CfdOrderPolicyEvaluator'],
  cfdClosePreview: ['CfdClosePreview'],
  orderRouterExecutionSidecar: ['OrderRouterExecutionSidecar'],
  orderRecoverySidecar: ['OrderRecoverySidecar'],
  pletherOracle: ['ArbitrumSepoliaReleaseOracle', 'PletherOracle'],
  orderRouterLiquidationBatchSidecar: ['OrderRouterLiquidationBatchSidecar'],
  orderLifecycleBook: ['OrderLifecycleBook'],
  orderRouter: ['ArbitrumSepoliaReleaseRouter', 'OrderRouter'],
  orderRouterAdmin: ['OrderRouterAdmin'],
  positionProtectionBook: ['PositionProtectionBook'],
  perpsPublicLens: ['PerpsPublicLens'],
  settlementMonitorLens: ['SettlementMonitorLens'],
  settlementMonitorLensSidecar: ['SettlementMonitorLensSidecar'],
  emergencyPauseCoordinator: ['EmergencyPauseCoordinator'],
}

/**
 * Base Solidity contracts whose contract-level NatSpec title/notice/details
 * should enrich thin release wrapper contracts (e.g. ArbitrumSepoliaReleaseRouter -> OrderRouter).
 */
const BASE_DOC_CONTRACT_FOR_KEY = {
  cfdEngine: 'CfdEngine',
  housePool: 'HousePool',
  pletherOracle: 'PletherOracle',
  orderRouter: 'OrderRouter',
}

const REPO_FIXTURE_KEY_MAP = {
  perpsPublicLens: { fixtureKey: 'PERPS_PUBLIC_LENS_ABI', artifactName: 'PerpsPublicLens' },
  marginClearinghouse: {
    fixtureKey: 'PERPS_MARGIN_CLEARINGHOUSE_ABI',
    artifactName: 'MarginClearinghouse',
  },
  orderRouter: { fixtureKey: 'PERPS_ORDER_ROUTER_ABI', artifactName: 'OrderRouter' },
  orderLifecycleBook: {
    fixtureKey: 'PERPS_ORDER_LIFECYCLE_BOOK_ABI',
    artifactName: 'OrderLifecycleBook',
  },
  cfdOrderPolicyEvaluator: {
    fixtureKey: 'PERPS_ORDER_POLICY_EVALUATOR_ABI',
    artifactName: 'CfdOrderPolicyEvaluator',
  },
  cfdEngine: { fixtureKey: 'PERPS_CFD_ENGINE_ABI', artifactName: 'CfdEngine' },
  housePool: { fixtureKey: 'PERPS_HOUSE_POOL_ABI', artifactName: 'HousePool' },
  pletherOracle: { fixtureKey: 'PERPS_PLETHER_ORACLE_ABI', artifactName: 'PletherOracle' },
  cfdEngineLens: { fixtureKey: 'PERPS_CFD_ENGINE_LENS_ABI', artifactName: 'CfdEngineLens' },
  cfdEngineAccountLens: {
    fixtureKey: 'PERPS_CFD_ENGINE_ACCOUNT_LENS_ABI',
    artifactName: 'CfdEngineAccountLens',
  },
  cfdClosePreview: { fixtureKey: 'PERPS_CFD_CLOSE_PREVIEW_ABI', artifactName: 'CfdClosePreview' },
  seniorVault: { fixtureKey: 'TRANCHE_VAULT_READ_ABI', artifactName: 'TrancheVault' },
  juniorVault: { fixtureKey: 'TRANCHE_VAULT_READ_ABI', artifactName: 'TrancheVault' },
  positionProtectionBook: {
    fixtureKey: 'PERPS_POSITION_PROTECTION_BOOK_ABI',
    artifactName: 'PositionProtectionBook',
  },
}

const STANDARD_ERC20_ABI = [
  {
    type: 'function',
    name: 'name',
    stateMutability: 'view',
    inputs: [],
    outputs: [{ name: '', type: 'string' }],
  },
  {
    type: 'function',
    name: 'symbol',
    stateMutability: 'view',
    inputs: [],
    outputs: [{ name: '', type: 'string' }],
  },
  {
    type: 'function',
    name: 'decimals',
    stateMutability: 'view',
    inputs: [],
    outputs: [{ name: '', type: 'uint8' }],
  },
  {
    type: 'function',
    name: 'totalSupply',
    stateMutability: 'view',
    inputs: [],
    outputs: [{ name: '', type: 'uint256' }],
  },
  {
    type: 'function',
    name: 'balanceOf',
    stateMutability: 'view',
    inputs: [{ name: 'account', type: 'address' }],
    outputs: [{ name: '', type: 'uint256' }],
  },
  {
    type: 'function',
    name: 'allowance',
    stateMutability: 'view',
    inputs: [
      { name: 'owner', type: 'address' },
      { name: 'spender', type: 'address' },
    ],
    outputs: [{ name: '', type: 'uint256' }],
  },
  {
    type: 'function',
    name: 'nonces',
    stateMutability: 'view',
    inputs: [{ name: 'owner', type: 'address' }],
    outputs: [{ name: '', type: 'uint256' }],
  },
  {
    type: 'function',
    name: 'DOMAIN_SEPARATOR',
    stateMutability: 'view',
    inputs: [],
    outputs: [{ name: '', type: 'bytes32' }],
  },
  {
    type: 'function',
    name: 'approve',
    stateMutability: 'nonpayable',
    inputs: [
      { name: 'spender', type: 'address' },
      { name: 'value', type: 'uint256' },
    ],
    outputs: [{ name: '', type: 'bool' }],
  },
  {
    type: 'function',
    name: 'transfer',
    stateMutability: 'nonpayable',
    inputs: [
      { name: 'to', type: 'address' },
      { name: 'value', type: 'uint256' },
    ],
    outputs: [{ name: '', type: 'bool' }],
  },
  {
    type: 'function',
    name: 'transferFrom',
    stateMutability: 'nonpayable',
    inputs: [
      { name: 'from', type: 'address' },
      { name: 'to', type: 'address' },
      { name: 'value', type: 'uint256' },
    ],
    outputs: [{ name: '', type: 'bool' }],
  },
  {
    type: 'event',
    name: 'Transfer',
    anonymous: false,
    inputs: [
      { name: 'from', type: 'address', indexed: true },
      { name: 'to', type: 'address', indexed: true },
      { name: 'value', type: 'uint256', indexed: false },
    ],
  },
  {
    type: 'event',
    name: 'Approval',
    anonymous: false,
    inputs: [
      { name: 'owner', type: 'address', indexed: true },
      { name: 'spender', type: 'address', indexed: true },
      { name: 'value', type: 'uint256', indexed: false },
    ],
  },
]

function cleanText(value) {
  if (typeof value !== 'string') return undefined
  const normalized = value.replace(/\s+/g, ' ').trim()
  return normalized.length > 0 ? normalized : undefined
}

function cleanStringRecord(obj) {
  if (!obj || typeof obj !== 'object') return undefined
  const entries = Object.entries(obj)
    .map(([k, v]) => [k, cleanText(v)])
    .filter(([, v]) => v !== undefined)
  if (entries.length === 0) return undefined
  return Object.fromEntries(entries)
}

function extractEntryDocs(userMap, devMap) {
  const keys = new Set([
    ...Object.keys(userMap ?? {}),
    ...Object.keys(devMap ?? {}),
  ])
  const result = {}
  for (const sig of Array.from(keys).sort((a, b) => a.localeCompare(b))) {
    const u = userMap?.[sig]
    const d = devMap?.[sig]
    const doc = {}
    const notice = cleanText(u?.notice)
    const details = cleanText(d?.details)
    const params = cleanStringRecord(d?.params)
    const returns = cleanStringRecord(d?.returns)
    if (notice) doc.notice = notice
    if (details) doc.details = details
    if (params) doc.params = params
    if (returns) doc.returns = returns
    if (Object.keys(doc).length > 0) {
      result[sig] = doc
    }
  }
  return result
}

function extractContractDocs(artifact, baseArtifact) {
  const userdoc = artifact?.userdoc ?? artifact?.metadata?.output?.userdoc
  const devdoc = artifact?.devdoc ?? artifact?.metadata?.output?.devdoc
  const baseUserdoc = baseArtifact?.userdoc ?? baseArtifact?.metadata?.output?.userdoc
  const baseDevdoc = baseArtifact?.devdoc ?? baseArtifact?.metadata?.output?.devdoc

  const title = cleanText(devdoc?.title) ?? cleanText(baseDevdoc?.title)
  const notice = cleanText(userdoc?.notice) ?? cleanText(baseUserdoc?.notice)
  const details = cleanText(devdoc?.details) ?? cleanText(baseDevdoc?.details)

  const methods = extractEntryDocs(
    { ...(baseUserdoc?.methods ?? {}), ...(userdoc?.methods ?? {}) },
    { ...(baseDevdoc?.methods ?? {}), ...(devdoc?.methods ?? {}) },
  )
  const events = extractEntryDocs(
    { ...(baseUserdoc?.events ?? {}), ...(userdoc?.events ?? {}) },
    { ...(baseDevdoc?.events ?? {}), ...(devdoc?.events ?? {}) },
  )
  const errors = extractEntryDocs(
    { ...(baseUserdoc?.errors ?? {}), ...(userdoc?.errors ?? {}) },
    { ...(baseDevdoc?.errors ?? {}), ...(devdoc?.errors ?? {}) },
  )

  // Solc devdoc.errors values can be arrays of { details, params } per overloaded error.
  for (const [sig, val] of Object.entries({ ...(baseDevdoc?.errors ?? {}), ...(devdoc?.errors ?? {}) })) {
    if (!Array.isArray(val) || val.length === 0) continue
    const first = val[0]
    const detailsText = cleanText(first?.details)
    const params = cleanStringRecord(first?.params)
    if (detailsText || params) {
      errors[sig] = {
        ...(errors[sig] ?? {}),
        ...(detailsText ? { details: detailsText } : {}),
        ...(params ? { params } : {}),
      }
    }
  }
  for (const [sig, val] of Object.entries({ ...(baseUserdoc?.errors ?? {}), ...(userdoc?.errors ?? {}) })) {
    if (!Array.isArray(val) || val.length === 0) continue
    const noticeText = cleanText(val[0]?.notice)
    if (noticeText) {
      errors[sig] = {
        ...(errors[sig] ?? {}),
        notice: noticeText,
      }
    }
  }

  const docs = {}
  if (title) docs.title = title
  if (notice) docs.notice = notice
  if (details) docs.details = details
  if (Object.keys(methods).length > 0) docs.methods = methods
  if (Object.keys(events).length > 0) docs.events = events
  if (Object.keys(errors).length > 0) docs.errors = errors
  return Object.keys(docs).length > 0 ? docs : undefined
}

function extractCompilerMetadata(artifact) {
  const meta =
    typeof artifact?.metadata === 'string'
      ? JSON.parse(artifact.metadata)
      : artifact?.metadata
  const deployedHex = artifact?.deployedBytecode?.object
  const runtimeBytecodeBytes =
    typeof deployedHex === 'string' && deployedHex.startsWith('0x')
      ? Math.floor((deployedHex.length - 2) / 2)
      : undefined
  const compilerVersion = meta?.compiler?.version
  const evmVersion = meta?.settings?.evmVersion
  const optimizerRuns = meta?.settings?.optimizer?.runs
  const viaIR = meta?.settings?.viaIR

  const info = {}
  if (typeof compilerVersion === 'string') info.compilerVersion = compilerVersion
  if (typeof evmVersion === 'string') info.evmVersion = evmVersion
  if (typeof optimizerRuns === 'number') info.optimizerRuns = optimizerRuns
  if (typeof viaIR === 'boolean') info.viaIR = viaIR
  if (typeof runtimeBytecodeBytes === 'number' && runtimeBytecodeBytes > 0) {
    info.runtimeBytecodeBytes = runtimeBytecodeBytes
  }
  return Object.keys(info).length > 0 ? info : undefined
}

function summarizeAbi(abi) {
  let readCount = 0
  let writeCount = 0
  let eventCount = 0
  let errorCount = 0

  for (const item of abi) {
    if (item.type === 'function') {
      if (item.stateMutability === 'view' || item.stateMutability === 'pure') {
        readCount += 1
      } else {
        writeCount += 1
      }
    } else if (item.type === 'event') {
      eventCount += 1
    } else if (item.type === 'error') {
      errorCount += 1
    }
  }

  return {
    readCount,
    writeCount,
    eventCount,
    errorCount,
    abiSha256: sha256(JSON.stringify(abi)),
  }
}

function parseArtifactJson(raw) {
  const parsed = JSON.parse(raw)
  if (Array.isArray(parsed)) return { abi: parsed, artifact: null }
  if (parsed && typeof parsed === 'object' && Array.isArray(parsed.abi)) {
    return { abi: parsed.abi, artifact: parsed }
  }
  throw new Error('JSON file does not contain a top-level ABI array or .abi property')
}

function candidateNamesForKey(key, manifestEntry) {
  const names = []
  if (typeof manifestEntry?.artifact === 'string') {
    const colon = manifestEntry.artifact.lastIndexOf(':')
    const fromArtifact = colon >= 0 ? manifestEntry.artifact.slice(colon + 1) : manifestEntry.artifact
    if (fromArtifact) names.push(fromArtifact)
  }
  for (const fallback of CANONICAL_CONTRACT_NAMES[key] ?? []) {
    if (!names.includes(fallback)) names.push(fallback)
  }
  const pascal = key.charAt(0).toUpperCase() + key.slice(1)
  if (!names.includes(pascal)) names.push(pascal)
  return names
}

function indexArtifactsDir(dir) {
  const byName = new Map()
  const stack = [dir]
  while (stack.length > 0) {
    const current = stack.pop()
    for (const entry of readdirSync(current)) {
      const fullPath = join(current, entry)
      const st = statSync(fullPath)
      if (st.isDirectory()) {
        stack.push(fullPath)
      } else if (entry.endsWith('.json') && !entry.endsWith('.metadata.json')) {
        const name = entry.slice(0, -'.json'.length)
        if (!byName.has(name)) {
          byName.set(name, fullPath)
        }
      }
    }
  }
  return byName
}

function loadFromBundle(tarPath, manifest) {
  const resolvedTar = resolve(tarPath)
  const actualSha = sha256(readFileSync(resolvedTar))
  const expectedSha = manifest.release?.bundleSha256
  if (!skipChecksum && expectedSha && actualSha !== expectedSha) {
    throw new Error(
      `Bundle SHA-256 mismatch: expected ${expectedSha} from manifest, got ${actualSha}. ` +
        'Pass --skip-checksum only for local development tarballs.',
    )
  }

  const listing = execFileSync('tar', ['-tzf', resolvedTar], { encoding: 'utf8' })
    .split(/\r?\n/)
    .map((line) => line.trim())
    .filter(Boolean)

  const byContractName = new Map()
  for (const entry of listing) {
    const match = entry.match(/(?:^|\/)abi\/([^/]+)\.json$/)
    if (match) {
      byContractName.set(match[1], entry)
    }
  }

  const contracts = {}
  const missing = []
  for (const [key, entry] of Object.entries(manifest.contracts ?? {})) {
    const candidates = candidateNamesForKey(key, entry)
    let matchedName = null
    let matchedTarEntry = null
    for (const candidate of candidates) {
      if (byContractName.has(candidate)) {
        matchedName = candidate
        matchedTarEntry = byContractName.get(candidate)
        break
      }
    }
    if (!matchedTarEntry) {
      missing.push(`${key} (tried: ${candidates.join(', ')})`)
      continue
    }
    const raw = execFileSync('tar', ['-xOzf', resolvedTar, matchedTarEntry], { encoding: 'utf8' })
    const { abi, artifact } = parseArtifactJson(raw)
    const docs = artifact ? extractContractDocs(artifact, null) : undefined
    const compiler = artifact ? extractCompilerMetadata(artifact) : undefined
    contracts[key] = {
      artifactName: matchedName,
      coverage: 'full',
      ...summarizeAbi(abi),
      ...(compiler ? { compiler } : {}),
      ...(docs ? { docs } : {}),
      abi,
    }
  }

  return {
    sourceMode: 'release-bundle',
    bundleSha256: actualSha,
    contracts,
    missing,
  }
}

function loadFromArtifactsDir(dirPath, manifest) {
  const resolvedDir = resolve(dirPath)
  const index = indexArtifactsDir(resolvedDir)

  const contracts = {}
  const missing = []
  for (const [key, entry] of Object.entries(manifest.contracts ?? {})) {
    const candidates = candidateNamesForKey(key, entry)
    let matchedName = null
    let matchedFile = null
    for (const candidate of candidates) {
      if (index.has(candidate)) {
        matchedName = candidate
        matchedFile = index.get(candidate)
        break
      }
    }
    if (!matchedFile) {
      missing.push(`${key} (tried: ${candidates.join(', ')})`)
      continue
    }
    const { abi, artifact } = parseArtifactJson(readFileSync(matchedFile, 'utf8'))
    const baseName = BASE_DOC_CONTRACT_FOR_KEY[key]
    const baseFile = baseName && baseName !== matchedName ? index.get(baseName) : null
    const baseArtifact = baseFile ? parseArtifactJson(readFileSync(baseFile, 'utf8')).artifact : null

    const docs = artifact ? extractContractDocs(artifact, baseArtifact) : undefined
    const compiler = artifact ? extractCompilerMetadata(artifact) : undefined

    contracts[key] = {
      artifactName: matchedName,
      coverage: 'full',
      ...summarizeAbi(abi),
      ...(compiler ? { compiler } : {}),
      ...(docs ? { docs } : {}),
      abi,
    }
  }

  return {
    sourceMode: 'foundry-artifacts',
    bundleSha256: manifest.release?.bundleSha256 ?? null,
    contracts,
    missing,
  }
}

function loadFromRepoFixtures(manifest) {
  const fixturePath = resolve(
    repoRoot,
    'apps/frontend/src/contracts/__tests__/fixtures/perps-canonical-source-abis.json',
  )
  const fixtures = JSON.parse(readFileSync(fixturePath, 'utf8'))

  const contracts = {}
  const missing = []
  for (const key of Object.keys(manifest.contracts ?? {})) {
    if (key === 'settlementToken') {
      contracts[key] = {
        artifactName: 'ERC20',
        coverage: 'subset',
        ...summarizeAbi(STANDARD_ERC20_ABI),
        abi: STANDARD_ERC20_ABI,
      }
      continue
    }
    const mapped = REPO_FIXTURE_KEY_MAP[key]
    if (!mapped || !Array.isArray(fixtures[mapped.fixtureKey])) {
      missing.push(key)
      continue
    }
    const abi = fixtures[mapped.fixtureKey]
    contracts[key] = {
      artifactName: mapped.artifactName,
      coverage: 'subset',
      ...summarizeAbi(abi),
      abi,
    }
  }

  return {
    sourceMode: 'repo-fixtures',
    bundleSha256: manifest.release?.bundleSha256 ?? null,
    contracts,
    missing,
  }
}

const manifest = JSON.parse(readFileSync(manifestPath, 'utf8'))
const loaded = bundlePath
  ? loadFromBundle(bundlePath, manifest)
  : artifactsDir
    ? loadFromArtifactsDir(artifactsDir, manifest)
    : loadFromRepoFixtures(manifest)

const sortedContractEntries = Object.entries(loaded.contracts).sort(([a], [b]) =>
  a.localeCompare(b),
)

const artifacts = {}
const contractArtifactMap = {}
for (const [key, entry] of sortedContractEntries) {
  const artifactKey = entry.artifactName
  if (!artifacts[artifactKey]) {
    artifacts[artifactKey] = entry
  } else if (artifacts[artifactKey].abiSha256 !== entry.abiSha256) {
    artifacts[key] = entry
    contractArtifactMap[key] = key
    continue
  }
  contractArtifactMap[key] = artifactKey
}

const sortedArtifacts = Object.fromEntries(
  Object.entries(artifacts).sort(([a], [b]) => a.localeCompare(b)),
)

const payload = {
  schemaVersion: 3,
  releaseVersion: manifest.release?.version ?? null,
  sourceCommit: manifest.release?.sourceCommit ?? null,
  bundleSha256: loaded.bundleSha256,
  sourceMode: loaded.sourceMode,
  totalManifestContracts: Object.keys(manifest.contracts ?? {}).length,
  bundledContracts: Object.keys(contractArtifactMap).length,
  contracts: contractArtifactMap,
  artifacts: sortedArtifacts,
}

const serialized = `${JSON.stringify(payload)}\n`

if (checkOnly) {
  if (!existsSync(outputPath)) {
    console.error(`Missing generated ABI file: ${outputPath}`)
    process.exit(1)
  }
  const existing = readFileSync(outputPath, 'utf8')
  if (existing !== serialized) {
    console.error(`Generated ABI file is out of date: ${outputPath}`)
    process.exit(1)
  }
  console.log(
    `OK: ${outputPath} matches (${payload.bundledContracts}/${payload.totalManifestContracts} contracts, mode=${payload.sourceMode})`,
  )
  process.exit(0)
}

mkdirSync(dirname(outputPath), { recursive: true })
writeFileSync(outputPath, serialized, 'utf8')

console.log(
  `Wrote ${outputPath} (${payload.bundledContracts}/${payload.totalManifestContracts} contracts, mode=${payload.sourceMode})`,
)
console.log('Reminder: regenerate backend error selectors with `node ../../scripts/generate-backend-contract-errors.mjs`')
if (loaded.missing.length > 0) {
  console.log(`Contracts without bundled ABI (${loaded.missing.length}): ${loaded.missing.join(', ')}`)
}
