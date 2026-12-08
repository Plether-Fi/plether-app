// Offline candidate generation only. This command never changes the active
// release, enables sponsorship, calls RPC, or broadcasts transactions.
import fs from 'node:fs'
import path from 'node:path'
import { pathToFileURL } from 'node:url'
import { createHash } from 'node:crypto'

const ADDRESS = /^0x[0-9a-fA-F]{40}$/
const HASH = /^0x[0-9a-fA-F]{64}$/
const nonzero = value => !/^0x0+$/.test(value)
const requireValue = (condition, message) => { if (!condition) throw Error(message) }
const requireAddress = (value, label) => requireValue(typeof value === 'string' && ADDRESS.test(value) && nonzero(value), `${label} must be a deployed nonzero address`)
const requireHash = (value, label) => requireValue(typeof value === 'string' && HASH.test(value) && nonzero(value), `${label} must be a nonzero runtime hash`)

export const terraformBindings = {
  perps_settlement_token: 'settlementToken',
  perps_order_router: 'orderRouter',
  perps_order_lifecycle_book: 'orderLifecycleBook',
  perps_cfd_engine: 'cfdEngine',
  perps_margin_clearinghouse: 'marginClearinghouse',
  perps_house_pool: 'housePool',
  perps_plether_oracle: 'pletherOracle',
  perps_senior_vault: 'seniorVault',
  perps_junior_vault: 'juniorVault',
  perps_settlement_monitor_lens: 'settlementMonitorLens',
  perps_cfd_engine_settlement_sidecar: 'cfdEngineSettlementSidecar',
  perps_cfd_engine_lens: 'cfdEngineLens',
  perps_account_lens: 'cfdEngineAccountLens',
  vault_history_house_pool_address: 'housePool',
  vault_history_senior_vault_address: 'seniorVault',
  vault_history_junior_vault_address: 'juniorVault',
}
const aaBindings = {
  settlementToken: 'settlementToken', marginClearinghouse: 'marginClearinghouse',
  cfdEngine: 'cfdEngine', orderRouter: 'orderRouter', orderLifecycleBook: 'orderLifecycleBook',
  policyEvaluator: 'cfdOrderPolicyEvaluator', positionProtectionBook: 'positionProtectionBook',
}
const otherContracts = ['perpsPublicLens', 'settlementMonitorLensSidecar', 'orderRouterAdmin', 'cfdEngineAdmin', 'cfdEnginePlanner', 'cfdEnginePlanningReader',
  'terminalNavBookV2', 'housePoolRedemptionMathSidecar', 'cfdEngineProtocolLens', 'cfdEngineOpenQuoter', 'cfdOrderAdmissionValidator', 'cfdClosePreview',
  'orderRouterExecutionSidecar', 'orderRecoverySidecar', 'orderRouterLiquidationBatchSidecar', 'emergencyPauseCoordinator']

export function settlementContract(manifest) {
  requireValue(manifest?.schemaVersion === 4, 'Canonical Core manifest schema 4 is required')
  return manifest.contracts?.settlementToken
}

export function validateCoreRelease(manifest) {
  requireValue(manifest?.schemaVersion === 4, 'Canonical Core manifest schema 4 is required')
  const chainId = manifest.network?.chainId
  requireValue(chainId === 421614 || chainId === 42161, 'Expected Arbitrum Sepolia (421614) or Arbitrum One (42161)')
  requireValue(['deployed', 'seeded', 'active'].includes(manifest.release?.phase), 'Prepared manifests cannot become app release candidates; use verified deployed evidence')
  requireValue(Number.isSafeInteger(manifest.release.deploymentBlock) && manifest.release.deploymentBlock > 0, 'Missing deployment block')
  requireValue(typeof manifest.release.version === 'string' && /^v[0-9]+\.[0-9]+\.[0-9]+(?:-[a-zA-Z0-9.-]+)?$/.test(manifest.release.version), 'Missing release version')
  requireValue(/^[0-9a-f]{40}$/i.test(manifest.release.sourceCommit ?? ''), 'Missing immutable Core source commit')
  requireValue(manifest.verification?.deployedPhase?.passed === true, 'Core deployed-phase verification must pass')
  requireAddress(manifest.release.pyth, 'release.pyth')
  for (const [name, contract] of Object.entries(manifest.contracts ?? {})) {
    requireAddress(contract?.address, `${name}.address`)
    requireHash(contract?.runtimeCodeHash, `${name}.runtimeCodeHash`)
  }
  const contracts = manifest.contracts
  const expected = new Set([...Object.values(terraformBindings), ...Object.values(aaBindings), ...otherContracts])
  requireValue(Object.keys(contracts).length === expected.size, 'Unexpected canonical contract graph')
  for (const name of new Set([...Object.values(terraformBindings), ...Object.values(aaBindings), ...otherContracts])) {
    requireAddress(contracts[name]?.address, `${name}.address`)
    requireHash(contracts[name]?.runtimeCodeHash, `${name}.runtimeCodeHash`)
  }
  const token = manifest.settlementToken
  const rewards = manifest.rewards
  if (chainId === 421614) {
    requireValue(manifest.network?.name === 'arbitrum-sepolia', 'Expected arbitrum-sepolia network name for chain 421614')
    requireValue(token?.name === 'Mock USDG' && token.symbol === 'USDG' && token.decimals === 6 && token.isMock === true,
      'Schema 4 candidate requires six-decimal MockUSDG metadata')
    requireValue(token.supportsReceiveWithAuthorization === false && token.supportsBridgeFunding === false,
      'MockUSDG must not advertise signed deposits or bridge funding')
    requireValue(contracts.settlementToken.artifact === 'script/DeployPerpsArbitrumSepolia.s.sol:MockUSDG', 'Wrong MockUSDG artifact')
    requireValue(rewards?.status === 'not_applicable' && rewards.payoutAddress === null && rewards.payoutController === null,
      'MockUSDG rewards must remain not applicable with no payout configuration')
    requireValue(JSON.stringify(rewards.holdingContracts) === JSON.stringify(['marginClearinghouse', 'housePool']), 'Unexpected rewards holding contracts')
  } else {
    requireValue(manifest.network?.name === 'arbitrum-one', 'Expected arbitrum-one network name for chain 42161')
    requireValue(typeof token?.name === 'string' && token.name.trim() !== '' && token.symbol === 'USDG' && token.decimals === 6 && token.isMock === false,
      'Arbitrum One candidate requires six-decimal non-mock USDG metadata')
    requireValue(typeof token.supportsReceiveWithAuthorization === 'boolean' && token.supportsBridgeFunding === false,
      'Arbitrum One USDG capabilities must explicitly declare authorization support and disallow bridge funding')
    requireValue(contracts.settlementToken.external === true, 'Arbitrum One settlementToken must be external canonical USDG')
    requireValue(manifest.verification?.authenticatedPythDryRun?.passed === true, 'Arbitrum One release requires a passing authenticated Pyth dry run')
    requireValue(typeof rewards?.status === 'string' && rewards.status.length > 0 && rewards.status !== 'not_applicable',
      'Arbitrum One USDG rewards status must be recorded')
    requireValue(JSON.stringify(rewards.holdingContracts) === JSON.stringify(['marginClearinghouse', 'housePool']), 'Unexpected rewards holding contracts')
  }
  return contracts
}

// Core release preparation stays independent of Kernel v4 AA infrastructure.
// Never copy paymaster/factory addresses or rollout flags from an old release.
export function prepareRelease(manifest, profile, sourceManifestSha256) {
  const contracts = validateCoreRelease(manifest)
  requireValue(manifest.orderInterfaceVersion === 3, 'Core manifest must declare orderInterfaceVersion 3')
  requireValue(/^[a-f0-9]{64}$/i.test(sourceManifestSha256 ?? ''), 'Missing source manifest SHA-256')
  requireValue(typeof profile?.integration?.aaManifestVersion === 'string' && /^perps-aa-[a-z0-9]+(?:-[a-z0-9]+)*-v2$/.test(profile.integration.aaManifestVersion),
    'Set a bounded V2 AA manifest version (perps-aa-...-v2) in the integration profile')
  requireValue(profile.integration.orderInterfaceVersion === 3, 'The current app requires orderInterfaceVersion 3')
  requireValue(Number.isSafeInteger(profile.integration.volumeHistoryStartTimestamp) && profile.integration.volumeHistoryStartTimestamp > 0 && profile.integration.volumeHistoryStartTimestamp % 60 === 0,
    'Set the first whole minute after deployment as volumeHistoryStartTimestamp')
  requireValue(/^[a-f0-9]{64}$/i.test(profile.bundleSha256 ?? ''), 'Set the reviewed release bundle SHA-256')
  const appRelease = structuredClone(manifest)
  appRelease.integration = { ...profile.integration }
  appRelease.release.manifestSha256 = sourceManifestSha256
  appRelease.release.bundleSha256 = profile.bundleSha256
  const manifestFilename = `${manifest.network.name}-${manifest.release.version}.json`
  const coreBindings = {
    perps_chain_id: String(manifest.network.chainId),
    ...Object.fromEntries(Object.entries(terraformBindings).map(([key, name]) => [key, contracts[name].address])),
    vault_history_deployment_block: String(manifest.release.deploymentBlock),
    perps_indexer_start_block: String(manifest.release.deploymentBlock),
  }
  const terraform = manifest.network.chainId === 42161
    ? { perps_release_manifest_path: `../../config/perps/${manifestFilename}`, ...coreBindings }
    : coreBindings
  const backendEnv = Object.fromEntries(Object.entries(coreBindings).map(([key, value]) => [key.toUpperCase(), value]))
  return {
    [manifestFilename]: appRelease,
    'perps-core.tfvars.json': terraform,
    'perps-backend.env.json': backendEnv,
    'activation-review.json': {
      status: 'candidate_only',
      sourceManifestSha256,
      settlementToken: { address: contracts.settlementToken.address, runtimeCodeHash: contracts.settlementToken.runtimeCodeHash },
      requiredFollowups: [
        'Review and publish the complete new Core deployment and ABI bundle; regenerate protection-worker ABI from that bundle.',
        'Review backend/frontend deployment workflow pins and Terraform deployment_target.tf together with the candidate; activate only after the new release pins and evidence have been reviewed.',
        'Configure Kernel v4 AA profile, EntryPoint v0.9 Alto, paymaster policy, RPC and worker signers for the new deployment.',
        'Use a fresh indexer deployment boundary and verify history/competition release isolation before activation.',
        manifest.network.chainId === 42161
          ? 'Verify canonical Arbitrum One USDG onboarding/rewards posture and Kernel AA mainnet profile attestation before enabling live sponsorship.'
          : 'Keep MockUSDG rewards not applicable. Mint to the Trading Account and use approve plus deposit; do not enable EIP-3009 or bridge funding.',
      ],
    },
  }
}

export function writeCandidate(directory, artifacts) {
  // Refuse an existing directory, including every active config/public directory.
  // Validation and rendering happen before this single filesystem mutation.
  const encoded = Object.entries(artifacts).map(([name, value]) => [name, JSON.stringify(value, null, 2) + '\n'])
  fs.mkdirSync(directory, { recursive: false })
  for (const [name, value] of encoded) fs.writeFileSync(path.join(directory, name), value, { flag: 'wx' })
}

if (process.argv[1] && import.meta.url === pathToFileURL(path.resolve(process.argv[1])).href) {
  const [manifestPath, profilePath, outputPath, ...extra] = process.argv.slice(2)
  requireValue(manifestPath && profilePath && outputPath && extra.length === 0,
    'Usage: node scripts/prepare-perps-release.mjs <deployed-core-manifest.json> <integration-profile.json> <new-output-directory>')
  const source = fs.readFileSync(manifestPath)
  const artifacts = prepareRelease(JSON.parse(source), JSON.parse(fs.readFileSync(profilePath)), createHash('sha256').update(source).digest('hex'))
  writeCandidate(outputPath, artifacts)
  console.log(`Prepared ${Object.keys(artifacts).length} candidate files in ${outputPath}. Active configuration unchanged.`)
}
