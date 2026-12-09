import assert from 'node:assert/strict'
import { readFile } from 'node:fs/promises'
import { fileURLToPath } from 'node:url'
import { performance } from 'node:perf_hooks'
import ts from 'typescript'
import { createPublicClient, custom, isAddress, keccak256 } from 'viem'

// Read-only differential check against the pinned deployed protocol. This never
// deploys, signs, changes state, uses a wallet, or sends a transaction. The helper
// is created only inside an eth_call and disappears with that call's EVM state.
if (process.argv.includes('--help')) {
  console.log(`Read-only differential check for the deployless Max quoter.

Usage:
  ARB_SEPOLIA_RPC_URL=https://your-archive-rpc npm run test:max-open-quote-live

Environment:
  ARB_SEPOLIA_RPC_URL  Required Arbitrum Sepolia archive RPC URL.
  MAX_OPEN_BLOCK      Optional block; defaults to 333358907.
  MAX_OPEN_ACCOUNT    Optional funded sample; defaults to the public operator\'s
                      0x9314586D4068C73B23a64d7406Ca8FfEeCc2cBFc account.

Checks canonical deployment code hashes, full legacy/new quote parity, reward
reservations and one eth_call per Max calculation. Nothing is broadcast.`)
  process.exit(0)
}

const rpc = process.env.ARB_SEPOLIA_RPC_URL
assert.ok(rpc, 'Set ARB_SEPOLIA_RPC_URL to an Arbitrum Sepolia archive RPC')
const account = process.env.MAX_OPEN_ACCOUNT ?? '0x9314586D4068C73B23a64d7406Ca8FfEeCc2cBFc'
assert.ok(isAddress(account), 'MAX_OPEN_ACCOUNT must be an address')
const blockNumber = BigInt(process.env.MAX_OPEN_BLOCK ?? '333358907')
const root = new URL('../../../', import.meta.url)
const manifest = JSON.parse(await readFile(new URL('config/perps/arbitrum-sepolia-v2.2.0.json', root), 'utf8'))
assert.ok(blockNumber >= BigInt(manifest.release.deploymentBlock), 'Block predates the pinned deployment')
const at = name => manifest.contracts[name].address

async function importTypeScript(url) {
  const source = (await readFile(url, 'utf8')).replace(/^export \{.*\} from .*$/mg, '')
  const { outputText, diagnostics } = ts.transpileModule(source, {
    compilerOptions: { target: ts.ScriptTarget.ES2022, module: ts.ModuleKind.ESNext },
    reportDiagnostics: true,
  })
  assert.equal(diagnostics?.length ?? 0, 0, `Cannot transpile ${fileURLToPath(url)}`)
  return import(`data:text/javascript;base64,${Buffer.from(outputText).toString('base64')}`)
}
const abi = await importTypeScript(new URL('../src/contracts/abis/Perps.ts', import.meta.url))
const generated = await importTypeScript(new URL('../src/contracts/generated/perpsMaxOpenQuoter.ts', import.meta.url))
const helperAbi = generated.PERPS_MAX_OPEN_QUOTER_ABI
const helperCode = generated.PERPS_MAX_OPEN_QUOTER_BYTECODE
// Omit gas on read-only deployless eth_calls so Arbitrum Nitro skips L1 poster
// calldata gas charging (gasForL1) and enforces its own node rpc.gascap.
assert.ok(helperAbi && helperCode, 'Missing generated Max quoter ABI or creation bytecode')
const requests = []
const client = createPublicClient({ transport: custom({ request: async ({ method, params }) => {
  requests.push(method)
  const response = await fetch(rpc, {
    method: 'POST', headers: { 'content-type': 'application/json' },
    body: JSON.stringify({ jsonrpc: '2.0', id: 1, method, params }),
    signal: AbortSignal.timeout(60_000),
  })
  assert.ok(response.ok, `RPC HTTP ${response.status}`)
  const result = await response.json()
  if (result.error) throw Object.assign(new Error(result.error.message), result.error)
  return result.result
} }, { retryCount: 0 }) })
assert.equal(await client.getChainId(), manifest.network.chainId)
for (const name of ['cfdEngine', 'cfdEngineLens', 'orderRouter']) {
  const code = await client.getCode({ address: at(name), blockNumber })
  assert.ok(code, `${name} missing at block ${blockNumber}`)
  assert.equal(keccak256(code), manifest.contracts[name].runtimeCodeHash, `${name} code hash differs from the pinned release`)
}
const read = (name, addressName, abiName, args = []) => client.readContract({
  address: at(addressName), abi: abi[abiName], functionName: name, args, blockNumber,
})
const [availableAssets, maximumBounty, capPrice, status, riskParams, isFadWindow, toleranceBps] = await Promise.all([
  read('getFreeBuyingPowerAssets', 'marginClearinghouse', 'PERPS_MARGIN_CLEARINGHOUSE_ABI', [account]),
  read('maxOpenOrderExecutionBountyAssets', 'orderRouter', 'PERPS_ORDER_ROUTER_ABI'),
  read('CAP_PRICE', 'cfdEngine', 'PERPS_CFD_ENGINE_ABI'),
  read('getProtocolStatus', 'perpsPublicLens', 'PERPS_PUBLIC_LENS_ABI'),
  read('riskParams', 'cfdEngine', 'PERPS_CFD_ENGINE_ABI'),
  read('isFadWindow', 'cfdEngine', 'PERPS_CFD_ENGINE_ABI'),
  read('minOpenSlippageToleranceBps', 'cfdEngine', 'PERPS_CFD_ENGINE_ABI'),
])
const oraclePrice = status.lastMarkPrice
const quantum = 100n * 10n ** 18n
const scale = 10n ** 20n
const price = oraclePrice < capPrice ? oraclePrice : capPrice
const activeMarginBps = isFadWindow ? riskParams[4] : riskParams[2]
const initMarginBps = riskParams[3]
const minBountyAssets = riskParams[6]
const bountyBps = riskParams[7]
const lowPrice = toleranceBps === 0n ? price : (price * (10_000n - toleranceBps) / 10_000n || 1n)
const rawHigh = toleranceBps === 0n ? price : (price * (10_000n + toleranceBps) + 9_999n) / 10_000n
const highPrice = rawHigh < capPrice ? rawHigh : capPrice
function withinStandaloneFunding(preview, marginDelta) {
  const vpiCost = preview.vpiAssets > 0n ? preview.vpiAssets : 0n
  const costAssets = preview.executionFeeAssets + vpiCost
  const scaledBounty = preview.notionalAssets * bountyBps / 10_000n
  const reserveAssets = scaledBounty > minBountyAssets ? scaledBounty : minBountyAssets
  if (costAssets > marginDelta || reserveAssets > marginDelta - costAssets) return false
  const equityAssets = marginDelta - costAssets - reserveAssets
  const scaledInitial = preview.notionalAssets * initMarginBps / 10_000n
  const initialReq = scaledInitial > minBountyAssets ? scaledInitial : minBountyAssets
  const activeReq = preview.notionalAssets * activeMarginBps / 10_000n
  return equityAssets > initialReq && equityAssets > activeReq &&
    preview.notionalAssets * 10_000n <= equityAssets * 0xffff_ffffn
}
function withinLeverage(preview, limit) {
  assert.ok(preview.valid, `Intermediate canonical planner rejection: ${preview.invalidReason}`)
  assert.ok(preview.postEquityAssets > 0n, 'Nonpositive post-trade equity')
  const notional = preview.postSize * price / scale
  return (notional * 10_000n + preview.postEquityAssets - 1n) / preview.postEquityAssets <= limit
}
async function evaluateCandidate(side, sizeDelta, marginDelta, preview, limit) {
  const levOk = withinLeverage(preview, limit)
  if (!withinStandaloneFunding(preview, marginDelta)) return { tooSmall: false, levOk, standaloneOk: false, failureReason: 6 }
  for (const bandPrice of [...new Set([highPrice, lowPrice])].filter(p => p !== price)) {
    const bp = await read('previewOpen', 'cfdEngineLens', 'PERPS_CFD_ENGINE_LENS_ABI', [account, side, sizeDelta, marginDelta, bandPrice])
    if (!bp.valid) {
      if (bp.invalidReason === 3) return { tooSmall: true, levOk, standaloneOk: false, failureReason: 0 }
      if ([5, 6, 9, 10].includes(bp.invalidReason)) return { tooSmall: false, levOk, standaloneOk: false, failureReason: 6 }
      if ([4, 7, 11].includes(bp.invalidReason)) return { tooSmall: false, levOk, standaloneOk: false, failureReason: bp.invalidReason }
      assert.ok(false, `Intermediate canonical planner rejection at band price: ${bp.invalidReason}`)
    }
    if (bp.postEquityAssets <= 0n || !withinStandaloneFunding(bp, marginDelta)) {
      return { tooSmall: false, levOk, standaloneOk: false, failureReason: 6 }
    }
  }
  return { tooSmall: false, levOk, standaloneOk: true, failureReason: 0 }
}
async function originalQuote(side, marginDelta, limit) {
  const quote = await read('quoteMaxOpen', 'cfdEngineLens', 'PERPS_CFD_ENGINE_LENS_ABI', [account, side, marginDelta, oraclePrice])
  if (!quote.preview.valid || quote.maxSizeDelta === 0n) return quote
  const initial = await evaluateCandidate(side, quote.maxSizeDelta, marginDelta, quote.preview, limit)
  if (!initial.tooSmall && initial.levOk && initial.standaloneOk) return quote
  let lower = 0n
  let upper = (quote.maxSizeDelta + quantum - 1n) / quantum
  let best
  let anyStandaloneValid = !initial.tooSmall && initial.standaloneOk
  let lastFailureReason = !initial.tooSmall && !initial.standaloneOk ? initial.failureReason : 0
  for (let attempt = 0; lower + 1n < upper; attempt++) {
    assert.ok(attempt < 64, 'Legacy leverage search did not converge')
    const midpoint = (lower + upper) / 2n
    const sizeDelta = midpoint * quantum
    const preview = await read('previewOpen', 'cfdEngineLens', 'PERPS_CFD_ENGINE_LENS_ABI', [account, side, sizeDelta, marginDelta, oraclePrice])
    if (!preview.valid && preview.invalidReason === 3) { lower = midpoint; continue }
    const check = await evaluateCandidate(side, sizeDelta, marginDelta, preview, limit)
    if (check.tooSmall) { lower = midpoint; continue }
    if (check.standaloneOk) anyStandaloneValid = true
    else lastFailureReason = check.failureReason
    if (check.levOk && check.standaloneOk) {
      lower = midpoint
      best = { sizeDelta, preview }
    } else upper = midpoint
  }
  if (!best && !anyStandaloneValid) {
    const reason = lastFailureReason || 6
    return { ...quote, maxSizeDelta: 0n, limitingReason: reason, preview: { ...quote.preview, valid: false, invalidReason: reason } }
  }
  return { ...quote, maxSizeDelta: best?.sizeDelta ?? 0n, preview: best?.preview ?? quote.preview }
}
let constrainedPositive = 0
for (const scenario of [
  { side: 0, leverage: 100_000n, protection: 0n },
  { side: 0, leverage: 1n, protection: 0n },
  { side: 0, leverage: 330_000n, protection: 400_000n },
  { side: 0, leverage: 4_294_967_295n, protection: 0n },
  { side: 1, leverage: 100_000n, protection: 0n },
]) {
  const reserved = maximumBounty + scenario.protection
  const marginDelta = availableAssets > reserved ? availableAssets - reserved : 0n
  assert.ok(marginDelta > 0n, 'Differential sample must have funded free buying power')
  const oldStart = performance.now()
  const oldReadsStart = requests.length
  const expected = await originalQuote(scenario.side, marginDelta, scenario.leverage)
  const oldMilliseconds = Math.round(performance.now() - oldStart)
  const oldRequests = requests.length - oldReadsStart
  const newStart = performance.now()
  const newReadsStart = requests.length
  const [actualMargin, actual] = await client.readContract({
    code: helperCode, abi: helperAbi, functionName: 'quoteAvailable',
    args: [at('cfdEngineLens'), at('cfdEngine'), at('orderRouter'), account,
      scenario.side, availableAssets, scenario.protection, oraclePrice, scenario.leverage],
    blockNumber,
  })
  const newMilliseconds = Math.round(performance.now() - newStart)
  const newRequests = requests.slice(newReadsStart)
  assert.deepEqual(newRequests, ['eth_call'], 'A Max quote must use exactly one RPC request')
  assert.equal(actualMargin, marginDelta, 'Execution/protection reward reservations differ')
  assert.deepEqual(actual, expected, 'Single-RPC quote differs from the original canonical-lens search')
  const fixed = await client.readContract({
    code: helperCode, abi: helperAbi, functionName: 'quoteWithMargin',
    args: [at('cfdEngineLens'), at('cfdEngine'), account, scenario.side,
      marginDelta, oraclePrice, scenario.leverage], blockNumber,
  })
  assert.deepEqual(fixed, expected, 'Review-specific fixed-margin quote differs')
  if (expected.maxSizeDelta > 0n && oldRequests > 1) constrainedPositive++
  console.log(JSON.stringify({ side: scenario.side, leverageBps: scenario.leverage.toString(),
    protectionAssets: scenario.protection.toString(), maxTokens: (expected.maxSizeDelta / 10n ** 18n).toString(),
    oldRequests, singleRpcRequests: newRequests.length, oldMilliseconds, singleRpcMilliseconds: newMilliseconds }))
}
assert.ok(constrainedPositive > 0, 'Scenarios must exercise a positive leverage-constrained maximum')
console.log(`Single-RPC Max matches all canonical quote fields at Arbitrum Sepolia block ${blockNumber}.`)
