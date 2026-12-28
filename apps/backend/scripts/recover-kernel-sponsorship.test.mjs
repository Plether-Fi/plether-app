import { test } from 'node:test'
import assert from 'node:assert/strict'
import { createRequire } from 'node:module'
import { checkApproval, providers, settings, verifyReady } from './recover-kernel-sponsorship.mjs'
const { keccak256 } = createRequire(new URL('../protection-worker/package.json', import.meta.url))('viem')
const hash = byte => '0x' + byte.repeat(64)
const block = (number, timestamp, byte) => ({ number, hash: hash(byte), timestamp })
const profile = {
  deployment: 'fixture', chainId: 421614, entryPoint: '0x433709009b8330fda32311df1c2afa402ed8d009',
  entryPointCodeHash: keccak256('0xff'),
}
const env = {
  PERPS_CHAIN_ID: '421614', PERPS_RPC_URL: 'https://rpc-internal.sepolia.plether.com/',
  PERPS_RPC_AUTH_TOKEN: 'test', AA_SECURITY_RPC_URL: 'https://arb-sepolia.g.alchemy.com/v2/test',
  AA_KERNEL_PROFILE_JSON: JSON.stringify(profile),
  AA_KERNEL_SPONSORSHIP_JSON: JSON.stringify({ paymaster: '0x' + '1'.repeat(40),
    paymasterCodeHash: keccak256('0xaa'), deploymentBlock: 1, deploymentBlockHash: hash('1') })
    .replace('}', ',"minDepositWei":100000000000000001}'),
}
const cfg = settings(env)
const now = Math.floor(Date.now() / 1000)
const row = { safe_block: '3', safe_block_hash: hash('3'), safe_timestamp: String(now) }

function provider({ safe = '0x3', alter = (_method, _params, result) => result } = {}) {
  const blocks = { '0x1': block('0x1','0x1','1'), '0x3': block('0x3', '0x' + now.toString(16), '3'),
    '0x4': block('0x4','0x' + now.toString(16), '4') }
  return async (method, params) => {
    const result = {
      eth_chainId: '0x66eee',
      eth_getBlockByNumber: blocks[params[0] === 'safe' ? safe : params[0]],
      eth_getCode: params[0] === cfg.entryPoint ? '0xff' : '0xaa',
      eth_call: params[0]?.to === cfg.entryPoint ? '0x' + cfg.minDepositWei.toString(16).padStart(64,'0') : hash('0'),
    }[method]
    return alter(method, params, result)
  }
}

test('reads exact Wei and requires both providers at the lower canonical safe block', async () => {
  assert.equal(cfg.minDepositWei, 100000000000000001n)
  await verifyReady(cfg, [provider(), provider({ safe: '0x4' })], row)
  await assert.rejects(verifyReady(cfg, [provider()], row), /TWO_PROVIDERS/)
  await assert.rejects(verifyReady(cfg, [provider(), provider()], { ...row, safe_block: '2' }), /HEADER/)
})

test('gateway credentials are scoped to this chain and shared routes fail closed', async t => {
  const fetch = t.mock.method(globalThis, 'fetch', async (url, options) => ({
    ok: true, json: async () => ({ jsonrpc: '2.0', id: JSON.parse(options.body).id, result: '0x66eee' }),
  }))
  const pair = providers(cfg, env)
  for (const rpc of pair) await rpc('eth_chainId', [])
  const [[gateway, first], [secondary, second]] = fetch.mock.calls.map(x => x.arguments)
  assert.equal(gateway, env.PERPS_RPC_URL + 'primary')
  assert.equal(first.headers.Authorization, 'Bearer test')
  assert.equal(secondary.href, env.AA_SECURITY_RPC_URL)
  assert.equal(second.headers.Authorization, undefined)
  assert.equal(first.redirect, 'error')
  await assert.rejects(pair[0]('eth_sendRawTransaction', []), /UNSAFE_METHOD/)
  for (const bad of [{ PERPS_RPC_URL: env.AA_SECURITY_RPC_URL }, { AA_SECURITY_RPC_URL: env.PERPS_RPC_URL },
    { PERPS_RPC_URL: 'https://rpc.mainnet.plether.com/' }, { PERPS_RPC_AUTH_TOKEN: '' }]) {
    assert.throws(() => providers(cfg, { ...env, ...bad }), /UNAPPROVED_PROVIDER/)
  }
})

test('outage, disagreement, code changes and low deposit prevent recovery', async () => {
  await assert.rejects(verifyReady(cfg, [provider(), async () => { throw new Error('offline') }], row), /offline/)
  for (const alter of [
    (m, _, r) => m === 'eth_chainId' ? '0x1' : r,
    (m, _, r) => m === 'eth_getCode' ? '0x01' : r,
    (m, p, r) => m === 'eth_call' && p[0].to === cfg.paymaster ? hash('1') : r,
    (m, p, r) => m === 'eth_call' && p[0].to === cfg.entryPoint ? '0x' + (cfg.minDepositWei - 1n).toString(16).padStart(64,'0') : r,
    (m, p, r) => p[0] === 'safe' ? { ...r, hash: hash('9') } : r,
    (m, p, r) => p[0] === '0x1' ? { ...r, hash: hash('9') } : r,
    (m, _, r) => m === 'eth_getBlockByNumber' ? { ...r, timestamp: '0x1' } : r,
  ]) {
    await assert.rejects(verifyReady(cfg, [provider(), provider({ alter })], row))
    await assert.rejects(verifyReady(cfg, [provider({ alter }), provider({ alter })], row))
  }
})

test('rechecks the original anchor and safe height and refuses a moved boundary', async () => {
  for (const tag of ['safe', '0x1', '0x3']) {
    let count = 0
    const alter = (_, [height], result) => height === tag && ++count > 1 ? { ...result, hash: hash('9') } : result
    await assert.rejects(verifyReady(cfg, [provider(), provider({ alter })], row), /HEADER_MISMATCH/)
  }
})

test('resume requires a reviewed scope and recent caught-up evidence at the same height', () => {
  const args = ['--resume','verified-scope','--caught-up']
  checkApproval([...args,'3@' + now], 'verified-scope', '3', now)
  for (const token of ['4@' + now, '3@' + (now - 121), '3@' + (now + 1), '3@' + now + '@unexpected']) {
    assert.throws(() => checkApproval([...args,token], 'verified-scope', '3', now), /HEARTBEAT/)
  }
  assert.throws(() => checkApproval([...args,'3@' + now], 'other', '3', now), /SCOPE/)
  assert.throws(() => checkApproval(args.slice(0,2), 'verified-scope', '3', now), /SCOPE/)
})
