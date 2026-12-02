import {
  decodeErrorResult,
  decodeFunctionData,
  parseAbi,
  toFunctionSelector,
  type Abi,
  type Hex,
} from 'viem'
import type { TxTraceCallFrame } from '../api/execution'
import { collectProtocolErrorAbi, type ContractAbiBundle } from '../contracts/registry'
import { shortAddress } from './format'

export interface TraceKnownAddress {
  label: string
  contractKey?: string
}

export interface DecodedTraceParam {
  name: string
  type: string
  value: string
}

export interface DecodedTraceCallFrame {
  id: string
  depth: number
  type: string
  from: string | null
  to: string | null
  toLabel: string
  toContractKey?: string
  gasUsed: bigint | null
  gasLimit: bigint | null
  input: string | null
  output: string | null
  functionName: string | null
  functionSelector: string | null
  decodedInputs: DecodedTraceParam[]
  isError: boolean
  isDeepestError: boolean
  hasErrorInSubtree: boolean
  errorText: string | null
  contractError: string | null
  revertSelector: string | null
  revertMessage: string | null
  decodedRevertArgs: DecodedTraceParam[]
  calls: DecodedTraceCallFrame[]
}

const ENTRYPOINT_V09_ADDRESS = '0x433709009b8330fda32311df1c2afa402ed8d009'

const AA_AND_COMMON_ABI = parseAbi([
  'function handleOps((address sender, uint256 nonce, bytes initCode, bytes callData, bytes32 accountGasLimits, uint256 preVerificationGas, bytes32 gasFees, bytes paymasterAndData, bytes signature)[] ops, address beneficiary)',
  'function innerHandleOp(bytes callData, (address sender, uint256 nonce, uint256 verificationGasLimit, uint256 callGasLimit, uint256 paymasterVerificationGasLimit, uint256 paymasterPostOpGasLimit, uint256 preVerificationGas, address paymaster, uint256 maxFeePerGas, uint256 maxPriorityFeePerGas) opInfo, bytes context) returns (uint256 actualGasCost)',
  'function executeUserOp((address sender, uint256 nonce, bytes initCode, bytes callData, bytes32 accountGasLimits, uint256 preVerificationGas, bytes32 gasFees, bytes paymasterAndData, bytes signature) userOp, bytes32 userOpHash)',
  'function execute(bytes32 mode, bytes executionCalldata)',
  'function validateUserOp((address sender, uint256 nonce, bytes initCode, bytes callData, bytes32 accountGasLimits, uint256 preVerificationGas, bytes32 gasFees, bytes paymasterAndData, bytes signature) userOp, bytes32 userOpHash, uint256 missingAccountFunds) returns (uint256)',
  'function validatePaymasterUserOp((address sender, uint256 nonce, bytes initCode, bytes callData, bytes32 accountGasLimits, uint256 preVerificationGas, bytes32 gasFees, bytes paymasterAndData, bytes signature) userOp, bytes32 userOpHash, uint256 maxCost) returns (bytes context, uint256 validationData)',
  'function postOp(uint8 mode, bytes context, uint256 actualGasCost, uint256 actualUserOpFeePerGas)',
  'function approve(address spender, uint256 amount) returns (bool)',
  'function transfer(address to, uint256 amount) returns (bool)',
  'function transferFrom(address from, address to, uint256 amount) returns (bool)',
  'error FailedOp(uint256 opIndex, string reason)',
  'error FailedOpWithRevert(uint256 opIndex, string reason, bytes inner)',
  'error ERC20InsufficientBalance(address sender, uint256 balance, uint256 needed)',
  'error ERC20InsufficientAllowance(address spender, uint256 allowance, uint256 needed)',
  'error SafeERC20FailedOperation(address token)',
])

function parseHexBigInt(raw: string | null | undefined): bigint | null {
  if (!raw) return null
  const trimmed = raw.trim()
  if (/^0x[0-9a-fA-F]+$/.test(trimmed)) {
    try {
      return BigInt(trimmed)
    } catch {
      return null
    }
  }
  if (/^\d+$/.test(trimmed)) {
    try {
      return BigInt(trimmed)
    } catch {
      return null
    }
  }
  return null
}

function formatTraceValue(val: unknown): string {
  if (val === null || val === undefined) return 'null'
  if (typeof val === 'bigint') {
    const abs = val < 0n ? -val : val
    if (abs >= 1_000n && abs <= 1_000_000_000_000_000n) {
      return val.toLocaleString('en-US')
    }
    return val.toString()
  }
  if (typeof val === 'boolean' || typeof val === 'number') return String(val)
  if (typeof val === 'string') {
    if (val.startsWith('0x') && val.length > 66) {
      return `${val.slice(0, 18)}…${val.slice(-8)} (${String((val.length - 2) / 2)}B)`
    }
    return val
  }
  if (Array.isArray(val)) {
    if (val.length === 0) return '[]'
    if (val.length <= 4) return `[${val.map(formatTraceValue).join(', ')}]`
    return `[${val.slice(0, 3).map(formatTraceValue).join(', ')}, … (${String(val.length)})]`
  }
  if (typeof val === 'object') {
    const entries = Object.entries(val as Record<string, unknown>)
    const rendered = entries
      .slice(0, 6)
      .map(([k, v]) => `${k}: ${formatTraceValue(v)}`)
      .join(', ')
    return entries.length > 6 ? `{ ${rendered}, … }` : `{ ${rendered} }`
  }
  return typeof val === 'symbol' ? val.toString() : ''
}

function collectAllFunctionAbis(bundle: ContractAbiBundle | null): Abi {
  const seen = new Set<string>()
  const combined: Abi[number][] = []

  const pushAbi = (abi: Abi) => {
    for (const item of abi) {
      if (item.type !== 'function') continue
      const key = `${item.name}(${item.inputs.map((i) => i.type).join(',')})`
      if (seen.has(key)) continue
      seen.add(key)
      combined.push(item)
    }
  }

  if (bundle) {
    for (const entry of Object.values(bundle.contracts)) {
      pushAbi(entry.abi)
    }
  }
  pushAbi(AA_AND_COMMON_ABI)
  return combined
}

function collectCombinedErrorAbi(bundle: ContractAbiBundle | null): Abi {
  const seen = new Set<string>()
  const combined: Abi[number][] = []

  const pushErrors = (abi: Abi) => {
    for (const item of abi) {
      if (item.type !== 'error') continue
      const key = `${item.name}(${item.inputs.map((i) => i.type).join(',')})`
      if (seen.has(key)) continue
      seen.add(key)
      combined.push(item)
    }
  }

  if (bundle) {
    pushErrors(collectProtocolErrorAbi(bundle))
  }
  pushErrors(AA_AND_COMMON_ABI)
  return combined
}

function tryDecodeCallInput(
  input: string | null,
  preferredAbi: Abi | null,
  fallbackAbi: Abi,
): { functionName: string | null; selector: string | null; args: DecodedTraceParam[] } {
  if (!input || !/^0x[0-9a-fA-F]{8,}$/.test(input)) {
    return { functionName: null, selector: null, args: [] }
  }
  const selector = input.slice(0, 10).toLowerCase()
  const candidates = preferredAbi ? [preferredAbi, fallbackAbi] : [fallbackAbi]

  for (const abi of candidates) {
    try {
      const decoded = decodeFunctionData({ abi, data: input as Hex })
      const fnItem = abi.find(
        (item) =>
          item.type === 'function' &&
          item.name === decoded.functionName &&
          item.inputs.length === (decoded.args?.length ?? 0),
      )
      const params: DecodedTraceParam[] = []
      const rawArgs = decoded.args ?? []
      if (fnItem?.type === 'function') {
        fnItem.inputs.forEach((inp, idx) => {
          params.push({
            name: inp.name ?? `arg${String(idx)}`,
            type: inp.type,
            value: formatTraceValue(rawArgs[idx]),
          })
        })
      } else {
        rawArgs.forEach((arg, idx) => {
          params.push({
            name: `arg${String(idx)}`,
            type: 'unknown',
            value: formatTraceValue(arg),
          })
        })
      }
      return { functionName: decoded.functionName, selector, args: params }
    } catch {
      // Try next candidate ABI
    }
  }

  // Fallback: match the 4-byte selector when calldata is truncated or minimal
  for (const abi of candidates) {
    for (const item of abi) {
      if (item.type !== 'function') continue
      try {
        if (toFunctionSelector(item).toLowerCase() === selector) {
          return { functionName: item.name, selector, args: [] }
        }
      } catch {
        // Ignore malformed ABI items
      }
    }
  }

  return { functionName: null, selector, args: [] }
}

function tryDecodeRevertOutput(
  output: string | null,
  errorAbi: Abi,
): { errorName: string | null; selector: string | null; args: DecodedTraceParam[] } {
  if (!output || !/^0x[0-9a-fA-F]{8,}$/.test(output)) {
    return { errorName: null, selector: null, args: [] }
  }
  const selector = output.slice(0, 10).toLowerCase()
  try {
    const decoded = decodeErrorResult({ abi: errorAbi, data: output as Hex })
    const errItem = errorAbi.find(
      (item) =>
        item.type === 'error' &&
        item.name === decoded.errorName &&
        item.inputs.length === (decoded.args?.length ?? 0),
    )
    const args: DecodedTraceParam[] = []
    const rawArgs = decoded.args ?? []
    if (errItem?.type === 'error') {
      errItem.inputs.forEach((inp, idx) => {
        args.push({
          name: inp.name ?? `arg${String(idx)}`,
          type: inp.type,
          value: formatTraceValue(rawArgs[idx]),
        })
      })
    } else if (decoded.errorName === 'Error' && typeof rawArgs[0] === 'string') {
      args.push({ name: 'reason', type: 'string', value: rawArgs[0] })
    } else if (decoded.errorName === 'Panic' && rawArgs[0] !== undefined) {
      args.push({ name: 'code', type: 'uint256', value: formatTraceValue(rawArgs[0]) })
    } else {
      rawArgs.forEach((arg, idx) => {
        args.push({
          name: `arg${String(idx)}`,
          type: 'unknown',
          value: formatTraceValue(arg),
        })
      })
    }
    return { errorName: decoded.errorName, selector, args }
  } catch {
    return { errorName: null, selector, args: [] }
  }
}

export function decodeTraceTree(
  root: TxTraceCallFrame,
  options: {
    abiBundle: ContractAbiBundle | null
    knownAddresses: ReadonlyMap<string, TraceKnownAddress>
    tradingAccountAddress?: string | null
  },
): { root: DecodedTraceCallFrame; revertPath: DecodedTraceCallFrame[] } {
  const allFnAbi = collectAllFunctionAbis(options.abiBundle)
  const allErrorAbi = collectCombinedErrorAbi(options.abiBundle)
  const tradingAcctLower = options.tradingAccountAddress?.toLowerCase() ?? null

  function resolveAddress(addr: string | null): { label: string; contractKey?: string } {
    if (!addr) return { label: 'Contract creation' }
    const lower = addr.toLowerCase()
    const known = options.knownAddresses.get(lower)
    if (known) return known
    if (lower === ENTRYPOINT_V09_ADDRESS) return { label: 'EntryPoint v0.9' }
    if (tradingAcctLower && lower === tradingAcctLower) return { label: 'Trading Account (Kernel v4)' }
    return { label: shortAddress(addr) }
  }

  function decodeNode(frame: TxTraceCallFrame, pathId: string, depth: number): DecodedTraceCallFrame {
    const resolved = resolveAddress(frame.to)
    const preferredAbi =
      resolved.contractKey &&
      options.abiBundle &&
      Object.prototype.hasOwnProperty.call(options.abiBundle.contracts, resolved.contractKey)
        ? options.abiBundle.contracts[resolved.contractKey].abi
        : null
    const decodedCall = tryDecodeCallInput(frame.input, preferredAbi, allFnAbi)
    const isError = Boolean(frame.error ?? frame.revertReason ?? frame.contractError)
    const decodedErr = isError
      ? tryDecodeRevertOutput(frame.output, allErrorAbi)
      : { errorName: null, selector: null, args: [] }
    const children = frame.calls.map((child, idx) =>
      decodeNode(child, `${pathId}.${String(idx)}`, depth + 1),
    )
    const hasErrorChild = children.some((c) => c.hasErrorInSubtree)
    const hasErrorInSubtree = isError || hasErrorChild
    const isDeepestError = isError && !hasErrorChild

    const contractError = frame.contractError ?? decodedErr.errorName
    const revertSelector = frame.revertSelector ?? decodedErr.selector

    return {
      id: pathId,
      depth,
      type: frame.type,
      from: frame.from,
      to: frame.to,
      toLabel: resolved.label,
      toContractKey: resolved.contractKey,
      gasUsed: parseHexBigInt(frame.gasUsed),
      gasLimit: parseHexBigInt(frame.gas),
      input: frame.input,
      output: frame.output,
      functionName: decodedCall.functionName,
      functionSelector: decodedCall.selector,
      decodedInputs: decodedCall.args,
      isError,
      isDeepestError,
      hasErrorInSubtree,
      errorText: frame.error ?? frame.revertReason,
      contractError,
      revertSelector,
      revertMessage: frame.revertMessage,
      decodedRevertArgs: decodedErr.args,
      calls: children,
    }
  }

  const decodedRoot = decodeNode(root, '0', 0)

  const revertPath: DecodedTraceCallFrame[] = []
  function collectRevertPath(node: DecodedTraceCallFrame): boolean {
    if (!node.hasErrorInSubtree) return false
    revertPath.push(node)
    const errChild = node.calls.find((c) => c.hasErrorInSubtree)
    if (errChild) collectRevertPath(errChild)
    return true
  }
  collectRevertPath(decodedRoot)

  return { root: decodedRoot, revertPath }
}
