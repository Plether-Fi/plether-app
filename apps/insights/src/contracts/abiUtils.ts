import {
  BaseError,
  decodeErrorResult,
  encodeFunctionData,
  getAddress,
  isAddress,
  isHex,
  toEventSelector,
  toFunctionSelector,
  type Abi,
  type AbiEvent,
  type AbiFunction,
  type AbiParameter,
  type Hex,
} from 'viem'
import { englishMessages, type Messages } from '../i18n/contracts'
import { shortAddress } from '../utils/format'

export type AbiErrorItem = Extract<Abi[number], { type: 'error' }>

export interface AbiFunctionDescriptor {
  id: string
  name: string
  signature: string
  selector: Hex
  stateMutability: AbiFunction['stateMutability']
  isRead: boolean
  isPayable: boolean
  isZeroArg: boolean
  isLikelyAdmin: boolean
  inputs: readonly AbiParameter[]
  outputs: readonly AbiParameter[]
  item: AbiFunction
}

export interface AbiEventDescriptor {
  id: string
  name: string
  signature: string
  topic0: Hex
  anonymous: boolean
  inputs: AbiEvent['inputs']
  item: AbiEvent
}

export interface AbiErrorDescriptor {
  id: string
  name: string
  signature: string
  selector: Hex
  inputs: readonly AbiParameter[]
  item: AbiErrorItem
}

export interface InspectedContractAbi {
  readFunctions: AbiFunctionDescriptor[]
  writeFunctions: AbiFunctionDescriptor[]
  events: AbiEventDescriptor[]
  errors: AbiErrorDescriptor[]
  hasReceive: boolean
  hasFallback: boolean
}

const ADMIN_NAME_PATTERNS = [
  /^set[A-Z_]/,
  /^update[A-Z_].*(Config|Param|Params|Limit|Limits|Fee|Rate|Role|Owner|Guardian|Admin|Address|Router|Engine|Oracle|Vault|Pool|Treasury|Cap|Bounds|Schedule|Window)/,
  /^(pause|unpause|freeze|unfreeze|emergency)/i,
  /^(transferOwnership|acceptOwnership|renounceOwnership|proposeOwner|nominate)/i,
  /^(grantRole|revokeRole|renounceRole)/,
  /^(schedule|cancel|execute|apply).*(Config|Upgrade|Timelock|Change|Param)/i,
  /^(mint|burn|sweep|rescue|recover|initialize|reinitialize|configure|register|deregister)/i,
]

export function isLikelyAdminMethod(name: string): boolean {
  return ADMIN_NAME_PATTERNS.some((re) => re.test(name))
}

function getTupleComponents(param: AbiParameter): readonly AbiParameter[] | undefined {
  if ('components' in param && Array.isArray(param.components)) {
    return param.components as readonly AbiParameter[]
  }
  return undefined
}

export function formatCanonicalParamType(param: AbiParameter): string {
  const components = getTupleComponents(param)
  if (components && param.type.startsWith('tuple')) {
    const suffix = param.type.slice('tuple'.length)
    return `(${components.map(formatCanonicalParamType).join(',')})${suffix}`
  }
  return param.type
}

export function formatCanonicalSignature(name: string, inputs: readonly AbiParameter[]): string {
  return `${name}(${inputs.map(formatCanonicalParamType).join(',')})`
}

export function formatReadableParam(param: AbiParameter, index: number): string {
  const typeLabel =
    param.internalType && !param.internalType.startsWith(param.type)
      ? param.internalType.replace(/^(struct|enum|contract)\s+/, '')
      : param.type
  const label = param.name?.trim()
  return label ? `${typeLabel} ${label}` : `${typeLabel} arg${String(index)}`
}

export function inspectContractAbi(abi: Abi): InspectedContractAbi {
  const readFunctions: AbiFunctionDescriptor[] = []
  const writeFunctions: AbiFunctionDescriptor[] = []
  const events: AbiEventDescriptor[] = []
  const errors: AbiErrorDescriptor[] = []
  let hasReceive = false
  let hasFallback = false

  for (const item of abi) {
    if (item.type === 'receive') {
      hasReceive = true
      continue
    }
    if (item.type === 'fallback') {
      hasFallback = true
      continue
    }
    if (item.type === 'function') {
      const signature = formatCanonicalSignature(item.name, item.inputs)
      const isRead = item.stateMutability === 'view' || item.stateMutability === 'pure'
      const descriptor: AbiFunctionDescriptor = {
        id: signature,
        name: item.name,
        signature,
        selector: toFunctionSelector(item),
        stateMutability: item.stateMutability,
        isRead,
        isPayable: item.stateMutability === 'payable',
        isZeroArg: item.inputs.length === 0,
        isLikelyAdmin: !isRead && isLikelyAdminMethod(item.name),
        inputs: item.inputs,
        outputs: item.outputs,
        item,
      }
      if (isRead) {
        readFunctions.push(descriptor)
      } else {
        writeFunctions.push(descriptor)
      }
      continue
    }
    if (item.type === 'event') {
      const signature = formatCanonicalSignature(item.name, item.inputs)
      events.push({
        id: signature,
        name: item.name,
        signature,
        topic0: toEventSelector(item),
        anonymous: Boolean(item.anonymous),
        inputs: item.inputs,
        item,
      })
      continue
    }
    if (item.type === 'error') {
      const signature = formatCanonicalSignature(item.name, item.inputs)
      errors.push({
        id: signature,
        name: item.name,
        signature,
        selector: toFunctionSelector(signature),
        inputs: item.inputs,
        item,
      })
    }
  }

  readFunctions.sort((a, b) => {
    if (a.isZeroArg !== b.isZeroArg) return a.isZeroArg ? -1 : 1
    return a.signature.localeCompare(b.signature)
  })
  writeFunctions.sort((a, b) => a.signature.localeCompare(b.signature))
  events.sort((a, b) => a.signature.localeCompare(b.signature))
  errors.sort((a, b) => a.signature.localeCompare(b.signature))

  return { readFunctions, writeFunctions, events, errors, hasReceive, hasFallback }
}

function buildJsonTemplateValue(param: AbiParameter): unknown {
  const arrayMatch = /^(.*)\[(\d*)\]$/.exec(param.type)
  if (arrayMatch) {
    const innerType = arrayMatch[1]
    const innerParam: AbiParameter = {
      ...param,
      type: innerType,
    }
    return [buildJsonTemplateValue(innerParam)]
  }

  const components = getTupleComponents(param)
  if (components && param.type === 'tuple') {
    const obj: Record<string, unknown> = {}
    components.forEach((comp, idx) => {
      const trimmedName = comp.name?.trim()
      const key = trimmedName && trimmedName.length > 0 ? trimmedName : `field${String(idx)}`
      obj[key] = buildJsonTemplateValue(comp)
    })
    return obj
  }

  if (param.type === 'address') return '0x0000000000000000000000000000000000000000'
  if (param.type === 'bool') return false
  if (param.type.startsWith('uint') || param.type.startsWith('int')) return '0'
  if (param.type === 'bytes32') {
    return '0x0000000000000000000000000000000000000000000000000000000000000000'
  }
  if (param.type.startsWith('bytes')) return '0x'
  return ''
}

export function isComplexSolidityType(param: AbiParameter): boolean {
  return param.type.includes('[') || param.type.startsWith('tuple')
}

export function buildParameterPlaceholder(param: AbiParameter, i18n = englishMessages): string {
  if (isComplexSolidityType(param)) {
    return JSON.stringify(buildJsonTemplateValue(param))
  }
  if (param.type === 'address') return '0x0000000000000000000000000000000000000000'
  if (param.type === 'bool') return i18n.t('contracts.input.bool')
  if (param.type === 'bytes32') return i18n.t('contracts.input.bytes32')
  if (param.type.startsWith('bytes')) return '0x…'
  if (param.type.startsWith('uint') || param.type.startsWith('int')) return `0 (${param.type})`
  if (param.type === 'string') return 'string'
  return param.type
}

export function buildParameterTemplate(param: AbiParameter): string {
  return JSON.stringify(buildJsonTemplateValue(param), null, 2)
}

function coerceStructuredValue(value: unknown, param: AbiParameter, i18n: Messages): unknown {
  const arrayMatch = /^(.*)\[(\d*)\]$/.exec(param.type)
  if (arrayMatch) {
    if (!Array.isArray(value)) {
      throw new Error(i18n.t('contracts.input.array', { type: param.type }))
    }
    const fixedLen = arrayMatch[2] ? Number(arrayMatch[2]) : null
    if (fixedLen !== null && value.length !== fixedLen) {
      throw new Error(i18n.t('contracts.input.length', { count: fixedLen, type: param.type }))
    }
    const innerParam: AbiParameter = {
      ...param,
      type: arrayMatch[1],
    }
    return value.map((item) => coerceStructuredValue(item, innerParam, i18n))
  }

  const components = getTupleComponents(param)
  if (components && param.type === 'tuple') {
    if (Array.isArray(value)) {
      if (value.length !== components.length) {
        throw new Error(
          i18n.t('contracts.input.count', { count: components.length, actual: value.length }),
        )
      }
      const result: Record<string, unknown> = {}
      components.forEach((comp, idx) => {
        const trimmedName = comp.name?.trim()
        const key = trimmedName && trimmedName.length > 0 ? trimmedName : String(idx)
        result[key] = coerceStructuredValue(value[idx], comp, i18n)
      })
      return result
    }
    if (value && typeof value === 'object') {
      const record = value as Record<string, unknown>
      const result: Record<string, unknown> = {}
      components.forEach((comp, idx) => {
        const trimmedName = comp.name?.trim()
        const key = trimmedName && trimmedName.length > 0 ? trimmedName : `field${String(idx)}`
        if (!(key in record)) {
          throw new Error(i18n.t('contracts.input.field', { key, type: comp.type }))
        }
        result[key] = coerceStructuredValue(record[key], comp, i18n)
      })
      return result
    }
    throw new Error(i18n.t('contracts.input.tuple'))
  }

  if (param.type === 'bool') {
    if (typeof value === 'boolean') return value
    if (typeof value === 'number' && (value === 0 || value === 1)) return value === 1
    if (typeof value === 'string') {
      const lowered = value.trim().toLowerCase()
      if (lowered === 'true' || lowered === '1') return true
      if (lowered === 'false' || lowered === '0') return false
    }
    throw new Error(i18n.t('contracts.input.boolean'))
  }

  if (param.type === 'address') {
    if (typeof value !== 'string' || !isAddress(value.trim(), { strict: false })) {
      throw new Error(i18n.t('contracts.input.address'))
    }
    return getAddress(value.trim())
  }

  const intMatch = /^(u?int)(\d*)$/.exec(param.type)
  if (intMatch) {
    const isUnsigned = intMatch[1] === 'uint'
    const bits = BigInt(intMatch[2] ? Number(intMatch[2]) : 256)
    let parsed: bigint
    if (typeof value === 'bigint') {
      parsed = value
    } else if (typeof value === 'number' && Number.isInteger(value)) {
      parsed = BigInt(value)
    } else if (typeof value === 'string') {
      const trimmed = value.trim().replaceAll('_', '')
      if (!trimmed) throw new Error(i18n.t('contracts.input.value', { type: param.type }))
      if (!/^-?(?:0x[0-9a-fA-F]+|\d+)$/.test(trimmed)) {
        throw new Error(i18n.t('contracts.input.integer', { type: param.type }))
      }
      parsed = BigInt(trimmed)
    } else {
      throw new Error(i18n.t('contracts.input.integer', { type: param.type }))
    }

    if (isUnsigned) {
      const max = (1n << bits) - 1n
      if (parsed < 0n || parsed > max) {
        throw new Error(i18n.t('contracts.input.range', { type: param.type }))
      }
    } else {
      const min = -(1n << (bits - 1n))
      const max = (1n << (bits - 1n)) - 1n
      if (parsed < min || parsed > max) {
        throw new Error(i18n.t('contracts.input.range', { type: param.type }))
      }
    }
    return parsed
  }

  const bytesMatch = /^bytes(\d*)$/.exec(param.type)
  if (bytesMatch) {
    if (typeof value !== 'string') {
      throw new Error(i18n.t('contracts.input.hex', { type: param.type }))
    }
    const trimmed = value.trim()
    if (!isHex(trimmed) || (trimmed.length - 2) % 2 !== 0) {
      throw new Error(i18n.t('contracts.input.even', { type: param.type }))
    }
    if (bytesMatch[1]) {
      const expectedBytes = Number(bytesMatch[1])
      const actualBytes = (trimmed.length - 2) / 2
      if (actualBytes !== expectedBytes) {
        throw new Error(
          i18n.t('contracts.input.bytes', { count: expectedBytes, chars: expectedBytes * 2, type: param.type }),
        )
      }
    }
    return trimmed
  }

  if (param.type === 'string') {
    if (typeof value !== 'string') {
      throw new Error(i18n.t('contracts.input.string'))
    }
    return value
  }

  return value
}

export function parseSolidityInput(raw: string, param: AbiParameter, i18n = englishMessages): unknown {
  if (isComplexSolidityType(param)) {
    const trimmed = raw.trim()
    if (!trimmed) {
      throw new Error(i18n.t('contracts.input.json', { type: param.type }))
    }
    let parsed: unknown
    try {
      parsed = JSON.parse(trimmed)
    } catch (err) {
      throw new Error(
        i18n.t('contracts.input.invalidJson', { type: param.type }),
        { cause: err },
      )
    }
    return coerceStructuredValue(parsed, param, i18n)
  }

  if (param.type === 'string') {
    return raw
  }

  const trimmed = raw.trim()
  if (trimmed === '') {
    throw new Error(i18n.t('contracts.input.required', { type: param.type }))
  }
  return coerceStructuredValue(trimmed, param, i18n)
}

export type EncodeCalldataResult =
  | { ok: true; calldata: Hex; args: unknown[] }
  | { ok: false; error: string; fieldErrors: Record<number, string> }

export function encodeMethodCalldata(
  fn: AbiFunctionDescriptor,
  rawInputs: readonly string[],
  i18n = englishMessages,
): EncodeCalldataResult {
  const args: unknown[] = []
  const fieldErrors: Record<number, string> = {}

  fn.inputs.forEach((param, index) => {
    const raw = rawInputs[index] ?? ''
    try {
      args.push(parseSolidityInput(raw, param, i18n))
    } catch (err) {
      fieldErrors[index] = err instanceof Error ? err.message : i18n.t('contracts.input.invalid')
    }
  })

  if (Object.keys(fieldErrors).length > 0) {
    const firstError = Object.values(fieldErrors)[0] ?? i18n.t('contracts.input.arguments')
    return { ok: false, error: firstError, fieldErrors }
  }

  try {
    const calldata = encodeFunctionData({
      abi: [fn.item],
      functionName: fn.name,
      args,
    })
    return { ok: true, calldata, args }
  } catch {
    return {
      ok: false,
      error: i18n.t('contracts.input.encode'),
      fieldErrors: {},
    }
  }
}

export function scaleIntegerInput(raw: string, decimals: number): string | null {
  const trimmed = raw.trim().replaceAll('_', '')
  if (!trimmed) return (10n ** BigInt(decimals)).toString()
  const match = /^(-?)(\d+)(?:\.(\d+))?$/.exec(trimmed)
  if (!match) return null
  const sign = match[1]
  const whole = match[2]
  const frac = (match[3] || '').slice(0, decimals).padEnd(decimals, '0')
  const combined = BigInt(`${whole}${frac}`)
  return `${sign}${combined.toString()}`
}

export function maxUintValue(type: string): string | null {
  const match = /^uint(\d*)$/.exec(type)
  if (!match) return null
  const bits = BigInt(match[1] ? Number(match[1]) : 256)
  return ((1n << bits) - 1n).toString()
}

export function stringifyAbiValue(value: unknown): string {
  return JSON.stringify(
    value,
    (_key, val: unknown) => (typeof val === 'bigint' ? val.toString() : val),
    2,
  )
}

export function humanHintForSolidityValue(
  name: string | undefined,
  type: string,
  value: unknown,
  i18n = englishMessages,
): string | null {
  if (typeof value !== 'bigint') return null
  if (!type.startsWith('uint') && !type.startsWith('int')) return null

  const lower = (name ?? '').toLowerCase()
  if (
    lower.endsWith('assets') ||
    lower.endsWith('usdg') ||
    lower.endsWith('usdc') ||
    lower.endsWith('assetsatoms') ||
    lower.endsWith('assetatoms')
  ) {
    if (value >= 0n) return i18n.fmt.formatAssets(value.toString())
  }

  if (lower.endsWith('bps') && value >= 0n && value <= 100_000n) {
    return i18n.fmt.formatRateBps(Number(value))
  }

  if (lower.endsWith('wad') && value >= -(10n ** 26n) && value <= 10n ** 26n) {
    const negative = value < 0n
    const abs = negative ? -value : value
    const whole = abs / 10n ** 18n
    const frac = ((abs % 10n ** 18n) / 10n ** 14n).toString().padStart(4, '0')
    return i18n.fmt.fixed({ whole, fraction: frac, sign: negative ? '-' : '' }, 'decimal') + ' (1e18)'
  }

  if (
    (lower.includes('time') ||
      lower.includes('timestamp') ||
      lower.includes('expiry') ||
      lower.includes('deadline') ||
      lower.endsWith('at')) &&
    value >= 1_700_000_000n &&
    value <= 2_100_000_000n
  ) {
    return i18n.fmt.formatUtc(new Date(Number(value) * 1000).toISOString())
  }

  return null
}

export interface DecodedRevertInfo {
  name: string
  signature?: string
  args?: readonly unknown[]
  rawData?: Hex
  summary: string
}

const panicCodes = {
  '1': 'contracts.panic.1',
  '17': 'contracts.panic.17',
  '18': 'contracts.panic.18',
  '33': 'contracts.panic.33',
  '34': 'contracts.panic.34',
  '49': 'contracts.panic.49',
  '50': 'contracts.panic.50',
  '65': 'contracts.panic.65',
  '81': 'contracts.panic.81',
} as const

function panicSummary(i18n: Messages, code: string) {
  return Object.hasOwn(panicCodes, code)
    ? i18n.t(panicCodes[code as keyof typeof panicCodes])
    : `Solidity Panic(${code})`
}

export function revertSummary(i18n: Messages, error: DecodedRevertInfo) {
  if (error.name === 'Panic' && error.args?.[0] != null) return panicSummary(i18n, formatPanicCode(error.args[0]))
  if (!error.rawData) return i18n.t('analytics.error.rpc')
  if (error.name === 'Revert') return i18n.t('contracts.input.selector', { selector: error.rawData.slice(0, 10) })
  // Decoded Solidity error names and revert strings are contract diagnostics.
  return error.summary
}

function extractRevertHex(error: unknown): Hex | undefined {
  const visited = new Set<unknown>()
  let current: unknown = error

  while (current && typeof current === 'object' && !visited.has(current)) {
    visited.add(current)
    const obj = current as Record<string, unknown>

    if (typeof obj.data === 'string' && isHex(obj.data) && obj.data.length >= 10) {
      return obj.data
    }
    if (obj.data && typeof obj.data === 'object') {
      const nested = (obj.data as Record<string, unknown>).data
      if (typeof nested === 'string' && isHex(nested) && nested.length >= 10) {
        return nested
      }
    }
    if (typeof obj.raw === 'string' && isHex(obj.raw) && obj.raw.length >= 10) {
      return obj.raw
    }
    current = obj.cause
  }

  return undefined
}

function formatPanicCode(arg: unknown): string {
  if (typeof arg === 'bigint' || typeof arg === 'number' || typeof arg === 'string') {
    return String(arg)
  }
  return ''
}

export function decodeRevertError(error: unknown, abis: readonly Abi[]): DecodedRevertInfo {
  const rawData = extractRevertHex(error)

  if (rawData) {
    for (const abi of abis) {
      if (abi.length === 0) continue
      try {
        const decoded = decodeErrorResult({ abi, data: rawData })
        const args = decoded.args ?? []
        if (decoded.errorName === 'Error' && typeof args[0] === 'string') {
          return {
            name: 'Error',
            signature: 'Error(string)',
            args,
            rawData,
            summary: args[0],
          }
        }
        if (decoded.errorName === 'Panic' && args[0] != null) {
          const code = formatPanicCode(args[0])
          return {
            name: 'Panic',
            signature: 'Panic(uint256)',
            args,
            rawData,
            summary: panicSummary(englishMessages, code),
          }
        }
        const formattedArgs =
          args.length > 0
            ? `(${args.map((a) => (typeof a === 'bigint' ? a.toString() : JSON.stringify(a))).join(', ')})`
            : '()'
        return {
          name: decoded.errorName,
          signature: `${decoded.errorName}${formattedArgs}`,
          args,
          rawData,
          summary: `${decoded.errorName}${formattedArgs}`,
        }
      } catch {
        // Try next ABI
      }
    }

    // Try standard Solidity Error(string) / Panic(uint256) with empty ABI
    try {
      const decoded = decodeErrorResult({ abi: [], data: rawData })
      const args = decoded.args
      if (decoded.errorName === 'Error' && typeof args[0] === 'string') {
        return {
          name: 'Error',
          signature: 'Error(string)',
          args,
          rawData,
          summary: args[0],
        }
      }
      if (decoded.errorName === 'Panic' && args[0] != null) {
        const code = formatPanicCode(args[0])
        return {
          name: 'Panic',
          signature: 'Panic(uint256)',
          args,
          rawData,
          summary: panicSummary(englishMessages, code),
        }
      }
    } catch {
      // Unrecognized custom error selector
    }

    return {
      name: 'Revert',
      rawData,
      summary: `Reverted with unrecognized error selector ${rawData.slice(0, 10)}`,
    }
  }

  if (error instanceof BaseError) {
    return {
      name: error.name || 'CallError',
      summary: error.shortMessage || error.message,
    }
  }

  return {
    name: 'CallError',
    summary: error instanceof Error ? error.message : 'On-chain call failed',
  }
}

export function buildCastCommand(options: {
  mode: 'call' | 'send'
  to: string
  calldata: Hex
  from?: string
  valueWei?: bigint
  rpcUrl: string
}): string {
  const parts = ['cast', options.mode, options.to, options.calldata]
  if (options.from) {
    parts.push('--from', options.from)
  }
  if (options.valueWei && options.valueWei > 0n) {
    parts.push('--value', options.valueWei.toString())
  }
  parts.push('--rpc-url', options.rpcUrl)
  return parts.join(' ')
}

export function buildSafeTxJson(options: {
  to: string
  calldata: Hex
  valueWei?: bigint
  chainId: number
}): string {
  return JSON.stringify(
    {
      chainId: options.chainId,
      to: options.to,
      value: (options.valueWei ?? 0n).toString(),
      data: options.calldata,
    },
    null,
    2,
  )
}

export function formatInlinePreviewValue(
  value: unknown,
  outputs: readonly AbiParameter[],
  contractsByAddress: ReadonlyMap<string, { name: string }>,
  i18n = englishMessages,
): string | null {
  if (outputs.length !== 1) return null
  const out = outputs[0]
  if (typeof value === 'boolean') return value ? 'true' : 'false'
  if (typeof value === 'bigint') {
    const hint = humanHintForSolidityValue(out.name, out.type, value, i18n)
    return hint ? `${value.toString()} (${hint})` : value.toString()
  }
  if (typeof value === 'string') {
    if (out.type === 'address' && isAddress(value)) {
      const known = contractsByAddress.get(value.toLowerCase())
      return known ? `${known.name} · ${shortAddress(value)}` : shortAddress(value)
    }
    return value.length > 36 ? `${value.slice(0, 34)}…` : value || '""'
  }
  return null
}
