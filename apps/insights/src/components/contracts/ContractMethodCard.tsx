import { useId, useMemo, useState } from 'react'
import { parseEther, type Abi, type Address, type PublicClient } from 'viem'
import {
  buildCastCommand,
  buildParameterPlaceholder,
  buildParameterTemplate,
  buildSafeTxJson,
  encodeMethodCalldata,
  formatInlinePreviewValue,
  formatReadableParam,
  isComplexSolidityType,
  maxUintValue,
  scaleIntegerInput,
  stringifyAbiValue,
  type AbiFunctionDescriptor,
} from '../../contracts/abiUtils'
import {
  callContractRead,
  simulateContractWrite,
  type ContractCallExecutionResult,
  type ZeroArgReadResult,
} from '../../contracts/rpc'
import type { AbiItemDoc } from '../../contracts/registry'
import { CopyButton } from '../ActionButtons'
import {
  ContractValueView,
  type ContractAddressLookup,
} from './ContractValueView'
import { SlidingGroup } from '../SlidingGroup'

export interface ContractMethodCardProps {
  mode: 'read' | 'write'
  fn: AbiFunctionDescriptor
  contractAddress: Address
  abi: Abi
  protocolErrorAbi: Abi
  chainId: number
  rpcUrl: string
  publicClient: PublicClient
  contractsByAddress: ContractAddressLookup
  fromAddress?: Address
  blockNumber?: bigint
  initialZeroArgResult?: ZeroArgReadResult
  doc?: AbiItemDoc
  expanded: boolean
  onToggleExpanded: () => void
}

function CopySnippetButton({ label, value }: { label: string; value: string }) {
  const [copied, setCopied] = useState(false)

  function handleCopy() {
    if ('clipboard' in navigator && typeof navigator.clipboard.writeText === 'function') {
      void navigator.clipboard.writeText(value).catch(() => undefined)
    }
    setCopied(true)
    setTimeout(() => {
      setCopied(false)
    }, 1600)
  }

  return (
    <button
      type="button"
      onClick={handleCopy}
      className={`border px-2.5 py-1 font-mono text-[11px] font-semibold transition-colors ${
        copied
          ? 'border-positive/60 bg-positive/10 text-positive'
          : 'border-brand-border/30 bg-app-bg text-content-secondary hover:border-brand-peach/60 hover:text-brand-peach'
      }`}
    >
      {copied ? 'Copied' : label}
    </button>
  )
}

export function ContractMethodCard({
  mode,
  fn,
  contractAddress,
  abi,
  protocolErrorAbi,
  chainId,
  rpcUrl,
  publicClient,
  contractsByAddress,
  fromAddress,
  blockNumber,
  initialZeroArgResult,
  doc,
  expanded,
  onToggleExpanded,
}: ContractMethodCardProps) {
  const baseId = useId()
  const [inputs, setInputs] = useState<string[]>(() => fn.inputs.map(() => ''))
  const [valueInput, setValueInput] = useState('')
  const [valueUnit, setValueUnit] = useState<'eth' | 'wei'>('eth')
  const [valueError, setValueError] = useState<string | null>(null)
  const [fieldErrors, setFieldErrors] = useState<Record<number, string>>({})
  const [submitError, setSubmitError] = useState<string | null>(null)
  const [isRunning, setIsRunning] = useState(false)
  const [executionResult, setExecutionResult] = useState<ContractCallExecutionResult | null>(null)
  const [showRaw, setShowRaw] = useState(false)

  const liveEncoded = useMemo(() => {
    if (fn.inputs.length > 0 && inputs.every((v) => v.trim() === '')) {
      return null
    }
    return encodeMethodCalldata(fn, inputs)
  }, [fn, inputs])

  const parsedValueWei = useMemo<{ ok: true; wei: bigint } | { ok: false; error: string }>(() => {
    if (!fn.isPayable || valueInput.trim() === '') return { ok: true, wei: 0n }
    const trimmed = valueInput.trim()
    try {
      if (valueUnit === 'wei') {
        if (!/^\d+$/.test(trimmed)) return { ok: false, error: 'Wei must be a non-negative integer' }
        return { ok: true, wei: BigInt(trimmed) }
      }
      const wei = parseEther(trimmed)
      if (wei < 0n) return { ok: false, error: 'ETH value cannot be negative' }
      return { ok: true, wei }
    } catch {
      return { ok: false, error: `Invalid ${valueUnit.toUpperCase()} amount` }
    }
  }, [fn.isPayable, valueInput, valueUnit])

  const inlinePreview = useMemo(() => {
    if (mode !== 'read' || !fn.isZeroArg) return null
    if (executionResult?.ok) {
      return formatInlinePreviewValue(executionResult.decoded, fn.outputs, contractsByAddress)
    }
    if (initialZeroArgResult?.status === 'success') {
      return formatInlinePreviewValue(initialZeroArgResult.value, fn.outputs, contractsByAddress)
    }
    return null
  }, [mode, fn.isZeroArg, fn.outputs, executionResult, initialZeroArgResult, contractsByAddress])

  function updateInput(index: number, next: string) {
    setInputs((prev) => {
      const copy = [...prev]
      copy[index] = next
      return copy
    })
    setFieldErrors((prev) => {
      if (!(index in prev)) return prev
      return Object.fromEntries(
        Object.entries(prev).filter(([k]) => Number(k) !== index),
      )
    })
    setSubmitError(null)
  }

  async function handleRun() {
    setSubmitError(null)
    setValueError(null)

    const encoded = encodeMethodCalldata(fn, inputs)
    if (!encoded.ok) {
      setFieldErrors(encoded.fieldErrors)
      setSubmitError(encoded.error)
      return
    }
    setFieldErrors({})

    if (mode === 'write' && !parsedValueWei.ok) {
      setValueError(parsedValueWei.error)
      return
    }

    setIsRunning(true)
    try {
      const result =
        mode === 'read'
          ? await callContractRead(publicClient, contractAddress, abi, fn, encoded.args, {
              account: fromAddress,
              blockNumber,
              errorAbis: [protocolErrorAbi],
            })
          : await simulateContractWrite(publicClient, contractAddress, abi, fn, encoded.args, {
              account: fromAddress,
              valueWei: parsedValueWei.ok ? parsedValueWei.wei : 0n,
              blockNumber,
              errorAbis: [protocolErrorAbi],
            })
      setExecutionResult(result)
    } finally {
      setIsRunning(false)
    }
  }

  const effectiveCalldata =
    executionResult?.calldata ?? (liveEncoded?.ok ? liveEncoded.calldata : null)

  const mutabilityBadgeClass =
    fn.stateMutability === 'pure'
      ? 'border-chart-blue/40 bg-chart-blue/10 text-chart-blue'
      : fn.stateMutability === 'view'
        ? 'border-positive/35 bg-positive/10 text-positive'
        : fn.stateMutability === 'payable'
          ? 'border-brand-yellow/45 bg-brand-yellow/10 text-brand-yellow'
          : 'border-brand-peach/40 bg-brand-peach/10 text-brand-peach'

  return (
    <div className="border border-brand-border/25 bg-surface-panel transition-colors hover:border-brand-border/45">
      <button
        type="button"
        onClick={onToggleExpanded}
        aria-expanded={expanded}
        aria-controls={`${baseId}-panel`}
        className="flex w-full items-center justify-between gap-3 px-4 py-3 text-left transition-colors hover:bg-app-bg/35"
      >
        <div className="min-w-0 flex-1">
          <div className="flex flex-wrap items-center gap-2">
            <span className="font-mono text-sm font-semibold text-content-primary">
              {fn.name}
            </span>
            <span className="border border-brand-border/25 bg-app-bg px-1.5 py-0.5 font-mono text-[11px] text-content-tertiary">
              {fn.selector}
            </span>
            <span
              className={`border px-1.5 py-0.5 font-mono text-[10px] font-semibold uppercase tracking-[0.06em] ${mutabilityBadgeClass}`}
            >
              {fn.stateMutability}
            </span>
            {fn.isLikelyAdmin ? (
              <span className="border border-brand-orange/45 bg-brand-orange/15 px-1.5 py-0.5 font-mono text-[10px] font-semibold uppercase tracking-[0.06em] text-negative">
                Admin / Config
              </span>
            ) : null}
          </div>
          <p className="mt-0.5 truncate font-mono text-[11px] text-content-tertiary">
            ({fn.inputs.map((p, idx) => formatReadableParam(p, idx)).join(', ')})
            {fn.outputs.length > 0
              ? ` → (${fn.outputs.map((p) => p.type).join(', ')})`
              : ' → void'}
          </p>
          {doc?.notice ? (
            <p className="mt-1 line-clamp-1 text-xs text-content-secondary">{doc.notice}</p>
          ) : null}
        </div>

        <div className="flex shrink-0 items-center gap-3">
          {inlinePreview ? (
            <span
              className="hidden max-w-[260px] truncate border border-brand-border/20 bg-app-bg px-2 py-0.5 font-mono text-xs text-content-primary md:inline-block"
              title={inlinePreview}
            >
              {inlinePreview}
            </span>
          ) : null}
          <span
            aria-hidden="true"
            className="font-mono text-xs font-semibold text-content-tertiary"
          >
            {expanded ? '−' : '+'}
          </span>
        </div>
      </button>

      {expanded ? (
        <div
          id={`${baseId}-panel`}
          className="space-y-4 border-t border-brand-border/20 bg-app-bg/45 px-4 py-4"
        >
          {/* NatSpec documentation */}
          {doc && (doc.notice || doc.details) ? (
            <div className="space-y-1 border-l-2 border-brand-peach/50 bg-surface-panel/60 px-3 py-2 text-xs">
              {doc.notice ? (
                <p className="leading-5 text-content-primary">{doc.notice}</p>
              ) : null}
              {doc.details ? (
                <p className="leading-5 text-content-tertiary">{doc.details}</p>
              ) : null}
            </div>
          ) : null}

          {/* Parameter inputs */}
          {fn.inputs.length > 0 ? (
            <div className="space-y-3">
              {fn.inputs.map((param, idx) => {
                const inputId = `${baseId}-arg-${String(idx)}`
                const val = inputs[idx] ?? ''
                const err = fieldErrors[idx]
                const isComplex = isComplexSolidityType(param)
                const isUint = param.type.startsWith('uint')
                const isBool = param.type === 'bool'
                const isAddr = param.type === 'address'
                const maxVal = isUint ? maxUintValue(param.type) : null
                const paramDoc = param.name ? doc?.params?.[param.name] : undefined

                return (
                  <div key={`${param.name ?? 'arg'}-${String(idx)}`} className="space-y-1.5">
                    <div className="flex flex-wrap items-center justify-between gap-2">
                      <label
                        htmlFor={inputId}
                        className="font-mono text-xs font-semibold text-content-primary"
                      >
                        {param.name?.trim() ? param.name.trim() : `arg${String(idx)}`}{' '}
                        <span className="font-normal text-content-tertiary">({param.type})</span>
                      </label>

                      <div className="flex flex-wrap items-center gap-1">
                        {isUint ? (
                          <>
                            <button
                              type="button"
                              onClick={() => {
                                const scaled = scaleIntegerInput(val, 6)
                                if (scaled) updateInput(idx, scaled)
                              }}
                              className="border border-brand-border/25 bg-surface-panel px-1.5 py-0.5 font-mono text-[10px] text-content-secondary hover:border-brand-peach/60 hover:text-brand-peach"
                              title="Scale value by 10^6 (USDG decimals)"
                            >
                              ×1e6
                            </button>
                            <button
                              type="button"
                              onClick={() => {
                                const scaled = scaleIntegerInput(val, 18)
                                if (scaled) updateInput(idx, scaled)
                              }}
                              className="border border-brand-border/25 bg-surface-panel px-1.5 py-0.5 font-mono text-[10px] text-content-secondary hover:border-brand-peach/60 hover:text-brand-peach"
                              title="Scale value by 10^18 (WAD)"
                            >
                              ×1e18
                            </button>
                            {maxVal ? (
                              <button
                                type="button"
                                onClick={() => {
                                  updateInput(idx, maxVal)
                                }}
                                className="border border-brand-border/25 bg-surface-panel px-1.5 py-0.5 font-mono text-[10px] text-content-secondary hover:border-brand-peach/60 hover:text-brand-peach"
                                title={`Fill max ${param.type}`}
                              >
                                Max
                              </button>
                            ) : null}
                          </>
                        ) : null}
                        {isAddr ? (
                          <>
                            <button
                              type="button"
                              onClick={() => {
                                updateInput(idx, '0x0000000000000000000000000000000000000000')
                              }}
                              className="border border-brand-border/25 bg-surface-panel px-1.5 py-0.5 font-mono text-[10px] text-content-secondary hover:border-brand-peach/60 hover:text-brand-peach"
                            >
                              Zero
                            </button>
                            <button
                              type="button"
                              onClick={() => {
                                updateInput(idx, contractAddress)
                              }}
                              className="border border-brand-border/25 bg-surface-panel px-1.5 py-0.5 font-mono text-[10px] text-content-secondary hover:border-brand-peach/60 hover:text-brand-peach"
                            >
                              This contract
                            </button>
                          </>
                        ) : null}
                        {isComplex ? (
                          <button
                            type="button"
                            onClick={() => {
                              updateInput(idx, buildParameterTemplate(param))
                            }}
                            className="border border-brand-border/25 bg-surface-panel px-1.5 py-0.5 font-mono text-[10px] text-content-secondary hover:border-brand-peach/60 hover:text-brand-peach"
                          >
                            Insert JSON template
                          </button>
                        ) : null}
                      </div>
                    </div>

                    {isBool ? (
                      <SlidingGroup className="flex items-center gap-2" id={inputId}>
                        {(['true', 'false'] as const).map((option) => {
                          const active = val.trim().toLowerCase() === option
                          return (
                            <button
                              key={option}
                              type="button"
                              aria-pressed={active}
                              onClick={() => {
                                updateInput(idx, option)
                              }}
                              className={`border px-3 py-1.5 font-mono text-xs font-semibold transition-colors ${
                                active
                                  ? 'border-transparent text-brand-peach'
                                  : 'border-brand-border/30 text-content-secondary hover:border-brand-peach/60 hover:text-content-primary'
                              }`}
                            >
                              {option}
                            </button>
                          )
                        })}
                      </SlidingGroup>
                    ) : isComplex ? (
                      <textarea
                        id={inputId}
                        rows={4}
                        value={val}
                        onChange={(e) => {
                          updateInput(idx, e.target.value)
                        }}
                        placeholder={buildParameterPlaceholder(param)}
                        spellCheck={false}
                        className="w-full border border-brand-border/35 bg-app-bg px-3 py-2 font-mono text-xs text-content-primary placeholder:text-content-tertiary focus:border-brand-peach focus:outline-none"
                      />
                    ) : (
                      <input
                        id={inputId}
                        type="text"
                        value={val}
                        onChange={(e) => {
                          updateInput(idx, e.target.value)
                        }}
                        placeholder={buildParameterPlaceholder(param)}
                        spellCheck={false}
                        className="w-full border border-brand-border/35 bg-app-bg px-3 py-2 font-mono text-xs text-content-primary placeholder:text-content-tertiary focus:border-brand-peach focus:outline-none"
                      />
                    )}

                    {paramDoc ? (
                      <p className="text-[11px] leading-4 text-content-tertiary">{paramDoc}</p>
                    ) : null}

                    {err ? (
                      <p className="font-mono text-[11px] text-brand-orange" role="alert">
                        {err}
                      </p>
                    ) : null}
                  </div>
                )
              })}
            </div>
          ) : (
            <p className="font-mono text-xs text-content-tertiary">
              No input arguments required.
            </p>
          )}

          {/* Payable msg.value input for write simulator */}
          {mode === 'write' && fn.isPayable ? (
            <div className="space-y-1.5 border-t border-brand-border/15 pt-3">
              <div className="flex items-center justify-between gap-2">
                <label
                  htmlFor={`${baseId}-msg-value`}
                  className="font-mono text-xs font-semibold text-brand-yellow"
                >
                  msg.value (payable)
                </label>
                <SlidingGroup
                  role="group"
                  aria-label="Payment unit"
                  indicatorClassName="border border-brand-yellow bg-brand-yellow/15"
                  className="flex items-center gap-1"
                >
                  {(['eth', 'wei'] as const).map((unit) => (
                    <button
                      key={unit}
                      aria-pressed={valueUnit === unit}
                      type="button"
                      onClick={() => {
                        setValueUnit(unit)
                        setValueError(null)
                      }}
                      className={`border px-2 py-0.5 font-mono text-[10px] font-semibold uppercase ${
                        valueUnit === unit
                          ? 'border-transparent text-brand-yellow'
                          : 'border-brand-border/25 text-content-tertiary hover:text-content-primary'
                      }`}
                    >
                      {unit}
                    </button>
                  ))}
                </SlidingGroup>
              </div>
              <input
                id={`${baseId}-msg-value`}
                type="text"
                value={valueInput}
                onChange={(e) => {
                  setValueInput(e.target.value)
                  setValueError(null)
                }}
                placeholder={valueUnit === 'eth' ? '0.0 (ETH)' : '0 (wei)'}
                className="w-full border border-brand-border/35 bg-app-bg px-3 py-2 font-mono text-xs text-content-primary placeholder:text-content-tertiary focus:border-brand-peach focus:outline-none"
              />
              {valueError ? (
                <p className="font-mono text-[11px] text-brand-orange" role="alert">
                  {valueError}
                </p>
              ) : null}
            </div>
          ) : null}

          {/* Action bar */}
          <div className="flex flex-wrap items-center gap-2">
            <button
              type="button"
              disabled={isRunning}
              onClick={() => void handleRun()}
              className="border primary-action px-3.5 py-1.5 font-mono text-xs font-semibold transition-colors disabled:cursor-not-allowed disabled:opacity-50"
            >
              {isRunning
                ? mode === 'read'
                  ? 'Querying…'
                  : 'Simulating…'
                : mode === 'read'
                  ? 'Query (eth_call)'
                  : 'Simulate (eth_call)'}
            </button>

            {effectiveCalldata ? (
              <>
                <CopySnippetButton label="Copy calldata" value={effectiveCalldata} />
                <CopySnippetButton
                  label={mode === 'read' ? 'Copy cast call' : 'Copy cast send'}
                  value={buildCastCommand({
                    mode: mode === 'read' ? 'call' : 'send',
                    to: contractAddress,
                    calldata: effectiveCalldata,
                    from: fromAddress,
                    valueWei: parsedValueWei.ok ? parsedValueWei.wei : 0n,
                    rpcUrl,
                  })}
                />
                {mode === 'write' ? (
                  <CopySnippetButton
                    label="Copy Safe Tx JSON"
                    value={buildSafeTxJson({
                      to: contractAddress,
                      calldata: effectiveCalldata,
                      valueWei: parsedValueWei.ok ? parsedValueWei.wei : 0n,
                      chainId,
                    })}
                  />
                ) : null}
              </>
            ) : null}
          </div>

          {submitError ? (
            <p className="font-mono text-xs text-brand-orange" role="alert">
              {submitError}
            </p>
          ) : null}

          {/* Live encoded calldata preview */}
          {effectiveCalldata ? (
            <div className="border border-brand-border/20 bg-app-bg px-3 py-2">
              <div className="flex items-center justify-between gap-2">
                <span className="font-mono text-[10px] font-semibold uppercase tracking-[0.12em] text-content-tertiary">
                  Encoded calldata ({String((effectiveCalldata.length - 2) / 2)} bytes)
                </span>
                <CopyButton value={effectiveCalldata} hoverLabel="Copy hex" />
              </div>
              <p className="mt-1 break-all font-mono text-[11px] text-content-secondary">
                {effectiveCalldata}
              </p>
            </div>
          ) : null}

          {/* Manual execution result OR initial zero-arg snapshot */}
          {executionResult ? (
            <div
              className={`space-y-3 border p-3.5 ${
                executionResult.ok
                  ? 'border-positive/35 bg-positive/[0.04]'
                  : 'border-brand-orange/45 bg-brand-orange/[0.06]'
              }`}
            >
              <div className="flex flex-wrap items-center justify-between gap-2 font-mono text-xs">
                <div className="flex flex-wrap items-center gap-2">
                  <span
                    className={`font-semibold ${
                      executionResult.ok ? 'text-positive' : 'text-brand-orange'
                    }`}
                  >
                    {executionResult.ok
                      ? mode === 'read'
                        ? 'Returned'
                        : 'Simulation succeeded (dry-run)'
                      : 'Reverted'}
                  </span>
                  <span className="text-[11px] text-content-tertiary">
                    {String(executionResult.elapsedMs)} ms
                  </span>
                  {executionResult.ok && executionResult.estimatedGas != null ? (
                    <span className="border border-brand-border/25 bg-app-bg px-1.5 py-0.5 text-[11px] text-content-secondary">
                      Est. gas: {executionResult.estimatedGas.toLocaleString('en-US')}
                    </span>
                  ) : null}
                </div>

                {executionResult.ok ? (
                  <button
                    type="button"
                    onClick={() => {
                      setShowRaw((prev) => !prev)
                    }}
                    className="text-[11px] font-semibold text-brand-peach hover:underline"
                  >
                    {showRaw ? 'Hide raw' : 'Raw / JSON'}
                  </button>
                ) : null}
              </div>

              {executionResult.ok ? (
                <>
                  <ContractValueView
                    value={executionResult.decoded}
                    outputs={fn.outputs}
                    contractsByAddress={contractsByAddress}
                  />
                  {showRaw ? (
                    <div className="space-y-2 border-t border-brand-border/20 pt-2.5">
                      <div>
                        <p className="font-mono text-[10px] uppercase tracking-[0.1em] text-content-tertiary">
                          Raw return hex
                        </p>
                        <p className="mt-1 break-all font-mono text-[11px] text-content-secondary">
                          {executionResult.rawReturnData}
                        </p>
                      </div>
                      {executionResult.decoded !== undefined ? (
                        <div>
                          <p className="font-mono text-[10px] uppercase tracking-[0.1em] text-content-tertiary">
                            Decoded JSON
                          </p>
                          <pre className="mt-1 max-h-56 overflow-auto border border-brand-border/20 bg-app-bg p-2.5 font-mono text-[11px] text-content-primary">
                            {stringifyAbiValue(executionResult.decoded)}
                          </pre>
                        </div>
                      ) : null}
                    </div>
                  ) : null}
                </>
              ) : (
                <div className="space-y-1.5 font-mono text-xs">
                  <p className="font-semibold text-content-primary">
                    {executionResult.revert.summary}
                  </p>
                  {executionResult.revert.rawData ? (
                    <div className="flex flex-wrap items-center gap-2 text-[11px] text-content-tertiary">
                      <span className="break-all">Revert data: {executionResult.revert.rawData}</span>
                      <CopyButton value={executionResult.revert.rawData} />
                    </div>
                  ) : null}
                </div>
              )}
            </div>
          ) : mode === 'read' && fn.isZeroArg && initialZeroArgResult ? (
            <div className="space-y-2 border border-brand-border/20 bg-app-bg/70 p-3.5">
              <p className="font-mono text-[10px] font-semibold uppercase tracking-[0.12em] text-content-tertiary">
                Auto-loaded on-chain state
              </p>
              {initialZeroArgResult.status === 'success' ? (
                <ContractValueView
                  value={initialZeroArgResult.value}
                  outputs={fn.outputs}
                  contractsByAddress={contractsByAddress}
                />
              ) : (
                <p className="font-mono text-xs text-brand-orange">
                  {initialZeroArgResult.error.summary}
                </p>
              )}
            </div>
          ) : null}
        </div>
      ) : null}
    </div>
  )
}
