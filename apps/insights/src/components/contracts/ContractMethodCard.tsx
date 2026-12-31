import { useMessages } from '../../i18n/contracts'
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
  revertSummary,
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
  const i18n = useMessages()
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
      className={`border px-2.5 py-1 font-mono text-xs font-semibold transition-colors ${
        copied
          ? 'border-positive/60 bg-positive/10 text-positive'
          : 'border-brand-border/30 bg-app-bg text-content-secondary hover:border-brand-peach/60 hover:text-brand-peach'
      }`}
    >
      {copied ? i18n.t('contracts.copied') : label}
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
  const i18n = useMessages()
  const baseId = useId()
  const [inputs, setInputs] = useState<string[]>(() => fn.inputs.map(() => ''))
  const [valueInput, setValueInput] = useState('')
  const [valueUnit, setValueUnit] = useState<'eth' | 'wei'>('eth')
  const [attempted, setAttempted] = useState(false)
  const [isRunning, setIsRunning] = useState(false)
  const [executionResult, setExecutionResult] = useState<ContractCallExecutionResult | null>(null)
  const [showRaw, setShowRaw] = useState(false)

  const encoded = useMemo(() => encodeMethodCalldata(fn, inputs, i18n), [fn, inputs, i18n])
  const submitError = attempted && !encoded.ok ? encoded.error : null
  const fieldErrors = attempted && !encoded.ok ? encoded.fieldErrors : {}

  const parsedValueWei = useMemo<{ ok: true; wei: bigint } | { ok: false; error: string }>(() => {
    if (!fn.isPayable || valueInput.trim() === '') return { ok: true, wei: 0n }
    const trimmed = valueInput.trim()
    try {
      if (valueUnit === 'wei') {
        if (!/^\d+$/.test(trimmed)) return { ok: false, error: i18n.t('contracts.weiMustBeANonNegative') }
        return { ok: true, wei: BigInt(trimmed) }
      }
      const wei = parseEther(trimmed)
      if (wei < 0n) return { ok: false, error: i18n.t('contracts.ethValueCannotBeNegative') }
      return { ok: true, wei }
    } catch {
      return { ok: false, error: i18n.t('contracts.invalidAmount', { valueUnit: valueUnit.toUpperCase() }) }
    }
  }, [i18n, fn.isPayable, valueInput, valueUnit])

  const inlinePreview = useMemo(() => {
    if (mode !== 'read' || !fn.isZeroArg) return null
    if (executionResult?.ok) {
      return formatInlinePreviewValue(executionResult.decoded, fn.outputs, contractsByAddress, i18n)
    }
    if (initialZeroArgResult?.status === 'success') {
      return formatInlinePreviewValue(initialZeroArgResult.value, fn.outputs, contractsByAddress, i18n)
    }
    return null
  }, [i18n, mode, fn.isZeroArg, fn.outputs, executionResult, initialZeroArgResult, contractsByAddress])

  function updateInput(index: number, next: string) {
    setInputs((prev) => {
      const copy = [...prev]
      copy[index] = next
      return copy
    })
    setAttempted(false)
  }

  const valueError = attempted && encoded.ok && !parsedValueWei.ok ? parsedValueWei.error : null

  async function handleRun() {
    setAttempted(true)
    if (!encoded.ok || (mode === 'write' && !parsedValueWei.ok)) return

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
    executionResult?.calldata ??
    (encoded.ok && (attempted || !inputs.length || inputs.some((v) => v.trim())) ? encoded.calldata : null)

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
        data-insights-expand="contract_method"
        aria-controls={`${baseId}-panel`}
        className="flex w-full items-center justify-between gap-3 px-4 py-3 text-left transition-colors hover:bg-app-bg/35"
      >
        <div className="min-w-0 flex-1">
          <div className="flex flex-wrap items-center gap-2">
            <span className="wrap-anywhere font-mono text-xs font-semibold text-content-primary xs:text-sm">
              {fn.name}
            </span>
            <span className="border border-brand-border/25 bg-app-bg px-1.5 py-0.5 font-mono text-xs text-content-tertiary">
              {fn.selector}
            </span>
            <span
              className={`border px-1.5 py-0.5 font-mono text-2xs font-semibold uppercase tracking-label ${mutabilityBadgeClass}`}
            >
              {fn.stateMutability}
            </span>
            {fn.isLikelyAdmin ? (
              <span className="border border-brand-orange/45 bg-brand-orange/15 px-1.5 py-0.5 font-mono text-2xs font-semibold uppercase tracking-label text-negative">
                {i18n.t('contracts.adminConfig')}
              </span>
            ) : null}
          </div>
          <p className="mt-0.5 truncate font-mono text-xs text-content-tertiary">
            ({fn.inputs.map((p, idx) => formatReadableParam(p, idx)).join(', ')})
            {fn.outputs.length > 0 ? ` → (${fn.outputs.map((p) => p.type).join(', ')})` : i18n.t('contracts.void2')}
          </p>
          {doc?.notice ? (
            <p lang="en" dir="ltr" className="mt-1 truncate text-xs text-content-secondary">
              {doc.notice}
            </p>
          ) : null}
        </div>

        <div className="flex shrink-0 items-center gap-3">
          {inlinePreview ? (
            <span
              className="hidden max-w-64 truncate border border-brand-border/20 bg-app-bg px-2 py-0.5 font-mono text-xs text-content-primary sm:inline-block"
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
        <div id={`${baseId}-panel`} className="space-y-4 border-t border-brand-border/20 bg-app-bg/45 px-4 py-4">
          {/* NatSpec documentation */}
          {doc && (doc.notice || doc.details) ? (
            <div className="space-y-1 border-l-2 border-brand-peach/50 bg-surface-panel/60 px-3 py-2 text-xs">
              {doc.notice ? (
                <p lang="en" dir="ltr" className="leading-5 text-content-primary">
                  {doc.notice}
                </p>
              ) : null}
              {doc.details ? (
                <p lang="en" dir="ltr" className="leading-5 text-content-tertiary">
                  {doc.details}
                </p>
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
                      <label htmlFor={inputId} className="font-mono text-xs font-semibold text-content-primary">
                        {param.name?.trim() ? param.name.trim() : i18n.t('contracts.argIdx', { idx: String(idx) })}{' '}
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
                              className="border border-brand-border/25 bg-surface-panel px-1.5 py-0.5 font-mono text-2xs text-content-secondary hover:border-brand-peach/60 hover:text-brand-peach"
                              title={i18n.t('contracts.scaleValueBy106Usdg', { assetSymbol: i18n.assetSymbol })}
                            >
                              {i18n.t('contracts.1e6')}
                            </button>
                            <button
                              type="button"
                              onClick={() => {
                                const scaled = scaleIntegerInput(val, 18)
                                if (scaled) updateInput(idx, scaled)
                              }}
                              className="border border-brand-border/25 bg-surface-panel px-1.5 py-0.5 font-mono text-2xs text-content-secondary hover:border-brand-peach/60 hover:text-brand-peach"
                              title={i18n.t('contracts.scaleValueBy1018Wad')}
                            >
                              {i18n.t('contracts.1e18')}
                            </button>
                            {maxVal ? (
                              <button
                                type="button"
                                onClick={() => {
                                  updateInput(idx, maxVal)
                                }}
                                className="border border-brand-border/25 bg-surface-panel px-1.5 py-0.5 font-mono text-2xs text-content-secondary hover:border-brand-peach/60 hover:text-brand-peach"
                                title={i18n.t('contracts.fillMax', { type: param.type })}
                              >
                                {i18n.t('analytics.max')}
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
                              className="border border-brand-border/25 bg-surface-panel px-1.5 py-0.5 font-mono text-2xs text-content-secondary hover:border-brand-peach/60 hover:text-brand-peach"
                            >
                              {i18n.t('contracts.zero')}
                            </button>
                            <button
                              type="button"
                              onClick={() => {
                                updateInput(idx, contractAddress)
                              }}
                              className="border border-brand-border/25 bg-surface-panel px-1.5 py-0.5 font-mono text-2xs text-content-secondary hover:border-brand-peach/60 hover:text-brand-peach"
                            >
                              {i18n.t('contracts.thisContract')}
                            </button>
                          </>
                        ) : null}
                        {isComplex ? (
                          <button
                            type="button"
                            onClick={() => {
                              updateInput(idx, buildParameterTemplate(param))
                            }}
                            className="border border-brand-border/25 bg-surface-panel px-1.5 py-0.5 font-mono text-2xs text-content-secondary hover:border-brand-peach/60 hover:text-brand-peach"
                          >
                            {i18n.t('contracts.insertJsonTemplate')}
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
                        placeholder={buildParameterPlaceholder(param, i18n)}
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
                        placeholder={buildParameterPlaceholder(param, i18n)}
                        spellCheck={false}
                        className="w-full border border-brand-border/35 bg-app-bg px-3 py-2 font-mono text-xs text-content-primary placeholder:text-content-tertiary focus:border-brand-peach focus:outline-none"
                      />
                    )}

                    {paramDoc ? (
                      <p lang="en" dir="ltr" className="text-xs leading-4 text-content-tertiary">
                        {paramDoc}
                      </p>
                    ) : null}

                    {err ? (
                      <p className="font-mono text-xs text-brand-orange" role="alert">
                        {err}
                      </p>
                    ) : null}
                  </div>
                )
              })}
            </div>
          ) : (
            <p className="font-mono text-xs text-content-tertiary">
              {i18n.t('contracts.noInputArgumentsRequired')}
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
                  {i18n.t('contracts.msgValuePayable')}
                </label>
                <SlidingGroup
                  role="group"
                  aria-label={i18n.t('contracts.paymentUnit')}
                  indicatorClassName="border selected-control"
                  className="flex items-center gap-1"
                >
                  {(['eth', 'wei'] as const).map((unit) => (
                    <button
                      key={unit}
                      aria-pressed={valueUnit === unit}
                      type="button"
                      onClick={() => {
                        setValueUnit(unit)
                        setAttempted(false)
                      }}
                      className={`border px-2 py-0.5 font-mono text-2xs font-semibold uppercase ${
                        valueUnit === unit
                          ? 'border-transparent text-interactive'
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
                  setAttempted(false)
                }}
                placeholder={valueUnit === 'eth' ? i18n.t('contracts.period00Eth') : i18n.t('contracts.period0Wei')}
                className="w-full border border-brand-border/35 bg-app-bg px-3 py-2 font-mono text-xs text-content-primary placeholder:text-content-tertiary focus:border-brand-peach focus:outline-none"
              />
              {valueError ? (
                <p className="font-mono text-xs text-brand-orange" role="alert">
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
              className="border primary-action px-4 py-1.5 font-mono text-xs font-semibold transition-colors disabled:cursor-not-allowed disabled:opacity-50"
            >
              {isRunning
                ? mode === 'read'
                  ? i18n.t('contracts.querying')
                  : i18n.t('contracts.simulating')
                : mode === 'read'
                  ? i18n.t('contracts.queryEthCall')
                  : i18n.t('contracts.simulateEthCall')}
            </button>

            {effectiveCalldata ? (
              <>
                <CopySnippetButton label={i18n.t('contracts.copyCalldata')} value={effectiveCalldata} />
                <CopySnippetButton
                  label={mode === 'read' ? i18n.t('contracts.copyCastCall') : i18n.t('contracts.copyCastSend')}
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
                    label={i18n.t('contracts.copySafeTxJson')}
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
                <span className="font-mono text-2xs font-semibold uppercase tracking-kicker text-content-tertiary">
                  {i18n.t('contracts.encodedCalldataBytes', { count: (effectiveCalldata.length - 2) / 2 })}
                </span>
                <CopyButton value={effectiveCalldata} hoverLabel={i18n.t('contracts.copyHex')} />
              </div>
              <p className="mt-1 break-all font-mono text-xs text-content-secondary">{effectiveCalldata}</p>
            </div>
          ) : null}

          {/* Manual execution result OR initial zero-arg snapshot */}
          {executionResult ? (
            <div
              className={`space-y-3 border p-4 ${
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
                        ? i18n.t('contracts.returned')
                        : i18n.t('contracts.simulationSucceededDryRun')
                      : i18n.t('analytics.reverted')}
                  </span>
                  <span className="text-xs text-content-tertiary">
                    {i18n.t('contracts.elapsedmsMs', { elapsedMs: i18n.fmt.number(executionResult.elapsedMs) })}
                  </span>
                  {executionResult.ok && executionResult.estimatedGas != null ? (
                    <span className="border border-brand-border/25 bg-app-bg px-1.5 py-0.5 text-xs text-content-secondary">
                      {i18n.t('contracts.estGas', {
                        estimatedGas: i18n.fmt.number(executionResult.estimatedGas),
                      })}
                    </span>
                  ) : null}
                </div>

                {executionResult.ok ? (
                  <button
                    type="button"
                    onClick={() => {
                      setShowRaw((prev) => !prev)
                    }}
                    className="text-xs font-semibold text-brand-peach hover:underline"
                  >
                    {showRaw ? i18n.t('contracts.hideRaw') : i18n.t('contracts.rawJson')}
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
                        <p className="font-mono text-2xs uppercase tracking-label text-content-tertiary">
                          {i18n.t('contracts.rawReturnHex')}
                        </p>
                        <p className="mt-1 break-all font-mono text-xs text-content-secondary">
                          {executionResult.rawReturnData}
                        </p>
                      </div>
                      {executionResult.decoded !== undefined ? (
                        <div>
                          <p className="font-mono text-2xs uppercase tracking-label text-content-tertiary">
                            {i18n.t('contracts.decodedJson')}
                          </p>
                          <pre className="mt-1 max-h-56 overflow-auto border border-brand-border/20 bg-app-bg p-2.5 font-mono text-xs text-content-primary">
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
                    {revertSummary(i18n, executionResult.revert)}
                  </p>
                  {executionResult.revert.rawData ? (
                    <div className="flex flex-wrap items-center gap-2 text-xs text-content-tertiary">
                      <span className="break-all">
                        {i18n.t('contracts.revertData', { rawData: executionResult.revert.rawData })}
                      </span>
                      <CopyButton value={executionResult.revert.rawData} />
                    </div>
                  ) : null}
                </div>
              )}
            </div>
          ) : mode === 'read' && fn.isZeroArg && initialZeroArgResult ? (
            <div className="space-y-2 border border-brand-border/20 bg-app-bg/70 p-4">
              <p className="font-mono text-2xs font-semibold uppercase tracking-kicker text-content-tertiary">
                {i18n.t('contracts.autoLoadedOnChainState')}
              </p>
              {initialZeroArgResult.status === 'success' ? (
                <ContractValueView
                  value={initialZeroArgResult.value}
                  outputs={fn.outputs}
                  contractsByAddress={contractsByAddress}
                />
              ) : (
                <p className="font-mono text-xs text-brand-orange">
                  {revertSummary(i18n, initialZeroArgResult.error)}
                </p>
              )}
            </div>
          ) : null}
        </div>
      ) : null}
    </div>
  )
}
