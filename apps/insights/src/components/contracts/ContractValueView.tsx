import { Link } from 'react-router-dom'
import { isAddress, type AbiParameter } from 'viem'
import type { ProtocolContractRecord } from '../../api'
import { humanHintForSolidityValue } from '../../contracts/abiUtils'
import { shortAddress } from '../../utils/format'
import { CopyButton } from '../ActionButtons'

export type ContractAddressLookup = ReadonlyMap<string, ProtocolContractRecord>

function getComponents(param?: AbiParameter): readonly AbiParameter[] | undefined {
  if (param && 'components' in param && Array.isArray(param.components)) {
    return param.components as readonly AbiParameter[]
  }
  return undefined
}

function renderSingleValue({
  value,
  param,
  contractsByAddress,
  depth = 0,
}: {
  value: unknown
  param?: AbiParameter
  contractsByAddress: ContractAddressLookup
  depth?: number
}) {
  if (value === undefined || value === null) {
    return <span className="font-mono text-xs text-content-tertiary">—</span>
  }

  if (typeof value === 'boolean') {
    return (
      <span
        className={`inline-flex border px-1.5 py-0.5 font-mono text-xs font-semibold ${
          value
            ? 'border-positive/40 bg-positive/10 text-positive'
            : 'border-brand-border/30 bg-app-bg text-content-secondary'
        }`}
      >
        {value ? 'true' : 'false'}
      </span>
    )
  }

  if (typeof value === 'bigint' || typeof value === 'number') {
    const big = typeof value === 'bigint' ? value : BigInt(value)
    const raw = big.toString()
    const hint = param ? humanHintForSolidityValue(param.name, param.type, big) : null
    return (
      <span className="inline-flex flex-wrap items-center gap-2 font-mono text-xs">
        <span className="break-all font-semibold tabular-nums text-content-primary">{raw}</span>
        {hint ? (
          <span className="border border-brand-border/25 bg-app-bg px-1.5 py-0.5 text-[11px] text-brand-peach">
            {hint}
          </span>
        ) : null}
        {raw.length > 6 ? <CopyButton value={raw} ariaLabel={`Copy ${raw}`} /> : null}
      </span>
    )
  }

  if (typeof value === 'string') {
    if ((param?.type === 'address' || (!param && isAddress(value))) && isAddress(value)) {
      const normalized = value.toLowerCase()
      const knownContract = contractsByAddress.get(normalized)
      return (
        <span className="inline-flex flex-wrap items-center gap-1.5 font-mono text-xs">
          {knownContract ? (
            <Link
              to={`/protocol/contracts/${knownContract.key}`}
              className="inline-flex items-center gap-1.5 border border-brand-peach/35 bg-brand-peach/10 px-2 py-0.5 font-semibold text-brand-peach transition-colors hover:border-brand-peach hover:bg-brand-peach/20"
              title={`${knownContract.name} (${value})`}
            >
              <span>{knownContract.name}</span>
              <span className="text-[11px] opacity-80">{shortAddress(value)}</span>
            </Link>
          ) : normalized === '0x0000000000000000000000000000000000000000' ? (
            <span className="text-content-tertiary" title={value}>
              0x0000…0000 (zero address)
            </span>
          ) : (
            <Link
              to={`/wallets/${normalized}`}
              className="text-brand-peach hover:underline"
              title={value}
            >
              {value}
            </Link>
          )}
          <CopyButton value={value} ariaLabel={`Copy ${value}`} />
        </span>
      )
    }

    if (value === '') {
      return <span className="font-mono text-xs italic text-content-tertiary">(empty string)</span>
    }

    return (
      <span className="inline-flex max-w-full flex-wrap items-center gap-1.5 font-mono text-xs text-content-primary">
        <span className="break-all">{value}</span>
        {value.length > 16 ? <CopyButton value={value} /> : null}
      </span>
    )
  }

  if (Array.isArray(value)) {
    const innerType = param?.type.replace(/\[\d*\]$/, '')
    const innerParam: AbiParameter | undefined =
      param && innerType && innerType !== param.type
        ? { ...param, type: innerType }
        : undefined
    const tupleComponents = !innerParam ? getComponents(param) : undefined

    if (value.length === 0) {
      return <span className="font-mono text-xs text-content-tertiary">[] (empty array)</span>
    }

    if (depth > 4) {
      return (
        <span className="font-mono text-xs text-content-secondary">
          [{String(value.length)} items]
        </span>
      )
    }

    return (
      <ol className="space-y-1.5 border-l border-brand-border/25 pl-3">
        {value.map((item, idx) => {
          const itemParam = tupleComponents ? tupleComponents[idx] : innerParam
          return (
            <li key={idx} className="space-y-0.5">
              <div className="flex flex-wrap items-baseline gap-2">
                <span className="font-mono text-[11px] text-content-tertiary">
                  {tupleComponents && itemParam?.name ? itemParam.name : `[${String(idx)}]`}
                  {itemParam ? (
                    <span className="ml-1 text-[10px] opacity-75">{itemParam.type}</span>
                  ) : null}
                </span>
                <div className="min-w-0 flex-1">
                  {renderSingleValue({
                    value: item,
                    param: itemParam,
                    contractsByAddress,
                    depth: depth + 1,
                  })}
                </div>
              </div>
            </li>
          )
        })}
      </ol>
    )
  }

  if (typeof value === 'object') {
    const record = value as Record<string, unknown>
    const components = getComponents(param)
    const entries: { key: string; val: unknown; comp?: AbiParameter }[] = components
      ? components.map((comp, idx) => {
          const trimmed = comp.name?.trim()
          const key = trimmed && trimmed.length > 0 ? trimmed : `field${String(idx)}`
          return { key, val: record[key] ?? record[String(idx)], comp }
        })
      : Object.entries(record)
          .filter(([k]) => !/^\d+$/.test(k))
          .map(([key, val]) => ({ key, val }))

    if (entries.length === 0) {
      return <span className="font-mono text-xs text-content-tertiary">{'{}'}</span>
    }

    return (
      <dl className="divide-y divide-brand-border/15 border border-brand-border/20 bg-app-bg/70">
        {entries.map(({ key, val, comp }) => (
          <div
            key={key}
            className="grid gap-1.5 px-3 py-2 sm:grid-cols-[minmax(140px,220px)_1fr] sm:items-baseline"
          >
            <dt className="min-w-0 font-mono text-[11px] text-content-secondary">
              <span className="break-all font-semibold text-content-primary">{key}</span>
              {comp ? (
                <span className="ml-1.5 text-[10px] text-content-tertiary">{comp.type}</span>
              ) : null}
            </dt>
            <dd className="min-w-0">
              {renderSingleValue({
                value: val,
                param: comp,
                contractsByAddress,
                depth: depth + 1,
              })}
            </dd>
          </div>
        ))}
      </dl>
    )
  }

  const fallbackText =
    typeof value === 'symbol' ? value.toString() : JSON.stringify(value)
  return <span className="font-mono text-xs text-content-primary">{fallbackText}</span>
}

export function ContractValueView({
  value,
  outputs,
  contractsByAddress,
}: {
  value: unknown
  outputs: readonly AbiParameter[]
  contractsByAddress: ContractAddressLookup
}) {
  if (outputs.length === 0) {
    return (
      <p className="font-mono text-xs text-content-tertiary">
        void (no return values declared)
      </p>
    )
  }

  if (outputs.length === 1) {
    const out = outputs[0]
    return (
      <div className="space-y-1">
        {out.name ? (
          <p className="font-mono text-[11px] text-content-tertiary">
            {out.name} <span className="opacity-75">({out.type})</span>
          </p>
        ) : null}
        {renderSingleValue({ value, param: out, contractsByAddress })}
      </div>
    )
  }

  // Multiple return values: viem returns an array matching outputs order
  const valuesArray = Array.isArray(value) ? value : [value]
  return (
    <dl className="divide-y divide-brand-border/15 border border-brand-border/20 bg-app-bg/70">
      {outputs.map((out, idx) => (
        <div
          key={`${out.name ?? 'out'}-${String(idx)}`}
          className="grid gap-1.5 px-3 py-2 sm:grid-cols-[minmax(140px,220px)_1fr] sm:items-baseline"
        >
          <dt className="font-mono text-[11px] text-content-secondary">
            <span className="font-semibold text-content-primary">
              {out.name?.trim() ? out.name.trim() : `return[${String(idx)}]`}
            </span>
            <span className="ml-1.5 text-[10px] text-content-tertiary">{out.type}</span>
          </dt>
          <dd className="min-w-0">
            {renderSingleValue({
              value: valuesArray[idx],
              param: out,
              contractsByAddress,
            })}
          </dd>
        </div>
      ))}
    </dl>
  )
}
