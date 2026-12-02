import { type ReactNode, useMemo } from 'react'
import { useChainId } from 'wagmi'
import {
  getScopedApiBaseUrl,
  getScopedApiSource,
  type ApiScope,
} from '../../api'
import { BUILD_COMMIT, DEV_API_PROXY_TARGET } from '../../config/buildInfo'
import { PERPS_ARBITRUM_SEPOLIA, PERPS_ARBITRUM_SEPOLIA_CHAIN_ID } from '../../contracts/perpsAddresses'
import { usePerpsIdentity } from '../../perps-aa'
import { Modal } from '../ui/Modal'

interface BuildDetailsModalProps {
  isOpen: boolean
  onClose: () => void
}

type DetailValue = string | number | boolean | null | undefined
type DetailRows = object

function resolveHttpUrl(value: string): string {
  if (value.startsWith('http')) return value
  try {
    return new URL(value, window.location.origin).href
  } catch {
    return value
  }
}

function displayValue(value: DetailValue): string {
  if (value === null || value === undefined || value === '') return 'n/a'
  return String(value)
}

function proxyMode(apiSource: string): string {
  if (apiSource === 'VITE_API_URL') return 'direct'
  return import.meta.env.DEV ? 'Vite dev proxy' : 'Cloudflare worker proxy'
}

function proxyUpstream(apiSource: string): string {
  if (apiSource === 'VITE_API_URL') return 'not proxied'
  if (import.meta.env.DEV) return DEV_API_PROXY_TARGET
  return 'runtime env SEPOLIA_BACKEND_URL'
}

function proxyRewrite(apiSource: string, scope: ApiScope): string {
  if (apiSource === 'VITE_API_URL') return 'n/a'
  const upstream = import.meta.env.DEV ? DEV_API_PROXY_TARGET : '$SEPOLIA_BACKEND_URL'
  return `${getScopedApiBaseUrl(scope)}/* -> ${upstream}/api/*`
}

function DetailTable({ rows }: { rows: DetailRows }) {
  const entries = Object.entries(rows) as [string, DetailValue][]

  return (
    <dl className="grid grid-cols-1 gap-x-4 gap-y-2 text-xs sm:grid-cols-[minmax(7rem,0.45fr)_minmax(0,1fr)]">
      {entries.map(([label, value]) => (
        <div key={label} className="grid min-w-0 grid-cols-1 gap-0.5 sm:contents">
          <dt className="text-content-secondary">{label}</dt>
          <dd className="min-w-0 break-all font-mono text-content-primary">{displayValue(value)}</dd>
        </div>
      ))}
    </dl>
  )
}

function Section({ title, children }: { title: string; children: ReactNode }) {
  return (
    <section className="space-y-3 border-t border-brand-border/30 pt-4 first:border-t-0 first:pt-0">
      <h3 className="text-sm font-semibold text-content-primary">{title}</h3>
      {children}
    </section>
  )
}

export function BuildDetailsModal({ isOpen, onClose }: BuildDetailsModalProps) {
  const chainId = useChainId()
  const perpsIdentity = usePerpsIdentity()

  const perpsApiBaseUrl = getScopedApiBaseUrl('perps')
  const apiSource = getScopedApiSource()
  const resolvedPerpsApiBaseUrl = useMemo(() => resolveHttpUrl(perpsApiBaseUrl), [perpsApiBaseUrl])

  return (
    <Modal isOpen={isOpen} onClose={onClose} title="Build Details" size="xl">
      <div className="space-y-5">
        <Section title="Build">
          <DetailTable
            rows={{
              Commit: BUILD_COMMIT,
              Mode: import.meta.env.MODE,
              Origin: window.location.origin,
            }}
          />
        </Section>

        <Section title="Backend">
          <DetailTable
            rows={{
              Source: apiSource,
              'Perps API base': perpsApiBaseUrl,
              'Resolved perps API base': resolvedPerpsApiBaseUrl,
              'Wallet chain': chainId,
              'Proxy mode': proxyMode(apiSource),
              'Perps proxy upstream': proxyUpstream(apiSource),
              'Perps proxy rewrite': proxyRewrite(apiSource, 'perps'),
            }}
          />
        </Section>

        <Section title="Perps Contracts">
          <DetailTable rows={{ Chain: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID, ...PERPS_ARBITRUM_SEPOLIA }} />
        </Section>

        <Section title="Perps Gas Payment">
          <DetailTable
            rows={{
              Configured: perpsIdentity.manifest !== null,
              Status: perpsIdentity.status,
              Enabled: perpsIdentity.sponsorshipEnabled,
              'Manifest version': perpsIdentity.manifest?.version,
              'Account mode': perpsIdentity.identity?.accountMode ??
                perpsIdentity.manifest?.smartAccountMode,
              'Account version': perpsIdentity.identity?.accountVersion ??
                perpsIdentity.manifest?.smartAccountVersion,
              'Account index': perpsIdentity.identity?.accountIndex ??
                perpsIdentity.manifest?.smartAccountIndex,
              'Owner Wallet': perpsIdentity.ownerAddress,
              'Trading Account': perpsIdentity.accountAddress,
              EntryPoint: perpsIdentity.manifest?.entryPoint,
              Factory: perpsIdentity.manifest?.smartAccountFactory,
              ...(perpsIdentity.manifest
                ? {
                    'ETH payments enabled': perpsIdentity.manifest.kernel.readiness.eth,
                    'Gas sponsorship enabled': perpsIdentity.manifest.kernel.readiness.sponsored,
                    Paymaster: perpsIdentity.manifest.kernel.paymaster,
                  }
                : {}),
              Error: perpsIdentity.error?.message,
            }}
          />
        </Section>
      </div>
    </Modal>
  )
}
