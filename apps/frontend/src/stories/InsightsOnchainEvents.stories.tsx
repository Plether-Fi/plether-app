import type { Meta, StoryObj } from '@storybook/react-vite'
import { useState } from 'react'
import { MemoryRouter } from 'react-router-dom'
import type { OnchainEventItem } from '../../../insights/src/api/events'
import { OnchainEventTrace } from '../../../insights/src/components/OnchainEventTrace'
import './InsightsPositionBreakdown.css'

const PROTOCOL_EVENTS: OnchainEventItem[] = [
  {
    id: 'perps:0x5faa:54',
    source: 'perps',
    eventName: 'PositionOpened',
    contractAddress: '0xca1839a409a841d0f1249a77e12e9d234a1f6baa',
    contractLabel: 'CfdEngine',
    txHash: '0x5faa91c23e4a8b091234567890abcdef1234567890abcdef1234567890ab406a',
    blockNumber: '333462755',
    logIndex: 54,
    occurredAt: '2026-11-28T18:30:12Z',
    account: '0x0fee74129b4c5d6e7f8091a2b3c4d5e6f708192a',
    orderId: '501',
    data: {
      side: 'long',
      size: '3054400000000000000000000',
      entryPrice: '94989000',
      marginAssets: '100000000000',
    },
  },
  {
    id: 'perps:0x5faa:55',
    source: 'perps',
    eventName: 'ActionChargeSettled',
    contractAddress: '0x3a92c409a841d0f1249a77e12e9d234a1f9110c4',
    contractLabel: 'MarginClearinghouse',
    txHash: '0x5faa91c23e4a8b091234567890abcdef1234567890abcdef1234567890ab406a',
    blockNumber: '333462755',
    logIndex: 55,
    occurredAt: '2026-11-28T18:30:12Z',
    account: '0x0fee74129b4c5d6e7f8091a2b3c4d5e6f708192a',
    orderId: '501',
    data: {
      assessed: '1160000000',
      recovered: '1160000000',
      waived: '0',
    },
  },
  {
    id: 'perps:0x8c12:19',
    source: 'perps',
    eventName: 'OrderFailed',
    contractAddress: '0x88b139a409a841d0f1249a77e12e9d234a1f4d21',
    contractLabel: 'OrderRouter',
    txHash: '0x8c1291c23e4a8b091234567890abcdef1234567890abcdef1234567890ab991e',
    blockNumber: '333462690',
    logIndex: 19,
    occurredAt: '2026-11-28T18:27:44Z',
    account: '0x94d23c1a2b4c5d6e7f8091a2b3c4d5e6f708192a',
    orderId: '499',
    data: {
      terminalReason: 'Expired',
      failedConstraint: 'SLIPPAGE_OR_TTL',
    },
  },
  {
    id: 'perps:0x4b01:31',
    source: 'perps',
    eventName: 'FrozenCloseSpreadSettled',
    contractAddress: '0x3a92c409a841d0f1249a77e12e9d234a1f9110c4',
    contractLabel: 'MarginClearinghouse',
    txHash: '0x4b0191c23e4a8b091234567890abcdef1234567890abcdef1234567890ab7720',
    blockNumber: '333461880',
    logIndex: 31,
    occurredAt: '2026-11-28T18:12:05Z',
    account: '0x44f93c1a2b4c5d6e7f8091a2b3c4d5e6f70833bc',
    orderId: '492',
    data: {
      assessed: '425000000',
      recovered: '425000000',
    },
  },
]

const LIQUIDITY_EVENTS: OnchainEventItem[] = [
  {
    id: 'vault-req:0xaa10:8',
    source: 'vault',
    eventName: 'DepositRequest',
    contractAddress: '0x111139a409a841d0f1249a77e12e9d234a1f0001',
    contractLabel: 'Senior Vault',
    txHash: '0xaa1091c23e4a8b091234567890abcdef1234567890abcdef1234567890ab1108',
    blockNumber: '333462510',
    logIndex: 8,
    occurredAt: '2026-11-28T18:20:00Z',
    account: '0x77b23c1a2b4c5d6e7f8091a2b3c4d5e6f7087712',
    orderId: '#42',
    data: {
      requestId: '42',
      rawAmount: '250000000000',
      owner: '0x77b23c1a2b4c5d6e7f8091a2b3c4d5e6f7087712',
    },
  },
  {
    id: 'vault-xfer:0xbb22:14',
    source: 'vault',
    eventName: 'SharesMinted',
    contractAddress: '0x222239a409a841d0f1249a77e12e9d234a1f0002',
    contractLabel: 'Junior Vault',
    txHash: '0xbb2291c23e4a8b091234567890abcdef1234567890abcdef1234567890ab2214',
    blockNumber: '333462400',
    logIndex: 14,
    occurredAt: '2026-11-28T18:05:18Z',
    account: '0x88c23c1a2b4c5d6e7f8091a2b3c4d5e6f7088824',
    orderId: null,
    data: {
      from: '0x0000000000000000000000000000000000000000',
      to: '0x88c23c1a2b4c5d6e7f8091a2b3c4d5e6f7088824',
      shares: '48500000000',
    },
  },
  {
    id: 'vault-req:0xcc33:5',
    source: 'vault',
    eventName: 'RedeemRequest',
    contractAddress: '0x222239a409a841d0f1249a77e12e9d234a1f0002',
    contractLabel: 'Junior Vault',
    txHash: '0xcc3391c23e4a8b091234567890abcdef1234567890abcdef1234567890ab3305',
    blockNumber: '333461990',
    logIndex: 5,
    occurredAt: '2026-11-28T17:48:33Z',
    account: '0x99d23c1a2b4c5d6e7f8091a2b3c4d5e6f7089941',
    orderId: '#41',
    data: {
      requestId: '41',
      rawAmount: '15000000000',
      owner: '0x99d23c1a2b4c5d6e7f8091a2b3c4d5e6f7089941',
    },
  },
]

const PROTECTION_EVENTS: OnchainEventItem[] = [
  {
    id: 'protection:0xdd44:22',
    source: 'protection',
    eventName: 'PositionProtectionTriggered',
    contractAddress: '0x555539a409a841d0f1249a77e12e9d234a1f0005',
    contractLabel: 'PositionProtectionBook',
    txHash: '0xdd4491c23e4a8b091234567890abcdef1234567890abcdef1234567890ab4422',
    blockNumber: '333462710',
    logIndex: 22,
    occurredAt: '2026-11-28T18:28:11Z',
    account: '0x0fee74129b4c5d6e7f8091a2b3c4d5e6f708192a',
    orderId: '#77',
    data: {
      protectionId: '77',
      parentOrderId: '501',
      triggeredLeg: 'TakeProfit',
      triggerPrice: '94000000',
    },
  },
  PROTOCOL_EVENTS[2],
  PROTOCOL_EVENTS[3],
]

const meta: Meta = {
  title: 'Insights/On-Chain Event Trace',
  parameters: {
    layout: 'fullscreen',
    backgrounds: { default: 'dark' },
  },
}

export default meta

function ProtocolStory() {
  const [filter, setFilter] = useState('all')
  const visible =
    filter === 'all'
      ? PROTOCOL_EVENTS
      : filter === 'failures'
        ? PROTOCOL_EVENTS.filter((e) => e.eventName === 'OrderFailed' || e.eventName === 'FrozenCloseSpreadSettled')
        : PROTOCOL_EVENTS.filter((e) => e.eventName.startsWith('Position'))

  return (
    <MemoryRouter>
      <div className="min-h-screen bg-app-bg p-6 text-content-primary sm:p-8">
        <div className="mx-auto max-w-7xl">
          <OnchainEventTrace
            title="Live on-chain protocol events"
            subtitle="Canonical contract logs across OrderRouter, CfdEngine, MarginClearinghouse, and OrderLifecycleBook"
            events={visible}
            filters={[
              { id: 'all', label: 'All' },
              { id: 'positions', label: 'Positions' },
              { id: 'failures', label: 'Failures' },
            ]}
            activeFilter={filter}
            onFilterChange={setFilter}
            page={1}
            hasMore
            onNextPage={() => undefined}
            onPrevPage={() => undefined}
            initialExpandedId={PROTOCOL_EVENTS[0].id}
          />
        </div>
      </div>
    </MemoryRouter>
  )
}

export const ProtocolEventStream: StoryObj = {
  render: () => <ProtocolStory />,
}

export const LiquidityVaultEvents: StoryObj = {
  render: () => (
    <MemoryRouter>
      <div className="min-h-screen bg-app-bg p-6 text-content-primary sm:p-8">
        <div className="mx-auto max-w-7xl">
          <OnchainEventTrace
            title="Live LP vault events"
            subtitle="Indexed Senior & Junior ERC-7540 async deposit/redeem requests and ERC-4626 share mints, burns, and transfers"
            events={LIQUIDITY_EVENTS}
          />
        </div>
      </div>
    </MemoryRouter>
  ),
}

export const ExecutionProtectionsAndFailures: StoryObj = {
  render: () => (
    <MemoryRouter>
      <div className="min-h-screen bg-app-bg p-6 text-content-primary sm:p-8">
        <div className="mx-auto max-w-7xl">
          <OnchainEventTrace
            title="Protections & order failure events"
            subtitle="Protocol-wide TP/SL protection lifecycle logs, expired/failed order finalizations, and frozen-close spread settlements"
            events={PROTECTION_EVENTS}
          />
        </div>
      </div>
    </MemoryRouter>
  ),
}

export const WalletEventsTrace: StoryObj = {
  render: () => (
    <MemoryRouter>
      <div className="min-h-screen bg-app-bg p-6 text-content-primary sm:p-8">
        <div className="mx-auto max-w-7xl">
          <OnchainEventTrace
            title="On-chain event log"
            subtitle="Raw indexed contract logs emitted for this Trading Account (Account column hidden)"
            events={[PROTOCOL_EVENTS[0], PROTECTION_EVENTS[0], PROTOCOL_EVENTS[1]]}
            hideAccountColumn
            initialExpandedId={PROTECTION_EVENTS[0].id}
          />
        </div>
      </div>
    </MemoryRouter>
  ),
}

const MANY_EVENTS: OnchainEventItem[] = Array.from({ length: 26 }, (_, idx) => {
  const base = PROTOCOL_EVENTS[idx % PROTOCOL_EVENTS.length]
  const blockNum = 333463000 - idx * 14
  return {
    ...base,
    id: `paginated:${String(idx)}`,
    blockNumber: String(blockNum),
    logIndex: idx % 7,
    orderId: String(67100 - idx),
    txHash: `0x${idx.toString(16).padStart(4, '0')}${'ab'.repeat(30)}`,
  }
})

export const PaginatedEventsDefault10: StoryObj = {
  render: () => (
    <MemoryRouter>
      <div className="min-h-screen bg-app-bg p-6 text-content-primary sm:p-8">
        <div className="mx-auto max-w-7xl">
          <OnchainEventTrace
            title="Protections & order failure events"
            subtitle="Default 10 latest events per page with Prev / Next / Latest pagination"
            events={MANY_EVENTS}
          />
        </div>
      </div>
    </MemoryRouter>
  ),
}
