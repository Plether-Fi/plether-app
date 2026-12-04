import { fireEvent, render, screen, waitFor } from '@testing-library/react'
import { beforeEach, describe, expect, it, vi } from 'vitest'
import { PerpsProtectionPanel, ProtectionHistoryRow } from '../PerpsProtectionPanel'
import type { ProtectionHistoryRecord } from '../../hooks/useProtectionHistory'
import { relaxedProtectionCloseLimits, type PositionProtection } from '../../contracts/positionProtection'
import type { PerpsPosition } from '../../hooks/usePerpsAccount'

const mocks = vi.hoisted(() => ({ manage: vi.fn(), refetch: vi.fn(), history: [] as ProtectionHistoryRecord[] }))
vi.mock('../../hooks/usePerpsTrading', () => ({ usePerpsTrading: () => ({ managePositionProtection: mocks.manage }) }))
vi.mock('../../perps-aa', () => ({ usePerpsIdentity: () => ({ accountAddress: '0x1111111111111111111111111111111111111111' }) }))
vi.mock('../../hooks/useProtectionHistory', () => ({
  useProtectionHistory: () => ({ isPending: false, isError: false, data: { pages: [{ protections: mocks.history }] }, refetch: mocks.refetch }),
  useProtectionEvents: () => ({ isPending: false, isError: false, data: { pages: [{ events: [] }] } }),
  useProtectionExecution: () => ({ data: undefined, isFetching: false, isError: false, refetch: mocks.refetch }),
}))
const protection: PositionProtection = {
  protectionId: 7n, parentOrderId: 12n, linkedOrderId: 0n, account: '0x1111111111111111111111111111111111111111', side: 0, size: 10n ** 18n,
  takeProfitTriggerPrice: 90_000_000n, stopLossTriggerPrice: 110_000_000n, triggerBountyAssets: 200_000n,
  armedAt: 0n, armedBlock: 0n, triggerMarkPrice: 0n, triggerPublishTime: 0n, triggeredLeg: 0, status: 1,
}
const position: PerpsPosition = { exists: true, side: 0, direction: 'long', size: 10n ** 18n, entryPrice: 100_000_000n, marginAssets: 100_000n, unrealizedPnlAssets: 0n, maintenanceMarginAssets: 1_000n, liquidatable: false, liquidationPrice: 120_000_000n }
const props = { protection, position, rawMark: 100_000_000n, cap: 200_000_000n, configuration: { enabled: true, triggerBountyAssets: 200_000n, executionBountyAssets: 200_000n }, pendingOrders: 1, availableFreeSettlementAssets: 400_000n, onRefresh: vi.fn() }
describe('position protection management', () => {
  beforeEach(() => { vi.clearAllMocks(); mocks.history = []; mocks.manage.mockResolvedValue({ protectionId: 7n }) })
  it('cancels only protection and discloses that the parent opening order survives', async () => {
    render(<PerpsProtectionPanel {...props} configuration={{ enabled: false }} />)
    fireEvent.click(screen.getByRole('button', { name: 'Remove TP/SL' }))
    expect(screen.getByText(/opening order will remain committed/)).toBeInTheDocument()
    fireEvent.click(screen.getByRole('button', { name: 'Confirm removal' }))
    await waitFor(() => { expect(mocks.manage).toHaveBeenCalledWith({ action: 'cancel', protectionId: 7n }) })
    expect(screen.queryByRole('button', { name: 'Edit TP/SL' })).not.toBeInTheDocument()
  })
  it('converts displayed edits to raw prices and preserves the reviewed ID', async () => {
    render(<PerpsProtectionPanel {...props} />)
    fireEvent.click(screen.getByRole('button', { name: 'Edit TP/SL' }))
    fireEvent.change(screen.getByLabelText('Take profit (USDG)'), { target: { value: '1.2' } })
    fireEvent.click(screen.getByRole('button', { name: 'Review TP/SL' }))
    expect(mocks.manage).not.toHaveBeenCalled()
    expect(screen.getByRole('heading', { name: 'Review your TP/SL' })).toHaveFocus()
    fireEvent.click(screen.getByRole('button', { name: 'Confirm TP/SL' }))
    await waitFor(() => { expect(mocks.manage).toHaveBeenCalledWith({ action: 'replace', protectionId: 7n, params: { takeProfitTriggerPrice: 80_000_000n, stopLossTriggerPrice: 110_000_000n, closeLimits: relaxedProtectionCloseLimits() } }) })
  })
  it('blocks stale confirmation when the active protection changes', () => {
    const view = render(<PerpsProtectionPanel {...props} />)
    fireEvent.click(screen.getByRole('button', { name: 'Remove TP/SL' }))
    view.rerender(<PerpsProtectionPanel {...props} protection={{ ...protection, protectionId: 8n }} />)
    expect(screen.getByRole('button', { name: 'Confirm removal' })).toBeDisabled()
    expect(screen.getByRole('alert')).toHaveTextContent('changed')
    expect(mocks.manage).not.toHaveBeenCalled()
  })
  it('does not offer cancellation or replacement after the trigger is latched', () => {
    render(<PerpsProtectionPanel {...props} protection={{ ...protection, status: 8 }} />)
    expect(screen.getByText('Your position is still open')).toBeInTheDocument()
    expect(screen.getByText('Close delayed')).toBeInTheDocument()
    expect(screen.queryByRole('button', { name: 'Remove TP/SL' })).not.toBeInTheDocument()
    expect(screen.queryByRole('button', { name: 'Edit TP/SL' })).not.toBeInTheDocument()
  })
  it.each([
    [4, 'Closed', 'closed the protected position'], [5, 'Not completed', 'ended without a successful'],
    [6, 'Removed', 'did not close a position'], [7, 'Liquidated', 'position was liquidated'],
  ] as const)('shows terminal state %s with an explicit outcome and no management actions', (status, label, description) => {
    const row = { protectionId: '7', parentOrderId: '12', linkedOrderId: '19', side: 0, status, takeProfitTriggerPrice: '90000000', stopLossTriggerPrice: '110000000' } as ProtectionHistoryRecord
    render(<ProtectionHistoryRow row={row} initiallyExpanded events={[]} />)
    expect(screen.getByText(label)).toBeVisible()
    expect(screen.getByText(new RegExp(description))).toBeVisible()
    expect(screen.getByText(/Latest close #19/)).toBeVisible()
    expect(screen.queryByRole('button', { name: 'Edit TP/SL' })).not.toBeInTheDocument()
    expect(screen.queryByRole('button', { name: 'Remove TP/SL' })).not.toBeInTheDocument()
  })
  it('retains separate failed and queued close attempts in the activity timeline', () => {
    const row = { protectionId: '7', parentOrderId: '12', linkedOrderId: '20', side: 0, status: 8, takeProfitTriggerPrice: '90000000', stopLossTriggerPrice: '110000000' } as ProtectionHistoryRecord
    render(<ProtectionHistoryRow row={row} initiallyExpanded events={[
      { event: 'PositionProtectionCloseAttemptQueued', args: { linkedOrderId: '20' }, blockNumber: '120', blockHash: '0x120', logIndex: '1', transactionHash: '0xabc' },
      { event: 'PositionProtectionCloseAttemptFailed', args: { linkedOrderId: '19', reason: 2, relatched: true }, blockNumber: '119', blockHash: '0x119', logIndex: '1', transactionHash: '0xdef' },
    ]} />)
    expect(screen.getByRole('link', { name: /Close order queued/ })).toBeVisible()
    expect(screen.getByRole('link', { name: /Close did not complete/ })).toBeVisible()
    expect(screen.getByText(/Close #19/)).toBeVisible()
    expect(screen.getByText(/Close #20/)).toBeVisible()
    expect(screen.getByText('Expired · the original trigger remained binding after this attempt')).toBeVisible()
  })
  it('opens the latest terminal outcome when live protection finishes without a page reload', () => {
    const row = { protectionId: '7', parentOrderId: '12', linkedOrderId: '19', side: 0, status: 3, takeProfitTriggerPrice: '90000000', stopLossTriggerPrice: '110000000' } as ProtectionHistoryRecord
    mocks.history = [row]
    const view = render(<PerpsProtectionPanel {...props} protection={{ ...protection, status: 3 }} />)
    expect(screen.getByText(/A trigger was reached and a close order was queued/).closest('details')).not.toHaveAttribute('open')
    mocks.history = [{ ...row, status: 4 }]
    view.rerender(<PerpsProtectionPanel {...props} protection={undefined} position={{ ...position, exists: false }} />)
    expect(screen.getByText(/This TP\/SL closed the protected position/).closest('details')).toHaveAttribute('open')
    expect(screen.getByText('plDXY Perp · No open position')).toBeVisible()
    expect(screen.queryByText(/Full position/)).not.toBeInTheDocument()
    expect(screen.queryByRole('button', { name: 'Add TP/SL' })).not.toBeInTheDocument()
  })
  it('keeps the reviewed percentage trigger prices fixed when the market moves', async () => {
    const activeProps = { ...props, position, protection: { ...protection, status: 2 } }
    const view = render(<PerpsProtectionPanel {...activeProps} />)
    fireEvent.click(screen.getByRole('button', { name: 'Edit TP/SL' }))
    expect(screen.getByLabelText('Take profit (%)')).toHaveValue('100')
    fireEvent.change(screen.getByLabelText('Take profit (%)'), { target: { value: '20' } })
    fireEvent.click(screen.getByRole('button', { name: 'Review TP/SL' }))
    view.rerender(<PerpsProtectionPanel {...activeProps} rawMark={99_000_000n} />)
    expect(screen.getByText('1.0200')).toBeInTheDocument()
    fireEvent.click(screen.getByRole('button', { name: 'Confirm TP/SL' }))
    await waitFor(() => { expect(mocks.manage).toHaveBeenCalledWith({ action: 'replace', protectionId: 7n, params: { takeProfitTriggerPrice: 98_000_000n, stopLossTriggerPrice: 110_000_000n, closeLimits: relaxedProtectionCloseLimits() } }) })
  })
  it('uses the position basis for a 90% short loss and submits a stop before liquidation', async () => {
    const short = { ...position, direction: 'short' as const, side: 1, entryPrice: 99_500_000n, size: 10_000n * 10n ** 18n, marginAssets: 250_000_000n, liquidationPrice: 97_000_000n }
    render(<PerpsProtectionPanel {...props} protection={undefined} pendingOrders={0} position={short} rawMark={99_500_000n} />)
    fireEvent.click(screen.getByRole('button', { name: 'Add TP/SL' }))
    fireEvent.change(screen.getByLabelText('Stop loss (%)'), { target: { value: '90' } })
    expect(screen.getByLabelText('Stop loss (USDG)')).toHaveValue('1.0275')
    fireEvent.click(screen.getByRole('button', { name: 'Review TP/SL' }))
    expect(screen.getByText('-90% return on margin')).toBeVisible()
    fireEvent.click(screen.getByRole('button', { name: 'Confirm TP/SL' }))
    await waitFor(() => { expect(mocks.manage).toHaveBeenCalledWith({ action: 'create', protectionId: undefined, params: { takeProfitTriggerPrice: 0n, stopLossTriggerPrice: 97_250_000n, closeLimits: relaxedProtectionCloseLimits() } }) })
  })
  it('blocks review of a stop beyond liquidation', () => {
    render(<PerpsProtectionPanel {...props} protection={undefined} pendingOrders={0} position={{ ...position, liquidationPrice: 108_000_000n }} />)
    fireEvent.click(screen.getByRole('button', { name: 'Add TP/SL' }))
    fireEvent.change(screen.getByLabelText('Stop loss (%)'), { target: { value: '90' } })
    fireEvent.click(screen.getByRole('button', { name: 'Review TP/SL' }))
    expect(screen.getByRole('alert')).toHaveTextContent('liquidation price')
    expect(screen.queryByRole('button', { name: 'Confirm TP/SL' })).not.toBeInTheDocument()
  })
  it.each(['margin', 'liquidation'] as const)('blocks confirmation when %s changes invalidate the review', change => {
    const createProps = { ...props, protection: undefined, pendingOrders: 0, position: { ...position, liquidationPrice: 110_000_000n } }
    const view = render(<PerpsProtectionPanel {...createProps} />)
    fireEvent.click(screen.getByRole('button', { name: 'Add TP/SL' }))
    fireEvent.change(screen.getByLabelText('Stop loss (%)'), { target: { value: '90' } })
    fireEvent.click(screen.getByRole('button', { name: 'Review TP/SL' }))
    const changedPosition = change === 'margin' ? { ...createProps.position, marginAssets: 200_000n } : { ...createProps.position, liquidationPrice: 108_000_000n }
    view.rerender(<PerpsProtectionPanel {...createProps} position={changedPosition} />)
    expect(screen.getByRole('button', { name: 'Confirm TP/SL' })).toBeDisabled()
    expect(screen.getByRole('alert')).toHaveTextContent(change === 'margin' ? 'changed' : 'liquidation price')
    expect(mocks.manage).not.toHaveBeenCalled()
  })
  it('keeps invalid inputs editable and blocks review', () => {
    render(<PerpsProtectionPanel {...props} />)
    fireEvent.click(screen.getByRole('button', { name: 'Edit TP/SL' }))
    fireEvent.change(screen.getByLabelText('Take profit (USDG)'), { target: { value: '0.5' } })
    expect(screen.getByLabelText('Take profit (USDG)')).toHaveAttribute('aria-invalid', 'true')
    fireEvent.click(screen.getByRole('button', { name: 'Review TP/SL' }))
    expect(screen.getByRole('alert')).toHaveTextContent('Take profit must be above')
    expect(screen.queryByRole('button', { name: 'Confirm TP/SL' })).not.toBeInTheDocument()
    expect(mocks.manage).not.toHaveBeenCalled()
  })
  it('blocks creation if the execution reserve changes after review', () => {
    const createProps = { ...props, protection: undefined, position, pendingOrders: 0, availableFreeSettlementAssets: 1_000_000n }
    const view = render(<PerpsProtectionPanel {...createProps} />)
    fireEvent.click(screen.getByRole('button', { name: 'Add TP/SL' }))
    fireEvent.change(screen.getByLabelText('Stop loss (USDG)'), { target: { value: '0.9' } })
    fireEvent.click(screen.getByRole('button', { name: 'Review TP/SL' }))
    expect(screen.getByText(/from free margin/)).toHaveTextContent(/0\.4\s*USDG/)
    view.rerender(<PerpsProtectionPanel {...createProps} configuration={{ ...props.configuration, triggerBountyAssets: 300_000n }} />)
    expect(screen.getByRole('button', { name: 'Confirm TP/SL' })).toBeDisabled()
    expect(screen.getByRole('alert')).toHaveTextContent('changed')
    expect(mocks.manage).not.toHaveBeenCalled()
  })
  it('creates single-leg TP/SL only after explicit review and confirmation', async () => {
    render(<PerpsProtectionPanel {...props} protection={undefined} position={position} pendingOrders={0} />)
    fireEvent.click(screen.getByRole('button', { name: 'Add TP/SL' }))
    expect(screen.getByRole('button', { name: 'Review TP/SL' })).toBeDisabled()
    fireEvent.change(screen.getByLabelText('Stop loss (USDG)'), { target: { value: '0.9' } })
    fireEvent.click(screen.getByRole('button', { name: 'Review TP/SL' }))
    expect(screen.getByText('No take profit trigger')).toBeInTheDocument()
    expect(mocks.manage).not.toHaveBeenCalled()
    fireEvent.click(screen.getByRole('button', { name: 'Confirm TP/SL' }))
    await waitFor(() => { expect(mocks.manage).toHaveBeenCalledWith({ action: 'create', protectionId: undefined, params: { takeProfitTriggerPrice: 0n, stopLossTriggerPrice: 110_000_000n, closeLimits: relaxedProtectionCloseLimits() } }) })
    expect(screen.getByRole('heading', { name: 'Take profit & stop loss' })).toHaveFocus()
  })
  it.each([
    { available: 2_000n, shortfall: '0.398' },
    { available: 399_999n, shortfall: '0.000001' },
  ])('blocks creation and shows the exact $shortfall USDG funding shortfall', ({ available, shortfall }) => {
    render(<PerpsProtectionPanel {...props} protection={undefined} pendingOrders={0} availableFreeSettlementAssets={available} />)
    expect(screen.getByText('Execution reserve required').parentElement).toHaveTextContent(/0\.4\s*USDG/)
    expect(screen.getByRole('alert')).toHaveTextContent(`Deposit at least ${shortfall} USDG into your perps account`)
    expect(screen.getByRole('alert')).toHaveTextContent('Adding position margin does not fund this reserve')
    fireEvent.click(screen.getByRole('button', { name: 'Add TP/SL' }))
    fireEvent.change(screen.getByLabelText('Take profit (USDG)'), { target: { value: '1.1' } })
    expect(screen.getByRole('button', { name: 'Review TP/SL' })).toBeDisabled()
    fireEvent.click(screen.getByRole('button', { name: 'Review TP/SL' }))
    expect(screen.queryByRole('button', { name: 'Confirm TP/SL' })).not.toBeInTheDocument()
    expect(mocks.manage).not.toHaveBeenCalled()
  })
  it.each([undefined, 2_000n])('keeps the draft while unavailable or insufficient funds recover (%s)', async available => {
    const createProps = { ...props, protection: undefined, pendingOrders: 0 }
    const view = render(<PerpsProtectionPanel {...createProps} availableFreeSettlementAssets={available} />)
    fireEvent.click(screen.getByRole('button', { name: 'Add TP/SL' }))
    fireEvent.change(screen.getByLabelText('Take profit (USDG)'), { target: { value: '1.1' } })
    expect(screen.getByRole('button', { name: 'Review TP/SL' })).toBeDisabled()
    expect(screen.getByRole('alert')).toHaveTextContent(available === undefined ? 'Waiting for your available free margin' : 'Deposit at least 0.398 USDG')
    view.rerender(<PerpsProtectionPanel {...createProps} />)
    expect(screen.queryByRole('alert')).not.toBeInTheDocument()
    expect(screen.getByLabelText('Take profit (USDG)')).toHaveValue('1.1')
    expect(screen.getByRole('button', { name: 'Review TP/SL' })).toBeEnabled()
    fireEvent.click(screen.getByRole('button', { name: 'Review TP/SL' }))
    fireEvent.click(screen.getByRole('button', { name: 'Confirm TP/SL' }))
    await waitFor(() => expect(mocks.manage).toHaveBeenCalledWith({ action: 'create', protectionId: undefined, params: { takeProfitTriggerPrice: 90_000_000n, stopLossTriggerPrice: 0n, closeLimits: relaxedProtectionCloseLimits() } }))
  })
  it.each([undefined, 2_000n])('blocks confirmation when available funds become %s after review', available => {
    const createProps = { ...props, protection: undefined, pendingOrders: 0 }
    const view = render(<PerpsProtectionPanel {...createProps} />)
    fireEvent.click(screen.getByRole('button', { name: 'Add TP/SL' }))
    fireEvent.change(screen.getByLabelText('Take profit (USDG)'), { target: { value: '1.1' } })
    fireEvent.click(screen.getByRole('button', { name: 'Review TP/SL' }))
    view.rerender(<PerpsProtectionPanel {...createProps} availableFreeSettlementAssets={available} />)
    expect(screen.getByRole('button', { name: 'Confirm TP/SL' })).toBeDisabled()
    expect(screen.getByRole('alert')).toHaveTextContent(available === undefined ? 'Waiting for your available free margin' : 'Deposit at least 0.398 USDG')
    fireEvent.click(screen.getByRole('button', { name: 'Confirm TP/SL' }))
    expect(mocks.manage).not.toHaveBeenCalled()
    view.rerender(<PerpsProtectionPanel {...createProps} />)
    expect(screen.getByRole('button', { name: 'Confirm TP/SL' })).toBeEnabled()
  })
  it.each([undefined, 0n])('allows editing already funded TP/SL with %s free margin', async available => {
    render(<PerpsProtectionPanel {...props} availableFreeSettlementAssets={available} />)
    fireEvent.click(screen.getByRole('button', { name: 'Edit TP/SL' }))
    fireEvent.click(screen.getByRole('button', { name: 'Review TP/SL' }))
    expect(screen.getByText(/already reserved/)).toBeVisible()
    expect(screen.queryByRole('alert')).not.toBeInTheDocument()
    fireEvent.click(screen.getByRole('button', { name: 'Confirm TP/SL' }))
    await waitFor(() => expect(mocks.manage).toHaveBeenCalledWith({ action: 'replace', protectionId: 7n, params: { takeProfitTriggerPrice: 90_000_000n, stopLossTriggerPrice: 110_000_000n, closeLimits: relaxedProtectionCloseLimits() } }))
  })
  it('shows confirmation failure without losing the reviewed prices', async () => {
    mocks.manage.mockRejectedValue(new Error('Wallet request rejected'))
    render(<PerpsProtectionPanel {...props} />)
    fireEvent.click(screen.getByRole('button', { name: 'Edit TP/SL' }))
    fireEvent.click(screen.getByRole('button', { name: 'Review TP/SL' }))
    fireEvent.click(screen.getByRole('button', { name: 'Confirm TP/SL' }))
    await waitFor(() => { expect(screen.getByRole('alert')).toHaveTextContent('Wallet request rejected') })
    expect(screen.getByText('1.1000')).toBeInTheDocument()
    expect(screen.getByRole('button', { name: 'Back to edit' })).toBeEnabled()
  })
  it('blocks a reviewed stop loss after risk data becomes unavailable but still allows cancellation', () => {
    const { rerender } = render(<PerpsProtectionPanel {...props} />)
    fireEvent.click(screen.getByRole('button', { name: 'Edit TP/SL' }))
    fireEvent.click(screen.getByRole('button', { name: 'Review TP/SL' }))
    rerender(<PerpsProtectionPanel {...props} position={{ ...position, riskStatus: 'unavailable', liquidationPrice: undefined, liquidationThreshold: { status: 'unavailable' } }} />)
    expect(screen.getByRole('alert')).toHaveTextContent('Waiting for current account risk data')
    expect(screen.getByRole('button', { name: 'Confirm TP/SL' })).toBeDisabled()
    expect(mocks.manage).not.toHaveBeenCalled()
  })
  it('keeps cancellation available when the risk snapshot is missing', async () => {
    render(<PerpsProtectionPanel {...props} position={undefined} availableFreeSettlementAssets={undefined} />)
    fireEvent.click(screen.getByRole('button', { name: 'Remove TP/SL' }))
    fireEvent.click(screen.getByRole('button', { name: 'Confirm removal' }))
    await waitFor(() => expect(mocks.manage).toHaveBeenCalledWith({ action: 'cancel', protectionId: 7n }))
  })
  it('opens directly into Set your TP/SL when requested and formats available free margin', () => {
    render(<PerpsProtectionPanel {...props} protection={undefined} pendingOrders={0} availableFreeSettlementAssets={18_746_941_768n} initialOpenEdit />)
    expect(screen.getByRole('heading', { name: 'Set your TP/SL' })).toBeVisible()
    expect(screen.getByText('18 746.94')).toBeVisible()
  })
  it('does not flash the state-changed alert while removal is actively settling', async () => {
    let finishRemoval!: () => void
    mocks.manage.mockReturnValue(new Promise<void>(resolve => { finishRemoval = resolve }))
    const { rerender } = render(<PerpsProtectionPanel {...props} />)
    fireEvent.click(screen.getByRole('button', { name: 'Remove TP/SL' }))
    fireEvent.click(screen.getByRole('button', { name: 'Confirm removal' }))
    rerender(<PerpsProtectionPanel {...props} protection={undefined} />)
    expect(screen.queryByText(/Your account, position, or TP\/SL changed/)).not.toBeInTheDocument()
    finishRemoval()
    await waitFor(() => expect(screen.getByText(/TP\/SL removed/)).toBeVisible())
  })

})
