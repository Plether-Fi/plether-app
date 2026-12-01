import { fireEvent, render, screen, within } from '@testing-library/react'
import { describe, expect, it } from 'vitest'
import { rebate } from '../test/receiptEconomics'
import type { TradeExecution, WalletActivity } from '../api/types'
import { PositionBreakdown } from './PositionBreakdown'

function item(
  execution: TradeExecution | null = rebate.execution as TradeExecution,
  oracleUpdateId: string | null = '2068030',
): WalletActivity {
  return { id: 'close', type: 'Close', occurredAt: '2026-09-15T02:27:59Z', market: 'DXY', side: 'long',
    size: '2166132764800', sizeDelta: '2194400000000000000000000', price: '1.01315', oracleUpdateId,
    pnl: '4586170150', executionFee: '0', vpi: '-1755484993', txHash: rebate.receipt.transactionHash, execution }
}

describe('position breakdown', () => {
  it('uses the same dialog for opens and increases, with execution costs and the resulting position', () => {
    const execution = structuredClone(rebate.execution) as TradeExecution
    execution.settlements = []
    Object.assign(execution.receipt, {
      realizedPnlAssets: '0', executionFeeAssets: '1000000', vpiAssets: '2000000', carryAssets: '0',
      preSettlementBalanceAssets: '100000000', postSettlementBalanceAssets: '96800000',
      postPositionSize: '10000000000000000000', postPositionMarginAssets: '50000000',
    })
    render(<PositionBreakdown item={{ ...item(execution), type: 'Open', pnl: null }} />)
    fireEvent.click(screen.getByRole('button', { name: 'View breakdown' }))
    const dialog = screen.getByRole('dialog', { name: 'Position breakdown' })
    expect(within(dialog).getByText('Open / increase')).toBeInTheDocument()
    expect(within(dialog).getByText('Quantity added')).toBeInTheDocument()
    expect(within(dialog).getByText('10.000000 plDXY')).toBeInTheDocument()
    expect(within(dialog).getByText('50.000000 USDG')).toBeInTheDocument()
    expect(dialog.textContent).toContain('−3.200000 USDG')
    expect(within(dialog).queryByText('Directional realized P&L')).not.toBeInTheDocument()
    expect(within(dialog).queryByText('Quantity closed')).not.toBeInTheDocument()
    expect(within(dialog).queryByRole('checkbox')).not.toBeInTheDocument()
  })

  it('opens a named dialog with execution context and exact receipt reconciliation', () => {
    render(<PositionBreakdown item={item()} />)
    expect(screen.queryByRole('dialog')).not.toBeInTheDocument()
    fireEvent.click(screen.getByRole('button', { name: 'View breakdown' }))
    const dialog = screen.getByRole('dialog', { name: 'Position breakdown' })
    expect(within(dialog).getByText('Fully closed')).toBeInTheDocument()
    expect(within(dialog).getByText('2,194,400.000000 plDXY')).toBeInTheDocument()
    expect(within(dialog).getByText('2,166,132.764800 USDG')).toBeInTheDocument()
    expect(dialog.textContent).toContain('−866.453105 USDG')
    expect(dialog.textContent).toContain('+5,474.976305 USDG')
    const links = within(dialog).getAllByRole('link')
    expect(links.some((link) => link.getAttribute('href') === '/oracle/updates/2068030')).toBe(true)
    expect(links.some((link) => link.getAttribute('href') === '/oracle/updates/latest')).toBe(false)
    expect(
      links.some(
        (link) =>
          link.getAttribute('href') ===
          `https://sepolia.arbiscan.io/tx/${rebate.receipt.transactionHash}`,
      ),
    ).toBe(true)
    expect(within(dialog).queryByRole('checkbox')).not.toBeInTheDocument()
    fireEvent.click(within(dialog).getByRole('button', { name: 'Close position breakdown' }))
    expect(screen.queryByRole('dialog')).not.toBeInTheDocument()
  })

  it('distinguishes a partial close and shows the remaining position without adding its margin to profit', () => {
    const execution = structuredClone(rebate.execution) as TradeExecution
    execution.receipt.postPositionSize = '100000000000000000000'
    execution.receipt.postPositionMarginAssets = '123456789'
    render(<PositionBreakdown item={item(execution)} />)
    fireEvent.click(screen.getByRole('button', { name: 'View breakdown' }))
    expect(screen.getByText('Partially closed')).toBeInTheDocument()
    expect(screen.getByText('100.000000 plDXY')).toBeInTheDocument()
    expect(screen.getByText('123.456789 USDG')).toBeInTheDocument()
    expect(screen.getByRole('dialog').textContent).toContain('+5,474.976305 USDG')
  })

  it('does not mistake missing evidence for a fully closed position or zero costs', () => {
    render(<PositionBreakdown item={item(null)} />)
    fireEvent.click(screen.getByRole('button', { name: 'View breakdown' }))
    expect(screen.getByText(/Breakdown unavailable/)).toBeInTheDocument()
    expect(screen.queryByText('Fully closed')).not.toBeInTheDocument()
    expect(screen.queryByText('0.000000 USDG')).not.toBeInTheDocument()
  })

  it('renders plain price text without linking to /latest when oracleUpdateId is unavailable', () => {
    render(<PositionBreakdown item={item(rebate.execution as TradeExecution, null)} />)
    fireEvent.click(screen.getByRole('button', { name: 'View breakdown' }))
    const dialog = screen.getByRole('dialog', { name: 'Position breakdown' })
    const links = within(dialog).getAllByRole('link')
    expect(links.some((link) => link.getAttribute('href')?.startsWith('/oracle/updates/'))).toBe(false)
    expect(within(dialog).getByText('1.01315')).toBeInTheDocument()
  })

  it('closes when clicking outside the modal content on the backdrop', () => {
    render(<PositionBreakdown item={item()} />)
    fireEvent.click(screen.getByRole('button', { name: 'View breakdown' }))
    const dialog = screen.getByRole('dialog', { name: 'Position breakdown' })
    fireEvent.click(within(dialog).getByText('Position breakdown'))
    expect(screen.getByRole('dialog', { name: 'Position breakdown' })).toBeInTheDocument()
    fireEvent.click(dialog)
    expect(screen.queryByRole('dialog', { name: 'Position breakdown' })).not.toBeInTheDocument()
  })
})
