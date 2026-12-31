import { render, screen } from '@testing-library/react'
import { describe, expect, it } from 'vitest'
import { MemoryRouter } from 'react-router-dom'
import { LocaleProvider } from '../i18n/LocaleProvider'
import { rebate, waiver } from '../test/receiptEconomics'
import type { TradeExecution, WalletActivity } from '../api/types'
import { TradeBreakdownDetails, TradeFee, TradeVpi } from './TradeBreakdown'

function item(execution?: TradeExecution): WalletActivity {
  return { id: 'trade', type: 'Close', occurredAt: '', market: 'PLXY', side: 'long', size: null, sizeDelta: null,
    price: null, pnl: null, executionFee: '0', vpi: '0', txHash: null, execution }
}
describe('trade breakdown details', () => {
  it('shows exact amounts without a precision toggle', () => {
    const { container } = render(<TradeBreakdownDetails item={item(rebate.execution as TradeExecution)} />)
    expect(screen.queryByRole('checkbox')).not.toBeInTheDocument()
    const feeRow = screen.getByText('Protocol fee assessed').parentElement!
    expect(feeRow).toHaveTextContent('−866.453105 USDG')
    expect(container.textContent).toContain('+5,474.976305 USDG')
    expect(container.textContent).toContain('Net rebate paid: 889.031888 USDG')
    expect(screen.getByLabelText('Execution reconciliation waterfall')).toBeInTheDocument()
    expect(screen.getByText('Account change bridge')).toBeInTheDocument()
  })
  it('shows a confirmed fee waiver and effective fee without double counting', () => {
    const { container } = render(<TradeBreakdownDetails item={item(waiver.execution as TradeExecution)} />)
    expect(screen.getByText('Fee waived')).toBeInTheDocument()
    expect(container.textContent).toContain('−7,200.207038 USDG')
    expect(screen.getByText(/Fee after waiver: 222.311115 USDG/)).toBeInTheDocument()
  })
  it('separates German directional P&L, gross rebates, fees and the actual account change', async () => {
    const details = (execution: TradeExecution) => (
      <MemoryRouter initialEntries={['/tx/0xaaa']}>
        <LocaleProvider initial="de-DE">
          <TradeBreakdownDetails item={item(execution)} />
        </LocaleProvider>
      </MemoryRouter>
    )
    const { rerender } = render(details(rebate.execution as TradeExecution))
    const row = (label: string) => screen.getByText(label, { selector: 'dt' }).parentElement
    await screen.findByText('Tatsächliche Kontoänderung')
    expect(row('Realisierte Richtungs-GuV')).toHaveTextContent('+4.586,170150 USDG')
    expect(row('VPI-Erstattung brutto')).toHaveTextContent('+1.755,484993 USDG')
    expect(row('Berechnete Protokollgebühr')).toHaveTextContent('−866,453105 USDG')
    expect(row('Tatsächliche Kontoänderung')).toHaveTextContent('+5.474,976305 USDG')
    expect(screen.getByText(/Ausgezahlte Nettoerstattung/)).toHaveTextContent(/889,031888 USDG.*bereits enthalten/)
    expect(screen.getByText(/Freigegebene Positionsmargin/)).toHaveTextContent('kein zusätzlicher Gewinn')

    rerender(details(waiver.execution as TradeExecution))
    expect(row('VPI-Belastung brutto')).toHaveTextContent('−6.708,298582 USDG')
    expect(row('Erlassene Gebühr')).toHaveTextContent('+882,780318 USDG')
    expect(row('Tatsächliche Kontoänderung')).toHaveTextContent('−7.200,207038 USDG')
    expect(screen.queryByText(/Ausgezahlte Nettoerstattung/)).not.toBeInTheDocument()
  })
  it('never falls back to the ambiguous zero legacy fee', () => {
    const trade = item()
    render(<><span data-testid="fee"><TradeFee item={trade} /></span><span data-testid="vpi"><TradeVpi item={trade} /></span><TradeBreakdownDetails item={trade} /></>)
    expect(screen.getByTestId('fee')).toHaveTextContent('—')
    expect(screen.getByTestId('vpi')).toHaveTextContent('—')
    expect(screen.getByText(/Breakdown unavailable/)).toBeInTheDocument()
    expect(screen.queryByText('0.00 USDG')).not.toBeInTheDocument()
  })
})
