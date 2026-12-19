import { useState } from 'react'
import { fireEvent, render, screen } from '@testing-library/react'
import { describe, expect, it } from 'vitest'
import { ProtectionInputs } from '../ProtectionInputs'
import { EMPTY_PROTECTION_DRAFT, protectionParamsFromInputs, type ProtectionPositionBasis } from '../../contracts/positionProtection'

const basis = { entryPrice: 100_000_000n, size: 1_000n * 10n ** 18n, marginAssets: 100_000_000n }
function Harness({ direction = 'long', rawMark = 100_000_000n, position = basis, liquidationPrice }: { direction?: 'long' | 'short'; rawMark?: bigint; position?: ProtectionPositionBasis | null; liquidationPrice?: bigint }) {
  const [value, onChange] = useState(EMPTY_PROTECTION_DRAFT)
  const context = { direction, rawMark, cap: 200_000_000n, position: position ?? undefined, liquidationPrice }
  let result = ''
  try { result = JSON.stringify(protectionParamsFromInputs({ ...value, ...context }), (_, item: unknown) => typeof item === 'bigint' ? item.toString() : item) } catch { /* Incomplete input */ }
  return <><ProtectionInputs value={value} onChange={onChange} {...context} /><output data-testid="params">{result}</output></>
}

describe('ProtectionInputs paired fields', () => {
  it('shows the trigger explanation only in the info tooltip', () => {
    render(<Harness />)
    expect(screen.queryByText(/Set either trigger or both/)).not.toBeInTheDocument()
    fireEvent.focus(screen.getByLabelText('How take profit and stop loss work'))
    expect(screen.getByRole('tooltip')).toHaveTextContent('Set either trigger or both')
    expect(screen.getByRole('tooltip')).toHaveTextContent('gross PnL from entry divided by position margin')
  })
  it.each(['long', 'short'] as const)('calculates both ways for %s without altering the other trigger', direction => {
    render(<Harness direction={direction} />)
    expect(screen.queryByRole('group', { name: 'TP/SL input type' })).not.toBeInTheDocument()
    const tp = direction === 'long' ? '1.12345678' : '0.87654322'
    fireEvent.change(screen.getByLabelText('Take profit (USDG)'), { target: { value: tp } })
    expect(screen.getByLabelText('Take profit (%)')).toHaveValue('123.4567')
    fireEvent.change(screen.getByLabelText('Stop loss (%)'), { target: { value: '5' } })
    expect(screen.getByLabelText('Stop loss (USDG)')).toHaveValue(direction === 'long' ? '0.995' : '1.005')
    expect(screen.getByLabelText('Take profit (USDG)')).toHaveValue(tp)
    expect(screen.getByTestId('params')).toHaveTextContent(direction === 'long' ? '87654322' : '112345678')
    fireEvent.change(screen.getByLabelText('Take profit (%)'), { target: { value: '20' } })
    expect(screen.getByLabelText('Take profit (USDG)')).toHaveValue(direction === 'long' ? '1.02' : '0.98')
    fireEvent.change(screen.getByLabelText('Stop loss (USDG)'), { target: { value: '' } })
    expect(screen.getByLabelText('Stop loss (%)')).toHaveValue('')
  })

  it('keeps invalid input editable without displaying a stale calculation', () => {
    render(<Harness />)
    fireEvent.change(screen.getByLabelText('Take profit (%)'), { target: { value: '10' } })
    expect(screen.getByLabelText('Take profit (USDG)')).toHaveValue('1.01')
    fireEvent.change(screen.getByLabelText('Take profit (%)'), { target: { value: 'abc' } })
    expect(screen.getByLabelText('Take profit (%)')).toHaveValue('abc')
    expect(screen.getByLabelText('Take profit (USDG)')).toHaveValue('')
    expect(screen.getByLabelText('Take profit (%)')).toHaveAttribute('aria-invalid', 'true')
  })

  it('keeps both fields editable and calculates the entered percentage when the market loads', () => {
    const view = render(<Harness rawMark={0n} />)
    expect(screen.getByLabelText('Take profit (%)')).toBeEnabled()
    expect(screen.getByLabelText('Take profit (USDG)')).toBeEnabled()
    expect(screen.getByLabelText('Take profit (USDG)')).toHaveAttribute('placeholder', 'Price')
    expect(screen.getByLabelText('Stop loss (USDG)')).toHaveAttribute('placeholder', 'Price')
    expect(screen.getByLabelText('Take profit (%)')).toHaveAttribute('placeholder', 'Gain')
    expect(screen.getByLabelText('Stop loss (%)')).toHaveAttribute('placeholder', 'Loss')
    expect(screen.getByLabelText('Stop loss (%)')).toBeEnabled()
    expect(screen.getByLabelText('Stop loss (USDG)')).toBeEnabled()
    fireEvent.change(screen.getByLabelText('Take profit (%)'), { target: { value: '10' } })
    expect(screen.getByLabelText('Take profit (%)')).toHaveValue('10')
    expect(screen.getByLabelText('Take profit (USDG)')).toHaveValue('')
    expect(screen.getByText(/Waiting for the current price/)).toBeVisible()
    view.rerender(<Harness rawMark={100_000_000n} />)
    expect(screen.getByLabelText('Take profit (%)')).toHaveValue('10')
    expect(screen.getByLabelText('Take profit (USDG)')).toHaveValue('1.01')
  })
  it('waits for position data instead of interpreting a loss as market movement', () => {
    const view = render(<Harness position={null} />)
    fireEvent.change(screen.getByLabelText('Stop loss (%)'), { target: { value: '90' } })
    expect(screen.getByLabelText('Stop loss (USDG)')).toHaveValue('')
    expect(screen.getByLabelText('Stop loss (%)')).toHaveValue('90')
    view.rerender(<Harness />)
    expect(screen.getByLabelText('Stop loss (USDG)')).toHaveValue('0.91')
  })
  it('shows liquidation and flags an unreachable stop without discarding the input', () => {
    render(<Harness direction="short" liquidationPrice={97_000_000n} />)
    expect(screen.getByText('Liquidation price')).toHaveTextContent('1.0300')
    fireEvent.change(screen.getByLabelText('Stop loss (%)'), { target: { value: '90' } })
    expect(screen.getByLabelText('Stop loss (%)')).toHaveValue('90')
    expect(screen.getByLabelText('Stop loss (%)')).toHaveAttribute('aria-invalid', 'true')
    expect(screen.getByText(/Liquidation would occur before this stop loss/)).toBeVisible()
  })

  it('formats values of 1000 or more when unfocused and unformats while focused', () => {
    render(<Harness />)
    const tpPercent = screen.getByLabelText('Take profit (%)')
    fireEvent.focus(tpPercent)
    fireEvent.change(tpPercent, { target: { value: '1000' } })
    expect(tpPercent).toHaveValue('1000')
    fireEvent.blur(tpPercent)
    expect(tpPercent).toHaveValue('1,000')
    fireEvent.focus(tpPercent)
    expect(tpPercent).toHaveValue('1000')
  })
})
