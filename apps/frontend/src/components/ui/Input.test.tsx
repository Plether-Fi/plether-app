import { useState } from 'react'
import { fireEvent, render, screen } from '@testing-library/react'
import { describe, expect, it, vi } from 'vitest'
import { Input } from './Input'

describe('Input quantity formatting', () => {
  it('formats entered values when unfocused and unformats while focused', () => {
    const onFocus = vi.fn()
    const onBlur = vi.fn()

    function ControlledQuantityInput() {
      const [value, setValue] = useState('1000')
      return (
        <Input
          label="Quantity"
          formatQuantity
          value={value}
          onFocus={onFocus}
          onBlur={onBlur}
          onChange={(event) => {
            setValue(event.target.value)
          }}
        />
      )
    }

    render(<ControlledQuantityInput />)
    const input = screen.getByLabelText('Quantity')

    expect(input).toHaveValue('1,000')
    expect(input).toHaveAttribute('inputmode', 'decimal')

    fireEvent.focus(input)
    expect(onFocus).toHaveBeenCalledTimes(1)
    expect(input).toHaveValue('1000')

    fireEvent.change(input, { target: { value: '1234567.89' } })
    expect(input).toHaveValue('1234567.89')

    fireEvent.blur(input)
    expect(onBlur).toHaveBeenCalledTimes(1)
    expect(input).toHaveValue('1,234,567.89')
  })

  it('formats the value immediately if disabled while focused', () => {
    const { rerender } = render(
      <Input label="Quantity" formatQuantity value="25000" onChange={() => undefined} />
    )
    const input = screen.getByLabelText('Quantity')

    fireEvent.focus(input)
    expect(input).toHaveValue('25000')

    rerender(
      <Input label="Quantity" formatQuantity disabled value="25000" onChange={() => undefined} />
    )
    expect(input).toHaveValue('25,000')
  })

  it('does not format values unless formatQuantity is enabled', () => {
    render(<Input label="Plain text" value="1000" onChange={() => undefined} />)
    expect(screen.getByLabelText('Plain text')).toHaveValue('1000')
  })
})
