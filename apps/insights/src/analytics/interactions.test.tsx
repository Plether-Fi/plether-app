import { fireEvent, render, screen, within } from '@testing-library/react'
import { MemoryRouter } from 'react-router-dom'
import { beforeEach, describe, expect, it, vi } from 'vitest'
import { GlobalSearch } from '../components/GlobalSearch'
import { SlidingGroup } from '../components/SlidingGroup'
import { WalletSearch } from '../components/WalletSearch'
import { trackInteraction } from './client'
import { isInteraction } from './interactionTypes'
import { installInteractions } from './interactions'

vi.mock('./client', () => ({ trackInteraction: vi.fn() }))
const track = vi.mocked(trackInteraction)

describe('Insights interactions', () => {
  let stop: () => void
  beforeEach(() => {
    track.mockClear()
    stop = installInteractions()
    return stop
  })

  it('only admits valid category pairs, including for unexpected DOM properties', () => {
    expect(isInteraction('search', 'global_contract')).toBe(true)
    expect(isInteraction('expand', 'global_contract')).toBe(false)
    expect(isInteraction('__proto__', 'global_contract')).toBe(false)
    expect(isInteraction('share', 'copy_link?private')).toBe(false)
  })

  it('records only the destination category of submitted searches', () => {
    render(<MemoryRouter><main><GlobalSearch /><WalletSearch /></main></MemoryRouter>)
    const [global, wallet] = screen.getAllByRole('search')
    const submit = (form: HTMLElement, value: string) => {
      fireEvent.change(within(form).getByRole('searchbox'), { target: { value } })
      fireEvent.submit(form)
    }
    const address = '0x' + 'a'.repeat(40)
    const hash = '0x' + 'b'.repeat(64)
    submit(global, ' ')
    submit(wallet, 'incomplete')
    expect(track).not.toHaveBeenCalled()
    submit(global, '@private')
    submit(global, address)
    submit(global, hash)
    submit(wallet, address)
    submit(wallet, hash)
    expect(track.mock.calls).toEqual([
      ['search', 'global_divisions'], ['search', 'global_wallet'], ['search', 'global_transaction'],
      ['search', 'wallet_address'], ['search', 'wallet_transaction'],
    ])
  })

  it('ignores selected tabs, disabled controls, closing actions and arbitrary labels', () => {
    render(
      <main>
        <SlidingGroup role="tablist">
          <button role="tab" aria-selected="true">Active</button>
          <button role="tab" aria-selected="false" data-insights-tab="contract_read"><span>Read</span></button>
          <button role="tab" aria-selected="false" data-insights-tab="wallet_private">Invalid</button>
          <button role="tab" aria-selected="false" disabled>Disabled</button>
        </SlidingGroup>
        <button aria-expanded="false" data-insights-expand="contract_method">Private method</button>
        <button aria-expanded="true">Close</button>
        <details><summary>Open</summary></details>
        <details open><summary>Collapse</summary></details>
      </main>,
    )
    for (const label of ['Active', 'Read', 'Invalid', 'Disabled', 'Private method', 'Close', 'Open', 'Collapse']) {
      fireEvent.click(screen.getByText(label))
    }
    expect(track.mock.calls).toEqual([
      ['tab', 'contract_read'], ['expand', 'contract_method'], ['expand', 'details'],
    ])
  })

  it('captures committed changes once without reading field values, then removes listeners', () => {
    render(
      <main>
        <input type="search" />
        <select data-insights-filter="tier"><option value="sensitive">Private label</option></select>
        <SlidingGroup role="group" data-insights-filter="trade_tape">
          <button aria-pressed="false">Close trades</button>
          <button aria-pressed="true">Open trades</button>
        </SlidingGroup>
      </main>,
    )
    fireEvent.input(screen.getByRole('searchbox'), { target: { value: 'typing' } })
    expect(track).not.toHaveBeenCalled()
    fireEvent.change(screen.getByRole('searchbox'), { target: { value: '@private' } })
    fireEvent.change(screen.getByRole('combobox'))
    fireEvent.click(screen.getByText('Close trades'))
    fireEvent.click(screen.getByText('Open trades'))
    expect(track.mock.calls).toEqual([
      ['search', 'list_search'], ['filter', 'tier'], ['filter', 'trade_tape'],
    ])
    stop()
    track.mockClear()
    fireEvent.change(screen.getByRole('combobox'))
    fireEvent.click(screen.getByText('Close trades'))
    expect(track).not.toHaveBeenCalled()
  })
})
