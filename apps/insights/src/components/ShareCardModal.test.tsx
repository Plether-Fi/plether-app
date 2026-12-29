import { QueryClient, QueryClientProvider } from '@tanstack/react-query'
import { fireEvent, render, screen, waitFor, within } from '@testing-library/react'
import { afterEach, describe, expect, it, vi } from 'vitest'
import { ORANGE, PLUM } from '../share/frame'
import { returnOnlyCard } from '../share/receipts'
import type { ShareCardStyle } from '../share/style'
import type { PositionShareCardData, TradeShareCardData } from '../share/types'
import { cardText, shareCardFilename, shareCardUrl } from '../utils/shareCard'
import { RegistrationWalletContext } from '../wallet/context'
import { ShareCardModal, type ShareCardOption } from './ShareCardModal'

vi.mock('../utils/shareCard', async importOriginal => ({
  ...await importOriginal<typeof import('../utils/shareCard')>(),
  renderShareCardPng: vi.fn(async (svg: string) => new Blob([svg], { type: 'image/png' })),
}))

const account = '0x' + 'a'.repeat(40)
const networkName = 'Arbitrum Sepolia'
const observedAt = '2026-12-01T22:04:00Z'
const trader = { networkName, traderLabel: '@alice_fx', account }
const position: PositionShareCardData = {
  ...trader, kind: 'position', positionId: 'pos:12', market: 'PLXY-PERP', side: 'long', observedAt,
  marginAssets: '200000000', unrealizedPnlAssets: '50000000', liquidatable: false,
}
const cards: ShareCardOption[] = [
  { id: 'account', label: 'Overview', data: { ...trader, kind: 'account', observedAt, realizedPnlAssets: '50000000' } },
  { id: 'position', label: 'Open position', data: position },
  { id: 'private', label: 'Return only', data: returnOnlyCard(position)! },
]

function closeOption(logIndex: string): ShareCardOption {
  const data: TradeShareCardData = {
    ...trader, kind: 'trade', action: 'Reduced', market: 'PLXY-PERP', side: 'short',
    occurredAt: observedAt, realizedPnlAssets: '-1000', notionalAssets: '200000000',
    txHash: '0x' + 'b'.repeat(64), logIndex,
  }
  return { id: 'close-' + logIndex, label: 'Close receipt', data }
}

function button(name: string) {
  return screen.getByRole('button', { name })
}

function tab(name: string) {
  return screen.getByRole('tab', { name })
}

async function open() {
  const trigger = button('Share card')
  trigger.focus()
  fireEvent.click(trigger)
  const dialog = await screen.findByRole('dialog', { name: 'Share card' })
  await waitFor(() => { expect(dialog).toHaveFocus() })
  return trigger
}

function expectSelection(option: ShareCardOption, style?: ShareCardStyle) {
  const caption = cardText(option.data)
  expect(screen.getByAltText(caption)).toBeVisible()
  expect(screen.getByText(caption)).toBeVisible()
  const link = screen.getByRole('link', { name: /Post link on X/ }) as HTMLAnchorElement
  const params = new URL(link.href).searchParams
  expect(params.get('text')).toBe(caption)
  expect(params.get('url')).toBe(shareCardUrl(option.data, window.location.origin, style))
}

afterEach(() => {
  vi.unstubAllGlobals()
})

describe('ShareCardModal', () => {
  it('defaults to Orange and keeps the selected style across content changes, copies and native sharing', async () => {
    const share = vi.fn().mockResolvedValue(undefined)
    const writeText = vi.fn().mockResolvedValue(undefined)
    vi.stubGlobal('navigator', { clipboard: { writeText }, share, canShare: () => true })
    render(<ShareCardModal cards={cards} />)
    await open()
    const styles = within(screen.getByRole('group', { name: 'Card style' })).getAllByRole('button')
    expect(styles).toEqual([button('Orange'), button('Plum')])
    for (const control of styles) expect(control).toHaveClass('min-h-touch')
    expect(button('Orange')).toHaveAttribute('aria-pressed', 'true')
    const preview = () => decodeURIComponent(screen.getByRole('img').getAttribute('src')!)
    expect(preview()).toContain(`<rect width="1200" height="630" fill="${ORANGE}"`)
    fireEvent.keyDown(button('Orange'), { key: 'ArrowRight' })
    expect(button('Plum')).toHaveFocus()
    fireEvent.click(tab('Open position'))
    expect(button('Plum')).toHaveAttribute('aria-pressed', 'true')
    expect(preview()).toContain(`<rect width="1200" height="630" fill="${PLUM}"`)
    expectSelection(cards[1], 'plum')
    fireEvent.click(button('Copy link'))
    expect(await screen.findByText('Link copied')).toBeVisible()
    expect(writeText).toHaveBeenCalledWith(window.location.origin + '/wallets/' + account + '?card=position&position=pos%3A12&style=plum')
    fireEvent.click(await screen.findByRole('button', { name: 'Share image' }))
    await waitFor(() => { expect(button('Close')).toBeEnabled() })
    const file = (share.mock.calls[0][0] as ShareData).files![0]
    expect(file.name).toBe(shareCardFilename(position, 'plum'))
    expect(preview()).toContain(await file.text())
    fireEvent.click(button('Close'))
    await open()
    expect(button('Orange')).toHaveAttribute('aria-pressed', 'true')
    expectSelection(cards[0])
  })

  it('reopens Plum from a single-card link and removes the style when switching to Orange', async () => {
    const original = window.location.href
    try {
      window.history.replaceState(null, '', '?style=plum')
      render(<ShareCardModal cards={[cards[0]]} />)
      await open()
      expect(button('Plum')).toHaveAttribute('aria-pressed', 'true')
      expectSelection(cards[0], 'plum')
      fireEvent.click(button('Orange'))
      expectSelection(cards[0])
    } finally {
      window.history.replaceState(null, '', original)
    }
  })

  it('freezes the selected snapshot at open and uses fresh options after closing', async () => {
    const { rerender } = render(<ShareCardModal cards={cards} initialCardId="position" />)
    const trigger = await open()
    expectSelection(cards[1])
    rerender(<ShareCardModal cards={[cards[0]]} />)
    expectSelection(cards[1])
    fireEvent.keyDown(document, { key: 'Escape' })
    expect(trigger).toHaveFocus()
    await open()
    expectSelection(cards[0])
    expect(screen.queryByRole('tablist')).toBeNull()
    fireEvent.click(button('Close'))
    expect(screen.queryByRole('dialog')).toBeNull()
    expect(trigger).toHaveFocus()
  })

  it('uses the same preview, caption, URL and 44px touch treatment with keyboard navigation', async () => {
    const writeText = vi.fn().mockResolvedValue(undefined)
    vi.stubGlobal('navigator', { clipboard: { writeText } })
    render(<ShareCardModal cards={cards} />)
    await open()
    for (const control of [...screen.getAllByRole('tab'), button('Download PNG'), button('Copy image'),
      button('Copy link'), button('Close')]) expect(control).toHaveClass('min-h-touch')
    expectSelection(cards[0])
    expect(screen.getByText(/Links follow live data/)).toBeVisible()
    fireEvent.keyDown(tab('Overview'), { key: 'ArrowRight' })
    expect(tab('Open position')).toHaveFocus()
    expectSelection(cards[1])
    fireEvent.click(button('Copy link'))
    expect(await screen.findByText('Link copied')).toBeVisible()
    expect(writeText).toHaveBeenCalledWith(window.location.origin + '/wallets/' + account + '?card=position&position=pos%3A12')
    fireEvent.keyDown(tab('Open position'), { key: 'End' })
    expect(tab('Return only')).toHaveFocus()
    expect(screen.queryByText('Link copied')).toBeNull()
    fireEvent.keyDown(tab('Return only'), { key: 'ArrowRight' })
    expect(tab('Overview')).toHaveFocus()
    fireEvent.click(screen.getByRole('img'))
    expect(screen.getByRole('dialog')).toBeVisible()
    fireEvent.click(document.body.querySelector('[data-modal-backdrop="true"]')!)
    expect(screen.queryByRole('dialog')).toBeNull()
  })

  it('keeps individual fills in one tab and remembers the chosen log when switching away and back', async () => {
    const first = closeOption('14')
    const second = closeOption('25')
    render(<ShareCardModal cards={[...cards, first, second]} initialCardId={first.id} />)
    await open()
    expect(screen.getAllByRole('tab')).toHaveLength(4)
    expectSelection(first)
    const select = screen.getByRole('combobox', { name: 'Close receipt' })
    expect(select).toHaveClass('min-h-touch')
    expect(screen.getByRole('option', { name: /Log 25/ })).toHaveTextContent('−0.001 USDG')
    tab('Close receipt').focus()
    fireEvent.change(select, { target: { value: second.id } })
    expect(tab('Close receipt')).toHaveFocus()
    expectSelection(second)
    fireEvent.click(tab('Overview'))
    fireEvent.click(tab('Close receipt'))
    expectSelection(second)
    expect(screen.getByRole('combobox')).toHaveValue(second.id)
  })

  it('allows the fifth parameter and updates the verified block link', async () => {
    const params: ShareCardOption[] = Array.from({ length: 5 }, (_, i) => ({
      id: 'fee-' + String(i), label: 'Parameter ' + String(i), data: {
        kind: 'protocol_timelock', networkName, phase: 'verified_drift', parameterKey: 'param' + String(i),
        parameterName: 'Fee ' + String(i), oldValue: '4 bps', newValue: '6 bps',
        contractName: 'Engine', blockNumber: '1000',
      },
    }))
    render(<ShareCardModal cards={params} />)
    await open()
    expect(screen.getAllByRole('option')).toHaveLength(5)
    expect(screen.getByText(/verified block changes/)).toBeVisible()
    fireEvent.change(screen.getByRole('combobox', { name: 'Parameter' }), { target: { value: params[4].id } })
    expectSelection(params[4])
  })

  it('offers only file actions on the private card and shares the selected PNG without text, link or wallet', async () => {
    const share = vi.fn().mockResolvedValue(undefined)
    vi.stubGlobal('navigator', { share, canShare: ({ files }: ShareData) => files?.[0]?.type === 'image/png' })
    render(<ShareCardModal cards={cards} shareUrl="https://example.com/never-use-this" />)
    await open()
    await screen.findByRole('button', { name: 'Share image' })
    fireEvent.click(tab('Return only'))
    expect(screen.getByRole('img')).toHaveAttribute('alt', cardText(cards[2].data))
    expect(screen.getByText(/omits the wallet/)).toBeVisible()
    expect(screen.queryByRole('link')).toBeNull()
    expect(screen.queryByRole('button', { name: 'Copy link' })).toBeNull()
    fireEvent.click(await screen.findByRole('button', { name: 'Share image' }))
    await waitFor(() => { expect(button('Close')).toBeEnabled() })
    expect(share).toHaveBeenCalledWith({ files: [expect.any(File)] })
    expect(share.mock.calls[0][0].files[0].name).toBe(shareCardFilename(cards[2].data))
  })

  it('does not show file sharing when the device only accepts URLs, and offers the exact link if clipboard access fails', async () => {
    vi.stubGlobal('navigator', {
      canShare: () => false, share: vi.fn(), clipboard: { writeText: vi.fn().mockRejectedValue(new Error('Denied')) },
    })
    render(<ShareCardModal cards={cards} />)
    await open()
    fireEvent.click(button('Copy link'))
    expect(await screen.findByText(/Copy link manually/)).toHaveTextContent(window.location.origin + '/wallets/' + account)
    expect(screen.queryByRole('button', { name: 'Share image' })).toBeNull()
    expect(button('Download PNG')).toBeEnabled()
  })

  it('re-enables download when the native image picker fails synchronously', async () => {
    vi.stubGlobal('navigator', { canShare: () => true, share: () => { throw new Error('Blocked') } })
    render(<ShareCardModal cards={cards} />)
    await open()
    fireEvent.click(await screen.findByRole('button', { name: 'Share image' }))
    expect(await screen.findByText(/Image sharing unavailable/)).toBeVisible()
    expect(button('Download PNG')).toBeEnabled()
  })

  it('uses the connected wallet’s active code and drops it on disconnect without changing style', async () => {
    const client = new QueryClient()
    const code = {
      code: 'K7M3P9Q2', source: 'self_service', active: true, partnerLabel: null, eligibleTier: 'Silver',
      eligibleWeekStart: 1796590800, createdAt: '2026-12-01T10:00:00Z',
    } as const
    client.setQueryData(['insights', 'referrals', 'eligibility', account], {
      eligible: true, codes: [{ ...code, active: false, code: 'retired' }, code],
    })
    const tree = (isConnected: boolean) => (
      <QueryClientProvider client={client}>
        <RegistrationWalletContext.Provider value={{
          configured: true, ready: true, isSelecting: false, wallets: [], error: null,
          connect: vi.fn(), selectWallet: vi.fn(), isConnected, connectedAddress: isConnected ? account : undefined,
        }}>
          <ShareCardModal cards={cards} referralCodes={[{ ...code, code: 'k7m3p9q2' }]} defaultOpen />
        </RegistrationWalletContext.Provider>
      </QueryClientProvider>
    )
    const { rerender } = render(tree(true))
    expect(await screen.findByRole('textbox', { name: 'Referral code' })).toHaveValue(code.code)
    expect(within(screen.getByRole('group', { name: 'Saved referral codes' })).getAllByRole('button')).toHaveLength(1)
    fireEvent.click(button('Plum'))
    expect(screen.getByRole('img').getAttribute('src')).toContain(code.code)
    rerender(tree(false))
    expect(screen.getByRole('checkbox')).not.toBeChecked()
    expect(screen.getByRole('img').getAttribute('src')).not.toContain(code.code)
    expectSelection(cards[0], 'plum')
    client.clear()
  })

  it('supports toggling, selecting, and entering a referral link for the card preview and X share URL', async () => {
    render(
      <ShareCardModal
        cards={cards}
        referralCodes={[
          {
            code: 'K7M3P9Q2',
            source: 'self_service',
            active: true,
            partnerLabel: null,
            eligibleTier: 'Silver',
            eligibleWeekStart: 1796590800,
            createdAt: '2026-12-01T10:00:00Z',
          },
          {
            code: 'alpha-desk',
            source: 'partner',
            active: true,
            partnerLabel: 'Alpha Desk',
            eligibleTier: null,
            eligibleWeekStart: null,
            createdAt: '2026-12-01T10:00:00Z',
          },
        ]}
      />,
    )

    fireEvent.click(screen.getByRole('button', { name: 'Share card' }))

    // Unchecked by default when viewer wallet isn't connected, with unlock guidance link
    const toggle = await screen.findByRole('checkbox', { name: /Include referral link/i })
    expect(toggle).not.toBeChecked()
    expect(screen.getByText(/Silver division/i)).toBeInTheDocument()
    expect(screen.getByRole('link', { name: /How to unlock/i })).toHaveAttribute('href', '/referrals')
    expect(screen.getByRole('link', { name: /Post link on X/ }).getAttribute('href')).not.toContain('ref%3D')

    // Quick-pick button enables referral with first code
    fireEvent.click(screen.getByRole('button', { name: /Use K7M3P9Q2/i }))
    expect(toggle).toBeChecked()
    expect(screen.getByRole('textbox', { name: 'Referral code' })).toHaveValue('K7M3P9Q2')
    expect(screen.getByRole('link', { name: /Post link on X/ })).toHaveAttribute(
      'href',
      expect.stringContaining('ref%3DK7M3P9Q2'),
    )
    const imgWithRef = screen.getByRole('img')
    expect(decodeURIComponent(imgWithRef.getAttribute('src') ?? '')).toContain('app.sepolia.plether.com/?ref=K7M3P9Q2')

    // Switching to partner code chip updates both SVG preview and X intent URL
    fireEvent.click(screen.getByRole('button', { name: 'alpha-desk' }))
    expect(screen.getByRole('link', { name: /Post link on X/ })).toHaveAttribute(
      'href',
      expect.stringContaining('ref%3Dalpha-desk'),
    )
    expect(decodeURIComponent(imgWithRef.getAttribute('src') ?? '')).toContain('app.sepolia.plether.com/?ref=alpha-desk')

    fireEvent.click(button('Plum'))
    fireEvent.click(tab('Open position'))
    const intent = new URL(screen.getByRole('link', { name: /Post link on X/ }).getAttribute('href')!)
    expect(intent.searchParams.get('url')).toBe(shareCardUrl(position, window.location.origin, 'plum') + '&ref=alpha-desk')
    expect(decodeURIComponent(imgWithRef.getAttribute('src') ?? '')).toContain('app.sepolia.plether.com/?ref=alpha-desk')
    fireEvent.click(tab('Return only'))
    expect(screen.queryByRole('checkbox')).toBeNull()
    expect(screen.queryByRole('link')).toBeNull()
    expect(decodeURIComponent(imgWithRef.getAttribute('src') ?? '')).not.toMatch(/referral|alpha-desk/i)
    fireEvent.click(tab('Open position'))
    expect(screen.getByRole('checkbox')).toBeChecked()

    // Entering an invalid code shows validation feedback and strips ref from URL
    fireEvent.change(screen.getByRole('textbox', { name: 'Referral code' }), { target: { value: 'a' } })
    expect(screen.getByText(/Use 3–32 letters, numbers, hyphens, or underscores/i)).toBeInTheDocument()
    expect(screen.getByRole('link', { name: /Post link on X/ }).getAttribute('href')).not.toContain('ref%3D')

    // Turning off removes referral link cleanly
    fireEvent.click(toggle)
    expect(toggle).not.toBeChecked()
    expect(decodeURIComponent(imgWithRef.getAttribute('src') ?? '')).not.toContain('data-referral-badge')
  })
})
