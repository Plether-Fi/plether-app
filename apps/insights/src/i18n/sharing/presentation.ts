import type { Messages } from '.'
import { cardText } from '../../share/render'
import type { ShareCardOption } from '../../share/types'

export function cardLabel({ locale, t, window }: Messages, { data, id, label }: ShareCardOption) {
  if (locale === 'en') return label
  switch (data.kind) {
    case 'macro_matrix':
    case 'macro_recap':
      // One recap can have several card variants. Localize the control by
      // its published ID independently of the card's presentation.
      switch (id) {
        case 'history': case 'schedule': case 'print': case 'move':
        case 'breadth': case 'reversal': case 'session': case 'joint':
        case '15m': case '60m': case '90m':
          return t(`sharing.macro.${id}`)
        default: return label
      }
    case 'division': return t(data.provisional ? 'sharing.division.live' : 'sharing.division.badge')
    case 'account': return t('sharing.account')
    case 'position': return t('sharing.position')
    case 'return_only': return t('sharing.private')
    case 'trade': return t('sharing.closeReceipt')
    case 'trading_summary': return t('sharing.summary', { window: window(data.window) })
    case 'liquidity_efficiency': return t(data.view === 'turnover' ? 'sharing.turnover' : 'sharing.utilization')
    case 'oracle_price': return data.view === 'update' ? t('sharing.update', { id: data.updateId })
      : t(data.view === 'health' ? 'sharing.health' : 'sharing.price')
    default: return label
  }
}

// Linked selections have their own route's translated parameter label.
export function previewText(i18n: Messages, { data, label }: ShareCardOption) {
  if (i18n.locale === 'en') return cardText(data)
  return cardText(data.kind === 'protocol_timelock' ? { ...data, parameterName: label } : data, i18n)
}
