import type { PerpsActionKind } from '@plether-fi/perps-aa-client'

export function sponsoredOperationActionLabel(
  action: PerpsActionKind
): string {
  return {
    deposit: 'Deposit margin',
    'place-order': 'Commit order',
    'place-protected-order': 'Open with TP/SL',
    'create-protection': 'Add TP/SL',
    'replace-protection': 'Edit TP/SL',
    'cancel-protection': 'Cancel TP/SL',
    'amend-protection-close-limits': 'Edit TP/SL close limits',
    'cancel-protection-and-close': 'Cancel TP/SL and close position',
    'cancel-order': 'Cancel order',
    'add-margin': 'Add position margin',
    withdraw: 'Withdraw margin',
    'withdraw-to-owner': 'Withdraw to Owner Wallet',
    'settle-claim': 'Settle trader claim',
  }[action]
}
