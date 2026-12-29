// Only product categories cross the analytics boundary. Never send a control's
// label, option value, search input, entity identifier, or link destination.
const targets = {
  search: [
    'global_wallet', 'global_contract', 'global_transaction', 'global_divisions',
    'wallet_address', 'wallet_transaction', 'list_search',
  ],
  filter: [
    'group', 'tier', 'trade_tape', 'account_activity', 'transaction_event',
    'macro_window', 'macro_view', 'macro_forecast', 'macro_estimate', 'macro_period', 'macro_policy',
    'macro_nfp', 'macro_cpi', 'macro_ppi', 'macro_pce', 'macro_gdp', 'macro_fomc', 'macro_ecb', 'macro_boj',
    'risk_side', 'risk_window', 'risk_threshold', 'risk_series',
  ],
  tab: [
    'section', 'share_card_type',
    'wallet_overview', 'wallet_exposure', 'wallet_trades', 'wallet_protections',
    'wallet_lp', 'wallet_events', 'wallet_divisions',
    'contract_overview', 'contract_read', 'contract_write', 'contract_logs',
    'contract_events', 'contract_abi',
  ],
  expand: [
    'section', 'details', 'macro_brief', 'macro_history', 'contract_method',
    'event_json', 'execution_trace', 'trace_calls', 'trace_detail',
  ],
  dialog: ['share_card', 'macro_calendar'],
  share: ['copy_link', 'copy_image', 'download_image', 'post_on_x'],
  replay: ['macro_release', 'risk_release'],
} as const

export type InteractionAction = keyof typeof targets
export type InteractionTarget = (typeof targets)[InteractionAction][number]

export function isInteraction(action: string, target: string): target is InteractionTarget {
  return Object.hasOwn(targets, action) &&
    targets[action as InteractionAction].some(allowed => allowed === target)
}
