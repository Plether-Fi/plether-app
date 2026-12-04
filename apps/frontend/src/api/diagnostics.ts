// Fixed identifiers only: paths and query strings may contain account or claim IDs.
export const API_ENDPOINTS = [
  'get_protocol_config',
  'claim_testnet_faucet', 'claim_margin_funding', 'get_margin_funding',
  'get_perps_basket_history', 'get_perps_basket_latest',
  'get_perps_basket_candles', 'get_perps_basket_current_candle',
  'get_perps_market_stats', 'get_perps_vault_history',
  'get_perps_vault_activity', 'get_perps_vault_request_ids', 'get_perps_reveal_payload',
] as const;

export type ApiEndpoint = typeof API_ENDPOINTS[number];

export const API_RESPONSE_FORMATS = ['json', 'html', 'text', 'other', 'none'] as const;
export type ApiResponseFormat = typeof API_RESPONSE_FORMATS[number];

export function validCloudflareRayId(value: unknown): value is string {
  return typeof value === 'string' && /^[0-9a-f]{16}(?:-[a-z]{3})?$/i.test(value);
}
