/**
 * Plether API Module
 *
 * Exports the API client, types, and React Query hooks for
 * interacting with the Plether backend API.
 */

// Client
export {
  apiScopeToApiPath,
  createScopedApiClient,
  perpsApi,
  PlethApiClient,
  PlethApiError,
  getScopedApiBaseUrl,
  getScopedApiSource,
  isUpstreamApiError,
  testnetFaucetErrorMessage,
  TESTNET_FAUCET_UPGRADE_REQUIRED_MESSAGE,
} from './client';
export type { ApiScope, PlethApiConfig } from './client';

// Types
export type {
  // Response types
  ApiResponse,
  ApiMeta,
  ApiError,
  ApiErrorCode,
  // Protocol & Perps types
  ProtocolConfig,
  BasketHistory,
  BasketHistoryPoint,
  BasketLatest,
  BasketComponentPrice,
  BasketHistoryRange,
  PerpsBasketCandle,
  PerpsBasketCandleQuality,
  PerpsBasketCandlePage,
  PerpsBasketCurrentCandle,
  PerpsCandleIntervalSeconds,
  PerpsRevealPayload,
  PerpsMarketStats,
  VaultHistory,
  VaultHistoryCoverage,
  VaultHistoryDeployment,
  VaultHistoryPoint,
  VaultHistoryRange,
  VaultHistoryTranche,
  VaultActivity,
  VaultActivityCoverage,
  VaultActivityHolderRow,
  VaultActivityKindName,
  VaultActivityRow,
  VaultActivityTrancheData,
  VaultActivityTrancheName,
  VaultRequestIdsPage,
} from './types';

// React Query hooks
export {
  useProtocolConfig,
  usePerpsBasketHistory,
  usePerpsBasketLatest,
  usePerpsBasketCurrentCandle,
  usePerpsMarketStats,
  usePerpsVaultHistory,
  // Query keys
  apiQueryKeys,
  VAULT_HISTORY_QUERY_POLICY,
} from './hooks';
