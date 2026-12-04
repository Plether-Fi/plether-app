/**
 * Plether API Client
 *
 * Typed client for interacting with the Plether backend API.
 * Handles HTTP requests and error parsing.
 */

import { Result } from 'better-result';
import { captureFrontendLog } from '../analytics/client';
import { validCloudflareRayId, type ApiEndpoint, type ApiResponseFormat } from './diagnostics';
import type {
  ApiResponse,
  ApiError,
  ApiErrorCode,
  ProtocolConfig,
  BasketHistory,
  BasketLatest,
  BasketHistoryRange,
  PerpsBasketCandlePage,
  PerpsBasketCurrentCandle,
  PerpsCandleIntervalSeconds,
  PerpsRevealPayload,
  PerpsMarketStats,
  VaultHistory,
  VaultHistoryRange,
  VaultActivity,
  VaultActivityTrancheName,
  VaultRequestIdsPage,
  TestnetFaucetClaim,
  MarginFundingProgress,
  LegacyMarginFunding,
} from './types';

// =============================================================================
// Error Types
// =============================================================================

export class PlethApiError extends Error {
  readonly code: ApiErrorCode;
  readonly status?: number;
  readonly details?: unknown;

  constructor(code: ApiErrorCode, message: string, status?: number, details?: unknown) {
    super(message);
    this.name = 'PlethApiError';
    this.code = code;
    this.status = status;
    this.details = details;
  }
}

export function isUpstreamApiError(error: unknown): boolean {
  if (typeof error !== 'object' || error === null) return false;

  const maybeError = error as { code?: unknown; status?: unknown };
  return (
    maybeError.code === 'RPC_ERROR' ||
    maybeError.code === 'NETWORK_ERROR' ||
    maybeError.status === 502 ||
    maybeError.status === 503 ||
    maybeError.status === 504
  );
}

// =============================================================================
// Configuration
// =============================================================================

export interface PlethApiConfig {
  baseUrl: string;
  timeout?: number;
  onError?: (error: PlethApiError) => void;
}

const DEV_API_URL = import.meta.env.VITE_API_URL as string | undefined;
export type ApiScope = 'perps';

export function apiScopeToApiPath(_scope: ApiScope = 'perps'): string {
  return '/api/perps/v1';
}

export function getScopedApiBaseUrl(scope: ApiScope = 'perps'): string {
  if (DEV_API_URL) return DEV_API_URL;
  return apiScopeToApiPath(scope);
}

export function getScopedApiSource(): string {
  return DEV_API_URL ? 'VITE_API_URL' : 'fixed product scope';
}

const DEFAULT_CONFIG: Required<Omit<PlethApiConfig, 'onError'>> = {
  baseUrl: getScopedApiBaseUrl('perps'),
  timeout: 30000,
};

// The backend returns a durable submitted state instead of holding the request
// open while Arbitrum confirms it. Sixty seconds covers the bounded database
// and signer-lock stages. The backend stops at 60 seconds; five seconds of
// transport margin still keeps the browser below the ALB's 75-second timeout.
export const TESTNET_FAUCET_TIMEOUT_MS = 65_000;
export const TESTNET_FAUCET_TIMEOUT_MESSAGE =
  'The faucet is taking longer than expected. Your request may still complete. Wait a moment, then try again—retrying is safe.';
export const TESTNET_FAUCET_UPGRADE_REQUIRED_MESSAGE =
  'Plether was updated. Refresh this page, then try the faucet again.';
const NETWORK_ERROR_MESSAGE =
  'We could not reach Plether. Check your connection and try again.';

interface ApiRequestPolicy {
  operation?: string;
  timeoutMs?: number;
  timeoutMessage?: string;
}

const API_ERROR_CODES = new Set<string>([
  'INVALID_ADDRESS',
  'INVALID_AMOUNT',
  'INVALID_SIDE',
  'RPC_ERROR',
  'RATE_LIMITED',
  'FORBIDDEN',
  'UPGRADE_REQUIRED',
  'INTERNAL_ERROR',
  'NETWORK_ERROR',
  'NOT_FOUND',
]);

export function testnetFaucetErrorMessage(error: PlethApiError): string {
  return error.code === 'UPGRADE_REQUIRED'
    ? TESTNET_FAUCET_UPGRADE_REQUIRED_MESSAGE
    : error.message;
}

function isRecord(value: unknown): value is Record<string, unknown> {
  return typeof value === 'object' && value !== null;
}

function isApiErrorCode(code: unknown): code is ApiErrorCode {
  return typeof code === 'string' && API_ERROR_CODES.has(code);
}

function isApiError(value: unknown): value is ApiError {
  if (!isRecord(value)) return false;

  const { error } = value;
  if (!isRecord(error)) return false;

  return isApiErrorCode(error.code) && typeof error.message === 'string';
}

function isJsonResponse(response: Response): boolean {
  return response.headers.get('content-type')?.toLowerCase().includes('application/json') ?? false;
}

interface ApiResponseDiagnostics {
  http_status?: number;
  response_format: ApiResponseFormat;
  cf_ray?: string;
}

function responseDiagnostics(response: Response): ApiResponseDiagnostics {
  const mediaType = response.headers.get('content-type')?.split(';')[0].trim().toLowerCase();
  const ray = response.headers.get('cf-ray');
  return {
    http_status: response.status,
    response_format: isJsonResponse(response) ? 'json'
      : mediaType === 'text/html' || mediaType === 'application/xhtml+xml' ? 'html'
      : mediaType?.startsWith('text/') ? 'text' : 'other',
    ...(validCloudflareRayId(ray) ? { cf_ray: ray } : {}),
  };
}

async function readResponsePreview(response: Response): Promise<string> {
  const body = await response.text().catch(() => '');
  return body.trim().slice(0, 180);
}

function createNonJsonApiError(response: Response, url: string, preview: string): PlethApiError {
  return new PlethApiError(
    'NETWORK_ERROR',
    'network: backend API returned a non-JSON response. Check that the backend is running and the frontend API URL points to it.',
    response.status,
    {
      url,
      contentType: response.headers.get('content-type'),
      preview,
    }
  );
}

async function parseErrorResponse(response: Response, url: string): Promise<PlethApiError> {
  if (!isJsonResponse(response)) {
    return createNonJsonApiError(response, url, await readResponsePreview(response));
  }

  const parsed: unknown = await response.json().catch(() => undefined);
  if (isApiError(parsed)) {
    return new PlethApiError(
      parsed.error.code,
      parsed.error.message,
      response.status,
      parsed.error.details
    );
  }

  return new PlethApiError(
    'INTERNAL_ERROR',
    response.statusText || 'Backend API request failed',
    response.status,
    parsed
  );
}

// =============================================================================
// HTTP Client
// =============================================================================

function logApiFailure(
  apiError: PlethApiError,
  endpoint: ApiEndpoint,
  policy: ApiRequestPolicy,
  durationMs: number,
  timeoutMs: number,
  response: ApiResponseDiagnostics,
  didTimeout = false
): void {
  captureFrontendLog('error', 'frontend api request failed', {
    component: 'api_client',
    operation: policy.operation ?? 'request',
    endpoint,
    outcome: 'failure',
    error_category: didTimeout ? 'timeout' : apiError.code.toLowerCase(),
    ...response,
    http_status: apiError.status ?? response.http_status,
    duration_ms: durationMs,
    timeout_ms: timeoutMs,
    reason_code: didTimeout ? 'client_timeout' : undefined,
  });
}

function logApiSuccess(
  policy: ApiRequestPolicy,
  durationMs: number,
  timeoutMs: number
): void {
  if (!policy.operation) return;

  captureFrontendLog('info', 'frontend api request completed', {
    component: 'api_client',
    operation: policy.operation,
    outcome: 'success',
    duration_ms: durationMs,
    timeout_ms: timeoutMs,
  });
}

async function fetchApi<T>(
  config: PlethApiConfig,
  path: string,
  endpoint: ApiEndpoint,
  options?: RequestInit,
  policy: ApiRequestPolicy = {}
): Promise<Result<ApiResponse<T>, PlethApiError>> {
  const url = `${config.baseUrl}${path}`;
  const timeoutMs = policy.timeoutMs ?? config.timeout ?? DEFAULT_CONFIG.timeout;
  const startedAt = Date.now();
  let diagnostics: ApiResponseDiagnostics = { response_format: 'none' };
  const controller = new AbortController();
  const headers = new Headers(options?.headers);
  if (options?.body !== undefined && !headers.has('Content-Type')) {
    headers.set('Content-Type', 'application/json');
  }
  const timeoutReason = new DOMException('Request timed out', 'TimeoutError');
  const abortFromCaller = () => {
    controller.abort(options?.signal?.reason);
  };
  if (options?.signal?.aborted) {
    abortFromCaller();
  } else {
    options?.signal?.addEventListener('abort', abortFromCaller, { once: true });
  }
  const timeoutId = setTimeout(() => {
    controller.abort(timeoutReason);
  }, timeoutMs);

  try {
    const response = await fetch(url, {
      method: options?.method,
      body: options?.body,
      cache: options?.cache,
      credentials: options?.credentials,
      integrity: options?.integrity,
      keepalive: options?.keepalive,
      mode: options?.mode,
      redirect: options?.redirect,
      referrer: options?.referrer,
      referrerPolicy: options?.referrerPolicy,
      signal: controller.signal,
      headers,
    });
    // Capture only bounded metadata before reading a body that may fail or time out.
    diagnostics = responseDiagnostics(response);

    if (!response.ok) {
      const apiError = await parseErrorResponse(response, url);
      if (controller.signal.aborted) {
        throw controller.signal.reason;
      }

      logApiFailure(apiError, endpoint, policy, Date.now() - startedAt, timeoutMs, diagnostics);
      config.onError?.(apiError);
      return Result.err(apiError);
    }

    if (!isJsonResponse(response)) {
      const preview = await readResponsePreview(response);
      if (controller.signal.aborted) {
        throw controller.signal.reason;
      }
      const apiError = createNonJsonApiError(response, url, preview);

      logApiFailure(apiError, endpoint, policy, Date.now() - startedAt, timeoutMs, diagnostics);
      config.onError?.(apiError);
      return Result.err(apiError);
    }

    const data = (await response.json()) as ApiResponse<T>;
    logApiSuccess(policy, Date.now() - startedAt, timeoutMs);
    return Result.ok(data);
  } catch (err) {
    const didTimeout = controller.signal.reason === timeoutReason;
    // Preserve caller-driven cancellation so TanStack Query can discard work
    // that is no longer observed instead of caching it as an API failure.
    if (options?.signal?.aborted && !didTimeout) {
      throw err;
    }

    const apiError = new PlethApiError(
      'NETWORK_ERROR',
      didTimeout
        ? policy.timeoutMessage ?? 'The request took too long. Please try again.'
        : NETWORK_ERROR_MESSAGE,
      undefined,
      err
    );

    logApiFailure(apiError, endpoint, policy, Date.now() - startedAt, timeoutMs, diagnostics, didTimeout);
    config.onError?.(apiError);
    return Result.err(apiError);
  } finally {
    clearTimeout(timeoutId);
    options?.signal?.removeEventListener('abort', abortFromCaller);
  }
}

// =============================================================================
// API Client Class
// =============================================================================

export class PlethApiClient {
  private config: PlethApiConfig;

  constructor(config?: Partial<PlethApiConfig>) {
    this.config = { ...DEFAULT_CONFIG, ...config };
  }

  // ===========================================================================
  // Protocol Endpoints
  // ===========================================================================

  async getProtocolConfig(): Promise<Result<ApiResponse<ProtocolConfig>, PlethApiError>> {
    return fetchApi<ProtocolConfig>(this.config, '/protocol/config', 'get_protocol_config');
  }

  async claimTestnetFaucet(
    address: string
  ): Promise<Result<ApiResponse<TestnetFaucetClaim>, PlethApiError>> {
    return fetchApi<TestnetFaucetClaim>(this.config, '/testnet/faucet', 'claim_testnet_faucet', {
      method: 'POST',
      body: JSON.stringify({ address, confirmationMode: 'async' }),
    }, {
      operation: 'claim_testnet_faucet',
      timeoutMs: TESTNET_FAUCET_TIMEOUT_MS,
      timeoutMessage: TESTNET_FAUCET_TIMEOUT_MESSAGE,
    });
  }

  async claimMarginFunding(owner: string, address: string): Promise<Result<ApiResponse<MarginFundingProgress | LegacyMarginFunding>, PlethApiError>> {
    return fetchApi(this.config, '/testnet/margin-funding', 'claim_margin_funding', {
      method: 'POST',
      body: JSON.stringify({ version: 1, owner, address }),
    }, { operation: 'claim_margin_funding', timeoutMs: TESTNET_FAUCET_TIMEOUT_MS, timeoutMessage: TESTNET_FAUCET_TIMEOUT_MESSAGE });
  }

  async getMarginFunding(claimId: string): Promise<Result<ApiResponse<MarginFundingProgress>, PlethApiError>> {
    return fetchApi(this.config, `/testnet/margin-funding/${encodeURIComponent(claimId)}`, 'get_margin_funding', undefined, { operation: 'margin_funding_status' });
  }

  // ===========================================================================
  // Perps Endpoints
  // ===========================================================================

  async getPerpsBasketHistory(
    range: BasketHistoryRange = '7d',
    intervalSeconds = 60 * 60,
    includeComponents = false,
    signal?: AbortSignal
  ): Promise<Result<ApiResponse<BasketHistory>, PlethApiError>> {
    const params = new URLSearchParams({
      range,
      interval: String(intervalSeconds),
    });
    if (includeComponents) params.set('includeComponents', 'true');

    return fetchApi<BasketHistory>(
      this.config,
      `/perps/basket/history?${params.toString()}`, 'get_perps_basket_history',
      { credentials: 'omit', signal }
    );
  }

  async getPerpsBasketLatest(signal?: AbortSignal): Promise<Result<ApiResponse<BasketLatest>, PlethApiError>> {
    return fetchApi<BasketLatest>(this.config, '/perps/basket/latest', 'get_perps_basket_latest', {
      credentials: 'omit',
      signal,
    });
  }

  async getPerpsBasketCandles(
    intervalSeconds: PerpsCandleIntervalSeconds,
    cursor: number,
    signal?: AbortSignal,
    revalidate = false
  ): Promise<Result<ApiResponse<PerpsBasketCandlePage>, PlethApiError>> {
    const params = new URLSearchParams({
      interval: String(intervalSeconds),
      cursor: String(cursor),
    });
    return fetchApi<PerpsBasketCandlePage>(
      this.config,
      `/perps/basket/candles?${params.toString()}`, 'get_perps_basket_candles',
      {
        credentials: 'omit',
        signal,
        cache: revalidate ? 'no-cache' : undefined,
      }
    );
  }

  async getPerpsBasketCurrentCandle(
    intervalSeconds: PerpsCandleIntervalSeconds,
    signal?: AbortSignal,
    revalidate = false
  ): Promise<Result<ApiResponse<PerpsBasketCurrentCandle>, PlethApiError>> {
    const params = new URLSearchParams({ interval: String(intervalSeconds) });
    return fetchApi<PerpsBasketCurrentCandle>(
      this.config,
      `/perps/basket/candles/current?${params.toString()}`, 'get_perps_basket_current_candle',
      {
        credentials: 'omit',
        signal,
        cache: revalidate ? 'no-cache' : undefined,
      }
    );
  }

  async getPerpsMarketStats(signal?: AbortSignal): Promise<Result<ApiResponse<PerpsMarketStats>, PlethApiError>> {
    return fetchApi<PerpsMarketStats>(this.config, '/perps/market/stats', 'get_perps_market_stats', {
      credentials: 'omit',
      signal,
    });
  }

  async getPerpsVaultHistory(
    signal?: AbortSignal,
    range: VaultHistoryRange = '7d'
  ): Promise<Result<ApiResponse<VaultHistory>, PlethApiError>> {
    const params = new URLSearchParams({
      range,
      interval: '3600',
    });
    return fetchApi<VaultHistory>(
      this.config,
      `/perps/vaults/history?${params.toString()}`, 'get_perps_vault_history',
      {
        credentials: 'omit',
        signal,
      }
    );
  }

  async getPerpsVaultActivity(
    signal?: AbortSignal
  ): Promise<Result<ApiResponse<VaultActivity>, PlethApiError>> {
    return fetchApi<VaultActivity>(this.config, '/perps/vaults/activity', 'get_perps_vault_activity', {
      credentials: 'omit',
      signal,
    });
  }

  async getPerpsVaultRequestIds(
    tranche: VaultActivityTrancheName,
    address: string,
    cursor?: string,
    limit = 250,
    signal?: AbortSignal
  ): Promise<Result<ApiResponse<VaultRequestIdsPage>, PlethApiError>> {
    const params = new URLSearchParams({ limit: String(limit) });
    if (cursor !== undefined) params.set('cursor', cursor);
    return fetchApi<VaultRequestIdsPage>(
      this.config,
      `/perps/vaults/${tranche}/accounts/${address}/request-ids?${params.toString()}`, 'get_perps_vault_request_ids',
      { credentials: 'omit', signal }
    );
  }

  async getPerpsRevealPayload(
    orderId: string,
    minPublishTime: number,
    maxPublishTime: number
  ): Promise<Result<ApiResponse<PerpsRevealPayload>, PlethApiError>> {
    const params = new URLSearchParams({
      minPublishTime: String(minPublishTime),
      maxPublishTime: String(maxPublishTime),
    });
    return fetchApi<PerpsRevealPayload>(
      this.config,
      `/perps/orders/${orderId}/reveal-payload?${params.toString()}`, 'get_perps_reveal_payload'
    );
  }
}

// =============================================================================
// Scoped Client Instances
// =============================================================================

export function createScopedApiClient(scope: ApiScope = 'perps'): PlethApiClient {
  const baseUrl = getScopedApiBaseUrl(scope);
  return new PlethApiClient({
    baseUrl,
  });
}

export const perpsApi = createScopedApiClient('perps');
