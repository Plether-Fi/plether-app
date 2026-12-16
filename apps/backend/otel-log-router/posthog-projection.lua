-- This filter runs ONLY on the PostHog copy. CloudWatch retains its original
-- record and metric-filter fields. Never forward arbitrary bodies or nested data.
local categories = {
  event=true, component=true, stage=true, reason_code=true, outcome=true,
  action_kind=true, sponsorship_status=true, terminal_outcome=true,
  deployment_name=true, rpc_role=true, wallet_family=true,
  recovery_source=true, diagnostic_code=true, failure_step=true, failure_source=true,
  revert_source=true,
}
local function set(words)
  local values = {}
  for value in words:gmatch("%S+") do values[value] = true end
  return values
end
-- Values as well as keys are allowlisted. An arbitrary alphanumeric exception
-- or provider credential must not become an event, stage or reason label.
local events = set([[
aa_browser_attempt_failure aa_attempt_prepared aa_request_failed aa_recovery_outcome aa_order_committed aa_receipt_recovery
aa_preparation_gas_headroom aa_preparation_rpc_failed aa_preparation_failed aa_execution_diagnosed
worker_funding_observation worker_funding_monitor_failed
aa_order_execution_attempt_failed aa_diagnostic_export_dropped aa_diagnostic_queue_full
aa_diagnostic_link_unavailable aa_preparation_timing aa_native_signer_failure
aa_native_reconciler_stale aa_native_issuance_unavailable aa_native_database_failure
aa_reconciler_heartbeat aa_reconciler_rpc_unavailable aa_reconciler_provider_disagreement
aa_reconciler_failure_threshold_exceeded aa_reconciler_paymaster_low_deposit
aa_reconciler_paymaster_unstaked aa_reconciler_unknown_operation
aa_reconciler_cost_exceeds_reservation aa_reconciler_cursor_discontinuity
aa_reconciler_safe_block_advanced aa_reconciler_timestamp_invalid
keeper_transaction_failed keeper_transaction_mined keeper_transaction_deferred
keeper_order_deferral_summary keeper_deferral_cache_evicted
keeper_order_reliability_snapshot keeper_order_reliability_unavailable
keeper_order_failed keeper_order_finalized_failed keeper_readiness_unavailable keeper_funding_low
keeper_queue_head_refresh_failed keeper_queue_context_fetch_failed keeper_batch_refresh_failed
keeper_broadcast_unresolved keeper_broadcast_invalid keeper_broadcast_nonce_consumed reveal_queue_load_failed reveal_payload_fetch_completed
keeper_cached_payload_decode_failed keeper_cached_payload_invalid keeper_order_logs_fetch_failed
keeper_frozen_close_payload_failed keeper_chain_head_fetch_failed keeper_commit_metadata_fetch_failed
order_keeper_worker_restarting order_keeper_worker_stopped
lp_settlement_heartbeat lp_settlement_low_balance lp_settlement_transaction_unaffordable
lp_settlement_transaction_unavailable lp_settlement_pending_stuck lp_settlement_reconciliation_failed
lp_settlement_broadcast_uncertain lp_settlement_receipt_reorged lp_settlement_invariant_failure
lp_settlement_dependency_unknown lp_settlement_operationally_blocked lp_settlement_ready_backlog
lp_settlement_confirmed lp_settlement_broadcast lp_settlement_worker_restarting lp_settlement_worker_stopped
protection_signer_low_balance protection_worker_heartbeat protection_worker_failed
protection_worker_startup_failed protection_reorg liquidation_worker_heartbeat
liquidation_worker_failed liquidation_worker_startup_failed oracle_worker_failed
oracle_sync_lag oracle_sync_pending oracle_update_mined oracle_update_not_needed
oracle_update_payload_stale oracle_update_dry_run oracle_worker_started
oracle_worker_iteration_failed oracle_worker_fatal
api_started api_chart_db_limit_exceeded rpc_request_failed rpc_request_completed
]])
local values = {
  failure_source=set('browser'),
  revert_source=set('simulation user_op post_op outer_tx direct_tx unknown'),
  failure_step=set('preflight review_read preparation_journal review_clock review_deadline recovery_check sponsorship prepared_payload_check pre_sign_journal readiness_check review_revalidation signing_clock signing_deadline wallet_approval signed_payload_check signed_journal submission_clock submission_deadline submission_journal submission confirmation'),
  diagnostic_code=set('DEPENDENCY_FAILED JOURNAL_READ_FAILED JOURNAL_BOUND_EXCEEDED JOURNAL_DECODE_FAILED JOURNAL_IDENTITY_MISMATCH PENDING_LIABILITY_UNKNOWN RESERVE_EVIDENCE_INVALID SNAPSHOT_UNVERIFIED OBSERVATION_EXPIRED'),
  recovery_source=set('finalized_record transaction_hint'),
  component=set('keeper funding oracle readiness sponsorship reconciliation bundler paymaster liquidation protection lp_settlement alto'),
  stage=set('execution_interrupted deadline_elapsed prepared preparation authorization estimation signing persistence gateway submitted submitting included committed execution execution_attempt_failed user_operation_confirmed user_operation_reverted authorization_expired recovery'),
  outcome=set('ready blocked unknown rejected failure success confirmed expired pending'),
  action_kind=set('deposit withdraw place-order open close protection'),
  sponsorship_status=set('building requesting-stub estimating requesting-sponsorship awaiting-signature journaling submitting confirming confirmed failed cancelled execution-reverted dropped replaced expired receipt-timeout'),
  terminal_outcome=set('confirmed failed cancelled execution-reverted dropped replaced expired preflight_failed'),
  deployment_name=set('sepolia mainnet'),
  rpc_role=set('api-core api-perps keeper oracle liquidation protection aa-reconciler'),
  reason_code=set([[
UNKNOWN REQUEST_ABORTED REQUEST_TIMEOUT WALLET_DECLINED WALLET_DISCONNECTED NETWORK_ERROR REVIEW_CHANGED PREPARED_PAYLOAD_CHANGED PREPARATION_UNUSABLE OPERATION_STORE_UNAVAILABLE INVALID_ORDER_DEADLINE DEADLINE_TOO_CLOSE SPONSOR_UNAVAILABLE SPONSOR_REQUEST_TIMEOUT RATE_LIMITED SPONSOR_BUDGET_EXCEEDED SIMULATION_FAILED POLICY_DENIED PAYMASTER_PAUSED ACCOUNT_NOT_TRUSTED ACCOUNT_DEPLOYMENT_PENDING INSUFFICIENT_FREE_EQUITY MUST_CLOSE_OPPOSING EXECUTION_GAS_CAP_EXCEEDED RESTART_ESTIMATION SECURITY_ATTESTATION_UNAVAILABLE SUBMISSION_PAUSED SPONSORSHIP_NOT_AUTHORIZED DATABASE_UNAVAILABLE BUNDLER_UNAVAILABLE SUBMISSION_OUTCOME_UNKNOWN SUBMISSION_HASH_MISMATCH RECEIPT_TIMEOUT USER_OPERATION_REVERTED READINESS_UNAVAILABLE OPEN_EXECUTION_UNAVAILABLE PROTECTION_TRIGGER_UNAVAILABLE
READY FUNDING_LOW FUNDING_UNVERIFIED KEEPER_INSUFFICIENT_FUNDS KEEPER_RPC_TIMEOUT
RPC_RANGE_LIMIT RPC_RATE_LIMIT RPC_TIMEOUT RPC_INVALID_RESPONSE RPC_UNAVAILABLE
WORKER_INSUFFICIENT_FUNDS
KEEPER_EXECUTION_FAILED READINESS_UNAVAILABLE WORKER_HEARTBEAT_STALE ORACLE_UNAVAILABLE
KEEPER_CLOSE_ONLY KEEPER_SAME_BLOCK KEEPER_MEV_BOUNDARY KEEPER_HISTORICAL_PRICE_UNAVAILABLE
KEEPER_INSUFFICIENT_GAS KEEPER_MARK_PRICE_OUT_OF_ORDER KEEPER_ENGINE_FAILURE
KEEPER_RECEIPT_FAILURE KEEPER_CLEANUP_LIMIT KEEPER_PENDING_UNKNOWN
OPEN_EXECUTION_UNAVAILABLE EXIT_MODE_REQUIRES_VALIDATION BUNDLER_UNAVAILABLE
PROTECTION_TRIGGER_UNAVAILABLE
SPONSORSHIP_DISABLED PAYMASTER_PAUSED RECONCILIATION_STALE RECONCILER_STALE
POLICY_DENIED ACCOUNT_NOT_TRUSTED ACCOUNT_DEPLOYMENT_PENDING RATE_LIMITED INVALID_REQUEST PROXY_AUTH_FAILED
SPONSOR_BUDGET_EXCEEDED PER_OPERATION_BUDGET_EXCEEDED OUTSTANDING_BUDGET_EXCEEDED
ACCOUNT_BUDGET_EXCEEDED HOURLY_BUDGET_EXCEEDED DAILY_BUDGET_EXCEEDED
PREPARATION_DISABLED PREPARATION_EXPIRED PREPARATION_BUSY PREPARATION_CONFLICT PREPARATION_LEASE_LOST
SIGNER_UNAVAILABLE DATABASE_UNAVAILABLE SPONSOR_UNAVAILABLE SIMULATION_FAILED
INSUFFICIENT_FREE_EQUITY INVALID_ORDER_DEADLINE MUST_CLOSE_OPPOSING
AUTHORIZATION_EXPIRED USER_OPERATION_REVERTED SECURITY_ATTESTATION_UNAVAILABLE DEADLINE_TOO_CLOSE SUBMISSION_OUTCOME_UNKNOWN
USER_OPERATION_OUT_OF_GAS EXECUTION_GAS_CAP_EXCEEDED
RECOVERY_VERIFIED RECOVERY_EVIDENCE_UNAVAILABLE
]]),
}
local numbers = {
  duration_ms=true, retry_count=true, occurrence_count=true, suppressed_count=true,
  log_lock_wait_ms=true, log_write_ms=true,
  http_status=true, request_count=true, failure_count=true,
  gas_headroom_bps=true, gas_utilization_bps=true,
  remaining_deadline_seconds=true, commit_to_price_available_ms=true,
  lag_seconds=true, previous_lag_seconds=true, poll_seconds=true, health_poll_seconds=true,
}
local resources = {
  ["service.name"]=true, ["service.version"]=true,
  ["deployment.environment.name"]=true, ["cloud.region"]=true,
  ["cloud.provider"]=true, ["cloud.platform"]=true,
}
local function category(value)
  return type(value) == "string" and #value <= 96
    and value:match("^[A-Za-z_][A-Za-z0-9_.%-]*$")
    and not value:find("0x[%da-fA-F]+") and not value:match("^ph[ctx]_")
end
local function uuid(value)
  return type(value) == "string" and #value == 36
    and value:match("^[%da-fA-F]+%-%x+%-4%x+%-[89aAbB]%x+%-%x+$")
end
local function projection(record)
  if type(record) ~= "table" then return {event="unclassified_service_log",message="unclassified_service_log",SeverityText="WARN",SeverityNumber=13} end
  local output = {}
  local event = type(record.event) == 'string' and events[record.event] and record.event or "unclassified_service_log"
  output.event = event
  -- Developer-owned event names are the only allowed body source; no raw Pino
  -- msg/error/err/stack, exception message, RPC URL or calldata is exported.
  output.message = event
  local severity = record.SeverityText
  if severity ~= "TRACE" and severity ~= "DEBUG" and severity ~= "INFO"
    and severity ~= "WARN" and severity ~= "ERROR" and severity ~= "FATAL" then severity = "INFO" end
  output.SeverityText = severity
  output.SeverityNumber = ({TRACE=1, DEBUG=5, INFO=9, WARN=13, ERROR=17, FATAL=21})[severity]
  for key,_ in pairs(categories) do
    if values[key] and type(record[key]) == 'string' and values[key][record[key]] then output[key] = record[key] end
  end
  for key,_ in pairs(numbers) do
    local value = record[key]
    if type(value) == "number" and value == value and value >= 0 and value < 1e12 then output[key] = value end
  end
  if event:match('^oracle_') then
    for _,key in ipairs({'repair','synchronized'}) do
      if type(record[key]) == 'boolean' then output[key] = record[key] end
    end
  end
  -- Canonical enum only; never forward arbitrary terminal labels or IDs.
  if event == 'keeper_order_finalized_failed' then
    local reasons = {[0]='NONE',[1]='EXECUTED',[2]='EXPIRED',[3]='SLIPPAGE',
      [4]='CONFIG_MISMATCH',[5]='EXECUTION_MODE_DISALLOWED',[6]='RISK_OFF',
      [7]='PLANNER_REJECTED',[8]='CONSTRAINT_VIOLATION',[9]='ACCOUNT_LIQUIDATED'}
    output.terminal_reason = reasons[record.terminal_reason_code] or 'UNKNOWN'
  end
  if event == 'keeper_order_reliability_snapshot' then
    for _,key in ipairs({'window_seconds','cohort_end_unix','total_orders','executed_orders',
      'expired_orders','other_failed_orders','pending_orders','active_accounts',
      'affected_accounts','repeat_affected_accounts'}) do
      local value = record[key]
      if type(value) == 'number' and value >= 0 and value < 1e12 and value == math.floor(value) then
        output[key] = value
      end
    end
  end
  if uuid(record.attempt_id) then output.attempt_id = record.attempt_id end
  if type(record.contract_error) == 'string' and #record.contract_error <= 96
    and record.contract_error:match('^[A-Za-z][A-Za-z0-9_]+$')
    and not record.contract_error:find('0x[%da-fA-F]+')
    and not record.contract_error:match('^ph[ctx]_') then
    output.contract_error = record.contract_error
  end
  if type(record.revert_selector) == 'string' and #record.revert_selector == 10
    and record.revert_selector:match('^0x[%da-fA-F]+$') then
    output.revert_selector = record.revert_selector:lower()
  end
  if type(record.onchain_included) == 'boolean' then
    output.onchain_included = record.onchain_included
  end
  -- Server-generated monotonic-clock/unique-counter identifier, not a client
  -- identifier or arbitrary header. Retain only on preparation diagnostics.
  if event:match('^aa_preparation_') and type(record.request_id) == 'string'
    and #record.request_id <= 42 and record.request_id:match('^%d+%-%d+$') then
    output.request_id = record.request_id
  end
  local attrs = type(record.resource) == "table" and record.resource.attributes or nil
  if type(attrs) == "table" then
    local safe = {}
    for key,_ in pairs(resources) do if category(attrs[key]) then safe[key] = attrs[key] end end
    output.resource = { attributes = safe }
  end
  return output
end

function project_posthog(tag, timestamp, record)
  -- Fluent Bit's protected_mode normally preserves the original record after
  -- a Lua error. Catch errors here so even malformed input cannot take that
  -- fail-open path and send its unsanitized payload to PostHog.
  local ok, output = pcall(projection, record)
  if not ok then
    output = {event="diagnostic_projection_failed",message="diagnostic_projection_failed",SeverityText="ERROR",SeverityNumber=17}
  end
  -- CloudWatch already holds the full copy of every log line. Drop low-severity
  -- (< WARN) unclassified records so PostHog only ingests allowlisted telemetry
  -- and WARN/ERROR/FATAL diagnostics instead of empty INFO placeholders.
  if output.event == "unclassified_service_log" and (output.SeverityNumber or 9) < 13 then
    return -1, timestamp, output
  end
  return 2, timestamp, output
end
