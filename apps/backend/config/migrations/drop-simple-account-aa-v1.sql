-- Destructive cutover migration: remove retired SimpleAccount (EntryPoint v0.8),
-- close-assistance, preparation-recovery, attempt-diagnostic, and commitment-hint tables.
-- Keeps aa_kernel_*, aa_rate_windows, aa_worker_readiness, aa_funding_observations,
-- and testnet_margin_funding*.
BEGIN;
DROP TABLE IF EXISTS aa_attempt_events CASCADE;
DROP TABLE IF EXISTS aa_attempt_diagnostics CASCADE;
DROP TABLE IF EXISTS aa_preparation_recovery_sessions CASCADE;
DROP TABLE IF EXISTS aa_preparation_recovery_challenges CASCADE;
DROP TABLE IF EXISTS aa_preparation_authorizations CASCADE;
DROP TABLE IF EXISTS aa_preparation_registry CASCADE;
DROP TABLE IF EXISTS aa_preparations CASCADE;
DROP TABLE IF EXISTS aa_close_assistance CASCADE;
DROP TABLE IF EXISTS aa_sponsorship_control_events CASCADE;
DROP TABLE IF EXISTS aa_sponsorship_control CASCADE;
DROP TABLE IF EXISTS aa_recovery_operations CASCADE;
DROP TABLE IF EXISTS aa_reconciler_health CASCADE;
DROP TABLE IF EXISTS aa_reconciler_cursor CASCADE;
DROP TABLE IF EXISTS aa_user_operation_events CASCADE;
DROP TABLE IF EXISTS aa_sponsorship_ledger CASCADE;
DROP TABLE IF EXISTS aa_sponsorship_authorizations CASCADE;
DROP TABLE IF EXISTS perps_commitment_hints CASCADE;
COMMIT;
