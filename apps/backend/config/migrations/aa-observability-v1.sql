-- Additive, operator-applied migration for worker readiness heartbeats.
BEGIN;
CREATE TABLE IF NOT EXISTS aa_worker_readiness (
  chain_id BIGINT NOT NULL,
  deployment TEXT NOT NULL,
  component TEXT NOT NULL,
  state TEXT NOT NULL CHECK (state IN ('ready','blocked','unknown')),
  reason TEXT NOT NULL,
  required_cost_wei NUMERIC(78,0),
  signer_address TEXT,
  observed_at TIMESTAMPTZ NOT NULL DEFAULT clock_timestamp(),
  PRIMARY KEY(chain_id, deployment, component)
);
COMMIT;
