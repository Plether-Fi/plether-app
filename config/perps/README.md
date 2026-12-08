# Perps release configuration

## Arbitrum One mainnet (`v2.3.0`)

`arbitrum-one-v2.3.0.json` is the active Arbitrum One (42161) production perps
consumer configuration. It selects Core v2.3.0 (`6000e59b3b1d951f3e5801edf466243346665955`),
canonical schema 4 and order interface 3, settling in canonical Paxos Global
Dollar (`USDG`, `0x004B506865409877C9fA29bfb1ebA929984B9bbC`, 6 decimals). All
31 addresses and runtime hashes come from the published GitHub release manifest
(`evidence/v2.3.0/manifest.json`, matching the release SHA-256 byte-for-byte).

`infra/terraform/mainnet-core-v2.3.0.tfvars.json` contains the matching
`perps_release_manifest_path`, backend/vault bindings, and deployment block
`531403016`. Volume starts at the first whole minute after that block:
`1796729040` (`2026-12-08 11:24 UTC`). Mainnet GitHub Actions workflows
(`deploy-backend.yml`, `deploy-frontend.yml`, `recover-backend.yml`) default to
`config/perps/arbitrum-one-v2.3.0.json` unless overridden by
`MAINNET_PERPS_CORE_MANIFEST`. Applying Terraform or deploying services remains
an explicit operator step.

## Arbitrum Sepolia testnet (`v2.2.0`)

`arbitrum-sepolia-v2.2.0.json` is the current Arbitrum Sepolia (421614) perps
consumer configuration. It selects Core v2.2.0 on Arbitrum Sepolia (421614),
canonical schema 4 and order interface 3, using six-decimal MockUSDG. All 31
addresses and runtime hashes come from the published release manifest, including
`cfdEnginePlanningReader`, `cfdOrderAdmissionValidator`, and
`HousePoolRedemptionMathSidecar` v3.

The frontend registry, backend embedded manifest, workers, Docker and deployment
guards select this file. `infra/terraform/sepolia-core-v2.2.0.tfvars.json` contains
the matching backend/vault bindings and deployment block 335578872. Volume starts
at the first whole minute after that block: 1796588700 (2026-12-06 20:25 UTC).
Terraform defaults remain unbound; applying the overlay is an operator step.

The original release asset is preserved byte-for-byte in
`evidence/v2.2.0/manifest.json`; its SHA-256 matches GitHub's release digest.
`consumer-bundle.json` hashes the app's ABI, SDK and deployment evidence. Its
checksum is the app release's `bundleSha256`; it is an app evidence inventory,
not an upstream compiler archive. The runtime verification records read-only
checks of all 31 contracts at one safe block. ABI provenance separately identifies
compiled source and does not claim bytecode reproduction.

The public AA manifest binds this market with a fresh version and the reviewed
existing paymaster. `evidence/v2.2.0/aa-activation.json` records its runtime hash,
EntryPoint/account policy, signer, pause state, deposit and stake. The paymaster
implementation is unchanged between v2.1.0 and v2.2.0 and contains no market target
bindings. Sponsorship is enabled in the public manifest; the backend must
independently verify the v2.2.0 graph and its native-AA readiness before issuance. See [the integration runbook](../../docs/runbooks/perps-mock-usdg.md)
for the remaining database, worker and AA rollout steps. This source update does
not by itself deploy services, apply Terraform or migrate databases.

Current token metadata is `settlementToken`; the token pin is
`contracts.settlementToken`. Quantities use `Assets` and `AssetAtoms`, AA metadata
uses `settlementToken*`, and environment/Terraform use `PERPS_SETTLEMENT_TOKEN` /
`perps_settlement_token`. MockUSDG supports mint/approve/transfer/deposit without
signed-token authorization or bridge funding. Rewards are not applicable.

## Historical evidence

`mock-usdg-prepared.json` is retained as an inactive parser/safety fixture.
`arbitrum-sepolia-v1.json`, `arbitrum-sepolia-v2.json`,
`arbitrum-sepolia-v3.json`, `arbitrum-sepolia-v2.0.0.json`, `arbitrum-sepolia-v2.1.0.json`,
`evidence/v1.3.1`, `evidence/v2.0.0`, and `evidence/v2.1.0` retain their original deployments.
Historical Terraform overlays, SDK provenance and signed-operation evidence are
not fallback configurations for current consumers.
