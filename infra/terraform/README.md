# Plether AWS infrastructure

The opt-in Arbitrum Sepolia node and private gateway are documented in the
[RPC pilot runbook](../rpc/README.md). They default to disabled and do not
change application RPC URLs. Follow repository `AGENTS.md` for the current
`plether` CLI profile and deployment authentication instructions.

The company AWS account is `932542905614`. Regional infrastructure and state
live in Asia Pacific (Singapore), `ap-southeast-1`.

## Authenticate

Use an MFA-protected console administrator and temporary AWS CLI credentials.
Do not create an IAM access key for a human operator.

```bash
aws login --profile plether-company --region ap-southeast-1
aws sts get-caller-identity --profile plether-company
```

The checked identity must belong to account `932542905614` and must not be the
root user. The pinned Terraform AWS provider does not consume the CLI's
`login_session` profile directly, so export the refreshed temporary credentials
into the current shell before running Terraform:

```bash
eval "$(aws configure export-credentials --profile plether-company --format env)"
```

## Bootstrap state

Run this once after authenticating:

```bash
PLETHER_AWS_PROFILE=plether-company ./bootstrap-state.sh
```

The script refuses any account other than `932542905614`, then creates and
secures the versioned Singapore state bucket.

## Initialize and validate

Terraform `1.16.x` is required.

```bash
terraform init -backend-config=backend.sepolia.hcl
terraform fmt -check -recursive
terraform validate
```

Keep the real Sepolia tfvars outside Git. Every plan must be saved and reviewed
before applying:

```bash
terraform plan -var-file=terraform.tfvars.sepolia -out=sepolia.tfplan
terraform show sepolia.tfplan
```

## Kernel v4 AA deployment

Core Terraform manages the self-hosted Kernel v4 Account Abstraction stack
(EntryPoint v0.9, Alto v1.2.8, AWS KMS verifying-paymaster signer, and the
dual-provider Kernel reconciler). Public sponsorship and ETH-paid fallback are
configured directly through `aa_kernel_profile_json`,
`aa_kernel_sponsorship_json`, `aa_kernel_public_admission`,
`enable_kernel_aa_sponsorship`, and `enable_kernel_aa_eth`.

The own-RPC overlays keep active reconciliation at 2 seconds. Sepolia opts in
to 5-second idle scans. Mainnet retains its active interval for every scan.
Use the protected backend workflow from master with `bootstrap=false` and
`deployment_scope=reconciler`. First select `reconciler_idle=preserve` to
update the image without changing cadence. Confirm `kernel_aa_reconciliation_scan`
logs show fresh verification and `issuance_paused=0`. Review the Terraform
plan for the two scan alarms. ECS ignores Terraform changes to the service's
selected task definition.

To promote the interval, dispatch the same scoped workflow on the same SHA
with `reconciler_idle=5`. It requires the already selected application and log
router digests to match the verified release and the active interval to be
2 seconds. If master has moved, review the intervening changes before staging
another image. Verify the startup log and scan cadence on the running task.

Check active and idle scans, verification age, pauses, and managed RPC volume
before considering a 10-second trial or enabling mainnet. For a cadence
rollback, select `reconciler_idle=2` and keep the deployment overlay in sync
with that setting. This retains both scan alarms. Omitting the setting
also removes those alarms. A cadence change never clears a durable pause.

## Retained runtime images

Application, log-router and Alto repositories have no automatic image-expiration
policy. Their release tags are immutable, forced deletion is disabled, and
Terraform refuses repository destruction. Independently deployed services can
retain older digests across many releases. Digest pins and immutable tags do
not protect an image from ECR lifecycle deletion.

Supply qualified `api_image_digest` and `log_router_image_digest` values when
planning a running stack. Never use a moving tag to initialize a service.
The read-only runtime audit checks live, dormant, scheduled, administration and
approved rollback dependencies, including OCI index children. Its report does
not authorize deletion. Cleanup remains disabled until a separate reviewed
collector can prove complete reference coverage and rollback/grace retention.

Removing the old lifecycle policy preserves remaining images; it does not
restore images that ECR already deleted. Affected services also need a reviewed
deployment using an available image.

Follow the staged [incident-hardening rollout](../../docs/runbooks/incident-hardening-rollout.md)
and [runtime image availability](../../docs/runbooks/runtime-image-availability.md)
instructions before enabling the new operational checks.

## Alchemy credential rollout

Create separate Alchemy apps for Sepolia Ethereum backend traffic, Arbitrum
Sepolia backend traffic, and production browser traffic. Store the two backend
app keys as externally managed SSM SecureStrings (for example,
`/plether/sepolia/rpc-auth-token` and
`/plether/sepolia/perps-rpc-auth-token`) and set the matching `*_ssm_parameter_name`
variables. Configure `rpc_url` and `perps_rpc_url` with the keyless Alchemy
`/v2` base URLs. Terraform injects the keys as bearer tokens without copying
their values into Terraform state.

Apply network and contract-address restrictions to both backend apps. The
allowlist must include every address configured by the deployment: protocol
contracts, both lenses, Multicall3, supported tokens, and the Pyth contract.
Apply exact production-origin restrictions to the browser app. Do not enable
IP restrictions while Fargate tasks use changing public IPs.

Before rotation, configure Alchemy budget/CU alerts at 50%, 75%, and 90%.
After deploying the new credentials, soak for at least 60 minutes while checking
indexer cursors, keeper execution, Pyth endpoints, RPC request/failure alarms,
and the consolidated-worker topology. Revoke the old unrestricted key only
after the soak succeeds, then verify a request with the old key receives an
authentication failure. Keep URL-embedded keys only for the first compatibility
release; remove that path in the next release.

The provider's `allowed_account_ids` guard rejects credentials for the source
account or any account other than `932542905614`.

## LP settlement rollout

LP epoch settlement is restricted to Sepolia. Keep `lp_settlement_mode = "off"`
for the first deployment, provision a dedicated signer key and operations SNS
topic, fund the signer, and then apply `observe`. Active modes require exactly
one consolidated `plether-workers` task and
`lp_settlement_signer_funding_confirmed = true`; set that attestation only
after funding and a successful read-only preflight. Terraform rejects any
other topology.

Before changing from `observe` to `execute`, you must run the deployed keeper
image once with the same environment and secrets as the `plether-keeper`
container in `plether-sepolia-workers`, overriding its command to:

```bash
plether-keeper --lp-settlement-preflight
```

This preflight is read-only: it checks configuration, database/RPC access, and
contract bindings without acquiring the long-lived keeper lock or mutating the
database. Run it as a separate one-shot process; do not replace or stop the
live consolidated worker task. Require exit code zero and the
`lp_settlement_preflight_succeeded` log event. Then review observe-mode
heartbeats, ready backlog, signer balance, and simulated transaction costs;
configure a reviewed non-zero `lp_settlement_max_tx_cost_wei` before applying
`execute`. Do not use a different signer for the preflight, and do not bypass a
failing preflight by changing the task command permanently.
