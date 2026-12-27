# Apply after the deployment/release overlays.
# The gateway retains Alchemy as fallback. Preserve the original perps-rpc-url
# parameter so a later Terraform apply keeps the independent backup origin.
application_rpc_url_ssm_parameter_name  = "/plether/mainnet/app-rpc-url"
perps_rpc_auth_token_ssm_parameter_name = "/plether/mainnet/rpc-gateway-token"

# Post-cutover scan cadence only. Confirmation depths, batching, gas budgets,
# oracle publication and LP settlement policy keep their existing settings.
keeper_poll_seconds             = "1"
keeper_idle_poll_seconds        = "1"
liquidation_worker_poll_seconds = "2"
protection_worker_poll_seconds  = "2"
perps_indexer_poll_seconds      = "2"
aa_reconciler_poll_seconds      = "2"
# Keep the active cadence for idle scans pending Sepolia validation.
aa_reconciler_idle_poll_seconds = null
