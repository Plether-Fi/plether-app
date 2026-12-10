# Synthetic mainnet AWS plans: no credentials, live state, deployment or signing.
mock_provider "aws" {
  mock_data "aws_caller_identity" { defaults = { account_id = "111122223333" } }
  mock_data "aws_availability_zones" { defaults = { names = ["ap-southeast-1a", "ap-southeast-1b"] } }
  mock_data "aws_ami" { defaults = { id = "ami-0123456789abcdef0" } }
  mock_data "aws_kms_key" {
    defaults = { arn = "arn:aws:kms:ap-southeast-1:111122223333:key/11111111-1111-1111-1111-111111111111" }
  }
  mock_data "aws_ec2_managed_prefix_list" {
    defaults = { id = "pl-31a34658" }
  }
  mock_resource "aws_cloudfront_distribution" {
    override_during = plan
    defaults        = { id = "E1234567890ABC", domain_name = "d222222abcdef8.cloudfront.net" }
  }
  mock_resource "aws_iam_role" {
    override_during = plan
    defaults        = { arn = "arn:aws:iam::111122223333:role/synthetic-mainnet-role" }
  }
  mock_resource "aws_kms_key" {
    override_during = plan
    defaults        = { arn = "arn:aws:kms:ap-southeast-1:111122223333:key/22222222-2222-2222-2222-222222222222" }
  }
  mock_resource "aws_cloudwatch_log_group" {
    override_during = plan
    defaults        = { arn = "arn:aws:logs:ap-southeast-1:111122223333:log-group:/ecs/plether-mainnet" }
  }
  mock_resource "aws_security_group" {
    override_during = plan
    defaults        = { id = "sg-0123456789abcdef0" }
  }
  mock_resource "aws_lb" {
    override_during = plan
    defaults        = { arn = "arn:aws:elasticloadbalancing:ap-southeast-1:111122223333:loadbalancer/app/plether-mainnet/1111111111111111", arn_suffix = "app/plether-mainnet/1111111111111111", dns_name = "plether-mainnet.ap-southeast-1.elb.amazonaws.com", zone_id = "Z1LMS91P8CMLE5" }
  }
  mock_resource "aws_lb_target_group" {
    override_during = plan
    defaults        = { arn = "arn:aws:elasticloadbalancing:ap-southeast-1:111122223333:targetgroup/plether-mainnet/0123456789abcdef", arn_suffix = "targetgroup/plether-mainnet/0123456789abcdef" }
  }
  mock_resource "aws_lb_listener" {
    override_during = plan
    defaults        = { arn = "arn:aws:elasticloadbalancing:ap-southeast-1:111122223333:listener/app/plether-mainnet/1111111111111111/2222222222222222" }
  }
  mock_resource "aws_instance" {
    override_during = plan
    defaults        = { arn = "arn:aws:ec2:ap-southeast-1:111122223333:instance/i-0123456789abcdef0", private_ip = "10.0.1.42" }
  }
  mock_resource "aws_ecr_repository" {
    override_during = plan
    defaults        = { arn = "arn:aws:ecr:ap-southeast-1:111122223333:repository/plether-api", repository_url = "111122223333.dkr.ecr.ap-southeast-1.amazonaws.com/plether-api" }
  }
  mock_resource "aws_ssm_document" {
    override_during = plan
    defaults        = { arn = "arn:aws:ssm:ap-southeast-1:111122223333:document/plether-mainnet-rpc-node-admin" }
  }
  mock_resource "aws_ssm_parameter" {
    override_during = plan
    defaults        = { arn = "arn:aws:ssm:ap-southeast-1:111122223333:parameter/plether/mainnet/mock" }
  }
}

variables {
  expected_aws_account_id                              = "111122223333"
  environment                                          = "mainnet"
  chain_id                                             = "1"
  perps_chain_id                                       = "42161"
  api_image_digest                                     = "sha256:1111111111111111111111111111111111111111111111111111111111111111"
  log_router_image_digest                              = "sha256:2222222222222222222222222222222222222222222222222222222222222222"
  api_hostname                                         = "api.plether.com"
  alb_certificate_arn                                  = "arn:aws:acm:ap-southeast-1:111122223333:certificate/11111111-1111-1111-1111-111111111111"
  alb_origin_secret_header_value                       = "0123456789abcdef0123456789abcdef0123456789abcdef"
  cors_origins                                         = "https://app.plether.com"
  operations_alarm_sns_topic_arn                       = "arn:aws:sns:ap-southeast-1:111122223333:plether-mainnet-operations"
  enable_incident_observer                             = false
  incident_escalation_sns_topic_arn                    = "arn:aws:sns:ap-southeast-1:111122223333:plether-mainnet-operations"
  rpc_request_rate_warning_threshold                   = 225000
  rpc_request_rate_critical_threshold                  = 275000
  rpc_url                                              = "https://eth-mainnet.g.alchemy.com/v2"
  perps_rpc_url                                        = "https://arb-mainnet.g.alchemy.com/v2"
  rpc_auth_token_ssm_parameter_name                    = "/plether/mainnet/rpc-auth-token"
  perps_rpc_auth_token_ssm_parameter_name              = "/plether/mainnet/perps-rpc-auth-token"
  pyth_api_key_ssm_parameter_name                      = "/plether/mainnet/pyth-api-key"
  keeper_private_key_ssm_parameter_name                = "/plether/mainnet/keeper-private-key"
  oracle_updater_private_key_ssm_parameter_name        = "/plether/mainnet/oracle-updater-private-key"
  liquidation_keeper_private_key_ssm_parameter_name    = "/plether/mainnet/liquidation-keeper-private-key"
  database_url_ssm_parameter_name                      = "/plether/mainnet/database-url"
  posthog_otlp_authorization_header_ssm_parameter_name = "/plether/mainnet/posthog-otlp-authorization-header"
  aa_proxy_origin_token_ssm_parameter_name             = "/plether/mainnet/aa-proxy-origin-token"
  consolidate_workers                                  = true
  provision_self_hosted_aa                             = true
  alto_rpc_url_ssm_parameter_name                      = "/plether/mainnet/alto-rpc-url"
  alto_executor_private_keys_ssm_parameter_name        = "/plether/mainnet/alto-executor-private-keys"
  alto_utility_private_key_ssm_parameter_name          = "/plether/mainnet/alto-utility-private-key"
  aa_reconciler_secondary_rpc_url_ssm_parameter_name   = "/plether/mainnet/aa-reconciler-secondary-rpc-url"
  aa_reconciler_max_safe_lag_seconds                   = "600"
  db_engine_version                                    = "16.4"
  db_manage_master_user_password                       = true
  db_allocated_storage                                 = 20
  db_storage_type                                      = "gp3"
  db_storage_encrypted                                 = true
  db_backup_retention_days                             = 14
  db_deletion_protection                               = true
  db_skip_final_snapshot                               = false
  db_final_snapshot_identifier                         = "plether-mainnet-final-test"
}

run "mainnet_baseline_enforces_security_observability_and_full_parity" {
  command = plan

  assert {
    condition = (
      length(aws_ssm_parameter.keeper_private_key) == 0 &&
      length(aws_ssm_parameter.oracle_updater_private_key) == 0 &&
      length(aws_ssm_parameter.liquidation_keeper_private_key) == 0 &&
      length(aws_ssm_parameter.database_url) == 0 &&
      length(aws_ssm_parameter.posthog_otlp_authorization_header) == 0 &&
      length(aws_ssm_parameter.aa_proxy_origin_token) == 0
    )
    error_message = "Mainnet must keep all hot-wallet keys, DB credentials, and tokens out of Terraform state."
  }

  assert {
    condition = (
      !contains(local.github_actions_oidc_subjects, "repo:Plether-Fi/plether-app:ref:refs/heads/master") &&
      !anytrue([for s in local.github_actions_oidc_subjects : endswith(s, "-sepolia") || strcontains(s, "sepolia")]) &&
      contains(local.github_actions_oidc_subjects, "repo:Plether-Fi/plether-app:environment:backend-admin-mainnet") &&
      contains(local.github_actions_oidc_subjects, "repo:Plether-Fi/plether-app:environment:db-admin-mainnet")
    )
    error_message = "Mainnet OIDC deploy role must trust only protected mainnet GitHub Environments."
  }

  assert {
    condition = (
      !strcontains(aws_iam_role_policy.ecs_execution_ssm.policy, "parameter/plether/mainnet/*") &&
      !strcontains(aws_iam_role_policy.github_deploy.policy, "parameter/plether/mainnet/*")
    )
    error_message = "Neither ECS execution nor GitHub deploy roles may hold wildcard SSM read access."
  }

  assert {
    condition = (
      aws_lb.api.drop_invalid_header_fields == true &&
      aws_lb.api.enable_deletion_protection == true &&
      aws_lb_listener.https[0].default_action[0].type == "fixed-response" &&
      length(aws_lb_listener_rule.https_origin_authenticated) == 1
    )
    error_message = "Mainnet ALB must enforce HTTPS, drop invalid headers, enable deletion protection, and lock down origin access."
  }

  assert {
    condition = (
      aws_db_instance.postgres.manage_master_user_password == true &&
      aws_db_instance.postgres.auto_minor_version_upgrade == false &&
      aws_db_instance.postgres.performance_insights_enabled == true &&
      aws_db_instance.postgres.storage_encrypted == true &&
      length(aws_db_event_subscription.postgres) == 1
    )
    error_message = "Mainnet Single-AZ RDS must enable encryption, AWS-managed master password, controlled upgrades, Performance Insights, and SNS event subscriptions."
  }

  assert {
    condition = (
      length(aws_ecs_service.alto) == 1 &&
      length(aws_ecs_service.aa_reconciler) == 1 &&
      local.alto_safe_mode == false &&
      local.alto_ecr_image_tag == "v1.2.8-arm64-b37c5697bc53" &&
      length(aws_ecs_service.protection_worker) == 1 &&
      length(aws_cloudwatch_metric_alarm.vault_indexer_heartbeat_missing) == 1 &&
      aws_cloudwatch_metric_alarm.alb_unhealthy_hosts.alarm_name == "plether-mainnet-api-alb-unhealthy-hosts" &&
      contains(aws_cloudwatch_metric_alarm.alb_5xx.ok_actions, var.operations_alarm_sns_topic_arn) &&
      aws_cloudwatch_metric_alarm.rpc_request_rate_warning.threshold == 225000
    )
    error_message = "Mainnet must provision Kernel v4 AA/Alto v1.2.8 with standard EntryPoint validation, protection worker, vault-indexer alarms, ALB unhealthy-host alarm, calibrated RPC alarms, and OK email recovery actions."
  }
}

run "mainnet_supports_self_hosted_arbitrum_one_rpc" {
  command = plan
  variables {
    provision_sepolia_rpc = true
    sepolia_rpc = {
      ami_id                   = "ami-0123456789abcdef0"
      nitro_image              = "offchainlabs/nitro-node@sha256:aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"
      snapshot_url             = "https://snapshot.arbitrum.foundation/arb1/2026-10-20-dbd26a00/"
      snapshot_metadata_sha256 = "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb"
      hostname                 = "rpc-internal.mainnet.plether.com"
      certificate_arn          = "arn:aws:acm:ap-southeast-1:111122223333:certificate/11111111-1111-1111-1111-111111111111"
      parent_parameter         = "/plether/mainnet/rpc-node/parent"
      gateway_token_parameter  = "/plether/mainnet/rpc-node/gateway-token"
      backup_url_parameter     = "/plether/mainnet/rpc-node/backup-url"
      gateway_image            = "111122223333.dkr.ecr.ap-southeast-1.amazonaws.com/plether-rpc-gateway-mainnet@sha256:cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc"
    }
  }
  assert {
    condition = (
      aws_ecr_repository.rpc_gateway[0].name == "plether-rpc-gateway-mainnet" &&
      aws_cloudwatch_log_group.rpc_node[0].name == "/plether/mainnet/rpc-node" &&
      aws_iam_role.rpc_admin[0].name == "plether-mainnet-rpc-admin" &&
      aws_cloudwatch_metric_alarm.rpc_primary_unhealthy[0].alarm_name == "plether-mainnet-rpc-primary-unhealthy"
    )
    error_message = "Mainnet self-hosted RPC must use mainnet-scoped ECR, logs, IAM, and alarm names."
  }
}

run "mainnet_rejects_inline_plaintext_private_keys" {
  command = plan
  variables {
    keeper_private_key = "0x1111111111111111111111111111111111111111111111111111111111111111"
  }
  expect_failures = [terraform_data.secrets_boundary_guard]
}

run "mainnet_rejects_missing_https_certificate" {
  command = plan
  variables {
    alb_certificate_arn = ""
    api_hostname        = ""
  }
  expect_failures = [aws_lb.api]
}

run "mainnet_rejects_testnet_faucet_and_margin_funding" {
  command = plan
  variables {
    testnet_margin_funding_enabled = true
  }
  expect_failures = [terraform_data.secrets_boundary_guard]
}

run "mainnet_rejects_v8_entrypoint" {
  command = plan
  variables {
    alto_entrypoint_address = "0x4337084D9E255Ff0702461CF8895CE9E3b5Ff108"
  }
  expect_failures = [terraform_data.self_hosted_aa_guard]
}

run "mainnet_rejects_shared_secondary_rpc" {
  command = plan
  variables {
    aa_reconciler_secondary_rpc_url_ssm_parameter_name = "/plether/mainnet/perps-rpc-url"
  }
  expect_failures = [terraform_data.self_hosted_aa_guard]
}

run "mainnet_supports_cloudfront_api_accelerator" {
  command = plan
  variables {
    enable_api_cloudfront              = true
    restrict_alb_to_cloudfront         = true
    api_cloudfront_aliases             = ["edge-api.plether.com"]
    api_cloudfront_acm_certificate_arn = "arn:aws:acm:us-east-1:111122223333:certificate/11111111-1111-1111-1111-111111111111"
  }
  assert {
    condition = (
      length(aws_cloudfront_distribution.api) == 1 &&
      aws_cloudfront_distribution.api[0].viewer_certificate[0].minimum_protocol_version == "TLSv1.2_2021" &&
      aws_cloudfront_distribution.api[0].viewer_certificate[0].ssl_support_method == "sni-only" &&
      output.api_cloudfront_url == "https://edge-api.plether.com"
    )
    error_message = "Mainnet CloudFront custom-domain mode must enforce TLSv1.2_2021 SNI and expose the custom alias URL."
  }

  assert {
    condition = contains(
      [
        for container in jsondecode(aws_ecs_task_definition.workers[0].container_definitions) :
        one([
          for env in container.environment :
          env.value if env.name == "PERPS_ORACLE_UPDATER_BACKEND_URL"
        ])
        if container.name == "plether-oracle-worker"
      ],
      "https://edge-api.plether.com"
    )
    error_message = "Mainnet plether-oracle-worker must route PERPS_ORACLE_UPDATER_BACKEND_URL through the CloudFront custom alias when enable_api_cloudfront is enabled."
  }

  assert {
    condition = contains(
      flatten([
        for container in jsondecode(aws_ecs_task_definition.workers[0].container_definitions) :
        [for secret in container.secrets : secret.name]
        if container.name == "plether-oracle-worker"
      ]),
      "ALB_ORIGIN_SECRET"
    )
    error_message = "Mainnet plether-oracle-worker must receive ALB_ORIGIN_SECRET when alb_origin_secret_header_value is configured."
  }
}

run "mainnet_kernel_aa_passes_self_hosted_aa_guard_and_requires_deployed_manifest" {
  command = plan
  variables {
    alto_entrypoint_simulation_contract_v9 = "0x1111111111111111111111111111111111111111"
    alto_pimlico_simulation_contract       = "0x2222222222222222222222222222222222222222"
    alto_desired_count                     = 1
    aa_reconciler_desired_count            = 1
    aa_kernel_public_admission             = true
    enable_kernel_aa_eth                   = true
    enable_kernel_aa_sponsorship           = true
    aa_kernel_profile_json                 = "{\"deployment\":\"kernel-mainnet-direct-v1\",\"chainId\":42161,\"entryPoint\":\"0x433709009b8330fda32311df1c2afa402ed8d009\",\"entryPointVersion\":\"0.9\",\"entryPointCodeHash\":\"0x366bdda453c3f5701b236ddf48347220c1ea6404a7f01861d79a30d25bb6eb74\",\"accountVersion\":\"kernel-v4-uups\",\"accountIndex\":0,\"accountCodeHash\":\"0xaaa52c8cc8a0e3fd27ce756cc6b4e70c51423e9b597b11f32d3e49f8b1fc890d\",\"factory\":\"0xa299a4efee7bbfb2ea5668b30218c45fff78356c\",\"factoryCodeHash\":\"0x0813fbfc2432a3ea3f7c06a1ac6a7a118faba748ab602aa711f567f212958426\",\"implementation\":\"0xc842fe2ac44046ae3cef033a16c67a9bc287cbd2\",\"implementationCodeHash\":\"0x737c9e5a1dad75884b0356764e4ef77d1c025d704a9cc755d4c72b54a0608a8e\",\"validator\":\"0x439cde78158d8d5249395e40467b44182d57e4ec\",\"validatorCodeHash\":\"0x9ceb47b953e8d105f632c46394c66b9a4498cbea889fd45feab855feed4608fe\"}"
    aa_kernel_sponsorship_json             = "{\"paymaster\":\"0x9ff288e30489c4e29b13d6ba960612b5d6db8d50\",\"paymasterCodeHash\":\"0x0ff0bb843a663a4a22dbcc64b2efda8654eca777298d867a812db9073cd8c115\",\"policyId\":\"0x1111111111111111111111111111111111111111111111111111111111111111\",\"signerAddress\":\"0x2222222222222222222222222222222222222222\",\"deploymentBlock\":300000000,\"deploymentBlockHash\":\"0x3333333333333333333333333333333333333333333333333333333333333333\",\"minDepositWei\":\"100000000000000000\",\"verificationGasLimit\":150000,\"validitySeconds\":180,\"budget\":{\"maxCostWei\":\"5000000000000000\",\"accountOutstandingWei\":\"20000000000000000\",\"clientOutstandingWei\":\"20000000000000000\",\"globalOutstandingWei\":\"100000000000000000\",\"accountHourlyWei\":\"50000000000000000\",\"globalHourlyWei\":\"500000000000000000\",\"globalDailyWei\":\"1000000000000000000\"},\"canaryOwners\":[]}"
  }
  # Proves alto.tf and self_hosted_aa_guard accept chainId 42161 on mainnet while
  # deployment_target_guard still blocks activation without a deployed mainnet Core manifest.
  expect_failures = [terraform_data.deployment_target_guard]
}

run "mainnet_accepts_deployed_arbitrum_one_v230_manifest_and_bindings" {
  command = plan
  variables {
    perps_release_manifest_path         = "../../config/perps/arbitrum-one-v2.3.0.json"
    perps_chain_id                      = "42161"
    perps_settlement_token              = "0x004B506865409877C9fA29bfb1ebA929984B9bbC"
    perps_order_router                  = "0x485703D16fE36369c134dEe2A61c057733E7830f"
    perps_order_lifecycle_book          = "0xE3452be7c1703c3f16fD80fCaEB61732F43bDAA6"
    perps_cfd_engine                    = "0x8F21285D61A401aca4DB69e042f991Ac3bAEe602"
    perps_margin_clearinghouse          = "0x009Be4f9b826d0eF4D19975FB6c40b8b5A39AEF8"
    perps_house_pool                    = "0x128f195B92b50db1eEBCbBd249d5C5e946DCd786"
    perps_plether_oracle                = "0xe6f96A8Ef05aEe09Cc870D9Ebaff9D2874a81ca3"
    perps_senior_vault                  = "0xD9EE316806F230DC687c97908844A1E765C58236"
    perps_junior_vault                  = "0x28cb1A0a534302f4B63775467aC0b7188Cb506f3"
    perps_settlement_monitor_lens       = "0xD092E80884cD98ea1Bf9022A8a710a175562aa64"
    perps_cfd_engine_settlement_sidecar = "0xD2153F5Eeb05ba79DaE41fBAB67A8cA72e795BCA"
    perps_cfd_engine_lens               = "0xfED1D3F433d74148F9C04b34ed6d49752f34ff8E"
    perps_account_lens                  = "0x17eC59e7284CB9fb17B5625153c6Af7f58708981"
    vault_history_house_pool_address    = "0x128f195B92b50db1eEBCbBd249d5C5e946DCd786"
    vault_history_senior_vault_address  = "0xD9EE316806F230DC687c97908844A1E765C58236"
    vault_history_junior_vault_address  = "0x28cb1A0a534302f4B63775467aC0b7188Cb506f3"
    vault_history_deployment_block      = "531403016"
    perps_indexer_start_block           = "531403016"
  }

  assert {
    condition     = local.runtime_perps_release_manifest_path == "/app/config/perps/arbitrum-one-v2.3.0.json"
    error_message = "Mainnet must mount the pinned Arbitrum One v2.3.0 manifest path into ECS workers."
  }

  assert {
    condition = contains(
      [
        for container in jsondecode(aws_ecs_task_definition.workers[0].container_definitions) :
        one([
          for env in container.environment :
          env.value if env.name == "PERPS_RELEASE_MANIFEST"
        ])
        if container.name == "plether-oracle-worker"
      ],
      "/app/config/perps/arbitrum-one-v2.3.0.json"
    )
    error_message = "Mainnet plether-oracle-worker must receive PERPS_RELEASE_MANIFEST=/app/config/perps/arbitrum-one-v2.3.0.json."
  }
}

run "mainnet_accepts_arbitrum_one_safe_lag" {
  command = plan
  variables {
    perps_chain_id                     = "42161"
    aa_reconciler_max_safe_lag_seconds = "1800"
  }

  assert {
    condition     = var.aa_reconciler_max_safe_lag_seconds == "1800"
    error_message = "Mainnet Arbitrum One must accept up to 1800s safe-head lag for Ethereum L1 finality cadence."
  }
}

run "mainnet_rejects_excessive_safe_lag" {
  command = plan
  variables {
    perps_chain_id                     = "42161"
    aa_reconciler_max_safe_lag_seconds = "1801"
  }

  expect_failures = [var.aa_reconciler_max_safe_lag_seconds]
}

run "mainnet_supports_divisions_registration_with_external_ssm_secrets" {
  command = plan
  variables {
    enable_divisions_registration                              = true
    discord_oauth_client_id                                    = "123456789012345678"
    discord_oauth_callback_url                                 = "https://insights.plether.com/api/insights/v1/divisions/registrations/discord/callback"
    insights_registration_public_origin                        = "https://insights.plether.com"
    turnstile_expected_hostname                                = "insights.plether.com"
    turnstile_expected_action                                  = "competition_registration"
    insights_registration_origin_token_ssm_parameter_name      = "/plether/mainnet/insights-registration-origin-token"
    insights_registration_origin_token_next_ssm_parameter_name = "/plether/mainnet/insights-registration-origin-token-next"
    turnstile_secret_key_ssm_parameter_name                    = "/plether/mainnet/turnstile-secret-key"
    insights_registration_email_hmac_key_ssm_parameter_name    = "/plether/mainnet/insights-registration-email-hmac-key"
  }

  assert {
    condition = (
      length(aws_ssm_parameter.insights_registration_origin_token) == 0 &&
      length(aws_ssm_parameter.insights_registration_origin_token_next) == 0 &&
      length(aws_ssm_parameter.turnstile_secret_key) == 0 &&
      length(aws_ssm_parameter.x_oauth_client_secret) == 0 &&
      length(aws_ssm_parameter.insights_registration_email_keys) == 0 &&
      length(aws_ssm_parameter.insights_registration_email_hmac_key) == 0
    )
    error_message = "Mainnet Divisions registration must keep all registration secrets out of Terraform state."
  }

  assert {
    condition = alltrue([
      for secret_name in [
        "DISCORD_OAUTH_CLIENT_SECRET",
        "INSIGHTS_REGISTRATION_ORIGIN_TOKEN",
        "INSIGHTS_REGISTRATION_ORIGIN_TOKEN_NEXT",
        "TURNSTILE_SECRET_KEY",
        "INSIGHTS_REGISTRATION_EMAIL_HMAC_KEY_BASE64",
      ] :
      contains(
        flatten([
          for container in jsondecode(aws_ecs_task_definition.api.container_definitions) :
          [for secret in container.secrets : secret.name]
          if container.name == "plether-api"
        ]),
        secret_name
      )
    ])
    error_message = "Mainnet plether-api task definition must receive all external SSM secrets required for Divisions registration."
  }

  assert {
    condition = (
      strcontains(aws_iam_role_policy.api_execution_ssm.policy, "parameter/plether/mainnet/discord-oauth-client-secret") &&
      strcontains(aws_iam_role_policy.api_execution_ssm.policy, "parameter/plether/mainnet/insights-registration-origin-token") &&
      strcontains(aws_iam_role_policy.api_execution_ssm.policy, "parameter/plether/mainnet/turnstile-secret-key") &&
      strcontains(aws_iam_role_policy.api_execution_ssm.policy, "parameter/plether/mainnet/insights-registration-email-hmac-key") &&
      !strcontains(aws_iam_role_policy.api_execution_ssm.policy, "parameter/plether/mainnet/*")
    )
    error_message = "Mainnet API execution IAM policy must grant exact SSM read access for Divisions registration secrets without wildcards."
  }
}

run "mainnet_rejects_divisions_registration_without_external_ssm_secrets" {
  command = plan
  variables {
    enable_divisions_registration       = true
    discord_oauth_client_id             = "123456789012345678"
    discord_oauth_callback_url          = "https://insights.plether.com/api/insights/v1/divisions/registrations/discord/callback"
    insights_registration_public_origin = "https://insights.plether.com"
    turnstile_expected_hostname         = "insights.plether.com"
  }

  expect_failures = [
    terraform_data.secrets_boundary_guard,
    aws_ecs_task_definition.api,
  ]
}

run "mainnet_rejects_inline_insights_registration_secrets" {
  command = plan
  variables {
    insights_registration_origin_token = "K7m2Q9vL4xR8pC3nW6tY1sD5fH0jB7uE"
  }

  expect_failures = [terraform_data.secrets_boundary_guard]
}
