module Main (main) where

import Control.Concurrent (forkIO)
import Control.Exception (SomeException, SomeAsyncException, try, fromException, throwIO)
import Control.Monad (unless, when)
import Data.Foldable (for_)
import Data.Maybe (isJust)
import qualified Data.Text as T
import Network.HTTP.Client (newManager)
import Network.HTTP.Client.TLS (tlsManagerSettings)
import qualified Plether.AA.Kernel as Kernel
import Plether.AA.KernelGateway (KernelGatewayConfig (kgcPrimaryRpcUrl, kgcProfile), loadKernelGatewayConfig)
import Plether.AA.KernelReconciler (ensureKernelReconcilerSchema)
import Plether.AA.Policy (newRateLimiter)
import Plether.AA.Readiness (newReadiness)
import Plether.Api (appWithKernelAa)
import Plether.Api.BackgroundWorkers (StartupPolicy (..), resolveStartupPolicy)
import Plether.Cache (newAppCache)
import Plether.Config (Config (..), loadConfig)
import Plether.Database (backgroundDbPoolMaxConnections, newDbPool, newDbPoolWithMaxConnections, withDb)
import Plether.Database.AaRateLimit (ensureAaRateLimitSchema)
import Plether.Database.Diagnostics (startDbDiagnostics)
import Plether.Database.KernelOperation (ensureKernelOperationSchema)
import Plether.Database.Insights (ensureInsightsSchema)
import Plether.Insights.DivisionsLive (ensureDivisionsLiveSchemaForChain)
import Plether.Database.Protection (ensureProtectionSchema)
import Plether.Database.Schema (ensureBasketSnapshotSchema, ensurePerpsHistorySchema, ensureTestnetFaucetSchema, ensurePerpsExecutionProgressSchema)
import Plether.Database.VaultActivity (ensureVaultActivitySchema)
import Plether.Database.VaultPerformance (ensureVaultPerformanceSchema)
import Plether.Ethereum.Client (RpcClientOptions (..), newClientWithOptions)
import Plether.Ethereum.LogRange (defaultReconcilerBatchBlocks)
import Plether.Handlers.InsightsExecution (ensureTxSenderCacheTable)
import Plether.Handlers.InsightsInfra (initInfraStartTime)
import Plether.Handlers.InsightsRegistration (initializeInsightsRegistration)
import Plether.Handlers.DivisionsRegistration (ensureDivisionsSchema, loadDivisionsDiscordConfig)
import Plether.Handlers.TestnetFaucetGuard (newFaucetGuardState)
import Plether.Database.TestnetFunding (ensureMarginFundingSchema)
import qualified Plether.Legal.TermsAcceptance as LegalTerms
import qualified Plether.Referrals as Referrals
import qualified Plether.Passkeys.Names as PasskeyNames
import Plether.Handlers.TestnetMarginFunding (startMarginFundingProcessor)
import Plether.Indexer (IndexerConfig (..), startIndexer)
import Plether.Insights.Registration.Cleanup (startRegistrationCleanupWith)
import Plether.Logging (field, logError, logInfo, logWarn)
import Plether.Pyth.History (BasketIngestorConfig (..), startBasketHistoryIngestor)
import qualified Plether.Perps.Manifest as Manifest
import Plether.Perps.Release (verifyPerpsV3ReleaseBindings)
import Plether.RequestLogging (newRequestLoggingMiddleware)
import Plether.Server
  ( apiServerOptions
  , maxConcurrentChartRequests
  , maxConcurrentForegroundRequests
  , maxConcurrentLongPollRequests
  , newConcurrencyLimitMiddleware
  )
import Plether.Vaults.PerformanceIndexer
  ( VaultPerformanceIndexerConfig (..)
  , startVaultPerformanceIndexer
  )
import System.Exit (exitFailure)
import System.Environment (lookupEnv)
import System.Timeout (timeout)
import VaultReturnWorker (startVaultReturnWorker)
import Web.Scotty (middleware, scottyOpts)

main :: IO ()
main = do
  initInfraStartTime
  eConfig <- loadConfig

  case eConfig of
    Left err ->
      logError
        "api_configuration_invalid"
        "API configuration is invalid"
        [field "error" err]
        >> exitFailure
    Right cfg -> do
      kernelAa <- loadKernelGatewayConfig >>= either (ioError . userError . T.unpack) pure
      workersFlag <- lookupEnv "API_BACKGROUND_WORKERS_ENABLED"
      startupPolicy <- either (ioError . userError) pure $
        resolveStartupPolicy workersFlag
      let backgroundWorkersEnabled = spBackgroundWorkersEnabled startupPolicy
      for_ kernelAa $ \gateway -> do
        unless (Manifest.releaseIsDeployed && cfgPerpsChainId cfg == Manifest.releaseChainId
          && cfgPerpsChainId cfg `elem` ([421614, 42161] :: [Integer])
          && Kernel.kpChainId (kgcProfile gateway) == cfgPerpsChainId cfg) $
          ioError $ userError "Kernel AA requires verified Arbitrum Perps release bindings matching PERPS_CHAIN_ID"
        unless (isJust (cfgDatabaseUrl cfg)) $
          ioError $ userError "Kernel AA requires DATABASE_URL"
      manager <- newManager tlsManagerSettings
      let perpsRpcUrl = maybe (cfgPerpsRpcUrl cfg) kgcPrimaryRpcUrl kernelAa
      perpsClient <-
        newClientWithOptions $
          RpcClientOptions perpsRpcUrl (cfgPerpsRpcAuthToken cfg) "api-perps"
      when Manifest.releaseIsDeployed $ do
        case (cfgPerpsChainId cfg, cfgPerpsOrderLifecycleBook cfg) of
          (chainId, Just _) | chainId `elem` ([421614, 42161] :: [Integer]) -> do
            releaseVerification <-
              verifyPerpsV3ReleaseBindings
                perpsClient
                (cfgPerpsChainId cfg)
                (cfgPerpsOrderRouter cfg)
                (cfgPerpsOrderLifecycleBook cfg)
                (cfgPerpsCfdEngine cfg)
                (cfgPerpsMarginClearinghouse cfg)
                (cfgPerpsHousePool cfg)
                (cfgPerpsIndexerStartBlock cfg)
            case releaseVerification of
              Left failure ->
                ioError $ userError $ "Bounded V2 release verification failed: " <> T.unpack failure
              Right blockNumber ->
                logInfo
                  "perps_v2_release_verified"
                  "Bounded V2 contract bindings and runtime hashes are verified"
                  [ field "block_number" blockNumber
                  , field "order_router" $ cfgPerpsOrderRouter cfg
                  , field "order_lifecycle_book" $ cfgPerpsOrderLifecycleBook cfg
                  ]
          _ -> pure ()
      (mPool, mBackgroundPool) <- case cfgDatabaseUrl cfg of
        Just dbUrl -> do
          pool <- newDbPool dbUrl
          mWorkerPool <-
            if backgroundWorkersEnabled
              then Just <$> newDbPoolWithMaxConnections backgroundDbPoolMaxConnections dbUrl
              else pure Nothing
          withDb pool LegalTerms.ensureSchema
          withDb pool Referrals.ensureSchema
          when Manifest.releaseIsDeployed $ do
            withDb pool ensureBasketSnapshotSchema
            withDb pool ensurePerpsHistorySchema
            progressSchema <- try $ timeout 2_000_000 $ withDb pool ensurePerpsExecutionProgressSchema
            case progressSchema of
              Right (Just ()) -> pure ()
              Left (err :: SomeException) | Just cancellation <- (fromException err :: Maybe SomeAsyncException) -> throwIO cancellation
              _ -> logWarn "execution_progress_schema_unavailable" "Optional execution progress schema unavailable; canonical history continues" []
            withDb pool $ ensureDivisionsLiveSchemaForChain (cfgPerpsChainId cfg)
            withDb pool ensureProtectionSchema
            withDb pool ensureTestnetFaucetSchema
            withDb pool ensureMarginFundingSchema
            withDb pool PasskeyNames.ensureSchema
            withDb pool ensureVaultPerformanceSchema
            withDb pool ensureVaultActivitySchema
            withDb pool ensureAaRateLimitSchema
            withDb pool ensureTxSenderCacheTable
            for_ kernelAa $ \_ -> withDb pool $ \conn -> do
              ensureKernelOperationSchema conn
              ensureKernelReconcilerSchema conn
            withDb pool $ \conn ->
              ensureInsightsSchema
                conn
                (cfgInsightsCompetitionRules cfg)
                (cfgPerpsChainId cfg)
                (cfgPerpsOrderRouter cfg)
                (cfgPerpsSettlementToken cfg)
                (cfgPerpsMarginClearinghouse cfg)
                (cfgPerpsAccountLens cfg)
                (cfgInsightsCompetitionReleaseManifest cfg)
            registrationInitialization <- initializeInsightsRegistration pool perpsClient cfg
            either (ioError . userError) pure registrationInitialization
          _ <- startDbDiagnostics pool dbUrl
          logInfo
            "api_database_ready"
            "Database schemas are ready"
            [ field "history_enabled" True
            ]
          for_ mWorkerPool $ \backgroundPool -> do
            let indexerCfg = IndexerConfig
                  { icRpcUrl = cfgRpcUrl cfg
                  , icRpcAuthToken = cfgRpcAuthToken cfg
                  , icDeployments = cfgDeployments cfg
                  , icStartBlock = cfgIndexerStartBlock cfg
                  , icBatchSize = defaultReconcilerBatchBlocks
                  , icPollInterval = 12000000
                  }
            _ <- forkIO $ startIndexer manager backgroundPool indexerCfg
            when Manifest.releaseIsDeployed $ do
              let vaultHistoryCfg =
                    VaultPerformanceIndexerConfig
                      { vpicChainId = cfgPerpsChainId cfg
                      , vpicAssetAddress = cfgPerpsSettlementToken cfg
                      , vpicHousePoolAddress = cfgVaultHistoryHousePoolAddress cfg
                      , vpicSeniorVaultAddress = cfgVaultHistorySeniorVaultAddress cfg
                      , vpicJuniorVaultAddress = cfgVaultHistoryJuniorVaultAddress cfg
                      , vpicDeploymentBlock = cfgVaultHistoryDeploymentBlock cfg
                      , vpicConfirmations = cfgVaultHistoryConfirmations cfg
                      }
              logInfo
                "vault_performance_indexer_started"
                "Vault performance indexer started"
                [ field "chain_id" $ vpicChainId vaultHistoryCfg
                , field "house_pool" $ vpicHousePoolAddress vaultHistoryCfg
                , field "deployment_block" $ vpicDeploymentBlock vaultHistoryCfg
                , field "confirmations" $ vpicConfirmations vaultHistoryCfg
                ]
              vaultIndexerClient <-
                newClientWithOptions $
                  RpcClientOptions
                    (cfgPerpsRpcUrl cfg)
                    (cfgPerpsRpcAuthToken cfg)
                    "vault-indexer"
              _ <-
                forkIO $
                  startVaultPerformanceIndexer
                    vaultIndexerClient
                    vaultIndexerClient
                    backgroundPool
                    vaultHistoryCfg
              _ <- forkIO $ startVaultReturnWorker cfg
              when (cfgPythIngestionEnabled cfg) $ do
                let basketCfg = BasketIngestorConfig
                      { bicBenchmarksUrl = cfgPythBenchmarksUrl cfg
                      , bicHistoryUrl = cfgPythHistoryUrl cfg
                      , bicApiKey = cfgPythApiKey cfg
                      , bicChainId = cfgPerpsChainId cfg
                      , bicBackfillDays = cfgPythBackfillDays cfg
                      , bicOwnHistoryTargets = False
                      , bicSampleIntervalSeconds = cfgPythSampleIntervalSeconds cfg
                      , bicPollSeconds = 15 * 60
                      , bicCandleWriteMode = cfgPerpsCandleWriteMode cfg
                      , bicCandleLatenessSeconds = cfgPerpsCandleLatenessSeconds cfg
                      }
                logInfo
                  "pyth_history_ingestor_started"
                  "Pyth basket history ingestor started"
                  [ field "backfill_days" $ bicBackfillDays basketCfg
                  , field "sample_interval_seconds" $ bicSampleIntervalSeconds basketCfg
                  , field "poll_seconds" $ bicPollSeconds basketCfg
                  ]
                _ <- forkIO $ startBasketHistoryIngestor manager backgroundPool basketCfg
                pure ()
          pure (Just pool, mWorkerPool)
        Nothing -> do
          logWarn
            "api_database_disabled"
            "Database is not configured; history endpoints are disabled"
            [field "history_enabled" False]
          pure (Nothing, Nothing)

      case mBackgroundPool of
        Just backgroundPool | Manifest.releaseIsDeployed -> do
          _ <- forkIO $ startMarginFundingProcessor backgroundPool perpsClient cfg kernelAa
          pure ()
        _ -> pure ()

      client <-
        newClientWithOptions $
          RpcClientOptions (cfgRpcUrl cfg) (cfgRpcAuthToken cfg) "api-core"
      cache <- newAppCache
      rpcLimiter <- newRateLimiter
      faucetGuardState <- newFaucetGuardState
      getReadiness <- newReadiness cfg kernelAa mPool perpsClient
      concurrencyLimit <-
        newConcurrencyLimitMiddleware
          maxConcurrentForegroundRequests
          maxConcurrentLongPollRequests
          maxConcurrentChartRequests
      requestLogging <- newRequestLoggingMiddleware
      logInfo
        "api_started"
        "Plether API is accepting requests"
        [ field "port" $ cfgPort cfg
        , field "chain_id" $ cfgChainId cfg
        , field "perps_chain_id" $ cfgPerpsChainId cfg
        , field "history_enabled" $ maybe False (const True) mPool
        , field "kernel_aa_enabled" $ isJust kernelAa
        , field "background_workers_enabled" backgroundWorkersEnabled
        ]
      discordConfig <- if not Manifest.releaseIsDeployed
        then pure Nothing
        else do
          configured <- loadDivisionsDiscordConfig (cfgRegistrationConfig cfg)
          either (ioError . userError) pure configured
      case (if Manifest.releaseIsDeployed then mPool else Nothing, discordConfig) of
        (Just pool, _) -> do
          withDb pool ensureDivisionsSchema
          for_ mBackgroundPool $ \backgroundPool ->
            when (isJust (cfgRegistrationConfig cfg) || isJust discordConfig) $ do
              _ <- forkIO $ startRegistrationCleanupWith (isJust (cfgRegistrationConfig cfg)) (isJust discordConfig) backgroundPool
              pure ()
        (Nothing, Just _) -> ioError $ userError "Divisions registration requires DATABASE_URL"
        _ -> pure ()
      scottyOpts (apiServerOptions $ cfgPort cfg) $ do
        middleware concurrencyLimit
        middleware requestLogging
        appWithKernelAa kernelAa cache client perpsClient cfg mPool manager rpcLimiter faucetGuardState getReadiness discordConfig
