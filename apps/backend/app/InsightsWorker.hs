module Main (main) where

import qualified Plether.Perps.Manifest as Manifest

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (forever, when)
import Data.IORef (newIORef, readIORef, writeIORef)
import qualified Data.Text as T
import Data.Time (getCurrentTime)
import Plether.AA.KernelGateway (loadKernelGatewayConfig)
import Plether.Insights.SnapshotObservability
import Plether.Config (Config (..), loadConfig)
import Plether.Database (newDbPool, withDb)
import Plether.Database.Insights (ensureInsightsSchema, getSnapshotPublicationHealth)
import Plether.Handlers.Referrals (resolveOwnerForReferrals)
import Plether.Insights.Competition (CompetitionRules (..))
import Plether.Database.Schema (ensurePerpsHistorySchema, ensureTestnetFaucetSchema)
import Plether.Ethereum.Client (RpcClientOptions (..), newClientWithOptions)
import Plether.Insights.SnapshotWorker
  ( parseSnapshotMulticallSize
  , runInsightsSnapshotCycle
  , shouldRunCompetitionSnapshots
  )
import Plether.Insights.DivisionsLive
  ( ensureDivisionsLiveSchemaForChain
  , getDivisionsSnapshotPublicationHealth
  , runDivisionsLiveCycle
  )
import qualified Plether.Legal.TermsAcceptance as LegalTerms
import Plether.Referrals (PendingVerificationSummary (..), processPendingReferralVerifications)
import qualified Plether.Referrals as Referrals
import System.Environment (lookupEnv)
import Text.Read (readMaybe)

main :: IO ()
main = do
  Manifest.requireDeployedRelease
  eConfig <- loadConfig
  case eConfig of
    Left err -> putStrLn $ "Configuration error: " <> err
    Right cfg -> do
      configuredMulticallSize <- lookupEnv "INSIGHTS_SNAPSHOT_MULTICALL_SIZE"
      case parseSnapshotMulticallSize configuredMulticallSize of
        Left err -> putStrLn $ "Configuration error: " <> err
        Right multicallSize ->
          case cfgDatabaseUrl cfg of
            Nothing -> putStrLn "DATABASE_URL is required for plether-insights-worker"
            Just databaseUrl -> do
              pool <- newDbPool databaseUrl
              withDb pool LegalTerms.ensureSchema
              withDb pool Referrals.ensureSchema
              withDb pool ensurePerpsHistorySchema
              withDb pool ensureTestnetFaucetSchema
              withDb pool $ ensureDivisionsLiveSchemaForChain (cfgPerpsChainId cfg)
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
              kernelAa <- loadKernelGatewayConfig >>= either (ioError . userError . T.unpack) pure
              client <-
                newClientWithOptions $
                  RpcClientOptions (cfgPerpsRpcUrl cfg) (cfgPerpsRpcAuthToken cfg) "insights-worker"
              pollSeconds <- loadPollSeconds
              integrityEnabled <- (/= Just "false") <$> lookupEnv "INSIGHTS_INTEGRITY_REFRESH_ENABLED"
              putStrLn $
                "Starting Insights snapshot worker every "
                  <> show pollSeconds
                  <> " seconds using "
                  <> captureModeDescription multicallSize
              workerStarted <- getCurrentTime
              progress <- newIORef initialSnapshotProgress
              let competitionSlug = crSlug $ cfgInsightsCompetitionRules cfg
                  runCompetitionSnapshots =
                    shouldRunCompetitionSnapshots (cfgPerpsChainId cfg) competitionSlug
              forever $ do
                divisionsResult <- try @SomeException $
                  runDivisionsLiveCycle client pool cfg multicallSize
                either logSnapshotCycleException pure divisionsResult
                referralResult <- try @SomeException $
                  withDb pool $ \conn ->
                    processPendingReferralVerifications
                      conn
                      (cfgPerpsChainId cfg)
                      (resolveOwnerForReferrals kernelAa cfg client)
                case referralResult of
                  Left err -> logSnapshotCycleException err
                  Right summary ->
                    when (pvsScanned summary > 0) $
                      putStrLn $
                        "Processed pending referral verifications: scanned="
                          <> show (pvsScanned summary)
                          <> " assigned="
                          <> show (pvsAssigned summary)
                          <> " rejected="
                          <> show (pvsRejected summary)
                          <> " deferred="
                          <> show (pvsDeferred summary)
                when runCompetitionSnapshots $ do
                  result <-
                    try @SomeException $
                      runInsightsSnapshotCycle client pool cfg multicallSize (2 * pollSeconds) integrityEnabled
                  either logSnapshotCycleException pure result
                -- Read committed publication state even after a rejection or an
                -- RPC skip; returning normally does not prove a snapshot exists.
                health <- try @SomeException $ withDb pool $ \conn -> do
                  compHealth <-
                    if runCompetitionSnapshots
                      then getSnapshotPublicationHealth conn competitionSlug
                      else pure Nothing
                  case compHealth of
                    Just _ -> pure compHealth
                    Nothing ->
                      getDivisionsSnapshotPublicationHealth
                        conn
                        (cfgPerpsChainId cfg)
                        (cfgPerpsOrderRouter cfg)
                case health of
                  Left err -> logSnapshotHealthException err
                  Right publication -> do
                    now <- getCurrentTime
                    previous <- readIORef progress
                    let current = advanceSnapshotProgress pollSeconds workerStarted now publication previous
                    writeIORef progress current
                    logSnapshotProgress workerStarted now publication previous current
                threadDelay $ pollSeconds * 1_000_000

loadPollSeconds :: IO Int
loadPollSeconds = do
  configured <- lookupEnv "INSIGHTS_SNAPSHOT_POLL_SECONDS"
  pure $ max 10 $ maybe 60 id $ configured >>= readMaybe

captureModeDescription :: Int -> String
captureModeDescription 0 = "direct account-lens calls"
captureModeDescription size = "Multicall3 chunks of " <> show size
