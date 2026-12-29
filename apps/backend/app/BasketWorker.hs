module Main (main) where

import qualified Plether.Perps.Manifest as Manifest

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.Async (concurrently_)
import Control.Exception (SomeAsyncException, SomeException, displayException, fromException, throwIO, try)
import Control.Monad (forM, unless, when)
import Control.Monad.Except (ExceptT (..), liftEither, runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (toJSON)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Function (on)
import Data.List (nubBy, transpose)
import Data.Maybe (fromMaybe, isJust)
import Data.Time.Clock.POSIX (getPOSIXTime)
import GHC.Clock (getMonotonicTimeNSec)
import qualified Data.Text as T
import Database.PostgreSQL.Simple (withTransaction)
import Network.HTTP.Client (Manager, newManager)
import Network.HTTP.Client.TLS (tlsManagerSettings)
import Plether.Config (Config (..), PerpsCandleWriteMode (..), loadConfig)
import Plether.Database (DbPool, newDbPool, withDb)
import Plether.Database.Candles
  ( BasketObservationInput (..)
  , PriceGapRecoveryResult (..)
  , RollupCoverage (..)
  , RollupKind (PriceRollup)
  , advanceBasketPriceCoverage
  , defaultBasketSeriesId
  , ensureCurrentBasketDefinition
  , getRollupCoverage
  , recomputeBasketCandleHierarchy
  , recoverBasketPriceCoverageGap
  , recoverLiveBasketPriceCoverageGap
  , pendingReopeningGap
  , recoverReopenedBasketPriceCoverage
  , upsertBasketObservation
  )
import Plether.Database.Schema
  ( PerpsKeeperOrderRow (..)
  , PairedPythUpdatePayloadRow (..)
  , PythUpdatePayloadRow (..)
  , ensureBasketSnapshotSchema
  , ensurePerpsKeeperSchema
  , classifyOracleAdmissionError
  , insertOracleAdmissionEvent
  , getPendingPerpsKeeperOrders
  , getPythUpdatePayloadForWindow
  , insertBasketSnapshotWithSource
  , insertPairedPythUpdatePayload
  , hydratePythUpdatePayloadBasket
  , getLatestPairedPythUpdatePayload
  , isHistoricalRevealPayload
  , promotePythPayloadSource
  )
import Plether.Ethereum.Client (EthClient, RpcClientOptions (..), RpcError (..), newClientWithOptions, withoutRpcFallback)
import Plether.Ethereum.Contracts.Perps
  ( minOrderSettlementDelay
  , orderSettlementWindow
  , parsePythUpdateData
  , parseUniquePythUpdateData
  )
import Plether.Logging (field, logError, logErrorEvery, logInfo, logInfoEvery, logWarnEvery)
import Plether.Pyth.Basket
  ( BasketComponent (..)
  , BasketComponentPrice
  , PythPricePoint (..)
  , basketComponents
  , computeBasketSnapshot
  )
import Plether.Pyth.Hermes
  ( HermesBasketUpdate (..)
  , fetchBasketUpdateAt
  , fetchLatestBasketUpdate
  , isPermanentHermesConfigurationError
  , resolveHermesApiKey
  )
import Plether.Pyth.History
  ( BasketHistoryActivity (..)
  , BasketIngestorConfig (..)
  , basketObservationId
  , fetchBasketHistoryActivity
  , fetchContinuousBasketHistory
  , runBasketBackfill
  , startBasketHistoryIngestor
  )
import Plether.Pyth.Prefetch (runPriorityPrefetchWithPriorities, PrefetchPriority (..), retryAfterSeconds, ProviderGate, newProviderGate, withProviderGate)
import Plether.Pyth.RevealPayload
  ( PythPayloadAdmission (..)
  , classifyPythPayloadAdmission
  , maxComponentPublishTimeDivergence
  , validatePublishTimes
  , validateRevealWindow
  )
import Plether.Perps.ClosedPriceGap (validateClosedPriceGapEvidence, validateReopeningHistory)
import Plether.Perps.ReopeningCalendar (fetchFxHolidays, fetchReopeningCalendar, resolveReopening)
import Plether.Utils.Hex (hexToByteStringEither)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.Timeout (timeout)
import Text.Read (readMaybe)

data WorkerMode
  = RunOnce
  | LatestLoop
  | BackfillOnce
  | RecoverClosedPriceGap
  | RecoverLivePriceGap
  deriving (Eq, Show)

data WorkerArgs = WorkerArgs
  { waMode :: WorkerMode
  , waPollSeconds :: Int
  , waBackfillDays :: Maybe Int
  , waExpectedCoverageEnd :: Maybe Integer
  , waRecoverBefore :: Maybe Integer
  , waRequestedBy :: Maybe T.Text
  , waRequestReference :: Maybe T.Text
  }
  deriving (Show)

defaultPollSeconds :: Int
defaultPollSeconds = 5

main :: IO ()
main = do
  Manifest.requireDeployedRelease
  rawArgs <- getArgs
  case parseWorkerArgs rawArgs of
    Left err -> do
      logError
        "basket_worker_arguments_invalid"
        "Basket worker arguments are invalid"
        [field "error" err]
      exitFailure
    Right args -> runWorker args

runWorker :: WorkerArgs -> IO ()
runWorker args = do
  eConfig <- loadConfig
  case eConfig of
    Left err -> do
      logError
        "basket_worker_configuration_invalid"
        "Basket worker configuration is invalid"
        [field "error" err]
      exitFailure
    Right cfg ->
      case resolveHermesApiKey (cfgPythHermesUrl cfg) (cfgPythApiKey cfg) of
        Left err -> do
          logError
            "basket_worker_configuration_invalid"
            "Basket worker Pyth configuration is invalid"
            [field "error" err]
          exitFailure
        Right _ -> case cfgDatabaseUrl cfg of
          Nothing -> do
            logError
              "basket_worker_database_missing"
              "Basket worker requires a database"
              []
            exitFailure
          Just dbUrl -> do
            manager <- newManager tlsManagerSettings
            providerGate <- newProviderGate
            ethClient <-
              newClientWithOptions $
                RpcClientOptions (cfgPerpsRpcUrl cfg) (cfgPerpsRpcAuthToken cfg) "basket-worker"
            pool <- newDbPool dbUrl
            withDb pool $ \conn -> do
              ensureBasketSnapshotSchema conn
              ensurePerpsKeeperSchema conn
            logInfo
              "basket_worker_started"
              "Pyth basket worker started"
              [ field "mode" $ show $ waMode args
              , field "poll_seconds" $ waPollSeconds args
              ]
            case waMode args of
              RunOnce -> do
                result <- runLatestOnce providerGate manager ethClient pool cfg
                case result of
                  Left err -> do
                    logError
                      "basket_update_failed"
                      "Latest Pyth basket update failed"
                      [field "error" err]
                    exitFailure
                  Right () -> pure ()
              LatestLoop -> do
                when (candleWritesEnabled cfg) $ do
                  _ <-
                    forkIO $
                      startBasketHistoryIngestor
                        manager
                        pool
                        BasketIngestorConfig
                          { bicBenchmarksUrl = cfgPythBenchmarksUrl cfg
                          , bicHistoryUrl = cfgPythHistoryUrl cfg
                          , bicApiKey = cfgPythApiKey cfg
                          , bicChainId = cfgPerpsChainId cfg
                          , bicBackfillDays = cfgPythBackfillDays cfg
                          , bicOwnHistoryTargets = True
                          , bicSampleIntervalSeconds = cfgPythSampleIntervalSeconds cfg
                          , bicPollSeconds = 15 * 60
                          , bicCandleWriteMode = cfgPerpsCandleWriteMode cfg
                          , bicCandleLatenessSeconds = cfgPerpsCandleLatenessSeconds cfg
                          }
                  pure ()
                concurrently_
                  (concurrently_
                    (latestLoop providerGate manager ethClient pool cfg (waPollSeconds args))
                    (revealLoop providerGate manager ethClient pool cfg))
                  (when (candleWritesEnabled cfg) $ reopeningLoop providerGate manager ethClient pool cfg)
              BackfillOnce -> do
                let backfillDays = fromMaybe (cfgPythBackfillDays cfg) (waBackfillDays args)
                runBasketBackfill manager pool BasketIngestorConfig
                  { bicBenchmarksUrl = cfgPythBenchmarksUrl cfg
                  , bicHistoryUrl = cfgPythHistoryUrl cfg
                  , bicApiKey = cfgPythApiKey cfg
                  , bicChainId = cfgPerpsChainId cfg
                  , bicBackfillDays = backfillDays
                  , bicOwnHistoryTargets = False
                  , bicSampleIntervalSeconds = cfgPythSampleIntervalSeconds cfg
                  , bicPollSeconds = 0
                  , bicCandleWriteMode = cfgPerpsCandleWriteMode cfg
                  , bicCandleLatenessSeconds = cfgPerpsCandleLatenessSeconds cfg
                  }
              RecoverLivePriceGap -> do
                -- One absolute bound covers network work, pool acquisition,
                -- and the transaction; cancellation rolls back all DB writes.
                outcome <- try @SomeException $ timeout 90_000_000 $
                  runLivePriceGapRecovery manager ethClient pool cfg args
                case outcome of
                  Right (Just (Right recovery)) ->
                    logInfo "basket_live_price_gap_recovered" "Verified live-market price history was recovered"
                      [ field "previous_coverage_end" $ pgrPreviousCoverageEnd recovery
                      , field "recovered_through" $ pgrRecoveredThrough recovery
                      , field "generation" $ pgrGeneration recovery
                      , field "requested_by" $ waRequestedBy args
                      , field "request_reference" $ waRequestReference args
                      ]
                  _ -> do
                    -- Network exceptions can contain credential-bearing URLs.
                    logError "basket_live_price_gap_failed" "Live price recovery aborted; no partial coverage was published"
                      [ field "reason" $ case outcome of
                          Right (Just (Left reason)) -> reason
                          Right Nothing -> "absolute recovery deadline exceeded"
                          _ -> "recovery exception (details withheld)"
                      ]
                    exitFailure
              RecoverClosedPriceGap ->
                case
                    ( waExpectedCoverageEnd args
                    , waRecoverBefore args
                    , waRequestedBy args
                    , waRequestReference args
                    )
                  of
                    (Just coverageEnd, Just recoverBefore, Just requestedBy, Just requestReference) -> do
                      result <-
                        runClosedPriceGapRecovery
                          manager
                          ethClient
                          pool
                          cfg
                          coverageEnd
                          recoverBefore
                          requestedBy
                          requestReference
                      case result of
                        Left err -> do
                          logError
                            "basket_price_gap_recovery_failed"
                            "Closed-market basket price coverage recovery failed"
                            [ field "expected_coverage_end" coverageEnd
                            , field "recover_before" recoverBefore
                            , field "requested_by" requestedBy
                            , field "request_reference" requestReference
                            , field "error" err
                            ]
                          exitFailure
                        Right recovery ->
                          logInfo
                            "basket_price_gap_recovered"
                            "Closed-market basket price coverage was safely republished"
                            [ field "previous_coverage_end" $ pgrPreviousCoverageEnd recovery
                            , field "recovered_through" $ pgrRecoveredThrough recovery
                            , field "generation" $ pgrGeneration recovery
                            , field "requested_by" requestedBy
                            , field "request_reference" requestReference
                            ]
                    _ -> do
                      logError
                        "basket_worker_arguments_invalid"
                        "Closed price-gap recovery arguments are incomplete"
                        []
                      exitFailure

latestLoop :: ProviderGate -> Manager -> EthClient -> DbPool -> Config -> Int -> IO ()
latestLoop providerGate manager ethClient pool cfg pollSeconds = do
  result <- try (runLatestOnce providerGate manager ethClient pool cfg) :: IO (Either SomeException (Either T.Text ()))
  delaySeconds <- case result of
    Left err -> do
      case fromException err :: Maybe SomeAsyncException of
        Just _ -> throwIO err
        Nothing -> pure ()
      logErrorEvery
        60
        "basket_worker_iteration_failed"
        "Basket worker iteration failed"
        [field "error" $ displayException err]
      pure pollSeconds
    Right (Left err)
      | isPermanentHermesConfigurationError err -> do
          logError
            "basket_worker_configuration_rejected"
            "Basket worker stopped because Hermes rejected its credentials or endpoint"
            [field "error" err]
          exitFailure
      | otherwise -> do
          recordOracleAdmissionBestEffort pool "latest" "rejected" Nothing Nothing err
          logWarnEvery
            60
            "basket_update_skipped"
            "Latest Pyth basket update was skipped"
            [ field "rate_limited" $ "429" `T.isInfixOf` err
            , field "error" err
            ]
          pure $ fromMaybe pollSeconds $ retryAfterSeconds err
    Right (Right ()) ->
      pure pollSeconds
  threadDelay (max 1 delaySeconds * 1_000_000)
  latestLoop providerGate manager ethClient pool cfg pollSeconds

runLatestOnce :: ProviderGate -> Manager -> EthClient -> DbPool -> Config -> IO (Either T.Text ())
runLatestOnce providerGate manager ethClient pool cfg = do
  result <- withProviderGate providerGate $ fetchLatestBasketUpdate manager cfg
  case result of
    Left err -> pure $ Left err
    Right update -> cacheBasketUpdate ethClient pool cfg Nothing update

priceGapRecoveryChainSupported :: Integer -> Bool
priceGapRecoveryChainSupported chainId = chainId == 421_614 || chainId == 42161

-- Keep history requests and any failures off the admission/reveal paths. The
-- normal path is one indexed metadata probe a minute, with no RPC requests.
-- Do not repeatedly query providers for a persistent, unverifiable outage.
reopeningLoop :: ProviderGate -> Manager -> EthClient -> DbPool -> Config -> IO ()
reopeningLoop gate manager client pool cfg = loop 60
 where
  loop delay = do
    result <- try @SomeException $ timeout 45_000_000 $ do
      pending <- withDb pool $ \conn -> pendingReopeningGap conn defaultBasketSeriesId
      case pending of
        Nothing -> pure $ Right Nothing
        Just (anchor, generation) ->
          fmap Just <$> runExceptT (attempt anchor generation)
    (wait, next) <- case result of
      Left err | Just (_ :: SomeAsyncException) <- fromException err -> throwIO err
      Left _ -> defer "reopening_proof_failed"
      Right Nothing -> defer "reopening_timeout"
      Right (Just (Left reason)) -> defer reason
      Right (Just (Right recovery)) -> do
        case recovery of
          Just (open, published) ->
            logInfo "basket_reopening_recovered" "Verified and restored price coverage after market reopening"
              [ field "previous_coverage_end" $ pgrPreviousCoverageEnd published
              , field "reopened_at" open
              , field "recovered_through" $ pgrRecoveredThrough published
              , field "generation" $ pgrGeneration published ]
          Nothing -> pure ()
        pure (60, 60)
    threadDelay (wait * 1_000_000)
    loop next
   where
    defer reason = do
      logWarnEvery 60 "basket_reopening_deferred" "Reopening evidence incomplete, retaining strict coverage"
        [field "reason" (reason :: T.Text), field "retry_seconds" delay]
      pure (delay, min 900 $ 2 * delay)

  attempt anchor generation = do
    let chain = cfgPerpsChainId cfg
        engine = cfgPerpsCfdEngine cfg
        lateness = cfgPerpsCandleLatenessSeconds cfg
        url = cfgPythHistoryUrl cfg
        key = cfgPythApiKey cfg
    unless (priceGapRecoveryChainSupported chain && chain == Manifest.releaseChainId
            && T.toLower engine == T.toLower Manifest.cfdEngineAddress
            && url `elem` ["https://pyth.dourolabs.app/v1", "https://pyth.dourolabs.app/v1/"]
            && maybe False (not . T.null . T.strip) key
            && lateness >= 0 && lateness <= 120) $ throwError "invalid_reopening_configuration"
    now <- liftIO $ floor <$> getPOSIXTime
    let end = div (now - 120) 60 * 60
    closures <- ExceptT $ fetchReopeningCalendar client chain engine now
    (start,open) <- ExceptT $ resolveReopening chain closures anchor end (fetchFxHolidays now)
    -- Bound each authenticated request to less than one day including
    -- the history client's five-minute lookback. No carry-forward is used.
    let spanSeconds = 86_400 - 300
    windows <- forM [anchor,anchor+spanSeconds .. end-1] $ \from -> do
      fetched <- liftIO $ fetchBasketHistoryActivity manager url key from (min end $ from + spanSeconds)
      case fetched of
        Right rows | map bhaFeedSymbol rows == map bcFeedSymbol basketComponents ->
          pure $ map bhaTimestamps rows
        _ -> throwError "invalid_reopening_history"
    liftEither $ validateReopeningHistory anchor start open end (map concat $ transpose windows)
    latest <- liftIO $ withProviderGate gate $ fetchLatestBasketUpdate manager cfg
    update <- either (const $ throwError "latest_unavailable") pure latest
    signed <- liftIO $ verifyLatestRecoveryPayload (withoutRpcFallback client) cfg update
    case signed of
      Right (oldest, newest, _, _)
        | oldest >= end, newest <= hbuFetchedAt update, hbuFetchedAt update - oldest <= 10 -> pure ()
      _ -> throwError "invalid_latest_signature_or_time"
    published <- liftIO $ withDb pool $ \conn -> withTransaction conn $
      recoverReopenedBasketPriceCoverage conn defaultBasketSeriesId anchor generation start open end lateness
    pure (open, published)

runClosedPriceGapRecovery
  :: Manager
  -> EthClient
  -> DbPool
  -> Config
  -> Integer
  -> Integer
  -> T.Text
  -> T.Text
  -> IO (Either T.Text PriceGapRecoveryResult)
runClosedPriceGapRecovery manager ethClient pool cfg expectedCoverageEnd recoverBefore requestedBy requestReference
  | not $ priceGapRecoveryChainSupported (cfgPerpsChainId cfg) =
      pure $ Left "Closed price-gap recovery is restricted to Arbitrum Sepolia (421614) and Arbitrum One (42161)"
  | not $ candleWritesEnabled cfg =
      pure $ Left "Closed price-gap recovery requires PERPS_CANDLE_WRITE_MODE=dual"
  | otherwise = do
      latestResult <- fetchLatestBasketUpdate manager cfg
      case latestResult of
        Left err -> pure $ Left $ "could not fetch latest signed Pyth evidence: " <> err
        Right update -> do
          signedResult <- verifyLatestRecoveryPayload ethClient cfg update
          case signedResult of
            Left err -> pure $ Left err
            Right (minPublishTime, maxPublishTime, signedBasketPrice, signedComponents) -> do
              historyResult <-
                fetchBasketHistoryActivity
                  manager
                  (cfgPythHistoryUrl cfg)
                  (cfgPythApiKey cfg)
                  expectedCoverageEnd
                  (hbuFetchedAt update)
              case historyResult of
                Left err -> pure $ Left $ "could not fetch Pyth closed-gap history evidence: " <> err
                Right activity ->
                  case
                      validateClosedPriceGapEvidence
                        expectedCoverageEnd
                        (hbuFetchedAt update)
                        recoverBefore
                        maxPublishTime
                        (map bhaTimestamps activity)
                    of
                      Left err -> pure $ Left err
                      Right () -> do
                        databaseResult <-
                          try $
                            withDb pool $ \conn ->
                              withTransaction conn $
                                recoverBasketPriceCoverageGap
                                  conn
                                  defaultBasketSeriesId
                                  expectedCoverageEnd
                                  (hbuFetchedAt update)
                                  minPublishTime
                                  signedBasketPrice
                                  (toJSON signedComponents)
                                  (cfgPerpsCandleLatenessSeconds cfg)
                        case databaseResult of
                          Left err ->
                            pure $
                              Left $
                                "closed price-gap database publication failed: "
                                  <> T.pack (displayException (err :: SomeException))
                          Right recovery -> do
                            logInfo
                              "basket_price_gap_evidence_verified"
                              "Verified signed and historical Pyth evidence for a closed-market coverage gap"
                              [ field "expected_coverage_end" expectedCoverageEnd
                              , field "checked_through" $ hbuFetchedAt update
                              , field "recover_before" recoverBefore
                              , field "min_publish_time" minPublishTime
                              , field "max_publish_time" maxPublishTime
                              , field "history_feed_count" $ length activity
                              , field "history_update_count" $ sum $ map (length . bhaTimestamps) activity
                              , field "history_feed_symbols" $ map bhaFeedSymbol activity
                              , field "requested_by" requestedBy
                              , field "request_reference" requestReference
                              ]
                            pure $ Right recovery

runLivePriceGapRecovery
  :: Manager -> EthClient -> DbPool -> Config -> WorkerArgs
  -> IO (Either T.Text PriceGapRecoveryResult)
runLivePriceGapRecovery manager client pool cfg args =
  case (waExpectedCoverageEnd args, waRecoverBefore args) of
    (Just start, Just deadline)
      | priceGapRecoveryChainSupported (cfgPerpsChainId cfg)
      , candleWritesEnabled cfg
      , Just key <- cfgPythApiKey cfg
      , not (T.null $ T.strip key) -> do
          now <- floor <$> getPOSIXTime
          let end = ((now - max 120 (cfgPerpsCandleLatenessSeconds cfg)) `div` 60) * 60
              historyCfg = BasketIngestorConfig
                { bicBenchmarksUrl = cfgPythBenchmarksUrl cfg
                , bicHistoryUrl = cfgPythHistoryUrl cfg
                , bicApiKey = cfgPythApiKey cfg
                , bicChainId = cfgPerpsChainId cfg
                , bicBackfillDays = 1
                , bicOwnHistoryTargets = False
                , bicSampleIntervalSeconds = 60
                , bicPollSeconds = 0
                , bicCandleWriteMode = cfgPerpsCandleWriteMode cfg
                , bicCandleLatenessSeconds = cfgPerpsCandleLatenessSeconds cfg
                }
          if now >= deadline || start `mod` 60 /= 0 || start >= end || end - start > 86_400
            then pure $ Left "Invalid, expired, or greater-than-24-hour live recovery range"
            else do
              history <- fetchContinuousBasketHistory manager historyCfg start end
              case history of
                Left reason -> pure $ Left reason
                Right samples -> do
                  latest <- fetchLatestBasketUpdate manager cfg
                  case latest of
                    Left _ -> pure $ Left "Latest signed Pyth request failed"
                    Right update -> do
                      signed <- verifyLatestRecoveryPayload client cfg update
                      case signed of
                        Right (firstTime, lastTime, _, _)
                          | firstTime >= end
                          , lastTime <= hbuFetchedAt update
                          , hbuFetchedAt update - firstTime <= 10 -> do
                              logInfo "basket_live_price_gap_evidence_verified" "Verified continuous six-feed minute history and fresh onchain Pyth evidence"
                                [ field "from_timestamp" start, field "to_timestamp" end
                                , field "sample_count" $ length samples
                                , field "requested_by" $ waRequestedBy args
                                , field "request_reference" $ waRequestReference args
                                ]
                              Right <$> withDb pool (\conn -> withTransaction conn $
                                recoverLiveBasketPriceCoverageGap conn defaultBasketSeriesId start end deadline samples
                                  (cfgPerpsCandleLatenessSeconds cfg))
                        _ -> pure $ Left "Fresh signed Pyth/RPC validation failed"
    _ -> pure $ Left "Live price recovery requires Arbitrum Sepolia or Arbitrum One, dual writes, authenticated Pyth, and bounded arguments"

verifyLatestRecoveryPayload
  :: EthClient
  -> Config
  -> HermesBasketUpdate
  -> IO (Either T.Text (Integer, Integer, Integer, [BasketComponentPrice]))
verifyLatestRecoveryPayload ethClient cfg update
  | not $ isLatestUpdate update = pure $ Left "Closed price-gap evidence is not a latest-source payload"
  | otherwise =
      case validateCachePublishTimes update of
        Left err -> pure $ Left err
        Right (minPublishTime, maxPublishTime) ->
          case decodeAdmissionInputs update of
            Left err -> pure $ Left err
            Right (updateData, feedIds) -> do
              admission <-
                admitCachePayload
                  ethClient
                  cfg
                  AdmitLatestPayload
                  updateData
                  feedIds
                  minPublishTime
                  maxPublishTime
              case admission of
                Left err ->
                  pure $
                    Left $
                      "Pyth rejected latest recovery evidence on-chain: "
                        <> T.pack (show err)
                Right signedPoints ->
                  pure $ do
                    (signedBasketPrice, signedComponents) <-
                      basketSnapshotFromSignedPrices update signedPoints
                    pure
                      ( minPublishTime
                      , maxPublishTime
                      , signedBasketPrice
                      , signedComponents
                      )

-- Independent of latest prices and chart ingestion. Shared ticks are fetched once.
revealLoop :: ProviderGate -> Manager -> EthClient -> DbPool -> Config -> IO ()
revealLoop providerGate manager ethClient pool cfg =
  runPriorityPrefetchWithPriorities Nothing loadCandidates
 where
  loadCandidates = do
    pending <- withDb pool $ \conn -> getPendingPerpsKeeperOrders conn (cfgPerpsOrderRouter cfg) 20
    let candidates = nubBy ((==) `on` (\(commitTime, _, _) -> commitTime))
          [(pkorCommitTime order, pkorOrderId order, CanonicalPrefetch) | order <- pending]
    if null candidates then pure [] else do
      delayResult <- minOrderSettlementDelay ethClient $ cfgPerpsPletherOracle cfg
      settlement <- orderSettlementWindow ethClient $ cfgPerpsPletherOracle cfg
      case (delayResult, settlement) of
        (Right minDelay, Right window) | minDelay > 0 && minDelay <= window -> pure
          [ ((commitTime + minDelay, window), priority, fetchReveal commitTime orderId minDelay window)
          | (commitTime, orderId, priority) <- candidates ]
        _ -> do
          logWarnEvery 30 "reveal_queue_load_failed" "Could not verify the historical-price settlement window" []
          pure []

  fetchReveal commitTime orderId minDelay window = do
    let firstTick = commitTime + minDelay
        lastTick = commitTime + window
    cached <- withDb pool $ \conn -> getPythUpdatePayloadForWindow conn firstTick lastTick
    case cached of
      Just payload | isHistoricalRevealPayload payload -> pure $ Right ()
      _ -> do
        started <- getMonotonicTimeNSec
        fetched <- withProviderGate providerGate $ fetchBasketUpdateAt manager cfg firstTick
        case fetched of
          Left err -> do
            logWarnEvery 30 "reveal_payload_backfill_fetch_failed" "Historical reveal price unavailable" [field "order_id" orderId]
            pure $ Left err
          Right update -> case validateRevealWindow commitTime minDelay window (hbuPublishTimes update) of
            Left err -> do
              recordOracleAdmissionBestEffort pool "reveal" "rejected" Nothing Nothing err
              pure $ Left err
            Right _ -> do
              cachedResult <- cacheBasketUpdate ethClient pool cfg (Just (firstTick, lastTick)) update
              case cachedResult of
                Left err -> do
                  recordOracleAdmissionBestEffort pool "reveal" "rejected" Nothing Nothing err
                  pure $ Left err
                Right () -> do
                  finished <- getMonotonicTimeNSec
                  availableAt <- floor . (* 1000) <$> getPOSIXTime
                  logInfo "reveal_payload_fetch_completed" "Historical price is validated and available"
                    [field "duration_ms" (fromIntegral (finished - started) / 1_000_000 :: Double),
                     field "commit_to_price_available_ms" (max 0 (availableAt - commitTime * 1000) :: Integer)]
                  logInfo "reveal_payload_backfilled" "First reveal payload was backfilled for an order"
                    [field "order_id" orderId, field "publish_time" firstTick]
                  pure $ Right ()

cacheBasketUpdate
  :: EthClient
  -> DbPool
  -> Config
  -> Maybe (Integer, Integer) -- exact on-chain order bounds for historical updates
  -> HermesBasketUpdate
  -> IO (Either T.Text ())
cacheBasketUpdate ethClient pool cfg historicalBounds update =
  case
      ( promotePythPayloadSource $ hbuSource update
      , classifyPythPayloadAdmission historicalBounds $ hbuSource update
      )
    of
      (Nothing, _) -> pure $ Left $ "unsupported Hermes payload source: " <> hbuSource update
      (_, Left err) -> pure $ Left err
      (Just admittedSource, Right admissionMode) ->
        case validateCachePublishTimes update of
          Left err -> pure $ Left err
          Right (minPublishTime, maxPublishTime) -> case decodeAdmissionInputs update of
            Left err -> pure $ Left err
            Right (updateData, feedIds) -> do
              admission <- admitCachePayload
                ethClient
                cfg
                admissionMode
                updateData
                feedIds
                minPublishTime
                maxPublishTime
              case admission of
                Left err ->
                  pure $
                    Left $
                      "Pyth rejected Hermes payload before cache promotion: "
                        <> T.pack (show err)
                Right signedPoints ->
                  case basketSnapshotFromSignedPrices update signedPoints of
                    Left err ->
                      pure $
                        Left $
                          "Pyth signed prices did not match Hermes metadata: " <> err
                    Right (signedBasketPrice, signedComponents) -> do
                      let latestSourcePoll = admissionMode == AdmitLatestPayload
                      if
                        latestSourcePoll
                          && isStaleLatestUpdate
                            (cfgPythLatestMaxAgeSeconds cfg)
                            update
                            minPublishTime
                        then do
                          -- Re-admission above proves these components belong
                          -- to these exact bytes, even while markets are closed.
                          -- Repair an existing row only; never promote stale data.
                          hydrated <- withDb pool $ \conn ->
                            hydratePythUpdatePayloadBasket conn minPublishTime maxPublishTime
                              (toJSON $ map pppPublishTime signedPoints)
                              (toJSON $ hbuUpdateData update) admittedSource
                              signedBasketPrice (toJSON signedComponents)
                          when hydrated $
                            logInfo "pyth_payload_basket_hydrated"
                              "Attached verified basket components to an existing Pyth payload"
                              [field "min_publish_time" minPublishTime, field "max_publish_time" maxPublishTime]
                          emitPythCachePairStatus pool
                          -- A stale but signed latest response is expected when
                          -- the underlying markets are closed. It proves that
                          -- Hermes had no newer update as of the fetch time,
                          -- but it must not be promoted as a new observation or
                          -- reveal payload.
                          when (candleWritesEnabled cfg) $ do
                            withDb pool $ \conn -> withTransaction conn $ do
                              -- Coverage is meaningful only for the exact
                              -- compiled immutable definition. A stale/closed
                              -- market poll must fail closed on configuration
                              -- drift just like an admitted fresh observation;
                              -- the coverage primitive performs that check.
                              advanceBasketPriceCoverage
                                conn
                                defaultBasketSeriesId
                                (hbuFetchedAt update)
                                (cfgPerpsCandleLatenessSeconds cfg)
                            emitPriceWriterHeartbeat
                              pool
                              cfg
                              update
                              minPublishTime
                              maxPublishTime
                              admittedSource
                              "stale_latest_no_update"
                              "A signed stale latest response completed a basket source watermark poll"
                          recordOracleStaleBestEffort pool (hbuFetchedAt update) minPublishTime maxPublishTime
                          pure $ Right ()
                        else do
                          let minuteBucket = (minPublishTime `div` 60) * 60
                              signedPublishTimes = map pppPublishTime signedPoints
                          withDb pool $ \conn -> withTransaction conn $ do
                            -- Persist the full admitted observation before
                            -- writing the legacy minute snapshot, which
                            -- overwrites intra-minute information. The latest
                            -- source watermark shares this transaction so
                            -- neither rollup coverage nor dual-write data can
                            -- advance independently.
                            when (candleWritesEnabled cfg) $ do
                              ensureCurrentBasketDefinition conn defaultBasketSeriesId
                              changed <-
                                upsertBasketObservation
                                  conn
                                  BasketObservationInput
                                    { boiSeriesId = defaultBasketSeriesId
                                    , boiObservationId = basketObservationId defaultBasketSeriesId signedPoints
                                    , boiPublishTime = minPublishTime
                                    , boiBasketPrice = signedBasketPrice
                                    , boiComponentPrices = toJSON signedComponents
                                    , boiSource = admittedSource
                                    , boiSourcePriority = signedObservationPriority
                                    }
                              when changed $
                                recomputeBasketCandleHierarchy
                                  conn
                                  defaultBasketSeriesId
                                  minPublishTime
                                  (cfgPerpsCandleLatenessSeconds cfg)
                            when (candleWritesEnabled cfg && latestSourcePoll) $
                              advanceBasketPriceCoverage
                                conn
                                defaultBasketSeriesId
                                (hbuFetchedAt update)
                                (cfgPerpsCandleLatenessSeconds cfg)
                            insertBasketSnapshotWithSource
                              conn
                              minuteBucket
                              60
                              signedBasketPrice
                              (toJSON signedComponents)
                              admittedSource
                            insertPairedPythUpdatePayload
                              conn
                              minPublishTime
                              maxPublishTime
                              (toJSON signedPublishTimes)
                              (toJSON $ hbuUpdateData update)
                              (hbuFetchedAt update)
                              admittedSource
                              signedBasketPrice
                              (toJSON signedComponents)
                          logInfoEvery
                            300
                            "basket_cache_progress"
                            "Pyth basket update was decoded on-chain and cached"
                            [ field "min_publish_time" minPublishTime
                            , field "max_publish_time" maxPublishTime
                            , field "minute_bucket" minuteBucket
                            , field "source" admittedSource
                            ]
                          when latestSourcePoll $ emitPythCachePairStatus pool
                          when (candleWritesEnabled cfg && latestSourcePoll) $
                            emitPriceWriterHeartbeat
                              pool
                              cfg
                              update
                              minPublishTime
                              maxPublishTime
                              admittedSource
                              "admitted_latest"
                              "An admitted latest Pyth update completed a basket source watermark poll"
                          pure $ Right ()

-- A readback of the newest eligible row is the rollout gate, not an assumption
-- that the preceding write won source precedence.
emitPythCachePairStatus :: DbPool -> IO ()
emitPythCachePairStatus pool = do
  paired <- withDb pool getLatestPairedPythUpdatePayload
  case paired of
    Just row | isJust (ppuprBasket row) ->
      logInfoEvery 60 "pyth_payload_basket_pair_ready"
        "Newest admitted latest Pyth payload has its paired signed basket"
        [ field "min_publish_time" $ puprMinPublishTime $ ppuprPayload row
        , field "max_publish_time" $ puprMaxPublishTime $ ppuprPayload row
        ]
    _ ->
      logWarnEvery 60 "pyth_payload_basket_pair_missing"
        "Newest admitted latest Pyth payload is not ready for paired liquidation reads" []

signedObservationPriority :: Int
signedObservationPriority = 100

candleWritesEnabled :: Config -> Bool
candleWritesEnabled cfg = cfgPerpsCandleWriteMode cfg == PerpsCandleWritesDual

-- Keep operational reads outside the ingestion transaction. A monitoring
-- query must never roll back an already validated observation or watermark;
-- its own failure suppresses the heartbeat and is surfaced separately.
emitPriceWriterHeartbeat
  :: DbPool
  -> Config
  -> HermesBasketUpdate
  -> Integer
  -> Integer
  -> T.Text
  -> T.Text
  -> T.Text
  -> IO ()
emitPriceWriterHeartbeat pool cfg update minPublishTime maxPublishTime source reason message = do
  coverageResult <-
    ( try $
        withDb pool $ \conn ->
          getRollupCoverage
            conn
            PriceRollup
            (Just defaultBasketSeriesId)
            Nothing
            Nothing
            60
    ) :: IO (Either SomeException (Maybe RollupCoverage))
  case coverageResult of
    Left err ->
      logErrorEvery
        60
        "basket_price_writer_heartbeat_failed"
        "Basket price candle writer could not read its coverage heartbeat"
        [field "error" $ displayException err]
    Right priceCoverage ->
      logInfoEvery
        300
        "basket_price_watermark_advanced"
        message
        [ field "checked_through" $ hbuFetchedAt update
        , field "min_publish_time" minPublishTime
        , field "max_publish_time" maxPublishTime
        , field "source" source
        , field "watermark_reason" reason
        , field "writer_kind" ("price" :: T.Text)
        , field "service" ("plether-basket-worker" :: T.Text)
        , field "coverage_interval_seconds" (60 :: Integer)
        , field "coverage_expected_lateness_seconds" $
            cfgPerpsCandleLatenessSeconds cfg
        , field "coverage_state" $ coverageState priceCoverage
        , field "coverage_finalized_through" $ priceCoverage >>= rcFinalizedThrough
        , field "coverage_lag_seconds" $
            normalizedCoverageLag
              (hbuFetchedAt update)
              60
              (cfgPerpsCandleLatenessSeconds cfg)
              (priceCoverage >>= rcFinalizedThrough)
        , field "coverage_error" $ priceCoverage >>= rcLastError
        ]

-- Coverage can legitimately be absent between the additive migration and the
-- first backfill. Once present, an incomplete row is actionable, while lag is
-- normalized by the base bucket so normal alignment never looks stale.
coverageState :: Maybe RollupCoverage -> T.Text
coverageState coverageResult = case coverageResult of
  Nothing -> "uninitialized"
  Just coverage
    | rcComplete coverage -> "complete"
    | otherwise -> "incomplete"

normalizedCoverageLag :: Integer -> Integer -> Integer -> Maybe Integer -> Maybe Integer
normalizedCoverageLag now interval expectedLateness =
  fmap $ \finalizedThrough ->
    max 0 (now - finalizedThrough - interval - max 0 expectedLateness)

admitCachePayload
  :: EthClient
  -> Config
  -> PythPayloadAdmission
  -> [ByteString]
  -> [ByteString]
  -> Integer
  -> Integer
  -> IO (Either RpcError [PythPricePoint])
admitCachePayload ethClient cfg admissionMode updateData feedIds minPublishTime maxPublishTime =
  case admissionMode of
    AdmitLatestPayload ->
      parsePythUpdateData
        ethClient
        (cfgPerpsPletherOracle cfg)
        updateData
        feedIds
        minPublishTime
        maxPublishTime
    AdmitHistoricalPayload routeMinPublishTime routeMaxPublishTime ->
      parseUniquePythUpdateData
        ethClient
        (cfgPerpsPletherOracle cfg)
        updateData
        feedIds
        routeMinPublishTime
        routeMaxPublishTime

basketSnapshotFromSignedPrices
  :: HermesBasketUpdate
  -> [PythPricePoint]
  -> Either T.Text (Integer, [BasketComponentPrice])
basketSnapshotFromSignedPrices update signedPoints
  | map pppPublishTime signedPoints /= hbuPublishTimes update =
      Left "signed PriceFeed[] publish times differed from Hermes parsed publish times"
  | otherwise = do
      snapshot@(signedBasketPrice, signedComponents) <- computeBasketSnapshot signedPoints
      if signedBasketPrice /= hbuBasketPrice update
        then Left "signed basket price differed from Hermes parsed basket price"
        else
          if toJSON signedComponents /= hbuComponents update
            then Left "signed component prices differed from Hermes parsed component prices"
            else Right snapshot

validateCachePublishTimes :: HermesBasketUpdate -> Either T.Text (Integer, Integer)
validateCachePublishTimes update = do
  bounds@(_, maximumTs) <- validatePublishTimes $ hbuPublishTimes update
  let futureSkew = maximumTs - hbuFetchedAt update
  if isLatestUpdate update && futureSkew > maxComponentPublishTimeDivergence
    then
      Left $
        "latest payload publish time is "
          <> T.pack (show futureSkew)
          <> "s in the future"
    else Right bounds

isLatestUpdate :: HermesBasketUpdate -> Bool
isLatestUpdate update = hbuSource update == "backend_hermes_latest"

isStaleLatestUpdate :: Integer -> HermesBasketUpdate -> Integer -> Bool
isStaleLatestUpdate maximumAge update minimumTs =
  isLatestUpdate update
    && hbuFetchedAt update - minimumTs > max 0 maximumAge

decodeAdmissionInputs :: HermesBasketUpdate -> Either T.Text ([ByteString], [ByteString])
decodeAdmissionInputs update = do
  updateData <- traverse decodeUpdateData (zip [0 :: Int ..] $ hbuUpdateData update)
  whenNull updateData "Hermes payload did not include update data"
  feedIds <- traverse decodeFeedId basketComponents
  pure (updateData, feedIds)
  where
    decodeUpdateData (index, encoded) =
      mapLeft
        (\err -> "Hermes update data item " <> T.pack (show index) <> " is invalid: " <> err)
        (hexToByteStringEither encoded)

    decodeFeedId component = do
      feedId <-
        mapLeft
          (\err -> "configured feed " <> bcFeedId component <> " is invalid: " <> err)
          (hexToByteStringEither $ bcFeedId component)
      if BS.length feedId == 32
        then Right feedId
        else Left $ "configured feed " <> bcFeedId component <> " is not 32 bytes"

whenNull :: [a] -> T.Text -> Either T.Text ()
whenNull [] err = Left err
whenNull _ _ = Right ()

mapLeft :: (a -> b) -> Either a value -> Either b value
mapLeft f result =
  case result of
    Left err -> Left $ f err
    Right value -> Right value

parseWorkerArgs :: [String] -> Either T.Text WorkerArgs
parseWorkerArgs args
  | "--recover-live-price-gap" `elem` args = do
      parsed <- parseRecoveryArgs $ map (\arg -> if arg == "--recover-live-price-gap" then "--recover-closed-price-gap" else arg) args
      pure parsed {waMode = RecoverLivePriceGap}
  | "--recover-closed-price-gap" `elem` args = parseRecoveryArgs args
  | otherwise =
      Right
        WorkerArgs
          { waMode =
              if "--backfill-once" `elem` args
                then BackfillOnce
                else if "--latest-loop" `elem` args
                  then LatestLoop
                  else RunOnce
          , waPollSeconds = readFlag "--poll-seconds" defaultPollSeconds args
          , waBackfillDays =
              case lookupFlag "--backfill-days" args of
                Just value -> readMaybe value
                Nothing -> Nothing
          , waExpectedCoverageEnd = Nothing
          , waRecoverBefore = Nothing
          , waRequestedBy = Nothing
          , waRequestReference = Nothing
          }

parseRecoveryArgs :: [String] -> Either T.Text WorkerArgs
parseRecoveryArgs args = do
  when
    (length args /= 9 || any (`elem` args) ["--latest-loop", "--backfill-once"])
    (Left "Closed price-gap recovery accepts exactly four named values and no other worker mode")
  expectedCoverageEnd <- requireRecoveryInteger "--expected-coverage-end" args
  recoverBefore <- requireRecoveryInteger "--recover-before" args
  requestedBy <- requireRecoveryText "--requested-by" args
  requestReference <- requireRecoveryText "--request-reference" args
  pure
    WorkerArgs
      { waMode = RecoverClosedPriceGap
      , waPollSeconds = defaultPollSeconds
      , waBackfillDays = Nothing
      , waExpectedCoverageEnd = Just expectedCoverageEnd
      , waRecoverBefore = Just recoverBefore
      , waRequestedBy = Just requestedBy
      , waRequestReference = Just requestReference
      }

requireRecoveryInteger :: String -> [String] -> Either T.Text Integer
requireRecoveryInteger name args =
  case lookupFlag name args >>= readMaybe of
    Just value | value >= 0 && value <= 4_102_444_800 -> Right value
    _ -> Left $ T.pack name <> " must be a Unix timestamp from 0 through 4102444800"

requireRecoveryText :: String -> [String] -> Either T.Text T.Text
requireRecoveryText name args =
  case T.strip . T.pack <$> lookupFlag name args of
    Just value | not (T.null value) && T.length value <= 200 -> Right value
    _ -> Left $ T.pack name <> " must be non-blank and at most 200 characters"

readFlag :: (Read a) => String -> a -> [String] -> a
readFlag name fallback args =
  case lookupFlag name args >>= readMaybe of
    Just value -> value
    Nothing -> fallback

lookupFlag :: String -> [String] -> Maybe String
lookupFlag _ [] = Nothing
lookupFlag name (flag : value : rest)
  | flag == name = Just value
  | otherwise = lookupFlag name (value : rest)
lookupFlag _ [_] = Nothing

recordOracleAdmissionBestEffort
  :: DbPool
  -> T.Text
  -> T.Text
  -> Maybe Integer
  -> Maybe Integer
  -> T.Text
  -> IO ()
recordOracleAdmissionBestEffort pool route outcome mMinPub mMaxPub rawErr = do
  let (reasonCode, safeDetail) = classifyOracleAdmissionError rawErr
      mSpread = (\hi lo -> fromIntegral (max 0 (hi - lo))) <$> mMaxPub <*> mMinPub
  res <- try @SomeException $ do
    nowSec <- floor <$> getPOSIXTime
    let mAge = (\lo -> fromIntegral (max 0 (nowSec - lo))) <$> mMinPub
    withDb pool $ \conn ->
      insertOracleAdmissionEvent conn nowSec route outcome reasonCode mMinPub mMaxPub mSpread mAge safeDetail
  case res of
    Left err | Just (_ :: SomeAsyncException) <- fromException err -> throwIO err
    _ -> pure ()

recordOracleStaleBestEffort :: DbPool -> Integer -> Integer -> Integer -> IO ()
recordOracleStaleBestEffort pool fetchedAt minPub maxPub = do
  let spreadSec = fromIntegral (max 0 (maxPub - minPub))
      ageSec = fromIntegral (max 0 (fetchedAt - minPub))
  res <- try @SomeException $
    withDb pool $ \conn ->
      insertOracleAdmissionEvent
        conn
        fetchedAt
        "latest"
        "stale_market_closed"
        "stale_price"
        (Just minPub)
        (Just maxPub)
        (Just spreadSec)
        (Just ageSec)
        "Signed Pyth latest response remained older than freshness threshold (FX market closed)"
  case res of
    Left err | Just (_ :: SomeAsyncException) <- fromException err -> throwIO err
    _ -> pure ()
