module Plether.Perps.CriticalPathSpec
  ( testConfig
  , makeApiApplication
  , criticalPathSpec
  , withCriticalPathDatabase
  ) where

import Control.Concurrent (newEmptyMVar, putMVar, takeMVar, threadDelay, tryPutMVar)
import Control.Concurrent.Async (replicateConcurrently, wait, withAsync)
import Control.Exception (bracket, finally)
import Control.Monad (forM_, void)
import Data.Aeson (Value (..))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Foldable (toList)
import Data.IORef (newIORef)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Database.PostgreSQL.Simple
  ( Only (..)
  , execute
  , execute_
  , query
  , query_
  , withTransaction
  )
import Network.HTTP.Client
  ( Manager
  , defaultManagerSettings
  , newManager
  )
import Network.HTTP.Types.Status (status200, status503)
import Network.Wai (Application)
import Network.Wai.Test
  ( SResponse (..)
  , defaultRequest
  , request
  , runSession
  , setPath
  )
import Plether.AA.Policy (newRateLimiter)
import Plether.Api (appWithReleaseState)
import Plether.Cache (newAppCache)
import Plether.Config
  ( Config (..)
  , LpSettlementMode (..)
  , PerpsCandleReadMode (..)
  , PerpsCandleWriteMode (..)
  )
import Plether.Database
  ( DbPool
  , chartDbMaxConnections
  , dbPoolMaxConnections
  , dbPoolObservation
  , destroyDbPool
  , newDbPool
  , withDb
  )
import Plether.Database.Observation (PoolSnapshot (..), readPoolSnapshot)
import Plether.Database.Schema
  ( deletePerpsHistoryFromBlock
  , ensureBasketSnapshotSchema
  , ensurePerpsHistorySchema
  , ensurePerpsKeeperSchema
  , markPerpsKeeperOrderExecuted
  , upsertPerpsKeeperOrderCommitted
  )
import Plether.Ethereum.Client (RpcClientOptions (..), newClientWithManager)
import Plether.Handlers.TestnetFaucetGuard (newFaucetGuardState)
import Plether.Insights.Competition
  ( CompetitionReleaseManifest (..)
  , CompetitionRules (crSlug)
  , july2026Competition
  )
import Plether.Perps.CriticalPathFixture
import Plether.Perps.HistoryIndexer (runPerpsIndexer)
import System.Timeout (timeout)
import Test.Hspec
  ( Expectation
  , Spec
  , describe
  , expectationFailure
  , it
  , shouldBe
  , shouldReturn
  )
import Web.Scotty (scottyApp)

criticalPathSpec :: Text -> Spec
criticalPathSpec databaseUrl =
  describe "deterministic Perps critical path" $ do
    it "keeps account orders available while chart reads saturate their database allowance" $
      withCriticalPathDatabase databaseUrl $ \pool -> do
        manager <- newManager defaultManagerSettings
        let rpcUrl = "http://127.0.0.1:1"
            config = (testConfig databaseUrl rpcUrl)
              { cfgPerpsCandleReadMode = PerpsCandleReadsRollup
              , cfgPerpsCandleReadIntervals = [3600]
              }
        api <- makeApiApplication True manager pool config rpcUrl
        start <- newEmptyMVar
        firstResponse <- newEmptyMVar
        let getPath path = runSession (request $ setPath defaultRequest path) api
            history = "/api/perps/basket/history?range=24h&interval=3600"
            getComponents = getPath (history <> "&includeComponents=true")
            componentRead = do
              response <- getComponents
              void $ tryPutMVar firstResponse response
              pure $ simpleStatus response
            snapshot = readPoolSnapshot $ dbPoolObservation pool
            awaitActive count = do
              active <- length . psActive <$> snapshot
              if active == count then pure () else threadDelay 1000 >> awaitActive count
            holdOther 0 action = action
            holdOther n action = withDb pool $ \_ -> holdOther (n - 1) action
            burst = takeMVar start >> replicateConcurrently (chartDbMaxConnections + 1) componentRead
        withDb pool ensureBasketSnapshotSchema
        -- Establish a successful baseline and initialize the Scotty routes
        -- before measuring database contention on the running application.
        simpleStatus <$> getComponents `shouldReturn` status200
        withAsync burst $ \requests -> do
          -- Only the chart table is locked. No chart query can finish until
          -- this transaction ends, even on a very fast test database.
          withDb pool $ \conn -> withTransaction conn $ do
            void $ execute_ conn "LOCK TABLE perps_basket_snapshots IN ACCESS EXCLUSIVE MODE"
            putMVar start ()
            first <- timeout 5_000_000 $ takeMVar firstResponse
            maybe (expectationFailure "Excess chart request queued") assertChartBusy first
            timeout 5_000_000 (awaitActive (chartDbMaxConnections + 1)) `shouldReturn` Just ()
            before <- snapshot
            forM_
              [ history
              , "/api/perps/basket/candles?interval=3600&cursor=1800000"
              , "/api/perps/basket/candles/current?interval=3600"
              ] $ \path -> getPath path >>= assertChartBusy
            after <- snapshot
            psAcquired after `shouldBe` psAcquired before
            psWaiting after `shouldBe` 0
            -- The lock owner occupies one non-chart connection. Hold all
            -- the others except the last, then exercise the real orders route.
            let otherHolders = dbPoolMaxConnections - chartDbMaxConnections - 2
            orders <- timeout 5_000_000 $ holdOther otherHolders $ do
              ready <- snapshot
              length (psActive ready) `shouldBe` dbPoolMaxConnections - 1
              body <- getApiJson api ordersPath
              served <- snapshot
              psAcquired served `shouldBe` psAcquired ready + 1
              assertPath body ["data", "orders"] $ Aeson.toJSON ([] :: [Value])
            orders `shouldBe` Just ()
          statuses <- wait requests
          length (filter (== status200) statuses) `shouldBe` chartDbMaxConnections
        simpleStatus <$> getComponents `shouldReturn` status200

    it "reconciles V2 lifecycle identity, canonical receipts, and reorgs" $
      withScriptedChain $ \chain ->
        withCriticalPathDatabase databaseUrl $ \pool -> do
          manager <- newManager defaultManagerSettings
          let config = testConfig databaseUrl $ fixtureRpcUrl chain
          preparedApplication <-
            makeApiApplication False manager pool config (fixtureRpcUrl chain)
          preparedResponse <- runSession
            (request $ setPath defaultRequest $ Text.encodeUtf8 waitPath)
            preparedApplication
          simpleStatus preparedResponse `shouldBe` status503
          Aeson.eitherDecode (simpleBody preparedResponse) `shouldBe` Right
            (Aeson.object ["error" Aeson..= Aeson.object
              ["code" Aeson..= ("PERPS_RELEASE_NOT_DEPLOYED" :: Text),
               "message" Aeson..= ("Perps release is prepared; deployment is required" :: Text)]])
          -- This chain fixture is a deployed historical V2 release. Prepared
          -- deployments remain guarded independently by the control above.
          apiApplication <-
            makeApiApplication True manager pool config (fixtureRpcUrl chain)
          (runScenario manager pool apiApplication chain)
            `finally` assertNoUnexpectedRequests chain

assertChartBusy :: SResponse -> Expectation
assertChartBusy response = do
  simpleStatus response `shouldBe` status503
  lookup "Cache-Control" (simpleHeaders response) `shouldBe` Just "no-store"
  lookup "Retry-After" (simpleHeaders response) `shouldBe` Just "1"
  (Aeson.decode (simpleBody response) >>= \body -> lookupPath body ["error", "code"])
    `shouldBe` Just (String "RATE_LIMITED")

runScenario
  :: Manager
  -> DbPool
  -> Application
  -> ScriptedChain
  -> IO ()
runScenario manager pool apiApplication chain = do
  seedFastKeeperTerminal pool
  setTraceAvailable chain True

  -- V1 keeper state is deliberately ignored. The V2 wait endpoint only
  -- returns lifecycle-backed indexed history with a client intent identity.
  fastWait <- getApiJson apiApplication waitPath
  assertPath fastWait ["data", "timedOut"] $ Bool True
  assertPath fastWait ["data", "order"] Null

  -- Finalization identity comes from canonical V2 lifecycle evidence, while
  -- exact execution economics are enriched through Alchemy callTracer output.
  runIndexer manager pool chain
  getDebugTraceRequestCount chain `shouldReturnValue` 1
  (terminalOrder, waitOrder) <-
    getOrderFromBothEndpoints apiApplication
  forM_ [terminalOrder, waitOrder] $ \order -> do
    assertCanonicalTerminal
      order
      commitTxHashA
      terminalTxHashA
      terminalBlockHashA
      receiptHashA
      evidenceA
    assertReceiptEconomics order evidenceA
    assertField order "activityVpiAssets" $
      String $ decimal $ efActivityVpiAssets evidenceA
  indexedOrders <- getApiJson apiApplication ordersPath
  assertPath indexedOrders ["data", "indexedThroughBlock"] $
    String $ decimal terminalBlockNumber

  -- Re-indexing is idempotent and cannot mutate the canonical receipt.
  runIndexer manager pool chain
  getDebugTraceRequestCount chain `shouldReturnValue` 1
  stableOrder <- getFirstOrder apiApplication
  stableOrder `shouldBe` terminalOrder

  -- Reorg A into a branch containing only a replacement commit. Canonical
  -- history must rewind to the replacement V2 intent and /wait must continue
  -- ignoring the stale V1 keeper terminal A.
  setCanonicalBranch chain CommittedOnly
  runIndexer manager pool chain
  committedOrder <- getFirstOrder apiApplication
  assertField committedOrder "terminalStatus" $ String "Committed"
  assertField committedOrder "commitTxHash" $
    String committedOnlyCommitTxHash
  assertField committedOrder "commitBlockNumber" $
    String $ decimal commitBlockNumber
  assertMissingFields
    committedOrder
    [ "terminalTxHash"
    , "terminalBlockNumber"
    , "terminalBlockHash"
    , "executionPrice"
    , "vpiAssets"
    , "frozenCloseSpreadAssets"
    , "executionEconomicsVersion"
    , "executionOraclePrice"
    , "executionOracleFrozen"
    , "oracleMinPublishTime"
    , "oracleMaxPublishTime"
    , "oracleDerivationVersion"
    , "activityType"
    , "activityVpiAssets"
    ]
  committedWait <- getApiJson apiApplication waitPath
  assertPath committedWait ["data", "timedOut"] $ Bool True
  committedWaitOrder <- requirePath committedWait ["data", "order"]
  assertField committedWaitOrder "terminalStatus" $ String "Committed"
  assertMissingField committedWaitOrder "terminalTxHash"

  -- Reorg again so even the commit disappears. The old keeper terminal remains
  -- irrelevant when the V2 intent disappears.
  setCanonicalBranch chain Empty
  runIndexer manager pool chain
  emptyOrders <- getApiJson apiApplication ordersPath
  assertPath emptyOrders ["data", "orders"] $ Aeson.toJSON ([] :: [Value])
  emptyWait <- getApiJson apiApplication waitPath
  assertPath emptyWait ["data", "timedOut"] $ Bool True
  assertPath emptyWait ["data", "order"] Null

  -- Canonical replacement B is accepted and enriched independently.
  setCanonicalBranch chain TerminalB
  runIndexer manager pool chain
  getDebugTraceRequestCount chain `shouldReturnValue` 2
  (replacementOrder, replacementWaitOrder) <-
    getOrderFromBothEndpoints apiApplication
  forM_ [replacementOrder, replacementWaitOrder] $ \order -> do
    assertCanonicalTerminal
      order
      commitTxHashB
      terminalTxHashB
      terminalBlockHashB
      receiptHashB
      evidenceB
    assertReceiptEconomics order evidenceB

  oldTerminalEventCount <- countTerminalEvents pool terminalTxHashA
  oldTerminalEventCount `shouldBe` 0


runIndexer :: Manager -> DbPool -> ScriptedChain -> IO ()
runIndexer manager pool chain =
  runPerpsIndexer manager pool $ testIndexerConfig chain

makeApiApplication
  :: Bool
  -> Manager
  -> DbPool
  -> Config
  -> Text
  -> IO Application
makeApiApplication deployed manager pool config rpcUrl = do
  cache <- newAppCache
  rateLimiter <- newRateLimiter
  faucetGuardState <- newFaucetGuardState
  mainRequestId <- newIORef 1
  perpsRequestId <- newIORef 1
  client <-
    newClientWithManager
      manager
      mainRequestId
      (RpcClientOptions rpcUrl Nothing "integration-api-core")
  perpsClient <-
    newClientWithManager
      manager
      perpsRequestId
      (RpcClientOptions rpcUrl Nothing "integration-api-perps")
  scottyApp $
    appWithReleaseState deployed cache client perpsClient config (Just pool) manager rateLimiter faucetGuardState (pure (Aeson.object [])) Nothing

withCriticalPathDatabase :: Text -> (DbPool -> IO a) -> IO a
withCriticalPathDatabase databaseUrl action =
  bracket (newDbPool databaseUrl) destroyDbPool $ \pool -> do
    prepareDatabase pool
    action pool `finally` cleanupDatabase pool

prepareDatabase :: DbPool -> IO ()
prepareDatabase pool = do
  withDb pool $ \connection -> do
    databaseNames <-
      (query_ connection "SELECT current_database()" :: IO [Only Text])
    case databaseNames of
      [Only databaseName]
        | "critical_path" `Text.isInfixOf` Text.toLower databaseName ->
            pure ()
      [Only databaseName] ->
        fail $
          "Refusing to run the destructive integration setup against database "
            <> Text.unpack databaseName
            <> "; its name must contain critical_path"
      _ -> fail "PostgreSQL did not return exactly one current_database() row"
    ensurePerpsHistorySchema connection
    ensurePerpsKeeperSchema connection
  cleanupDatabase pool

cleanupDatabase :: DbPool -> IO ()
cleanupDatabase pool =
  withDb pool $ \connection -> do
    void $ execute connection "DELETE FROM perps_keeper_broadcasts WHERE order_router = ?"
      (Only $ Text.toLower testRouter)
    deletePerpsHistoryFromBlock
      connection
      testChainId
      testRouter
      0
    -- Fixture-owned placeholder rows may not have block evidence yet; the
    -- canonical rewind intentionally cannot match NULL block comparisons.
    -- Remove all rows in this dedicated test deployment, not other releases.
    void $ execute connection "DELETE FROM perps_orders WHERE chain_id = ? AND order_router = ?"
      (testChainId, Text.toLower testRouter)
    void $
      execute
        connection
        "DELETE FROM perps_indexer_state \
        \WHERE chain_id = ? AND release_router = ?"
        (testChainId, Text.toLower testRouter)
    void $
      execute
        connection
        "DELETE FROM perps_keeper_orders WHERE order_router = ?"
        (Only $ Text.toLower testRouter)
    void $
      execute
        connection
        "DELETE FROM perps_keeper_state WHERE order_router = ?"
        (Only $ Text.toLower testRouter)

seedFastKeeperTerminal :: DbPool -> IO ()
seedFastKeeperTerminal pool =
  withDb pool $ \connection -> do
    upsertPerpsKeeperOrderCommitted
      connection
      testRouter
      testOrderId
      testAccount
      1
      commitBlockNumber
      commitBlockNumber
      1_785_437_800
      commitTxHashA
    markPerpsKeeperOrderExecuted
      connection
      testRouter
      testOrderId
      terminalTxHashA
      terminalBlockNumber
      (efExecutionPrice evidenceA)

countTerminalEvents :: DbPool -> Text -> IO Integer
countTerminalEvents pool txHash =
  withDb pool $ \connection -> do
    rows <-
      ( query
          connection
          "SELECT COUNT(*) FROM perps_events \
          \WHERE chain_id = ? AND release_router = ? AND tx_hash = ?"
          (testChainId, Text.toLower testRouter, Text.toLower txHash)
          :: IO [Only Integer]
      )
    case rows of
      [Only count] -> pure count
      _ -> fail "Expected one COUNT(*) row for canonical terminal events"

getOrderFromBothEndpoints :: Application -> IO (Value, Value)
getOrderFromBothEndpoints apiApplication = do
  order <- getFirstOrder apiApplication
  waitResponse <- getApiJson apiApplication waitPath
  assertPath waitResponse ["data", "timedOut"] $ Bool False
  waitOrder <- requirePath waitResponse ["data", "order"]
  pure (order, waitOrder)

getFirstOrder :: Application -> IO Value
getFirstOrder apiApplication = do
  response <- getApiJson apiApplication ordersPath
  case lookupPath response ["data", "orders"] of
    Just (Array orders) ->
      case toList orders of
        [order] -> pure order
        values -> do
          expectationFailure $
            "Expected exactly one canonical order, got "
              <> show (length values)
          pure Null
    value -> do
      expectationFailure $
        "Expected data.orders array, got " <> show value
      pure Null

getApiJson :: Application -> Text -> IO Value
getApiJson apiApplication path = do
  response <-
    runSession
      (request $ setPath defaultRequest $ Text.encodeUtf8 path)
      apiApplication
  simpleStatus response `shouldBe` status200
  case Aeson.eitherDecode $ simpleBody response of
    Left err -> do
      expectationFailure $
        "API response was not valid JSON: " <> err
      pure Null
    Right value -> pure value

assertCanonicalTerminal
  :: Value
  -> Text
  -> Text
  -> Text
  -> Text
  -> EvidenceFixture
  -> Expectation
assertCanonicalTerminal order commitTxHash txHash blockHash receiptHash evidence = do
  assertField order "terminalStatus" $ String "Executed"
  assertField order "commitTxHash" $ String commitTxHash
  assertField order "terminalTxHash" $ String txHash
  assertField order "terminalBlockNumber" $
    String $ decimal terminalBlockNumber
  assertField order "terminalBlockHash" $ String blockHash
  assertField order "clientOrderId" $ String testClientOrderId
  assertField order "receiptHash" $ String receiptHash
  assertField order "terminalReason" $ String "Executed"
  assertField order "executionMode" $ String "Live"
  assertField order "executionPrice" $
    String $ decimal $ efExecutionPrice evidence

assertReceiptEconomics :: Value -> EvidenceFixture -> Expectation
assertReceiptEconomics order evidence = do
  assertPath order ["receiptEconomics", "vpiAssets"] $
    String $ decimal $ efVpiAssets evidence
  assertPath order ["receiptEconomics", "frozenSpreadAssets"] $
    String $ decimal $ efFrozenCloseSpreadAssets evidence
  assertField order "executionEconomicsVersion" $
    Aeson.toJSON (2 :: Int)

assertField :: Value -> Text -> Value -> Expectation
assertField value fieldName expected =
  lookupObjectField value fieldName `shouldBe` Just expected

assertMissingField :: Value -> Text -> Expectation
assertMissingField value fieldName =
  lookupObjectField value fieldName `shouldBe` Nothing

assertMissingFields :: Value -> [Text] -> Expectation
assertMissingFields value =
  mapM_ $ assertMissingField value

assertPath :: Value -> [Text] -> Value -> Expectation
assertPath value path expected =
  lookupPath value path `shouldBe` Just expected

requirePath :: Value -> [Text] -> IO Value
requirePath value path =
  case lookupPath value path of
    Just result -> pure result
    Nothing -> do
      expectationFailure $
        "Missing JSON path " <> show path <> " in " <> show value
      pure Null

lookupPath :: Value -> [Text] -> Maybe Value
lookupPath value [] = Just value
lookupPath value (fieldName : rest) =
  lookupObjectField value fieldName >>= (`lookupPath` rest)

lookupObjectField :: Value -> Text -> Maybe Value
lookupObjectField (Object objectValue) fieldName =
  KeyMap.lookup (Key.fromText fieldName) objectValue
lookupObjectField _ _ = Nothing

shouldReturnValue :: (Show a, Eq a) => IO a -> a -> IO ()
shouldReturnValue action expected =
  action >>= (`shouldBe` expected)

ordersPath :: Text
ordersPath =
  "/api/perps/accounts/"
    <> testAccount
    <> "/orders?router="
    <> testRouter
    <> "&limit=30"

waitPath :: Text
waitPath =
  "/api/perps/orders/"
    <> decimal testOrderId
    <> "/wait?router="
    <> testRouter
    <> "&account="
    <> testAccount
    <> "&timeoutSeconds=1"

decimal :: Integer -> Text
decimal = Text.pack . show

testConfig :: Text -> Text -> Config
testConfig databaseUrl rpcUrl =
  Config
    { cfgRpcUrl = rpcUrl
    , cfgRpcAuthToken = Nothing
    , cfgChainId = testChainId
    , cfgPort = 3001
    , cfgCorsOrigins = []
    , cfgDeployments = []
    , cfgDatabaseUrl = Just databaseUrl
    , cfgIndexerStartBlock = 0
    , cfgPythBenchmarksUrl = "https://benchmarks.pyth.network"
    , cfgPythHistoryUrl = "https://pyth.dourolabs.app/v1"
    , cfgPythHermesUrl = "https://hermes.pyth.network"
    , cfgPythApiKey = Nothing
    , cfgPythBackfillDays = 1
    , cfgPythSampleIntervalSeconds = 60
    , cfgPythLatestMaxAgeSeconds = 10
    , cfgPythIngestionEnabled = False
    , cfgPerpsCandleWriteMode = PerpsCandleWritesOff
    , cfgPerpsCandleReadMode = PerpsCandleReadsLegacy
    , cfgPerpsCandleReadIntervals = []
    , cfgPerpsCandleShadowSampleBps = 0
    , cfgPerpsCandleStrictCoverage = True
    , cfgPerpsCandleLatenessSeconds = 120
    , cfgPerpsCandleFinalizationGraceSeconds = 15
    , cfgPerpsRpcUrl = rpcUrl
    , cfgPerpsRpcAuthToken = Nothing
    , cfgPerpsChainId = testChainId
    , cfgPerpsSettlementToken = testClearinghouse
    , cfgPerpsOrderRouter = testRouter
    , cfgPerpsOrderLifecycleBook = Just testLifecycleBook
    , cfgPerpsCfdEngine = testEngine
    , cfgPerpsCfdEngineLens = testLens
    , cfgPerpsCfdEngineSettlementSidecar = testSidecar
    , cfgPerpsMarginClearinghouse = testClearinghouse
    , cfgPerpsPletherOracle = testOracle
    , cfgPerpsAccountLens = testLens
    , cfgPerpsHousePool = "0x587c9863bb46fd5282a4ca2ea99589e3e8543962"
    , cfgPerpsSettlementMonitorLens = "0xb80b72b6517d53ed6387c9873ea4b61d0c97ade8"
    , cfgPerpsIndexerStartBlock = commitBlockNumber
    , cfgVaultHistoryHousePoolAddress = "0x587c9863bb46fd5282a4ca2ea99589e3e8543962"
    , cfgVaultHistorySeniorVaultAddress = "0xee755754319be980dd0f7df77107720485fe9d20"
    , cfgVaultHistoryJuniorVaultAddress = "0x1d4beed4d594cadfe4c3c5bdc8174b0fbfc4aaf0"
    , cfgVaultHistoryDeploymentBlock = 0
    , cfgVaultHistoryConfirmations = 0
    , cfgInsightsCompetitionRules = july2026Competition
    , cfgInsightsCompetitionReleaseManifest = testCompetitionReleaseManifest
    , cfgRegistrationConfig = Nothing
    , cfgFaucetGuardConfig = Nothing
    , cfgFaucetPrivateKey = Nothing
    , cfgTestnetMarginFundingEnabled = False
    , cfgKeeperPrivateKey = Nothing
    , cfgKeeperPollSeconds = 1
    , cfgKeeperIdlePollSeconds = 5
    , cfgKeeperMaxBatchSize = 20
    , cfgKeeperConfirmations = 0
    , cfgKeeperGasBufferBps = 2000
    , cfgKeeperFeeBufferBps = 2500
    , cfgLpSettlementMode = LpSettlementOff
    , cfgLpSettlementPrivateKey = Nothing
    , cfgLpSettlementSeniorVault = "0xee755754319be980dd0f7df77107720485fe9d20"
    , cfgLpSettlementJuniorVault = "0x1d4beed4d594cadfe4c3c5bdc8174b0fbfc4aaf0"
    , cfgLpSettlementPollSeconds = 15
    , cfgLpSettlementMaxDrainTransactions = 4
    , cfgLpSettlementPendingReplacementSeconds = 60
    , cfgLpSettlementMaxReplacements = 3
    , cfgLpSettlementMaxTxCostWei = 0
    }

testCompetitionReleaseManifest :: CompetitionReleaseManifest
testCompetitionReleaseManifest =
  CompetitionReleaseManifest
    { crmReleaseId = crSlug july2026Competition
    , crmChainId = testChainId
    , crmSettlementToken = testClearinghouse
    , crmOrderRouter = testRouter
    , crmMarginClearinghouse = testClearinghouse
    , crmAccountLens = testLens
    , crmCfdEngine = testEngine
    , crmCfdEngineLens = testLens
    , crmSettlementSidecar = testSidecar
    , crmPletherOracle = testOracle
    , crmIndexerStartBlock = commitBlockNumber
    }
