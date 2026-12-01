module Plether.Handlers.PerpsHistorySpec (spec) where

import Data.Aeson (object, (.=))
import Data.List (isInfixOf)
import Database.PostgreSQL.Simple (Query)
import Plether.Config
  ( Config (..)
  , LpSettlementMode (..)
  , PerpsCandleReadMode (..)
  , PerpsCandleWriteMode (..)
  )
import Plether.Insights.Competition
  ( CompetitionReleaseManifest (..)
  , july2026Competition
  )
import Plether.Database.Schema
  ( PerpsIndexerStatusRow (..)
  , PerpsOrderRow (..)
  , executionModeOracleFrozen
  , pendingPerpsExecutionEvidenceSql
  , perpsExecutionEvidenceLaneLimits
  , perpsOrderBaseSelectSql
  , updatePerpsOrderLifecycleReceiptSql
  )
import Plether.Handlers.PerpsHistory
  ( orderRowToJson
  , perpsOrdersIndexedThroughBlock
  , perpsHistoryRouter
  , perpsMarketStatsChainId
  )
import Test.Hspec

spec :: Spec
spec = do
  describe "perpsMarketStatsChainId" $
    it "uses the Perps chain for market activity stats" $ do
      perpsMarketStatsChainId testConfig `shouldBe` 421614

  describe "perpsHistoryRouter" $ do
    it "defaults to the configured current router" $
      perpsHistoryRouter testConfig Nothing
        `shouldBe` "0x9b9ddc783780a14e4930dbbcd94d6356a82725e8"

    it "normalizes an explicit release router" $
      perpsHistoryRouter testConfig (Just "  0x485703D16FE36369C134DEe2A61C057733E7830F  ")
        `shouldBe` "0x485703d16fe36369c134dee2a61c057733e7830f"

  describe "terminal evidence serializers and SQL source support (query results are tested in BackendUnitRepairSpec)" $ do
    it "contains account hydration and identity-match predicates" $ do
      queryContains updatePerpsOrderLifecycleReceiptSql "account = COALESCE(perps_orders.account, ?)"
      queryContains updatePerpsOrderLifecycleReceiptSql "AND (account IS NULL OR account = ?)"

    it "maps execution modes and contains the oracle-frozen assignment" $ do
      executionModeOracleFrozen "Live" `shouldBe` Just False
      executionModeOracleFrozen "FAD" `shouldBe` Just False
      executionModeOracleFrozen "Frozen" `shouldBe` Just True
      executionModeOracleFrozen "Unknown(0)" `shouldBe` Nothing
      queryContains updatePerpsOrderLifecycleReceiptSql "execution_oracle_frozen = ?"
      queryContains updatePerpsOrderLifecycleReceiptSql "execution_oracle_price = COALESCE(perps_orders.execution_oracle_price, ?)"
      queryContains updatePerpsOrderLifecycleReceiptSql "oracle_min_publish_time = COALESCE(perps_orders.oracle_min_publish_time, ?)"
      queryContains updatePerpsOrderLifecycleReceiptSql "oracle_max_publish_time = COALESCE(perps_orders.oracle_max_publish_time, ?)"

    it "calculates lane sizes and contains recent/backlog SQL ordering" $ do
      perpsExecutionEvidenceLaneLimits 5 `shouldBe` (2, 3)
      queryContains pendingPerpsExecutionEvidenceSql "WHERE execution_evidence_last_attempt_at IS NULL"
      queryContains pendingPerpsExecutionEvidenceSql "ORDER BY terminal_block_number DESC, order_id DESC"
      queryContains pendingPerpsExecutionEvidenceSql "NOT EXISTS"
      queryContains pendingPerpsExecutionEvidenceSql "execution_evidence_last_attempt_at < NOW() - INTERVAL '5 minutes'"
      queryContains pendingPerpsExecutionEvidenceSql "ORDER BY lane ASC, lane_order ASC"

    it "contains separate execution and activity VPI projections" $ do
      queryContains perpsOrderBaseSelectSql "o.execution_vpi_assets"
      queryContains perpsOrderBaseSelectSql "data->>'vpiAssets'"

    it "contains the legacy execution-bounty fallback expression" $ do
      queryContains perpsOrderBaseSelectSql "data->>'executionBountyAssets'"
      queryContains perpsOrderBaseSelectSql "jsonb_build_object('executionBountyAssets'"
      queryContains perpsOrderBaseSelectSql "e.event_name = 'IntentRegistered'"

    it "contains the canonical terminal-event block-hash projection" $ do
      queryContains perpsOrderBaseSelectSql "terminal_event.block_hash"
      queryContains perpsOrderBaseSelectSql "e.block_number = o.terminal_block_number"
      queryContains perpsOrderBaseSelectSql "e.event_name = 'OrderFinalized'"

    it "contains preceding-finalization bounds for batched activity" $ do
      queryContains perpsOrderBaseSelectSql "e.order_id = o.order_id"
      queryContains perpsOrderBaseSelectSql "'OrderFinalized'"
      queryContains perpsOrderBaseSelectSql "o.terminal_status = 'Executed'"
      queryContains perpsOrderBaseSelectSql "a.activity_type IN ('Open', 'Close')"
      queryContains perpsOrderBaseSelectSql "a.log_index < terminal_event.log_index"
      queryContains perpsOrderBaseSelectSql "a.log_index > previous_terminal_event.log_index"
      queryContains perpsOrderBaseSelectSql "ORDER BY a.log_index DESC"

    it "contains the lifecycle client-identity predicate" $
      queryContains perpsOrderBaseSelectSql "o.client_order_id IS NOT NULL"

    it "serializes signed activity VPI as a lossless decimal string" $
      orderRowToJson
        executedOrderRow
        `shouldBe` object
          [ "orderId" .= ("9202" :: String)
          , "orderRouter" .= ("0xrouter" :: String)
          , "account" .= ("0xaccount" :: String)
          , "side" .= (1 :: Int)
          , "commitTxHash" .= ("0xcommit" :: String)
          , "commitBlockNumber" .= ("293014692" :: String)
          , "commitTimestamp" .= (1_785_437_833 :: Integer)
          , "terminalTxHash" .= ("0xreveal" :: String)
          , "terminalBlockNumber" .= ("293014724" :: String)
          , "terminalBlockHash" .= ("0xterminalblock" :: String)
          , "terminalTimestamp" .= (1_785_437_841 :: Integer)
          , "terminalStatus" .= ("Executed" :: String)
          , "executionPrice" .= ("98391251" :: String)
          , "vpiAssets" .= ("182822887" :: String)
          , "frozenCloseSpreadAssets" .= ("0" :: String)
          , "executionEconomicsVersion" .= (2 :: Int)
          , "executionOraclePrice" .= ("98391482" :: String)
          , "executionOracleFrozen" .= False
          , "oracleMinPublishTime" .= ("1785437834" :: String)
          , "oracleMaxPublishTime" .= ("1785437834" :: String)
          , "oracleDerivationVersion" .= (1 :: Int)
          , "clientOrderId" .= ("0xclient" :: String)
          , "receiptHash" .= ("0xreceipt" :: String)
          , "terminalReason" .= ("Executed" :: String)
          , "executionMode" .= ("Live" :: String)
          , "receiptEconomics" .= object
              [ "executionBountyAssets" .= ("200000" :: String)
              , "vpiAssets" .= ("182822887" :: String)
              , "frozenSpreadAssets" .= ("0" :: String)
              ]
          , "activityType" .= ("Close" :: String)
          , "activitySizeDelta" .= ("98308614058332359914207" :: String)
          , "activityPrice" .= ("98391251" :: String)
          , "activityVpiAssets" .= ("-182822887" :: String)
          , "activityPnlAssets" .= ("104909054" :: String)
          ]

  describe "account order indexed-through proof" $ do
    it "exposes the indexer cursor when canonical indexer state exists" $
      perpsOrdersIndexedThroughBlock (Just indexerStatusRow)
        `shouldBe` Just 293_014_900

    it "does not manufacture an indexed-through proof from returned rows" $
      perpsOrdersIndexedThroughBlock Nothing
        `shouldBe` Nothing

queryContains :: Query -> String -> Expectation
queryContains sql fragment =
  show sql `shouldSatisfy` isInfixOf fragment

executedOrderRow :: PerpsOrderRow
executedOrderRow =
  PerpsOrderRow
    { porOrderId = 9202
    , porOrderRouter = "0xrouter"
    , porAccount = Just "0xaccount"
    , porSide = Just 1
    , porCommitTxHash = Just "0xcommit"
    , porCommitBlockNumber = Just 293_014_692
    , porCommitTimestamp = Just 1_785_437_833
    , porTerminalTxHash = Just "0xreveal"
    , porTerminalBlockNumber = Just 293_014_724
    , porTerminalBlockHash = Just "0xterminalblock"
    , porTerminalTimestamp = Just 1_785_437_841
    , porTerminalStatus = "Executed"
    , porFailureReason = Nothing
    , porExecutionPrice = Just 98_391_251
    , porExecutionVpiAssets = Just 182_822_887
    , porExecutionFrozenCloseSpreadAssets = Just 0
    , porExecutionEconomicsVersion = Just 2
    , porExecutionOraclePrice = Just 98_391_482
    , porExecutionOracleFrozen = Nothing
    , porOracleMinPublishTime = Just 1_785_437_834
    , porOracleMaxPublishTime = Just 1_785_437_834
    , porOracleDerivationVersion = Just 1
    , porClientOrderId = Just "0xclient"
    , porReceiptHash = Just "0xreceipt"
    , porTerminalReason = Just "Executed"
    , porPendingReason = Nothing
    , porExecutionMode = Just "Live"
    , porFailedConstraint = Nothing
    , porReceiptEconomics = Just $ object
        [ "executionBountyAssets" .= ("200000" :: String)
        , "vpiAssets" .= ("182822887" :: String)
        , "frozenSpreadAssets" .= ("0" :: String)
        ]
    , porCleanupActor = Nothing
    , porActivityType = Just "Close"
    , porActivitySizeDelta = Just 98_308_614_058_332_359_914_207
    , porActivityPrice = Just 98_391_251
    , porActivityVpiAssets = Just (-182_822_887)
    , porActivityPnlAssets = Just 104_909_054
    , porSortBlock = 293_014_724
    }

indexerStatusRow :: PerpsIndexerStatusRow
indexerStatusRow =
  PerpsIndexerStatusRow
    { pisIndexerName = "perps-history-costs-v2"
    , pisChainId = 421614
    , pisReleaseRouter = "0xrouter"
    , pisLastIndexedBlock = 293_014_900
    , pisLastIndexedBlockHash = Just "0xindexedblock"
    }

testConfig :: Config
testConfig =
  Config
    { cfgRpcUrl = "https://eth-sepolia.example"
    , cfgRpcAuthToken = Nothing
    , cfgChainId = 11155111
    , cfgPort = 3001
    , cfgCorsOrigins = []
    , cfgDeployments = []
    , cfgDatabaseUrl = Nothing
    , cfgIndexerStartBlock = 0
    , cfgPythBenchmarksUrl = "https://benchmarks.pyth.network"
    , cfgPythHistoryUrl = "https://pyth.dourolabs.app/v1"
    , cfgPythHermesUrl = "https://hermes.pyth.network"
    , cfgPythApiKey = Nothing
    , cfgPythBackfillDays = 7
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
    , cfgPerpsRpcUrl = "https://arb-sepolia.example"
    , cfgPerpsRpcAuthToken = Nothing
    , cfgPerpsChainId = 421614
    , cfgPerpsSettlementToken = "0x4b44312d1f94d3d79a36a875691d768dd6c0575f"
    , cfgPerpsOrderRouter = "0x9b9ddc783780a14e4930dbbcd94d6356a82725e8"
    , cfgPerpsOrderLifecycleBook = Nothing
    , cfgPerpsCfdEngine = "0x55e5d20ebc41234584fe0ba3c6ddcf71b3cbb2cb"
    , cfgPerpsCfdEngineLens = "0xfffd7ef10a3cdd70a9f4d21a8349f70ce059dd7e"
    , cfgPerpsCfdEngineSettlementSidecar = "0x174b1231edbd6379877706c06898a20a5475ae73"
    , cfgPerpsMarginClearinghouse = "0xe91f82bd0e1a3ebc78ee0d7c9c745029c2d324c7"
    , cfgPerpsPletherOracle = "0x0000000000000000000000000000000000000000"
    , cfgPerpsAccountLens = "0xf520133a4f757a68a523c704512af24b1f5b7762"
    , cfgPerpsHousePool = "0x587c9863bb46fd5282a4ca2ea99589e3e8543962"
    , cfgPerpsSettlementMonitorLens = "0xb80b72b6517d53ed6387c9873ea4b61d0c97ade8"
    , cfgPerpsIndexerStartBlock = 0
    , cfgVaultHistoryHousePoolAddress = "0x0000000000000000000000000000000000000001"
    , cfgVaultHistorySeniorVaultAddress = "0x0000000000000000000000000000000000000002"
    , cfgVaultHistoryJuniorVaultAddress = "0x0000000000000000000000000000000000000003"
    , cfgVaultHistoryDeploymentBlock = 0
    , cfgVaultHistoryConfirmations = 12
    , cfgInsightsCompetitionRules = july2026Competition
    , cfgInsightsCompetitionReleaseManifest = testReleaseManifest
    , cfgRegistrationConfig = Nothing
    , cfgFaucetGuardConfig = Nothing
    , cfgFaucetPrivateKey = Nothing
    , cfgTestnetMarginFundingEnabled = False
    , cfgKeeperPrivateKey = Nothing
    , cfgKeeperPollSeconds = 1
    , cfgKeeperIdlePollSeconds = 5
    , cfgKeeperMaxBatchSize = 20
    , cfgKeeperConfirmations = 1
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

testReleaseManifest :: CompetitionReleaseManifest
testReleaseManifest =
  CompetitionReleaseManifest
    { crmReleaseId = "perps-history-test"
    , crmChainId = 421614
    , crmSettlementToken = "0xB15503d70B0eAa644dc6650d2A248762F7c5bCE3"
    , crmOrderRouter = "0x04E3103752f623fBcDcD01f588590Af4c53E4c1E"
    , crmMarginClearinghouse = "0x19c2f60f6312EAF9acDE4C2b04551a05cA9bE76e"
    , crmAccountLens = "0xC4C886A6F1D7CB22C833AC1b29f29Da43AfbcCd1"
    , crmCfdEngine = "0x6A25eA1015b5f032d8a2D95d57AEfcB99219bF0a"
    , crmCfdEngineLens = "0xa9aA3F66A88826C6856E1Fc915805784845A6b64"
    , crmSettlementSidecar = "0x0b65286A091266504502179558411935c339f8a6"
    , crmPletherOracle = "0x0000000000000000000000000000000000000000"
    , crmIndexerStartBlock = 0
    }
