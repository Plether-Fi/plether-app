module Plether.Insights.DatabaseSpec
  ( insightsDatabaseSpec
  ) where

import Control.Exception (SomeException, bracket, finally, try, throwIO, fromException)
import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.Async (mapConcurrently_)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar, tryReadMVar)
import qualified Plether.Insights.RegistrationDatabaseSpec as RegistrationBenchmark
import Control.Monad (void, forM_, forM, when, unless)
import Data.Aeson (Value (..), encode, object, toJSON, (.=), eitherDecodeFileStrict', decode)
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Base16 as Base16
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Unique (hashUnique, newUnique)
import Database.PostgreSQL.Simple.Types (Query (..))
import GHC.Clock (getMonotonicTimeNSec)
import System.Environment (lookupEnv)
import System.Timeout (timeout)
import Data.String (fromString)
import qualified Data.ByteString.Lazy as LBS
import Data.IORef (newIORef, modifyIORef', readIORef)
import Data.Foldable (toList)
import Network.HTTP.Client (newManager, defaultManagerSettings)
import Network.HTTP.Types (status200)
import Network.Wai (strictRequestBody, responseLBS)
import Network.Wai.Handler.Warp (testWithApplication)
import Plether.Config (PerpsCandleWriteMode (..))
import Plether.Perps.HistoryIndexer
  ( enrichSettlementReceipts, defaultPerpsAddresses, PerpsAddresses (..), PerpsIndexerConfig (..), PerpsIndexerMode (..),
    parseReplayLogEntry, parsePerpsLog, RpcLog (..), ParsedPerpsLog (..) )
import Data.List (find, sort)
import Data.Char (isSpace)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TextEncoding
import Data.Time (UTCTime, addUTCTime, getCurrentTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Database.PostgreSQL.Simple (Connection, Only (..), close, connectPostgreSQL, execute, execute_, query, query_, withTransaction)
import Plether.Database.Insights.Registration (RegistrationCleanupResult (..))
import Plether.Insights.Registration.Cleanup (runRegistrationCleanupOnce)
import Plether.Handlers.InsightsExecution
  ( ensureTxSenderCacheTable
  , fetchLiquidationQuality
  , fetchOrderLatencies24h
  , fetchProtectionQuality
  , fetchRecentTrades
  )
import Plether.Handlers.InsightsLiquidity
  ( ReturnReportAuditRow (..)
  , fetchRecentReturnReports
  )
import Plether.Handlers.InsightsWallets
  ( AccountReleaseStats (..)
  , BalanceEventRow (..)
  , DivisionsWeekRecord (..)
  , fetchAccountActivity
  , fetchAccountBalanceEvents
  , fetchAccountDivisionsHistory
  , fetchAccountReleaseStats
  , fetchAccountVaultBalances
  , fetchAccountVaultRequestEvents
  , fetchAccountVaultRequestStates
  , fetchDiscordHandle
  , fetchProtectionIndexedBlock
  )
import Plether.Database (DbPool, newDbPool, withDb, destroyDbPool)
import Plether.Database.Insights
  ( AccountSnapshotInput (..)
  , CompetitionRow (..)
  , LeaderboardRow (..)
  , InsightsActivityRow (..)
  , SnapshotKind (..)
  , ensureInsightsSchema
  , getCompetitionLeaderboard
  , getCompetitionWallet
  , getCompetitionWalletActivity
  , getCurrentCompetition
  , hasCompleteAccountSnapshotBatch
  , insertManualAdjustment
  , materializeFinalizedStandings
  , publishAccountSnapshotBatch
  , publishAccountSnapshotBatchMeasured
  , getSnapshotPublicationHealth
  , integrityCalculationSql
  , stageCompetitionIntegrity
  , publishStagedCompetitionIntegrity
  , setParticipantEligibility
  , refreshCompetitionIntegrityFlags
  , setCompetitionBoundaryBlocks
  , seedCompetition
  , seedCompetitionWithReleaseVersion
  , stageCompetitionParticipantWalletRemap
  )
import Plether.Database.Insights.Registration (ensureRegistrationSchema)
import Plether.Insights.SnapshotObservability
import Plether.AA.Kernel (KernelProfile (..), kernelEntryPoint)
import Plether.Ethereum.Abi (decodeAddress, decodeUint256, encodeAddress, encodeBool, encodeUint256, keccak256, selector)
import Plether.Handlers.DivisionsRegistration (ensureDivisionsSchema)
import Plether.Insights.Divisions
  ( LiveScore (..)
  , divisionTimestamp
  , mainnetFirstLiveWeekStart
  , mainnetSeedWeekStart
  , mainnetV23OrderRouter
  , publishDivisionWeek
  , publicationTime
  , sepoliaFinalWeekStart
  )
import Plether.Insights.DivisionsKernelMigration
  ( KernelMigrationSummary (..)
  , LegacySimpleAccountPins (..)
  , MigrationExecutionMode (..)
  , dec6WeekStart
  , kernelMigrationId
  , nov22WeekStart
  , nov29WeekStart
  , runDivisionsKernelV4MigrationWithPins
  , simpleAccountOwnerCalldata
  , v21OrderRouter
  , v22OrderRouter
  )
import Plether.Insights.DivisionsMainnetSeed
  ( MainnetSeedExport (..)
  , MainnetSeedMode (..)
  , MainnetSeedSummary (..)
  , exportSepoliaMainnetSeed
  , mainnetSeedCorrectionId
  , parseSeedBadgesFromPublication
  , runDivisionsMainnetSeedWithFetcher
  )
import Plether.Insights.DivisionsLive
  ( divisionsPublicationsQuery
  , ensureDivisionsLiveSchema
  , pinDivisionsWeekReleases
  , pinDivisionsWeekReleasesForChain
  )
import Plether.Insights.DivisionsFunding
import Plether.Ethereum.Client (newClient)
import qualified Plether.Ethereum.Rpc as Rpc
import Plether.Database.Schema
  ( ensurePerpsHistorySchema
  , ensureTestnetFaucetSchema
  , deletePerpsHistoryFromBlock
  , insertPerpsEvent
  , insertPerpsActivity
  , insertPerpsAssetTransfer
  , setPerpsIndexerState
  )
import Plether.Perps.IndexerFormat (PerpsIndexerFormat (..), indexerName)
import Plether.Insights.Competition
  ( CompetitionReleaseManifest (..)
  , CompetitionRules (..)
  , EquitySnapshot (..)
  , ParticipantEligibility (..)
  , july2026Competition
  , september2026Competition
  , september2026ReleaseManifest
  )
import Test.Hspec

insightsDatabaseSpec :: Text -> Spec
insightsDatabaseSpec databaseUrl =
  describe "Plether Insights PostgreSQL lifecycle" $ do
    it "pins Divisions weeks idempotently and rejects reassignment of an existing week" $
      withInsightsDatabase databaseUrl $ \pool -> withDb pool $ \conn -> do
        ensureDivisionsLiveSchema conn
        pinDivisionsWeekReleases conn 1793566800
        rows <- query_ conn "SELECT week_start,release_version,asset_symbol FROM divisions_weeks WHERE chain_id=421614 AND week_start IN (1792962000,1793566800) ORDER BY week_start"
          :: IO [(Integer,Text,Text)]
        rows `shouldBe` [(1792962000,"v1.3.1","USDC"),(1793566800,"v2.0.0","USDG")]
        withTransaction conn $ do
          void $ execute_ conn "SAVEPOINT divisions_assignment"
          void $ execute_ conn "UPDATE divisions_weeks SET release_version='v0.0.0' WHERE chain_id=421614 AND week_start=1792962000"
          rejected <- try (pinDivisionsWeekReleases conn 1793566800) :: IO (Either SomeException ())
          case rejected of
            Left _ -> pure ()
            Right _ -> expectationFailure "an existing weekly assignment was silently changed"
          void $ execute_ conn "ROLLBACK TO SAVEPOINT divisions_assignment"
        withTransaction conn $ do
          void $ execute_ conn "SAVEPOINT sepolia_freeze_and_mainnet"
          -- Sepolia stops pinning after Dec 6 (1796590800) when discontinued.
          pinDivisionsWeekReleases conn mainnetFirstLiveWeekStart
          sepoliaAfterNov29 <- query conn
            "SELECT week_start FROM divisions_weeks WHERE chain_id=421614 AND week_start > ?"
            (Only sepoliaFinalWeekStart) :: IO [Only Integer]
          sepoliaAfterNov29 `shouldBe` []
          -- Mainnet (42161) pins Dec 6 seed week and Dec 13 Week 1 to Core v2.3.0 (USDG).
          pinDivisionsWeekReleasesForChain 42161 conn mainnetFirstLiveWeekStart
          mainnetRows <- query_ conn
            "SELECT week_start,release_router,release_version,asset_symbol FROM divisions_weeks WHERE chain_id=42161 ORDER BY week_start"
            :: IO [(Integer, Text, Text, Text)]
          mainnetRows `shouldBe`
            [ (mainnetSeedWeekStart, mainnetV23OrderRouter, "v2.3.0", "USDG")
            , (mainnetFirstLiveWeekStart, mainnetV23OrderRouter, "v2.3.0", "USDG")
            ]
          void $ execute conn
            "UPDATE divisions_weeks SET release_version='v0.0.0' WHERE chain_id=42161 AND week_start=?"
            (Only mainnetSeedWeekStart)
          rejectedMainnet <- try (pinDivisionsWeekReleasesForChain 42161 conn mainnetFirstLiveWeekStart) :: IO (Either SomeException ())
          case rejectedMainnet of
            Left _ -> pure ()
            Right _ -> expectationFailure "an existing mainnet weekly assignment was silently changed"
          void $ execute_ conn "ROLLBACK TO SAVEPOINT sepolia_freeze_and_mainnet"

    it "migrates insights_divisions_links and Nov 29 badges to Kernel v4 idempotently with audited corrections" $
      withInsightsDatabase databaseUrl $ \pool -> do
        withDb pool $ \conn -> do
          ensureDivisionsSchema conn
          ensureDivisionsLiveSchema conn
        let owner1 = "0x1000000000000000000000000000000000000001" :: Text
            simple1 = "0x2000000000000000000000000000000000000001" :: Text
            kernel1 = "0x3000000000000000000000000000000000000001" :: Text
            owner2 = "0x1000000000000000000000000000000000000002" :: Text
            simple2 = "0x2000000000000000000000000000000000000002" :: Text
            kernel2 = "0x3000000000000000000000000000000000000002" :: Text
            owner3 = "0x1000000000000000000000000000000000000003" :: Text
            simple3 = "0x2000000000000000000000000000000000000003" :: Text
            kernel3 = "0x3000000000000000000000000000000000000003" :: Text
            v20Router = "0x918663d6da8cb33b325a04c4a5e8c51d42f3b444" :: Text
            legacyFactory = "0x9000000000000000000000000000000000000001" :: Text
            kFactory = "0x9000000000000000000000000000000000000002" :: Text
            kImpl = "0x9000000000000000000000000000000000000003" :: Text
            kVal = "0x9000000000000000000000000000000000000004" :: Text
            dummyCode = BS.pack [0x60, 0x00, 0x60, 0x00, 0xf3]
            dummyCodeHex = "0x" <> TextEncoding.decodeUtf8 (Base16.encode dummyCode)
            dummyCodeHash = "0x" <> TextEncoding.decodeUtf8 (Base16.encode (keccak256 dummyCode))
            profile =
              KernelProfile
                "kernel-sepolia-direct-v1"
                421614
                kernelEntryPoint
                dummyCodeHash
                kFactory
                dummyCodeHash
                kImpl
                dummyCodeHash
                kVal
                dummyCodeHash
                dummyCodeHash
            legacyPins = LegacySimpleAccountPins legacyFactory dummyCodeHash
            base8 = Rpc.RpcBlock 333300000 Nothing ("0x" <> T.replicate 64 "a") (nov29WeekStart - 1)
            close8 = Rpc.RpcBlock 335043441 Nothing ("0x" <> T.replicate 64 "b") (nov29WeekStart + 5 * 86400 - 1)
            safeBlk = Rpc.RpcBlock 337000000 Nothing ("0x" <> T.replicate 64 "c") (dec6WeekStart + 5 * 86400 + 100)
            week7Pub =
              object
                [ "version" .= (1 :: Int)
                , "source"
                    .= object
                      [ "baselineBlock" .= object ["number" .= ("331000000" :: Text), "hash" .= ("0x" <> T.replicate 64 "1")]
                      , "closingBlock" .= object ["number" .= ("333240561" :: Text), "hash" .= ("0x" <> T.replicate 64 "2")]
                      ]
                , "week"
                    .= object
                      [ "startsAt" .= divisionTimestamp nov22WeekStart
                      , "closesAt" .= divisionTimestamp (nov22WeekStart + 5 * 86400)
                      , "publishesAt" .= divisionTimestamp (publicationTime nov22WeekStart)
                      ]
                , "publishedAt" .= divisionTimestamp (publicationTime nov22WeekStart)
                , "standings"
                    .= [ object
                          [ "address" .= addr
                          , "displayName" .= (Nothing :: Maybe Text)
                          , "tier" .= tier
                          , "previousTier" .= tier
                          , "nonQualifyingWeeks" .= streak
                          , "weeklyPnlAssets" .= ("0" :: Text)
                          , "adjustedEquityAssets" .= ("100000000000" :: Text)
                          , "activeDays" .= (0 :: Int)
                          , "qualifying" .= False
                          , "rank" .= (Nothing :: Maybe Int)
                          , "movement" .= ("unchanged" :: Text)
                          ]
                       | (addr, tier, streak) <-
                           [ (simple1, "Gold" :: Text, 0 :: Int)
                           , (simple2, "Iron", 0)
                           , (simple3, "Silver", 1)
                           ]
                       ]
                , "announcement"
                    .= object
                      [ "tradersOfTheWeek" .= ([] :: [Text])
                      , "promotions" .= ([] :: [Value])
                      , "diamondRoster" .= ([] :: [Text])
                      ]
                ]
        brokenWeek8 <-
          either fail pure $
            publishDivisionWeek
              nov29WeekStart
              (publicationTime nov29WeekStart)
              base8
              close8
              (Just week7Pub)
              [ LiveScore simple1 0 0 0
              , LiveScore simple2 0 0 0
              , LiveScore simple3 0 0 0
              , LiveScore kernel1 100_000_000_000 40_000_000_000 3
              , LiveScore kernel3 100_000_000_000 15_000_000_000 2
              , LiveScore kernel2 100_000_000_000 (-5_000_000_000) 1
              ]
        withDb pool $ \conn -> do
          void $ execute conn
            "INSERT INTO insights_divisions_links (discord_id,discord_username,owner_wallet,trading_account,rules_version,privacy_version) \
            \VALUES ('100000000000000001','alice_gold',?,?,'v1','v1'), \
            \       ('100000000000000002','bob_kernel',?,?,'v1','v1')"
            (owner1, simple1, owner2, kernel2)
          void $ execute conn
            "INSERT INTO divisions_weeks (chain_id,week_start,release_router,release_version,asset_symbol) \
            \VALUES (421614,?,?,'v2.0.0','USDG'), (421614,?,?,'v2.1.0','USDG'), (421614,?,?,'v2.1.0','USDG') \
            \ON CONFLICT (chain_id,week_start) DO UPDATE SET release_router=EXCLUDED.release_router,release_version=EXCLUDED.release_version,asset_symbol=EXCLUDED.asset_symbol"
            (nov22WeekStart, v20Router, nov29WeekStart, v21OrderRouter, dec6WeekStart, v21OrderRouter)
          void $ execute conn
            "INSERT INTO divisions_publications (chain_id,release_router,week_start,closing_block,publication) \
            \VALUES (421614,?,?,333240561,?::jsonb), (421614,?,?,335043441,?::jsonb)"
            (v20Router, nov22WeekStart, TextEncoding.decodeUtf8 (LBS.toStrict (encode week7Pub)),
             v21OrderRouter, nov29WeekStart, TextEncoding.decodeUtf8 (LBS.toStrict (encode brokenWeek8)))
        let ownerBySimple = [(simple1, owner1), (simple2, owner2), (simple3, owner3)]
            simpleByOwner = [(owner1, simple1), (owner2, simple2), (owner3, simple3)]
            kernelByOwner = [(owner1, kernel1), (owner2, kernel2), (owner3, kernel3)]
            handleSubcall target calldata
              | calldata == simpleAccountOwnerCalldata =
                  case lookup target ownerBySimple of
                    Just o -> (True, encodeAddress o)
                    Nothing -> (False, BS.empty)
              | target == legacyFactory && BS.length calldata == 68 =
                  let o = T.toLower (decodeAddress (BS.take 32 (BS.drop 4 calldata)))
                   in case lookup o simpleByOwner of
                        Just s -> (True, encodeAddress s)
                        Nothing -> (False, BS.empty)
              | target == kFactory && BS.length calldata == 356 =
                  let o = "0x" <> TextEncoding.decodeUtf8 (Base16.encode (BS.take 20 (BS.drop 292 calldata)))
                   in case lookup o kernelByOwner of
                        Just k -> (True, encodeAddress k)
                        Nothing -> (False, BS.empty)
              | otherwise = (False, BS.empty)
            mockRpcApp req respond = do
              body <- strictRequestBody req
              let mObj = decode body :: Maybe Value
                  reqId = case mObj of
                    Just (Object o) -> maybe Null id (KM.lookup "id" o)
                    _ -> Null
                  methodName = case mObj of
                    Just (Object o) -> case KM.lookup "method" o of
                      Just (String m) -> m
                      _ -> ""
                    _ -> ""
                  paramsList = case mObj of
                    Just (Object o) -> case KM.lookup "params" o of
                      Just (Array a) -> toList a
                      _ -> []
                    _ -> []
                  blockObj b =
                    object
                      [ "number" .= ("0x" <> intHex (Rpc.rpcBlockNumber b))
                      , "hash" .= Rpc.rpcBlockHash b
                      , "timestamp" .= ("0x" <> intHex (Rpc.rpcBlockTimestamp b))
                      ]
                  resultVal = case methodName of
                    "eth_chainId" -> String "0x66eee"
                    "eth_getCode" -> String dummyCodeHex
                    "eth_getBlockByNumber" ->
                      case paramsList of
                        (String tag : _)
                          | tag == "safe" || tag == "latest" || tag == ("0x" <> intHex (Rpc.rpcBlockNumber safeBlk)) -> blockObj safeBlk
                          | tag == ("0x" <> intHex (Rpc.rpcBlockNumber base8)) -> blockObj base8
                          | tag == ("0x" <> intHex (Rpc.rpcBlockNumber close8)) -> blockObj close8
                        _ -> Null
                    "eth_call" ->
                      case paramsList of
                        (Object callObj : _) ->
                          let toAddr = case KM.lookup "to" callObj of
                                Just (String s) -> T.toLower s
                                _ -> ""
                              datBytes = case KM.lookup "data" callObj of
                                Just (String s) -> either (const BS.empty) id $ Base16.decode $ TextEncoding.encodeUtf8 $ T.drop 2 (T.toLower s)
                                _ -> BS.empty
                           in if toAddr == kFactory && datBytes == selector "UUPS()"
                                then String ("0x" <> TextEncoding.decodeUtf8 (Base16.encode (encodeAddress kImpl)))
                                else String ("0x" <> TextEncoding.decodeUtf8 (Base16.encode (mockAggregate3 handleSubcall datBytes)))
                        _ -> String "0x"
                    _ -> Null
              respond $ responseLBS status200 [("Content-Type", "application/json")] $
                encode $ object ["jsonrpc" .= ("2.0" :: Text), "id" .= reqId, "result" .= resultVal]
        testWithApplication (pure mockRpcApp) $ \port -> do
          client <- newClient ("http://127.0.0.1:" <> T.pack (show port))
          -- 1. Preflight succeeds without mutating the database.
          preflight <- runDivisionsKernelV4MigrationWithPins legacyPins pool client profile 421614 MigrationPreflight
          case preflight of
            Left err -> expectationFailure (T.unpack err)
            Right s -> do
              kmsLinksToMigrate s `shouldBe` 1
              kmsLinksLegacyBackfill s `shouldBe` 1
              kmsSimpleAccountsMapped s `shouldBe` 3
              kmsWeek8Republished s `shouldBe` True
              kmsWeek8ActiveTierChanges s `shouldBe` 2
              kmsDec6ReassignedToV22 s `shouldBe` True
          withDb pool $ \conn -> do
            fetchDiscordHandle conn kernel1 `shouldReturn` Nothing
            fetchDiscordHandle conn simple1 `shouldReturn` Just "alice_gold"
            (query conn "SELECT release_router FROM divisions_weeks WHERE chain_id=421614 AND week_start=?" (Only dec6WeekStart) :: IO [Only Text])
              `shouldReturn` [Only v21OrderRouter]
          -- 2. Mismatched preflight counts fail closed.
          mismatched <- runDivisionsKernelV4MigrationWithPins legacyPins pool client profile 421614 (MigrationApply 99 3 "op")
          case mismatched of
            Left _ -> pure ()
            Right _ -> expectationFailure "expected count mismatch to fail closed"
          -- 3. Transactional apply migrates links, badge tiers, audit rows, and Dec 6 week binding.
          applied <- runDivisionsKernelV4MigrationWithPins legacyPins pool client profile 421614 (MigrationApply 1 3 "test-op")
          case applied of
            Left err -> expectationFailure (T.unpack err)
            Right s -> do
              kmsWeek8Republished s `shouldBe` True
              kmsLinksToMigrate s `shouldBe` 1
          withDb pool $ \conn -> do
            -- Both Kernel v4 and legacy SimpleAccount resolve Discord handles.
            fetchDiscordHandle conn kernel1 `shouldReturn` Just "alice_gold"
            fetchDiscordHandle conn simple1 `shouldReturn` Just "alice_gold"
            fetchDiscordHandle conn kernel2 `shouldReturn` Just "bob_kernel"
            fetchDiscordHandle conn simple2 `shouldReturn` Just "bob_kernel"
            -- Correction audit row preserved exact original Week 8 publication.
            corrCounts <- query conn
              "SELECT COUNT(*) FROM divisions_publication_corrections WHERE chain_id=421614 AND week_start=? AND correction_id=?"
              (nov29WeekStart, kernelMigrationId) :: IO [Only Integer]
            corrCounts `shouldBe` [Only 1]
            -- Dec 6 week reassigned to v2.2.0.
            dec6Router <- query conn
              "SELECT release_router FROM divisions_weeks WHERE chain_id=421614 AND week_start=?"
              (Only dec6WeekStart) :: IO [Only Text]
            dec6Router `shouldBe` [Only v22OrderRouter]
            -- Cross-migration wallet history spans Week 8 (Kernel v4 Platinum) + Week 7 (SimpleAccount Gold).
            hist <- fetchAccountDivisionsHistory conn 421614 v22OrderRouter kernel1
            map (\r -> (dwrWeekStart r, dwrTier r)) hist
              `shouldBe` [(nov29WeekStart, Just "Platinum"), (nov22WeekStart, Just "Gold")]
            -- divisionsPublicationsQuery shows alice_gold on BOTH Week 7 (simple1) and Week 8 (kernel1).
            pub7Rows <- query conn divisionsPublicationsQuery (421614 :: Integer, Just nov22WeekStart, Just nov22WeekStart)
              :: IO [(Integer, Text, Maybe Integer, Maybe Integer)]
            pub8Rows <- query conn divisionsPublicationsQuery (421614 :: Integer, Just nov29WeekStart, Just nov29WeekStart)
              :: IO [(Integer, Text, Maybe Integer, Maybe Integer)]
            case (pub7Rows, pub8Rows) of
              ([(_, p7, _, _)], [(_, p8, _, _)]) -> do
                T.isInfixOf "\"alice_gold\"" p7 `shouldBe` True
                T.isInfixOf "\"alice_gold\"" p8 `shouldBe` True
                T.isInfixOf "\"Platinum\"" p8 `shouldBe` True
                T.isInfixOf "\"Gold\"" p8 `shouldBe` True
              _ -> expectationFailure "expected both Week 7 and Week 8 publications"
          -- 4. Re-running apply is idempotent.
          rerun <- runDivisionsKernelV4MigrationWithPins legacyPins pool client profile 421614 (MigrationApply 0 3 "test-op")
          case rerun of
            Left err -> expectationFailure (T.unpack err)
            Right s -> do
              kmsWeek8AlreadyCorrected s `shouldBe` True
              kmsWeek8Republished s `shouldBe` False
              kmsLinksToMigrate s `shouldBe` 0

    it "exports Sepolia Dec 6 seed and imports it into Arbitrum One mainnet idempotently" $
      withInsightsDatabase databaseUrl $ \sepoliaPool -> do
          let mainnetPool = sepoliaPool
              owner1 = "0x1000000000000000000000000000000000000011" :: Text
              owner2 = "0x1000000000000000000000000000000000000022" :: Text
              kernel1 = "0x3000000000000000000000000000000000000011" :: Text
              kernel2 = "0x3000000000000000000000000000000000000022" :: Text
              kernel3 = "0x3000000000000000000000000000000000000033" :: Text
              kFactory = "0xa299a4efee7bbfb2ea5668b30218c45fff78356c" :: Text
              kImpl = "0xc842fe2ac44046ae3cef033a16c67a9bc287cbd2" :: Text
              kValidator = "0x439cde78158d8d5249395e40467b44182d57e4ec" :: Text
              dummyCode = BS.pack [0x60, 0x00]
              dummyCodeHex = "0x6000" :: Text
              dummyCodeHash = "0x" <> TextEncoding.decodeUtf8 (Base16.encode (keccak256 dummyCode))
              mainnetProfile =
                KernelProfile
                  "kernel-mainnet-direct-v1"
                  42161
                  kernelEntryPoint
                  dummyCodeHash
                  kFactory
                  dummyCodeHash
                  kImpl
                  dummyCodeHash
                  kValidator
                  dummyCodeHash
                  dummyCodeHash
              transferKeyB64 = "QkJCQkJCQkJCQkJCQkJCQkJCQkJCQkJCQkJCQkJCQkI=" :: Text
              repairedNov29 =
                object
                  [ "version" .= (1 :: Int)
                  , "publishedAt" .= divisionTimestamp (publicationTime sepoliaFinalWeekStart)
                  , "week"
                      .= object
                        [ "startsAt" .= divisionTimestamp sepoliaFinalWeekStart
                        , "closesAt" .= divisionTimestamp (sepoliaFinalWeekStart + 5 * 86400)
                        , "publishesAt" .= divisionTimestamp (publicationTime sepoliaFinalWeekStart)
                        ]
                  , "source"
                      .= object
                        [ "baselineBlock" .= object ["number" .= ("333300000" :: Text), "hash" .= ("0x" <> T.replicate 64 "a")]
                        , "closingBlock" .= object ["number" .= ("335043441" :: Text), "hash" .= ("0x" <> T.replicate 64 "b")]
                        ]
                  , "standings"
                      .= [ object
                             [ "address" .= addr
                             , "displayName" .= Null
                             , "tier" .= tier
                             , "previousTier" .= tier
                             , "movement" .= ("unchanged" :: Text)
                             , "qualifying" .= True
                             , "activeDays" .= (2 :: Int)
                             , "nonQualifyingWeeks" .= streak
                             , "rank" .= (Just (1 :: Int))
                             , "weeklyPnlAssets" .= ("1000000" :: Text)
                             , "adjustedEquityAssets" .= ("10000000" :: Text)
                             ]
                         | (addr, tier, streak) <-
                             [ (kernel1, "Gold" :: Text, 0 :: Int)
                             , (kernel2, "Bronze", 0)
                             , (kernel3, "Silver", 1)
                             ]
                         ]
                  , "announcement"
                      .= object
                        [ "tradersOfTheWeek" .= ([] :: [Text])
                        , "promotions" .= ([] :: [Value])
                        , "diamondRoster" .= ([] :: [Text])
                        ]
                  ]
          -- 1. Seed Sepolia DB with final Dec 6 (v2.2.0) + Nov 29 kernel-v4 correction + migrated links and export encrypted seed.
          withDb sepoliaPool $ \conn -> do
            ensureDivisionsSchema conn
            ensureDivisionsLiveSchema conn
            void $ execute conn
              "INSERT INTO insights_divisions_links (discord_id,discord_username,owner_wallet,trading_account,rules_version,privacy_version) \
              \VALUES ('100000000000000011','alice_mainnet',?,?,'divisions-2026-10','divisions-2026-10'), \
              \       ('100000000000000022','bob_mainnet',?,?,'divisions-2026-10','divisions-2026-10')"
              (owner1, kernel1, owner2, kernel2)
            let encodedFinal = TextEncoding.decodeUtf8 (LBS.toStrict (encode repairedNov29))
            void $ execute conn
              "INSERT INTO divisions_publications (chain_id,release_router,week_start,closing_block,publication) \
              \VALUES (421614,?,?,336900000,?::jsonb)"
              (v22OrderRouter, sepoliaFinalWeekStart, encodedFinal)
            void $ execute conn
              "INSERT INTO divisions_publication_corrections \
              \(chain_id,release_router,week_start,correction_id,reason,previous_publication,corrected_publication,migrated_links_count,migrated_accounts_count,applied_by) \
              \VALUES (421614,?,?,?,'test','{}'::jsonb,?::jsonb,2,3,'op')"
              (v21OrderRouter, nov29WeekStart, kernelMigrationId, encodedFinal)
          exported <- either (fail . T.unpack) pure =<< exportSepoliaMainnetSeed sepoliaPool 421614 transferKeyB64
          mseLinksCount exported `shouldBe` 2
          mseBadgesCount exported `shouldBe` 3
          -- Wipe Sepolia fixtures so the mainnet phase runs against a truly empty DB.
          withDb mainnetPool cleanupRows

          -- 2. Run mainnet preflight & apply against a fresh Arbitrum One DB + mock RPC.
          let safeBlk = Rpc.RpcBlock 533500000 Nothing ("0x" <> T.replicate 64 "9") (mainnetFirstLiveWeekStart + 3600)
              baseBlk = Rpc.RpcBlock 531000000 Nothing ("0x" <> T.replicate 64 "1") (mainnetSeedWeekStart - 1)
              closeBlk = Rpc.RpcBlock 532500000 Nothing ("0x" <> T.replicate 64 "2") (mainnetSeedWeekStart + 5 * 86400 - 1)
              kernelByOwner = [(owner1, kernel1), (owner2, kernel2)]
              parseHexQty s =
                let hex = T.unpack (T.drop 2 (T.toLower s))
                    hexVal c
                      | c >= '0' && c <= '9' = fromIntegral (fromEnum c - fromEnum '0')
                      | c >= 'a' && c <= 'f' = fromIntegral (10 + fromEnum c - fromEnum 'a')
                      | otherwise = 0
                 in foldl (\acc c -> acc * 16 + hexVal c) (0 :: Integer) hex
              blockForNum n
                | n >= Rpc.rpcBlockNumber safeBlk = safeBlk
                | n == Rpc.rpcBlockNumber baseBlk = baseBlk
                | n == Rpc.rpcBlockNumber closeBlk = closeBlk
                | n < Rpc.rpcBlockNumber baseBlk = Rpc.RpcBlock n Nothing ("0x" <> T.replicate 64 "1") (mainnetSeedWeekStart - 10 - (Rpc.rpcBlockNumber baseBlk - n))
                | n < Rpc.rpcBlockNumber closeBlk = Rpc.RpcBlock n Nothing ("0x" <> T.replicate 64 "2") (mainnetSeedWeekStart + (n - Rpc.rpcBlockNumber baseBlk) `div` 4)
                | otherwise = Rpc.RpcBlock n Nothing ("0x" <> T.replicate 64 "3") (mainnetSeedWeekStart + 5 * 86400 + (n - Rpc.rpcBlockNumber closeBlk))
              handleSubcall target calldata
                | target == kFactory && BS.length calldata == 356 =
                    let o = "0x" <> TextEncoding.decodeUtf8 (Base16.encode (BS.take 20 (BS.drop 292 calldata)))
                     in case lookup o kernelByOwner of
                          Just k -> (True, encodeAddress k)
                          Nothing -> (False, BS.empty)
                | otherwise = (False, BS.empty)
              mockRpcApp req respond = do
                body <- strictRequestBody req
                let parsed = decode body
                    reqId = case parsed of
                      Just (Object o) -> maybe Null id (KM.lookup "id" o)
                      _ -> Null
                    methodName = case parsed of
                      Just (Object o) -> case KM.lookup "method" o of
                        Just (String m) -> m
                        _ -> ""
                      _ -> ""
                    paramsList = case parsed of
                      Just (Object o) -> case KM.lookup "params" o of
                        Just (Array arr) -> toList arr
                        _ -> []
                      _ -> []
                    blockObj b =
                      object
                        [ "number" .= ("0x" <> intHex (Rpc.rpcBlockNumber b))
                        , "hash" .= Rpc.rpcBlockHash b
                        , "timestamp" .= ("0x" <> intHex (Rpc.rpcBlockTimestamp b))
                        ]
                    resultVal = case methodName of
                      "eth_chainId" -> String "0xa4b1"
                      "eth_getCode" -> String dummyCodeHex
                      "eth_getBlockByNumber" ->
                        case paramsList of
                          (String tag : _)
                            | tag == "safe" || tag == "latest" -> blockObj safeBlk
                            | T.isPrefixOf "0x" tag -> blockObj (blockForNum (parseHexQty tag))
                          _ -> Null
                      "eth_call" ->
                        case paramsList of
                          (Object callObj : _) ->
                            let toAddr = case KM.lookup "to" callObj of
                                  Just (String s) -> T.toLower s
                                  _ -> ""
                                datBytes = case KM.lookup "data" callObj of
                                  Just (String s) -> either (const BS.empty) id $ Base16.decode $ TextEncoding.encodeUtf8 $ T.drop 2 (T.toLower s)
                                  _ -> BS.empty
                             in if toAddr == kFactory && datBytes == selector "UUPS()"
                                  then String ("0x" <> TextEncoding.decodeUtf8 (Base16.encode (encodeAddress kImpl)))
                                  else String ("0x" <> TextEncoding.decodeUtf8 (Base16.encode (mockAggregate3 handleSubcall datBytes)))
                          _ -> String "0x"
                      _ -> Null
                respond $ responseLBS status200 [("Content-Type", "application/json")] $
                  encode $ object ["jsonrpc" .= ("2.0" :: Text), "id" .= reqId, "result" .= resultVal]
              fakeFetcher _ = pure (parseSeedBadgesFromPublication repairedNov29)
          testWithApplication (pure mockRpcApp) $ \port -> do
            client <- newClient ("http://127.0.0.1:" <> T.pack (show port))
            -- Preflight succeeds with zero DB writes.
            pre <-
              runDivisionsMainnetSeedWithFetcher
                fakeFetcher
                mainnetPool
                client
                mainnetProfile
                42161
                transferKeyB64
                (mseEncryptedLinksB64Url exported)
                "https://insights.sepolia.plether.com/api/insights/v1/divisions/current"
                (mseLinksSha256 exported)
                (mseBadgesSha256 exported)
                SeedPreflight
            case pre of
              Left err -> expectationFailure (T.unpack err)
              Right s -> do
                mssLinksTotal s `shouldBe` 2
                mssLinksInserted s `shouldBe` 2
                mssBadgesCount s `shouldBe` 3
                mssPublicationSeeded s `shouldBe` True
            -- Mismatched count fails closed.
            badCnt <-
              runDivisionsMainnetSeedWithFetcher
                fakeFetcher
                mainnetPool
                client
                mainnetProfile
                42161
                transferKeyB64
                (mseEncryptedLinksB64Url exported)
                "https://insights.sepolia.plether.com/api/insights/v1/divisions/current"
                (mseLinksSha256 exported)
                (mseBadgesSha256 exported)
                (SeedApply 99 3 "op")
            case badCnt of
              Left _ -> pure ()
              Right _ -> expectationFailure "expected preflight count mismatch to fail closed"
            -- Transactional apply seeds mainnet links, Dec 6 baseline, and audit record.
            applied <-
              runDivisionsMainnetSeedWithFetcher
                fakeFetcher
                mainnetPool
                client
                mainnetProfile
                42161
                transferKeyB64
                (mseEncryptedLinksB64Url exported)
                "https://insights.sepolia.plether.com/api/insights/v1/divisions/current"
                (mseLinksSha256 exported)
                (mseBadgesSha256 exported)
                (SeedApply 2 3 "Stanley")
            case applied of
              Left err -> expectationFailure (T.unpack err)
              Right s -> do
                mssLinksInserted s `shouldBe` 2
                mssPublicationSeeded s `shouldBe` True
            withDb mainnetPool $ \conn -> do
              fetchDiscordHandle conn kernel1 `shouldReturn` Just "alice_mainnet"
              fetchDiscordHandle conn kernel2 `shouldReturn` Just "bob_mainnet"
              corrCounts <- query conn
                "SELECT COUNT(*) FROM divisions_publication_corrections WHERE chain_id=42161 AND week_start=? AND correction_id=?"
                (mainnetSeedWeekStart, mainnetSeedCorrectionId) :: IO [Only Integer]
              corrCounts `shouldBe` [Only 1]
              pubRows <- query conn divisionsPublicationsQuery (42161 :: Integer, Nothing :: Maybe Integer, Nothing :: Maybe Integer)
                :: IO [(Integer, Text, Maybe Integer, Maybe Integer)]
              case pubRows of
                [(_, encodedPub, _, _)] -> do
                  T.isInfixOf "\"alice_mainnet\"" encodedPub `shouldBe` True
                  case decode (LBS.fromStrict (TextEncoding.encodeUtf8 encodedPub)) of
                    Just (Object pubObj) -> KM.lookup "migratedFromSepolia" pubObj `shouldBe` Just (Bool True)
                    other -> expectationFailure ("expected JSON object for seeded mainnet publication, got: " <> show other)
                  T.isInfixOf "\"v2.3.0\"" encodedPub `shouldBe` True
                _ -> expectationFailure "expected seeded mainnet publication"
            -- Re-running apply is idempotent.
            rerun <-
              runDivisionsMainnetSeedWithFetcher
                fakeFetcher
                mainnetPool
                client
                mainnetProfile
                42161
                transferKeyB64
                (mseEncryptedLinksB64Url exported)
                "https://insights.sepolia.plether.com/api/insights/v1/divisions/current"
                (mseLinksSha256 exported)
                (mseBadgesSha256 exported)
                (SeedApply 2 3 "Stanley")
            case rerun of
              Left err -> expectationFailure (T.unpack err)
              Right s -> do
                mssLinksInserted s `shouldBe` 0
                mssLinksAlreadyPresent s `shouldBe` 2
                mssPublicationAlreadySeeded s `shouldBe` True
                mssPublicationSeeded s `shouldBe` False

    it "prunes expired standalone Divisions sessions and rate-limit buckets without touching active rows" $
      withInsightsDatabase databaseUrl $ \pool -> withDb pool $ \conn -> do
        ensureDivisionsSchema conn
        void $ execute_ conn "DELETE FROM insights_divisions_link_sessions"
        void $ execute_ conn "DELETE FROM insights_registration_rate_limits"
        void $ execute_ conn
          "INSERT INTO insights_divisions_link_sessions (session_digest, expires_at) \
          \VALUES (decode('0101010101010101010101010101010101010101010101010101010101010101','hex'), NOW() - INTERVAL '10 minutes'), \
          \       (decode('0202020202020202020202020202020202020202020202020202020202020202','hex'), NOW() + INTERVAL '30 minutes')"
        void $ execute_ conn
          "INSERT INTO insights_registration_rate_limits (scope_digest, window_epoch_minute, request_count) \
          \VALUES (decode('0303030303030303030303030303030303030303030303030303030303030303','hex'), 100, 1), \
          \       (decode('0404040404040404040404040404040404040404040404040404040404040404','hex'), FLOOR(EXTRACT(EPOCH FROM NOW()) / 60)::BIGINT + 5, 1)"
        result <- runRegistrationCleanupOnce False True conn
        rcrCleanedRecords result `shouldBe` 2
        rcrMayHaveMore result `shouldBe` False
        (query_ conn "SELECT COUNT(*) FROM insights_divisions_link_sessions" :: IO [Only Integer])
          `shouldReturn` [Only 1]
        (query_ conn "SELECT COUNT(*) FROM insights_registration_rate_limits" :: IO [Only Integer])
          `shouldReturn` [Only 1]

    it "recovers Divisions depositFor funding from its receipt once and still requires the indexed custody transfer" $
      withInsightsDatabase databaseUrl $ \pool -> do
        decoded <- eitherDecodeFileStrict' "test/fixtures/divisions-deposit-for.json"
        receiptValue <- either fail pure decoded
        calls <- newIORef (0 :: Int)
        available <- newIORef True
        let txHash = "0x7399810b540f24d036415fa7b33de86221f40c1734eeb0597d7af6d9a41b6634"
            token = "0x3d051dbbf5ff427a4ae8ad09746902666af8fb9d"
            clearinghouse = "0xb5b851f627d6df3cf3f096e23e20a58884d7b89a"
            account = "0xc44e804e2cf0abfc393dcd1617de0f0473f85ecd"
            payer = "0x3f0ee80b559693842115a8b2ac8010bc19cc5757"
            scope = FundingScope fixtureChain fixtureRouter token clearinghouse
            app request respond = do
              body <- strictRequestBody request
              modifyIORef' calls (+1)
              hasReceipt <- readIORef available
              let requestId = case decode body of
                    Just (Object value) -> maybe Null id $ KM.lookup "id" value
                    _ -> Null
              respond $ responseLBS status200 [("Content-Type","application/json")]
                (encode $ object ["jsonrpc" .= ("2.0" :: Text),"id" .= requestId,"result" .= if hasReceipt then (receiptValue :: Value) else Null])
        testWithApplication (pure app) $ \port -> do
          client <- newClient $ "http://127.0.0.1:" <> T.pack (show port)
          received <- Rpc.ethGetTransactionReceipt client txHash
          receipt <- case received of
            Right (Just value) -> pure value
            _ -> fail "fixture receipt did not decode"
          let block = Rpc.receiptBlockNumber receipt
              blockHash = Rpc.receiptBlockHash receipt
              txIndex = Rpc.receiptTransactionIndex receipt
              amount = 100_000_000_000
              expected = Just [(account,"Deposit",amount,False)]
              readFlows conn = query conn fundingFlowsQuery
                (token,clearinghouse,clearinghouse,fixtureChain,fixtureRouter,block-1,block) :: IO [FundingFlow]
          withDb pool $ \conn -> do
            ensureDivisionsFundingSchema conn
            void $ execute conn "DELETE FROM divisions_deposit_payers WHERE chain_id=? AND release_router=?" (fixtureChain,fixtureRouter)
            insertPerpsActivity conn fixtureChain fixtureRouter clearinghouse "divisions:deposit-for"
              account "Deposit" Nothing Nothing Nothing Nothing Nothing (Just amount) Nothing
              txHash block blockHash txIndex 22 1793654065 (object ["asset" .= token])
            insertPerpsAssetTransfer conn fixtureChain fixtureRouter token payer clearinghouse amount
              txHash block blockHash txIndex 21 1793654065
            -- Regression: the previous query required payer == beneficiary.
            rows <- readFlows conn
            map ffTransferCount rows `shouldBe` [0]
          modifyIORef' available (const False)
          loadDivisionsFunding client pool scope (block-1) block `shouldReturn` Nothing
          readIORef calls `shouldReturn` 2
          modifyIORef' available (const True)
          loadDivisionsFunding client pool scope (block-1) block `shouldReturn` expected
          readIORef calls `shouldReturn` 3
          loadDivisionsFunding client pool scope (block-1) block `shouldReturn` expected
          readIORef calls `shouldReturn` 3
          withDb pool $ \conn -> do
            rows <- readFlows conn
            map ffTransferCount rows `shouldBe` [1]
            map ffVerifiedPayer rows `shouldBe` [True]
            counts <- query conn "SELECT COUNT(*) FROM divisions_deposit_payers WHERE chain_id=? AND release_router=?" (fixtureChain,fixtureRouter) :: IO [Only Int]
            counts `shouldBe` [Only 1]
            -- Each changed credit identity must invalidate the cached proof.
            forM_ ["account", "token_address", "clearinghouse", "payer", "tx_hash", "block_hash", "release_router"] $ \column ->
              withTransaction conn $ do
                void $ execute_ conn "SAVEPOINT change_proof"
                void $ execute_ conn $ fromString $ "UPDATE divisions_deposit_payers SET " <> column <> "='wrong'"
                changed <- readFlows conn
                map ffTransferCount changed `shouldBe` [0]
                void $ execute_ conn "ROLLBACK TO SAVEPOINT change_proof"
            forM_ ["chain_id", "block_number", "tx_index", "deposit_log_index", "amount_assets", "transfer_log_index"] $ \column ->
              withTransaction conn $ do
                void $ execute_ conn "SAVEPOINT change_proof"
                void $ execute_ conn $ fromString $ "UPDATE divisions_deposit_payers SET " <> column <> "=" <> column <> "+1"
                changed <- readFlows conn
                map ffTransferCount changed `shouldBe` [0]
                void $ execute_ conn "ROLLBACK TO SAVEPOINT change_proof"
            void $ execute conn "DELETE FROM perps_asset_transfers WHERE chain_id=? AND release_router=? AND tx_hash=?" (fixtureChain,fixtureRouter,txHash)
          loadDivisionsFunding client pool scope (block-1) block `shouldReturn` Nothing
          -- Cached receipt evidence cannot substitute for missing indexed history.
          readIORef calls `shouldReturn` 3
    it "keeps ordinary Divisions deposits and withdrawals" $
      withInsightsDatabase databaseUrl $ \pool -> do
        withDb pool $ \conn -> do
          ensureDivisionsFundingSchema conn
          insertDeposit conn walletA 105 5 (Just fixtureClearinghouse) (Just fixtureAssets) 100 "divisions-self"
          insertPerpsActivity conn fixtureChain fixtureRouter fixtureClearinghouse "divisions:withdraw"
            walletA "Withdraw" Nothing Nothing Nothing Nothing Nothing (Just 20) Nothing
            (hashText "divisions-withdraw-tx") 106 (hashText "divisions-withdraw-block") 0 5
            (eventTimestamp 106) (object ["asset" .= fixtureAssets])
          insertTransfer conn fixtureClearinghouse walletA 20 106 4 "divisions-withdraw"
          -- Use the same canonical identity for the custody transfer and credit.
          void $ execute conn "UPDATE perps_asset_transfers SET tx_hash=?,block_hash=? WHERE chain_id=? AND release_router=? AND block_number=106"
            (hashText "divisions-withdraw-tx",hashText "divisions-withdraw-block",fixtureChain,fixtureRouter)
        client <- newClient "http://127.0.0.1:1"
        let scope = FundingScope fixtureChain fixtureRouter fixtureAssets fixtureClearinghouse
        loadDivisionsFunding client pool scope 104 107 `shouldReturn`
          Just [(walletA,"Deposit",100,False),(walletA,"Withdraw",20,False)]
    benchmark <- runIO $ lookupEnv "INSIGHTS_INTEGRITY_BENCHMARK"
    when (benchmark == Just "1") $ it "benchmarks isolated integrity at twice the incident activity volume" $ runIntegrityBenchmark databaseUrl
    it "keeps registration unblocked during indexed snapshot writes and rejects a changed roster atomically" $
      withInsightsDatabase databaseUrl $ \pool -> do
        registrationWallet <- withDb pool $ \conn -> do
          insertParticipant conn walletA "snapshot-race"
          w <- RegistrationBenchmark.prepareRegistrationBenchmark conn competitionSlug (crRulesVersion testSeptemberRules)
          void $ execute conn "UPDATE perps_indexer_state SET last_indexed_block=? WHERE release_router=?" (liveBlock+1,fixtureRouter)
          publishAccountSnapshotBatch conn [snapshot wallet SnapshotLive liveBlock liveHash liveTimestamp bankroll | wallet <- [walletA,w]]
          void $ execute_ conn "CREATE FUNCTION test_hold_snapshot_write() RETURNS trigger LANGUAGE plpgsql AS $$ BEGIN IF current_setting('application_name')='snapshot-write-concurrency-test' THEN PERFORM pg_sleep(3); END IF; RETURN NULL; END $$"
          void $ execute_ conn "CREATE TRIGGER test_hold_snapshot_write AFTER INSERT ON insights_account_snapshots FOR EACH STATEMENT EXECUTE FUNCTION test_hold_snapshot_write()"
          pure w
        let cleanup = withDb pool $ \conn -> do
              void $ execute_ conn "DROP TRIGGER IF EXISTS test_hold_snapshot_write ON insights_account_snapshots"
              void $ execute_ conn "DROP FUNCTION IF EXISTS test_hold_snapshot_write()"
        (do
          finished <- newEmptyMVar
          void $ forkIO $ do
            result <- try @SomeException $ withDb pool $ \conn -> do
              void $ execute_ conn "SET application_name='snapshot-write-concurrency-test'"
              publishAccountSnapshotBatch conn [snapshot wallet SnapshotLive (liveBlock+1) liveHash liveTimestamp (bankroll+gain) | wallet <- [walletA,registrationWallet]]
                `finally` void (execute_ conn "RESET application_name")
            putMVar finished result
          registrationOutcome <- try @SomeException $ do
            let waitForWrite = do
                  running <- withDb pool $ \conn -> query_ conn "SELECT EXISTS (SELECT 1 FROM pg_stat_activity WHERE application_name='snapshot-write-concurrency-test' AND wait_event='PgSleep')" :: IO [Only Bool]
                  if running == [Only True] then pure () else threadDelay 10_000 >> waitForWrite
            timeout 2_000_000 waitForWrite `shouldReturn` Just ()
            outcome <- timeout 1_000_000 $ withDb pool $ \conn -> do
              RegistrationBenchmark.registrationBenchmarkRoundtrip conn competitionSlug (crRulesVersion testSeptemberRules) 99
              withTransaction conn $ do
                void (query conn "SELECT slug FROM insights_competitions WHERE slug=? FOR UPDATE" (Only competitionSlug) :: IO [Only Text])
                insertParticipant conn walletB "concurrent-registration"
              query conn "SELECT COUNT(*) FROM insights_account_snapshots WHERE competition_slug=? AND block_number=?" (competitionSlug,liveBlock+1) `shouldReturn` [Only (0 :: Int)]
            outcome `shouldBe` Just ()
            stillRunning <- tryReadMVar finished
            case stillRunning of Nothing -> pure (); Just _ -> expectationFailure "registration must finish before indexed snapshot writes are released"
          publicationOutcome <- takeMVar finished
          either throwIO pure registrationOutcome
          case publicationOutcome of
            Left err -> case fromException err of
              Just rejection -> do
                srReason rejection `shouldBe` InputEpochChanged
                srCapturedEpoch rejection `shouldSatisfy` isJust
                srCurrentEpoch rejection `shouldSatisfy` (> srCapturedEpoch rejection)
              Nothing -> expectationFailure $ "Expected typed epoch rejection, got " <> show err
            Right () -> expectationFailure "publication must reject the changed epoch"
          withDb pool $ \conn -> do
            query conn "SELECT COUNT(*) FROM insights_account_snapshots WHERE competition_slug=? AND block_number=?" (competitionSlug,liveBlock+1) `shouldReturn` [Only (0 :: Int)]
            query conn "SELECT COUNT(*) FROM insights_snapshot_batches WHERE competition_slug=? AND block_number=?" (competitionSlug,liveBlock+1) `shouldReturn` [Only (0 :: Int)]
            query conn "SELECT COUNT(*) FROM insights_account_snapshots WHERE competition_slug=? AND block_number=?" (competitionSlug,liveBlock) `shouldReturn` [Only (2 :: Int)]
            publishAccountSnapshotBatch conn [snapshot wallet SnapshotLive (liveBlock+1) liveHash liveTimestamp (bankroll+gain) | wallet <- [walletA,registrationWallet,walletB]]
            hasCompleteAccountSnapshotBatch conn competitionSlug SnapshotLive (liveBlock+1) liveHash `shouldReturn` True
          ) `finally` cleanup

    forM_ [MixedBatchIdentity, DuplicateParticipant, CompetitionMissing, CompetitionFinalized,
           HistoryCursorNotReady, AccountLensChanged, ParticipantSetChanged] $ \reason ->
      it ("classifies " <> show reason <> " and preserves rollback and connection reuse") $
        withInsightsDatabase databaseUrl $ \pool -> withDb pool $ \conn -> do
          insertParticipant conn walletA "rejection-fixture"
          void $ execute conn "UPDATE perps_indexer_state SET last_indexed_block=? WHERE release_router=?" (liveBlock+1,fixtureRouter)
          publishAccountSnapshotBatch conn [snapshot walletA SnapshotLive liveBlock liveHash liveTimestamp bankroll]
          let candidate = snapshot walletA SnapshotLive (liveBlock+1) liveHash liveTimestamp bankroll
              inputs = case reason of
                MixedBatchIdentity -> [candidate,candidate {asiBlockNumber=liveBlock+2}]
                DuplicateParticipant -> [candidate,candidate]
                CompetitionMissing -> [candidate {asiCompetitionSlug="missing-competition"}]
                HistoryCursorNotReady -> [candidate {asiBlockNumber=liveBlock+2}]
                AccountLensChanged -> [candidate {asiAccountLensAddress=walletB}]
                ParticipantSetChanged -> [candidate {asiWallet=walletB}]
                _ -> [candidate]
          when (reason == CompetitionFinalized) $ void $ execute conn
            "UPDATE insights_competitions SET finalized=TRUE WHERE slug=?" (Only competitionSlug)
          outcome <- try @SnapshotRejection $ publishAccountSnapshotBatch conn inputs
          case outcome of
            Left rejection -> do
              srReason rejection `shouldBe` reason
              srKind rejection `shouldBe` "live"
              when (reason == ParticipantSetChanged) $ do
                srCapturedParticipants rejection `shouldBe` 1
                srCurrentParticipants rejection `shouldBe` Just 1
            Right () -> expectationFailure "Invalid batch was accepted"
          query_ conn "SELECT txid_current_if_assigned() IS NULL" `shouldReturn` [Only True]
          query_ conn "SELECT to_regclass('pg_temp.insights_snapshot_stage') IS NULL" `shouldReturn` [Only True]
          query conn "SELECT COUNT(*) FROM insights_account_snapshots WHERE competition_slug=? AND block_number>?" (competitionSlug,liveBlock) `shouldReturn` [Only (0 :: Int)]
          hasCompleteAccountSnapshotBatch conn competitionSlug SnapshotLive liveBlock liveHash `shouldReturn` True
          when (reason == CompetitionFinalized) $ void $ execute conn
            "UPDATE insights_competitions SET finalized=FALSE WHERE slug=?" (Only competitionSlug)
          publishAccountSnapshotBatch conn [candidate]
          hasCompleteAccountSnapshotBatch conn competitionSlug SnapshotLive (liveBlock+1) liveHash `shouldReturn` True

    it "reads committed live publication health and excludes inactive competitions" $
      withInsightsDatabase databaseUrl $ \pool -> withDb pool $ \conn -> do
        void $ execute conn "UPDATE insights_competitions SET start_timestamp=EXTRACT(EPOCH FROM NOW())::bigint-60, new_risk_cutoff_timestamp=EXTRACT(EPOCH FROM NOW())::bigint+1800, score_cutoff_timestamp=EXTRACT(EPOCH FROM NOW())::bigint+3600, results_timestamp=EXTRACT(EPOCH FROM NOW())::bigint+7200, payment_deadline_timestamp=EXTRACT(EPOCH FROM NOW())::bigint+10800 WHERE slug=?" (Only competitionSlug)
        getSnapshotPublicationHealth conn competitionSlug `shouldReturn` Just Nothing
        insertParticipant conn walletA "publication-health"
        publishAccountSnapshotBatch conn [snapshot walletA SnapshotLive liveBlock liveHash liveTimestamp bankroll]
        health <- getSnapshotPublicationHealth conn competitionSlug
        health `shouldSatisfy` maybe False isJust
        void $ execute conn "UPDATE insights_competitions SET finalized=TRUE WHERE slug=?" (Only competitionSlug)
        getSnapshotPublicationHealth conn competitionSlug `shouldReturn` Nothing

    it "requires a fresh authoritative calculation for eligibility approval" $
      withInsightsDatabase databaseUrl $ \pool -> withDb pool $ \conn -> do
        insertParticipant conn walletA "review-a"
        setCompetitionBoundaryBlocks conn competitionSlug (Just (startBlock,startHash,baselineHash)) Nothing
        seedOfficialAllocation conn walletA 80 90 "review"
        publishAccountSnapshotBatch conn [snapshot walletA SnapshotStart baselineBlock baselineHash baselineTimestamp bankroll]
        setParticipantEligibility conn competitionSlug walletA EligibilityEligible Nothing "test-reviewer" `shouldReturn` True
        insertDeposit conn walletA 105 5 (Just fixtureClearinghouse) (Just fixtureAssets) 1 "review-extra"
        setParticipantEligibility conn competitionSlug walletA EligibilityEligible Nothing "test-reviewer" `shouldReturn` False
        void $ execute conn "UPDATE insights_competition_participants SET eligibility_status='pending' WHERE competition_slug=?" (Only competitionSlug)
        void $ execute conn "UPDATE perps_indexer_state SET last_indexed_block_hash=NULL WHERE chain_id=? AND release_router=?" (fixtureChain,fixtureRouter)
        setParticipantEligibility conn competitionSlug walletA EligibilityEligible Nothing "test-reviewer" `shouldThrow` anyException
        query conn "SELECT eligibility_status FROM insights_competition_participants WHERE competition_slug=?" (Only competitionSlug) `shouldReturn` [Only ("pending" :: Text)]
    it "matches original flags on generated duplicate, mixed-case, missing-baseline and identity cases" $
      withInsightsDatabase databaseUrl $ \pool -> withDb pool $ \conn -> do
        let cases = [(i,"0x" <> T.justifyRight 40 '0' (T.pack $ show i)) | i <- [1..40 :: Int]]
        forM_ cases $ \(i,wallet) -> do
          insertParticipant conn wallet ("generated-" <> T.pack (show i))
          seedOfficialAllocation conn wallet 80 90 (T.pack $ show i)
          when (i `mod` 3 == 0) $ insertDeposit conn wallet 105 5 (Just fixtureClearinghouse) (Just fixtureAssets) 1 ("extra-" <> T.pack (show i))
          when (i `mod` 4 == 0) $ void $ execute conn
            "UPDATE testnet_faucet_claims SET token_address=UPPER(token_address),address=UPPER(address),tx_hash=UPPER(tx_hash) WHERE address=?" (Only wallet)
          when (i `mod` 5 == 0) $ void $ execute conn
            "INSERT INTO perps_asset_transfers SELECT r.* FROM perps_asset_transfers x CROSS JOIN LATERAL jsonb_populate_record(NULL::perps_asset_transfers,to_jsonb(x)||jsonb_build_object('log_index',99)) r WHERE x.from_address=? AND x.block_number=90" (Only wallet)
          when (i `mod` 7 == 0) $ void $ execute conn
            "UPDATE perps_account_activity SET contract_address=UPPER(contract_address),data=jsonb_set(data,'{asset}',to_jsonb(UPPER(data->>'asset'))) WHERE account=?" (Only wallet)
        setCompetitionBoundaryBlocks conn competitionSlug (Just (startBlock,startHash,baselineHash)) Nothing
        publishAccountSnapshotBatch conn [snapshot w SnapshotStart baselineBlock baselineHash baselineTimestamp bankroll | (_,w) <- cases]
        refreshAndCompareIntegrity conn competitionSlug
        void $ execute conn "DELETE FROM insights_account_snapshots WHERE competition_slug=? AND wallet=?" (competitionSlug,snd $ head cases)
        refreshAndCompareIntegrity conn competitionSlug
        void $ execute conn "UPDATE insights_competitions SET registration_close_timestamp=score_cutoff_timestamp,minimum_x_account_age_days=1,target_x_handle='plether' WHERE slug=?" (Only competitionSlug)
        refreshAndCompareIntegrity conn competitionSlug
    it "publishes integrity separately and preserves P&L and rank while stale" $
      withInsightsDatabase databaseUrl $ \pool -> withDb pool $ \conn -> do
        insertParticipant conn walletA "trader-a"
        setCompetitionBoundaryBlocks conn competitionSlug (Just (startBlock,startHash,baselineHash)) Nothing
        seedOfficialAllocation conn walletA 80 90 "fresh-a"
        publishAccountSnapshotBatch conn [snapshot walletA SnapshotStart baselineBlock baselineHash baselineTimestamp bankroll]
        publishAccountSnapshotBatch conn [snapshot walletA SnapshotLive liveBlock liveHash liveTimestamp (bankroll+gain)]
        icrIntegrityStatus <$> requireCompetition conn competitionSlug `shouldReturn` "pending"
        before <- requireWallet walletA =<< getCompetitionLeaderboard conn competitionSlug Nothing 20 0
        ilrFundingIntegrityClear before `shouldBe` False
        ilrFinalPnlAssets before `shouldBe` Just gain
        stageCompetitionIntegrity conn competitionSlug
        publishStagedCompetitionIntegrity conn competitionSlug 120 `shouldReturn` True
        icrIntegrityStatus <$> requireCompetition conn competitionSlug `shouldReturn` "current"
        fresh <- requireWallet walletA =<< getCompetitionLeaderboard conn competitionSlug Nothing 20 0
        ilrFundingIntegrityClear fresh `shouldBe` True
        times <- query conn "SELECT updated_at FROM insights_competition_participants WHERE competition_slug=?" (Only competitionSlug) :: IO [Only UTCTime]
        stageCompetitionIntegrity conn competitionSlug
        publishStagedCompetitionIntegrity conn competitionSlug 120 `shouldReturn` True
        query conn "SELECT updated_at FROM insights_competition_participants WHERE competition_slug=?" (Only competitionSlug) `shouldReturn` times
        void $ execute conn "UPDATE insights_competitions SET integrity_checked_at=NOW()-INTERVAL '121 seconds' WHERE slug=?" (Only competitionSlug)
        icrIntegrityStatus <$> requireCompetition conn competitionSlug `shouldReturn` "stale"
        stale <- requireWallet walletA =<< getCompetitionLeaderboard conn competitionSlug Nothing 20 0
        ilrFundingIntegrityClear stale `shouldBe` False
        ilrFinalPnlAssets stale `shouldBe` ilrFinalPnlAssets fresh
        ilrRank stale `shouldBe` ilrRank fresh

    forM_ ["roster", "wallet", "baseline", "boundary", "release", "rewind", "finalization"] $ \change ->
      it ("rejects obsolete staged integrity after " <> change) $
        withInsightsDatabase databaseUrl $ \pool -> withDb pool $ \conn -> do
          insertParticipant conn walletA "trader-a"
          setCompetitionBoundaryBlocks conn competitionSlug (Just (startBlock,startHash,baselineHash)) Nothing
          seedOfficialAllocation conn walletA 80 90 "race-a"
          publishAccountSnapshotBatch conn [snapshot walletA SnapshotStart baselineBlock baselineHash baselineTimestamp bankroll]
          void $ execute conn "UPDATE insights_competition_participants SET integrity_flags=?::jsonb WHERE competition_slug=?" (encode (["old_result"] :: [Text]),competitionSlug)
          stageCompetitionIntegrity conn competitionSlug
          case change of
            "roster" -> insertParticipant conn walletB "trader-b"
            "wallet" -> void $ execute conn "UPDATE insights_competition_participants SET wallet=? WHERE competition_slug=? AND wallet=?" (walletB,competitionSlug,walletA)
            "baseline" -> publishAccountSnapshotBatch conn [snapshot walletA SnapshotStart baselineBlock baselineHash baselineTimestamp 0]
            "boundary" -> setCompetitionBoundaryBlocks conn competitionSlug (Just (startBlock,startHash,hashText "replacement")) Nothing
            "release" -> void $ execute conn "UPDATE insights_competitions SET account_lens_address=? WHERE slug=?" (wrongEmitter,competitionSlug)
            "rewind" -> deletePerpsHistoryFromBlock conn fixtureChain fixtureRouter 80
            _ -> void $ execute conn "UPDATE insights_competitions SET finalized=TRUE WHERE slug=?" (Only competitionSlug)
          publishStagedCompetitionIntegrity conn competitionSlug 120 `shouldReturn` False
          old <- query conn "SELECT integrity_flags FROM insights_competition_participants WHERE competition_slug=? AND trader_reference='trader-a'" (Only competitionSlug) :: IO [Only Value]
          old `shouldBe` [Only $ toJSON (["old_result"] :: [Text])]
          competition <- requireCompetition conn competitionSlug
          icrIntegrityCheckedAt competition `shouldBe` Nothing

    it "backfills scoped settlement amounts idempotently without changing activity or scores" $
      withInsightsDatabase databaseUrl $ \pool -> do
        decoded <- eitherDecodeFileStrict' "test/fixtures/token-neutral-close-waiver.json"
        fixture <- either fail pure decoded
        receipt <- case fixture of
          Object value | Just (Object receipt) <- KM.lookup "receipt" value -> pure receipt
          _ -> fail "Invalid fixture"
        let text key = case KM.lookup key receipt of Just (String value) -> value; _ -> ""
            tx = text "transactionHash"
            blockHash = text "blockHash"
            blockNumber = 309072000
            timestamp = 1789456609
        logs <- case KM.lookup "logs" receipt of
          Just (Array entries) -> either (fail . T.unpack) pure $ traverse parseReplayLogEntry (toList entries)
          _ -> fail "Missing logs"
        let finalized = [(entry, oid, account, receiptHash, economics, payload)
              | entry <- logs, Just (ParsedOrderFinalized oid account _ receiptHash _ _ _ _ _ _ _ economics payload) <- [parsePerpsLog entry]]
        -- Fail at the ABI boundary rather than silently seeding an empty database.
        length finalized `shouldBe` 1
        beforeScores <- withDb pool $ \conn -> do
          insertParticipant conn walletA "receipt-enrichment-control"
          setCompetitionBoundaryBlocks conn competitionSlug (Just (startBlock,startHash,baselineHash)) Nothing
          publishAccountSnapshotBatch conn [snapshot walletA SnapshotStart baselineBlock baselineHash baselineTimestamp bankroll]
          publishAccountSnapshotBatch conn [snapshot walletA SnapshotLive liveBlock liveHash liveTimestamp (bankroll+gain)]
          getCompetitionLeaderboard conn competitionSlug Nothing 20 0
        withDb pool $ \conn -> forM_ finalized $ \(entry, oid, account, receiptHash, economics, payload) -> do
          void $ execute conn
            "INSERT INTO perps_orders (chain_id, order_router, order_id, account, terminal_tx_hash, terminal_block_number, \
            \terminal_timestamp, terminal_status, receipt_hash, receipt_economics) VALUES (?, ?, ?, ?, ?, ?, ?, 'Executed', ?, ?::jsonb)"
            (fixtureChain, fixtureRouter, oid, account, tx, blockNumber, timestamp, receiptHash, encode economics)
          insertPerpsEvent conn fixtureChain fixtureRouter (rlAddress entry) "OrderFinalized" tx blockNumber blockHash
            (rlTxIndex entry) (rlLogIndex entry) timestamp (Just account) (Just oid) Nothing payload
        observedRpc <- newIORef ([] :: [Text])
        let app request respond = do
              body <- strictRequestBody request
              let Just (Object requestFields) = decode body
                  Just (String method) = KM.lookup "method" requestFields
              modifyIORef' observedRpc (<> [method])
              result <- case method of
                "eth_getTransactionReceipt" -> do
                  KM.lookup "params" requestFields `shouldBe` Just (toJSON [tx])
                  pure $ Object receipt
                "eth_getBlockByNumber" -> do
                  KM.lookup "params" requestFields `shouldBe` Just (toJSON [String "0x126c1080",Bool False])
                  pure $ object ["number" .= ("0x126c1080" :: Text), "hash" .= blockHash, "timestamp" .= ("0x6aa00000" :: Text)]
                _ -> expectationFailure ("Unexpected settlement RPC: " <> T.unpack method) >> pure Null
              respond $ responseLBS status200 [("Content-Type", "application/json")]
                (encode $ object ["jsonrpc" .= ("2.0" :: Text), "id" .= KM.lookup "id" requestFields, "result" .= result])
        testWithApplication (pure app) $ \port -> do
          manager <- newManager defaultManagerSettings
          req <- newIORef 1
          let cfg = PerpsIndexerConfig
                { picRpcUrls = ["http://127.0.0.1:" <> T.pack (show port)], picRpcAuthToken = Nothing,
                  picChainId = fixtureChain, picAddresses = defaultPerpsAddresses
                    { paOrderRouter = fixtureRouter
                    , paSettlementToken = "0x1111111111111111111111111111111111111111"
                    , paCfdEngine = "0x3333333333333333333333333333333333333333"
                    , paCfdEngineSettlementSidecar = "0x4444444444444444444444444444444444444444"
                    , paMarginClearinghouse = "0x5555555555555555555555555555555555555555"
                    , paOrderLifecycleBook = Just "0x6666666666666666666666666666666666666666" },
                  picStartBlock = 1, picConfirmations = 0, picBatchSize = 20, picPollIntervalMicros = 1000000,
                  picIndexerName = indexerName BoundedV2, picMode = PerpsIndexerOnce,
                  picCandleWriteMode = PerpsCandleWritesOff, picCandleLatenessSeconds = 0,
                  picDeploymentEnvironment = Nothing }
          enrichSettlementReceipts manager pool cfg req
          enrichSettlementReceipts manager pool cfg req
        readIORef observedRpc `shouldReturn` ["eth_getTransactionReceipt","eth_getBlockByNumber"]
        withDb pool $ \conn -> do
          markers <- query conn "SELECT settlement_evidence_version FROM perps_orders WHERE chain_id = ? AND order_router = ?"
            (fixtureChain, fixtureRouter) :: IO [Only (Maybe Int)]
          markers `shouldBe` [Only (Just 1)]
          events <- query conn "SELECT data->>'assessedAssets',data->>'recoveredAssets',data->>'waivedAssets',data->>'protocolFeeCollectedAssets' FROM perps_events WHERE chain_id = ? AND release_router = ? AND event_name = 'ActionChargeSettled'"
            (fixtureChain, fixtureRouter) :: IO [(Text,Text,Text,Maybe Text)]
          -- The test deployment is not the verified current release. Exact
          -- settlement economics are public; unbound internal treasury-credit
          -- attribution must remain absent (as in the receipt decoder units).
          events `shouldBe` [("7813390015","6930609697","882780318",Nothing)]
          getCompetitionLeaderboard conn competitionSlug Nothing 20 0 `shouldReturn` beforeScores
          counts <- query conn "SELECT COUNT(*) FROM perps_account_activity WHERE chain_id = ? AND release_router = ?"
            (fixtureChain, fixtureRouter) :: IO [Only Int]
          counts `shouldBe` [Only 0]

    it "binds breakdowns to individual executions and invalidates receipt evidence on reorg" $
      withInsightsDatabase databaseUrl $ \pool -> withDb pool $ \conn -> do
        insertParticipant conn walletA "trader-a"
        setCompetitionBoundaryBlocks conn competitionSlug
          (Just (startBlock, startHash, baselineHash)) (Just (finalBlock, finalHash))
        publishAccountSnapshotBatch conn [snapshot walletA SnapshotStart baselineBlock baselineHash baselineTimestamp bankroll]
        publishAccountSnapshotBatch conn [snapshot walletA SnapshotLive liveBlock liveHash liveTimestamp bankroll]
        let tx = hashText "breakdown-tx"
            receiptHash = hashText "breakdown-receipt"
            receipt = object ["executionFeeAssets" .= ("1000000" :: Text)]
        forM_ [(1, 10, 20), (2, 30, 40)] $ \(oid, activityIndex, terminalIndex) -> do
          insertPerpsActivity conn fixtureChain fixtureRouter fixtureRouter ("breakdown-" <> T.pack (show oid))
            walletA "Close" Nothing Nothing (Just 1) (Just 100000000) (Just 1000000000000000000) Nothing (Just 0)
            tx liveBlock liveHash 0 activityIndex liveTimestamp (object [])
          void $ execute conn
            "INSERT INTO perps_orders (chain_id, order_router, order_id, account, terminal_tx_hash, terminal_block_number, \
            \terminal_timestamp, terminal_status, receipt_hash, receipt_economics, settlement_evidence_version) \
            \VALUES (?, ?, ?, ?, ?, ?, ?, 'Executed', ?, ?::jsonb, 1)"
            (fixtureChain, fixtureRouter, oid :: Integer, walletA, tx, liveBlock, liveTimestamp, receiptHash, encode receipt)
          insertPerpsEvent conn fixtureChain fixtureRouter fixtureRouter "OrderFinalized" tx liveBlock liveHash 0 terminalIndex
            liveTimestamp (Just walletA) (Just oid) Nothing
            (object ["receiptHash" .= receiptHash, "status" .= (2 :: Int), "terminalReason" .= ("Executed" :: Text)])
          insertPerpsEvent conn fixtureChain fixtureRouter fixtureRouter "ActionChargeSettled" tx liveBlock liveHash 0 (activityIndex - 1)
            liveTimestamp (Just walletA) (Just oid) Nothing
            (object ["assessedAssets" .= ("1000000" :: Text), "recoveredAssets" .= ("900000" :: Text), "waivedAssets" .= ("100000" :: Text)])
        rows <- getCompetitionWalletActivity conn competitionSlug walletA 20
        let orderId row = case iarExecution row of
              Just (Object execution) -> KM.lookup "orderId" execution
              _ -> Nothing
        map orderId rows `shouldBe` [Just (String "2"), Just (String "1")]
        -- A second position event in one terminal interval makes the match ambiguous.
        insertPerpsActivity conn fixtureChain fixtureRouter fixtureRouter "breakdown-ambiguous"
          walletA "Open" Nothing Nothing (Just 1) (Just 100000000) (Just 1000000000000000000) Nothing Nothing
          tx liveBlock liveHash 0 31 liveTimestamp (object [])
        ambiguous <- getCompetitionWalletActivity conn competitionSlug walletA 20
        map orderId ambiguous `shouldBe` [Nothing, Nothing, Just (String "1")]
        -- Canonical block identity, not merely tx/account, is required.
        void $ execute conn "UPDATE perps_events SET block_hash = ? WHERE chain_id = ? AND release_router = ? AND event_name = 'OrderFinalized'"
          (hashText "other-fork", fixtureChain, fixtureRouter)
        mismatched <- getCompetitionWalletActivity conn competitionSlug walletA 20
        map iarExecution mismatched `shouldBe` replicate 3 Nothing
        deletePerpsHistoryFromBlock conn fixtureChain fixtureRouter liveBlock
        markers <- query conn "SELECT settlement_evidence_version, receipt_economics FROM perps_orders WHERE chain_id = ? AND order_router = ? ORDER BY order_id"
          (fixtureChain, fixtureRouter) :: IO [(Maybe Int, Maybe Value)]
        markers `shouldBe` [(Nothing, Nothing), (Nothing, Nothing)]
        getCompetitionWalletActivity conn competitionSlug walletA 20 `shouldReturn` []

    it "binds the eligible historical release during trading before any boundary or snapshot exists" $
      withPendingV123Competition databaseUrl $ \conn rules -> do
        insertParticipant conn walletA "existing-registration"
        before <- requireCompetition conn competitionSlug
        seedHistoricalRelease conn rules september2026ReleaseManifest
        after <- requireCompetition conn competitionSlug
        icrReleaseReady before `shouldBe` False
        icrReleaseReady after `shouldBe` True
        icrStartTimestamp after `shouldBe` icrStartTimestamp before
        icrScoreCutoffTimestamp after `shouldBe` icrScoreCutoffTimestamp before
        roster <- query conn
          "SELECT wallet,trader_reference FROM insights_competition_participants WHERE competition_slug=?"
          (Only competitionSlug) :: IO [(Text, Text)]
        roster `shouldBe` [(walletA, "existing-registration")]

    it "rejects the replacement deployment during September late binding without changing the roster or schedule" $
      withPendingV123Competition databaseUrl $ \conn rules -> do
        insertParticipant conn walletA "existing-registration"
        before <- requireCompetition conn competitionSlug
        -- The late-binding exception is exclusive to v1.2.3. Switching the
        -- active app manifest must not bind the replacement to September.
        seedRelease conn rules september2026ReleaseManifest
          `shouldThrow` (\err -> "late binding requires the pinned September v1.2.3 release before scoring closes" `T.isInfixOf` T.pack (show (err :: IOError)))
        after <- requireCompetition conn competitionSlug
        after `shouldBe` before
        icrReleaseReady after `shouldBe` False
        rows <- query conn
          "SELECT wallet, trader_reference FROM insights_competition_participants WHERE competition_slug = ?"
          (Only competitionSlug) :: IO [(Text, Text)]
        rows `shouldBe` [(walletA, "existing-registration")]
        seedRelease conn rules september2026ReleaseManifest
          `shouldThrow` (\err -> "late binding requires the pinned September v1.2.3 release before scoring closes" `T.isInfixOf` T.pack (show (err :: IOError)))
        requireCompetition conn competitionSlug `shouldReturn` after

    it "rejects a different release during late binding" $
      withPendingV123Competition databaseUrl $ \conn rules -> do
        assertHistoricalBindingRejected conn rules (september2026ReleaseManifest {crmAccountLens = fixtureLens})

    it "rejects late binding after baseline resolution" $
      withPendingV123Competition databaseUrl $ \conn rules -> do
        void $ execute conn "UPDATE insights_competitions SET start_block = 307400000 WHERE slug = ?" (Only competitionSlug)
        assertHistoricalBindingRejected conn rules september2026ReleaseManifest

    it "rejects late binding when the stored schedule differs" $
      withPendingV123Competition databaseUrl $ \conn rules -> do
        before <- requireCompetition conn competitionSlug
        seedHistoricalRelease conn (rules {crStartAt = addUTCTime 1 $ crStartAt rules}) september2026ReleaseManifest
          `shouldThrow` (\err -> "competition metadata mismatch" `T.isInfixOf` T.pack (show (err :: IOError)))
        requireCompetition conn competitionSlug `shouldReturn` before

    it "rejects late binding after scoring closes" $
      withPendingV123Competition databaseUrl $ \conn rules -> do
        let closed = rules
              { crNewRiskCutoffAt = crStartAt rules
              , crScoreCutoffAt = crStartAt rules
              }
        void $ execute conn
          "UPDATE insights_competitions SET new_risk_cutoff_timestamp = start_timestamp, score_cutoff_timestamp = start_timestamp WHERE slug = ?"
          (Only competitionSlug)
        assertHistoricalBindingRejected conn closed september2026ReleaseManifest

    it "preserves finalized July data while selecting the configured September competition" $
      withInsightsDatabase databaseUrl $ \pool -> withDb pool $ \conn -> do
        void $ execute conn
          "UPDATE insights_competitions SET finalized = TRUE WHERE slug = ?"
          (Only $ crSlug july2026Competition)
        julyBefore <- requireCompetition conn $ crSlug july2026Competition

        -- A normal September restart must validate only that row and must not
        -- reinterpret or refresh finalized July history.
        ensureInsightsSchema
          conn testSeptemberRules fixtureChain fixtureRouter fixtureAssets fixtureClearinghouse fixtureLens fixtureManifest
        julyAfter <- requireCompetition conn $ crSlug july2026Competition
        current <- getCurrentCompetition conn $ crSlug testSeptemberRules

        julyAfter `shouldBe` julyBefore
        fmap icrSlug current `shouldBe` Just (crSlug testSeptemberRules)
        fmap icrFinalized current `shouldBe` Just False

    it "extends September registration on restart while preserving the live roster and snapshots" $
      withInsightsDatabase databaseUrl $ \pool -> withDb pool $ \conn -> do
        prepareSeptemberRegistrationExtension conn
        insertParticipant conn walletA "extension-trader"
        setCompetitionBoundaryBlocks conn competitionSlug
          (Just (startBlock, startHash, baselineHash)) Nothing
        publishAccountSnapshotBatch conn
          [snapshot walletA SnapshotStart baselineBlock baselineHash baselineTimestamp bankroll]
        before <- requireCompetition conn competitionSlug
        standingsBefore <- getCompetitionLeaderboard conn competitionSlug Nothing 20 0

        seedRelease conn september2026Competition fixtureManifest
        after <- requireCompetition conn competitionSlug
        after `shouldBe` before
          { icrRegistrationCloseTimestamp = Just 1_790_035_200
          , icrUpdatedTimestamp = icrUpdatedTimestamp after
          }
        getCompetitionLeaderboard conn competitionSlug Nothing 20 0 `shouldReturn` standingsBefore
        seedRelease conn september2026Competition fixtureManifest
        requireCompetition conn competitionSlug `shouldReturn` after

    it "rejects the September registration extension for finalized competitions" $
      withInsightsDatabase databaseUrl $ \pool -> withDb pool $ \conn -> do
        prepareSeptemberRegistrationExtension conn
        void $ execute conn "UPDATE insights_competitions SET finalized = TRUE WHERE slug = ?" (Only competitionSlug)
        seedRelease conn september2026Competition fixtureManifest `shouldThrow` anyIOException
        icrRegistrationCloseTimestamp <$> requireCompetition conn competitionSlug
          `shouldReturn` Just 1_789_938_000

    it "rejects the September registration extension when other rules differ" $
      withInsightsDatabase databaseUrl $ \pool -> withDb pool $ \conn -> do
        prepareSeptemberRegistrationExtension conn
        void $ execute conn "UPDATE insights_competitions SET minimum_active_days = 4 WHERE slug = ?" (Only competitionSlug)
        seedRelease conn september2026Competition fixtureManifest `shouldThrow` anyIOException
        icrRegistrationCloseTimestamp <$> requireCompetition conn competitionSlug
          `shouldReturn` Just 1_789_938_000

    it "preserves completed registrations while relaxing the September X-account age from 90 to 30 days" $
      withInsightsDatabase databaseUrl $ \pool -> withDb pool $ \conn -> do
        now <- getCurrentTime
        let currentRules = prelaunchAgeMigrationRules now
            legacyRules = currentRules {crMinimumXAccountAgeDays = Just 90}
            slug = crSlug currentRules
            registrationId = "11111111-1111-4111-8111-111111111111" :: Text
        void $ execute conn "DELETE FROM insights_competitions WHERE slug = ?" (Only slug)
        ensureInsightsSchema
          conn legacyRules fixtureChain fixtureRouter fixtureAssets fixtureClearinghouse fixtureLens fixtureManifest
        ensureRegistrationSchema conn
        void $ execute conn
          "INSERT INTO insights_registration_applications (\
          \ registration_id, competition_slug, status, turnstile_token_digest,\
          \ email_key_version, email_nonce, email_ciphertext, email_tag, email_digest, email_masked,\
          \ x_user_id_digest, x_username, x_created_timestamp, x_identity_verified_at, x_follow_verified_at,\
          \ owner_wallet, trading_account, wallet_verification_block, wallet_verification_block_hash, wallet_verified_at,\
          \ rules_version, privacy_version, completed_at)\
          \ VALUES (?::uuid, ?, 'completed', decode(repeat('01', 32), 'hex'),\
          \ 'v1', decode(repeat('02', 12), 'hex'), decode('03', 'hex'), decode(repeat('04', 16), 'hex'),\
          \ decode(repeat('05', 32), 'hex'), 'f***@example.test',\
          \ decode(repeat('06', 32), 'hex'), 'fixture_trader', 0, NOW(), NOW(),\
          \ ?, ?, 1, ?, NOW(), ?, 'fixture-v1', NOW())"
          (registrationId, slug, walletA, walletB, hashText "registration-block", crRulesVersion currentRules)
        insertParticipantFor conn slug walletA registrationId

        ensureInsightsSchema
          conn currentRules fixtureChain fixtureRouter fixtureAssets fixtureClearinghouse fixtureLens fixtureManifest

        migrated <- query conn
          "SELECT c.minimum_x_account_age_days, a.status, a.rules_version,\
          \ (SELECT COUNT(*) FROM insights_competition_participants p WHERE p.competition_slug = c.slug)\
          \ FROM insights_competitions c JOIN insights_registration_applications a\
          \ ON a.competition_slug = c.slug WHERE c.slug = ? AND a.registration_id = ?::uuid"
          (slug, registrationId) :: IO [(Maybe Int, Text, Text, Integer)]
        migrated `shouldBe` [(Just 30, "completed", crRulesVersion currentRules, 1)]

    it "fails closed instead of freezing scoreless legacy standings" $
      withInsightsDatabase databaseUrl $ \pool -> withDb pool $ \conn -> do
        insertParticipantFor conn (crSlug july2026Competition) walletA "legacy-a"
        void $ execute conn
          "UPDATE insights_competitions SET finalized = TRUE WHERE slug = ?"
          (Only $ crSlug july2026Competition)
        ensureInsightsSchema
          conn testSeptemberRules fixtureChain fixtureRouter fixtureAssets fixtureClearinghouse fixtureLens fixtureManifest
          `shouldThrow` anyIOException

    it "blocks manual wallet remapping for a verified-registration roster" $
      withInsightsDatabase databaseUrl $ \pool -> withDb pool $ \conn -> do
        insertParticipant conn walletA "trader-a"
        void $ execute conn
          "UPDATE insights_competitions SET registration_close_timestamp = ?,\
          \ minimum_x_account_age_days = 30, target_x_handle = 'plether_fi' WHERE slug = ?"
          (startTimestamp - 1, competitionSlug)
        result <- stageCompetitionParticipantWalletRemap
          conn competitionSlug "trader-a" walletA walletB
        result `shouldBe`
          Left "The competition is missing, finalized, or uses verified first-party registration; wallet remaps are locked"

    it "preserves published standings during late-roster rebuilds and accepts an all-zero final batch" $
      withInsightsDatabase databaseUrl $ \pool -> withDb pool $ \conn -> do
        insertParticipant conn walletA "trader-a"
        setCompetitionBoundaryBlocks
          conn competitionSlug
          (Just (startBlock, startHash, baselineHash))
          (Just (finalBlock, finalHash))
        insertTrade conn walletA 103 3

        publishAccountSnapshotBatch conn
          [snapshot walletA SnapshotStart baselineBlock baselineHash baselineTimestamp bankroll]
        publishAccountSnapshotBatch conn
          [snapshot walletA SnapshotLive liveBlock liveHash liveTimestamp (bankroll + gain)]
        hasCompleteAccountSnapshotBatch conn competitionSlug SnapshotStart baselineBlock baselineHash
          `shouldReturn` True
        hasCompleteAccountSnapshotBatch conn competitionSlug SnapshotLive liveBlock liveHash
          `shouldReturn` True
        initialRows <- getCompetitionLeaderboard conn competitionSlug Nothing 20 0
        original <- requireWallet walletA initialRows
        ilrRank original `shouldBe` Just 1
        ilrFinalPnlAssets original `shouldBe` Just gain
        ilrExecutedTrades original `shouldBe` 1
        activityBefore <- getCompetitionWalletActivity conn competitionSlug walletA 20
        activityBefore `shouldSatisfy` (not . null)

        insertParticipant conn walletB "trader-b"
        hasCompleteAccountSnapshotBatch conn competitionSlug SnapshotStart baselineBlock baselineHash
          `shouldReturn` False
        hasCompleteAccountSnapshotBatch conn competitionSlug SnapshotLive liveBlock liveHash
          `shouldReturn` False
        publishAccountSnapshotBatch conn
          [snapshot walletA SnapshotLive liveBlock liveHash liveTimestamp (bankroll + gain)]
          `shouldThrow` (\rejection -> srReason rejection == ParticipantSetChanged)
        during <- getCompetitionLeaderboard conn competitionSlug Nothing 20 0
        existing <- requireWallet walletA during
        existing `shouldBe` original
        newcomer <- requireWallet walletB during
        ilrRank newcomer `shouldBe` Nothing
        ilrFinalPnlAssets newcomer `shouldBe` Nothing
        getCompetitionWallet conn competitionSlug walletA `shouldReturn` Just original
        getCompetitionWalletActivity conn competitionSlug walletA 20
          `shouldReturn` activityBefore

        publishAccountSnapshotBatch conn
          [ snapshot walletA SnapshotStart baselineBlock baselineHash baselineTimestamp bankroll
          , snapshot walletB SnapshotStart baselineBlock baselineHash baselineTimestamp 0
          ]
        -- A failed/delayed live capture must not erase existing scores after
        -- the expanded baseline has already been published.
        baselineOnly <- getCompetitionLeaderboard conn competitionSlug Nothing 20 0
        requireWallet walletA baselineOnly `shouldReturn` original
        waiting <- requireWallet walletB baselineOnly
        ilrFinalPnlAssets waiting `shouldBe` Nothing
        publishAccountSnapshotBatch conn
          [ snapshot walletA SnapshotLive liveBlock liveHash liveTimestamp (bankroll + gain)
          , snapshot walletB SnapshotLive liveBlock liveHash liveTimestamp (bankroll + gain)
          ]
        hasCompleteAccountSnapshotBatch conn competitionSlug SnapshotStart baselineBlock baselineHash
          `shouldReturn` True
        hasCompleteAccountSnapshotBatch conn competitionSlug SnapshotLive liveBlock liveHash
          `shouldReturn` True
        rebuilt <- getCompetitionLeaderboard conn competitionSlug Nothing 20 0
        joined <- requireWallet walletB rebuilt
        ilrFinalPnlAssets joined `shouldBe` Just (bankroll + gain)

        -- A successful exact lens read can legitimately return zero state for
        -- the entire roster. It must replace the earlier stateful batch.
        publishAccountSnapshotBatch conn
          [ snapshot walletA SnapshotFinal finalBlock finalHash finalTimestamp 0
          , snapshot walletB SnapshotFinal finalBlock finalHash finalTimestamp 0
          ]
        hasCompleteAccountSnapshotBatch conn competitionSlug SnapshotFinal finalBlock finalHash
          `shouldReturn` True
        rows <- getCompetitionLeaderboard conn competitionSlug Nothing 20 0
        sort (map ilrCurrentAccountValueAssets rows) `shouldBe` [Just 0, Just 0]

    forM_
      [ ("rebate-only open", [-gain], gain, 0)
      , ("rebate with execution costs", [-gain], gain - loss, -loss)
      , ("net rebate after a close charge", [-gain, loss], gain - loss, 0)
      , ("net charge after a rebate", [-loss, gain], loss - gain, loss - gain)
      , ("balanced VPI", [-gain, gain], 0, 0)
      , ("directional profit plus rebate", [-gain], gain + loss, loss)
      , ("no VPI metadata", [], loss, loss)
      ] $ \(label, vpis, accountPnl, expectedPnl) ->
      it ("caps the total VPI contribution at zero: " <> label) $
        withInsightsDatabase databaseUrl $ \pool -> withDb pool $ \conn -> do
          insertParticipant conn walletA "rebate-trader"
          insertParticipant conn walletB "price-trader"
          setCompetitionBoundaryBlocks conn competitionSlug
            (Just (startBlock, startHash, baselineHash)) Nothing
          let insertVpi wallet blockNumber activityType vpi =
                insertPerpsActivity
                  conn fixtureChain fixtureRouter fixtureRouter ("insights:vpi:" <> wallet <> ":" <> T.pack (show blockNumber)) wallet activityType
                  Nothing Nothing (Just 1) (Just 100_000_000) (Just 1_000_000_000_000_000_000) Nothing Nothing
                  (hashText $ T.pack (show blockNumber) <> wallet) blockNumber liveHash 0 1
                  (eventTimestamp blockNumber) (object ["vpiAssets" .= show (vpi :: Integer)])
          forM_ (zip [startBlock ..] vpis) $ \(blockNumber, vpi) ->
            insertVpi walletA blockNumber (if blockNumber == startBlock then "Open" else "Close") vpi
          -- Neither baseline rebates nor events beyond the published snapshot
          -- may change the score. Non-trade metadata must not contribute either.
          insertVpi walletA baselineBlock "Open" (-gain)
          insertVpi walletA (liveBlock + 1) "Open" (-gain)
          insertVpi walletA (liveBlock - 1) "OrderCommitted" (-gain)
          insertTrade conn walletB startBlock 2
          publishAccountSnapshotBatch conn
            [snapshot wallet SnapshotStart baselineBlock baselineHash baselineTimestamp bankroll | wallet <- [walletA, walletB]]
          publishAccountSnapshotBatch conn
            [ (snapshot walletA SnapshotLive liveBlock liveHash liveTimestamp (bankroll + accountPnl))
                { asiEquity = EquitySnapshot True (bankroll + accountPnl) 0 0 }
            , snapshot walletB SnapshotLive liveBlock liveHash liveTimestamp (bankroll + assetScale)
            ]
          rows <- getCompetitionLeaderboard conn competitionSlug Nothing 20 0
          scored <- requireWallet walletA rows
          ilrFinalPnlAssets scored `shouldBe` Just expectedPnl
          ilrCurrentAccountValueAssets scored `shouldBe` Just (bankroll + accountPnl)
          ilrRank scored `shouldBe` Just (if expectedPnl > assetScale then 1 else 2)
          ilrRoiBps scored `shouldBe` Just (expectedPnl * 10_000 `quot` bankroll)
          getCompetitionWallet conn competitionSlug walletA `shouldReturn` Just scored

    it "recaptures unversioned September snapshots without invalidating finalized results" $
      withInsightsDatabase databaseUrl $ \pool -> withDb pool $ \conn -> do
        insertParticipant conn walletA "trader-a"
        setCompetitionBoundaryBlocks conn competitionSlug
          (Just (startBlock, startHash, baselineHash)) (Just (finalBlock, finalHash))
        let corrected = snapshot walletA SnapshotStart baselineBlock baselineHash baselineTimestamp bankroll
            old = corrected { asiRawData = object ["pendingOrderCount" .= ("0" :: Text)] }
        publishAccountSnapshotBatch conn [old]
        hasCompleteAccountSnapshotBatch conn competitionSlug SnapshotStart baselineBlock baselineHash
          `shouldReturn` False
        publishAccountSnapshotBatch conn [corrected]
        hasCompleteAccountSnapshotBatch conn competitionSlug SnapshotStart baselineBlock baselineHash
          `shouldReturn` True
        publishAccountSnapshotBatch conn [old]
        void $ execute conn "UPDATE insights_competitions SET finalized = TRUE WHERE slug = ?" (Only competitionSlug)
        hasCompleteAccountSnapshotBatch conn competitionSlug SnapshotStart baselineBlock baselineHash
          `shouldReturn` True

    it "serves immutable materialized standings after a canonical history rebuild" $
      withInsightsDatabase databaseUrl $ \pool -> withDb pool $ \conn -> do
        insertParticipant conn walletA "trader-a"
        setCompetitionBoundaryBlocks conn competitionSlug
          (Just (startBlock, startHash, baselineHash)) (Just (finalBlock, finalHash))
        seedOfficialAllocation conn walletA 80 90 "immutable-a"
        publishAccountSnapshotBatch conn
          [snapshot walletA SnapshotStart baselineBlock baselineHash baselineTimestamp bankroll]
        publishAccountSnapshotBatch conn
          [snapshot walletA SnapshotFinal finalBlock finalHash finalTimestamp (bankroll + gain)]
        refreshAndCompareIntegrity conn competitionSlug
        materializeFinalizedStandings conn competitionSlug `shouldReturn` Right 1
        void $ execute conn "UPDATE insights_competitions SET finalized = TRUE WHERE slug = ?" (Only competitionSlug)
        frozen <- getCompetitionLeaderboard conn competitionSlug Nothing 20 0
        frozenWallet <- getCompetitionWallet conn competitionSlug walletA

        deletePerpsHistoryFromBlock conn fixtureChain fixtureRouter 1
        afterRebuild <- getCompetitionLeaderboard conn competitionSlug Nothing 20 0
        afterWallet <- getCompetitionWallet conn competitionSlug walletA
        afterRebuild `shouldBe` frozen
        afterWallet `shouldBe` frozenWallet

    it "executes canonical cash-flow P&L, funding provenance, ranking, and strict asset filtering" $
      withInsightsDatabase databaseUrl $ \pool -> withDb pool $ \conn -> do
        mapM_ (uncurry $ insertParticipant conn)
          [(walletA, "trader-a"), (walletB, "trader-b"), (walletC, "trader-c")]
        setCompetitionBoundaryBlocks
          conn competitionSlug
          (Just (startBlock, startHash, baselineHash))
          Nothing

        -- A and C are officially prefunded before the canonical baseline.
        seedOfficialAllocation conn walletA 80 90 "prefund-a"
        seedOfficialAllocation conn walletC 81 91 "prefund-c"
        insertTransfer conn attacker walletC 1 70 7 "pre-mint-dust-in"
        insertTransfer conn walletC attacker 1 71 8 "pre-mint-dust-out"
        -- B has a zero baseline and exactly one official allocation before its
        -- first trade.
        seedOfficialAllocation conn walletB 101 102 "postfund-b"
        insertTrade conn walletB 103 3

        publishAccountSnapshotBatch conn
          [ snapshot walletA SnapshotStart baselineBlock baselineHash baselineTimestamp bankroll
          , snapshot walletB SnapshotStart baselineBlock baselineHash baselineTimestamp 0
          , snapshot walletC SnapshotStart baselineBlock baselineHash baselineTimestamp bankroll
          ]
        publishAccountSnapshotBatch conn
          [ snapshot walletA SnapshotLive liveBlock liveHash liveTimestamp (bankroll + gain)
          , snapshot walletB SnapshotLive liveBlock liveHash liveTimestamp (bankroll + gain)
          , snapshot walletC SnapshotLive liveBlock liveHash liveTimestamp (bankroll - loss)
          ]

        -- September ignores the legacy manual-adjustment mechanism entirely.
        adjustment <- insertManualAdjustment conn competitionSlug walletA (999 * assetScale) "fixture" "integration"
        adjustment `shouldSatisfy` isJust
        refreshAndCompareIntegrity conn competitionSlug
        initial <- getCompetitionLeaderboard conn competitionSlug Nothing 20 0
        a <- requireWallet walletA initial
        b <- requireWallet walletB initial
        c <- requireWallet walletC initial
        ilrFinalPnlAssets a `shouldBe` Just gain
        ilrFinalPnlAssets b `shouldBe` Just gain
        ilrFinalPnlAssets c `shouldBe` Just (negate loss)
        ilrDepositsAssets a `shouldBe` 0
        ilrDepositsAssets b `shouldBe` bankroll
        ilrManualAdjustmentsAssets a `shouldBe` 0
        ilrFundingIntegrityClear a `shouldBe` True
        ilrFundingIntegrityClear b `shouldBe` True
        ilrRank a `shouldBe` Just 1
        ilrRank b `shouldBe` Just 1
        ilrRank c `shouldBe` Just 3

        -- A reorg removes the canonical zero-address mint even though the
        -- faucet receipt remains. Receipt-only provenance must fail closed;
        -- replaying the exact canonical transfer restores it.
        void $ execute conn
          "DELETE FROM perps_asset_transfers WHERE chain_id = ? AND release_router = ? AND tx_hash = ?"
          (fixtureChain, fixtureRouter, hashText "faprefund-c")
        refreshAndCompareIntegrity conn competitionSlug
        afterStaleMint <- getCompetitionLeaderboard conn competitionSlug Nothing 20 0
        ilrFundingIntegrityClear (requireWalletUnsafe walletC afterStaleMint) `shouldBe` False
        insertMintTransfer conn walletC 81 "prefund-c"
        refreshAndCompareIntegrity conn competitionSlug
        afterMintReplay <- getCompetitionLeaderboard conn competitionSlug Nothing 20 0
        ilrFundingIntegrityClear (requireWalletUnsafe walletC afterMintReplay) `shouldBe` True

        -- Positive third-party dust which remains outside the clearinghouse
        -- is non-blocking; it becomes blocking only when used by a Deposit.
        insertTransfer conn attacker walletC 1 106 6 "idle-dust"
        refreshAndCompareIntegrity conn competitionSlug
        afterIdleDust <- getCompetitionLeaderboard conn competitionSlug Nothing 20 0
        ilrFundingIntegrityClear (requireWalletUnsafe walletC afterIdleDust) `shouldBe` True

        -- A same-tx/same-amount piggyback transfer destroys the one-to-one
        -- Deposit pairing and proves dust/substitute capital was used.
        insertPerpsAssetTransfer conn fixtureChain fixtureRouter fixtureAssets walletC fixtureClearinghouse bankroll
          (hashText "txprefund-c") 91 (hashText "blprefund-c") 0 2 (eventTimestamp 91)
        refreshAndCompareIntegrity conn competitionSlug
        afterPiggyback <- getCompetitionLeaderboard conn competitionSlug Nothing 20 0
        ilrFundingIntegrityClear (requireWalletUnsafe walletC afterPiggyback) `shouldBe` False

        -- Missing and wrong asset provenance must be excluded from displayed
        -- cash flow and must independently block integrity eligibility.
        insertDeposit conn walletB 104 4 (Just fixtureClearinghouse) Nothing (7 * assetScale) "missing-asset"
        insertDeposit conn walletB 105 5 (Just fixtureClearinghouse) (Just wrongAsset) (9 * assetScale) "wrong-asset"
        refreshAndCompareIntegrity conn competitionSlug
        afterMalformed <- getCompetitionLeaderboard conn competitionSlug Nothing 20 0
        malformed <- requireWallet walletB afterMalformed
        ilrDepositsAssets malformed `shouldBe` bankroll
        ilrFinalPnlAssets malformed `shouldBe` Just gain
        ilrFundingIntegrityClear malformed `shouldBe` False

        -- Moving the claimed mint away and replacing it with unrelated USDG
        -- cannot reuse the faucet entitlement to bless later capital.
        insertTransfer conn walletA attacker bankroll 85 6 "official-out"
        insertTransfer conn attacker walletA bankroll 86 7 "unofficial-in"
        refreshAndCompareIntegrity conn competitionSlug
        afterSubstitution <- getCompetitionLeaderboard conn competitionSlug Nothing 20 0
        ilrFundingIntegrityClear (requireWalletUnsafe walletA afterSubstitution) `shouldBe` False


    it "executes Insights v1 execution, wallet, keeper, and liquidity SQL queries against schema.sql" $
      withIsolatedStaticSchema databaseUrl $ \schema conn -> do
        let engine = crmCfdEngine fixtureManifest
            book = "0xd500000000000000000000000000000000000005" :: Text
            housePool = "0xd600000000000000000000000000000000000006" :: Text
            seniorVault = "0xd700000000000000000000000000000000000007" :: Text
            juniorVault = "0xd800000000000000000000000000000000000008" :: Text
            deployBlock = 1 :: Integer
            ts = 1_790_000_000 :: Integer
            receiptJson =
              object
                [ "preSettlementBalanceAssets" .= ("1000000000" :: Text)
                , "postSettlementBalanceAssets" .= ("1150000000" :: Text)
                , "preTraderClaimBalanceAssets" .= ("0" :: Text)
                , "postTraderClaimBalanceAssets" .= ("-50000" :: Text)
                ]
        -- 1. Execution quality: TIMESTAMP updated_at column decodes cleanly as UTCTime.
        void $ execute conn
          "INSERT INTO perps_liquidation_state (chain_id, cfd_engine, last_indexed_block, updated_at) \
          \VALUES (?, ?, ?, '2026-11-26 13:44:00'::timestamp)"
          (fixtureChain, engine, 332_899_000 :: Integer)
        void $ execute conn
          "INSERT INTO perps_liquidation_candidates (chain_id, cfd_engine, account, first_seen_block, last_seen_block) \
          \VALUES (?, ?, ?, ?, ?)"
          (fixtureChain, engine, walletA, 332_898_900 :: Integer, 332_899_000 :: Integer)
        void $ execute conn
          "INSERT INTO perps_protection_checkpoints (chain_id, book, block_number, block_hash) VALUES (?, ?, ?, ?)"
          (fixtureChain, book, 332_899_100 :: Integer, hashText "prot-cp")
        void $ execute conn
          "INSERT INTO perps_orders (chain_id, order_router, order_id, account, side, commit_tx_hash, commit_block_number, commit_timestamp, terminal_tx_hash, terminal_block_number, terminal_timestamp, terminal_status, receipt_economics) \
          \VALUES (?, ?, 7, ?, 0, ?, 100, ?, ?, 102, ?, 'Executed', ?)"
          (fixtureChain, fixtureRouter, walletA, hashText "c7", ts, hashText "t7", ts + 5, receiptJson)
        void $ execute conn
          "INSERT INTO perps_account_activity (chain_id, release_router, event_key, account, activity_type, order_id, side, price, size_delta, amount_assets, pnl_assets, tx_hash, block_number, block_hash, tx_index, log_index, timestamp, data) \
          \VALUES (?, ?, 'dep-1', ?, 'Deposit', NULL, NULL, NULL, NULL, 1000000000, NULL, ?, 99, ?, 0, 1, ?, '{}'::jsonb)"
          (fixtureChain, fixtureRouter, walletA, hashText "dep1", hashText "b99", ts - 60)
        void $ execute conn
          "INSERT INTO perps_account_activity (chain_id, release_router, event_key, account, activity_type, order_id, side, price, size_delta, amount_assets, pnl_assets, tx_hash, block_number, block_hash, tx_index, log_index, timestamp, data) \
          \VALUES (?, ?, 'close-7', ?, 'Close', 7, 0, 100000000000000000000, 1000000000000000000, 100000000, 150000000, ?, 102, ?, 0, 2, ?, '{}'::jsonb)"
          (fixtureChain, fixtureRouter, walletA, hashText "t7", hashText "b102", ts + 5)
        void $ execute conn
          "INSERT INTO perps_account_activity (chain_id, release_router, event_key, account, activity_type, order_id, side, price, size_delta, amount_assets, pnl_assets, tx_hash, block_number, block_hash, tx_index, log_index, timestamp, data) \
          \VALUES (?, ?, 'liq-8', ?, 'Liquidated', NULL, 0, 99000000000000000000, 1000000000000000000, 50000000, -50000000, ?, 103, ?, 0, 3, ?, ?)"
          (fixtureChain, fixtureRouter, walletA, hashText "liq8", hashText "b103", ts + 10, object ["keeperBountyAssets" .= ("250000" :: Text)])
        (liqBlk, mLiqUpdated, candCount, liqCount, liqBounties) <-
          fetchLiquidationQuality conn fixtureChain engine fixtureRouter (ts - 100)
        liqBlk `shouldBe` 332_899_000
        isJust mLiqUpdated `shouldBe` True
        candCount `shouldBe` 1
        liqCount `shouldBe` 1
        liqBounties `shouldBe` 250_000
        (secs, blks) <- fetchOrderLatencies24h conn fixtureChain fixtureRouter (ts - 100)
        secs `shouldBe` [5]
        blks `shouldBe` [2]
        (protBlk, _, _, _, _, _) <- fetchProtectionQuality conn fixtureChain book (ts - 100)
        protBlk `shouldBe` 332_899_100
        recentTrades <- fetchRecentTrades conn fixtureChain fixtureRouter 10
        length recentTrades `shouldBe` 2

        -- 2. Wallet summary queries: regex without '?' placeholder conflict, LP & Divisions tables.
        void $ execute conn
          "INSERT INTO insights_divisions_links (discord_id, discord_username, owner_wallet, trading_account, rules_version, privacy_version) \
          \VALUES ('123456789012345678', 'stan_trader', ?, ?, 'v1', 'v1')"
          (walletB, walletA)
        void $ execute conn
          "INSERT INTO divisions_publications (chain_id, release_router, week_start, closing_block, publication) \
          \VALUES (?, ?, ?, 105, ?)"
          ( fixtureChain
          , fixtureRouter
          , ts
          , object
              [ "publishedAt" .= ("2026-11-26T00:05:00Z" :: Text)
              , "standings" .= [object ["address" .= walletA, "rank" .= (1 :: Int), "tier" .= ("gold" :: Text)]]
              ]
          )
        void $ execute conn
          "INSERT INTO vault_attributed_holder_balances (chain_id, house_pool_address, deployment_block, vault_address, holder_address, share_balance, unclaimed_deposit_shares, withdrawal_escrow_shares, total_attributed_shares, observed_block, observed_block_hash) \
          \VALUES (?, ?, ?, ?, ?, 1000, 0, 0, 1000, 300, ?)"
          (fixtureChain, housePool, deployBlock, juniorVault, walletA, hashText "obs")
        void $ execute conn
          "INSERT INTO vault_deposit_request_states (chain_id, house_pool_address, deployment_block, vault_address, controller_address, request_id, pending_deposit_assets, claimable_deposit_assets, claimable_deposit_shares, refundable_deposit_assets, pending_redeem_shares, refundable_redeem_shares, redeem_refund_pending, is_active, observed_block, observed_block_hash) \
          \VALUES (?, ?, ?, ?, ?, 1, 500, 0, 0, 0, 0, 0, FALSE, TRUE, 300, ?)"
          (fixtureChain, housePool, deployBlock, juniorVault, walletA, hashText "obs")
        void $ execute conn
          "INSERT INTO vault_request_events (chain_id, house_pool_address, deployment_block, vault_address, event_name, controller_address, owner_address, request_id, raw_amount, tx_hash, block_number, block_hash, tx_index, log_index, block_timestamp) \
          \VALUES (?, ?, ?, ?, 'DepositRequest', ?, ?, 1, 500, ?, 300, ?, 0, 1, ?)"
          (fixtureChain, housePool, deployBlock, juniorVault, walletA, walletA, hashText "vre", hashText "obs", ts + 20)
        fetchDiscordHandle conn walletA `shouldReturn` Just "stan_trader"
        stats <- fetchAccountReleaseStats conn fixtureChain fixtureRouter walletA
        arsTotalTrades stats `shouldBe` 2
        activityRows <- fetchAccountActivity conn fixtureChain fixtureRouter walletA 10
        length activityRows `shouldBe` 3
        balEvents <- fetchAccountBalanceEvents conn fixtureChain fixtureRouter walletA
        length balEvents `shouldBe` 3
        case balEvents of
          [_, closeRow, _] -> do
            berPreSettlementAssets closeRow `shouldBe` Just 1_000_000_000
            berPostSettlementAssets closeRow `shouldBe` Just 1_150_000_000
            berPreClaimAssets closeRow `shouldBe` Just 0
            berPostClaimAssets closeRow `shouldBe` Just (-50_000)
          _ -> expectationFailure "Expected 3 balance events"
        fetchProtectionIndexedBlock conn fixtureChain book `shouldReturn` 332_899_100
        divRows <- fetchAccountDivisionsHistory conn fixtureChain fixtureRouter walletA
        map dwrRank divRows `shouldBe` [Just 1]
        lpBals <- fetchAccountVaultBalances conn fixtureChain housePool deployBlock walletA
        length lpBals `shouldBe` 1
        lpReqs <- fetchAccountVaultRequestStates conn fixtureChain housePool deployBlock walletA
        length lpReqs `shouldBe` 1
        lpEvs <- fetchAccountVaultRequestEvents conn fixtureChain housePool deployBlock walletA
        length lpEvs `shouldBe` 1

        -- 3. Liquidity forensics: reads schema_version = 4 reports and ignores v3.
        void $ execute conn
          "INSERT INTO vault_return_reports (chain_id, house_pool_address, senior_vault_address, junior_vault_address, start_block_number, end_block_number, start_block_hash, end_block_hash, start_share_price, end_share_price, schema_version, source_commit, attribution) \
          \VALUES (?, ?, ?, ?, 100, 200, ?, ?, 1000000000000000000, 1010000000000000000, 3, 'v3commit', '{}'::jsonb)"
          (fixtureChain, housePool, seniorVault, juniorVault, hashText "s3", hashText "e3")
        void $ execute conn
          "INSERT INTO vault_return_reports (chain_id, house_pool_address, senior_vault_address, junior_vault_address, start_block_number, end_block_number, start_block_hash, end_block_hash, start_share_price, end_share_price, schema_version, source_commit, attribution) \
          \VALUES (?, ?, ?, ?, 200, 300, ?, ?, 1010000000000000000, 1020000000000000000, 4, 'v4commit', '{}'::jsonb)"
          (fixtureChain, housePool, seniorVault, juniorVault, hashText "s4", hashText "e4")
        reports <- fetchRecentReturnReports conn fixtureChain housePool seniorVault juniorVault 10
        map (\r -> (rrarEndBlock r, rrarSchemaVersion r)) reports `shouldBe` [(300, 4)]

        -- 4. Keepers tx sender cache: present in schema.sql and safe under concurrent creation.
        ensureTxSenderCacheTable conn
        void $ execute_ conn "DROP TABLE insights_tx_senders"
        mapConcurrently_
          ( \_ ->
              bracket (connectPostgreSQL $ TextEncoding.encodeUtf8 databaseUrl) close $ \c -> do
                void $ execute_ c $ Query $ TextEncoding.encodeUtf8 $ "SET search_path TO " <> schema <> ", public"
                ensureTxSenderCacheTable c
          )
          ([1 .. 4] :: [Int])
        ensureTxSenderCacheTable conn

-- Install the old cutoff directly so this regression remains runnable even
-- after the real event's registration window has closed.
prepareSeptemberRegistrationExtension :: Connection -> IO ()
prepareSeptemberRegistrationExtension conn = void $ execute conn
  "UPDATE insights_competitions SET registration_open_timestamp = start_timestamp,\
  \ registration_close_timestamp = 1789938000, minimum_x_account_age_days = 30,\
  \ target_x_handle = 'plether_fi', privacy_notice_version = 'fixture-v1' WHERE slug = ?"
  (Only competitionSlug)

seedRelease :: Connection -> CompetitionRules -> CompetitionReleaseManifest -> IO ()
seedRelease conn rules manifest =
  seedCompetition conn rules (crmChainId manifest) (crmOrderRouter manifest)
    (crmSettlementToken manifest) (crmMarginClearinghouse manifest) (crmAccountLens manifest) manifest

seedHistoricalRelease :: Connection -> CompetitionRules -> CompetitionReleaseManifest -> IO ()
seedHistoricalRelease conn rules manifest =
  seedCompetitionWithReleaseVersion "v1.2.3" conn rules (crmChainId manifest) (crmOrderRouter manifest)
    (crmSettlementToken manifest) (crmMarginClearinghouse manifest) (crmAccountLens manifest) manifest

assertHistoricalBindingRejected :: Connection -> CompetitionRules -> CompetitionReleaseManifest -> IO ()
assertHistoricalBindingRejected conn rules manifest = do
  before <- requireCompetition conn competitionSlug
  seedHistoricalRelease conn rules manifest
    `shouldThrow` (\err -> "late binding requires the pinned September v1.2.3 release before scoring closes" `T.isInfixOf` T.pack (show (err :: IOError)))
  requireCompetition conn competitionSlug `shouldReturn` before

withPendingV123Competition :: Text -> (Connection -> CompetitionRules -> IO a) -> IO a
withPendingV123Competition databaseUrl action =
  withInsightsDatabase databaseUrl $ \pool -> withDb pool $ \conn -> do
    now <- getCurrentTime
    let rules = testSeptemberRules
          { crStartAt = addUTCTime (-3600) now
          , crNewRiskCutoffAt = addUTCTime 3600 now
          , crScoreCutoffAt = addUTCTime 3600 now
          }
    void $ execute conn "DELETE FROM insights_competitions WHERE slug = ?" (Only competitionSlug)
    let pending = september2026ReleaseManifest {crmReleaseId = "release-pending"}
    seedRelease conn rules pending
    -- Every negative starts from a fixture proved bindable through the real
    -- transaction, then recreates the same pending row before one mutation.
    seedHistoricalRelease conn rules september2026ReleaseManifest
    icrReleaseReady <$> requireCompetition conn competitionSlug `shouldReturn` True
    void $ execute conn "DELETE FROM insights_competitions WHERE slug = ?" (Only competitionSlug)
    seedRelease conn rules pending
    action conn rules

withInsightsDatabase :: Text -> (DbPool -> IO a) -> IO a
withInsightsDatabase databaseUrl action =
  bracket (newDbPool databaseUrl) destroyDbPool $ \pool -> do
    assertDedicatedDatabase pool
    prepareDatabase pool
    action pool `finally` cleanupDatabase pool

withIsolatedStaticSchema :: Text -> (Text -> Connection -> IO a) -> IO a
withIsolatedStaticSchema databaseUrl action =
  bracket (connectPostgreSQL $ TextEncoding.encodeUtf8 databaseUrl) close $ \conn -> do
    unique <- hashUnique <$> newUnique
    timestamp <- getMonotonicTimeNSec
    let schema = "insights_v1_sql_" <> T.pack (show timestamp) <> "_" <> T.pack (show $ abs unique)
        sql = Query . TextEncoding.encodeUtf8
    void $ execute_ conn $ sql $ "CREATE SCHEMA " <> schema
    ( do
        void $ execute_ conn $ sql $ "SET search_path TO " <> schema <> ", public"
        rawSchema <- BS8.readFile "schema.sql"
        let cleanSql = BS8.unlines $ filter (not . BS8.isPrefixOf "\\") $ BS8.lines rawSchema
        void $ execute_ conn $ Query cleanSql
        ensurePerpsHistorySchema conn
        action schema conn
      )
      `finally` do
        void $ execute_ conn "SET search_path TO public"
        void $ execute_ conn $ sql $ "DROP SCHEMA " <> schema <> " CASCADE"

assertDedicatedDatabase :: DbPool -> IO ()
assertDedicatedDatabase pool = withDb pool $ \conn -> do
  names <- query_ conn "SELECT current_database()" :: IO [Only Text]
  case names of
    [Only name]
      | "critical_path" `T.isInfixOf` T.toLower name -> pure ()
    _ -> fail "Insights integration tests require a dedicated critical_path PostgreSQL database"

prepareDatabase :: DbPool -> IO ()
prepareDatabase pool = withDb pool $ \conn -> do
  ensureTestnetFaucetSchema conn
  ensurePerpsHistorySchema conn
  -- Install all tables using the historical rule first, then add the new
  -- versioned row. Registration metadata is disabled in this disposable clone
  -- so the fixture remains runnable after the real registration deadline.
  ensureInsightsSchema
    conn july2026Competition fixtureChain fixtureRouter fixtureAssets fixtureClearinghouse fixtureLens fixtureManifest
  cleanupRows conn
  ensureInsightsSchema
    conn july2026Competition fixtureChain fixtureRouter fixtureAssets fixtureClearinghouse fixtureLens fixtureManifest
  ensureInsightsSchema
    conn testSeptemberRules fixtureChain fixtureRouter fixtureAssets fixtureClearinghouse fixtureLens fixtureManifest
  setPerpsIndexerState
    conn fixtureChain (indexerName LegacyV1) fixtureRouter 1 cursorBlock (Just cursorHash)
  setPerpsIndexerState
    conn fixtureChain (indexerName BoundedV2) fixtureRouter 1 cursorBlock (Just cursorHash)

cleanupDatabase :: DbPool -> IO ()
cleanupDatabase pool = withDb pool cleanupRows

cleanupRows :: Connection -> IO ()
cleanupRows conn = do
  void $ execute conn "DELETE FROM perps_events WHERE chain_id = ? AND release_router = ?" (fixtureChain, fixtureRouter)
  void $ execute conn "DELETE FROM perps_orders WHERE chain_id = ? AND order_router = ?" (fixtureChain, fixtureRouter)
  void $ execute conn
    "DELETE FROM insights_competitions WHERE slug IN (?, ?)"
    (crSlug july2026Competition, competitionSlug)
  void $ execute conn
    "DELETE FROM perps_account_activity WHERE chain_id = ? AND release_router = ?"
    (fixtureChain, fixtureRouter)
  void $ execute conn
    "DELETE FROM perps_asset_transfers WHERE chain_id = ? AND release_router = ?"
    (fixtureChain, fixtureRouter)
  void $ execute conn
    "DELETE FROM testnet_faucet_claims WHERE LOWER(token_address)=LOWER(?)"
    (Only fixtureAssets)
  void $ execute conn
    "DELETE FROM perps_indexer_state WHERE chain_id = ? AND release_router = ?"
    (fixtureChain, fixtureRouter)
  void $ execute_ conn
    "DO $$ BEGIN \
    \IF to_regclass('insights_divisions_links') IS NOT NULL THEN DELETE FROM insights_divisions_links; END IF; \
    \IF to_regclass('divisions_publications') IS NOT NULL THEN DELETE FROM divisions_publications; END IF; \
    \IF to_regclass('divisions_publication_corrections') IS NOT NULL THEN DELETE FROM divisions_publication_corrections; END IF; \
    \IF to_regclass('divisions_account_migrations') IS NOT NULL THEN DELETE FROM divisions_account_migrations; END IF; \
    \IF to_regclass('divisions_weeks') IS NOT NULL THEN DELETE FROM divisions_weeks; END IF; \
    \IF to_regclass('divisions_live_snapshots') IS NOT NULL THEN DELETE FROM divisions_live_snapshots; END IF; \
    \IF to_regclass('divisions_deposit_payers') IS NOT NULL THEN DELETE FROM divisions_deposit_payers; END IF; \
    \END $$"

insertParticipant :: Connection -> Text -> Text -> IO ()
insertParticipant conn wallet reference =
  insertParticipantFor conn competitionSlug wallet reference

insertParticipantFor :: Connection -> Text -> Text -> Text -> IO ()
insertParticipantFor conn slug wallet reference =
  void $ execute conn
    "INSERT INTO insights_competition_participants\
    \ (competition_slug, wallet, trader_reference, alias) VALUES (?, ?, ?, ?)"
    (slug, wallet, reference, Just reference)

seedOfficialAllocation :: Connection -> Text -> Integer -> Integer -> Text -> IO ()
seedOfficialAllocation conn wallet mintBlock depositBlock suffix = do
  let faucetTx = hashText $ "fa" <> suffix
  void $ execute conn
    "INSERT INTO testnet_faucet_claims\
    \ (address, amount, token_address, tx_hash, mint_block_number, status)\
    \ VALUES (?, ?, ?, ?, ?, 'success')"
    (wallet, bankroll, fixtureAssets, faucetTx, mintBlock)
  insertMintTransfer conn wallet mintBlock suffix
  insertDeposit
    conn wallet depositBlock 1 (Just fixtureClearinghouse) (Just fixtureAssets) bankroll suffix

-- Frozen pre-change SQL validates exact equivalence for all funding fixtures.
refreshAndCompareIntegrity :: Connection -> Text -> IO ()
refreshAndCompareIntegrity conn slug = do
  baseline <- Query <$> BS.readFile "test/fixtures/insights-funding-integrity-baseline.sql"
  refreshCompetitionIntegrityFlags conn slug
  let readFlags = query conn "SELECT wallet,integrity_flags FROM insights_competition_participants WHERE competition_slug=? ORDER BY wallet" (Only slug) :: IO [(Text, Value)]
  optimized <- readFlags
  void $ execute conn baseline (Only slug)
  readFlags `shouldReturn` optimized

insertMintTransfer :: Connection -> Text -> Integer -> Text -> IO ()
insertMintTransfer conn wallet mintBlock suffix =
  insertPerpsAssetTransfer
    conn fixtureChain fixtureRouter fixtureAssets zeroAddress wallet bankroll (hashText $ "fa" <> suffix) mintBlock
    (hashText $ "mint" <> suffix) 0 0 (eventTimestamp mintBlock)

insertDeposit
  :: Connection
  -> Text
  -> Integer
  -> Integer
  -> Maybe Text
  -> Maybe Text
  -> Integer
  -> Text
  -> IO ()
insertDeposit conn wallet blockNumber logIndex emitter asset amount suffix =
  let txHash = hashText $ "tx" <> suffix
      blockHash = hashText $ "bl" <> suffix
   in do
    case (emitter, asset) of
      (Just emitterAddress, Just assetAddress)
        | T.toLower emitterAddress == T.toLower fixtureClearinghouse
        , T.toLower assetAddress == T.toLower fixtureAssets ->
            insertPerpsAssetTransfer conn fixtureChain fixtureRouter fixtureAssets wallet fixtureClearinghouse amount
              txHash blockNumber blockHash 0 (max 0 $ logIndex - 1) (eventTimestamp blockNumber)
      _ -> pure ()
    insertPerpsActivity
      conn fixtureChain fixtureRouter (maybe wrongEmitter id emitter) ("insights:" <> suffix)
      wallet "Deposit" Nothing Nothing Nothing Nothing Nothing (Just amount) Nothing
      txHash blockNumber blockHash 0 logIndex
      (eventTimestamp blockNumber) (maybe (object []) (\value -> object ["asset" .= value]) asset)

insertTransfer :: Connection -> Text -> Text -> Integer -> Integer -> Integer -> Text -> IO ()
insertTransfer conn fromAddress toAddress amount blockNumber logIndex suffix =
  insertPerpsAssetTransfer conn fixtureChain fixtureRouter fixtureAssets fromAddress toAddress amount
    (hashText $ "tx" <> suffix) blockNumber (hashText $ "bl" <> suffix) 0 logIndex (eventTimestamp blockNumber)

insertTrade :: Connection -> Text -> Integer -> Integer -> IO ()
insertTrade conn wallet blockNumber logIndex =
  insertPerpsActivity
    conn fixtureChain fixtureRouter fixtureRouter "insights:trade-b" wallet "Open"
    Nothing Nothing (Just 1) (Just 100_000_000) (Just 1_000_000_000_000_000_000) Nothing Nothing
    (hashText "tx-trade") blockNumber (hashText "bl-trade") 0 logIndex
    (eventTimestamp blockNumber) (object [])

snapshot
  :: Text
  -> SnapshotKind
  -> Integer
  -> Text
  -> Integer
  -> Integer
  -> AccountSnapshotInput
snapshot wallet kind blockNumber blockHash timestamp value =
  AccountSnapshotInput
    { asiCompetitionSlug = competitionSlug
    , asiWallet = wallet
    , asiKind = kind
    , asiChainId = fixtureChain
    , asiReleaseRouter = fixtureRouter
    , asiAccountLensAddress = fixtureLens
    , asiBlockNumber = blockNumber
    , asiBlockHash = blockHash
    , asiTimestamp = timestamp
    , asiEquity = EquitySnapshot False 0 value 0
    , asiRawData = object
        [ "pendingOrderCount" .= ("0" :: Text)
        , "accountValuationVersion" .= ("full-account-v2" :: Text)
        ]
    }

requireCompetition :: Connection -> Text -> IO CompetitionRow
requireCompetition conn slug = do
  row <- getCurrentCompetition conn slug
  maybe (fail $ "missing competition " <> T.unpack slug) pure row

requireWallet :: Text -> [LeaderboardRow] -> IO LeaderboardRow
requireWallet wallet rows =
  maybe (fail $ "missing leaderboard wallet " <> T.unpack wallet) pure $
    find ((== wallet) . ilrWallet) rows

requireWalletUnsafe :: Text -> [LeaderboardRow] -> LeaderboardRow
requireWalletUnsafe wallet rows =
  case find ((== wallet) . ilrWallet) rows of
    Just row -> row
    Nothing -> error $ "missing leaderboard wallet " <> T.unpack wallet

testSeptemberRules :: CompetitionRules
testSeptemberRules =
  september2026Competition
    { crRegistrationClosesAt = Nothing
    , crMinimumXAccountAgeDays = Nothing
    , crTargetXHandle = Nothing
    }

prelaunchAgeMigrationRules :: UTCTime -> CompetitionRules
prelaunchAgeMigrationRules now =
  september2026Competition
    { crStartAt = addUTCTime 86_400 now
    , crNewRiskCutoffAt = addUTCTime 172_800 now
    , crScoreCutoffAt = addUTCTime 172_800 now
    , crResultsAt = addUTCTime 259_200 now
    , crPaymentDeadlineAt = addUTCTime 604_800 now
    , crRegistrationClosesAt = Just $ addUTCTime 3_600 now
    }

fixtureManifest :: CompetitionReleaseManifest
fixtureManifest =
  CompetitionReleaseManifest
    { crmReleaseId = competitionSlug
    , crmChainId = fixtureChain
    , crmSettlementToken = fixtureAssets
    , crmOrderRouter = fixtureRouter
    , crmMarginClearinghouse = fixtureClearinghouse
    , crmAccountLens = fixtureLens
    , crmCfdEngine = "0xd100000000000000000000000000000000000001"
    , crmCfdEngineLens = "0xd200000000000000000000000000000000000002"
    , crmSettlementSidecar = "0xd300000000000000000000000000000000000003"
    , crmPletherOracle = "0xd400000000000000000000000000000000000004"
    , crmIndexerStartBlock = 1
    }

competitionSlug, fixtureRouter, fixtureAssets, fixtureClearinghouse, fixtureLens :: Text
competitionSlug = crSlug testSeptemberRules
fixtureRouter = "0xa100000000000000000000000000000000000001"
fixtureAssets = "0xa200000000000000000000000000000000000002"
fixtureClearinghouse = "0xa300000000000000000000000000000000000003"
fixtureLens = "0xa400000000000000000000000000000000000004"

walletA, walletB, walletC, wrongAsset, wrongEmitter, attacker, zeroAddress :: Text
walletA = "0xb100000000000000000000000000000000000001"
walletB = "0xb200000000000000000000000000000000000002"
walletC = "0xb300000000000000000000000000000000000003"
wrongAsset = "0xc100000000000000000000000000000000000001"
wrongEmitter = "0xc200000000000000000000000000000000000002"
attacker = "0xc300000000000000000000000000000000000003"
zeroAddress = "0x0000000000000000000000000000000000000000"

fixtureChain, baselineBlock, startBlock, liveBlock, finalBlock, cursorBlock :: Integer
fixtureChain = 421_614
baselineBlock = 100
startBlock = 101
liveBlock = 110
finalBlock = 120
cursorBlock = 200

baselineHash, startHash, liveHash, finalHash, cursorHash :: Text
baselineHash = hashText "baseline"
startHash = hashText "start"
liveHash = hashText "live"
finalHash = hashText "final"
cursorHash = hashText "cursor"

bankroll, gain, loss, assetScale :: Integer
assetScale = 1_000_000
bankroll = 100_000 * assetScale
gain = 5_000 * assetScale
loss = 1_000 * assetScale

startTimestamp, baselineTimestamp, liveTimestamp, finalTimestamp :: Integer
startTimestamp = round $ utcTimeToPOSIXSeconds $ crStartAt testSeptemberRules
baselineTimestamp = startTimestamp - 1
liveTimestamp = startTimestamp + 1_000
finalTimestamp = round (utcTimeToPOSIXSeconds $ crScoreCutoffAt testSeptemberRules) - 1

eventTimestamp :: Integer -> Integer
eventTimestamp blockNumber
  | blockNumber <= baselineBlock = baselineTimestamp - (baselineBlock - blockNumber)
  | otherwise = startTimestamp + (blockNumber - startBlock)

hashText :: Text -> Text
hashText seed =
  let encoded = TextEncoding.decodeUtf8 $ Base16.encode $ TextEncoding.encodeUtf8 seed
   in "0x" <> T.take 64 (encoded <> T.replicate 64 "0")

-- Opt-in isolated benchmark: INSIGHTS_INTEGRITY_BENCHMARK=1, never a live URL.
runIntegrityBenchmark :: Text -> IO ()
runIntegrityBenchmark databaseUrl = bracket (newDbPool databaseUrl) destroyDbPool $ \pool -> do
  assertDedicatedDatabase pool
  -- Retain this explicitly isolated fixture for repeatable plan/timing analysis.
  -- A failed timing assertion must not force another multi-million-row reload.
  reuse <- withDb pool $ \conn -> do
    tables <- query_ conn "SELECT to_regclass('insights_account_snapshots') IS NOT NULL" :: IO [Only Bool]
    if tables /= [Only True] then pure False else do
      rows <- query conn "SELECT COUNT(*)>2000000 AND (SELECT COUNT(*) FROM insights_competition_participants)=2702 FROM insights_account_snapshots WHERE competition_slug=?" (Only competitionSlug) :: IO [Only Bool]
      pure $ rows == [Only True]
  unless reuse $ prepareDatabase pool
  withDb pool $ \conn -> do
    void $ execute_ conn "ALTER TABLE insights_account_snapshots ALTER CONSTRAINT insights_account_snapshots_competition_slug_fkey DEFERRABLE INITIALLY IMMEDIATE"
    indexRows <- query_ conn "SELECT COUNT(*) FROM pg_index i JOIN pg_class c ON c.oid=i.indexrelid WHERE c.relname IN ('idx_insights_transfers_normalized_inbound','idx_insights_transfers_normalized_outbound','idx_insights_transfers_normalized_transaction') AND i.indisvalid" :: IO [Only Int]
    unless (indexRows == [Only 3]) $ do
      indexes <- readFile "config/migrations/insights-integrity-indexes-v2.sql"
      forM_ (filter (not . all isSpace) $ splitSqlStatements indexes) $ \statement -> void $ execute_ conn (fromString statement)
    unless reuse $ do
      insertParticipant conn walletA "benchmark-template"
      setCompetitionBoundaryBlocks conn competitionSlug (Just (startBlock,startHash,baselineHash)) Nothing
      seedOfficialAllocation conn walletA 80 90 "benchmark"
      publishAccountSnapshotBatch conn [snapshot walletA SnapshotStart baselineBlock baselineHash baselineTimestamp bankroll]
      void $ execute_ conn "CREATE TEMP TABLE benchmark_wallets AS SELECT i,'0x'||lpad(to_hex(i),40,'0') AS wallet FROM generate_series(1,2700) i"
      void $ execute conn "INSERT INTO insights_competition_participants (competition_slug,wallet,trader_reference) SELECT ?,wallet,'benchmark-'||i FROM benchmark_wallets" (Only competitionSlug)
      void $ execute conn "INSERT INTO testnet_faucet_claims SELECT r.* FROM testnet_faucet_claims t CROSS JOIN benchmark_wallets p CROSS JOIN LATERAL jsonb_populate_record(NULL::testnet_faucet_claims,to_jsonb(t)||jsonb_build_object('address',p.wallet,'tx_hash','0x'||lpad(to_hex(p.i*100),64,'0'))) r WHERE t.address=? AND t.token_address=?" (walletA,fixtureAssets)
      void $ execute conn "INSERT INTO perps_asset_transfers SELECT r.* FROM (SELECT * FROM perps_asset_transfers WHERE release_router=? ORDER BY block_number LIMIT 1) t CROSS JOIN benchmark_wallets p CROSS JOIN generate_series(0,33) j CROSS JOIN LATERAL jsonb_populate_record(NULL::perps_asset_transfers,to_jsonb(t)||jsonb_build_object('tx_hash','0x'||lpad(to_hex(p.i*100+j),64,'0'),'from_address',CASE WHEN j=0 THEN ? ELSE p.wallet END,'to_address',CASE WHEN j=0 THEN p.wallet ELSE ? END,'block_number',CASE WHEN j=0 THEN 80 ELSE 90+j END,'log_index',0,'amount',CASE WHEN j<2 THEN ? ELSE 1 END)) r" (fixtureRouter,zeroAddress,fixtureClearinghouse,bankroll)
      void $ execute conn "INSERT INTO perps_account_activity SELECT r.* FROM (SELECT * FROM perps_account_activity WHERE release_router=? LIMIT 1) t CROSS JOIN benchmark_wallets p CROSS JOIN generate_series(1,60) j CROSS JOIN LATERAL jsonb_populate_record(NULL::perps_account_activity,to_jsonb(t)||jsonb_build_object('id',nextval('perps_account_activity_id_seq'),'event_key','benchmark-'||p.i||'-'||j,'account',p.wallet,'activity_type',CASE WHEN j%3=0 THEN 'Open' WHEN j%3=1 THEN 'Deposit' ELSE 'Withdraw' END,'tx_hash','0x'||lpad(to_hex(p.i*100+j),64,'0'),'block_number',90+j,'log_index',1,'amount_assets',CASE WHEN j=1 THEN ? ELSE 1 END,'size_delta',1)) r" (fixtureRouter,bankroll)
      wallets <- query_ conn "SELECT wallet FROM benchmark_wallets ORDER BY wallet" :: IO [Only Text]
      registrationWallet <- RegistrationBenchmark.prepareRegistrationBenchmark conn competitionSlug (crRulesVersion testSeptemberRules)
      let allWallets = walletA : registrationWallet : [w | Only w <- wallets]
      publishAccountSnapshotBatch conn [snapshot w SnapshotStart baselineBlock baselineHash baselineTimestamp bankroll | w <- allWallets]
      -- Retained history has the production index shape and many batches per wallet.
      void $ execute conn "INSERT INTO insights_account_snapshots (competition_slug,wallet,snapshot_kind,chain_id,release_router,block_number,block_hash,timestamp,has_open_position,signed_net_equity_assets,terminal_reachable_assets,trader_claims_assets,raw_data) SELECT s.competition_slug,s.wallet,'live',s.chain_id,s.release_router,1000+j,s.block_hash,s.timestamp,s.has_open_position,s.signed_net_equity_assets,s.terminal_reachable_assets,s.trader_claims_assets,s.raw_data FROM insights_account_snapshots s CROSS JOIN generate_series(1,750) j WHERE s.competition_slug=? AND s.snapshot_kind='start'" (Only competitionSlug)
    -- Match canonical transfer provenance for the generated deposits/withdrawals,
    -- so the benchmark exercises allocation and funding windows for every wallet.
    void $ execute conn "UPDATE perps_asset_transfers SET block_hash=?,from_address=CASE WHEN (block_number-90)%3=2 THEN ? ELSE CASE WHEN from_address=? THEN to_address ELSE from_address END END,to_address=CASE WHEN (block_number-90)%3=2 THEN CASE WHEN from_address=? THEN to_address ELSE from_address END ELSE ? END WHERE release_router=? AND block_number BETWEEN 91 AND 123" (hashText "blbenchmark",fixtureClearinghouse,fixtureClearinghouse,fixtureClearinghouse,fixtureClearinghouse,fixtureRouter)
    wallets <- query conn "SELECT wallet FROM insights_competition_participants WHERE competition_slug=? ORDER BY wallet" (Only competitionSlug) :: IO [Only Text]
    let allWallets = [w | Only w <- wallets]
    void $ execute conn "DELETE FROM insights_registration_applications WHERE competition_slug=? AND status='in_progress'" (Only competitionSlug)
    void $ execute conn "UPDATE insights_competitions SET registration_close_timestamp=EXTRACT(EPOCH FROM NOW())::bigint+3600 WHERE slug=?" (Only competitionSlug)
    void $ execute conn "UPDATE insights_registration_sessions s SET expires_at=NOW()+INTERVAL '1 hour' FROM insights_registration_applications a WHERE a.registration_id=s.application_id AND a.competition_slug=?" (Only competitionSlug)
    void $ execute conn "UPDATE insights_competition_participants SET integrity_flags='[\"benchmark_pending\"]' WHERE competition_slug=?" (Only competitionSlug)
    void $ execute_ conn "SET lock_timeout=0; SET statement_timeout='10min'; SET jit=off; ANALYZE insights_account_snapshots; ANALYZE insights_competition_participants; ANALYZE perps_account_activity; ANALYZE perps_asset_transfers; ANALYZE testnet_faucet_claims"
    plan <- query conn ("EXPLAIN (ANALYZE, BUFFERS, FORMAT JSON) " <> integrityCalculationSql) (Only competitionSlug) :: IO [Only Value]
    LBS.writeFile "/tmp/insights-integrity-benchmark-plan.json" (encode [v | Only v <- plan])
    previousBlocks <- query conn "SELECT COALESCE(MAX(block_number),?) FROM insights_snapshot_batches WHERE competition_slug=? AND snapshot_kind='live'" (liveBlock,competitionSlug) :: IO [Only Integer]
    let benchmarkBaseBlock = case previousBlocks of [Only block] -> block; _ -> liveBlock
    void $ execute conn "UPDATE perps_indexer_state SET last_indexed_block=GREATEST(last_indexed_block,?) WHERE release_router=?" (benchmarkBaseBlock+60,fixtureRouter)
    registrationTimings <- newIORef ([] :: [Double])
    samples <- forM [1..60 :: Int] $ \cycleNumber -> do
      calculated <- newEmptyMVar
      void $ forkIO $ do
        outcome <- try @SomeException $ do
          a <- getMonotonicTimeNSec
          stageCompetitionIntegrity conn competitionSlug
          b <- getMonotonicTimeNSec
          pure (a,b)
        putMVar calculated outcome
      registrationOutcome <- try @SomeException $ forM_ [1..20 :: Int] $ \attempt -> withDb pool $ \registrationConn -> do
        began <- getMonotonicTimeNSec
        RegistrationBenchmark.registrationBenchmarkRoundtrip registrationConn competitionSlug (crRulesVersion testSeptemberRules) (cycleNumber*100+attempt)
        ended <- getMonotonicTimeNSec
        modifyIORef' registrationTimings (fromIntegral (ended-began)/1_000_000 :)
        threadDelay 5000
      -- Always join the calculation before returning its leased connection,
      -- including a failing registration assertion.
      calculationOutcome <- takeMVar calculated
      either throwIO pure registrationOutcome
      (a,b) <- either throwIO pure calculationOutcome
      publicationStarted <- getMonotonicTimeNSec
      publishStagedCompetitionIntegrity conn competitionSlug 120 `shouldReturn` True
      c <- getMonotonicTimeNSec
      snapshotLockMs <- publishAccountSnapshotBatchMeasured conn [snapshot w SnapshotLive (benchmarkBaseBlock+fromIntegral cycleNumber) liveHash liveTimestamp bankroll | w <- allWallets]
      let ms x y = fromIntegral (y-x) / 1_000_000 :: Double
          values = (ms a b,ms publicationStarted c,snapshotLockMs)
      putStrLn $ "integrity_benchmark " <> show cycleNumber <> " " <> show values
      pure values
    registrationSamples <- readIORef registrationTimings
    let registrationP95 = sort registrationSamples !! (ceiling (0.95 * fromIntegral (length registrationSamples) :: Double)-1)
    putStrLn $ "registration_benchmark_p95 " <> show registrationP95
    registrationP95 `shouldSatisfy` (<250)
    let percentile xs = sort xs !! (ceiling (0.95 * fromIntegral (length xs) :: Double)-1)
        calc = [a | (a,_,_) <- samples]
        publish = [b | (_,b,_) <- samples]
        snapshots = [c | (_,_,c) <- samples]
    putStrLn $ "integrity_benchmark_p95 " <> show (percentile calc,percentile publish,percentile snapshots)
    percentile calc `shouldSatisfy` (<5000)
    percentile publish `shouldSatisfy` (<250)
    maximum publish `shouldSatisfy` (<1000)
    percentile snapshots `shouldSatisfy` (<250)
    maximum snapshots `shouldSatisfy` (<1000)
  where
    splitSqlStatements [] = []
    splitSqlStatements value = let (statement,rest)=break (==';') value in statement : splitSqlStatements (drop 1 rest)

intHex :: Integer -> Text
intHex 0 = "0"
intHex n = T.pack (go n "")
  where
    digits = "0123456789abcdef"
    go 0 acc = acc
    go v acc = go (v `div` 16) ((digits !! fromInteger (v `mod` 16)) : acc)

mockAggregate3 :: (Text -> BS.ByteString -> (Bool, BS.ByteString)) -> BS.ByteString -> BS.ByteString
mockAggregate3 dispatch bytes
  | BS.length bytes < 68 = BS.empty
  | otherwise =
      let arrLen = fromInteger (decodeUint256 (BS.take 32 (BS.drop 36 bytes))) :: Int
          arrStart = 68
          subcall i =
            let relOff = fromInteger (decodeUint256 (BS.take 32 (BS.drop (arrStart + 32 * i) bytes))) :: Int
                structStart = arrStart + relOff
                target = T.toLower (decodeAddress (BS.take 32 (BS.drop structStart bytes)))
                cdLen = fromInteger (decodeUint256 (BS.take 32 (BS.drop (structStart + 96) bytes))) :: Int
                cd = BS.take cdLen (BS.drop (structStart + 128) bytes)
             in dispatch target cd
          results = map subcall [0 .. arrLen - 1]
          encodeRes (ok, dat) =
            let pad = (32 - (BS.length dat `mod` 32)) `mod` 32
             in encodeBool ok <> encodeUint256 64 <> encodeUint256 (fromIntegral (BS.length dat)) <> dat <> BS.replicate pad 0
          encoded = map encodeRes results
          headerSize = 32 * length encoded
          offsets =
            case encoded of
              [] -> []
              _ -> scanl (+) (fromIntegral headerSize) (init (map (fromIntegral . BS.length) encoded))
       in encodeUint256 32 <> encodeUint256 (fromIntegral (length encoded)) <> mconcat (map encodeUint256 offsets) <> mconcat encoded
