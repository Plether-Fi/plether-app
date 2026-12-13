module Plether.Handlers.Insights
  ( getCurrentCompetitionResponse
  , getCompetitionLeaderboardResponse
  , getCompetitionWalletResponse
  , getInsightsDataStatusResponse
  , getDivisionsTradersResponse
  , getDivisionsCurrentResponse
  , getDivisionsHistoryResponse
  , getDivisionsLiveResponse
  , getDivisionsLiveSummaryResponse
  , getDivisionsStatsResponse
  , competitionRowToJson
  , leaderboardRowToJson
  , prizeEligibleAfterIntegrityReview
  , walletRowToJson
  , activityRowToJson
  ) where

import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Either (isRight)
import Data.Maybe (catMaybes)
import Data.Int (Int64)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (defaultTimeLocale, formatTime)
import Data.Time.Clock.POSIX (getPOSIXTime, posixSecondsToUTCTime)
import Database.PostgreSQL.Simple (Connection, Only (..), query, query_)
import Database.PostgreSQL.Simple.Transaction
  ( IsolationLevel (RepeatableRead)
  , ReadWriteMode (ReadOnly)
  , TransactionMode (..)
  , withTransactionMode
  )
import Plether.Cache
  ( SingleFlightCache
  , newConcurrentRefreshingSingleFlightCache
  , newRefreshingSingleFlightCache
  , runSingleFlightCache
  )
import Plether.Config (Config (..))
import System.IO.Unsafe (unsafePerformIO)
import Plether.Database (DbPool, withDb)
import Plether.Database.Insights
  ( CompetitionRow (..)
  , InsightsActivityRow (..)
  , InsightsDataStatusRow (..)
  , LeaderboardRow (..)
  , getCompetitionBySlug
  , getCompetitionLeaderboard
  , getCompetitionWallet
  , getCompetitionWalletActivity
  , getCurrentCompetition
  , getInsightsDataStatus
  )
import Plether.Database.Schema (PerpsIndexerStatusRow (..), getPerpsIndexerStatus)
import Plether.Insights.Divisions (divisionWeekStart, isDivisionsDiscontinuedOnChain, sepoliaFinalWeekStart)
import Plether.Insights.DivisionsLive (divisionsPublicationsQuery)
import Plether.Insights.Competition
  ( CompetitionRegistrationState (..)
  , CompetitionRules (..)
  , ParticipantEligibility (..)
  , PrizeAllocation (..)
  , competitionRulesForSlug
  , competitionRegistrationState
  , minimumProfitAssets
  , participantEligibilityFromText
  , prizeAllocation
  )
import Plether.Insights.Registration.Config (RegistrationConfig)
import Plether.Types (ApiError, ApiResponse, mkResponse)
import qualified Plether.Types.Error as E
import Plether.Utils.Address (isValidAddress)

{-# NOINLINE currentCompetitionCache #-}
currentCompetitionCache :: SingleFlightCache () (Either ApiError (ApiResponse Value))
currentCompetitionCache =
  unsafePerformIO (newRefreshingSingleFlightCache 1 (60 * 1000000000) (600 * 1000000000))

{-# NOINLINE competitionLeaderboardCache #-}
competitionLeaderboardCache :: SingleFlightCache (Text, Maybe Text, Int, Int) (Either ApiError (ApiResponse Value))
competitionLeaderboardCache =
  unsafePerformIO (newConcurrentRefreshingSingleFlightCache 128 (20 * 1000000000) (300 * 1000000000))

{-# NOINLINE insightsStatusCache #-}
insightsStatusCache :: SingleFlightCache () (Either ApiError (ApiResponse Value))
insightsStatusCache =
  unsafePerformIO (newRefreshingSingleFlightCache 1 (15 * 1000000000) (300 * 1000000000))

{-# NOINLINE divisionsTradersCache #-}
divisionsTradersCache :: SingleFlightCache () (Either ApiError (ApiResponse Value))
divisionsTradersCache =
  unsafePerformIO (newRefreshingSingleFlightCache 1 (30 * 1000000000) (300 * 1000000000))

{-# NOINLINE divisionsCurrentCache #-}
divisionsCurrentCache :: SingleFlightCache () (Either ApiError (ApiResponse Value))
divisionsCurrentCache =
  unsafePerformIO (newRefreshingSingleFlightCache 1 (60 * 1000000000) (600 * 1000000000))

{-# NOINLINE divisionsHistoryCache #-}
divisionsHistoryCache :: SingleFlightCache (Maybe Int) (Either ApiError (ApiResponse Value))
divisionsHistoryCache =
  unsafePerformIO (newConcurrentRefreshingSingleFlightCache 64 (60 * 1000000000) (600 * 1000000000))

{-# NOINLINE divisionsStatsCache #-}
divisionsStatsCache :: SingleFlightCache () (Either ApiError (ApiResponse Value))
divisionsStatsCache =
  unsafePerformIO (newRefreshingSingleFlightCache 1 (30 * 1000000000) (300 * 1000000000))

{-# NOINLINE divisionsLiveCache #-}
divisionsLiveCache :: SingleFlightCache () (Either ApiError (ApiResponse Value))
divisionsLiveCache =
  unsafePerformIO (newRefreshingSingleFlightCache 1 (15 * 1000000000) (300 * 1000000000))

{-# NOINLINE divisionsLiveSummaryCache #-}
divisionsLiveSummaryCache :: SingleFlightCache () (Either ApiError (ApiResponse Value))
divisionsLiveSummaryCache =
  unsafePerformIO (newRefreshingSingleFlightCache 1 (15 * 1000000000) (300 * 1000000000))

getCurrentCompetitionResponse
  :: DbPool
  -> Config
  -> IO (Either ApiError (ApiResponse Value))
getCurrentCompetitionResponse pool cfg =
  snd <$> runSingleFlightCache currentCompetitionCache () isRight (computeCurrentCompetitionResponse pool cfg)

computeCurrentCompetitionResponse
  :: DbPool
  -> Config
  -> IO (Either ApiError (ApiResponse Value))
computeCurrentCompetitionResponse pool cfg = do
  now <- floor <$> getPOSIXTime
  competition <- withDb pool $ \conn ->
    getCurrentCompetition conn (crSlug $ cfgInsightsCompetitionRules cfg)
  pure $ case competition of
    Nothing -> Left $ E.internalError "Insights competition metadata has not been initialized"
    Just row ->
      Right $
        mkResponse (maybe 0 id $ icrScoreCutoffBlock row) (cfgPerpsChainId cfg) $
          object
            [ "competition" .= competitionRowToJson now (cfgRegistrationConfig cfg) row
            , "generatedAt" .= isoTimestamp now
            , "scoringVersion" .= icrScoringVersion row
            , "provisional" .= not (icrFinalized row)
            ]

getCompetitionLeaderboardResponse
  :: DbPool
  -> Config
  -> Text
  -> Maybe Text
  -> Int
  -> Int
  -> IO (Either ApiError (ApiResponse Value))
getCompetitionLeaderboardResponse pool cfg slug search requestedLimit requestedOffset =
  let pageLimit = clampLimit requestedLimit
      pageOffset = max 0 requestedOffset
      normalizedSearch = fmap (T.toLower . T.strip) search
   in snd
        <$> runSingleFlightCache
          competitionLeaderboardCache
          (slug, normalizedSearch, pageLimit, pageOffset)
          isRight
          (computeCompetitionLeaderboardResponse pool cfg slug search pageLimit pageOffset)

computeCompetitionLeaderboardResponse
  :: DbPool
  -> Config
  -> Text
  -> Maybe Text
  -> Int
  -> Int
  -> IO (Either ApiError (ApiResponse Value))
computeCompetitionLeaderboardResponse pool cfg slug search pageLimit pageOffset = do
  now <- floor <$> getPOSIXTime
  result <- withDb pool $ \conn -> withInsightsReadSnapshot conn $ do
    competition <- getCompetitionBySlug conn slug
    rows <- case competition of
      Nothing -> pure []
      Just _ -> getCompetitionLeaderboard conn slug search (pageLimit + 1) pageOffset
    pure (competition, rows)
  pure $ case result of
    (Nothing, _) -> Left $ E.notFound $ "Unknown Insights competition: " <> slug
    (Just competition, rows) ->
      let visibleRows = take pageLimit rows
          nextCursor
            | length rows > pageLimit = Just $ T.pack $ show $ pageOffset + pageLimit
            | otherwise = Nothing
          latestBlock = maximum $ maybe 0 id (icrStartBlock competition) : map (maybe 0 id . ilrLatestSnapshotBlock) visibleRows
       in Right $
            mkResponse latestBlock (cfgPerpsChainId cfg) $
              object
                [ "competition" .= competitionRowToJson now (cfgRegistrationConfig cfg) competition
                , "standings" .= map (leaderboardRowToJson competition) visibleRows
                , "nextCursor" .= nextCursor
                , "generatedAt" .= isoTimestamp now
                , "scoringVersion" .= icrScoringVersion competition
                , "provisional" .= not (icrFinalized competition)
                ]

getCompetitionWalletResponse
  :: DbPool
  -> Config
  -> Text
  -> Text
  -> Int
  -> IO (Either ApiError (ApiResponse Value))
getCompetitionWalletResponse pool cfg slug wallet requestedActivityLimit
  | not $ isValidAddress wallet = pure $ Left $ E.invalidAddress wallet
  | otherwise = do
      now <- floor <$> getPOSIXTime
      result <- withDb pool $ \conn -> withInsightsReadSnapshot conn $ do
        competition <- getCompetitionBySlug conn slug
        walletRow <- getCompetitionWallet conn slug wallet
        -- Final standings are immutable.  Do not pair that frozen summary with
        -- reorg-replayable activity rows; callers receive an explicit marker
        -- instead of a temporarily inconsistent history.
        activity <- case competition of
          Just row | icrFinalized row -> pure []
          _ -> getCompetitionWalletActivity conn slug wallet (clampActivityLimit requestedActivityLimit)
        pure (competition, walletRow, activity)
      pure $ case result of
        (Nothing, _, _) -> Left $ E.notFound $ "Unknown Insights competition: " <> slug
        (Just _, Nothing, _) -> Left $ E.notFound "This wallet is not registered for the competition"
        (Just competition, Just walletRow, activity) ->
          let latestBlock =
                maybe
                  (maybe 0 id $ icrStartBlock competition)
                  id
                  (ilrLatestSnapshotBlock walletRow)
           in Right $
                mkResponse latestBlock (cfgPerpsChainId cfg) $
                  object
                    [ "competition" .= competitionRowToJson now (cfgRegistrationConfig cfg) competition
                    , "wallet" .= walletRowToJson competition walletRow
                    , "activity" .= map activityRowToJson activity
                    , "activityStatus" .= if icrFinalized competition
                        then ("omitted_after_finalization" :: Text)
                        else "live"
                    , "generatedAt" .= isoTimestamp now
                    , "scoringVersion" .= icrScoringVersion competition
                    , "provisional" .= not (icrFinalized competition)
                    ]

getInsightsDataStatusResponse
  :: DbPool
  -> Config
  -> IO (Either ApiError (ApiResponse Value))
getInsightsDataStatusResponse pool cfg =
  snd <$> runSingleFlightCache insightsStatusCache () isRight (computeInsightsDataStatusResponse pool cfg)

computeInsightsDataStatusResponse
  :: DbPool
  -> Config
  -> IO (Either ApiError (ApiResponse Value))
computeInsightsDataStatusResponse pool cfg = do
  now <- floor <$> getPOSIXTime
  result <- withDb pool $ \conn -> withInsightsReadSnapshot conn $ do
    competition <- getCurrentCompetition conn (crSlug $ cfgInsightsCompetitionRules cfg)
    status <- case competition of
      Nothing -> pure Nothing
      Just row -> getInsightsDataStatus conn (icrSlug row)
    pure (competition, status)
  pure $ case result of
    (Nothing, _) -> Left $ E.internalError "Insights competition metadata has not been initialized"
    (Just _, Nothing) -> Left $ E.internalError "Insights data status is unavailable"
    (Just competition, Just status) ->
      let indexedBlock = maybe 0 id $ idsrIndexerBlock status
       in Right $
            mkResponse indexedBlock (cfgPerpsChainId cfg) $
              object
                [ "competition" .= competitionRowToJson now (cfgRegistrationConfig cfg) competition
                , "status" .= dataStatusRowToJson competition status
                , "generatedAt" .= isoTimestamp now
                , "scoringVersion" .= icrScoringVersion competition
                , "provisional" .= not (icrFinalized competition)
                ]

-- The Divisions roster contains executed trades on the configured current
-- release only. Discord links and September registration are not consulted.
getDivisionsTradersResponse
  :: DbPool
  -> Config
  -> IO (Either ApiError (ApiResponse Value))
getDivisionsTradersResponse pool cfg =
  snd <$> runSingleFlightCache divisionsTradersCache () isRight (computeDivisionsTradersResponse pool cfg)

computeDivisionsTradersResponse
  :: DbPool
  -> Config
  -> IO (Either ApiError (ApiResponse Value))
computeDivisionsTradersResponse pool cfg = do
  now <- floor <$> getPOSIXTime
  (mCursor, traders) <- withDb pool $ \conn -> withInsightsReadSnapshot conn $ do
    bindings <- query conn
      "SELECT release_router FROM divisions_weeks WHERE chain_id=? AND week_start=?"
      (cfgPerpsChainId cfg,divisionWeekStart now) :: IO [Only Text]
    cursor <- case bindings of
      [Only router] -> do
        current <- getPerpsIndexerStatus conn (cfgPerpsChainId cfg) "perps-history-costs-v2:finalized-abi3" router
        case current of
          Just value -> pure $ Just value
          Nothing -> getPerpsIndexerStatus conn (cfgPerpsChainId cfg) "perps-history-costs-v1" router
      _ -> pure Nothing
    rows <- case cursor of
      Just PerpsIndexerStatusRow { pisLastIndexedBlockHash = Just _, pisReleaseRouter = releaseRouter } ->
        query conn
          "SELECT LOWER(a.account), COUNT(*)::BIGINT, MAX(a.timestamp)::BIGINT \
          \FROM perps_account_activity a \
          \WHERE a.chain_id = ? AND a.release_router = ? \
          \AND a.activity_type IN ('Open', 'Close') AND COALESCE(a.size_delta, 0) <> 0 \
          \AND EXISTS (SELECT 1 FROM perps_indexer_state i \
          \  WHERE i.chain_id = a.chain_id AND i.release_router = a.release_router \
          \  AND i.indexer_name IN (('perps-history-costs-v1:' || a.release_router), \
          \    ('perps-history-costs-v2:finalized-abi3:' || a.release_router)) \
          \  AND i.last_indexed_block_hash IS NOT NULL \
          \  AND a.block_number >= COALESCE(i.configured_start_block, 0) \
          \  AND a.block_number <= i.last_indexed_block) \
          \GROUP BY LOWER(a.account) ORDER BY MAX(a.timestamp) DESC, LOWER(a.account) ASC"
          (cfgPerpsChainId cfg, releaseRouter)
      _ -> pure []
    pure (cursor, rows :: [(Text, Int64, Int64)])
  pure $ case mCursor of
    Just PerpsIndexerStatusRow { pisReleaseRouter = releaseRouter, pisLastIndexedBlock = safeBlock, pisLastIndexedBlockHash = Just safeHash } -> Right $ mkResponse safeBlock (cfgPerpsChainId cfg) $
      object
        [ "traders" .=
            [ object
                [ "address" .= address
                , "executedTrades" .= count
                , "lastTradeAt" .= isoTimestamp (fromIntegral lastTrade)
                ]
            | (address, count, lastTrade) <- traders
            ]
        , "releaseRouter" .= releaseRouter
        , "indexedThroughBlock" .= show safeBlock
        , "indexedThroughBlockHash" .= safeHash
        , "generatedAt" .= isoTimestamp now
        ]
    _ -> Left $ E.internalError "Divisions trade indexer has no finalized cursor"

-- Finalized badges have no live-snapshot freshness limit: an awarded tier
-- remains current throughout the following week and across worker restarts.
getDivisionsCurrentResponse :: DbPool -> Config -> IO (Either ApiError (ApiResponse Value))
getDivisionsCurrentResponse pool cfg =
  snd <$> runSingleFlightCache divisionsCurrentCache () isRight (computeDivisionsCurrentResponse pool cfg)

computeDivisionsCurrentResponse :: DbPool -> Config -> IO (Either ApiError (ApiResponse Value))
computeDivisionsCurrentResponse pool cfg = do
  rows <- withDb pool $ \conn -> query conn divisionsPublicationsQuery
    (cfgPerpsChainId cfg, Nothing :: Maybe Int, Nothing :: Maybe Int)
  pure $ case rows :: [(Integer, Text, Maybe Int64, Maybe Int64)] of
    [] -> Right $ mkResponse 0 (cfgPerpsChainId cfg) Null
    (block, encoded, _, _):_ -> case Aeson.decodeStrict' (TE.encodeUtf8 encoded) of
      Nothing -> Left $ E.internalError "Divisions publication is invalid"
      Just (publication :: Value) -> Right $ mkResponse block (cfgPerpsChainId cfg) publication

-- A week selects its pinned contract release. Cursors span the canonical
-- timeline across upgrades; callers cannot choose an alternative result.
getDivisionsHistoryResponse :: DbPool -> Config -> Maybe Int -> IO (Either ApiError (ApiResponse Value))
getDivisionsHistoryResponse pool cfg week =
  snd <$> runSingleFlightCache divisionsHistoryCache week isRight (computeDivisionsHistoryResponse pool cfg week)

computeDivisionsHistoryResponse :: DbPool -> Config -> Maybe Int -> IO (Either ApiError (ApiResponse Value))
computeDivisionsHistoryResponse pool cfg week = do
  rows <- withDb pool $ \conn -> query conn divisionsPublicationsQuery
    (cfgPerpsChainId cfg, week, week)
  pure $ case rows :: [(Integer, Text, Maybe Int64, Maybe Int64)] of
    [] | Just _ <- week -> Left $ E.notFound "This Divisions week has not been published"
    [] -> Right $ mkResponse 0 (cfgPerpsChainId cfg) $ object
      [ "publication" .= Null, "olderCursor" .= Null, "newerCursor" .= Null ]
    (block, encoded, older, newer):_ -> case Aeson.decodeStrict' (TE.encodeUtf8 encoded) of
      Nothing -> Left $ E.internalError "Divisions publication is invalid"
      Just (publication :: Value) -> Right $ mkResponse block (cfgPerpsChainId cfg) $ object
        [ "publication" .= publication
        , "olderCursor" .= fmap show older
        , "newerCursor" .= fmap show newer
        ]

-- Links are inserted only after Discord, wallet ownership and consent are
-- verified. Count those completed registrations independently of trading activity.
getDivisionsStatsResponse :: DbPool -> Config -> IO (Either ApiError (ApiResponse Value))
getDivisionsStatsResponse pool cfg = do
  snd <$> runSingleFlightCache divisionsStatsCache () isRight (do
    counts <- withDb pool $ \conn -> query_ conn
      "SELECT COUNT(*) FROM insights_divisions_links"
    pure $ case counts :: [Only Integer] of
      [Only count] -> Right $ mkResponse 0 (cfgPerpsChainId cfg) $
        object ["registeredWallets" .= count]
      _ -> Left $ E.internalError "Divisions registration count is unavailable")

getDivisionsLiveResponse :: DbPool -> Config -> IO (Either ApiError (ApiResponse Value))
getDivisionsLiveResponse pool cfg = do
  snd <$> runSingleFlightCache divisionsLiveCache () isRight (do
    now <- floor <$> getPOSIXTime
    if isDivisionsDiscontinuedOnChain (cfgPerpsChainId cfg)
      then pure $ Right $ mkResponse 0 (cfgPerpsChainId cfg) $ object
        [ "status" .= ("discontinued" :: Text)
        , "weekStartsAt" .= isoTimestamp sepoliaFinalWeekStart
        , "finalWeekStartsAt" .= isoTimestamp sepoliaFinalWeekStart
        , "migratedTo" .= ("https://insights.plether.com/divisions" :: Text)
        , "generatedAt" .= isoTimestamp now
        ]
      else do
        let weekStart = divisionWeekStart now
        rows <- withDb pool $ \conn -> query conn
          "SELECT s.snapshot_block, s.snapshot_hash, s.snapshot_timestamp, s.wallet_count, \
          \(SELECT COALESCE(jsonb_agg(e.value || jsonb_build_object('discordUsername', l.discord_username) ORDER BY e.ordinality), '[]'::jsonb)::text \
          \ FROM jsonb_array_elements(s.standings) WITH ORDINALITY AS e(value, ordinality) \
          \ LEFT JOIN insights_divisions_links l ON l.trading_account=e.value->>'address'), \
          \EXTRACT(EPOCH FROM s.captured_at)::BIGINT,w.release_router,w.release_version,w.asset_symbol \
          \FROM divisions_live_snapshots s JOIN divisions_weeks w \
          \ON w.chain_id=s.chain_id AND w.week_start=s.week_start AND w.release_router=s.release_router \
          \WHERE s.chain_id=? AND s.week_start=? \
          \AND s.captured_at > NOW() - INTERVAL '5 minutes' \
          \AND EXISTS (SELECT 1 FROM perps_indexer_state i WHERE i.chain_id=s.chain_id \
          \AND i.release_router=s.release_router AND i.indexer_name IN \
          \('perps-history-costs-v1:' || s.release_router, \
          \ 'perps-history-costs-v2:finalized-abi3:' || s.release_router) \
          \AND i.last_indexed_block_hash IS NOT NULL \
          \AND (i.last_indexed_block>s.snapshot_block OR \
          \(i.last_indexed_block=s.snapshot_block AND LOWER(i.last_indexed_block_hash)=LOWER(s.snapshot_hash)))) \
          \LIMIT 1"
          (cfgPerpsChainId cfg, weekStart)
        pure $ case (rows :: [(Integer, Text, Integer, Int, Text, Integer, Text, Text, Text)]) of
          [] -> Right $ mkResponse 0 (cfgPerpsChainId cfg) $ object
            [ "status" .= ("pending" :: Text)
            , "weekStartsAt" .= isoTimestamp weekStart
            , "generatedAt" .= isoTimestamp now
            ]
          (block, blockHash, timestamp, walletCount, encodedStandings, capturedAt, release, version, asset) : _ ->
            case Aeson.decodeStrict' (TE.encodeUtf8 encodedStandings) of
              Nothing -> Left $ E.internalError "Divisions live snapshot is invalid"
              Just (standings :: Value) -> Right $ mkResponse block (cfgPerpsChainId cfg) $ object
                [ "status" .= ("ready" :: Text)
                , "weekStartsAt" .= isoTimestamp weekStart
                , "snapshotAt" .= isoTimestamp timestamp
                , "snapshotBlock" .= show block
                , "snapshotBlockHash" .= blockHash
                , "capturedAt" .= isoTimestamp capturedAt
                , "walletCount" .= walletCount
                , "releaseRouter" .= release
                , "scoringRelease" .= object ["router" .= release,"version" .= version,"assetSymbol" .= asset]
                , "standings" .= standings
                , "provisional" .= True
                ])

-- | Lightweight live Divisions metadata + top-5 standings for global chrome
-- (Header/Footer/useProtocolContext) and the Overview top-leaders table. Avoids
-- unnesting and transferring the full ~1 MB standings JSONB array on every page
-- load.
getDivisionsLiveSummaryResponse :: DbPool -> Config -> IO (Either ApiError (ApiResponse Value))
getDivisionsLiveSummaryResponse pool cfg =
  snd <$> runSingleFlightCache divisionsLiveSummaryCache () isRight (do
    now <- floor <$> getPOSIXTime
    if isDivisionsDiscontinuedOnChain (cfgPerpsChainId cfg)
      then pure $ Right $ mkResponse 0 (cfgPerpsChainId cfg) $ object
        [ "status" .= ("discontinued" :: Text)
        , "weekStartsAt" .= isoTimestamp sepoliaFinalWeekStart
        , "finalWeekStartsAt" .= isoTimestamp sepoliaFinalWeekStart
        , "migratedTo" .= ("https://insights.plether.com/divisions" :: Text)
        , "generatedAt" .= isoTimestamp now
        ]
      else do
        let weekStart = divisionWeekStart now
        rows <- withDb pool $ \conn -> query conn
          "SELECT s.snapshot_block, s.snapshot_hash, s.snapshot_timestamp, s.wallet_count, \
          \(SELECT COALESCE( \
          \  jsonb_agg(picked.elem || jsonb_build_object('discordUsername', l.discord_username) ORDER BY idx), \
          \  '[]'::jsonb \
          \)::text \
          \ FROM generate_series(0, 4) AS idx \
          \ CROSS JOIN LATERAL (SELECT s.standings->idx AS elem) picked \
          \ LEFT JOIN insights_divisions_links l ON l.trading_account = picked.elem->>'address' \
          \ WHERE picked.elem IS NOT NULL), \
          \EXTRACT(EPOCH FROM s.captured_at)::BIGINT, w.release_router, w.release_version, w.asset_symbol \
          \FROM divisions_live_snapshots s JOIN divisions_weeks w \
          \ON w.chain_id = s.chain_id AND w.week_start = s.week_start AND w.release_router = s.release_router \
          \WHERE s.chain_id = ? AND s.week_start = ? \
          \AND s.captured_at > NOW() - INTERVAL '5 minutes' \
          \AND EXISTS (SELECT 1 FROM perps_indexer_state i WHERE i.chain_id = s.chain_id \
          \AND i.release_router = s.release_router AND i.indexer_name IN \
          \('perps-history-costs-v1:' || s.release_router, \
          \ 'perps-history-costs-v2:finalized-abi3:' || s.release_router) \
          \AND i.last_indexed_block_hash IS NOT NULL \
          \AND (i.last_indexed_block > s.snapshot_block OR \
          \(i.last_indexed_block = s.snapshot_block AND LOWER(i.last_indexed_block_hash) = LOWER(s.snapshot_hash)))) \
          \LIMIT 1"
          (cfgPerpsChainId cfg, weekStart)
        pure $ case (rows :: [(Integer, Text, Integer, Int, Text, Integer, Text, Text, Text)]) of
          [] -> Right $ mkResponse 0 (cfgPerpsChainId cfg) $ object
            [ "status" .= ("pending" :: Text)
            , "weekStartsAt" .= isoTimestamp weekStart
            , "generatedAt" .= isoTimestamp now
            ]
          (block, blockHash, timestamp, walletCount, encodedTopStandings, capturedAt, release, version, asset) : _ ->
            case Aeson.decodeStrict' (TE.encodeUtf8 encodedTopStandings) of
              Nothing -> Left $ E.internalError "Divisions live summary is invalid"
              Just (topStandings :: Value) -> Right $ mkResponse block (cfgPerpsChainId cfg) $ object
                [ "status" .= ("ready" :: Text)
                , "weekStartsAt" .= isoTimestamp weekStart
                , "snapshotAt" .= isoTimestamp timestamp
                , "snapshotBlock" .= show block
                , "snapshotBlockHash" .= blockHash
                , "capturedAt" .= isoTimestamp capturedAt
                , "walletCount" .= walletCount
                , "releaseRouter" .= release
                , "scoringRelease" .= object ["router" .= release, "version" .= version, "assetSymbol" .= asset]
                , "topStandings" .= topStandings
                , "provisional" .= True
                ])

withInsightsReadSnapshot :: Connection -> IO value -> IO value
withInsightsReadSnapshot =
  withTransactionMode $
    TransactionMode
      { isolationLevel = RepeatableRead
      , readWriteMode = ReadOnly
      }

competitionMinimumProfitAssets :: CompetitionRow -> Integer
competitionMinimumProfitAssets competition =
  case competitionRulesForSlug $ icrSlug competition of
    Just rules -> minimumProfitAssets rules
    Nothing -> error $
      "Insights competition rules are not defined in code for slug "
        <> T.unpack (icrSlug competition)

competitionRowToJson :: Integer -> Maybe RegistrationConfig -> CompetitionRow -> Value
competitionRowToJson now _registrationConfig competition@CompetitionRow {..} =
  object $
    catMaybes
      [ Just $ "slug" .= icrSlug
      , Just $ "name" .= icrName
      , Just $ "chainId" .= show icrChainId
      , if icrReleaseReady then Just $ "releaseRouter" .= icrReleaseRouter else Nothing
      , Just $ "releaseReady" .= icrReleaseReady
      , Just $ "phase" .= competitionPhase
      , Just $ "startAt" .= isoTimestamp icrStartTimestamp
      , Just $ "newRiskCutoffAt" .= isoTimestamp icrNewRiskCutoffTimestamp
      , Just $ "scoreCutoffAt" .= isoTimestamp icrScoreCutoffTimestamp
      , Just $ "resultsAt" .= isoTimestamp icrResultsTimestamp
      , Just $ "paymentDeadlineAt" .= isoTimestamp icrPaymentDeadlineTimestamp
      , ("startBlock" .=) . show <$> icrStartBlock
      , ("scoreCutoffBlock" .=) . show <$> icrScoreCutoffBlock
      , Just $ "startingBalanceAssets" .= show icrStartingBalanceAssets
      , Just $ "minimumProfitAssets" .= show minimumProfit
      , Just $ "minimumProfitBps" .= minimumProfitBps
      , Just $ "minimumActiveDays" .= icrMinimumActiveDays
      , Just $ "fxSessionBoundaryUtc" .= formatBoundary icrFxSessionBoundaryUtcMinutes
      , Just $
          "prizes"
            .= [ object ["place" .= place, "amountAssets" .= show amount]
               | (place, amount) <- zip [(1 :: Int) ..] $ competitionPrizeAmounts competition
               ]
      , Just $ "scoringVersion" .= icrScoringVersion
      , Just $ "rulesVersion" .= icrRulesVersion
      , Just $ "participantCount" .= icrParticipantCount
      , Just $ "integrityStatus" .= icrIntegrityStatus
      , ("integrityCheckedAt" .=) . isoTimestamp <$> icrIntegrityCheckedAt
      , ("integrityAsOfBlock" .=) . show <$> icrIntegrityAsOfBlock
      , Just $ "finalized" .= icrFinalized
      , Just $ "updatedAt" .= isoTimestamp icrUpdatedTimestamp
      , ("registration" .=) <$> registrationMetadata
      ]
  where
    minimumProfit = competitionMinimumProfitAssets competition
    minimumProfitBps
      | icrStartingBalanceAssets <= 0 = 0
      | otherwise = minimumProfit * 10_000 `div` icrStartingBalanceAssets
    competitionPhase
      | icrFinalized = "final" :: Text
      | now < icrStartTimestamp = "upcoming"
      | now < icrScoreCutoffTimestamp = "live"
      | now < icrResultsTimestamp = "review"
      | otherwise = "provisional_results"
    registrationMetadata = do
      RegistrationOpened opensAt closesAt <-
        pure $
          competitionRegistrationState
            icrRegistrationOpenTimestamp
            icrRegistrationCloseTimestamp
            icrMinimumXAccountAgeDays
            icrTargetXHandle
      minimumAge <- icrMinimumXAccountAgeDays
      targetHandle <- icrTargetXHandle
      privacyVersion <- icrPrivacyNoticeVersion
      pure $
        object
          [ "status" .= registrationStatus opensAt closesAt
          , "opensAt" .= isoTimestamp opensAt
          , "closesAt" .= isoTimestamp closesAt
          , "minimumXAccountAgeDays" .= minimumAge
          , "targetXHandle" .= targetHandle
          , "rulesVersion" .= icrRulesVersion
          , "privacyVersion" .= privacyVersion
          ]
    registrationStatus opensAt closesAt
      | now < opensAt = "upcoming" :: Text
      | now < closesAt = "open"
      | otherwise = "closed"
    formatBoundary minutes =
      let (hours, remainingMinutes) = minutes `divMod` 60
          twoDigits value = T.justifyRight 2 '0' $ T.pack $ show value
       in twoDigits hours <> ":" <> twoDigits remainingMinutes

leaderboardRowToJson :: CompetitionRow -> LeaderboardRow -> Value
leaderboardRowToJson competition LeaderboardRow {..} =
  object $
    catMaybes
      [ ("rank" .=) <$> ilrRank
      , ("prizePlace" .=) . paPlace <$> allocation
      , ("prizePlaces" .=) . paPlaces <$> allocation
      , ("prizeAmountAssets" .=) . show . paAmountAssets <$> allocation
      , Just $ "wallet" .= ilrWallet
      , ("alias" .=) <$> ilrAlias
      , Just $ "eligibilityStatus" .= ilrEligibilityStatus
      , ("eligibilityReason" .=) <$> ilrEligibilityReason
      , ("finalPnlAssets" .=) . show <$> ilrFinalPnlAssets
      , ("roiBps" .=) <$> ilrRoiBps
      , ("startingAccountValueAssets" .=) . show <$> ilrStartingAccountValueAssets
      , ("currentAccountValueAssets" .=) . show <$> ilrCurrentAccountValueAssets
      , Just $ "depositsAssets" .= show ilrDepositsAssets
      , Just $ "withdrawalsAssets" .= show ilrWithdrawalsAssets
      , Just $ "manualAdjustmentsAssets" .= show ilrManualAdjustmentsAssets
      , Just $ "activeDays" .= ilrActiveDays
      , Just $ "volumeAssets" .= show ilrVolumeAssets
      , Just $ "executedTrades" .= ilrExecutedTrades
      , Just $ "liquidations" .= ilrLiquidations
      , Just $ "realizedPnlAssets" .= show ilrRealizedPnlAssets
      , ("snapshotBlock" .=) . show <$> ilrLatestSnapshotBlock
      , ("snapshotAt" .=) . isoTimestamp <$> ilrLatestSnapshotTimestamp
      , ("hasOpenPosition" .=) <$> ilrHasOpenPosition
      , ("snapshotKind" .=) <$> ilrLatestSnapshotKind
      , Just $ "meetsProfitRequirement" .= meetsProfit
      , Just $ "meetsActiveDaysRequirement" .= meetsDays
      , Just $ "mechanicallyQualified" .= mechanicallyQualified
      , Just $ "prizeEligible" .= prizeEligible
      , Just $ "fundingIntegrityClear" .= ilrFundingIntegrityClear
      , Just $ "scoreAvailable" .= scoreAvailable
      ]
  where
    minimumProfit = competitionMinimumProfitAssets competition
    meetsProfit = maybe False (>= minimumProfit) ilrFinalPnlAssets
    meetsDays = ilrActiveDays >= icrMinimumActiveDays competition
    mechanicallyQualified = meetsProfit && meetsDays
    scoreAvailable = maybe False (const True) ilrFinalPnlAssets
    reviewedEligible =
      participantEligibilityFromText ilrEligibilityStatus == Just EligibilityEligible
    prizeEligible =
      prizeEligibleAfterIntegrityReview
        mechanicallyQualified
        reviewedEligible
        ilrFundingIntegrityClear
    allocation =
      prizeAllocation
        (competitionPrizeAmounts competition)
        ilrPrizePlace
        ilrPrizeTieCount

competitionPrizeAmounts :: CompetitionRow -> [Integer]
competitionPrizeAmounts CompetitionRow {..} =
  filter
    (> 0)
    [ icrFirstPrizeAssets
    , icrSecondPrizeAssets
    , icrThirdPrizeAssets
    , icrFourthPrizeAssets
    , icrFifthPrizeAssets
    ]

prizeEligibleAfterIntegrityReview :: Bool -> Bool -> Bool -> Bool
prizeEligibleAfterIntegrityReview mechanicallyQualified reviewedEligible integrityClear =
  mechanicallyQualified && reviewedEligible && integrityClear

walletRowToJson :: CompetitionRow -> LeaderboardRow -> Value
walletRowToJson competition row =
  case leaderboardRowToJson competition row of
    Object fields -> Object $ KeyMap.insert "position" (walletPositionToJson row) fields
    value -> value

walletPositionToJson :: LeaderboardRow -> Value
walletPositionToJson LeaderboardRow {..}
  | ilrHasOpenPosition /= Just True = Null
  | otherwise =
      object $
        catMaybes
          [ Just $ "market" .= ("PLXY Perp" :: Text)
          , ("side" .=) <$> positionSide ilrPositionSide
          , ("sideCode" .=) <$> ilrPositionSide
          , ("sizeDelta" .=) <$> ilrPositionSizeDelta
          , ("marginAssets" .=) <$> ilrPositionMarginAssets
          , ("entryPrice" .=) <$> ilrPositionEntryPrice
          , ("unrealizedPnlAssets" .=) <$> ilrPositionUnrealizedPnlAssets
          , ("liquidatable" .=) <$> ilrPositionLiquidatable
          ]
  where
    positionSide = \case
      Just "0" -> Just ("long" :: Text)
      Just "1" -> Just "short"
      _ -> Nothing

activityRowToJson :: InsightsActivityRow -> Value
activityRowToJson InsightsActivityRow {..} =
  object $
    catMaybes
      [ Just $ "activityType" .= iarActivityType
      , ("side" .=) <$> iarSide
      , ("price" .=) . show <$> iarPrice
      , ("sizeDelta" .=) . show <$> iarSizeDelta
      , ("amountAssets" .=) . show <$> iarAmountAssets
      , ("pnlAssets" .=) . show <$> iarPnlAssets
      , ("executionFeeAssets" .=) . show <$> iarExecutionFeeAssets
      , ("vpiAssets" .=) . show <$> iarVpiAssets
      , Just $ "txHash" .= iarTxHash
      , Just $ "blockNumber" .= show iarBlockNumber
      , Just $ "timestamp" .= iarTimestamp
      , Just $ "occurredAt" .= isoTimestamp iarTimestamp
      , ("execution" .=) <$> iarExecution
      , Just $ "logIndex" .= iarLogIndex
      , ("sessionDay" .=) <$> iarSessionDay
      ]

dataStatusRowToJson :: CompetitionRow -> InsightsDataStatusRow -> Value
dataStatusRowToJson competition InsightsDataStatusRow {..} =
  object $
    catMaybes
      [ Just $ "participantCount" .= idsrParticipantCount
      , Just $ "snapshottedWalletCount" .= idsrSnapshottedWalletCount
      , Just $ "startSnapshotCount" .= idsrStartSnapshotCount
      , Just $ "finalSnapshotCount" .= idsrFinalSnapshotCount
      , ("snapshotThroughBlock" .=) . show <$> idsrLatestSnapshotBlock
      , ("latestSnapshotAt" .=) . isoTimestamp <$> idsrLatestSnapshotTimestamp
      , ("indexedThroughBlock" .=) . show <$> idsrIndexerBlock
      , ("indexedThroughBlockHash" .=) <$> idsrIndexerBlockHash
      , ("indexerUpdatedAt" .=) . isoTimestamp <$> idsrIndexerUpdatedTimestamp
      , ("snapshotWorkerUpdatedAt" .=) . isoTimestamp <$> idsrSnapshotWorkerUpdatedTimestamp
      , Just $ "startSnapshotsComplete" .= startComplete
      , Just $ "finalSnapshotsComplete" .= finalComplete
      , Just $ "provisional" .= not (icrFinalized competition)
      ]
  where
    hasParticipants = idsrParticipantCount > 0
    startComplete = hasParticipants && idsrStartSnapshotCount >= idsrParticipantCount
    finalComplete = hasParticipants && idsrFinalSnapshotCount >= idsrParticipantCount

isoTimestamp :: Integer -> Text
isoTimestamp timestamp =
  T.pack $
    formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" $
      posixSecondsToUTCTime $ fromInteger timestamp

clampLimit :: Int -> Int
clampLimit = min 100 . max 1

clampActivityLimit :: Int -> Int
clampActivityLimit = min 500 . max 1
