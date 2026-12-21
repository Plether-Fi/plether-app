module Plether.Insights.SnapshotWorker
  ( runInsightsSnapshotCycle
  , shouldRunCompetitionSnapshots
  , findLastBlockBeforeTimestamp
  , snapshotToJson
  , ledgerToEquity
  , inferPendingCarry
  , defaultSnapshotMulticallSize
  , maxSnapshotMulticallSize
  , parseSnapshotMulticallSize
  , chunkInOrder
  , accountSnapshotMulticallCalls
  , decodeSnapshotResults
  ) where

import Control.Monad (forM, forM_, unless, when)
import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Text (Text)
import qualified Data.Text as T
import Plether.Config (Config (..))
import Plether.Database (DbPool, withDb)
import Plether.Database.Insights
  ( AccountSnapshotInput (..)
  , CompetitionRow (..)
  , ParticipantRow (..)
  , SnapshotKind (..)
  , getCurrentCompetition
  , hasCompleteAccountSnapshotBatch
  , getLatestIndexedSafeBlock
  , invalidateSnapshotBatchesAfter
  , listCompetitionParticipants
  , publishAccountSnapshotBatch
  , refreshCompetitionIntegrityInBackground
  , setCompetitionBoundaryBlocks
  )
import Plether.Ethereum.Client (EthClient, RpcError (..))
import Plether.Ethereum.Contracts.CfdEngineAccountLens
  ( AccountLedgerSnapshot (..)
  , decodeAccountLedgerSnapshot
  , getAccountLedgerSnapshotAtBlock
  , getAccountLedgerSnapshotCall
  , getPendingCarryAtBlock
  )
import qualified Plether.Ethereum.Multicall as Multicall
import Plether.Ethereum.Rpc
  ( RpcBlock (..)
  , ethGetBlockByNumber
  )
import Plether.Insights.Competition
  ( CompetitionRules (..)
  , EquitySnapshot (..)
  , july2026CompetitionSlug
  , september2026CompetitionSlug
  )
import Text.Read (readMaybe)

defaultSnapshotMulticallSize :: Int
defaultSnapshotMulticallSize = 10

-- A chunk of 100 account snapshots already returns roughly 72 KiB before ABI
-- framing. Keep an explicit ceiling so a typo cannot create an oversized RPC
-- response while still leaving ample room to tune above the conservative
-- default.
maxSnapshotMulticallSize :: Int
maxSnapshotMulticallSize = 100

parseSnapshotMulticallSize :: Maybe String -> Either String Int
parseSnapshotMulticallSize Nothing = Right defaultSnapshotMulticallSize
parseSnapshotMulticallSize (Just rawValue) =
  case readMaybe rawValue of
    Nothing -> Left "INSIGHTS_SNAPSHOT_MULTICALL_SIZE must be an integer between 0 and 100"
    Just value -> validateSnapshotMulticallSize value

validateSnapshotMulticallSize :: Int -> Either String Int
validateSnapshotMulticallSize value
  | value < 0 = Left "INSIGHTS_SNAPSHOT_MULTICALL_SIZE cannot be negative"
  | value > maxSnapshotMulticallSize =
      Left $
        "INSIGHTS_SNAPSHOT_MULTICALL_SIZE cannot exceed "
          <> show maxSnapshotMulticallSize
  | otherwise = Right value

-- | The July and September 2026 trading competitions are Arbitrum Sepolia
-- (421614) events. On Arbitrum One mainnet (42161), Divisions is the active
-- live snapshot pipeline unless a dedicated mainnet competition slug is
-- configured.
shouldRunCompetitionSnapshots :: Integer -> Text -> Bool
shouldRunCompetitionSnapshots chainId competitionSlug
  | chainId == 42161
      && competitionSlug `elem` [july2026CompetitionSlug, september2026CompetitionSlug] =
      False
  | otherwise = True

-- | Capture one internally consistent Insights update. The perps history
-- indexer's cursor is already confirmation-delayed, so it is the canonical
-- upper bound for both account state and event-derived statistics.
runInsightsSnapshotCycle :: EthClient -> DbPool -> Config -> Int -> Int -> Bool -> IO ()
runInsightsSnapshotCycle client pool cfg multicallSize maxIntegrityAge integrityEnabled = do
  mCompetition <- withDb pool $ \conn ->
    getCurrentCompetition conn (crSlug $ cfgInsightsCompetitionRules cfg)
  case mCompetition of
    Nothing -> putStrLn "Insights snapshot skipped: no competition is configured"
    Just competition | not $ icrReleaseReady competition ->
      putStrLn "Insights snapshot skipped: competition release is not bound"
    Just competition -> do
      mSafe <-
        withDb pool $ \conn ->
          getLatestIndexedSafeBlock
            conn
            (icrSlug competition)
            (icrChainId competition)
            (icrReleaseRouter competition)
      case mSafe of
        Nothing -> putStrLn "Insights snapshot skipped: perps indexer has no finalized cursor"
        Just (_, Nothing) ->
          putStrLn "Insights snapshot skipped: finalized indexer cursor has no block hash"
        Just (safeBlockNumber, Just indexedSafeBlockHash) -> do
          eSafeBlock <- ethGetBlockByNumber client safeBlockNumber
          case eSafeBlock of
            Left err -> logRpcFailure "read finalized indexer block" err
            Right safeBlock
              | not $ sameHash indexedSafeBlockHash (rpcBlockHash safeBlock) ->
                  putStrLn $
                    "Insights snapshot skipped: finalized indexer cursor hash "
                      <> T.unpack indexedSafeBlockHash
                      <> " does not match RPC block hash "
                      <> T.unpack (rpcBlockHash safeBlock)
              | otherwise -> do
                  withDb pool $ \conn ->
                    invalidateSnapshotBatchesAfter
                      conn
                      (icrSlug competition)
                      (rpcBlockNumber safeBlock)
                      (rpcBlockHash safeBlock)
                  updateCompetition client pool cfg multicallSize competition safeBlock
                  when integrityEnabled $ withDb pool $ \conn -> refreshCompetitionIntegrityInBackground conn (icrSlug competition) maxIntegrityAge

updateCompetition
  :: EthClient
  -> DbPool
  -> Config
  -> Int
  -> CompetitionRow
  -> RpcBlock
  -> IO ()
updateCompetition client pool cfg multicallSize competition safeBlock = do
  mStartBlocks <-
    resolveStartBlocks
      client
      safeBlock
      (icrStartTimestamp competition)
      (icrStartBlock competition)
  mCutoffBlock <-
    resolveFinalBlock
      client
      safeBlock
      (icrScoreCutoffTimestamp competition)
      (icrScoreCutoffBlock competition)

  withDb pool $ \conn ->
    setCompetitionBoundaryBlocks
      conn
      (icrSlug competition)
      (startBoundaryIdentity <$> mStartBlocks)
      (boundaryIdentity <$> mCutoffBlock)

  participants <-
    withDb pool $ \conn ->
      listCompetitionParticipants conn (icrSlug competition)

  forM_ mStartBlocks $ \(startSnapshotBlock, _) ->
    captureUnlessComplete
      client
      pool
      cfg
      multicallSize
      competition
      participants
      SnapshotStart
      startSnapshotBlock

  case mCutoffBlock of
    Just cutoffBlock ->
      captureUnlessComplete
        client
        pool
        cfg
        multicallSize
        competition
        participants
        SnapshotFinal
        cutoffBlock
    Nothing ->
      when
        ( rpcBlockTimestamp safeBlock >= icrStartTimestamp competition
            && rpcBlockTimestamp safeBlock < icrScoreCutoffTimestamp competition
        )
        (captureUnlessComplete client pool cfg multicallSize competition participants SnapshotLive safeBlock)

-- The stored start block is the first block in the competition window, while
-- the account baseline is read from the immediately preceding block.
resolveStartBlocks
  :: EthClient
  -> RpcBlock
  -> Integer
  -> Maybe Integer
  -> IO (Maybe (RpcBlock, RpcBlock))
resolveStartBlocks client safeBlock targetTimestamp configuredBlock =
  case configuredBlock of
    Just blockNumber
      | blockNumber <= 0 -> pure Nothing
      | blockNumber > rpcBlockNumber safeBlock -> pure Nothing
      | otherwise -> do
          baselineResult <- ethGetBlockByNumber client (blockNumber - 1)
          boundaryResult <- ethGetBlockByNumber client blockNumber
          case (baselineResult, boundaryResult) of
            (Right baseline, Right boundary)
              | rpcBlockTimestamp baseline < targetTimestamp
                  && rpcBlockTimestamp boundary >= targetTimestamp ->
                      pure $ Just (baseline, boundary)
              | otherwise -> resolveFresh
            (Left err, _) -> logRpcFailure "read configured competition baseline" err >> pure Nothing
            (_, Left err) -> logRpcFailure "read configured competition start boundary" err >> pure Nothing
    Nothing -> resolveFresh
  where
    resolveFresh
      | rpcBlockTimestamp safeBlock < targetTimestamp = pure Nothing
      | otherwise = do
          result <-
            findLastBlockBeforeTimestamp
              (ethGetBlockByNumber client)
              (rpcBlockNumber safeBlock)
              targetTimestamp
          case result of
            Left err -> logRpcFailure "resolve competition baseline" err >> pure Nothing
            Right Nothing -> pure Nothing
            Right (Just baseline) -> do
              boundaryResult <- ethGetBlockByNumber client (rpcBlockNumber baseline + 1)
              case boundaryResult of
                Left err -> logRpcFailure "read competition start boundary" err >> pure Nothing
                Right boundary -> pure $ Just (baseline, boundary)

resolveFinalBlock
  :: EthClient
  -> RpcBlock
  -> Integer
  -> Maybe Integer
  -> IO (Maybe RpcBlock)
resolveFinalBlock client safeBlock targetTimestamp configuredBlock =
  case configuredBlock of
    Just blockNumber
      | blockNumber > rpcBlockNumber safeBlock -> pure Nothing
      | otherwise -> do
          blockResult <- ethGetBlockByNumber client blockNumber
          nextResult <- ethGetBlockByNumber client (blockNumber + 1)
          case (blockResult, nextResult) of
            (Right block, Right nextBlock)
              | rpcBlockTimestamp block < targetTimestamp
                  && rpcBlockTimestamp nextBlock >= targetTimestamp ->
                      pure $ Just block
              | otherwise -> resolveFresh
            (Left err, _) -> logRpcFailure "read configured competition cutoff" err >> pure Nothing
            (_, Left err) -> logRpcFailure "read block after configured competition cutoff" err >> pure Nothing
    Nothing -> resolveFresh
  where
    resolveFresh
      | rpcBlockTimestamp safeBlock < targetTimestamp = pure Nothing
      | otherwise = do
          result <-
            findLastBlockBeforeTimestamp
              (ethGetBlockByNumber client)
              (rpcBlockNumber safeBlock)
              targetTimestamp
          case result of
            Left err -> logRpcFailure "resolve competition cutoff" err >> pure Nothing
            Right block -> pure block

captureUnlessComplete
  :: EthClient
  -> DbPool
  -> Config
  -> Int
  -> CompetitionRow
  -> [ParticipantRow]
  -> SnapshotKind
  -> RpcBlock
  -> IO ()
captureUnlessComplete client pool cfg multicallSize competition participants kind block = do
  complete <-
    withDb pool $ \conn ->
      hasCompleteAccountSnapshotBatch
        conn
        (icrSlug competition)
        kind
        (rpcBlockNumber block)
        (rpcBlockHash block)
  unless complete $
    captureBatch client pool cfg multicallSize competition participants kind block

captureBatch
  :: EthClient
  -> DbPool
  -> Config
  -> Int
  -> CompetitionRow
  -> [ParticipantRow]
  -> SnapshotKind
  -> RpcBlock
  -> IO ()
captureBatch client pool cfg multicallSize competition participants kind block
  | null participants = pure ()
  | not $ sameHash (cfgPerpsAccountLens cfg) (icrAccountLensAddress competition) =
      putStrLn $
        "Insights snapshot skipped: worker account lens "
          <> T.unpack (cfgPerpsAccountLens cfg)
          <> " does not match competition account lens "
          <> T.unpack (icrAccountLensAddress competition)
  | otherwise = do
      ledgerResult <-
        captureAccountSnapshots
          client
          (icrAccountLensAddress competition)
          multicallSize
          (rpcBlockNumber block)
          participants
      captureResult <- case ledgerResult of
        Left failures -> pure $ Left failures
        Right results -> fmap sequence $ forM results $ \(participant, ledger) -> do
          carryResult <-
            if icrSlug competition /= september2026CompetitionSlug
              then pure $ Right 0
              else case inferPendingCarry ledger of
                Just carry -> pure $ Right carry
                Nothing -> getPendingCarryAtBlock client (cfgPerpsCfdEngineLens cfg)
                  (iprWallet participant) (rpcBlockNumber block)
          pure $ case carryResult of
            Left err -> Left [(Just participant, err)]
            Right carry -> Right (participant, ledger, carry)
      case captureResult of
        Right results -> do
          -- A numeric eth_call block tag is resolved independently by the RPC
          -- provider. Re-read the hash after all direct or Multicall reads so
          -- a mid-cycle reorg cannot publish a mixed-fork batch under the
          -- original hash.
          verification <- ethGetBlockByNumber client (rpcBlockNumber block)
          case verification of
            Left err -> logRpcFailure "re-verify snapshot batch block" err
            Right verifiedBlock
              | not $ sameHash (rpcBlockHash block) (rpcBlockHash verifiedBlock) ->
                  putStrLn $
                    "Insights snapshot batch discarded: block "
                      <> show (rpcBlockNumber block)
                      <> " changed from "
                      <> T.unpack (rpcBlockHash block)
                      <> " to "
                      <> T.unpack (rpcBlockHash verifiedBlock)
              | otherwise ->
                  withDb pool $ \conn ->
                    publishAccountSnapshotBatch conn $
                      [ snapshotInput participant ledger carry
                      | (participant, ledger, carry) <- results
                      ]
        Left failures ->
          forM_ failures $ \(mParticipant, err) ->
            let subject =
                  maybe
                    "snapshot batch"
                    (\participant -> "snapshot " <> T.unpack (iprWallet participant))
                    mParticipant
             in logRpcFailure
                  ( subject
                      <> " at block "
                      <> show (rpcBlockNumber block)
                  )
                  err
  where
    snapshotInput participant ledger carry =
      AccountSnapshotInput
        { asiCompetitionSlug = icrSlug competition
        , asiWallet = iprWallet participant
        , asiKind = kind
        , asiChainId = icrChainId competition
        , asiReleaseRouter = icrReleaseRouter competition
        , asiAccountLensAddress = icrAccountLensAddress competition
        , asiBlockNumber = rpcBlockNumber block
        , asiBlockHash = rpcBlockHash block
        , asiTimestamp = rpcBlockTimestamp block
        , asiEquity = if correctedValuation then ledgerToEquity ledger carry else legacyLedgerToEquity ledger
        , asiRawData = if correctedValuation then valuedSnapshotToJson ledger carry else snapshotToJson ledger
        }
    correctedValuation = icrSlug competition == september2026CompetitionSlug

captureAccountSnapshots
  :: EthClient
  -> Text
  -> Int
  -> Integer
  -> [ParticipantRow]
  -> IO
      ( Either
          [(Maybe ParticipantRow, RpcError)]
          [(ParticipantRow, AccountLedgerSnapshot)]
      )
captureAccountSnapshots client accountLens multicallSize blockNumber participants
  | multicallSize == 0 = do
      results <- forM participants $ \participant -> do
        result <-
          getAccountLedgerSnapshotAtBlock
            client
            accountLens
            (iprWallet participant)
            blockNumber
        pure (participant, result)
      let failures =
            [(Just participant, err) | (participant, Left err) <- results]
      pure $
        if null failures
          then
            Right
              [ (participant, ledger)
              | (participant, Right ledger) <- results
              ]
          else Left failures
  | otherwise =
      case chunkInOrder multicallSize participants of
        Left err -> pure $ Left [(Nothing, RpcJsonError $ T.pack err)]
        Right chunks -> captureChunks [] chunks
  where
    captureChunks completed [] = pure $ Right completed
    captureChunks completed (participantChunk : remainingChunks) = do
      result <-
        Multicall.multicallAtBlock
          client
          ( accountSnapshotMulticallCalls
              accountLens
              (map iprWallet participantChunk)
          )
          blockNumber
      case result of
        Left err -> pure $ Left [(Nothing, err)]
        Right callResults ->
          case decodeSnapshotResults (length participantChunk) callResults of
            Left err -> pure $ Left [(Nothing, RpcJsonError err)]
            Right snapshots ->
              captureChunks
                (completed <> zip participantChunk snapshots)
                remainingChunks

-- | Split a list into consecutive chunks without reordering it. Size zero is
-- reserved for the direct-call rollback mode and is rejected here.
chunkInOrder :: Int -> [a] -> Either String [[a]]
chunkInOrder size values
  | size <= 0 = Left "Multicall chunk size must be positive"
  | size > maxSnapshotMulticallSize =
      Left $
        "Multicall chunk size cannot exceed "
          <> show maxSnapshotMulticallSize
  | otherwise = Right $ go values
  where
    go [] = []
    go remaining =
      let (current, rest) = splitAt size remaining
       in current : go rest

accountSnapshotMulticallCalls :: Text -> [Text] -> [Multicall.Call]
accountSnapshotMulticallCalls accountLens =
  map $ \wallet ->
    Multicall.Call
      { Multicall.callTarget = accountLens
      , Multicall.callAllowFailure = True
      , Multicall.callCalldata = getAccountLedgerSnapshotCall wallet
      }

-- | Validate one Multicall chunk and decode account snapshots in subcall
-- order. Even though aggregate3 is invoked with @allowFailure = true@, any
-- failed, missing, extra, or malformed subcall aborts the entire DB batch.
decodeSnapshotResults
  :: Int
  -> [Multicall.CallResult]
  -> Either Text [AccountLedgerSnapshot]
decodeSnapshotResults expectedCount results
  | expectedCount < 0 = Left "Expected Multicall result count cannot be negative"
  | length results /= expectedCount =
      Left $
        "Multicall returned "
          <> T.pack (show $ length results)
          <> " results for "
          <> T.pack (show expectedCount)
          <> " account snapshot calls"
  | otherwise =
      traverse decodeResult $ zip [0 :: Int ..] results
  where
    decodeResult (index, result)
      | not $ Multicall.resultSuccess result =
          Left $
            "Multicall account snapshot subcall "
              <> T.pack (show index)
              <> " failed"
      | otherwise =
          case decodeAccountLedgerSnapshot $ Multicall.resultData result of
            Left err ->
              Left $
                "Multicall account snapshot subcall "
                  <> T.pack (show index)
                  <> " returned malformed data: "
                  <> err
            Right snapshot -> Right snapshot

-- | Price-risk equity contains only the post-carry pledge, claims and PnL.
-- While any pledge remains, its reduction reveals the full pending carry.
-- At zero pledge the reduction is saturated; read the full charge separately.
inferPendingCarry :: AccountLedgerSnapshot -> Maybe Integer
inferPendingCarry AccountLedgerSnapshot {..}
  | not alsHasPosition = Just 0
  | projectedPledge > 0 && projectedPledge <= alsActivePositionMarginAssets =
      Just $ alsActivePositionMarginAssets - projectedPledge
  | otherwise = Nothing
  where
    projectedPledge = alsNetEquityAssets - alsTraderClaimBalanceAssets - alsUnrealizedPnlAssets

-- | Mark the entire settlement balance to market, retaining free collateral
-- and locked reserves. Claims are excluded here because economicAccountValue
-- and the SQL scorer add them once. Pending carry is charged in full, including
-- carry that consumes free settlement or remains uncovered by settlement.
ledgerToEquity :: AccountLedgerSnapshot -> Integer -> EquitySnapshot
ledgerToEquity ledger@AccountLedgerSnapshot {..} pendingCarry =
  (legacyLedgerToEquity ledger)
    { esSignedNetEquityAssets = alsLiquidationReachableSettlementAssets + alsUnrealizedPnlAssets - pendingCarry
    }

legacyLedgerToEquity :: AccountLedgerSnapshot -> EquitySnapshot
legacyLedgerToEquity AccountLedgerSnapshot {..} =
  EquitySnapshot
    { esHasOpenPosition = alsHasPosition
    , esSignedNetEquityAssets = alsNetEquityAssets
    , esTerminalReachableAssets = alsLiquidationReachableSettlementAssets
    , esTraderClaimsAssets = alsTraderClaimBalanceAssets
    }

valuedSnapshotToJson :: AccountLedgerSnapshot -> Integer -> Value
valuedSnapshotToJson ledger pendingCarry = case snapshotToJson ledger of
  Object fields -> Object $ KeyMap.insert "accountValuationVersion" (String "full-account-v2") $
    KeyMap.insert "pendingCarryAssets" (String $ T.pack $ show pendingCarry) fields
  value -> value

snapshotToJson :: AccountLedgerSnapshot -> Value
snapshotToJson AccountLedgerSnapshot {..} =
  object
    [ "settlementBalanceAssets" .= show alsSettlementBalanceAssets
    , "freeSettlementAssets" .= show alsFreeSettlementAssets
    , "activePositionMarginAssets" .= show alsActivePositionMarginAssets
    , "otherLockedMarginAssets" .= show alsOtherLockedMarginAssets
    , "positionMarginBucketAssets" .= show alsPositionMarginBucketAssets
    , "committedOrderMarginBucketAssets" .= show alsCommittedOrderMarginBucketAssets
    , "reservedSettlementBucketAssets" .= show alsReservedSettlementBucketAssets
    , "executionBountyReserveAssets" .= show alsExecutionBountyReserveAssets
    , "committedMarginAssets" .= show alsCommittedMarginAssets
    , "traderClaimBalanceAssets" .= show alsTraderClaimBalanceAssets
    , "pendingOrderCount" .= show alsPendingOrderCount
    , "closeReachableAssets" .= show alsCloseReachableAssets
    , "liquidationReachableSettlementAssets" .= show alsLiquidationReachableSettlementAssets
    , "terminalPriceCollectibleCapAssets" .= show alsTerminalPriceCollectibleCapAssets
    , "accountEquityAssets" .= show alsAccountEquityAssets
    , "freeBuyingPowerAssets" .= show alsFreeBuyingPowerAssets
    , "hasPosition" .= alsHasPosition
    , "side" .= show alsSide
    , "size" .= show alsSize
    , "margin" .= show alsMargin
    , "entryPrice" .= show alsEntryPrice
    , "unrealizedPnlAssets" .= show alsUnrealizedPnlAssets
    , "netEquityAssets" .= show alsNetEquityAssets
    , "liquidatable" .= alsLiquidatable
    ]

-- | Find the greatest block whose timestamp is strictly before the boundary.
-- This defines the baseline for a half-open competition window: account state
-- at B0, then events in (B0, B1].
findLastBlockBeforeTimestamp
  :: (Integer -> IO (Either e RpcBlock))
  -> Integer
  -> Integer
  -> IO (Either e (Maybe RpcBlock))
findLastBlockBeforeTimestamp fetch upperBlock targetTimestamp = do
  highResult <- fetch upperBlock
  case highResult of
    Left err -> pure $ Left err
    Right high
      | rpcBlockTimestamp high < targetTimestamp -> pure $ Right $ Just high
      | otherwise -> do
          lowResult <- fetch 0
          case lowResult of
            Left err -> pure $ Left err
            Right low
              | rpcBlockTimestamp low >= targetTimestamp -> pure $ Right Nothing
              | otherwise -> search low high
  where
    search low high
      | rpcBlockNumber high - rpcBlockNumber low <= 1 = pure $ Right $ Just low
      | otherwise = do
          let midpoint =
                rpcBlockNumber low
                  + (rpcBlockNumber high - rpcBlockNumber low) `div` 2
          midpointResult <- fetch midpoint
          case midpointResult of
            Left err -> pure $ Left err
            Right candidate
              | rpcBlockTimestamp candidate < targetTimestamp -> search candidate high
              | otherwise -> search low candidate

logRpcFailure :: String -> RpcError -> IO ()
logRpcFailure context err =
  putStrLn $ "Insights snapshot failed to " <> context <> ": " <> show err

boundaryIdentity :: RpcBlock -> (Integer, T.Text)
boundaryIdentity block = (rpcBlockNumber block, rpcBlockHash block)

startBoundaryIdentity :: (RpcBlock, RpcBlock) -> (Integer, T.Text, T.Text)
startBoundaryIdentity (baseline, boundary) =
  (rpcBlockNumber boundary, rpcBlockHash boundary, rpcBlockHash baseline)

sameHash :: T.Text -> T.Text -> Bool
sameHash left right = T.toLower (T.strip left) == T.toLower (T.strip right)
