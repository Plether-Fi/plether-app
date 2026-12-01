{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Plether.Handlers.InsightsTxContext
  ( AddMarginContext (..)
  , FundingActionContext (..)
  , ExpiredOrderCleanupContext (..)
  , MarginActionContext (..)
  , CommittedOrderRow (..)
  , TxProtectionAction (..)
  , TxLpVaultAction (..)
  , TxLpVaultSnapshot (..)
  , buildAddMarginContext
  , buildLpVaultRequestAction
  , buildLpVaultTransferAction
  , marginActionToJson
  , committedOrderToJson
  , txProtectionActionToJson
  , txLpVaultActionToJson
  , txLpVaultSnapshotToJson
  , fetchTransactionCommittedOrders
  , fetchTransactionMarginActions
  , fetchTransactionProtectionActions
  , fetchTransactionLpVaultSnapshot
  , computeGasUtilizationBps
  ) where

import Control.Applicative ((<|>))
import Control.Exception (SomeAsyncException, SomeException, fromException, throwIO, try)
import Control.Monad (forM)
import Data.Aeson (Value (..), object, (.=))
import Data.List (find, nub)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (defaultTimeLocale, formatTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Database.PostgreSQL.Simple (Connection, In (..), query)
import Database.PostgreSQL.Simple.FromField (ResultError (ConversionFailed), returnError)
import Database.PostgreSQL.Simple.FromRow (FromRow (..), RowParser, field, fieldWith)
import qualified Data.ByteString.Char8 as BS8
import Plether.Handlers.InsightsOracle
  ( lookupOracleUpdateIdByPublishWindow
  , lookupOracleUpdateIdNearTimestamp
  )
import Plether.Handlers.InsightsOrderProtections
  ( LinkedPositionProtection (..)
  , OrderProtectionsBundle
  , buildOrderProtectionsForOrder
  , parsePositionProtectionSnapshot
  )
import Plether.Handlers.InsightsPositions
  ( PositionLifecycle (..)
  , PositionStepEvent (..)
  , distanceToLiquidationBps
  , fetchWalletPositionActivity
  , reconstructPositionLifecycles
  )
import Text.Read (readMaybe)

-- | Position risk delta produced by an Add margin transaction.
data AddMarginContext = AddMarginContext
  { amcPositionId :: Text
  , amcSide :: Text
  , amcPositionSize :: Integer
  , amcEntryPrice :: Integer
  , amcEntryNotionalAssets :: Integer
  , amcAddedMarginAssets :: Integer
  , amcMarginBeforeAssets :: Integer
  , amcMarginAfterAssets :: Integer
  , amcLeverageBeforeX100 :: Integer
  , amcLeverageAfterX100 :: Integer
  , amcLiquidationPriceBefore :: Maybe Integer
  , amcLiquidationPriceAfter :: Maybe Integer
  , amcLiquidationBufferBeforeBps :: Maybe Integer
  , amcLiquidationBufferAfterBps :: Maybe Integer
  , amcLiquidationBufferGainedBps :: Maybe Integer
  , amcOpenTxHash :: Text
  , amcOpenOrderId :: Maybe Integer
  }
  deriving stock (Eq, Show)

-- | Cumulative funding context for Deposit / Withdraw clearinghouse events.
data FundingActionContext = FundingActionContext
  { facDirection :: Text -- "deposit" | "withdraw"
  , facAmountAssets :: Integer
  , facPayer :: Maybe Text
  , facAsset :: Text
  , facTotalDepositsThroughTxAssets :: Integer
  , facTotalWithdrawalsThroughTxAssets :: Integer
  , facNetDepositsThroughTxAssets :: Integer
  , facFundingTxCount :: Int
  }
  deriving stock (Eq, Show)

-- | Context for an expired-order cleanup activity row.
data ExpiredOrderCleanupContext = ExpiredOrderCleanupContext
  { eoccOrderId :: Maybe Integer
  , eoccRefundedAssets :: Maybe Integer
  , eoccCleanupActor :: Maybe Text
  , eoccCommitTxHash :: Maybe Text
  , eoccCommitBlock :: Maybe Integer
  , eoccCommitAt :: Maybe Integer
  , eoccTerminalTxHash :: Maybe Text
  , eoccTerminalAt :: Maybe Integer
  , eoccTerminalStatus :: Maybe Text
  , eoccFailureReason :: Maybe Text
  , eoccFailedConstraint :: Maybe Text
  , eoccCommitToCleanupSeconds :: Maybe Integer
  }
  deriving stock (Eq, Show)

data MarginActionContext
  = MarginAddAction AddMarginContext
  | FundingAction FundingActionContext
  | ExpiredOrderCleanupAction ExpiredOrderCleanupContext
  deriving stock (Eq, Show)

-- | Order committed in this transaction (commit_tx_hash = txHash).
data CommittedOrderRow = CommittedOrderRow
  { corOrderId :: Integer
  , corAccount :: Maybe Text
  , corSide :: Maybe Int
  , corCommitBlock :: Maybe Integer
  , corCommitTimestamp :: Maybe Integer
  , corTerminalTxHash :: Maybe Text
  , corTerminalBlock :: Maybe Integer
  , corTerminalTimestamp :: Maybe Integer
  , corTerminalStatus :: Text
  , corTerminalReason :: Maybe Text
  , corFailureReason :: Maybe Text
  , corFailedConstraint :: Maybe Text
  , corExecutionMode :: Maybe Text
  , corExecutionPrice :: Maybe Integer
  , corOraclePrice :: Maybe Integer
  , corOracleFrozen :: Maybe Bool
  , corOracleMinPublishTime :: Maybe Integer
  , corOracleMaxPublishTime :: Maybe Integer
  }
  deriving stock (Eq, Show)

instance FromRow CommittedOrderRow where
  fromRow =
    CommittedOrderRow
      <$> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> nullableNumericIntegerField
      <*> nullableNumericIntegerField
      <*> field
      <*> field
      <*> field

-- | Enriched TP/SL protection action emitted in this transaction.
data TxProtectionAction = TxProtectionAction
  { tpaLogIndex :: Integer
  , tpaEventName :: Text
  , tpaAccount :: Text
  , tpaProtection :: LinkedPositionProtection
  , tpaParentOrderTxHash :: Maybe Text
  , tpaParentEntryPrice :: Maybe Integer
  , tpaParentSide :: Maybe Text
  , tpaLinkedOrderTxHash :: Maybe Text
  , tpaLinkedOrderStatus :: Maybe Text
  , tpaLinkedExecutionPrice :: Maybe Integer
  }
  deriving stock (Eq, Show)

-- | Structured Senior/Junior LP vault request or share transfer action.
data TxLpVaultAction = TxLpVaultAction
  { tlvaLogIndex :: Integer
  , tlvaVaultAddress :: Text
  , tlvaTranche :: Text -- "senior" | "junior" | "unknown"
  , tlvaActionKind :: Text -- "deposit_request" | "redeem_request" | "shares_minted" | "shares_burned" | "share_transfer"
  , tlvaEventName :: Text
  , tlvaRequestId :: Maybe Text
  , tlvaAssetsAmount :: Maybe Text
  , tlvaSharesAmount :: Maybe Text
  , tlvaOwner :: Maybe Text
  , tlvaController :: Maybe Text
  , tlvaFrom :: Maybe Text
  , tlvaTo :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | Nearby HousePool/tranche snapshot around an LP epoch settlement block.
data TxLpVaultSnapshot = TxLpVaultSnapshot
  { tlvsBlockNumber :: Integer
  , tlvsBlockTimestamp :: Integer
  , tlvsMarkFresh :: Bool
  , tlvsSeniorTotalAssets :: Integer
  , tlvsJuniorTotalAssets :: Integer
  , tlvsSeniorShareBps :: Maybe Int
  , tlvsSeniorSharePriceWad :: Integer
  , tlvsJuniorSharePriceWad :: Integer
  }
  deriving stock (Eq, Show)

-- | Build exact pre/post margin, leverage, and liquidation price improvement
-- for an Add margin step inside a reconstructed position lifecycle.
buildAddMarginContext :: Text -> Integer -> Integer -> [PositionLifecycle] -> Maybe AddMarginContext
buildAddMarginContext txHash logIdx addedFallback lifecycles = do
  let normTx = T.toLower txHash
  lc <- find (any (\ev -> T.toLower (pseTxHash ev) == normTx && pseLogIndex ev == logIdx) . plEvents) lifecycles
  let evs = plEvents lc
  (mPrev, targetEv) <- findWithPrev (\ev -> T.toLower (pseTxHash ev) == normTx && pseLogIndex ev == logIdx) evs
  let added = if pseMarginDeltaAssets targetEv > 0 then pseMarginDeltaAssets targetEv else max 0 addedFallback
      marginAfter = pseResultingMarginAssets targetEv
      marginBefore = maybe (max 0 (marginAfter - added)) pseResultingMarginAssets mPrev
      levAfter = pseResultingLeverageX100 targetEv
      levBefore = maybe levAfter pseResultingLeverageX100 mPrev
      liqBefore = mPrev >>= pseResultingLiquidationPrice
      liqAfter = pseResultingLiquidationPrice targetEv
      refPrice = pseResultingEntryPrice targetEv
      bufBefore =
        if refPrice > 0
          then distanceToLiquidationBps (plSide lc) refPrice liqBefore
          else Nothing
      bufAfter =
        if refPrice > 0
          then distanceToLiquidationBps (plSide lc) refPrice liqAfter
          else Nothing
      bufGained = (\a b -> a - b) <$> bufAfter <*> bufBefore
  pure
    AddMarginContext
      { amcPositionId = plPositionId lc
      , amcSide = sideText (plSide lc)
      , amcPositionSize = pseResultingSize targetEv
      , amcEntryPrice = refPrice
      , amcEntryNotionalAssets = pseResultingNotionalAssets targetEv
      , amcAddedMarginAssets = added
      , amcMarginBeforeAssets = marginBefore
      , amcMarginAfterAssets = marginAfter
      , amcLeverageBeforeX100 = levBefore
      , amcLeverageAfterX100 = levAfter
      , amcLiquidationPriceBefore = liqBefore
      , amcLiquidationPriceAfter = liqAfter
      , amcLiquidationBufferBeforeBps = bufBefore
      , amcLiquidationBufferAfterBps = bufAfter
      , amcLiquidationBufferGainedBps = bufGained
      , amcOpenTxHash = plOpenTxHash lc
      , amcOpenOrderId = plOpenOrderId lc
      }

buildLpVaultRequestAction
  :: Text
  -> Text
  -> Integer
  -> Text
  -> Text
  -> Text
  -> Text
  -> Text
  -> Text
  -> TxLpVaultAction
buildLpVaultRequestAction seniorAddr juniorAddr logIdx vaultAddr evName controller owner reqId rawAmt =
  let normVault = T.toLower vaultAddr
      tranche
        | normVault == T.toLower seniorAddr = "senior"
        | normVault == T.toLower juniorAddr = "junior"
        | otherwise = "unknown"
      isRedeem = "Redeem" `T.isInfixOf` evName
      actionKind = if isRedeem then "redeem_request" else "deposit_request"
   in TxLpVaultAction
        { tlvaLogIndex = logIdx
        , tlvaVaultAddress = normVault
        , tlvaTranche = tranche
        , tlvaActionKind = actionKind
        , tlvaEventName = evName
        , tlvaRequestId = Just reqId
        , tlvaAssetsAmount = if isRedeem then Nothing else Just rawAmt
        , tlvaSharesAmount = if isRedeem then Just rawAmt else Nothing
        , tlvaOwner = Just (T.toLower owner)
        , tlvaController = Just (T.toLower controller)
        , tlvaFrom = Nothing
        , tlvaTo = Nothing
        }

buildLpVaultTransferAction
  :: Text
  -> Text
  -> Integer
  -> Text
  -> Text
  -> Text
  -> Text
  -> TxLpVaultAction
buildLpVaultTransferAction seniorAddr juniorAddr logIdx vaultAddr fromAddr toAddr sharesAmt =
  let normVault = T.toLower vaultAddr
      normFrom = T.toLower fromAddr
      normTo = T.toLower toAddr
      zeroAddr = "0x0000000000000000000000000000000000000000" :: Text
      tranche
        | normVault == T.toLower seniorAddr = "senior"
        | normVault == T.toLower juniorAddr = "junior"
        | otherwise = "unknown"
      (actionKind, evName, ownerAddr)
        | normFrom == zeroAddr = ("shares_minted", "SharesMinted", Just normTo)
        | normTo == zeroAddr = ("shares_burned", "SharesBurned", Just normFrom)
        | otherwise = ("share_transfer", "ShareTransfer", Just normTo)
   in TxLpVaultAction
        { tlvaLogIndex = logIdx
        , tlvaVaultAddress = normVault
        , tlvaTranche = tranche
        , tlvaActionKind = actionKind
        , tlvaEventName = evName
        , tlvaRequestId = Nothing
        , tlvaAssetsAmount = Nothing
        , tlvaSharesAmount = Just sharesAmt
        , tlvaOwner = ownerAddr
        , tlvaController = Nothing
        , tlvaFrom = Just normFrom
        , tlvaTo = Just normTo
        }

computeGasUtilizationBps :: Integer -> Integer -> Maybe Int
computeGasUtilizationBps actualWei maxWei
  | maxWei <= 0 || actualWei < 0 = Nothing
  | otherwise = Just (fromInteger ((actualWei * 10000 + maxWei `div` 2) `div` maxWei))

fetchTransactionCommittedOrders :: Connection -> Integer -> Text -> Text -> IO [CommittedOrderRow]
fetchTransactionCommittedOrders conn chainId router txHash =
  query
    conn
    "SELECT order_id, account, side, commit_block_number, commit_timestamp, \
    \  terminal_tx_hash, terminal_block_number, terminal_timestamp, terminal_status, terminal_reason, \
    \  failure_reason, failed_constraint, execution_mode, execution_price, execution_oracle_price, \
    \  execution_oracle_frozen, oracle_min_publish_time, oracle_max_publish_time \
    \FROM perps_orders \
    \WHERE chain_id = ? AND order_router = ? AND commit_tx_hash = ? \
    \ORDER BY order_id ASC \
    \LIMIT 100"
    (chainId, router, txHash)

fetchTransactionMarginActions
  :: Connection
  -> Integer
  -> Text
  -> [(Text, Text, Maybe Integer, Maybe Integer, Text, Integer, Integer, Integer)]
  -- ^ (activityType, account, orderId, amountAssets, txHash, blockNumber, logIndex, timestamp)
  -> IO (Map.Map (Text, Integer) MarginActionContext)
fetchTransactionMarginActions conn chainId router targets = do
  let addMarginTargets = [t | t@("Add margin", _, _, _, _, _, _, _) <- targets]
      fundingTargets = [t | t@(act, _, _, _, _, _, _, _) <- targets, act == "Deposit" || act == "Withdraw"]
      cleanupTargets = [t | t@("Cleaned up expired order", _, _, _, _, _, _, _) <- targets]

  -- 1. Add margin context via chronological position reconstruction
  addMarginPairs <-
    if null addMarginTargets
      then pure []
      else do
        let accts = nub [T.toLower acct | (_, acct, _, _, _, _, _, _) <- addMarginTargets]
        byAcct <-
          Map.fromList
            <$> forM accts (\acct -> do
                  rows <- fromMaybe [] <$> safeIo (fetchWalletPositionActivity conn chainId router acct)
                  pure (acct, rows)
              )
        pure
          [ ((txHash, logIdx), MarginAddAction ctx)
          | (_, acct, _, mAmt, txHash, blk, logIdx, _) <- addMarginTargets
          , let normAcct = T.toLower acct
                acctRows = Map.findWithDefault [] normAcct byAcct
                lifecycles = reconstructPositionLifecycles 0 Nothing Nothing acctRows
          , Just ctx <- [buildAddMarginContext txHash logIdx (fromMaybe 0 mAmt) lifecycles]
          , blk >= 0
          ]

  -- 2. Deposit / Withdraw funding context
  fundingPairs <-
    forM fundingTargets $ \(act, acct, _, mAmt, txHash, blk, logIdx, _) -> do
      let normAcct = T.toLower acct
      actorRows <-
        fromMaybe []
          <$> safeIo
            ( query
                conn
                "SELECT actor, data->>'payer' \
                \FROM perps_account_activity \
                \WHERE chain_id = ? AND release_router = ? AND tx_hash = ? AND log_index = ? \
                \LIMIT 1"
                (chainId, router, txHash, logIdx)
                :: IO [(Maybe Text, Maybe Text)]
            )
      aggRows <-
        fromMaybe []
          <$> safeIo
            ( query
                conn
                "SELECT \
                \  COALESCE(SUM(CASE WHEN activity_type = 'Deposit' THEN ABS(COALESCE(amount_assets, 0)) ELSE 0 END), 0)::TEXT, \
                \  COALESCE(SUM(CASE WHEN activity_type = 'Withdraw' THEN ABS(COALESCE(amount_assets, 0)) ELSE 0 END), 0)::TEXT, \
                \  COUNT(*)::INT \
                \FROM perps_account_activity \
                \WHERE chain_id = ? AND release_router = ? AND account = ? \
                \  AND activity_type IN ('Deposit', 'Withdraw') \
                \  AND (block_number < ? OR (block_number = ? AND log_index <= ?))"
                (chainId, router, normAcct, blk, blk, logIdx)
                :: IO [(String, String, Int)]
            )
      let mPayer =
            case actorRows of
              ((mAct, mDataPayer) : _) -> T.toLower <$> (mDataPayer <|> mAct)
              [] -> Nothing
          (totDep, totWdr, cnt) =
            case aggRows of
              ((dStr, wStr, c) : _) ->
                (fromMaybe 0 (readMaybe dStr), fromMaybe 0 (readMaybe wStr), c)
              [] -> (0, 0, 1)
          dir = if act == "Deposit" then "deposit" else "withdraw"
      pure
        ( (txHash, logIdx)
        , FundingAction
            FundingActionContext
              { facDirection = dir
              , facAmountAssets = fromMaybe 0 mAmt
              , facPayer = mPayer
              , facAsset = "USDG"
              , facTotalDepositsThroughTxAssets = totDep
              , facTotalWithdrawalsThroughTxAssets = totWdr
              , facNetDepositsThroughTxAssets = totDep - totWdr
              , facFundingTxCount = cnt
              }
        )

  -- 3. Cleaned up expired order context
  cleanupPairs <-
    forM cleanupTargets $ \(_, _, mOid, mAmt, txHash, _, logIdx, ts) -> do
      orderInfo <-
        case mOid of
          Nothing -> pure Nothing
          Just oid -> do
            oRows <-
              fromMaybe []
                <$> safeIo
                  ( query
                      conn
                      "SELECT commit_tx_hash, commit_block_number, commit_timestamp, \
                      \  terminal_tx_hash, terminal_timestamp, terminal_status, \
                      \  failure_reason, failed_constraint, cleanup_actor \
                      \FROM perps_orders \
                      \WHERE chain_id = ? AND order_router = ? AND order_id = ? \
                      \LIMIT 1"
                      (chainId, router, oid)
                      :: IO [(Maybe Text, Maybe Integer, Maybe Integer, Maybe Text, Maybe Integer, Text, Maybe Text, Maybe Text, Maybe Text)]
                  )
            pure (listToMaybe oRows)
      let ctx =
            case orderInfo of
              Just (cTx, cBlk, cTs, tTx, tTs, tStat, fReason, fConstr, cActor) ->
                ExpiredOrderCleanupContext
                  { eoccOrderId = mOid
                  , eoccRefundedAssets = mAmt
                  , eoccCleanupActor = T.toLower <$> cActor
                  , eoccCommitTxHash = cTx
                  , eoccCommitBlock = cBlk
                  , eoccCommitAt = cTs
                  , eoccTerminalTxHash = tTx
                  , eoccTerminalAt = tTs
                  , eoccTerminalStatus = Just tStat
                  , eoccFailureReason = fReason
                  , eoccFailedConstraint = fConstr
                  , eoccCommitToCleanupSeconds = (\ct -> max 0 (ts - ct)) <$> cTs
                  }
              Nothing ->
                ExpiredOrderCleanupContext
                  { eoccOrderId = mOid
                  , eoccRefundedAssets = mAmt
                  , eoccCleanupActor = Nothing
                  , eoccCommitTxHash = Nothing
                  , eoccCommitBlock = Nothing
                  , eoccCommitAt = Nothing
                  , eoccTerminalTxHash = Nothing
                  , eoccTerminalAt = Nothing
                  , eoccTerminalStatus = Nothing
                  , eoccFailureReason = Nothing
                  , eoccFailedConstraint = Nothing
                  , eoccCommitToCleanupSeconds = Nothing
                  }
      pure ((txHash, logIdx), ExpiredOrderCleanupAction ctx)

  pure (Map.fromList (addMarginPairs <> fundingPairs <> cleanupPairs))

fetchTransactionProtectionActions
  :: Connection
  -> Integer
  -> Text
  -> Text
  -> Text
  -> IO [TxProtectionAction]
fetchTransactionProtectionActions conn chainId router bookAddr txHash = do
  rows <-
    fromMaybe []
      <$> safeIo
        ( query
            conn
            "SELECT protection_id::TEXT, account, block_number::TEXT, log_index, event_name, snapshot \
            \FROM perps_protection_events \
            \WHERE chain_id = ? AND LOWER(book) = ? AND LOWER(transaction_hash) = ? \
            \ORDER BY log_index ASC \
            \LIMIT 50"
            (chainId, bookAddr, txHash)
            :: IO [(Text, Text, Text, Integer, Text, Value)]
        )
  let parsed =
        [ (logIdx, evName, T.toLower acct, prot)
        | (pid, acct, blkTxt, logIdx, evName, snap) <- rows
        , Just prot <- [parsePositionProtectionSnapshot pid (Just blkTxt) (Just txHash) snap]
        ]
      referencedOrderIds =
        nub $
          mapMaybe (\(_, _, _, p) -> lppParentOrderId p) parsed
            <> mapMaybe (\(_, _, _, p) -> lppLinkedOrderId p >>= readMaybe . T.unpack) parsed
  orderLookup <-
    if null referencedOrderIds
      then pure Map.empty
      else do
        oRows <-
          fromMaybe []
            <$> safeIo
              ( query
                  conn
                  "SELECT order_id, side, terminal_tx_hash, terminal_status, execution_price \
                  \FROM perps_orders \
                  \WHERE chain_id = ? AND order_router = ? AND order_id IN ?"
                  (chainId, router, In referencedOrderIds)
                  :: IO [(Integer, Maybe Int, Maybe Text, Text, Maybe Integer)]
              )
        pure (Map.fromList [(oid, (mSide, mTx, st, mPrice)) | (oid, mSide, mTx, st, mPrice) <- oRows])
  forM parsed $ \(logIdx, evName, acct, prot) -> do
    mTrigOracleId <-
      case lppTriggerPublishTime prot of
        Just pubTime -> do
          let mMark = lppTriggerMarkPrice prot >>= readMaybe . T.unpack
          mExact <- lookupOracleUpdateIdByPublishWindow conn Nothing pubTime mMark
          case mExact of
            Just uid -> pure (Just uid)
            Nothing -> lookupOracleUpdateIdNearTimestamp conn pubTime mMark Nothing Nothing
        Nothing -> pure Nothing
    let hydratedProt = prot {lppTriggerOracleUpdateId = mTrigOracleId}
        mParent = lppParentOrderId hydratedProt >>= (`Map.lookup` orderLookup)
        mLinked = (lppLinkedOrderId hydratedProt >>= readMaybe . T.unpack) >>= (`Map.lookup` orderLookup)
    pure
      TxProtectionAction
        { tpaLogIndex = logIdx
        , tpaEventName = evName
        , tpaAccount = acct
        , tpaProtection = hydratedProt
        , tpaParentOrderTxHash = mParent >>= (\(_, mTx, _, _) -> mTx)
        , tpaParentEntryPrice = mParent >>= (\(_, _, _, mP) -> mP)
        , tpaParentSide = mParent >>= (\(mS, _, _, _) -> sideText <$> mS)
        , tpaLinkedOrderTxHash = mLinked >>= (\(_, mTx, _, _) -> mTx)
        , tpaLinkedOrderStatus = mLinked >>= (\(_, _, st, _) -> Just st)
        , tpaLinkedExecutionPrice = mLinked >>= (\(_, _, _, mP) -> mP)
        }

fetchTransactionLpVaultSnapshot
  :: Connection
  -> Integer
  -> Text
  -> Integer
  -> IO (Maybe TxLpVaultSnapshot)
fetchTransactionLpVaultSnapshot conn chainId housePoolAddr targetBlock = do
  rows <-
    fromMaybe []
      <$> safeIo
        ( query
            conn
            "SELECT block_number::BIGINT, block_timestamp, mark_fresh, \
            \  senior_total_assets::TEXT, junior_total_assets::TEXT, \
            \  senior_share_price_wad::TEXT, junior_share_price_wad::TEXT \
            \FROM vault_performance_snapshots \
            \WHERE chain_id = ? AND LOWER(house_pool_address) = ? \
            \  AND block_number >= ? \
            \ORDER BY block_number ASC \
            \LIMIT 1"
            (chainId, T.toLower housePoolAddr, max 0 targetBlock)
            :: IO [(Integer, Integer, Bool, String, String, String, String)]
        )
  fallbackRows <-
    if null rows
      then
        fromMaybe []
          <$> safeIo
            ( query
                conn
                "SELECT block_number::BIGINT, block_timestamp, mark_fresh, \
                \  senior_total_assets::TEXT, junior_total_assets::TEXT, \
                \  senior_share_price_wad::TEXT, junior_share_price_wad::TEXT \
                \FROM vault_performance_snapshots \
                \WHERE chain_id = ? AND LOWER(house_pool_address) = ? \
                \  AND block_number <= ? \
                \ORDER BY block_number DESC \
                \LIMIT 1"
                (chainId, T.toLower housePoolAddr, max 0 targetBlock)
                :: IO [(Integer, Integer, Bool, String, String, String, String)]
            )
      else pure rows
  pure $ case listToMaybe fallbackRows of
    Just (blk, ts, fresh, srAssetsStr, jrAssetsStr, srPriceStr, jrPriceStr) -> do
      srAssets <- readMaybe srAssetsStr
      jrAssets <- readMaybe jrAssetsStr
      srPrice <- readMaybe srPriceStr
      jrPrice <- readMaybe jrPriceStr
      let totalAssets = srAssets + jrAssets
          srShare =
            if totalAssets > 0
              then Just (fromInteger ((srAssets * 10000 + totalAssets `div` 2) `div` totalAssets))
              else Nothing
      pure
        TxLpVaultSnapshot
          { tlvsBlockNumber = blk
          , tlvsBlockTimestamp = ts
          , tlvsMarkFresh = fresh
          , tlvsSeniorTotalAssets = srAssets
          , tlvsJuniorTotalAssets = jrAssets
          , tlvsSeniorShareBps = srShare
          , tlvsSeniorSharePriceWad = srPrice
          , tlvsJuniorSharePriceWad = jrPrice
          }
    Nothing -> Nothing

marginActionToJson :: MarginActionContext -> Value
marginActionToJson = \case
  MarginAddAction AddMarginContext {..} ->
    object
      [ "kind" .= ("add_margin" :: Text)
      , "positionId" .= amcPositionId
      , "side" .= amcSide
      , "positionSize" .= show amcPositionSize
      , "entryPrice" .= show amcEntryPrice
      , "entryNotionalAssets" .= show amcEntryNotionalAssets
      , "addedMarginAssets" .= show amcAddedMarginAssets
      , "marginBeforeAssets" .= show amcMarginBeforeAssets
      , "marginAfterAssets" .= show amcMarginAfterAssets
      , "leverageBeforeX100" .= amcLeverageBeforeX100
      , "leverageAfterX100" .= amcLeverageAfterX100
      , "liquidationPriceBefore" .= (show <$> amcLiquidationPriceBefore)
      , "liquidationPriceAfter" .= (show <$> amcLiquidationPriceAfter)
      , "liquidationBufferBeforeBps" .= amcLiquidationBufferBeforeBps
      , "liquidationBufferAfterBps" .= amcLiquidationBufferAfterBps
      , "liquidationBufferGainedBps" .= amcLiquidationBufferGainedBps
      , "openTxHash" .= amcOpenTxHash
      , "openOrderId" .= (show <$> amcOpenOrderId)
      ]
  FundingAction FundingActionContext {..} ->
    object
      [ "kind" .= ("funding" :: Text)
      , "direction" .= facDirection
      , "amountAssets" .= show facAmountAssets
      , "payer" .= facPayer
      , "asset" .= facAsset
      , "totalDepositsThroughTxAssets" .= show facTotalDepositsThroughTxAssets
      , "totalWithdrawalsThroughTxAssets" .= show facTotalWithdrawalsThroughTxAssets
      , "netDepositsThroughTxAssets" .= show facNetDepositsThroughTxAssets
      , "fundingTxCount" .= facFundingTxCount
      ]
  ExpiredOrderCleanupAction ExpiredOrderCleanupContext {..} ->
    object
      [ "kind" .= ("expired_order_cleanup" :: Text)
      , "orderId" .= (show <$> eoccOrderId)
      , "refundedAssets" .= (show <$> eoccRefundedAssets)
      , "cleanupActor" .= eoccCleanupActor
      , "commitTxHash" .= eoccCommitTxHash
      , "commitBlock" .= (show <$> eoccCommitBlock)
      , "commitAt" .= (isoTimestamp <$> eoccCommitAt)
      , "terminalTxHash" .= eoccTerminalTxHash
      , "terminalAt" .= (isoTimestamp <$> eoccTerminalAt)
      , "terminalStatus" .= eoccTerminalStatus
      , "failureReason" .= eoccFailureReason
      , "failedConstraint" .= eoccFailedConstraint
      , "commitToCleanupSeconds" .= eoccCommitToCleanupSeconds
      ]

committedOrderToJson :: Map.Map Integer Integer -> OrderProtectionsBundle -> CommittedOrderRow -> Value
committedOrderToJson orderOracleIds protBundle CommittedOrderRow {..} =
  let latencySecs = (\t c -> max 0 (t - c)) <$> corTerminalTimestamp <*> corCommitTimestamp
      latencyBlks = (\t c -> max 0 (t - c)) <$> corTerminalBlock <*> corCommitBlock
      mOrderProtections = buildOrderProtectionsForOrder protBundle corOrderId
      mOracleUpdateId = Map.lookup corOrderId orderOracleIds
   in object
        [ "orderId" .= show corOrderId
        , "account" .= corAccount
        , "side" .= (sideText <$> corSide)
        , "commitBlock" .= (show <$> corCommitBlock)
        , "commitAt" .= (isoTimestamp <$> corCommitTimestamp)
        , "terminalTxHash" .= corTerminalTxHash
        , "terminalBlock" .= (show <$> corTerminalBlock)
        , "terminalAt" .= (isoTimestamp <$> corTerminalTimestamp)
        , "terminalStatus" .= corTerminalStatus
        , "terminalReason" .= corTerminalReason
        , "failureReason" .= corFailureReason
        , "failedConstraint" .= corFailedConstraint
        , "executionMode" .= corExecutionMode
        , "executionPrice" .= (show <$> corExecutionPrice)
        , "oraclePrice" .= (show <$> corOraclePrice)
        , "oracleUpdateId" .= (show <$> mOracleUpdateId)
        , "oracleFrozen" .= corOracleFrozen
        , "latencySeconds" .= latencySecs
        , "latencyBlocks" .= latencyBlks
        , "orderProtections" .= mOrderProtections
        ]

txProtectionActionToJson :: TxProtectionAction -> Value
txProtectionActionToJson TxProtectionAction {..} =
  let LinkedPositionProtection {..} = tpaProtection
   in object
        [ "logIndex" .= tpaLogIndex
        , "eventName" .= tpaEventName
        , "account" .= tpaAccount
        , "protectionId" .= lppProtectionId
        , "status" .= lppStatus
        , "triggeredLeg" .= lppTriggeredLeg
        , "takeProfitTriggerPrice" .= lppTakeProfitTriggerPrice
        , "stopLossTriggerPrice" .= lppStopLossTriggerPrice
        , "triggerMarkPrice" .= lppTriggerMarkPrice
        , "triggerPublishTime" .= (isoTimestamp <$> lppTriggerPublishTime)
        , "triggerOracleUpdateId" .= (show <$> lppTriggerOracleUpdateId)
        , "triggerBountyAssets" .= lppTriggerBountyAssets
        , "armedBlock" .= lppArmedBlock
        , "updatedBlock" .= lppUpdatedBlock
        , "parentOrderId" .= (show <$> lppParentOrderId)
        , "parentOrderTxHash" .= tpaParentOrderTxHash
        , "parentEntryPrice" .= (show <$> tpaParentEntryPrice)
        , "parentSide" .= tpaParentSide
        , "linkedOrderId" .= lppLinkedOrderId
        , "linkedOrderTxHash" .= tpaLinkedOrderTxHash
        , "linkedOrderStatus" .= tpaLinkedOrderStatus
        , "linkedExecutionPrice" .= (show <$> tpaLinkedExecutionPrice)
        ]

txLpVaultActionToJson :: TxLpVaultAction -> Value
txLpVaultActionToJson TxLpVaultAction {..} =
  object
    [ "logIndex" .= tlvaLogIndex
    , "vaultAddress" .= tlvaVaultAddress
    , "tranche" .= tlvaTranche
    , "actionKind" .= tlvaActionKind
    , "eventName" .= tlvaEventName
    , "requestId" .= tlvaRequestId
    , "assetsAmount" .= tlvaAssetsAmount
    , "sharesAmount" .= tlvaSharesAmount
    , "owner" .= tlvaOwner
    , "controller" .= tlvaController
    , "from" .= tlvaFrom
    , "to" .= tlvaTo
    ]

txLpVaultSnapshotToJson :: TxLpVaultSnapshot -> Value
txLpVaultSnapshotToJson TxLpVaultSnapshot {..} =
  object
    [ "blockNumber" .= show tlvsBlockNumber
    , "observedAt" .= isoTimestamp tlvsBlockTimestamp
    , "markFresh" .= tlvsMarkFresh
    , "seniorTotalAssets" .= show tlvsSeniorTotalAssets
    , "juniorTotalAssets" .= show tlvsJuniorTotalAssets
    , "totalPoolAssets" .= show (tlvsSeniorTotalAssets + tlvsJuniorTotalAssets)
    , "seniorShareBps" .= tlvsSeniorShareBps
    , "seniorSharePriceWad" .= show tlvsSeniorSharePriceWad
    , "juniorSharePriceWad" .= show tlvsJuniorSharePriceWad
    ]

findWithPrev :: (a -> Bool) -> [a] -> Maybe (Maybe a, a)
findWithPrev predicate = go Nothing
  where
    go _ [] = Nothing
    go prev (x : xs)
      | predicate x = Just (prev, x)
      | otherwise = go (Just x) xs

sideText :: Int -> Text
sideText 0 = "long"
sideText 1 = "short"
sideText _ = "unknown"

nullableNumericIntegerField :: RowParser (Maybe Integer)
nullableNumericIntegerField =
  fieldWith $ \column raw ->
    case raw of
      Nothing -> pure Nothing
      Just bytes -> case readMaybe (BS8.unpack bytes) of
        Just integer -> pure $ Just integer
        Nothing -> returnError ConversionFailed column "Expected nullable integer NUMERIC column"

isoTimestamp :: Integer -> Text
isoTimestamp = T.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" . posixSecondsToUTCTime . fromIntegral

safeIo :: IO a -> IO (Maybe a)
safeIo action = do
  res <- try action
  case res of
    Right val -> pure (Just val)
    Left (err :: SomeException) ->
      case fromException err :: Maybe SomeAsyncException of
        Just asyncEx -> throwIO asyncEx
        Nothing -> pure Nothing
