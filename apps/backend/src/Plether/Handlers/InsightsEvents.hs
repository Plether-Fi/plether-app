module Plether.Handlers.InsightsEvents
  ( OnchainEventSource (..)
  , OnchainEventItem (..)
  , EventCursor (..)
  , eventSourceText
  , clampEventLimit
  , protocolCategoryEvents
  , classifyShareTransferEvent
  , resolveContractLabel
  , eventItemToJson
  , getProtocolEventsResponse
  , getLiquidityEventsResponse
  , getWalletEventsResponse
  , getExecutionEventsResponse
  ) where

import Control.Exception (SomeAsyncException, SomeException, fromException, throwIO, try)
import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson.KeyMap as KM
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime, defaultTimeLocale, formatTime, getCurrentTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Database.PostgreSQL.Simple (Connection, In (..), query)
import Plether.Config (Config (..))
import Plether.Database (DbPool, withDb)
import qualified Plether.Perps.Manifest as Manifest
import Plether.Types (ApiError, ApiResponse, mkResponse)

data OnchainEventSource
  = SourcePerps
  | SourceProtection
  | SourceVault
  deriving stock (Eq, Show)

eventSourceText :: OnchainEventSource -> Text
eventSourceText = \case
  SourcePerps -> "perps"
  SourceProtection -> "protection"
  SourceVault -> "vault"

data OnchainEventItem = OnchainEventItem
  { oeiId :: Text
  , oeiSource :: OnchainEventSource
  , oeiEventName :: Text
  , oeiContractAddress :: Text
  , oeiContractLabel :: Text
  , oeiTxHash :: Text
  , oeiBlockNumber :: Integer
  , oeiLogIndex :: Integer
  , oeiOccurredAt :: Maybe Text
  , oeiAccount :: Maybe Text
  , oeiOrderId :: Maybe Text
  , oeiData :: Value
  }
  deriving stock (Eq, Show)

data EventCursor = EventCursor
  { ecBeforeBlock :: Integer
  , ecBeforeLog :: Integer
  }
  deriving stock (Eq, Show)

zeroAddress :: Text
zeroAddress = "0x0000000000000000000000000000000000000000"

clampEventLimit :: Int -> Int
clampEventLimit n
  | n <= 0 = 50
  | n > 150 = 150
  | otherwise = n

isoUtc :: UTCTime -> Text
isoUtc = T.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ"

isoEpoch :: Integer -> Text
isoEpoch secs = isoUtc (posixSecondsToUTCTime (fromIntegral secs))

protocolCategoryEvents :: Text -> Maybe [Text]
protocolCategoryEvents raw =
  case T.toLower (T.strip raw) of
    "" -> Nothing
    "all" -> Nothing
    "orders" -> Just ["OrderCommitted", "IntentRegistered", "OrderFinalized", "OrderExecuted"]
    "positions" -> Just ["PositionOpened", "PositionClosed", "PositionLiquidated", "MarginAdded"]
    "settlement" -> Just ["ActionChargeSettled", "ActionRebateSettled", "FrozenCloseSpreadSettled", "Transfer"]
    "failures" -> Just ["OrderFailed", "PositionLiquidated", "FrozenCloseSpreadSettled"]
    _ -> Nothing

classifyShareTransferEvent :: Text -> Text -> Text
classifyShareTransferEvent fromAddr toAddr
  | T.toLower fromAddr == zeroAddress = "SharesMinted"
  | T.toLower toAddr == zeroAddress = "SharesBurned"
  | otherwise = "ShareTransfer"

buildContractLabelMap :: Config -> Map.Map Text Text
buildContractLabelMap cfg =
  Map.fromList $
    map (\(a, l) -> (T.toLower a, l)) $
      filter (not . T.null . fst)
        [ (cfgPerpsOrderRouter cfg, "OrderRouter")
        , (cfgPerpsCfdEngine cfg, "CfdEngine")
        , (cfgPerpsMarginClearinghouse cfg, "MarginClearinghouse")
        , (fromMaybe Manifest.orderLifecycleBookAddress (cfgPerpsOrderLifecycleBook cfg), "OrderLifecycleBook")
        , (Manifest.positionProtectionBookAddress, "PositionProtectionBook")
        , (cfgPerpsHousePool cfg, "HousePool")
        , (cfgVaultHistoryHousePoolAddress cfg, "HousePool")
        , (cfgVaultHistorySeniorVaultAddress cfg, "Senior Vault")
        , (cfgVaultHistoryJuniorVaultAddress cfg, "Junior Vault")
        , (Manifest.seniorVaultAddress, "Senior Vault")
        , (Manifest.juniorVaultAddress, "Junior Vault")
        , (cfgPerpsSettlementToken cfg, "USDG")
        , (cfgPerpsPletherOracle cfg, "PletherOracle")
        , (Manifest.emergencyPauseCoordinatorAddress, "PauseCoordinator")
        ]

resolveContractLabel :: Config -> Text -> Text
resolveContractLabel cfg addr =
  fromMaybe (shortHex addr) (Map.lookup (T.toLower addr) (buildContractLabelMap cfg))
  where
    shortHex h
      | T.length h <= 14 = h
      | otherwise = T.take 6 h <> "…" <> T.takeEnd 4 h

eventItemToJson :: OnchainEventItem -> Value
eventItemToJson OnchainEventItem {..} =
  object
    [ "id" .= oeiId
    , "source" .= eventSourceText oeiSource
    , "eventName" .= oeiEventName
    , "contractAddress" .= oeiContractAddress
    , "contractLabel" .= oeiContractLabel
    , "txHash" .= oeiTxHash
    , "blockNumber" .= show oeiBlockNumber
    , "logIndex" .= oeiLogIndex
    , "occurredAt" .= oeiOccurredAt
    , "account" .= oeiAccount
    , "orderId" .= oeiOrderId
    , "data" .= oeiData
    ]

buildEventsResponse :: Config -> UTCTime -> [OnchainEventItem] -> Bool -> Maybe EventCursor -> ApiResponse Value
buildEventsResponse cfg now items hasMore mCursor =
  let headBlock = case items of
        (x : _) -> oeiBlockNumber x
        [] -> 0
   in mkResponse headBlock (cfgPerpsChainId cfg) $
    object
      [ "network"
          .= object
            [ "chainId" .= cfgPerpsChainId cfg
            , "releaseVersion" .= Manifest.releaseVersion
            , "settlementAssetSymbol" .= ("USDG" :: Text)
            ]
      , "observedAt" .= isoUtc now
      , "events" .= map eventItemToJson items
      , "hasMore" .= hasMore
      , "nextCursor"
          .= fmap
            (\EventCursor {..} -> object ["beforeBlock" .= show ecBeforeBlock, "beforeLog" .= ecBeforeLog])
            mCursor
      ]

safeRead :: a -> IO a -> IO a
safeRead fallback action = do
  res <- try action
  case res of
    Right val -> pure val
    Left (err :: SomeException) ->
      case fromException err :: Maybe SomeAsyncException of
        Just asyncEx -> throwIO asyncEx
        Nothing -> pure fallback

-- | Raw perps_events row helper
type PerpsEventTuple =
  ( Text -- tx_hash
  , Integer -- block_number
  , Integer -- log_index
  , Integer -- timestamp
  , Text -- contract_address
  , Text -- event_name
  , Maybe Text -- account
  , Maybe Integer -- order_id
  , Value -- data
  )

tupleToPerpsEvent :: Config -> PerpsEventTuple -> OnchainEventItem
tupleToPerpsEvent cfg (txHash, blockNum, logIdx, ts, contractAddr, evName, mAcct, mOrderId, payload) =
  let normTx = T.toLower txHash
      normContract = T.toLower contractAddr
   in OnchainEventItem
        { oeiId = "perps:" <> normTx <> ":" <> T.pack (show logIdx)
        , oeiSource = SourcePerps
        , oeiEventName = evName
        , oeiContractAddress = normContract
        , oeiContractLabel = resolveContractLabel cfg normContract
        , oeiTxHash = normTx
        , oeiBlockNumber = blockNum
        , oeiLogIndex = logIdx
        , oeiOccurredAt = if ts > 0 then Just (isoEpoch ts) else Nothing
        , oeiAccount = fmap T.toLower mAcct
        , oeiOrderId = fmap (T.pack . show) mOrderId
        , oeiData = payload
        }

type ProtectionEventTuple =
  ( Text -- protection_id::text
  , Text -- account
  , Integer -- block_number
  , Integer -- log_index
  , Text -- transaction_hash
  , Text -- event_name
  , Value -- event_data
  , Value -- snapshot
  , Maybe Integer -- joined tx timestamp
  )

tupleToProtectionEvent :: Text -> ProtectionEventTuple -> OnchainEventItem
tupleToProtectionEvent bookAddr (protId, acct, blockNum, logIdx, txHash, evName, evData, snap, mTs) =
  let normTx = T.toLower txHash
      normBook = T.toLower bookAddr
      mergedData =
        case evData of
          Object km ->
            Object $
              KM.insert "protectionId" (String protId) $
                case snap of
                  Object skm ->
                    let withOrder = maybe id (KM.insert "parentOrderId") (KM.lookup "parentOrderId" skm)
                        withStatus = maybe id (KM.insert "status") (KM.lookup "statusName" skm)
                     in withOrder (withStatus km)
                  _ -> km
          other ->
            object ["protectionId" .= protId, "eventData" .= other]
   in OnchainEventItem
        { oeiId = "protection:" <> normTx <> ":" <> T.pack (show logIdx)
        , oeiSource = SourceProtection
        , oeiEventName = evName
        , oeiContractAddress = normBook
        , oeiContractLabel = "PositionProtectionBook"
        , oeiTxHash = normTx
        , oeiBlockNumber = blockNum
        , oeiLogIndex = logIdx
        , oeiOccurredAt = case mTs of
            Just ts | ts > 0 -> Just (isoEpoch ts)
            _ -> Nothing
        , oeiAccount = Just (T.toLower acct)
        , oeiOrderId = Just ("#" <> protId)
        , oeiData = mergedData
        }

type VaultRequestTuple =
  ( Text -- vault_address
  , Text -- event_name
  , Text -- controller_address
  , Text -- owner_address
  , Text -- request_id::text
  , Text -- raw_amount::text
  , Text -- tx_hash
  , Integer -- block_number::bigint
  , Integer -- log_index::bigint
  , Integer -- block_timestamp
  )

tupleToVaultRequestEvent :: Config -> VaultRequestTuple -> OnchainEventItem
tupleToVaultRequestEvent cfg (vaultAddr, evName, controller, owner, reqId, rawAmt, txHash, blockNum, logIdx, ts) =
  let normTx = T.toLower txHash
      normVault = T.toLower vaultAddr
   in OnchainEventItem
        { oeiId = "vault-req:" <> normTx <> ":" <> T.pack (show logIdx)
        , oeiSource = SourceVault
        , oeiEventName = evName
        , oeiContractAddress = normVault
        , oeiContractLabel = resolveContractLabel cfg normVault
        , oeiTxHash = normTx
        , oeiBlockNumber = blockNum
        , oeiLogIndex = logIdx
        , oeiOccurredAt = if ts > 0 then Just (isoEpoch ts) else Nothing
        , oeiAccount = Just (T.toLower owner)
        , oeiOrderId = Just ("#" <> reqId)
        , oeiData =
            object
              [ "requestId" .= reqId
              , "rawAmount" .= rawAmt
              , "owner" .= T.toLower owner
              , "controller" .= T.toLower controller
              ]
        }

type VaultTransferTuple =
  ( Text -- vault_address
  , Text -- from_address
  , Text -- to_address
  , Text -- amount::text
  , Text -- tx_hash
  , Integer -- block_number::bigint
  , Integer -- log_index::bigint
  , Integer -- block_timestamp
  )

tupleToVaultTransferEvent :: Config -> VaultTransferTuple -> OnchainEventItem
tupleToVaultTransferEvent cfg (vaultAddr, fromAddr, toAddr, amt, txHash, blockNum, logIdx, ts) =
  let normTx = T.toLower txHash
      normVault = T.toLower vaultAddr
      normFrom = T.toLower fromAddr
      normTo = T.toLower toAddr
      evName = classifyShareTransferEvent normFrom normTo
      primaryAccount
        | normFrom == zeroAddress = Just normTo
        | normTo == zeroAddress = Just normFrom
        | otherwise = Just normTo
   in OnchainEventItem
        { oeiId = "vault-xfer:" <> normTx <> ":" <> T.pack (show logIdx)
        , oeiSource = SourceVault
        , oeiEventName = evName
        , oeiContractAddress = normVault
        , oeiContractLabel = resolveContractLabel cfg normVault
        , oeiTxHash = normTx
        , oeiBlockNumber = blockNum
        , oeiLogIndex = logIdx
        , oeiOccurredAt = if ts > 0 then Just (isoEpoch ts) else Nothing
        , oeiAccount = primaryAccount
        , oeiOrderId = Nothing
        , oeiData =
            object
              [ "from" .= normFrom
              , "to" .= normTo
              , "shares" .= amt
              ]
        }

paginateMerged :: Int -> [OnchainEventItem] -> ([OnchainEventItem], Bool, Maybe EventCursor)
paginateMerged limit items =
  let sorted = sortOn (\e -> (Down (oeiBlockNumber e), Down (oeiLogIndex e))) items
      (page, rest) = splitAt limit sorted
      hasMore = not (null rest)
      cursor = case reverse page of
        (lastItem : _) | hasMore -> Just (EventCursor (oeiBlockNumber lastItem) (oeiLogIndex lastItem))
        _ -> Nothing
   in (page, hasMore, cursor)

-- | GET /api/insights/v1/protocol/events
getProtocolEventsResponse
  :: DbPool
  -> Config
  -> Maybe Text -- category
  -> Maybe Text -- exact eventName
  -> Maybe Text -- contractAddress
  -> Maybe Integer -- beforeBlock
  -> Maybe Integer -- beforeLog
  -> Int
  -> IO (Either ApiError (ApiResponse Value))
getProtocolEventsResponse pool cfg mCategory mEvent mContract mBeforeBlock mBeforeLog rawLimit = do
  now <- getCurrentTime
  let limit = clampEventLimit rawLimit
      fetchLimit = limit + 1
      chainId = cfgPerpsChainId cfg
      router = T.toLower (cfgPerpsOrderRouter cfg)
      mEventList = case fmap T.strip mEvent of
        Just ev | not (T.null ev) -> Just [ev]
        _ -> mCategory >>= protocolCategoryEvents
      mContractFilter = case fmap (T.toLower . T.strip) mContract of
        Just c | not (T.null c) -> Just c
        _ -> Nothing
  rows <-
    safeRead [] $
      withDb pool $ \conn ->
        queryProtocolEvents conn chainId router mEventList mContractFilter mBeforeBlock mBeforeLog fetchLimit
  let items = map (tupleToPerpsEvent cfg) rows
      (page, hasMore, cursor) = paginateMerged limit items
  pure $ Right $ buildEventsResponse cfg now page hasMore cursor

queryProtocolEvents
  :: Connection
  -> Integer
  -> Text
  -> Maybe [Text]
  -> Maybe Text
  -> Maybe Integer
  -> Maybe Integer
  -> Int
  -> IO [PerpsEventTuple]
queryProtocolEvents conn chainId router mEvents mContract mBeforeBlock mBeforeLog fetchLimit =
  case (mEvents, mContract, mBeforeBlock) of
    (Nothing, Nothing, Nothing) ->
      query
        conn
        "SELECT tx_hash, block_number, log_index, timestamp, contract_address, event_name, account, order_id, data \
        \FROM perps_events \
        \WHERE chain_id = ? AND release_router = ? \
        \ORDER BY block_number DESC, log_index DESC LIMIT ?"
        (chainId, router, fetchLimit)
    (Nothing, Nothing, Just bBlock) ->
      query
        conn
        "SELECT tx_hash, block_number, log_index, timestamp, contract_address, event_name, account, order_id, data \
        \FROM perps_events \
        \WHERE chain_id = ? AND release_router = ? \
        \  AND (block_number < ? OR (block_number = ? AND log_index < ?)) \
        \ORDER BY block_number DESC, log_index DESC LIMIT ?"
        (chainId, router, bBlock, bBlock, fromMaybe 0 mBeforeLog, fetchLimit)
    (Just evs, Nothing, Nothing) ->
      query
        conn
        "SELECT tx_hash, block_number, log_index, timestamp, contract_address, event_name, account, order_id, data \
        \FROM perps_events \
        \WHERE chain_id = ? AND release_router = ? AND event_name IN ? \
        \ORDER BY block_number DESC, log_index DESC LIMIT ?"
        (chainId, router, In evs, fetchLimit)
    (Just evs, Nothing, Just bBlock) ->
      query
        conn
        "SELECT tx_hash, block_number, log_index, timestamp, contract_address, event_name, account, order_id, data \
        \FROM perps_events \
        \WHERE chain_id = ? AND release_router = ? AND event_name IN ? \
        \  AND (block_number < ? OR (block_number = ? AND log_index < ?)) \
        \ORDER BY block_number DESC, log_index DESC LIMIT ?"
        (chainId, router, In evs, bBlock, bBlock, fromMaybe 0 mBeforeLog, fetchLimit)
    (Nothing, Just cAddr, Nothing) ->
      query
        conn
        "SELECT tx_hash, block_number, log_index, timestamp, contract_address, event_name, account, order_id, data \
        \FROM perps_events \
        \WHERE chain_id = ? AND release_router = ? AND LOWER(contract_address) = ? \
        \ORDER BY block_number DESC, log_index DESC LIMIT ?"
        (chainId, router, cAddr, fetchLimit)
    (Nothing, Just cAddr, Just bBlock) ->
      query
        conn
        "SELECT tx_hash, block_number, log_index, timestamp, contract_address, event_name, account, order_id, data \
        \FROM perps_events \
        \WHERE chain_id = ? AND release_router = ? AND LOWER(contract_address) = ? \
        \  AND (block_number < ? OR (block_number = ? AND log_index < ?)) \
        \ORDER BY block_number DESC, log_index DESC LIMIT ?"
        (chainId, router, cAddr, bBlock, bBlock, fromMaybe 0 mBeforeLog, fetchLimit)
    (Just evs, Just cAddr, Nothing) ->
      query
        conn
        "SELECT tx_hash, block_number, log_index, timestamp, contract_address, event_name, account, order_id, data \
        \FROM perps_events \
        \WHERE chain_id = ? AND release_router = ? AND event_name IN ? AND LOWER(contract_address) = ? \
        \ORDER BY block_number DESC, log_index DESC LIMIT ?"
        (chainId, router, In evs, cAddr, fetchLimit)
    (Just evs, Just cAddr, Just bBlock) ->
      query
        conn
        "SELECT tx_hash, block_number, log_index, timestamp, contract_address, event_name, account, order_id, data \
        \FROM perps_events \
        \WHERE chain_id = ? AND release_router = ? AND event_name IN ? AND LOWER(contract_address) = ? \
        \  AND (block_number < ? OR (block_number = ? AND log_index < ?)) \
        \ORDER BY block_number DESC, log_index DESC LIMIT ?"
        (chainId, router, In evs, cAddr, bBlock, bBlock, fromMaybe 0 mBeforeLog, fetchLimit)

-- | GET /api/insights/v1/liquidity/events
getLiquidityEventsResponse
  :: DbPool
  -> Config
  -> Maybe Text -- tranche: all | senior | junior
  -> Maybe Text -- category: all | requests | transfers
  -> Maybe Integer -- beforeBlock
  -> Maybe Integer -- beforeLog
  -> Int
  -> IO (Either ApiError (ApiResponse Value))
getLiquidityEventsResponse pool cfg mTranche mCategory mBeforeBlock mBeforeLog rawLimit = do
  now <- getCurrentTime
  let limit = clampEventLimit rawLimit
      fetchLimit = limit + 1
      chainId = cfgPerpsChainId cfg
      housePool = T.toLower (cfgVaultHistoryHousePoolAddress cfg)
      deployBlock = cfgVaultHistoryDeploymentBlock cfg
      seniorVault = T.toLower (cfgVaultHistorySeniorVaultAddress cfg)
      juniorVault = T.toLower (cfgVaultHistoryJuniorVaultAddress cfg)
      vaultAddrs = case fmap (T.toLower . T.strip) mTranche of
        Just "senior" -> [seniorVault]
        Just "junior" -> [juniorVault]
        _ -> [seniorVault, juniorVault]
      cat = maybe "all" (T.toLower . T.strip) mCategory
      wantRequests = cat == "" || cat == "all" || cat == "requests"
      wantTransfers = cat == "" || cat == "all" || cat == "transfers"

  reqItems <-
    if wantRequests
      then
        safeRead [] $
          withDb pool $ \conn -> do
            rows <- case mBeforeBlock of
              Nothing ->
                query
                  conn
                  "SELECT vault_address, event_name, controller_address, owner_address, \
                  \  request_id::text, raw_amount::text, tx_hash, block_number::bigint, \
                  \  log_index::bigint, block_timestamp \
                  \FROM vault_request_events \
                  \WHERE chain_id = ? AND house_pool_address = ? AND deployment_block = ? \
                  \  AND vault_address IN ? \
                  \ORDER BY block_number DESC, log_index DESC LIMIT ?"
                  (chainId, housePool, deployBlock, In vaultAddrs, fetchLimit)
                  :: IO [VaultRequestTuple]
              Just bBlock ->
                query
                  conn
                  "SELECT vault_address, event_name, controller_address, owner_address, \
                  \  request_id::text, raw_amount::text, tx_hash, block_number::bigint, \
                  \  log_index::bigint, block_timestamp \
                  \FROM vault_request_events \
                  \WHERE chain_id = ? AND house_pool_address = ? AND deployment_block = ? \
                  \  AND vault_address IN ? \
                  \  AND (block_number < ? OR (block_number = ? AND log_index < ?)) \
                  \ORDER BY block_number DESC, log_index DESC LIMIT ?"
                  (chainId, housePool, deployBlock, In vaultAddrs, bBlock, bBlock, fromMaybe 0 mBeforeLog, fetchLimit)
                  :: IO [VaultRequestTuple]
            pure (map (tupleToVaultRequestEvent cfg) rows)
      else pure []

  xferItems <-
    if wantTransfers
      then
        safeRead [] $
          withDb pool $ \conn -> do
            rows <- case mBeforeBlock of
              Nothing ->
                query
                  conn
                  "SELECT vault_address, from_address, to_address, amount::text, tx_hash, \
                  \  block_number::bigint, log_index::bigint, block_timestamp \
                  \FROM vault_share_transfers \
                  \WHERE chain_id = ? AND house_pool_address = ? AND deployment_block = ? \
                  \  AND vault_address IN ? \
                  \ORDER BY block_number DESC, log_index DESC LIMIT ?"
                  (chainId, housePool, deployBlock, In vaultAddrs, fetchLimit)
                  :: IO [VaultTransferTuple]
              Just bBlock ->
                query
                  conn
                  "SELECT vault_address, from_address, to_address, amount::text, tx_hash, \
                  \  block_number::bigint, log_index::bigint, block_timestamp \
                  \FROM vault_share_transfers \
                  \WHERE chain_id = ? AND house_pool_address = ? AND deployment_block = ? \
                  \  AND vault_address IN ? \
                  \  AND (block_number < ? OR (block_number = ? AND log_index < ?)) \
                  \ORDER BY block_number DESC, log_index DESC LIMIT ?"
                  (chainId, housePool, deployBlock, In vaultAddrs, bBlock, bBlock, fromMaybe 0 mBeforeLog, fetchLimit)
                  :: IO [VaultTransferTuple]
            pure (map (tupleToVaultTransferEvent cfg) rows)
      else pure []

  let (page, hasMore, cursor) = paginateMerged limit (reqItems <> xferItems)
  pure $ Right $ buildEventsResponse cfg now page hasMore cursor

-- | GET /api/insights/v1/wallets/:address/events
getWalletEventsResponse
  :: DbPool
  -> Config
  -> Text -- account address
  -> Maybe Text -- source: all | perps | protection | vault
  -> Maybe Integer -- beforeBlock
  -> Maybe Integer -- beforeLog
  -> Int
  -> IO (Either ApiError (ApiResponse Value))
getWalletEventsResponse pool cfg rawAddress mSource mBeforeBlock mBeforeLog rawLimit = do
  now <- getCurrentTime
  let limit = clampEventLimit rawLimit
      fetchLimit = limit + 1
      chainId = cfgPerpsChainId cfg
      router = T.toLower (cfgPerpsOrderRouter cfg)
      book = T.toLower Manifest.positionProtectionBookAddress
      housePool = T.toLower (cfgVaultHistoryHousePoolAddress cfg)
      deployBlock = cfgVaultHistoryDeploymentBlock cfg
      seniorVault = T.toLower (cfgVaultHistorySeniorVaultAddress cfg)
      juniorVault = T.toLower (cfgVaultHistoryJuniorVaultAddress cfg)
      account = T.toLower (T.strip rawAddress)
      src = maybe "all" (T.toLower . T.strip) mSource
      wantPerps = src == "" || src == "all" || src == "perps"
      wantProt = src == "" || src == "all" || src == "protection"
      wantVault = src == "" || src == "all" || src == "vault"

  perpsItems <-
    if wantPerps
      then
        safeRead [] $
          withDb pool $ \conn -> do
            rows <- case mBeforeBlock of
              Nothing ->
                query
                  conn
                  "SELECT tx_hash, block_number, log_index, timestamp, contract_address, event_name, account, order_id, data \
                  \FROM perps_events \
                  \WHERE chain_id = ? AND release_router = ? AND LOWER(account) = ? \
                  \ORDER BY block_number DESC, log_index DESC LIMIT ?"
                  (chainId, router, account, fetchLimit)
                  :: IO [PerpsEventTuple]
              Just bBlock ->
                query
                  conn
                  "SELECT tx_hash, block_number, log_index, timestamp, contract_address, event_name, account, order_id, data \
                  \FROM perps_events \
                  \WHERE chain_id = ? AND release_router = ? AND LOWER(account) = ? \
                  \  AND (block_number < ? OR (block_number = ? AND log_index < ?)) \
                  \ORDER BY block_number DESC, log_index DESC LIMIT ?"
                  (chainId, router, account, bBlock, bBlock, fromMaybe 0 mBeforeLog, fetchLimit)
                  :: IO [PerpsEventTuple]
            pure (map (tupleToPerpsEvent cfg) rows)
      else pure []

  protItems <-
    if wantProt
      then
        safeRead [] $
          withDb pool $ \conn -> do
            rows <- case mBeforeBlock of
              Nothing ->
                query
                  conn
                  "SELECT p.protection_id::text, p.account, p.block_number, p.log_index, \
                  \  p.transaction_hash, p.event_name, p.event_data, p.snapshot, \
                  \  COALESCE(\
                  \    (SELECT e.timestamp FROM perps_events e WHERE e.chain_id = p.chain_id AND e.tx_hash = p.transaction_hash LIMIT 1), \
                  \    CASE WHEN p.event_data->>'armedAt' ~ '^[0-9]+$' THEN (p.event_data->>'armedAt')::BIGINT ELSE NULL END, \
                  \    (SELECT e2.timestamp FROM perps_events e2 WHERE e2.chain_id = p.chain_id AND e2.block_number = p.block_number LIMIT 1), \
                  \    (SELECT EXTRACT(EPOCH FROM c.indexed_at)::BIGINT FROM perps_protection_checkpoints c WHERE c.chain_id = p.chain_id AND LOWER(c.book) = LOWER(p.book) AND c.block_number = p.block_number LIMIT 1), \
                  \    (SELECT e3.timestamp FROM perps_events e3 WHERE e3.chain_id = p.chain_id AND e3.block_number BETWEEN p.block_number - 200 AND p.block_number + 200 ORDER BY ABS(e3.block_number - p.block_number) ASC LIMIT 1)\
                  \  ) \
                  \FROM perps_protection_events p \
                  \WHERE p.chain_id = ? AND LOWER(p.book) = ? AND LOWER(p.account) = ? \
                  \ORDER BY p.block_number DESC, p.log_index DESC LIMIT ?"
                  (chainId, book, account, fetchLimit)
                  :: IO [ProtectionEventTuple]
              Just bBlock ->
                query
                  conn
                  "SELECT p.protection_id::text, p.account, p.block_number, p.log_index, \
                  \  p.transaction_hash, p.event_name, p.event_data, p.snapshot, \
                  \  COALESCE(\
                  \    (SELECT e.timestamp FROM perps_events e WHERE e.chain_id = p.chain_id AND e.tx_hash = p.transaction_hash LIMIT 1), \
                  \    CASE WHEN p.event_data->>'armedAt' ~ '^[0-9]+$' THEN (p.event_data->>'armedAt')::BIGINT ELSE NULL END, \
                  \    (SELECT e2.timestamp FROM perps_events e2 WHERE e2.chain_id = p.chain_id AND e2.block_number = p.block_number LIMIT 1), \
                  \    (SELECT EXTRACT(EPOCH FROM c.indexed_at)::BIGINT FROM perps_protection_checkpoints c WHERE c.chain_id = p.chain_id AND LOWER(c.book) = LOWER(p.book) AND c.block_number = p.block_number LIMIT 1), \
                  \    (SELECT e3.timestamp FROM perps_events e3 WHERE e3.chain_id = p.chain_id AND e3.block_number BETWEEN p.block_number - 200 AND p.block_number + 200 ORDER BY ABS(e3.block_number - p.block_number) ASC LIMIT 1)\
                  \  ) \
                  \FROM perps_protection_events p \
                  \WHERE p.chain_id = ? AND LOWER(p.book) = ? AND LOWER(p.account) = ? \
                  \  AND (p.block_number < ? OR (p.block_number = ? AND p.log_index < ?)) \
                  \ORDER BY p.block_number DESC, p.log_index DESC LIMIT ?"
                  (chainId, book, account, bBlock, bBlock, fromMaybe 0 mBeforeLog, fetchLimit)
                  :: IO [ProtectionEventTuple]
            pure (map (tupleToProtectionEvent book) rows)
      else pure []

  vaultItems <-
    if wantVault
      then
        safeRead [] $
          withDb pool $ \conn -> do
            rows <- case mBeforeBlock of
              Nothing ->
                query
                  conn
                  "SELECT vault_address, event_name, controller_address, owner_address, \
                  \  request_id::text, raw_amount::text, tx_hash, block_number::bigint, \
                  \  log_index::bigint, block_timestamp \
                  \FROM vault_request_events \
                  \WHERE chain_id = ? AND house_pool_address = ? AND deployment_block = ? \
                  \  AND vault_address IN (?, ?) \
                  \  AND (controller_address = ? OR owner_address = ?) \
                  \ORDER BY block_number DESC, log_index DESC LIMIT ?"
                  (chainId, housePool, deployBlock, seniorVault, juniorVault, account, account, fetchLimit)
                  :: IO [VaultRequestTuple]
              Just bBlock ->
                query
                  conn
                  "SELECT vault_address, event_name, controller_address, owner_address, \
                  \  request_id::text, raw_amount::text, tx_hash, block_number::bigint, \
                  \  log_index::bigint, block_timestamp \
                  \FROM vault_request_events \
                  \WHERE chain_id = ? AND house_pool_address = ? AND deployment_block = ? \
                  \  AND vault_address IN (?, ?) \
                  \  AND (controller_address = ? OR owner_address = ?) \
                  \  AND (block_number < ? OR (block_number = ? AND log_index < ?)) \
                  \ORDER BY block_number DESC, log_index DESC LIMIT ?"
                  (chainId, housePool, deployBlock, seniorVault, juniorVault, account, account, bBlock, bBlock, fromMaybe 0 mBeforeLog, fetchLimit)
                  :: IO [VaultRequestTuple]
            pure (map (tupleToVaultRequestEvent cfg) rows)
      else pure []

  let (page, hasMore, cursor) = paginateMerged limit (perpsItems <> protItems <> vaultItems)
  pure $ Right $ buildEventsResponse cfg now page hasMore cursor

-- | GET /api/insights/v1/execution/events
getExecutionEventsResponse
  :: DbPool
  -> Config
  -> Maybe Text -- category: all | protections | failures | frozen
  -> Maybe Integer -- beforeBlock
  -> Maybe Integer -- beforeLog
  -> Int
  -> IO (Either ApiError (ApiResponse Value))
getExecutionEventsResponse pool cfg mCategory mBeforeBlock mBeforeLog rawLimit = do
  now <- getCurrentTime
  let limit = clampEventLimit rawLimit
      fetchLimit = limit + 1
      chainId = cfgPerpsChainId cfg
      router = T.toLower (cfgPerpsOrderRouter cfg)
      book = T.toLower Manifest.positionProtectionBookAddress
      cat = maybe "all" (T.toLower . T.strip) mCategory
      wantProt = cat == "" || cat == "all" || cat == "protections"
      wantFail = cat == "" || cat == "all" || cat == "failures"
      wantFrozen = cat == "" || cat == "all" || cat == "frozen"

  protItems <-
    if wantProt
      then
        safeRead [] $
          withDb pool $ \conn -> do
            rows <- case mBeforeBlock of
              Nothing ->
                query
                  conn
                  "SELECT p.protection_id::text, p.account, p.block_number, p.log_index, \
                  \  p.transaction_hash, p.event_name, p.event_data, p.snapshot, \
                  \  COALESCE(\
                  \    (SELECT e.timestamp FROM perps_events e WHERE e.chain_id = p.chain_id AND e.tx_hash = p.transaction_hash LIMIT 1), \
                  \    CASE WHEN p.event_data->>'armedAt' ~ '^[0-9]+$' THEN (p.event_data->>'armedAt')::BIGINT ELSE NULL END, \
                  \    (SELECT e2.timestamp FROM perps_events e2 WHERE e2.chain_id = p.chain_id AND e2.block_number = p.block_number LIMIT 1), \
                  \    (SELECT EXTRACT(EPOCH FROM c.indexed_at)::BIGINT FROM perps_protection_checkpoints c WHERE c.chain_id = p.chain_id AND LOWER(c.book) = LOWER(p.book) AND c.block_number = p.block_number LIMIT 1), \
                  \    (SELECT e3.timestamp FROM perps_events e3 WHERE e3.chain_id = p.chain_id AND e3.block_number BETWEEN p.block_number - 200 AND p.block_number + 200 ORDER BY ABS(e3.block_number - p.block_number) ASC LIMIT 1)\
                  \  ) \
                  \FROM perps_protection_events p \
                  \WHERE p.chain_id = ? AND LOWER(p.book) = ? \
                  \ORDER BY p.block_number DESC, p.log_index DESC LIMIT ?"
                  (chainId, book, fetchLimit)
                  :: IO [ProtectionEventTuple]
              Just bBlock ->
                query
                  conn
                  "SELECT p.protection_id::text, p.account, p.block_number, p.log_index, \
                  \  p.transaction_hash, p.event_name, p.event_data, p.snapshot, \
                  \  COALESCE(\
                  \    (SELECT e.timestamp FROM perps_events e WHERE e.chain_id = p.chain_id AND e.tx_hash = p.transaction_hash LIMIT 1), \
                  \    CASE WHEN p.event_data->>'armedAt' ~ '^[0-9]+$' THEN (p.event_data->>'armedAt')::BIGINT ELSE NULL END, \
                  \    (SELECT e2.timestamp FROM perps_events e2 WHERE e2.chain_id = p.chain_id AND e2.block_number = p.block_number LIMIT 1), \
                  \    (SELECT EXTRACT(EPOCH FROM c.indexed_at)::BIGINT FROM perps_protection_checkpoints c WHERE c.chain_id = p.chain_id AND LOWER(c.book) = LOWER(p.book) AND c.block_number = p.block_number LIMIT 1), \
                  \    (SELECT e3.timestamp FROM perps_events e3 WHERE e3.chain_id = p.chain_id AND e3.block_number BETWEEN p.block_number - 200 AND p.block_number + 200 ORDER BY ABS(e3.block_number - p.block_number) ASC LIMIT 1)\
                  \  ) \
                  \FROM perps_protection_events p \
                  \WHERE p.chain_id = ? AND LOWER(p.book) = ? \
                  \  AND (p.block_number < ? OR (p.block_number = ? AND p.log_index < ?)) \
                  \ORDER BY p.block_number DESC, p.log_index DESC LIMIT ?"
                  (chainId, book, bBlock, bBlock, fromMaybe 0 mBeforeLog, fetchLimit)
                  :: IO [ProtectionEventTuple]
            pure (map (tupleToProtectionEvent book) rows)
      else pure []

  failItems <-
    if wantFail
      then
        safeRead [] $
          withDb pool $ \conn -> do
            rows <- case mBeforeBlock of
              Nothing ->
                query
                  conn
                  "SELECT tx_hash, block_number, log_index, timestamp, contract_address, event_name, account, order_id, data \
                  \FROM perps_events \
                  \WHERE chain_id = ? AND release_router = ? \
                  \  AND (event_name = 'OrderFailed' \
                  \       OR (event_name = 'OrderFinalized' AND COALESCE(data->>'status', '') <> 'Executed' AND COALESCE(data->>'status', '') <> '2')) \
                  \ORDER BY block_number DESC, log_index DESC LIMIT ?"
                  (chainId, router, fetchLimit)
                  :: IO [PerpsEventTuple]
              Just bBlock ->
                query
                  conn
                  "SELECT tx_hash, block_number, log_index, timestamp, contract_address, event_name, account, order_id, data \
                  \FROM perps_events \
                  \WHERE chain_id = ? AND release_router = ? \
                  \  AND (event_name = 'OrderFailed' \
                  \       OR (event_name = 'OrderFinalized' AND COALESCE(data->>'status', '') <> 'Executed' AND COALESCE(data->>'status', '') <> '2')) \
                  \  AND (block_number < ? OR (block_number = ? AND log_index < ?)) \
                  \ORDER BY block_number DESC, log_index DESC LIMIT ?"
                  (chainId, router, bBlock, bBlock, fromMaybe 0 mBeforeLog, fetchLimit)
                  :: IO [PerpsEventTuple]
            pure (map (tupleToPerpsEvent cfg) rows)
      else pure []

  frozenItems <-
    if wantFrozen
      then
        safeRead [] $
          withDb pool $ \conn -> do
            rows <- case mBeforeBlock of
              Nothing ->
                query
                  conn
                  "SELECT tx_hash, block_number, log_index, timestamp, contract_address, event_name, account, order_id, data \
                  \FROM perps_events \
                  \WHERE chain_id = ? AND release_router = ? \
                  \  AND event_name = 'FrozenCloseSpreadSettled' \
                  \ORDER BY block_number DESC, log_index DESC LIMIT ?"
                  (chainId, router, fetchLimit)
                  :: IO [PerpsEventTuple]
              Just bBlock ->
                query
                  conn
                  "SELECT tx_hash, block_number, log_index, timestamp, contract_address, event_name, account, order_id, data \
                  \FROM perps_events \
                  \WHERE chain_id = ? AND release_router = ? \
                  \  AND event_name = 'FrozenCloseSpreadSettled' \
                  \  AND (block_number < ? OR (block_number = ? AND log_index < ?)) \
                  \ORDER BY block_number DESC, log_index DESC LIMIT ?"
                  (chainId, router, bBlock, bBlock, fromMaybe 0 mBeforeLog, fetchLimit)
                  :: IO [PerpsEventTuple]
            pure (map (tupleToPerpsEvent cfg) rows)
      else pure []

  let (page, hasMore, cursor) = paginateMerged limit (protItems <> failItems <> frozenItems)
  pure $ Right $ buildEventsResponse cfg now page hasMore cursor
