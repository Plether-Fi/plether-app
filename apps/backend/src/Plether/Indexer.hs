module Plether.Indexer
  ( startIndexer
  , IndexerConfig (..)
  , LogFilterQuery (..)
  , buildLogFilterQueries
  , effectiveMaxBatchSize
  , fetchAdaptiveLogBatch
  , nextAdaptiveBatchSize
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (forM_, forever, when)
import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import Data.ByteString (ByteString)
import qualified Data.ByteString.Base16 as B16
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (nub, sortOn)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Network.HTTP.Client (Manager)
import Plether.Config (Addresses (..), Deployment (..))
import Plether.Database (DbPool, withDb)
import Plether.Database.Schema (getLastIndexedBlock, insertTransaction, setLastIndexedBlock)
import Plether.Ethereum.Client
  ( EthClient
  , RpcClientOptions (..)
  , RpcError (..)
  , newClientWithManager
  , rpcCall
  )
import Plether.Ethereum.LogRange
  ( RpcFailureCategory (..)
  , maxLogRangeBlocks
  , rpcFailureCategory
  )
import Plether.Indexer.Contracts
  ( EventSignature (esTopic)
  , morphoEventSignatures
  , protocolEventSignatures
  )
import Plether.Indexer.Events (EventLog (..), MorphoMarkets (..), ParsedEvent (..), parseEventLog)
import Plether.Logging (field, logErrorEvery, logInfo, logInfoEvery, logWarnEvery)
import Plether.Utils.Hex (hexToInteger, intToHex)

data IndexerConfig = IndexerConfig
  { icRpcUrl :: Text
  , icRpcAuthToken :: Maybe Text
  , icDeployments :: [Deployment]
  , icStartBlock :: Integer
  , icBatchSize :: Integer
  , icPollInterval :: Int
  }

data LogFilterQuery = LogFilterQuery
  { lfqAddresses :: [Text]
  , lfqTopics :: [[Text]]
  }
  deriving stock (Eq, Show)

zeroAddress :: Text
zeroAddress = "0x0000000000000000000000000000000000000000"

zeroTopic :: Text
zeroTopic = "0x0000000000000000000000000000000000000000000000000000000000000000"

effectiveMaxBatchSize :: Integer -> Integer
effectiveMaxBatchSize configured = min (max 1 configured) maxLogRangeBlocks

nextAdaptiveBatchSize :: Integer -> Integer -> Integer -> Integer -> Integer
nextAdaptiveBatchSize maxBatch currentBatch requestedSpan actualSpan
  | actualSpan < requestedSpan = max 1 actualSpan
  | actualSpan >= currentBatch = min maxBatch (currentBatch * 2)
  | otherwise = currentBatch

-- | Split protocol contracts from Morpho Blue so the global Morpho singleton
-- is always filtered by our configured Bear/Bull market IDs in topics[1].
buildLogFilterQueries :: [Addresses] -> [LogFilterQuery]
buildLogFilterQueries allAddrs =
  protocolQuery <> morphoQuery
  where
    protocolAddrs = dedupValidHex zeroAddress $ concatMap getProtocolContractAddresses allAddrs
    morphoAddrs = dedupValidHex zeroAddress $ map addrMorpho allAddrs
    morphoMarketIds =
      dedupValidHex zeroTopic $
        concatMap (\a -> [addrMorphoMarketBear a, addrMorphoMarketBull a]) allAddrs
    protocolQuery =
      [ LogFilterQuery protocolAddrs [map topicHex protocolEventSignatures]
      | not (null protocolAddrs)
      ]
    morphoQuery =
      [ LogFilterQuery morphoAddrs [map topicHex morphoEventSignatures, morphoMarketIds]
      | not (null morphoAddrs) && not (null morphoMarketIds)
      ]

-- | Fetch logs for [startBlock..targetEndBlock], halving only on recognized
-- RPC range/size limits so the indexer can commit monotonic progress even
-- across dense blocks while avoiding request amplification on outages.
fetchAdaptiveLogBatch
  :: Monad m
  => (Integer -> Integer -> m (Either RpcError [a]))
  -> Integer
  -> Integer
  -> m (Either RpcError (Integer, [a]))
fetchAdaptiveLogBatch fetch startBlock targetEndBlock
  | targetEndBlock < startBlock = pure $ Right (startBlock - 1, [])
  | otherwise = go targetEndBlock
  where
    go endBlock = do
      res <- fetch startBlock endBlock
      case res of
        Right logs -> pure $ Right (endBlock, logs)
        Left err
          | rpcFailureCategory err == RpcRangeLimit && startBlock < endBlock ->
              let midBlock = startBlock + (endBlock - startBlock) `div` 2
               in go midBlock
          | otherwise -> pure $ Left err

startIndexer :: Manager -> DbPool -> IndexerConfig -> IO ()
startIndexer manager pool cfg = do
  let maxBatch = effectiveMaxBatchSize (icBatchSize cfg)
  logInfo
    "ethereum_indexer_started"
    "Ethereum event indexer started"
    [ field "start_block" $ icStartBlock cfg
    , field "batch_size" maxBatch
    , field "poll_interval_ms" $ icPollInterval cfg `div` 1000
    ]
  reqIdRef <- newIORef 1
  batchSizeRef <- newIORef maxBatch
  client <-
    newClientWithManager
      manager
      reqIdRef
      (RpcClientOptions (icRpcUrl cfg) (icRpcAuthToken cfg) "core-indexer")
  forever $ do
    result <- try @SomeException $ runIndexerLoop pool cfg client batchSizeRef
    case result of
      Left err -> do
        logErrorEvery
          60
          "ethereum_indexer_iteration_failed"
          "Ethereum indexer iteration failed"
          [field "error" $ show err]
        threadDelay (icPollInterval cfg * 2)
      Right () -> pure ()

runIndexerLoop :: DbPool -> IndexerConfig -> EthClient -> IORef Integer -> IO ()
runIndexerLoop pool cfg client batchSizeRef = do
  lastBlock <- withDb pool getLastIndexedBlock
  let startBlock = max (icStartBlock cfg) (lastBlock + 1)

  eCurrentBlock <- getCurrentBlockNumber client
  case eCurrentBlock of
    Left err -> do
      logWarnEvery
        60
        "ethereum_indexer_head_fetch_failed"
        "Ethereum indexer could not fetch the current block"
        [field "error" err]
      threadDelay (icPollInterval cfg)
    Right currentBlock -> do
      if startBlock > currentBlock
        then threadDelay (icPollInterval cfg)
        else do
          currentBatch <- readIORef batchSizeRef
          let maxBatch = effectiveMaxBatchSize (icBatchSize cfg)
              clampedBatch = min maxBatch (max 1 currentBatch)
              requestedEnd = min (startBlock + clampedBatch - 1) currentBlock
              allAddrs = map deployAddresses (icDeployments cfg)
              filterQueries = buildLogFilterQueries allAddrs
          eLogs <-
            fetchAdaptiveLogBatch
              (fetchFilterQueries client filterQueries)
              startBlock
              requestedEnd
          case eLogs of
            Left err -> do
              logWarnEvery
                60
                "ethereum_indexer_logs_fetch_failed"
                "Ethereum indexer could not fetch event logs"
                [ field "from_block" startBlock
                , field "to_block" requestedEnd
                , field "batch_size" clampedBatch
                , field "error" $ T.pack $ show err
                ]
              threadDelay (icPollInterval cfg)
            Right (actualEnd, logs) -> do
              let bearContracts = nub $ concatMap (\a -> [addrStakingBear a, addrLeverageRouter a]) allAddrs
                  bullContracts = nub $ concatMap (\a -> [addrStakingBull a, addrBullLeverageRouter a]) allAddrs
                  morphoMarkets = MorphoMarkets
                    { mmBearMarketIds = nub $ map addrMorphoMarketBear allAddrs
                    , mmBullMarketIds = nub $ map addrMorphoMarketBull allAddrs
                    }

              forM_ logs $ \evLog -> do
                let mParsed = parseEventLog evLog bearContracts bullContracts morphoMarkets
                case mParsed of
                  Nothing -> pure ()
                  Just parsed -> do
                    timestamp <- getBlockTimestamp client (elBlockNumber evLog)
                    withDb pool $ \conn ->
                      insertTransaction conn
                        (elTxHash evLog)
                        (elBlockNumber evLog)
                        timestamp
                        (peUserAddress parsed)
                        (peTxType parsed)
                        (peSide parsed)
                        "success"
                        (peData parsed)

              withDb pool $ \conn -> setLastIndexedBlock conn actualEnd
              let requestedSpan = requestedEnd - startBlock + 1
                  actualSpan = actualEnd - startBlock + 1
                  nextBatch = nextAdaptiveBatchSize maxBatch clampedBatch requestedSpan actualSpan
              writeIORef batchSizeRef nextBatch
              logInfoEvery
                300
                "ethereum_indexer_progress"
                "Ethereum event indexer advanced"
                [ field "from_block" startBlock
                , field "to_block" actualEnd
                , field "chain_head_block" currentBlock
                , field "event_count" $ length logs
                , field "batch_size" nextBatch
                ]

              when (actualEnd < currentBlock) $
                runIndexerLoop pool cfg client batchSizeRef

getProtocolContractAddresses :: Addresses -> [Text]
getProtocolContractAddresses addrs =
  [ addrSyntheticSplitter addrs
  , addrCurvePool addrs
  , addrZapRouter addrs
  , addrStakingBear addrs
  , addrStakingBull addrs
  , addrLeverageRouter addrs
  , addrBullLeverageRouter addrs
  ]

dedupValidHex :: Text -> [Text] -> [Text]
dedupValidHex zeroValue =
  nub . filter (\x -> not (T.null x) && x /= zeroValue) . map normalizeHex

normalizeHex :: Text -> Text
normalizeHex raw =
  let stripped = T.toLower (T.strip raw)
   in if T.null stripped || "0x" `T.isPrefixOf` stripped
        then stripped
        else "0x" <> stripped

topicHex :: EventSignature -> Text
topicHex sig = "0x" <> TE.decodeUtf8 (B16.encode (esTopic sig))

getCurrentBlockNumber :: EthClient -> IO (Either Text Integer)
getCurrentBlockNumber client = do
  result <- rpcCall client "eth_blockNumber" $ Aeson.toJSON ([] :: [Value])
  pure $ case result of
    Left err -> Left $ T.pack $ show err
    Right (String hex) -> Right $ hexToInteger $ T.drop 2 hex
    Right _ -> Left "Expected hex string"

getBlockTimestamp :: EthClient -> Integer -> IO Integer
getBlockTimestamp client blockNum = do
  result <-
    rpcCall
      client
      "eth_getBlockByNumber"
      (Aeson.toJSON [String $ "0x" <> intToHex blockNum, Bool False])
  case result of
    Right (Object obj) ->
      case KM.lookup (Key.fromText "timestamp") obj of
        Just (String ts) -> pure $ hexToInteger $ T.drop 2 ts
        _ -> pure 0
    _ -> pure 0

fetchFilterQueries :: EthClient -> [LogFilterQuery] -> Integer -> Integer -> IO (Either RpcError [EventLog])
fetchFilterQueries _ [] _ _ = pure (Right [])
fetchFilterQueries client queries fromBlock toBlock = go queries []
  where
    go [] acc = pure $ Right (sortOn elBlockNumber (concat (reverse acc)))
    go (q : qs) acc = do
      res <- getLogsForFilter client q fromBlock toBlock
      case res of
        Left err -> pure (Left err)
        Right logs -> go qs (logs : acc)

getLogsForFilter :: EthClient -> LogFilterQuery -> Integer -> Integer -> IO (Either RpcError [EventLog])
getLogsForFilter client filterQuery fromBlock toBlock = do
  let topicsJson = map (map String) (lfqTopics filterQuery)
      params = Aeson.toJSON
        [ object
            [ "address" .= lfqAddresses filterQuery
            , "topics" .= topicsJson
            , "fromBlock" .= ("0x" <> intToHex fromBlock)
            , "toBlock" .= ("0x" <> intToHex toBlock)
            ]
        ]
  result <- rpcCall client "eth_getLogs" params
  pure $ case result of
    Left err -> Left err
    Right (Array arr) -> Right $ map parseLogEntry (toVec arr)
    Right _ -> Left $ RpcJsonError "Expected array of logs"
  where
    toVec v = foldr (:) [] v

parseLogEntry :: Value -> EventLog
parseLogEntry = \case
  Object obj ->
    EventLog
      { elTxHash = getString "transactionHash" obj
      , elBlockNumber = getHexInt "blockNumber" obj
      , elAddress = getString "address" obj
      , elTopics = map decodeHex $ getStringArray "topics" obj
      , elData = decodeHex $ getString "data" obj
      }
  _ -> EventLog "" 0 "" [] ""

getString :: Text -> Aeson.Object -> Text
getString key obj = case KM.lookup (Key.fromText key) obj of
  Just (String s) -> s
  _ -> ""

getHexInt :: Text -> Aeson.Object -> Integer
getHexInt key obj = case KM.lookup (Key.fromText key) obj of
  Just (String s) -> hexToInteger $ T.drop 2 s
  _ -> 0

getStringArray :: Text -> Aeson.Object -> [Text]
getStringArray key obj = case KM.lookup (Key.fromText key) obj of
  Just (Array arr) -> [s | String s <- foldr (:) [] arr]
  _ -> []

decodeHex :: Text -> ByteString
decodeHex txt =
  let stripped = if T.isPrefixOf "0x" txt then T.drop 2 txt else txt
  in case B16.decode (TE.encodeUtf8 $ T.toLower stripped) of
    Right bs -> bs
    Left _ -> ""
