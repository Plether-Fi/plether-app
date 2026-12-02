module Plether.AA.ChainProof
  ( BlockHeader (..)
  , UserOperationEvent (..)
  , UserOperationRevert (..)
  , ProviderResult (..)
  , readAgreedSafeBoundary
  , readAgreedBlock
  , readAgreedRuntimeCode
  , readAgreedUserOperationLogsAt
  , readAgreedUserOperationRevertsFor
  , verifyEventBlockHeaders
  , targetReachesSafeBoundary
  , boundariesRemainCanonical
  , validateDeploymentAnchor
  , validateTargetTimestamp
  , validateSafeHeadFreshness
  , parseUserOperationEventAt
  , parseUserOperationRevertAt
  , readRpcChainId
  ) where

import Control.Monad (foldM, unless, when)
import Data.Aeson (Value (..), object, toJSON, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base16 as B16
import Data.List (sortOn)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V
import Plether.Ethereum.Abi (decodeUint256, keccak256)
import Plether.Ethereum.Client (EthClient, rpcCall)
import Plether.Ethereum.LogRange (RpcFailureCategory (..), rpcFailureCategory, rpcFailureCode, scanLogRange)

data BlockHeader = BlockHeader
  { bhNumber :: Integer
  , bhHash :: Text
  , bhTimestamp :: Integer
  }
  deriving stock (Eq, Show)

data UserOperationEvent = UserOperationEvent
  { uoeHash :: Text
  , uoeSender :: Text
  , uoeNonce :: Integer
  , uoeTransactionHash :: Text
  , uoeBlockNumber :: Integer
  , uoeBlockHash :: Text
  , uoeLogIndex :: Integer
  , uoeSuccess :: Bool
  , uoeActualGasCost :: Integer
  , uoeActualGasUsed :: Integer
  , uoeRaw :: Value
  }
  deriving stock (Eq, Show)

data UserOperationRevert = UserOperationRevert
  { uorHash :: Text
  , uorSender :: Text
  , uorNonce :: Integer
  , uorTransactionHash :: Text
  , uorBlockNumber :: Integer
  , uorBlockHash :: Text
  , uorLogIndex :: Integer
  , uorRevertReason :: ByteString
  }
  deriving stock (Eq, Show)

data ProviderResult a
  = ProviderUnavailable Text
  | ProviderMismatch Text
  | ProviderAgreed a
  deriving stock (Eq, Show)

targetReachesSafeBoundary :: BlockHeader -> BlockHeader -> Either Text Bool
targetReachesSafeBoundary target safe
  | bhNumber safe < bhNumber target = Left "a provider safe boundary moved behind the verified target"
  | bhNumber safe == bhNumber target && safe /= target = Left "safe boundary conflicts with the verified target"
  | otherwise = Right $ safe == target

boundariesRemainCanonical
  :: BlockHeader
  -> BlockHeader
  -> BlockHeader
  -> BlockHeader
  -> Either Text ()
boundariesRemainCanonical expectedCursor expectedTarget actualCursor actualTarget = do
  unless (actualCursor == expectedCursor) $
    Left "cursor block changed while its event range was being read"
  unless (actualTarget == expectedTarget) $
    Left "target block changed while its event range was being read"

validateDeploymentAnchor
  :: Text
  -> Text
  -> BlockHeader
  -> ByteString
  -> ByteString
  -> Either Text ()
validateDeploymentAnchor expectedBlockHash expectedCodeHash deploymentHeader beforeCode deployedCode = do
  unless (T.toLower (bhHash deploymentHeader) == T.toLower expectedBlockHash) $
    Left "deployment anchor block hash does not match the configured start block hash"
  unless (BS.null beforeCode) $
    Left "paymaster runtime code existed before the configured deployment block"
  when (BS.null deployedCode || encodeHash deployedCode /= T.toLower expectedCodeHash) $
    Left "paymaster runtime code does not match the configured deployment hash"

readAgreedSafeBoundary
  :: EthClient
  -> EthClient
  -> IO (ProviderResult BlockHeader)
readAgreedSafeBoundary primaryClient secondaryClient = do
  primarySafe <- readBlock primaryClient "safe"
  secondarySafe <- readBlock secondaryClient "safe"
  case (primarySafe, secondarySafe) of
    (Left err, _) -> pure $ ProviderUnavailable $ "primary safe head: " <> err
    (_, Left err) -> pure $ ProviderUnavailable $ "secondary safe head: " <> err
    (Right firstHeader, Right secondHeader) -> do
      let boundaryNumber = min (bhNumber firstHeader) (bhNumber secondHeader)
      boundary <- readAgreedBlock primaryClient secondaryClient $ quantity boundaryNumber
      pure $ case boundary of
        ProviderAgreed header
          | bhNumber firstHeader == boundaryNumber && firstHeader /= header ->
              ProviderMismatch "primary advertised safe header disagrees with its numeric header"
          | bhNumber secondHeader == boundaryNumber && secondHeader /= header ->
              ProviderMismatch "secondary advertised safe header disagrees with its numeric header"
          | otherwise -> ProviderAgreed header
        other -> other

readAgreedBlock
  :: EthClient
  -> EthClient
  -> Text
  -> IO (ProviderResult BlockHeader)
readAgreedBlock primaryClient secondaryClient blockTag = do
  primary <- readBlock primaryClient blockTag
  secondary <- readBlock secondaryClient blockTag
  pure $ case (primary, secondary) of
    (Left err, _) -> ProviderUnavailable $ "primary block read: " <> err
    (_, Left err) -> ProviderUnavailable $ "secondary block read: " <> err
    (Right firstHeader, Right secondHeader)
      | firstHeader == secondHeader -> ProviderAgreed firstHeader
      | otherwise -> ProviderMismatch $ "providers disagree on block header " <> blockTag

readAgreedRuntimeCode
  :: EthClient
  -> EthClient
  -> Integer
  -> Text
  -> IO (ProviderResult ByteString)
readAgreedRuntimeCode primaryClient secondaryClient blockNumber address = do
  primary <- readRuntimeCode primaryClient
  secondary <- readRuntimeCode secondaryClient
  pure $ case (primary, secondary) of
    (Left err, _) -> ProviderUnavailable $ "primary deployment code read: " <> err
    (_, Left err) -> ProviderUnavailable $ "secondary deployment code read: " <> err
    (Right firstCode, Right secondCode)
      | firstCode == secondCode -> ProviderAgreed firstCode
      | otherwise -> ProviderMismatch "providers disagree on deployment runtime code"
 where
  readRuntimeCode client = do
    result <- rpcCall client "eth_getCode" $
      toJSON [String address, String $ quantity blockNumber]
    pure $ case result of
      Right (String codeText) ->
        maybe (Left "eth_getCode returned invalid hex") Right $ decodeHex codeText
      _ -> Left "eth_getCode RPC failed"

readAgreedUserOperationLogsAt
  :: EthClient
  -> EthClient
  -> Text
  -> Text
  -> Integer
  -> Integer
  -> IO (ProviderResult [UserOperationEvent])
readAgreedUserOperationLogsAt primaryClient secondaryClient entryPoint paymaster fromBlock toBlock = do
  primary <- readUserOperationLogsAt primaryClient entryPoint paymaster fromBlock toBlock
  secondary <- readUserOperationLogsAt secondaryClient entryPoint paymaster fromBlock toBlock
  pure $ case (primary, secondary) of
    (Left err, _) -> ProviderUnavailable $ "primary log scan: " <> err
    (_, Left err) -> ProviderUnavailable $ "secondary log scan: " <> err
    (Right firstEvents, Right secondEvents) ->
      either ProviderMismatch ProviderAgreed $
        agreeUserOperationLogs firstEvents secondEvents

agreeUserOperationLogs
  :: [UserOperationEvent]
  -> [UserOperationEvent]
  -> Either Text [UserOperationEvent]
agreeUserOperationLogs firstEvents secondEvents = do
  rejectDuplicates "primary" firstEvents
  rejectDuplicates "secondary" secondEvents
  let firstSorted = sortOn eventKey firstEvents
      secondSorted = sortOn eventKey secondEvents
  unless (map eventKey firstSorted == map eventKey secondSorted) $
    Left "reconciliation providers returned different own-paymaster event sets"
  Right firstSorted
 where
  rejectDuplicates label events = do
    unless (allUnique $ map eventIdentity events) $
      Left $ label <> " provider returned a duplicate log identity"
    unless (allUnique $ map (T.toLower . uoeHash) events) $
      Left $ label <> " provider returned a duplicate UserOperation hash"
  allUnique values = Set.size (Set.fromList values) == length values
  eventIdentity event = (T.toLower $ uoeBlockHash event, uoeLogIndex event)

eventKey
  :: UserOperationEvent
  -> (Text, Integer, Text, Integer, Text, Text, Integer, Bool, Integer, Integer)
eventKey event =
  ( T.toLower $ uoeBlockHash event
  , uoeLogIndex event
  , T.toLower $ uoeTransactionHash event
  , uoeBlockNumber event
  , T.toLower $ uoeHash event
  , T.toLower $ uoeSender event
  , uoeNonce event
  , uoeSuccess event
  , uoeActualGasCost event
  , uoeActualGasUsed event
  )

verifyEventBlockHeaders
  :: EthClient
  -> EthClient
  -> [UserOperationEvent]
  -> IO (ProviderResult ())
verifyEventBlockHeaders primaryClient secondaryClient events =
  foldM verifyOne (ProviderAgreed ()) $ Set.toList eventBlocks
 where
  eventBlocks =
    Set.fromList $
      map (\event -> (uoeBlockNumber event, T.toLower $ uoeBlockHash event)) events

  verifyOne failure@(ProviderUnavailable _) _ = pure failure
  verifyOne failure@(ProviderMismatch _) _ = pure failure
  verifyOne (ProviderAgreed ()) (blockNumber, expectedHash) = do
    headerResult <-
      readAgreedBlock primaryClient secondaryClient $ quantity blockNumber
    pure $ case headerResult of
      ProviderAgreed header
        | T.toLower (bhHash header) == expectedHash -> ProviderAgreed ()
        | otherwise ->
            ProviderMismatch "event block hash disagrees with the canonical numeric header"
      ProviderUnavailable err -> ProviderUnavailable err
      ProviderMismatch err -> ProviderMismatch err

validateTargetTimestamp :: Integer -> BlockHeader -> BlockHeader -> Either Text ()
validateTargetTimestamp wallClockSeconds cursorHeader targetHeader = do
  unless (bhTimestamp targetHeader >= bhTimestamp cursorHeader) $
    Left "safe target timestamp moved behind the canonical cursor timestamp"
  unless (bhTimestamp targetHeader <= wallClockSeconds + maxFutureBlockSkewSeconds) $
    Left "safe target timestamp is implausibly ahead of the reconciler clock"

validateSafeHeadFreshness :: Integer -> Integer -> BlockHeader -> Either Text ()
validateSafeHeadFreshness maxSafeLagSeconds wallClockSeconds safeHeader = do
  unless (bhTimestamp safeHeader >= wallClockSeconds - maxSafeLagSeconds) $
    Left "safe boundary timestamp is older than the configured maximum safe-head lag"
  unless (bhTimestamp safeHeader <= wallClockSeconds + maxFutureBlockSkewSeconds) $
    Left "safe boundary timestamp is implausibly ahead of the reconciler clock"

readBlock :: EthClient -> Text -> IO (Either Text BlockHeader)
readBlock client blockTag = do
  result <- rpcCall client "eth_getBlockByNumber" $ toJSON [String blockTag, Bool False]
  pure $ case result of
    Left _ -> Left "eth_getBlockByNumber RPC failed"
    Right (Object blockObject) -> do
      number <- requiredQuantity blockObject "number"
      case parseQuantity blockTag of
        Just requested | number /= requested ->
          Left "eth_getBlockByNumber returned a different block than requested"
        _ -> Right ()
      blockHash <- requiredHash blockObject "hash"
      timestamp <- requiredQuantity blockObject "timestamp"
      Right $ BlockHeader number blockHash timestamp
    _ -> Left "eth_getBlockByNumber returned an invalid block"

readUserOperationLogsAt
  :: EthClient
  -> Text
  -> Text
  -> Integer
  -> Integer
  -> IO (Either Text [UserOperationEvent])
readUserOperationLogsAt client entryPoint paymaster fromBlock toBlock = do
  result <- scanLogRange fetch fromBlock toBlock
  pure $ either (Left . rpcFailureCode) Right result
 where
  fetch first lastBlock = do
    result <- rpcCall client "eth_getLogs" $
      toJSON
        [ object
            [ "address" .= entryPoint
            , "fromBlock" .= quantity first
            , "toBlock" .= quantity lastBlock
            , "topics"
                .= [ String userOperationEventTopic
                   , Null
                   , Null
                   , String $ addressTopic paymaster
                   ]
            ]
        ]
    pure $ case result of
      Left err -> Left $ rpcFailureCategory err
      Right (Array values) ->
        either (const $ Left RpcInvalidResponse) Right $
          traverse (parseUserOperationEventAt entryPoint paymaster first lastBlock) (V.toList values)
      _ -> Left RpcInvalidResponse

parseUserOperationEventAt :: Text -> Text -> Integer -> Integer -> Value -> Either Text UserOperationEvent
parseUserOperationEventAt entryPoint expectedPaymaster fromBlock toBlock raw@(Object logObject) = do
  emittingAddress <- requiredText logObject "address"
  unless (T.toLower emittingAddress == T.toLower entryPoint) $
    Left "UserOperationEvent was not emitted by the reviewed EntryPoint"
  topics <- case KM.lookup "topics" logObject of
    Just (Array values) -> Right $ V.toList values
    _ -> Left "UserOperationEvent topics are missing"
  topicTexts <- traverse expectTopic topics
  unless
    ( length topicTexts == 4
        && head topicTexts == userOperationEventTopic
        && topicTexts !! 3 == addressTopic expectedPaymaster
    )
    $ Left "UserOperationEvent topic shape is invalid"
  unless (isAddressTopic $ topicTexts !! 2) $
    Left "UserOperationEvent sender topic is not a canonical address"
  operationHash <- case topicTexts of
    _ : hashValue : _ | isFixedHex 32 hashValue -> Right $ T.toLower hashValue
    _ -> Left "UserOperationEvent operation hash is invalid"
  sender <- case topicTexts of
    _ : _ : senderTopic : _ -> topicAddress senderTopic
    _ -> Left "UserOperationEvent sender topic is invalid"
  dataText <- requiredText logObject "data"
  dataBytes <- maybe (Left "UserOperationEvent data is invalid") Right $ decodeHex dataText
  unless (BS.length dataBytes == 128) $
    Left "UserOperationEvent data must contain four ABI words"
  success <- case decodeUint256 $ word 1 dataBytes of
    0 -> Right False
    1 -> Right True
    _ -> Left "UserOperationEvent success flag is non-canonical"
  transactionHash <- requiredHash logObject "transactionHash"
  blockNumber <- requiredQuantity logObject "blockNumber"
  unless (blockNumber >= fromBlock && blockNumber <= toBlock) $
    Left "UserOperationEvent block number is outside the requested safe range"
  blockHash <- requiredHash logObject "blockHash"
  logIndex <- requiredQuantity logObject "logIndex"
  removed <- case KM.lookup "removed" logObject of
    Nothing -> Right False
    Just (Bool value) -> Right value
    _ -> Left "UserOperationEvent removed flag is invalid"
  when removed $ Left "removed UserOperationEvent appeared in a safe range"
  Right $
    UserOperationEvent
      operationHash
      sender
      (decodeUint256 $ word 0 dataBytes)
      transactionHash
      blockNumber
      blockHash
      logIndex
      success
      (decodeUint256 $ word 2 dataBytes)
      (decodeUint256 $ word 3 dataBytes)
      raw
parseUserOperationEventAt _ _ _ _ _ = Left "UserOperationEvent must be an object"

-- | Read dual-provider agreed revert payloads strictly for the exact reverted
-- UserOperationEvents belonging to this paymaster. Never scans EntryPoint
-- globally for unrelated protocols' operations, and bounds payload slicing so
-- an oversized revert payload can never stall settlement.
readAgreedUserOperationRevertsFor
  :: EthClient
  -> EthClient
  -> Text
  -> [UserOperationEvent]
  -> IO [UserOperationRevert]
readAgreedUserOperationRevertsFor primaryClient secondaryClient entryPoint revertedEvents =
  fmap concat $ traverse readOne revertedEvents
 where
  readOne event = do
    primary <- readEventRevert primaryClient entryPoint event
    secondary <- readEventRevert secondaryClient entryPoint event
    pure $ case (primary, secondary) of
      (Right (Just a), Right (Just b)) | revertKey a == revertKey b -> [a]
      _ -> []
  revertKey r =
    ( T.toLower $ uorBlockHash r
    , uorLogIndex r
    , T.toLower $ uorTransactionHash r
    , uorBlockNumber r
    , T.toLower $ uorHash r
    , T.toLower $ uorSender r
    , uorNonce r
    , uorRevertReason r
    )

readEventRevert
  :: EthClient
  -> Text
  -> UserOperationEvent
  -> IO (Either Text (Maybe UserOperationRevert))
readEventRevert client entryPoint event = do
  primary <- fetchByTopic userOperationRevertReasonTopic
  case primary of
    Right (Just found) -> pure $ Right (Just found)
    Right Nothing -> fetchByTopic postOpRevertReasonTopic
    Left err -> pure $ Left err
 where
  blk = uoeBlockNumber event
  fetchByTopic topic = do
    result <- rpcCall client "eth_getLogs" $
      toJSON
        [ object
            [ "address" .= entryPoint
            , "fromBlock" .= quantity blk
            , "toBlock" .= quantity blk
            , "topics"
                .= [ String topic
                   , String $ T.toLower (uoeHash event)
                   , String $ addressTopic (uoeSender event)
                   ]
            ]
        ]
    pure $ case result of
      Left _ -> Left "eth_getLogs failed for revert reason"
      Right (Array values) ->
        let matches =
              [ parsed
              | Right parsed <- map (parseUserOperationRevertAt entryPoint blk blk) (V.toList values)
              , uorTransactionHash parsed == T.toLower (uoeTransactionHash event)
              , uorNonce parsed == uoeNonce event
              ]
         in Right $ case matches of
              found : _ -> Just found
              [] -> Nothing
      _ -> Left "invalid eth_getLogs response for revert reason"

parseUserOperationRevertAt :: Text -> Integer -> Integer -> Value -> Either Text UserOperationRevert
parseUserOperationRevertAt entryPoint fromBlock toBlock (Object logObject) = do
  emittingAddress <- requiredText logObject "address"
  unless (T.toLower emittingAddress == T.toLower entryPoint) $
    Left "UserOperationRevertReason was not emitted by the reviewed EntryPoint"
  topics <- case KM.lookup "topics" logObject of
    Just (Array values) -> Right $ V.toList values
    _ -> Left "UserOperationRevertReason topics are missing"
  topicTexts <- traverse expectTopic topics
  unless
    ( length topicTexts == 3
        && (head topicTexts == userOperationRevertReasonTopic || head topicTexts == postOpRevertReasonTopic)
    )
    $ Left "UserOperationRevertReason topic shape is invalid"
  operationHash <- case topicTexts of
    _ : hashValue : _ | isFixedHex 32 hashValue -> Right $ T.toLower hashValue
    _ -> Left "UserOperationRevertReason operation hash is invalid"
  sender <- case topicTexts of
    _ : _ : senderTopic : _ -> topicAddress senderTopic
    _ -> Left "UserOperationRevertReason sender topic is invalid"
  dataText <- requiredText logObject "data"
  dataBytes <- maybe (Left "UserOperationRevertReason data is invalid") Right $ decodeHex dataText
  unless (BS.length dataBytes >= 96) $
    Left "UserOperationRevertReason data is too short"
  let nonce = decodeUint256 $ word 0 dataBytes
      offset = decodeUint256 $ word 1 dataBytes
  unless (offset >= 64 && offset + 32 <= fromIntegral (BS.length dataBytes)) $
    Left "UserOperationRevertReason offset is out of bounds"
  let offsetInt = fromInteger offset
      reasonLen = decodeUint256 $ BS.take 32 $ BS.drop offsetInt dataBytes
      availableBytes = BS.drop (offsetInt + 32) dataBytes
  unless (offset + 32 + reasonLen <= fromIntegral (BS.length dataBytes)) $
    Left "UserOperationRevertReason payload length exceeds log data"
  -- Slice up to 256 bytes: enough for every custom error selector + arguments
  -- while preventing oversized payloads from inflating evidence storage.
  let cappedLen = fromInteger (min 256 reasonLen)
      revertBytes = BS.take cappedLen availableBytes
  transactionHash <- requiredHash logObject "transactionHash"
  blockNumber <- requiredQuantity logObject "blockNumber"
  unless (blockNumber >= fromBlock && blockNumber <= toBlock) $
    Left "UserOperationRevertReason block number is outside the requested range"
  blockHash <- requiredHash logObject "blockHash"
  logIndex <- requiredQuantity logObject "logIndex"
  removed <- case KM.lookup "removed" logObject of
    Nothing -> Right False
    Just (Bool value) -> Right value
    _ -> Left "UserOperationRevertReason removed flag is invalid"
  when removed $ Left "removed UserOperationRevertReason appeared in a safe range"
  Right $
    UserOperationRevert
      operationHash
      sender
      nonce
      transactionHash
      blockNumber
      blockHash
      logIndex
      revertBytes
parseUserOperationRevertAt _ _ _ _ = Left "UserOperationRevertReason must be an object"

readRpcChainId :: EthClient -> IO (Either Text Integer)
readRpcChainId client = do
  result <- rpcCall client "eth_chainId" $ toJSON ([] :: [Value])
  pure $ case result of
    Left _ -> Left "eth_chainId RPC failed"
    Right (String value) ->
      maybe (Left "eth_chainId returned an invalid quantity") Right $ parseQuantity value
    _ -> Left "eth_chainId returned an invalid result"

requiredText :: KM.KeyMap Value -> Text -> Either Text Text
requiredText objectValue keyName =
  case KM.lookup (Key.fromText keyName) objectValue of
    Just (String value) -> Right value
    _ -> Left $ "missing " <> keyName

requiredHash :: KM.KeyMap Value -> Text -> Either Text Text
requiredHash objectValue keyName = do
  value <- requiredText objectValue keyName
  if isFixedHex 32 value
    then Right $ T.toLower value
    else Left $ keyName <> " is not a 32-byte hash"

requiredQuantity :: KM.KeyMap Value -> Text -> Either Text Integer
requiredQuantity objectValue keyName = do
  value <- requiredText objectValue keyName
  maybe (Left $ keyName <> " is not a canonical quantity") Right $ parseQuantity value

expectTopic :: Value -> Either Text Text
expectTopic (String value) | isFixedHex 32 value = Right $ T.toLower value
expectTopic _ = Left "event topic is not a 32-byte value"

word :: Int -> ByteString -> ByteString
word index = BS.take 32 . BS.drop (index * 32)

addressTopic :: Text -> Text
addressTopic address = "0x" <> T.replicate 24 "0" <> T.drop 2 (T.toLower address)

isAddressTopic :: Text -> Bool
isAddressTopic topic =
  isFixedHex 32 topic
    && T.take 26 (T.toLower topic) == "0x" <> T.replicate 24 "0"

topicAddress :: Text -> Either Text Text
topicAddress topic
  | isAddressTopic topic = Right $ "0x" <> T.drop 26 (T.toLower topic)
  | otherwise = Left "event topic is not a canonical address"

parseQuantity :: Text -> Maybe Integer
parseQuantity raw =
  let value = T.toLower raw
      digits = T.drop 2 value
   in if T.isPrefixOf "0x" value
        && not (T.null digits)
        && T.length digits <= 64
        && T.all isHexChar digits
        && (T.length digits == 1 || T.head digits /= '0')
        then Just $ T.foldl' (\total digit -> total * 16 + hexDigit digit) 0 digits
        else Nothing

quantity :: Integer -> Text
quantity value = "0x" <> T.pack (showHex value "")

decodeHex :: Text -> Maybe ByteString
decodeHex value
  | not (T.isPrefixOf "0x" value) || odd (T.length $ T.drop 2 value) = Nothing
  | otherwise = either (const Nothing) Just $ B16.decode $ TE.encodeUtf8 $ T.drop 2 $ T.toLower value

encodeHash :: ByteString -> Text
encodeHash bytes = "0x" <> TE.decodeUtf8 (B16.encode $ keccak256 bytes)

isFixedHex :: Int -> Text -> Bool
isFixedHex bytes value = maybe False ((== bytes) . BS.length) $ decodeHex value

isHexChar :: Char -> Bool
isHexChar char =
  (char >= '0' && char <= '9')
    || (char >= 'a' && char <= 'f')
    || (char >= 'A' && char <= 'F')

hexDigit :: Char -> Integer
hexDigit char
  | char >= '0' && char <= '9' = fromIntegral $ fromEnum char - fromEnum '0'
  | char >= 'a' && char <= 'f' = fromIntegral $ fromEnum char - fromEnum 'a' + 10
  | otherwise = fromIntegral $ fromEnum char - fromEnum 'A' + 10

userOperationEventTopic :: Text
userOperationEventTopic =
  "0x" <> TE.decodeUtf8 (B16.encode $ keccak256 eventSignature)
 where
  eventSignature =
    "UserOperationEvent(bytes32,address,address,uint256,bool,uint256,uint256)"

userOperationRevertReasonTopic :: Text
userOperationRevertReasonTopic =
  "0x" <> TE.decodeUtf8 (B16.encode $ keccak256 "UserOperationRevertReason(bytes32,address,uint256,bytes)")

postOpRevertReasonTopic :: Text
postOpRevertReasonTopic =
  "0x" <> TE.decodeUtf8 (B16.encode $ keccak256 "PostOpRevertReason(bytes32,address,uint256,bytes)")

maxFutureBlockSkewSeconds :: Integer
maxFutureBlockSkewSeconds = 60

showHex :: Integer -> String -> String
showHex value suffix
  | value < 16 = ["0123456789abcdef" !! fromInteger value] <> suffix
  | otherwise = showHex (value `div` 16) (["0123456789abcdef" !! fromInteger (value `mod` 16)] <> suffix)
