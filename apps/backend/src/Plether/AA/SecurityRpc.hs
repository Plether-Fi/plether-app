module Plether.AA.SecurityRpc
  ( SecurityBlockHeader (..)
  , readAgreedSecurityBlock
  , readAgreedLatestSecurityBlock
  , readAgreedRecoveryAnchor
  , readAgreedSecurityHeaderAt
  , revalidateSecuritySnapshot
  , revalidateLatestSecuritySnapshot
  , validateSecurityHeaderTime
  , nativeMaxFeeAllowance
  , nativeAccountRateClientKey
  , forwardAlto
  , classifyAltoResult
  ) where

import Control.Concurrent.Async (concurrently)
import Control.Exception (try)
import Control.Monad (unless, when)
import Data.Aeson (Value (..), eitherDecodeStrict', encode, object, toJSON, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base16 as B16
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock.POSIX (getPOSIXTime)
import Network.HTTP.Client
  ( BodyReader
  , HttpException
  , Manager
  , Request (..)
  , RequestBody (..)
  , brRead
  , parseRequest
  , responseBody
  , responseHeaders
  , responseStatus
  , responseTimeoutMicro
  , withResponse
  )
import Network.HTTP.Types.Header (hRetryAfter)
import Network.HTTP.Types.Status (status200, statusCode)
import qualified Plether.AA.ContractErrors as ContractErrors
import qualified Plether.AA.Paymaster as Paymaster
import Plether.AA.Policy (ProxyFailure (..), unavailable)
import Plether.Ethereum.Client (EthClient, rpcCall)
import System.Timeout (timeout)

data SecurityBlockHeader = SecurityBlockHeader
  { sbhNumber :: Integer
  , sbhHash :: Text
  , sbhTimestamp :: Integer
  , sbhBaseFeePerGas :: Integer
  }
  deriving stock (Eq, Show)

gatewayMaxFutureSkewSeconds :: Integer
gatewayMaxFutureSkewSeconds = 60

maxAltoResponseBytes :: Int
maxAltoResponseBytes = 262_144

-- The account bucket must not vary with IP/client identity; otherwise an
-- attacker can rotate source addresses to multiply one account's allowance.
nativeAccountRateClientKey :: Text
nativeAccountRateClientKey = "0x" <> T.replicate 64 "0"

-- | Both providers must return the exact same explicit block header,
-- including baseFeePerGas.
nativeMaxFeeAllowance :: Integer -> Integer
nativeMaxFeeAllowance agreedBaseFee =
  min 10_000_000_000 $ max 1_000_000_000 $ agreedBaseFee * 3

readAgreedSecurityBlock
  :: Integer
  -> EthClient
  -> EthClient
  -> IO (Either Text SecurityBlockHeader)
readAgreedSecurityBlock = readFreshSecurityBlockAt "safe"

readAgreedLatestSecurityBlock :: EthClient -> EthClient -> IO (Either Text SecurityBlockHeader)
readAgreedLatestSecurityBlock = readFreshSecurityBlockAt "latest" 30

readFreshSecurityBlockAt :: Text -> Integer -> EthClient -> EthClient -> IO (Either Text SecurityBlockHeader)
readFreshSecurityBlockAt headTag maxLag primaryClient secondaryClient = do
  agreed <- readAgreedTaggedSecurityBlock headTag primaryClient secondaryClient
  now <- floor <$> getPOSIXTime
  pure $ agreed >>= \header -> validateSecurityHeaderTime maxLag now header >> pure header

-- A recovery anchor is a conservative start for historical logs. It can
-- predate the live snapshot by any amount; callers still attest live state.
readAgreedRecoveryAnchor :: EthClient -> EthClient -> SecurityBlockHeader -> IO (Maybe Integer)
readAgreedRecoveryAnchor primary secondary live = do
  safe <- readAnchor "safe"
  case safe of
    Just _ -> pure safe
    Nothing -> readAnchor "finalized"
 where
  readAnchor tag = do
    result <- timeout 600_000 $ readAgreedTaggedSecurityBlock tag primary secondary
    pure $ case result of
      Just (Right header)
        | sbhNumber header <= sbhNumber live
        , sbhTimestamp header <= sbhTimestamp live
        , sbhNumber header < sbhNumber live || header == live -> Just (sbhNumber header)
      _ -> Nothing

readAgreedTaggedSecurityBlock :: Text -> EthClient -> EthClient -> IO (Either Text SecurityBlockHeader)
readAgreedTaggedSecurityBlock headTag primaryClient secondaryClient = do
  (primaryHead, secondaryHead) <-
    concurrently (readSecurityHeader primaryClient headTag) (readSecurityHeader secondaryClient headTag)
  case (primaryHead, secondaryHead) of
    (Left err, _) -> pure $ Left $ "primary security RPC: " <> err
    (_, Left err) -> pure $ Left $ "secondary security RPC: " <> err
    (Right firstHead, Right secondHead)
      | firstHead == secondHead -> pure $ Right firstHead
      | otherwise -> do
          let agreedNumber = min (sbhNumber firstHead) (sbhNumber secondHead)
          agreed <- readAgreedSecurityHeaderAt primaryClient secondaryClient agreedNumber
          pure $ do
            header <- agreed
            when (sbhNumber firstHead == agreedNumber && firstHead /= header) $
              Left $ "primary " <> headTag <> " header disagrees with its explicit numeric header"
            when (sbhNumber secondHead == agreedNumber && secondHead /= header) $
              Left $ "secondary " <> headTag <> " header disagrees with its explicit numeric header"
            Right header

validateSecurityHeaderTime :: Integer -> Integer -> SecurityBlockHeader -> Either Text ()
validateSecurityHeaderTime maxSafeLag now header = do
  when (sbhTimestamp header < now - maxSafeLag) $
    Left "the dual-provider security snapshot is stale"
  when (sbhTimestamp header > now + gatewayMaxFutureSkewSeconds) $
    Left "the dual-provider security snapshot timestamp is in the future"

readAgreedSecurityHeaderAt
  :: EthClient
  -> EthClient
  -> Integer
  -> IO (Either Text SecurityBlockHeader)
readAgreedSecurityHeaderAt primaryClient secondaryClient blockNumber = do
  let blockTag = Paymaster.canonicalQuantity blockNumber
  (primary, secondary) <-
    concurrently (readSecurityHeader primaryClient blockTag) (readSecurityHeader secondaryClient blockTag)
  pure $ case (primary, secondary) of
    (Left err, _) -> Left $ "primary security RPC: " <> err
    (_, Left err) -> Left $ "secondary security RPC: " <> err
    (Right firstHeader, Right secondHeader)
      | firstHeader == secondHeader -> Right firstHeader
      | otherwise -> Left "security RPC providers disagree on the explicit block header"

revalidateSecuritySnapshot
  :: Integer
  -> EthClient
  -> EthClient
  -> SecurityBlockHeader
  -> IO (Either Text ())
revalidateSecuritySnapshot = revalidateSecuritySnapshotAt "safe"

revalidateLatestSecuritySnapshot :: EthClient -> EthClient -> SecurityBlockHeader -> IO (Either Text ())
revalidateLatestSecuritySnapshot = revalidateSecuritySnapshotAt "latest" 30

revalidateSecuritySnapshotAt
  :: Text
  -> Integer
  -> EthClient
  -> EthClient
  -> SecurityBlockHeader
  -> IO (Either Text ())
revalidateSecuritySnapshotAt headTag maxLag primaryClient secondaryClient captured = do
  let blockNumber = sbhNumber captured
  ((primaryHead, secondaryHead), current) <-
    concurrently
      (concurrently (readSecurityHeader primaryClient headTag) (readSecurityHeader secondaryClient headTag))
      (readAgreedSecurityHeaderAt primaryClient secondaryClient blockNumber)
  now <- floor <$> getPOSIXTime
  pure $ do
    firstHead <- primaryHead
    secondHead <- secondaryHead
    unless (sbhNumber firstHead >= blockNumber && sbhNumber secondHead >= blockNumber) $
      Left $ "a security provider's " <> headTag <> " head moved behind the authorization snapshot"
    when (sbhNumber firstHead == blockNumber && firstHead /= captured) $
      Left $ "primary " <> headTag <> " head disagrees with the authorization snapshot"
    when (sbhNumber secondHead == blockNumber && secondHead /= captured) $
      Left $ "secondary " <> headTag <> " head disagrees with the authorization snapshot"
    header <- current
    unless (header == captured) $
      Left "the agreed security block changed during request authorization"
    validateSecurityHeaderTime maxLag now header

readSecurityHeader :: EthClient -> Text -> IO (Either Text SecurityBlockHeader)
readSecurityHeader client blockTag = do
  result <- rpcCall client "eth_getBlockByNumber" $ toJSON [String blockTag, Bool False]
  pure $ case result of
    Right (Object blockObject) -> do
      number <- securityQuantity blockObject "number"
      case parseRpcQuantity blockTag of
        Just requested | number /= requested ->
          Left "security RPC returned a different explicit block number"
        _ -> Right ()
      blockHash <- case KM.lookup "hash" blockObject of
        Just (String value) | isFixedHex 32 value -> Right $ T.toLower value
        _ -> Left "security RPC returned an invalid block hash"
      timestamp <- securityQuantity blockObject "timestamp"
      baseFeePerGas <- securityQuantity blockObject "baseFeePerGas"
      Right $ SecurityBlockHeader number blockHash timestamp baseFeePerGas
    _ -> Left "security RPC could not read a block header"
 where
  securityQuantity :: KM.KeyMap Value -> Text -> Either Text Integer
  securityQuantity blockObject name =
    case KM.lookup (Key.fromText name) blockObject of
      Just (String value) ->
        maybe (Left $ "security RPC returned an invalid " <> name) Right $
          parseRpcQuantity value
      _ -> Left $ "security RPC omitted " <> name

forwardAlto
  :: Manager
  -> Text
  -> Text
  -> [Value]
  -> IO (Either ProxyFailure (Value, Maybe Text))
forwardAlto manager rpcUrl rpcMethod rpcParams = do
  -- Alto accepts numeric request IDs; string IDs fail its request schema.
  let payload =
        object
          [ "jsonrpc" .= ("2.0" :: Text)
          , "id" .= (1 :: Int)
          , "method" .= rpcMethod
          , "params" .= rpcParams
          ]
  result <- try @HttpException $ timeout 20_000_000 $ do
    base <- parseRequest $ T.unpack rpcUrl
    let upstreamRequest =
          base
            { method = "POST"
            , requestHeaders =
                [ ("Content-Type", "application/json")
                , ("Accept", "application/json")
                ]
            , requestBody = RequestBodyLBS $ encode payload
            , responseTimeout = responseTimeoutMicro 20_000_000
            , redirectCount = 0
            , checkResponse = \_ _ -> pure ()
            }
    withResponse upstreamRequest manager $ \response -> do
      bounded <- readBoundedAltoBody maxAltoResponseBytes $ responseBody response
      pure
        ( statusCode $ responseStatus response
        , bounded
        , lookup hRetryAfter $ responseHeaders response
        )
  pure $ case result of
    Left _ -> Left $ unavailable "BUNDLER_UNAVAILABLE" "Alto is temporarily unavailable"
    Right Nothing -> Left $ unavailable "BUNDLER_UNAVAILABLE" "Alto request timed out"
    Right (Just (httpStatus, _, _))
      | httpStatus < 200 || httpStatus >= 300 ->
          Left $ unavailable "BUNDLER_UNAVAILABLE" "Alto rejected the request at the HTTP layer"
    Right (Just (_, Left _, _)) ->
      Left $ unavailable "BUNDLER_UNAVAILABLE" "Alto returned an oversized response"
    Right (Just (_, Right body, retryAfterBytes)) ->
      case eitherDecodeStrict' body of
        Left _ ->
          Left $ unavailable "BUNDLER_UNAVAILABLE" "Alto returned an invalid response"
        Right (Object responseObject)
          | validAltoResponse responseObject ->
              Right
                ( Object responseObject
                , TE.decodeUtf8' <$> retryAfterBytes >>= either (const Nothing) Just
                )
        Right _ ->
          Left $ unavailable "BUNDLER_UNAVAILABLE" "Alto returned a mismatched response"

validAltoResponse :: KM.KeyMap Value -> Bool
validAltoResponse responseObject =
  KM.lookup "jsonrpc" responseObject == Just (String "2.0")
    && KM.lookup "id" responseObject == Just (Number 1)
    && case (KM.lookup "result" responseObject, KM.lookup "error" responseObject) of
      (Just _, Nothing) -> True
      (Nothing, Just (Object errorObject)) ->
        case (KM.lookup "code" errorObject, KM.lookup "message" errorObject) of
          (Just (Number _), Just (String message)) -> not $ T.null message
          _ -> False
      _ -> False

readBoundedAltoBody :: Int -> BodyReader -> IO (Either Text ByteString)
readBoundedAltoBody limit = go 0 []
 where
  go total chunks reader = do
    chunk <- brRead reader
    if BS.null chunk
      then pure $ Right $ BS.concat $ reverse chunks
      else do
        let nextTotal = total + BS.length chunk
        if nextTotal > limit
          then pure $ Left "Alto response exceeded size bound"
          else go nextTotal (chunk : chunks) reader

-- Never forward arbitrary upstream messages/data (which may contain calldata).
-- Only execution estimates interpret ERC-4337 rejection codes as deterministic;
-- transport/protocol failures and errors on other methods remain unavailable.
classifyAltoResult :: Text -> Value -> Either ProxyFailure Value
classifyAltoResult rpcMethod (Object fields)
  | Just result <- KM.lookup "result" fields = Right result
  | rpcMethod == "eth_estimateUserOperationGas"
  , Just (Object err) <- KM.lookup "error" fields
  , Just (Number code) <- KM.lookup "code" err
  , code `elem` map fromIntegral (-32521 : [-32507 .. -32500] :: [Int]) =
      let revertHex =
            if code == (-32521)
              then case KM.lookup "data" err of
                Just (String rawData) | Just _ <- ContractErrors.extractRevertSelectorHex rawData -> Just rawData
                _ -> case KM.lookup "message" err of
                  Just (String msg) -> ContractErrors.extractRevertHexFromAltoMessage msg
                  _ -> Nothing
              else Nothing
          (reason, message, mContractError, mSelector) = case revertHex >>= ContractErrors.decodeContractRevertHex of
            Just decoded ->
              ( ContractErrors.dceReasonCode decoded
              , ContractErrors.dceMessage decoded
              , Just (ContractErrors.dceErrorName decoded)
              , Just (ContractErrors.dceSelector decoded)
              )
            Nothing ->
              ( "SIMULATION_FAILED"
              , "The transaction was rejected during simulation. Refresh account state and review the action."
              , Nothing
              , revertHex >>= ContractErrors.extractRevertSelectorHex
              )
       in Left $ ProxyFailure status200 (truncate code) message reason False mContractError mSelector
classifyAltoResult _ _ = Left $ unavailable "BUNDLER_UNAVAILABLE" "Alto is temporarily unavailable"

parseRpcQuantity :: Text -> Maybe Integer
parseRpcQuantity raw =
  let value = T.toLower raw
      digits = T.drop 2 value
      validDigit char =
        (char >= '0' && char <= '9') || (char >= 'a' && char <= 'f')
      digitValue char
        | char <= '9' = fromIntegral $ fromEnum char - fromEnum '0'
        | otherwise = fromIntegral $ fromEnum char - fromEnum 'a' + 10
   in if T.isPrefixOf "0x" value
        && not (T.null digits)
        && T.length digits <= 64
        && T.all validDigit digits
        && (T.length digits == 1 || T.head digits /= '0')
        then Just $ T.foldl' (\total digit -> total * 16 + digitValue digit) 0 digits
        else Nothing

isFixedHex :: Int -> Text -> Bool
isFixedHex bytes value =
  case T.stripPrefix "0x" (T.toLower value) of
    Just digits | T.length digits == bytes * 2 ->
      case B16.decode (TE.encodeUtf8 digits) of
        Right decoded -> BS.length decoded == bytes
        Left _ -> False
    _ -> False
