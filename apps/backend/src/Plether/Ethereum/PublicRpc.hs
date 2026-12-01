module Plether.Ethereum.PublicRpc
  ( PublicRpcCall (..)
  , parsePublicRpc
  , publicRpcCost
  , handlePublicRpc
  ) where

import Control.Concurrent.Async (mapConcurrently)
import Control.Monad (replicateM, unless)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (Value (..), eitherDecode, object, (.=))
import qualified Data.Aeson.KeyMap as KM
import Data.Char (isHexDigit)
import Data.Foldable (toList)
import Data.List (nub)
import Data.Scientific (floatingOrInteger)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import Data.Time.Clock (getCurrentTime)
import qualified Data.Vector as V
import Network.HTTP.Types.Status (status400, status403, status413, status429, status503)
import Plether.AA.Kernel (kernelEntryPoint)
import qualified Plether.AA.Policy as Policy
import Plether.AA.ClientKey (pseudonymousClientKey)
import Plether.Ethereum.Client (EthClient, RpcError (..), rpcCall)
import Plether.Utils.Hex (hexToInteger)
import System.Timeout (timeout)
import Web.Scotty (ActionM, header, json, request, setHeader, status)

data PublicRpcCall = PublicRpcCall
  { prcId :: Value
  , prcMethod :: Text
  , prcParams :: Value
  } deriving stock (Eq, Show)

-- Browser requests are deliberately narrower than the authenticated internal
-- router: no debug/admin methods, state overrides, notifications or open scans.
parsePublicRpc :: Value -> Either Text [PublicRpcCall]
parsePublicRpc input = do
  let values = case input of Array xs -> toList xs; value -> [value]
  unless (not (null values) && length values <= 20) $ Left "Invalid batch size"
  calls <- traverse parseCall values
  unless (length (nub $ map prcId calls) == length calls) $ Left "Duplicate request IDs"
  unless (publicRpcCost calls <= 20) $ Left "Batch work exceeds public limit"
  pure calls
 where
  parseCall (Object fields) = do
    unless (all (`elem` ["jsonrpc", "id", "method", "params"]) $ KM.keys fields) $ Left "Unknown request field"
    unless (KM.lookup "jsonrpc" fields == Just (String "2.0")) $ Left "Invalid JSON-RPC version"
    identifier <- maybe (Left "Request ID required") Right $ KM.lookup "id" fields
    unless (validId identifier) $ Left "Invalid request ID"
    method <- case KM.lookup "method" fields of Just (String value) -> Right value; _ -> Left "Method required"
    unless (method `elem` publicMethods) $ Left "Method not available on public RPC"
    params <- case KM.lookup "params" fields of
      Just (Array xs) -> Right xs
      Nothing | method `elem` zeroArgumentMethods -> Right V.empty
      _ -> Left "Array params required"
    unless (V.length params <= 4) $ Left "Too many params"
    bounded <- boundParams method params
    pure $ PublicRpcCall identifier method (Array bounded)
  parseCall _ = Left "Request must be an object"
  validId (String value) = not (T.null value) && T.length value <= 128
  validId (Number value) = case floatingOrInteger value :: Either Double Integer of
    Right integer -> abs integer <= 9007199254740991
    Left _ -> False
  validId _ = False

publicMethods :: [Text]
publicMethods =
  [ "eth_chainId", "net_version", "web3_clientVersion", "eth_syncing"
  , "eth_blockNumber", "eth_getBlockByNumber", "eth_getBlockByHash"
  , "eth_getTransactionByHash", "eth_getTransactionReceipt", "eth_getTransactionCount"
  , "eth_getBalance", "eth_getCode", "eth_getStorageAt", "eth_call", "eth_estimateGas"
  , "eth_gasPrice", "eth_feeHistory", "eth_maxPriorityFeePerGas", "eth_getLogs"
  , "eth_sendRawTransaction"
  ]

zeroArgumentMethods :: [Text]
zeroArgumentMethods =
  [ "eth_chainId", "net_version", "web3_clientVersion", "eth_syncing"
  , "eth_blockNumber", "eth_gasPrice", "eth_maxPriorityFeePerGas"
  ]

quantity :: Value -> Maybe Integer
quantity (String value)
  | Just digits <- T.stripPrefix "0x" value
  , not (T.null digits), T.length digits <= 16, T.all isHexDigit digits = Just $ hexToInteger digits
quantity _ = Nothing

-- One unit retains the original two-million-gas call budget. The deployless
-- maximum-size planner can request more work explicitly, without multiplying
-- the public batch or per-client/global rate budgets.
publicRpcCost :: [PublicRpcCall] -> Int
publicRpcCost = sum . map cost
 where
  cost PublicRpcCall {..}
    | prcMethod `elem` ["eth_call", "eth_estimateGas"]
    , Array params <- prcParams
    , Just (Object fields) <- params V.!? 0
    , Just gas <- KM.lookup "gas" fields >>= quantity = fromInteger $ max 1 ((gas + 1999999) `div` 2000000)
    | otherwise = 1

boundParams :: Text -> V.Vector Value -> Either Text (V.Vector Value)
boundParams method params
  | method `elem` ["eth_call", "eth_estimateGas"] = do
      unless (V.length params >= 1 && V.length params <= 2) $ Left "State overrides are not public"
      transaction <- case params V.!? 0 of Just (Object fields) -> Right fields; _ -> Left "Transaction required"
      let gasLimit
            | method == "eth_call" = 10_000_000
            | isWalletOperationEstimate transaction = 6_000_000
            | otherwise = 2_000_000
          defaultGas
            | method == "eth_call" && isMulticall3Aggregate3 transaction = String "0x989680"
            | otherwise = String "0x1e8480"
      case KM.lookup "gas" transaction of
        Nothing -> pure ()
        Just gas -> unless (maybe False (<= gasLimit) $ quantity gas) $ Left "Call gas exceeds public limit"
      pure $ params V.// [(0, Object $ KM.insert "gas" (maybe defaultGas id $ KM.lookup "gas" transaction) transaction)]
  | method == "eth_getLogs" = do
      fields <- case toList params of [Object value] -> Right value; _ -> Left "One log filter required"
      unless (KM.member "address" fields) $ Left "Log address required"
      case KM.lookup "blockHash" fields of
        Just (String hash) | T.length hash == 66 -> pure params
        _ -> do
          from <- maybe (Left "Explicit log range required") Right $ KM.lookup "fromBlock" fields >>= quantity
          to <- maybe (Left "Explicit log range required") Right $ KM.lookup "toBlock" fields >>= quantity
          unless (to >= from && to - from < 1000) $ Left "Public log range exceeds 1000 blocks"
          pure params
  | method == "eth_feeHistory" = do
      count <- maybe (Left "Fee history count required") Right $ params V.!? 0 >>= quantity
      unless (count > 0 && count <= 100) $ Left "Fee history exceeds 100 blocks"
      pure params
  | otherwise = pure params

-- Wallet-paid confirmation estimates the exact EntryPoint v0.9 handleOps
-- transaction. Only that zero-value entry point may opt into the larger budget.
isWalletOperationEstimate :: KM.KeyMap Value -> Bool
isWalletOperationEstimate transaction =
  case (KM.lookup "to" transaction, KM.lookup "data" transaction) of
    (Just (String target), Just (String calldata)) ->
      T.toLower target == kernelEntryPoint
        && "0x765e827f" `T.isPrefixOf` T.toLower calldata
        && all (`notElem` KM.keys transaction) ["input", "authorizationList"]
        && maybe True ((== Just 0) . quantity) (KM.lookup "value" transaction)
    _ -> False

multicall3Address :: Text
multicall3Address = "0xca11bde05977b3631167028862be2a173976ca11"

-- Read-only Multicall3.aggregate3 batches carry kilobytes of calldata whose
-- Arbitrum L1 poster gas scales with Ethereum L1 base fees and routinely
-- exceeds the 2M default even when L2 execution stays well below it.
isMulticall3Aggregate3 :: KM.KeyMap Value -> Bool
isMulticall3Aggregate3 transaction =
  case (KM.lookup "to" transaction, KM.lookup "data" transaction) of
    (Just (String target), Just (String calldata)) ->
      T.toLower target == multicall3Address
        && "0x82ad56cb" `T.isPrefixOf` T.toLower calldata
        && all (`notElem` KM.keys transaction) ["input", "authorizationList"]
        && maybe True ((== Just 0) . quantity) (KM.lookup "value" transaction)
    _ -> False

handlePublicRpc :: Integer -> Maybe Text -> EthClient -> Policy.RateLimiter -> ActionM ()
handlePublicRpc chainId expected client limits = do
  setHeader "Cache-Control" "no-store"
  supplied <- fmap TL.toStrict <$> header "X-Plether-AA-Proxy-Token"
  ip <- fmap TL.toStrict <$> header "CF-Connecting-IP"
  let authenticated = maybe False (\secret -> maybe False (Policy.constantTimeTextEq secret) supplied) expected
  if chainId /= 421614 || not authenticated
    then status status403 >> json (rpcFailure Null (-32001) "Forbidden")
    else case (expected, ip >>= Policy.validateClientIp) of
      (Just secret, Just trustedIp) -> do
        now <- liftIO getCurrentTime
        admitted <- liftIO $ Policy.checkRateLimit limits now ("public-rpc-body:" <> pseudonymousClientKey secret trustedIp) 1200
        if not admitted then limited else do
          req <- request
          body <- liftIO $ Policy.readBoundedRequestBody 65536 req
          case body of
            Left _ -> status status413 >> json (rpcFailure Null (-32600) "Request too large")
            Right bytes -> case eitherDecode bytes of
              Left _ -> invalid
              Right value -> case parsePublicRpc value of
                Left _ -> invalid
                Right calls -> do
                  allowed <- liftIO $ and <$> replicateM (publicRpcCost calls) (Policy.checkRateLimit limits now ("public-rpc-call:" <> pseudonymousClientKey secret trustedIp) 1800)
                  global <- liftIO $ and <$> replicateM (publicRpcCost calls) (Policy.checkRateLimit limits now "public-rpc-global" 36000)
                  if not (allowed && global) then limited else do
                    result <- liftIO $ timeout 15000000 $ mapConcurrently relay calls
                    case result of
                      Nothing -> status status503 >> json (rpcFailure Null (-32002) "RPC unavailable; reconcile transaction hashes before retrying")
                      Just replies -> json $ case value of Array _ -> Array $ V.fromList replies; _ -> head replies
      _ -> invalid
 where
  invalid = status status400 >> json (rpcFailure Null (-32600) "Invalid public RPC request")
  limited = status status429 >> setHeader "Retry-After" "60" >> json (rpcFailure Null (-32005) "RPC rate limit exceeded")
  relay PublicRpcCall {..} = do
    result <- rpcCall client prcMethod prcParams
    pure $ case result of
      Right value -> object ["jsonrpc" .= ("2.0" :: Text), "id" .= prcId, "result" .= value]
      Left (RpcNodeError code message details) -> object
        ["jsonrpc" .= ("2.0" :: Text), "id" .= prcId, "error" .= object
          (["code" .= code, "message" .= T.take 512 message] <> maybe [] (\value -> ["data" .= value]) details)]
      Left _ -> rpcFailure prcId (-32002) "RPC unavailable; reconcile transaction hashes before retrying"

rpcFailure :: Value -> Int -> Text -> Value
rpcFailure identifier code message = object
  ["jsonrpc" .= ("2.0" :: Text), "id" .= identifier, "error" .= object ["code" .= code, "message" .= message]]
