module Plether.Ethereum.PublicRpcSpec (spec) where

import Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar)
import Data.Aeson (Value (..), object, toJSON, encode, eitherDecode, (.=))
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as LBS
import Data.Either (isLeft)
import Data.IORef (newIORef, atomicModifyIORef', modifyIORef', readIORef)
import qualified Data.Text as T
import Plether.AA.Kernel (kernelEntryPoint)
import Plether.Ethereum.PublicRpc
import Plether.Ethereum.Client (newClient)
import Plether.AA.Policy (newRateLimiter)
import qualified Network.HTTP.Client as HTTP
import Network.HTTP.Types (status200, statusCode)
import Network.Wai (responseLBS, strictRequestBody)
import Network.Wai.Handler.Warp (testWithApplication)
import Web.Scotty (scottyApp, post)
import Test.Hspec

call :: Value -> T.Text -> [Value] -> Value
call identifier method params = object
  ["jsonrpc" .= ("2.0" :: T.Text), "id" .= identifier, "method" .= method, "params" .= params]

spec :: Spec
spec = describe "bounded browser execution RPC" $ do
  it "authenticates before upstream access, bounds the body, and correlates batch replies" $ do
    count <- newIORef (0 :: Int)
    let upstream req respond = do
          modifyIORef' count (+1)
          bytes <- strictRequestBody req
          case eitherDecode bytes of
            Right (Object fields) -> do
              KM.lookup "params" fields `shouldBe` Just (toJSON ([] :: [Value]))
              respond $ responseLBS status200 [] $ encode $ object
                ["jsonrpc" .= ("2.0" :: T.Text), "id" .= KM.lookup "id" fields, "result" .= ("0x66eee" :: T.Text)]
            other -> error $ "Expected JSON-RPC object, got: " <> show other
    testWithApplication (pure upstream) $ \upstreamPort -> do
      client <- newClient $ "http://127.0.0.1:" <> T.pack (show upstreamPort)
      limits <- newRateLimiter
      app <- scottyApp $ post "/rpc" $ handlePublicRpc 421614 (Just "private-origin-token") client limits
      manager <- HTTP.newManager HTTP.defaultManagerSettings
      testWithApplication (pure app) $ \port -> do
        base <- HTTP.parseRequest $ "http://127.0.0.1:" <> show port <> "/rpc"
        let send token body = HTTP.httpLbs (base
              { HTTP.method = "POST", HTTP.requestBody = HTTP.RequestBodyLBS body
              , HTTP.requestHeaders = [("X-Plether-AA-Proxy-Token",token),("CF-Connecting-IP","192.0.2.1")]
              }) manager
        denied <- send "forged" $ encode $ call (Number 1) "eth_chainId" []
        statusCode (HTTP.responseStatus denied) `shouldBe` 403
        readIORef count `shouldReturn` 0
        oversized <- send "private-origin-token" $ LBS.replicate 65537 32
        statusCode (HTTP.responseStatus oversized) `shouldBe` 413
        blocked <- send "private-origin-token" $ encode $ call (Number 1) "debug_traceCall" []
        statusCode (HTTP.responseStatus blocked) `shouldBe` 400
        readIORef count `shouldReturn` 0
        reply <- send "private-origin-token" $ encode $ toJSON [call (String "chain") "eth_chainId" [],call (Number 2) "eth_chainId" []]
        statusCode (HTTP.responseStatus reply) `shouldBe` 200
        eitherDecode (HTTP.responseBody reply) `shouldBe` Right (toJSON
          [object ["jsonrpc" .= ("2.0" :: T.Text),"id" .= String "chain","result" .= ("0x66eee" :: T.Text)],
           object ["jsonrpc" .= ("2.0" :: T.Text),"id" .= Number 2,"result" .= ("0x66eee" :: T.Text)]])
        readIORef count `shouldReturn` 2
        omitted <- send "private-origin-token" $ encode $ object
          ["jsonrpc" .= ("2.0" :: T.Text), "id" .= (3 :: Int), "method" .= ("eth_chainId" :: T.Text)]
        statusCode (HTTP.responseStatus omitted) `shouldBe` 200
        readIORef count `shouldReturn` 3
  it "accepts Arbitrum One (42161) and rejects unsupported chains" $ do
    let upstream _ respond = respond $ responseLBS status200 [] $ encode $ object
          ["jsonrpc" .= ("2.0" :: T.Text), "id" .= (1 :: Int), "result" .= ("0xa4b1" :: T.Text)]
    testWithApplication (pure upstream) $ \upstreamPort -> do
      client <- newClient $ "http://127.0.0.1:" <> T.pack (show upstreamPort)
      limits <- newRateLimiter
      app42161 <- scottyApp $ post "/rpc" $ handlePublicRpc 42161 (Just "private-origin-token") client limits
      app1 <- scottyApp $ post "/rpc" $ handlePublicRpc 1 (Just "private-origin-token") client limits
      manager <- HTTP.newManager HTTP.defaultManagerSettings
      let body = encode $ call (Number 1) "eth_chainId" []
      testWithApplication (pure app42161) $ \port -> do
        base <- HTTP.parseRequest $ "http://127.0.0.1:" <> show port <> "/rpc"
        reply <- HTTP.httpLbs (base
          { HTTP.method = "POST", HTTP.requestBody = HTTP.RequestBodyLBS body
          , HTTP.requestHeaders = [("X-Plether-AA-Proxy-Token", "private-origin-token"), ("CF-Connecting-IP", "192.0.2.9")]
          }) manager
        statusCode (HTTP.responseStatus reply) `shouldBe` 200
      testWithApplication (pure app1) $ \port -> do
        base <- HTTP.parseRequest $ "http://127.0.0.1:" <> show port <> "/rpc"
        denied <- HTTP.httpLbs (base
          { HTTP.method = "POST", HTTP.requestBody = HTTP.RequestBodyLBS body
          , HTTP.requestHeaders = [("X-Plether-AA-Proxy-Token", "private-origin-token"), ("CF-Connecting-IP", "192.0.2.9")]
          }) manager
        statusCode (HTTP.responseStatus denied) `shouldBe` 403
  it "relays JSON-RPC batch items concurrently while preserving response order" $ do
    inflight <- newIORef (0 :: Int)
    bothArrived <- newEmptyMVar
    let upstream req respond = do
          bytes <- strictRequestBody req
          case eitherDecode bytes of
            Right (Object fields) -> do
              arrived <- atomicModifyIORef' inflight (\n -> let n' = n + 1 in (n', n'))
              if arrived >= 2 then putMVar bothArrived () else readMVar bothArrived
              respond $ responseLBS status200 [] $ encode $ object
                ["jsonrpc" .= ("2.0" :: T.Text), "id" .= KM.lookup "id" fields, "result" .= ("0x66eee" :: T.Text)]
            other -> error $ "Expected JSON-RPC object, got: " <> show other
    testWithApplication (pure upstream) $ \upstreamPort -> do
      client <- newClient $ "http://127.0.0.1:" <> T.pack (show upstreamPort)
      limits <- newRateLimiter
      app <- scottyApp $ post "/rpc" $ handlePublicRpc 421614 (Just "private-origin-token") client limits
      manager <- HTTP.newManager HTTP.defaultManagerSettings
      testWithApplication (pure app) $ \port -> do
        base <- HTTP.parseRequest $ "http://127.0.0.1:" <> show port <> "/rpc"
        reply <- HTTP.httpLbs (base
          { HTTP.method = "POST"
          , HTTP.requestBody = HTTP.RequestBodyLBS $ encode $ toJSON
              [call (String "first") "eth_chainId" [], call (String "second") "eth_chainId" []]
          , HTTP.requestHeaders = [("X-Plether-AA-Proxy-Token", "private-origin-token"), ("CF-Connecting-IP", "192.0.2.2")]
          }) manager
        statusCode (HTTP.responseStatus reply) `shouldBe` 200
        eitherDecode (HTTP.responseBody reply) `shouldBe` Right (toJSON
          [object ["jsonrpc" .= ("2.0" :: T.Text), "id" .= String "first", "result" .= ("0x66eee" :: T.Text)],
           object ["jsonrpc" .= ("2.0" :: T.Text), "id" .= String "second", "result" .= ("0x66eee" :: T.Text)]])
  it "accepts omitted params only for allowlisted zero-argument methods" $ do
    let omitted method = object ["jsonrpc" .= ("2.0" :: T.Text), "id" .= (1 :: Int), "method" .= (method :: T.Text)]
    mapM_ (\method -> fmap (map prcParams) (parsePublicRpc $ omitted method) `shouldBe` Right [toJSON ([] :: [Value])])
      ["eth_chainId", "net_version", "web3_clientVersion", "eth_syncing", "eth_blockNumber", "eth_gasPrice", "eth_maxPriorityFeePerGas"]
    mapM_ (\method -> parsePublicRpc (omitted method) `shouldSatisfy` isLeft)
      ["eth_call", "eth_getLogs", "eth_getBalance", "eth_sendRawTransaction", "admin_peers"]
    parsePublicRpc (object ["jsonrpc" .= ("2.0" :: T.Text), "id" .= (1 :: Int), "method" .= ("eth_chainId" :: T.Text), "params" .= Null]) `shouldSatisfy` isLeft
  it "correlates a valid batch and preserves numeric and string IDs" $ do
    let input = toJSON [call (String "balance") "eth_getBalance" [String "0x123", String "latest"], call (Number 2) "eth_chainId" []]
    fmap (map prcId) (parsePublicRpc input) `shouldBe` Right [String "balance", Number 2]
  it "rejects notifications, duplicate IDs, unknown fields and empty or oversized batches" $ do
    parsePublicRpc (object ["jsonrpc" .= ("2.0" :: T.Text), "method" .= ("eth_chainId" :: T.Text), "params" .= ([] :: [Value])]) `shouldSatisfy` isLeft
    parsePublicRpc (toJSON [call (Number 1) "eth_chainId" [],call (Number 1) "eth_chainId" []]) `shouldSatisfy` isLeft
    parsePublicRpc (toJSON ([] :: [Value])) `shouldSatisfy` isLeft
    parsePublicRpc (toJSON [call (Number $ fromIntegral n) "eth_chainId" [] | n <- [1..21 :: Int]]) `shouldSatisfy` isLeft
  it "rejects signing, administration, traces and managed bundler methods before RPC" $ do
    mapM_ (\method -> parsePublicRpc (call (Number 1) method []) `shouldSatisfy` isLeft)
      ["eth_sendTransaction", "personal_sign", "admin_peers", "debug_traceCall", "debug_traceTransaction", "eth_getUserOperationReceipt"]
  it "preserves omitted eth_call gas, caps explicit call gas, and refuses state overrides" $ do
    let tx = object ["to" .= ("0x123" :: T.Text)]
    fmap (map prcParams) (parsePublicRpc $ call (Number 1) "eth_call" [tx,String "latest"])
      `shouldBe` Right [toJSON [tx,String "latest"]]
    parsePublicRpc (call (Number 1) "eth_call" [tx,String "latest",object []]) `shouldSatisfy` isLeft
    parsePublicRpc (call (Number 1) "eth_call" [object ["gas" .= ("0xffffff" :: T.Text)],String "latest"]) `shouldSatisfy` isLeft
  it "admits explicitly budgeted deployless quotes while keeping omitted eth_call and estimate defaults" $ do
    let tx gas = object ["data" .= ("0x60006000f3" :: T.Text), "gas" .= (gas :: T.Text)]
        quote = call (Number 1) "eth_call" [tx "0x989680", String "latest"]
    fmap (map prcParams) (parsePublicRpc quote)
      `shouldBe` Right [toJSON [tx "0x989680", String "latest"]]
    fmap publicRpcCost (parsePublicRpc quote) `shouldBe` Right 5
    parsePublicRpc (call (Number 1) "eth_call" [tx "0x989681", String "latest"]) `shouldSatisfy` isLeft
    parsePublicRpc (call (Number 1) "eth_call" [tx "0x989680", String "latest", object []]) `shouldSatisfy` isLeft
    parsePublicRpc (call (Number 1) "eth_estimateGas" [tx "0x989680", String "latest"]) `shouldSatisfy` isLeft
    fmap publicRpcCost (parsePublicRpc $ call (Number 1) "eth_call" [object [], String "latest"]) `shouldBe` Right 1
    fmap (map prcParams) (parsePublicRpc $ call (Number 1) "eth_estimateGas" [object [], String "latest"])
      `shouldBe` Right [toJSON [object ["gas" .= ("0x1e8480" :: T.Text)], String "latest"]]
  it "charges large simulations against the original aggregate batch work budget" $ do
    let quote identifier gas = call (Number $ fromIntegral (identifier :: Int)) "eth_call" [object ["gas" .= (gas :: T.Text)], String "latest"]
        large = [quote n "0x989680" | n <- [1..4]]
    fmap publicRpcCost (parsePublicRpc $ toJSON large) `shouldBe` Right 20
    parsePublicRpc (toJSON $ large <> [call (Number 5) "eth_chainId" []]) `shouldSatisfy` isLeft
    fmap publicRpcCost (parsePublicRpc $ toJSON [quote 1 "0x1e8481", quote 2 "0x3d0900", quote 3 "0x3d0901"])
      `shouldBe` Right 7
  it "admits and meters larger estimates for zero-value EntryPoint handleOps only" $ do
    let payload = "0x765e827f00000000" :: T.Text
        fields target calldata gas value =
          ["to" .= (target :: T.Text), "data" .= (calldata :: T.Text), "gas" .= (gas :: T.Text), "value" .= (value :: T.Text)]
        tx target calldata gas value = object $ fields target calldata gas value
        estimate identifier transaction = call (Number $ fromIntegral (identifier :: Int)) "eth_estimateGas" [transaction, String "latest"]
        allowedFields = fields ("0x" <> T.toUpper (T.drop 2 kernelEntryPoint)) payload "0x5b8d80" "0x0"
        allowed = object allowedFields
        asEstimate = estimate 1
    fmap (map prcParams) (parsePublicRpc $ asEstimate allowed) `shouldBe` Right [toJSON [allowed, String "latest"]]
    fmap publicRpcCost (parsePublicRpc $ asEstimate allowed) `shouldBe` Right 3
    fmap publicRpcCost (parsePublicRpc $ toJSON [estimate n allowed | n <- [1..6]]) `shouldBe` Right 18
    parsePublicRpc (toJSON [estimate n allowed | n <- [1..7]]) `shouldSatisfy` isLeft
    mapM_ (\transaction -> parsePublicRpc (asEstimate transaction) `shouldSatisfy` isLeft)
      [ tx kernelEntryPoint payload "0x5b8d81" "0x0"
      , tx "0x0000000000000000000000000000000000000001" payload "0x5b8d80" "0x0"
      , tx kernelEntryPoint "0xdeadbeef00000000" "0x5b8d80" "0x0"
      , tx kernelEntryPoint payload "0x5b8d80" "0x1"
      , object $ allowedFields <> ["input" .= ("0xdeadbeef" :: T.Text)]
      , object $ allowedFields <> ["authorizationList" .= ([] :: [Value])]
      ]
    parsePublicRpc (call (Number 1) "eth_estimateGas" [allowed, String "latest", object []]) `shouldSatisfy` isLeft
  it "defaults omitted gas for zero-value EntryPoint handleOps estimates to 6M while leaving Multicall3 eth_call gas omitted" $ do
    let handleOpsPayload = "0x765e827f00000000" :: T.Text
        handleOps = object ["to" .= kernelEntryPoint, "data" .= handleOpsPayload, "value" .= ("0x0" :: T.Text)]
        multicall3 = object ["to" .= ("0xcA11bde05977b3631167028862bE2a173976CA11" :: T.Text), "data" .= ("0x82ad56cb00000000" :: T.Text)]
    fmap (map prcParams) (parsePublicRpc $ call (Number 1) "eth_estimateGas" [handleOps, String "latest"])
      `shouldBe` Right [toJSON [object ["to" .= kernelEntryPoint, "data" .= handleOpsPayload, "value" .= ("0x0" :: T.Text), "gas" .= ("0x5b8d80" :: T.Text)], String "latest"]]
    fmap publicRpcCost (parsePublicRpc $ call (Number 1) "eth_estimateGas" [handleOps, String "latest"])
      `shouldBe` Right 3
    fmap (map prcParams) (parsePublicRpc $ call (Number 1) "eth_call" [multicall3, String "latest"])
      `shouldBe` Right [toJSON [multicall3, String "latest"]]
    fmap publicRpcCost (parsePublicRpc $ call (Number 1) "eth_call" [multicall3, String "latest"])
      `shouldBe` Right 1
  it "requires addressed bounded log scans and bounds fee history" $ do
    let filterAt from to = object ["address" .= ("0x123" :: T.Text),"fromBlock" .= (from :: T.Text),"toBlock" .= (to :: T.Text)]
    parsePublicRpc (call (Number 1) "eth_getLogs" [filterAt "0x1" "0x3e8"]) `shouldBe` Right [PublicRpcCall (Number 1) "eth_getLogs" (toJSON [filterAt "0x1" "0x3e8"])]
    parsePublicRpc (call (Number 1) "eth_getLogs" [filterAt "0x1" "0x3e9"]) `shouldSatisfy` isLeft
    parsePublicRpc (call (Number 1) "eth_getLogs" [object ["fromBlock" .= ("earliest" :: T.Text),"toBlock" .= ("latest" :: T.Text)]]) `shouldSatisfy` isLeft
    parsePublicRpc (call (Number 1) "eth_feeHistory" [String "0x1000",String "latest",toJSON ([] :: [Int])]) `shouldSatisfy` isLeft
