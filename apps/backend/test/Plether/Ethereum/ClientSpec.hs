module Plether.Ethereum.ClientSpec (spec) where

import Data.Aeson (Value (..))
import Plether.Ethereum.Client
  ( RpcError (..)
  , decodeRpcResponseEnvelope
  , decodeRpcHttpFailure
  , directSecurityRpcEndpoint
  )
import Test.Hspec

spec :: Spec
spec =
  describe "strict JSON-RPC response correlation" $ do
    it "retains only the gateway's fixed range failure from HTTP bodies" $ do
      decodeRpcHttpFailure 400 "{\"error\":\"log_range_requires_explicit_bounded_blocks\"}"
        `shouldBe` RpcHttpError "RPC_RANGE_LIMIT"
      decodeRpcHttpFailure 400 "{\"error\":\"https://private.invalid/token\"}"
        `shouldBe` RpcHttpError "statusCode = 400"
      decodeRpcHttpFailure 401 "{\"error\":\"log_range_requires_explicit_bounded_blocks\"}"
        `shouldBe` RpcHttpError "statusCode = 401"
    it "pins Sepolia and mainnet internal gateways to direct primary and leaves unrelated providers unchanged" $ do
      directSecurityRpcEndpoint "https://rpc-internal.sepolia.plether.com/" `shouldBe` "https://rpc-internal.sepolia.plether.com/primary"
      directSecurityRpcEndpoint "https://rpc-internal.sepolia.plether.com" `shouldBe` "https://rpc-internal.sepolia.plether.com/primary"
      directSecurityRpcEndpoint "https://rpc-internal.sepolia.plether.com/primary" `shouldBe` "https://rpc-internal.sepolia.plether.com/primary"
      directSecurityRpcEndpoint "https://rpc-internal.mainnet.plether.com/" `shouldBe` "https://rpc-internal.mainnet.plether.com/primary"
      directSecurityRpcEndpoint "https://rpc-internal.mainnet.plether.com" `shouldBe` "https://rpc-internal.mainnet.plether.com/primary"
      directSecurityRpcEndpoint "https://rpc-internal.mainnet.plether.com/primary" `shouldBe` "https://rpc-internal.mainnet.plether.com/primary"
      directSecurityRpcEndpoint "https://rpc.mainnet.plether.com/" `shouldBe` "https://rpc.mainnet.plether.com/primary"
      directSecurityRpcEndpoint "https://rpc.mainnet.plether.com" `shouldBe` "https://rpc.mainnet.plether.com/primary"
      directSecurityRpcEndpoint "https://rpc.mainnet.plether.com/primary" `shouldBe` "https://rpc.mainnet.plether.com/primary"
      directSecurityRpcEndpoint "https://other.invalid/" `shouldBe` "https://other.invalid/"
      directSecurityRpcEndpoint "https://rpc-internal.sepolia.plether.com.evil.invalid/" `shouldBe` "https://rpc-internal.sepolia.plether.com.evil.invalid/"
      directSecurityRpcEndpoint "https://rpc-internal.mainnet.plether.com.evil.invalid/" `shouldBe` "https://rpc-internal.mainnet.plether.com.evil.invalid/"
      directSecurityRpcEndpoint "https://rpc.mainnet.plether.com.evil.invalid/" `shouldBe` "https://rpc.mainnet.plether.com.evil.invalid/"
    it "pins equivalent gateway origins regardless of DNS case, port spelling or path" $ do
      let primary = "https://rpc-internal.sepolia.plether.com/primary"
      directSecurityRpcEndpoint "https://RPC-Internal.sepolia.plether.com:443/" `shouldBe` primary
      directSecurityRpcEndpoint "https://rpc-internal.sepolia.plether.com.:443/" `shouldBe` primary
      directSecurityRpcEndpoint "https://rpc-internal.sepolia.plether.com/primary/" `shouldBe` primary
      directSecurityRpcEndpoint "https://rpc-internal%2esepolia.plether.com/" `shouldBe` primary
      directSecurityRpcEndpoint "https://RPC.Mainnet.plether.com.:443/" `shouldBe` "https://rpc.mainnet.plether.com/primary"
    it "accepts exactly one result with version 2.0 and the expected id" $
      decodeRpcResponseEnvelope 7 "{\"jsonrpc\":\"2.0\",\"id\":7,\"result\":\"0x1\"}"
        `shouldBe` Right (String "0x1")

    it "rejects a stale id, wrong version, or result/error ambiguity" $ do
      decodeRpcResponseEnvelope 7 "{\"jsonrpc\":\"2.0\",\"id\":8,\"result\":\"0x1\"}"
        `shouldSatisfy` isJsonError
      decodeRpcResponseEnvelope 7 "{\"jsonrpc\":\"1.0\",\"id\":7,\"result\":\"0x1\"}"
        `shouldSatisfy` isJsonError
      decodeRpcResponseEnvelope 7 "{\"jsonrpc\":\"2.0\",\"id\":7,\"result\":null,\"error\":{\"code\":-1,\"message\":\"bad\"}}"
        `shouldSatisfy` isJsonError

    it "preserves a canonical correlated node error" $
      decodeRpcResponseEnvelope 7 "{\"jsonrpc\":\"2.0\",\"id\":7,\"error\":{\"code\":-32000,\"message\":\"denied\"}}"
        `shouldBe` Left (RpcNodeError (-32000) "denied" Nothing)

isJsonError :: Either RpcError Value -> Bool
isJsonError (Left (RpcJsonError _)) = True
isJsonError _ = False
