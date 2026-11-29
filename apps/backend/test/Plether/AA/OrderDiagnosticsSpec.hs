module Plether.AA.OrderDiagnosticsSpec (spec) where

import Plether.AA.OrderDiagnostics (executionFailureReason)
import Test.Hspec

spec :: Spec
spec = describe "Order execution failure reason classification" $ do
  it "does not treat raw errors as exportable reason codes" $ do
    executionFailureReason "provider secret raw payload" `shouldBe` "KEEPER_EXECUTION_FAILED"
    executionFailureReason "insufficient funds for gas" `shouldBe` "KEEPER_INSUFFICIENT_FUNDS"
    executionFailureReason "upstream Timeout" `shouldBe` "KEEPER_RPC_TIMEOUT"
