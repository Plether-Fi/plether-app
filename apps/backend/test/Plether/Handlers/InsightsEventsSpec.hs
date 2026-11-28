module Plether.Handlers.InsightsEventsSpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson.KeyMap as KM
import Plether.Handlers.InsightsEvents
  ( OnchainEventItem (..)
  , OnchainEventSource (..)
  , clampEventLimit
  , classifyShareTransferEvent
  , eventItemToJson
  , eventSourceText
  , protocolCategoryEvents
  )
import Test.Hspec

spec :: Spec
spec = describe "Plether.Handlers.InsightsEvents" $ do
  it "clamps event limits into [1..150] with default 50 for non-positive inputs" $ do
    clampEventLimit 0 `shouldBe` 50
    clampEventLimit (-10) `shouldBe` 50
    clampEventLimit 25 `shouldBe` 25
    clampEventLimit 150 `shouldBe` 150
    clampEventLimit 500 `shouldBe` 150

  it "maps protocol event category filters accurately" $ do
    protocolCategoryEvents "all" `shouldBe` Nothing
    protocolCategoryEvents "" `shouldBe` Nothing
    protocolCategoryEvents "orders"
      `shouldBe` Just ["OrderCommitted", "IntentRegistered", "OrderFinalized", "OrderExecuted"]
    protocolCategoryEvents "positions"
      `shouldBe` Just ["PositionOpened", "PositionClosed", "PositionLiquidated", "MarginAdded"]
    protocolCategoryEvents "settlement"
      `shouldBe` Just ["ActionChargeSettled", "ActionRebateSettled", "FrozenCloseSpreadSettled", "Transfer"]
    protocolCategoryEvents "failures"
      `shouldBe` Just ["OrderFailed", "PositionLiquidated", "FrozenCloseSpreadSettled"]

  it "classifies ERC-4626 vault share transfers into mint, burn, and transfer" $ do
    let zero = "0x0000000000000000000000000000000000000000"
        alice = "0x1111111111111111111111111111111111111111"
        bob = "0x2222222222222222222222222222222222222222"
    classifyShareTransferEvent zero alice `shouldBe` "SharesMinted"
    classifyShareTransferEvent alice zero `shouldBe` "SharesBurned"
    classifyShareTransferEvent alice bob `shouldBe` "ShareTransfer"

  it "serializes OnchainEventItem with stable JSON fields" $ do
    let item =
          OnchainEventItem
            { oeiId = "perps:0xaaaa:54"
            , oeiSource = SourcePerps
            , oeiEventName = "PositionOpened"
            , oeiContractAddress = "0xca18000000000000000000000000000000006baa"
            , oeiContractLabel = "CfdEngine"
            , oeiTxHash = "0xaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"
            , oeiBlockNumber = 333462755
            , oeiLogIndex = 54
            , oeiOccurredAt = Just "2026-11-28T18:30:12Z"
            , oeiAccount = Just "0x0fee000000000000000000000000000000001234"
            , oeiOrderId = Just "501"
            , oeiData = object ["size" .= ("500" :: String)]
            }
    eventSourceText SourcePerps `shouldBe` "perps"
    eventSourceText SourceProtection `shouldBe` "protection"
    eventSourceText SourceVault `shouldBe` "vault"
    case eventItemToJson item of
      Object km -> do
        KM.lookup "eventName" km `shouldBe` Just (String "PositionOpened")
        KM.lookup "contractLabel" km `shouldBe` Just (String "CfdEngine")
        KM.lookup "blockNumber" km `shouldBe` Just (String "333462755")
      other -> expectationFailure ("Expected JSON object, got: " <> show other)
