module Plether.Handlers.InsightsTxContextSpec (spec) where

import Data.Aeson (Value (..))
import qualified Data.Aeson.KeyMap as KM
import Data.Text (Text)
import Plether.Handlers.InsightsPositions
  ( PositionActivityRow (..)
  , reconstructPositionLifecycles
  )
import Plether.Handlers.InsightsTxContext
  ( AddMarginContext (..)
  , ExpiredOrderCleanupContext (..)
  , FundingActionContext (..)
  , MarginActionContext (..)
  , TxLpVaultAction (..)
  , TxLpVaultSnapshot (..)
  , buildAddMarginContext
  , buildLpVaultRequestAction
  , buildLpVaultTransferAction
  , computeGasUtilizationBps
  , marginActionToJson
  , txLpVaultSnapshotToJson
  )
import Test.Hspec

seniorAddr :: Text
seniorAddr = "0x1111111111111111111111111111111111111111"

juniorAddr :: Text
juniorAddr = "0x2222222222222222222222222222222222222222"

traderAddr :: Text
traderAddr = "0xc0234eb75d698b63a4a104ba5ab44a4a7f791ba6"

openTx :: Text
openTx = "0xaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"

addMarginTx :: Text
addMarginTx = "0xbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb"

spec :: Spec
spec = describe "Plether.Handlers.InsightsTxContext" $ do
  describe "buildAddMarginContext" $ do
    it "computes pre/post margin, leverage reduction, and liquidation buffer gain" $ do
      let openRow =
            PositionActivityRow
              { parActivityType = "Open"
              , parOrderId = Just 101
              , parSide = Just 0 -- Long
              , parPrice = Just 100000000 -- 1.0000 raw -> 100,000 USDG notional for 100k plDXY
              , parSizeDelta = Just 100000000000000000000000 -- 100,000 plDXY
              , parAmountAssets = Just 5000000000 -- 5,000 USDG initial margin (20x)
              , parPnlAssets = Nothing
              , parFeeAssets = Just 50000000
              , parVpiAssets = Just 0
              , parKeeperBountyAssets = Nothing
              , parTxHash = openTx
              , parBlockNumber = 330000000
              , parLogIndex = 5
              , parTimestamp = 1796000000
              , parExecution = Nothing
              }
          addRow =
            PositionActivityRow
              { parActivityType = "Add margin"
              , parOrderId = Nothing
              , parSide = Just 0
              , parPrice = Nothing
              , parSizeDelta = Nothing
              , parAmountAssets = Just 5000000000 -- +5,000 USDG added
              , parPnlAssets = Nothing
              , parFeeAssets = Nothing
              , parVpiAssets = Nothing
              , parKeeperBountyAssets = Nothing
              , parTxHash = addMarginTx
              , parBlockNumber = 330001000
              , parLogIndex = 8
              , parTimestamp = 1796003600
              , parExecution = Nothing
              }
          lifecycles = reconstructPositionLifecycles 0 Nothing Nothing [openRow, addRow]
      case buildAddMarginContext addMarginTx 8 5000000000 lifecycles of
        Nothing -> expectationFailure "Expected AddMarginContext to resolve"
        Just ctx -> do
          amcAddedMarginAssets ctx `shouldBe` 5000000000
          amcMarginBeforeAssets ctx `shouldBe` 5000000000
          amcMarginAfterAssets ctx `shouldBe` 10000000000
          amcLeverageBeforeX100 ctx `shouldBe` 2000 -- 20.00x
          amcLeverageAfterX100 ctx `shouldBe` 1000 -- 10.00x
          amcOpenTxHash ctx `shouldBe` openTx
          amcOpenOrderId ctx `shouldBe` Just 101
          case (amcLiquidationBufferBeforeBps ctx, amcLiquidationBufferAfterBps ctx, amcLiquidationBufferGainedBps ctx) of
            (Just beforeBps, Just afterBps, Just gained) -> do
              afterBps `shouldSatisfy` (> beforeBps)
              gained `shouldBe` (afterBps - beforeBps)
              gained `shouldSatisfy` (> 0)
            other -> expectationFailure ("Expected liquidation buffers, got: " <> show other)

  describe "buildLpVaultRequestAction" $ do
    it "identifies Senior deposit requests with USDG assets" $ do
      let act =
            buildLpVaultRequestAction
              seniorAddr
              juniorAddr
              12
              seniorAddr
              "DepositRequest"
              traderAddr
              traderAddr
              "42"
              "25000000000"
      tlvaTranche act `shouldBe` "senior"
      tlvaActionKind act `shouldBe` "deposit_request"
      tlvaRequestId act `shouldBe` Just "42"
      tlvaAssetsAmount act `shouldBe` Just "25000000000"
      tlvaSharesAmount act `shouldBe` Nothing

    it "identifies Junior redeem requests with LP shares" $ do
      let act =
            buildLpVaultRequestAction
              seniorAddr
              juniorAddr
              15
              juniorAddr
              "RedeemRequest"
              traderAddr
              traderAddr
              "43"
              "1500000000000"
      tlvaTranche act `shouldBe` "junior"
      tlvaActionKind act `shouldBe` "redeem_request"
      tlvaAssetsAmount act `shouldBe` Nothing
      tlvaSharesAmount act `shouldBe` Just "1500000000000"

  describe "buildLpVaultTransferAction" $ do
    it "classifies mints, burns, and peer transfers accurately" $ do
      let zero = "0x0000000000000000000000000000000000000000"
          minted = buildLpVaultTransferAction seniorAddr juniorAddr 2 seniorAddr zero traderAddr "1250000000000"
          burned = buildLpVaultTransferAction seniorAddr juniorAddr 3 juniorAddr traderAddr zero "500000000000"
          xfer = buildLpVaultTransferAction seniorAddr juniorAddr 4 seniorAddr traderAddr juniorAddr "250000000000"
      tlvaActionKind minted `shouldBe` "shares_minted"
      tlvaOwner minted `shouldBe` Just traderAddr
      tlvaActionKind burned `shouldBe` "shares_burned"
      tlvaOwner burned `shouldBe` Just traderAddr
      tlvaActionKind xfer `shouldBe` "share_transfer"
      tlvaTranche xfer `shouldBe` "senior"

  describe "computeGasUtilizationBps" $ do
    it "computes rounded utilization bps and rejects zero or negative bounds" $ do
      computeGasUtilizationBps 150000000000000 300000000000000 `shouldBe` Just 5000
      computeGasUtilizationBps 1 3 `shouldBe` Just 3333
      computeGasUtilizationBps 100 0 `shouldBe` Nothing
      computeGasUtilizationBps (-1) 100 `shouldBe` Nothing

  describe "JSON serializers" $ do
    it "serializes funding, expired cleanup, and vault snapshot payloads with expected keys" $ do
      let fundingVal =
            marginActionToJson $
              FundingAction
                FundingActionContext
                  { facDirection = "deposit"
                  , facAmountAssets = 25000000000
                  , facPayer = Just traderAddr
                  , facAsset = "USDG"
                  , facTotalDepositsThroughTxAssets = 50000000000
                  , facTotalWithdrawalsThroughTxAssets = 10000000000
                  , facNetDepositsThroughTxAssets = 40000000000
                  , facFundingTxCount = 3
                  }
          cleanupVal =
            marginActionToJson $
              ExpiredOrderCleanupAction
                ExpiredOrderCleanupContext
                  { eoccOrderId = Just 77
                  , eoccRefundedAssets = Just 1000000000
                  , eoccCleanupActor = Just traderAddr
                  , eoccCommitTxHash = Just openTx
                  , eoccCommitBlock = Just 100
                  , eoccCommitAt = Just 1796000000
                  , eoccTerminalTxHash = Just addMarginTx
                  , eoccTerminalAt = Just 1796000120
                  , eoccTerminalStatus = Just "Expired"
                  , eoccFailureReason = Just "ORDER_EXPIRED"
                  , eoccFailedConstraint = Just "SLIPPAGE_OR_TTL"
                  , eoccCommitToCleanupSeconds = Just 120
                  }
          snapVal =
            txLpVaultSnapshotToJson
              TxLpVaultSnapshot
                { tlvsBlockNumber = 334100000
                , tlvsBlockTimestamp = 1796000000
                , tlvsMarkFresh = True
                , tlvsSeniorTotalAssets = 750000000000
                , tlvsJuniorTotalAssets = 250000000000
                , tlvsSeniorShareBps = Just 7500
                , tlvsSeniorSharePriceWad = 1025000000000000000
                , tlvsJuniorSharePriceWad = 1084000000000000000
                }
      case fundingVal of
        Object km -> KM.lookup "kind" km `shouldBe` Just (String "funding")
        _ -> expectationFailure "Expected Object for fundingVal"
      case cleanupVal of
        Object km -> KM.lookup "kind" km `shouldBe` Just (String "expired_order_cleanup")
        _ -> expectationFailure "Expected Object for cleanupVal"
      case snapVal of
        Object km -> KM.lookup "totalPoolAssets" km `shouldBe` Just (String "1000000000000")
        _ -> expectationFailure "Expected Object for snapVal"
