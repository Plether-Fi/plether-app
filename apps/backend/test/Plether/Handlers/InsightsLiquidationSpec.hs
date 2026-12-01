module Plether.Handlers.InsightsLiquidationSpec (spec) where

import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Plether.Ethereum.Abi (encodeAddress, encodeUint256)
import Plether.Ethereum.Contracts.Perps
  ( LiquidationBatchItem (..)
  , LiquidationBatchResult (..)
  , liquidationBatchItemTopic
  , positionLiquidatedTopic
  )
import Plether.Ethereum.Rpc (RpcLog (..), TxReceipt (..))
import Plether.Handlers.InsightsLiquidation
  ( DecodedLiquidationReceipt (..)
  , DecodedLiquidationSlice (..)
  , FirstBreachResolution (..)
  , LiquidationBatchContext (..)
  , LiquidationContractConfig (..)
  , LiquidationEventInput (..)
  , LiquidationFeeShare (..)
  , LiquidationForensics (..)
  , LiquidationPositionContext (..)
  , LiquidationSettlementReconciliation (..)
  , LiquidationTimingInfo (..)
  , LiveLiquidationPolicy (..)
  , OracleTickSample (..)
  , assetSeizedTopic
  , buildLiquidationForensics
  , carryRealizedTopic
  , claimantInflowAccountedTopic
  , computeLiquidationThresholdRawPrice
  , decodeLiquidationReceipt
  , marginUnlockedTopic
  , reservedSettlementTransferredTopic
  , selectFirstBreachingUpdate
  )
import Plether.Handlers.InsightsOracle (PayloadDetailRow (..))
import Plether.Handlers.InsightsPositions
  ( PositionActivityRow (..)
  , reconstructPositionLifecycles
  )
import Test.Hspec

clearinghouseAddr :: Text
clearinghouseAddr = "0x11bef9bab445c0e1f5b0280ee7e20498e3fc9d63"

engineAddr :: Text
engineAddr = "0xa3c43242f4e0a7c9a21bd7de48376d2f0779caa6"

housePoolAddr :: Text
housePoolAddr = "0x23735f88637cbf329ca1c4f49b96953d25a24b4a"

routerAddr :: Text
routerAddr = "0xb4c7548ba764e22107964637e31558af724c1c3e"

tokenAddr :: Text
tokenAddr = "0x66705f56f2c88c9474d021d9c6afe134205a63ce"

treasuryAddr :: Text
treasuryAddr = "0x5a71a4094ec81165ada48aa4c27da48ec27e0d6b"

keeperAddr :: Text
keeperAddr = "0x0bb6cd5d34be1629c85c138fafd5294b75d4eb67"

traderAddr :: Text
traderAddr = "0xc0234eb75d698b63a4a104ba5ab44a4a7f791ba6"

traderAddrB :: Text
traderAddrB = "0x2222222222222222222222222222222222222222"

sampleTxHash :: Text
sampleTxHash = "0x8ebdb2ef6eeea9585ee053df49c4580247c503a2e4f69af66625d52554f04617"

openTxHash :: Text
openTxHash = "0xe143be025bd3c363a456a4712a1962087be6b791e4b7969719248bc1e1e451e0"

testCfg :: LiquidationContractConfig
testCfg =
  LiquidationContractConfig
    { lccMarginClearinghouse = clearinghouseAddr
    , lccCfdEngine = engineAddr
    , lccHousePool = housePoolAddr
    , lccOrderRouter = routerAddr
    , lccSettlementToken = tokenAddr
    , lccProtocolTreasury = Just treasuryAddr
    }

defaultPolicy :: LiveLiquidationPolicy
defaultPolicy =
  LiveLiquidationPolicy
    { llpMaintenanceMarginBps = Just 10
    , llpLiquidationChargeBps = Just 10
    , llpMinimumLiquidationChargeAssets = Just 1000000
    , llpKeeperShareBps = Just 5000
    , llpProtocolShareBps = Just 0
    , llpLiquidationStalenessLimitSeconds = Just 15
    , llpAdverseConfidenceMultiplierBps = Just 2500
    , llpProtocolTreasuryAddress = Just treasuryAddr
    }

mkLog :: Integer -> Text -> [BS.ByteString] -> BS.ByteString -> RpcLog
mkLog logIdx addr topics payload =
  RpcLog
    { rpcLogTxHash = sampleTxHash
    , rpcLogBlockNumber = 334145757
    , rpcLogBlockHash = "0x3b6f56dfe11615b4349b49e42083741b867ca5f6fd81d867997573d4905ba84c"
    , rpcLogTransactionIndex = 2
    , rpcLogIndex = logIdx
    , rpcLogAddress = addr
    , rpcLogTopics = topics
    , rpcLogData = payload
    }

mkReceipt :: [RpcLog] -> TxReceipt
mkReceipt logs =
  TxReceipt
    { receiptTxHash = sampleTxHash
    , receiptBlockNumber = 334145757
    , receiptBlockHash = "0x3b6f56dfe11615b4349b49e42083741b867ca5f6fd81d867997573d4905ba84c"
    , receiptTransactionIndex = 2
    , receiptSucceeded = True
    , receiptLogs = logs
    }

mkMarginUnlocked :: Integer -> Text -> Integer -> Integer -> RpcLog
mkMarginUnlocked idx acct bucket amt =
  mkLog
    idx
    clearinghouseAddr
    [marginUnlockedTopic, encodeAddress acct, encodeUint256 bucket]
    (encodeUint256 amt)

mkAssetSeized :: Integer -> Text -> Integer -> Text -> RpcLog
mkAssetSeized idx acct amt recipient =
  mkLog
    idx
    clearinghouseAddr
    [assetSeizedTopic, encodeAddress acct, encodeAddress tokenAddr]
    (encodeUint256 amt <> encodeAddress recipient)

mkReservedTransfer :: Integer -> Text -> Text -> Integer -> RpcLog
mkReservedTransfer idx acct recipient amt =
  mkLog
    idx
    clearinghouseAddr
    [reservedSettlementTransferredTopic, encodeAddress acct, encodeAddress recipient]
    (encodeUint256 amt)

mkCarryRealized :: Integer -> Text -> Integer -> Integer -> Integer -> Integer -> RpcLog
mkCarryRealized idx acct realized freeC marginC remaining =
  mkLog
    idx
    engineAddr
    [carryRealizedTopic, encodeAddress acct]
    (encodeUint256 realized <> encodeUint256 freeC <> encodeUint256 marginC <> encodeUint256 remaining)

mkClaimantInflow :: Integer -> Text -> Integer -> Integer -> Integer -> RpcLog
mkClaimantInflow idx caller kindCode cashMode amt =
  mkLog
    idx
    housePoolAddr
    [claimantInflowAccountedTopic, encodeAddress caller]
    (encodeUint256 kindCode <> encodeUint256 cashMode <> encodeUint256 amt)

mkPositionLiquidated :: Integer -> Text -> Integer -> Integer -> Integer -> Integer -> RpcLog
mkPositionLiquidated idx acct side sz pr bounty =
  mkLog
    idx
    engineAddr
    [positionLiquidatedTopic, encodeAddress acct]
    (encodeUint256 side <> encodeUint256 sz <> encodeUint256 pr <> encodeUint256 bounty)

mkBatchItem :: Integer -> Integer -> Text -> Integer -> Integer -> RpcLog
mkBatchItem idx itemIdx acct resCode bounty =
  mkLog
    idx
    routerAddr
    [liquidationBatchItemTopic, encodeUint256 itemIdx, encodeAddress acct]
    (encodeUint256 resCode <> encodeUint256 bounty <> encodeUint256 0)

spec :: Spec
spec = describe "Plether.Handlers.InsightsLiquidation" $ do
  it "reconciles the canonical Sepolia liquidation receipt to 0.000000 USDG diff with exact timing and 50/50/0 fee share" $ do
    let sizeVal = 19550700 * (10 ^ (18 :: Int))
        entryRaw = 94169108
        liqRaw = 94410358
        basketRaw = 94409640
        openTs = 1796052513
        liqTs = 1796119562
        receipt =
          mkReceipt
            [ mkMarginUnlocked 3 traderAddr 0 1957160628
            , mkAssetSeized 5 traderAddr 1957160628 engineAddr
            , mkClaimantInflow 7 engineAddr 0 0 1957160628
            , mkCarryRealized 8 traderAddr 1957160628 0 1957160628 0
            , mkMarginUnlocked 9 traderAddr 3 18410719797
            , mkMarginUnlocked 10 traderAddr 0 64979400612
            , mkAssetSeized 12 traderAddr 56371423649 housePoolAddr
            , mkReservedTransfer 13 traderAddr keeperAddr 9205359898
            , mkClaimantInflow 14 "0x0f5256ace909f20bc8c29ab7bff33eda45088c3c" 0 0 56371423649
            , mkPositionLiquidated 15 traderAddr 0 sizeVal liqRaw 9205359898
            , mkBatchItem 17 0 traderAddr 0 9205359898
            ]
        decoded = decodeLiquidationReceipt testCfg (Just keeperAddr) receipt
        mSlice = Map.lookup 15 (dlrSlicesByLogIndex decoded)
        openRow =
          PositionActivityRow
            { parActivityType = "Open"
            , parOrderId = Just 14
            , parSide = Just 0
            , parPrice = Just entryRaw
            , parSizeDelta = Just sizeVal
            , parAmountAssets = Just 99935519574
            , parPnlAssets = Nothing
            , parFeeAssets = Just 7364287919
            , parVpiAssets = Just 7223950618
            , parKeeperBountyAssets = Nothing
            , parTxHash = openTxHash
            , parBlockNumber = 333933827
            , parLogIndex = 12
            , parTimestamp = openTs
            , parExecution = Nothing
            }
        liqRow =
          PositionActivityRow
            { parActivityType = "Liquidated"
            , parOrderId = Nothing
            , parSide = Just 0
            , parPrice = Just liqRaw
            , parSizeDelta = Just sizeVal
            , parAmountAssets = Just 9205359898
            , parPnlAssets = Nothing
            , parFeeAssets = Nothing
            , parVpiAssets = Nothing
            , parKeeperBountyAssets = Just 9205359898
            , parTxHash = sampleTxHash
            , parBlockNumber = 334145757
            , parLogIndex = 15
            , parTimestamp = liqTs
            , parExecution = Nothing
            }
        mLifecycle =
          case reconstructPositionLifecycles 0 Nothing Nothing [openRow, liqRow] of
            (lc : _) -> Just lc
            [] -> Nothing
        payload =
          PayloadDetailRow
            { pdrId = 2068119
            , pdrMinPublishTime = liqTs - 4
            , pdrMaxPublishTime = liqTs - 4
            , pdrFetchedAt = liqTs - 3
            , pdrSource = "backend_hermes_latest_v2"
            , pdrBasketPrice = Just basketRaw
            , pdrComponentPrices = Nothing
            , pdrVaaCount = 6
            }
        evInput =
          LiquidationEventInput
            { leiAccount = traderAddr
            , leiSide = Just 0
            , leiPrice = Just liqRaw
            , leiSize = Just sizeVal
            , leiKeeperBountyAssets = Just 9205359898
            , leiTxHash = sampleTxHash
            , leiBlockNumber = 334145757
            , leiLogIndex = 15
            , leiTimestamp = liqTs
            , leiExecutorAddress = Just keeperAddr
            }
        mThreshold = computeLiquidationThresholdRawPrice defaultPolicy evInput mLifecycle mSlice
        mFirstBreach =
          mThreshold >>= \thresh ->
            selectFirstBreachingUpdate
              0
              thresh
              payload
              [ OracleTickSample 2068119 (liqTs - 4) (liqTs - 4) basketRaw
              , OracleTickSample 2068118 (liqTs - 9) (liqTs - 9) 94405077
              , OracleTickSample 2068117 (liqTs - 15) (liqTs - 15) 94403494
              ]
        forensics =
          buildLiquidationForensics
            testCfg
            defaultPolicy
            evInput
            (Just payload)
            mFirstBreach
            mLifecycle
            mSlice
            (dlrBatchItems decoded)

    length (dlrSupplementalEvents decoded) `shouldBe` 10
    length (dlrBatchItems decoded) `shouldBe` 1

    -- Timing checks (including exact first-breach resolution on Sepolia #2068119)
    let t = lfTiming forensics
    ltiPositionOpenedAt t `shouldBe` Just openTs
    ltiPositionOpenOrderId t `shouldBe` Just 14
    ltiHoldDurationSeconds t `shouldBe` Just 67049
    ltiHoldBlocks t `shouldBe` Just 211930
    ltiFirstBreachOracleUpdateId t `shouldBe` Just 2068119
    ltiFirstBreachMaxPublishTime t `shouldBe` Just (liqTs - 4)
    ltiFirstBreachBasketPrice t `shouldBe` Just basketRaw
    ltiFirstBreachTriggerKind t `shouldBe` Just "basket_mark"
    ltiBreachToExecutionOracleSeconds t `shouldBe` Just 0
    ltiBreachToLiquidationSeconds t `shouldBe` Just 4
    ltiBreachingUpdatesCount t `shouldBe` Just 1
    ltiPriorSolventOracleUpdateId t `shouldBe` Just 2068118
    ltiPriorSolventMaxPublishTime t `shouldBe` Just (liqTs - 9)
    ltiPriorSolventBasketPrice t `shouldBe` Just 94405077
    ltiOracleUpdateId t `shouldBe` Just 2068119
    ltiOracleSpreadSeconds t `shouldBe` Just 0
    ltiOracleToLiquidationSeconds t `shouldBe` Just 4
    ltiPublishToFetchSeconds t `shouldBe` Just 1
    ltiFetchToLiquidationSeconds t `shouldBe` Just 3
    ltiLiquidationStalenessLimitSeconds t `shouldBe` Just 15
    ltiStalenessBudgetUsedBps t `shouldBe` Just 2667
    ltiAdverseConfidenceDeltaRaw t `shouldBe` Just 718
    ltiAdverseConfidenceBps t `shouldBe` Just 0.07

    -- Position & maintenance breach checks
    let p = lfPosition forensics
    lpcEntryPrice p `shouldBe` Just entryRaw
    lpcLiquidationNotionalAssets p `shouldBe` Just 18457885861506
    lpcLiquidationThresholdPrice p `shouldBe` Just 94407065
    lpcPriceMoveBps p `shouldBe` Just (-22.8)
    lpcMaintenanceMarginAssets p `shouldBe` Just 18457885861
    lpcPreLiquidationEquityAssets p `shouldBe` Just 17813336862
    lpcMaintenanceShortfallAssets p `shouldBe` Just 644548999

    -- Fee share checks (exact 50/50/0 split including 1 micro-USDG rounding dust to LPs)
    let f = lfFeeShare forensics
    lfsSource f `shouldBe` "receipt_verified"
    lfsTotalChargeAssets f `shouldBe` Just 18410719797
    lfsEffectiveChargeBps f `shouldBe` Just 9.97
    lfsKeeperBountyAssets f `shouldBe` 9205359898
    lfsLpFeeShareAssets f `shouldBe` Just 9205359899
    lfsProtocolTreasuryFeeAssets f `shouldBe` Just 0
    lfsKeeperShareBps f `shouldBe` Just 5000
    lfsLpShareBps f `shouldBe` Just 5000
    lfsProtocolShareBps f `shouldBe` Just 0

    -- Exact 6-decimal settlement reconciliation checks
    let s = lfSettlement forensics
    lsrReceiptAvailable s `shouldBe` True
    lsrActiveMarginUnlockedAssets s `shouldBe` Just 66936561240
    lsrLiquidationReserveUnlockedAssets s `shouldBe` Just 18410719797
    lsrTotalMarginUnlockedAssets s `shouldBe` Just 85347281037
    lsrCarryRealizedAssets s `shouldBe` Just 1957160628
    lsrDirectionalPnlAssets s `shouldBe` Just (-47166063750)
    lsrVpiOrOtherClawbackAssets s `shouldBe` Just 0
    lsrBadDebtAssets s `shouldBe` Just 0
    lsrTotalDebitedAssets s `shouldBe` Just 67533944175
    lsrNetAccountChangeAssets s `shouldBe` Just (-67533944175)
    lsrReturnedToFreeBalanceAssets s `shouldBe` Just 17813336862
    lsrFreeBalanceSeizedAssets s `shouldBe` Just 0

    -- Batch context
    lfBatch forensics
      `shouldBe` Just
        LiquidationBatchContext
          { lbcIsBatch = True
          , lbcBatchIndex = Just 0
          , lbcTotalItems = 1
          , lbcLiquidatedCount = 1
          , lbcSkippedSolventCount = 0
          , lbcSkippedNoPositionCount = 0
          , lbcFailedCount = 0
          , lbcResult = Just "Liquidated"
          }

  it "tracks non-zero protocol treasury fee share (50/30/20 split) from receipt transfers" $ do
    let policyWithTreasury =
          defaultPolicy
            { llpKeeperShareBps = Just 5000
            , llpProtocolShareBps = Just 2000
            }
        receipt =
          mkReceipt
            [ mkMarginUnlocked 2 traderAddr 3 10000000
            , mkMarginUnlocked 3 traderAddr 0 50000000
            , mkAssetSeized 4 traderAddr 33000000 housePoolAddr -- 30 USDG loss + 3 USDG LP fee
            , mkReservedTransfer 5 traderAddr keeperAddr 5000000
            , mkReservedTransfer 6 traderAddr treasuryAddr 2000000
            , mkPositionLiquidated 7 traderAddr 0 (10000 * 10 ^ (18 :: Int)) 100000000 5000000
            ]
        decoded = decodeLiquidationReceipt testCfg (Just keeperAddr) receipt
        mSlice = Map.lookup 7 (dlrSlicesByLogIndex decoded)
        evInput =
          LiquidationEventInput
            { leiAccount = traderAddr
            , leiSide = Just 0
            , leiPrice = Just 100000000
            , leiSize = Just (10000 * 10 ^ (18 :: Int))
            , leiKeeperBountyAssets = Just 5000000
            , leiTxHash = sampleTxHash
            , leiBlockNumber = 334145757
            , leiLogIndex = 7
            , leiTimestamp = 1796119562
            , leiExecutorAddress = Just keeperAddr
            }
        forensics = buildLiquidationForensics testCfg policyWithTreasury evInput Nothing Nothing Nothing mSlice []
        f = lfFeeShare forensics
        s = lfSettlement forensics

    lfsSource f `shouldBe` "receipt_verified"
    lfsTotalChargeAssets f `shouldBe` Just 10000000
    lfsKeeperBountyAssets f `shouldBe` 5000000
    lfsLpFeeShareAssets f `shouldBe` Just 3000000
    lfsProtocolTreasuryFeeAssets f `shouldBe` Just 2000000
    lfsKeeperShareBps f `shouldBe` Just 5000
    lfsLpShareBps f `shouldBe` Just 3000
    lfsProtocolShareBps f `shouldBe` Just 2000
    lfsPolicyLpShareBps f `shouldBe` Just 3000
    lsrTotalDebitedAssets s `shouldBe` Just 40000000
    lsrReturnedToFreeBalanceAssets s `shouldBe` Just 20000000

  it "isolates per-account slices across multi-account batch liquidations without cross-bleeding" $ do
    let receipt =
          mkReceipt
            [ mkMarginUnlocked 1 traderAddr 3 4000000
            , mkMarginUnlocked 2 traderAddr 0 20000000
            , mkAssetSeized 3 traderAddr 15000000 housePoolAddr
            , mkReservedTransfer 4 traderAddr keeperAddr 2000000
            , mkPositionLiquidated 5 traderAddr 0 (1000 * 10 ^ (18 :: Int)) 100000000 2000000
            , mkBatchItem 6 0 traderAddr 0 2000000
            , mkBatchItem 7 1 "0x3333333333333333333333333333333333333333" 2 0 -- SkippedSolvent
            , mkMarginUnlocked 8 traderAddrB 3 8000000
            , mkMarginUnlocked 9 traderAddrB 0 30000000
            , mkAssetSeized 10 traderAddrB 26000000 housePoolAddr
            , mkReservedTransfer 11 traderAddrB keeperAddr 4000000
            , mkPositionLiquidated 12 traderAddrB 1 (2000 * 10 ^ (18 :: Int)) 95000000 4000000
            , mkBatchItem 13 2 traderAddrB 0 4000000
            ]
        decoded = decodeLiquidationReceipt testCfg (Just keeperAddr) receipt
        mSliceA = Map.lookup 5 (dlrSlicesByLogIndex decoded)
        mSliceB = Map.lookup 12 (dlrSlicesByLogIndex decoded)

    fmap dlsLiquidationReserveUnlockedAssets mSliceA `shouldBe` Just 4000000
    fmap dlsHousePoolSettlementSeizedAssets mSliceA `shouldBe` Just 15000000
    fmap dlsLiquidationReserveUnlockedAssets mSliceB `shouldBe` Just 8000000
    fmap dlsHousePoolSettlementSeizedAssets mSliceB `shouldBe` Just 26000000
    map lbiResult (dlrBatchItems decoded)
      `shouldBe` [LiquidationBatchLiquidated, LiquidationBatchSkippedSolvent, LiquidationBatchLiquidated]

  it "flags bad debt when HousePool recovery after LP fee is lower than directional price loss" $ do
    let sz = 100000 * (10 ^ (18 :: Int))
        openRow =
          PositionActivityRow
            { parActivityType = "Open"
            , parOrderId = Just 99
            , parSide = Just 0
            , parPrice = Just 90000000
            , parSizeDelta = Just sz
            , parAmountAssets = Just 500000000
            , parPnlAssets = Nothing
            , parFeeAssets = Nothing
            , parVpiAssets = Nothing
            , parKeeperBountyAssets = Nothing
            , parTxHash = openTxHash
            , parBlockNumber = 100
            , parLogIndex = 1
            , parTimestamp = 1700000000
            , parExecution = Nothing
            }
        -- Price jumped from 90M to 96M raw -> 6,000 USDG directional loss on 100,000 plDXY
        liqRow =
          openRow
            { parActivityType = "Liquidated"
            , parOrderId = Nothing
            , parPrice = Just 96000000
            , parAmountAssets = Just 50000000
            , parKeeperBountyAssets = Just 50000000
            , parTxHash = sampleTxHash
            , parBlockNumber = 200
            , parLogIndex = 10
            , parTimestamp = 1700000600
            }
        mLifecycle =
          case reconstructPositionLifecycles 0 Nothing Nothing [openRow, liqRow] of
            (lc : _) -> Just lc
            [] -> Nothing
        -- Only 5,000 USDG total collateral unlocked (4,900 active + 100 reserve):
        -- 50 USDG keeper bounty + 50 USDG LP fee + 4,900 USDG toward 6,000 USDG loss -> 1,100 USDG bad debt!
        receipt =
          mkReceipt
            [ mkMarginUnlocked 6 traderAddr 3 100000000
            , mkMarginUnlocked 7 traderAddr 0 4900000000
            , mkAssetSeized 8 traderAddr 4950000000 housePoolAddr
            , mkReservedTransfer 9 traderAddr keeperAddr 50000000
            , mkPositionLiquidated 10 traderAddr 0 sz 96000000 50000000
            ]
        decoded = decodeLiquidationReceipt testCfg (Just keeperAddr) receipt
        mSlice = Map.lookup 10 (dlrSlicesByLogIndex decoded)
        evInput =
          LiquidationEventInput
            { leiAccount = traderAddr
            , leiSide = Just 0
            , leiPrice = Just 96000000
            , leiSize = Just sz
            , leiKeeperBountyAssets = Just 50000000
            , leiTxHash = sampleTxHash
            , leiBlockNumber = 200
            , leiLogIndex = 10
            , leiTimestamp = 1700000600
            , leiExecutorAddress = Just keeperAddr
            }
        forensics = buildLiquidationForensics testCfg defaultPolicy evInput Nothing Nothing mLifecycle mSlice []
        s = lfSettlement forensics

    lsrDirectionalPnlAssets s `shouldBe` Just (-6000000000)
    lsrBadDebtAssets s `shouldBe` Just 1100000000
    lsrReturnedToFreeBalanceAssets s `shouldBe` Just 0

  it "degrades gracefully without fabricating settlement zeros when RPC receipt is unavailable" $ do
    let evInput =
          LiquidationEventInput
            { leiAccount = traderAddr
            , leiSide = Just 0
            , leiPrice = Just 94410358
            , leiSize = Just (19550700 * 10 ^ (18 :: Int))
            , leiKeeperBountyAssets = Just 9205359898
            , leiTxHash = sampleTxHash
            , leiBlockNumber = 334145757
            , leiLogIndex = 15
            , leiTimestamp = 1796119562
            , leiExecutorAddress = Just keeperAddr
            }
        forensics = buildLiquidationForensics testCfg defaultPolicy evInput Nothing Nothing Nothing Nothing []

    lsrReceiptAvailable (lfSettlement forensics) `shouldBe` False
    lsrActiveMarginUnlockedAssets (lfSettlement forensics) `shouldBe` Nothing
    lsrCarryRealizedAssets (lfSettlement forensics) `shouldBe` Nothing
    lsrReturnedToFreeBalanceAssets (lfSettlement forensics) `shouldBe` Nothing
    lfsSource (lfFeeShare forensics) `shouldBe` "policy_derived"
    lfsTotalChargeAssets (lfFeeShare forensics) `shouldBe` Just 18410719796
    lfsLpFeeShareAssets (lfFeeShare forensics) `shouldBe` Just 9205359898
    lpcLiquidationNotionalAssets (lfPosition forensics) `shouldBe` Just 18457885861506

  it "identifies the contiguous first-breach update across multi-tick streaks, ignores earlier recovered dips, and handles adverse-confidence breaches" $ do
    let execPayload =
          PayloadDetailRow
            { pdrId = 105
            , pdrMinPublishTime = 1700000100
            , pdrMaxPublishTime = 1700000100
            , pdrFetchedAt = 1700000101
            , pdrSource = "backend_hermes_latest_v2"
            , pdrBasketPrice = Just 95000000
            , pdrComponentPrices = Nothing
            , pdrVaaCount = 6
            }
        -- Newest first: 105, 104, 103 are breaching (>= 94500000); 102 is solvent; 101 was an earlier recovered dip!
        ticksLong =
          [ OracleTickSample 105 1700000100 1700000100 95000000
          , OracleTickSample 104 1700000095 1700000095 94800000
          , OracleTickSample 103 1700000090 1700000090 94600000
          , OracleTickSample 102 1700000085 1700000085 94400000
          , OracleTickSample 101 1700000080 1700000080 94700000
          ]
    selectFirstBreachingUpdate 0 94500000 execPayload ticksLong
      `shouldBe` Just
        FirstBreachResolution
          { fbrUpdateId = 103
          , fbrMinPublishTime = 1700000090
          , fbrMaxPublishTime = 1700000090
          , fbrBasketPrice = 94600000
          , fbrTriggerKind = "basket_mark"
          , fbrBreachingUpdatesCount = 3
          , fbrPriorSolventUpdateId = Just 102
          , fbrPriorSolventMaxPublishTime = Just 1700000085
          , fbrPriorSolventBasketPrice = Just 94400000
          }

    -- Short side breaches when raw price <= threshold
    let ticksShort =
          [ OracleTickSample 205 1700000100 1700000100 93000000
          , OracleTickSample 204 1700000095 1700000095 93500000
          , OracleTickSample 203 1700000090 1700000090 94100000
          ]
    selectFirstBreachingUpdate 1 94000000 (execPayload {pdrId = 205, pdrBasketPrice = Just 93000000}) ticksShort
      `shouldBe` Just
        FirstBreachResolution
          { fbrUpdateId = 204
          , fbrMinPublishTime = 1700000095
          , fbrMaxPublishTime = 1700000095
          , fbrBasketPrice = 93500000
          , fbrTriggerKind = "basket_mark"
          , fbrBreachingUpdatesCount = 2
          , fbrPriorSolventUpdateId = Just 203
          , fbrPriorSolventMaxPublishTime = Just 1700000090
          , fbrPriorSolventBasketPrice = Just 94100000
          }

    -- Adverse-confidence-only breach: neutral basket still < threshold
    let advPayload = execPayload {pdrId = 305, pdrBasketPrice = Just 94499500}
        ticksAdv =
          [ OracleTickSample 305 1700000100 1700000100 94499500
          , OracleTickSample 304 1700000095 1700000095 94490000
          ]
    selectFirstBreachingUpdate 0 94500000 advPayload ticksAdv
      `shouldBe` Just
        FirstBreachResolution
          { fbrUpdateId = 305
          , fbrMinPublishTime = 1700000100
          , fbrMaxPublishTime = 1700000100
          , fbrBasketPrice = 94499500
          , fbrTriggerKind = "adverse_confidence"
          , fbrBreachingUpdatesCount = 1
          , fbrPriorSolventUpdateId = Just 304
          , fbrPriorSolventMaxPublishTime = Just 1700000095
          , fbrPriorSolventBasketPrice = Just 94490000
          }
