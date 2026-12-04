module Plether.Handlers.InsightsDegradedRiskSpec (spec) where

import qualified Data.ByteString as BS
import Plether.Ethereum.Abi (encodeBool, encodeInt256, encodeUint256)
import Plether.Handlers.InsightsDegradedRisk
  ( ClosePreviewResult (..)
  , DegradedPositionRisk (..)
  , DegradedRiskSeverity (..)
  , DegradedRiskSummary (..)
  , EnginePositionSnapshot (..)
  , LiquidationPreviewResult (..)
  , PoolRiskMetrics (..)
  , PoolRiskStatus (..)
  , ProtocolAccountingSnapshot (..)
  , SideStateSnapshot (..)
  , StressCheckResult (..)
  , aggregateDegradedRiskSummary
  , computePoolRiskMetrics
  , computeSettlementBufferAssets
  , computeStressBasketPrice
  , decodeClosePreview
  , decodeEnginePosition
  , decodeLiquidationPreview
  , decodeProtocolAccountingSnapshot
  , decodeSideState
  , evaluatePositionDegradedRisk
  , minPositionsToExhaustHeadroom
  )
import Test.Hspec

mkPoolSnap :: Integer -> Integer -> Bool -> ProtocolAccountingSnapshot
mkPoolSnap eff liab degraded =
  ProtocolAccountingSnapshot
    { pasPoolAssets = eff + 1000000000
    , pasNetPhysicalAssets = eff
    , pasMaxLiabilityAssets = liab
    , pasEffectiveSolvencyAssets = eff
    , pasWithdrawalReservedAssets = 0
    , pasFreeAssets = eff
    , pasProtocolTreasuryBalanceAssets = 0
    , pasTotalTraderClaimBalanceAssets = 1000000000
    , pasDegradedMode = degraded
    , pasHasLiveLiability = liab > 0
    }

mkClosePreview :: Bool -> Integer -> Integer -> Bool -> Bool -> Integer -> Integer -> ClosePreviewResult
mkClosePreview valid pnl freshPayout triggers postOp effAfter liabAfter =
  ClosePreviewResult
    { cpValid = valid
    , cpInvalidReason = if valid then 0 else 3
    , cpExecutionPrice = 100000000
    , cpSizeDelta = 100000000000000000000
    , cpRealizedPnlAssets = pnl
    , cpVpiDeltaAssets = 0
    , cpVpiAssets = 0
    , cpExecutionFeeAssets = 1000000
    , cpFreshTraderPayoutAssets = freshPayout
    , cpImmediatePayoutAssets = freshPayout
    , cpDeferredPayoutAssets = 0
    , cpTriggersDegradedMode = triggers
    , cpPostOpDegradedMode = postOp
    , cpEffectiveAssetsAfterAssets = effAfter
    , cpMaxLiabilityAfterAssets = liabAfter
    }

mkLiqPreview :: Bool -> Bool -> Bool -> Integer -> Integer -> LiquidationPreviewResult
mkLiqPreview liquidatable triggers postOp effAfter liabAfter =
  LiquidationPreviewResult
    { lpLiquidatable = liquidatable
    , lpOraclePrice = 100000000
    , lpEquityAssets = 1000000
    , lpPnlAssets = -500000000
    , lpKeeperBountyAssets = 5000000
    , lpFreshTraderPayoutAssets = 0
    , lpImmediatePayoutAssets = 0
    , lpTriggersDegradedMode = triggers
    , lpPostOpDegradedMode = postOp
    , lpEffectiveAssetsAfterAssets = effAfter
    , lpMaxLiabilityAfterAssets = liabAfter
    }

spec :: Spec
spec = describe "Plether.Handlers.InsightsDegradedRisk" $ do
  it "computes ceil(L * settlementBufferBps / 10_000)" $ do
    -- 1,000,000 USDG * 25 bps = 2,500 USDG exact
    computeSettlementBufferAssets 1000000000000 25 `shouldBe` 2500000000
    -- Non-exact division rounds up
    computeSettlementBufferAssets 1 25 `shouldBe` 1
    computeSettlementBufferAssets 0 25 `shouldBe` 0

  it "applies inverse stress directions and clamps strictly inside (0, CAP_PRICE)" $ do
    computeStressBasketPrice 100000000 (-100) `shouldBe` 99000000
    computeStressBasketPrice 100000000 200 `shouldBe` 102000000
    computeStressBasketPrice 199000000 200 `shouldBe` 199999999
    computeStressBasketPrice 10 (-20000) `shouldBe` 1

  it "classifies pool status as healthy, buffer_constrained, and degraded" $ do
    let longSide = SideStateSnapshot 80000000000 1000 1000 10000000000
        shortSide = SideStateSnapshot 100000000000 1200 1200 12000000000
        -- L = 100k, B = 250 USDG (25 bps).
        -- Healthy: E = 105k >= 100.25k
        healthy = computePoolRiskMetrics (mkPoolSnap 105000000000 100000000000 False) longSide shortSide 25 99000000 "pyth_hermes" (Just 1700000000) 100000000
        -- Buffer constrained: E = 100.1k (< 100.25k, >= 100k)
        constrained = computePoolRiskMetrics (mkPoolSnap 100100000000 100000000000 False) longSide shortSide 25 99000000 "pyth_hermes" Nothing 100000000
        -- Degraded: degradedMode == True, E = 98k < L = 100k -> shortfall 2k
        degraded = computePoolRiskMetrics (mkPoolSnap 98000000000 100000000000 True) longSide shortSide 25 99000000 "pyth_hermes" Nothing 100000000

    prmStatus healthy `shouldBe` PoolHealthy
    prmHeadroomAssets healthy `shouldBe` 5000000000
    prmHeadroomPctOfLiabilityBps healthy `shouldBe` Just 500
    prmLiabilityFloorAssets healthy `shouldBe` 80000000000
    prmDominantSide healthy `shouldBe` "short"
    prmMarkDriftBps healthy `shouldBe` Just (-100)

    prmStatus constrained `shouldBe` PoolBufferConstrained
    prmStatus degraded `shouldBe` PoolDegraded
    prmHeadroomAssets degraded `shouldBe` (-2000000000)
    prmRecapitalizationShortfallAssets degraded `shouldBe` 2000000000

  it "classifies critical triggers, stress near-triggers, cluster contributors, and liability anchors" $ do
    -- E = 105k, L = 100k -> H = +5k; L_long = 100k, L_short = 95k
    let longSide = SideStateSnapshot 100000000000 1000 1000 20000000000
        shortSide = SideStateSnapshot 95000000000 950 950 20000000000
        pool = computePoolRiskMetrics (mkPoolSnap 105000000000 100000000000 False) longSide shortSide 25 98000000 "pyth_hermes" Nothing 100000000

        -- 1) Live single-close trigger: E_after = 98k < L_after = 99k -> headroomAfter = -1k, triggersDegradedMode = True
        p1 =
          evaluatePositionDegradedRisk
            pool
            "0x111"
            (Just "alice")
            (EnginePositionSnapshot 50000000000000000000000 5000000000 100000000 50000000000 0 1700000000 0)
            (Just (mkClosePreview True 7000000000 7000000000 True True 98000000000 99000000000))
            (Just (mkLiqPreview False False False 105000000000 100000000000))
            []

        -- 2) Near trigger via -1% stress (not live trigger, consumes 2k / 5k = 40% live)
        p2 =
          evaluatePositionDegradedRisk
            pool
            "0x222"
            Nothing
            (EnginePositionSnapshot 30000000000000000000000 5000000000 100000000 50000000000 0 1700000000 0)
            (Just (mkClosePreview True 2000000000 2000000000 False False 103000000000 100000000000))
            Nothing
            [StressCheckResult (-100) 97020000 True True True (-500000000) 5500000000]

        -- 3) Liability anchor on opposing side (SHORT, 95k / 100k = 95% of L, closing improves headroom)
        p3 =
          evaluatePositionDegradedRisk
            pool
            "0x333"
            (Just "anchor")
            (EnginePositionSnapshot 95000000000000000000000 30000000000 100000000 95000000000 1 1700000000 0)
            (Just (mkClosePreview True (-2000000000) 0 False False 107000000000 100000000000))
            Nothing
            []

    dprSeverity p1 `shouldBe` SeverityCritical
    dprHeadroomAfterCloseAssets p1 `shouldBe` (-1000000000)
    dprHeadroomConsumedAssets p1 `shouldBe` 6000000000
    dprShareOfHeadroomConsumedBps p1 `shouldBe` 12000

    dprSeverity p2 `shouldBe` SeverityHigh
    dprTriggersAtStress1Pct p2 `shouldBe` True
    dprShareOfHeadroomConsumedBps p2 `shouldBe` 4000

    dprSeverity p3 `shouldBe` SeveritySafe
    dprIsLiabilityAnchor p3 `shouldBe` True
    dprMaxProfitShareOfLiabilityBps p3 `shouldBe` 9500
    dprHeadroomDeltaAssets p3 `shouldBe` 2000000000

    let summary = aggregateDegradedRiskSummary pool [p1, p2, p3]
    drsSingleTriggerCount summary `shouldBe` 1
    drsNearTriggerCount summary `shouldBe` 1
    drsStress1PctTriggerCount summary `shouldBe` 1
    drsAnchorCount summary `shouldBe` 3
    drsCollectiveLongHeadroomConsumedAssets summary `shouldBe` 8000000000
    drsCollectiveShortHeadroomConsumedAssets summary `shouldBe` 0
    drsCollectiveExceedsHeadroom summary `shouldBe` True
    drsMinClosesToExhaustHeadroom summary `shouldBe` Just 1
    drsCompleteLiabilityCoverage summary `shouldBe` True

  it "identifies recovery candidates when degradedMode is already latched" $ do
    let longSide = SideStateSnapshot 100000000000 1000 1000 20000000000
        shortSide = SideStateSnapshot 50000000000 500 500 20000000000
        pool = computePoolRiskMetrics (mkPoolSnap 95000000000 100000000000 True) longSide shortSide 25 100000000 "pyth_hermes" Nothing 100000000
        -- Closing this large anchor drops L from 100k to 50k -> E_after 95k >= L_after 50k -> resolves degraded mode
        anchor =
          evaluatePositionDegradedRisk
            pool
            "0xAAA"
            Nothing
            (EnginePositionSnapshot 50000000000000000000000 10000000000 100000000 100000000000 0 1700000000 0)
            (Just (mkClosePreview True 0 0 False False 95000000000 50000000000))
            Nothing
            []
    dprResolvesDegradedMode anchor `shouldBe` True
    dprSeverity anchor `shouldBe` SeveritySafe
    dprHeadroomAfterCloseAssets anchor `shouldBe` 45000000000

  it "computes minimum greedy closes to exhaust headroom" $ do
    minPositionsToExhaustHeadroom 5000 [2000, 1500, 2500, 1000] `shouldBe` (Just 3, 6000)
    minPositionsToExhaustHeadroom 5000 [2000, 1500] `shouldBe` (Nothing, 0)

  it "decodes ABI responses for snapshot, side, position, close preview, and liquidation preview" $ do
    let snapBytes =
          mconcat
            [ encodeUint256 120000
            , encodeUint256 119000
            , encodeUint256 100000
            , encodeUint256 115000
            , encodeUint256 2000
            , encodeUint256 113000
            , encodeUint256 500
            , encodeUint256 5000
            , encodeBool True
            , encodeBool True
            ]
    case decodeProtocolAccountingSnapshot snapBytes of
      Nothing -> expectationFailure "expected decoded accounting snapshot"
      Just s -> do
        pasPoolAssets s `shouldBe` 120000
        pasMaxLiabilityAssets s `shouldBe` 100000
        pasEffectiveSolvencyAssets s `shouldBe` 115000
        pasTotalTraderClaimBalanceAssets s `shouldBe` 5000
        pasDegradedMode s `shouldBe` True

    let sideBytes = mconcat [encodeUint256 777, encodeUint256 888, encodeUint256 999, encodeUint256 111]
    decodeSideState sideBytes `shouldBe` Just (SideStateSnapshot 777 888 999 111)

    let posBytes =
          mconcat
            [ encodeUint256 1000
            , encodeUint256 200
            , encodeUint256 99000000
            , encodeUint256 500
            , encodeUint256 1
            , encodeUint256 1700000000
            , encodeInt256 (-42)
            ]
    decodeEnginePosition posBytes `shouldBe` Just (EnginePositionSnapshot 1000 200 99000000 500 1 1700000000 (-42))

    let closeBytes =
          mconcat
            [ encodeBool True -- 0 valid
            , encodeUint256 0 -- 1 invalidReason
            , encodeUint256 98000000 -- 2 executionPrice
            , encodeUint256 1000 -- 3 sizeDelta
            , encodeInt256 (-150) -- 4 realizedPnlAssets
            , encodeInt256 10 -- 5 vpiDeltaAssets
            , encodeUint256 20 -- 6 vpiAssets
            , encodeUint256 5 -- 7 executionFeeAssets
            , encodeUint256 300 -- 8 freshTraderPayoutAssets
            , encodeUint256 0 -- 9
            , encodeUint256 0 -- 10
            , encodeUint256 250 -- 11 immediatePayoutAssets
            , encodeUint256 50 -- 12
            , encodeUint256 0 -- 13
            , encodeUint256 0 -- 14
            , encodeUint256 0 -- 15
            , encodeBool True -- 16 triggersDegradedMode
            , encodeBool True -- 17 postOpDegradedMode
            , encodeUint256 90000 -- 18 effectiveAssetsAfterAssets
            , encodeUint256 95000 -- 19 maxLiabilityAfterAssets
            , encodeUint256 0 -- 20
            , encodeUint256 0 -- 21
            , encodeUint256 0 -- 22
            , encodeUint256 0 -- 23
            , encodeUint256 0 -- 24
            , encodeUint256 50 -- 25 deferredPayoutAssets
            ]
    case decodeClosePreview closeBytes of
      Nothing -> expectationFailure "expected decoded close preview"
      Just cp -> do
        cpValid cp `shouldBe` True
        cpRealizedPnlAssets cp `shouldBe` (-150)
        cpFreshTraderPayoutAssets cp `shouldBe` 300
        cpImmediatePayoutAssets cp `shouldBe` 250
        cpDeferredPayoutAssets cp `shouldBe` 50
        cpTriggersDegradedMode cp `shouldBe` True
        cpEffectiveAssetsAfterAssets cp `shouldBe` 90000
        cpMaxLiabilityAfterAssets cp `shouldBe` 95000

    let liqBytes =
          mconcat
            [ encodeBool True -- 0 liquidatable
            , encodeUint256 97000000 -- 1 oraclePrice
            , encodeInt256 (-10) -- 2 equityAssets
            , encodeInt256 (-200) -- 3 pnlAssets
            , encodeUint256 100 -- 4
            , encodeUint256 50 -- 5
            , encodeUint256 15 -- 6 keeperBountyAssets
            , encodeUint256 10 -- 7
            , encodeUint256 25 -- 8
            , encodeUint256 100 -- 9
            , encodeUint256 0 -- 10
            , encodeUint256 40 -- 11 freshTraderPayoutAssets
            , encodeUint256 0 -- 12
            , encodeUint256 0 -- 13
            , encodeUint256 40 -- 14 immediatePayoutAssets
            , encodeUint256 0 -- 15
            , encodeBool True -- 16 triggersDegradedMode
            , encodeBool True -- 17 postOpDegradedMode
            , encodeUint256 80000 -- 18 effectiveAssetsAfterAssets
            , encodeUint256 85000 -- 19 maxLiabilityAfterAssets
            ]
    case decodeLiquidationPreview liqBytes of
      Nothing -> expectationFailure "expected decoded liquidation preview"
      Just lp -> do
        lpLiquidatable lp `shouldBe` True
        lpPnlAssets lp `shouldBe` (-200)
        lpKeeperBountyAssets lp `shouldBe` 15
        lpTriggersDegradedMode lp `shouldBe` True
        lpEffectiveAssetsAfterAssets lp `shouldBe` 80000
        lpMaxLiabilityAfterAssets lp `shouldBe` 85000

    decodeProtocolAccountingSnapshot (BS.replicate 319 0) `shouldBe` Nothing
    decodeClosePreview (BS.replicate 800 0) `shouldBe` Nothing
    decodeLiquidationPreview (BS.replicate 600 0) `shouldBe` Nothing
