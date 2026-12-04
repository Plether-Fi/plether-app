module Plether.Handlers.InsightsDegradedRisk
  ( PoolRiskStatus (..)
  , DegradedRiskSeverity (..)
  , ProtocolAccountingSnapshot (..)
  , SideStateSnapshot (..)
  , EnginePositionSnapshot (..)
  , ClosePreviewResult (..)
  , LiquidationPreviewResult (..)
  , StressCheckResult (..)
  , DegradedPositionRisk (..)
  , PoolRiskMetrics (..)
  , DegradedRiskSummary (..)
  , poolRiskStatusText
  , degradedRiskSeverityText
  , degradedRiskSeverityRank
  , computeSettlementBufferAssets
  , computeStressBasketPrice
  , computePoolRiskMetrics
  , evaluatePositionDegradedRisk
  , aggregateDegradedRiskSummary
  , minPositionsToExhaustHeadroom
  , decodeProtocolAccountingSnapshot
  , decodeSideState
  , decodeEnginePosition
  , decodeClosePreview
  , decodeLiquidationPreview
  , latestLiveBasketPriceSql
  , getLiquidityDegradedRiskResponse
  ) where

import Control.Concurrent.Async (concurrently)
import Control.Exception (SomeAsyncException, SomeException, fromException, throwIO, try)
import Data.Aeson (Value (..), object, (.=))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Either (isRight)
import Data.List (foldl', nub, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime, defaultTimeLocale, formatTime)
import Data.Time.Clock.POSIX (getPOSIXTime, posixSecondsToUTCTime)
import Database.PostgreSQL.Simple (Connection, In (..), Only (..), Query, query, query_)
import Database.PostgreSQL.Simple.Transaction
  ( IsolationLevel (RepeatableRead)
  , ReadWriteMode (ReadOnly)
  , TransactionMode (..)
  , withTransactionMode
  )
import Plether.Cache (SingleFlightCache, newRefreshingSingleFlightCache, runSingleFlightCache)
import Plether.Config (Config (..))
import Plether.Database (DbPool, withDb)
import Plether.Ethereum.Abi
  ( decodeBool
  , decodeInt256
  , decodeUint256
  , encodeAddress
  , encodeCall
  , encodeUint256
  , selector
  )
import Plether.Ethereum.Client (EthClient, ethBlockNumber)
import qualified Plether.Ethereum.Multicall as Multicall
import Plether.Handlers.InsightsFadRisk (openAccountsForFadRiskSql)
import Plether.Handlers.InsightsPositions
  ( computeNotionalAssets
  , computeUnrealizedPnl
  , plDxyCapPrice
  )
import qualified Plether.Logging as Log
import qualified Plether.Perps.Manifest as Manifest
import Plether.Types (ApiError, ApiResponse, mkResponse)
import qualified Plether.Types.Error as E
import System.IO.Unsafe (unsafePerformIO)
import System.Timeout (timeout)
import Text.Read (readMaybe)

defaultSettlementBufferBps :: Integer
defaultSettlementBufferBps = 25

anchorThresholdBps :: Integer
anchorThresholdBps = 1000 -- 10.0% of L

nearTriggerHeadroomBps :: Integer
nearTriggerHeadroomBps = 5000 -- 50.0% of headroom

maxAccountsScanned :: Int
maxAccountsScanned = 200

positionChunkSize :: Int
positionChunkSize = 40

previewChunkSize :: Int
previewChunkSize = 10

stressTopPositionsCount :: Int
stressTopPositionsCount = 20

stressMoveBpsList :: [Integer]
stressMoveBpsList = [100, 200] -- 1% and 2% favorable moves

data PoolRiskStatus
  = PoolHealthy
  | PoolBufferConstrained
  | PoolDegraded
  deriving stock (Eq, Show)

poolRiskStatusText :: PoolRiskStatus -> Text
poolRiskStatusText = \case
  PoolHealthy -> "healthy"
  PoolBufferConstrained -> "buffer_constrained"
  PoolDegraded -> "degraded"

data DegradedRiskSeverity
  = SeverityCritical
  | SeverityHigh
  | SeverityMedium
  | SeveritySafe
  deriving stock (Eq, Show)

degradedRiskSeverityText :: DegradedRiskSeverity -> Text
degradedRiskSeverityText = \case
  SeverityCritical -> "critical"
  SeverityHigh -> "high"
  SeverityMedium -> "medium"
  SeveritySafe -> "safe"

degradedRiskSeverityRank :: DegradedRiskSeverity -> Int
degradedRiskSeverityRank = \case
  SeverityCritical -> 0
  SeverityHigh -> 1
  SeverityMedium -> 2
  SeveritySafe -> 3

data ProtocolAccountingSnapshot = ProtocolAccountingSnapshot
  { pasPoolAssets :: Integer
  , pasNetPhysicalAssets :: Integer
  , pasMaxLiabilityAssets :: Integer
  , pasEffectiveSolvencyAssets :: Integer
  , pasWithdrawalReservedAssets :: Integer
  , pasFreeAssets :: Integer
  , pasProtocolTreasuryBalanceAssets :: Integer
  , pasTotalTraderClaimBalanceAssets :: Integer
  , pasDegradedMode :: Bool
  , pasHasLiveLiability :: Bool
  }
  deriving stock (Eq, Show)

data SideStateSnapshot = SideStateSnapshot
  { ssMaxProfitAssets :: Integer
  , ssOpenInterest :: Integer
  , ssEntryNotional :: Integer
  , ssTotalMargin :: Integer
  }
  deriving stock (Eq, Show)

data EnginePositionSnapshot = EnginePositionSnapshot
  { epSize :: Integer
  , epMargin :: Integer
  , epEntryPrice :: Integer
  , epMaxProfitAssets :: Integer
  , epSide :: Int
  , epLastUpdateTime :: Integer
  , epVpiAccrued :: Integer
  }
  deriving stock (Eq, Show)

data ClosePreviewResult = ClosePreviewResult
  { cpValid :: Bool
  , cpInvalidReason :: Int
  , cpExecutionPrice :: Integer
  , cpSizeDelta :: Integer
  , cpRealizedPnlAssets :: Integer
  , cpVpiDeltaAssets :: Integer
  , cpVpiAssets :: Integer
  , cpExecutionFeeAssets :: Integer
  , cpFreshTraderPayoutAssets :: Integer
  , cpImmediatePayoutAssets :: Integer
  , cpDeferredPayoutAssets :: Integer
  , cpTriggersDegradedMode :: Bool
  , cpPostOpDegradedMode :: Bool
  , cpEffectiveAssetsAfterAssets :: Integer
  , cpMaxLiabilityAfterAssets :: Integer
  }
  deriving stock (Eq, Show)

data LiquidationPreviewResult = LiquidationPreviewResult
  { lpLiquidatable :: Bool
  , lpOraclePrice :: Integer
  , lpEquityAssets :: Integer
  , lpPnlAssets :: Integer
  , lpKeeperBountyAssets :: Integer
  , lpFreshTraderPayoutAssets :: Integer
  , lpImmediatePayoutAssets :: Integer
  , lpTriggersDegradedMode :: Bool
  , lpPostOpDegradedMode :: Bool
  , lpEffectiveAssetsAfterAssets :: Integer
  , lpMaxLiabilityAfterAssets :: Integer
  }
  deriving stock (Eq, Show)

data StressCheckResult = StressCheckResult
  { scBasketDeltaBps :: Integer
  , scStressPrice :: Integer
  , scValid :: Bool
  , scTriggersDegradedMode :: Bool
  , scPostOpDegradedMode :: Bool
  , scHeadroomAfterAssets :: Integer
  , scFreshTraderPayoutAssets :: Integer
  }
  deriving stock (Eq, Show)

data PoolRiskMetrics = PoolRiskMetrics
  { prmStatus :: PoolRiskStatus
  , prmDegradedMode :: Bool
  , prmPoolAssets :: Integer
  , prmEffectiveSolvencyAssets :: Integer
  , prmMaxLiabilityAssets :: Integer
  , prmTotalTraderClaimsAssets :: Integer
  , prmWithdrawalReservedAssets :: Integer
  , prmFreeAssets :: Integer
  , prmSettlementBufferBps :: Integer
  , prmSettlementBufferAssets :: Integer
  , prmHeadroomAssets :: Integer
  , prmHeadroomPctOfLiabilityBps :: Maybe Integer
  , prmRecapitalizationShortfallAssets :: Integer
  , prmLongMaxProfitAssets :: Integer
  , prmShortMaxProfitAssets :: Integer
  , prmLongOpenInterest :: Integer
  , prmShortOpenInterest :: Integer
  , prmLongTotalMargin :: Integer
  , prmShortTotalMargin :: Integer
  , prmLiabilityFloorAssets :: Integer
  , prmDominantSide :: Text
  , prmLivePrice :: Integer
  , prmLivePriceSource :: Text
  , prmLivePricePublishTime :: Maybe Integer
  , prmLastMarkPrice :: Integer
  , prmMarkDriftBps :: Maybe Integer
  }
  deriving stock (Eq, Show)

data DegradedPositionRisk = DegradedPositionRisk
  { dprAccount :: Text
  , dprDiscordUsername :: Maybe Text
  , dprSide :: Int
  , dprSize :: Integer
  , dprNotionalAssets :: Integer
  , dprMarginAssets :: Integer
  , dprEntryPrice :: Integer
  , dprMaxProfitAssets :: Integer
  , dprMaxProfitShareOfLiabilityBps :: Integer
  , dprMaxProfitShareOfSideBps :: Integer
  , dprUnrealizedPnlAssets :: Integer
  , dprClosePreviewValid :: Bool
  , dprClosePreviewInvalidReason :: Maybe Int
  , dprFreshTraderPayoutAssets :: Integer
  , dprImmediatePayoutAssets :: Integer
  , dprDeferredPayoutAssets :: Integer
  , dprCloseTriggersDegradedMode :: Bool
  , dprClosePostOpDegradedMode :: Bool
  , dprEffectiveAssetsAfterClose :: Integer
  , dprMaxLiabilityAfterClose :: Integer
  , dprHeadroomAfterCloseAssets :: Integer
  , dprHeadroomDeltaAssets :: Integer
  , dprHeadroomConsumedAssets :: Integer
  , dprShareOfHeadroomConsumedBps :: Integer
  , dprLiquidatableNow :: Bool
  , dprLiquidationTriggersDegradedMode :: Bool
  , dprLiquidationPostOpDegradedMode :: Bool
  , dprLiquidationHeadroomAfterAssets :: Maybe Integer
  , dprLiquidationFreshPayoutAssets :: Maybe Integer
  , dprActionType :: Text
  , dprStressChecks :: [StressCheckResult]
  , dprTriggersAtStress1Pct :: Bool
  , dprTriggersAtStress2Pct :: Bool
  , dprResolvesDegradedMode :: Bool
  , dprIsLiabilityAnchor :: Bool
  , dprSeverity :: DegradedRiskSeverity
  }
  deriving stock (Eq, Show)

data DegradedRiskSummary = DegradedRiskSummary
  { drsTotalOpenPositions :: Int
  , drsSingleTriggerCount :: Int
  , drsCloseTriggerCount :: Int
  , drsLiquidationTriggerCount :: Int
  , drsNearTriggerCount :: Int
  , drsStress1PctTriggerCount :: Int
  , drsStress2PctTriggerCount :: Int
  , drsClusterContributorCount :: Int
  , drsAnchorCount :: Int
  , drsRecoveryCandidateCount :: Int
  , drsCollectiveHeadroomConsumedAssets :: Integer
  , drsCollectiveLongHeadroomConsumedAssets :: Integer
  , drsCollectiveShortHeadroomConsumedAssets :: Integer
  , drsCollectiveLongContributorCount :: Int
  , drsCollectiveShortContributorCount :: Int
  , drsCollectiveExceedsHeadroom :: Bool
  , drsCollectiveLongExceedsHeadroom :: Bool
  , drsCollectiveShortExceedsHeadroom :: Bool
  , drsMinClosesToExhaustHeadroom :: Maybe Int
  , drsTopExhaustionConsumedAssets :: Integer
  , drsScannedLongMaxProfitAssets :: Integer
  , drsScannedShortMaxProfitAssets :: Integer
  , drsLongLiabilityCoverageBps :: Integer
  , drsShortLiabilityCoverageBps :: Integer
  , drsCompleteLiabilityCoverage :: Bool
  }
  deriving stock (Eq, Show)

{-# NOINLINE degradedRiskCache #-}
degradedRiskCache :: SingleFlightCache () (Either ApiError (ApiResponse Value))
degradedRiskCache =
  unsafePerformIO (newRefreshingSingleFlightCache 1 (15 * 1000000000) (300 * 1000000000))

-- | ceil(L * settlementBufferBps / 10_000) matching on-chain settlement buffer math.
computeSettlementBufferAssets :: Integer -> Integer -> Integer
computeSettlementBufferAssets maxLiability bufferBps
  | maxLiability <= 0 || bufferBps <= 0 = 0
  | otherwise = (maxLiability * bufferBps + 9999) `div` 10000

-- | Compute a clamped raw 8-decimal basket stress price.
-- In Plether's inverse pricing (CfdMath.sol):
--   LONG (side == 0) profits when raw basket price drops (-deltaBps).
--   SHORT (side == 1) profits when raw basket price rises (+deltaBps).
computeStressBasketPrice :: Integer -> Integer -> Integer
computeStressBasketPrice livePrice basketDeltaBps =
  let raw = (livePrice * (10000 + basketDeltaBps)) `div` 10000
   in max 1 (min (plDxyCapPrice - 1) raw)

computePoolRiskMetrics
  :: ProtocolAccountingSnapshot
  -> SideStateSnapshot
  -> SideStateSnapshot
  -> Integer -- ^ settlementBufferBps
  -> Integer -- ^ livePrice (8 decimals)
  -> Text -- ^ livePriceSource
  -> Maybe Integer -- ^ livePricePublishTime
  -> Integer -- ^ lastMarkPrice (8 decimals)
  -> PoolRiskMetrics
computePoolRiskMetrics snap longSide shortSide bufferBps livePrice priceSource pricePubTime lastMarkPrice =
  let e = pasEffectiveSolvencyAssets snap
      l = pasMaxLiabilityAssets snap
      b = computeSettlementBufferAssets l bufferBps
      headroom = e - l
      headroomPctBps =
        if l > 0
          then Just ((headroom * 10000) `div` l)
          else Nothing
      shortfall = max 0 (l - e)
      status
        | pasDegradedMode snap = PoolDegraded
        | e < l + b = PoolBufferConstrained
        | otherwise = PoolHealthy
      lLong = ssMaxProfitAssets longSide
      lShort = ssMaxProfitAssets shortSide
      lFloor = min lLong lShort
      domSide
        | lLong == 0 && lShort == 0 = "none"
        | lLong > lShort = "long"
        | lShort > lLong = "short"
        | otherwise = "balanced"
      driftBps =
        if lastMarkPrice > 0
          then Just (((livePrice - lastMarkPrice) * 10000) `div` lastMarkPrice)
          else Nothing
   in PoolRiskMetrics
        { prmStatus = status
        , prmDegradedMode = pasDegradedMode snap
        , prmPoolAssets = pasPoolAssets snap
        , prmEffectiveSolvencyAssets = e
        , prmMaxLiabilityAssets = l
        , prmTotalTraderClaimsAssets = pasTotalTraderClaimBalanceAssets snap
        , prmWithdrawalReservedAssets = pasWithdrawalReservedAssets snap
        , prmFreeAssets = pasFreeAssets snap
        , prmSettlementBufferBps = bufferBps
        , prmSettlementBufferAssets = b
        , prmHeadroomAssets = headroom
        , prmHeadroomPctOfLiabilityBps = headroomPctBps
        , prmRecapitalizationShortfallAssets = shortfall
        , prmLongMaxProfitAssets = lLong
        , prmShortMaxProfitAssets = lShort
        , prmLongOpenInterest = ssOpenInterest longSide
        , prmShortOpenInterest = ssOpenInterest shortSide
        , prmLongTotalMargin = ssTotalMargin longSide
        , prmShortTotalMargin = ssTotalMargin shortSide
        , prmLiabilityFloorAssets = lFloor
        , prmDominantSide = domSide
        , prmLivePrice = livePrice
        , prmLivePriceSource = priceSource
        , prmLivePricePublishTime = pricePubTime
        , prmLastMarkPrice = lastMarkPrice
        , prmMarkDriftBps = driftBps
        }

evaluatePositionDegradedRisk
  :: PoolRiskMetrics
  -> Text
  -> Maybe Text
  -> EnginePositionSnapshot
  -> Maybe ClosePreviewResult
  -> Maybe LiquidationPreviewResult
  -> [StressCheckResult]
  -> DegradedPositionRisk
evaluatePositionDegradedRisk pool acct handle pos mClose mLiq stressChecks =
  let currentHeadroom = prmHeadroomAssets pool
      l = prmMaxLiabilityAssets pool
      sideMaxProfit =
        if epSide pos == 0
          then prmLongMaxProfitAssets pool
          else prmShortMaxProfitAssets pool
      maxProfitShareOfLBps =
        if l > 0
          then (epMaxProfitAssets pos * 10000) `div` l
          else 0
      maxProfitShareOfSideBps =
        if sideMaxProfit > 0
          then (epMaxProfitAssets pos * 10000) `div` sideMaxProfit
          else 0
      notional = computeNotionalAssets (epSize pos) (prmLivePrice pool)
      closeValid = maybe False cpValid mClose
      closeInvalidReason = case mClose of
        Just cp | not (cpValid cp) -> Just (cpInvalidReason cp)
        _ -> Nothing
      effAfterClose =
        case mClose of
          Just cp | cpValid cp -> cpEffectiveAssetsAfterAssets cp
          _ -> prmEffectiveSolvencyAssets pool
      liabAfterClose =
        case mClose of
          Just cp | cpValid cp -> cpMaxLiabilityAfterAssets cp
          _ -> prmMaxLiabilityAssets pool
      headroomAfterClose = effAfterClose - liabAfterClose
      headroomDelta =
        if closeValid
          then headroomAfterClose - currentHeadroom
          else 0
      headroomConsumed = max 0 (-headroomDelta)
      shareConsumedBps
        | headroomConsumed <= 0 = 0
        | currentHeadroom > 0 = (headroomConsumed * 10000) `div` currentHeadroom
        | otherwise = 10000
      closeTriggersNow = closeValid && maybe False cpTriggersDegradedMode mClose
      closePostOpDegraded = maybe (prmDegradedMode pool) cpPostOpDegradedMode mClose
      liqLiquidatable = maybe False lpLiquidatable mLiq
      liqTriggersNow = liqLiquidatable && maybe False lpTriggersDegradedMode mLiq
      liqPostOpDegraded = maybe (prmDegradedMode pool) lpPostOpDegradedMode mLiq
      liqHeadroomAfter =
        (\lp -> lpEffectiveAssetsAfterAssets lp - lpMaxLiabilityAfterAssets lp) <$> mLiq
      liqFreshPayout = lpFreshTraderPayoutAssets <$> mLiq
      unrealizedPnl =
        case mClose of
          Just cp | cpValid cp -> cpRealizedPnlAssets cp
          _ -> case mLiq of
            Just lp -> lpPnlAssets lp
            Nothing ->
              let entryCostAssets = computeNotionalAssets (epSize pos) (epEntryPrice pos)
               in computeUnrealizedPnl (epSide pos) (epSize pos) entryCostAssets (prmLivePrice pool)
      stress1Triggers = any (\s -> abs (scBasketDeltaBps s) == 100 && scValid s && scTriggersDegradedMode s) stressChecks
      stress2Triggers = any (\s -> abs (scBasketDeltaBps s) == 200 && scValid s && scTriggersDegradedMode s) stressChecks
      resolvesDegraded = prmDegradedMode pool && closeValid && not closePostOpDegraded && headroomAfterClose >= 0
      isAnchor = maxProfitShareOfLBps >= anchorThresholdBps
      actionType
        | closeTriggersNow && liqTriggersNow = "close_or_liquidation"
        | liqTriggersNow = "liquidation"
        | liqLiquidatable && not closeValid = "liquidation"
        | otherwise = "close"
      severity
        | prmDegradedMode pool =
            if (closeValid && headroomDelta < 0) || (liqLiquidatable && maybe False (< currentHeadroom) liqHeadroomAfter)
              then SeverityCritical
              else SeveritySafe
        | closeTriggersNow || liqTriggersNow = SeverityCritical
        | shareConsumedBps >= nearTriggerHeadroomBps || stress1Triggers || stress2Triggers = SeverityHigh
        | closeValid && headroomDelta < 0 = SeverityMedium
        | otherwise = SeveritySafe
   in DegradedPositionRisk
        { dprAccount = acct
        , dprDiscordUsername = handle
        , dprSide = epSide pos
        , dprSize = epSize pos
        , dprNotionalAssets = notional
        , dprMarginAssets = epMargin pos
        , dprEntryPrice = epEntryPrice pos
        , dprMaxProfitAssets = epMaxProfitAssets pos
        , dprMaxProfitShareOfLiabilityBps = maxProfitShareOfLBps
        , dprMaxProfitShareOfSideBps = maxProfitShareOfSideBps
        , dprUnrealizedPnlAssets = unrealizedPnl
        , dprClosePreviewValid = closeValid
        , dprClosePreviewInvalidReason = closeInvalidReason
        , dprFreshTraderPayoutAssets = maybe 0 cpFreshTraderPayoutAssets mClose
        , dprImmediatePayoutAssets = maybe 0 cpImmediatePayoutAssets mClose
        , dprDeferredPayoutAssets = maybe 0 cpDeferredPayoutAssets mClose
        , dprCloseTriggersDegradedMode = closeTriggersNow
        , dprClosePostOpDegradedMode = closePostOpDegraded
        , dprEffectiveAssetsAfterClose = effAfterClose
        , dprMaxLiabilityAfterClose = liabAfterClose
        , dprHeadroomAfterCloseAssets = headroomAfterClose
        , dprHeadroomDeltaAssets = headroomDelta
        , dprHeadroomConsumedAssets = headroomConsumed
        , dprShareOfHeadroomConsumedBps = shareConsumedBps
        , dprLiquidatableNow = liqLiquidatable
        , dprLiquidationTriggersDegradedMode = liqTriggersNow
        , dprLiquidationPostOpDegradedMode = liqPostOpDegraded
        , dprLiquidationHeadroomAfterAssets = liqHeadroomAfter
        , dprLiquidationFreshPayoutAssets = liqFreshPayout
        , dprActionType = actionType
        , dprStressChecks = stressChecks
        , dprTriggersAtStress1Pct = stress1Triggers
        , dprTriggersAtStress2Pct = stress2Triggers
        , dprResolvesDegradedMode = resolvesDegraded
        , dprIsLiabilityAnchor = isAnchor
        , dprSeverity = severity
        }

-- | Greedy minimum number of headroom-consuming closes needed to exhaust positive headroom H.
minPositionsToExhaustHeadroom :: Integer -> [Integer] -> (Maybe Int, Integer)
minPositionsToExhaustHeadroom headroom consumedAmounts
  | headroom < 0 = (Nothing, 0)
  | otherwise =
      let positives = sortOn Down (filter (> 0) consumedAmounts)
       in go 0 0 positives
  where
    go _ _ [] = (Nothing, 0)
    go k acc (x : xs) =
      let nextAcc = acc + x
          nextK = k + 1
       in if nextAcc > headroom
            then (Just nextK, nextAcc)
            else go nextK nextAcc xs

aggregateDegradedRiskSummary :: PoolRiskMetrics -> [DegradedPositionRisk] -> DegradedRiskSummary
aggregateDegradedRiskSummary pool positions =
  let headroom = prmHeadroomAssets pool
      isDegraded = prmDegradedMode pool
      (singleCount, closeTrigCount, liqTrigCount, nearCount, s1Count, s2Count, contribCount, anchorCount, recCount, collAll, collLong, collShort, longContrib, shortContrib, scanLongL, scanShortL) =
        foldl' step (0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0) positions
      (mMinCloses, topExhaustConsumed) =
        if isDegraded
          then (Nothing, 0)
          else minPositionsToExhaustHeadroom headroom (map dprHeadroomConsumedAssets positions)
      longCovBps =
        if prmLongMaxProfitAssets pool > 0
          then (scanLongL * 10000) `div` prmLongMaxProfitAssets pool
          else 10000
      shortCovBps =
        if prmShortMaxProfitAssets pool > 0
          then (scanShortL * 10000) `div` prmShortMaxProfitAssets pool
          else 10000
      completeCov =
        scanLongL == prmLongMaxProfitAssets pool
          && scanShortL == prmShortMaxProfitAssets pool
   in DegradedRiskSummary
        { drsTotalOpenPositions = length positions
        , drsSingleTriggerCount = singleCount
        , drsCloseTriggerCount = closeTrigCount
        , drsLiquidationTriggerCount = liqTrigCount
        , drsNearTriggerCount = nearCount
        , drsStress1PctTriggerCount = s1Count
        , drsStress2PctTriggerCount = s2Count
        , drsClusterContributorCount = contribCount
        , drsAnchorCount = anchorCount
        , drsRecoveryCandidateCount = recCount
        , drsCollectiveHeadroomConsumedAssets = collAll
        , drsCollectiveLongHeadroomConsumedAssets = collLong
        , drsCollectiveShortHeadroomConsumedAssets = collShort
        , drsCollectiveLongContributorCount = longContrib
        , drsCollectiveShortContributorCount = shortContrib
        , drsCollectiveExceedsHeadroom = not isDegraded && collAll > max 0 headroom
        , drsCollectiveLongExceedsHeadroom = not isDegraded && collLong > max 0 headroom
        , drsCollectiveShortExceedsHeadroom = not isDegraded && collShort > max 0 headroom
        , drsMinClosesToExhaustHeadroom = mMinCloses
        , drsTopExhaustionConsumedAssets = topExhaustConsumed
        , drsScannedLongMaxProfitAssets = scanLongL
        , drsScannedShortMaxProfitAssets = scanShortL
        , drsLongLiabilityCoverageBps = longCovBps
        , drsShortLiabilityCoverageBps = shortCovBps
        , drsCompleteLiabilityCoverage = completeCov
        }
  where
    step
      (sCnt, cCnt, lCnt, nCnt, s1Cnt, s2Cnt, ccCnt, aCnt, rCnt, cAll, cL, cS, lCC, sCC, scL, scS)
      p =
        let trigNow = dprCloseTriggersDegradedMode p || dprLiquidationTriggersDegradedMode p
            consumed = dprHeadroomConsumedAssets p
            isContrib = consumed > 0
            isLong = dprSide p == 0
         in ( sCnt + if trigNow then 1 else 0
            , cCnt + if dprCloseTriggersDegradedMode p then 1 else 0
            , lCnt + if dprLiquidationTriggersDegradedMode p then 1 else 0
            , nCnt + if dprSeverity p == SeverityHigh then 1 else 0
            , s1Cnt + if not trigNow && dprTriggersAtStress1Pct p then 1 else 0
            , s2Cnt + if not trigNow && not (dprTriggersAtStress1Pct p) && dprTriggersAtStress2Pct p then 1 else 0
            , ccCnt + if isContrib then 1 else 0
            , aCnt + if dprIsLiabilityAnchor p then 1 else 0
            , rCnt + if dprResolvesDegradedMode p then 1 else 0
            , cAll + consumed
            , cL + if isLong then consumed else 0
            , cS + if not isLong then consumed else 0
            , lCC + if isLong && isContrib then 1 else 0
            , sCC + if not isLong && isContrib then 1 else 0
            , scL + if isLong then dprMaxProfitAssets p else 0
            , scS + if not isLong then dprMaxProfitAssets p else 0
            )

wordU :: ByteString -> Int -> Integer
wordU bs idx = decodeUint256 (BS.take 32 (BS.drop (idx * 32) bs))

wordI :: ByteString -> Int -> Integer
wordI bs idx = decodeInt256 (BS.take 32 (BS.drop (idx * 32) bs))

wordB :: ByteString -> Int -> Bool
wordB bs idx = decodeBool (BS.take 32 (BS.drop (idx * 32) bs))

-- | Decode CfdEngineProtocolLens.getProtocolAccountingSnapshot() -> 10 static ABI words.
decodeProtocolAccountingSnapshot :: ByteString -> Maybe ProtocolAccountingSnapshot
decodeProtocolAccountingSnapshot bs
  | BS.length bs < 10 * 32 = Nothing
  | otherwise =
      Just
        ProtocolAccountingSnapshot
          { pasPoolAssets = wordU bs 0
          , pasNetPhysicalAssets = wordU bs 1
          , pasMaxLiabilityAssets = wordU bs 2
          , pasEffectiveSolvencyAssets = wordU bs 3
          , pasWithdrawalReservedAssets = wordU bs 4
          , pasFreeAssets = wordU bs 5
          , pasProtocolTreasuryBalanceAssets = wordU bs 6
          , pasTotalTraderClaimBalanceAssets = wordU bs 7
          , pasDegradedMode = wordB bs 8
          , pasHasLiveLiability = wordB bs 9
          }

-- | Decode CfdEngine.sides(uint256) -> 4 static ABI words.
decodeSideState :: ByteString -> Maybe SideStateSnapshot
decodeSideState bs
  | BS.length bs < 4 * 32 = Nothing
  | otherwise =
      Just
        SideStateSnapshot
          { ssMaxProfitAssets = wordU bs 0
          , ssOpenInterest = wordU bs 1
          , ssEntryNotional = wordU bs 2
          , ssTotalMargin = wordU bs 3
          }

-- | Decode CfdEngine.positions(address) -> 7 static ABI words.
decodeEnginePosition :: ByteString -> Maybe EnginePositionSnapshot
decodeEnginePosition bs
  | BS.length bs < 7 * 32 = Nothing
  | otherwise =
      Just
        EnginePositionSnapshot
          { epSize = wordU bs 0
          , epMargin = wordU bs 1
          , epEntryPrice = wordU bs 2
          , epMaxProfitAssets = wordU bs 3
          , epSide = fromInteger (wordU bs 4)
          , epLastUpdateTime = wordU bs 5
          , epVpiAccrued = wordI bs 6
          }

-- | Decode CfdEngineLens.previewClose(address,uint256,uint256) -> 26 static ABI words.
decodeClosePreview :: ByteString -> Maybe ClosePreviewResult
decodeClosePreview bs
  | BS.length bs < 26 * 32 = Nothing
  | otherwise =
      Just
        ClosePreviewResult
          { cpValid = wordB bs 0
          , cpInvalidReason = fromInteger (wordU bs 1)
          , cpExecutionPrice = wordU bs 2
          , cpSizeDelta = wordU bs 3
          , cpRealizedPnlAssets = wordI bs 4
          , cpVpiDeltaAssets = wordI bs 5
          , cpVpiAssets = wordU bs 6
          , cpExecutionFeeAssets = wordU bs 7
          , cpFreshTraderPayoutAssets = wordU bs 8
          , cpImmediatePayoutAssets = wordU bs 11
          , cpDeferredPayoutAssets = wordU bs 25
          , cpTriggersDegradedMode = wordB bs 16
          , cpPostOpDegradedMode = wordB bs 17
          , cpEffectiveAssetsAfterAssets = wordU bs 18
          , cpMaxLiabilityAfterAssets = wordU bs 19
          }

-- | Decode CfdEngineLens.previewLiquidation(address,uint256) -> 20 static ABI words.
decodeLiquidationPreview :: ByteString -> Maybe LiquidationPreviewResult
decodeLiquidationPreview bs
  | BS.length bs < 20 * 32 = Nothing
  | otherwise =
      Just
        LiquidationPreviewResult
          { lpLiquidatable = wordB bs 0
          , lpOraclePrice = wordU bs 1
          , lpEquityAssets = wordI bs 2
          , lpPnlAssets = wordI bs 3
          , lpKeeperBountyAssets = wordU bs 6
          , lpFreshTraderPayoutAssets = wordU bs 11
          , lpImmediatePayoutAssets = wordU bs 14
          , lpTriggersDegradedMode = wordB bs 16
          , lpPostOpDegradedMode = wordB bs 17
          , lpEffectiveAssetsAfterAssets = wordU bs 18
          , lpMaxLiabilityAfterAssets = wordU bs 19
          }

latestLiveBasketPriceSql :: Query
latestLiveBasketPriceSql =
  "SELECT basket_price::TEXT, max_publish_time \
  \FROM perps_pyth_update_payloads \
  \WHERE basket_price IS NOT NULL \
  \ORDER BY max_publish_time DESC, id DESC \
  \LIMIT 1"

getLiquidityDegradedRiskResponse
  :: DbPool
  -> EthClient
  -> Config
  -> IO (Either ApiError (ApiResponse Value))
getLiquidityDegradedRiskResponse pool client cfg =
  snd
    <$> runSingleFlightCache
      degradedRiskCache
      ()
      isRight
      (computeLiquidityDegradedRiskResponse pool client cfg)

computeLiquidityDegradedRiskResponse
  :: DbPool
  -> EthClient
  -> Config
  -> IO (Either ApiError (ApiResponse Value))
computeLiquidityDegradedRiskResponse pool client cfg = do
  now <- floor <$> getPOSIXTime
  let chainId = cfgPerpsChainId cfg
      router = T.toLower $ T.strip $ cfgPerpsOrderRouter cfg
      engineLower = T.toLower $ T.strip $ cfgPerpsCfdEngine cfg
  ((candidateAccounts, handlesMap, mDbLiveMark), mPoolRead) <-
    concurrently
      (fetchCandidatesAndLiveMarkFromDb pool chainId router engineLower)
      (fetchPoolAccountingFromChain client)
  case mPoolRead of
    Nothing ->
      pure $ Left $ E.rpcError "Failed to read live degraded-mode solvency snapshot from RPC"
    Just (blockNum, acctSnap, longSide, shortSide, bufferBps, lastMarkRaw) -> do
      let (livePrice, priceSource, pricePubTime) =
            case mDbLiveMark of
              Just (rawP, pubT)
                | normP > 0 && normP < plDxyCapPrice -> (normP, "pyth_hermes", Just pubT)
                where
                  normP = normalizeRawMark rawP
              _ ->
                let normLast = normalizeRawMark lastMarkRaw
                 in (normLast, "onchain_last_mark", Nothing)
          poolMetrics =
            computePoolRiskMetrics
              acctSnap
              longSide
              shortSide
              bufferBps
              livePrice
              priceSource
              pricePubTime
              (normalizeRawMark lastMarkRaw)
      activePositions <-
        if null candidateAccounts
          then pure []
          else fetchActivePositionsBatched client blockNum candidateAccounts
      livePreviews <-
        if null activePositions
          then pure Map.empty
          else fetchLivePreviewsBatched client blockNum livePrice activePositions
      let stressCandidates =
            take stressTopPositionsCount $
              sortOn
                (\(_, pos) -> (Down (epMaxProfitAssets pos), Down (epSize pos)))
                activePositions
      stressMap <-
        if null stressCandidates
          then pure Map.empty
          else fetchStressPreviewsBatched client blockNum livePrice stressCandidates
      let evaluatedRaw =
            [ let (mClose, mLiq) = fromMaybe (Nothing, Nothing) (Map.lookup acct livePreviews)
                  stressChecks = fromMaybe [] (Map.lookup acct stressMap)
               in evaluatePositionDegradedRisk
                    poolMetrics
                    acct
                    (Map.lookup (T.toLower acct) handlesMap)
                    pos
                    mClose
                    mLiq
                    stressChecks
            | (acct, pos) <- activePositions
            ]
          evaluatedSorted =
            if prmDegradedMode poolMetrics
              then
                sortOn
                  ( \p ->
                      ( not (dprResolvesDegradedMode p)
                      , Down (dprHeadroomAfterCloseAssets p)
                      , Down (dprMaxProfitAssets p)
                      )
                  )
                  evaluatedRaw
              else
                sortOn
                  ( \p ->
                      ( not (dprCloseTriggersDegradedMode p || dprLiquidationTriggersDegradedMode p)
                      , degradedRiskSeverityRank (dprSeverity p)
                      , dprHeadroomAfterCloseAssets p
                      , Down (dprMaxProfitAssets p)
                      )
                  )
                  evaluatedRaw
          summary = aggregateDegradedRiskSummary poolMetrics evaluatedSorted
      pure $
        Right $
          mkResponse blockNum chainId $
            object
              [ "network"
                  .= object
                    [ "chainId" .= chainId
                    , "releaseVersion" .= Manifest.releaseVersion
                    , "settlementAssetSymbol" .= ("USDG" :: Text)
                    ]
              , "observedAt" .= isoTimestamp now
              , "observedBlock" .= show blockNum
              , "candidateAccountsScanned" .= length candidateAccounts
              , "stressPassTopN" .= stressTopPositionsCount
              , "stressPassEvaluated" .= length stressCandidates
              , "pool" .= poolMetricsToJson poolMetrics
              , "summary" .= summaryToJson summary
              , "positions" .= map positionToJson evaluatedSorted
              ]

fetchPoolAccountingFromChain
  :: EthClient
  -> IO (Maybe (Integer, ProtocolAccountingSnapshot, SideStateSnapshot, SideStateSnapshot, Integer, Integer))
fetchPoolAccountingFromChain client = do
  mBlock <- timeout 3000000 $ observeDegradedIo "eth_blockNumber" (ethBlockNumber client)
  case mBlock of
    Just (Just (Right blockNum)) -> do
      let engine = Manifest.cfdEngineAddress
          protocolLens = Manifest.cfdEngineProtocolLensAddress
          calls =
            [ Multicall.Call
                { Multicall.callTarget = protocolLens
                , Multicall.callAllowFailure = True
                , Multicall.callCalldata = selector "getProtocolAccountingSnapshot()"
                }
            , Multicall.Call
                { Multicall.callTarget = engine
                , Multicall.callAllowFailure = True
                , Multicall.callCalldata = encodeCall "sides(uint256)" [encodeUint256 0]
                }
            , Multicall.Call
                { Multicall.callTarget = engine
                , Multicall.callAllowFailure = True
                , Multicall.callCalldata = encodeCall "sides(uint256)" [encodeUint256 1]
                }
            , Multicall.Call
                { Multicall.callTarget = engine
                , Multicall.callAllowFailure = True
                , Multicall.callCalldata = selector "settlementBufferBps()"
                }
            , Multicall.Call
                { Multicall.callTarget = engine
                , Multicall.callAllowFailure = True
                , Multicall.callCalldata = selector "lastMarkPrice()"
                }
            ]
      mRes <- timeout 4000000 $ observeDegradedIo "multicall_pool_accounting" (Multicall.multicallAtBlock client calls blockNum)
      pure $ case mRes of
        Just (Just (Right [rSnap, rLong, rShort, rBuf, rMark])) -> do
          snap <- if Multicall.resultSuccess rSnap then decodeProtocolAccountingSnapshot (Multicall.resultData rSnap) else Nothing
          longSide <-
            if Multicall.resultSuccess rLong
              then decodeSideState (Multicall.resultData rLong)
              else Just (SideStateSnapshot 0 0 0 0)
          shortSide <-
            if Multicall.resultSuccess rShort
              then decodeSideState (Multicall.resultData rShort)
              else Just (SideStateSnapshot 0 0 0 0)
          let bufBps =
                if Multicall.resultSuccess rBuf && BS.length (Multicall.resultData rBuf) >= 32
                  then decodeUint256 (BS.take 32 (Multicall.resultData rBuf))
                  else defaultSettlementBufferBps
              lastMark =
                if Multicall.resultSuccess rMark && BS.length (Multicall.resultData rMark) >= 32
                  then decodeUint256 (BS.take 32 (Multicall.resultData rMark))
                  else 100000000
          pure (blockNum, snap, longSide, shortSide, bufBps, lastMark)
        _ -> Nothing
    _ -> pure Nothing

fetchCandidatesAndLiveMarkFromDb
  :: DbPool
  -> Integer
  -> Text
  -> Text
  -> IO ([Text], Map.Map Text Text, Maybe (Integer, Integer))
fetchCandidatesAndLiveMarkFromDb pool chainId router engineLower = do
  mAccts <- observeDegradedIo "db_open_accounts" $ withDb pool $ \conn ->
    withReadSnapshot conn $ do
      acctRows <-
        query
          conn
          openAccountsForFadRiskSql
          (chainId, router, chainId, engineLower, maxAccountsScanned)
          :: IO [Only Text]
      pure $ nub [T.toLower (T.strip (fromOnly r)) | r <- acctRows, not (T.null (T.strip (fromOnly r)))]
  let accts = fromMaybe [] mAccts
  mHandles <-
    if null accts
      then pure (Just Map.empty)
      else observeDegradedIo "db_discord_handles" $ withDb pool $ \conn ->
        withReadSnapshot conn $ do
          hRows <-
            query
              conn
              "SELECT trading_account, discord_username FROM insights_divisions_links WHERE trading_account IN ?"
              (Only (In accts))
              :: IO [(Text, Text)]
          pure $ Map.fromList [(T.toLower a, T.strip h) | (a, h) <- hRows, not (T.null (T.strip h))]
  mMark <- observeDegradedIo "db_live_basket_mark" $ withDb pool $ \conn ->
    withReadSnapshot conn $ do
      rows <- query_ conn latestLiveBasketPriceSql :: IO [(Text, Integer)]
      pure $ do
        (rawTxt, pubTime) <- listToMaybe rows
        rawPrice <- readMaybe (T.unpack (T.strip rawTxt))
        pure (rawPrice, pubTime)
  pure (accts, fromMaybe Map.empty mHandles, fromMaybe Nothing mMark)

fetchActivePositionsBatched
  :: EthClient
  -> Integer
  -> [Text]
  -> IO [(Text, EnginePositionSnapshot)]
fetchActivePositionsBatched client blockNum accounts = do
  let engine = Manifest.cfdEngineAddress
      chunks = chunkList positionChunkSize accounts
      runChunk accts = do
        let calls =
              [ Multicall.Call
                  { Multicall.callTarget = engine
                  , Multicall.callAllowFailure = True
                  , Multicall.callCalldata = encodeCall "positions(address)" [encodeAddress a]
                  }
              | a <- accts
              ]
        mRes <- timeout 4000000 $ observeDegradedIo "multicall_positions" (Multicall.multicallAtBlock client calls blockNum)
        pure $ case mRes of
          Just (Just (Right rs)) ->
            [ (a, pos)
            | (a, r) <- zip accts rs
            , Multicall.resultSuccess r
            , Just pos <- [decodeEnginePosition (Multicall.resultData r)]
            , epSize pos > 0
            ]
          _ -> []
  concat <$> traverse runChunk chunks

fetchLivePreviewsBatched
  :: EthClient
  -> Integer
  -> Integer
  -> [(Text, EnginePositionSnapshot)]
  -> IO (Map.Map Text (Maybe ClosePreviewResult, Maybe LiquidationPreviewResult))
fetchLivePreviewsBatched client blockNum livePrice positions = do
  let lens = Manifest.cfdEngineLensAddress
      chunks = chunkList previewChunkSize positions
      runChunk batch = do
        let calls =
              concatMap
                ( \(acct, pos) ->
                    [ Multicall.Call
                        { Multicall.callTarget = lens
                        , Multicall.callAllowFailure = True
                        , Multicall.callCalldata =
                            encodeCall
                              "previewClose(address,uint256,uint256)"
                              [ encodeAddress acct
                              , encodeUint256 (epSize pos)
                              , encodeUint256 livePrice
                              ]
                        }
                    , Multicall.Call
                        { Multicall.callTarget = lens
                        , Multicall.callAllowFailure = True
                        , Multicall.callCalldata =
                            encodeCall
                              "previewLiquidation(address,uint256)"
                              [ encodeAddress acct
                              , encodeUint256 livePrice
                              ]
                        }
                    ]
                )
                batch
        mRes <- timeout 5000000 $ observeDegradedIo "multicall_live_previews" (Multicall.multicallAtBlock client calls blockNum)
        pure $ case mRes of
          Just (Just (Right rs)) -> pairResults batch rs
          _ -> []
  Map.fromList . concat <$> traverse runChunk chunks
  where
    pairResults ((acct, _) : restPos) (rClose : rLiq : restRes) =
      let mClose =
            if Multicall.resultSuccess rClose
              then decodeClosePreview (Multicall.resultData rClose)
              else Nothing
          mLiq =
            if Multicall.resultSuccess rLiq
              then decodeLiquidationPreview (Multicall.resultData rLiq)
              else Nothing
       in (acct, (mClose, mLiq)) : pairResults restPos restRes
    pairResults _ _ = []

fetchStressPreviewsBatched
  :: EthClient
  -> Integer
  -> Integer
  -> [(Text, EnginePositionSnapshot)]
  -> IO (Map.Map Text [StressCheckResult])
fetchStressPreviewsBatched client blockNum livePrice candidates = do
  let lens = Manifest.cfdEngineLensAddress
      specs =
        [ (acct, pos, deltaBps, computeStressBasketPrice livePrice deltaBps)
        | (acct, pos) <- candidates
        , magBps <- stressMoveBpsList
        , let deltaBps = if epSide pos == 0 then -magBps else magBps
        ]
      chunks = chunkList (previewChunkSize * 2) specs
      runChunk batch = do
        let calls =
              [ Multicall.Call
                  { Multicall.callTarget = lens
                  , Multicall.callAllowFailure = True
                  , Multicall.callCalldata =
                      encodeCall
                        "previewClose(address,uint256,uint256)"
                        [ encodeAddress acct
                        , encodeUint256 (epSize pos)
                        , encodeUint256 stressPrice
                        ]
                  }
              | (acct, pos, _, stressPrice) <- batch
              ]
        mRes <- timeout 5000000 $ observeDegradedIo "multicall_stress_previews" (Multicall.multicallAtBlock client calls blockNum)
        pure $ case mRes of
          Just (Just (Right rs)) ->
            [ ( acct
              , StressCheckResult
                  { scBasketDeltaBps = deltaBps
                  , scStressPrice = stressPrice
                  , scValid = cpValid cp
                  , scTriggersDegradedMode = cpValid cp && cpTriggersDegradedMode cp
                  , scPostOpDegradedMode = cpPostOpDegradedMode cp
                  , scHeadroomAfterAssets =
                      cpEffectiveAssetsAfterAssets cp - cpMaxLiabilityAfterAssets cp
                  , scFreshTraderPayoutAssets = cpFreshTraderPayoutAssets cp
                  }
              )
            | ((acct, _, deltaBps, stressPrice), r) <- zip batch rs
            , Multicall.resultSuccess r
            , Just cp <- [decodeClosePreview (Multicall.resultData r)]
            ]
          _ -> []
  pairs <- concat <$> traverse runChunk chunks
  pure $ foldl' (\m (acct, res) -> Map.insertWith (\new old -> old <> new) acct [res] m) Map.empty pairs

poolMetricsToJson :: PoolRiskMetrics -> Value
poolMetricsToJson PoolRiskMetrics {..} =
  object
    [ "status" .= poolRiskStatusText prmStatus
    , "degradedMode" .= prmDegradedMode
    , "poolAssets" .= show prmPoolAssets
    , "effectiveSolvencyAssets" .= show prmEffectiveSolvencyAssets
    , "maxLiabilityAssets" .= show prmMaxLiabilityAssets
    , "totalTraderClaimsAssets" .= show prmTotalTraderClaimsAssets
    , "withdrawalReservedAssets" .= show prmWithdrawalReservedAssets
    , "freeAssets" .= show prmFreeAssets
    , "settlementBufferBps" .= prmSettlementBufferBps
    , "settlementBufferAssets" .= show prmSettlementBufferAssets
    , "headroomAssets" .= show prmHeadroomAssets
    , "headroomPctOfLiabilityBps" .= prmHeadroomPctOfLiabilityBps
    , "recapitalizationShortfallAssets" .= show prmRecapitalizationShortfallAssets
    , "longMaxProfitAssets" .= show prmLongMaxProfitAssets
    , "shortMaxProfitAssets" .= show prmShortMaxProfitAssets
    , "longOpenInterest" .= show prmLongOpenInterest
    , "shortOpenInterest" .= show prmShortOpenInterest
    , "longTotalMargin" .= show prmLongTotalMargin
    , "shortTotalMargin" .= show prmShortTotalMargin
    , "liabilityFloorAssets" .= show prmLiabilityFloorAssets
    , "dominantSide" .= prmDominantSide
    , "livePrice" .= show prmLivePrice
    , "livePriceSource" .= prmLivePriceSource
    , "livePricePublishTime" .= prmLivePricePublishTime
    , "livePricePublishTimeUtc" .= (isoTimestamp <$> prmLivePricePublishTime)
    , "lastMarkPrice" .= show prmLastMarkPrice
    , "markDriftBps" .= prmMarkDriftBps
    ]

summaryToJson :: DegradedRiskSummary -> Value
summaryToJson DegradedRiskSummary {..} =
  object
    [ "totalOpenPositions" .= drsTotalOpenPositions
    , "singleTriggerCount" .= drsSingleTriggerCount
    , "closeTriggerCount" .= drsCloseTriggerCount
    , "liquidationTriggerCount" .= drsLiquidationTriggerCount
    , "nearTriggerCount" .= drsNearTriggerCount
    , "stress1PctTriggerCount" .= drsStress1PctTriggerCount
    , "stress2PctTriggerCount" .= drsStress2PctTriggerCount
    , "clusterContributorCount" .= drsClusterContributorCount
    , "anchorCount" .= drsAnchorCount
    , "recoveryCandidateCount" .= drsRecoveryCandidateCount
    , "collectiveHeadroomConsumedAssets" .= show drsCollectiveHeadroomConsumedAssets
    , "collectiveLongHeadroomConsumedAssets" .= show drsCollectiveLongHeadroomConsumedAssets
    , "collectiveShortHeadroomConsumedAssets" .= show drsCollectiveShortHeadroomConsumedAssets
    , "collectiveLongContributorCount" .= drsCollectiveLongContributorCount
    , "collectiveShortContributorCount" .= drsCollectiveShortContributorCount
    , "collectiveExceedsHeadroom" .= drsCollectiveExceedsHeadroom
    , "collectiveLongExceedsHeadroom" .= drsCollectiveLongExceedsHeadroom
    , "collectiveShortExceedsHeadroom" .= drsCollectiveShortExceedsHeadroom
    , "minClosesToExhaustHeadroom" .= drsMinClosesToExhaustHeadroom
    , "topExhaustionConsumedAssets" .= show drsTopExhaustionConsumedAssets
    , "scannedLongMaxProfitAssets" .= show drsScannedLongMaxProfitAssets
    , "scannedShortMaxProfitAssets" .= show drsScannedShortMaxProfitAssets
    , "longLiabilityCoverageBps" .= drsLongLiabilityCoverageBps
    , "shortLiabilityCoverageBps" .= drsShortLiabilityCoverageBps
    , "completeLiabilityCoverage" .= drsCompleteLiabilityCoverage
    ]

stressCheckToJson :: StressCheckResult -> Value
stressCheckToJson StressCheckResult {..} =
  object
    [ "basketDeltaBps" .= scBasketDeltaBps
    , "stressPrice" .= show scStressPrice
    , "valid" .= scValid
    , "triggersDegradedMode" .= scTriggersDegradedMode
    , "postOpDegradedMode" .= scPostOpDegradedMode
    , "headroomAfterAssets" .= show scHeadroomAfterAssets
    , "freshTraderPayoutAssets" .= show scFreshTraderPayoutAssets
    ]

positionToJson :: DegradedPositionRisk -> Value
positionToJson DegradedPositionRisk {..} =
  object
    [ "account" .= dprAccount
    , "discordUsername" .= dprDiscordUsername
    , "side" .= (if dprSide == 0 then ("long" :: Text) else "short")
    , "size" .= show dprSize
    , "notionalAssets" .= show dprNotionalAssets
    , "marginAssets" .= show dprMarginAssets
    , "entryPrice" .= show dprEntryPrice
    , "maxProfitAssets" .= show dprMaxProfitAssets
    , "maxProfitShareOfLiabilityBps" .= dprMaxProfitShareOfLiabilityBps
    , "maxProfitShareOfSideBps" .= dprMaxProfitShareOfSideBps
    , "unrealizedPnlAssets" .= show dprUnrealizedPnlAssets
    , "closePreviewValid" .= dprClosePreviewValid
    , "closePreviewInvalidReason" .= dprClosePreviewInvalidReason
    , "freshTraderPayoutAssets" .= show dprFreshTraderPayoutAssets
    , "immediatePayoutAssets" .= show dprImmediatePayoutAssets
    , "deferredPayoutAssets" .= show dprDeferredPayoutAssets
    , "closeTriggersDegradedMode" .= dprCloseTriggersDegradedMode
    , "closePostOpDegradedMode" .= dprClosePostOpDegradedMode
    , "effectiveAssetsAfterClose" .= show dprEffectiveAssetsAfterClose
    , "maxLiabilityAfterClose" .= show dprMaxLiabilityAfterClose
    , "headroomAfterCloseAssets" .= show dprHeadroomAfterCloseAssets
    , "headroomDeltaAssets" .= show dprHeadroomDeltaAssets
    , "headroomConsumedAssets" .= show dprHeadroomConsumedAssets
    , "shareOfHeadroomConsumedBps" .= dprShareOfHeadroomConsumedBps
    , "liquidatableNow" .= dprLiquidatableNow
    , "liquidationTriggersDegradedMode" .= dprLiquidationTriggersDegradedMode
    , "liquidationPostOpDegradedMode" .= dprLiquidationPostOpDegradedMode
    , "liquidationHeadroomAfterAssets" .= (show <$> dprLiquidationHeadroomAfterAssets)
    , "liquidationFreshPayoutAssets" .= (show <$> dprLiquidationFreshPayoutAssets)
    , "actionType" .= dprActionType
    , "stressChecks" .= map stressCheckToJson dprStressChecks
    , "triggersAtStress1Pct" .= dprTriggersAtStress1Pct
    , "triggersAtStress2Pct" .= dprTriggersAtStress2Pct
    , "resolvesDegradedMode" .= dprResolvesDegradedMode
    , "isLiabilityAnchor" .= dprIsLiabilityAnchor
    , "severity" .= degradedRiskSeverityText dprSeverity
    ]

chunkList :: Int -> [a] -> [[a]]
chunkList n xs
  | n <= 0 || null xs = []
  | otherwise =
      let (h, t) = splitAt n xs
       in h : chunkList n t

normalizeRawMark :: Integer -> Integer
normalizeRawMark raw
  | raw > plDxyCapPrice =
      let scaled = raw `div` 10000000000
       in if scaled > 0 && scaled < plDxyCapPrice then scaled else 100000000
  | raw > 0 = raw
  | otherwise = 100000000

observeDegradedIo :: Text -> IO a -> IO (Maybe a)
observeDegradedIo opName action = do
  result <- try action
  case result of
    Right val -> pure (Just val)
    Left (err :: SomeException) ->
      case fromException @SomeAsyncException err of
        Just asyncErr -> throwIO asyncErr
        Nothing -> do
          Log.logWarnEvery
            60
            ("insights_degraded_risk_" <> opName)
            "Insights degraded-mode risk read degraded"
            [ Log.field "operation" opName
            , Log.field "error" (T.pack (show err))
            ]
          pure Nothing

withReadSnapshot :: Connection -> IO a -> IO a
withReadSnapshot conn =
  withTransactionMode
    TransactionMode
      { isolationLevel = RepeatableRead
      , readWriteMode = ReadOnly
      }
    conn

formatUtcTime :: UTCTime -> Text
formatUtcTime = T.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ"

isoTimestamp :: Integer -> Text
isoTimestamp = formatUtcTime . posixSecondsToUTCTime . fromIntegral
