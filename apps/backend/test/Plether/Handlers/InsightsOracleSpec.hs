{-# LANGUAGE OverloadedStrings #-}

module Plether.Handlers.InsightsOracleSpec (spec) where

import Data.Aeson (Value (..))
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Plether.Database.Schema (classifyOracleAdmissionError)
import Plether.Handlers.InsightsOracle
  ( AdmittedBucketAgg (..)
  , OracleHealthBucket (..)
  , OraclePayloadCandidate (..)
  , OraclePriceHistoryPoint (..)
  , RejectionBucketAgg (..)
  , SettledLiquidationRow (..)
  , appendCurrentOraclePricePoint
  , buildOracleHealthBuckets
  , classifyOracleSliceStatus
  , computeChangeFromBaseBps
  , computeComponentConfidenceBps
  , computeComponentContribution
  , computeDisplayDeltaBps
  , computeEffectiveShareBps
  , computeFeedBasketImpactBps
  , computePercentile
  , oraclePriceHistoryPointToJson
  , parseOracleUpdateIdParam
  , resolveBasketComponentParam
  , selectBestOraclePayload
  , selectBestOraclePayloadForPublishWindow
  , settledLiquidationToJson
  , settledOrderSideLabel
  )
import Plether.Pyth.Basket (BasketComponent (..))
import Test.Hspec

spec :: Spec
spec = describe "Plether.Handlers.InsightsOracle" $ do
  it "classifies oracle rejection messages into sanitized canonical reason codes" $ do
    fst (classifyOracleAdmissionError "component publish times diverged by 7s, over 5s policy")
      `shouldBe` "publish_time_divergence"
    fst (classifyOracleAdmissionError "latest payload is 22s old, over 15s policy")
      `shouldBe` "stale_price"
    fst (classifyOracleAdmissionError "latest payload publish time is 8s in the future")
      `shouldBe` "future_skew"
    fst (classifyOracleAdmissionError "Pyth rejected Hermes payload before cache promotion: revert")
      `shouldBe` "onchain_pyth_rejected"
    fst (classifyOracleAdmissionError "Pyth basket price is outside the immutable v1 display domain")
      `shouldBe` "price_domain_invalid"
    fst (classifyOracleAdmissionError "Pyth signed prices did not match Hermes metadata: mismatch")
      `shouldBe` "metadata_mismatch"
    fst (classifyOracleAdmissionError "HTTP 429 rate limited https://secret-url/token=123")
      `shouldBe` "hermes_rate_limited"
    -- Never leaks raw URLs or tokens in sanitized detail
    let (_, safeDetail) = classifyOracleAdmissionError "HTTP 429 rate limited https://secret-url/token=123"
    safeDetail `shouldSatisfy` (not . T.isInfixOf "secret-url")

  it "classifies chronological oracle slice statuses deterministically" $ do
    classifyOracleSliceStatus 12 0 0 0 `shouldBe` "healthy"
    classifyOracleSliceStatus 12 1 0 0 `shouldBe` "rejected"
    classifyOracleSliceStatus 0 0 4 0 `shouldBe` "stale"
    classifyOracleSliceStatus 10 0 0 2 `shouldBe` "degraded"
    classifyOracleSliceStatus 0 0 0 0 `shouldBe` "idle"

  it "builds fixed-count chronological oracle health buckets with idle gaps preserved" $ do
    let adm =
          Map.fromList
            [ (0, AdmittedBucketAgg 10 10 0 1 2 0)
            , (2, AdmittedBucketAgg 8 6 2 4 5 1)
            ]
        rej =
          Map.fromList
            [ (1, RejectionBucketAgg 2 0)
            , (3, RejectionBucketAgg 0 3)
            ]
        buckets = buildOracleHealthBuckets 1000 120 5 adm rej
    length buckets `shouldBe` 5
    map ohbStatus buckets `shouldBe` ["healthy", "rejected", "degraded", "stale", "idle"]
    map ohbAdmittedCount buckets `shouldBe` [10, 0, 8, 0, 0]
    map ohbRejectedCount buckets `shouldBe` [0, 2, 0, 0, 0]
    map ohbStaleCount buckets `shouldBe` [0, 0, 0, 3, 0]

  it "computes FX component confidence ratios in basis points with 0.1 bps precision" $ do
    computeComponentConfidenceBps 117500000 117500 `shouldBe` Just 10.0
    computeComponentConfidenceBps 100000000 11000 `shouldBe` Just 1.1
    computeComponentConfidenceBps 100000000 0 `shouldBe` Just 0.0
    computeComponentConfidenceBps 0 100 `shouldBe` Nothing

  it "computes PLXY basket component contribution, effective share, and drift vs base" $ do
    -- At basePrice, EUR/USD (5760 bps) contributes exactly 57_600_000 (0.57600000)
    computeComponentContribution 117500000 5760 117500000 `shouldBe` Just 57600000
    -- If EUR/USD moves +10% above base, contribution rises by 10%
    computeComponentContribution 129250000 5760 117500000 `shouldBe` Just 63360000
    computeComponentContribution 0 5760 117500000 `shouldBe` Nothing
    -- Effective share bps out of total basket contribution
    computeEffectiveShareBps 57600000 100000000 `shouldBe` Just 5760
    computeEffectiveShareBps 63360000 105760000 `shouldBe` Just 5991
    computeEffectiveShareBps 57600000 0 `shouldBe` Nothing
    -- Change vs base price in signed bps
    computeChangeFromBaseBps 117500000 117500000 `shouldBe` Just 0
    computeChangeFromBaseBps 129250000 117500000 `shouldBe` Just 1000
    computeChangeFromBaseBps 105750000 117500000 `shouldBe` Just (-1000)
    computeChangeFromBaseBps 0 117500000 `shouldBe` Nothing

  it "computes display PLXY price delta in basis points with 0.1 bps precision" $ do
    -- raw 100_000_000 -> display 100_000_000; raw 99_000_000 -> display 101_000_000 (+100.0 bps)
    computeDisplayDeltaBps 99000000 100000000 `shouldBe` Just 100.0
    computeDisplayDeltaBps 99989000 100000000 `shouldBe` Just 1.1
    computeDisplayDeltaBps 101000000 100000000 `shouldBe` Just (-100.0)
    computeDisplayDeltaBps 100011000 100000000 `shouldBe` Just (-1.1)
    computeDisplayDeltaBps 200000000 100000000 `shouldBe` Nothing

  it "parses oracle update id path parameter safely" $ do
    parseOracleUpdateIdParam "latest" `shouldBe` Just Nothing
    parseOracleUpdateIdParam " LATEST " `shouldBe` Just Nothing
    parseOracleUpdateIdParam "42105" `shouldBe` Just (Just 42105)
    parseOracleUpdateIdParam "0" `shouldBe` Nothing
    parseOracleUpdateIdParam "-5" `shouldBe` Nothing
    parseOracleUpdateIdParam "abc" `shouldBe` Nothing

  it "maps perps_orders integer side codes to long/short labels" $ do
    settledOrderSideLabel (Just 0) `shouldBe` Just "long"
    settledOrderSideLabel (Just 1) `shouldBe` Just "short"
    settledOrderSideLabel (Just 2) `shouldBe` Nothing
    settledOrderSideLabel Nothing `shouldBe` Nothing

  it "resolves trace-derived orders whose min/max publish times collapse to maxPublishTime against multi-second spread payloads" $ do
    let spreadPayload = OraclePayloadCandidate 2068050 1796119098 1796119100 (Just 94371125)
        otherPayload = OraclePayloadCandidate 2068051 1796119100 1796119100 (Just 94389999)
    -- Trace-derived order records (1796119100, 1796119100) for a spread payload (1796119098, 1796119100):
    -- exact basketPrice breaks the tie and picks the spread payload.
    selectBestOraclePayloadForPublishWindow
      (Just 1796119100)
      1796119100
      (Just 94371125)
      [spreadPayload, otherPayload]
      `shouldBe` Just 2068050
    -- Single spread payload still resolves even when only maxPublishTime matches.
    selectBestOraclePayloadForPublishWindow
      (Just 1796119100)
      1796119100
      Nothing
      [spreadPayload]
      `shouldBe` Just 2068050
    -- Never matches a payload with a different maxPublishTime.
    selectBestOraclePayloadForPublishWindow
      (Just 1796119099)
      1796119099
      (Just 94371125)
      [spreadPayload]
      `shouldBe` Nothing

  it "resolves the exact oracle update for on-chain liquidations, excluding future payloads and matching adverse confidence direction" $ do
    let prevPayload = OraclePayloadCandidate 2068118 1796119553 1796119553 (Just 94405077)
        actualPayload = OraclePayloadCandidate 2068119 1796119558 1796119558 (Just 94409640)
        futurePayload = OraclePayloadCandidate 2068120 1796119563 1796119563 (Just 94412259)
    -- Long liquidation at 1796119562 with price 94410358 (+718 raw adverse conf above 94409640)
    selectBestOraclePayload
      1796119562
      (Just 94410358)
      (Just 0)
      (Just "Liquidated")
      [futurePayload, actualPayload, prevPayload]
      `shouldBe` Just 2068119
    -- Race condition: a newer Hermes poll landed 1s before tx confirmation with a moved price,
    -- while the liquidation actually executed against the 5s-earlier payload.
    let newerMoved = OraclePayloadCandidate 2068121 1796119561 1796119561 (Just 94450000)
    selectBestOraclePayload
      1796119562
      (Just 94410358)
      (Just 0)
      (Just "Liquidated")
      [newerMoved, actualPayload, prevPayload]
      `shouldBe` Just 2068119
    -- Coincidental price match 50s earlier loses to the fresh <=20s liquidation payload.
    let oldCoincidence = OraclePayloadCandidate 2068109 1796119510 1796119510 (Just 94410000)
    selectBestOraclePayload
      1796119562
      (Just 94410358)
      (Just 0)
      (Just "Liquidated")
      [actualPayload, oldCoincidence]
      `shouldBe` Just 2068119

  it "resolves weekend frozen-oracle stored marks when price matches and returns Nothing when unrelated" $ do
    let fridayClose = OraclePayloadCandidate 2050000 1795900000 1795900000 (Just 94250000)
        saturdayTs = 1795900000 + 86400
    -- Frozen close 24h later at the stored Friday mark resolves to Friday's exact update
    selectBestOraclePayload
      saturdayTs
      (Just 94250000)
      (Just 0)
      (Just "Close")
      [fridayClose]
      `shouldBe` Just 2050000
    -- Unrelated historical price does NOT falsely match an arbitrary payload
    selectBestOraclePayload
      saturdayTs
      (Just 98000000)
      (Just 0)
      (Just "Close")
      [fridayClose]
      `shouldBe` Nothing
    -- Weeks-old payload outside frozen lookback does NOT falsely match
    selectBestOraclePayload
      (1795900000 + 10 * 86400)
      (Just 94250000)
      (Just 0)
      (Just "Close")
      [fridayClose]
      `shouldBe` Nothing

  it "serializes SettledLiquidationRow with exact logIndex, price, and ISO timestamp" $ do
    let row =
          SettledLiquidationRow
            { slrAccount = "0xc0234eb75d698b63a4a104ba5ab44a4a7f791ba6"
            , slrSide = Just "long"
            , slrLiquidationPrice = Just "94410358"
            , slrSizeDelta = Just "19550700000000000000000000"
            , slrKeeperBountyAssets = Just "9205359898"
            , slrTxHash = "0x8ebdb2ef6eeea9585ee053df49c4580247c503a2e4f69af66625d52554f04617"
            , slrBlockNumber = 334145757
            , slrLogIndex = 15
            , slrTimestamp = 1796119562
            }
    case settledLiquidationToJson row of
      Object km -> do
        KM.lookup "txHash" km `shouldBe` Just (String "0x8ebdb2ef6eeea9585ee053df49c4580247c503a2e4f69af66625d52554f04617")
        KM.lookup "logIndex" km `shouldBe` Just (Number 15)
        KM.lookup "liquidationPrice" km `shouldBe` Just (String "94410358")
        KM.lookup "keeperBountyAssets" km `shouldBe` Just (String "9205359898")
      _ -> expectationFailure "Expected JSON Object for SettledLiquidationRow"

  it "appends or updates the trailing 24h oracle price point and drops out-of-domain prices" $ do
    let history =
          [ OraclePriceHistoryPoint 1796000000 94800000
          , OraclePriceHistoryPoint 1796003600 0
          , OraclePriceHistoryPoint 1796007200 200000000
          , OraclePriceHistoryPoint 1796010800 94650000
          ]
    appendCurrentOraclePricePoint (Just (1796014400, 94500000)) history
      `shouldBe` [ OraclePriceHistoryPoint 1796000000 94800000
                 , OraclePriceHistoryPoint 1796010800 94650000
                 , OraclePriceHistoryPoint 1796014400 94500000
                 ]
    -- Same timestamp replaces trailing candle close with the exact current mark
    appendCurrentOraclePricePoint (Just (1796010800, 94610000)) history
      `shouldBe` [ OraclePriceHistoryPoint 1796000000 94800000
                 , OraclePriceHistoryPoint 1796010800 94610000
                 ]
    -- Out-of-domain current price is ignored
    appendCurrentOraclePricePoint (Just (1796014400, 200000000)) history
      `shouldBe` [ OraclePriceHistoryPoint 1796000000 94800000
                 , OraclePriceHistoryPoint 1796010800 94650000
                 ]
    case oraclePriceHistoryPointToJson (OraclePriceHistoryPoint 1796119562 94410358) of
      Object km -> do
        KM.lookup "basketPrice" km `shouldBe` Just (String "94410358")
        KM.lookup "timestamp" km `shouldSatisfy` (/= Nothing)
      _ -> expectationFailure "Expected JSON Object for OraclePriceHistoryPoint"

  it "resolves Pyth FX feeds by hex feed ID or symbol slug and computes percentiles/basket impact" $ do
    fmap bcSymbol (resolveBasketComponentParam "0xa995d00bb36a63cef7fd2c287dc105fc8f3d93779f062f09551b0af3e81ec30b")
      `shouldBe` Just "EUR/USD"
    fmap bcSymbol (resolveBasketComponentParam "a995d00bb36a63cef7fd2c287dc105fc8f3d93779f062f09551b0af3e81ec30b")
      `shouldBe` Just "EUR/USD"
    fmap bcSymbol (resolveBasketComponentParam "usd-jpy")
      `shouldBe` Just "JPY/USD"
    fmap bcSymbol (resolveBasketComponentParam "FX.USD/JPY")
      `shouldBe` Just "JPY/USD"
    fmap bcSymbol (resolveBasketComponentParam "unknown-feed")
      `shouldBe` Nothing

    computePercentile 0.5 ([] :: [Double]) `shouldBe` Nothing
    computePercentile 0.5 [4.0, 1.0, 3.0, 2.0] `shouldBe` Just 2.0
    computePercentile 0.95 [1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0, 8.0, 9.0, 10.0] `shouldBe` Just 10.0

    computeFeedBasketImpactBps (Just 4.0) (Just 5629) `shouldBe` Just 2.25
    computeFeedBasketImpactBps (Just 42.0) (Just 399) `shouldBe` Just 1.68
    computeFeedBasketImpactBps Nothing (Just 5629) `shouldBe` Nothing
