module Plether.Pyth.MacroExportSpec (spec) where

import Data.Aeson (eitherDecode, encode)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime)
import Plether.Database.Candles (currentBasketConfigurationHash)
import Plether.Pyth.Basket (BasketComponent (..), basketComponents)
import Plether.Pyth.History (deriveContinuousBasketHistory)
import Plether.Pyth.MacroExport
  ( MacroFeedCoverage (..)
  , MacroMinuteCandle (..)
  , MacroOverlapComparison (..)
  , MacroWindowArchive (..)
  , MacroWindowAuditEntry (..)
  , MacroWindowExportResult (..)
  , MacroWindowRequest (..)
  , candidateOutputFilename
  , compareWindowArchives
  , deriveStrictMacroWindow
  , macroCalculationVersion
  , macroWindowSourceType
  )
import Test.Hspec

spec :: Spec
spec = do
  let collectedAt = UTCTime (fromGregorian 2026 12 23) (secondsToDiffTime 43_200)
      -- 2026-12-04T13:30:00Z = 1796391000
      tRelease = 1_796_391_000 :: Integer
      winStart60 = tRelease - 960
      winEnd60 = tRelease + 3_600

      componentBaseClose component =
        fromInteger
          ( if bcInverted component
              then 10 ^ (16 :: Int) `div` bcBasePrice component
              else bcBasePrice component
          )
          / 100_000_000

      mkCompleteHistories start end =
        [ [ (ts, componentBaseClose component)
          | ts <- [start, start + 60 .. end - 60]
          ]
        | component <- basketComponents
        ]

  describe "Plether.Pyth.MacroExport" $ do
    it "matches the pinned dxy-v1 configurationHash used by apps/insights" $
      currentBasketConfigurationHash
        `shouldBe` "sha256:7a8c27411ae4bbc7f82a392ac7788d8d356ff4d05c43a50b4332d1446769ad4c"

    it "produces byte-identical raw basket prices to deriveContinuousBasketHistory across a complete 60m window (76 buckets)" $ do
      let req =
            MacroWindowRequest
              { mwrSlug = "nfp-2026-12-04"
              , mwrRevision = 1
              , mwrEffectiveAt = Just "2026-12-04T13:30:00Z"
              , mwrWindowStart = winStart60
              , mwrWindowEnd = winEnd60
              , mwrWindowPart = Nothing
              }
          histories = mkCompleteHistories winStart60 winEnd60
      case (deriveContinuousBasketHistory winStart60 winEnd60 histories, deriveStrictMacroWindow 42161 req collectedAt histories) of
        (Left err, _) -> expectationFailure $ "deriveContinuousBasketHistory failed: " <> T.unpack err
        (_, Left err) -> expectationFailure $ "deriveStrictMacroWindow failed: " <> T.unpack err
        (Right continuous, Right exported) -> do
          let archive = mwerArchive exported
              audit = mwerAudit exported
          length (mwaCandles archive) `shouldBe` 76
          mwaMissingOffsets archive `shouldBe` []
          mwaeComplete audit `shouldBe` True
          mwaSourceType archive `shouldBe` macroWindowSourceType
          mwaCalculationVersion archive `shouldBe` macroCalculationVersion
          mwaDisplayPriceCap archive `shouldBe` "200000000"
          mwaSeriesId archive `shouldBe` "dxy-v1"
          mwaConfigurationHash archive `shouldBe` currentBasketConfigurationHash
          T.isPrefixOf "sha256:" (mwaInputDigest archive) `shouldBe` True
          map mmcOffsetMinutes (mwaCandles archive) `shouldBe` [-15 .. 60]
          map (\c -> (mmcTimestamp c, mmcRawClosePrice c)) (mwaCandles archive)
            `shouldBe` [(ts, T.pack (show price)) | (ts, price, _) <- continuous]
          -- JSON round-trip preserves exact archive schema
          eitherDecode (encode archive) `shouldBe` Right archive

    it "supports 90-minute central bank windows (106 buckets, -15..+90) and day-only BoJ session windows" $ do
      let fomcReq =
            MacroWindowRequest
              { mwrSlug = "fomc-2026-12-16"
              , mwrRevision = 1
              , mwrEffectiveAt = Just "2026-12-16T19:00:00Z"
              , mwrWindowStart = 1_797_446_640 -- 18:44 UTC
              , mwrWindowEnd = 1_797_453_000   -- 20:30 UTC
              , mwrWindowPart = Nothing
              }
          fomcHistories = mkCompleteHistories (mwrWindowStart fomcReq) (mwrWindowEnd fomcReq)
      case deriveStrictMacroWindow 42161 fomcReq collectedAt fomcHistories of
        Left err -> expectationFailure $ T.unpack err
        Right fomcRes -> do
          length (mwaCandles (mwerArchive fomcRes)) `shouldBe` 106
          map mmcOffsetMinutes (mwaCandles (mwerArchive fomcRes)) `shouldBe` [-15 .. 90]

      let bojSessionReq =
            MacroWindowRequest
              { mwrSlug = "boj-2026-12-18"
              , mwrRevision = 1
              , mwrEffectiveAt = Nothing
              , mwrWindowStart = 1_797_561_000 -- 02:30 UTC
              , mwrWindowEnd = 1_797_568_200   -- 04:30 UTC
              , mwrWindowPart = Just "decision"
              }
          bojHistories = mkCompleteHistories (mwrWindowStart bojSessionReq) (mwrWindowEnd bojSessionReq)
      case deriveStrictMacroWindow 42161 bojSessionReq collectedAt bojHistories of
        Left err -> expectationFailure $ T.unpack err
        Right bojRes -> do
          length (mwaCandles (mwerArchive bojRes)) `shouldBe` 120
          mwaEffectiveAt (mwerArchive bojRes) `shouldBe` Nothing
          map mmcOffsetMinutes (mwaCandles (mwerArchive bojRes)) `shouldBe` [0 .. 119]
      candidateOutputFilename bojSessionReq `shouldBe` "boj-2026-12-18-r1.json"
      candidateOutputFilename (bojSessionReq { mwrWindowPart = Just "press_conference" })
        `shouldBe` "boj-2026-12-18-press_conference-r1.json"

    it "never carries a missing feed leg forward and attributes missing minutes per feed" $ do
      let req =
            MacroWindowRequest
              { mwrSlug = "nfp-2026-11-06"
              , mwrRevision = 1
              , mwrEffectiveAt = Just "2026-12-04T13:30:00Z"
              , mwrWindowStart = winStart60
              , mwrWindowEnd = winEnd60
              , mwrWindowPart = Nothing
              }
          gapTs = tRelease -- offset +1m
          fullHistories = mkCompleteHistories winStart60 winEnd60
          -- Drop one minute from the second feed (USD/JPY) only
          gappedHistories =
            case fullHistories of
              h0 : h1 : rest -> h0 : filter ((/= gapTs) . fst) h1 : rest
              other -> other

      case deriveStrictMacroWindow 42161 req collectedAt gappedHistories of
        Left err -> expectationFailure $ T.unpack err
        Right exported -> do
          let archive = mwerArchive exported
              audit = mwerAudit exported
          mwaMissingOffsets archive `shouldBe` [1]
          length (mwaCandles archive) `shouldBe` 75
          mwaeComplete audit `shouldBe` False
          map (\f -> (mfcFeedSymbol f, mfcMissingMinutes f)) (mwaePerFeed audit)
            `shouldBe`
              [ ("EUR/USD", 0)
              , ("USD/JPY", 1)
              , ("GBP/USD", 0)
              , ("USD/CAD", 0)
              , ("USD/SEK", 0)
              , ("USD/CHF", 0)
              ]

    it "computes overlap comparison metrics against a reference archive accurately" $ do
      let req =
            MacroWindowRequest
              { mwrSlug = "nfp-2026-12-04"
              , mwrRevision = 1
              , mwrEffectiveAt = Just "2026-12-04T13:30:00Z"
              , mwrWindowStart = winStart60
              , mwrWindowEnd = winEnd60
              , mwrWindowPart = Nothing
              }
          histories = mkCompleteHistories winStart60 winEnd60
      case deriveStrictMacroWindow 42161 req collectedAt histories of
        Left err -> expectationFailure $ T.unpack err
        Right exported -> do
          let baseArchive = mwerArchive exported
          case compareWindowArchives baseArchive baseArchive of
            Left err -> expectationFailure $ T.unpack err
            Right sameCmp -> do
              mocMatchedMinutes sameCmp `shouldBe` 76
              mocExactPriceMatches sameCmp `shouldBe` 76
              mocMaxAbsRawDiff sameCmp `shouldBe` 0
              mocMaxAbsBpsDiff sameCmp `shouldBe` 0.0
              mocReturn15mDiffBps sameCmp `shouldBe` Just 0.0
              mocReturn60mDiffBps sameCmp `shouldBe` Just 0.0

    it "rejects unaligned windows, mismatched feed counts, and unaligned effectiveAt" $ do
      let validHistories = mkCompleteHistories winStart60 winEnd60
          badRangeReq =
            MacroWindowRequest "bad" 1 (Just "2026-12-04T13:30:00Z") (winStart60 + 1) winEnd60 Nothing
          badEffectiveReq =
            MacroWindowRequest "bad" 1 (Just "2026-12-04T13:30:15Z") winStart60 winEnd60 Nothing
          validReq =
            MacroWindowRequest "ok" 1 (Just "2026-12-04T13:30:00Z") winStart60 winEnd60 Nothing
      isLeftEither (deriveStrictMacroWindow 42161 badRangeReq collectedAt validHistories) `shouldBe` True
      isLeftEither (deriveStrictMacroWindow 42161 badEffectiveReq collectedAt validHistories) `shouldBe` True
      isLeftEither (deriveStrictMacroWindow 42161 validReq collectedAt (drop 1 validHistories)) `shouldBe` True

isLeftEither :: Either Text a -> Bool
isLeftEither (Left _) = True
isLeftEither (Right _) = False
