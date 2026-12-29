module Plether.Pyth.MacroExport
  ( MacroWindowRequest (..)
  , MacroExportManifest (..)
  , MacroMinuteCandle (..)
  , MacroWindowArchive (..)
  , MacroFeedCoverage (..)
  , MacroWindowAuditEntry (..)
  , MacroWindowExportResult (..)
  , MacroOverlapComparison (..)
  , MacroAuditReport (..)
  , MacroAuditSummary (..)
  , macroCalculationVersion
  , macroWindowSourceType
  , parseUtcIsoSeconds
  , formatUtcIso
  , computeMacroInputDigest
  , deriveStrictMacroWindow
  , fetchStrictMacroWindow
  , compareWindowArchives
  , buildMacroAuditReport
  , candidateOutputFilename
  ) where

import Crypto.Hash (Digest, SHA256, hashlazy)
import Data.Aeson
  ( FromJSON (..)
  , ToJSON (..)
  , object
  , withObject
  , (.:)
  , (.:?)
  , (.!=)
  , (.=)
  )
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Map.Strict as Map
import Data.Scientific (Scientific)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (UTCTime, defaultTimeLocale, formatTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Network.HTTP.Client (Manager)
import Plether.Config (PerpsCandleWriteMode (PerpsCandleWritesOff))
import Plether.Database.Candles
  ( currentBasketConfigurationHash
  , defaultBasketSeriesId
  )
import Plether.Pyth.Basket
  ( BasketComponent (..)
  , PythPricePoint (..)
  , basketComponents
  , basketDisplayPriceCap
  , computeBasketSnapshot
  )
import Plether.Pyth.History
  ( BasketIngestorConfig (..)
  , fetchTradingViewComponentWindow
  , scientificCloseToPythPrice
  , validateCloseSeries
  )
import Text.Read (readMaybe)

macroCalculationVersion :: Text
macroCalculationVersion = "macro-calc-v1"

macroWindowSourceType :: Text
macroWindowSourceType = "pyth_reconstructed"

data MacroWindowRequest = MacroWindowRequest
  { mwrSlug :: Text
  , mwrRevision :: Int
  , mwrEffectiveAt :: Maybe Text
  , mwrWindowStart :: Integer
  , mwrWindowEnd :: Integer
  , mwrWindowPart :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON MacroWindowRequest where
  parseJSON = withObject "MacroWindowRequest" $ \v ->
    MacroWindowRequest
      <$> v .: "slug"
      <*> v .:? "revision" .!= 1
      <*> v .:? "effectiveAt"
      <*> v .: "windowStart"
      <*> v .: "windowEnd"
      <*> v .:? "windowPart"

instance ToJSON MacroWindowRequest where
  toJSON MacroWindowRequest {..} =
    object
      [ "slug" .= mwrSlug
      , "revision" .= mwrRevision
      , "effectiveAt" .= mwrEffectiveAt
      , "windowStart" .= mwrWindowStart
      , "windowEnd" .= mwrWindowEnd
      , "windowPart" .= mwrWindowPart
      ]

data MacroExportManifest = MacroExportManifest
  { memChainId :: Integer
  , memRequests :: [MacroWindowRequest]
  }
  deriving stock (Eq, Show)

instance FromJSON MacroExportManifest where
  parseJSON = withObject "MacroExportManifest" $ \v ->
    MacroExportManifest
      <$> v .:? "chainId" .!= 42161
      <*> v .: "requests"

instance ToJSON MacroExportManifest where
  toJSON MacroExportManifest {..} =
    object
      [ "chainId" .= memChainId
      , "requests" .= memRequests
      ]

data MacroMinuteCandle = MacroMinuteCandle
  { mmcTimestamp :: Integer
  , mmcOffsetMinutes :: Int
  , mmcRawOpenPrice :: Text
  , mmcRawHighPrice :: Text
  , mmcRawLowPrice :: Text
  , mmcRawClosePrice :: Text
  , mmcSampleCount :: Int
  , mmcQuality :: Text
  , mmcRevision :: Int
  , mmcPriceComplete :: Bool
  , mmcVolumeComplete :: Bool
  , mmcTradeCount :: Maybe Int
  }
  deriving stock (Eq, Show)

instance FromJSON MacroMinuteCandle where
  parseJSON = withObject "MacroMinuteCandle" $ \v ->
    MacroMinuteCandle
      <$> v .: "timestamp"
      <*> v .: "offsetMinutes"
      <*> v .: "rawOpenPrice"
      <*> v .: "rawHighPrice"
      <*> v .: "rawLowPrice"
      <*> v .: "rawClosePrice"
      <*> v .: "sampleCount"
      <*> v .: "quality"
      <*> v .: "revision"
      <*> v .: "priceComplete"
      <*> v .: "volumeComplete"
      <*> v .:? "tradeCount"

instance ToJSON MacroMinuteCandle where
  toJSON MacroMinuteCandle {..} =
    object
      [ "timestamp" .= mmcTimestamp
      , "offsetMinutes" .= mmcOffsetMinutes
      , "rawOpenPrice" .= mmcRawOpenPrice
      , "rawHighPrice" .= mmcRawHighPrice
      , "rawLowPrice" .= mmcRawLowPrice
      , "rawClosePrice" .= mmcRawClosePrice
      , "sampleCount" .= mmcSampleCount
      , "quality" .= mmcQuality
      , "revision" .= mmcRevision
      , "priceComplete" .= mmcPriceComplete
      , "volumeComplete" .= mmcVolumeComplete
      , "tradeCount" .= mmcTradeCount
      ]

data MacroWindowArchive = MacroWindowArchive
  { mwaSlug :: Text
  , mwaRevision :: Int
  , mwaEffectiveAt :: Maybe Text
  , mwaWindowStart :: Integer
  , mwaWindowEnd :: Integer
  , mwaIntervalSeconds :: Int
  , mwaChainId :: Integer
  , mwaSeriesId :: Text
  , mwaConfigurationHash :: Text
  , mwaDisplayPriceCap :: Text
  , mwaSourceType :: Text
  , mwaDatasetGeneration :: Maybe Integer
  , mwaCoverageStart :: Maybe Integer
  , mwaCoverageEnd :: Maybe Integer
  , mwaFinalizedThrough :: Maybe Integer
  , mwaCollectedAt :: Text
  , mwaInputCursors :: [Integer]
  , mwaInputDigest :: Text
  , mwaCalculationVersion :: Text
  , mwaCandles :: [MacroMinuteCandle]
  , mwaMissingOffsets :: [Int]
  }
  deriving stock (Eq, Show)

instance FromJSON MacroWindowArchive where
  parseJSON = withObject "MacroWindowArchive" $ \v ->
    MacroWindowArchive
      <$> v .: "slug"
      <*> v .: "revision"
      <*> v .:? "effectiveAt"
      <*> v .: "windowStart"
      <*> v .: "windowEnd"
      <*> v .: "intervalSeconds"
      <*> v .: "chainId"
      <*> v .: "seriesId"
      <*> v .: "configurationHash"
      <*> v .: "displayPriceCap"
      <*> v .: "sourceType"
      <*> v .:? "datasetGeneration"
      <*> v .:? "coverageStart"
      <*> v .:? "coverageEnd"
      <*> v .:? "finalizedThrough"
      <*> v .: "collectedAt"
      <*> v .:? "inputCursors" .!= []
      <*> v .: "inputDigest"
      <*> v .: "calculationVersion"
      <*> v .: "candles"
      <*> v .:? "missingOffsets" .!= []

instance ToJSON MacroWindowArchive where
  toJSON MacroWindowArchive {..} =
    object
      [ "slug" .= mwaSlug
      , "revision" .= mwaRevision
      , "effectiveAt" .= mwaEffectiveAt
      , "windowStart" .= mwaWindowStart
      , "windowEnd" .= mwaWindowEnd
      , "intervalSeconds" .= mwaIntervalSeconds
      , "chainId" .= mwaChainId
      , "seriesId" .= mwaSeriesId
      , "configurationHash" .= mwaConfigurationHash
      , "displayPriceCap" .= mwaDisplayPriceCap
      , "sourceType" .= mwaSourceType
      , "datasetGeneration" .= mwaDatasetGeneration
      , "coverageStart" .= mwaCoverageStart
      , "coverageEnd" .= mwaCoverageEnd
      , "finalizedThrough" .= mwaFinalizedThrough
      , "collectedAt" .= mwaCollectedAt
      , "inputCursors" .= mwaInputCursors
      , "inputDigest" .= mwaInputDigest
      , "calculationVersion" .= mwaCalculationVersion
      , "candles" .= mwaCandles
      , "missingOffsets" .= mwaMissingOffsets
      ]

data MacroFeedCoverage = MacroFeedCoverage
  { mfcFeedSymbol :: Text
  , mfcHistoryChannel :: Text
  , mfcExpectedMinutes :: Int
  , mfcPresentMinutes :: Int
  , mfcMissingMinutes :: Int
  , mfcEarliestTimestamp :: Maybe Integer
  , mfcLatestTimestamp :: Maybe Integer
  }
  deriving stock (Eq, Show)

instance ToJSON MacroFeedCoverage where
  toJSON MacroFeedCoverage {..} =
    object
      [ "feedSymbol" .= mfcFeedSymbol
      , "historyChannel" .= mfcHistoryChannel
      , "expectedMinutes" .= mfcExpectedMinutes
      , "presentMinutes" .= mfcPresentMinutes
      , "missingMinutes" .= mfcMissingMinutes
      , "earliestTimestamp" .= mfcEarliestTimestamp
      , "latestTimestamp" .= mfcLatestTimestamp
      ]

data MacroWindowAuditEntry = MacroWindowAuditEntry
  { mwaeSlug :: Text
  , mwaeWindowPart :: Maybe Text
  , mwaeEffectiveAt :: Maybe Text
  , mwaeWindowStart :: Integer
  , mwaeWindowEnd :: Integer
  , mwaeExpectedMinutes :: Int
  , mwaeCompleteMinutes :: Int
  , mwaeMissingOffsets :: [Int]
  , mwaeComplete :: Bool
  , mwaeFetchError :: Maybe Text
  , mwaePerFeed :: [MacroFeedCoverage]
  }
  deriving stock (Eq, Show)

instance ToJSON MacroWindowAuditEntry where
  toJSON MacroWindowAuditEntry {..} =
    object
      [ "slug" .= mwaeSlug
      , "windowPart" .= mwaeWindowPart
      , "effectiveAt" .= mwaeEffectiveAt
      , "windowStart" .= mwaeWindowStart
      , "windowEnd" .= mwaeWindowEnd
      , "expectedMinutes" .= mwaeExpectedMinutes
      , "completeMinutes" .= mwaeCompleteMinutes
      , "missingOffsets" .= mwaeMissingOffsets
      , "complete" .= mwaeComplete
      , "fetchError" .= mwaeFetchError
      , "perFeed" .= mwaePerFeed
      ]

data MacroWindowExportResult = MacroWindowExportResult
  { mwerArchive :: MacroWindowArchive
  , mwerAudit :: MacroWindowAuditEntry
  }
  deriving stock (Eq, Show)

data MacroAuditSummary = MacroAuditSummary
  { masTotalWindows :: Int
  , masCompleteWindows :: Int
  , masPartialWindows :: Int
  , masFailedWindows :: Int
  , masEarliestCompleteWindowStart :: Maybe Integer
  , masLatestCompleteWindowStart :: Maybe Integer
  }
  deriving stock (Eq, Show)

instance ToJSON MacroAuditSummary where
  toJSON MacroAuditSummary {..} =
    object
      [ "totalWindows" .= masTotalWindows
      , "completeWindows" .= masCompleteWindows
      , "partialWindows" .= masPartialWindows
      , "failedWindows" .= masFailedWindows
      , "earliestCompleteWindowStart" .= masEarliestCompleteWindowStart
      , "latestCompleteWindowStart" .= masLatestCompleteWindowStart
      ]

data MacroAuditReport = MacroAuditReport
  { marGeneratedAt :: Text
  , marSeriesId :: Text
  , marConfigurationHash :: Text
  , marDisplayPriceCap :: Text
  , marSummary :: MacroAuditSummary
  , marWindows :: [MacroWindowAuditEntry]
  }
  deriving stock (Eq, Show)

instance ToJSON MacroAuditReport where
  toJSON MacroAuditReport {..} =
    object
      [ "generatedAt" .= marGeneratedAt
      , "seriesId" .= marSeriesId
      , "configurationHash" .= marConfigurationHash
      , "displayPriceCap" .= marDisplayPriceCap
      , "summary" .= marSummary
      , "windows" .= marWindows
      ]

data MacroOverlapComparison = MacroOverlapComparison
  { mocSlug :: Text
  , mocReferenceMinutes :: Int
  , mocReconstructedMinutes :: Int
  , mocMatchedMinutes :: Int
  , mocExactPriceMatches :: Int
  , mocMaxAbsRawDiff :: Integer
  , mocMaxAbsBpsDiff :: Double
  , mocReferenceReturn15mPct :: Maybe Double
  , mocReconstructedReturn15mPct :: Maybe Double
  , mocReturn15mDiffBps :: Maybe Double
  , mocReferenceReturn60mPct :: Maybe Double
  , mocReconstructedReturn60mPct :: Maybe Double
  , mocReturn60mDiffBps :: Maybe Double
  }
  deriving stock (Eq, Show)

instance ToJSON MacroOverlapComparison where
  toJSON MacroOverlapComparison {..} =
    object
      [ "slug" .= mocSlug
      , "referenceMinutes" .= mocReferenceMinutes
      , "reconstructedMinutes" .= mocReconstructedMinutes
      , "matchedMinutes" .= mocMatchedMinutes
      , "exactPriceMatches" .= mocExactPriceMatches
      , "maxAbsRawDiff" .= mocMaxAbsRawDiff
      , "maxAbsBpsDiff" .= mocMaxAbsBpsDiff
      , "referenceReturn15mPct" .= mocReferenceReturn15mPct
      , "reconstructedReturn15mPct" .= mocReconstructedReturn15mPct
      , "return15mDiffBps" .= mocReturn15mDiffBps
      , "referenceReturn60mPct" .= mocReferenceReturn60mPct
      , "reconstructedReturn60mPct" .= mocReconstructedReturn60mPct
      , "return60mDiffBps" .= mocReturn60mDiffBps
      ]

parseUtcIsoSeconds :: Text -> Either Text Integer
parseUtcIsoSeconds raw =
  case iso8601ParseM (T.unpack raw) :: Maybe UTCTime of
    Nothing -> Left $ "Invalid UTC ISO-8601 timestamp: " <> raw
    Just utcTime ->
      let posix = utcTimeToPOSIXSeconds utcTime
          secs = floor posix :: Integer
       in if fromInteger secs == posix
            then Right secs
            else Left $ "Timestamp must not contain fractional seconds: " <> raw

formatUtcIso :: UTCTime -> Text
formatUtcIso = T.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ"

computeMacroInputDigest :: [(BasketComponent, [(Integer, Scientific)])] -> Text
computeMacroInputDigest feedSeries =
  "sha256:" <> T.pack (show (hashlazy payload :: Digest SHA256))
 where
  payload = LBS.fromStrict $ TE.encodeUtf8 canonical
  canonical =
    T.intercalate "\n"
      [ bcFeedSymbol component
          <> "|"
          <> bcHistoryChannel component
          <> "|"
          <> T.intercalate "," [T.pack (show ts) <> ":" <> T.pack (show close) | (ts, close) <- closes]
      | (component, closes) <- feedSeries
      ]

-- | Strict, zero-carry-forward 6-feed reconstruction for one Macro window.
-- Every minute requires an exact close from all six configured Pyth feeds.
-- Minutes missing any feed leg are omitted from candles and reported in
-- missingOffsets and per-feed coverage diagnostics (never carried forward).
deriveStrictMacroWindow
  :: Integer
  -> MacroWindowRequest
  -> UTCTime
  -> [[(Integer, Scientific)]]
  -> Either Text MacroWindowExportResult
deriveStrictMacroWindow chainId MacroWindowRequest {..} collectedAt histories = do
  if mwrRevision < 1
    then Left "Macro window revision must be >= 1"
    else pure ()
  if mwrWindowStart < 0
    || mwrWindowStart `mod` 60 /= 0
    || mwrWindowEnd `mod` 60 /= 0
    || mwrWindowEnd <= mwrWindowStart
    || mwrWindowEnd - mwrWindowStart > 86_400
    then Left "Macro export requires a minute-aligned window of at most 24 hours"
    else pure ()
  if length histories /= length basketComponents
    then Left "Macro export requires histories for all six configured Pyth basket feeds"
    else pure ()
  maybeEffectiveSec <- case mwrEffectiveAt of
    Nothing -> Right Nothing
    Just iso -> do
      sec <- parseUtcIsoSeconds iso
      if sec `mod` 60 /= 0
        then Left $ "effectiveAt must be aligned to a UTC minute: " <> iso
        else Right (Just sec)

  let expectedTimestamps = [mwrWindowStart, mwrWindowStart + 60 .. mwrWindowEnd - 60]
      expectedCount = length expectedTimestamps
      withinByFeed = map (filter (\(t, _) -> t >= mwrWindowStart && t < mwrWindowEnd)) histories

  mapM_ (validateCloseSeries mwrWindowStart mwrWindowEnd) withinByFeed

  let pairedFeeds = zip basketComponents withinByFeed
      feedMaps = map Map.fromList withinByFeed
      perFeedCoverage =
        [ MacroFeedCoverage
            { mfcFeedSymbol = bcFeedSymbol component
            , mfcHistoryChannel = bcHistoryChannel component
            , mfcExpectedMinutes = expectedCount
            , mfcPresentMinutes = length closes
            , mfcMissingMinutes = expectedCount - length closes
            , mfcEarliestTimestamp = case closes of
                [] -> Nothing
                (t, _) : _ -> Just t
            , mfcLatestTimestamp = case reverse closes of
                [] -> Nothing
                (t, _) : _ -> Just t
            }
        | (component, closes) <- pairedFeeds
        ]

  evaluated <- mapM (buildMinute maybeEffectiveSec feedMaps) expectedTimestamps

  let candles = [c | Right c <- evaluated]
      missingOffsets = [off | Left off <- evaluated]
      digest = computeMacroInputDigest pairedFeeds
      archive =
        MacroWindowArchive
          { mwaSlug = mwrSlug
          , mwaRevision = mwrRevision
          , mwaEffectiveAt = mwrEffectiveAt
          , mwaWindowStart = mwrWindowStart
          , mwaWindowEnd = mwrWindowEnd
          , mwaIntervalSeconds = 60
          , mwaChainId = chainId
          , mwaSeriesId = defaultBasketSeriesId
          , mwaConfigurationHash = currentBasketConfigurationHash
          , mwaDisplayPriceCap = T.pack (show basketDisplayPriceCap)
          , mwaSourceType = macroWindowSourceType
          , mwaDatasetGeneration = Nothing
          , mwaCoverageStart = Nothing
          , mwaCoverageEnd = Nothing
          , mwaFinalizedThrough = Just mwrWindowEnd
          , mwaCollectedAt = formatUtcIso collectedAt
          , mwaInputCursors = []
          , mwaInputDigest = digest
          , mwaCalculationVersion = macroCalculationVersion
          , mwaCandles = candles
          , mwaMissingOffsets = missingOffsets
          }
      audit =
        MacroWindowAuditEntry
          { mwaeSlug = mwrSlug
          , mwaeWindowPart = mwrWindowPart
          , mwaeEffectiveAt = mwrEffectiveAt
          , mwaeWindowStart = mwrWindowStart
          , mwaeWindowEnd = mwrWindowEnd
          , mwaeExpectedMinutes = expectedCount
          , mwaeCompleteMinutes = length candles
          , mwaeMissingOffsets = missingOffsets
          , mwaeComplete = null missingOffsets && length candles == expectedCount
          , mwaeFetchError = Nothing
          , mwaePerFeed = perFeedCoverage
          }
  pure MacroWindowExportResult { mwerArchive = archive, mwerAudit = audit }
 where
  offsetFor maybeEffectiveSec ts =
    case maybeEffectiveSec of
      Just effectiveSec -> fromInteger ((ts + 60 - effectiveSec) `div` 60)
      Nothing -> fromInteger ((ts - mwrWindowStart) `div` 60)

  buildMinute
    :: Maybe Integer
    -> [Map.Map Integer Scientific]
    -> Integer
    -> Either Text (Either Int MacroMinuteCandle)
  buildMinute maybeEffectiveSec feedMaps ts =
    let offset = offsetFor maybeEffectiveSec ts
     in case traverse (Map.lookup ts) feedMaps of
          Nothing -> Right (Left offset)
          Just closes -> do
            points <-
              mapM
                ( \(component, close) -> do
                    scaledPrice <- scientificCloseToPythPrice close
                    pure
                      PythPricePoint
                        { pppFeedId = bcFeedId component
                        , pppPrice = scaledPrice
                        , pppConfidence = 0
                        , pppExponent = -8
                        , pppPublishTime = ts
                        }
                )
                (zip basketComponents closes)
            (rawBasketPrice, _) <- computeBasketSnapshot points
            let priceText = T.pack (show rawBasketPrice)
            pure $
              Right
                MacroMinuteCandle
                  { mmcTimestamp = ts
                  , mmcOffsetMinutes = offset
                  , mmcRawOpenPrice = priceText
                  , mmcRawHighPrice = priceText
                  , mmcRawLowPrice = priceText
                  , mmcRawClosePrice = priceText
                  , mmcSampleCount = 1
                  , mmcQuality = "legacy_sampled"
                  , mmcRevision = 1
                  , mmcPriceComplete = True
                  , mmcVolumeComplete = False
                  , mmcTradeCount = Nothing
                  }

-- | Read-only Pyth Pro History fetch for a single Macro window. Never touches
-- PostgreSQL or mutates production history targets.
fetchStrictMacroWindow
  :: Manager
  -> Text
  -> Maybe Text
  -> Integer
  -> UTCTime
  -> MacroWindowRequest
  -> IO (Either Text MacroWindowExportResult)
fetchStrictMacroWindow manager historyUrl apiKey chainId collectedAt req = do
  let cfg =
        BasketIngestorConfig
          { bicBenchmarksUrl = ""
          , bicHistoryUrl = historyUrl
          , bicApiKey = apiKey
          , bicChainId = chainId
          , bicBackfillDays = 1
          , bicOwnHistoryTargets = False
          , bicSampleIntervalSeconds = 60
          , bicPollSeconds = 0
          , bicCandleWriteMode = PerpsCandleWritesOff
          , bicCandleLatenessSeconds = 120
          }
  results <-
    fetchTradingViewComponentWindow
      manager
      cfg
      (mwrWindowStart req)
      (mwrWindowEnd req)
  pure $ sequence results >>= deriveStrictMacroWindow chainId req collectedAt

compareWindowArchives
  :: MacroWindowArchive
  -> MacroWindowArchive
  -> Either Text MacroOverlapComparison
compareWindowArchives reference reconstructed = do
  refCap <- parsePriceInteger (mwaDisplayPriceCap reference)
  reconCap <- parsePriceInteger (mwaDisplayPriceCap reconstructed)
  if refCap /= reconCap || refCap <= 0
    then Left "Cannot compare windows with mismatched or invalid displayPriceCap"
    else pure ()
  refByTs <- indexByTimestamp (mwaCandles reference)
  reconByTs <- indexByTimestamp (mwaCandles reconstructed)
  let shared = Map.intersectionWith (,) refByTs reconByTs
      diffs =
        [ (abs (reconClose - refClose), diffBps refCap refClose reconClose)
        | (refClose, reconClose) <- Map.elems shared
        ]
      exactMatches = length [() | (rawDiff, _) <- diffs, rawDiff == 0]
      maxRaw = foldr (max . fst) 0 diffs
      maxBps = foldr (max . snd) 0.0 diffs
      ref15 = computeHorizonReturnPct refCap (mwaCandles reference) 15
      recon15 = computeHorizonReturnPct reconCap (mwaCandles reconstructed) 15
      ref60 = computeHorizonReturnPct refCap (mwaCandles reference) 60
      recon60 = computeHorizonReturnPct reconCap (mwaCandles reconstructed) 60
  pure
    MacroOverlapComparison
      { mocSlug = mwaSlug reference
      , mocReferenceMinutes = length (mwaCandles reference)
      , mocReconstructedMinutes = length (mwaCandles reconstructed)
      , mocMatchedMinutes = Map.size shared
      , mocExactPriceMatches = exactMatches
      , mocMaxAbsRawDiff = maxRaw
      , mocMaxAbsBpsDiff = maxBps
      , mocReferenceReturn15mPct = ref15
      , mocReconstructedReturn15mPct = recon15
      , mocReturn15mDiffBps = liftDiffBps ref15 recon15
      , mocReferenceReturn60mPct = ref60
      , mocReconstructedReturn60mPct = recon60
      , mocReturn60mDiffBps = liftDiffBps ref60 recon60
      }
 where
  parsePriceInteger :: Text -> Either Text Integer
  parsePriceInteger txt =
    case readMaybe (T.unpack txt) of
      Just n -> Right n
      Nothing -> Left $ "Invalid integer price string: " <> txt

  indexByTimestamp :: [MacroMinuteCandle] -> Either Text (Map.Map Integer Integer)
  indexByTimestamp candles = do
    pairs <-
      mapM
        ( \c -> do
            closeVal <- parsePriceInteger (mmcRawClosePrice c)
            pure (mmcTimestamp c, closeVal)
        )
        candles
    pure $ Map.fromList pairs

  diffBps :: Integer -> Integer -> Integer -> Double
  diffBps cap refRaw reconRaw =
    let refDisplay = cap - refRaw
     in if refDisplay <= 0
          then 0.0
          else (fromIntegral (abs (reconRaw - refRaw)) * 10_000.0) / fromIntegral refDisplay

  computeHorizonReturnPct :: Integer -> [MacroMinuteCandle] -> Int -> Maybe Double
  computeHorizonReturnPct cap candles targetOffset = do
    refCandle <- Map.lookup 0 byOffset
    endCandle <- Map.lookup targetOffset byOffset
    refRaw <- readMaybe (T.unpack (mmcRawClosePrice refCandle)) :: Maybe Integer
    endRaw <- readMaybe (T.unpack (mmcRawClosePrice endCandle)) :: Maybe Integer
    let d0 = cap - refRaw
        dk = cap - endRaw
    if d0 <= 0 || dk <= 0
      then Nothing
      else Just ((fromIntegral (dk - d0) * 100.0) / fromIntegral d0)
   where
    byOffset = Map.fromList [(mmcOffsetMinutes c, c) | c <- candles, mmcPriceComplete c]

  liftDiffBps :: Maybe Double -> Maybe Double -> Maybe Double
  liftDiffBps (Just a) (Just b) = Just (abs (b - a) * 100.0)
  liftDiffBps _ _ = Nothing

buildMacroAuditReport :: UTCTime -> [MacroWindowAuditEntry] -> MacroAuditReport
buildMacroAuditReport generatedAt entries =
  MacroAuditReport
    { marGeneratedAt = formatUtcIso generatedAt
    , marSeriesId = defaultBasketSeriesId
    , marConfigurationHash = currentBasketConfigurationHash
    , marDisplayPriceCap = T.pack (show basketDisplayPriceCap)
    , marSummary =
        MacroAuditSummary
          { masTotalWindows = length entries
          , masCompleteWindows = length completeEntries
          , masPartialWindows = length partialEntries
          , masFailedWindows = length failedEntries
          , masEarliestCompleteWindowStart = minimumMaybe (map mwaeWindowStart completeEntries)
          , masLatestCompleteWindowStart = maximumMaybe (map mwaeWindowStart completeEntries)
          }
    , marWindows = entries
    }
 where
  completeEntries = filter (\e -> mwaeComplete e && mwaeFetchError e == Nothing) entries
  failedEntries = filter (\e -> mwaeFetchError e /= Nothing) entries
  partialEntries =
    filter (\e -> not (mwaeComplete e) && mwaeFetchError e == Nothing) entries

  minimumMaybe :: Ord a => [a] -> Maybe a
  minimumMaybe [] = Nothing
  minimumMaybe xs = Just (minimum xs)

  maximumMaybe :: Ord a => [a] -> Maybe a
  maximumMaybe [] = Nothing
  maximumMaybe xs = Just (maximum xs)

candidateOutputFilename :: MacroWindowRequest -> FilePath
candidateOutputFilename MacroWindowRequest {..} =
  let partSuffix =
        case mwrWindowPart of
          Nothing -> ""
          Just part
            | T.null (T.strip part) || T.strip part == "decision" -> ""
            | otherwise -> "-" <> T.unpack (T.strip part)
   in T.unpack mwrSlug <> partSuffix <> "-r" <> show mwrRevision <> ".json"
