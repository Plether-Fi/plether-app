-- Persistent weekly badges. This is the backend counterpart of the Insights
-- publication engine; shared golden fixtures keep their rules identical.
module Plether.Insights.Divisions
  ( LiveScore (..), rankScores, publishDivisionWeek, firstWeekStart, weekSeconds
  , sepoliaFinalWeekStart, mainnetSeedWeekStart, mainnetFirstLiveWeekStart
  , mainnetV23OrderRouter, isDivisionsDiscontinuedOnChain
  , publicationTime, divisionTimestamp
  , DivisionRelease (..), divisionReleaseForWeek, divisionReleaseForWeekForChain
  , divisionWeekStart, publishedWallets, tiers, isSilverOrHigher
  ) where

import Control.Monad (unless)
import Data.Aeson (Value (..), object, (.=), (.:), withObject)
import Data.Aeson.Types (Parser, parseEither)
import Data.Char (isHexDigit)
import Data.List (sortBy)
import qualified Data.Map.Strict as Map
import Data.Ord (comparing)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (defaultTimeLocale, formatTime, parseTimeM, UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Plether.Ethereum.Rpc (RpcBlock (..))
import Text.Read (readMaybe)

firstWeekStart, weekSeconds :: Integer
firstWeekStart = 1791752400 -- Sunday 2026-10-11 21:00 UTC
weekSeconds = 7 * 86400

-- Sepolia Divisions was discontinued after the Dec 6 (Week 9, v2.2.0)
-- publication; badges and Discord links migrated to Arbitrum One mainnet.
sepoliaFinalWeekStart, mainnetSeedWeekStart, mainnetFirstLiveWeekStart :: Integer
sepoliaFinalWeekStart = 1796590800     -- Sunday 2026-12-06 21:00 UTC (final Sepolia week, v2.2.0)
mainnetSeedWeekStart = 1796590800      -- Sunday 2026-12-06 21:00 UTC (migrated starting-badge baseline)
mainnetFirstLiveWeekStart = 1797195600 -- Sunday 2026-12-13 21:00 UTC (first live mainnet trading week)

mainnetV23OrderRouter :: Text
mainnetV23OrderRouter = "0x485703d16fe36369c134dee2a61c057733e7830f"

isDivisionsDiscontinuedOnChain :: Integer -> Bool
isDivisionsDiscontinuedOnChain chainId = chainId == 421614

data DivisionRelease = DivisionRelease
  { drRouter :: Text, drVersion :: Text, drAssetSymbol :: Text
  } deriving stock (Show, Eq)

divisionWeekStart :: Integer -> Integer
divisionWeekStart now = firstWeekStart + max 0 ((now-firstWeekStart) `div` weekSeconds) * weekSeconds

-- Append future cutovers at a trading-week boundary. Persisted week bindings
-- reject attempts to reinterpret a week after it has started.
divisionReleaseForWeekForChain :: Integer -> Integer -> Maybe DivisionRelease
divisionReleaseForWeekForChain chainId start
  | start < firstWeekStart || (start-firstWeekStart) `mod` weekSeconds /= 0 = Nothing
  | chainId == 421614 =
      if start > sepoliaFinalWeekStart
        then Nothing
        else if start < 1793566800
          then Just $ DivisionRelease "0x9b9ddc783780a14e4930dbbcd94d6356a82725e8" "v1.3.1" "USDC"
          else if start < 1795986000
            then Just $ DivisionRelease "0x918663d6da8cb33b325a04c4a5e8c51d42f3b444" "v2.0.0" "USDG"
            else if start < 1796590800
              then Just $ DivisionRelease "0xb4c7548ba764e22107964637e31558af724c1c3e" "v2.1.0" "USDG"
              else Just $ DivisionRelease "0x3c1fd71b95edc38263d4ff6e592d35ac4a93f8df" "v2.2.0" "USDG"
  | chainId == 42161 =
      if start < mainnetSeedWeekStart
        then Nothing
        else Just $ DivisionRelease mainnetV23OrderRouter "v2.3.0" "USDG"
  | otherwise = Nothing

divisionReleaseForWeek :: Integer -> Maybe DivisionRelease
divisionReleaseForWeek = divisionReleaseForWeekForChain 421614

publicationTime :: Integer -> Integer
publicationTime start = start + weekSeconds + 3 * 3600

divisionTimestamp :: Integer -> Text
divisionTimestamp = T.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S.000Z" . posixSecondsToUTCTime . fromInteger

data LiveScore = LiveScore
  { lsAddress :: Text, lsAdjustedEquity :: Integer, lsPnl :: Integer, lsActiveDays :: Int
  } deriving stock (Show, Eq)

rankScores :: [LiveScore] -> [(LiveScore, Maybe Int)]
rankScores scores = zip sorted $ go 1 Nothing sorted
  where
    ratio a b = compare (lsPnl b * lsAdjustedEquity a) (lsPnl a * lsAdjustedEquity b)
    compareScore a b
      | lsAdjustedEquity a <= 0 && lsAdjustedEquity b <= 0 = comparing lsAddress a b
      | lsAdjustedEquity a <= 0 = GT
      | lsAdjustedEquity b <= 0 = LT
      | otherwise = ratio a b <> comparing lsAddress a b
    sorted = sortBy compareScore scores
    go _ _ [] = []
    go index prior (score:rest) =
      let rank = if lsAdjustedEquity score <= 0 then Nothing else case prior of
            Just (previous, previousRank) | ratio previous score == EQ -> previousRank
            _ -> Just index
       in rank : go (index + 1) (Just (score, rank)) rest

tiers :: [Text]
tiers = ["Iron", "Bronze", "Silver", "Gold", "Platinum", "Diamond"]

isSilverOrHigher :: Text -> Bool
isSilverOrHigher tier =
  tier `elem` (["Silver", "Gold", "Platinum", "Diamond"] :: [Text])

-- Parse only the immutable state needed to advance, and reject corrupt state.
previousState :: Value -> Parser (Integer, Integer, Map.Map Text (Int, Int))
previousState = withObject "publication" $ \o -> do
  version <- o .: "version"
  unless (version == (1 :: Int)) $ fail "Invalid publication version"
  startText <- o .: "week" >>= withObject "week" (.: "startsAt")
  start <- maybe (fail "Invalid previous week") (pure . floor . utcTimeToPOSIXSeconds)
    (parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ" startText :: Maybe UTCTime)
  closing <- o .: "source" >>= withObject "source" (.: "closingBlock")
    >>= withObject "block" (.: "number")
  block <- maybe (fail "Invalid previous block") pure (readMaybe closing)
  rows <- o .: "standings" >>= traverse (withObject "standing" $ \r -> do
    address <- r .: "address"
    unless (T.length address == 42 && T.take 2 address == "0x"
      && T.all isHexDigit (T.drop 2 address) && T.toLower address == address) $ fail "Invalid previous wallet"
    tier <- r .: "tier"
    index <- maybe (fail "Invalid previous tier") pure $ lookup tier (zip tiers [0..])
    streak <- r .: "nonQualifyingWeeks"
    unless (streak >= 0 && streak <= 1) $ fail "Invalid failure streak"
    pure (address, (index, streak)))
  unless (Map.size (Map.fromList rows) == length rows) $ fail "Duplicate previous wallet"
  pure (start, block, Map.fromList rows)

-- The publisher snapshots every prior badge holder on the week's pinned
-- release as well as its traded roster. Missing account reads remain failures;
-- a contract upgrade must not reset tiers or silently invent inactivity.
publishedWallets :: Value -> Either String [Text]
publishedWallets = fmap (\(_,_,wallets) -> Map.keys wallets) . parseEither previousState

publishDivisionWeek :: Integer -> Integer -> RpcBlock -> RpcBlock -> Maybe Value -> [LiveScore] -> Either String Value
publishDivisionWeek start now baseline closing previous scores = do
  (previousStart, previousBlock, prior) <- maybe (Right (firstWeekStart - weekSeconds, -1, Map.empty))
    (parseEither previousState) previous
  unless (start == previousStart + weekSeconds && start >= firstWeekStart && (start - firstWeekStart) `mod` weekSeconds == 0) $
    Left "Publish every week in order"
  unless (now >= publicationTime start) $ Left "Final badges cannot be published before Monday"
  unless (rpcBlockNumber closing > rpcBlockNumber baseline && rpcBlockNumber baseline > previousBlock
      && rpcBlockTimestamp baseline < start && rpcBlockTimestamp closing >= start
      && rpcBlockTimestamp closing < start + 5 * 86400
      && all validBlock [baseline, closing]) $ Left "Invalid canonical boundary blocks"
  let addresses = Set.fromList (map lsAddress scores)
  unless (Set.size addresses == length scores && all validScore scores) $ Left "Invalid or duplicate wallet score"
  unless (Map.keysSet prior `Set.isSubsetOf` addresses) $ Left "Missing weekly snapshot; missing data is not inactivity"
  let ranked = rankScores scores
      profitable = length [() | (s, Just _) <- ranked, lsPnl s > 0]
      target rank = case [index | (index, percent) <- [(5,5),(4,10),(3,20),(2,50)], rank <= (profitable * percent + 99) `div` 100] of
        index:_ -> index
        [] -> 1
      advance (score, rank) =
        let address = lsAddress score
            (old, streak) = Map.findWithDefault (0,0) address prior
            qualifies = lsAdjustedEquity score > 0 && lsPnl score > 0 && lsActiveDays score >= 2
            next | qualifies = maybe old (\r -> min (old + 1) (max old (target r))) rank
                 | streak == 1 = max 0 (old - 1)
                 | otherwise = old
            nextStreak = if qualifies || streak == 1 then 0 else 1 :: Int
            movement | next > old = "promoted" :: Text
                     | next < old = "demoted"
                     | otherwise = "unchanged"
            row = object
              [ "address" .= address, "displayName" .= Null, "tier" .= (tiers !! next)
              , "previousTier" .= (tiers !! old), "nonQualifyingWeeks" .= nextStreak
              , "weeklyPnlAssets" .= show (lsPnl score), "adjustedEquityAssets" .= show (lsAdjustedEquity score)
              , "activeDays" .= lsActiveDays score, "qualifying" .= qualifies, "rank" .= rank, "movement" .= movement
              ]
         in (address, old, next, row)
      advanced = map advance ranked
      boundary block = object ["number" .= show (rpcBlockNumber block), "hash" .= rpcBlockHash block]
  pure $ object
    [ "version" .= (1 :: Int)
    , "source" .= object ["baselineBlock" .= boundary baseline, "closingBlock" .= boundary closing]
    , "week" .= object ["startsAt" .= divisionTimestamp start, "closesAt" .= divisionTimestamp (start + 5 * 86400), "publishesAt" .= divisionTimestamp (publicationTime start)]
    , "publishedAt" .= divisionTimestamp now
    , "standings" .= [row | (_,_,_,row) <- advanced]
    , "announcement" .= object
        [ "tradersOfTheWeek" .= take 3 [lsAddress score | (score, Just _) <- ranked, lsPnl score > 0]
        , "promotions" .= [object ["address" .= address, "tier" .= (tiers !! next)] | (address,old,next,_) <- advanced, next > old, next >= 3]
        , "diamondRoster" .= [address | (address,_,next,_) <- advanced, next == 5]
        ]
    ]
  where
    validHex n t = T.length t == n + 2 && T.take 2 t == "0x" && T.all isHexDigit (T.drop 2 t)
    validBlock block = rpcBlockNumber block >= 0 && validHex 64 (rpcBlockHash block)
    validScore score = validHex 40 (lsAddress score) && T.toLower (lsAddress score) == lsAddress score
      && lsActiveDays score >= 0 && lsActiveDays score <= 5
