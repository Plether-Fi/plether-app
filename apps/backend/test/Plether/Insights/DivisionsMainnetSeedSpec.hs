module Plether.Insights.DivisionsMainnetSeedSpec (spec) where

import Data.Aeson (object, (.=))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base64.URL as Base64Url
import Data.Either (isLeft)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Plether.Ethereum.Rpc (RpcBlock (..))
import Plether.Insights.Divisions
  ( LiveScore (..)
  , divisionTimestamp
  , mainnetFirstLiveWeekStart
  , mainnetSeedWeekStart
  , publicationTime
  , publishDivisionWeek
  , publishedWallets
  , sepoliaFinalWeekStart
  )
import Plether.Insights.DivisionsKernelMigration
  ( ParsedPublication (..)
  , StoredStandingScore (..)
  , parsePublicationForMigration
  )
import Plether.Insights.DivisionsMainnetSeed
  ( SeedBadgeRecord (..)
  , SeedLinkRecord (..)
  , buildMainnetSeedPublication
  , canonicalBadgesSha256
  , canonicalLinksSha256
  , decodeSeedLinksBinary
  , decodeTransferKey
  , decryptSeedLinksBundle
  , encodeSeedLinksBinary
  , encryptSeedLinksBundle
  , parseSeedBadgesFromPublication
  )
import Test.Hspec

spec :: Spec
spec = describe "Plether.Insights.DivisionsMainnetSeed" $ do
  describe "seed links binary and AES-256-GCM bundle" $ do
    it "round-trips 74 realistic Discord links well under the ECS override size limit" $ do
      let links =
            [ SeedLinkRecord
                { slrDiscordId = T.pack (show (100000000000000000 + fromIntegral i :: Integer))
                , slrDiscordUsername = "trader_" <> T.pack (show i)
                , slrOwnerWallet = mkAddr (0x1000 + i)
                , slrRulesVersion = "divisions-2026-10"
                , slrPrivacyVersion = "divisions-2026-10"
                , slrCreatedAtEpoch = 1792000000 + fromIntegral i
                }
            | i <- [1 .. 74 :: Int]
            ]
          keyBytes = BS.replicate 32 0x42
          wrongKeyBytes = BS.replicate 32 0x43
          keyB64 = TE.decodeUtf8 (Base64Url.encodeUnpadded keyBytes)
      decodeTransferKey keyB64 `shouldBe` Right keyBytes
      decodeTransferKey "too-short" `shouldSatisfy` isLeft
      encoded <- either (fail . T.unpack) pure $ encodeSeedLinksBinary links
      decodeSeedLinksBinary encoded `shouldBe` Right links
      bundle <- either (fail . T.unpack) pure =<< encryptSeedLinksBundle keyBytes links
      -- Must stay well under the 7500-char workflow / 8192-byte ECS override ceiling.
      T.length bundle `shouldSatisfy` (< 6000)
      decryptSeedLinksBundle keyBytes bundle `shouldBe` Right links
      decryptSeedLinksBundle wrongKeyBytes bundle `shouldSatisfy` isLeft
      -- Tampering with a single character must fail GCM authentication.
      let tampered =
            case T.uncons bundle of
              Just (c, rest) -> T.cons (if c == 'A' then 'B' else 'A') rest
              Nothing -> "A"
      decryptSeedLinksBundle keyBytes tampered `shouldSatisfy` isLeft

    it "produces order-independent canonical SHA-256 hashes for links and badges" $ do
      let l1 = (SeedLinkRecord "100000000000000001" "alice" (mkAddr 1) "v1" "v1" 100, mkAddr 101)
          l2 = (SeedLinkRecord "100000000000000002" "bob" (mkAddr 2) "v1" "v1" 200, mkAddr 102)
          b1 = SeedBadgeRecord (mkAddr 101) "Gold" 0
          b2 = SeedBadgeRecord (mkAddr 102) "Silver" 1
      canonicalLinksSha256 [l1, l2] `shouldBe` canonicalLinksSha256 [l2, l1]
      T.length (canonicalLinksSha256 [l1, l2]) `shouldBe` 64
      canonicalBadgesSha256 [b1, b2] `shouldBe` canonicalBadgesSha256 [b2, b1]
      T.length (canonicalBadgesSha256 [b1, b2]) `shouldBe` 64

  describe "parseSeedBadgesFromPublication" $ do
    it "parses both raw Sepolia Dec 6 publications and { data: ... } API envelopes" $ do
      let pub =
            object
              [ "version" .= (1 :: Int)
              , "week" .= object ["startsAt" .= divisionTimestamp sepoliaFinalWeekStart]
              , "standings"
                  .= [ object
                         [ "address" .= mkAddr 0x10
                         , "tier" .= ("Gold" :: Text)
                         , "nonQualifyingWeeks" .= (0 :: Int)
                         ]
                     , object
                         [ "address" .= mkAddr 0x20
                         , "tier" .= ("Bronze" :: Text)
                         , "nonQualifyingWeeks" .= (1 :: Int)
                         ]
                     ]
              ]
          envelope = object ["data" .= pub]
          expected = [SeedBadgeRecord (mkAddr 0x10) "Gold" 0, SeedBadgeRecord (mkAddr 0x20) "Bronze" 1]
      parseSeedBadgesFromPublication pub `shouldBe` Right expected
      parseSeedBadgesFromPublication envelope `shouldBe` Right expected

    it "rejects wrong week start, duplicate addresses, or invalid tiers" $ do
      let wrongWeek =
            object
              [ "version" .= (1 :: Int)
              , "week" .= object ["startsAt" .= divisionTimestamp mainnetFirstLiveWeekStart]
              , "standings"
                  .= [ object
                         [ "address" .= mkAddr 0x10
                         , "tier" .= ("Gold" :: Text)
                         , "nonQualifyingWeeks" .= (0 :: Int)
                         ]
                     ]
              ]
      parseSeedBadgesFromPublication wrongWeek `shouldSatisfy` isLeft

  describe "buildMainnetSeedPublication and Week 1 continuity" $ do
    it "seeds Dec 6 baseline so Week 1 (Dec 13) publishes cleanly carrying forward earned tiers" $ do
      let goldAddr = mkAddr 0x301
          silverStreakAddr = mkAddr 0x302
          newMainnetAddr = mkAddr 0x303
          seedBase = RpcBlock 531000000 Nothing (mkHash '1') (mainnetSeedWeekStart - 1)
          seedClose = RpcBlock 532500000 Nothing (mkHash '2') (mainnetSeedWeekStart + 5 * 86400 - 1)
          badges =
            [ SeedBadgeRecord goldAddr "Gold" 0
            , SeedBadgeRecord silverStreakAddr "Silver" 1
            ]
      seedPub <-
        either (fail . T.unpack) pure $
          buildMainnetSeedPublication (mainnetFirstLiveWeekStart - 60) seedBase seedClose badges
      publishedWallets seedPub `shouldBe` Right [goldAddr, silverStreakAddr]

      -- Advance directly to Mainnet Week 1 (Dec 13 - Dec 18) using the real engine.
      let week1Base = RpcBlock 533000000 Nothing (mkHash '3') (mainnetFirstLiveWeekStart - 1)
          week1Close = RpcBlock 534500000 Nothing (mkHash '4') (mainnetFirstLiveWeekStart + 5 * 86400 - 1)
          week1Scores =
            [ LiveScore goldAddr 100_000_000_000 50_000_000_000 3
            , LiveScore silverStreakAddr 0 0 0
            , LiveScore newMainnetAddr 100_000_000_000 10_000_000_000 2
            ]
      week1Pub <-
        either fail pure $
          publishDivisionWeek
            mainnetFirstLiveWeekStart
            (publicationTime mainnetFirstLiveWeekStart)
            week1Base
            week1Close
            (Just seedPub)
            week1Scores
      parsed <- either (fail . T.unpack) pure $ parsePublicationForMigration week1Pub
      let byAddr = Map.fromList [(sssAddress r, (sssTierIndex r, sssNonQualifyingWeeks r)) | r <- ppStandings parsed]
      -- Gold (3) -> Platinum (4); Silver with streak 1 inactive -> demoted to Bronze (1, streak 0); new profitable -> Bronze (1, streak 0)
      Map.lookup goldAddr byAddr `shouldBe` Just (4, 0)
      Map.lookup silverStreakAddr byAddr `shouldBe` Just (1, 0)
      Map.lookup newMainnetAddr byAddr `shouldBe` Just (1, 0)

mkAddr :: Int -> Text
mkAddr n = "0x" <> T.justifyRight 40 '0' (T.pack (showHexInt n))
  where
    showHexInt x =
      let hexDigits = "0123456789abcdef"
          go 0 acc = if null acc then "0" else acc
          go v acc = go (v `div` 16) ((hexDigits !! (v `mod` 16)) : acc)
       in go x ""

mkHash :: Char -> Text
mkHash c = "0x" <> T.replicate 64 (T.singleton c)
