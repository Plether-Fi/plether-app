module Plether.Insights.DivisionsKernelMigrationSpec (spec) where

import Data.Aeson (Value, object, (.=))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base16 as Base16
import Data.Either (isLeft)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Plether.AA.Kernel (KernelProfile (..), kernelEntryPoint, kernelFactoryArgs, kernelGetAddressCalldata)
import Plether.Ethereum.Abi (encodeAddress)
import Plether.Ethereum.Rpc (RpcBlock (..))
import Plether.Insights.Divisions
  ( LiveScore (..)
  , divisionTimestamp
  , publishDivisionWeek
  , publicationTime
  , publishedWallets
  )
import Plether.Insights.DivisionsKernelMigration
  ( DivisionLinkRow (..)
  , LinkMigrationUpdate (..)
  , ParsedPublication (..)
  , StoredStandingScore (..)
  , decodeStrictAddressWord
  , mergePriorTierState
  , migratePublicationPrior
  , nov22WeekStart
  , nov29WeekStart
  , parsePublicationForMigration
  , planLinkMigrations
  , recomputeMigratedPublication
  , simpleAccountGetAddressCalldata
  , simpleAccountOwnerCalldata
  )
import Test.Hspec

spec :: Spec
spec = describe "Plether.Insights.DivisionsKernelMigration" $ do
  describe "ABI helpers" $ do
    it "encodes SimpleAccount owner() and getAddress(owner, 0) selectors canonically" $ do
      hexBytes simpleAccountOwnerCalldata `shouldBe` "0x8da5cb5b"
      let owner = mkAddr 0x11
      T.take 10 (hexBytes (simpleAccountGetAddressCalldata owner)) `shouldBe` "0x8cb84e18"
      BS.length (simpleAccountGetAddressCalldata owner) `shouldBe` 68

    it "decodes strict 32-byte zero-padded addresses and rejects zero or dirty words" $ do
      let addr = mkAddr 0x42
      decodeStrictAddressWord (encodeAddress addr) `shouldBe` Just addr
      decodeStrictAddressWord (BS.replicate 32 0) `shouldBe` Nothing
      decodeStrictAddressWord (BS.singleton 1 <> BS.drop 1 (encodeAddress addr)) `shouldBe` Nothing
      decodeStrictAddressWord (BS.replicate 20 1) `shouldBe` Nothing

    it "derives KernelFactory.getAddress calldata matching kernelFactoryArgs payload" $ do
      let profile =
            KernelProfile
              "kernel-sepolia-direct-v1"
              421614
              kernelEntryPoint
              (mkHash '1')
              (mkAddr 0xf1)
              (mkHash '2')
              (mkAddr 0xf2)
              (mkHash '3')
              (mkAddr 0xf3)
              (mkHash '4')
              (mkHash '5')
          owner = mkAddr 0x12
      case (kernelFactoryArgs profile owner, kernelGetAddressCalldata profile owner) of
        (Right deployHex, Right getAddrBytes) -> do
          BS.length getAddrBytes `shouldBe` 356
          -- Drop 4-byte selector; parameter encoding must be identical.
          T.drop 10 (hexBytes getAddrBytes) `shouldBe` T.drop 10 deployHex
        (errA, errB) ->
          expectationFailure $ "Expected valid Kernel factory encoding: " <> show (errA, errB)

  describe "planLinkMigrations" $ do
    it "migrates SimpleAccount links to Kernel v4, backfills legacy on Kernel links, and skips complete rows" $ do
      let ownerA = mkAddr 0x101
          simpleA = mkAddr 0x201
          kernelA = mkAddr 0x301
          ownerB = mkAddr 0x102
          simpleB = mkAddr 0x202
          kernelB = mkAddr 0x302
          ownerC = mkAddr 0x103
          simpleC = mkAddr 0x203
          kernelC = mkAddr 0x303
          rows =
            [ DivisionLinkRow "100000000000000001" ownerA simpleA Nothing
            , DivisionLinkRow "100000000000000002" ownerB kernelB Nothing
            , DivisionLinkRow "100000000000000003" ownerC kernelC (Just simpleC)
            ]
          derived =
            Map.fromList
              [ (ownerA, (simpleA, kernelA))
              , (ownerB, (simpleB, kernelB))
              , (ownerC, (simpleC, kernelC))
              ]
      planLinkMigrations rows derived
        `shouldBe` Right
          [ LinkMigrationUpdate "100000000000000001" ownerA simpleA kernelA simpleA True
          , LinkMigrationUpdate "100000000000000002" ownerB kernelB kernelB simpleB False
          ]

    it "fails closed when a stored trading_account or legacy_trading_account disagrees with on-chain derivation" $ do
      let ownerA = mkAddr 0x101
          simpleA = mkAddr 0x201
          kernelA = mkAddr 0x301
          rogue = mkAddr 0x999
          derived = Map.singleton ownerA (simpleA, kernelA)
      planLinkMigrations [DivisionLinkRow "100000000000000001" ownerA rogue Nothing] derived
        `shouldSatisfy` isLeft
      planLinkMigrations [DivisionLinkRow "100000000000000001" ownerA kernelA (Just rogue)] derived
        `shouldSatisfy` isLeft

    it "fails closed when derived Kernel and SimpleAccount sets collide" $ do
      let ownerA = mkAddr 0x101
          ownerB = mkAddr 0x102
          shared = mkAddr 0x555
          derived = Map.fromList [(ownerA, (mkAddr 0x201, shared)), (ownerB, (shared, mkAddr 0x302))]
          rows =
            [ DivisionLinkRow "100000000000000001" ownerA (mkAddr 0x201) Nothing
            , DivisionLinkRow "100000000000000002" ownerB shared Nothing
            ]
      planLinkMigrations rows derived `shouldSatisfy` isLeft

  describe "mergePriorTierState and migratePublicationPrior" $ do
    it "preserves the higher tier and lower non-qualifying streak when merging canary accounts" $ do
      mergePriorTierState (3, 1) (0, 0) `shouldBe` (3, 1)
      mergePriorTierState (0, 1) (3, 0) `shouldBe` (3, 0)
      mergePriorTierState (0, 1) (0, 0) `shouldBe` (0, 0)
      mergePriorTierState (2, 0) (2, 1) `shouldBe` (2, 0)

    it "remaps SimpleAccounts to Kernel v4 and merges dual-present canary traders" $ do
      let simpleGold = mkAddr 0x201
          kernelGold = mkAddr 0x301
          simpleCanary = mkAddr 0x202
          kernelCanary = mkAddr 0x302
          eoaTrader = mkAddr 0x401
          week7 =
            mkSyntheticWeek7
              [ (simpleGold, "Gold", 0)
              , (simpleCanary, "Silver", 0)
              , (kernelCanary, "Iron", 1)
              , (eoaTrader, "Bronze", 1)
              ]
          mapping =
            Map.fromList
              [ (simpleGold, kernelGold)
              , (simpleCanary, kernelCanary)
              ]
      case migratePublicationPrior mapping week7 of
        Left err -> expectationFailure (T.unpack err)
        Right (migrated, mergedCount) -> do
          mergedCount `shouldBe` 1
          publishedWallets migrated `shouldBe` Right [kernelGold, kernelCanary, eoaTrader]

  describe "recomputeMigratedPublication" $ do
    it "restores earned tiers/streaks for returning Kernel v4 traders and prevents false demotions" $ do
      let simpleGoldTop = mkAddr 0x201
          kernelGoldTop = mkAddr 0x301
          simpleGoldStreak1 = mkAddr 0x202
          kernelGoldStreak1 = mkAddr 0x302
          simpleInactive = mkAddr 0x203
          kernelInactive = mkAddr 0x303
          brandNewKernel = mkAddr 0x304
          week7 =
            mkSyntheticWeek7
              [ (simpleGoldTop, "Gold", 0)      -- qualifies rank #1 -> promotes Gold -> Platinum!
              , (simpleGoldStreak1, "Gold", 1)  -- qualifies rank #2 -> holds Gold, streak 1 -> 0!
              , (simpleInactive, "Silver", 1)   -- inactive in Week 8 -> demotes Silver -> Bronze on Kernel addr
              ]
          mapping =
            Map.fromList
              [ (simpleGoldTop, kernelGoldTop)
              , (simpleGoldStreak1, kernelGoldStreak1)
              , (simpleInactive, kernelInactive)
              ]
          base8 = RpcBlock 333300000 Nothing (mkHash 'a') (nov29WeekStart - 1)
          close8 = RpcBlock 335043441 Nothing (mkHash 'b') (nov29WeekStart + 5 * 86400 - 1)
          -- Broken original Week 8: old SimpleAccounts sat inactive (0,0,0) while
          -- Kernel v4 accounts started from Iron.
          origScores8 =
            [ LiveScore simpleGoldTop 0 0 0
            , LiveScore simpleGoldStreak1 0 0 0
            , LiveScore simpleInactive 0 0 0
            , LiveScore kernelGoldTop 100_000_000_000 50_000_000_000 3
            , LiveScore kernelGoldStreak1 100_000_000_000 10_000_000_000 2
            , LiveScore brandNewKernel 100_000_000_000 (-5_000_000_000) 2
            ]
      origWeek8 <-
        either fail pure $
          publishDivisionWeek nov29WeekStart (publicationTime nov29WeekStart) base8 close8 (Just week7) origScores8
      (migratedPrior, mergedCnt) <-
        either (fail . T.unpack) pure $ migratePublicationPrior mapping week7
      mergedCnt `shouldBe` 0
      (correctedWeek8, activeCount, activeTierChanges) <-
        either (fail . T.unpack) pure $
          recomputeMigratedPublication mapping migratedPrior origWeek8 base8 close8
      activeCount `shouldBe` 3
      -- Both returning Gold traders changed from Bronze (broken) to Platinum / Gold.
      activeTierChanges `shouldBe` 2
      parsed <- either (fail . T.unpack) pure $ parsePublicationForMigration correctedWeek8
      let byAddr = Map.fromList [(sssAddress r, (sssTierIndex r, sssNonQualifyingWeeks r)) | r <- ppStandings parsed]
      -- Platinum = 4, Gold = 3, Bronze = 1, Iron = 0
      Map.lookup kernelGoldTop byAddr `shouldBe` Just (4, 0)
      Map.lookup kernelGoldStreak1 byAddr `shouldBe` Just (3, 0)
      Map.lookup kernelInactive byAddr `shouldBe` Just (1, 0)
      Map.lookup brandNewKernel byAddr `shouldBe` Just (0, 1)
      -- Retired SimpleAccount ghost rows are gone.
      Map.member simpleGoldTop byAddr `shouldBe` False
      Map.member simpleGoldStreak1 byAddr `shouldBe` False
      Map.member simpleInactive byAddr `shouldBe` False

    it "fails closed if a retired SimpleAccount had non-zero activity in Week 8" $ do
      let simpleA = mkAddr 0x201
          kernelA = mkAddr 0x301
          week7 = mkSyntheticWeek7 [(simpleA, "Bronze", 0)]
          mapping = Map.singleton simpleA kernelA
          base8 = RpcBlock 333300000 Nothing (mkHash 'a') (nov29WeekStart - 1)
          close8 = RpcBlock 335043441 Nothing (mkHash 'b') (nov29WeekStart + 5 * 86400 - 1)
          origScores8 = [LiveScore simpleA 100_000_000 5_000_000 2]
      origWeek8 <-
        either fail pure $
          publishDivisionWeek nov29WeekStart (publicationTime nov29WeekStart) base8 close8 (Just week7) origScores8
      (migratedPrior, _) <-
        either (fail . T.unpack) pure $ migratePublicationPrior mapping week7
      recomputeMigratedPublication mapping migratedPrior origWeek8 base8 close8 `shouldSatisfy` isLeft

    it "fails closed if verified boundary block hashes do not match stored Week 8 publication" $ do
      let simpleA = mkAddr 0x201
          kernelA = mkAddr 0x301
          week7 = mkSyntheticWeek7 [(simpleA, "Bronze", 0)]
          mapping = Map.singleton simpleA kernelA
          base8 = RpcBlock 333300000 Nothing (mkHash 'a') (nov29WeekStart - 1)
          close8 = RpcBlock 335043441 Nothing (mkHash 'b') (nov29WeekStart + 5 * 86400 - 1)
          wrongClose = close8 { rpcBlockHash = mkHash 'f' }
          origScores8 = [LiveScore simpleA 0 0 0, LiveScore kernelA 100_000_000 5_000_000 2]
      origWeek8 <-
        either fail pure $
          publishDivisionWeek nov29WeekStart (publicationTime nov29WeekStart) base8 close8 (Just week7) origScores8
      (migratedPrior, _) <-
        either (fail . T.unpack) pure $ migratePublicationPrior mapping week7
      recomputeMigratedPublication mapping migratedPrior origWeek8 base8 wrongClose `shouldSatisfy` isLeft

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

hexBytes :: BS.ByteString -> Text
hexBytes = ("0x" <>) . TE.decodeUtf8 . Base16.encode

mkSyntheticWeek7 :: [(Text, Text, Int)] -> Value
mkSyntheticWeek7 rows =
  object
    [ "version" .= (1 :: Int)
    , "source"
        .= object
          [ "baselineBlock" .= object ["number" .= ("331000000" :: Text), "hash" .= mkHash '1']
          , "closingBlock" .= object ["number" .= ("333240561" :: Text), "hash" .= mkHash '2']
          ]
    , "week"
        .= object
          [ "startsAt" .= divisionTimestamp nov22WeekStart
          , "closesAt" .= divisionTimestamp (nov22WeekStart + 5 * 86400)
          , "publishesAt" .= divisionTimestamp (publicationTime nov22WeekStart)
          ]
    , "publishedAt" .= divisionTimestamp (publicationTime nov22WeekStart)
    , "standings"
        .= [ object
              [ "address" .= addr
              , "displayName" .= (Nothing :: Maybe Text)
              , "tier" .= tier
              , "previousTier" .= tier
              , "nonQualifyingWeeks" .= streak
              , "weeklyPnlAssets" .= ("0" :: Text)
              , "adjustedEquityAssets" .= ("100000000000" :: Text)
              , "activeDays" .= (0 :: Int)
              , "qualifying" .= False
              , "rank" .= (Nothing :: Maybe Int)
              , "movement" .= ("unchanged" :: Text)
              ]
           | (addr, tier, streak) <- rows
           ]
    , "announcement"
        .= object
          [ "tradersOfTheWeek" .= ([] :: [Text])
          , "promotions" .= ([] :: [Value])
          , "diamondRoster" .= ([] :: [Text])
          ]
    ]
