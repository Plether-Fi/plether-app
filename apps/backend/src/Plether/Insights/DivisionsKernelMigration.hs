-- Audited one-time migration from retired SimpleAccount (EntryPoint v0.8)
-- trading accounts to Kernel v4 UUPS (EntryPoint v0.9) trading accounts for
-- Plether Divisions links and weekly badge continuity.
module Plether.Insights.DivisionsKernelMigration
  ( kernelMigrationId
  , nov22WeekStart
  , nov29WeekStart
  , dec6WeekStart
  , v21OrderRouter
  , v22OrderRouter
  , legacySimpleAccountFactory
  , legacySimpleAccountFactoryCodeHash
  , LegacySimpleAccountPins (..)
  , sepoliaLegacySimpleAccountPins
  , DivisionLinkRow (..)
  , LinkMigrationUpdate (..)
  , MigrationExecutionMode (..)
  , KernelMigrationSummary (..)
  , ParsedPublication (..)
  , StoredStandingScore (..)
  , simpleAccountOwnerCalldata
  , simpleAccountGetAddressCalldata
  , decodeStrictAddressWord
  , planLinkMigrations
  , mergePriorTierState
  , migratePublicationPrior
  , parsePublicationForMigration
  , recomputeMigratedPublication
  , attestLegacySimpleAccountFactoryAtBlock
  , deriveLegacyAndKernelForOwners
  , resolveLegacySimpleAccounts
  , runDivisionsKernelV4Migration
  , runDivisionsKernelV4MigrationWithPins
  ) where

import Control.Concurrent (threadDelay)
import Control.Monad (forM, forM_, unless, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT, throwE)
import Data.Aeson (Value (..), eitherDecodeStrict', encode, object, toJSON, withObject, (.:), (.=))
import Data.Aeson.Types (Parser, parseEither)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base16 as Base16
import qualified Data.ByteString.Lazy as LBS
import Data.Char (isHexDigit)
import Data.List (foldl')
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (UTCTime, defaultTimeLocale, parseTimeM)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Database.PostgreSQL.Simple (Connection, Only (..), execute, query, query_, withTransaction)
import Plether.AA.Kernel (KernelProfile (..), attestKernelStackAtBlock, kernelGetAddressCalldata)
import Plether.AA.Paymaster (canonicalQuantity)
import Plether.Database (DbPool, withDb)
import Plether.Ethereum.Abi (decodeAddress, encodeAddress, encodeCall, encodeUint256, keccak256, selector)
import Plether.Ethereum.Client (EthClient, rpcCall)
import qualified Plether.Ethereum.Multicall as Multicall
import Plether.Ethereum.Rpc (RpcBlock (..), ethGetBlockByNumber, ethLatestBlock, ethSafeBlock)
import Plether.Handlers.DivisionsRegistration (ensureDivisionsSchema)
import Plether.Insights.Divisions
  ( DivisionRelease (..)
  , LiveScore (..)
  , divisionReleaseForWeek
  , publishDivisionWeek
  , publishedWallets
  )
import Plether.Insights.DivisionsLive (ensureDivisionsLiveSchemaForChain)
import Text.Read (readMaybe)

kernelMigrationId :: Text
kernelMigrationId = "kernel-v4-migration-v1"

nov22WeekStart, nov29WeekStart, dec6WeekStart :: Integer
nov22WeekStart = 1795381200 -- Sunday 2026-11-22 21:00 UTC (last SimpleAccount week, v2.0.0)
nov29WeekStart = 1795986000 -- Sunday 2026-11-29 21:00 UTC (first Kernel v4 week, v2.1.0)
dec6WeekStart = 1796590800  -- Sunday 2026-12-06 21:00 UTC (reassigned to v2.2.0)

v21OrderRouter, v22OrderRouter :: Text
v21OrderRouter = "0xb4c7548ba764e22107964637e31558af724c1c3e"
v22OrderRouter = "0x3c1fd71b95edc38263d4ff6e592d35ac4a93f8df"

-- Retired Arbitrum Sepolia SimpleAccountFactory (EntryPoint v0.8) attested in
-- config/perps/evidence/v2.0.0/aa-activation.json and v2.1.0/aa-activation.json.
legacySimpleAccountFactory :: Text
legacySimpleAccountFactory = "0x13e9ed32155810fdbd067d4522c492d6f68e5944"

legacySimpleAccountFactoryCodeHash :: Text
legacySimpleAccountFactoryCodeHash = "0xa2e635152a61e180383c7afc045620b7461ef6f43ba27d592262513106b991b7"

data LegacySimpleAccountPins = LegacySimpleAccountPins
  { lsapFactory :: Text
  , lsapFactoryCodeHash :: Text
  }
  deriving stock (Eq, Show)

sepoliaLegacySimpleAccountPins :: LegacySimpleAccountPins
sepoliaLegacySimpleAccountPins =
  LegacySimpleAccountPins
    { lsapFactory = legacySimpleAccountFactory
    , lsapFactoryCodeHash = legacySimpleAccountFactoryCodeHash
    }

zeroAddress :: Text
zeroAddress = "0x0000000000000000000000000000000000000000"

divisionTiers :: [Text]
divisionTiers = ["Iron", "Bronze", "Silver", "Gold", "Platinum", "Diamond"]

data DivisionLinkRow = DivisionLinkRow
  { dlrDiscordId :: Text
  , dlrOwnerWallet :: Text
  , dlrTradingAccount :: Text
  , dlrLegacyTradingAccount :: Maybe Text
  }
  deriving stock (Eq, Show)

data LinkMigrationUpdate = LinkMigrationUpdate
  { lmuDiscordId :: Text
  , lmuOwnerWallet :: Text
  , lmuCurrentTradingAccount :: Text
  , lmuTargetTradingAccount :: Text
  , lmuTargetLegacyAccount :: Text
  , lmuMigratedTradingAccount :: Bool
  }
  deriving stock (Eq, Show)

data MigrationExecutionMode
  = MigrationPreflight
  | MigrationApply Int Int Text
  deriving stock (Eq, Show)

data KernelMigrationSummary = KernelMigrationSummary
  { kmsBlockNumber :: Integer
  , kmsTotalLinks :: Int
  , kmsLinksToMigrate :: Int
  , kmsLinksLegacyBackfill :: Int
  , kmsLinksAlreadyKernel :: Int
  , kmsPriorWeekWallets :: Int
  , kmsSimpleAccountsMapped :: Int
  , kmsCanaryMerged :: Int
  , kmsUnmappedPriorWallets :: Int
  , kmsWeek8AlreadyCorrected :: Bool
  , kmsWeek8Republished :: Bool
  , kmsWeek8ActiveCount :: Int
  , kmsWeek8ActiveTierChanges :: Int
  , kmsWeek9Present :: Bool
  , kmsWeek9AlreadyCorrected :: Bool
  , kmsWeek9Republished :: Bool
  , kmsWeek9ActiveTierChanges :: Int
  , kmsDec6ReassignedToV22 :: Bool
  }
  deriving stock (Eq, Show)

data StoredStandingScore = StoredStandingScore
  { sssAddress :: Text
  , sssTierIndex :: Int
  , sssNonQualifyingWeeks :: Int
  , sssAdjustedEquity :: Integer
  , sssWeeklyPnl :: Integer
  , sssActiveDays :: Int
  , sssRanked :: Bool
  }
  deriving stock (Eq, Show)

data ParsedPublication = ParsedPublication
  { ppWeekStart :: Integer
  , ppPublishedAt :: Integer
  , ppBaselineNumber :: Integer
  , ppBaselineHash :: Text
  , ppClosingNumber :: Integer
  , ppClosingHash :: Text
  , ppStandings :: [StoredStandingScore]
  }
  deriving stock (Eq, Show)

simpleAccountOwnerCalldata :: ByteString
simpleAccountOwnerCalldata = selector "owner()"

simpleAccountGetAddressCalldata :: Text -> ByteString
simpleAccountGetAddressCalldata owner =
  encodeCall "getAddress(address,uint256)" [encodeAddress owner, encodeUint256 0]

isCanonicalAddress :: Text -> Bool
isCanonicalAddress value =
  T.length value == 42
    && T.take 2 value == "0x"
    && T.all isHexDigit (T.drop 2 value)
    && T.toLower value == value
    && value /= zeroAddress

decodeStrictAddressWord :: ByteString -> Maybe Text
decodeStrictAddressWord bytes
  | BS.length bytes == 32 && BS.all (== 0) (BS.take 12 bytes) =
      let addr = T.toLower (decodeAddress bytes)
       in if isCanonicalAddress addr then Just addr else Nothing
  | otherwise = Nothing

-- | Plan deterministic updates for every row in insights_divisions_links.
-- Each row's owner_wallet maps to (expectedSimple, expectedKernel).
-- Rows still storing expectedSimple migrate to (trading_account = expectedKernel,
-- legacy_trading_account = expectedSimple). Rows already storing expectedKernel
-- keep their trading_account and backfill legacy_trading_account = expectedSimple
-- if missing. Any unexpected or colliding address fails closed.
planLinkMigrations
  :: [DivisionLinkRow]
  -> Map.Map Text (Text, Text)
  -> Either Text [LinkMigrationUpdate]
planLinkMigrations rows derivedByOwner = do
  planned <- traverse planRow rows
  let allTargets = map (\(k, _, _) -> k) planned
      allLegacies = map (\(_, s, _) -> s) planned
      targetSet = Set.fromList allTargets
      legacySet = Set.fromList allLegacies
  unless (Set.size targetSet == length allTargets) $
    Left "Derived Kernel v4 trading accounts for Discord links are not unique"
  unless (Set.size legacySet == length allLegacies) $
    Left "Derived legacy SimpleAccount addresses for Discord links are not unique"
  unless (Set.null (Set.intersection targetSet legacySet)) $
    Left "Derived Kernel v4 and legacy SimpleAccount address sets overlap"
  pure [upd | (_, _, Just upd) <- planned]
  where
    planRow DivisionLinkRow {..} = do
      let owner = T.toLower dlrOwnerWallet
          current = T.toLower dlrTradingAccount
      unless (isCanonicalAddress owner && isCanonicalAddress current) $
        Left "insights_divisions_links contains a non-canonical wallet address"
      (expectedSimple, expectedKernel) <-
        maybe
          (Left "Missing on-chain derivation for a registered Discord link owner")
          Right
          (Map.lookup owner derivedByOwner)
      unless
        ( isCanonicalAddress expectedSimple
            && isCanonicalAddress expectedKernel
            && expectedSimple /= owner
            && expectedKernel /= owner
            && expectedSimple /= expectedKernel
        )
        $ Left "Derived SimpleAccount or Kernel v4 address is invalid"
      case dlrLegacyTradingAccount of
        Just existingLegacy
          | T.toLower existingLegacy /= expectedSimple ->
              Left "Existing legacy_trading_account does not match derived SimpleAccount"
        _ -> Right ()
      if current == expectedSimple
        then
          pure
            ( expectedKernel
            , expectedSimple
            , Just
                LinkMigrationUpdate
                  { lmuDiscordId = dlrDiscordId
                  , lmuOwnerWallet = owner
                  , lmuCurrentTradingAccount = current
                  , lmuTargetTradingAccount = expectedKernel
                  , lmuTargetLegacyAccount = expectedSimple
                  , lmuMigratedTradingAccount = True
                  }
            )
        else
          if current == expectedKernel
            then
              case dlrLegacyTradingAccount of
                Just _ -> pure (expectedKernel, expectedSimple, Nothing)
                Nothing ->
                  pure
                    ( expectedKernel
                    , expectedSimple
                    , Just
                        LinkMigrationUpdate
                          { lmuDiscordId = dlrDiscordId
                          , lmuOwnerWallet = owner
                          , lmuCurrentTradingAccount = current
                          , lmuTargetTradingAccount = expectedKernel
                          , lmuTargetLegacyAccount = expectedSimple
                          , lmuMigratedTradingAccount = False
                          }
                    )
            else
              Left "Registered trading_account matches neither legacy SimpleAccount nor Kernel v4"

-- | Never penalize a canary trader who appeared under both SimpleAccount and
-- Kernel v4 during the transition week: preserve the higher tier, and on an
-- equal tier preserve the smaller non-qualifying streak.
mergePriorTierState :: (Int, Int) -> (Int, Int) -> (Int, Int)
mergePriorTierState (tierA, streakA) (tierB, streakB)
  | tierA > tierB = (tierA, streakA)
  | tierB > tierA = (tierB, streakB)
  | otherwise = (tierA, min streakA streakB)

validateAccountMap :: Map.Map Text Text -> Either Text ()
validateAccountMap mapping = do
  forM_ (Map.toList mapping) $ \(legacyAddr, kernelAddr) ->
    unless (isCanonicalAddress legacyAddr && isCanonicalAddress kernelAddr && legacyAddr /= kernelAddr) $
      Left "Invalid SimpleAccount -> Kernel v4 address mapping"
  let keysSet = Map.keysSet mapping
      valsList = Map.elems mapping
      valsSet = Set.fromList valsList
  unless (Set.size valsSet == length valsList) $
    Left "Two distinct SimpleAccount addresses mapped to the same Kernel v4 address"
  unless (Set.null (Set.intersection keysSet valsSet)) $
    Left "SimpleAccount -> Kernel v4 mapping domain and codomain overlap"

parsePublicationForMigration :: Value -> Either Text ParsedPublication
parsePublicationForMigration value =
  either (Left . T.pack) Right $ parseEither parsePub value
  where
    parsePub :: Value -> Parser ParsedPublication
    parsePub = withObject "publication" $ \o -> do
      version <- o .: "version"
      unless (version == (1 :: Int)) $ fail "Invalid publication version"
      weekObj <- o .: "week"
      startsAtText <- withObject "week" (.: "startsAt") weekObj
      weekStart <- parseIsoSeconds "week.startsAt" startsAtText
      publishedAtText <- o .: "publishedAt"
      publishedAt <- parseIsoSeconds "publishedAt" publishedAtText
      sourceObj <- o .: "source"
      (baseNum, baseHash) <- withObject "source" (.: "baselineBlock") sourceObj >>= parseBlockRef "baselineBlock"
      (closeNum, closeHash) <- withObject "source" (.: "closingBlock") sourceObj >>= parseBlockRef "closingBlock"
      rows <- o .: "standings" >>= traverse parseStanding
      unless (Set.size (Set.fromList (map sssAddress rows)) == length rows) $
        fail "Duplicate standing address in publication"
      pure
        ParsedPublication
          { ppWeekStart = weekStart
          , ppPublishedAt = publishedAt
          , ppBaselineNumber = baseNum
          , ppBaselineHash = baseHash
          , ppClosingNumber = closeNum
          , ppClosingHash = closeHash
          , ppStandings = rows
          }

    parseIsoSeconds :: String -> String -> Parser Integer
    parseIsoSeconds label raw =
      maybe (fail $ "Invalid timestamp in " <> label) (pure . floor . utcTimeToPOSIXSeconds)
        (parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ" raw :: Maybe UTCTime)

    parseBlockRef :: String -> Value -> Parser (Integer, Text)
    parseBlockRef label = withObject label $ \b -> do
      numText <- b .: "number"
      num <- maybe (fail $ "Invalid block number in " <> label) pure (readMaybe numText)
      h <- b .: "hash"
      unless (T.length h == 66 && T.take 2 h == "0x" && T.all isHexDigit (T.drop 2 h)) $
        fail $ "Invalid block hash in " <> label
      pure (num, T.toLower h)

    parseStanding :: Value -> Parser StoredStandingScore
    parseStanding = withObject "standing" $ \r -> do
      addr <- r .: "address"
      unless (isCanonicalAddress addr) $ fail "Invalid standing address"
      tierText <- r .: "tier"
      tierIdx <- maybe (fail "Invalid standing tier") pure $ lookup tierText (zip divisionTiers [0 ..])
      streak <- r .: "nonQualifyingWeeks"
      unless (streak >= 0 && streak <= 1) $ fail "Invalid nonQualifyingWeeks"
      adjText <- r .: "adjustedEquityAssets"
      adj <- maybe (fail "Invalid adjustedEquityAssets") pure (readMaybe adjText)
      pnlText <- r .: "weeklyPnlAssets"
      pnl <- maybe (fail "Invalid weeklyPnlAssets") pure (readMaybe pnlText)
      activeDays <- r .: "activeDays"
      unless (activeDays >= 0 && activeDays <= 5) $ fail "Invalid activeDays"
      mRank <- r .: "rank" :: Parser (Maybe Int)
      pure
        StoredStandingScore
          { sssAddress = addr
          , sssTierIndex = tierIdx
          , sssNonQualifyingWeeks = streak
          , sssAdjustedEquity = adj
          , sssWeeklyPnl = pnl
          , sssActiveDays = activeDays
          , sssRanked = maybe False (const True) mRank
          }

-- | Produce a remapped synthetic prior publication from Week 7 (Nov 22) for
-- feeding into 'publishDivisionWeek' at the Week 8 (Nov 29) boundary.
-- Returns @(migratedPriorPublication, mergedCanaryCount)@.
migratePublicationPrior :: Map.Map Text Text -> Value -> Either Text (Value, Int)
migratePublicationPrior legacyToKernel week7Val = do
  validateAccountMap legacyToKernel
  parsed <- parsePublicationForMigration week7Val
  (remapped, mergedCount) <- foldl' step (Right (Map.empty, 0)) (ppStandings parsed)
  let standingRows =
        [ object
            [ "address" .= addr
            , "tier" .= (divisionTiers !! tierIdx)
            , "nonQualifyingWeeks" .= streak
            ]
        | (addr, (tierIdx, streak)) <- Map.toAscList remapped
        ]
      migratedVal = case week7Val of
        Object obj ->
          object
            [ "version" .= (1 :: Int)
            , "source" .= maybe Null id (lookupKey "source" obj)
            , "week" .= maybe Null id (lookupKey "week" obj)
            , "publishedAt" .= maybe Null id (lookupKey "publishedAt" obj)
            , "standings" .= standingRows
            ]
        _ -> Null
  -- Validate the constructed synthetic prior with the production parser.
  _ <- either (Left . T.pack) Right $ publishedWallets migratedVal
  pure (migratedVal, mergedCount)
  where
    step acc standing = do
      (m, merged) <- acc
      let target = Map.findWithDefault (sssAddress standing) (sssAddress standing) legacyToKernel
          state = (sssTierIndex standing, sssNonQualifyingWeeks standing)
      case Map.lookup target m of
        Nothing -> Right (Map.insert target state m, merged)
        Just existing -> Right (Map.insert target (mergePriorTierState existing state) m, merged + 1)

    lookupKey k = either (const Nothing) Just . parseEither (withObject "obj" (.: k)) . Object

-- | Recompute a post-Kernel publication (Week 8 Nov 29 or Week 9 Dec 6) using
-- the migrated prior publication and verified canonical boundary blocks.
-- Fails closed if any retired SimpleAccount had non-zero equity, P&L, or trades
-- in the recomputed week.
-- Returns @(correctedPublication, activeCount, activeTierChanges)@.
recomputeMigratedPublication
  :: Map.Map Text Text
  -> Value
  -> Value
  -> RpcBlock
  -> RpcBlock
  -> Either Text (Value, Int, Int)
recomputeMigratedPublication legacyToKernel migratedPriorPub originalWeekPub baseline closing = do
  validateAccountMap legacyToKernel
  orig <- parsePublicationForMigration originalWeekPub
  unless (rpcBlockNumber baseline == ppBaselineNumber orig && T.toLower (rpcBlockHash baseline) == ppBaselineHash orig) $
    Left "Verified baseline block does not match stored publication boundary"
  unless (rpcBlockNumber closing == ppClosingNumber orig && T.toLower (rpcBlockHash closing) == ppClosingHash orig) $
    Left "Verified closing block does not match stored publication boundary"
  -- Verify no retired SimpleAccount had live trading or equity on this release.
  forM_ (ppStandings orig) $ \row ->
    when (Map.member (sssAddress row) legacyToKernel) $
      unless (sssAdjustedEquity row == 0 && sssWeeklyPnl row == 0 && sssActiveDays row == 0 && not (sssRanked row)) $
        Left "A retired SimpleAccount had non-zero activity in the post-Kernel publication; refusing to drop activity"
  priorWallets <- either (Left . T.pack) Right $ publishedWallets migratedPriorPub
  let keptScores =
        Map.fromList
          [ ( sssAddress row
            , LiveScore (sssAddress row) (sssAdjustedEquity row) (sssWeeklyPnl row) (sssActiveDays row)
            )
          | row <- ppStandings orig
          , not (Map.member (sssAddress row) legacyToKernel)
          ]
      inactivePrior =
        Map.fromList
          [ (addr, LiveScore addr 0 0 0)
          | addr <- priorWallets
          , not (Map.member addr keptScores)
          ]
      allScores = Map.elems (Map.union keptScores inactivePrior)
  corrected <-
    either (Left . T.pack) Right $
      publishDivisionWeek
        (ppWeekStart orig)
        (ppPublishedAt orig)
        baseline
        closing
        (Just migratedPriorPub)
        allScores
  parsedCorrected <- parsePublicationForMigration corrected
  let origTierByAddr = Map.fromList [(sssAddress r, sssTierIndex r) | r <- ppStandings orig]
      activeCorrected = [r | r <- ppStandings parsedCorrected, sssActiveDays r > 0 || sssRanked r]
      activeTierChanges =
        length
          [ ()
          | r <- activeCorrected
          , Map.lookup (sssAddress r) origTierByAddr /= Just (sssTierIndex r)
          ]
  pure (corrected, length activeCorrected, activeTierChanges)

attestLegacySimpleAccountFactoryAtBlock :: LegacySimpleAccountPins -> EthClient -> Integer -> IO (Either Text ())
attestLegacySimpleAccountFactoryAtBlock LegacySimpleAccountPins {..} client blockNum = do
  res <-
    rpcCall
      client
      "eth_getCode"
      (toJSON [String lsapFactory, String (canonicalQuantity blockNum)])
  pure $ case res of
    Left err -> Left $ "Failed to read legacy SimpleAccountFactory bytecode: " <> T.pack (show err)
    Right (String raw) ->
      case stripHexBytes raw of
        Just bytes
          | not (BS.null bytes)
              && ("0x" <> TE.decodeUtf8 (Base16.encode (keccak256 bytes))) == T.toLower lsapFactoryCodeHash ->
              Right ()
        _ -> Left "Legacy SimpleAccountFactory runtime code hash does not match the attested Arbitrum Sepolia deployment"
    Right _ -> Left "Unexpected eth_getCode response for legacy SimpleAccountFactory"

-- | Derive (SimpleAccount, Kernel v4) for each unique owner EOA via batched Multicall3.
deriveLegacyAndKernelForOwners
  :: LegacySimpleAccountPins
  -> KernelProfile
  -> EthClient
  -> Integer
  -> Int
  -> [Text]
  -> IO (Either Text (Map.Map Text (Text, Text)))
deriveLegacyAndKernelForOwners LegacySimpleAccountPins {..} profile client blockNum ownersPerBatch rawOwners = runExceptT $ do
  let uniqueOwners = Set.toAscList $ Set.fromList $ map T.toLower rawOwners
  forM_ uniqueOwners $ \owner ->
    unless (isCanonicalAddress owner) $ throwE "Cannot derive trading accounts for non-canonical owner address"
  let batches = chunksOf (max 1 ownersPerBatch) uniqueOwners
  pairs <- forM batches $ \ownerBatch -> do
    calls <- fmap concat $ forM ownerBatch $ \owner -> do
      kernelCalldata <-
        ExceptT $
          pure $
            either (const $ Left "Failed to encode KernelFactory.getAddress calldata") Right $
              kernelGetAddressCalldata profile owner
      pure
        [ Multicall.Call lsapFactory False (simpleAccountGetAddressCalldata owner)
        , Multicall.Call (kpFactory profile) False kernelCalldata
        ]
    results <- ExceptT $ multicallWithRetry client calls blockNum
    unless (length results == 2 * length ownerBatch) $
      throwE "Multicall3 returned an unexpected number of factory derivation results"
    decodePairs ownerBatch results
  pure $ Map.fromList (concat pairs)
  where
    decodePairs [] [] = pure []
    decodePairs (owner : restOwners) (simpleRes : kernelRes : restRes) = do
      simpleAddr <-
        if Multicall.resultSuccess simpleRes
          then maybe (throwE "Invalid SimpleAccountFactory.getAddress response") pure (decodeStrictAddressWord (Multicall.resultData simpleRes))
          else throwE "SimpleAccountFactory.getAddress reverted"
      kernelAddr <-
        if Multicall.resultSuccess kernelRes
          then maybe (throwE "Invalid KernelFactory.getAddress response") pure (decodeStrictAddressWord (Multicall.resultData kernelRes))
          else throwE "KernelFactory.getAddress reverted"
      when (simpleAddr == owner || kernelAddr == owner || simpleAddr == kernelAddr) $
        throwE "Factory derivation returned an invalid colliding address"
      rest <- decodePairs restOwners restRes
      pure ((owner, (simpleAddr, kernelAddr)) : rest)
    decodePairs _ _ = throwE "Factory derivation multicall results were misaligned"

-- | Classify all Week 7 (Nov 22) addresses via batched Multicall3:
-- 1. Call owner() with allowFailure=True on each address.
-- 2. For every address returning a valid non-zero owner, verify via
--    SimpleAccountFactory.getAddress(owner, 0) == address and derive
--    KernelFactory.getAddress(deployArgs(owner, 0)).
-- 3. Cross-check against knownSimpleToKernel from insights_divisions_links.
-- Returns @(legacyToKernelMap, unmappedCount)@.
resolveLegacySimpleAccounts
  :: LegacySimpleAccountPins
  -> KernelProfile
  -> EthClient
  -> Integer
  -> Int
  -> [Text]
  -> Map.Map Text Text
  -> IO (Either Text (Map.Map Text Text, Int))
resolveLegacySimpleAccounts legacyPins profile client blockNum batchSize rawAddrs knownSimpleToKernel = runExceptT $ do
  let uniqueAddrs = Set.toAscList $ Set.fromList $ map T.toLower rawAddrs
  forM_ uniqueAddrs $ \addr ->
    unless (isCanonicalAddress addr) $ throwE "Week 7 publication contains a non-canonical address"
  let ownerBatches = chunksOf (max 1 batchSize) uniqueAddrs
  ownerCandidates <- fmap concat $ forM ownerBatches $ \addrBatch -> do
    let calls = map (\addr -> Multicall.Call addr True simpleAccountOwnerCalldata) addrBatch
    results <- ExceptT $ multicallWithRetry client calls blockNum
    unless (length results == length addrBatch) $
      throwE "Multicall3 returned an unexpected number of SimpleAccount.owner() results"
    pure
      [ (addr, owner)
      | (addr, res) <- zip addrBatch results
      , Multicall.resultSuccess res
      , Just owner <- [decodeStrictAddressWord (Multicall.resultData res)]
      ]
  derivedByOwner <-
    ExceptT $
      deriveLegacyAndKernelForOwners legacyPins profile client blockNum (max 1 (batchSize `div` 2)) (map snd ownerCandidates)
  let onchainVerified =
        Map.fromList
          [ (addr, kernelAddr)
          | (addr, owner) <- ownerCandidates
          , Just (expectedSimple, kernelAddr) <- [Map.lookup owner derivedByOwner]
          , expectedSimple == addr
          ]
  -- Cross-check against known Discord link derivations; fail closed on mismatch.
  forM_ (Map.toList knownSimpleToKernel) $ \(simpleAddr, kernelAddr) ->
    case Map.lookup simpleAddr onchainVerified of
      Just derivedKernel | derivedKernel /= kernelAddr ->
        throwE "On-chain SimpleAccount derivation disagrees with registered Discord link owner derivation"
      _ -> pure ()
  let knownInWeek7 = Map.filterWithKey (\k _ -> k `Set.member` Set.fromList uniqueAddrs) knownSimpleToKernel
      combined = Map.union onchainVerified knownInWeek7
  ExceptT $ pure $ validateAccountMap combined
  let unmappedCount = length [addr | addr <- uniqueAddrs, not (Map.member addr combined)]
  pure (combined, unmappedCount)

-- | Orchestrate preflight or transactional apply of the Divisions Kernel v4
-- migration on Arbitrum Sepolia (chain 421614).
runDivisionsKernelV4Migration
  :: DbPool
  -> EthClient
  -> KernelProfile
  -> Integer
  -> MigrationExecutionMode
  -> IO (Either Text KernelMigrationSummary)
runDivisionsKernelV4Migration = runDivisionsKernelV4MigrationWithPins sepoliaLegacySimpleAccountPins

runDivisionsKernelV4MigrationWithPins
  :: LegacySimpleAccountPins
  -> DbPool
  -> EthClient
  -> KernelProfile
  -> Integer
  -> MigrationExecutionMode
  -> IO (Either Text KernelMigrationSummary)
runDivisionsKernelV4MigrationWithPins legacyPins pool client profile chainId mode = runExceptT $ do
  unless (chainId == 421614 && kpChainId profile == 421614) $
    throwE "Divisions Kernel v4 migration applies only to Arbitrum Sepolia (421614)"
  -- 1. Select and attest one pinned canonical block.
  pinnedBlock <- ExceptT $ fetchPinnedBlock client
  let blockNum = rpcBlockNumber pinnedBlock
  _ <-
    ExceptT $
      either (const $ Left "Kernel v4 stack attestation failed at pinned block") Right
        <$> attestKernelStackAtBlock profile client blockNum
  ExceptT $ attestLegacySimpleAccountFactoryAtBlock legacyPins client blockNum

  -- 2. Read current Discord links and historical publications (Weeks 7, 8, and optional 9).
  (linkRows, mWeek7Pub, mWeek8Pub, week8Corrected, mWeek9Pub, week9Corrected, dec6NeedsReassign) <-
    liftIO $ withDb pool loadMigrationInputs

  -- 3. Derive SimpleAccount + Kernel v4 for every Discord-linked owner_wallet.
  derivedLinks <-
    ExceptT $
      deriveLegacyAndKernelForOwners legacyPins profile client blockNum 50 (map dlrOwnerWallet linkRows)
  linkUpdates <- ExceptT $ pure $ planLinkMigrations linkRows derivedLinks
  let linksToMigrate = length (filter lmuMigratedTradingAccount linkUpdates)
      linksLegacyBackfill = length (filter (not . lmuMigratedTradingAccount) linkUpdates)
      linksAlreadyKernel = length linkRows - linksToMigrate
      knownSimpleToKernel = Map.fromList [(s, k) | (s, k) <- Map.elems derivedLinks]

  -- 4. Resolve all Week 7 (Nov 22) prior badge holders from SimpleAccount -> Kernel v4.
  week7Val <- maybe (throwE "Week 7 (2026-11-22, 1795381200) publication was not found") pure mWeek7Pub
  week7Wallets <- ExceptT $ pure $ either (Left . T.pack) Right $ publishedWallets week7Val
  (legacyToKernel, unmappedPrior) <-
    ExceptT $
      resolveLegacySimpleAccounts legacyPins profile client blockNum 100 week7Wallets knownSimpleToKernel
  (migratedPrior7, canaryMerged) <-
    ExceptT $ pure $ migratePublicationPrior legacyToKernel week7Val

  -- 5. Verify pinned block did not reorg during batched multicall reads.
  recheckBlock <-
    ExceptT $
      either (Left . ("Failed to re-verify pinned block: " <>) . T.pack . show) Right
        <$> ethGetBlockByNumber client blockNum
  unless (T.toLower (rpcBlockHash recheckBlock) == T.toLower (rpcBlockHash pinnedBlock)) $
    throwE "Pinned block hash changed during on-chain resolution; retry migration"

  -- 6. Recompute Week 8 (Nov 29, v2.1.0) if not already corrected.
  week8Val <- maybe (throwE "Week 8 (2026-11-29, 1795986000) v2.1.0 publication was not found") pure mWeek8Pub
  (mCorrectedWeek8, effectiveWeek8, week8ActiveCount, week8ActiveTierChanges) <-
    if week8Corrected
      then do
        parsed8 <- ExceptT $ pure $ parsePublicationForMigration week8Val
        let activeCnt = length [r | r <- ppStandings parsed8, sssActiveDays r > 0 || sssRanked r]
        pure (Nothing, week8Val, activeCnt, 0)
      else do
        (base8, close8) <- ExceptT $ verifyPublicationBoundaryBlocks client week8Val
        (corrected8, activeCnt, tierChanges) <-
          ExceptT $ pure $ recomputeMigratedPublication legacyToKernel migratedPrior7 week8Val base8 close8
        pure (Just (week8Val, corrected8), corrected8, activeCnt, tierChanges)

  -- 7. If Week 9 (Dec 6, v2.2.0) is already published and not yet corrected, recompute it too.
  (mCorrectedWeek9, week9ActiveTierChanges) <-
    case mWeek9Pub of
      Nothing -> pure (Nothing, 0)
      Just _ | week9Corrected -> pure (Nothing, 0)
      Just week9Val -> do
        (base9, close9) <- ExceptT $ verifyPublicationBoundaryBlocks client week9Val
        (corrected9, _, tierChanges9) <-
          ExceptT $ pure $ recomputeMigratedPublication legacyToKernel effectiveWeek8 week9Val base9 close9
        pure (Just (week9Val, corrected9), tierChanges9)

  let summary =
        KernelMigrationSummary
          { kmsBlockNumber = blockNum
          , kmsTotalLinks = length linkRows
          , kmsLinksToMigrate = linksToMigrate
          , kmsLinksLegacyBackfill = linksLegacyBackfill
          , kmsLinksAlreadyKernel = linksAlreadyKernel
          , kmsPriorWeekWallets = length week7Wallets
          , kmsSimpleAccountsMapped = Map.size legacyToKernel
          , kmsCanaryMerged = canaryMerged
          , kmsUnmappedPriorWallets = unmappedPrior
          , kmsWeek8AlreadyCorrected = week8Corrected
          , kmsWeek8Republished = maybe False (const True) mCorrectedWeek8
          , kmsWeek8ActiveCount = week8ActiveCount
          , kmsWeek8ActiveTierChanges = week8ActiveTierChanges
          , kmsWeek9Present = maybe False (const True) mWeek9Pub
          , kmsWeek9AlreadyCorrected = week9Corrected
          , kmsWeek9Republished = maybe False (const True) mCorrectedWeek9
          , kmsWeek9ActiveTierChanges = week9ActiveTierChanges
          , kmsDec6ReassignedToV22 = dec6NeedsReassign
          }

  case mode of
    MigrationPreflight -> pure summary
    MigrationApply expectedLinks expectedAccounts appliedBy -> do
      unless (linksToMigrate == expectedLinks) $
        throwE $
          "Preflight link count mismatch: expected "
            <> T.pack (show expectedLinks)
            <> " links to migrate, found "
            <> T.pack (show linksToMigrate)
      unless (Map.size legacyToKernel == expectedAccounts) $
        throwE $
          "Preflight mapped account count mismatch: expected "
            <> T.pack (show expectedAccounts)
            <> " SimpleAccounts, found "
            <> T.pack (show (Map.size legacyToKernel))
      unless (not (T.null (T.strip appliedBy))) $
        throwE "APPLIED_BY must not be empty"
      ExceptT $
        withDb pool $ \conn ->
          applyMigrationTransaction
            conn
            linkUpdates
            legacyToKernel
            mCorrectedWeek8
            mCorrectedWeek9
            (T.strip appliedBy)
      pure summary

fetchPinnedBlock :: EthClient -> IO (Either Text RpcBlock)
fetchPinnedBlock client = do
  eSafe <- ethSafeBlock client
  case eSafe of
    Right blk -> pure (Right blk)
    Left _ -> do
      eLatest <- ethLatestBlock client
      pure $ either (Left . ("Failed to fetch pinned block from RPC: " <>) . T.pack . show) Right eLatest

verifyPublicationBoundaryBlocks :: EthClient -> Value -> IO (Either Text (RpcBlock, RpcBlock))
verifyPublicationBoundaryBlocks client pubVal = runExceptT $ do
  parsed <- ExceptT $ pure $ parsePublicationForMigration pubVal
  baseBlk <-
    ExceptT $
      either (Left . ("Failed to fetch baseline block from RPC: " <>) . T.pack . show) Right
        <$> ethGetBlockByNumber client (ppBaselineNumber parsed)
  closeBlk <-
    ExceptT $
      either (Left . ("Failed to fetch closing block from RPC: " <>) . T.pack . show) Right
        <$> ethGetBlockByNumber client (ppClosingNumber parsed)
  unless (T.toLower (rpcBlockHash baseBlk) == ppBaselineHash parsed) $
    throwE "Canonical chain baseline block hash no longer matches stored publication"
  unless (T.toLower (rpcBlockHash closeBlk) == ppClosingHash parsed) $
    throwE "Canonical chain closing block hash no longer matches stored publication"
  pure (baseBlk, closeBlk)

loadMigrationInputs
  :: Connection
  -> IO ([DivisionLinkRow], Maybe Value, Maybe Value, Bool, Maybe Value, Bool, Bool)
loadMigrationInputs conn = do
  hasLegacyCol <-
    query_
      conn
      "SELECT EXISTS (\
      \  SELECT 1 FROM information_schema.columns \
      \  WHERE table_schema = current_schema() \
      \    AND table_name = 'insights_divisions_links' \
      \    AND column_name = 'legacy_trading_account'\
      \)"
      :: IO [Only Bool]
  rawLinks <-
    if hasLegacyCol == [Only True]
      then
        query_
          conn
          "SELECT discord_id, owner_wallet, trading_account, legacy_trading_account \
          \FROM insights_divisions_links ORDER BY discord_id ASC"
          :: IO [(Text, Text, Text, Maybe Text)]
      else
        query_
          conn
          "SELECT discord_id, owner_wallet, trading_account, NULL::text \
          \FROM insights_divisions_links ORDER BY discord_id ASC"
          :: IO [(Text, Text, Text, Maybe Text)]
  let linkRows = [DivisionLinkRow d o t l | (d, o, t, l) <- rawLinks]
  w7 <- loadPinnedPublication conn nov22WeekStart
  w8 <- loadReleasePublication conn v21OrderRouter nov29WeekStart
  w8Done <- hasCorrection conn v21OrderRouter nov29WeekStart kernelMigrationId
  w9 <- loadReleasePublication conn v22OrderRouter dec6WeekStart
  w9Done <- hasCorrection conn v22OrderRouter dec6WeekStart kernelMigrationId
  dec6Rows <-
    query
      conn
      "SELECT release_router FROM divisions_weeks WHERE chain_id = 421614 AND week_start = ?"
      (Only dec6WeekStart)
      :: IO [Only Text]
  let dec6NeedsReassign = dec6Rows == [Only v21OrderRouter]
  pure (linkRows, w7, w8, w8Done, w9, w9Done, dec6NeedsReassign)

loadPinnedPublication :: Connection -> Integer -> IO (Maybe Value)
loadPinnedPublication conn weekStart = do
  rows <-
    query
      conn
      "SELECT p.publication::text \
      \FROM divisions_publications p \
      \JOIN divisions_weeks w \
      \  ON w.chain_id = p.chain_id AND w.week_start = p.week_start AND w.release_router = p.release_router \
      \WHERE p.chain_id = 421614 AND p.week_start = ? LIMIT 1"
      (Only weekStart)
      :: IO [Only Text]
  pure $ case rows of
    [Only encoded] -> either (const Nothing) Just $ eitherDecodeStrict' (TE.encodeUtf8 encoded)
    _ -> Nothing

loadReleasePublication :: Connection -> Text -> Integer -> IO (Maybe Value)
loadReleasePublication conn router weekStart = do
  rows <-
    query
      conn
      "SELECT publication::text \
      \FROM divisions_publications \
      \WHERE chain_id = 421614 AND release_router = ? AND week_start = ? LIMIT 1"
      (router, weekStart)
      :: IO [Only Text]
  pure $ case rows of
    [Only encoded] -> either (const Nothing) Just $ eitherDecodeStrict' (TE.encodeUtf8 encoded)
    _ -> Nothing

hasCorrection :: Connection -> Text -> Integer -> Text -> IO Bool
hasCorrection conn router weekStart correctionId = do
  hasTable <-
    query_
      conn
      "SELECT to_regclass('divisions_publication_corrections') IS NOT NULL"
      :: IO [Only Bool]
  if hasTable /= [Only True]
    then pure False
    else do
      rows <-
        query
          conn
          "SELECT EXISTS (\
          \  SELECT 1 FROM divisions_publication_corrections \
          \  WHERE chain_id = 421614 AND release_router = ? AND week_start = ? AND correction_id = ?\
          \)"
          (router, weekStart, correctionId)
          :: IO [Only Bool]
      pure $ rows == [Only True]

applyMigrationTransaction
  :: Connection
  -> [LinkMigrationUpdate]
  -> Map.Map Text Text
  -> Maybe (Value, Value)
  -> Maybe (Value, Value)
  -> Text
  -> IO (Either Text ())
applyMigrationTransaction conn linkUpdates legacyToKernel mCorrectedWeek8 mCorrectedWeek9 appliedBy =
  withTransaction conn $ runExceptT $ do
    -- Ensure migration schema columns/tables exist atomically inside the apply transaction.
    liftIO $ ensureDivisionsSchema conn
    liftIO $ ensureDivisionsLiveSchemaForChain 421614 conn
    -- Lock affected tables against concurrent registration or worker publication writes.
    _ <-
      liftIO
        ( query_
            conn
            "SELECT discord_id FROM insights_divisions_links FOR UPDATE"
            :: IO [Only Text]
        )
    _ <-
      liftIO
        ( query
            conn
            "SELECT week_start FROM divisions_publications WHERE chain_id = 421614 AND week_start IN (?, ?) FOR UPDATE"
            (nov29WeekStart, dec6WeekStart)
            :: IO [Only Integer]
        )

    -- 1. Update insights_divisions_links rows atomically.
    forM_ linkUpdates $ \LinkMigrationUpdate {..} -> do
      updated <-
        liftIO $
          execute
            conn
            "UPDATE insights_divisions_links \
            \SET trading_account = ?, legacy_trading_account = ? \
            \WHERE discord_id = ? AND owner_wallet = ? AND trading_account = ?"
            (lmuTargetTradingAccount, lmuTargetLegacyAccount, lmuDiscordId, lmuOwnerWallet, lmuCurrentTradingAccount)
      unless (updated == 1) $
        throwE "Concurrent modification detected while updating insights_divisions_links; retry migration"

    -- 2. Record all verified SimpleAccount -> Kernel v4 mappings for audit and wallet history.
    forM_ (Map.toAscList legacyToKernel) $ \(legacyAddr, kernelAddr) -> do
      _ <-
        liftIO $
          execute
            conn
            "INSERT INTO divisions_account_migrations \
            \(chain_id, migration_id, legacy_trading_account, kernel_trading_account, effective_week_start) \
            \VALUES (421614, ?, ?, ?, ?) \
            \ON CONFLICT (chain_id, migration_id, legacy_trading_account) DO NOTHING"
            (kernelMigrationId, legacyAddr, kernelAddr, nov29WeekStart)
      stored <-
        liftIO
          ( query
              conn
              "SELECT kernel_trading_account FROM divisions_account_migrations \
              \WHERE chain_id = 421614 AND migration_id = ? AND legacy_trading_account = ?"
              (kernelMigrationId, legacyAddr)
              :: IO [Only Text]
          )
      unless (stored == [Only kernelAddr]) $
        throwE "Existing divisions_account_migrations row disagrees with verified Kernel v4 address"

    -- 3. Ensure Week 9 (Dec 6) is assigned to Core v2.2.0 when no v2.1.0 publication exists.
    case divisionReleaseForWeek dec6WeekStart of
      Just DivisionRelease {..}
        | drRouter == v22OrderRouter -> do
            _ <-
              liftIO $
                execute
                  conn
                  "UPDATE divisions_weeks \
                  \SET release_router = ?, release_version = ?, asset_symbol = ? \
                  \WHERE chain_id = 421614 AND week_start = ? \
                  \  AND release_router = ? AND release_version = 'v2.1.0' AND asset_symbol = 'USDG' \
                  \  AND NOT EXISTS (\
                  \    SELECT 1 FROM divisions_publications \
                  \    WHERE chain_id = 421614 AND week_start = ? AND release_router = ?\
                  \  )"
                  (drRouter, drVersion, drAssetSymbol, dec6WeekStart, v21OrderRouter, dec6WeekStart, v21OrderRouter)
            pure ()
      _ -> throwE "Expected week 1796590800 (Dec 6) to be scheduled on Core v2.2.0"

    -- 4. Archive & update Week 8 (Nov 29, v2.1.0) publication if not already corrected.
    let migratedLinksCount = length (filter lmuMigratedTradingAccount linkUpdates)
        migratedAccountsCount = Map.size legacyToKernel
    forM_ mCorrectedWeek8 $ \(origPub, correctedPub) -> do
      alreadyDone <- liftIO $ hasCorrection conn v21OrderRouter nov29WeekStart kernelMigrationId
      unless alreadyDone $ do
        inserted <-
          liftIO $
            execute
              conn
              "INSERT INTO divisions_publication_corrections \
              \(chain_id, release_router, week_start, correction_id, reason, \
              \ previous_publication, corrected_publication, \
              \ migrated_links_count, migrated_accounts_count, applied_by) \
              \VALUES (421614, ?, ?, ?, ?, ?::jsonb, ?::jsonb, ?, ?, ?)"
              ( v21OrderRouter
              , nov29WeekStart
              , kernelMigrationId
              , "Carry forward SimpleAccount badge tiers/streaks to Kernel v4 addresses at Nov 29 cutover" :: Text
              , encodeJsonText origPub
              , encodeJsonText correctedPub
              , migratedLinksCount
              , migratedAccountsCount
              , appliedBy
              )
        unless (inserted == 1) $ throwE "Failed to record Week 8 correction audit row"
        updated <-
          liftIO $
            execute
              conn
              "UPDATE divisions_publications \
              \SET publication = ?::jsonb \
              \WHERE chain_id = 421614 AND release_router = ? AND week_start = ?"
              (encodeJsonText correctedPub, v21OrderRouter, nov29WeekStart)
        unless (updated == 1) $ throwE "Failed to update Week 8 divisions_publications row"

    -- 5. Archive & update Week 9 (Dec 6, v2.2.0) publication if already published and uncorrected.
    forM_ mCorrectedWeek9 $ \(origPub9, correctedPub9) -> do
      alreadyDone9 <- liftIO $ hasCorrection conn v22OrderRouter dec6WeekStart kernelMigrationId
      unless alreadyDone9 $ do
        inserted9 <-
          liftIO $
            execute
              conn
              "INSERT INTO divisions_publication_corrections \
              \(chain_id, release_router, week_start, correction_id, reason, \
              \ previous_publication, corrected_publication, \
              \ migrated_links_count, migrated_accounts_count, applied_by) \
              \VALUES (421614, ?, ?, ?, ?, ?::jsonb, ?::jsonb, ?, ?, ?)"
              ( v22OrderRouter
              , dec6WeekStart
              , kernelMigrationId
              , "Recompute Dec 6 publication from Kernel v4 migrated Nov 29 badge state" :: Text
              , encodeJsonText origPub9
              , encodeJsonText correctedPub9
              , migratedLinksCount
              , migratedAccountsCount
              , appliedBy
              )
        unless (inserted9 == 1) $ throwE "Failed to record Week 9 correction audit row"
        updated9 <-
          liftIO $
            execute
              conn
              "UPDATE divisions_publications \
              \SET publication = ?::jsonb \
              \WHERE chain_id = 421614 AND release_router = ? AND week_start = ?"
              (encodeJsonText correctedPub9, v22OrderRouter, dec6WeekStart)
        unless (updated9 == 1) $ throwE "Failed to update Week 9 divisions_publications row"

multicallWithRetry :: EthClient -> [Multicall.Call] -> Integer -> IO (Either Text [Multicall.CallResult])
multicallWithRetry _ [] _ = pure (Right [])
multicallWithRetry client calls blockNum = go (3 :: Int)
  where
    go attemptsLeft = do
      res <- Multicall.multicallAtBlock client calls blockNum
      case res of
        Right values -> pure (Right values)
        Left err
          | attemptsLeft > 1 -> do
              threadDelay 500000
              go (attemptsLeft - 1)
          | otherwise ->
              pure $ Left $ "Multicall3 batch failed after retries: " <> T.pack (show err)

chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf n xs =
  let (h, t) = splitAt n xs
   in h : chunksOf n t

stripHexBytes :: Text -> Maybe ByteString
stripHexBytes raw =
  T.stripPrefix "0x" raw >>= either (const Nothing) Just . Base16.decode . TE.encodeUtf8 . T.toLower

encodeJsonText :: Value -> Text
encodeJsonText = TE.decodeUtf8 . LBS.toStrict . encode
