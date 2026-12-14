module Plether.Insights.DivisionsMainnetSeed
  ( SeedLinkRecord (..)
  , SeedBadgeRecord (..)
  , MainnetSeedExport (..)
  , MainnetSeedMode (..)
  , MainnetSeedSummary (..)
  , mainnetSeedCorrectionId
  , decodeTransferKey
  , encodeSeedLinksBinary
  , decodeSeedLinksBinary
  , encryptSeedLinksBundle
  , decryptSeedLinksBundle
  , canonicalLinksSha256
  , canonicalBadgesSha256
  , parseSeedBadgesFromPublication
  , buildMainnetSeedPublication
  , exportSepoliaMainnetSeed
  , runDivisionsMainnetSeed
  , runDivisionsMainnetSeedDefault
  , runDivisionsMainnetSeedWithFetcher
  ) where

import Control.Exception (SomeException, try)
import Control.Monad (forM, forM_, unless)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT, throwE)
import Crypto.Hash (Digest, SHA256, hash)
import Data.Aeson (Value (..), eitherDecodeStrict', encode, object, withObject, (.:), (.=))
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (parseEither)
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.ByteArray (convert)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base16 as Base16
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Base64.URL as Base64Url
import qualified Data.ByteString.Lazy as LBS
import Data.Char (isHexDigit)
import Data.List (elemIndex, nub, sortBy)
import qualified Data.Map.Strict as Map
import Data.Ord (Down (..), comparing)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word16, Word64)
import Database.PostgreSQL.Simple (Connection, Only (..), execute, query, query_, withTransaction)
import Network.HTTP.Client
  ( Manager
  , Request (..)
  , Response
  , httpLbs
  , parseRequest
  , responseBody
  , responseStatus
  , responseTimeoutMicro
  )
import Network.HTTP.Client.TLS (newTlsManager)
import Network.HTTP.Types.Status (statusCode)
import Plether.AA.Kernel (KernelProfile (..), attestKernelStackAtBlock, kernelGetAddressCalldata)
import Plether.Database (DbPool, withDb)
import Plether.Ethereum.Client (EthClient)
import qualified Plether.Ethereum.Multicall as Multicall
import Plether.Ethereum.Rpc (RpcBlock (..), ethGetBlockByNumber, ethLatestBlock, ethSafeBlock)
import Plether.Handlers.DivisionsRegistration (ensureDivisionsSchema)
import Plether.Insights.Divisions
  ( divisionTimestamp
  , mainnetSeedWeekStart
  , mainnetV23OrderRouter
  , publicationTime
  , sepoliaFinalWeekStart
  )
import Plether.Insights.DivisionsKernelMigration (decodeStrictAddressWord, kernelMigrationId)
import Plether.Insights.DivisionsLive (ensureDivisionsLiveSchemaForChain)
import Plether.Insights.Registration.Crypto (EncryptedValue (..), decryptValue, encryptValue)
import Plether.Insights.SnapshotWorker (findLastBlockBeforeTimestamp)
import Text.Read (readMaybe)

mainnetSeedCorrectionId :: Text
mainnetSeedCorrectionId = "sepolia-to-mainnet-seed-v1"

seedEnvelopeKeyVersion :: Text
seedEnvelopeKeyVersion = "seed-v1"

seedEnvelopeAad :: ByteString
seedEnvelopeAad = "plether-divisions-mainnet-seed-v1"

seedMagic :: ByteString
seedMagic = "PLDS"

zeroAddress :: Text
zeroAddress = "0x0000000000000000000000000000000000000000"

sepoliaNov29WeekStart :: Integer
sepoliaNov29WeekStart = 1795986000

sepoliaNov29Router :: Text
sepoliaNov29Router = "0xb4c7548ba764e22107964637e31558af724c1c3e"

sepoliaFinalRouter :: Text
sepoliaFinalRouter = "0x3c1fd71b95edc38263d4ff6e592d35ac4a93f8df"

orderedTiers :: [Text]
orderedTiers = ["Iron", "Bronze", "Silver", "Gold", "Platinum", "Diamond"]

data SeedLinkRecord = SeedLinkRecord
  { slrDiscordId :: Text
  , slrDiscordUsername :: Text
  , slrOwnerWallet :: Text
  , slrRulesVersion :: Text
  , slrPrivacyVersion :: Text
  , slrCreatedAtEpoch :: Integer
  }
  deriving stock (Show, Eq)

data SeedBadgeRecord = SeedBadgeRecord
  { sbrAddress :: Text
  , sbrTier :: Text
  , sbrNonQualifyingWeeks :: Int
  }
  deriving stock (Show, Eq)

data MainnetSeedExport = MainnetSeedExport
  { mseLinksCount :: Int
  , mseBadgesCount :: Int
  , mseLinksSha256 :: Text
  , mseBadgesSha256 :: Text
  , mseEncryptedLinksB64Url :: Text
  , mseEncryptedLinksSha256 :: Text
  }
  deriving stock (Show, Eq)

data MainnetSeedMode
  = SeedPreflight
  | SeedApply Int Int Text
  deriving stock (Show, Eq)

data MainnetSeedSummary = MainnetSeedSummary
  { mssPinnedBlock :: Integer
  , mssBaselineBlock :: Integer
  , mssClosingBlock :: Integer
  , mssLinksTotal :: Int
  , mssLinksInserted :: Int
  , mssLinksAlreadyPresent :: Int
  , mssBadgesCount :: Int
  , mssPublicationAlreadySeeded :: Bool
  , mssPublicationSeeded :: Bool
  , mssLinksSha256 :: Text
  , mssBadgesSha256 :: Text
  }
  deriving stock (Show, Eq)

isCanonicalAddress :: Text -> Bool
isCanonicalAddress value =
  T.length value == 42
    && T.take 2 value == "0x"
    && T.all isHexDigit (T.drop 2 value)
    && T.toLower value == value
    && value /= zeroAddress

decodeTransferKey :: Text -> Either Text ByteString
decodeTransferKey raw =
  let stripped = T.strip raw
      bs = TE.encodeUtf8 stripped
      decoded =
        case Base64Url.decodeUnpadded bs of
          Right bytes -> Right bytes
          Left _ ->
            case Base64Url.decode bs of
              Right bytes -> Right bytes
              Left _ -> Base64.decode bs
   in case decoded of
        Right bytes | BS.length bytes == 32 -> Right bytes
        _ -> Left "TRANSFER_KEY_B64 must be base64 or base64url decoding to exactly 32 bytes"

sha256Hex :: ByteString -> Text
sha256Hex bs =
  let digest = hash bs :: Digest SHA256
   in TE.decodeUtf8 $ Base16.encode (convert digest :: ByteString)

canonicalLinksSha256 :: [(SeedLinkRecord, Text)] -> Text
canonicalLinksSha256 rows =
  let sorted = sortBy (comparing (slrDiscordId . fst)) rows
      render (SeedLinkRecord {..}, tradingAccount) =
        T.intercalate
          "|"
          [ slrDiscordId
          , slrDiscordUsername
          , T.toLower slrOwnerWallet
          , T.toLower tradingAccount
          , slrRulesVersion
          , slrPrivacyVersion
          , T.pack (show slrCreatedAtEpoch)
          ]
          <> "\n"
   in sha256Hex $ TE.encodeUtf8 $ T.concat $ map render sorted

canonicalBadgesSha256 :: [SeedBadgeRecord] -> Text
canonicalBadgesSha256 rows =
  let sorted = sortBy (comparing (T.toLower . sbrAddress)) rows
      render SeedBadgeRecord {..} =
        T.intercalate
          "|"
          [ T.toLower sbrAddress
          , sbrTier
          , T.pack (show sbrNonQualifyingWeeks)
          ]
          <> "\n"
   in sha256Hex $ TE.encodeUtf8 $ T.concat $ map render sorted

encodeSeedLinksBinary :: [SeedLinkRecord] -> Either Text ByteString
encodeSeedLinksBinary rows = do
  unless (length rows <= 65535) $
    Left "Too many Discord links for seed binary format"
  let strTable = nub $ concatMap (\r -> [slrRulesVersion r, slrPrivacyVersion r]) rows
  unless (length strTable <= 255) $
    Left "Too many distinct rules/privacy versions for seed binary format"
  encodedStrs <- traverse encodeLenPrefixed strTable
  encodedRows <- traverse (encodeRow strTable) rows
  pure $
    BS.concat
      ( [ seedMagic
        , BS.singleton 1
        , putWord16BE (fromIntegral (length rows))
        , BS.singleton (fromIntegral (length strTable))
        ]
          <> encodedStrs
          <> encodedRows
      )
  where
    encodeLenPrefixed txt = do
      let bytes = TE.encodeUtf8 txt
      unless (BS.length bytes <= 255) $
        Left "Seed link string field exceeds 255 UTF-8 bytes"
      pure $ BS.cons (fromIntegral (BS.length bytes)) bytes
    encodeRow strTable SeedLinkRecord {..} = do
      discordWord <-
        case readMaybe (T.unpack slrDiscordId) :: Maybe Word64 of
          Just w -> Right w
          Nothing -> Left "Invalid numeric Discord ID in seed link"
      let owner = T.toLower slrOwnerWallet
      unless (isCanonicalAddress owner) $
        Left "Invalid owner_wallet address in seed link"
      ownerBytes <-
        case Base16.decode (TE.encodeUtf8 (T.drop 2 owner)) of
          Right b | BS.length b == 20 -> Right b
          _ -> Left "Failed to hex-decode owner_wallet"
      rulesIdx <-
        maybe (Left "Missing rules_version index") (Right . fromIntegral) (elemIndex slrRulesVersion strTable)
      privacyIdx <-
        maybe (Left "Missing privacy_version index") (Right . fromIntegral) (elemIndex slrPrivacyVersion strTable)
      userEncoded <- encodeLenPrefixed slrDiscordUsername
      unless (slrCreatedAtEpoch >= 0) $
        Left "Negative created_at timestamp in seed link"
      pure $
        BS.concat
          [ BS.pack [rulesIdx, privacyIdx]
          , putWord64BE discordWord
          , userEncoded
          , ownerBytes
          , putWord64BE (fromIntegral slrCreatedAtEpoch)
          ]

decodeSeedLinksBinary :: ByteString -> Either Text [SeedLinkRecord]
decodeSeedLinksBinary input = do
  (magic, r0) <- takeExact 4 input
  unless (magic == seedMagic) $ Left "Invalid seed links bundle magic header"
  (ver, r1) <- takeByte r0
  unless (ver == 1) $ Left "Unsupported seed links bundle version"
  (rowCount, r2) <- takeWord16BE r1
  (strCount, r3) <- takeByte r2
  (strTable, r4) <- takeN (fromIntegral strCount) takeLenPrefixed r3
  (rows, rest) <- takeN (fromIntegral rowCount) (decodeRow strTable) r4
  unless (BS.null rest) $ Left "Trailing bytes after seed links bundle"
  pure rows
  where
    takeExact n bs
      | BS.length bs < n = Left "Truncated seed links bundle"
      | otherwise = Right (BS.splitAt n bs)
    takeByte bs = do
      (b, rest) <- takeExact 1 bs
      pure (BS.index b 0, rest)
    takeWord16BE bs = do
      (b, rest) <- takeExact 2 bs
      let hi = fromIntegral (BS.index b 0) :: Word16
          lo = fromIntegral (BS.index b 1) :: Word16
      pure ((hi `shiftL` 8) .|. lo, rest)
    takeWord64BE bs = do
      (b, rest) <- takeExact 8 bs
      let foldByte acc i = (acc `shiftL` 8) .|. fromIntegral (BS.index b i)
      pure (foldl foldByte (0 :: Word64) [0 .. 7], rest)
    takeLenPrefixed bs = do
      (lenByte, r1) <- takeByte bs
      (raw, r2) <- takeExact (fromIntegral lenByte) r1
      case TE.decodeUtf8' raw of
        Left _ -> Left "Invalid UTF-8 in seed links bundle"
        Right txt -> Right (txt, r2)
    takeN :: Int -> (ByteString -> Either Text (a, ByteString)) -> ByteString -> Either Text ([a], ByteString)
    takeN 0 _ bs = Right ([], bs)
    takeN n f bs = do
      (x, r1) <- f bs
      (xs, r2) <- takeN (n - 1) f r1
      pure (x : xs, r2)
    lookupIdx table idx =
      let i = fromIntegral idx
       in if i < length table then Right (table !! i) else Left "Out-of-bounds string table index in seed links bundle"
    decodeRow strTable bs = do
      (rulesIdx, r1) <- takeByte bs
      (privacyIdx, r2) <- takeByte r1
      rulesVer <- lookupIdx strTable rulesIdx
      privacyVer <- lookupIdx strTable privacyIdx
      (discordWord, r3) <- takeWord64BE r2
      (username, r4) <- takeLenPrefixed r3
      (ownerBytes, r5) <- takeExact 20 r4
      (createdWord, r6) <- takeWord64BE r5
      let owner = "0x" <> TE.decodeUtf8 (Base16.encode ownerBytes)
      unless (isCanonicalAddress owner) $ Left "Decoded invalid owner_wallet in seed links bundle"
      pure
        ( SeedLinkRecord
            { slrDiscordId = T.pack (show discordWord)
            , slrDiscordUsername = username
            , slrOwnerWallet = owner
            , slrRulesVersion = rulesVer
            , slrPrivacyVersion = privacyVer
            , slrCreatedAtEpoch = fromIntegral createdWord
            }
        , r6
        )

putWord16BE :: Word16 -> ByteString
putWord16BE w = BS.pack [fromIntegral (w `shiftR` 8), fromIntegral (w .&. 0xff)]

putWord64BE :: Word64 -> ByteString
putWord64BE w =
  BS.pack
    [ fromIntegral ((w `shiftR` s) .&. 0xff)
    | s <- [56, 48, 40, 32, 24, 16, 8, 0]
    ]

encryptSeedLinksBundle :: ByteString -> [SeedLinkRecord] -> IO (Either Text Text)
encryptSeedLinksBundle transferKey rows =
  case encodeSeedLinksBinary rows of
    Left err -> pure (Left err)
    Right payload -> do
      eEnc <- encryptValue seedEnvelopeKeyVersion transferKey seedEnvelopeAad payload
      pure $ case eEnc of
        Left err -> Left err
        Right EncryptedValue {..} ->
          Right $ TE.decodeUtf8 $ Base64Url.encodeUnpadded (evNonce <> evTag <> evCiphertext)

decryptSeedLinksBundle :: ByteString -> Text -> Either Text [SeedLinkRecord]
decryptSeedLinksBundle transferKey b64Text = do
  raw <-
    case Base64Url.decodeUnpadded (TE.encodeUtf8 (T.strip b64Text)) of
      Right b -> Right b
      Left _ -> Left "ENCRYPTED_LINKS_B64 is not valid base64url"
  unless (BS.length raw >= 28) $
    Left "ENCRYPTED_LINKS_B64 is too short to contain nonce and authentication tag"
  let (nonce, rest1) = BS.splitAt 12 raw
      (tag, ciphertext) = BS.splitAt 16 rest1
      enc =
        EncryptedValue
          { evKeyVersion = seedEnvelopeKeyVersion
          , evNonce = nonce
          , evCiphertext = ciphertext
          , evTag = tag
          }
  plaintext <- decryptValue transferKey seedEnvelopeAad enc
  decodeSeedLinksBinary plaintext

parseSeedBadgesFromPublication :: Value -> Either Text [SeedBadgeRecord]
parseSeedBadgesFromPublication rawVal = do
  pubVal <- unwrapEnvelope rawVal
  either (Left . T.pack) Right $ parseEither parsePub pubVal
  where
    unwrapEnvelope (Object o) =
      case KM.lookup "data" o of
        Just inner@(Object _) -> Right inner
        _ -> Right (Object o)
    unwrapEnvelope _ = Left "Expected JSON object for Sepolia final-week publication"
    parsePub = withObject "publication" $ \o -> do
      ver <- o .: "version"
      unless (ver == (1 :: Int)) $ fail "Invalid publication version"
      startsAt <- o .: "week" >>= withObject "week" (.: "startsAt")
      unless (startsAt == divisionTimestamp sepoliaFinalWeekStart) $
        fail $
          "Expected Sepolia Dec 6 publication ("
            <> T.unpack (divisionTimestamp sepoliaFinalWeekStart)
            <> "), got "
            <> T.unpack startsAt
      standings <- o .: "standings"
      parsed <-
        traverse
          ( withObject "standing" $ \r -> do
              addr <- r .: "address"
              unless (isCanonicalAddress addr) $ fail "Non-canonical address in Sepolia publication"
              tier <- r .: "tier"
              unless (tier `elem` orderedTiers) $ fail "Unknown tier in Sepolia publication"
              streak <- r .: "nonQualifyingWeeks"
              unless (streak >= 0 && streak <= 1) $ fail "Invalid nonQualifyingWeeks in Sepolia publication"
              pure (SeedBadgeRecord addr tier streak)
          )
          standings
      let uniq = Set.fromList (map sbrAddress parsed)
      unless (Set.size uniq == length parsed) $ fail "Duplicate address in Sepolia publication"
      unless (not (null parsed)) $ fail "Sepolia publication has no standings"
      pure parsed

tierRankIndex :: Text -> Int
tierRankIndex t = maybe 0 id (elemIndex t orderedTiers)

buildMainnetSeedPublication
  :: Integer
  -> RpcBlock
  -> RpcBlock
  -> [SeedBadgeRecord]
  -> Either Text Value
buildMainnetSeedPublication now baseline closing badges = do
  unless (not (null badges)) $ Left "Cannot build mainnet seed publication with zero badges"
  unless
    ( rpcBlockNumber closing > rpcBlockNumber baseline
        && rpcBlockTimestamp baseline < mainnetSeedWeekStart
        && rpcBlockTimestamp closing < mainnetSeedWeekStart + 5 * 86400
    )
    $ Left "Invalid Arbitrum One boundary blocks for mainnet seed week 1796590800"
  let uniq = Set.fromList (map sbrAddress badges)
  unless (Set.size uniq == length badges) $ Left "Duplicate addresses in mainnet seed badges"
  let sorted =
        sortBy
          (comparing (\b -> (Down (tierRankIndex (sbrTier b)), sbrAddress b)))
          badges
      diamondRoster = [sbrAddress b | b <- sorted, sbrTier b == "Diamond"]
      renderStanding SeedBadgeRecord {..} =
        object
          [ "address" .= sbrAddress
          , "displayName" .= Null
          , "tier" .= sbrTier
          , "previousTier" .= sbrTier
          , "movement" .= ("unchanged" :: Text)
          , "qualifying" .= False
          , "activeDays" .= (0 :: Int)
          , "nonQualifyingWeeks" .= sbrNonQualifyingWeeks
          , "rank" .= (Nothing :: Maybe Int)
          , "weeklyPnlAssets" .= ("0" :: Text)
          , "adjustedEquityAssets" .= ("0" :: Text)
          ]
      blockJson b =
        object
          [ "number" .= show (rpcBlockNumber b)
          , "hash" .= T.toLower (rpcBlockHash b)
          ]
  Right $
    object
      [ "version" .= (1 :: Int)
      , "migratedFromSepolia" .= True
      , "migratedSourceWeekStart" .= sepoliaFinalWeekStart
      , "publishedAt" .= divisionTimestamp now
      , "week"
          .= object
            [ "startsAt" .= divisionTimestamp mainnetSeedWeekStart
            , "closesAt" .= divisionTimestamp (mainnetSeedWeekStart + 5 * 86400)
            , "publishesAt" .= divisionTimestamp (publicationTime mainnetSeedWeekStart)
            ]
      , "source"
          .= object
            [ "baselineBlock" .= blockJson baseline
            , "closingBlock" .= blockJson closing
            ]
      , "standings" .= map renderStanding sorted
      , "announcement"
          .= object
            [ "tradersOfTheWeek" .= ([] :: [Text])
            , "promotions" .= ([] :: [Value])
            , "diamondRoster" .= diamondRoster
            ]
      ]

-- | Export all migrated Discord links (AES-256-GCM encrypted with ephemeral key)
-- and the canonical SHA-256 of the final Dec 6 (1796590800, v2.2.0) Sepolia standings.
exportSepoliaMainnetSeed :: DbPool -> Integer -> Text -> IO (Either Text MainnetSeedExport)
exportSepoliaMainnetSeed pool chainId transferKeyB64 = runExceptT $ do
  unless (chainId == 421614) $
    throwE "divisions-export-mainnet-seed must run against Arbitrum Sepolia (421614)"
  transferKey <- ExceptT $ pure $ decodeTransferKey transferKeyB64
  (linksWithTrading, mPubText, hasCorrectionRow) <- liftIO $ withDb pool $ \conn -> do
    rawLinks <-
      query_
        conn
        "SELECT discord_id, discord_username, owner_wallet, trading_account, \
        \rules_version, privacy_version, EXTRACT(EPOCH FROM created_at)::BIGINT \
        \FROM insights_divisions_links ORDER BY discord_id ASC"
        :: IO [(Text, Text, Text, Text, Text, Text, Integer)]
    pubRows <-
      query
        conn
        "SELECT publication::text FROM divisions_publications \
        \WHERE chain_id = 421614 AND release_router = ? AND week_start = ? LIMIT 1"
        (sepoliaFinalRouter, sepoliaFinalWeekStart)
        :: IO [Only Text]
    corrRows <-
      query
        conn
        "SELECT EXISTS (\
        \  SELECT 1 FROM divisions_publication_corrections \
        \  WHERE chain_id = 421614 AND release_router = ? AND week_start = ? AND correction_id = ?\
        \)"
        (sepoliaNov29Router, sepoliaNov29WeekStart, kernelMigrationId)
        :: IO [Only Bool]
    let mapped =
          [ (SeedLinkRecord d u (T.toLower o) rv pv ts, T.toLower ta)
          | (d, u, o, ta, rv, pv, ts) <- rawLinks
          ]
        mPub = case pubRows of
          [Only p] -> Just p
          _ -> Nothing
    pure (mapped, mPub, corrRows == [Only True])
  unless hasCorrectionRow $
    throwE "Sepolia Nov 29 publication is missing kernel-v4-migration-v1 correction; cannot export"
  pubText <- maybe (throwE "Sepolia Dec 6 publication (1796590800) was not found") pure mPubText
  pubVal <-
    ExceptT $ pure $ either (Left . T.pack) Right $ eitherDecodeStrict' (TE.encodeUtf8 pubText)
  badges <- ExceptT $ pure $ parseSeedBadgesFromPublication pubVal
  let linkRecords = map fst linksWithTrading
      linksHash = canonicalLinksSha256 linksWithTrading
      badgesHash = canonicalBadgesSha256 badges
  encryptedB64 <- ExceptT $ encryptSeedLinksBundle transferKey linkRecords
  pure
    MainnetSeedExport
      { mseLinksCount = length linkRecords
      , mseBadgesCount = length badges
      , mseLinksSha256 = linksHash
      , mseBadgesSha256 = badgesHash
      , mseEncryptedLinksB64Url = encryptedB64
      , mseEncryptedLinksSha256 = sha256Hex (TE.encodeUtf8 encryptedB64)
      }

fetchSeedBadgesFromUrl :: Manager -> Text -> IO (Either Text [SeedBadgeRecord])
fetchSeedBadgesFromUrl manager urlText = do
  eReq <- try (parseRequest (T.unpack urlText)) :: IO (Either SomeException Request)
  case eReq of
    Left err -> pure $ Left ("Invalid badges source URL: " <> T.pack (show err))
    Right req -> do
      let prepared =
            req
              { requestHeaders =
                  [ ("Accept", "application/json")
                  , ("User-Agent", "plether-insights-admin/1.0")
                  ]
              , responseTimeout = responseTimeoutMicro 20_000_000
              }
      eResp <- try (httpLbs prepared manager) :: IO (Either SomeException (Response LBS.ByteString))
      case eResp of
        Left err -> pure $ Left ("Failed to fetch Sepolia final-week badges: " <> T.pack (show err))
        Right resp ->
          let code = statusCode (responseStatus resp)
              body = responseBody resp
           in if code /= 200
                then pure $ Left ("Badges source URL returned HTTP " <> T.pack (show code))
                else if LBS.length body > 16 * 1024 * 1024
                  then pure $ Left "Badges source response exceeded 16 MiB limit"
                  else pure $ do
                    val <- either (Left . T.pack) Right $ eitherDecodeStrict' (LBS.toStrict body)
                    parseSeedBadgesFromPublication val

-- | Preflight or atomically seed Arbitrum One mainnet (42161) Divisions with
-- all verified Discord links and Nov 29 Kernel v4 starting badges.
runDivisionsMainnetSeedDefault
  :: DbPool
  -> EthClient
  -> KernelProfile
  -> Integer
  -> Text
  -> Text
  -> Text
  -> Text
  -> Text
  -> MainnetSeedMode
  -> IO (Either Text MainnetSeedSummary)
runDivisionsMainnetSeedDefault pool client profile chainId transferKeyB64 encryptedLinksB64 badgesUrl expectedLinksSha expectedBadgesSha mode = do
  manager <- newTlsManager
  runDivisionsMainnetSeed
    pool
    client
    manager
    profile
    chainId
    transferKeyB64
    encryptedLinksB64
    badgesUrl
    expectedLinksSha
    expectedBadgesSha
    mode

runDivisionsMainnetSeed
  :: DbPool
  -> EthClient
  -> Manager
  -> KernelProfile
  -> Integer
  -> Text
  -> Text
  -> Text
  -> Text
  -> Text
  -> MainnetSeedMode
  -> IO (Either Text MainnetSeedSummary)
runDivisionsMainnetSeed pool client manager profile chainId transferKeyB64 encryptedLinksB64 badgesUrl expectedLinksSha expectedBadgesSha mode =
  runDivisionsMainnetSeedWithFetcher
    (fetchSeedBadgesFromUrl manager)
    pool
    client
    profile
    chainId
    transferKeyB64
    encryptedLinksB64
    badgesUrl
    expectedLinksSha
    expectedBadgesSha
    mode

runDivisionsMainnetSeedWithFetcher
  :: (Text -> IO (Either Text [SeedBadgeRecord]))
  -> DbPool
  -> EthClient
  -> KernelProfile
  -> Integer
  -> Text
  -> Text
  -> Text
  -> Text
  -> Text
  -> MainnetSeedMode
  -> IO (Either Text MainnetSeedSummary)
runDivisionsMainnetSeedWithFetcher fetchBadges pool client profile chainId transferKeyB64 encryptedLinksB64 badgesUrl expectedLinksSha expectedBadgesSha mode =
  runExceptT $ do
    unless (chainId == 42161 && kpChainId profile == 42161) $
      throwE "divisions-seed-mainnet applies only to Arbitrum One mainnet (42161)"
    transferKey <- ExceptT $ pure $ decodeTransferKey transferKeyB64
    links <- ExceptT $ pure $ decryptSeedLinksBundle transferKey encryptedLinksB64
    badges <- ExceptT $ fetchBadges badgesUrl
    let actualBadgesSha = canonicalBadgesSha256 badges
    unless (T.toLower (T.strip expectedBadgesSha) == actualBadgesSha) $
      throwE $
        "Sepolia final-week badges SHA-256 mismatch: expected "
          <> T.toLower (T.strip expectedBadgesSha)
          <> ", got "
          <> actualBadgesSha

    -- 1. Select pinned safe/latest block and attest Arbitrum One Kernel v4 stack.
    pinnedBlock <- ExceptT $ fetchPinnedBlock client
    let blockNum = rpcBlockNumber pinnedBlock
    _ <-
      ExceptT $
        either (const $ Left "Mainnet Kernel v4 stack attestation failed at pinned block") Right
          <$> attestKernelStackAtBlock profile client blockNum

    -- 2. Re-derive every Discord link's Kernel v4 trading account on Arbitrum One.
    derivedByOwner <- ExceptT $ deriveKernelForOwners profile client blockNum 50 (map slrOwnerWallet links)
    linksWithTrading <-
      ExceptT $ pure $ forM links $ \rec ->
        case Map.lookup (T.toLower (slrOwnerWallet rec)) derivedByOwner of
          Just kernelAddr -> Right (rec, kernelAddr)
          Nothing -> Left "Missing Arbitrum One Kernel v4 derivation for imported Discord link"
    let actualLinksSha = canonicalLinksSha256 linksWithTrading
    unless (T.toLower (T.strip expectedLinksSha) == actualLinksSha) $
      throwE $
        "Derived mainnet links SHA-256 mismatch: expected "
          <> T.toLower (T.strip expectedLinksSha)
          <> ", got "
          <> actualLinksSha

    -- 3. Resolve canonical Arbitrum One boundary blocks for seed week 1796590800.
    baselineBlock <- ExceptT $ resolveBoundaryBlock client blockNum mainnetSeedWeekStart
    closingBlock <- ExceptT $ resolveBoundaryBlock client blockNum (mainnetSeedWeekStart + 5 * 86400)

    -- 4. Re-verify pinned block hash against mid-read reorg.
    recheckBlock <-
      ExceptT $
        either (Left . ("Failed to re-verify pinned block: " <>) . T.pack . show) Right
          <$> ethGetBlockByNumber client blockNum
    unless (T.toLower (rpcBlockHash recheckBlock) == T.toLower (rpcBlockHash pinnedBlock)) $
      throwE "Pinned block hash changed during Arbitrum One verification; retry seed"

    -- 5. Inspect existing mainnet DB state (strictly read-only during preflight).
    (existingLinkIds, seedAlreadyPresent, laterPubExists) <- liftIO $ withDb pool inspectMainnetState
    when_ laterPubExists $
      throwE "Mainnet already has a published Divisions week after 1796590800; refusing to seed"
    let alreadyPresentLinks = length [() | (rec, _) <- linksWithTrading, slrDiscordId rec `Set.member` existingLinkIds]
        newLinksCount = length linksWithTrading - alreadyPresentLinks
    now <- liftIO $ floor <$> getPOSIXTime
    seedPubVal <- ExceptT $ pure $ buildMainnetSeedPublication now baselineBlock closingBlock badges

    let summary =
          MainnetSeedSummary
            { mssPinnedBlock = blockNum
            , mssBaselineBlock = rpcBlockNumber baselineBlock
            , mssClosingBlock = rpcBlockNumber closingBlock
            , mssLinksTotal = length linksWithTrading
            , mssLinksInserted = newLinksCount
            , mssLinksAlreadyPresent = alreadyPresentLinks
            , mssBadgesCount = length badges
            , mssPublicationAlreadySeeded = seedAlreadyPresent
            , mssPublicationSeeded = not seedAlreadyPresent
            , mssLinksSha256 = actualLinksSha
            , mssBadgesSha256 = actualBadgesSha
            }
    case mode of
      SeedPreflight -> pure summary
      SeedApply expectedLinks expectedAccounts appliedBy -> do
        unless (length linksWithTrading == expectedLinks) $
          throwE $
            "Preflight link count mismatch: expected "
              <> T.pack (show expectedLinks)
              <> ", got "
              <> T.pack (show (length linksWithTrading))
        unless (length badges == expectedAccounts) $
          throwE $
            "Preflight badge count mismatch: expected "
              <> T.pack (show expectedAccounts)
              <> ", got "
              <> T.pack (show (length badges))
        unless (not (T.null (T.strip appliedBy))) $
          throwE "APPLIED_BY must not be empty"
        ExceptT $
          withDb pool $ \conn ->
            applyMainnetSeedTransaction
              conn
              linksWithTrading
              (rpcBlockNumber closingBlock)
              seedPubVal
              (length badges)
              (T.strip appliedBy)
        pure summary
  where
    when_ cond action = if cond then action else pure ()

inspectMainnetState :: Connection -> IO (Set.Set Text, Bool, Bool)
inspectMainnetState conn = do
  hasLinksTable <-
    query_ conn "SELECT to_regclass('insights_divisions_links') IS NOT NULL" :: IO [Only Bool]
  existingIds <-
    if hasLinksTable == [Only True]
      then Set.fromList . map (\(Only x) -> x) <$> (query_ conn "SELECT discord_id FROM insights_divisions_links" :: IO [Only Text])
      else pure Set.empty
  hasPubTable <-
    query_ conn "SELECT to_regclass('divisions_publications') IS NOT NULL" :: IO [Only Bool]
  (seedPresent, laterPresent) <-
    if hasPubTable == [Only True]
      then do
        s <-
          query
            conn
            "SELECT EXISTS (SELECT 1 FROM divisions_publications WHERE chain_id = 42161 AND release_router = ? AND week_start = ?)"
            (mainnetV23OrderRouter, mainnetSeedWeekStart)
            :: IO [Only Bool]
        l <-
          query
            conn
            "SELECT EXISTS (SELECT 1 FROM divisions_publications WHERE chain_id = 42161 AND week_start > ?)"
            (Only mainnetSeedWeekStart)
            :: IO [Only Bool]
        pure (s == [Only True], l == [Only True])
      else pure (False, False)
  pure (existingIds, seedPresent, laterPresent)

applyMainnetSeedTransaction
  :: Connection
  -> [(SeedLinkRecord, Text)]
  -> Integer
  -> Value
  -> Int
  -> Text
  -> IO (Either Text ())
applyMainnetSeedTransaction conn linksWithTrading closingBlockNum seedPubVal badgesCount appliedBy =
  withTransaction conn $ runExceptT $ do
    liftIO $ ensureDivisionsSchema conn
    liftIO $ ensureDivisionsLiveSchemaForChain 42161 conn
    _ <-
      liftIO
        ( query_ conn "SELECT discord_id FROM insights_divisions_links FOR UPDATE"
            :: IO [Only Text]
        )
    _ <-
      liftIO
        ( query_ conn "SELECT week_start FROM divisions_publications WHERE chain_id = 42161 FOR UPDATE"
            :: IO [Only Integer]
        )
    later <-
      liftIO
        ( query
            conn
            "SELECT EXISTS (SELECT 1 FROM divisions_publications WHERE chain_id = 42161 AND week_start > ?)"
            (Only mainnetSeedWeekStart)
            :: IO [Only Bool]
        )
    unless (later /= [Only True]) $
      throwE "Mainnet already has a published Divisions week after 1796590800"

    -- 1. Insert verified Discord links idempotently and assert no conflicting existing rows.
    forM_ linksWithTrading $ \(SeedLinkRecord {..}, tradingAccount) -> do
      let owner = T.toLower slrOwnerWallet
          trading = T.toLower tradingAccount
      _ <-
        liftIO $
          execute
            conn
            "INSERT INTO insights_divisions_links \
            \(discord_id, discord_username, owner_wallet, trading_account, rules_version, privacy_version, created_at) \
            \VALUES (?, ?, ?, ?, ?, ?, to_timestamp(?)) \
            \ON CONFLICT (discord_id) DO NOTHING"
            (slrDiscordId, slrDiscordUsername, owner, trading, slrRulesVersion, slrPrivacyVersion, slrCreatedAtEpoch)
      matched <-
        liftIO
          ( query
              conn
              "SELECT EXISTS (\
              \  SELECT 1 FROM insights_divisions_links \
              \  WHERE discord_id = ? AND owner_wallet = ? AND trading_account = ?\
              \)"
              (slrDiscordId, owner, trading)
              :: IO [Only Bool]
          )
      unless (matched == [Only True]) $
        throwE "Existing mainnet insights_divisions_links row conflicts with imported Sepolia link"

    -- 2. Insert starting-badge publication at 1796590800 if not already present.
    alreadySeeded <-
      liftIO
        ( query
            conn
            "SELECT EXISTS (\
            \  SELECT 1 FROM divisions_publications \
            \  WHERE chain_id = 42161 AND release_router = ? AND week_start = ?\
            \)"
            (mainnetV23OrderRouter, mainnetSeedWeekStart)
            :: IO [Only Bool]
        )
    unless (alreadySeeded == [Only True]) $ do
      let encoded = TE.decodeUtf8 (LBS.toStrict (encode seedPubVal))
      inserted <-
        liftIO $
          execute
            conn
            "INSERT INTO divisions_publications (chain_id, release_router, week_start, closing_block, publication) \
            \VALUES (42161, ?, ?, ?, ?::jsonb)"
            (mainnetV23OrderRouter, mainnetSeedWeekStart, closingBlockNum, encoded)
      unless (inserted == 1) $ throwE "Failed to insert mainnet starting-badge publication"
      _ <-
        liftIO $
          execute
            conn
            "INSERT INTO divisions_publication_corrections \
            \(chain_id, release_router, week_start, correction_id, reason, \
            \ previous_publication, corrected_publication, \
            \ migrated_links_count, migrated_accounts_count, applied_by) \
            \VALUES (42161, ?, ?, ?, ?, '{}'::jsonb, ?::jsonb, ?, ?, ?) \
            \ON CONFLICT DO NOTHING"
            ( mainnetV23OrderRouter
            , mainnetSeedWeekStart
            , mainnetSeedCorrectionId
            , "Seed Arbitrum One mainnet Divisions starting badges from final Sepolia Dec 6 (1796590800, v2.2.0) publication" :: Text
            , encoded
            , length linksWithTrading
            , badgesCount
            , appliedBy
            )
      pure ()

fetchPinnedBlock :: EthClient -> IO (Either Text RpcBlock)
fetchPinnedBlock client = do
  eSafe <- ethSafeBlock client
  case eSafe of
    Right blk -> pure (Right blk)
    Left _ -> do
      eLatest <- ethLatestBlock client
      pure $ either (Left . ("Failed to read pinned block: " <>) . T.pack . show) Right eLatest

resolveBoundaryBlock :: EthClient -> Integer -> Integer -> IO (Either Text RpcBlock)
resolveBoundaryBlock client upperBlock targetTs = do
  res <- findLastBlockBeforeTimestamp (ethGetBlockByNumber client) upperBlock targetTs
  pure $ case res of
    Right (Just blk) -> Right blk
    Right Nothing -> Left ("Arbitrum One boundary block unavailable before timestamp " <> T.pack (show targetTs))
    Left err -> Left ("Failed to resolve Arbitrum One boundary block: " <> T.pack (show err))

deriveKernelForOwners
  :: KernelProfile
  -> EthClient
  -> Integer
  -> Int
  -> [Text]
  -> IO (Either Text (Map.Map Text Text))
deriveKernelForOwners profile client blockNum batchSize rawOwners = runExceptT $ do
  let owners = Set.toAscList $ Set.fromList $ map T.toLower rawOwners
  forM_ owners $ \owner ->
    unless (isCanonicalAddress owner) $ throwE "Imported Discord link contains non-canonical owner_wallet"
  pairs <- fmap concat $ forM (chunksOf (max 1 batchSize) owners) $ \batch -> do
    calls <-
      ExceptT $ pure $ forM batch $ \owner -> do
        calldata <-
          either (const $ Left "Failed to encode KernelFactory.getAddress calldata") Right $
            kernelGetAddressCalldata profile owner
        pure $ Multicall.Call (kpFactory profile) True calldata
    results <- ExceptT $ multicallWithRetry client calls blockNum
    unless (length results == length batch) $
      throwE "Multicall3 returned an unexpected number of KernelFactory.getAddress results"
    ExceptT $ pure $ forM (zip batch results) $ \(owner, res) ->
      case (Multicall.resultSuccess res, decodeStrictAddressWord (Multicall.resultData res)) of
        (True, Just kernelAddr) -> Right (owner, kernelAddr)
        _ -> Left "Arbitrum One KernelFactory.getAddress failed for an imported Discord link owner"
  pure (Map.fromList pairs)

multicallWithRetry :: EthClient -> [Multicall.Call] -> Integer -> IO (Either Text [Multicall.CallResult])
multicallWithRetry _ [] _ = pure (Right [])
multicallWithRetry client calls blockNum = go (3 :: Int)
  where
    go attempts = do
      res <- Multicall.multicallAtBlock client calls blockNum
      case res of
        Right out -> pure (Right out)
        Left err
          | attempts > 1 -> go (attempts - 1)
          | otherwise -> pure (Left ("Multicall3 failed after retries: " <> T.pack (show err)))

chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf n xs = let (h, t) = splitAt n xs in h : chunksOf n t
