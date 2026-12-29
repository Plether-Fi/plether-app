module Plether.Referrals
  ( ReferralCodeSource (..)
  , ReferralAttributionStatus (..)
  , ReferralCodeRecord (..)
  , ReferralCodePreview (..)
  , ReferralAttributionResult (..)
  , OwnerAccountResolution (..)
  , VerifiedCodeGenerationRequest (..)
  , ReferralCodeGenerationError (..)
  , ReferralEligibility (..)
  , WalletReferredBy (..)
  , WalletReferralItem (..)
  , WalletReferralsProfile (..)
  , ReferralOverviewStats (..)
  , ReferralLeaderboardRow (..)
  , RecentReferralRow (..)
  , PendingVerificationSummary (..)
  , sourceToText
  , sourceFromText
  , statusToText
  , statusFromText
  , ensureSchema
  , renderReferralCodeMessage
  , verifyReferralCodeSignature
  , lookupLatestPublishedTier
  , lookupActiveCodePreview
  , lookupCodesForAccount
  , lookupCodesForOwnerOrAccount
  , lookupOwnerKnownTradingAccount
  , hasPriorParticipationBefore
  , saveAcceptanceWithReferral
  , createOrGetSelfServiceCode
  , assignPartnerCode
  , listReferralCodesAdmin
  , setPartnerCodeActive
  , getReferralOverview
  , getReferralLeaderboard
  , getRecentReferrals
  , getWalletReferralsProfile
  , processPendingReferralVerifications
  , referralRateLimitAllowed
  ) where

import Control.Exception (SomeException, catch, try)
import Control.Monad (void, when)
import Data.List (find)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (UTCTime, addUTCTime, diffUTCTime, getCurrentTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Database.PostgreSQL.Simple
  ( Connection
  , Only (..)
  , SqlError (..)
  , (:.) (..)
  , execute
  , execute_
  , query
  , withTransaction
  )
import Database.PostgreSQL.Simple.FromRow (FromRow (..), field)
import Database.PostgreSQL.Simple.Types (Binary (..), PGArray (..), Query)
import Plether.Insights.Divisions (isSilverOrHigher)
import Plether.Insights.Registration.Wallet (recoverPersonalSignAddress)
import Plether.Legal.TermsAcceptance
  ( TermsAcceptanceRecord (..)
  , TermsReferralContext (..)
  , VerifiedTermsAcceptance (..)
  , maxSignatureClockSkewSeconds
  , normalizeWalletAddress
  , saveAcceptanceInTx
  )
import Plether.Referrals.Code (generateReferralCode, normalizeReferralCode)
import qualified Data.ByteString as BS

data ReferralCodeSource
  = ReferralSourceSelfService
  | ReferralSourcePartner
  deriving stock (Eq, Show)

sourceToText :: ReferralCodeSource -> Text
sourceToText ReferralSourceSelfService = "self_service"
sourceToText ReferralSourcePartner = "partner"

sourceFromText :: Text -> Maybe ReferralCodeSource
sourceFromText "self_service" = Just ReferralSourceSelfService
sourceFromText "partner" = Just ReferralSourcePartner
sourceFromText _ = Nothing

data ReferralAttributionStatus
  = AttributionPending
  | AttributionAssigned
  | AttributionRejected
  deriving stock (Eq, Show)

statusToText :: ReferralAttributionStatus -> Text
statusToText AttributionPending = "pending"
statusToText AttributionAssigned = "assigned"
statusToText AttributionRejected = "rejected"

statusFromText :: Text -> Maybe ReferralAttributionStatus
statusFromText "pending" = Just AttributionPending
statusFromText "assigned" = Just AttributionAssigned
statusFromText "rejected" = Just AttributionRejected
statusFromText _ = Nothing

data ReferralCodeRecord = ReferralCodeRecord
  { rcrChainId :: Integer
  , rcrCode :: Text
  , rcrSource :: ReferralCodeSource
  , rcrActive :: Bool
  , rcrReferrerOwnerWallet :: Maybe Text
  , rcrReferrerTradingAccount :: Text
  , rcrPartnerLabel :: Maybe Text
  , rcrEligibleTier :: Maybe Text
  , rcrEligibleWeekStart :: Maybe Integer
  , rcrCreatedAt :: UTCTime
  }
  deriving stock (Eq, Show)

data ReferralCodePreview = ReferralCodePreview
  { rcpCode :: Text
  , rcpSource :: ReferralCodeSource
  , rcpPartnerLabel :: Maybe Text
  , rcpReferrerTradingAccount :: Text
  , rcpReferrerDiscordUsername :: Maybe Text
  , rcpReferrerTier :: Maybe Text
  }
  deriving stock (Eq, Show)

data ReferralAttributionResult = ReferralAttributionResult
  { rarStatus :: Text
  , rarCode :: Maybe Text
  , rarReferrerTradingAccount :: Maybe Text
  , rarReferrerDiscordUsername :: Maybe Text
  , rarReferrerPartnerLabel :: Maybe Text
  , rarReason :: Maybe Text
  }
  deriving stock (Eq, Show)

data OwnerAccountResolution
  = OwnerResolutionVerified Text
  | OwnerResolutionContract
  | OwnerResolutionUnavailable Text
  deriving stock (Eq, Show)

data VerifiedCodeGenerationRequest = VerifiedCodeGenerationRequest
  { vcgrChainId :: Integer
  , vcgrOwnerWallet :: Text
  , vcgrSignedMessage :: Text
  , vcgrSignature :: Text
  , vcgrSignedAt :: UTCTime
  }
  deriving stock (Eq, Show)

data ReferralCodeGenerationError
  = CodeGenTierRequired (Maybe Text)
  | CodeGenOwnerWalletIsContract
  | CodeGenVerificationUnavailable
  | CodeGenStorageFailed Text
  deriving stock (Eq, Show)

data ReferralEligibility = ReferralEligibility
  { reOwnerAddress :: Text
  , reTradingAccount :: Maybe Text
  , reCurrentTier :: Maybe Text
  , reEligible :: Bool
  , reCodes :: [ReferralCodeRecord]
  }
  deriving stock (Eq, Show)

data WalletReferredBy = WalletReferredBy
  { wrbTradingAccount :: Text
  , wrbDiscordUsername :: Maybe Text
  , wrbPartnerLabel :: Maybe Text
  , wrbCurrentTier :: Maybe Text
  , wrbCode :: Text
  , wrbAssignedAt :: UTCTime
  }
  deriving stock (Eq, Show)

data WalletReferralItem = WalletReferralItem
  { wriTradingAccount :: Text
  , wriDiscordUsername :: Maybe Text
  , wriCurrentTier :: Maybe Text
  , wriHasTraded :: Bool
  , wriCode :: Text
  , wriAssignedAt :: UTCTime
  }
  deriving stock (Eq, Show)

data WalletReferralsProfile = WalletReferralsProfile
  { wrpAccount :: Text
  , wrpReferredBy :: Maybe WalletReferredBy
  , wrpCurrentTier :: Maybe Text
  , wrpEligible :: Bool
  , wrpCodes :: [ReferralCodeRecord]
  , wrpTotalReferred :: Int
  , wrpActiveReferred :: Int
  , wrpRankedReferred :: Int
  , wrpItems :: [WalletReferralItem]
  }
  deriving stock (Eq, Show)

data ReferralOverviewStats = ReferralOverviewStats
  { rosTotalReferrers :: Int
  , rosTotalReferredWallets :: Int
  , rosActiveReferredTraders :: Int
  , rosRankedReferredTraders :: Int
  , rosSilverEligibleWallets :: Int
  }
  deriving stock (Eq, Show)

data ReferralLeaderboardRow = ReferralLeaderboardRow
  { rlrTradingAccount :: Text
  , rlrDiscordUsername :: Maybe Text
  , rlrPartnerLabel :: Maybe Text
  , rlrCurrentTier :: Maybe Text
  , rlrCodes :: [Text]
  , rlrHasPartnerCode :: Bool
  , rlrReferredCount :: Int
  , rlrActiveReferredCount :: Int
  , rlrRankedReferredCount :: Int
  , rlrLatestReferralAt :: Maybe UTCTime
  }
  deriving stock (Eq, Show)

data RecentReferralRow = RecentReferralRow
  { rrrRefereeTradingAccount :: Text
  , rrrRefereeDiscordUsername :: Maybe Text
  , rrrRefereeTier :: Maybe Text
  , rrrRefereeHasTraded :: Bool
  , rrrReferrerTradingAccount :: Text
  , rrrReferrerDiscordUsername :: Maybe Text
  , rrrReferrerPartnerLabel :: Maybe Text
  , rrrReferrerTier :: Maybe Text
  , rrrCode :: Text
  , rrrAssignedAt :: UTCTime
  }
  deriving stock (Eq, Show)

data PendingVerificationSummary = PendingVerificationSummary
  { pvsScanned :: Int
  , pvsAssigned :: Int
  , pvsRejected :: Int
  , pvsDeferred :: Int
  }
  deriving stock (Eq, Show)

data RawCodeRow = RawCodeRow
  { rawChainId :: Integer
  , rawCode :: Text
  , rawSource :: Text
  , rawActive :: Bool
  , rawOwnerWallet :: Maybe Text
  , rawTradingAccount :: Text
  , rawPartnerLabel :: Maybe Text
  , rawEligibleTier :: Maybe Text
  , rawEligibleWeekStart :: Maybe Integer
  , rawCreatedAt :: UTCTime
  }

instance FromRow RawCodeRow where
  fromRow =
    RawCodeRow
      <$> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field

data RawAdminCodeRow = RawAdminCodeRow
  { racCodeRow :: RawCodeRow
  , racAssignedCount :: Int
  , racPendingCount :: Int
  }

instance FromRow RawAdminCodeRow where
  fromRow = RawAdminCodeRow <$> fromRow <*> field <*> field

data RawLeaderboardRow = RawLeaderboardRow
  { rlbAccount :: Text
  , rlbDiscord :: Maybe Text
  , rlbPartnerLabel :: Maybe Text
  , rlbTier :: Maybe Text
  , rlbCodes :: PGArray Text
  , rlbHasPartner :: Bool
  , rlbReferredCount :: Int
  , rlbActiveReferredCount :: Int
  , rlbRankedReferredCount :: Int
  , rlbLatestReferralAt :: Maybe UTCTime
  }

instance FromRow RawLeaderboardRow where
  fromRow =
    RawLeaderboardRow
      <$> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field

data RawRecentRow = RawRecentRow
  { rrrRawRefAcct :: Text
  , rrrRawRefDisc :: Maybe Text
  , rrrRawRefTier :: Maybe Text
  , rrrRawHasTraded :: Bool
  , rrrRawRrAcct :: Text
  , rrrRawRrDisc :: Maybe Text
  , rrrRawRrPartner :: Maybe Text
  , rrrRawRrTier :: Maybe Text
  , rrrRawCode :: Text
  , rrrRawAssignedAt :: UTCTime
  }

instance FromRow RawRecentRow where
  fromRow =
    RawRecentRow
      <$> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field

toCodeRecord :: RawCodeRow -> Maybe ReferralCodeRecord
toCodeRecord RawCodeRow {..} = do
  src <- sourceFromText rawSource
  pure
    ReferralCodeRecord
      { rcrChainId = rawChainId
      , rcrCode = rawCode
      , rcrSource = src
      , rcrActive = rawActive
      , rcrReferrerOwnerWallet = rawOwnerWallet
      , rcrReferrerTradingAccount = rawTradingAccount
      , rcrPartnerLabel = rawPartnerLabel
      , rcrEligibleTier = rawEligibleTier
      , rcrEligibleWeekStart = rawEligibleWeekStart
      , rcrCreatedAt = rawCreatedAt
      }

ensureSchema :: Connection -> IO ()
ensureSchema connection = withTransaction connection $ do
  _ <- query connection "SELECT 1::int FROM pg_advisory_xact_lock(7433, 1)" () :: IO [Only Int]
  void $
    execute_
      connection
      "CREATE TABLE IF NOT EXISTS referral_codes (\
      \chain_id BIGINT NOT NULL, \
      \code TEXT NOT NULL CHECK (code ~ '^[a-z0-9][a-z0-9_-]{2,31}$'), \
      \source TEXT NOT NULL CHECK (source IN ('self_service', 'partner')), \
      \active BOOLEAN NOT NULL DEFAULT TRUE, \
      \referrer_owner_wallet TEXT CHECK (referrer_owner_wallet IS NULL OR referrer_owner_wallet ~ '^0x[0-9a-f]{40}$'), \
      \referrer_trading_account TEXT NOT NULL CHECK (referrer_trading_account ~ '^0x[0-9a-f]{40}$'), \
      \partner_label TEXT CHECK (partner_label IS NULL OR length(trim(partner_label)) BETWEEN 1 AND 64), \
      \eligible_tier TEXT CHECK (eligible_tier IS NULL OR eligible_tier IN ('Silver', 'Gold', 'Platinum', 'Diamond')), \
      \eligible_week_start BIGINT, \
      \signed_message TEXT CHECK (signed_message IS NULL OR length(signed_message) BETWEEN 1 AND 4096), \
      \signature TEXT CHECK (signature IS NULL OR signature ~ '^0x[0-9a-f]{130}$'), \
      \signed_at TIMESTAMPTZ, \
      \created_at TIMESTAMPTZ NOT NULL DEFAULT now(), \
      \PRIMARY KEY (chain_id, code), \
      \CHECK (\
      \  (source = 'self_service' \
      \    AND active = TRUE \
      \    AND referrer_owner_wallet IS NOT NULL \
      \    AND eligible_tier IS NOT NULL \
      \    AND eligible_week_start IS NOT NULL \
      \    AND signed_message IS NOT NULL \
      \    AND signature IS NOT NULL \
      \    AND signed_at IS NOT NULL) \
      \  OR source = 'partner'))"
  void $
    execute_
      connection
      "CREATE UNIQUE INDEX IF NOT EXISTS idx_referral_codes_self_service_owner \
      \ON referral_codes (chain_id, referrer_owner_wallet) WHERE source = 'self_service'"
  void $
    execute_
      connection
      "CREATE UNIQUE INDEX IF NOT EXISTS idx_referral_codes_self_service_trading_account \
      \ON referral_codes (chain_id, referrer_trading_account) WHERE source = 'self_service'"
  void $
    execute_
      connection
      "CREATE INDEX IF NOT EXISTS idx_referral_codes_referrer_trading_account \
      \ON referral_codes (chain_id, referrer_trading_account)"
  void $
    execute_
      connection
      "CREATE INDEX IF NOT EXISTS idx_referral_codes_referrer_owner_wallet \
      \ON referral_codes (chain_id, referrer_owner_wallet) WHERE referrer_owner_wallet IS NOT NULL"
  void $
    execute_
      connection
      "CREATE TABLE IF NOT EXISTS referral_attributions (\
      \chain_id BIGINT NOT NULL, \
      \referee_owner_wallet TEXT NOT NULL CHECK (referee_owner_wallet ~ '^0x[0-9a-f]{40}$'), \
      \referee_trading_account TEXT CHECK (referee_trading_account IS NULL OR referee_trading_account ~ '^0x[0-9a-f]{40}$'), \
      \code TEXT NOT NULL CHECK (code ~ '^[a-z0-9][a-z0-9_-]{2,31}$'), \
      \referrer_owner_wallet TEXT CHECK (referrer_owner_wallet IS NULL OR referrer_owner_wallet ~ '^0x[0-9a-f]{40}$'), \
      \referrer_trading_account TEXT NOT NULL CHECK (referrer_trading_account ~ '^0x[0-9a-f]{40}$'), \
      \terms_version TEXT NOT NULL CHECK (length(terms_version) BETWEEN 1 AND 64), \
      \status TEXT NOT NULL CHECK (status IN ('pending', 'assigned', 'rejected')), \
      \rejection_reason TEXT CHECK (rejection_reason IS NULL OR rejection_reason IN (\
      \  'existing_user', 'self_referral', 'inactive_code', 'owner_wallet_is_contract', \
      \  'trading_account_already_attributed', 'verification_expired')), \
      \verification_attempts INTEGER NOT NULL DEFAULT 0 CHECK (verification_attempts >= 0), \
      \last_verification_error TEXT, \
      \next_retry_at TIMESTAMPTZ, \
      \terms_signed_at TIMESTAMPTZ NOT NULL, \
      \created_at TIMESTAMPTZ NOT NULL DEFAULT now(), \
      \verified_at TIMESTAMPTZ, \
      \PRIMARY KEY (chain_id, referee_owner_wallet), \
      \FOREIGN KEY (chain_id, code) REFERENCES referral_codes (chain_id, code), \
      \FOREIGN KEY (referee_owner_wallet, terms_version) REFERENCES legal_terms_acceptances (wallet_address, terms_version), \
      \CHECK (\
      \  (status = 'pending' AND verified_at IS NULL AND rejection_reason IS NULL) \
      \  OR (status = 'assigned' \
      \      AND referee_trading_account IS NOT NULL \
      \      AND verified_at IS NOT NULL \
      \      AND rejection_reason IS NULL \
      \      AND (referrer_owner_wallet IS NULL OR referee_owner_wallet <> referrer_owner_wallet) \
      \      AND referee_trading_account <> referrer_trading_account) \
      \  OR (status = 'rejected' \
      \      AND verified_at IS NOT NULL \
      \      AND rejection_reason IS NOT NULL)))"
  void $
    execute_
      connection
      "CREATE UNIQUE INDEX IF NOT EXISTS idx_referral_attributions_assigned_trading_account \
      \ON referral_attributions (chain_id, referee_trading_account) WHERE status = 'assigned'"
  void $
    execute_
      connection
      "CREATE INDEX IF NOT EXISTS idx_referral_attributions_assigned_referrer \
      \ON referral_attributions (chain_id, referrer_trading_account, verified_at DESC) WHERE status = 'assigned'"
  void $
    execute_
      connection
      "CREATE INDEX IF NOT EXISTS idx_referral_attributions_assigned_recent \
      \ON referral_attributions (chain_id, verified_at DESC) WHERE status = 'assigned'"
  void $
    execute_
      connection
      "CREATE INDEX IF NOT EXISTS idx_referral_attributions_pending_retry \
      \ON referral_attributions (chain_id, next_retry_at) WHERE status = 'pending'"
  void $
    execute_
      connection
      "CREATE TABLE IF NOT EXISTS referral_rate_limits (\
      \scope_digest BYTEA NOT NULL CHECK (octet_length(scope_digest) = 32), \
      \window_epoch_minute BIGINT NOT NULL CHECK (window_epoch_minute >= 0), \
      \request_count INTEGER NOT NULL CHECK (request_count > 0), \
      \updated_at TIMESTAMPTZ NOT NULL DEFAULT now(), \
      \PRIMARY KEY (scope_digest, window_epoch_minute))"

renderReferralCodeMessage :: Integer -> Text -> Integer -> Either Text Text
renderReferralCodeMessage chainId rawWallet signedAtEpoch = do
  wallet <- normalizeWalletAddress rawWallet
  if chainId <= 0
    then Left "Chain ID is invalid."
    else if signedAtEpoch <= 0
      then Left "Signature timestamp is invalid."
      else
        Right $
          T.intercalate
            "\n"
            [ "Plether Referral Program Code Generation"
            , ""
            , "Wallet: " <> wallet
            , "Chain ID: " <> T.pack (show chainId)
            , "Action: Generate permanent affiliate referral code"
            , "Signed At: " <> formatIsoUtc signedAtEpoch
            , ""
            , "This signature is offchain and does not trigger a blockchain transaction or cost gas."
            ]

verifyReferralCodeSignature
  :: Integer
  -> Integer
  -> Text
  -> Integer
  -> Integer
  -> Text
  -> IO (Either Text VerifiedCodeGenerationRequest)
verifyReferralCodeSignature nowEpoch expectedChainId rawWallet suppliedChainId signedAtEpoch rawSignature
  | suppliedChainId /= expectedChainId =
      pure $ Left "Referral code signature chain ID does not match this network."
  | signedAtEpoch <= 0 || abs (nowEpoch - signedAtEpoch) > maxSignatureClockSkewSeconds =
      pure $ Left "Signature timestamp is expired or out of sync. Please sign again."
  | otherwise =
      case normalizeWalletAddress rawWallet of
        Left err -> pure $ Left err
        Right wallet ->
          case renderReferralCodeMessage suppliedChainId wallet signedAtEpoch of
            Left err -> pure $ Left err
            Right message -> do
              let normalizedSignature = T.toLower $ T.strip rawSignature
              recovered <- recoverPersonalSignAddress message normalizedSignature
              pure $ case recovered of
                Left err -> Left err
                Right signer
                  | signer /= wallet -> Left "Signature does not match the connected wallet address."
                  | otherwise ->
                      Right
                        VerifiedCodeGenerationRequest
                          { vcgrChainId = suppliedChainId
                          , vcgrOwnerWallet = wallet
                          , vcgrSignedMessage = message
                          , vcgrSignature = normalizedSignature
                          , vcgrSignedAt = posixSecondsToUTCTime $ fromInteger signedAtEpoch
                          }

tableExists :: Connection -> Text -> IO Bool
tableExists conn tableName = do
  rows <-
    query
      conn
      "SELECT to_regclass(?) IS NOT NULL"
      (Only ("public." <> tableName)) :: IO [Only Bool]
  pure $ case rows of
    [Only True] -> True
    _ -> False

lookupLatestPublishedTier :: Connection -> Integer -> Text -> IO (Maybe (Text, Integer))
lookupLatestPublishedTier conn chainId rawTradingAccount = do
  hasPub <- tableExists conn "divisions_publications"
  hasWeeks <- tableExists conn "divisions_weeks"
  if not (hasPub && hasWeeks)
    then pure Nothing
    else do
      let account = T.toLower $ T.strip rawTradingAccount
      rows <-
        query
          conn
          "WITH latest_pub AS (\
          \  SELECT p.week_start, p.publication \
          \  FROM divisions_publications p \
          \  JOIN divisions_weeks w \
          \    ON w.chain_id = p.chain_id \
          \   AND w.week_start = p.week_start \
          \   AND w.release_router = p.release_router \
          \  WHERE p.chain_id = ? \
          \  ORDER BY p.week_start DESC \
          \  LIMIT 1\
          \) \
          \SELECT elem->>'tier', lp.week_start \
          \FROM latest_pub lp, \
          \     LATERAL jsonb_array_elements(COALESCE(lp.publication->'standings', '[]'::jsonb)) AS elem \
          \WHERE LOWER(elem->>'address') = ? \
          \LIMIT 1"
          (chainId, account) :: IO [(Text, Integer)]
      pure $ find (const True) rows

lookupDiscordHandleByTradingAccount :: Connection -> Text -> IO (Maybe Text)
lookupDiscordHandleByTradingAccount conn tradingAccount = do
  hasLinks <- tableExists conn "insights_divisions_links"
  if not hasLinks
    then pure Nothing
    else do
      rows <-
        query
          conn
          "SELECT discord_username FROM insights_divisions_links \
          \WHERE LOWER(trading_account) = ? LIMIT 1"
          (Only (T.toLower $ T.strip tradingAccount)) :: IO [Only Text]
      pure $ case rows of
        (Only h : _) -> Just h
        [] -> Nothing

lookupCodeRow :: Connection -> Integer -> Text -> IO (Maybe ReferralCodeRecord)
lookupCodeRow conn chainId code = do
  rows <-
    query
      conn
      "SELECT chain_id, code, source, active, referrer_owner_wallet, referrer_trading_account, \
      \       partner_label, eligible_tier, eligible_week_start, created_at \
      \FROM referral_codes WHERE chain_id = ? AND code = ? LIMIT 1"
      (chainId, code) :: IO [RawCodeRow]
  pure $ find (const True) [rec | r <- rows, Just rec <- [toCodeRecord r]]

lookupActiveCodePreview :: Connection -> Integer -> Text -> IO (Maybe ReferralCodePreview)
lookupActiveCodePreview conn chainId rawCode =
  case normalizeReferralCode rawCode of
    Left _ -> pure Nothing
    Right code -> do
      mRow <- lookupCodeRow conn chainId code
      case mRow of
        Just ReferralCodeRecord {..} | rcrActive -> do
          discordHandle <- lookupDiscordHandleByTradingAccount conn rcrReferrerTradingAccount
          mTier <- fmap fst <$> lookupLatestPublishedTier conn chainId rcrReferrerTradingAccount
          pure $
            Just
              ReferralCodePreview
                { rcpCode = rcrCode
                , rcpSource = rcrSource
                , rcpPartnerLabel = rcrPartnerLabel
                , rcpReferrerTradingAccount = rcrReferrerTradingAccount
                , rcpReferrerDiscordUsername = discordHandle
                , rcpReferrerTier = mTier
                }
        _ -> pure Nothing

lookupCodesForAccount :: Connection -> Integer -> Text -> IO [ReferralCodeRecord]
lookupCodesForAccount conn chainId tradingAccount = do
  rows <-
    query
      conn
      "SELECT chain_id, code, source, active, referrer_owner_wallet, referrer_trading_account, \
      \       partner_label, eligible_tier, eligible_week_start, created_at \
      \FROM referral_codes \
      \WHERE chain_id = ? AND referrer_trading_account = ? \
      \ORDER BY active DESC, CASE WHEN source = 'partner' THEN 0 ELSE 1 END, created_at ASC"
      (chainId, T.toLower $ T.strip tradingAccount) :: IO [RawCodeRow]
  pure [rec | row <- rows, Just rec <- [toCodeRecord row]]

lookupCodesForOwnerOrAccount :: Connection -> Integer -> Text -> Maybe Text -> IO [ReferralCodeRecord]
lookupCodesForOwnerOrAccount conn chainId ownerWallet mTradingAccount = do
  rows <-
    case mTradingAccount of
      Just tradingAccount ->
        query
          conn
          "SELECT chain_id, code, source, active, referrer_owner_wallet, referrer_trading_account, \
          \       partner_label, eligible_tier, eligible_week_start, created_at \
          \FROM referral_codes \
          \WHERE chain_id = ? AND (referrer_owner_wallet = ? OR referrer_trading_account = ?) \
          \ORDER BY active DESC, CASE WHEN source = 'partner' THEN 0 ELSE 1 END, created_at ASC"
          (chainId, ownerWallet, tradingAccount) :: IO [RawCodeRow]
      Nothing ->
        query
          conn
          "SELECT chain_id, code, source, active, referrer_owner_wallet, referrer_trading_account, \
          \       partner_label, eligible_tier, eligible_week_start, created_at \
          \FROM referral_codes \
          \WHERE chain_id = ? AND (referrer_owner_wallet = ? OR referrer_trading_account = ?) \
          \ORDER BY active DESC, CASE WHEN source = 'partner' THEN 0 ELSE 1 END, created_at ASC"
          (chainId, ownerWallet, ownerWallet) :: IO [RawCodeRow]
  pure [rec | row <- rows, Just rec <- [toCodeRecord row]]

-- | Fast DB-only owner -> trading account lookup before falling back to RPC.
lookupOwnerKnownTradingAccount :: Connection -> Integer -> Text -> IO (Maybe Text)
lookupOwnerKnownTradingAccount conn chainId ownerWallet = do
  fromCodes <-
    query
      conn
      "SELECT referrer_trading_account FROM referral_codes \
      \WHERE chain_id = ? AND referrer_owner_wallet = ? \
      \ORDER BY created_at DESC LIMIT 1"
      (chainId, ownerWallet) :: IO [Only Text]
  case fromCodes of
    (Only addr : _) -> pure (Just addr)
    [] -> do
      hasLinks <- tableExists conn "insights_divisions_links"
      fromLinks <-
        if not hasLinks
          then pure []
          else
            query
              conn
              "SELECT LOWER(trading_account) FROM insights_divisions_links \
              \WHERE LOWER(owner_wallet) = ? LIMIT 1"
              (Only ownerWallet) :: IO [Only Text]
      case fromLinks of
        (Only addr : _) -> pure (Just addr)
        [] -> do
          hasPreps <- tableExists conn "aa_kernel_preparations"
          if not hasPreps
            then pure Nothing
            else do
              fromPreps <-
                query
                  conn
                  "SELECT LOWER(sender) FROM aa_kernel_preparations \
                  \WHERE chain_id = ? AND LOWER(owner_address) = ? \
                  \ORDER BY created_at DESC LIMIT 1"
                  (chainId, ownerWallet) :: IO [Only Text]
              pure $ case fromPreps of
                (Only addr : _) -> Just addr
                [] -> Nothing

-- | Concrete, timestamp-bounded prior participation check evaluated strictly as of signup cutoff.
-- Explicitly EXCLUDES unsigned aa_kernel_preparations and expired sponsorship attempts so
-- users who merely simulated or cancelled an op are not unfairly disqualified.
hasPriorParticipationBefore :: Connection -> Integer -> Text -> Text -> UTCTime -> IO Bool
hasPriorParticipationBefore conn chainId ownerWallet tradingAccount cutoff = do
  let cutoffEpoch :: Integer
      cutoffEpoch = floor (utcTimeToPOSIXSeconds cutoff)
  checkTable "aa_kernel_operations"
    ( \c ->
        query
          c
          "SELECT EXISTS (\
          \  SELECT 1 FROM aa_kernel_operations \
          \  WHERE chain_id = ? AND LOWER(sender) = ? \
          \    AND status IN ('included', 'nonce_consumed') \
          \    AND created_at < ?)"
          (chainId, tradingAccount, cutoff)
    )
    ||^ checkTable
      "perps_orders"
      ( \c ->
          query
            c
            "SELECT EXISTS (\
            \  SELECT 1 FROM perps_orders \
            \  WHERE chain_id = ? AND LOWER(account) = ? \
            \    AND COALESCE(commit_timestamp, terminal_timestamp) < ?)"
            (chainId, tradingAccount, cutoffEpoch)
      )
    ||^ checkTable
      "perps_account_activity"
      ( \c ->
          query
            c
            "SELECT EXISTS (\
            \  SELECT 1 FROM perps_account_activity \
            \  WHERE chain_id = ? AND LOWER(account) = ? \
            \    AND timestamp < ?)"
            (chainId, tradingAccount, cutoffEpoch)
      )
    ||^ checkTable
      "vault_request_events"
      ( \c ->
          query
            c
            "SELECT EXISTS (\
            \  SELECT 1 FROM vault_request_events \
            \  WHERE chain_id = ? \
            \    AND (LOWER(owner_address) = ? OR LOWER(controller_address) = ?) \
            \    AND block_timestamp < ?)"
            (chainId, ownerWallet, ownerWallet, cutoffEpoch)
      )
    ||^ checkTable
      "insights_divisions_links"
      ( \c ->
          query
            c
            "SELECT EXISTS (\
            \  SELECT 1 FROM insights_divisions_links \
            \  WHERE (LOWER(owner_wallet) = ? OR LOWER(trading_account) = ?) \
            \    AND created_at < ?)"
            (ownerWallet, tradingAccount, cutoff)
      )
    ||^ checkDivisionsPrior cutoffEpoch
  where
    checkTable :: Text -> (Connection -> IO [Only Bool]) -> IO Bool
    checkTable tbl runQ = do
      exists <- tableExists conn tbl
      if not exists
        then pure False
        else do
          rows <- runQ conn
          pure $ case rows of
            [Only True] -> True
            _ -> False

    checkDivisionsPrior :: Integer -> IO Bool
    checkDivisionsPrior cutoffEpoch = do
      hasPub <- tableExists conn "divisions_publications"
      hasWeeks <- tableExists conn "divisions_weeks"
      if not (hasPub && hasWeeks)
        then pure False
        else do
          rows <-
            query
              conn
              "SELECT EXISTS (\
              \  SELECT 1 \
              \  FROM divisions_publications p \
              \  JOIN divisions_weeks w \
              \    ON w.chain_id = p.chain_id \
              \   AND w.week_start = p.week_start \
              \   AND w.release_router = p.release_router \
              \  CROSS JOIN LATERAL jsonb_array_elements(COALESCE(p.publication->'standings', '[]'::jsonb)) AS elem \
              \  WHERE p.chain_id = ? AND p.week_start < ? \
              \    AND LOWER(elem->>'address') = ?)"
              (chainId, cutoffEpoch, tradingAccount) :: IO [Only Bool]
          pure $ case rows of
            [Only True] -> True
            _ -> False

    (||^) :: IO Bool -> IO Bool -> IO Bool
    a ||^ b = do
      r <- a
      if r then pure True else b
    infixr 2 ||^

-- | Atomically save a verified Terms acceptance and, ONLY when this exact transaction
-- creates the wallet's first-ever legal_terms_acceptances row, evaluate and record
-- the 3-state referral attribution (pending / assigned / rejected).
-- Terms acceptance ALWAYS succeeds even if the referral code is invalid, inactive,
-- self-referred, ineligible, or pending RPC verification.
saveAcceptanceWithReferral
  :: Connection
  -> Integer
  -> VerifiedTermsAcceptance
  -> Maybe OwnerAccountResolution
  -> IO (TermsAcceptanceRecord, ReferralAttributionResult)
saveAcceptanceWithReferral conn defaultChainId verified mResolution =
  withTransaction conn $ do
    (record, insertedFirstAcceptance) <- saveAcceptanceInTx conn verified
    let wallet = tarWalletAddress record
    case vtaReferral verified of
      Nothing -> do
        mExisting <- lookupExistingAttributionResult conn defaultChainId wallet
        pure
          ( record
          , fromMaybe
              (ReferralAttributionResult "none" Nothing Nothing Nothing Nothing Nothing)
              mExisting
          )
      Just TermsReferralContext {..}
        | not insertedFirstAcceptance -> do
            mExisting <- lookupExistingAttributionResult conn trcChainId wallet
            pure
              ( record
              , fromMaybe
                  (ReferralAttributionResult "already_accepted" Nothing Nothing Nothing Nothing (Just "existing_terms_acceptance"))
                  mExisting
              )
        | otherwise -> do
            mCode <- lookupCodeRow conn trcChainId trcReferralCode
            case mCode of
              Nothing ->
                pure
                  ( record
                  , ReferralAttributionResult "rejected" (Just trcReferralCode) Nothing Nothing Nothing (Just "invalid_code")
                  )
              Just codeRow -> do
                let cutoff = min (tarSignedAt record) (tarAcceptedAt record)
                result <-
                  recordAttributionForFirstAcceptanceInTx
                    conn
                    record
                    codeRow
                    cutoff
                    (fromMaybe (OwnerResolutionUnavailable "Kernel account verification was not executed") mResolution)
                pure (record, result)

lookupExistingAttributionResult :: Connection -> Integer -> Text -> IO (Maybe ReferralAttributionResult)
lookupExistingAttributionResult conn chainId ownerWallet = do
  rows <-
    query
      conn
      "SELECT ra.status, ra.code, ra.referrer_trading_account, ra.rejection_reason, rc.partner_label \
      \FROM referral_attributions ra \
      \JOIN referral_codes rc ON rc.chain_id = ra.chain_id AND rc.code = ra.code \
      \WHERE ra.chain_id = ? AND ra.referee_owner_wallet = ? LIMIT 1"
      (chainId, ownerWallet) :: IO [(Text, Text, Text, Maybe Text, Maybe Text)]
  case rows of
    [] -> pure Nothing
    ((st, code, refAccount, reason, partnerLabel) : _) -> do
      discord <-
        if st == "assigned"
          then lookupDiscordHandleByTradingAccount conn refAccount
          else pure Nothing
      pure $
        Just
          ReferralAttributionResult
            { rarStatus = st
            , rarCode = Just code
            , rarReferrerTradingAccount = if st == "assigned" then Just refAccount else Nothing
            , rarReferrerDiscordUsername = discord
            , rarReferrerPartnerLabel = if st == "assigned" then partnerLabel else Nothing
            , rarReason = reason
            }

recordAttributionForFirstAcceptanceInTx
  :: Connection
  -> TermsAcceptanceRecord
  -> ReferralCodeRecord
  -> UTCTime
  -> OwnerAccountResolution
  -> IO ReferralAttributionResult
recordAttributionForFirstAcceptanceInTx conn termsRecord codeRow cutoff resolution = do
  let chainId = rcrChainId codeRow
      refereeOwner = tarWalletAddress termsRecord
      referrerOwner = rcrReferrerOwnerWallet codeRow
      referrerTrading = rcrReferrerTradingAccount codeRow
      code = rcrCode codeRow
      termsVersion = tarTermsVersion termsRecord
      termsSignedAt = tarSignedAt termsRecord

  if not (rcrActive codeRow)
    then insertRejected "inactive_code" Nothing
    else if referrerOwner == Just refereeOwner
      then insertRejected "self_referral" Nothing
      else case resolution of
        OwnerResolutionContract ->
          insertRejected "owner_wallet_is_contract" Nothing
        OwnerResolutionUnavailable errMsg -> do
          void $
            execute
              conn
              "INSERT INTO referral_attributions \
              \  (chain_id, referee_owner_wallet, referee_trading_account, code, referrer_owner_wallet, \
              \   referrer_trading_account, terms_version, status, rejection_reason, \
              \   verification_attempts, last_verification_error, next_retry_at, terms_signed_at, verified_at) \
              \VALUES (?, ?, NULL, ?, ?, ?, ?, 'pending', NULL, 1, ?, now() + interval '30 seconds', ?, NULL) \
              \ON CONFLICT (chain_id, referee_owner_wallet) DO NOTHING"
              (chainId, refereeOwner, code, referrerOwner, referrerTrading, termsVersion, T.take 256 errMsg, termsSignedAt)
          pure
            ReferralAttributionResult
              { rarStatus = "pending"
              , rarCode = Just code
              , rarReferrerTradingAccount = Nothing
              , rarReferrerDiscordUsername = Nothing
              , rarReferrerPartnerLabel = Nothing
              , rarReason = Nothing
              }
        OwnerResolutionVerified refereeTrading ->
          if refereeTrading == referrerTrading
            then insertRejected "self_referral" (Just refereeTrading)
            else do
              priorUser <- hasPriorParticipationBefore conn chainId refereeOwner refereeTrading cutoff
              if priorUser
                then insertRejected "existing_user" (Just refereeTrading)
                else do
                  alreadyClaimed <- tradingAccountAlreadyAssigned conn chainId refereeTrading
                  if alreadyClaimed
                    then insertRejected "trading_account_already_attributed" (Just refereeTrading)
                    else do
                      inserted <-
                        query
                          conn
                          "INSERT INTO referral_attributions \
                          \  (chain_id, referee_owner_wallet, referee_trading_account, code, referrer_owner_wallet, \
                          \   referrer_trading_account, terms_version, status, rejection_reason, \
                          \   verification_attempts, last_verification_error, next_retry_at, terms_signed_at, verified_at) \
                          \VALUES (?, ?, ?, ?, ?, ?, ?, 'assigned', NULL, 1, NULL, NULL, ?, now()) \
                          \ON CONFLICT DO NOTHING \
                          \RETURNING code"
                          (chainId, refereeOwner, refereeTrading, code, referrerOwner, referrerTrading, termsVersion, termsSignedAt)
                          :: IO [Only Text]
                      case inserted of
                        (_ : _) -> do
                          discord <- lookupDiscordHandleByTradingAccount conn referrerTrading
                          pure
                            ReferralAttributionResult
                              { rarStatus = "assigned"
                              , rarCode = Just code
                              , rarReferrerTradingAccount = Just referrerTrading
                              , rarReferrerDiscordUsername = discord
                              , rarReferrerPartnerLabel = rcrPartnerLabel codeRow
                              , rarReason = Nothing
                              }
                        [] ->
                          insertRejected "trading_account_already_attributed" (Just refereeTrading)
  where
    insertRejected :: Text -> Maybe Text -> IO ReferralAttributionResult
    insertRejected reason mTrading = do
      void $
        execute
          conn
          "INSERT INTO referral_attributions \
          \  (chain_id, referee_owner_wallet, referee_trading_account, code, referrer_owner_wallet, \
          \   referrer_trading_account, terms_version, status, rejection_reason, \
          \   verification_attempts, last_verification_error, next_retry_at, terms_signed_at, verified_at) \
          \VALUES (?, ?, ?, ?, ?, ?, ?, 'rejected', ?, 1, NULL, NULL, ?, now()) \
          \ON CONFLICT (chain_id, referee_owner_wallet) DO NOTHING"
          ( rcrChainId codeRow
          , tarWalletAddress termsRecord
          , mTrading
          , rcrCode codeRow
          , rcrReferrerOwnerWallet codeRow
          , rcrReferrerTradingAccount codeRow
          , tarTermsVersion termsRecord
          , reason
          , tarSignedAt termsRecord
          )
      pure
        ReferralAttributionResult
          { rarStatus = "rejected"
          , rarCode = Just (rcrCode codeRow)
          , rarReferrerTradingAccount = Nothing
          , rarReferrerDiscordUsername = Nothing
          , rarReferrerPartnerLabel = Nothing
          , rarReason = Just reason
          }

tradingAccountAlreadyAssigned :: Connection -> Integer -> Text -> IO Bool
tradingAccountAlreadyAssigned conn chainId tradingAccount = do
  rows <-
    query
      conn
      "SELECT EXISTS (\
      \  SELECT 1 FROM referral_attributions \
      \  WHERE chain_id = ? AND referee_trading_account = ? AND status = 'assigned')"
      (chainId, tradingAccount) :: IO [Only Bool]
  pure $ case rows of
    [Only True] -> True
    _ -> False

-- | Self-service Silver+ affiliate code creation (idempotent).
-- If the trader already generated a self-service code, returns it permanently
-- even if they have since demoted below Silver. If no self-service code exists,
-- requires current published tier >= Silver.
createOrGetSelfServiceCode
  :: Connection
  -> VerifiedCodeGenerationRequest
  -> OwnerAccountResolution
  -> IO (Either ReferralCodeGenerationError ReferralCodeRecord)
createOrGetSelfServiceCode conn VerifiedCodeGenerationRequest {..} resolution = do
  existingByOwner <- lookupSelfServiceCodeByOwner conn vcgrChainId vcgrOwnerWallet
  case existingByOwner of
    Just existing -> pure (Right existing)
    Nothing ->
      case resolution of
        OwnerResolutionContract -> pure (Left CodeGenOwnerWalletIsContract)
        OwnerResolutionUnavailable _ -> pure (Left CodeGenVerificationUnavailable)
        OwnerResolutionVerified tradingAccount -> do
          existingByTrading <- lookupSelfServiceCodeByTrading conn vcgrChainId tradingAccount
          case existingByTrading of
            Just existing -> pure (Right existing)
            Nothing -> do
              mTier <- lookupLatestPublishedTier conn vcgrChainId tradingAccount
              case mTier of
                Just (tier, weekStart) | isSilverOrHigher tier ->
                  insertGeneratedSelfServiceCode conn vcgrChainId vcgrOwnerWallet tradingAccount tier weekStart vcgrSignedMessage vcgrSignature vcgrSignedAt 5
                Just (tier, _) -> pure (Left $ CodeGenTierRequired (Just tier))
                Nothing -> pure (Left $ CodeGenTierRequired Nothing)

lookupSelfServiceCodeByOwner :: Connection -> Integer -> Text -> IO (Maybe ReferralCodeRecord)
lookupSelfServiceCodeByOwner conn chainId ownerWallet = do
  rows <-
    query
      conn
      "SELECT chain_id, code, source, active, referrer_owner_wallet, referrer_trading_account, \
      \       partner_label, eligible_tier, eligible_week_start, created_at \
      \FROM referral_codes \
      \WHERE chain_id = ? AND referrer_owner_wallet = ? AND source = 'self_service' LIMIT 1"
      (chainId, ownerWallet) :: IO [RawCodeRow]
  pure $ find (const True) [rec | r <- rows, Just rec <- [toCodeRecord r]]

lookupSelfServiceCodeByTrading :: Connection -> Integer -> Text -> IO (Maybe ReferralCodeRecord)
lookupSelfServiceCodeByTrading conn chainId tradingAccount = do
  rows <-
    query
      conn
      "SELECT chain_id, code, source, active, referrer_owner_wallet, referrer_trading_account, \
      \       partner_label, eligible_tier, eligible_week_start, created_at \
      \FROM referral_codes \
      \WHERE chain_id = ? AND referrer_trading_account = ? AND source = 'self_service' LIMIT 1"
      (chainId, tradingAccount) :: IO [RawCodeRow]
  pure $ find (const True) [rec | r <- rows, Just rec <- [toCodeRecord r]]

insertGeneratedSelfServiceCode
  :: Connection
  -> Integer
  -> Text
  -> Text
  -> Text
  -> Integer
  -> Text
  -> Text
  -> UTCTime
  -> Int
  -> IO (Either ReferralCodeGenerationError ReferralCodeRecord)
insertGeneratedSelfServiceCode _ _ _ _ _ _ _ _ _ retries | retries <= 0 =
  pure $ Left (CodeGenStorageFailed "Exhausted code generation retries.")
insertGeneratedSelfServiceCode conn chainId ownerWallet tradingAccount tier weekStart signedMessage signature signedAt retries = do
  code <- generateReferralCode
  eInserted <-
    try $
      withTransaction conn $ do
        rows <-
          query
            conn
            "INSERT INTO referral_codes \
            \  (chain_id, code, source, active, referrer_owner_wallet, referrer_trading_account, \
            \   partner_label, eligible_tier, eligible_week_start, signed_message, signature, signed_at) \
            \VALUES (?, ?, 'self_service', TRUE, ?, ?, NULL, ?, ?, ?, ?, ?) \
            \ON CONFLICT DO NOTHING \
            \RETURNING chain_id, code, source, active, referrer_owner_wallet, referrer_trading_account, \
            \          partner_label, eligible_tier, eligible_week_start, created_at"
            (chainId, code, ownerWallet, tradingAccount, tier, weekStart, signedMessage, signature, signedAt)
            :: IO [RawCodeRow]
        case rows of
          (r : _) -> pure (toCodeRecord r)
          [] -> lookupSelfServiceCodeByTrading conn chainId tradingAccount
  case eInserted of
    Left (err :: SqlError) -> pure $ Left (CodeGenStorageFailed $ TE.decodeUtf8 $ sqlErrorMsg err)
    Right (Just rec) -> pure (Right rec)
    Right Nothing ->
      insertGeneratedSelfServiceCode conn chainId ownerWallet tradingAccount tier weekStart signedMessage signature signedAt (retries - 1)

-- | Operator / partner custom code assignment (works for any wallet/partner even without Silver).
assignPartnerCode
  :: Connection
  -> Integer
  -> Text
  -> Maybe Text
  -> Text
  -> Maybe Text
  -> IO (Either Text ReferralCodeRecord)
assignPartnerCode conn chainId rawCode mRawOwner rawTrading mRawLabel =
  case normalizeReferralCode rawCode of
    Left err -> pure (Left err)
    Right code ->
      case normalizeWalletAddress rawTrading of
        Left err -> pure (Left $ "Trading account address is invalid: " <> err)
        Right tradingAccount -> do
          let eOwner = maybe (Right Nothing) (fmap Just . normalizeWalletAddress) mRawOwner
              cleanedLabel = mRawLabel >>= (\v -> let t = T.strip v in if T.null t then Nothing else Just t)
          case eOwner of
            Left err -> pure (Left $ "Owner wallet address is invalid: " <> err)
            Right mOwner
              | maybe False (\lbl -> T.length lbl > 64) cleanedLabel ->
                  pure (Left "Partner label must be at most 64 characters.")
              | otherwise -> do
                  existing <- lookupCodeRow conn chainId code
                  case existing of
                    Just _ -> pure (Left $ "Referral code '" <> code <> "' is already assigned on this chain.")
                    Nothing -> do
                      rows <-
                        query
                          conn
                          "INSERT INTO referral_codes \
                          \  (chain_id, code, source, active, referrer_owner_wallet, referrer_trading_account, \
                          \   partner_label, eligible_tier, eligible_week_start, signed_message, signature, signed_at) \
                          \VALUES (?, ?, 'partner', TRUE, ?, ?, ?, NULL, NULL, NULL, NULL, NULL) \
                          \RETURNING chain_id, code, source, active, referrer_owner_wallet, referrer_trading_account, \
                          \          partner_label, eligible_tier, eligible_week_start, created_at"
                          (chainId, code, mOwner, tradingAccount, cleanedLabel) :: IO [RawCodeRow]
                      pure $ case [rec | r <- rows, Just rec <- [toCodeRecord r]] of
                        (rec : _) -> Right rec
                        [] -> Left "Failed to persist partner referral code."

listReferralCodesAdmin
  :: Connection
  -> Integer
  -> Maybe ReferralCodeSource
  -> Maybe Text
  -> IO [(ReferralCodeRecord, Int, Int)]
listReferralCodesAdmin conn chainId mSource mWallet = do
  let srcFilter = sourceToText <$> mSource
      walletFilter = T.toLower . T.strip <$> mWallet
  rows <-
    query
      conn
      "SELECT rc.chain_id, rc.code, rc.source, rc.active, rc.referrer_owner_wallet, rc.referrer_trading_account, \
      \       rc.partner_label, rc.eligible_tier, rc.eligible_week_start, rc.created_at, \
      \       COUNT(ra.referee_owner_wallet) FILTER (WHERE ra.status = 'assigned')::int, \
      \       COUNT(ra.referee_owner_wallet) FILTER (WHERE ra.status = 'pending')::int \
      \FROM referral_codes rc \
      \LEFT JOIN referral_attributions ra ON ra.chain_id = rc.chain_id AND ra.code = rc.code \
      \WHERE rc.chain_id = ? \
      \  AND (? IS NULL OR rc.source = ?) \
      \  AND (? IS NULL OR rc.referrer_trading_account = ? OR rc.referrer_owner_wallet = ?) \
      \GROUP BY rc.chain_id, rc.code \
      \ORDER BY rc.created_at DESC"
      (chainId, srcFilter, srcFilter, walletFilter, walletFilter, walletFilter)
      :: IO [RawAdminCodeRow]
  pure
    [ (rec, racAssignedCount row, racPendingCount row)
    | row <- rows
    , Just rec <- [toCodeRecord (racCodeRow row)]
    ]

setPartnerCodeActive :: Connection -> Integer -> Text -> Bool -> IO (Either Text ReferralCodeRecord)
setPartnerCodeActive conn chainId rawCode isActive =
  case normalizeReferralCode rawCode of
    Left err -> pure (Left err)
    Right code -> do
      mExisting <- lookupCodeRow conn chainId code
      case mExisting of
        Nothing -> pure (Left $ "Referral code '" <> code <> "' was not found.")
        Just existing
          | rcrSource existing /= ReferralSourcePartner ->
              pure (Left "Self-service Silver codes are permanent and cannot be deactivated.")
          | otherwise -> do
              rows <-
                query
                  conn
                  "UPDATE referral_codes SET active = ? \
                  \WHERE chain_id = ? AND code = ? AND source = 'partner' \
                  \RETURNING chain_id, code, source, active, referrer_owner_wallet, referrer_trading_account, \
                  \          partner_label, eligible_tier, eligible_week_start, created_at"
                  (isActive, chainId, code) :: IO [RawCodeRow]
              pure $ case [rec | r <- rows, Just rec <- [toCodeRecord r]] of
                (rec : _) -> Right rec
                [] -> Left "Failed to update partner referral code."

-- | Background worker sweep for 'pending' referral attributions whose Kernel
-- Trading Account ownership proof could not complete during Terms signing.
-- Evaluates prior-participation eligibility strictly as of signup cutoff.
processPendingReferralVerifications
  :: Connection
  -> Integer
  -> (Text -> IO OwnerAccountResolution)
  -> IO PendingVerificationSummary
processPendingReferralVerifications conn chainId resolveOwner = do
  pendingRows <-
    query
      conn
      "SELECT ra.referee_owner_wallet, ra.code, ra.referrer_owner_wallet, ra.referrer_trading_account, \
      \       ra.terms_signed_at, ra.created_at, ra.verification_attempts \
      \FROM referral_attributions ra \
      \WHERE ra.chain_id = ? AND ra.status = 'pending' \
      \  AND (ra.next_retry_at IS NULL OR ra.next_retry_at <= now()) \
      \ORDER BY ra.created_at ASC \
      \LIMIT 25"
      (Only chainId) :: IO [(Text, Text, Maybe Text, Text, UTCTime, UTCTime, Int)]
  go pendingRows (PendingVerificationSummary 0 0 0 0)
  where
    maxPendingAgeSeconds :: Double
    maxPendingAgeSeconds = 7 * 86400

    backoffSeconds :: Int -> Double
    backoffSeconds attempts
      | attempts <= 1 = 30
      | attempts == 2 = 120
      | attempts == 3 = 600
      | attempts == 4 = 1800
      | otherwise = 3600

    go [] acc = pure acc
    go ((refereeOwner, _code, referrerOwner, referrerTrading, termsSignedAt, createdAt, attempts) : rest) acc = do
      resolution <- resolveOwner refereeOwner `catch` (\(e :: SomeException) -> pure $ OwnerResolutionUnavailable $ T.pack $ show e)
      now <- getCurrentTime
      let cutoff = min termsSignedAt createdAt
      outcome <-
        withTransaction conn $ do
          locked <-
            query
              conn
              "SELECT status FROM referral_attributions \
              \WHERE chain_id = ? AND referee_owner_wallet = ? AND status = 'pending' \
              \FOR UPDATE SKIP LOCKED"
              (chainId, refereeOwner) :: IO [Only Text]
          case locked of
            [] -> pure ("skipped" :: Text)
            (_ : _) ->
              case resolution of
                OwnerResolutionContract -> do
                  markRejected conn chainId refereeOwner Nothing "owner_wallet_is_contract"
                  pure "rejected"
                OwnerResolutionUnavailable errMsg ->
                  if realToFrac (diffUTCTime now createdAt) >= maxPendingAgeSeconds
                    then do
                      markRejected conn chainId refereeOwner Nothing "verification_expired"
                      pure "rejected"
                    else do
                      let nextRetry = addUTCTime (realToFrac $ backoffSeconds (attempts + 1)) now
                      void $
                        execute
                          conn
                          "UPDATE referral_attributions \
                          \SET verification_attempts = verification_attempts + 1, \
                          \    last_verification_error = ?, \
                          \    next_retry_at = ? \
                          \WHERE chain_id = ? AND referee_owner_wallet = ? AND status = 'pending'"
                          (T.take 256 errMsg, nextRetry, chainId, refereeOwner)
                      pure "deferred"
                OwnerResolutionVerified refereeTrading ->
                  if referrerOwner == Just refereeOwner || refereeTrading == referrerTrading
                    then do
                      markRejected conn chainId refereeOwner (Just refereeTrading) "self_referral"
                      pure "rejected"
                    else do
                      priorUser <- hasPriorParticipationBefore conn chainId refereeOwner refereeTrading cutoff
                      if priorUser
                        then do
                          markRejected conn chainId refereeOwner (Just refereeTrading) "existing_user"
                          pure "rejected"
                        else do
                          claimed <- tradingAccountAlreadyAssigned conn chainId refereeTrading
                          if claimed
                            then do
                              markRejected conn chainId refereeOwner (Just refereeTrading) "trading_account_already_attributed"
                              pure "rejected"
                            else do
                              eAssigned <-
                                try $ do
                                  void $ execute_ conn "SAVEPOINT assign_referral"
                                  void $
                                    execute
                                      conn
                                      "UPDATE referral_attributions \
                                      \SET status = 'assigned', \
                                      \    referee_trading_account = ?, \
                                      \    verified_at = now(), \
                                      \    verification_attempts = verification_attempts + 1, \
                                      \    last_verification_error = NULL, \
                                      \    next_retry_at = NULL \
                                      \WHERE chain_id = ? AND referee_owner_wallet = ? AND status = 'pending'"
                                      (refereeTrading, chainId, refereeOwner)
                                  void $ execute_ conn "RELEASE SAVEPOINT assign_referral"
                              case eAssigned of
                                Right () -> pure "assigned"
                                Left (sqlErr :: SqlError)
                                  | sqlState sqlErr == "23505" -> do
                                      void $ execute_ conn "ROLLBACK TO SAVEPOINT assign_referral"
                                      void $ execute_ conn "RELEASE SAVEPOINT assign_referral"
                                      markRejected conn chainId refereeOwner (Just refereeTrading) "trading_account_already_attributed"
                                      pure "rejected"
                                  | otherwise -> ioError $ userError $ show sqlErr
      let acc' = case outcome of
            "assigned" -> acc {pvsScanned = pvsScanned acc + 1, pvsAssigned = pvsAssigned acc + 1}
            "rejected" -> acc {pvsScanned = pvsScanned acc + 1, pvsRejected = pvsRejected acc + 1}
            "deferred" -> acc {pvsScanned = pvsScanned acc + 1, pvsDeferred = pvsDeferred acc + 1}
            _ -> acc
      go rest acc'

    markRejected :: Connection -> Integer -> Text -> Maybe Text -> Text -> IO ()
    markRejected c cId owner mTrading reason =
      void $
        execute
          c
          "UPDATE referral_attributions \
          \SET status = 'rejected', \
          \    referee_trading_account = COALESCE(?, referee_trading_account), \
          \    rejection_reason = ?, \
          \    verified_at = now(), \
          \    verification_attempts = verification_attempts + 1, \
          \    next_retry_at = NULL \
          \WHERE chain_id = ? AND referee_owner_wallet = ? AND status = 'pending'"
          (mTrading, reason, cId, owner)

-- | Public program-wide referral overview (strictly status = 'assigned' only).
getReferralOverview :: Connection -> Integer -> IO ReferralOverviewStats
getReferralOverview conn chainId = do
  hasActivity <- tableExists conn "perps_account_activity"
  hasPub <- tableExists conn "divisions_publications"
  hasWeeks <- tableExists conn "divisions_weeks"
  let hasDivisions = hasPub && hasWeeks
  [Only totalReferrers] <-
    query
      conn
      "SELECT COUNT(DISTINCT referrer_trading_account)::int \
      \FROM referral_codes WHERE chain_id = ? AND active = TRUE"
      (Only chainId) :: IO [Only Int]
  [Only totalReferred] <-
    query
      conn
      "SELECT COUNT(*)::int FROM referral_attributions \
      \WHERE chain_id = ? AND status = 'assigned'"
      (Only chainId) :: IO [Only Int]
  activeReferred <-
    if not hasActivity
      then pure 0
      else do
        [Only cnt] <-
          query
            conn
            "SELECT COUNT(*)::int FROM referral_attributions ra \
            \WHERE ra.chain_id = ? AND ra.status = 'assigned' \
            \  AND EXISTS (\
            \    SELECT 1 FROM perps_account_activity a \
            \    WHERE a.chain_id = ra.chain_id \
            \      AND LOWER(a.account) = ra.referee_trading_account \
            \      AND a.activity_type IN ('Open', 'Close') \
            \      AND COALESCE(a.size_delta, 0) <> 0)"
            (Only chainId) :: IO [Only Int]
        pure cnt
  (rankedReferred, silverEligible) <-
    if not hasDivisions
      then pure (0, 0)
      else do
        [Only ranked] <-
          query
            conn
            "WITH latest_standings AS (\
            \  SELECT LOWER(elem->>'address') AS addr, elem->>'tier' AS tier \
            \  FROM (\
            \    SELECT p.publication FROM divisions_publications p \
            \    JOIN divisions_weeks w \
            \      ON w.chain_id = p.chain_id AND w.week_start = p.week_start AND w.release_router = p.release_router \
            \    WHERE p.chain_id = ? ORDER BY p.week_start DESC LIMIT 1\
            \  ) lp, \
            \  LATERAL jsonb_array_elements(COALESCE(lp.publication->'standings', '[]'::jsonb)) AS elem\
            \) \
            \SELECT COUNT(*)::int \
            \FROM referral_attributions ra \
            \JOIN latest_standings ls ON ls.addr = ra.referee_trading_account \
            \WHERE ra.chain_id = ? AND ra.status = 'assigned'"
            (chainId, chainId) :: IO [Only Int]
        [Only silver] <-
          query
            conn
            "WITH latest_standings AS (\
            \  SELECT elem->>'tier' AS tier \
            \  FROM (\
            \    SELECT p.publication FROM divisions_publications p \
            \    JOIN divisions_weeks w \
            \      ON w.chain_id = p.chain_id AND w.week_start = p.week_start AND w.release_router = p.release_router \
            \    WHERE p.chain_id = ? ORDER BY p.week_start DESC LIMIT 1\
            \  ) lp, \
            \  LATERAL jsonb_array_elements(COALESCE(lp.publication->'standings', '[]'::jsonb)) AS elem\
            \) \
            \SELECT COUNT(*)::int FROM latest_standings \
            \WHERE tier IN ('Silver', 'Gold', 'Platinum', 'Diamond')"
            (Only chainId) :: IO [Only Int]
        pure (ranked, silver)
  pure
    ReferralOverviewStats
      { rosTotalReferrers = totalReferrers
      , rosTotalReferredWallets = totalReferred
      , rosActiveReferredTraders = activeReferred
      , rosRankedReferredTraders = rankedReferred
      , rosSilverEligibleWallets = silverEligible
      }

-- | Public referral leaderboard ranked primarily by ACTIVE REFERRED TRADERS
-- (verified assigned referees with >= 1 executed Perps trade), with total
-- assigned signups as secondary tie-breaker. Strictly never exposes owner wallets.
getReferralLeaderboard
  :: Connection
  -> Integer
  -> Int
  -> Int
  -> Maybe Text
  -> IO ([ReferralLeaderboardRow], Int)
getReferralLeaderboard conn chainId limitVal offsetVal mSearch = do
  hasActivity <- tableExists conn "perps_account_activity"
  hasLinks <- tableExists conn "insights_divisions_links"
  hasPub <- tableExists conn "divisions_publications"
  hasWeeks <- tableExists conn "divisions_weeks"
  let hasDivisions = hasPub && hasWeeks
      searchPattern =
        mSearch >>= \raw ->
          let trimmed = T.toLower $ T.strip raw
           in if T.null trimmed then Nothing else Just ("%" <> T.dropWhile (== '@') trimmed <> "%")
      activityCte :: Query
      activityCte =
        if hasActivity
          then
            "SELECT DISTINCT LOWER(account) AS addr \
            \FROM perps_account_activity \
            \WHERE chain_id = ? AND activity_type IN ('Open', 'Close') AND COALESCE(size_delta, 0) <> 0"
          else "SELECT NULL::text AS addr WHERE FALSE AND ?::bigint IS NOT NULL"
      linksCte :: Query
      linksCte =
        if hasLinks
          then "SELECT LOWER(trading_account) AS addr, discord_username FROM insights_divisions_links"
          else "SELECT NULL::text AS addr, NULL::text AS discord_username WHERE FALSE"
      standingsCte :: Query
      standingsCte =
        if hasDivisions
          then
            "SELECT LOWER(elem->>'address') AS addr, elem->>'tier' AS tier \
            \FROM (\
            \  SELECT p.publication FROM divisions_publications p \
            \  JOIN divisions_weeks w \
            \    ON w.chain_id = p.chain_id AND w.week_start = p.week_start AND w.release_router = p.release_router \
            \  WHERE p.chain_id = ? ORDER BY p.week_start DESC LIMIT 1\
            \) lp, \
            \LATERAL jsonb_array_elements(COALESCE(lp.publication->'standings', '[]'::jsonb)) AS elem"
          else "SELECT NULL::text AS addr, NULL::text AS tier WHERE FALSE AND ?::bigint IS NOT NULL"
      baseSql :: Query
      baseSql =
        "WITH traded_accounts AS (" <> activityCte <> "), \
        \discord_handles AS (" <> linksCte <> "), \
        \latest_standings AS (" <> standingsCte <> "), \
        \referrer_codes AS (\
        \  SELECT referrer_trading_account, \
        \         COALESCE(ARRAY_AGG(code ORDER BY CASE WHEN source = 'partner' THEN 0 ELSE 1 END, created_at ASC) FILTER (WHERE active = TRUE), ARRAY[]::text[]) AS codes, \
        \         BOOL_OR(source = 'partner' AND active = TRUE) AS has_partner, \
        \         MAX(partner_label) FILTER (WHERE partner_label IS NOT NULL AND active = TRUE) AS partner_label, \
        \         BOOL_OR(active = TRUE) AS has_active_code \
        \  FROM referral_codes \
        \  WHERE chain_id = ? \
        \  GROUP BY referrer_trading_account\
        \), \
        \assigned_stats AS (\
        \  SELECT ra.referrer_trading_account, \
        \         COUNT(*)::int AS referred_count, \
        \         COUNT(*) FILTER (WHERE ta.addr IS NOT NULL)::int AS active_referred_count, \
        \         COUNT(*) FILTER (WHERE rls.addr IS NOT NULL)::int AS ranked_referred_count, \
        \         MAX(ra.verified_at) AS latest_referral_at \
        \  FROM referral_attributions ra \
        \  LEFT JOIN traded_accounts ta ON ta.addr = ra.referee_trading_account \
        \  LEFT JOIN latest_standings rls ON rls.addr = ra.referee_trading_account \
        \  WHERE ra.chain_id = ? AND ra.status = 'assigned' \
        \  GROUP BY ra.referrer_trading_account\
        \), \
        \combined AS (\
        \  SELECT rc.referrer_trading_account, \
        \         dh.discord_username, \
        \         rc.partner_label, \
        \         ls.tier AS current_tier, \
        \         rc.codes, \
        \         rc.has_partner, \
        \         COALESCE(ast.referred_count, 0)::int AS referred_count, \
        \         COALESCE(ast.active_referred_count, 0)::int AS active_referred_count, \
        \         COALESCE(ast.ranked_referred_count, 0)::int AS ranked_referred_count, \
        \         ast.latest_referral_at \
        \  FROM referrer_codes rc \
        \  LEFT JOIN assigned_stats ast ON ast.referrer_trading_account = rc.referrer_trading_account \
        \  LEFT JOIN discord_handles dh ON dh.addr = rc.referrer_trading_account \
        \  LEFT JOIN latest_standings ls ON ls.addr = rc.referrer_trading_account \
        \  WHERE (rc.has_active_code OR COALESCE(ast.referred_count, 0) > 0) \
        \    AND (? IS NULL \
        \     OR rc.referrer_trading_account LIKE ? \
        \     OR LOWER(COALESCE(dh.discord_username, '')) LIKE ? \
        \     OR LOWER(COALESCE(rc.partner_label, '')) LIKE ? \
        \     OR EXISTS (SELECT 1 FROM UNNEST(rc.codes) AS c WHERE c LIKE ?))\
        \) "
  [Only totalCount] <-
    query
      conn
      (baseSql <> "SELECT COUNT(*)::int FROM combined")
      ((chainId, chainId, chainId, chainId) :. (searchPattern, searchPattern, searchPattern, searchPattern, searchPattern))
      :: IO [Only Int]
  rows <-
    query
      conn
      ( baseSql
          <> "SELECT referrer_trading_account, discord_username, partner_label, current_tier, \
             \       codes, has_partner, referred_count, active_referred_count, ranked_referred_count, latest_referral_at \
             \FROM combined \
             \ORDER BY active_referred_count DESC, referred_count DESC, latest_referral_at ASC NULLS LAST, referrer_trading_account ASC \
             \LIMIT ? OFFSET ?"
      )
      ( (chainId, chainId, chainId, chainId)
          :. (searchPattern, searchPattern, searchPattern, searchPattern, searchPattern)
          :. (limitVal, offsetVal)
      )
      :: IO [RawLeaderboardRow]
  pure
    ( [ ReferralLeaderboardRow
          { rlrTradingAccount = rlbAccount row
          , rlrDiscordUsername = rlbDiscord row
          , rlrPartnerLabel = rlbPartnerLabel row
          , rlrCurrentTier = rlbTier row
          , rlrCodes = fromPGArray (rlbCodes row)
          , rlrHasPartnerCode = rlbHasPartner row
          , rlrReferredCount = rlbReferredCount row
          , rlrActiveReferredCount = rlbActiveReferredCount row
          , rlrRankedReferredCount = rlbRankedReferredCount row
          , rlrLatestReferralAt = rlbLatestReferralAt row
          }
      | row <- rows
      ]
    , totalCount
    )

-- | Chronological public feed of verified ('assigned') permanent referral connections.
getRecentReferrals :: Connection -> Integer -> Int -> Int -> IO ([RecentReferralRow], Int)
getRecentReferrals conn chainId limitVal offsetVal = do
  hasActivity <- tableExists conn "perps_account_activity"
  hasLinks <- tableExists conn "insights_divisions_links"
  hasPub <- tableExists conn "divisions_publications"
  hasWeeks <- tableExists conn "divisions_weeks"
  let hasDivisions = hasPub && hasWeeks
      activityCte :: Query
      activityCte =
        if hasActivity
          then
            "SELECT DISTINCT LOWER(account) AS addr \
            \FROM perps_account_activity \
            \WHERE chain_id = ? AND activity_type IN ('Open', 'Close') AND COALESCE(size_delta, 0) <> 0"
          else "SELECT NULL::text AS addr WHERE FALSE AND ?::bigint IS NOT NULL"
      linksCte :: Query
      linksCte =
        if hasLinks
          then "SELECT LOWER(trading_account) AS addr, discord_username FROM insights_divisions_links"
          else "SELECT NULL::text AS addr, NULL::text AS discord_username WHERE FALSE"
      standingsCte :: Query
      standingsCte =
        if hasDivisions
          then
            "SELECT LOWER(elem->>'address') AS addr, elem->>'tier' AS tier \
            \FROM (\
            \  SELECT p.publication FROM divisions_publications p \
            \  JOIN divisions_weeks w \
            \    ON w.chain_id = p.chain_id AND w.week_start = p.week_start AND w.release_router = p.release_router \
            \  WHERE p.chain_id = ? ORDER BY p.week_start DESC LIMIT 1\
            \) lp, \
            \LATERAL jsonb_array_elements(COALESCE(lp.publication->'standings', '[]'::jsonb)) AS elem"
          else "SELECT NULL::text AS addr, NULL::text AS tier WHERE FALSE AND ?::bigint IS NOT NULL"
  [Only totalCount] <-
    query
      conn
      "SELECT COUNT(*)::int FROM referral_attributions \
      \WHERE chain_id = ? AND status = 'assigned'"
      (Only chainId) :: IO [Only Int]
  rows <-
    query
      conn
      ( "WITH traded_accounts AS (" <> activityCte <> "), \
        \discord_handles AS (" <> linksCte <> "), \
        \latest_standings AS (" <> standingsCte <> ") \
        \SELECT ra.referee_trading_account, ref_dh.discord_username, ref_ls.tier, (ta.addr IS NOT NULL), \
        \       ra.referrer_trading_account, rr_dh.discord_username, rc.partner_label, rr_ls.tier, \
        \       ra.code, ra.verified_at \
        \FROM referral_attributions ra \
        \JOIN referral_codes rc ON rc.chain_id = ra.chain_id AND rc.code = ra.code \
        \LEFT JOIN traded_accounts ta ON ta.addr = ra.referee_trading_account \
        \LEFT JOIN discord_handles ref_dh ON ref_dh.addr = ra.referee_trading_account \
        \LEFT JOIN latest_standings ref_ls ON ref_ls.addr = ra.referee_trading_account \
        \LEFT JOIN discord_handles rr_dh ON rr_dh.addr = ra.referrer_trading_account \
        \LEFT JOIN latest_standings rr_ls ON rr_ls.addr = ra.referrer_trading_account \
        \WHERE ra.chain_id = ? AND ra.status = 'assigned' \
        \ORDER BY ra.verified_at DESC, ra.referee_trading_account ASC \
        \LIMIT ? OFFSET ?"
      )
      (chainId, chainId, chainId, limitVal, offsetVal)
      :: IO [RawRecentRow]
  pure
    ( [ RecentReferralRow
          { rrrRefereeTradingAccount = rrrRawRefAcct row
          , rrrRefereeDiscordUsername = rrrRawRefDisc row
          , rrrRefereeTier = rrrRawRefTier row
          , rrrRefereeHasTraded = rrrRawHasTraded row
          , rrrReferrerTradingAccount = rrrRawRrAcct row
          , rrrReferrerDiscordUsername = rrrRawRrDisc row
          , rrrReferrerPartnerLabel = rrrRawRrPartner row
          , rrrReferrerTier = rrrRawRrTier row
          , rrrCode = rrrRawCode row
          , rrrAssignedAt = rrrRawAssignedAt row
          }
      | row <- rows
      ]
    , totalCount
    )

-- | Public per-wallet referral profile for Insights (/wallets/:address?tab=referrals).
-- Resolves either a Trading Account or a linked Owner Wallet to its canonical
-- Trading Account while NEVER exposing owner_wallet addresses in the response.
getWalletReferralsProfile
  :: Connection
  -> Integer
  -> Text
  -> Int
  -> Int
  -> IO WalletReferralsProfile
getWalletReferralsProfile conn chainId rawAddress limitVal offsetVal = do
  let inputAddr = T.toLower $ T.strip rawAddress
  mLinkedTrading <- lookupOwnerKnownTradingAccount conn chainId inputAddr
  -- Also check if inputAddr is itself a referee_owner_wallet with an assigned trading account.
  mAssignedTrading <-
    case mLinkedTrading of
      Just t -> pure (Just t)
      Nothing -> do
        rows <-
          query
            conn
            "SELECT referee_trading_account FROM referral_attributions \
            \WHERE chain_id = ? AND referee_owner_wallet = ? AND status = 'assigned' LIMIT 1"
            (chainId, inputAddr) :: IO [Only Text]
        pure $ case rows of
          (Only t : _) -> Just t
          [] -> Nothing
  let canonicalAccount = fromMaybe inputAddr mAssignedTrading
  hasActivity <- tableExists conn "perps_account_activity"
  hasLinks <- tableExists conn "insights_divisions_links"
  hasPub <- tableExists conn "divisions_publications"
  hasWeeks <- tableExists conn "divisions_weeks"
  let hasDivisions = hasPub && hasWeeks
      activityCte :: Query
      activityCte =
        if hasActivity
          then
            "SELECT DISTINCT LOWER(account) AS addr \
            \FROM perps_account_activity \
            \WHERE chain_id = ? AND activity_type IN ('Open', 'Close') AND COALESCE(size_delta, 0) <> 0"
          else "SELECT NULL::text AS addr WHERE FALSE AND ?::bigint IS NOT NULL"
      linksCte :: Query
      linksCte =
        if hasLinks
          then "SELECT LOWER(trading_account) AS addr, discord_username FROM insights_divisions_links"
          else "SELECT NULL::text AS addr, NULL::text AS discord_username WHERE FALSE"
      standingsCte :: Query
      standingsCte =
        if hasDivisions
          then
            "SELECT LOWER(elem->>'address') AS addr, elem->>'tier' AS tier \
            \FROM (\
            \  SELECT p.publication FROM divisions_publications p \
            \  JOIN divisions_weeks w \
            \    ON w.chain_id = p.chain_id AND w.week_start = p.week_start AND w.release_router = p.release_router \
            \  WHERE p.chain_id = ? ORDER BY p.week_start DESC LIMIT 1\
            \) lp, \
            \LATERAL jsonb_array_elements(COALESCE(lp.publication->'standings', '[]'::jsonb)) AS elem"
          else "SELECT NULL::text AS addr, NULL::text AS tier WHERE FALSE AND ?::bigint IS NOT NULL"

  mCurrentTier <- fmap fst <$> lookupLatestPublishedTier conn chainId canonicalAccount
  codes <- lookupCodesForAccount conn chainId canonicalAccount

  referredByRows <-
    query
      conn
      ( "WITH discord_handles AS (" <> linksCte <> "), \
        \latest_standings AS (" <> standingsCte <> ") \
        \SELECT ra.referrer_trading_account, dh.discord_username, rc.partner_label, ls.tier, ra.code, ra.verified_at \
        \FROM referral_attributions ra \
        \JOIN referral_codes rc ON rc.chain_id = ra.chain_id AND rc.code = ra.code \
        \LEFT JOIN discord_handles dh ON dh.addr = ra.referrer_trading_account \
        \LEFT JOIN latest_standings ls ON ls.addr = ra.referrer_trading_account \
        \WHERE ra.chain_id = ? AND ra.referee_trading_account = ? AND ra.status = 'assigned' \
        \LIMIT 1"
      )
      (chainId, chainId, canonicalAccount)
      :: IO [(Text, Maybe Text, Maybe Text, Maybe Text, Text, UTCTime)]

  let referredBy = case referredByRows of
        ((rrAcct, rrDisc, pLabel, rrTier, code, assignedAt) : _) ->
          Just
            WalletReferredBy
              { wrbTradingAccount = rrAcct
              , wrbDiscordUsername = rrDisc
              , wrbPartnerLabel = pLabel
              , wrbCurrentTier = rrTier
              , wrbCode = code
              , wrbAssignedAt = assignedAt
              }
        [] -> Nothing

  countsRows <-
    query
      conn
      ( "WITH traded_accounts AS (" <> activityCte <> "), \
        \latest_standings AS (" <> standingsCte <> ") \
        \SELECT COUNT(*)::int, \
        \       COUNT(*) FILTER (WHERE ta.addr IS NOT NULL)::int, \
        \       COUNT(*) FILTER (WHERE ls.addr IS NOT NULL)::int \
        \FROM referral_attributions ra \
        \LEFT JOIN traded_accounts ta ON ta.addr = ra.referee_trading_account \
        \LEFT JOIN latest_standings ls ON ls.addr = ra.referee_trading_account \
        \WHERE ra.chain_id = ? AND ra.referrer_trading_account = ? AND ra.status = 'assigned'"
      )
      (chainId, chainId, chainId, canonicalAccount)
      :: IO [(Int, Int, Int)]

  let (totalRef, activeRef, rankedRef) = case countsRows of
        (triple : _) -> triple
        [] -> (0, 0, 0)

  itemRows <-
    query
      conn
      ( "WITH traded_accounts AS (" <> activityCte <> "), \
        \discord_handles AS (" <> linksCte <> "), \
        \latest_standings AS (" <> standingsCte <> ") \
        \SELECT ra.referee_trading_account, dh.discord_username, ls.tier, (ta.addr IS NOT NULL), \
        \       ra.code, ra.verified_at \
        \FROM referral_attributions ra \
        \LEFT JOIN traded_accounts ta ON ta.addr = ra.referee_trading_account \
        \LEFT JOIN discord_handles dh ON dh.addr = ra.referee_trading_account \
        \LEFT JOIN latest_standings ls ON ls.addr = ra.referee_trading_account \
        \WHERE ra.chain_id = ? AND ra.referrer_trading_account = ? AND ra.status = 'assigned' \
        \ORDER BY (ta.addr IS NOT NULL) DESC, ra.verified_at DESC, ra.referee_trading_account ASC \
        \LIMIT ? OFFSET ?"
      )
      (chainId, chainId, chainId, canonicalAccount, limitVal, offsetVal)
      :: IO [(Text, Maybe Text, Maybe Text, Bool, Text, UTCTime)]

  pure
    WalletReferralsProfile
      { wrpAccount = canonicalAccount
      , wrpReferredBy = referredBy
      , wrpCurrentTier = mCurrentTier
      , wrpEligible = maybe False isSilverOrHigher mCurrentTier
      , wrpCodes = codes
      , wrpTotalReferred = totalRef
      , wrpActiveReferred = activeRef
      , wrpRankedReferred = rankedRef
      , wrpItems =
          [ WalletReferralItem
              { wriTradingAccount = refAcct
              , wriDiscordUsername = disc
              , wriCurrentTier = tier
              , wriHasTraded = traded
              , wriCode = code
              , wriAssignedAt = assignedAt
              }
          | (refAcct, disc, tier, traded, code, assignedAt) <- itemRows
          ]
      }

referralRateLimitAllowed :: Connection -> BS.ByteString -> Int -> IO Bool
referralRateLimitAllowed conn scopeDigest maximumRequests = withTransaction conn $ do
  rows <-
    query
      conn
      "INSERT INTO referral_rate_limits (scope_digest, window_epoch_minute, request_count) \
      \VALUES (?, FLOOR(EXTRACT(EPOCH FROM NOW()) / 60)::BIGINT, 1) \
      \ON CONFLICT (scope_digest, window_epoch_minute) DO UPDATE SET \
      \  request_count = referral_rate_limits.request_count + 1, \
      \  updated_at = NOW() \
      \RETURNING request_count"
      (Only (Binary scopeDigest)) :: IO [Only Int]
  -- Opportunistic bounded pruning of expired buckets (> 5 min old).
  when (length rows == 1) $
    void $
      execute_
        conn
        "DELETE FROM referral_rate_limits \
        \WHERE window_epoch_minute < FLOOR(EXTRACT(EPOCH FROM NOW()) / 60)::BIGINT - 5"
  pure $ case rows of
    [Only count] -> count <= maximumRequests
    _ -> False

formatIsoUtc :: Integer -> Text
formatIsoUtc =
  T.pack
    . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ"
    . posixSecondsToUTCTime
    . fromInteger
