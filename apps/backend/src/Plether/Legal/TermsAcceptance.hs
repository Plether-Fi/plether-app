module Plether.Legal.TermsAcceptance
  ( TermsAcceptanceRecord (..)
  , TermsReferralContext (..)
  , VerifiedTermsAcceptance (..)
  , currentTermsVersion
  , maxSignatureClockSkewSeconds
  , normalizeWalletAddress
  , validTermsVersion
  , renderTermsAcceptanceMessage
  , renderTermsAcceptanceMessageWithReferral
  , verifyTermsAcceptanceSignature
  , verifyTermsAcceptanceSignatureWithReferral
  , ensureSchema
  , getAcceptance
  , saveAcceptance
  , saveAcceptanceInTx
  ) where

import Control.Monad (void)
import Data.List (find)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Database.PostgreSQL.Simple (Connection, Only (..), execute_, query, withTransaction)
import Database.PostgreSQL.Simple.FromRow (FromRow (..), field)
import Plether.Insights.Registration.Wallet (recoverPersonalSignAddress)
import Plether.Referrals.Code (normalizeReferralCode)
import Plether.Utils.Address (isValidAddress)

currentTermsVersion :: Text
currentTermsVersion = "december-2026"

maxSignatureClockSkewSeconds :: Integer
maxSignatureClockSkewSeconds = 900

data TermsReferralContext = TermsReferralContext
  { trcChainId :: Integer
  , trcReferralCode :: Text
  }
  deriving stock (Eq, Show)

data TermsAcceptanceRecord = TermsAcceptanceRecord
  { tarWalletAddress :: Text
  , tarTermsVersion :: Text
  , tarSignedMessage :: Text
  , tarSignature :: Text
  , tarSignedAt :: UTCTime
  , tarAcceptedAt :: UTCTime
  }
  deriving stock (Eq, Show)

instance FromRow TermsAcceptanceRecord where
  fromRow =
    TermsAcceptanceRecord
      <$> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field

data VerifiedTermsAcceptance = VerifiedTermsAcceptance
  { vtaWalletAddress :: Text
  , vtaTermsVersion :: Text
  , vtaSignedMessage :: Text
  , vtaSignature :: Text
  , vtaSignedAt :: UTCTime
  , vtaReferral :: Maybe TermsReferralContext
  }
  deriving stock (Eq, Show)

normalizeWalletAddress :: Text -> Either Text Text
normalizeWalletAddress raw =
  let normalized = T.toLower $ T.strip raw
   in if isValidAddress normalized && normalized /= zeroAddress
        then Right normalized
        else Left "Wallet address is invalid"

validTermsVersion :: Text -> Bool
validTermsVersion value =
  not (T.null value)
    && T.length value <= 64
    && T.all isAllowedVersionChar value
  where
    isAllowedVersionChar c =
      (c >= 'a' && c <= 'z')
        || (c >= 'A' && c <= 'Z')
        || (c >= '0' && c <= '9')
        || c == '-'
        || c == '_'
        || c == '.'

renderTermsAcceptanceMessage :: Text -> Text -> Integer -> Either Text Text
renderTermsAcceptanceMessage rawWallet termsVersion signedAtEpoch =
  renderTermsAcceptanceMessageWithReferral rawWallet termsVersion signedAtEpoch Nothing

-- | Render the exact canonical EIP-191 personal_sign message.
-- For direct (non-referred) signups, the output is byte-for-byte identical to the
-- original december-2026 message. When a referral code is present, Chain ID,
-- Referral Code, and an explicit Insights public-visibility disclosure are bound
-- directly into the signed message to prevent cross-chain replay and ensure consent.
renderTermsAcceptanceMessageWithReferral
  :: Text
  -> Text
  -> Integer
  -> Maybe TermsReferralContext
  -> Either Text Text
renderTermsAcceptanceMessageWithReferral rawWallet termsVersion signedAtEpoch mReferral = do
  wallet <- normalizeWalletAddress rawWallet
  if not (validTermsVersion termsVersion)
    then Left "Terms version is invalid"
    else if signedAtEpoch <= 0
      then Left "Signature timestamp is invalid"
      else case mReferral of
        Nothing ->
          Right $
            T.intercalate
              "\n"
              [ "Plether Terms of Service Acceptance"
              , ""
              , "Wallet: " <> wallet
              , "Terms Version: " <> termsVersion
              , "Terms of Service: https://app.plether.com/terms"
              , "Privacy Policy: https://app.plether.com/privacy"
              , "Risk Disclosure: https://app.plether.com/risk"
              , "Statement: I acknowledge that I have read, understood, and agreed to the Plether Terms of Service (including binding BVI IAC individual arbitration and class-action waiver), Privacy Policy, and Risk Disclosure, confirm I am not in a restricted jurisdiction or using a VPN/proxy, and acknowledge essential browser storage."
              , "Signed At: " <> formatIsoUtc signedAtEpoch
              , ""
              , "This signature is offchain and does not trigger a blockchain transaction or cost gas."
              ]
        Just TermsReferralContext {..} -> do
          normalizedCode <- normalizeReferralCode trcReferralCode
          if trcChainId <= 0
            then Left "Chain ID is invalid"
            else
              Right $
                T.intercalate
                  "\n"
                  [ "Plether Terms of Service Acceptance"
                  , ""
                  , "Wallet: " <> wallet
                  , "Terms Version: " <> termsVersion
                  , "Chain ID: " <> T.pack (show trcChainId)
                  , "Referral Code: " <> normalizedCode
                  , "Terms of Service: https://app.plether.com/terms"
                  , "Privacy Policy: https://app.plether.com/privacy"
                  , "Risk Disclosure: https://app.plether.com/risk"
                  , "Statement: I acknowledge that I have read, understood, and agreed to the Plether Terms of Service (including binding BVI IAC individual arbitration and class-action waiver), Privacy Policy, and Risk Disclosure, confirm I am not in a restricted jurisdiction or using a VPN/proxy, and acknowledge essential browser storage."
                  , "Referral Disclosure: Attributing this wallet to referral code " <> normalizedCode <> " is permanent once verified and publicly displays my Trading Account's referral connection on Plether Insights."
                  , "Signed At: " <> formatIsoUtc signedAtEpoch
                  , ""
                  , "This signature is offchain and does not trigger a blockchain transaction or cost gas."
                  ]

verifyTermsAcceptanceSignature
  :: Integer
  -> Text
  -> Text
  -> Integer
  -> Text
  -> IO (Either Text VerifiedTermsAcceptance)
verifyTermsAcceptanceSignature nowEpoch rawWallet termsVersion signedAtEpoch rawSignature =
  verifyTermsAcceptanceSignatureWithReferral
    nowEpoch
    Nothing
    rawWallet
    termsVersion
    signedAtEpoch
    rawSignature
    Nothing

verifyTermsAcceptanceSignatureWithReferral
  :: Integer
  -> Maybe Integer
  -> Text
  -> Text
  -> Integer
  -> Text
  -> Maybe (Integer, Text)
  -> IO (Either Text VerifiedTermsAcceptance)
verifyTermsAcceptanceSignatureWithReferral nowEpoch mExpectedChainId rawWallet termsVersion signedAtEpoch rawSignature mRawReferral
  | termsVersion /= currentTermsVersion =
      pure $ Left "Terms version is no longer current. Refresh and review the latest Terms of Service."
  | signedAtEpoch <= 0 || abs (nowEpoch - signedAtEpoch) > maxSignatureClockSkewSeconds =
      pure $ Left "Signature timestamp is expired or out of sync. Please sign again."
  | otherwise =
      case (normalizeWalletAddress rawWallet, normalizeReferralContext mExpectedChainId mRawReferral) of
        (Left err, _) -> pure $ Left err
        (_, Left err) -> pure $ Left err
        (Right wallet, Right mReferralCtx) ->
          case renderTermsAcceptanceMessageWithReferral wallet termsVersion signedAtEpoch mReferralCtx of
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
                        VerifiedTermsAcceptance
                          { vtaWalletAddress = wallet
                          , vtaTermsVersion = termsVersion
                          , vtaSignedMessage = message
                          , vtaSignature = normalizedSignature
                          , vtaSignedAt = posixSecondsToUTCTime $ fromInteger signedAtEpoch
                          , vtaReferral = mReferralCtx
                          }

normalizeReferralContext
  :: Maybe Integer
  -> Maybe (Integer, Text)
  -> Either Text (Maybe TermsReferralContext)
normalizeReferralContext _ Nothing = Right Nothing
normalizeReferralContext mExpectedChainId (Just (suppliedChainId, rawCode)) = do
  code <- normalizeReferralCode rawCode
  if suppliedChainId <= 0
    then Left "Chain ID is invalid."
    else case mExpectedChainId of
      Just expectedChainId
        | suppliedChainId /= expectedChainId ->
            Left "Referral signature chain ID does not match this network."
      _ ->
        Right $
          Just
            TermsReferralContext
              { trcChainId = suppliedChainId
              , trcReferralCode = code
              }

ensureSchema :: Connection -> IO ()
ensureSchema connection = withTransaction connection $ do
  -- Serialize table creation across concurrent API task rollouts.
  _ <- query connection "SELECT 1::int FROM pg_advisory_xact_lock(7432, 1)" () :: IO [Only Int]
  void $
    execute_
      connection
      "CREATE TABLE IF NOT EXISTS legal_terms_acceptances (\
      \wallet_address TEXT NOT NULL CHECK (wallet_address ~ '^0x[0-9a-f]{40}$'), \
      \terms_version TEXT NOT NULL CHECK (length(terms_version) BETWEEN 1 AND 64), \
      \signed_message TEXT NOT NULL CHECK (length(signed_message) BETWEEN 1 AND 4096), \
      \signature TEXT NOT NULL CHECK (signature ~ '^0x[0-9a-f]{130}$'), \
      \signed_at TIMESTAMPTZ NOT NULL, \
      \accepted_at TIMESTAMPTZ NOT NULL DEFAULT now(), \
      \PRIMARY KEY (wallet_address, terms_version))"

getAcceptance :: Connection -> Text -> Text -> IO (Maybe TermsAcceptanceRecord)
getAcceptance connection walletAddress termsVersion = do
  rows <-
    query
      connection
      "SELECT wallet_address, terms_version, signed_message, signature, signed_at, accepted_at \
      \FROM legal_terms_acceptances WHERE wallet_address = ? AND terms_version = ? LIMIT 1"
      (walletAddress, termsVersion)
  pure $ find (const True) rows

saveAcceptance :: Connection -> VerifiedTermsAcceptance -> IO TermsAcceptanceRecord
saveAcceptance connection verified =
  withTransaction connection $ fst <$> saveAcceptanceInTx connection verified

-- | Persist a verified Terms acceptance inside an existing DB transaction.
-- Acquires a per-wallet advisory transaction lock, checks whether the wallet
-- had any prior acceptance across ALL terms versions, and uses
-- INSERT ... ON CONFLICT DO NOTHING RETURNING so ONLY the request that
-- actually creates the wallet's first-ever acceptance returns True.
saveAcceptanceInTx :: Connection -> VerifiedTermsAcceptance -> IO (TermsAcceptanceRecord, Bool)
saveAcceptanceInTx connection VerifiedTermsAcceptance {..} = do
  _ <-
    query
      connection
      "SELECT 1::int FROM pg_advisory_xact_lock(7434, hashtext(?))"
      (Only vtaWalletAddress) :: IO [Only Int]
  priorRows <-
    query
      connection
      "SELECT EXISTS (SELECT 1 FROM legal_terms_acceptances WHERE wallet_address = ?)"
      (Only vtaWalletAddress) :: IO [Only Bool]
  let hadPriorAcceptance = case priorRows of
        [Only True] -> True
        _ -> False
  insertedRows <-
    query
      connection
      "INSERT INTO legal_terms_acceptances (wallet_address, terms_version, signed_message, signature, signed_at) \
      \VALUES (?, ?, ?, ?, ?) \
      \ON CONFLICT (wallet_address, terms_version) DO NOTHING \
      \RETURNING wallet_address, terms_version, signed_message, signature, signed_at, accepted_at"
      (vtaWalletAddress, vtaTermsVersion, vtaSignedMessage, vtaSignature, vtaSignedAt)
  case insertedRows of
    (record : _) -> pure (record, not hadPriorAcceptance)
    [] -> do
      mRecord <- getAcceptance connection vtaWalletAddress vtaTermsVersion
      case mRecord of
        Just record -> pure (record, False)
        Nothing -> ioError $ userError "Failed to read persisted legal terms acceptance"

formatIsoUtc :: Integer -> Text
formatIsoUtc =
  T.pack
    . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ"
    . posixSecondsToUTCTime
    . fromInteger

zeroAddress :: Text
zeroAddress = "0x0000000000000000000000000000000000000000"
