module Plether.Legal.TermsAcceptance
  ( TermsAcceptanceRecord (..)
  , VerifiedTermsAcceptance (..)
  , currentTermsVersion
  , maxSignatureClockSkewSeconds
  , normalizeWalletAddress
  , validTermsVersion
  , renderTermsAcceptanceMessage
  , verifyTermsAcceptanceSignature
  , ensureSchema
  , getAcceptance
  , saveAcceptance
  ) where

import Control.Monad (void)
import Data.List (find)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Database.PostgreSQL.Simple (Connection, Only (..), execute, execute_, query, withTransaction)
import Database.PostgreSQL.Simple.FromRow (FromRow (..), field)
import Plether.Insights.Registration.Wallet (recoverPersonalSignAddress)
import Plether.Utils.Address (isValidAddress)

currentTermsVersion :: Text
currentTermsVersion = "2026-12-mainnet-v1"

maxSignatureClockSkewSeconds :: Integer
maxSignatureClockSkewSeconds = 900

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
renderTermsAcceptanceMessage rawWallet termsVersion signedAtEpoch = do
  wallet <- normalizeWalletAddress rawWallet
  if not (validTermsVersion termsVersion)
    then Left "Terms version is invalid"
    else if signedAtEpoch <= 0
      then Left "Signature timestamp is invalid"
      else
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

verifyTermsAcceptanceSignature
  :: Integer
  -> Text
  -> Text
  -> Integer
  -> Text
  -> IO (Either Text VerifiedTermsAcceptance)
verifyTermsAcceptanceSignature nowEpoch rawWallet termsVersion signedAtEpoch rawSignature
  | termsVersion /= currentTermsVersion =
      pure $ Left "Terms version is no longer current. Refresh and review the latest Terms of Service."
  | signedAtEpoch <= 0 || abs (nowEpoch - signedAtEpoch) > maxSignatureClockSkewSeconds =
      pure $ Left "Signature timestamp is expired or out of sync. Please sign again."
  | otherwise =
      case normalizeWalletAddress rawWallet of
        Left err -> pure $ Left err
        Right wallet ->
          case renderTermsAcceptanceMessage wallet termsVersion signedAtEpoch of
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
saveAcceptance connection VerifiedTermsAcceptance {..} = withTransaction connection $ do
  void $
    execute
      connection
      "INSERT INTO legal_terms_acceptances (wallet_address, terms_version, signed_message, signature, signed_at) \
      \VALUES (?, ?, ?, ?, ?) \
      \ON CONFLICT (wallet_address, terms_version) DO NOTHING"
      (vtaWalletAddress, vtaTermsVersion, vtaSignedMessage, vtaSignature, vtaSignedAt)
  mRecord <- getAcceptance connection vtaWalletAddress vtaTermsVersion
  case mRecord of
    Just record -> pure record
    Nothing -> ioError $ userError "Failed to read persisted legal terms acceptance"

formatIsoUtc :: Integer -> Text
formatIsoUtc =
  T.pack
    . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ"
    . posixSecondsToUTCTime
    . fromInteger

zeroAddress :: Text
zeroAddress = "0x0000000000000000000000000000000000000000"
