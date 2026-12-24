module Plether.Handlers.DivisionsRegistration
  ( DiscordConfig
  , discordPublicOrigin
  , loadDiscordConfig
  , loadDivisionsDiscordConfig
  , ensureDivisionsSchema
  , cleanupExpiredDivisionsSessions
  , registerDivisionsRegistrationRoutes
  ) where

import Control.Applicative ((<|>))
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (FromJSON (..), Value, eitherDecode, object, withObject, (.:), (.=))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base64 as B64
import qualified Data.ByteString.Lazy as LBS
import Data.Char (isControl, isSpace)
import Data.Int (Int64)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Lazy as LT
import Data.Time (UTCTime, getCurrentTime)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Database.PostgreSQL.Simple (Connection, Only (..), execute, execute_, query, withTransaction)
import Database.PostgreSQL.Simple.FromRow (FromRow (..), field)
import Database.PostgreSQL.Simple.Types (Binary (..))
import Network.HTTP.Client
  ( Manager, Request (..), RequestBody (..), applyBasicAuth, httpLbs
  , parseRequest, responseBody, responseStatus, responseTimeoutMicro
  )
import Network.HTTP.Types.Status (status303, statusCode)
import Network.HTTP.Types.URI (renderSimpleQuery)
import qualified Network.Wai as Wai
import Plether.Config (Config (..))
import Plether.Database (DbPool, withDb)
import qualified Plether.Database.Insights.Registration as LegacyDb
import Plether.Handlers.InsightsRegistration
  ( TradingAccountProof (..), TradingAccountVerifier, readBoundedRequestBody, registrationHeaders
  , respondError, safeRegistrationIO, trustedClientIp, validateJsonRequest
  )
import Plether.Insights.Registration.Config (RegistrationConfig (..))
import Plether.Insights.Registration.Crypto
  ( base64UrlNoPad, constantTimeEqual, generateHexToken, generateOpaqueToken
  , generateUuidV4, secretDigest
  )
import Plether.Insights.Registration.Provider (verifyTurnstileWith)
import Plether.Insights.Registration.Types
  ( RegistrationError, RegistrationErrorCode (..), SessionRequest (..)
  , WalletChallengeRequest (..), WalletVerifyRequest (..), registrationError
  )
import Plether.Insights.Registration.Wallet
  ( recoverPersonalSignAddress, renderDivisionsWalletChallenge
  , walletChallengeLifetimeSeconds
  )
import Plether.Utils.Address (isValidAddress)
import System.Environment (lookupEnv)
import Text.Read (readMaybe)
import Web.Scotty
  ( ActionM, ScottyM, get, json, post, queryParamMaybe, request
  , setHeader, status
  )

data DiscordConfig = DiscordConfig
  { dcClientId :: Text
  , dcClientSecret :: Text
  , dcCallbackUrl :: Text
  , dcRulesVersion :: Text
  , dcPrivacyVersion :: Text
  , dcPublicOrigin :: Text
  , dcOriginToken :: BS.ByteString
  , dcOriginTokenNext :: Maybe BS.ByteString
  , dcTurnstileSecretKey :: Text
  , dcTurnstileExpectedHostname :: Text
  , dcTurnstileExpectedAction :: Text
  , dcLookupHmacKey :: BS.ByteString
  , dcSessionTtlSeconds :: Integer
  , dcIpRateLimitPerMinute :: Int
  }

discordPublicOrigin :: DiscordConfig -> Text
discordPublicOrigin = dcPublicOrigin

cleanupExpiredDivisionsSessions :: Connection -> IO Int64
cleanupExpiredDivisionsSessions connection =
  execute_ connection
    "WITH expired AS (\
    \ SELECT session_digest FROM insights_divisions_link_sessions WHERE expires_at <= NOW()\
    \ ORDER BY expires_at LIMIT 500 FOR UPDATE SKIP LOCKED)\
    \ DELETE FROM insights_divisions_link_sessions s USING expired e\
    \ WHERE s.session_digest = e.session_digest"

-- Divisions linking is independent of the historical competition. When the
-- legacy competition registration config is provisioned it reuses the shared
-- edge, Turnstile and HMAC keys; otherwise (e.g. Arbitrum One mainnet) it
-- loads those transport/Turnstile/HMAC settings standalone without requiring
-- X OAuth or email encryption keys.
loadDiscordConfig :: RegistrationConfig -> IO (Either String (Maybe DiscordConfig))
loadDiscordConfig = loadDivisionsDiscordConfig . Just

loadDivisionsDiscordConfig :: Maybe RegistrationConfig -> IO (Either String (Maybe DiscordConfig))
loadDivisionsDiscordConfig mReg = do
  enabled <- lookupEnv "INSIGHTS_DIVISIONS_REGISTRATION_ENABLED"
  case enabled of
    Nothing -> pure $ Right Nothing
    Just "false" -> pure $ Right Nothing
    Just "true" -> do
      clientId <- lookupEnv "DISCORD_OAUTH_CLIENT_ID"
      clientSecret <- lookupEnv "DISCORD_OAUTH_CLIENT_SECRET"
      callback <- lookupEnv "DISCORD_OAUTH_CALLBACK_URL"
      rules <- lookupEnv "INSIGHTS_DIVISIONS_RULES_VERSION"
      privacy <- lookupEnv "INSIGHTS_DIVISIONS_PRIVACY_VERSION"
      eTransport <- case mReg of
        Just reg ->
          pure $ Right
            ( rcPublicOrigin reg
            , rcOriginToken reg
            , rcOriginTokenNext reg
            , rcTurnstileSecretKey reg
            , rcTurnstileExpectedHostname reg
            , rcTurnstileExpectedAction reg
            , rcLookupHmacKey reg
            , rcSessionTtlSeconds reg
            , rcIpRateLimitPerMinute reg
            )
        Nothing -> loadStandaloneTransport
      pure $ do
        (publicOrigin, originToken, originTokenNext, turnstileSecret, turnstileHost, turnstileAction, hmacKey, sessionTtl, ipRate) <- eTransport
        cid <- required "DISCORD_OAUTH_CLIENT_ID" clientId
        secret <- required "DISCORD_OAUTH_CLIENT_SECRET" clientSecret
        uri <- required "DISCORD_OAUTH_CALLBACK_URL" callback
        rulesVersion <- required "INSIGHTS_DIVISIONS_RULES_VERSION" rules
        privacyVersion <- required "INSIGHTS_DIVISIONS_PRIVACY_VERSION" privacy
        if T.all (`elem` ['0'..'9']) cid && T.length cid >= 17 && T.length cid <= 22
          && T.length secret >= 16 && T.length secret <= 256
          && uri == publicOrigin <> "/api/insights/v1/divisions/registrations/discord/callback"
          && validVersion rulesVersion && validVersion privacyVersion
          then Right $ Just DiscordConfig
            { dcClientId = cid
            , dcClientSecret = secret
            , dcCallbackUrl = uri
            , dcRulesVersion = rulesVersion
            , dcPrivacyVersion = privacyVersion
            , dcPublicOrigin = publicOrigin
            , dcOriginToken = originToken
            , dcOriginTokenNext = originTokenNext
            , dcTurnstileSecretKey = turnstileSecret
            , dcTurnstileExpectedHostname = turnstileHost
            , dcTurnstileExpectedAction = turnstileAction
            , dcLookupHmacKey = hmacKey
            , dcSessionTtlSeconds = sessionTtl
            , dcIpRateLimitPerMinute = ipRate
            }
          else Left "Divisions Discord OAuth or consent configuration is invalid"
    _ -> pure $ Left "INSIGHTS_DIVISIONS_REGISTRATION_ENABLED must be true or false"
  where
    required name = maybe (Left $ name <> " is required") $ \value ->
      let textValue = T.pack value
       in if T.null textValue || textValue /= T.strip textValue
            then Left $ name <> " is required without surrounding whitespace"
            else Right textValue
    validVersion value = T.length value <= 64 && T.all (\c -> c `elem` ['a'..'z'] || c `elem` ['A'..'Z'] || c `elem` ['0'..'9'] || c `elem` ['-', '_', '.']) value
    loadStandaloneTransport = do
      originRaw <- lookupEnv "INSIGHTS_REGISTRATION_PUBLIC_ORIGIN"
      tokenRaw <- lookupEnv "INSIGHTS_REGISTRATION_ORIGIN_TOKEN"
      tokenNextRaw <- lookupEnv "INSIGHTS_REGISTRATION_ORIGIN_TOKEN_NEXT"
      turnstileSecretRaw <- lookupEnv "TURNSTILE_SECRET_KEY"
      turnstileHostRaw <- lookupEnv "TURNSTILE_EXPECTED_HOSTNAME"
      turnstileActionRaw <- lookupEnv "TURNSTILE_EXPECTED_ACTION"
      divHmacRaw <- lookupEnv "DIVISIONS_SESSION_HMAC_KEY_BASE64"
      legacyHmacRaw <- lookupEnv "INSIGHTS_REGISTRATION_EMAIL_HMAC_KEY_BASE64"
      ttlRaw <- lookupEnv "INSIGHTS_REGISTRATION_SESSION_TTL_SECONDS"
      ipRateRaw <- lookupEnv "INSIGHTS_REGISTRATION_IP_RATE_LIMIT_PER_MINUTE"
      pure $ do
        origin <- required "INSIGHTS_REGISTRATION_PUBLIC_ORIGIN" originRaw
        if origin `elem` ["https://insights.plether.com", "https://insights.sepolia.plether.com"]
          then pure ()
          else Left "INSIGHTS_REGISTRATION_PUBLIC_ORIGIN must equal https://insights.plether.com or https://insights.sepolia.plether.com"
        tokText <- required "INSIGHTS_REGISTRATION_ORIGIN_TOKEN" tokenRaw
        let tokBytes = TE.encodeUtf8 tokText
        if BS.length tokBytes >= 32 && not (T.isPrefixOf "REPLACE_WITH_" tokText) && not (T.any (\c -> isControl c || isSpace c) tokText)
          then pure ()
          else Left "INSIGHTS_REGISTRATION_ORIGIN_TOKEN must be at least 32 non-whitespace characters"
        nextTok <- case tokenNextRaw of
          Nothing -> Right Nothing
          Just "" -> Right Nothing
          Just nextRaw -> do
            nt <- required "INSIGHTS_REGISTRATION_ORIGIN_TOKEN_NEXT" (Just nextRaw)
            let nb = TE.encodeUtf8 nt
            if BS.length nb >= 32 && not (T.isPrefixOf "REPLACE_WITH_" nt) && not (T.any (\c -> isControl c || isSpace c) nt) && nb /= tokBytes
              then Right (Just nb)
              else Left "INSIGHTS_REGISTRATION_ORIGIN_TOKEN_NEXT is invalid or duplicates the current token"
        tsSecret <- required "TURNSTILE_SECRET_KEY" turnstileSecretRaw
        if BS.length (TE.encodeUtf8 tsSecret) >= 16 && not (T.isPrefixOf "REPLACE_WITH_" tsSecret)
          then pure ()
          else Left "TURNSTILE_SECRET_KEY must be at least 16 non-placeholder characters"
        tsHost <- required "TURNSTILE_EXPECTED_HOSTNAME" turnstileHostRaw
        if "https://" <> tsHost == origin
          then pure ()
          else Left "TURNSTILE_EXPECTED_HOSTNAME must match INSIGHTS_REGISTRATION_PUBLIC_ORIGIN"
        let tsAction = T.pack $ fromMaybe "competition_registration" (turnstileActionRaw >>= \v -> if null v then Nothing else Just v)
        if tsAction == "competition_registration"
          then pure ()
          else Left "TURNSTILE_EXPECTED_ACTION must equal competition_registration"
        hmacText <- required "DIVISIONS_SESSION_HMAC_KEY_BASE64" (divHmacRaw <|> legacyHmacRaw)
        hmacBytes <- case B64.decode (TE.encodeUtf8 hmacText) of
          Right decoded | BS.length decoded >= 32 -> Right decoded
          _ -> Left "DIVISIONS_SESSION_HMAC_KEY_BASE64 must be base64 decoding to at least 32 bytes"
        ttl <- parseBounded "INSIGHTS_REGISTRATION_SESSION_TTL_SECONDS" 300 3600 1800 ttlRaw
        ipRate <- fromInteger <$> parseBounded "INSIGHTS_REGISTRATION_IP_RATE_LIMIT_PER_MINUTE" 1 1000 10 ipRateRaw
        Right (origin, tokBytes, nextTok, tsSecret, tsHost, tsAction, hmacBytes, ttl, ipRate)
    parseBounded _ _ _ defVal Nothing = Right defVal
    parseBounded _ _ _ defVal (Just "") = Right defVal
    parseBounded name lo hi _ (Just raw) =
      case readMaybe raw of
        Just n | n >= lo && n <= hi -> Right n
        _ -> Left $ name <> " must be between " <> show lo <> " and " <> show hi

data LinkSession = LinkSession
  { lsExpiresAt :: UTCTime
  , lsDiscordId :: Maybe Text
  , lsDiscordName :: Maybe Text
  , lsOwner :: Maybe Text
  , lsTradingAccount :: Maybe Text
  , lsCompleted :: Bool
  }

instance FromRow LinkSession where
  fromRow = LinkSession <$> field <*> field <*> field <*> field <*> field <*> field

data Authenticated = Authenticated
  { auToken :: Text
  , auDigest :: BS.ByteString
  , auSession :: LinkSession
  }

data CompleteRequest = CompleteRequest Bool Bool Text Text
instance FromJSON CompleteRequest where
  parseJSON = withObject "CompleteRequest" $ \v ->
    CompleteRequest <$> v .: "acceptRules" <*> v .: "acceptPrivacy" <*> v .: "rulesVersion" <*> v .: "privacyVersion"

data DiscordToken = DiscordToken Text Text Text
instance FromJSON DiscordToken where
  parseJSON = withObject "DiscordToken" $ \v -> DiscordToken <$> v .: "access_token" <*> v .: "token_type" <*> v .: "scope"

data DiscordUser = DiscordUser Text Text
instance FromJSON DiscordUser where
  parseJSON = withObject "DiscordUser" $ \v -> DiscordUser <$> v .: "id" <*> v .: "username"

registerDivisionsRegistrationRoutes :: DbPool -> TradingAccountVerifier -> Config -> Manager -> Maybe DiscordConfig -> ScottyM ()
registerDivisionsRegistrationRoutes pool verifyTradingAccount config manager maybeDiscord =
  case maybeDiscord of
    Just discord -> do

          post "/api/insights/v1/divisions/registrations/session" $ do
            checked <- guardRequest pool discord False
            case checked of
              Left err -> respondError err
              Right waiRequest -> do
                body <- decodeBody
                case body of
                  Left err -> respondError err
                  Right (SessionRequest turnstileToken) -> do
                    outcome <- safeRegistrationIO $ do
                      now <- getCurrentTime
                      nonce <- generateUuidV4
                      let trustedIp = either (const "") id $ trustedClientIp waiRequest
                      verified <-
                        verifyTurnstileWith
                          manager
                          (dcTurnstileSecretKey discord)
                          (dcTurnstileExpectedHostname discord)
                          (dcTurnstileExpectedAction discord)
                          now
                          trustedIp
                          nonce
                          turnstileToken
                      case verified of
                        Left err -> pure $ Left err
                        Right _ -> do
                          token <- generateOpaqueToken 32
                          let sessionDigest = tokenDigest discord token
                          withDb pool $ \connection -> do
                            _ <- execute_ connection "DELETE FROM insights_divisions_link_sessions WHERE expires_at<NOW()"
                            _ <- execute connection
                              "INSERT INTO insights_divisions_link_sessions (session_digest, expires_at) VALUES (?, NOW() + (? * INTERVAL '1 second'))"
                              (Binary sessionDigest, dcSessionTtlSeconds discord)
                            pure ()
                          pure $ Right token
                    case outcome of
                      Left err -> respondError err
                      Right token -> do
                        setSessionCookie discord token
                        loaded <- liftIO $ loadSession pool discord token
                        maybe (respondError expiredSession) (json . sessionResponse discord) loaded

          get "/api/insights/v1/divisions/registrations/session" $ do
            checked <- guardRequest pool discord False
            case checked of
              Left err -> respondError err
              Right waiRequest -> do
                loaded <- liftIO $ maybe (pure Nothing) (loadSession pool discord) $ sessionCookie waiRequest
                maybe (respondError expiredSession) (json . sessionResponse discord) loaded

          post "/api/insights/v1/divisions/registrations/discord/authorize" $ do
            authenticated <- guardMutation pool discord
            case authenticated of
              Left err -> respondError err
              Right auth -> do
                body <- decodeBody
                case body of
                  Left err -> respondError err
                  Right (_ :: EmptyObject) -> do
                    stateToken <- liftIO $ generateOpaqueToken 32
                    stored <- liftIO $ withDb pool $ \connection -> execute connection
                      "UPDATE insights_divisions_link_sessions SET oauth_state_digest=?, oauth_expires_at=NOW() + INTERVAL '10 minutes', discord_id=NULL, discord_username=NULL, owner_wallet=NULL, trading_account=NULL, challenge_message=NULL, challenge_owner=NULL, challenge_expires_at=NULL, updated_at=NOW() WHERE session_digest=? AND expires_at>NOW() AND completed_at IS NULL"
                      (Binary $ digest discord "divisions-oauth-state" stateToken, Binary $ auDigest auth)
                    if stored /= 1 then respondError expiredSession else
                      json $ object ["authorizationUrl" .= discordAuthorizationUrl discord stateToken]

          get "/api/insights/v1/divisions/registrations/discord/callback" $ do
            checked <- guardRequest pool discord True
            case checked of
              Left err -> respondError err
              Right waiRequest -> do
                maybeCode <- queryParamMaybe "code"
                maybeState <- queryParamMaybe "state"
                let token = sessionCookie waiRequest
                    validCode = maybeCode >>= boundedCode
                    validState = maybeState >>= boundedState
                case (token, validCode, validState) of
                  (Just sessionToken, Just code, Just stateToken) -> do
                    outcome <- safeRegistrationIO $ do
                      let sessionDigest = tokenDigest discord sessionToken
                      consumed <- withDb pool $ \connection -> execute connection
                        "UPDATE insights_divisions_link_sessions SET oauth_state_digest=NULL, oauth_expires_at=NULL, updated_at=NOW() WHERE session_digest=? AND oauth_state_digest=? AND oauth_expires_at>NOW() AND expires_at>NOW() AND completed_at IS NULL"
                        (Binary sessionDigest, Binary $ digest discord "divisions-oauth-state" stateToken)
                      if consumed /= 1 then pure $ Left invalidRequest else do
                        identified <- fetchDiscordIdentity manager discord code
                        case identified of
                          Left err -> pure $ Left err
                          Right (DiscordUser discordId username) -> do
                            updated <- withDb pool $ \connection -> execute connection
                              "UPDATE insights_divisions_link_sessions SET discord_id=?, discord_username=?, owner_wallet=NULL, trading_account=NULL, challenge_message=NULL, challenge_owner=NULL, challenge_expires_at=NULL, updated_at=NOW() WHERE session_digest=? AND expires_at>NOW() AND completed_at IS NULL"
                              (discordId, username, Binary sessionDigest)
                            pure $ if updated == 1 then Right () else Left expiredSession
                    case outcome of
                      Left _ -> pure ()
                      Right () -> setSessionCookie discord sessionToken
                  _ -> pure ()
                status status303
                setHeader "Location" $ LT.fromStrict $ dcPublicOrigin discord <> "/register"

          post "/api/insights/v1/divisions/registrations/wallet/challenge" $ do
            authenticated <- guardMutation pool discord
            case authenticated of
              Left err -> respondError err
              Right auth -> do
                body <- decodeBody
                case body of
                  Left err -> respondError err
                  Right (WalletChallengeRequest ownerAddress) -> do
                    outcome <- safeRegistrationIO $ do
                      let owner = T.toLower ownerAddress
                      if not $ validOwner ownerAddress then pure $ Left invalidRequest else
                        case lsDiscordId $ auSession auth of
                          Nothing -> pure $ Left incomplete
                          Just _ -> do
                            issuedAt <- floor <$> getPOSIXTime
                            nonce <- generateHexToken 16
                            let expiresAt = issuedAt + walletChallengeLifetimeSeconds
                            case renderDivisionsWalletChallenge (dcPublicOrigin discord) (cfgPerpsChainId config) owner nonce issuedAt expiresAt of
                              Left _ -> pure $ Left invalidRequest
                              Right message -> do
                                updated <- withDb pool $ \connection -> execute connection
                                  "UPDATE insights_divisions_link_sessions SET challenge_message=?, challenge_owner=?, challenge_expires_at=NOW() + INTERVAL '5 minutes', owner_wallet=NULL, trading_account=NULL, updated_at=NOW() WHERE session_digest=? AND discord_id IS NOT NULL AND expires_at>NOW() AND completed_at IS NULL"
                                  (message, owner, Binary $ auDigest auth)
                                pure $ if updated == 1 then Right message else Left expiredSession
                    either respondError (json . (\message -> object ["message" .= message])) outcome

          post "/api/insights/v1/divisions/registrations/wallet/verify" $ do
            authenticated <- guardMutation pool discord
            case authenticated of
              Left err -> respondError err
              Right auth -> do
                body <- decodeBody
                case body of
                  Left err -> respondError err
                  Right (WalletVerifyRequest ownerAddress signature) -> do
                    outcome <- safeRegistrationIO $ do
                      let owner = T.toLower ownerAddress
                      if not $ validOwner ownerAddress then pure $ Left invalidRequest else do
                        claimed <- withDb pool $ \connection -> do
                          rows <- query connection
                            "WITH claimed AS (SELECT session_digest, challenge_message FROM insights_divisions_link_sessions WHERE session_digest=? AND challenge_owner=? AND challenge_message IS NOT NULL AND challenge_expires_at>NOW() AND expires_at>NOW() AND completed_at IS NULL FOR UPDATE) UPDATE insights_divisions_link_sessions s SET challenge_message=NULL, challenge_owner=NULL, challenge_expires_at=NULL, updated_at=NOW() FROM claimed WHERE s.session_digest=claimed.session_digest RETURNING claimed.challenge_message"
                            (Binary $ auDigest auth, owner) :: IO [Only (Maybe Text)]
                          pure rows
                        -- Consume the challenge before signature verification.
                        case claimed of
                          [Only (Just message)] -> do
                            recovered <- recoverPersonalSignAddress message signature
                            case recovered of
                              Right signer | signer == owner -> do
                                proof <- verifyTradingAccount owner
                                case proof of
                                  Left err -> pure $ Left err
                                  Right accountProof -> do
                                    updated <- withDb pool $ \connection -> execute connection
                                      "UPDATE insights_divisions_link_sessions SET owner_wallet=?, trading_account=?, updated_at=NOW() WHERE session_digest=? AND discord_id IS NOT NULL AND expires_at>NOW() AND completed_at IS NULL"
                                      (owner, tapTradingAccount accountProof, Binary $ auDigest auth)
                                    pure $ if updated == 1 then Right () else Left expiredSession
                              _ -> pure $ Left $ registrationError InvalidSignature "Wallet signature is invalid"
                          _ -> pure $ Left $ registrationError ExpiredChallenge "Wallet challenge expired or was already used"
                    case outcome of
                      Left err -> respondError err
                      Right () -> do
                        loaded <- liftIO $ loadSession pool discord $ auToken auth
                        maybe (respondError expiredSession) (json . sessionResponse discord) loaded

          post "/api/insights/v1/divisions/registrations/complete" $ do
            authenticated <- guardMutation pool discord
            case authenticated of
              Left err -> respondError err
              Right auth -> do
                body <- decodeBody
                case body of
                  Left err -> respondError err
                  Right (CompleteRequest acceptRules acceptPrivacy rulesVersion privacyVersion) -> do
                    outcome <- safeRegistrationIO $ do
                      let session = auSession auth
                      if not (acceptRules && acceptPrivacy) || rulesVersion /= dcRulesVersion discord || privacyVersion /= dcPrivacyVersion discord
                        then pure $ Left $ registrationError ConsentMismatch "Rules and privacy acceptance are required"
                        else case (lsDiscordId session, lsDiscordName session, lsOwner session, lsTradingAccount session) of
                          (Just discordId, Just username, Just owner, Just account) -> do
                            proof <- verifyTradingAccount owner
                            case proof of
                              Right latest | tapTradingAccount latest == account -> do
                                completed <- withDb pool $ \connection -> withTransaction connection $ do
                                  current <- query connection
                                    "SELECT discord_id, discord_username, owner_wallet, trading_account, completed_at IS NOT NULL FROM insights_divisions_link_sessions WHERE session_digest=? AND expires_at>NOW() FOR UPDATE"
                                    (Only $ Binary $ auDigest auth) :: IO [(Maybe Text, Maybe Text, Maybe Text, Maybe Text, Bool)]
                                  if current /= [(Just discordId, Just username, Just owner, Just account, False)]
                                    then pure $ Left expiredSession
                                    else do
                                      inserted <- execute connection
                                        "INSERT INTO insights_divisions_links (discord_id, discord_username, owner_wallet, trading_account, rules_version, privacy_version) VALUES (?, ?, ?, ?, ?, ?) ON CONFLICT DO NOTHING"
                                        (discordId, username, owner, account, rulesVersion, privacyVersion)
                                      same <- query connection
                                        "SELECT EXISTS (SELECT 1 FROM insights_divisions_links WHERE discord_id=? AND owner_wallet=? AND trading_account=?)"
                                        (discordId, owner, account) :: IO [Only Bool]
                                      if inserted /= 1 && same /= [Only True]
                                        then pure $ Left $ registrationError DuplicateRegistration "This Discord account or wallet is already linked"
                                        else do
                                          _ <- execute connection
                                            "UPDATE insights_divisions_links SET discord_username=?, rules_version=?, privacy_version=? WHERE discord_id=? AND owner_wallet=? AND trading_account=?"
                                            (username, rulesVersion, privacyVersion, discordId, owner, account)
                                          updated <- execute connection
                                            "UPDATE insights_divisions_link_sessions SET completed_at=NOW(), updated_at=NOW() WHERE session_digest=? AND completed_at IS NULL"
                                            (Only $ Binary $ auDigest auth)
                                          pure $ if updated == 1 then Right () else Left expiredSession
                                pure completed
                              Left err -> pure $ Left err
                              _ -> pure $ Left incomplete
                          _ -> pure $ Left incomplete
                    case outcome of
                      Left err -> respondError err
                      Right () -> do
                        loaded <- liftIO $ loadSession pool discord $ auToken auth
                        maybe (respondError expiredSession) (json . sessionResponse discord) loaded

    Nothing -> pure ()

data EmptyObject = EmptyObject
instance FromJSON EmptyObject where
  parseJSON = withObject "EmptyObject" $ \v -> if null v then pure EmptyObject else fail "Expected empty object"

ensureDivisionsSchema :: Connection -> IO ()
ensureDivisionsSchema connection = do
  _ <- execute_ connection
    "CREATE TABLE IF NOT EXISTS insights_divisions_links (discord_id TEXT PRIMARY KEY, discord_username TEXT NOT NULL, owner_wallet TEXT NOT NULL UNIQUE, trading_account TEXT NOT NULL UNIQUE, legacy_trading_account TEXT CHECK (legacy_trading_account IS NULL OR (legacy_trading_account ~ '^0x[0-9a-f]{40}$' AND legacy_trading_account <> trading_account)), rules_version TEXT NOT NULL, privacy_version TEXT NOT NULL, created_at TIMESTAMPTZ NOT NULL DEFAULT NOW(), CHECK (discord_id ~ '^[0-9]{17,22}$'), CHECK (owner_wallet ~ '^0x[0-9a-f]{40}$'), CHECK (trading_account ~ '^0x[0-9a-f]{40}$'))"
  _ <- execute_ connection
    "ALTER TABLE insights_divisions_links ADD COLUMN IF NOT EXISTS legacy_trading_account TEXT CHECK (legacy_trading_account IS NULL OR (legacy_trading_account ~ '^0x[0-9a-f]{40}$' AND legacy_trading_account <> trading_account))"
  _ <- execute_ connection
    "CREATE UNIQUE INDEX IF NOT EXISTS idx_insights_divisions_links_legacy_trading_account ON insights_divisions_links(legacy_trading_account) WHERE legacy_trading_account IS NOT NULL"
  _ <- execute_ connection
    "CREATE TABLE IF NOT EXISTS insights_divisions_link_sessions (session_digest BYTEA PRIMARY KEY, expires_at TIMESTAMPTZ NOT NULL, oauth_state_digest BYTEA, oauth_expires_at TIMESTAMPTZ, discord_id TEXT, discord_username TEXT, owner_wallet TEXT, trading_account TEXT, challenge_message TEXT, challenge_owner TEXT, challenge_expires_at TIMESTAMPTZ, completed_at TIMESTAMPTZ, updated_at TIMESTAMPTZ NOT NULL DEFAULT NOW(), CHECK (octet_length(session_digest)=32), CHECK (oauth_state_digest IS NULL OR octet_length(oauth_state_digest)=32), CHECK (num_nonnulls(oauth_state_digest,oauth_expires_at) IN (0,2)), CHECK (num_nonnulls(challenge_message,challenge_owner,challenge_expires_at) IN (0,3)))"
  _ <- execute_ connection "CREATE INDEX IF NOT EXISTS idx_insights_divisions_link_sessions_expiry ON insights_divisions_link_sessions(expires_at)"
  _ <- execute_ connection
    "CREATE TABLE IF NOT EXISTS insights_registration_rate_limits (scope_digest BYTEA NOT NULL, window_epoch_minute BIGINT NOT NULL, request_count INTEGER NOT NULL, updated_at TIMESTAMPTZ NOT NULL DEFAULT NOW(), PRIMARY KEY(scope_digest, window_epoch_minute), CHECK (octet_length(scope_digest)=32 AND window_epoch_minute >= 0 AND request_count > 0))"
  _ <- execute_ connection "CREATE INDEX IF NOT EXISTS idx_insights_registration_rate_limits_window ON insights_registration_rate_limits(window_epoch_minute)"
  pure ()

loadSession :: DbPool -> DiscordConfig -> Text -> IO (Maybe Authenticated)
loadSession pool config token = do
  let tokenHash = tokenDigest config token
  rows <- withDb pool $ \connection -> query connection
    "SELECT expires_at, discord_id, discord_username, owner_wallet, trading_account, completed_at IS NOT NULL FROM insights_divisions_link_sessions WHERE session_digest=? AND expires_at>NOW()"
    (Only $ Binary tokenHash)
  pure $ case rows of
    [session] -> Just $ Authenticated token tokenHash session
    _ -> Nothing

sessionResponse :: DiscordConfig -> Authenticated -> Value
sessionResponse discord authenticated = object ["registration" .= object
  [ "status" .= (if lsCompleted session then "completed" else "in_progress" :: Text)
  , "csrfToken" .= csrfToken discord (auToken authenticated)
  , "expiresAt" .= lsExpiresAt session
  , "steps" .= object ["discord" .= (if lsDiscordId session == Nothing then "pending" else "verified" :: Text), "wallet" .= (if lsOwner session == Nothing then "pending" else "verified" :: Text), "completed" .= lsCompleted session]
  , "identity" .= fmap (\username -> object ["username" .= username]) (lsDiscordName session)
  , "wallet" .= case (lsOwner session, lsTradingAccount session) of
      (Just owner, Just account) -> Just $ object ["ownerAddress" .= owner, "tradingAccount" .= account]
      _ -> Nothing
  , "requiredConsents" .= object ["rulesVersion" .= dcRulesVersion discord, "privacyVersion" .= dcPrivacyVersion discord]
  ]] where session = auSession authenticated

guardRequest :: DbPool -> DiscordConfig -> Bool -> ActionM (Either RegistrationError Wai.Request)
guardRequest pool config callback = do
  registrationHeaders
  waiRequest <- request
  let headers = Wai.requestHeaders waiRequest
      edgeToken = lookup "X-Plether-Registration-Origin" headers
      edgeAllowed = maybe False (\supplied -> BS.length supplied <= 512 &&
        (constantTimeEqual supplied (dcOriginToken config) || maybe False (constantTimeEqual supplied) (dcOriginTokenNext config))) edgeToken
      originAllowed = lookup "Origin" headers == Just (TE.encodeUtf8 $ dcPublicOrigin config)
  if not edgeAllowed || not originAllowed then pure $ Left $ registrationError OriginRejected "Registration request origin was rejected"
    else if callback then pure $ Right waiRequest
    else case trustedClientIp waiRequest of
      Left err -> pure $ Left err
      Right ip -> do
        allowed <- safeRegistrationIO $ Right <$> withDb pool (\connection ->
          LegacyDb.registrationRateLimitAllowed connection
            (digest config "divisions-rate-ip" ip) (dcIpRateLimitPerMinute config))
        pure $ case allowed of
          Left err -> Left err
          Right False -> Left $ registrationError RateLimited "Too many registration requests"
          Right True -> Right waiRequest

guardMutation :: DbPool -> DiscordConfig -> ActionM (Either RegistrationError Authenticated)
guardMutation pool config = do
  checked <- guardRequest pool config False
  case checked of
    Left err -> pure $ Left err
    Right waiRequest -> case (sessionCookie waiRequest, lookup "X-Registration-CSRF" $ Wai.requestHeaders waiRequest) of
      (Just token, Just supplied) -> do
        loaded <- liftIO $ loadSession pool config token
        pure $ case loaded of
          Nothing -> Left expiredSession
          Just auth | constantTimeEqual supplied (TE.encodeUtf8 $ csrfToken config token) -> Right auth
          _ -> Left $ registrationError CsrfFailed "Registration CSRF check failed"
      _ -> pure $ Left expiredSession

decodeBody :: FromJSON a => ActionM (Either RegistrationError a)
decodeBody = do
  waiRequest <- request
  case validateJsonRequest waiRequest of
    Left err -> pure $ Left err
    Right () -> do
      bounded <- liftIO $ readBoundedRequestBody (16 * 1024) waiRequest
      pure $ case bounded of
        Left () -> Left invalidRequest
        Right body -> either (const $ Left invalidRequest) Right $ eitherDecode body

sessionCookie :: Wai.Request -> Maybe Text
sessionCookie waiRequest = do
  raw <- lookup "Cookie" $ Wai.requestHeaders waiRequest
  let matches = [BS.drop 1 value | part <- BS.split 59 raw,
        let (name, value) = BS.break (== 61) $ BS.dropWhile (== 32) part,
        name == "__Host-plether_divisions", not $ BS.null value]
  case matches of
    [value] | BS.length value == 43 ->
      case TE.decodeUtf8' value of
        Left _ -> Nothing
        Right token -> token <$ if boundedState token == Just token then Just () else Nothing
    _ -> Nothing

setSessionCookie :: DiscordConfig -> Text -> ActionM ()
setSessionCookie config token = setHeader "Set-Cookie" $ LT.fromStrict $
  "__Host-plether_divisions=" <> token <> "; Path=/; Max-Age="
    <> T.pack (show $ dcSessionTtlSeconds config) <> "; Secure; HttpOnly; SameSite=Lax"

csrfToken :: DiscordConfig -> Text -> Text
csrfToken config token = base64UrlNoPad $ digest config "divisions-csrf" token

tokenDigest :: DiscordConfig -> Text -> BS.ByteString
tokenDigest config = digest config "divisions-session"

digest :: DiscordConfig -> Text -> Text -> BS.ByteString
digest config domain = secretDigest (dcLookupHmacKey config) domain . TE.encodeUtf8

discordAuthorizationUrl :: DiscordConfig -> Text -> Text
discordAuthorizationUrl config stateToken = "https://discord.com/oauth2/authorize" <>
  TE.decodeUtf8 (renderSimpleQuery True
    [("response_type", "code"), ("client_id", TE.encodeUtf8 $ dcClientId config),
     ("redirect_uri", TE.encodeUtf8 $ dcCallbackUrl config), ("scope", "identify"),
     ("state", TE.encodeUtf8 stateToken)])

fetchDiscordIdentity :: Manager -> DiscordConfig -> Text -> IO (Either RegistrationError DiscordUser)
fetchDiscordIdentity manager config code = do
  tokenRequest <- parseRequest "https://discord.com/api/v10/oauth2/token"
  let form = renderSimpleQuery False
        [("grant_type", "authorization_code"), ("code", TE.encodeUtf8 code),
         ("redirect_uri", TE.encodeUtf8 $ dcCallbackUrl config)]
      authenticated = applyBasicAuth (TE.encodeUtf8 $ dcClientId config) (TE.encodeUtf8 $ dcClientSecret config) tokenRequest
      prepared = authenticated { method = "POST", requestBody = RequestBodyBS form,
        requestHeaders = ("Content-Type", "application/x-www-form-urlencoded") : requestHeaders authenticated,
        redirectCount = 0, responseTimeout = responseTimeoutMicro 8000000 }
  tokenResponse <- httpLbs prepared manager
  case decodeProviderResponse tokenResponse of
    Left err -> pure $ Left err
    Right (DiscordToken accessToken tokenType scopes)
      | tokenType /= "Bearer" || "identify" `notElem` T.words scopes || T.null accessToken || T.length accessToken > 8192 -> pure $ Left providerError
      | otherwise -> do
          userRequest <- parseRequest "https://discord.com/api/v10/users/@me"
          userResponse <- httpLbs (userRequest { requestHeaders = [("Authorization", "Bearer " <> TE.encodeUtf8 accessToken)], redirectCount = 0, responseTimeout = responseTimeoutMicro 8000000 }) manager
          pure $ do
            user@(DiscordUser discordId username) <- decodeProviderResponse userResponse
            if T.length discordId >= 17 && T.length discordId <= 22 && T.all (`elem` ['0'..'9']) discordId
              && T.length username >= 1 && T.length username <= 64 && not (T.any isControl username)
              then Right user else Left providerError
  where
    decodeProviderResponse response =
      if statusCode (responseStatus response) /= 200 || LBS.length (responseBody response) > 16384
        then Left providerError
        else either (const $ Left providerError) Right $ eitherDecode $ responseBody response

boundedState :: Text -> Maybe Text
boundedState value = value <$ if T.length value == 43 && T.all (\c -> c `elem` ['a'..'z'] || c `elem` ['A'..'Z'] || c `elem` ['0'..'9'] || c == '-' || c == '_') value then Just () else Nothing

boundedCode :: Text -> Maybe Text
boundedCode value = value <$ if T.length value >= 1 && T.length value <= 2048 && not (T.any (\c -> isControl c || isSpace c) value) then Just () else Nothing

validOwner :: Text -> Bool
validOwner value = value == T.toLower value && value == T.strip value && value /= "0x0000000000000000000000000000000000000000" && isValidAddress value

invalidRequest, expiredSession, incomplete, providerError :: RegistrationError
invalidRequest = registrationError InvalidRequest "Registration request is invalid"
expiredSession = registrationError ExpiredSession "Registration session expired"
incomplete = registrationError RegistrationIncomplete "Complete Discord and wallet verification first"
providerError = registrationError ProviderUnavailable "Discord verification is temporarily unavailable"
