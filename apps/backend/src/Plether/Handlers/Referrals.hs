module Plether.Handlers.Referrals
  ( ReferralRoutesEnv (..)
  , resolveOwnerForReferrals
  , registerReferralRoutes
  , registerReferralRoutesWith
  ) where

import Control.Exception (SomeException, try)
import Control.Monad.IO.Class (liftIO)
import Crypto.Hash (Digest, SHA256, hash)
import Data.Aeson (Value, eitherDecode, object, withObject, (.:), (.=))
import Data.Aeson.Types (parseEither)
import Data.ByteArray (convert)
import qualified Data.ByteString as BS
import Data.Either (isRight)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import qualified Data.Text.Lazy as LT
import Data.Time.Clock.POSIX (getPOSIXTime)
import Network.HTTP.Types.Status
  ( Status
  , status200
  , status400
  , status403
  , status404
  , status429
  , status503
  )
import qualified Network.Wai as Wai
import Plether.AA.KernelGateway (KernelGatewayConfig, KernelTradingAccountProof (..), resolveOwnedKernelTradingAccount)
import Plether.AA.Policy (OwnedTradingAccountFailure (..), readBoundedRequestBody)
import Plether.Cache
  ( SingleFlightCache
  , newConcurrentRefreshingSingleFlightCache
  , newRefreshingSingleFlightCache
  , runSingleFlightCache
  )
import Plether.Config (Config (..))
import Plether.Database (DbPool, withDb)
import Plether.Ethereum.Client (EthClient)
import Plether.Insights.Divisions (isDivisionsDiscontinuedOnChain, isSilverOrHigher)
import Plether.Insights.Registration.Config (RegistrationConfig (..))
import Plether.Insights.Registration.Crypto (secretDigest)
import Plether.Legal.TermsAcceptance (normalizeWalletAddress)
import Plether.Referrals
  ( OwnerAccountResolution (..)
  , RecentReferralRow (..)
  , ReferralCodeGenerationError (..)
  , ReferralCodePreview (..)
  , ReferralCodeRecord (..)
  , ReferralEligibility (..)
  , ReferralLeaderboardRow (..)
  , ReferralOverviewStats (..)
  , VerifiedCodeGenerationRequest (..)
  , WalletReferralItem (..)
  , WalletReferralsProfile (..)
  , WalletReferredBy (..)
  , createOrGetSelfServiceCode
  , getRecentReferrals
  , getReferralLeaderboard
  , getReferralOverview
  , getWalletReferralsProfile
  , lookupActiveCodePreview
  , lookupCodesForOwnerOrAccount
  , lookupLatestPublishedTier
  , lookupOwnerKnownTradingAccount
  , referralRateLimitAllowed
  , sourceToText
  , verifyReferralCodeSignature
  )
import Plether.Referrals.Code (normalizeReferralCode)
import Plether.Types (ApiError, ApiResponse, mkResponse)
import qualified Plether.Types.Error as E
import System.IO.Unsafe (unsafePerformIO)
import System.Timeout (timeout)
import Text.Read (readMaybe)
import Web.Scotty
  ( ActionM
  , ScottyM
  , captureParam
  , get
  , header
  , json
  , post
  , queryParamMaybe
  , request
  , setHeader
  , status
  )

data ReferralRoutesEnv = ReferralRoutesEnv
  { rreChainId :: Integer
  , rreGetNowEpoch :: IO Integer
  , rreCheckRateLimit :: Text -> Text -> Int -> IO Bool
  , rreLookupActiveCode :: Text -> IO (Maybe ReferralCodePreview)
  , rreLookupEligibility :: Text -> IO (Either Text ReferralEligibility)
  , rreCreateCode :: VerifiedCodeGenerationRequest -> IO (Either ReferralCodeGenerationError (ReferralCodeRecord, [ReferralCodeRecord]))
  , rreGetWalletProfile :: Text -> Int -> Int -> IO (Either ApiError (ApiResponse Value))
  , rreGetOverview :: IO (Either ApiError (ApiResponse Value))
  , rreGetLeaderboard :: Int -> Int -> Maybe Text -> IO (Either ApiError (ApiResponse Value))
  , rreGetRecent :: Int -> Int -> IO (Either ApiError (ApiResponse Value))
  }

{-# NOINLINE referralOverviewCache #-}
referralOverviewCache :: SingleFlightCache Integer (Either ApiError (ApiResponse Value))
referralOverviewCache =
  unsafePerformIO (newRefreshingSingleFlightCache 4 (15 * 1000000000) (300 * 1000000000))

{-# NOINLINE referralLeaderboardCache #-}
referralLeaderboardCache :: SingleFlightCache (Integer, Int, Int, Maybe Text) (Either ApiError (ApiResponse Value))
referralLeaderboardCache =
  unsafePerformIO (newConcurrentRefreshingSingleFlightCache 128 (15 * 1000000000) (300 * 1000000000))

{-# NOINLINE referralRecentCache #-}
referralRecentCache :: SingleFlightCache (Integer, Int, Int) (Either ApiError (ApiResponse Value))
referralRecentCache =
  unsafePerformIO (newConcurrentRefreshingSingleFlightCache 64 (15 * 1000000000) (300 * 1000000000))

{-# NOINLINE referralWalletCache #-}
referralWalletCache :: SingleFlightCache (Integer, Text, Int, Int) (Either ApiError (ApiResponse Value))
referralWalletCache =
  unsafePerformIO (newConcurrentRefreshingSingleFlightCache 256 (15 * 1000000000) (300 * 1000000000))

{-# NOINLINE referralCodePreviewCache #-}
referralCodePreviewCache :: SingleFlightCache (Integer, Text) (Either ApiError (Maybe ReferralCodePreview))
referralCodePreviewCache =
  unsafePerformIO (newConcurrentRefreshingSingleFlightCache 512 (30 * 1000000000) (300 * 1000000000))

-- | Resolve an owner EOA to its Kernel v4 Trading Account using the dual-RPC
-- attestation path, bounded by a 3-second timeout so Terms acceptance never stalls.
resolveOwnerForReferrals
  :: Maybe KernelGatewayConfig
  -> Config
  -> EthClient
  -> Text
  -> IO OwnerAccountResolution
resolveOwnerForReferrals Nothing _ _ _ =
  pure $ OwnerResolutionUnavailable "Kernel gateway is not configured."
resolveOwnerForReferrals (Just kernel) cfg perpsClient owner = do
  mResult <- timeout 3_000_000 (resolveOwnedKernelTradingAccount kernel cfg perpsClient owner)
  pure $ case mResult of
    Nothing -> OwnerResolutionUnavailable "Kernel trading account verification timed out."
    Just (Left OwnerWalletIsContract) -> OwnerResolutionContract
    Just (Left OwnedTradingAccountProofUnavailable) ->
      OwnerResolutionUnavailable "Kernel trading account proof is temporarily unavailable."
    Just (Right proof) -> OwnerResolutionVerified (ktapAddress proof)

registerReferralRoutes
  :: DbPool
  -> Maybe KernelGatewayConfig
  -> Config
  -> EthClient
  -> ScottyM ()
registerReferralRoutes pool kernelAa cfg perpsClient =
  registerReferralRoutesWith env
  where
    chainId = cfgPerpsChainId cfg
    resolveOwner = resolveOwnerForReferrals kernelAa cfg perpsClient
    hmacKey = maybe (TE.encodeUtf8 "plether-referrals-rate-limit-v1") rcLookupHmacKey (cfgRegistrationConfig cfg)

    env =
      ReferralRoutesEnv
        { rreChainId = chainId
        , rreGetNowEpoch = floor <$> getPOSIXTime
        , rreCheckRateLimit = \scope clientIp maxPerMin -> do
            let digest = rateLimitDigest hmacKey scope clientIp
            eAllowed <- try (withDb pool $ \conn -> referralRateLimitAllowed conn digest maxPerMin) :: IO (Either SomeException Bool)
            pure $ either (const True) id eAllowed
        , rreLookupActiveCode = \code -> do
            (_, ePreview) <-
              runSingleFlightCache
                referralCodePreviewCache
                (chainId, code)
                isRight
                ( do
                    res <- try (withDb pool $ \conn -> lookupActiveCodePreview conn chainId code) :: IO (Either SomeException (Maybe ReferralCodePreview))
                    pure $ either (const $ Left $ E.internalError "Referral code lookup unavailable") Right res
                )
            case ePreview of
              Left _ -> ioError $ userError "Referral code lookup unavailable"
              Right mPreview -> pure mPreview
        , rreLookupEligibility = \ownerAddr -> do
            eResult <-
              try @SomeException $ do
                mKnownTrading <- withDb pool $ \conn -> lookupOwnerKnownTradingAccount conn chainId ownerAddr
                mTrading <- case mKnownTrading of
                  Just t -> pure (Just t)
                  Nothing -> do
                    res <- resolveOwner ownerAddr
                    pure $ case res of
                      OwnerResolutionVerified t -> Just t
                      _ -> Nothing
                withDb pool $ \conn -> do
                  mTier <- case mTrading of
                    Just t -> fmap fst <$> lookupLatestPublishedTier conn chainId t
                    Nothing -> pure Nothing
                  codes <- lookupCodesForOwnerOrAccount conn chainId ownerAddr mTrading
                  pure
                    ReferralEligibility
                      { reOwnerAddress = ownerAddr
                      , reTradingAccount = mTrading
                      , reCurrentTier = mTier
                      , reEligible = maybe False isSilverOrHigher mTier
                      , reCodes = codes
                      }
            pure $ either (const $ Left "Referral eligibility is temporarily unavailable.") Right eResult
        , rreCreateCode = \verified -> do
            resolution <- resolveOwner (vcgrOwnerWallet verified)
            eCreated <-
              ( try
                  ( withDb pool $ \conn -> do
                      created <- createOrGetSelfServiceCode conn verified resolution
                      case created of
                        Left err -> pure (Left err)
                        Right rec -> do
                          allCodes <- lookupCodesForOwnerOrAccount conn chainId (vcgrOwnerWallet verified) (Just $ rcrReferrerTradingAccount rec)
                          pure (Right (rec, allCodes))
                  )
                  :: IO (Either SomeException (Either ReferralCodeGenerationError (ReferralCodeRecord, [ReferralCodeRecord])))
              )
            pure $ case eCreated of
              Left _ -> Left (CodeGenStorageFailed "Referral code storage is temporarily unavailable.")
              Right inner -> inner
        , rreGetWalletProfile = \addr limitVal offsetVal ->
            snd
              <$> runSingleFlightCache
                referralWalletCache
                (chainId, addr, limitVal, offsetVal)
                isRight
                ( do
                    res <- try (withDb pool $ \conn -> getWalletReferralsProfile conn chainId addr limitVal offsetVal) :: IO (Either SomeException WalletReferralsProfile)
                    pure $ case res of
                      Left _ -> Left $ E.internalError "Wallet referral data is temporarily unavailable"
                      Right profile ->
                        Right $
                          mkResponse 0 chainId $
                            walletProfileToJson chainId limitVal offsetVal profile
                )
        , rreGetOverview =
            snd
              <$> runSingleFlightCache
                referralOverviewCache
                chainId
                isRight
                ( do
                    res <- try (withDb pool $ \conn -> getReferralOverview conn chainId) :: IO (Either SomeException ReferralOverviewStats)
                    pure $ case res of
                      Left _ -> Left $ E.internalError "Referral overview is temporarily unavailable"
                      Right stats -> Right $ mkResponse 0 chainId $ overviewToJson chainId stats
                )
        , rreGetLeaderboard = \limitVal offsetVal mSearch ->
            snd
              <$> runSingleFlightCache
                referralLeaderboardCache
                (chainId, limitVal, offsetVal, mSearch)
                isRight
                ( do
                    res <- try (withDb pool $ \conn -> getReferralLeaderboard conn chainId limitVal offsetVal mSearch) :: IO (Either SomeException ([ReferralLeaderboardRow], Int))
                    pure $ case res of
                      Left _ -> Left $ E.internalError "Referral leaderboard is temporarily unavailable"
                      Right (rows, total) ->
                        Right $
                          mkResponse 0 chainId $
                            leaderboardToJson chainId limitVal offsetVal total rows
                )
        , rreGetRecent = \limitVal offsetVal ->
            snd
              <$> runSingleFlightCache
                referralRecentCache
                (chainId, limitVal, offsetVal)
                isRight
                ( do
                    res <- try (withDb pool $ \conn -> getRecentReferrals conn chainId limitVal offsetVal) :: IO (Either SomeException ([RecentReferralRow], Int))
                    pure $ case res of
                      Left _ -> Left $ E.internalError "Recent referrals feed is temporarily unavailable"
                      Right (rows, total) ->
                        Right $
                          mkResponse 0 chainId $
                            recentToJson chainId limitVal offsetVal total rows
                )
        }

registerReferralRoutesWith :: ReferralRoutesEnv -> ScottyM ()
registerReferralRoutesWith ReferralRoutesEnv {..} = do
  -- Public code validation endpoint exposed on both App (/api/perps/v1/referrals/codes/:code)
  -- and Insights (/api/insights/v1/referrals/codes/:code) proxies.
  get "/api/referrals/codes/:code" handleCodePreview
  get "/api/insights/v1/referrals/codes/:code" handleCodePreview

  -- Uncached wallet eligibility & existing code lookup (supports partner codes without Silver).
  get "/api/insights/v1/referrals/eligibility" $ do
    setHeader "Cache-Control" "no-store"
    req <- request
    let clientIp = extractClientIp req
    allowed <- liftIO $ rreCheckRateLimit "referral-eligibility" clientIp 30
    if not allowed
      then apiFailure status429 "RATE_LIMITED" "Too many eligibility checks. Try again shortly." Nothing
      else do
        mOwner <- queryParamMaybe "ownerAddress"
        case mOwner >>= either (const Nothing) Just . normalizeWalletAddress of
          Nothing ->
            apiFailure status400 "INVALID_ADDRESS" "A valid ownerAddress query parameter is required." Nothing
          Just ownerAddr -> do
            res <- liftIO $ rreLookupEligibility ownerAddr
            case res of
              Left err -> apiFailure status503 "SERVICE_UNAVAILABLE" err Nothing
              Right elig -> do
                status status200
                json $ mkResponse 0 rreChainId $ eligibilityToJson rreChainId elig

  -- Chain-bound EIP-191 signed self-service code generation (Silver+ published tier required).
  post "/api/insights/v1/referrals/codes" $ do
    setHeader "Cache-Control" "private, no-store, max-age=0"
    setHeader "Pragma" "no-cache"
    req <- request
    let clientIp = extractClientIp req
    allowed <- liftIO $ rreCheckRateLimit "referral-code-create" clientIp 10
    if not allowed
      then apiFailure status429 "RATE_LIMITED" "Too many code generation attempts. Try again shortly." Nothing
      else do
        contentType <- header "Content-Type"
        if not (isJsonContentType contentType)
          then apiFailure status400 "INVALID_CONTENT_TYPE" "Content-Type must be application/json." Nothing
          else do
            bounded <- liftIO $ readBoundedRequestBody 16384 req
            let parsed = do
                  bytes <- either (const $ Left "Request body is invalid or too large.") Right bounded
                  value <- eitherDecode bytes :: Either String Value
                  parseEither
                    ( withObject "CreateReferralCodeRequest" $ \o ->
                        (,,,)
                          <$> o .: "ownerAddress"
                          <*> o .: "chainId"
                          <*> o .: "signedAt"
                          <*> o .: "signature"
                    )
                    value
            case parsed of
              Left _ ->
                apiFailure status400 "INVALID_REQUEST" "Provide ownerAddress, chainId, signedAt, and signature." Nothing
              Right (ownerAddress, suppliedChainId, signedAt, signature) -> do
                nowEpoch <- liftIO rreGetNowEpoch
                verified <-
                  liftIO $
                    verifyReferralCodeSignature
                      nowEpoch
                      rreChainId
                      ownerAddress
                      suppliedChainId
                      signedAt
                      signature
                case verified of
                  Left err -> apiFailure status400 "INVALID_SIGNATURE" err Nothing
                  Right validReq -> do
                    created <- liftIO $ rreCreateCode validReq
                    case created of
                      Left (CodeGenTierRequired mCurrentTier) ->
                        apiFailure
                          status403
                          "REFERRAL_TIER_REQUIRED"
                          "Reach Silver division or higher in a published Plether Divisions week to generate an affiliate link."
                          ( Just $
                              object
                                [ "requiredTier" .= ("Silver" :: Text)
                                , "currentTier" .= mCurrentTier
                                ]
                          )
                      Left CodeGenOwnerWalletIsContract ->
                        apiFailure
                          status400
                          "UNSUPPORTED_WALLET"
                          "Connect an externally owned wallet (EOA or Privy embedded wallet) to generate a self-service referral code."
                          Nothing
                      Left CodeGenVerificationUnavailable ->
                        apiFailure
                          status503
                          "VERIFICATION_UNAVAILABLE"
                          "Unable to verify Kernel Trading Account ownership right now. Try again shortly."
                          Nothing
                      Left (CodeGenStorageFailed msg) ->
                        apiFailure status503 "STORAGE_UNAVAILABLE" msg Nothing
                      Right (rec, allCodes) -> do
                        status status200
                        json $
                          mkResponse 0 rreChainId $
                            object
                              [ "code" .= rcrCode rec
                              , "source" .= sourceToText (rcrSource rec)
                              , "tradingAccount" .= rcrReferrerTradingAccount rec
                              , "eligibleTier" .= rcrEligibleTier rec
                              , "eligibleWeekStart" .= rcrEligibleWeekStart rec
                              , "createdAt" .= rcrCreatedAt rec
                              , "codes" .= map codeRecordToJson allCodes
                              ]

  -- Public per-wallet referral profile (assigned connections only).
  get "/api/insights/v1/wallets/:address/referrals" $ do
    rawAddr <- captureParam "address"
    case normalizeWalletAddress rawAddr of
      Left _ -> apiFailure status400 "INVALID_ADDRESS" "Wallet address is invalid." Nothing
      Right addr -> do
        limitVal <- parseBoundedIntParam "limit" 25 1 100
        offsetVal <- parseBoundedIntParam "offset" 0 0 10000
        res <- liftIO $ rreGetWalletProfile addr limitVal offsetVal
        sendApiResult res

  -- Public program overview (assigned connections only).
  get "/api/insights/v1/referrals/overview" $ do
    res <- liftIO rreGetOverview
    sendApiResult res

  -- Public leaderboard ranked primarily by active referred traders.
  get "/api/insights/v1/referrals/leaderboard" $ do
    limitVal <- parseBoundedIntParam "limit" 25 1 100
    offsetVal <- parseBoundedIntParam "offset" 0 0 10000
    mSearch <- queryParamMaybe "q"
    res <- liftIO $ rreGetLeaderboard limitVal offsetVal mSearch
    sendApiResult res

  -- Public feed of recent verified ('assigned') referral connections.
  get "/api/insights/v1/referrals/recent" $ do
    limitVal <- parseBoundedIntParam "limit" 25 1 100
    offsetVal <- parseBoundedIntParam "offset" 0 0 10000
    res <- liftIO $ rreGetRecent limitVal offsetVal
    sendApiResult res
  where
    handleCodePreview :: ActionM ()
    handleCodePreview = do
      rawCode <- captureParam "code"
      case normalizeReferralCode rawCode of
        Left _ -> apiFailure status404 "REFERRAL_CODE_NOT_FOUND" "Referral code not found." Nothing
        Right code -> do
          ePreview <- liftIO (try $ rreLookupActiveCode code :: IO (Either SomeException (Maybe ReferralCodePreview)))
          case ePreview of
            Left _ -> apiFailure status503 "SERVICE_UNAVAILABLE" "Referral code lookup is temporarily unavailable." Nothing
            Right Nothing -> apiFailure status404 "REFERRAL_CODE_NOT_FOUND" "Referral code not found or inactive." Nothing
            Right (Just preview) -> do
              setHeader "Cache-Control" "public, max-age=30"
              status status200
              json $ mkResponse 0 rreChainId $ codePreviewToJson preview

    sendApiResult :: Either ApiError (ApiResponse Value) -> ActionM ()
    sendApiResult = \case
      Left err -> do
        status status503
        json err
      Right resp -> do
        status status200
        json resp

    apiFailure :: Status -> Text -> Text -> Maybe Value -> ActionM ()
    apiFailure httpStatus code msg mDetails = do
      status httpStatus
      json $
        object
          [ "error"
              .= object
                ( [ "code" .= code
                  , "message" .= msg
                  ]
                    <> maybe [] (\d -> ["details" .= d]) mDetails
                )
          ]

    parseBoundedIntParam :: Text -> Int -> Int -> Int -> ActionM Int
    parseBoundedIntParam name defVal minVal maxVal = do
      mRaw <- queryParamMaybe (LT.fromStrict name)
      pure $ case mRaw >>= (readMaybe . T.unpack . T.strip) of
        Just n -> max minVal (min maxVal n)
        Nothing -> defVal

    isJsonContentType :: Maybe LT.Text -> Bool
    isJsonContentType =
      maybe False ((== "application/json") . T.toLower . T.strip . T.takeWhile (/= ';') . LT.toStrict)

extractClientIp :: Wai.Request -> Text
extractClientIp req =
  case lookup "CF-Connecting-IP" (Wai.requestHeaders req) of
    Just raw | not (BS.null raw) -> TE.decodeUtf8With TEE.lenientDecode raw
    _ -> T.pack $ show $ Wai.remoteHost req

rateLimitDigest :: BS.ByteString -> Text -> Text -> BS.ByteString
rateLimitDigest hmacKey scope clientIp =
  let raw = secretDigest hmacKey ("referrals:" <> scope) (TE.encodeUtf8 clientIp)
   in if BS.length raw == 32
        then raw
        else convert (hash raw :: Digest SHA256)

codeRecordToJson :: ReferralCodeRecord -> Value
codeRecordToJson ReferralCodeRecord {..} =
  object
    [ "code" .= rcrCode
    , "source" .= sourceToText rcrSource
    , "active" .= rcrActive
    , "partnerLabel" .= rcrPartnerLabel
    , "eligibleTier" .= rcrEligibleTier
    , "eligibleWeekStart" .= rcrEligibleWeekStart
    , "createdAt" .= rcrCreatedAt
    ]

codePreviewToJson :: ReferralCodePreview -> Value
codePreviewToJson ReferralCodePreview {..} =
  object
    [ "code" .= rcpCode
    , "source" .= sourceToText rcpSource
    , "partnerLabel" .= rcpPartnerLabel
    , "referrerTradingAccount" .= rcpReferrerTradingAccount
    , "referrerDiscordUsername" .= rcpReferrerDiscordUsername
    , "referrerTier" .= rcpReferrerTier
    ]

eligibilityToJson :: Integer -> ReferralEligibility -> Value
eligibilityToJson chainId ReferralEligibility {..} =
  object
    [ "ownerAddress" .= reOwnerAddress
    , "tradingAccount" .= reTradingAccount
    , "currentTier" .= reCurrentTier
    , "eligible" .= reEligible
    , "requiredTier" .= ("Silver" :: Text)
    , "divisionsDiscontinued" .= isDivisionsDiscontinuedOnChain chainId
    , "codes" .= map codeRecordToJson reCodes
    ]

walletProfileToJson :: Integer -> Int -> Int -> WalletReferralsProfile -> Value
walletProfileToJson chainId limitVal offsetVal WalletReferralsProfile {..} =
  object
    [ "account" .= wrpAccount
    , "divisionsDiscontinued" .= isDivisionsDiscontinuedOnChain chainId
    , "referredBy" .= fmap referredByToJson wrpReferredBy
    , "affiliate"
        .= object
          [ "eligible" .= wrpEligible
          , "requiredTier" .= ("Silver" :: Text)
          , "currentTier" .= wrpCurrentTier
          , "codes" .= map codeRecordToJson wrpCodes
          , "totalReferred" .= wrpTotalReferred
          , "activeReferred" .= wrpActiveReferred
          , "rankedReferred" .= wrpRankedReferred
          ]
    , "referrals"
        .= object
          [ "items" .= map walletItemToJson wrpItems
          , "total" .= wrpTotalReferred
          , "limit" .= limitVal
          , "offset" .= offsetVal
          ]
    ]
  where
    referredByToJson WalletReferredBy {..} =
      object
        [ "tradingAccount" .= wrbTradingAccount
        , "discordUsername" .= wrbDiscordUsername
        , "partnerLabel" .= wrbPartnerLabel
        , "currentTier" .= wrbCurrentTier
        , "code" .= wrbCode
        , "assignedAt" .= wrbAssignedAt
        ]
    walletItemToJson WalletReferralItem {..} =
      object
        [ "tradingAccount" .= wriTradingAccount
        , "discordUsername" .= wriDiscordUsername
        , "currentTier" .= wriCurrentTier
        , "hasTraded" .= wriHasTraded
        , "code" .= wriCode
        , "assignedAt" .= wriAssignedAt
        ]

overviewToJson :: Integer -> ReferralOverviewStats -> Value
overviewToJson chainId ReferralOverviewStats {..} =
  object
    [ "divisionsDiscontinued" .= isDivisionsDiscontinuedOnChain chainId
    , "totalReferrers" .= rosTotalReferrers
    , "totalReferredWallets" .= rosTotalReferredWallets
    , "activeReferredTraders" .= rosActiveReferredTraders
    , "rankedReferredTraders" .= rosRankedReferredTraders
    , "silverEligibleWallets" .= rosSilverEligibleWallets
    ]

leaderboardToJson :: Integer -> Int -> Int -> Int -> [ReferralLeaderboardRow] -> Value
leaderboardToJson chainId limitVal offsetVal total rows =
  object
    [ "divisionsDiscontinued" .= isDivisionsDiscontinuedOnChain chainId
    , "rankingMetric" .= ("activeReferredCount" :: Text)
    , "items"
        .= [ object
               [ "rank" .= (offsetVal + idx)
               , "tradingAccount" .= rlrTradingAccount
               , "discordUsername" .= rlrDiscordUsername
               , "partnerLabel" .= rlrPartnerLabel
               , "currentTier" .= rlrCurrentTier
               , "codes" .= rlrCodes
               , "hasPartnerCode" .= rlrHasPartnerCode
               , "referredCount" .= rlrReferredCount
               , "activeReferredCount" .= rlrActiveReferredCount
               , "rankedReferredCount" .= rlrRankedReferredCount
               , "latestReferralAt" .= rlrLatestReferralAt
               ]
           | (idx, ReferralLeaderboardRow {..}) <- zip ([1 ..] :: [Int]) rows
           ]
    , "total" .= total
    , "limit" .= limitVal
    , "offset" .= offsetVal
    ]

recentToJson :: Integer -> Int -> Int -> Int -> [RecentReferralRow] -> Value
recentToJson chainId limitVal offsetVal total rows =
  object
    [ "divisionsDiscontinued" .= isDivisionsDiscontinuedOnChain chainId
    , "items"
        .= [ object
               [ "refereeTradingAccount" .= rrrRefereeTradingAccount
               , "refereeDiscordUsername" .= rrrRefereeDiscordUsername
               , "refereeTier" .= rrrRefereeTier
               , "refereeHasTraded" .= rrrRefereeHasTraded
               , "referrerTradingAccount" .= rrrReferrerTradingAccount
               , "referrerDiscordUsername" .= rrrReferrerDiscordUsername
               , "referrerPartnerLabel" .= rrrReferrerPartnerLabel
               , "referrerTier" .= rrrReferrerTier
               , "code" .= rrrCode
               , "assignedAt" .= rrrAssignedAt
               ]
           | RecentReferralRow {..} <- rows
           ]
    , "total" .= total
    , "limit" .= limitVal
    , "offset" .= offsetVal
    ]
