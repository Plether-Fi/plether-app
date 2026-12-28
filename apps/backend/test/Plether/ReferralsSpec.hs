module Plether.ReferralsSpec (spec) where

import Control.Monad (replicateM_)
import Data.Aeson (Value, decode, encode, object, (.=))
import qualified Data.ByteString.Lazy as LBS
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import qualified Network.HTTP.Client as HTTP
import Network.HTTP.Types (Status, hContentType, status200, status400, status403, status404, status429)
import Network.Wai.Handler.Warp (defaultSettings, testWithApplicationSettings)
import Plether.Ethereum.Transaction (signPersonalMessage)
import Plether.Handlers.Referrals (ReferralRoutesEnv (..), registerReferralRoutesWith)
import Plether.Insights.Divisions (isSilverOrHigher)
import Plether.Referrals
  ( ReferralCodeGenerationError (..)
  , ReferralCodePreview (..)
  , ReferralCodeRecord (..)
  , ReferralCodeSource (..)
  , ReferralEligibility (..)
  , VerifiedCodeGenerationRequest (..)
  , renderReferralCodeMessage
  , verifyReferralCodeSignature
  )
import Plether.Referrals.Code
  ( crockfordBase32Alphabet
  , generateReferralCode
  , normalizeReferralCode
  )
import Plether.Types (mkResponse)
import Test.Hspec
import Web.Scotty (scottyApp)

spec :: Spec
spec = do
  describe "Plether.Referrals.Code" $ do
    it "normalizes valid self-service and partner slugs and rejects invalid or reserved codes" $ do
      normalizeReferralCode "  K7M4P9X2 " `shouldBe` Right "k7m4p9x2"
      normalizeReferralCode "Partner_Alpha-1" `shouldBe` Right "partner_alpha-1"
      normalizeReferralCode "ab" `shouldSatisfy` isLeft
      normalizeReferralCode "-badstart" `shouldSatisfy` isLeft
      normalizeReferralCode "bad space" `shouldSatisfy` isLeft
      normalizeReferralCode "admin" `shouldSatisfy` isLeft
      normalizeReferralCode "referrals" `shouldSatisfy` isLeft
      normalizeReferralCode "divisions" `shouldSatisfy` isLeft
      normalizeReferralCode "plether" `shouldSatisfy` isLeft

    it "generates 8-char Crockford Base32 codes" $
      replicateM_ 32 $ do
        code <- generateReferralCode
        T.length code `shouldBe` 8
        code `shouldSatisfy` T.all (`T.elem` crockfordBase32Alphabet)

  describe "Plether.Insights.Divisions.isSilverOrHigher" $ do
    it "gates self-service eligibility strictly at Silver and above" $ do
      isSilverOrHigher "Iron" `shouldBe` False
      isSilverOrHigher "Bronze" `shouldBe` False
      isSilverOrHigher "Silver" `shouldBe` True
      isSilverOrHigher "Gold" `shouldBe` True
      isSilverOrHigher "Platinum" `shouldBe` True
      isSilverOrHigher "Diamond" `shouldBe` True
      isSilverOrHigher "" `shouldBe` False

  describe "Plether.Referrals signature verification" $ do
    it "verifies a valid chain-bound code-generation signature and rejects wrong chain IDs" $ do
      let Right msg = renderReferralCodeMessage 42161 ownerWallet sampleSignedAt
      Right sig <- signPersonalMessage samplePrivateKey msg
      ok <- verifyReferralCodeSignature (sampleSignedAt + 30) 42161 checksummedOwner 42161 sampleSignedAt sig
      ok
        `shouldBe` Right
          VerifiedCodeGenerationRequest
            { vcgrChainId = 42161
            , vcgrOwnerWallet = ownerWallet
            , vcgrSignedMessage = msg
            , vcgrSignature = sig
            , vcgrSignedAt = posixSecondsToUTCTime $ fromInteger sampleSignedAt
            }

      wrongChain <- verifyReferralCodeSignature (sampleSignedAt + 30) 421614 ownerWallet 42161 sampleSignedAt sig
      wrongChain `shouldBe` Left "Referral code signature chain ID does not match this network."

      expired <- verifyReferralCodeSignature (sampleSignedAt + 1000) 42161 ownerWallet 42161 sampleSignedAt sig
      expired `shouldSatisfy` isLeft

  describe "Plether.Handlers.Referrals HTTP routes" $ do
    it "serves code preview on both App and Insights routes without exposing owner_wallet" $ do
      let preview =
            ReferralCodePreview
              { rcpCode = "k7m4p9x2"
              , rcpSource = ReferralSourceSelfService
              , rcpPartnerLabel = Nothing
              , rcpReferrerTradingAccount = tradingAccount
              , rcpReferrerDiscordUsername = Just "alice"
              , rcpReferrerTier = Just "Silver"
              }
          env = baseEnv {rreLookupActiveCode = \c -> pure $ if c == "k7m4p9x2" then Just preview else Nothing}
      waiApp <- scottyApp $ registerReferralRoutesWith env
      testWithApplicationSettings defaultSettings (pure waiApp) $ \port -> do
        manager <- HTTP.newManager HTTP.defaultManagerSettings
        let baseUrl = "http://127.0.0.1:" <> show port

        forPath manager (baseUrl <> "/api/referrals/codes/K7M4P9X2") status200 $ \body -> do
          T.isInfixOf tradingAccount body `shouldBe` True
          T.isInfixOf ownerWallet body `shouldBe` False
          T.isInfixOf "alice" body `shouldBe` True

        forPath manager (baseUrl <> "/api/insights/v1/referrals/codes/k7m4p9x2") status200 $ \body ->
          T.isInfixOf tradingAccount body `shouldBe` True

        forPath manager (baseUrl <> "/api/referrals/codes/missing99") status404 (const $ pure ())

    it "returns 403 REFERRAL_TIER_REQUIRED when below Silver, 200 when Silver+, and 429 when rate-limited" $ do
      let Right msg = renderReferralCodeMessage 42161 ownerWallet sampleSignedAt
      Right sig <- signPersonalMessage samplePrivateKey msg
      let sampleRec =
            ReferralCodeRecord
              { rcrChainId = 42161
              , rcrCode = "k7m4p9x2"
              , rcrSource = ReferralSourceSelfService
              , rcrActive = True
              , rcrReferrerOwnerWallet = Just ownerWallet
              , rcrReferrerTradingAccount = tradingAccount
              , rcrPartnerLabel = Nothing
              , rcrEligibleTier = Just "Silver"
              , rcrEligibleWeekStart = Just 1796590800
              , rcrCreatedAt = posixSecondsToUTCTime $ fromInteger sampleSignedAt
              }

      -- Below Silver -> 403
      bronzeApp <-
        scottyApp $
          registerReferralRoutesWith
            baseEnv {rreCreateCode = \_ -> pure $ Left (CodeGenTierRequired (Just "Bronze"))}
      testWithApplicationSettings defaultSettings (pure bronzeApp) $ \port -> do
        manager <- HTTP.newManager HTTP.defaultManagerSettings
        resp <- postCreateCode manager port ownerWallet 42161 sampleSignedAt sig
        HTTP.responseStatus resp `shouldBe` status403
        T.isInfixOf "REFERRAL_TIER_REQUIRED" (bodyText resp) `shouldBe` True

      -- Silver+ -> 200 with Cache-Control private, no-store
      silverApp <-
        scottyApp $
          registerReferralRoutesWith
            baseEnv {rreCreateCode = \_ -> pure $ Right (sampleRec, [sampleRec])}
      testWithApplicationSettings defaultSettings (pure silverApp) $ \port -> do
        manager <- HTTP.newManager HTTP.defaultManagerSettings
        resp <- postCreateCode manager port ownerWallet 42161 sampleSignedAt sig
        HTTP.responseStatus resp `shouldBe` status200
        lookup "Cache-Control" (HTTP.responseHeaders resp) `shouldBe` Just "private, no-store, max-age=0"
        T.isInfixOf "k7m4p9x2" (bodyText resp) `shouldBe` True

        -- Wrong chainId -> 400
        badChainResp <- postCreateCode manager port ownerWallet 421614 sampleSignedAt sig
        HTTP.responseStatus badChainResp `shouldBe` status400

      -- Rate limited -> 429
      limitedApp <-
        scottyApp $
          registerReferralRoutesWith
            baseEnv {rreCheckRateLimit = \_ _ _ -> pure False}
      testWithApplicationSettings defaultSettings (pure limitedApp) $ \port -> do
        manager <- HTTP.newManager HTTP.defaultManagerSettings
        resp <- postCreateCode manager port ownerWallet 42161 sampleSignedAt sig
        HTTP.responseStatus resp `shouldBe` status429

    it "serves eligibility with partner codes even without Silver and marks Sepolia divisions discontinued" $ do
      let partnerRec =
            ReferralCodeRecord
              { rcrChainId = 421614
              , rcrCode = "partner_one"
              , rcrSource = ReferralSourcePartner
              , rcrActive = True
              , rcrReferrerOwnerWallet = Just ownerWallet
              , rcrReferrerTradingAccount = tradingAccount
              , rcrPartnerLabel = Just "Partner One"
              , rcrEligibleTier = Nothing
              , rcrEligibleWeekStart = Nothing
              , rcrCreatedAt = posixSecondsToUTCTime $ fromInteger sampleSignedAt
              }
          env =
            baseEnv
              { rreChainId = 421614
              , rreLookupEligibility = \addr ->
                  pure $
                    Right
                      ReferralEligibility
                        { reOwnerAddress = addr
                        , reTradingAccount = Just tradingAccount
                        , reCurrentTier = Just "Bronze"
                        , reEligible = False
                        , reCodes = [partnerRec]
                        }
              }
      waiApp <- scottyApp $ registerReferralRoutesWith env
      testWithApplicationSettings defaultSettings (pure waiApp) $ \port -> do
        manager <- HTTP.newManager HTTP.defaultManagerSettings
        req <-
          HTTP.parseRequest $
            "http://127.0.0.1:"
              <> show port
              <> "/api/insights/v1/referrals/eligibility?ownerAddress="
              <> T.unpack checksummedOwner
        resp <- HTTP.httpLbs req manager
        HTTP.responseStatus resp `shouldBe` status200
        lookup "Cache-Control" (HTTP.responseHeaders resp) `shouldBe` Just "no-store"
        let txt = bodyText resp
        T.isInfixOf "\"partner_one\"" txt `shouldBe` True
        T.isInfixOf "\"divisionsDiscontinued\":true" txt `shouldBe` True
        (decode (HTTP.responseBody resp) :: Maybe Value) `shouldSatisfy` (/= Nothing)

forPath :: HTTP.Manager -> String -> Status -> (Text -> IO ()) -> IO ()
forPath manager url expectedStatus checkBody = do
  req <- HTTP.parseRequest url
  resp <- HTTP.httpLbs req manager
  HTTP.responseStatus resp `shouldBe` expectedStatus
  checkBody (bodyText resp)

postCreateCode :: HTTP.Manager -> Int -> Text -> Integer -> Integer -> Text -> IO (HTTP.Response LBS.ByteString)
postCreateCode manager port owner chainId signedAt sig = do
  baseReq <- HTTP.parseRequest $ "http://127.0.0.1:" <> show port <> "/api/insights/v1/referrals/codes"
  let req =
        baseReq
          { HTTP.method = "POST"
          , HTTP.requestHeaders = [(hContentType, "application/json")]
          , HTTP.requestBody =
              HTTP.RequestBodyLBS $
                encode $
                  object
                    [ "ownerAddress" .= owner
                    , "chainId" .= chainId
                    , "signedAt" .= signedAt
                    , "signature" .= sig
                    ]
          }
  HTTP.httpLbs req manager

bodyText :: HTTP.Response LBS.ByteString -> Text
bodyText = TE.decodeUtf8 . LBS.toStrict . HTTP.responseBody

baseEnv :: ReferralRoutesEnv
baseEnv =
  ReferralRoutesEnv
    { rreChainId = 42161
    , rreGetNowEpoch = pure sampleSignedAt
    , rreCheckRateLimit = \_ _ _ -> pure True
    , rreLookupActiveCode = \_ -> pure Nothing
    , rreLookupEligibility = \addr ->
        pure $ Right $ ReferralEligibility addr (Just tradingAccount) Nothing False []
    , rreCreateCode = \_ -> pure $ Left (CodeGenTierRequired Nothing)
    , rreGetWalletProfile = \_ _ _ -> pure $ Right $ mkResponse 0 42161 (object [])
    , rreGetOverview = pure $ Right $ mkResponse 0 42161 (object [])
    , rreGetLeaderboard = \_ _ _ -> pure $ Right $ mkResponse 0 42161 (object [])
    , rreGetRecent = \_ _ -> pure $ Right $ mkResponse 0 42161 (object [])
    }

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft (Right _) = False

samplePrivateKey :: Text
samplePrivateKey = "0x0000000000000000000000000000000000000000000000000000000000000001"

ownerWallet :: Text
ownerWallet = "0x7e5f4552091a69125d5dfcb7b8c2659029395bdf"

checksummedOwner :: Text
checksummedOwner = "0x7E5F4552091A69125D5DFCB7B8C2659029395BDF"

tradingAccount :: Text
tradingAccount = "0x1111111111111111111111111111111111111111"

sampleSignedAt :: Integer
sampleSignedAt = 1796214000
