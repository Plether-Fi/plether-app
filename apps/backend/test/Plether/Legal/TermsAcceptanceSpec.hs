module Plether.Legal.TermsAcceptanceSpec (spec) where

import Data.Aeson (Value, decode, encode, object, (.=))
import Data.IORef (modifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import qualified Network.HTTP.Client as HTTP
import Network.HTTP.Types (hContentType, status200, status400)
import Network.Wai.Handler.Warp (defaultSettings, testWithApplicationSettings)
import Plether.Ethereum.Transaction (signPersonalMessage)
import Plether.Handlers.LegalTerms (registerRoutes, registerRoutesWithReferrals)
import Plether.Legal.TermsAcceptance
  ( TermsAcceptanceRecord (..)
  , TermsReferralContext (..)
  , VerifiedTermsAcceptance (..)
  , currentTermsVersion
  , maxSignatureClockSkewSeconds
  , renderTermsAcceptanceMessage
  , renderTermsAcceptanceMessageWithReferral
  , verifyTermsAcceptanceSignature
  , verifyTermsAcceptanceSignatureWithReferral
  )
import Plether.Referrals (ReferralAttributionResult (..))
import Test.Hspec
import Web.Scotty (scottyApp)

spec :: Spec
spec = do
  describe "Plether.Legal.TermsAcceptance" $ do
    it "renders the canonical viem-compatible message and normalizes checksummed addresses" $ do
      renderTermsAcceptanceMessage checksummedWallet currentTermsVersion sampleSignedAt
        `shouldBe` Right expectedMessage

    it "renders a chain-bound referral-bearing Terms message with explicit public-visibility disclosure" $ do
      let rendered =
            renderTermsAcceptanceMessageWithReferral
              checksummedWallet
              currentTermsVersion
              sampleSignedAt
              (Just $ TermsReferralContext 42161 "K7M4P9X2")
      rendered `shouldBe` Right expectedReferredMessage

    it "verifies a valid viem personal_sign signature for the current Terms version" $ do
      result <-
        verifyTermsAcceptanceSignature
          (sampleSignedAt + 60)
          checksummedWallet
          currentTermsVersion
          sampleSignedAt
          sampleSignature
      result
        `shouldBe` Right
          VerifiedTermsAcceptance
            { vtaWalletAddress = canonicalWallet
            , vtaTermsVersion = currentTermsVersion
            , vtaSignedMessage = expectedMessage
            , vtaSignature = sampleSignature
            , vtaSignedAt = posixSecondsToUTCTime $ fromInteger sampleSignedAt
            , vtaReferral = Nothing
            }

    it "verifies a chain-bound referral Terms signature and rejects cross-chain replay" $ do
      Right sig <- signPersonalMessage samplePrivateKey expectedReferredMessage
      okRes <-
        verifyTermsAcceptanceSignatureWithReferral
          (sampleSignedAt + 60)
          (Just 42161)
          checksummedWallet
          currentTermsVersion
          sampleSignedAt
          sig
          (Just (42161, "K7M4P9X2"))
      okRes
        `shouldBe` Right
          VerifiedTermsAcceptance
            { vtaWalletAddress = canonicalWallet
            , vtaTermsVersion = currentTermsVersion
            , vtaSignedMessage = expectedReferredMessage
            , vtaSignature = sig
            , vtaSignedAt = posixSecondsToUTCTime $ fromInteger sampleSignedAt
            , vtaReferral = Just (TermsReferralContext 42161 "k7m4p9x2")
            }

      -- Cross-chain replay (e.g. Sepolia signature replayed on Mainnet) MUST be rejected.
      wrongChain <-
        verifyTermsAcceptanceSignatureWithReferral
          (sampleSignedAt + 60)
          (Just 421614)
          checksummedWallet
          currentTermsVersion
          sampleSignedAt
          sig
          (Just (42161, "k7m4p9x2"))
      wrongChain `shouldBe` Left "Referral signature chain ID does not match this network."

      -- Swapping referral code after signing MUST fail EIP-191 recovery.
      tamperedCode <-
        verifyTermsAcceptanceSignatureWithReferral
          (sampleSignedAt + 60)
          (Just 42161)
          checksummedWallet
          currentTermsVersion
          sampleSignedAt
          sig
          (Just (42161, "othercode"))
      tamperedCode `shouldBe` Left "Signature does not match the connected wallet address."

    it "rejects outdated versions, expired timestamps, wrong wallets, and malformed signatures" $ do
      wrongVersion <-
        verifyTermsAcceptanceSignature sampleSignedAt canonicalWallet "2025-01-old" sampleSignedAt sampleSignature
      wrongVersion `shouldSatisfy` isLeft

      expired <-
        verifyTermsAcceptanceSignature
          (sampleSignedAt + maxSignatureClockSkewSeconds + 1)
          canonicalWallet
          currentTermsVersion
          sampleSignedAt
          sampleSignature
      expired `shouldSatisfy` isLeft

      wrongWallet <-
        verifyTermsAcceptanceSignature
          sampleSignedAt
          otherWallet
          currentTermsVersion
          sampleSignedAt
          sampleSignature
      wrongWallet `shouldBe` Left "Signature does not match the connected wallet address."

      badSig <-
        verifyTermsAcceptanceSignature
          sampleSignedAt
          canonicalWallet
          currentTermsVersion
          sampleSignedAt
          "0xdeadbeef"
      badSig `shouldSatisfy` isLeft

  describe "Plether.Handlers.LegalTerms HTTP routes" $ do
    it "checks, stores, and returns idempotent signed acceptances over GET and POST" $ do
      storeRef <- newIORef (Map.empty :: Map.Map (Text, Text) TermsAcceptanceRecord)
      let lookupFn wallet version = Map.lookup (wallet, version) <$> readIORef storeRef
          saveFn verified = do
            let record =
                  TermsAcceptanceRecord
                    { tarWalletAddress = vtaWalletAddress verified
                    , tarTermsVersion = vtaTermsVersion verified
                    , tarSignedMessage = vtaSignedMessage verified
                    , tarSignature = vtaSignature verified
                    , tarSignedAt = vtaSignedAt verified
                    , tarAcceptedAt = vtaSignedAt verified
                    }
            modifyIORef' storeRef $ Map.insertWith (\_ existing -> existing) (vtaWalletAddress verified, vtaTermsVersion verified) record
            existing <- Map.lookup (vtaWalletAddress verified, vtaTermsVersion verified) <$> readIORef storeRef
            pure $ maybe record id existing
      waiApp <- scottyApp $ registerRoutes (pure sampleSignedAt) lookupFn saveFn
      testWithApplicationSettings defaultSettings (pure waiApp) $ \port -> do
        manager <- HTTP.newManager HTTP.defaultManagerSettings
        let baseUrl = "http://127.0.0.1:" <> show port

        -- Initial GET reports accepted = false
        getReq <- HTTP.parseRequest $ baseUrl <> "/api/legal/terms-acceptance?walletAddress=" <> T.unpack checksummedWallet
        getResp1 <- HTTP.httpLbs getReq manager
        HTTP.responseStatus getResp1 `shouldBe` status200
        lookup "Cache-Control" (HTTP.responseHeaders getResp1) `shouldBe` Just "no-store"
        (decode (HTTP.responseBody getResp1) :: Maybe Value)
          `shouldBe` Just
            ( object
                [ "walletAddress" .= canonicalWallet
                , "termsVersion" .= currentTermsVersion
                , "currentTermsVersion" .= currentTermsVersion
                , "accepted" .= False
                ]
            )

        -- POST with wrong signer fails with 400
        badPostBase <- HTTP.parseRequest $ baseUrl <> "/api/legal/terms-acceptance"
        let badPostReq =
              badPostBase
                { HTTP.method = "POST"
                , HTTP.requestHeaders = [(hContentType, "application/json")]
                , HTTP.requestBody =
                    HTTP.RequestBodyLBS $
                      encode $
                        object
                          [ "walletAddress" .= otherWallet
                          , "termsVersion" .= currentTermsVersion
                          , "signedAt" .= sampleSignedAt
                          , "signature" .= sampleSignature
                          ]
                }
        badPostResp <- HTTP.httpLbs badPostReq manager
        HTTP.responseStatus badPostResp `shouldBe` status400

        -- POST with valid signature stores and returns accepted = true
        let validPostReq =
              badPostBase
                { HTTP.method = "POST"
                , HTTP.requestHeaders = [(hContentType, "application/json")]
                , HTTP.requestBody =
                    HTTP.RequestBodyLBS $
                      encode $
                        object
                          [ "walletAddress" .= checksummedWallet
                          , "termsVersion" .= currentTermsVersion
                          , "signedAt" .= sampleSignedAt
                          , "signature" .= sampleSignature
                          ]
                }
        postResp <- HTTP.httpLbs validPostReq manager
        HTTP.responseStatus postResp `shouldBe` status200
        let expectedAccepted =
              object
                [ "walletAddress" .= canonicalWallet
                , "termsVersion" .= currentTermsVersion
                , "currentTermsVersion" .= currentTermsVersion
                , "accepted" .= True
                , "signedAt" .= posixSecondsToUTCTime (fromInteger sampleSignedAt)
                , "acceptedAt" .= posixSecondsToUTCTime (fromInteger sampleSignedAt)
                ]
        (decode (HTTP.responseBody postResp) :: Maybe Value) `shouldBe` Just expectedAccepted

        -- Subsequent GET reports accepted = true
        getResp2 <- HTTP.httpLbs getReq manager
        HTTP.responseStatus getResp2 `shouldBe` status200
        (decode (HTTP.responseBody getResp2) :: Maybe Value) `shouldBe` Just expectedAccepted

        -- Invalid wallet address returns 400
        badGetReq <- HTTP.parseRequest $ baseUrl <> "/api/legal/terms-acceptance?walletAddress=0x1234"
        badGetResp <- HTTP.httpLbs badGetReq manager
        HTTP.responseStatus badGetResp `shouldBe` status400

    it "requires chainId alongside referralCode and returns referral attribution outcome on POST" $ do
      Right refSig <- signPersonalMessage samplePrivateKey expectedReferredMessage
      let lookupFn _ _ = pure Nothing
          saveFn verified = do
            let rec =
                  TermsAcceptanceRecord
                    { tarWalletAddress = vtaWalletAddress verified
                    , tarTermsVersion = vtaTermsVersion verified
                    , tarSignedMessage = vtaSignedMessage verified
                    , tarSignature = vtaSignature verified
                    , tarSignedAt = vtaSignedAt verified
                    , tarAcceptedAt = vtaSignedAt verified
                    }
                attr =
                  ReferralAttributionResult
                    { rarStatus = "assigned"
                    , rarCode = fmap trcReferralCode (vtaReferral verified)
                    , rarReferrerTradingAccount = Just otherWallet
                    , rarReferrerDiscordUsername = Just "alice"
                    , rarReferrerPartnerLabel = Nothing
                    , rarReason = Nothing
                    }
            pure (rec, Just attr)
      waiApp <- scottyApp $ registerRoutesWithReferrals (pure sampleSignedAt) (Just 42161) lookupFn saveFn
      testWithApplicationSettings defaultSettings (pure waiApp) $ \port -> do
        manager <- HTTP.newManager HTTP.defaultManagerSettings
        postBase <- HTTP.parseRequest $ "http://127.0.0.1:" <> show port <> "/api/legal/terms-acceptance"

        -- Missing chainId alongside referralCode returns 400
        let missingChainReq =
              postBase
                { HTTP.method = "POST"
                , HTTP.requestHeaders = [(hContentType, "application/json")]
                , HTTP.requestBody =
                    HTTP.RequestBodyLBS $
                      encode $
                        object
                          [ "walletAddress" .= checksummedWallet
                          , "termsVersion" .= currentTermsVersion
                          , "signedAt" .= sampleSignedAt
                          , "signature" .= refSig
                          , "referralCode" .= ("k7m4p9x2" :: Text)
                          ]
                }
        missingChainResp <- HTTP.httpLbs missingChainReq manager
        HTTP.responseStatus missingChainResp `shouldBe` status400

        -- Valid chain-bound referral acceptance succeeds with referral object
        let validRefReq =
              postBase
                { HTTP.method = "POST"
                , HTTP.requestHeaders = [(hContentType, "application/json")]
                , HTTP.requestBody =
                    HTTP.RequestBodyLBS $
                      encode $
                        object
                          [ "walletAddress" .= checksummedWallet
                          , "termsVersion" .= currentTermsVersion
                          , "signedAt" .= sampleSignedAt
                          , "signature" .= refSig
                          , "chainId" .= (42161 :: Integer)
                          , "referralCode" .= ("K7M4P9X2" :: Text)
                          ]
                }
        refResp <- HTTP.httpLbs validRefReq manager
        HTTP.responseStatus refResp `shouldBe` status200
        (decode (HTTP.responseBody refResp) :: Maybe Value)
          `shouldBe` Just
            ( object
                [ "walletAddress" .= canonicalWallet
                , "termsVersion" .= currentTermsVersion
                , "currentTermsVersion" .= currentTermsVersion
                , "accepted" .= True
                , "signedAt" .= posixSecondsToUTCTime (fromInteger sampleSignedAt)
                , "acceptedAt" .= posixSecondsToUTCTime (fromInteger sampleSignedAt)
                , "referral"
                    .= object
                      [ "status" .= ("assigned" :: Text)
                      , "code" .= ("k7m4p9x2" :: Text)
                      , "referrerTradingAccount" .= otherWallet
                      , "referrerDiscordUsername" .= ("alice" :: Text)
                      ]
                ]
            )

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft (Right _) = False

samplePrivateKey :: Text
samplePrivateKey = "0x0000000000000000000000000000000000000000000000000000000000000001"

canonicalWallet :: Text
canonicalWallet = "0x7e5f4552091a69125d5dfcb7b8c2659029395bdf"

checksummedWallet :: Text
checksummedWallet = "0x7E5F4552091A69125D5DFCB7B8C2659029395BDF"

otherWallet :: Text
otherWallet = "0x2b5ad5c4795c026514f8317c7a215e218dccd6cf"

sampleSignedAt :: Integer
sampleSignedAt = 1796214000

sampleSignature :: Text
sampleSignature =
  "0x5df4d86375aa1f67297e78ff1a567904eb869512a6d6e275f2dc2333392aa623458e758880f6f073a8f9af3f700f8271fa9ccc2985cca981116c84f09a9b67901b"

expectedMessage :: Text
expectedMessage =
  T.intercalate
    "\n"
    [ "Plether Terms of Service Acceptance"
    , ""
    , "Wallet: 0x7e5f4552091a69125d5dfcb7b8c2659029395bdf"
    , "Terms Version: december-2026"
    , "Terms of Service: https://app.plether.com/terms"
    , "Privacy Policy: https://app.plether.com/privacy"
    , "Risk Disclosure: https://app.plether.com/risk"
    , "Statement: I acknowledge that I have read, understood, and agreed to the Plether Terms of Service (including binding BVI IAC individual arbitration and class-action waiver), Privacy Policy, and Risk Disclosure, confirm I am not in a restricted jurisdiction or using a VPN/proxy, and acknowledge essential browser storage."
    , "Signed At: 2026-12-02T12:20:00Z"
    , ""
    , "This signature is offchain and does not trigger a blockchain transaction or cost gas."
    ]

expectedReferredMessage :: Text
expectedReferredMessage =
  T.intercalate
    "\n"
    [ "Plether Terms of Service Acceptance"
    , ""
    , "Wallet: 0x7e5f4552091a69125d5dfcb7b8c2659029395bdf"
    , "Terms Version: december-2026"
    , "Chain ID: 42161"
    , "Referral Code: k7m4p9x2"
    , "Terms of Service: https://app.plether.com/terms"
    , "Privacy Policy: https://app.plether.com/privacy"
    , "Risk Disclosure: https://app.plether.com/risk"
    , "Statement: I acknowledge that I have read, understood, and agreed to the Plether Terms of Service (including binding BVI IAC individual arbitration and class-action waiver), Privacy Policy, and Risk Disclosure, confirm I am not in a restricted jurisdiction or using a VPN/proxy, and acknowledge essential browser storage."
    , "Referral Disclosure: Attributing this wallet to referral code k7m4p9x2 is permanent once verified and publicly displays my Trading Account's referral connection on Plether Insights."
    , "Signed At: 2026-12-02T12:20:00Z"
    , ""
    , "This signature is offchain and does not trigger a blockchain transaction or cost gas."
    ]
