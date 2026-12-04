module Plether.Handlers.LegalTerms
  ( registerLegalTermsRoutes
  , registerRoutes
  ) where

import Control.Exception (SomeException, try)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (Value, eitherDecode, object, withObject, (.:), (.=))
import Data.Aeson.Types (parseEither)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Lazy as LT
import Data.Time.Clock.POSIX (getPOSIXTime)
import Network.HTTP.Types.Status (Status, status400, status503)
import Plether.AA.Policy (readBoundedRequestBody)
import Plether.Database (DbPool, withDb)
import Plether.Legal.TermsAcceptance
  ( TermsAcceptanceRecord (..)
  , VerifiedTermsAcceptance (..)
  , currentTermsVersion
  , getAcceptance
  , normalizeWalletAddress
  , saveAcceptance
  , validTermsVersion
  , verifyTermsAcceptanceSignature
  )
import Web.Scotty (ActionM, ScottyM, get, header, json, post, queryParamMaybe, request, setHeader, status)

registerLegalTermsRoutes :: DbPool -> ScottyM ()
registerLegalTermsRoutes pool =
  registerRoutes
    (floor <$> getPOSIXTime)
    (\wallet version -> withDb pool $ \conn -> getAcceptance conn wallet version)
    (\verified -> withDb pool $ \conn -> saveAcceptance conn verified)

registerRoutes
  :: IO Integer
  -> (Text -> Text -> IO (Maybe TermsAcceptanceRecord))
  -> (VerifiedTermsAcceptance -> IO TermsAcceptanceRecord)
  -> ScottyM ()
registerRoutes getNowEpoch lookupAcceptance persistAcceptance = do
  get "/api/legal/terms-acceptance" $ do
    setHeader "Cache-Control" "no-store"
    mWallet <- queryParamMaybe "walletAddress"
    mVersion <- queryParamMaybe "termsVersion"
    let requestedVersion = maybe currentTermsVersion T.strip mVersion
    case mWallet >>= either (const Nothing) Just . normalizeWalletAddress of
      Nothing -> failure status400 "A valid walletAddress query parameter is required."
      Just wallet
        | not (validTermsVersion requestedVersion) ->
            failure status400 "termsVersion query parameter is invalid."
        | otherwise -> do
            result <- liftIO (try $ lookupAcceptance wallet requestedVersion :: IO (Either SomeException (Maybe TermsAcceptanceRecord)))
            case result of
              Left _ -> failure status503 "Terms acceptance status is temporarily unavailable. Try again."
              Right Nothing ->
                json $
                  object
                    [ "walletAddress" .= wallet
                    , "termsVersion" .= requestedVersion
                    , "currentTermsVersion" .= currentTermsVersion
                    , "accepted" .= False
                    ]
              Right (Just record) ->
                json $
                  object
                    [ "walletAddress" .= tarWalletAddress record
                    , "termsVersion" .= tarTermsVersion record
                    , "currentTermsVersion" .= currentTermsVersion
                    , "accepted" .= True
                    , "signedAt" .= tarSignedAt record
                    , "acceptedAt" .= tarAcceptedAt record
                    ]

  post "/api/legal/terms-acceptance" $ do
    setHeader "Cache-Control" "no-store"
    contentType <- header "Content-Type"
    if not (isJsonContentType contentType)
      then failure status400 "Content-Type must be application/json."
      else do
        req <- request
        bounded <- liftIO $ readBoundedRequestBody 16384 req
        let parsed = do
              bytes <- either (const $ Left "Request body is invalid or too large.") Right bounded
              value <- eitherDecode bytes :: Either String Value
              parseEither
                ( withObject "TermsAcceptanceRequest" $ \o ->
                    (,,,)
                      <$> o .: "walletAddress"
                      <*> o .: "termsVersion"
                      <*> o .: "signedAt"
                      <*> o .: "signature"
                )
                value
        case parsed of
          Left _ -> failure status400 "Provide walletAddress, termsVersion, signedAt, and signature."
          Right (walletAddress, termsVersion, signedAt, signature) -> do
            nowEpoch <- liftIO getNowEpoch
            verified <- liftIO $ verifyTermsAcceptanceSignature nowEpoch walletAddress termsVersion signedAt signature
            case verified of
              Left err -> failure status400 err
              Right validAcceptance -> do
                saved <- liftIO (try $ persistAcceptance validAcceptance :: IO (Either SomeException TermsAcceptanceRecord))
                case saved of
                  Left _ -> failure status503 "Terms acceptance storage is temporarily unavailable. Try again."
                  Right record ->
                    json $
                      object
                        [ "walletAddress" .= tarWalletAddress record
                        , "termsVersion" .= tarTermsVersion record
                        , "currentTermsVersion" .= currentTermsVersion
                        , "accepted" .= True
                        , "signedAt" .= tarSignedAt record
                        , "acceptedAt" .= tarAcceptedAt record
                        ]
  where
    failure :: Status -> Text -> ActionM ()
    failure code message = status code >> json (object ["error" .= message])

    isJsonContentType :: Maybe LT.Text -> Bool
    isJsonContentType =
      maybe False ((== "application/json") . T.toLower . T.strip . T.takeWhile (/= ';') . LT.toStrict)
