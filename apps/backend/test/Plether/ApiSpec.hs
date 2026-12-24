module Plether.ApiSpec (spec) where

import Control.Exception (ErrorCall (..), toException)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (FromJSON (..), Value (..), decode, withObject, (.:))
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as LBS
import qualified Data.ByteString.Lazy.Char8 as LBS8
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import Database.PostgreSQL.Simple (ExecStatus (FatalError), SqlError (..))
import qualified Network.HTTP.Client as HTTP
import Network.HTTP.Types.Status (status400, status422, status500, status503)
import Network.Wai (Middleware)
import qualified Network.Wai as Wai
import Network.Wai.Handler.Warp (testWithApplication)
import Plether.Api (apiDefaultHandler, classifyUnhandledException)
import Plether.RequestLogging (newRequestLoggingMiddleware)
import qualified Plether.Types.Error as E
import Test.Hspec
import Web.Scotty (defaultHandler, get, json, jsonData, post, scottyApp)

newtype StrictPayload = StrictPayload Text

instance FromJSON StrictPayload where
  parseJSON = withObject "StrictPayload" $ \obj ->
    StrictPayload <$> obj .: "required"

mkSqlError :: LBS.ByteString -> SqlError
mkSqlError code =
  SqlError
    { sqlState = LBS.toStrict code
    , sqlExecStatus = FatalError
    , sqlErrorMsg = "secret host=internal.rds password=do-not-leak"
    , sqlErrorDetail = ""
    , sqlErrorHint = ""
    }

spec :: Spec
spec = describe "Plether.Api default exception handling" $ do
  describe "classifyUnhandledException" $ do
    it "classifies libpq IOExceptions as 503 database_unavailable without leaking details" $ do
      let ioErr =
            toException $
              userError
                "libpq: failed (connection to server at \"plether-mainnet.internal\" (10.0.1.25), port 5432 failed: FATAL: password authentication failed for user \"plether\")"
          (st, category, apiErr, mRetryAfter, mSqlState) = classifyUnhandledException ioErr
      st `shouldBe` status503
      category `shouldBe` "database_unavailable"
      E.errCode apiErr `shouldBe` E.InternalError
      E.errMessage apiErr `shouldBe` "Database temporarily unavailable; retry shortly"
      mRetryAfter `shouldBe` Just "5"
      mSqlState `shouldBe` Nothing

    it "classifies PostgreSQL connection, auth, and capacity SQLSTATEs as 503 database_unavailable" $ do
      mapM_
        ( \code -> do
            let (st, category, _, mRetryAfter, mSqlState) = classifyUnhandledException (toException $ mkSqlError code)
            st `shouldBe` status503
            category `shouldBe` "database_unavailable"
            mRetryAfter `shouldBe` Just "5"
            mSqlState `shouldBe` Just (case code of "08006" -> "08006"; "28P01" -> "28P01"; _ -> "53300")
        )
        ["08006", "28P01", "53300"]

    it "classifies non-connectivity SQL errors and unexpected runtime errors as sanitized 500" $ do
      let (stSql, catSql, errSql, retrySql, stateSql) = classifyUnhandledException (toException $ mkSqlError "42P01")
      stSql `shouldBe` status500
      catSql `shouldBe` "database_error"
      E.errMessage errSql `shouldBe` "Internal server error"
      retrySql `shouldBe` Nothing
      stateSql `shouldBe` Just "42P01"

      let (stGen, catGen, errGen, retryGen, stateGen) = classifyUnhandledException (toException $ ErrorCall "secret-internal-value")
      stGen `shouldBe` status500
      catGen `shouldBe` "internal_error"
      E.errMessage errGen `shouldBe` "Internal server error"
      retryGen `shouldBe` Nothing
      stateGen `shouldBe` Nothing

  describe "apiDefaultHandler HTTP integration" $ do
    it "returns structured JSON 503 with no-store, Retry-After, and RequestLogging visibility on libpq errors" $ do
      observedStatuses <- newIORef []
      let recordStatus :: Middleware
          recordStatus application req respond =
            application req $ \resp -> do
              modifyIORef' observedStatuses (<> [Wai.responseStatus resp])
              respond resp
      reqLogging <- newRequestLoggingMiddleware
      baseApp <- scottyApp $ do
        defaultHandler apiDefaultHandler
        get "/api/insights/v1/oracle/updates/78704" $
          liftIO $
            ioError $
              userError "libpq: failed (FATAL: password authentication failed for user \"plether\" host=10.0.1.25)"
        get "/api/boom" $
          liftIO $
            error "secret-database-token-xyz"
        post "/api/parse" $ do
          StrictPayload val <- jsonData
          json val
      let wrappedApp = recordStatus $ reqLogging baseApp
      testWithApplication (pure wrappedApp) $ \port -> do
        manager <- HTTP.newManager HTTP.defaultManagerSettings
        let baseUrl = "http://127.0.0.1:" <> show port

        dbReq <- HTTP.parseRequest $ baseUrl <> "/api/insights/v1/oracle/updates/78704"
        dbResp <- HTTP.httpLbs dbReq manager
        HTTP.responseStatus dbResp `shouldBe` status503
        lookup "Cache-Control" (HTTP.responseHeaders dbResp) `shouldBe` Just "no-store"
        lookup "Retry-After" (HTTP.responseHeaders dbResp) `shouldBe` Just "5"
        LBS8.unpack (HTTP.responseBody dbResp) `shouldNotContain` "10.0.1.25"
        LBS8.unpack (HTTP.responseBody dbResp) `shouldNotContain` "password"
        extractErrorMessage (HTTP.responseBody dbResp) `shouldBe` Just "Database temporarily unavailable; retry shortly"

        boomReq <- HTTP.parseRequest $ baseUrl <> "/api/boom"
        boomResp <- HTTP.httpLbs boomReq manager
        HTTP.responseStatus boomResp `shouldBe` status500
        lookup "Cache-Control" (HTTP.responseHeaders boomResp) `shouldBe` Just "no-store"
        LBS8.unpack (HTTP.responseBody boomResp) `shouldNotContain` "secret-database-token-xyz"
        extractErrorMessage (HTTP.responseBody boomResp) `shouldBe` Just "Internal server error"

        malformedBase <- HTTP.parseRequest $ baseUrl <> "/api/parse"
        let malformedReq = malformedBase {HTTP.method = "POST", HTTP.requestBody = HTTP.RequestBodyLBS "{not-json"}
        malformedResp <- HTTP.httpLbs malformedReq manager
        HTTP.responseStatus malformedResp `shouldBe` status400

        let invalidSchemaReq = malformedBase {HTTP.method = "POST", HTTP.requestBody = HTTP.RequestBodyLBS "{\"wrong\":1}"}
        invalidSchemaResp <- HTTP.httpLbs invalidSchemaReq manager
        HTTP.responseStatus invalidSchemaResp `shouldBe` status422

        readIORef observedStatuses `shouldReturn` [status503, status500, status400, status422]

extractErrorMessage :: LBS.ByteString -> Maybe Text
extractErrorMessage rawBody =
  case decode rawBody of
    Just (Object root) ->
      case KM.lookup "error" root of
        Just (Object errObj) ->
          case KM.lookup "message" errObj of
            Just (String msg) -> Just msg
            _ -> Nothing
        _ -> Nothing
    _ -> Nothing
