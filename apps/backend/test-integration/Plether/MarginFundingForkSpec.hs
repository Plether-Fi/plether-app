module Plether.MarginFundingForkSpec (marginFundingForkSpec) where

import Control.Exception (bracket, finally)
import Control.Monad (void)
import qualified Network.HTTP.Client as HTTP
import qualified Network.Wai as Wai
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Unique (hashUnique, newUnique)
import Database.PostgreSQL.Simple (close, connectPostgreSQL, execute_)
import Database.PostgreSQL.Simple.Types (Query (..))
import Plether.Config (Config (..), FaucetGuardConfig (..))
import Plether.Database (DbPool, newDbPool, destroyDbPool, withDb)
import Plether.Database.Schema (ensureTestnetFaucetSchema)
import Plether.Database.TestnetFunding
import Plether.Perps.CriticalPathSpec (testConfig, makeApiApplication)
import qualified Network.Wai.Test as WT
import Network.HTTP.Types (status200, status400, status403, status404, status422, status429)
import qualified Plether.Perps.Manifest as Manifest
import Test.Hspec

marginFundingForkSpec :: Text -> Spec
marginFundingForkSpec databaseUrl = do
  describe "direct margin funding API" $ do
    it "authenticates both routes, validates request versions and hides no-store status from caches" $
      withFundingDatabase databaseUrl $ \pool -> do
        manager <- HTTP.newManager HTTP.defaultManagerSettings
        let config = apiConfig
        app <- makeApiApplication True manager pool config "http://127.0.0.1:1"
        let headers = [("X-Plether-Faucet-Proxy-Token",origin),("CF-Connecting-IP","203.0.113.4")]
            path = "/api/testnet/margin-funding"
            send method url supplied body = WT.runSession (WT.srequest $ WT.SRequest
              ((WT.setPath Wai.defaultRequest url) {Wai.requestMethod=method,Wai.requestHeaders=supplied}) body) app
        rejected <- send "POST" path [] "{}"
        WT.simpleStatus rejected `shouldBe` status403
        rejectedRead <- send "GET" (path <> "/a6415ba2-5668-4ba5-a058-f627bd1b938d") [] ""
        WT.simpleStatus rejectedRead `shouldBe` status403
        mapM_ (\body -> do
          invalid <- send "POST" path headers body
          WT.simpleStatus invalid `shouldBe` status422)
          ["{\"version\":2,\"owner\":\"0x1\",\"address\":\"0x2\"}",
           "{\"version\":1,\"owner\":\"0x1\",\"address\":\"0x2\",\"unknown\":true}"]
        malformed <- send "GET" (path <> "/not-a-uuid") headers ""
        WT.simpleStatus malformed `shouldBe` status400
        missing <- send "GET" (path <> "/a6415ba2-5668-4ba5-a058-f627bd1b938d") headers ""
        WT.simpleStatus missing `shouldBe` status404
        lookup "Cache-Control" (WT.simpleHeaders missing) `shouldBe` Just "no-store"
    it "returns a saved allocation and independently bounds status polling" $
      withFundingDatabase databaseUrl $ \pool -> do
        let config = apiConfig
            address = "0x" <> T.replicate 40 "2"
            signer = "0x" <> T.replicate 40 "5"
        Just claim <- withDb pool $ \conn -> reserveMarginFunding conn $
          FundingClaim "" address address (T.toLower Manifest.settlementTokenAddress) 421614 (T.toLower Manifest.marginClearinghouseAddress) signer
            Manifest.releaseVersion 100_000_000_000 "mint" "pending" Nothing Nothing Nothing
        manager <- HTTP.newManager HTTP.defaultManagerSettings
        app <- makeApiApplication True manager pool config "http://127.0.0.1:1"
        let readStatus = WT.runSession (WT.request $ (WT.setPath Wai.defaultRequest $
              TE.encodeUtf8 $ "/api/testnet/margin-funding/" <> fcId claim)
              {Wai.requestHeaders=[("X-Plether-Faucet-Proxy-Token",origin),("CF-Connecting-IP","203.0.113.4")]}) app
        responses <- sequence $ replicate 60 readStatus
        map WT.simpleStatus responses `shouldBe` replicate 60 status200
        limited <- readStatus
        WT.simpleStatus limited `shouldBe` status429
        lookup "Retry-After" (WT.simpleHeaders limited) `shouldSatisfy` (/= Nothing)
  where
    origin = "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"
    apiConfig = (testConfig databaseUrl "http://127.0.0.1:1")
      { cfgPerpsChainId=421614, cfgPerpsSettlementToken=Manifest.settlementTokenAddress
      , cfgPerpsMarginClearinghouse=Manifest.marginClearinghouseAddress
      , cfgFaucetGuardConfig=Just $ FaucetGuardConfig (TE.decodeUtf8 origin) 20 200
      }

withFundingDatabase :: Text -> (DbPool -> IO a) -> IO a
withFundingDatabase databaseUrl action = bracket (connectPostgreSQL $ TE.encodeUtf8 databaseUrl) close $ \admin -> do
  unique <- hashUnique <$> newUnique
  let schema = "margin_funding_fork_" <> T.pack (show $ abs unique)
      sql = Query . TE.encodeUtf8
      joiner = if "?" `T.isInfixOf` databaseUrl then "&" else "?"
  void $ execute_ admin $ sql $ "CREATE SCHEMA " <> schema
  finally
    (bracket (newDbPool $ databaseUrl <> joiner <> "options=-csearch_path%3D" <> schema <> "%2Cpublic") destroyDbPool $ \pool -> do
      withDb pool $ \conn -> ensureTestnetFaucetSchema conn >> ensureMarginFundingSchema conn
      action pool)
    (void $ execute_ admin $ sql $ "DROP SCHEMA " <> schema <> " CASCADE")
