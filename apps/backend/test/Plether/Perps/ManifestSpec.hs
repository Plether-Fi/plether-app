module Plether.Perps.ManifestSpec (spec) where

import Data.Aeson (Value (..), eitherDecodeFileStrict', object, (.=))
import qualified Data.Aeson.KeyMap as KM
import Data.Either (isLeft)
import Plether.Perps.Manifest.Embed (settlementTokenField, releaseIsDeployed)
import qualified Plether.Perps.Manifest as Manifest
import Test.Hspec

spec :: Spec
spec = describe "USDG release binding" $ do
  prepared <- runIO $ eitherDecodeFileStrict' "../../config/perps/mock-usdg-prepared.json"
  let root = either error id prepared
      set key value (Object fields) = Object $ KM.insert key value fields
      set _ _ _ = error "fixture must be an object"
      release value = set "release" value root
      activated = release $ object ["phase" .= ("deployed" :: String), "version" .= ("test-only" :: String), "sourceCommit" .= ("test-only" :: String), "deploymentBlock" .= (1 :: Int)]
  it "embeds a prepared release without fabricating deployed pins" $ do
    releaseIsDeployed root `shouldBe` Right False
    settlementTokenField root "address" `shouldBe` Right Null

  it "does not activate merely by changing the release phase" $
    releaseIsDeployed activated `shouldSatisfy` isLeft
  it "rejects historical schema adapters" $ do
    releaseIsDeployed (set "schemaVersion" (Number 3) root) `shouldSatisfy` isLeft
    let Object contracts = case root of Object fields -> maybe (error "contracts") id $ KM.lookup "contracts" fields; _ -> error "fixture"
    releaseIsDeployed (set "contracts" (Object $ KM.insert "mockUsdc" Null contracts) root) `shouldSatisfy` isLeft
  it "rejects missing contract pins and unsupported metadata" $ do
    releaseIsDeployed (set "contracts" (object []) root) `shouldSatisfy` isLeft
    releaseIsDeployed (set "settlementToken" (object ["symbol" .= ("USDC" :: String)]) root) `shouldSatisfy` isLeft
  it "embeds the deployed v2.2.0 identity and permits worker startup" $ do
    Manifest.releaseIsDeployed `shouldBe` True
    Manifest.releaseDeploymentBlock `shouldBe` 335578872
    Manifest.releaseVersion `shouldBe` "v2.2.0"
    Manifest.settlementTokenAddress `shouldBe` "0x7dD0D115cC2dd69cB5De0BDe6e12B34c487D9E1D"
    Manifest.cfdOrderAdmissionValidatorAddress `shouldBe` "0x0a2a21242C7680dBDA90614aDefD3495989c4B27"
    Manifest.requireDeployedRelease
  it "accepts the deployed Arbitrum One v2.3.0 mainnet release manifest" $ do
    mainnet <- eitherDecodeFileStrict' "../../config/perps/arbitrum-one-v2.3.0.json"
    let mainnetRoot = either error id mainnet
    releaseIsDeployed mainnetRoot `shouldBe` Right True
    settlementTokenField mainnetRoot "address"
      `shouldBe` Right (String "0x004B506865409877C9fA29bfb1ebA929984B9bbC")
