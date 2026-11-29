module Plether.Api.BackgroundWorkersSpec (spec) where

import Plether.Api.BackgroundWorkers (StartupPolicy (..), resolveStartupPolicy)
import Test.Hspec

spec :: Spec
spec = describe "API background workers startup policy" $ do
  it "keeps API background workers on by default" $
    resolveStartupPolicy Nothing
      `shouldBe` Right (StartupPolicy True)

  it "honors explicit true and false settings" $ do
    resolveStartupPolicy (Just "true")
      `shouldBe` Right (StartupPolicy True)
    resolveStartupPolicy (Just "false")
      `shouldBe` Right (StartupPolicy False)

  it "rejects malformed flags" $ do
    resolveStartupPolicy (Just "TRUE")
      `shouldBe` Left "API_BACKGROUND_WORKERS_ENABLED must be exactly true or false"
    resolveStartupPolicy (Just "FALSE")
      `shouldBe` Left "API_BACKGROUND_WORKERS_ENABLED must be exactly true or false"
