module Plether.AA.KernelReconcilerSpec (spec) where

import Data.Aeson (Value (..), decode, encode, object, (.=))
import qualified Data.Aeson.KeyMap as KM
import Data.Either (isLeft)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Text as T
import Network.HTTP.Types (status200)
import Network.Wai (responseLBS, strictRequestBody)
import Network.Wai.Handler.Warp (testWithApplication)
import Plether.AA.ChainProof (BlockHeader (..), ProviderResult (..), boundariesRemainCanonical, readAgreedSafeBoundary)
import Plether.AA.KernelReconciler
import Plether.Database.KernelOperation (KernelScope (..))
import Plether.Ethereum.Client (newClient)
import Test.Hspec

spec :: Spec
spec = describe "Kernel reconciler adaptive polling" $ do
  let digest = "0x" <> T.replicate 64 "b"
      cfg = KernelReconcilerConfig
        { krcScope = KernelScope "fixture" 421614 "0x433709009b8330fda32311df1c2afa402ed8d009"
        , krcEntryPointCodeHash = digest
        , krcPaymaster = "0x" <> T.replicate 40 "a"
        , krcPaymasterCodeHash = digest
        , krcStartBlock = 10
        , krcStartBlockHash = digest
        , krcPollSeconds = 2
        , krcIdlePollSeconds = 10
        , krcBatchBlocks = 1000
        , krcMinDepositWei = 1
        , krcFailurePauseSeconds = 60
        , krcMaxSafeLagSeconds = 600
        }
      cursor = BlockHeader 100 digest 500
      ahead = BlockHeader 101 digest 501
      healthy = ReconcilerActivity False False (Just 4)
      poll = nextReconciliationDelay cfg cursor
  it "accepts opt-out and staged delays, bounded by the active and failure-pause intervals" $ do
    mapM_ (\idle -> validateKernelReconcilerConfig cfg {krcIdlePollSeconds = idle} `shouldBe` Right ())
      [2, 5, 10, 60]
    mapM_ (\idle -> validateKernelReconcilerConfig cfg {krcIdlePollSeconds = idle} `shouldSatisfy` isLeft)
      [0, 1, 61]
    validateKernelReconcilerConfig cfg {krcFailurePauseSeconds = 9} `shouldSatisfy` isLeft
  it "only idles after a healthy unchanged pass at the final agreed safe boundary" $ do
    poll cursor cursor True healthy `shouldBe` 10
    nextReconciliationDelay cfg {krcIdlePollSeconds = 2} cursor cursor cursor True healthy `shouldBe` 2
    poll cursor ahead True healthy `shouldBe` 2
    poll ahead ahead True healthy `shouldBe` 2
    poll ahead ahead {bhNumber = 4000} True healthy `shouldBe` 2
    poll cursor cursor {bhHash = "different"} True healthy `shouldBe` 2
  it "stays fast with unhealthy funding, an issuance pause, pending work or no recent success" $ do
    poll cursor cursor False healthy `shouldBe` 2
    poll cursor cursor True healthy {issuancePaused = True} `shouldBe` 2
    poll cursor cursor True healthy {pendingSponsorship = True} `shouldBe` 2
    mapM_ (\age -> poll cursor cursor True healthy {lastSuccessAgeSeconds = age} `shouldBe` 2)
      [Nothing, Just (-1), Just 120]
  it "wakes on new sponsorships or a pause at the active cadence" $ do
    let checkWake activity = do
          slept <- newIORef 0
          waitForReconciliation (\n -> modifyIORef' slept (+ n)) (pure activity) 2 10
          readIORef slept
    checkWake healthy {pendingSponsorship = True} `shouldReturn` 2
    checkWake healthy {issuancePaused = True} `shouldReturn` 2
    checkWake healthy `shouldReturn` 10
  it "never oversleeps a partial final interval or checks the database during an active wait" $ do
    slept <- newIORef []
    let sleepSeconds seconds = modifyIORef' slept (seconds :)
    waitForReconciliation sleepSeconds (pure healthy) 2 5
    readIORef slept `shouldReturn` [1,2,2]
    waitForReconciliation sleepSeconds (fail "unexpected activity check") 2 2
    readIORef slept `shouldReturn` [2,1,2,2]
  it "rechecks both providers after idle and rejects a changed, divergent or missing safe header" $ do
    let header blockHash = object
          [ "number" .= String "0x64", "timestamp" .= String "0x1f4", "hash" .= blockHash ]
        serve result req respond = do
          Just (Object body) <- decode <$> strictRequestBody req
          block <- readIORef result
          respond $ responseLBS status200 [] $ encode $ object
            [ "jsonrpc" .= String "2.0", "id" .= KM.lookup "id" body, "result" .= block ]
        atPort port = newClient $ "http://127.0.0.1:" <> T.pack (show port)
    left <- newIORef $ header digest
    right <- newIORef $ header digest
    testWithApplication (pure $ serve left) $ \p1 ->
      testWithApplication (pure $ serve right) $ \p2 -> do
        primary <- atPort p1
        secondary <- atPort p2
        let boundary = readAgreedSafeBoundary primary secondary
        boundary `shouldReturn` ProviderAgreed cursor
        writeIORef right $ header ("0x" <> T.replicate 64 "c")
        boundary `shouldReturn` ProviderMismatch "providers disagree on block header 0x64"
        writeIORef left Null
        boundary >>= (`shouldSatisfy` \x -> case x of ProviderUnavailable _ -> True; _ -> False)
    boundariesRemainCanonical cursor cursor cursor cursor {bhHash = "different"} `shouldSatisfy` isLeft
