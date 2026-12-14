module Plether.RequestLoggingSpec (spec) where

import Plether.RequestLogging
  ( RequestClass (..)
  , advanceCompletionLogWindow
  , afterResponseHandoff
  , classifyNormalizedRoute
  , foregroundCompletionLogLimitPerSecond
  , normalizeRouteSegments
  , shouldEmitForegroundCompletionLog
  , shouldEmitForegroundSample
  , shouldEmitSlowWarning
  )
import Data.IORef (modifyIORef', newIORef, readIORef)
import Test.Hspec

spec :: Spec
spec = describe "Plether.RequestLogging" $ do
  describe "request classification" $ do
    it "classifies the normalized order wait route as an intentional long poll" $ do
      let route = normalizeRouteSegments ["api", "perps", "orders", "12345", "wait"]
      route `shouldBe` "/api/perps/orders/:id/wait"
      classifyNormalizedRoute route `shouldBe` LongPoll

    it "classifies only the health endpoint as a health check" $ do
      classifyNormalizedRoute (normalizeRouteSegments ["api", "health"])
        `shouldBe` HealthCheck
      classifyNormalizedRoute (normalizeRouteSegments ["api", "protocol", "status"])
        `shouldBe` Foreground

    it "keeps other order routes in the foreground class" $ do
      classifyNormalizedRoute
        (normalizeRouteSegments ["api", "perps", "orders", "12345", "reveal-payload"])
        `shouldBe` Foreground

    it "keeps the bounded-V2 readiness route low-cardinality" $
      normalizeRouteSegments ["api", "aa", "status"]
        `shouldBe` "/api/aa/status"

    it "normalizes the exact account-abstraction gateway routes" $ do
      normalizeRouteSegments ["api", "aa", "pimlico"]
        `shouldBe` "/api/aa/pimlico"
      normalizeRouteSegments ["api", "aa", "rpc"]
        `shouldBe` "/api/aa/rpc"
      normalizeRouteSegments ["api", "aa", "kernel", "rpc"]
        `shouldBe` "/api/aa/kernel/rpc"

    it "normalizes dynamic competition slugs and wallet addresses" $ do
      normalizeRouteSegments
        [ "api"
        , "insights"
        , "v1"
        , "competitions"
        , "august-2026"
        , "wallets"
        , "0x1111111111111111111111111111111111111111"
        ]
        `shouldBe` "/api/insights/v1/competitions/:slug/wallets/:address"

    it "normalizes private registration routes without logging the competition slug" $ do
      normalizeRouteSegments
        [ "api", "insights", "v1", "competitions", "attacker-controlled-slug"
        , "registrations", "x", "callback"
        ]
        `shouldBe` "/api/insights/v1/competitions/:slug/registrations/x/callback"
      normalizeRouteSegments
        [ "api", "insights", "v1", "competitions", "testnet-trading-2026-09"
        , "registrations", "session"
        ]
        `shouldBe` "/api/insights/v1/competitions/:slug/registrations/session"
      normalizeRouteSegments
        ["api", "insights", "v1", "divisions", "registrations", "session"]
        `shouldBe` "/api/insights/v1/divisions/registrations/session"
      normalizeRouteSegments
        ["api", "insights", "v1", "divisions", "registrations", "discord", "authorize"]
        `shouldBe` "/api/insights/v1/divisions/registrations/discord/authorize"
      normalizeRouteSegments
        ["api", "insights", "v1", "divisions", "registrations", "discord", "callback"]
        `shouldBe` "/api/insights/v1/divisions/registrations/discord/callback"
      normalizeRouteSegments
        ["api", "insights", "v1", "divisions", "registrations", "wallet", "challenge"]
        `shouldBe` "/api/insights/v1/divisions/registrations/wallet/challenge"
      normalizeRouteSegments
        ["api", "insights", "v1", "divisions", "registrations", "wallet", "verify"]
        `shouldBe` "/api/insights/v1/divisions/registrations/wallet/verify"
      normalizeRouteSegments
        ["api", "insights", "v1", "divisions", "registrations", "complete"]
        `shouldBe` "/api/insights/v1/divisions/registrations/complete"

    it "collapses unknown paths instead of logging attacker-controlled routes" $ do
      normalizeRouteSegments ["api", "invented", "high-cardinality-value"]
        `shouldBe` "/:unmatched"

  describe "foreground latency sampling" $ do
    it "records completion only after the response handoff returns" $ do
      ordering <- newIORef ([] :: [String])
      result <-
        afterResponseHandoff
          (modifyIORef' ordering (<> ["handoff"]) >> pure ("received" :: String))
          (modifyIORef' ordering (<> ["completion"]))
      result `shouldBe` "received"
      readIORef ordering `shouldReturn` ["handoff", "completion"]

    it "samples only foreground requests" $ do
      shouldEmitForegroundSample Foreground `shouldBe` True
      shouldEmitForegroundSample LongPoll `shouldBe` False
      shouldEmitForegroundSample HealthCheck `shouldBe` False

    it "keeps basket history and account order reads in the foreground class" $ do
      classifyNormalizedRoute (normalizeRouteSegments ["api", "perps", "basket", "history"])
        `shouldBe` Foreground
      classifyNormalizedRoute
        ( normalizeRouteSegments
            [ "api"
            , "perps"
            , "accounts"
            , "0x1111111111111111111111111111111111111111"
            , "orders"
            ]
        )
        `shouldBe` Foreground

    it "does not let expected long polls or health checks consume slow-warning slots" $ do
      shouldEmitSlowWarning Foreground 200 2_000 `shouldBe` True
      shouldEmitSlowWarning LongPoll 200 60_000 `shouldBe` False
      shouldEmitSlowWarning HealthCheck 200 60_000 `shouldBe` False

    it "keeps server failures on the dedicated error path" $ do
      shouldEmitSlowWarning Foreground 500 60_000 `shouldBe` False

    it "suppresses per-request completion logs for 4xx client errors while keeping 2xx and 5xx" $ do
      shouldEmitForegroundCompletionLog Foreground 200 `shouldBe` True
      shouldEmitForegroundCompletionLog Foreground 304 `shouldBe` True
      shouldEmitForegroundCompletionLog Foreground 503 `shouldBe` True
      shouldEmitForegroundCompletionLog Foreground 400 `shouldBe` False
      shouldEmitForegroundCompletionLog Foreground 404 `shouldBe` False
      shouldEmitForegroundCompletionLog Foreground 429 `shouldBe` False
      shouldEmitForegroundCompletionLog LongPoll 200 `shouldBe` False
      shouldEmitForegroundCompletionLog HealthCheck 200 `shouldBe` False

    it "caps per-second completion log volume and resets on the next second" $ do
      foregroundCompletionLogLimitPerSecond `shouldSatisfy` (> 0)
      advanceCompletionLogWindow 2 1_000_000_000 0 1_100_000_000
        `shouldBe` (1_000_000_000, 1, True)
      advanceCompletionLogWindow 2 1_000_000_000 1 1_200_000_000
        `shouldBe` (1_000_000_000, 2, True)
      advanceCompletionLogWindow 2 1_000_000_000 2 1_300_000_000
        `shouldBe` (1_000_000_000, 2, False)
      advanceCompletionLogWindow 2 1_000_000_000 2 2_000_000_000
        `shouldBe` (2_000_000_000, 1, True)
