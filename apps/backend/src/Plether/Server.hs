module Plether.Server
  ( apiServerOptions
  , apiConnectionTimeoutSeconds
  , maxConcurrentForegroundRequests
  , maxConcurrentChartRequests
  , maxConcurrentLongPollRequests
  , newConcurrencyLimitMiddleware
  ) where

import Control.Exception (bracket)
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.Text (Text)
import Network.HTTP.Types.Header (hContentType)
import Network.HTTP.Types.Status (status503)
import Network.Wai (Middleware, pathInfo, responseLBS)
import Network.Wai.Handler.Warp (setPort, setTimeout)
import Plether.Logging (field, logWarnEvery)
import Plether.RequestLogging
  ( RequestClass (..)
  , classifyNormalizedRoute
  , normalizeRouteSegments
  )
import Web.Scotty (Options (..), defaultOptions)

-- Must exceed the API ALB's 75-second idle timeout. This is a connection
-- timeout, NOT a request deadline; Warp pauses it while the application runs.
-- Keep the 60-second long-poll and faucet route deadlines independent.
apiConnectionTimeoutSeconds :: Int
apiConnectionTimeoutSeconds = 120

maxConcurrentForegroundRequests :: Int
maxConcurrentForegroundRequests = 256

-- Chart work (including the Worker's identity checks) consumes foreground
-- slots. Bound its share so orders and accounts retain headroom.
maxConcurrentChartRequests :: Int
maxConcurrentChartRequests = 64

maxConcurrentLongPollRequests :: Int
maxConcurrentLongPollRequests = 256

apiServerOptions :: Int -> Options
apiServerOptions port = defaultOptions
  { settings = setPort port $ setTimeout apiConnectionTimeoutSeconds $ settings defaultOptions }

-- Shed excess concurrent requests in O(1) memory before they enter Scotty or
-- request logging. Health checks are never shed so ALB target health stays up
-- under traffic floods, and long polls use a separate bucket so they cannot
-- starve foreground requests (or vice versa).
newConcurrencyLimitMiddleware :: Int -> Int -> Int -> IO Middleware
newConcurrencyLimitMiddleware foregroundLimit longPollLimit chartLimit = do
  foregroundInFlight <- newIORef (InFlight 0 0)
  longPollInFlight <- newIORef (InFlight 0 0)
  pure $ \application req respond -> do
    let route = normalizeRouteSegments $ pathInfo req
        requestClass = classifyNormalizedRoute route
    case requestClass of
      HealthCheck -> application req respond
      Foreground ->
        withBoundedSlot foregroundInFlight (max 1 foregroundLimit) "foreground" route (isChartRead $ pathInfo req)
          (application req respond)
          (respond overloadResponse)
      LongPoll ->
        withBoundedSlot longPollInFlight (max 1 longPollLimit) "long_poll" route False
          (application req respond)
          (respond overloadResponse)
  where
    withBoundedSlot :: IORef InFlight -> Int -> String -> Text -> Bool -> IO a -> IO a -> IO a
    withBoundedSlot counterRef limit className route chart runAllowed runRejected =
      bracket acquire release $ \denied ->
        case denied of
          Nothing -> runAllowed
          Just (bucket, ceilingCount) -> do
            logWarnEvery
              10
              "api_concurrency_limit_exceeded"
              "API concurrency limit exceeded; shedding excess request"
              [ field "request_class" className
              , field "http_route" route
              , field "limit_bucket" bucket
              , field "limit" ceilingCount
              ]
            runRejected
      where
        -- Reserve both counters together. A rejected chart read never
        -- temporarily takes the last slot from an unrelated request.
        chartSlots = if chart then 1 else 0
        acquire = atomicModifyIORef' counterRef $ \current@(InFlight total charts) ->
          if chart && charts >= max 1 chartLimit
            then (current, Just ("chart", max 1 chartLimit))
            else if total >= limit
              then (current, Just (className, limit))
              else (InFlight (total + 1) (charts + chartSlots), Nothing)
        release (Just _) = pure ()
        release Nothing = atomicModifyIORef' counterRef $ \(InFlight total charts) ->
          (InFlight (total - 1) (charts - chartSlots), ())

    overloadResponse =
      responseLBS
        status503
        [ (hContentType, "application/json")
        , ("Cache-Control", "no-store")
        , ("Retry-After", "1")
        ]
        "{\"error\":{\"code\":\"RATE_LIMITED\",\"message\":\"Server is temporarily overloaded; retry shortly\"}}"

data InFlight = InFlight !Int !Int

-- Match decoded WAI segments, including the compatibility history reader.
isChartRead :: [Text] -> Bool
isChartRead segments = case filter (/= "") segments of
  ["api", "perps", "basket", "candles"] -> True
  ["api", "perps", "basket", "candles", "current"] -> True
  ["api", "perps", "basket", "history"] -> True
  _ -> False
