module Plether.Insights.Registration.Cleanup
  ( startRegistrationCleanup
  , startRegistrationCleanupWith
  , runRegistrationCleanupOnce
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception
  ( SomeAsyncException
  , SomeException
  , fromException
  , throwIO
  , try
  )
import Control.Monad (forever)
import Database.PostgreSQL.Simple (Connection)
import Plether.Database (DbPool, withDb)
import Plether.Database.Insights.Registration
  ( RegistrationCleanupResult (..)
  , cleanupExpiredRegistrationRateLimits
  , cleanupExpiredRegistrationSecrets
  )
import Plether.Handlers.DivisionsRegistration (cleanupExpiredDivisionsSessions)
import Plether.Logging (field, logInfo, logWarn)

cleanupIntervalMicroseconds :: Int
cleanupIntervalMicroseconds = 5 * 60 * 1_000_000

-- | Purge expired cookies, one-time challenges, provider credentials, and
-- abandoned in-progress applications throughout a long-running API process.
-- Logs contain aggregate status/counts only; no registration identifiers or
-- encrypted values are ever rendered.
startRegistrationCleanup :: DbPool -> IO ()
startRegistrationCleanup = startRegistrationCleanupWith True False

startRegistrationCleanupWith :: Bool -> Bool -> DbPool -> IO ()
startRegistrationCleanupWith includeCompetition includeDivisions pool = forever $ do
  threadDelay cleanupIntervalMicroseconds
  outcome <- try @SomeException $ withDb pool $ runRegistrationCleanupOnce includeCompetition includeDivisions
  case outcome of
    Right cleanupResult ->
      logInfo
        "insights_registration_cleanup_completed"
        "Expired registration secrets were cleaned"
        [ field "cleaned_records" $ rcrCleanedRecords cleanupResult
        , field "more_records_may_remain" $ rcrMayHaveMore cleanupResult
        ]
    Left exception ->
      case fromException exception :: Maybe SomeAsyncException of
        Just _ -> throwIO exception
        Nothing ->
          logWarn
            "insights_registration_cleanup_failed"
            "Expired registration secret cleanup failed"
            []

runRegistrationCleanupOnce :: Bool -> Bool -> Connection -> IO RegistrationCleanupResult
runRegistrationCleanupOnce includeCompetition includeDivisions conn = do
  baseResult <-
    if includeCompetition
      then cleanupExpiredRegistrationSecrets conn
      else if includeDivisions
        then do
          rateWindows <- cleanupExpiredRegistrationRateLimits conn
          pure $
            RegistrationCleanupResult
              { rcrCleanedRecords = rateWindows
              , rcrMayHaveMore = rateWindows >= 1000
              }
        else pure $ RegistrationCleanupResult 0 False
  divisionsCleaned <-
    if includeDivisions
      then cleanupExpiredDivisionsSessions conn
      else pure 0
  pure $
    RegistrationCleanupResult
      { rcrCleanedRecords = rcrCleanedRecords baseResult + divisionsCleaned
      , rcrMayHaveMore = rcrMayHaveMore baseResult || divisionsCleaned >= 500
      }
