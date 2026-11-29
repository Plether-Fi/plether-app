module Plether.Database.AaRateLimit
  ( ensureAaRateLimitSchema
  , consumeAaRateLimit
  , pruneAaRateWindows
  ) where

import Control.Monad (void)
import Data.Int (Int64)
import Data.Text (Text)
import qualified Data.Text as T
import Database.PostgreSQL.Simple (Connection, Only (..), execute_, query, withTransaction)

ensureAaRateLimitSchema :: Connection -> IO ()
ensureAaRateLimitSchema conn = withTransaction conn $ do
  void $ (query conn
    "SELECT 1::integer FROM (SELECT pg_advisory_xact_lock(hashtextextended(?::text,0))) AS schema_lock"
    (Only ("plether/aa/rate-limit-schema/v1" :: Text)) :: IO [Only Int])
  void $ execute_ conn
    "CREATE TABLE IF NOT EXISTS aa_rate_windows (\
    \scope VARCHAR(24) NOT NULL,\
    \client_key VARCHAR(66) NOT NULL,\
    \account_key VARCHAR(66) NOT NULL,\
    \window_start TIMESTAMPTZ NOT NULL,\
    \request_count INTEGER NOT NULL,\
    \updated_at TIMESTAMPTZ NOT NULL DEFAULT NOW(),\
    \PRIMARY KEY (scope,client_key,account_key,window_start),\
    \CHECK (client_key ~ '^0x[0-9a-f]{64}$'),\
    \CHECK (account_key ~ '^0x[0-9a-f]{64}$'),\
    \CHECK (request_count > 0)\
    \)"
  void $ execute_ conn
    "CREATE INDEX IF NOT EXISTS idx_aa_rate_window_expiry ON aa_rate_windows(window_start)"

-- | Cross-replica fixed-window limiter. Both keys are HMAC pseudonyms created
-- by the gateway, so this table never contains a raw client IP.
consumeAaRateLimit
  :: Connection
  -> Text
  -> Text
  -> Text
  -> Int
  -> IO Bool
consumeAaRateLimit conn scope clientKey accountKey requestLimit = do
  rows <- query conn
    "INSERT INTO aa_rate_windows \
    \(scope,client_key,account_key,window_start,request_count) \
    \VALUES (?,?,?,date_trunc('minute',clock_timestamp()),1) \
    \ON CONFLICT (scope,client_key,account_key,window_start) DO UPDATE SET \
    \request_count=aa_rate_windows.request_count+1,updated_at=clock_timestamp() \
    \WHERE aa_rate_windows.request_count < ? RETURNING request_count"
    (scope, T.toLower clientKey, T.toLower accountKey, max 1 requestLimit) :: IO [Only Int]
  pure $ not $ null rows

-- | Bound the durable rate-limit table without weakening any active window.
-- Reconciliation calls this only after a complete dual-provider cycle.
pruneAaRateWindows :: Connection -> IO Int64
pruneAaRateWindows conn =
  execute_ conn
    "DELETE FROM aa_rate_windows \
    \WHERE window_start < clock_timestamp()-INTERVAL '48 hours'"
