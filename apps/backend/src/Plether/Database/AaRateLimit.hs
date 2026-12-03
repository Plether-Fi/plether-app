module Plether.Database.AaRateLimit
  ( ensureAaRateLimitSchema
  , consumeAaRateLimit
  , consumeAaRateLimits
  , pruneAaRateWindows
  ) where

import Control.Monad (void)
import Data.Int (Int64)
import Data.List (intercalate, nub)
import Data.String (fromString)
import Data.Text (Text)
import qualified Data.Text as T
import Database.PostgreSQL.Simple (Connection, Only (..), execute_, query, withTransaction)
import Database.PostgreSQL.Simple.ToField (toField)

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

-- | Consume multiple disjoint rate-limit buckets in one PostgreSQL round trip
-- while preserving sequential short-circuiting: bucket k+1 is incremented only
-- when bucket k succeeds. Falls back to sequential checks if any keys collide.
consumeAaRateLimits
  :: Connection
  -> [(Text, Text, Text, Int)]
  -> IO Bool
consumeAaRateLimits _ [] = pure True
consumeAaRateLimits conn [(scope, clientKey, accountKey, requestLimit)] =
  consumeAaRateLimit conn scope clientKey accountKey requestLimit
consumeAaRateLimits conn buckets
  | length (nub normalizedKeys) /= length normalizedKeys = sequential buckets
  | otherwise = do
      let sql = fromString $
            "WITH " <> intercalate ", " (zipWith cte [0 :: Int ..] buckets)
            <> " SELECT EXISTS (SELECT 1 FROM b" <> show (length buckets - 1) <> ")"
          params = concatMap
            (\(scope, clientKey, accountKey, requestLimit) ->
              [ toField scope
              , toField (T.toLower clientKey)
              , toField (T.toLower accountKey)
              , toField (max 1 requestLimit)
              ])
            buckets
      rows <- query conn sql params :: IO [Only Bool]
      pure $ case rows of
        [Only allowed] -> allowed
        _ -> False
  where
    normalizedKeys = [(s, T.toLower c, T.toLower a) | (s, c, a, _) <- buckets]
    cte 0 _ =
      "b0 AS (INSERT INTO aa_rate_windows (scope,client_key,account_key,window_start,request_count) "
      <> "VALUES (?::text,?::text,?::text,date_trunc('minute',clock_timestamp()),1) "
      <> "ON CONFLICT (scope,client_key,account_key,window_start) DO UPDATE SET "
      <> "request_count=aa_rate_windows.request_count+1,updated_at=clock_timestamp() "
      <> "WHERE aa_rate_windows.request_count < ?::integer RETURNING 1)"
    cte idx _ =
      "b" <> show idx <> " AS (INSERT INTO aa_rate_windows (scope,client_key,account_key,window_start,request_count) "
      <> "SELECT ?::text,?::text,?::text,date_trunc('minute',clock_timestamp()),1 "
      <> "WHERE EXISTS (SELECT 1 FROM b" <> show (idx - 1) <> ") "
      <> "ON CONFLICT (scope,client_key,account_key,window_start) DO UPDATE SET "
      <> "request_count=aa_rate_windows.request_count+1,updated_at=clock_timestamp() "
      <> "WHERE aa_rate_windows.request_count < ?::integer RETURNING 1)"
    sequential [] = pure True
    sequential ((scope, clientKey, accountKey, requestLimit) : rest) = do
      ok <- consumeAaRateLimit conn scope clientKey accountKey requestLimit
      if ok then sequential rest else pure False

-- | Bound the durable rate-limit table without weakening any active window.
-- Reconciliation calls this only after a complete dual-provider cycle.
pruneAaRateWindows :: Connection -> IO Int64
pruneAaRateWindows conn =
  execute_ conn
    "DELETE FROM aa_rate_windows \
    \WHERE window_start < clock_timestamp()-INTERVAL '48 hours'"
