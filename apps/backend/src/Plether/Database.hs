module Plether.Database
  ( DbPool
  , dbPoolMaxConnections
  , chartDbMaxConnections
  , backgroundDbPoolMaxConnections
  , newDbPool
  , newDbPoolWithMaxConnections
  , destroyDbPool
  , dbPoolObservation
  , withDb
  , withChartDb
  , ChartDbBusy (..)
  , withDbAdvisoryLock
  ) where

import Control.Exception (Exception, bracket_, bracketOnError, throwIO)
import Control.Monad (unless, void)
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.Pool (Pool, newPool, defaultPoolConfig, withResource, destroyAllResources)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.ByteString.Char8 as BS
import Database.PostgreSQL.Simple (Connection, Only (..), close, connectPostgreSQL, query)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Stack (HasCallStack, callStack, getCallStack, SrcLoc (..), withFrozenCallStack)
import Plether.Database.Observation (Observation, newObservation, observeResource)

data DbPool = DbPool
  { dbConnections :: Pool (Connection, Int)
  , dbPoolObservation :: Observation
  , chartLimit :: !Int
  , chartInFlight :: !(IORef Int)
  }

destroyDbPool :: DbPool -> IO ()
destroyDbPool = destroyAllResources . dbConnections

dbPoolMaxConnections :: Int
dbPoolMaxConnections = 16

-- Chart reads share the foreground pool. Other requests may use all 16 slots.
chartDbMaxConnections :: Int
chartDbMaxConnections = 4

backgroundDbPoolMaxConnections :: Int
backgroundDbPoolMaxConnections = 4

newDbPool :: Text -> IO DbPool
newDbPool = newDbPoolWithMaxConnections dbPoolMaxConnections

newDbPoolWithMaxConnections :: Int -> Text -> IO DbPool
newDbPoolWithMaxConnections maxConnections connStr =
  DbPool <$> newPool poolConfig <*> newObservation getMonotonicTimeNSec
    <*> pure (min chartDbMaxConnections (capacity - 1)) <*> newIORef 0
  where
    capacity = max 1 maxConnections
    connect = bracketOnError
      (connectPostgreSQL $ BS.pack $ T.unpack connStr)
      close
      $ \conn -> do
        rows <- query conn "SELECT pg_backend_pid()" () :: IO [Only Int]
        case rows of
          [Only pid] -> pure (conn, pid)
          _ -> fail "Database backend PID unavailable"
    poolConfig = defaultPoolConfig
      connect
      (close . fst)
      60.0                      -- idle timeout (seconds)
      capacity                  -- max connections

withDb :: HasCallStack => DbPool -> (Connection -> IO a) -> IO a
withDb pool action =
  observeResource (dbPoolObservation pool) source (withResource $ dbConnections pool) snd (action . fst)
  where
    -- Compiler-supplied location only, never a caller-controlled request label.
    source = case getCallStack callStack of
      (_, location) : _ -> T.pack (srcLocModule location <> ":" <> show (srcLocStartLine location))
      [] -> "unknown"

data ChartDbBusy = ChartDbBusy Int
  deriving stock (Show, Eq)
  deriving anyclass (Exception)

-- Acquire before joining the pool queue, including for asynchronous cache
-- refreshes. Release only after withDb returns or discards the connection.
withChartDb :: HasCallStack => DbPool -> (Connection -> IO a) -> IO a
withChartDb pool action =
  bracket_ acquire release $ withFrozenCallStack $ withDb pool action
  where
    acquire = do
      admitted <- atomicModifyIORef' (chartInFlight pool) $ \n ->
        if n < chartLimit pool then (n + 1, True) else (n, False)
      unless admitted $ throwIO $ ChartDbBusy (chartLimit pool)
    release = atomicModifyIORef' (chartInFlight pool) $ \n -> (n - 1, ())

withDbAdvisoryLock :: Connection -> Integer -> IO a -> IO a
withDbAdvisoryLock conn lockId =
  bracket_
    (void (query conn "SELECT 1::BIGINT FROM pg_advisory_lock(?)" (Only lockId) :: IO [Only Integer]))
    (void (query conn "SELECT pg_advisory_unlock(?)" (Only lockId) :: IO [Only Bool]))
