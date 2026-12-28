{-# LANGUAGE TemplateHaskell #-}

module Plether.Perps.ReopeningCalendar
  ( fetchReopeningCalendar, fetchFxHolidays, resolveReopening ) where

import Control.Monad (unless, when)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Bifunctor (first)
import qualified Data.ByteString as BS
import Data.List (sortOn)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import Plether.Ethereum.Abi (decodeUint256, encodeCall, encodeUint256, selector)
import Plether.Ethereum.Client (EthClient, RpcError, newClient, withoutRpcFallback)
import Plether.Ethereum.Multicall (Call (..), CallResult (..), multicallAtBlock)
import Plether.Ethereum.Rpc (RpcBlock (..), ethChainId, ethGetBlockByNumber, ethLatestBlock)
import Plether.Perps.MarketCalendar (MarketClosure (..), evaluateMarketStatus)
import Plether.Perps.ClosedPriceGap (planReopening)
import Plether.Perps.Manifest.Embed (mainnetCalendarEngine)
import Plether.Utils.Address (mkAddress, toHex, zeroAddress)
import System.Timeout (timeout)

-- Only a verified empty *testnet* calendar may need the production FX
-- holiday schedule. Never override an explicit local schedule, an RPC
-- failure, or a regular weekend. All price evidence stays chain-local.
resolveReopening
  :: Integer -> [MarketClosure] -> Integer -> Integer
  -> IO (Either Text [MarketClosure]) -> IO (Either Text (Integer, Integer))
resolveReopening chain closures anchor end holidays =
  case planReopening closures anchor end of
    Left _ | chain == 421614 && null closures -> do
      schedule <- holidays
      pure $ schedule >>= \windows -> planReopening windows anchor end
    result -> pure result

-- A separate public read-only client must never receive the testnet
-- gateway token or fall back to a paid provider.
fetchFxHolidays :: Integer -> IO (Either Text [MarketClosure])
fetchFxHolidays now = do
  client <- newClient "https://arb1.arbitrum.io/rpc"
  fetchReopeningCalendar client 42161 (T.pack $(mainnetCalendarEngine)) now

-- | Read the complete governance calendar from a live, unfrozen engine. The
-- caller must independently verify signed observations and the history gap.
fetchReopeningCalendar :: EthClient -> Integer -> Text -> Integer -> IO (Either Text [MarketClosure])
fetchReopeningCalendar ordinaryClient expectedChain engine now = do
  result <- timeout 5_000_000 $ runExceptT $ do
    started <- liftIO getMonotonicTimeNSec
    target <- case mkAddress engine of
      Just address | address /= zeroAddress -> pure $ toHex address
      _ -> throwError "invalid_engine_address"
    chain <- rpc $ ethChainId client
    unless (chain == expectedChain && chain `elem` [42161, 421614]) $ throwError "unexpected_chain"
    block <- rpc $ ethLatestBlock client
    let height = rpcBlockNumber block
        timestamp = rpcBlockTimestamp block
        readBatch inputs = do
          results <- rpc $ multicallAtBlock client (map (Call target False) inputs) height
          unless (length results == length inputs && all resultSuccess results) $
            throwError "incomplete_calendar_response"
          pure $ map resultData results
    unless (height > 0 && validTime timestamp && timestamp <= now + 5 && now - timestamp <= 15) $
      throwError "invalid_calendar_head"
    fields <- readBatch $ map selector ["marketClosureCount()", "lastMarkTime()", "isOracleFrozen()"]
    (count, mark) <- case fields of
      [n, m, frozen] | all ((== 32) . BS.length) fields -> do
        unless (decodeUint256 frozen == 0) $ throwError "oracle_not_live"
        pure (decodeUint256 n, decodeUint256 m)
      _ -> throwError "malformed_calendar_header"
    unless (validTime mark && mark <= timestamp && now - mark <= 60) $ throwError "invalid_live_mark"
    when (count > 32) $ throwError "calendar_count_exceeded"
    entries <- if count == 0 then pure [] else
      readBatch [encodeCall "marketClosures(uint256)" [encodeUint256 i] | i <- [0 .. count - 1]]
    closures <- sortOn mcStartTime <$> traverse decodeClosure entries
    when (or $ zipWith (\a b -> mcEndTime a > mcStartTime b) closures (drop 1 closures)) $
      throwError "overlapping_closures"
    verified <- rpc $ ethGetBlockByNumber client height
    unless (verified == block) $ throwError "calendar_head_changed"
    finished <- liftIO getMonotonicTimeNSec
    let observed = now + toInteger ((finished - started) `div` 1_000_000_000)
        frozenAt t = snd $ evaluateMarketStatus t closures 0
    when (observed - timestamp > 15 || observed - mark > 60) $ throwError "stale_calendar_snapshot"
    when (any frozenAt [mark, timestamp, observed]) $ throwError "calendar_frozen"
    pure closures
  pure $ fromMaybe (Left "calendar_timeout") result
 where
  client = withoutRpcFallback ordinaryClient
  -- Provider responses can contain credential-bearing URLs.
  rpc :: IO (Either RpcError a) -> ExceptT Text IO a
  rpc action = ExceptT $ first (const "calendar_rpc_failed") <$> action

validTime :: Integer -> Bool
validTime t = t > 0 && t <= toInteger (maxBound :: Word64)

decodeClosure :: BS.ByteString -> ExceptT Text IO MarketClosure
decodeClosure bytes = do
  let (a, b) = BS.splitAt 32 bytes
      start = decodeUint256 a
      end = decodeUint256 b
  unless (BS.length bytes == 64 && validTime start && validTime end && start < end) $
    throwError "malformed_market_closure"
  pure $ MarketClosure start end
