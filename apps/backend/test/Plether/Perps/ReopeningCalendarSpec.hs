module Plether.Perps.ReopeningCalendarSpec (spec) where

import Control.Monad (forM_)
import Data.Aeson (Value (..), decode, encode, object, (.=))
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base16 as B16
import Data.Foldable (toList)
import Data.Either (isLeft)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8)
import Network.HTTP.Types (status200)
import Network.Wai (Application, responseLBS, strictRequestBody)
import Network.Wai.Handler.Warp (testWithApplication)
import Plether.Ethereum.Abi (encodeUint256)
import Plether.Ethereum.Client (newClient)
import Plether.Ethereum.Multicall (multicallAddress)
import Plether.Perps.MarketCalendar (MarketClosure (..))
import Plether.Perps.ReopeningCalendar (fetchReopeningCalendar, resolveReopening)
import Plether.Utils.Hex (intToHex)
import Test.Hspec

spec :: Spec
spec = describe "fetchReopeningCalendar" $ do
  it "reads both indexed entries at the same block and returns chronological intervals" $
    fetch live `shouldReturn` Right [MarketClosure 100 200, MarketClosure 200 300]
  it "accepts a verified empty calendar" $
    fetch live {fields = [[0], [now], [0]]} `shouldReturn` Right []
  describe "shared FX holidays" $ do
    let christmas = MarketClosure 1798149600 1798236000
        sunday = 1798408800
        anchor = 1798178580
        plan chainId calendar = resolveReopening chainId calendar anchor (sunday + 60)
        unexpected = fail "unexpected secondary calendar request"
    it "checks a missing Sepolia holiday against the production schedule" $
      plan 421614 [] (pure $ Right [christmas]) `shouldReturn` Right (anchor, sunday)
    it "rejects a failed or empty holiday read" $ do
      plan 421614 [] (pure $ Left "missing") `shouldReturn` Left "missing"
      plan 421614 [] (pure $ Right []) >>= (`shouldSatisfy` isLeft)
    it "never overrides a populated calendar or a mainnet decision" $ do
      plan 42161 [] unexpected >>= (`shouldSatisfy` isLeft)
      plan 421614 [MarketClosure 100 200] unexpected >>= (`shouldSatisfy` isLeft)
      plan 42161 [christmas] unexpected `shouldReturn` Right (anchor, sunday)
    it "needs no other network for a regular Sepolia weekend" $
      resolveReopening 421614 [] 1798236000 (sunday + 60) unexpected
        `shouldReturn` Right (1798236000, sunday)
  it "rejects a different chain, stale or future block, and changed canonical hash" $ do
    fetch live {chain = "0x66eee"} `shouldReturn` Left "unexpected_chain"
    forM_ [now - 16, now + 6] $ \t ->
      fetch live {blockTime = t} `shouldReturn` Left "invalid_calendar_head"
    fetch live {changed = True} `shouldReturn` Left "calendar_head_changed"
  it "requires a valid live mark, no newer than the block" $ do
    forM_ [0, now - 61, now + 1] $ \t ->
      fetch live {fields = [[2], [t], [0]]} `shouldReturn` Left "invalid_live_mark"
    forM_ [1, 2] $ \flag ->
      fetch live {fields = [[2], [now], [flag]]} `shouldReturn` Left "oracle_not_live"
  it "also checks the calendar when the engine reports live" $
    fetch live {rows = [[1, 2], [now - 30, now + 120]]} `shouldReturn` Left "calendar_frozen"
  it "rejects oversized, truncated and malformed results instead of dropping entries" $ do
    fetch live {fields = [[33], [now], [0]]} `shouldReturn` Left "calendar_count_exceeded"
    fetch live {fields = [[2, 0], [now], [0]]} `shouldReturn` Left "malformed_calendar_header"
    fetch live {rows = [[1, 2]]} `shouldReturn` Left "incomplete_calendar_response"
    forM_ [[3], [3, 3], [5, 3], [3, 2 ^ (64 :: Int)], [3, 5, 6]] $ \entry ->
      fetch live {rows = [[1, 2], entry]} `shouldReturn` Left "malformed_market_closure"
    fetch live {rows = [[3, 7], [2, 4]]} `shouldReturn` Left "overlapping_closures"
  it "does not propagate provider error text" $
    fetch live {chain = "private_provider_diagnostic"} `shouldReturn` Left "calendar_rpc_failed"

now :: Integer
now = 1_798_459_200 -- Monday 2026-12-28 12:00 UTC

data Fixture = Fixture
  { chain :: Text
  , blockTime :: Integer
  , changed :: Bool
  , fields :: [[Integer]]
  , rows :: [[Integer]]
  }

live :: Fixture
live = Fixture "0xa4b1" now False [[2], [now - 10], [0]] [[200, 300], [100, 200]]

engine :: Text
engine = "0x" <> T.replicate 40 "a"

fetch :: Fixture -> IO (Either Text [MarketClosure])
fetch fixture = testWithApplication (pure $ application fixture) $ \port -> do
  client <- newClient $ "http://127.0.0.1:" <> T.pack (show port)
  fetchReopeningCalendar client 42161 engine now

application :: Fixture -> Application
application fixture request respond = do
  body <- strictRequestBody request
  let (requestId, result) = case decode body of
        Just (Object obj)
          | Just i <- KM.lookup "id" obj
          , Just (String method) <- KM.lookup "method" obj
          , Just (Array params) <- KM.lookup "params" obj -> (i, answer method (toList params))
        _ -> (Null, Null)
  respond $ responseLBS status200 [] $ encode $
    object ["jsonrpc" .= ("2.0" :: Text), "id" .= requestId, "result" .= result]
 where
  answer "eth_chainId" [] = String $ chain fixture
  answer "eth_getBlockByNumber" [String tag, Bool False] | tag `elem` ["latest", "0x2a"] =
    let digit = if tag == "0x2a" && changed fixture then "2" else "1"
    in object ["number" .= ("0x2a" :: Text), "hash" .= ("0x" <> T.replicate 64 digit),
               "timestamp" .= ("0x" <> intToHex (blockTime fixture))]
  answer "eth_call" [Object call, String "0x2a"]
    | KM.lookup "to" call == Just (String multicallAddress)
    , Just (String input) <- KM.lookup "data" call
    , T.drop 2 engine `T.isInfixOf` input =
        if all (\s -> s `T.isInfixOf` input) ["9067e04d", "39db295f", "64f48de3"]
          then aggregate $ fields fixture
          else if all (\i -> ("951834db" <> T.replicate 63 "0" <> i) `T.isInfixOf` input) ["0", "1"]
            then aggregate $ rows fixture
            else Null
  answer _ _ = Null

-- ABI encoding for aggregate3 results with word-aligned, successful responses.
aggregate :: [[Integer]] -> Value
aggregate values =
  let count = toInteger $ length values
      entry ws = foldMap encodeUint256 $ [1, 64, 32 * toInteger (length ws)] <> ws
      entries = map entry values
      offsets = take (length entries) $ scanl (+) (32 * count) (map (toInteger . BS.length) entries)
      encoded = foldMap encodeUint256 (32 : count : offsets) <> mconcat entries
  in String $ "0x" <> decodeUtf8 (B16.encode encoded)
