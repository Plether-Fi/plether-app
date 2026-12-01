{-# LANGUAGE LambdaCase #-}

module Plether.Perps.HistoryIndexerSpec (spec) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base16 as B16
import Data.Aeson (Value (..), object, (.=), eitherDecodeFileStrict', toJSON)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import Data.Foldable (toList)
import Data.Word (Word8)
import Plether.Indexer.Contracts (keccak256Text)
import Plether.Perps.HistoryIndexer
  ( BlockInfo (..)
  , PerpsAddresses (..)
  , IndexerIterationOutcome (..)
  , ParsedPerpsLog (..)
  , RpcLog (..)
  , TradeCosts (..)
  , applyPerpsAddressEnvironment
  , canCertifyIndexedRange
  , decodeSettlementReceipt
  , decodeCloseTradeCosts
  , decodeOpenTradeCosts
  , decodeReplayTradeCosts
  , defaultPerpsAddresses
  , isMarketVolumeActivity
  , indexerIterationDelayMicros
  , orderFailReasonName
  , parsePerpsLog
  , parseAssetTransfer
  , perpsContractAddressesFor
  , terminalStatus
  , transferTopic
  , validateIndexedBoundary
  , validateReplayBounds
  , validateReplayLogScope
  , parseReplayLogEntry
  , parseReplayBlockInfo
  , parseReplayBlockNumber
  , parseReplayTransactionInfo
  , replayPreviewCallData
  , validateReplayStateUnchanged
  , validateRpcLogBlockHash
  )
import Plether.Perps.IndexerOptions (ReplayOptions (..))
import Test.Hspec

spec :: Spec
spec = do
  describe "settlement receipt enrichment" $ do
    it "verifies current waived-charge amounts without attributing unbound treasury credits" $ do
      receipt <- fixtureReceipt "waiver"
      let result = decodeFixtureReceipt receipt
      case result of
        Right (identities, [(_, kind, _, oid, Object payload)]) -> do
          map (\(oid', _, _) -> oid') identities `shouldBe` [1551]
          map (\(_, _, economics) -> textField "commitmentCarryAssets" economics) identities
            `shouldBe` [Just "0"]
          oid `shouldBe` 1551
          kind `shouldBe` "ActionChargeSettled"
          KeyMap.lookup "waivedAssets" payload `shouldBe` Just (String "882780318")
          KeyMap.lookup "protocolFeeCollectedAssets" payload `shouldBe` Nothing
        other -> expectationFailure $ show other
    it "verifies the gross rebate was reduced before payment" $ do
      receipt <- fixtureReceipt "rebate"
      case decodeFixtureReceipt receipt of
        Right (_, [(_, kind, _, _, Object payload)]) -> do
          kind `shouldBe` "ActionRebateSettled"
          KeyMap.lookup "recoveredAssets" payload `shouldBe` Just (String "889031888")
          KeyMap.lookup "waivedAssets" payload `shouldBe` Just (String "0")
        other -> expectationFailure $ show other
    it "rejects a receipt from a different canonical block" $ do
      receipt <- fixtureReceipt "waiver"
      decodeSettlementReceipt fixtureAddresses (receiptText "transactionHash" receipt) 309072000
        ("0x" <> Text.replicate 64 "0") receipt `shouldSatisfy` isLeftResult
    it "rejects malformed settlement logs and duplicate log identities" $ do
      receipt <- fixtureReceipt "waiver"
      let mapLogs f (Object r) = Object $ adjustKey (\case Array logs -> Array $ fmap f logs; v -> v) "logs" r
          mapLogs _ v = v
          corrupt (Object e) | KeyMap.lookup "address" e == Just (String $ paCfdEngineSettlementSidecar fixtureAddresses) =
            Object $ KeyMap.insert "data" (String "0x00") e
          corrupt v = v
          duplicate (Object e) = Object $ KeyMap.insert "logIndex" (String "0x1") e
          duplicate v = v
      decodeFixtureReceipt (mapLogs corrupt receipt) `shouldSatisfy` isLeftResult
      decodeFixtureReceipt (mapLogs duplicate receipt) `shouldSatisfy` isLeftResult
    it "does not attribute an event belonging to a different account" $ do
      receipt <- fixtureReceipt "waiver"
      let corrupt (Object r) = Object $ adjustKey (\case
            Array logs -> Array $ fmap (\case
              Object e | KeyMap.lookup "address" e == Just (String $ paCfdEngineSettlementSidecar fixtureAddresses) ->
                Object $ adjustKey (\case
                  Array topics -> toJSON $ zipWith (\i value -> if i == (1 :: Int) then String ("0x" <> Text.replicate 64 "0") else value) [0..] (toList topics)
                  value -> value) "topics" e
              value -> value) logs
            value -> value) "logs" r
          corrupt value = value
      decodeFixtureReceipt (corrupt receipt) `shouldSatisfy` isLeftResult

  describe "indexer iteration pacing" $ do
    it "waits for the configured interval after processed and caught-up polls" $ do
      indexerIterationDelayMicros 12_000_000 IndexerProcessed `shouldBe` 12_000_000
      indexerIterationDelayMicros 12_000_000 IndexerCaughtUp `shouldBe` 12_000_000

    it "preserves the doubled failure backoff" $
      indexerIterationDelayMicros 12_000_000 IndexerFailed `shouldBe` 24_000_000

  describe "effective worker contract addresses" $ do
    it "preserves the configured LifecycleBook when no worker override is present" $
      paOrderLifecycleBook (applyPerpsAddressEnvironment defaultPerpsAddresses [])
        `shouldBe` paOrderLifecycleBook defaultPerpsAddresses

    it "applies an explicit LifecycleBook worker override" $ do
      let lifecycleBook = "0x0000000000000000000000000000000000000001"
      paOrderLifecycleBook
        (applyPerpsAddressEnvironment defaultPerpsAddresses [("PERPS_ORDER_LIFECYCLE_BOOK", lifecycleBook)])
        `shouldBe` Just (Text.pack lifecycleBook)

    it "includes the LifecycleBook in the indexed contract allowlist" $
      perpsContractAddressesFor defaultPerpsAddresses
        `shouldContain` maybe [] pure (paOrderLifecycleBook defaultPerpsAddresses)

  describe "bounded replay invariants" $ do
    let replay =
          ReplayOptions
            { roFromBlock = 1_100
            , roToBlock = 1_199
            , roStatementTimeoutMs = 30_000
            , roLockTimeoutMs = 5_000
            , roMaxRuntimeSeconds = 300
            }

    it "accepts only an exact range inside start, safe head, and cursor" $
      validateReplayBounds 1_000 1_300 1_250 replay `shouldBe` Right ()

    it "rejects a range below start, above safe head, or above the cursor" $ do
      validateReplayBounds 1_101 1_300 1_250 replay
        `shouldBe` Left "Replay range begins below the configured indexer start block"
      validateReplayBounds 1_000 1_198 1_250 replay
        `shouldBe` Left "Replay range extends above the current confirmed safe head"
      validateReplayBounds 1_000 1_300 1_198 replay
        `shouldBe` Left "Replay range extends above the persisted canonical cursor"

    it "requires cursor, coverage, history, and semantic rollup identity" $ do
      validateReplayStateUnchanged
        (1 :: Int) 1 [Just (2 :: Int)] [Just 2] ("history" :: String) "history" [3 :: Int] [3]
        `shouldBe` Right ()
      validateReplayStateUnchanged
        (1 :: Int) 1 [Just (2 :: Int)] [Just 2] ("before" :: String) "after" [3 :: Int] [3]
        `shouldBe` Left "Bounded replay was not an idempotent canonical-history ingestion"
      validateReplayStateUnchanged
        (1 :: Int) 1 [Just (2 :: Int)] [Just 2] ("history" :: String) "history" [3 :: Int] [4]
        `shouldBe` Left "Bounded replay was not an idempotent market-volume ingestion"

    it "rejects logs outside the exact replay range or address allowlist" $ do
      let scopedLog =
            (mkLog orderExecutedTopic [word 42] (word 101250000))
              { rlBlockNumber = 1_150
              , rlAddress = testAccount
              }
      validateReplayLogScope 1_100 1_199 [testAccount] scopedLog `shouldBe` Right ()
      validateReplayLogScope 1_151 1_199 [testAccount] scopedLog
        `shouldBe` Left "RPC returned a Perps replay log outside the exact requested range"
      validateReplayLogScope 1_100 1_199 ["0x0000000000000000000000000000000000000001"] scopedLog
        `shouldBe` Left "RPC returned a Perps replay log outside the configured address allowlist"

    it "strictly rejects malformed replay log array entries" $ do
      parseReplayLogEntry validReplayLogJson `shouldSatisfy` isRight
      parseReplayLogEntry (object [])
        `shouldBe` Left "Transaction response is missing string field address"
      parseReplayLogEntry (String "not-an-object")
        `shouldBe` Left "Replay log entry must be a JSON object"
      parseReplayLogEntry (replaceField "blockNumber" "0x01" validReplayLogJson)
        `shouldBe` Left "Replay log field is not a canonical hex quantity: blockNumber"
      parseReplayLogEntry (replaceField "data" "0x0" validReplayLogJson)
        `shouldBe` Left "Replay log field is not canonical hex bytes: data"
      parseReplayLogEntry (replaceField "blockHash" "0xdead" validReplayLogJson)
        `shouldBe` Left "Replay log transaction/block hash is not a canonical 32-byte hash"

    it "strictly decodes replay head and block responses" $ do
      parseReplayBlockNumber (String "0x2a") `shouldBe` Right 42
      parseReplayBlockNumber (String "0x02a")
        `shouldBe` Left "Replay block number is not a canonical hex quantity"
      parseReplayBlockInfo 42 validReplayBlockJson
        `shouldBe` Right (BlockInfo 42 canonicalHash 1_700_000_000)
      parseReplayBlockInfo 41 validReplayBlockJson
        `shouldBe` Left "Replay block response number does not match the requested block"
      parseReplayBlockInfo 42 (replaceField "hash" "0xdead" validReplayBlockJson)
        `shouldBe` Left "Replay block hash is not a canonical 32-byte hash"
      parseReplayBlockInfo 42 (object ["number" .= ("0x2a" :: Text), "hash" .= canonicalHash])
        `shouldBe` Left "Transaction response is missing string field timestamp"
      parseReplayBlockInfo 42 (replaceField "timestamp" "1700000000" validReplayBlockJson)
        `shouldBe` Left "Replay block timestamp is not a canonical hex quantity"

    it "strictly decodes canonical replay transactions" $ do
      parseReplayTransactionInfo validReplayTransactionJson `shouldSatisfy` isRight
      parseReplayTransactionInfo (replaceField "from" "0xdead" validReplayTransactionJson)
        `shouldBe` Left "Replay transaction sender/target is not a canonical 20-byte address"
      parseReplayTransactionInfo (replaceField "blockHash" "0xdead" validReplayTransactionJson)
        `shouldBe` Left "Replay transaction hash/block hash is not a canonical 32-byte hash"
      parseReplayTransactionInfo (replaceField "input" "0x0" validReplayTransactionJson)
        `shouldBe` Left "Replay log field is not canonical hex bytes: transaction input"

    it "requires exact replay trade-cost preview result lengths" $ do
      decodeReplayTradeCosts "Open" (BS.replicate (24 * 32) 0)
        `shouldBe` Right (TradeCosts 0 0)
      decodeReplayTradeCosts "Open" (BS.replicate (10 * 32) 0)
        `shouldBe` Left "Replay open preview result must contain exactly 24 ABI words"
      decodeReplayTradeCosts "Close" (BS.replicate (26 * 32) 0)
        `shouldBe` Right (TradeCosts 0 0)
      decodeReplayTradeCosts "Close" (BS.replicate (8 * 32) 0)
        `shouldBe` Left "Replay close preview result must contain exactly 26 ABI words"

    it "encodes the exact five Open preview arguments in canonical positions" $ do
      let parsed =
            ParsedPositionActivity
              "Open" testAccount 1 (Just 101) (Just 202) (Just 303) Nothing (object [])
      case replayPreviewCallData parsed of
        Nothing -> expectationFailure "expected Open preview calldata"
        Just encoded -> do
          BS.length encoded `shouldBe` 4 + 5 * 32
          BS.drop 4 encoded
            `shouldBe` BS.concat
              [ addressWord testAccount
              , word 1
              , word 202
              , word 303
              , word 101
              ]

  describe "canCertifyIndexedRange" $ do
    it "allows the configured first range and the exact range after a cursor" $ do
      canCertifyIndexedRange 1_000 0 1_000 1_099 `shouldBe` True
      canCertifyIndexedRange 1_000 1_099 1_100 1_199 `shouldBe` True

    it "does not certify a disjoint future backfill" $
      canCertifyIndexedRange 1_000 1_099 1_200 1_299 `shouldBe` False

    it "does not certify historical or overlapping replays" $ do
      canCertifyIndexedRange 1_000 1_299 1_000 1_099 `shouldBe` False
      canCertifyIndexedRange 1_000 1_099 1_050 1_199 `shouldBe` False

    it "rejects an empty or reversed range" $
      canCertifyIndexedRange 1_000 1_099 1_100 1_099 `shouldBe` False

  describe "validateIndexedBoundary" $ do
    let boundary =
          BlockInfo
            { biNumber = 1_099
            , biHash = "0xABCDEF"
            , biTimestamp = 1_785_437_841
            }

    it "accepts the persisted boundary block and normalized hash" $
      validateIndexedBoundary 1_099 "abcdef" boundary `shouldBe` Right ()

    it "rejects a different boundary block" $
      validateIndexedBoundary 1_098 "0xabcdef" boundary
        `shouldBe` Left "Canonical cursor boundary block number changed before commit"

    it "rejects a provider or fork switch at the boundary" $
      validateIndexedBoundary 1_099 "0xdifferent" boundary
        `shouldBe` Left "Canonical cursor boundary block hash changed before commit"

  describe "validateRpcLogBlockHash" $ do
    let logEntry = mkLog orderExecutedTopic [word 42] (word 101250000)
        canonicalBlock =
          BlockInfo
            { biNumber = rlBlockNumber logEntry
            , biHash = "0xBLOCK"
            , biTimestamp = 1_785_437_841
            }

    it "accepts a log from the fetched canonical block" $
      validateRpcLogBlockHash logEntry canonicalBlock
        `shouldBe` Right ()

    it "rejects a provider-fork log before it can be persisted" $
      validateRpcLogBlockHash
        logEntry
        canonicalBlock {biHash = "0xdifferent"}
        `shouldBe` Left "RPC log block hash does not match canonical block metadata"

  describe "parsePerpsLog" $ do
    it "parses OrderCommitted" $ do
      parsePerpsLog (mkLog orderCommittedTopic [word 42, addressTopic] (word 1))
        `shouldSatisfy` \case
          Just (ParsedOrderCommitted 42 account 1 _) -> account == testAccount
          _ -> False

    it "parses OrderExecuted" $ do
      parsePerpsLog (mkLog orderExecutedTopic [word 42] (word 101250000))
        `shouldBeParsedAs` \case
          ParsedOrderExecuted 42 101250000 _ -> True
          _ -> False

    it "parses OrderFailed and classifies expired cleanup state" $ do
      parsePerpsLog (mkLog orderFailedTopic [word 42] (word 0))
        `shouldBeParsedAs` \case
          ParsedOrderFailed 42 0 "Expired" _ -> True
          _ -> False
      terminalStatus "Expired" `shouldBe` "Expired / Cleaned up"
      terminalStatus "EngineRevert" `shouldBe` "Failed"

    it "parses V3 intent identity and canonical finalization evidence" $ do
      let clientOrderId = BS.replicate 32 0x11
          clientOrderIdText = "0x" <> Text.replicate 32 "11"
          intentData = BS.concat
            [ if index == 3 then word 1
              else if index == 8 then word 1_700_000_300
              else word 0
            | index <- [0 :: Int .. 24]
            ]
          finalizedData = BS.concat
            [ if index == 0 then BS.replicate 32 0xaa
              else if index == 9 then word 3
              else if index == 10 then word 3
              else if index == 11 then word 2
              else if index == 14 then word 101_250_000
              else if index == 15 then word 101_200_000
              else if index == 17 then word 1_700_000_202
              else if index == 19 then word 200_000
              else if index == 25 then word 4
              else if index == 32 then word 70938
              else if index == 56 then word 70278
              else if index == 67 then word 1700000300
              else if index == 68 then word 60
              else if index == 69 then word 1700000200
              else if index == 70 then word 1700000260
              else word 0
            | index <- [0 :: Int .. 70]
            ]
      parsePerpsLog
        (mkLog intentRegisteredTopic [word 42, addressTopic, clientOrderId] intentData)
        `shouldBeParsedAs` \case
          ParsedIntentRegistered 42 account clientId 1 (Object fields) ->
            account == testAccount && clientId == clientOrderIdText
              && KeyMap.lookup "isClose" fields == Just (Bool False)
          _ -> False
      parsePerpsLog
        (mkLog orderFinalizedTopic [word 42, addressTopic, clientOrderId] finalizedData)
        `shouldBeParsedAs` \case
          ParsedOrderFinalized 42 account clientId receiptHash "Failed" "Slippage" "FAD" (Just "Action charge") 101_250_000 (Just 101_200_000) (Just 1_700_000_202) economics payload ->
            account == testAccount
              && clientId == clientOrderIdText
              && receiptHash == "0x" <> Text.replicate 32 "aa"
              && textField "executionBountyAssets" economics == Just "200000"
              && textField "carryAssets" economics == Just "70938"
              && textField "commitmentCarryAssets" economics == Just "70278"
              && textField "executionBountyAssets" payload == Just "200000"
              && textField "submitBy" payload == Just "1700000300"
              && textField "commitTimestamp" payload == Just "1700000200"
              && textField "executionDeadline" payload == Just "1700000260"
          _ -> False

    it "parses position lifecycle activity" $ do
      parsePerpsLog (mkLog positionOpenedTopic [addressTopic] (words32 [0, 1_000, 101_000_000, 200_000_000]))
        `shouldBeParsedAs` \case
          ParsedPositionActivity "Open" account 0 (Just 101_000_000) (Just 1_000) (Just 200_000_000) Nothing _ ->
            account == testAccount
          _ -> False

      parsePerpsLog (mkLog positionClosedTopic [addressTopic] (words32 [1, 500, 99_000_000] <> signedWord (-75_000_000)))
        `shouldBeParsedAs` \case
          ParsedPositionActivity "Close" account 1 (Just 99_000_000) (Just 500) Nothing (Just (-75_000_000)) _ ->
            account == testAccount
          _ -> False

      parsePerpsLog (mkLog positionLiquidatedTopic [addressTopic] (words32 [1, 500, 99_000_000, 200_000]))
        `shouldBeParsedAs` \case
          ParsedPositionActivity "Liquidated" account 1 (Just 99_000_000) (Just 500) (Just 200_000) Nothing _ ->
            account == testAccount
          _ -> False

    it "parses margin account activity" $ do
      parsePerpsLog (mkLog marginAddedTopic [addressTopic] (word 5_000_000))
        `shouldBeParsedAs` \case
          ParsedMarginActivity "Add margin" account 5_000_000 _ -> account == testAccount
          _ -> False

      parsePerpsLog ((mkLog depositTopic [addressTopic, otherAddressTopic] (word 100_000_000)) {rlAddress = marginClearinghouse})
        `shouldBeParsedAs` \case
          ParsedMarginActivity "Deposit" account 100_000_000 payload ->
            account == testAccount
              && payload
                == object
                  [ "account" .= testAccount
                  , "asset" .= testAsset
                  , "contractAddress" .= testEmitter
                  , "amountAssets" .= ("100000000" :: Text)
                  ]
          _ -> False

      parsePerpsLog ((mkLog withdrawTopic [addressTopic, otherAddressTopic] (word 25_000_000)) {rlAddress = marginClearinghouse})
        `shouldBeParsedAs` \case
          ParsedMarginActivity "Withdraw" account 25_000_000 _ -> account == testAccount
          _ -> False

    it "parses only the exact canonical ERC-20 Transfer ABI" $ do
      let valid = mkLog transferTopic [word 0, addressTopic] (word 100_000_000)
      parseAssetTransfer valid
        `shouldBeParsedAs` \case
          ParsedAssetTransfer fromAddress toAddress 100_000_000 _ ->
            fromAddress == "0x0000000000000000000000000000000000000000"
              && toAddress == testAccount
          _ -> False
      parseAssetTransfer valid {rlTopics = rlTopics valid <> [word 1]} `shouldBe` Nothing
      parseAssetTransfer valid {rlTopics = [transferTopic, BS.tail (word 0), addressTopic]} `shouldBe` Nothing
      parseAssetTransfer valid {rlData = BS.take 31 $ rlData valid} `shouldBe` Nothing
      parseAssetTransfer valid {rlData = rlData valid <> BS.singleton 0} `shouldBe` Nothing

  describe "orderFailReasonName" $ do
    it "matches deployed OrderFailReason ordinals" $ do
      map orderFailReasonName [0 .. 5]
        `shouldBe` ["Expired", "CloseOnly", "SlippageExceeded", "EnginePanic", "AccountLiquidated", "EngineRevert"]

  describe "isMarketVolumeActivity" $ do
    let payload = object []
        position kind price size =
          ParsedPositionActivity kind testAccount 0 price size Nothing Nothing payload

    it "accepts only canonical notional-bearing lifecycle events" $ do
      isMarketVolumeActivity (position "Open" (Just 101_000_000) (Just 1_000)) `shouldBe` True
      isMarketVolumeActivity (position "Close" (Just 99_000_000) (Just 500)) `shouldBe` True
      isMarketVolumeActivity (position "Liquidated" (Just 98_000_000) (Just 250)) `shouldBe` True

    it "rejects incomplete and non-volume activity" $ do
      isMarketVolumeActivity (position "Open" Nothing (Just 1_000)) `shouldBe` False
      isMarketVolumeActivity (position "Close" (Just 99_000_000) Nothing) `shouldBe` False
      isMarketVolumeActivity (position "Unknown" (Just 99_000_000) (Just 500)) `shouldBe` False
      isMarketVolumeActivity (ParsedMarginActivity "Deposit" testAccount 100 payload) `shouldBe` False

  describe "trade cost previews" $ do
    it "recovers an open fee from trade cost even when the preview is otherwise invalid" $ do
      let vpi = -3_916_326_394
          executionFee = 1_540_032_807
          preview = words32 [0, 5, 2, 96_915_422, 3_972_620_599_900_312_417_020_777, 3_850_082_018_852, 137_483_749_999]
            <> signedWord vpi
            <> word 0
            <> signedWord (vpi + executionFee)
      decodeOpenTradeCosts preview
        `shouldBe` Right (TradeCosts executionFee vpi)

    it "decodes signed close VPI and execution fee" $ do
      let vpi = -4_487_207_153
          executionFee = 1_748_645_480
          preview =
            words32 [1, 0, 96_866_388, 4_513_034_696_886_011_329_166_042, 3_424_490_727]
              <> signedWord vpi
              <> word 0
              <> word executionFee
      decodeCloseTradeCosts preview
        `shouldBe` Right (TradeCosts executionFee vpi)

validReplayLogJson :: Value
validReplayLogJson =
  object
    [ "address" .= testAccount
    , "topics" .= [canonicalHash, canonicalHash]
    , "data" .= ("0x" <> Text.replicate 64 "0")
    , "transactionHash" .= canonicalHash
    , "blockNumber" .= ("0x2a" :: Text)
    , "blockHash" .= canonicalHash
    , "transactionIndex" .= ("0x1" :: Text)
    , "logIndex" .= ("0x0" :: Text)
    ]

validReplayBlockJson :: Value
validReplayBlockJson =
  object
    [ "number" .= ("0x2a" :: Text)
    , "hash" .= canonicalHash
    , "timestamp" .= ("0x6553f100" :: Text)
    ]

validReplayTransactionJson :: Value
validReplayTransactionJson =
  object
    [ "hash" .= canonicalHash
    , "from" .= testAccount
    , "to" .= testAccount
    , "blockHash" .= canonicalHash
    , "input" .= ("0x" :: Text)
    ]

canonicalHash :: Text
canonicalHash = "0x" <> Text.replicate 64 "a"

replaceField :: Text -> Text -> Value -> Value
replaceField name value = \case
  Object fields -> Object $ KeyMap.insert (Key.fromText name) (String value) fields
  other -> other

textField :: Text -> Value -> Maybe Text
textField name = \case
  Object fields -> case KeyMap.lookup (Key.fromText name) fields of
    Just (String value) -> Just value
    _ -> Nothing
  _ -> Nothing

isRight :: Either a b -> Bool
isRight = \case
  Right _ -> True
  Left _ -> False

addressWord :: Text -> ByteString
addressWord value =
  BS.replicate 12 0 <> addressBytes
 where
  addressBytes =
    case B16.decode $ TextEncoding.encodeUtf8 $ Text.drop 2 value of
      Right bytes -> bytes
      Left _ -> ""

shouldBeParsedAs :: Maybe ParsedPerpsLog -> (ParsedPerpsLog -> Bool) -> Expectation
shouldBeParsedAs parsed predicate =
  case parsed of
    Just event | predicate event -> pure ()
    _ -> expectationFailure $ "unexpected parsed event: " <> show parsed

mkLog :: ByteString -> [ByteString] -> ByteString -> RpcLog
mkLog topic indexedTopics eventData =
  RpcLog
    { rlAddress = "0x9b9ddc783780a14e4930dbbcd94d6356a82725e8"
    , rlTopics = topic : indexedTopics
    , rlData = eventData
    , rlTxHash = "0xabc"
    , rlBlockNumber = 123
    , rlBlockHash = "0xblock"
    , rlTxIndex = 1
    , rlLogIndex = 2
    }

word :: Integer -> ByteString
word n = BS.pack $ replicate (32 - length bytes) 0 <> bytes
  where
    bytes = toBytes n

signedWord :: Integer -> ByteString
signedWord n
  | n >= 0 = word n
  | otherwise = word (2 ^ (256 :: Int) + n)

words32 :: [Integer] -> ByteString
words32 = BS.concat . map word

toBytes :: Integer -> [Word8]
toBytes 0 = []
toBytes n = reverse $ go n
  where
    go 0 = []
    go value = fromInteger (value `mod` 256) : go (value `div` 256)

addressTopic :: ByteString
addressTopic = word 0x5a71a4094ec81165ada48aa4c27da48ec27e0d6b

otherAddressTopic :: ByteString
otherAddressTopic = word 0x55e007d79906572ccca8e75b1beb302787348d6e

testAccount :: Text
testAccount = "0x5a71a4094ec81165ada48aa4c27da48ec27e0d6b"

testAsset :: Text
testAsset = "0x55e007d79906572ccca8e75b1beb302787348d6e"

testEmitter :: Text
testEmitter = "0x731bb0939ce531728459394a277b28cbff8df049"

marginClearinghouse :: Text
marginClearinghouse = "0x731bb0939CE531728459394A277B28Cbff8df049"

orderCommittedTopic :: ByteString
orderCommittedTopic = keccak256Text "OrderCommitted(uint64,address,uint8)"

orderExecutedTopic :: ByteString
orderExecutedTopic = keccak256Text "OrderExecuted(uint64,uint256)"

orderFailedTopic :: ByteString
orderFailedTopic = keccak256Text "OrderFailed(uint64,uint8)"

intentRegisteredTopic :: ByteString
intentRegisteredTopic = keccak256Text
  "IntentRegistered(uint64,address,bytes32,bytes32,uint256,(bytes32,uint8,uint256,uint256,uint256,bool,(uint64,uint32,uint8,bytes32,uint256,uint256,uint256,uint256,uint256,uint256,uint256,uint256,uint32)),(uint64,uint32,uint64,uint64))"

orderFinalizedTopic :: ByteString
orderFinalizedTopic = either error id $ B16.decode "bc222cbec31354fa718658f6ac96c4f666d34aaf42c0ba8b824d285081930b9f"

positionOpenedTopic :: ByteString
positionOpenedTopic = keccak256Text "PositionOpened(address,uint8,uint256,uint256,uint256)"

positionClosedTopic :: ByteString
positionClosedTopic = keccak256Text "PositionClosed(address,uint8,uint256,uint256,int256)"

positionLiquidatedTopic :: ByteString
positionLiquidatedTopic = keccak256Text "PositionLiquidated(address,uint8,uint256,uint256,uint256)"

marginAddedTopic :: ByteString
marginAddedTopic = keccak256Text "MarginAdded(address,uint256)"

depositTopic :: ByteString
depositTopic = keccak256Text "Deposit(address,address,uint256)"

withdrawTopic :: ByteString
withdrawTopic = keccak256Text "Withdraw(address,address,uint256)"

-- Test-only identities; never used as release pins or runtime defaults.
fixtureAddresses :: PerpsAddresses
fixtureAddresses = defaultPerpsAddresses
  { paSettlementToken = "0x1111111111111111111111111111111111111111"
  , paOrderRouter = "0x2222222222222222222222222222222222222222"
  , paCfdEngine = "0x3333333333333333333333333333333333333333"
  , paCfdEngineSettlementSidecar = "0x4444444444444444444444444444444444444444"
  , paMarginClearinghouse = "0x5555555555555555555555555555555555555555"
  , paOrderLifecycleBook = Just "0x6666666666666666666666666666666666666666"
  }

fixtureReceipt :: String -> IO Value
fixtureReceipt name = do
  decoded <- eitherDecodeFileStrict' ("test/fixtures/token-neutral-close-" <> name <> ".json")
  case decoded of
    Right (Object fixture) | Just receipt <- KeyMap.lookup "receipt" fixture -> pure receipt
    other -> fail $ "Invalid receipt fixture: " <> show other

receiptText :: Key.Key -> Value -> Text
receiptText key (Object value) = case KeyMap.lookup key value of
  Just (String text) -> text
  _ -> ""
receiptText _ _ = ""

decodeFixtureReceipt :: Value -> Either Text ([(Integer, Text, Value)], [(RpcLog, Text, Text, Integer, Value)])
decodeFixtureReceipt receipt = decodeSettlementReceipt fixtureAddresses
  (receiptText "transactionHash" receipt)
  (if receiptText "transactionHash" receipt == "0xa583ee512122717defccf27f420f17ac10e1e887777132b67f31d5edbaac8bbd" then 309072000 else 309002622)
  (receiptText "blockHash" receipt) receipt

isLeftResult :: Either a b -> Bool
isLeftResult (Left _) = True
isLeftResult _ = False

adjustKey :: (Value -> Value) -> Key.Key -> KeyMap.KeyMap Value -> KeyMap.KeyMap Value
adjustKey f key value = case KeyMap.lookup key value of
  Just old -> KeyMap.insert key (f old) value
  Nothing -> value
