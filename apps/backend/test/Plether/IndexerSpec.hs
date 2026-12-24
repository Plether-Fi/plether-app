module Plether.IndexerSpec (spec) where

import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import Plether.Config (Addresses (..))
import Plether.Ethereum.Client (RpcError (..))
import Plether.Ethereum.LogRange (maxLogRangeBlocks)
import Plether.Indexer
  ( LogFilterQuery (..)
  , buildLogFilterQueries
  , effectiveMaxBatchSize
  , fetchAdaptiveLogBatch
  , nextAdaptiveBatchSize
  )
import Plether.Indexer.Contracts (morphoEventSignatures, protocolEventSignatures)
import Test.Hspec

sampleAddresses :: Addresses
sampleAddresses =
  Addresses
    { addrUsdc = "0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48"
    , addrDxyBear = "0xEDE56A22771c7fDA8b80Cc1A1fa2B54420cD4A5d"
    , addrDxyBull = "0xF20D4E93ee2F3948E4aE998F7C3A5Ec9E0aBD4c4"
    , addrSdxyBear = "0x4f7310E8bDa646A7DA4b8F1bBE83073380C5Dc53"
    , addrSdxyBull = "0x3B859C74d628dAe76C95fA3b2A9d1A50aB153E2D"
    , addrSyntheticSplitter = "0x81D7f6eE951f5272043de05E6EE25c58a440c2DF"
    , addrCurvePool = "0x2354579380cAd0518C6518e5Ee2A66d30d0149bE"
    , addrZapRouter = "0xb0f4041Bed9517A2b200DeBC65B302C3767A7929"
    , addrLeverageRouter = "0x72D0687ADeC9E16D188DFeD6c6C756De94ea7434"
    , addrBullLeverageRouter = "0xd73794c7DeEb80b30c46E6A11b2d0CF071e6a8D0"
    , addrStakingBear = "0x4f7310E8bDa646A7DA4b8F1bBE83073380C5Dc53"
    , addrStakingBull = "0x3B859C74d628dAe76C95fA3b2A9d1A50aB153E2D"
    , addrBasketOracle = "0xfFc35FD33C2acF241F6e46625C7571D64f8AddbD"
    , addrMockAdapter = "0x9945E377e59ABB5B84e6bfeD240F0d3599F96c88"
    , addrMorphoOracleBear = "0xE1f9c47b103fF0248ee037E0c6Eac2a21f16e4fA"
    , addrMorphoOracleBull = "0x5742Aee0FE88cA2079C0782231b8140cFEaB1652"
    , addrStakedOracleBear = "0x7e22eEc2506aE777b5093F030de69dF04b2c4c93"
    , addrStakedOracleBull = "0x18770Dff1fa9c38a78b3F2ae48de5b65FC5859bD"
    , addrMorpho = "0xBBBBBbbBBb9cC5e90e3b3Af64bdAF62C37EEFFCb"
    , addrMorphoMarketBear = "0x8b01286c2c38d7d9fcdb14ab71d9a86b231f56a3f741ddf4e763d181eb6d9072"
    , addrMorphoMarketBull = "0x297e31709fe6a1bd93134a75593b8df840f6747fc947ecf2430c0cd807df827d"
    }

spec :: Spec
spec = describe "Plether.Indexer" $ do
  describe "buildLogFilterQueries" $ do
    it "separates Morpho Blue into a market-ID-filtered query and excludes it from the protocol query" $ do
      let queries = buildLogFilterQueries [sampleAddresses]
      length queries `shouldBe` 2
      case queries of
        [protocolQuery, morphoQuery] -> do
          lfqAddresses protocolQuery `shouldNotContain` ["0xbbbbbbbbbb9cc5e90e3b3af64bdaf62c37eeffcb"]
          length (lfqAddresses protocolQuery) `shouldBe` 7
          length (lfqTopics protocolQuery) `shouldBe` 1
          map length (lfqTopics protocolQuery) `shouldBe` [length protocolEventSignatures]

          lfqAddresses morphoQuery `shouldBe` ["0xbbbbbbbbbb9cc5e90e3b3af64bdaf62c37eeffcb"]
          length (lfqTopics morphoQuery) `shouldBe` 2
          map length (lfqTopics morphoQuery) `shouldBe` [length morphoEventSignatures, 2]
          lfqTopics morphoQuery !! 1
            `shouldBe`
              [ "0x8b01286c2c38d7d9fcdb14ab71d9a86b231f56a3f741ddf4e763d181eb6d9072"
              , "0x297e31709fe6a1bd93134a75593b8df840f6747fc947ecf2430c0cd807df827d"
              ]
        other -> expectationFailure $ "Expected protocol + Morpho queries, got " <> show other

    it "never queries Morpho without configured non-zero market IDs" $ do
      let noMarkets =
            sampleAddresses
              { addrMorphoMarketBear = ""
              , addrMorphoMarketBull = "0x0000000000000000000000000000000000000000000000000000000000000000"
              }
          queries = buildLogFilterQueries [noMarkets]
      length queries `shouldBe` 1
      map lfqAddresses queries `shouldNotContain` [["0xbbbbbbbbbb9cc5e90e3b3af64bdaf62c37eeffcb"]]

    it "deduplicates addresses and market IDs case-insensitively across deployments" $ do
      let upperCopy =
            sampleAddresses
              { addrMorpho = "0xBBBBBBBBBB9CC5E90E3B3AF64BDAF62C37EEFFCB"
              , addrMorphoMarketBear = "0x8B01286C2C38D7D9FCDB14AB71D9A86B231F56A3F741DDF4E763D181EB6D9072"
              }
      buildLogFilterQueries [sampleAddresses, upperCopy]
        `shouldBe` buildLogFilterQueries [sampleAddresses]

    it "returns no queries when no deployments are configured" $
      buildLogFilterQueries [] `shouldBe` []

  describe "effectiveMaxBatchSize" $ do
    it "clamps configured batch sizes into [1, maxLogRangeBlocks]" $ do
      effectiveMaxBatchSize 10000 `shouldBe` maxLogRangeBlocks
      effectiveMaxBatchSize 1000 `shouldBe` 1000
      effectiveMaxBatchSize 0 `shouldBe` 1
      effectiveMaxBatchSize (-50) `shouldBe` 1

  describe "fetchAdaptiveLogBatch" $ do
    it "bisects only on RpcRangeLimit and commits the succeeded prefix" $ do
      callsRef <- newIORef ([] :: [(Integer, Integer)])
      let sizeLimitErr = RpcHttpError "Ethereum RPC response exceeded the configured size limit"
          fetch fromBlock toBlock = do
            modifyIORef' callsRef (<> [(fromBlock, toBlock)])
            if toBlock - fromBlock + 1 > 3
              then pure (Left sizeLimitErr)
              else pure (Right ["ok" :: Text])
      res <- fetchAdaptiveLogBatch fetch 100 109
      res `shouldBe` Right (102, ["ok"])
      readIORef callsRef `shouldReturn` [(100, 109), (100, 104), (100, 102)]

    it "stops cleanly when even a single block exceeds RPC range limits" $ do
      callsRef <- newIORef (0 :: Int)
      let rangeErr = RpcNodeError (-32005) "Log response size exceeded" Nothing
          fetch _ _ = do
            modifyIORef' callsRef (+ 1)
            pure (Left rangeErr :: Either RpcError [Text])
      res <- fetchAdaptiveLogBatch fetch 24427188 24427188
      res `shouldBe` Left rangeErr
      readIORef callsRef `shouldReturn` 1

    it "does not split ranges on unavailable, timeout, or rate-limit errors" $ do
      callsRef <- newIORef (0 :: Int)
      let rateErr = RpcNodeError 429 "too many requests" Nothing
          fetch _ _ = do
            modifyIORef' callsRef (+ 1)
            pure (Left rateErr :: Either RpcError [Text])
      res <- fetchAdaptiveLogBatch fetch 100 1099
      res `shouldBe` Left rateErr
      readIORef callsRef `shouldReturn` 1

  describe "nextAdaptiveBatchSize" $ do
    it "shrinks on split, recovers smoothly on full-batch success, and holds steady near chain head" $ do
      nextAdaptiveBatchSize 1000 1000 1000 250 `shouldBe` 250
      nextAdaptiveBatchSize 1000 250 250 250 `shouldBe` 500
      nextAdaptiveBatchSize 1000 600 600 600 `shouldBe` 1000
      nextAdaptiveBatchSize 1000 1000 4 4 `shouldBe` 1000
