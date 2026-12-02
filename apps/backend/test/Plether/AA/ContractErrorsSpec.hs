{-# LANGUAGE OverloadedStrings #-}

module Plether.AA.ContractErrorsSpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base16 as B16
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Plether.AA.ContractErrors
  ( DecodedContractError (..)
  , decodeContractRevertHex
  , explainContractErrorName
  , extractRevertHexFromAltoMessage
  )
import Plether.AA.ContractErrorsGenerated (generatedProtocolErrors)
import Plether.AA.KernelReconciler (reconstructKernelReceipt)
import Plether.AA.Policy (ProxyFailure (..))
import Plether.AA.SecurityRpc (classifyAltoResult)
import Plether.Database.KernelOperation (KernelInclusion (..))
import Plether.Ethereum.Abi (encodeUint256, keccak256, selector)
import Plether.Handlers.InsightsExecution (TxTraceCallFrame (..), parseCallTraceValue)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

hexBytes :: BS.ByteString -> T.Text
hexBytes bs = "0x" <> TE.decodeUtf8 (B16.encode bs)

spec :: Spec
spec = describe "Plether.AA.ContractErrors" $ do
  it "decodes CfdOrderPolicyEvaluator__SlippageToleranceTooTight and exposes plain-English copy" $ do
    let payload =
          hexBytes $
            selector "CfdOrderPolicyEvaluator__SlippageToleranceTooTight(uint256,uint256)"
              <> encodeUint256 99500000
              <> encodeUint256 99750000
    case decodeContractRevertHex payload of
      Nothing -> fail "expected slippage error to decode"
      Just decoded -> do
        dceErrorName decoded `shouldBe` "CfdOrderPolicyEvaluator__SlippageToleranceTooTight"
        dceReasonCode decoded `shouldBe` "SIMULATION_FAILED"
        dceMessage decoded `shouldSatisfy` T.isInfixOf "Max slippage is too tight"
    explainContractErrorName "CfdOrderPolicyEvaluator__SlippageToleranceTooTight"
      `shouldSatisfy` maybe False (T.isInfixOf "Max slippage is too tight")

  it "covers the full generated protocol ABI error catalog with zero selector collisions" $ do
    length generatedProtocolErrors `shouldSatisfy` (>= 350)
    let selectors = [selector sig | (sig, _, _) <- generatedProtocolErrors]
    Set.size (Set.fromList selectors) `shouldBe` length generatedProtocolErrors

    -- Protocol error with NatSpec notice from the full ABI bundle
    let poolCapHex = hexBytes $ selector "HousePool__ExceedsSeniorDepositCapacity()"
    case decodeContractRevertHex poolCapHex of
      Nothing -> fail "expected HousePool__ExceedsSeniorDepositCapacity to decode"
      Just decoded -> do
        dceErrorName decoded `shouldBe` "HousePool__ExceedsSeniorDepositCapacity"
        dceMessage decoded `shouldSatisfy` (not . T.null)

    -- Protocol error without NatSpec notice still produces humanized English copy
    let noDocHex = hexBytes $ selector "CfdClosePreview__NotCloseOrder()"
    case decodeContractRevertHex noDocHex of
      Nothing -> fail "expected CfdClosePreview__NotCloseOrder to decode"
      Just decoded -> do
        dceErrorName decoded `shouldBe` "CfdClosePreview__NotCloseOrder"
        dceMessage decoded `shouldSatisfy` T.isInfixOf "not close order"

  it "preserves legacy Alto simulation codes and decodes arbitrary known Perps errors safely" $ do
    let slippageHex =
          hexBytes $
            selector "CfdOrderPolicyEvaluator__SlippageToleranceTooTight(uint256,uint256)"
              <> encodeUint256 100
              <> encodeUint256 200
        altoSlippage =
          object
            [ "jsonrpc" .= ("2.0" :: T.Text)
            , "id" .= (1 :: Int)
            , "error"
                .= object
                  [ "code" .= (-32521 :: Int)
                  , "message" .= ("UserOperation reverted during simulation with reason: " <> slippageHex)
                  ]
            ]
        altoFreeEquity =
          object
            [ "jsonrpc" .= ("2.0" :: T.Text)
            , "id" .= (1 :: Int)
            , "error"
                .= object
                  [ "code" .= (-32521 :: Int)
                  , "message" .= ("UserOperation reverted during simulation with reason: 0x024ec6ee" :: T.Text)
                  ]
            ]
        altoMustClose =
          object
            [ "jsonrpc" .= ("2.0" :: T.Text)
            , "id" .= (1 :: Int)
            , "error"
                .= object
                  [ "code" .= (-32521 :: Int)
                  , "message"
                      .= ("UserOperation reverted during simulation with reason: 0x2ae052ed0000000000000000000000000000000000000000000000000000000000000001" :: T.Text)
                  ]
            ]
    case classifyAltoResult "eth_estimateUserOperationGas" altoSlippage of
      Left failure -> do
        pfReason failure `shouldBe` "SIMULATION_FAILED"
        pfContractError failure `shouldBe` Just "CfdOrderPolicyEvaluator__SlippageToleranceTooTight"
        pfRevertSelector failure `shouldBe` Just (T.take 10 slippageHex)
        pfMessage failure `shouldSatisfy` T.isInfixOf "Max slippage is too tight"
      Right _ -> fail "expected slippage simulation rejection"
    case classifyAltoResult "eth_estimateUserOperationGas" altoFreeEquity of
      Left failure -> do
        pfReason failure `shouldBe` "INSUFFICIENT_FREE_EQUITY"
        pfContractError failure `shouldBe` Just "MarginClearinghouse__InsufficientFreeEquity"
      Right _ -> fail "expected insufficient free equity rejection"
    case classifyAltoResult "eth_estimateUserOperationGas" altoMustClose of
      Left failure -> do
        pfReason failure `shouldBe` "MUST_CLOSE_OPPOSING"
        pfContractError failure `shouldBe` Just "OrderRouter__PredictableOpenInvalid"
      Right _ -> fail "expected must close opposing rejection"

  it "never echoes raw upstream messages when Alto returns non-hex text" $ do
    extractRevertHexFromAltoMessage "UserOperation reverted during simulation with reason: secret-calldata"
      `shouldBe` Nothing

  it "extracts UserOperationRevertReason into KernelInclusion during receipt reconstruction" $ do
    let ep = "0x433709009b8330fda32311df1c2afa402ed8d009" :: T.Text
        sender = "0xc0234eb75d698b63a4a104ba5ab44a4a7f791ba6" :: T.Text
        paymaster = "0x4444444444444444444444444444444444444444" :: T.Text
        userOpHash = "0x" <> T.replicate 64 "a"
        txHash = "0x" <> T.replicate 64 "b"
        blockHash = "0x" <> T.replicate 64 "c"
        beforeExecTopic = hexBytes $ keccak256 "BeforeExecution()"
        revertTopic = hexBytes $ keccak256 "UserOperationRevertReason(bytes32,address,uint256,bytes)"
        eventTopic = hexBytes $ keccak256 "UserOperationEvent(bytes32,address,address,uint256,bool,uint256,uint256)"
        addrTopic addr = "0x" <> T.replicate 24 "0" <> T.drop 2 addr
        slippageBytes =
          selector "CfdOrderPolicyEvaluator__SlippageToleranceTooTight(uint256,uint256)"
            <> encodeUint256 99500000
            <> encodeUint256 99750000
        paddedLen = ((BS.length slippageBytes + 31) `div` 32) * 32
        paddedBytes = slippageBytes <> BS.replicate (paddedLen - BS.length slippageBytes) 0
        revertLogData =
          hexBytes $
            encodeUint256 7
              <> encodeUint256 64
              <> encodeUint256 (fromIntegral $ BS.length slippageBytes)
              <> paddedBytes
        eventLogData =
          hexBytes $
            encodeUint256 7
              <> encodeUint256 0
              <> encodeUint256 87135752933240
              <> encodeUint256 871357
        mkLog idx topics payload =
          object
            [ "address" .= ep
            , "topics" .= topics
            , "data" .= payload
            , "logIndex" .= idx
            , "blockNumber" .= ("0x64" :: T.Text)
            , "blockHash" .= blockHash
            , "transactionHash" .= txHash
            , "removed" .= False
            ]
        receipt =
          object
            [ "transactionHash" .= txHash
            , "blockNumber" .= ("0x64" :: T.Text)
            , "blockHash" .= blockHash
            , "status" .= ("0x1" :: T.Text)
            , "logs"
                .= [ mkLog ("0x0" :: T.Text) [beforeExecTopic] ("0x" :: T.Text)
                   , mkLog ("0x1" :: T.Text) [revertTopic, userOpHash, addrTopic sender] revertLogData
                   , mkLog ("0x2" :: T.Text) [eventTopic, userOpHash, addrTopic sender, addrTopic paymaster] eventLogData
                   ]
            ]
    case reconstructKernelReceipt ep sender 7 paymaster userOpHash txHash receipt of
      Left err -> fail $ "expected receipt reconstruction to succeed, got: " <> T.unpack err
      Right (inc, _) -> do
        kiExecutionSuccess inc `shouldBe` False
        kiContractError inc `shouldBe` Just "CfdOrderPolicyEvaluator__SlippageToleranceTooTight"
        kiRevertSelector inc `shouldBe` Just (hexBytes $ BS.take 4 slippageBytes)
        kiRevertMessage inc `shouldSatisfy` maybe False (T.isInfixOf "Max slippage is too tight")

  it "parses callTracer trees and decodes reverting leaf contract errors safely" $ do
    let slippageHex =
          hexBytes $
            selector "CfdOrderPolicyEvaluator__SlippageToleranceTooTight(uint256,uint256)"
              <> encodeUint256 99500000
              <> encodeUint256 99750000
        rawTrace =
          object
            [ "type" .= ("CALL" :: T.Text)
            , "from" .= ("0x6E57819f6c3a4357b22d2d757e7b58ab54a26128" :: T.Text)
            , "to" .= ("0x433709009b8330fda32311df1c2afa402ed8d009" :: T.Text)
            , "gas" .= ("0x50000" :: T.Text)
            , "gasUsed" .= ("0x21000" :: T.Text)
            , "input" .= ("0x765e827f" :: T.Text)
            , "calls"
                .= [ object
                      [ "type" .= ("STATICCALL" :: T.Text)
                      , "from" .= ("0x1111111111111111111111111111111111111111" :: T.Text)
                      , "to" .= ("0x2222222222222222222222222222222222222222" :: T.Text)
                      , "gas" .= ("0x10000" :: T.Text)
                      , "gasUsed" .= ("0x4200" :: T.Text)
                      , "input" .= ("0xabcdef01" :: T.Text)
                      , "output" .= slippageHex
                      , "error" .= ("execution reverted" :: T.Text)
                      ]
                   ]
            ]
    case parseCallTraceValue rawTrace of
      Nothing -> fail "expected callTracer tree to parse"
      Just (rootFrame, frameCount, truncated) -> do
        frameCount `shouldBe` 2
        truncated `shouldBe` False
        ttfFrom rootFrame `shouldBe` Just "0x6e57819f6c3a4357b22d2d757e7b58ab54a26128"
        case ttfCalls rootFrame of
          [leaf] -> do
            ttfContractError leaf `shouldBe` Just "CfdOrderPolicyEvaluator__SlippageToleranceTooTight"
            ttfRevertSelector leaf `shouldBe` Just (T.take 10 slippageHex)
            ttfRevertMessage leaf `shouldSatisfy` maybe False (T.isInfixOf "Max slippage is too tight")
          other -> fail $ "expected 1 child frame, got " <> show (length other)
