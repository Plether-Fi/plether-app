{-# LANGUAGE LambdaCase #-}

module Plether.AA.PaymasterSpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base16 as B16
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Plether.AA.Paymaster
import Plether.AA.SecurityRpc (nativeAccountRateClientKey, nativeMaxFeeAllowance)
import Plether.Ethereum.Abi (keccak256)
import Test.Hspec

spec :: Spec
spec = do
  describe "Plether verifying-paymaster wire format" $ do
    it "matches the independent Solidity/viem EIP-712 fixture" $ do
      operation <- parseFixture
      let envelope =
            fixtureEnvelope 1_800_000_000 1_900_000_000 1_000_000_000_000_000 (BS.replicate 65 0)
      hex (sponsorshipDigestFor fixtureChainId fixtureEntryPoint operation envelope)
        `shouldBe` "0xd92042495de3ae32c76391a73aeb6bfaf515af2dd3da45c9a8921b5310cde1ea"

    it "encodes and decodes the exact 157-byte paymasterData envelope" $ do
      operation <- parseFixture
      let envelope =
            fixtureEnvelope 1_899_999_700 1_900_000_000 1_000_000_000_000_000 dummyPaymasterSignature
          packed = applyPaymasterEnvelope operation envelope
      BS.length (maybe BS.empty id $ puoPaymasterData packed) `shouldBe` 157
      BS.length (paymasterAndData packed) `shouldBe` 209
      decodeSponsorshipEnvelope
        fixturePaymaster
        fixtureVerificationGas
        fixturePostOpGas
        fixtureMaxCost
        fixturePolicyId
        fixtureAccountCodeHash
        packed
        `shouldBe` Right envelope

    it "pins the reviewed Sponsorship type hash" $ do
      hex sponsorshipTypeHash
        `shouldBe` "0x5835c142c681b663470a1a53c34b0ba256a8283b7b9f9560aadb85711d252918"

    it "accepts viem's unsigned pm_* shape with only stub paymaster gas fields" $ do
      let Object base = fixtureOperation
          unsigned =
            KM.insert "paymasterVerificationGasLimit" (String "0x186a0") $
              KM.insert "paymasterPostOpGasLimit" (String "0x0") base
      parsed <- expectRight $ parsePackedUserOperation unsigned
      puoSignature parsed `shouldBe` BS.empty
      puoPaymaster parsed `shouldBe` Nothing
      puoPaymasterVerificationGasLimit parsed `shouldBe` Just 100_000

    it "binds every gas field and paymaster signature in the final UserOperation hash" $ do
      operation <- parseFixture
      let envelope = fixtureEnvelope 10 100 10_000 (BS.replicate 65 1)
          first = applyPaymasterEnvelope operation envelope
          second = applyPaymasterEnvelope operation envelope {seSignature = BS.replicate 65 2}
      userOperationHashFor fixtureChainId fixtureEntryPoint first
        `shouldNotBe` userOperationHashFor fixtureChainId fixtureEntryPoint second

    it "computes maximum gas liability and fee allowances cleanly" $ do
      operation <- parseFixture
      let envelope = fixtureEnvelope 10 100 2_000_000_000_000_000 BS.empty
      maximumUserOperationCost operation envelope
        `shouldBe` 1_930_000_000_000_000
      nativeAccountRateClientKey
        `shouldBe` "0x0000000000000000000000000000000000000000000000000000000000000000"
      nativeMaxFeeAllowance 1 `shouldBe` 1_000_000_000
      nativeMaxFeeAllowance 2_000_000_000 `shouldBe` 6_000_000_000
      nativeMaxFeeAllowance 9_000_000_000 `shouldBe` 10_000_000_000

parseFixture :: IO PackedUserOperation
parseFixture =
  case fixtureOperation of
    Object operation -> expectRight $ parsePackedUserOperation operation
    _ -> error "fixture must be an object"

fixtureChainId :: Integer
fixtureChainId = 421614

fixtureEntryPoint :: Text
fixtureEntryPoint = "0x4337084d9e255ff0702461cf8895ce9e3b5ff108"

fixturePaymaster :: Text
fixturePaymaster = "0x1111111111111111111111111111111111111111"

fixturePolicyId :: Text
fixturePolicyId = "0x998b46b747647acb0e13177c7c5e2531452f3ac9c8b0cce56f2b0fdbfdf37781"

fixtureAccountCodeHash :: Text
fixtureAccountCodeHash = hex $ keccak256 $ decode "60006000f3"

fixtureVerificationGas, fixturePostOpGas, fixtureMaxCost :: Integer
fixtureVerificationGas = 100_000
fixturePostOpGas = 40_000
fixtureMaxCost = 10_000_000_000_000_000

fixtureEnvelope :: Integer -> Integer -> Integer -> BS.ByteString -> SponsorshipEnvelope
fixtureEnvelope validAfter validUntil maxCost signature =
  SponsorshipEnvelope
    { sePaymaster = fixturePaymaster
    , seVerificationGasLimit = fixtureVerificationGas
    , sePostOpGasLimit = fixturePostOpGas
    , seValidUntil = validUntil
    , seValidAfter = validAfter
    , seMaxCost = maxCost
    , sePolicyId = decode "998b46b747647acb0e13177c7c5e2531452f3ac9c8b0cce56f2b0fdbfdf37781"
    , seAccountCodeHash = keccak256 $ decode "60006000f3"
    , seSignature = signature
    }

fixtureOperation :: Value
fixtureOperation =
  object
    [ "sender" .= ("0x2222222222222222222222222222222222222222" :: Text)
    , "nonce" .= ("0x7" :: Text)
    , "callData" .= ("0xdeadbeef" :: Text)
    , "callGasLimit" .= ("0x7a120" :: Text)
    , "verificationGasLimit" .= ("0x3d090" :: Text)
    , "preVerificationGas" .= ("0x124f8" :: Text)
    , "maxFeePerGas" .= ("0x77359400" :: Text)
    , "maxPriorityFeePerGas" .= ("0x3b9aca00" :: Text)
    ]

hex :: BS.ByteString -> Text
hex value = "0x" <> TE.decodeUtf8 (B16.encode value)

decode :: BS.ByteString -> BS.ByteString
decode value = either (const BS.empty) id $ B16.decode value

expectRight :: Show err => Either err value -> IO value
expectRight = \case
  Left err -> do
    expectationFailure $ show err
    error "unreachable"
  Right value -> pure value
