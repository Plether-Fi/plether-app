module Plether.AA.KernelGatewaySpec (spec) where

import Control.Concurrent.MVar (newEmptyMVar, readMVar, tryPutMVar)
import Control.Monad (forM, when)
import Data.Aeson (Value (..), decode, encode, object, toJSON, (.=))
import qualified Data.Aeson.KeyMap as KM
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base16 as Base16
import Data.Either (isLeft)
import Data.Functor.Identity (runIdentity)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.List (find)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock.POSIX (getPOSIXTime, posixSecondsToUTCTime)
import Network.HTTP.Types (status200)
import Network.Wai (responseLBS, strictRequestBody)
import Network.Wai.Handler.Warp (testWithApplication)
import Plether.AA.Kernel (KernelProfile (..), decodeKernelCalls, kernelEntryPoint, kernelFactoryArgs, kernelUserOperationHash)
import Plether.AA.KernelAttestationHelperGenerated (kernelGatewayAttestationHelperBytecodeHex)
import Plether.AA.KernelDeploymentFixture
  ( KernelDeploymentFixture (..), KernelGasFixture (..), loadKernelDeploymentFixture )
import Plether.AA.KernelGateway
  ( GatewayAttestation (..), GatewayAttestationQuery (..), KernelSponsorshipConfig (..), PrepareIntent (..)
  , attestSponsorAt, classifyKernelEstimate, decodeGatewayAttestation, encodeGatewayAttestationCalldata
  , kernelCanFund, kernelCancellationCallData, kernelFundingAdvice, kernelScope, maxPrefund
  , kernelCanaryAllowsSponsoredFollowUp, kernelOwnerAdmitted, kernelOwnerMaySubmit, kernelSponsorOwnerEligible
  , minimumKernelReplacementFee, parseKernelCancellationOriginal, parseKernelPrepareIntent
  , kernelNonceScanRange, kernelOperationDeadline, locateKernelNonceTransition, parseKernelMaxSafeLag
  , parseOwnerAdmission, readGatewayAttestationAtBlock, readManifestAttestationAtBlock, sponsoredCallGasWithHeadroom
  , validateAccountAttestation, validateKernelEconomicCaps, validateKernelSponsorshipAdmission
  , validateKernelWithdrawalMode, validateManifestAttestation, validateSponsorAttestation
  , computeKernelManifestReadiness
  )
import qualified Plether.AA.Paymaster as Paymaster
import Plether.AA.Policy (SmartCall (..))
import qualified Plether.AA.Policy as Policy
import qualified Plether.AA.SecurityRpc as SecurityRpc
import qualified Plether.Database.KernelOperation as Db
import Plether.Config (Config (..), LpSettlementMode (..), PerpsCandleReadMode (..), PerpsCandleWriteMode (..))
import Plether.Ethereum.Abi (encodeAddress, encodeBool, encodeCall, encodeUint256, keccak256)
import Plether.Ethereum.Client (newClient)
import Plether.Insights.Competition (CompetitionReleaseManifest (..), july2026Competition)
import qualified Plether.Perps.Manifest as Manifest
import System.Timeout (timeout)
import Test.Hspec

spec :: Spec
spec = do
  describe "Kernel manifest readiness" $ do
    it "keeps wallet readiness enabled during an Alto outage while respecting the soft kill-switch and stack attestation" $ do
      computeKernelManifestReadiness True True True True `shouldBe` (True, True, True)
      computeKernelManifestReadiness True True True False `shouldBe` (True, False, True)
      computeKernelManifestReadiness True False True True `shouldBe` (False, False, True)
      computeKernelManifestReadiness False True True True `shouldBe` (False, True, False)
      computeKernelManifestReadiness True True False True `shouldBe` (False, False, False)

  describe "Kernel safe-block lag configuration" $ do
    it "accepts the isolated Sepolia service setting and rejects out-of-range values" $ do
      fixture <- loadKernelDeploymentFixture
      let lower = fixtureMinimumSafeLag fixture
          upper = fixtureMaximumSafeLag fixture
      map (parseKernelMaxSafeLag . show) [lower, 600, upper] `shouldBe` map Right [lower, 600, upper]
      mapM_ (\raw -> parseKernelMaxSafeLag raw `shouldSatisfy` isLeft)
        [show (lower - 1), show (upper + 1), '0' : show upper]

  describe "Kernel gateway preparation intent" $ do
    it "requires the caller to choose the payer explicitly" $ do
      checkMode "sponsored" Db.Sponsored
      checkMode "eth" Db.PayWithEth
      mustReject (KM.delete "mode" $ request "sponsored")
      mustReject (request "auto")
    it "accepts paired factory arguments only for the pinned Kernel factory" $
      case kernelFactoryArgs profile owner of
        Left failure -> expectationFailure $ show failure
        Right factoryData -> do
          let fields = KM.insert "factory" (String $ kpFactory profile) $
                KM.insert "factoryData" (String factoryData) (request "eth")
          case parseKernelPrepareIntent profile fields of
            Left failure -> expectationFailure $ show failure
            Right intent -> piFactoryData intent `shouldBe` Just factoryData
          mustReject (KM.delete "factory" fields)
          mustReject (KM.delete "factoryData" fields)
          mustReject (KM.insert "factory" (String $ address 'a') fields)
          mustReject (KM.insert "factory" (String $ address '9') fields)
    it "rejects malformed or extra request fields before preparation" $ do
      let base = request "eth"
      mustReject (KM.insert "paymaster" (String $ address '9') base)
      mustReject (KM.insert "version" (Number 2) base)
      mustReject (KM.insert "preparationId" (String "0x0123") base)
      mustReject (KM.insert "sender" (String $ address '0') base)
      mustReject (KM.insert "callData" (String "0x") base)
      mustReject (KM.insert "stateOverrides" (Object KM.empty) base)

  describe "Kernel paymaster attestation" $ do
    it "overlaps groups of pinned reads while requesting every check at the same block" $ do
      let pinsAndState = [name | (name, method, _, _) <- sponsorRpcReads, method == "eth_call"]
          (firstPins, afterFirst) = splitAt 4 pinsAndState
          (secondPins, afterSecond) = splitAt 4 afterFirst
          (finalPins, state) = splitAt 3 afterSecond
          waves = [firstPins, secondPins, finalPins, state]
          checkWaves [] remaining = remaining `shouldBe` []
          checkWaves (expected : next) remaining = do
            let (observed, later) = splitAt (length expected) remaining
            observed `shouldMatchList` expected
            checkWaves next later
      (result, calls) <- withSponsorRpc waves []
      result `shouldBe` Right ()
      checkWaves (["eth_getCode"] : waves) calls

    it "checks the runtime hash before querying any paymaster state" $ do
      (result, calls) <- withSponsorRpc [] [("eth_getCode", "0x00")]
      either Policy.pfReason (const "accepted") result `shouldBe` "KERNEL_EVIDENCE_UNAVAILABLE"
      calls `shouldBe` ["eth_getCode"]

    it "reports a paused paymaster before invalid spending and deposit evidence" $ do
      (result, _) <- withSponsorRpc []
        [ ("paused()", sponsorWord 1)
        , ("maxSponsoredCost()", "0x")
        , ("balanceOf(address)", sponsorWord 0)
        ]
      either Policy.pfReason (const "accepted") result `shouldBe` "PAYMASTER_PAUSED"

  describe "Kernel gateway gas funding" $ do
    it "uses the EntryPoint deposit before liquid ETH and reserves call value separately" $ do
      kernelCanFund 100 30 70 0 0 `shouldBe` True
      kernelCanFund 100 30 70 1 0 `shouldBe` False
      kernelCanFund 100 31 70 1 0 `shouldBe` True
      kernelCanFund 100 0 101 1 0 `shouldBe` False
    it "limits a deposit withdrawal to the deposit remaining after prefund" $ do
      kernelCanFund 100 0 101 0 1 `shouldBe` True
      kernelCanFund 100 1000 101 0 2 `shouldBe` False
      kernelCanFund 100 1000 99 0 1 `shouldBe` False
      kernelCanFund 0 0 2 0 2 `shouldBe` True
    it "includes paymaster verification gas only for a prepared sponsored operation" $ do
      checkQuote ethQuote 360000
      checkQuote sponsoredQuote 485000
    it "admits the recorded Nitro preverification gas on Kernel" $ do
      gas <- fixtureGas <$> loadKernelDeploymentFixture
      let quote = KM.insert "preVerificationGas" (quantity $ fixtureNitroPreVerificationGas gas) ethQuote
      case Paymaster.parsePackedUserOperation quote of
        Left reason -> expectationFailure $ T.unpack reason
        Right operation ->
          validateKernelEconomicCaps operation `shouldBe` Right ()
    it "enforces every reviewed Kernel gas and fee boundary" $ do
      gas <- fixtureGas <$> loadKernelDeploymentFixture
      let units =
            [ ("callGasLimit", fixtureCallGas gas)
            , ("verificationGasLimit", fixtureVerificationGas gas)
            , ("preVerificationGas", fixturePreVerificationGas gas)
            , ("paymasterVerificationGasLimit", fixturePaymasterVerificationGas gas)
            , ("paymasterPostOpGasLimit", fixturePaymasterPostOpGas gas)
            ]
          caps = units <>
            [ ("maxFeePerGas", fixtureMaxFeePerGas gas)
            , ("maxPriorityFeePerGas", fixtureMaxPriorityFeePerGas gas)
            ]
          base = KM.insert "maxFeePerGas" (quantity $ fixtureMaxFeePerGas gas) sponsoredQuote
          setCap (field, cap) = KM.insert field (quantity cap)
          validate fields = Paymaster.parsePackedUserOperation fields >>= validateKernelEconomicCaps
          aggregatePreVerificationGas =
            fixtureAggregateGas gas
              - fixtureCallGas gas
              - fixtureVerificationGas gas
              - fixturePaymasterVerificationGas gas
              - fixturePaymasterPostOpGas gas
          atAggregate = foldr setCap base
            [ ("callGasLimit", fixtureCallGas gas)
            , ("verificationGasLimit", fixtureVerificationGas gas)
            , ("preVerificationGas", aggregatePreVerificationGas)
            , ("paymasterVerificationGasLimit", fixturePaymasterVerificationGas gas)
            , ("paymasterPostOpGasLimit", fixturePaymasterPostOpGas gas)
            ]
      aggregatePreVerificationGas `shouldSatisfy` (\pvg -> pvg > 0 && pvg < fixturePreVerificationGas gas)
      mapM_ (\(field, cap) -> validate (setCap (field, cap) base) `shouldBe` Right ()) caps
      mapM_ (\(field, cap) -> validate (setCap (field, cap + 1) base) `shouldSatisfy` isLeft) caps
      validate atAggregate `shouldBe` Right ()
      validate (setCap ("preVerificationGas", aggregatePreVerificationGas + 1) atAggregate) `shouldSatisfy` isLeft
    it "applies sponsored execution headroom up to 6M and classifies cap exhaustion as EXECUTION_GAS_CAP_EXCEEDED" $ do
      sponsoredCallGasWithHeadroom 2_664_014 `shouldBe` Right 3_996_021
      sponsoredCallGasWithHeadroom 4_000_000 `shouldBe` Right 6_000_000
      either Policy.pfReason (const "accepted") (sponsoredCallGasWithHeadroom 4_000_001)
        `shouldBe` "EXECUTION_GAS_CAP_EXCEEDED"
      either Policy.pfReason (const "accepted") (sponsoredCallGasWithHeadroom 6_000_001)
        `shouldBe` "EXECUTION_GAS_CAP_EXCEEDED"
      either Policy.pfReason (const "accepted") (sponsoredCallGasWithHeadroom 0)
        `shouldBe` "POLICY_DENIED"
    it "bounds ETH-paid prefund independently of the gas-unit caps" $ do
      gas <- fixtureGas <$> loadKernelDeploymentFixture
      let fee = fixtureMaxFeePerGas gas
          availableGasUnits = fixtureEthMaxPrefundWei gas `div` fee
          estimate gasUnits = Paymaster.parsePackedUserOperation $
            KM.insert "maxFeePerGas" (quantity fee) $
            KM.insert "callGasLimit" (quantity 1) $
            KM.insert "verificationGasLimit" (quantity 1) $
            KM.insert "preVerificationGas" (quantity $ gasUnits - 2) ethQuote
      (estimate availableGasUnits >>= validateKernelEconomicCaps) `shouldBe` Right ()
      (estimate (availableGasUnits + 1) >>= validateKernelEconomicCaps) `shouldSatisfy` isLeft
    it "classifies only the pinned ETH estimate prefund failure as insufficient gas" $ do
      let response code message = object ["error" .= object ["code" .= Number code, "message" .= String message]]
          pinned = "UserOperation reverted during simulation with reason: AA21 didn't pay prefund"
          reason mode = either Policy.pfReason (const "success") . classifyKernelEstimate mode
      reason Db.PayWithEth (response (-32500) pinned) `shouldBe` "INSUFFICIENT_GAS_ETH"
      reason Db.Sponsored (response (-32500) pinned) `shouldBe` "SIMULATION_FAILED"
      reason Db.PayWithEth (response (-32521) pinned) `shouldBe` "SIMULATION_FAILED"
      reason Db.PayWithEth (response (-32500) (pinned <> " actual condition unknown")) `shouldBe` "SIMULATION_FAILED"
    it "reports the liquid top-up separately from gas prefund, EntryPoint deposit and call value" $ do
      kernelFundingAdvice 100 29 70 5 `shouldBe` Just (object
        ["maxNetworkGasWei" .= quantity 100, "balanceWei" .= quantity 29,
         "entryPointDepositWei" .= quantity 70, "callValueWei" .= quantity 5, "shortfallWei" .= quantity 6])
      kernelFundingAdvice 100 35 70 5 `shouldBe` Nothing
      kernelFundingAdvice 100 2 110 3 `shouldBe` Just (object
        ["maxNetworkGasWei" .= quantity 100, "balanceWei" .= quantity 2,
         "entryPointDepositWei" .= quantity 110, "callValueWei" .= quantity 3, "shortfallWei" .= quantity 1])

  describe "Kernel owner withdrawal policy" $ do
    it "keeps direct native and deposit withdrawals available with ETH-paid gas" $ do
      let native = SmartCall owner 1 BS.empty
          deposit = SmartCall (kpEntryPoint profile) 0 $
            encodeCall "withdrawTo(address,uint256)" [encodeAddress owner, encodeUint256 1]
      mapM_ (\call -> either (const False) id (validateKernelWithdrawalMode profile Db.PayWithEth owner [call])
        `shouldBe` True) [native, deposit]
      mapM_ (\call -> validateKernelWithdrawalMode profile Db.Sponsored owner [call]
        `shouldSatisfy` isLeft) [native, deposit]
    it "leaves ordinary sponsored operations to the protocol allowlist" $ do
      let protocolCall = SmartCall (address '7') 0 (BS.pack [1, 2, 3, 4])
      either (const True) id (validateKernelWithdrawalMode profile Db.Sponsored owner [protocolCall]) `shouldBe` False

  describe "Kernel preparation deadline" $ do
    it "requires time after the thirty-second submission margin" $ do
      let order = SmartCall (address '7') 0 $ encodeCall
            "commitOrder((bytes32,uint8,uint256,uint256,uint256,bool,(uint64,uint32,uint8,bytes32,uint256,uint256,uint256,uint256,uint256,uint256,uint256,uint256,uint32)))"
            (replicate 6 (encodeUint256 0) <> [encodeUint256 130] <> replicate 12 (encodeUint256 0))
          cancelAndClose = SmartCall Manifest.positionProtectionBookAddress 0 $ encodeCall
            "cancelPositionProtectionAndCommitClose(uint64,(bytes32,uint8,uint256,uint256,uint256,bool,(uint64,uint32,uint8,bytes32,uint256,uint256,uint256,uint256,uint256,uint256,uint256,uint256,uint32)))"
            ([encodeUint256 7] <> replicate 6 (encodeUint256 0) <> [encodeUint256 130] <> replicate 12 (encodeUint256 0))
      kernelOperationDeadline 99 [order] `shouldBe` Right (Just 130)
      either Policy.pfReason (const "accepted") (kernelOperationDeadline 100 [order]) `shouldBe` "DEADLINE_TOO_CLOSE"
      kernelOperationDeadline 99 [cancelAndClose] `shouldBe` Right (Just 130)
      either Policy.pfReason (const "accepted") (kernelOperationDeadline 100 [cancelAndClose]) `shouldBe` "DEADLINE_TOO_CLOSE"
      kernelOperationDeadline 100 [] `shouldBe` Right Nothing

  describe "Protection cancel-and-close policy" $ do
    it "allows valid cancelPositionProtectionAndCommitClose even when new protection commits are disabled" $ do
      let validWords =
            [ encodeUint256 7
            , encodeUint256 1 -- clientOrderId
            , encodeUint256 0 -- side
            , encodeUint256 (100 * (10 ^ (18 :: Int))) -- sizeDelta
            , encodeUint256 0 -- marginDelta
            , encodeUint256 100_000_000 -- targetPrice
            , encodeUint256 1 -- isClose
            , encodeUint256 1_700_000_120 -- submitBy
            , encodeUint256 60 -- executionWindowSeconds
            , encodeUint256 1 -- allowedExecutionModes
            , encodeUint256 2 -- expectedConfigHash
            , encodeUint256 0 -- maxExecutionBountyAssets
            , encodeUint256 0 -- maxExecutionNotionalAssets
            , encodeUint256 0 -- maxGrossAccountDebitAssets
            , encodeUint256 0 -- maxActionChargeAssets
            , encodeUint256 0 -- maxExplicitFeesAssets
            , encodeUint256 0 -- maxPostPositionSize
            , encodeUint256 0 -- minPostSettlementBalanceAssets
            , encodeUint256 0 -- minPostPositionEquityAssets
            , encodeUint256 100_000 -- maxPostLeverageBps
            ]
          sig = "cancelPositionProtectionAndCommitClose(uint64,(bytes32,uint8,uint256,uint256,uint256,bool,(uint64,uint32,uint8,bytes32,uint256,uint256,uint256,uint256,uint256,uint256,uint256,uint256,uint32)))"
          mkCall words' = SmartCall (T.toLower Manifest.positionProtectionBookAddress) 0 (encodeCall sig words')
          replaceAt idx val xs = take idx xs <> [val] <> drop (idx + 1) xs
          validate enabled words' =
            Policy.validateActionSequenceWithProtection enabled policyTestConfig (address '6') owner [mkCall words']
      validate True validWords `shouldBe` Right ()
      validate False validWords `shouldBe` Right ()
      validate True (replaceAt 0 (encodeUint256 0) validWords) `shouldSatisfy` isLeft
      validate True (replaceAt 6 (encodeUint256 0) validWords) `shouldSatisfy` isLeft
      validate True (replaceAt 4 (encodeUint256 1) validWords) `shouldSatisfy` isLeft
      validate True (replaceAt 17 (encodeUint256 1) validWords) `shouldSatisfy` isLeft

  describe "Authorized EIP-3009 deposit policy" $ do
    it "allows a valid 3-call [receiveWithAuthorization, approve, depositMargin] batch and enforces its deadline" $ do
      let senderAddr = address '8'
          tokenAddr = address '1'
          clearinghouseAddr = address '6'
          amount = 10_000_000
          authSig = "receiveWithAuthorization(address,address,uint256,uint256,uint256,bytes32,uint8,bytes32,bytes32)"
          halfOrder = 0x7fffffffffffffffffffffffffffffff5d576e7357a4501ddfe92f46681b20a0 :: Integer
          validAuthWords =
            [ encodeAddress owner
            , encodeAddress senderAddr
            , encodeUint256 amount
            , encodeUint256 100
            , encodeUint256 700
            , encodeUint256 42
            , encodeUint256 27
            , encodeUint256 1
            , encodeUint256 halfOrder
            ]
          mkAuth words' = SmartCall tokenAddr 0 (encodeCall authSig words')
          mkApprove spender amt = SmartCall tokenAddr 0 (encodeCall "approve(address,uint256)" [encodeAddress spender, encodeUint256 amt])
          mkDeposit amt = SmartCall clearinghouseAddr 0 (encodeCall "depositMargin(uint256)" [encodeUint256 amt])
          replaceAt idx val xs = take idx xs <> [val] <> drop (idx + 1) xs
          validate calls = Policy.validateActionSequenceWithProtection True policyTestConfig senderAddr owner calls
          validCalls = [mkAuth validAuthWords, mkApprove clearinghouseAddr amount, mkDeposit amount]
      validate validCalls `shouldBe` Right ()
      kernelOperationDeadline 669 validCalls `shouldBe` Right (Just 700)
      either Policy.pfReason (const "accepted") (kernelOperationDeadline 670 validCalls) `shouldBe` "DEADLINE_TOO_CLOSE"
      -- Rejects wrong from, wrong to, zero/mismatched amount, invalid window, invalid v/r/s, and wrong spender/targets
      validate [mkAuth (replaceAt 0 (encodeAddress $ address '9') validAuthWords), mkApprove clearinghouseAddr amount, mkDeposit amount] `shouldSatisfy` isLeft
      validate [mkAuth (replaceAt 1 (encodeAddress $ address '9') validAuthWords), mkApprove clearinghouseAddr amount, mkDeposit amount] `shouldSatisfy` isLeft
      validate [mkAuth (replaceAt 2 (encodeUint256 0) validAuthWords), mkApprove clearinghouseAddr 0, mkDeposit 0] `shouldSatisfy` isLeft
      validate [mkAuth (replaceAt 2 (encodeUint256 $ amount + 1) validAuthWords), mkApprove clearinghouseAddr amount, mkDeposit amount] `shouldSatisfy` isLeft
      validate [mkAuth validAuthWords, mkApprove clearinghouseAddr (amount + 1), mkDeposit amount] `shouldSatisfy` isLeft
      validate [mkAuth validAuthWords, mkApprove clearinghouseAddr amount, mkDeposit (amount + 1)] `shouldSatisfy` isLeft
      validate [mkAuth (replaceAt 3 (encodeUint256 700) validAuthWords), mkApprove clearinghouseAddr amount, mkDeposit amount] `shouldSatisfy` isLeft
      validate [mkAuth (replaceAt 6 (encodeUint256 26) validAuthWords), mkApprove clearinghouseAddr amount, mkDeposit amount] `shouldSatisfy` isLeft
      validate [mkAuth (replaceAt 7 (encodeUint256 0) validAuthWords), mkApprove clearinghouseAddr amount, mkDeposit amount] `shouldSatisfy` isLeft
      validate [mkAuth (replaceAt 8 (encodeUint256 0) validAuthWords), mkApprove clearinghouseAddr amount, mkDeposit amount] `shouldSatisfy` isLeft
      validate [mkAuth (replaceAt 8 (encodeUint256 $ halfOrder + 1) validAuthWords), mkApprove clearinghouseAddr amount, mkDeposit amount] `shouldSatisfy` isLeft
      validate [mkAuth validAuthWords, mkApprove (address '9') amount, mkDeposit amount] `shouldSatisfy` isLeft
      validate [SmartCall clearinghouseAddr 0 (encodeCall authSig validAuthWords), mkApprove clearinghouseAddr amount, mkDeposit amount] `shouldSatisfy` isLeft

  describe "Kernel nonce recovery" $ do
    it "finds the nonce transition beyond the old rolling block window" $ do
      let nonceAt block = pure $ if block >= 185 then 8 else 7
      runIdentity (locateKernelNonceTransition nonceAt (Just 100) 5_000 7) `shouldBe` Just 185
      runIdentity (locateKernelNonceTransition nonceAt Nothing 5_000 7) `shouldBe` Just 185
    it "finds the first block even when the lane advances multiple times later" $ do
      let nonceAt block = pure $ if block >= 1_700 then 10 else if block >= 1_400 then 8 else 7
      runIdentity (locateKernelNonceTransition nonceAt (Just 1_500) 5_000 7) `shouldBe` Just 1_400
    it "leaves recovery unresolved if no history precedes the advanced nonce" $
      runIdentity (locateKernelNonceTransition (const $ pure 8) Nothing 5_000 7) `shouldBe` Nothing
    it "scans successive bounded log batches when historic state is pruned" $ do
      kernelNonceScanRange 100 Nothing 5_000 `shouldBe` Just (100, 2_099)
      kernelNonceScanRange 100 (Just 2_099) 5_000 `shouldBe` Just (2_100, 4_099)
      kernelNonceScanRange 100 (Just 4_099) 5_000 `shouldBe` Just (4_100, 5_000)
      kernelNonceScanRange 100 (Just 5_000) 5_000 `shouldBe` Nothing

  describe "Kernel owner and public sponsorship admission" $ do
    it "opens sponsored follow-ups for public Arbitrum Sepolia admission and the two-wallet canary" $ do
      let owners = [owner, address '7']
      kernelCanaryAllowsSponsoredFollowUp profile Nothing [] `shouldBe` True
      kernelCanaryAllowsSponsoredFollowUp profile Nothing owners `shouldBe` True
      kernelCanaryAllowsSponsoredFollowUp profile { kpDeployment = "another-deployment" } Nothing [] `shouldBe` False
      kernelCanaryAllowsSponsoredFollowUp profile { kpChainId = 42161 } Nothing [] `shouldBe` False
      kernelCanaryAllowsSponsoredFollowUp profile (Just owners) (reverse owners) `shouldBe` True
      kernelCanaryAllowsSponsoredFollowUp profile (Just [owner]) [owner] `shouldBe` False
      kernelCanaryAllowsSponsoredFollowUp profile (Just owners) [owner, address '8'] `shouldBe` False
      kernelCanaryAllowsSponsoredFollowUp profile (Just [owner, owner]) [owner, owner] `shouldBe` False
      kernelCanaryAllowsSponsoredFollowUp profile { kpDeployment = "another-deployment" } (Just owners) owners `shouldBe` False
      let mainnetProfile = profile { kpChainId = 42161, kpDeployment = "kernel-mainnet-direct-v1" }
      kernelCanaryAllowsSponsoredFollowUp mainnetProfile Nothing [] `shouldBe` True
      kernelCanaryAllowsSponsoredFollowUp mainnetProfile (Just owners) (reverse owners) `shouldBe` True
      kernelCanaryAllowsSponsoredFollowUp profile { kpChainId = 42161 } (Just owners) owners `shouldBe` False
    it "admits public sponsorship with empty canaryOwners while preserving canary scoping" $ do
      let baseBudget = Db.KernelSponsorBudget 1 2 2 10 3 10 25
          mkSponsor enabled owners =
            KernelSponsorshipConfig
              (address '9') (hash '1') (hash '2') (address '3') "" 1 (hash '4')
              100 100_000 300 baseBudget owners enabled
      validateKernelSponsorshipAdmission True (Just $ mkSponsor True []) `shouldBe` Right ()
      validateKernelSponsorshipAdmission True (Just $ mkSponsor True [owner]) `shouldBe` Right ()
      validateKernelSponsorshipAdmission False (Just $ mkSponsor True [owner]) `shouldBe` Right ()
      validateKernelSponsorshipAdmission False (Just $ mkSponsor True []) `shouldSatisfy` isLeft
      validateKernelSponsorshipAdmission False (Just $ mkSponsor False []) `shouldBe` Right ()
      kernelSponsorOwnerEligible Nothing [] owner `shouldBe` True
      kernelSponsorOwnerEligible Nothing [] (address '7') `shouldBe` True
      kernelSponsorOwnerEligible Nothing [owner] owner `shouldBe` True
      kernelSponsorOwnerEligible Nothing [owner] (address '7') `shouldBe` False
      kernelSponsorOwnerEligible (Just [owner]) [owner] owner `shouldBe` True
      kernelSponsorOwnerEligible (Just [owner]) [] owner `shouldBe` False
    it "requires a nonempty explicit owner list before enabling either payment mode" $ do
      parseOwnerAdmission True False Nothing `shouldSatisfy` isLeft
      parseOwnerAdmission True False (Just "[]") `shouldSatisfy` isLeft
      parseOwnerAdmission False False Nothing `shouldBe` Right (Just [])
      let permitted = Just $ "[\"" <> T.unpack owner <> "\"]"
      parseOwnerAdmission True False permitted `shouldBe` Right (Just [owner])
      kernelOwnerAdmitted (Just [owner]) owner `shouldBe` True
      kernelOwnerAdmitted (Just [owner]) (address '7') `shouldBe` False
      kernelOwnerMaySubmit False (Just [owner]) (address '7') `shouldBe` False
      kernelOwnerMaySubmit True (Just [owner]) (address '7') `shouldBe` True
    it "requires a separate public switch to open broad ETH admission" $ do
      parseOwnerAdmission True True Nothing `shouldBe` Right Nothing
      kernelOwnerAdmitted Nothing (address '7') `shouldBe` True
      parseOwnerAdmission True True (Just "[]") `shouldSatisfy` isLeft
      parseOwnerAdmission True False (Just "[\"bad-address\"]") `shouldSatisfy` isLeft
      let repeated = Just $ "[\"" <> T.unpack owner <> "\",\"" <> T.unpack owner <> "\"]"
      parseOwnerAdmission True False repeated `shouldSatisfy` isLeft

  describe "Kernel cancellation quote" $ do
    it "encodes exactly one zero-value, empty-data call to the original account" $ do
      let sender = address '6'
          bytes = Base16.decode $ TE.encodeUtf8 $ T.drop 2 $ kernelCancellationCallData sender
      case bytes of
        Left failure -> expectationFailure failure
        Right calldata -> decodeKernelCalls calldata `shouldBe` Right [SmartCall sender 0 BS.empty]
    it "rounds both replacement fee bounds up and bumps even a zero fee" $
      map minimumKernelReplacementFee [0, 1, 101, 1000] `shouldBe` [1, 2, 112, 1100]
    it "binds a cancellation-only anchor to the exact stored ETH preparation and hash" $ do
      let prepared = Db.KernelPreparation (kernelScope profile) (address '6') owner 0 (hash '8') (hash '9')
            Db.PayWithEth (Object ethQuote) (posixSecondsToUTCTime 1) (Just 42)
          signature = hexText $ encodeUint256 1 <> encodeUint256 1 <> BS.singleton 27
          signed = KM.insert "signature" (String signature) ethQuote
      case Paymaster.parsePackedUserOperation signed of
        Left failure -> expectationFailure $ T.unpack failure
        Right operation -> case kernelUserOperationHash profile operation of
          Left failure -> expectationFailure $ show failure
          Right digest -> do
            let expected = hexText digest
            case parseKernelCancellationOriginal profile prepared expected signed of
              Left failure -> expectationFailure $ show failure
              Right matched -> Paymaster.puoObject matched `shouldBe` Paymaster.puoObject operation
            case parseKernelCancellationOriginal profile prepared (hash '0') signed of
              Left _ -> pure ()
              Right _ -> expectationFailure "accepted an unrelated operation hash"
            case parseKernelCancellationOriginal profile prepared expected (KM.insert "maxFeePerGas" (quantity 6) signed) of
              Left _ -> pure ()
              Right _ -> expectationFailure "accepted a mutation to the original fee"
            case parseKernelCancellationOriginal profile (prepared { Db.kpMode = Db.Sponsored }) expected signed of
              Left _ -> pure ()
              Right _ -> expectationFailure "accepted a sponsored cancellation-only anchor"

  describe "Kernel single-RTT gateway attestation helper" $ do
    let sampleQuery = GatewayAttestationQuery
          { gaqCheckAccount = True
          , gaqSender = address '6'
          , gaqFactoryOwner = Nothing
          , gaqAllowDeployedFactory = False
          , gaqReadNonce = True
          , gaqReadFunds = True
          , gaqSponsor = Just sponsorConfig
          }
        encodeAttestationOutput att = BS.concat
          [ encodeUint256 (gaAccountStatus att)
          , encodeAddress (gaOwner att)
          , encodeBool (gaDeployed att)
          , encodeUint256 (gaNonce att)
          , encodeUint256 (gaAccountDeposit att)
          , encodeUint256 (gaAccountBalance att)
          , encodeUint256 (gaSponsorStatus att)
          , encodeUint256 (gaPaymasterPaused att)
          , encodeUint256 (gaPaymasterMaxCost att)
          , encodeUint256 (gaPaymasterMaxValidity att)
          , encodeUint256 (gaPaymasterDeposit att)
          ]
        sampleAttestation = GatewayAttestation
          { gaAccountStatus = 0
          , gaOwner = owner
          , gaDeployed = True
          , gaNonce = 7
          , gaAccountDeposit = 12_345
          , gaAccountBalance = 99_999
          , gaSponsorStatus = 1
          , gaPaymasterPaused = 0
          , gaPaymasterMaxCost = 10
          , gaPaymasterMaxValidity = 330
          , gaPaymasterDeposit = 100
          }
        validImplSlot = encodeAddress (kpImplementation profile)
        zeroSlot = BS.replicate 32 0

    it "encodes creation bytecode followed by 31 flat static ABI words (992 bytes)" $ do
      case encodeGatewayAttestationCalldata profile sampleQuery of
        Left failure -> expectationFailure $ show failure
        Right calldataHex -> do
          let prefix = "0x" <> kernelGatewayAttestationHelperBytecodeHex
          T.isPrefixOf prefix calldataHex `shouldBe` True
          T.length (T.drop (T.length prefix) calldataHex) `shouldBe` 31 * 64

    it "decodes canonical 11-word outputs and rejects malformed payloads" $ do
      let encoded = encodeAttestationOutput sampleAttestation
      BS.length encoded `shouldBe` 11 * 32
      decodeGatewayAttestation encoded `shouldBe` Right sampleAttestation
      decodeGatewayAttestation (BS.init encoded) `shouldSatisfy` isLeft
      -- Non-boolean deployed word (2)
      let badBool = BS.take 64 encoded <> encodeUint256 2 <> BS.drop 96 encoded
      decodeGatewayAttestation badBool `shouldSatisfy` isLeft
      -- Nonzero upper padding on owner address word
      let badAddr = BS.take 32 encoded <> (BS.singleton 1 <> BS.drop 1 (encodeAddress owner)) <> BS.drop 64 encoded
      decodeGatewayAttestation badAddr `shouldSatisfy` isLeft
      -- Out-of-range uint8 status
      let badStatus = encodeUint256 256 <> BS.drop 32 encoded
      decodeGatewayAttestation badStatus `shouldSatisfy` isLeft

    it "enforces ERC-1967 storage slots for deployed accounts and maps helper status codes" $ do
      validateAccountAttestation profile sampleQuery (sampleAttestation, validImplSlot, zeroSlot)
        `shouldBe` Right (owner, 7, 12_345, 99_999)
      -- Tampered implementation slot or nonzero beacon slot must reject deployed accounts
      either Policy.pfReason (const "ok")
        (validateAccountAttestation profile sampleQuery (sampleAttestation, encodeAddress (address 'f'), zeroSlot))
        `shouldBe` "POLICY_DENIED"
      either Policy.pfReason (const "ok")
        (validateAccountAttestation profile sampleQuery (sampleAttestation, validImplSlot, encodeUint256 1))
        `shouldBe` "POLICY_DENIED"
      -- Counterfactual accounts accept empty storage slots
      validateAccountAttestation profile sampleQuery (sampleAttestation { gaDeployed = False }, zeroSlot, zeroSlot)
        `shouldBe` Right (owner, 7, 12_345, 99_999)
      -- Status code mappings
      let reasonFor code = either Policy.pfReason (const "ok") $
            validateAccountAttestation profile sampleQuery (sampleAttestation { gaAccountStatus = code }, validImplSlot, zeroSlot)
      reasonFor 1 `shouldBe` "KERNEL_ATTESTATION_FAILED"
      reasonFor 2 `shouldBe` "KERNEL_EVIDENCE_UNAVAILABLE"
      reasonFor 3 `shouldBe` "KERNEL_ATTESTATION_FAILED"
      mapM_ (\code -> reasonFor code `shouldBe` "POLICY_DENIED") [4, 5, 6, 7, 8, 9, 10]
      reasonFor 11 `shouldBe` "KERNEL_EVIDENCE_UNAVAILABLE"
      reasonFor 12 `shouldBe` "KERNEL_EVIDENCE_UNAVAILABLE"
      -- validateAccountAttestation must refuse manifest-only queries (checkAccount = False)
      either Policy.pfReason (const "ok")
        (validateAccountAttestation profile (sampleQuery { gaqCheckAccount = False }) (sampleAttestation, validImplSlot, zeroSlot))
        `shouldBe` "KERNEL_EVIDENCE_UNAVAILABLE"

    it "validates manifest attestation status codes and reads manifest with a single deployless eth_call" $ do
      let manifestAtt = sampleAttestation
            { gaOwner = address '0'
            , gaDeployed = False
            , gaNonce = 0
            , gaAccountDeposit = 0
            , gaAccountBalance = 0
            }
          encodedOut = hexText (encodeAttestationOutput manifestAtt)
      validateManifestAttestation manifestAtt `shouldBe` Right ()
      either Policy.pfReason (const "ok") (validateManifestAttestation (manifestAtt { gaAccountStatus = 1 }))
        `shouldBe` "KERNEL_ATTESTATION_FAILED"
      either Policy.pfReason (const "ok") (validateManifestAttestation (manifestAtt { gaAccountStatus = 2 }))
        `shouldBe` "KERNEL_EVIDENCE_UNAVAILABLE"
      either Policy.pfReason (const "ok") (validateManifestAttestation (manifestAtt { gaAccountStatus = 3 }))
        `shouldBe` "KERNEL_ATTESTATION_FAILED"
      observedMethods <- newIORef ([] :: [Text])
      observedCalldata <- newIORef ("" :: Text)
      let app request' respond = do
            body <- strictRequestBody request'
            let fields = case decode body of Just (Object values) -> values; _ -> KM.empty
                method = case KM.lookup "method" fields of Just (String m) -> m; _ -> ""
                params = KM.lookup "params" fields
            atomicModifyIORef' observedMethods $ \seen -> (method : seen, ())
            resultValue <- case (method, params) of
              ("eth_call", Just (Array xs)) | length xs == 2 ->
                case head (foldr (:) [] xs) of
                  Object callObj
                    | not (KM.member "to" callObj)
                    , Just (String callHex) <- KM.lookup "data" callObj -> do
                        atomicModifyIORef' observedCalldata $ const (callHex, ())
                        pure (String encodedOut)
                  _ -> pure Null
              _ -> pure Null
            respond $ responseLBS status200 [] $ encode $ object
              [ "jsonrpc" .= ("2.0" :: Text)
              , "id" .= fromMaybe Null (KM.lookup "id" fields)
              , "result" .= resultValue
              ]
      testWithApplication (pure app) $ \port -> do
        client <- newClient $ "http://127.0.0.1:" <> T.pack (show port)
        result <- readManifestAttestationAtBlock profile (Just sponsorConfig) client 42
        result `shouldBe` Right manifestAtt
        readIORef observedMethods `shouldReturn` ["eth_call"]
        callHex <- readIORef observedCalldata
        let prefix = "0x" <> kernelGatewayAttestationHelperBytecodeHex
            argsHex = T.drop (T.length prefix) callHex
            wordHex idx = T.take 64 (T.drop (idx * 64) argsHex)
        T.isPrefixOf prefix callHex `shouldBe` True
        T.length argsHex `shouldBe` 31 * 64
        -- Word 20 = AccountQueryInput.checkAccount (False), word 26 = SponsorQueryInput.checkSponsor (True)
        wordHex 20 `shouldBe` T.replicate 64 "0"
        wordHex 26 `shouldBe` (T.replicate 63 "0" <> "1")

    it "preserves sponsor error precedence (PAYMASTER_PAUSED before cap/deposit checks)" $ do
      validateSponsorAttestation sponsorConfig sampleAttestation `shouldBe` Right ()
      either Policy.pfReason (const "ok")
        (validateSponsorAttestation sponsorConfig (sampleAttestation { gaSponsorStatus = 4, gaPaymasterPaused = 1, gaPaymasterMaxCost = 0, gaPaymasterDeposit = 0 }))
        `shouldBe` "PAYMASTER_PAUSED"
      either Policy.pfReason (const "ok")
        (validateSponsorAttestation sponsorConfig (sampleAttestation { gaPaymasterMaxCost = 0 }))
        `shouldBe` "KERNEL_EVIDENCE_UNAVAILABLE"
      either Policy.pfReason (const "ok")
        (validateSponsorAttestation sponsorConfig (sampleAttestation { gaPaymasterMaxValidity = 329 }))
        `shouldBe` "KERNEL_EVIDENCE_UNAVAILABLE"
      either Policy.pfReason (const "ok")
        (validateSponsorAttestation sponsorConfig (sampleAttestation { gaPaymasterDeposit = 99 }))
        `shouldBe` "PAYMASTER_UNDERFUNDED"

    it "executes deployless eth_call and both ERC-1967 storage reads concurrently in a single RTT" $ do
      let encodedOut = hexText (encodeAttestationOutput sampleAttestation)
          implSlotKey = "0x360894a13ba1a3210667c828492db98dca3e2076cc3735a920a3ca505d382bbc" :: Text
          beaconSlotKey = "0xa3f0ad74e5423aebfd80d3ef4346578335a9a72aeaee59ff6cb3582b35133d50" :: Text
      remainingRef <- newIORef (3 :: Int)
      released <- newEmptyMVar
      observedMethods <- newIORef ([] :: [Text])
      let app request' respond = do
            body <- strictRequestBody request'
            let fields = case decode body of Just (Object values) -> values; _ -> KM.empty
                method = case KM.lookup "method" fields of Just (String m) -> m; _ -> ""
                params = KM.lookup "params" fields
            atomicModifyIORef' observedMethods $ \seen -> (method : seen, ())
            remaining <- atomicModifyIORef' remainingRef $ \n -> (n - 1, n - 1)
            when (remaining == 0) $ do
              _ <- tryPutMVar released ()
              pure ()
            ready <- isJust <$> timeout 2_000_000 (readMVar released)
            let resultValue
                  | not ready = Null
                  | method == "eth_call" =
                      case params of
                        Just (Array xs) | length xs == 2 ->
                          case head (foldr (:) [] xs) of
                            Object callObj | not (KM.member "to" callObj) && KM.member "data" callObj -> String encodedOut
                            _ -> Null
                        _ -> Null
                  | method == "eth_getStorageAt" =
                      if params == Just (toJSON [address '6', implSlotKey, Paymaster.canonicalQuantity 42])
                        then String (hexText validImplSlot)
                        else if params == Just (toJSON [address '6', beaconSlotKey, Paymaster.canonicalQuantity 42])
                          then String (hexText zeroSlot)
                          else Null
                  | otherwise = Null
            respond $ responseLBS status200 [] $ encode $ object
              [ "jsonrpc" .= ("2.0" :: Text)
              , "id" .= fromMaybe Null (KM.lookup "id" fields)
              , "result" .= resultValue
              ]
      testWithApplication (pure app) $ \port -> do
        client <- newClient $ "http://127.0.0.1:" <> T.pack (show port)
        result <- readGatewayAttestationAtBlock profile sampleQuery client 42
        result `shouldBe` Right (sampleAttestation, validImplSlot, zeroSlot)
        methods <- readIORef observedMethods
        methods `shouldMatchList` ["eth_call", "eth_getStorageAt", "eth_getStorageAt"]

  describe "SecurityRpc agreed snapshot fast path" $ do
    it "completes in 1 RTT when both providers return identical latest headers, and falls back when heads differ" $ do
      nowSec <- floor <$> getPOSIXTime
      let mkHeader num h = object
            [ "number" .= quantity num
            , "hash" .= h
            , "timestamp" .= quantity nowSec
            , "baseFeePerGas" .= quantity 100_000_000
            ]
          serveHeader countRef latestHeader explicitHeaders req respond = do
            body <- strictRequestBody req
            let fields = case decode body of Just (Object values) -> values; _ -> KM.empty
                tag = case KM.lookup "params" fields of
                  Just (Array xs) -> case foldr (:) [] xs of (String t : _) -> t; _ -> ""
                  _ -> ""
            atomicModifyIORef' countRef $ \n -> (n + 1, ())
            let res = if tag == "latest" then latestHeader else fromMaybe Null (lookup tag explicitHeaders)
            respond $ responseLBS status200 [] $ encode $ object
              [ "jsonrpc" .= ("2.0" :: Text), "id" .= fromMaybe Null (KM.lookup "id" fields), "result" .= res ]
      -- Case 1: identical latest heads -> 1 call per provider
      c1 <- newIORef (0 :: Int)
      c2 <- newIORef (0 :: Int)
      let h100 = mkHeader 100 (hash 'a')
      testWithApplication (pure $ serveHeader c1 h100 []) $ \p1 ->
        testWithApplication (pure $ serveHeader c2 h100 []) $ \p2 -> do
          primary <- newClient $ "http://127.0.0.1:" <> T.pack (show p1)
          secondary <- newClient $ "http://127.0.0.1:" <> T.pack (show p2)
          agreed <- SecurityRpc.readAgreedLatestSecurityBlock primary secondary
          fmap SecurityRpc.sbhNumber agreed `shouldBe` Right 100
          readIORef c1 `shouldReturn` 1
          readIORef c2 `shouldReturn` 1
      -- Case 2: differing latest heads (101 vs 100) -> falls back to explicit 100 on both
      c3 <- newIORef (0 :: Int)
      c4 <- newIORef (0 :: Int)
      let h101 = mkHeader 101 (hash 'b')
      testWithApplication (pure $ serveHeader c3 h101 [(Paymaster.canonicalQuantity 100, h100)]) $ \p1 ->
        testWithApplication (pure $ serveHeader c4 h100 [(Paymaster.canonicalQuantity 100, h100)]) $ \p2 -> do
          primary <- newClient $ "http://127.0.0.1:" <> T.pack (show p1)
          secondary <- newClient $ "http://127.0.0.1:" <> T.pack (show p2)
          agreed <- SecurityRpc.readAgreedLatestSecurityBlock primary secondary
          fmap SecurityRpc.sbhNumber agreed `shouldBe` Right 100
          readIORef c3 `shouldReturn` 2
          readIORef c4 `shouldReturn` 2
  where
    checkMode mode expected =
      case parseKernelPrepareIntent profile (request mode) of
        Left failure -> expectationFailure $ show failure
        Right intent -> do
          piId intent `shouldBe` hash '8'
          piMode intent `shouldBe` expected
          piSender intent `shouldBe` address '6'
          piFactoryData intent `shouldBe` Nothing

    mustReject fields =
      case parseKernelPrepareIntent profile fields of
        Left _ -> pure ()
        Right _ -> expectationFailure "accepted an invalid Kernel preparation intent"

    checkQuote fields expected =
      case Paymaster.parsePackedUserOperation fields of
        Left reason -> expectationFailure $ T.unpack reason
        Right operation -> maxPrefund operation `shouldBe` expected

withSponsorRpc :: [[Text]] -> [(Text, Text)] -> IO (Either Policy.ProxyFailure (), [Text])
withSponsorRpc groups overrides = do
  calls <- newIORef []
  barriers <- forM groups $ \group -> do
    pending <- newIORef (length group)
    released <- newEmptyMVar
    pure (group, pending, released)
  let app request' respond = do
        body <- strictRequestBody request'
        let fields = case decode body of Just (Object values) -> values; _ -> KM.empty
            matches (_, method, params, _) =
              KM.lookup "method" fields == Just (String method) && KM.lookup "params" fields == Just params
        result <- case find matches sponsorRpcReads of
          Nothing -> pure Null
          Just (name, _, _, value) -> do
            atomicModifyIORef' calls $ \seen -> (name : seen, ())
            ready <- forM barriers $ \(group, pending, released) ->
              if name `elem` group then do
                remaining <- atomicModifyIORef' pending $ \count -> (count - 1, count - 1)
                when (remaining == 0) $ do
                  _ <- tryPutMVar released ()
                  pure ()
                isJust <$> timeout 2_000_000 (readMVar released)
              else pure True
            pure $ if and ready then String $ fromMaybe value (lookup name overrides) else Null
        respond $ responseLBS status200 [] $ encode $ object
          [ "jsonrpc" .= ("2.0" :: Text)
          , "id" .= fromMaybe Null (KM.lookup "id" fields)
          , "result" .= result
          ]
  testWithApplication (pure app) $ \port -> do
    client <- newClient $ "http://127.0.0.1:" <> T.pack (show port)
    result <- attestSponsorAt profile sponsorConfig client 42
    observed <- reverse <$> readIORef calls
    pure (result, observed)

sponsorConfig :: KernelSponsorshipConfig
sponsorConfig = KernelSponsorshipConfig
  { kscPaymaster = address '9'
  , kscPaymasterCodeHash = hexText $ keccak256 $ BS.pack [0x60, 0x00]
  , kscPolicyId = hash '6'
  , kscSignerAddress = address 'a'
  , kscKmsKeyId = ""
  , kscDeploymentBlock = 1
  , kscDeploymentBlockHash = hash '7'
  , kscMinDepositWei = 100
  , kscVerificationGasLimit = 100_000
  , kscValiditySeconds = 300
  , kscBudget = Db.KernelSponsorBudget 1 2 2 10 3 10 25
  , kscCanaryOwners = []
  , kscEnabled = True
  }

sponsorRpcReads :: [(Text, Text, Value, Text)]
sponsorRpcReads =
  ("eth_getCode", "eth_getCode", toJSON [String $ kscPaymaster sponsorConfig, block], "0x6000") :
  [ call (kscPaymaster sponsorConfig) name [] word | (name, word) <- constants ] <>
  [call (kpEntryPoint profile) "balanceOf(address)" [encodeAddress $ kscPaymaster sponsorConfig] (sponsorWord 100)]
  where
    block = quantity 42
    call target name args word = (name, "eth_call", toJSON [object ["to" .= target, "data" .= hexText (encodeCall name args)], block], word)
    constants =
      [ ("entryPoint()", hexText $ encodeAddress $ kpEntryPoint profile)
      , ("accountFactory()", hexText $ encodeAddress $ kpFactory profile)
      , ("accountImplementation()", hexText $ encodeAddress $ kpImplementation profile)
      , ("rootValidator()", hexText $ encodeAddress $ kpValidator profile)
      , ("sponsorSigner()", hexText $ encodeAddress $ kscSignerAddress sponsorConfig)
      , ("entryPointCodeHash()", kpEntryPointCodeHash profile)
      , ("accountFactoryCodeHash()", kpFactoryCodeHash profile)
      , ("accountImplementationCodeHash()", kpImplementationCodeHash profile)
      , ("rootValidatorCodeHash()", kpValidatorCodeHash profile)
      , ("approvedAccountCodeHash()", kpAccountCodeHash profile)
      , ("policyId()", kscPolicyId sponsorConfig)
      , ("paused()", sponsorWord 0)
      , ("maxSponsoredCost()", sponsorWord 1)
      , ("MAX_VALIDITY_WINDOW()", sponsorWord 330)
      ]

sponsorWord :: Integer -> Text
sponsorWord = hexText . encodeUint256

request :: Text -> KM.KeyMap Value
request mode = KM.fromList
  [ ("version", Number 1)
  , ("preparationId", String $ hash '8')
  , ("mode", String mode)
  , ("sender", String $ address '6')
  , ("callData", String $ hexText kernelCall)
  ]

kernelCall :: ByteString
kernelCall = encodeCall "execute(bytes32,bytes)"
  [ BS.replicate 32 0
  , encodeUint256 64
  , encodeUint256 56
  , BS.drop 12 (encodeAddress $ address '7') <> encodeUint256 0 <> BS.pack [1, 2, 3, 4] <> BS.replicate 8 0
  ]

ethQuote, sponsoredQuote :: KM.KeyMap Value
ethQuote = KM.fromList
  [ ("sender", String $ address '6')
  , ("nonce", String "0x0")
  , ("callData", String $ hexText kernelCall)
  , ("callGasLimit", quantity 20000)
  , ("verificationGasLimit", quantity 50000)
  , ("preVerificationGas", quantity 2000)
  , ("maxFeePerGas", quantity 5)
  , ("maxPriorityFeePerGas", quantity 2)
  ]
sponsoredQuote = KM.union (KM.fromList
  [ ("paymaster", String $ address '9')
  , ("paymasterVerificationGasLimit", quantity 25000)
  , ("paymasterPostOpGasLimit", quantity 0)
  , ("paymasterData", String "0x01")
  ]) ethQuote

quantity :: Integer -> Value
quantity = String . Paymaster.canonicalQuantity

profile :: KernelProfile
profile = KernelProfile "kernel-sepolia-direct-v1" 421614 kernelEntryPoint (hash '1')
  (address '2') (hash '2') (address '3') (hash '3') (address '4') (hash '4') (hash '5')

owner :: Text
owner = address '8'

address, hash :: Char -> Text
address digit = "0x" <> T.replicate 40 (T.singleton digit)
hash digit = "0x" <> T.replicate 64 (T.singleton digit)

hexText :: ByteString -> Text
hexText = ("0x" <>) . TE.decodeUtf8 . Base16.encode

policyTestConfig :: Config
policyTestConfig =
  Config
    { cfgRpcUrl = "https://eth-sepolia.example"
    , cfgRpcAuthToken = Nothing
    , cfgChainId = 11155111
    , cfgPort = 3001
    , cfgCorsOrigins = []
    , cfgDeployments = []
    , cfgDatabaseUrl = Nothing
    , cfgIndexerStartBlock = 0
    , cfgPythBenchmarksUrl = "https://benchmarks.pyth.network"
    , cfgPythHistoryUrl = "https://pyth.dourolabs.app/v1"
    , cfgPythHermesUrl = "https://hermes.pyth.network"
    , cfgPythApiKey = Nothing
    , cfgPythBackfillDays = 7
    , cfgPythSampleIntervalSeconds = 60
    , cfgPythLatestMaxAgeSeconds = 10
    , cfgPythIngestionEnabled = False
    , cfgPerpsCandleWriteMode = PerpsCandleWritesOff
    , cfgPerpsCandleReadMode = PerpsCandleReadsLegacy
    , cfgPerpsCandleReadIntervals = []
    , cfgPerpsCandleShadowSampleBps = 0
    , cfgPerpsCandleStrictCoverage = True
    , cfgPerpsCandleLatenessSeconds = 120
    , cfgPerpsCandleFinalizationGraceSeconds = 15
    , cfgPerpsRpcUrl = "https://arb-sepolia.example"
    , cfgPerpsRpcAuthToken = Nothing
    , cfgPerpsChainId = 421614
    , cfgPerpsSettlementToken = address '1'
    , cfgPerpsOrderRouter = address '2'
    , cfgPerpsOrderLifecycleBook = Nothing
    , cfgPerpsCfdEngine = address '3'
    , cfgPerpsCfdEngineLens = address '4'
    , cfgPerpsCfdEngineSettlementSidecar = address '5'
    , cfgPerpsMarginClearinghouse = address '6'
    , cfgPerpsPletherOracle = address '7'
    , cfgPerpsAccountLens = address '8'
    , cfgPerpsHousePool = address '9'
    , cfgPerpsSettlementMonitorLens = address 'a'
    , cfgPerpsIndexerStartBlock = 0
    , cfgVaultHistoryHousePoolAddress = address '1'
    , cfgVaultHistorySeniorVaultAddress = address '2'
    , cfgVaultHistoryJuniorVaultAddress = address '3'
    , cfgVaultHistoryDeploymentBlock = 0
    , cfgVaultHistoryConfirmations = 12
    , cfgInsightsCompetitionRules = july2026Competition
    , cfgInsightsCompetitionReleaseManifest =
        CompetitionReleaseManifest
          { crmReleaseId = "kernel-gateway-test"
          , crmChainId = 421614
          , crmSettlementToken = address '1'
          , crmOrderRouter = address '2'
          , crmMarginClearinghouse = address '6'
          , crmAccountLens = address '8'
          , crmCfdEngine = address '3'
          , crmCfdEngineLens = address '4'
          , crmSettlementSidecar = address '5'
          , crmPletherOracle = address '7'
          , crmIndexerStartBlock = 0
          }
    , cfgRegistrationConfig = Nothing
    , cfgFaucetGuardConfig = Nothing
    , cfgFaucetPrivateKey = Nothing
    , cfgTestnetMarginFundingEnabled = False
    , cfgKeeperPrivateKey = Nothing
    , cfgKeeperPollSeconds = 1
    , cfgKeeperIdlePollSeconds = 5
    , cfgKeeperMaxBatchSize = 20
    , cfgKeeperConfirmations = 1
    , cfgKeeperGasBufferBps = 2000
    , cfgKeeperFeeBufferBps = 2500
    , cfgLpSettlementMode = LpSettlementOff
    , cfgLpSettlementPrivateKey = Nothing
    , cfgLpSettlementSeniorVault = address '1'
    , cfgLpSettlementJuniorVault = address '2'
    , cfgLpSettlementPollSeconds = 15
    , cfgLpSettlementMaxDrainTransactions = 4
    , cfgLpSettlementPendingReplacementSeconds = 60
    , cfgLpSettlementMaxReplacements = 3
    , cfgLpSettlementMaxTxCostWei = 0
    }
