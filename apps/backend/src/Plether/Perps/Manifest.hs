{-# LANGUAGE TemplateHaskell #-}

-- | The checked-in release manifest is the single source of deployed identities.
module Plether.Perps.Manifest
  ( releaseIsDeployed
  , requireDeployedRelease
  , releaseChainId
  , releaseVersion
  , releaseDeploymentBlock
  , releaseVolumeHistoryStartTimestamp
  , releaseAaManifestVersion
  , settlementTokenAddress
  , settlementTokenCodeHash
  , marginClearinghouseAddress
  , marginClearinghouseCodeHash
  , cfdEngineAddress
  , cfdEngineCodeHash
  , cfdEnginePlanningReaderAddress
  , cfdEnginePlanningReaderCodeHash
  , housePoolAddress
  , housePoolCodeHash
  , seniorVaultAddress
  , seniorVaultCodeHash
  , juniorVaultAddress
  , juniorVaultCodeHash
  , cfdOrderAdmissionValidatorAddress
  , cfdOrderAdmissionValidatorCodeHash
  , cfdOrderPolicyEvaluatorAddress
  , cfdOrderPolicyEvaluatorCodeHash
  , orderLifecycleBookAddress
  , orderLifecycleBookCodeHash
  , orderRouterAddress
  , orderRouterCodeHash
  , positionProtectionBookAddress
  , positionProtectionBookCodeHash
  , perpsPublicLensAddress
  , perpsPublicLensCodeHash
  , cfdEngineLensAddress
  , cfdEngineLensCodeHash
  , cfdEngineProtocolLensAddress
  , cfdEngineProtocolLensCodeHash
  , cfdEngineAccountLensAddress
  , cfdEngineAccountLensCodeHash
  , cfdEngineSettlementSidecarAddress
  , cfdEngineSettlementSidecarCodeHash
  , pletherOracleAddress
  , pletherOracleCodeHash
  , settlementMonitorLensAddress
  , settlementMonitorLensCodeHash
  , settlementMonitorLensSidecarAddress
  , settlementMonitorLensSidecarCodeHash
  , emergencyPauseCoordinatorAddress
  , emergencyPauseCoordinatorCodeHash
  , manifestValue
  ) where

import Data.Aeson (Value (Null), decodeStrict')
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Control.Monad (unless)
import Plether.Perps.Manifest.Embed (manifestInteger, manifestRawJson, manifestText, manifestSettlementText, manifestIsDeployed)

-- | Internal pins below are unusable until a deployed release has been verified.
releaseIsDeployed :: Bool
releaseIsDeployed = $(manifestIsDeployed)

requireDeployedRelease :: IO ()
requireDeployedRelease = unless releaseIsDeployed $
  fail "Perps release is prepared; a verified schema-four deployment is required"

releaseChainId :: Integer
releaseChainId = $(manifestInteger ["network", "chainId"])

releaseVersion :: Text
releaseVersion = $(manifestText ["release", "version"])

releaseDeploymentBlock :: Integer
releaseDeploymentBlock = $(manifestInteger ["release", "deploymentBlock"])

releaseVolumeHistoryStartTimestamp :: Integer
releaseVolumeHistoryStartTimestamp = $(manifestInteger ["integration", "volumeHistoryStartTimestamp"])

releaseAaManifestVersion :: Text
releaseAaManifestVersion = $(manifestText ["integration", "aaManifestVersion"])

settlementTokenAddress :: Text
settlementTokenAddress = $(manifestSettlementText "address")

settlementTokenCodeHash :: Text
settlementTokenCodeHash = $(manifestSettlementText "runtimeCodeHash")

marginClearinghouseAddress :: Text
marginClearinghouseAddress = $(manifestText ["contracts", "marginClearinghouse", "address"])

marginClearinghouseCodeHash :: Text
marginClearinghouseCodeHash = $(manifestText ["contracts", "marginClearinghouse", "runtimeCodeHash"])

cfdEngineAddress :: Text
cfdEngineAddress = $(manifestText ["contracts", "cfdEngine", "address"])

cfdEngineCodeHash :: Text
cfdEngineCodeHash = $(manifestText ["contracts", "cfdEngine", "runtimeCodeHash"])

cfdEnginePlanningReaderAddress :: Text
cfdEnginePlanningReaderAddress = $(manifestText ["contracts", "cfdEnginePlanningReader", "address"])

cfdEnginePlanningReaderCodeHash :: Text
cfdEnginePlanningReaderCodeHash = $(manifestText ["contracts", "cfdEnginePlanningReader", "runtimeCodeHash"])

housePoolAddress :: Text
housePoolAddress = $(manifestText ["contracts", "housePool", "address"])

housePoolCodeHash :: Text
housePoolCodeHash = $(manifestText ["contracts", "housePool", "runtimeCodeHash"])

seniorVaultAddress :: Text
seniorVaultAddress = $(manifestText ["contracts", "seniorVault", "address"])

seniorVaultCodeHash :: Text
seniorVaultCodeHash = $(manifestText ["contracts", "seniorVault", "runtimeCodeHash"])

juniorVaultAddress :: Text
juniorVaultAddress = $(manifestText ["contracts", "juniorVault", "address"])

juniorVaultCodeHash :: Text
juniorVaultCodeHash = $(manifestText ["contracts", "juniorVault", "runtimeCodeHash"])

cfdOrderAdmissionValidatorAddress :: Text
cfdOrderAdmissionValidatorAddress = $(manifestText ["contracts", "cfdOrderAdmissionValidator", "address"])

cfdOrderAdmissionValidatorCodeHash :: Text
cfdOrderAdmissionValidatorCodeHash = $(manifestText ["contracts", "cfdOrderAdmissionValidator", "runtimeCodeHash"])

cfdOrderPolicyEvaluatorAddress :: Text
cfdOrderPolicyEvaluatorAddress = $(manifestText ["contracts", "cfdOrderPolicyEvaluator", "address"])

cfdOrderPolicyEvaluatorCodeHash :: Text
cfdOrderPolicyEvaluatorCodeHash = $(manifestText ["contracts", "cfdOrderPolicyEvaluator", "runtimeCodeHash"])

orderLifecycleBookAddress :: Text
orderLifecycleBookAddress = $(manifestText ["contracts", "orderLifecycleBook", "address"])

orderLifecycleBookCodeHash :: Text
orderLifecycleBookCodeHash = $(manifestText ["contracts", "orderLifecycleBook", "runtimeCodeHash"])

orderRouterAddress :: Text
orderRouterAddress = $(manifestText ["contracts", "orderRouter", "address"])

orderRouterCodeHash :: Text
orderRouterCodeHash = $(manifestText ["contracts", "orderRouter", "runtimeCodeHash"])

positionProtectionBookAddress :: Text
positionProtectionBookAddress = $(manifestText ["contracts", "positionProtectionBook", "address"])

positionProtectionBookCodeHash :: Text
positionProtectionBookCodeHash = $(manifestText ["contracts", "positionProtectionBook", "runtimeCodeHash"])

perpsPublicLensAddress :: Text
perpsPublicLensAddress = $(manifestText ["contracts", "perpsPublicLens", "address"])

perpsPublicLensCodeHash :: Text
perpsPublicLensCodeHash = $(manifestText ["contracts", "perpsPublicLens", "runtimeCodeHash"])

cfdEngineLensAddress :: Text
cfdEngineLensAddress = $(manifestText ["contracts", "cfdEngineLens", "address"])

cfdEngineLensCodeHash :: Text
cfdEngineLensCodeHash = $(manifestText ["contracts", "cfdEngineLens", "runtimeCodeHash"])

cfdEngineProtocolLensAddress :: Text
cfdEngineProtocolLensAddress = $(manifestText ["contracts", "cfdEngineProtocolLens", "address"])

cfdEngineProtocolLensCodeHash :: Text
cfdEngineProtocolLensCodeHash = $(manifestText ["contracts", "cfdEngineProtocolLens", "runtimeCodeHash"])

cfdEngineAccountLensAddress :: Text
cfdEngineAccountLensAddress = $(manifestText ["contracts", "cfdEngineAccountLens", "address"])

cfdEngineAccountLensCodeHash :: Text
cfdEngineAccountLensCodeHash = $(manifestText ["contracts", "cfdEngineAccountLens", "runtimeCodeHash"])

cfdEngineSettlementSidecarAddress :: Text
cfdEngineSettlementSidecarAddress = $(manifestText ["contracts", "cfdEngineSettlementSidecar", "address"])

cfdEngineSettlementSidecarCodeHash :: Text
cfdEngineSettlementSidecarCodeHash = $(manifestText ["contracts", "cfdEngineSettlementSidecar", "runtimeCodeHash"])

pletherOracleAddress :: Text
pletherOracleAddress = $(manifestText ["contracts", "pletherOracle", "address"])

pletherOracleCodeHash :: Text
pletherOracleCodeHash = $(manifestText ["contracts", "pletherOracle", "runtimeCodeHash"])

settlementMonitorLensAddress :: Text
settlementMonitorLensAddress = $(manifestText ["contracts", "settlementMonitorLens", "address"])

settlementMonitorLensCodeHash :: Text
settlementMonitorLensCodeHash = $(manifestText ["contracts", "settlementMonitorLens", "runtimeCodeHash"])

settlementMonitorLensSidecarAddress :: Text
settlementMonitorLensSidecarAddress = $(manifestText ["contracts", "settlementMonitorLensSidecar", "address"])

settlementMonitorLensSidecarCodeHash :: Text
settlementMonitorLensSidecarCodeHash = $(manifestText ["contracts", "settlementMonitorLensSidecar", "runtimeCodeHash"])

emergencyPauseCoordinatorAddress :: Text
emergencyPauseCoordinatorAddress = $(manifestText ["contracts", "emergencyPauseCoordinator", "address"])

emergencyPauseCoordinatorCodeHash :: Text
emergencyPauseCoordinatorCodeHash = $(manifestText ["contracts", "emergencyPauseCoordinator", "runtimeCodeHash"])

manifestValue :: Value
manifestValue = fromMaybe Null $ decodeStrict' $ TE.encodeUtf8 $ T.pack $(manifestRawJson)
