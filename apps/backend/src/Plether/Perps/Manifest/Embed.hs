{-# LANGUAGE TemplateHaskell #-}

-- | Embed the selected canonical release. Prepared metadata is buildable but can
-- never authorize perps requests or workers. Null pins become internal inactive
-- sentinels only; they are never written back to the release document.
module Plether.Perps.Manifest.Embed
  ( manifestText, manifestInteger, manifestSettlementText, manifestIsDeployed
  , manifestRawJson, mainnetCalendarEngine
  , settlementTokenField, releaseIsDeployed
  ) where

import Control.Monad (unless, forM_)
import Data.Aeson (Result (..), Value (..), eitherDecodeFileStrict', encode, fromJSON)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy.Char8 as LBS8
import Data.Char (isHexDigit)
import qualified Data.Text as T
import Language.Haskell.TH (Exp, Q, runIO)
import Language.Haskell.TH.Syntax (addDependentFile, lift)
import System.Directory (doesFileExist, makeAbsolute)
import System.Environment (lookupEnv)

manifestRoot :: Q Value
manifestRoot = do
  mOverride <- runIO $ lookupEnv "PLETHER_PERPS_RELEASE_MANIFEST"
  let defaultRepoPath = "../../config/perps/arbitrum-sepolia-v2.2.0.json"
      defaultDockerPath = "config/perps/arbitrum-sepolia-v2.2.0.json"
  path <- runIO $ case mOverride of
    Just configured | not (null configured) -> makeAbsolute configured
    _ -> do
      inRepository <- doesFileExist defaultRepoPath
      makeAbsolute $ if inRepository then defaultRepoPath else defaultDockerPath
  loadRelease path

loadRelease :: FilePath -> Q Value
loadRelease path = do
  addDependentFile path
  decoded <- runIO $ eitherDecodeFileStrict' path
  root <- either fail pure decoded
  _ <- either fail pure $ releaseIsDeployed root
  pure root

-- Only used to check the shared FX calendar on a test deployment which
-- has no governance holidays. Never change the selected release identity.
mainnetCalendarEngine :: Q Exp
mainnetCalendarEngine = do
  let path = "config/perps/arbitrum-one-v2.3.0.json"
  local <- runIO $ doesFileExist path
  root <- loadRelease =<< runIO (makeAbsolute $ if local then path else "../../" <> path)
  deployed <- either fail pure $ releaseIsDeployed root
  chain <- either fail pure $ fieldAt root ["network", "chainId"]
  unless (deployed && chain == Number 42161) $ fail "Invalid FX calendar release"
  case fieldAt root ["contracts", "cfdEngine", "address"] of
    Right (String address) -> lift $ T.unpack address
    _ -> fail "Missing FX calendar engine"

fieldAt :: Value -> [String] -> Either String Value
fieldAt value [] = Right value
fieldAt (Object object) (key : rest) =
  maybe (Left $ "Missing release manifest field: " <> key)
    (`fieldAt` rest) (KeyMap.lookup (Key.fromString key) object)
fieldAt _ fields = Left $ "Invalid release manifest path: " <> show fields

-- | Schema four is a breaking contract. No historical token-key adapters.
settlementTokenField :: Value -> String -> Either String Value
settlementTokenField root field = do
  schema <- fieldAt root ["schemaVersion"]
  unless (schema == Number 4) $ Left "Backend requires release schemaVersion 4"
  contracts <- fieldAt root ["contracts"]
  case contracts of
    Object object | KeyMap.member (Key.fromString "mockUsdc") object ->
      Left "Historical token entries cannot activate the current backend"
    _ -> pure ()
  fieldAt contracts ["settlementToken", field]

releaseIsDeployed :: Value -> Either String Bool
releaseIsDeployed root = do
  _ <- settlementTokenField root "address"
  chain <- fieldAt root ["network", "chainId"]
  case chain of
    Number 421614 ->
      forM_ [("name", String "Mock USDG"), ("symbol", String "USDG"), ("decimals", Number 6),
             ("isMock", Bool True), ("supportsReceiveWithAuthorization", Bool False), ("supportsBridgeFunding", Bool False)] $ \(key, expected) -> do
        actual <- fieldAt root ["settlementToken", key]
        unless (actual == expected) $ Left $ "Invalid MockUSDG metadata: " <> key
    Number 42161 -> do
      forM_ [("symbol", String "USDG"), ("decimals", Number 6), ("isMock", Bool False)] $ \(key, expected) -> do
        actual <- fieldAt root ["settlementToken", key]
        unless (actual == expected) $ Left $ "Invalid mainnet USDG metadata: " <> key
    _ -> Left "Unsupported perps chain"
  interface <- fieldAt root ["orderInterfaceVersion"]
  unless (interface == Number 3) $ Left "Unsupported perps order interface"
  phase <- fieldAt root ["release", "phase"]
  deployed <- case phase of
    String "prepared" -> Right False
    String value | value `elem` ["deployed", "seeded", "active"] -> Right True
    _ -> Left "Invalid perps release phase"
  contracts <- fieldAt root ["contracts"]
  forM_ ["settlementToken", "marginClearinghouse", "cfdEngine", "terminalNavBookV2", "cfdEnginePlanner", "cfdEnginePlanningReader", "cfdEngineSettlementSidecar", "cfdEngineAdmin", "housePoolRedemptionMathSidecar", "housePool", "cfdEngineProtocolLens", "seniorVault", "juniorVault", "cfdEngineAccountLens", "cfdEngineLens", "cfdEngineOpenQuoter", "cfdOrderAdmissionValidator", "cfdOrderPolicyEvaluator", "cfdClosePreview", "orderRouterExecutionSidecar", "orderRecoverySidecar", "pletherOracle", "orderRouterLiquidationBatchSidecar", "orderLifecycleBook", "orderRouter", "orderRouterAdmin", "positionProtectionBook", "perpsPublicLens", "settlementMonitorLens", "settlementMonitorLensSidecar", "emergencyPauseCoordinator"] $ \name -> do
    _ <- fieldAt root ["contracts", name, "address"]
    pure ()
  case contracts of
    Object entries -> forM_ (KeyMap.toList entries) $ \(key, _) ->
      forM_ [("address", 40), ("runtimeCodeHash", 64)] $ \(field, width) -> do
        value <- fieldAt root ["contracts", Key.toString key, field]
        unless (if deployed then validPin width value else value == Null) $
          Left $ "Invalid " <> Key.toString key <> " " <> field <> " for release phase"
    _ -> Left "Invalid contract pins"
  forM_ [["release", "deploymentBlock"], ["integration", "volumeHistoryStartTimestamp"]] $ \path -> do
    value <- fieldAt root path
    unless (if deployed then case fromJSON value :: Result Integer of {Success n -> n > 0; _ -> False} else value == Null) $
      Left $ "Invalid release boundary: " <> show path
  forM_ [["release", "version"], ["integration", "aaManifestVersion"], ["release", "sourceCommit"]] $ \path -> do
    value <- fieldAt root path
    unless (if deployed then case value of {String text -> not (T.null text); _ -> False} else value == Null) $
      Left $ "Invalid release identity: " <> show path
  pure deployed
 where
  validPin width (String value) =
    T.length value == width + 2 && T.take 2 value == "0x"
      && T.all isHexDigit (T.drop 2 value) && T.any (/= '0') (T.drop 2 value)
  validPin _ _ = False

manifestIsDeployed :: Q Exp
manifestIsDeployed = manifestRoot >>= either fail lift . releaseIsDeployed

manifestRawJson :: Q Exp
manifestRawJson = do
  root <- manifestRoot
  lift $ LBS8.unpack (encode root)

manifestSettlementText :: String -> Q Exp
manifestSettlementText field = manifestText ["contracts", "settlementToken", field]

manifestText :: [String] -> Q Exp
manifestText fields = do
  root <- manifestRoot
  value <- either fail pure $ fieldAt root fields
  case value of
    String text -> lift $ T.unpack text
    Null -> case reverse fields of
      "address" : _ -> lift ("0x" <> replicate 40 '0')
      "runtimeCodeHash" : _ -> lift ("0x" <> replicate 64 '0')
      _ -> lift ("" :: String)
    _ -> fail $ "Invalid manifest string: " <> show fields

manifestInteger :: [String] -> Q Exp
manifestInteger fields = do
  root <- manifestRoot
  value <- either fail pure $ fieldAt root fields
  case value of
    Null -> lift (0 :: Integer)
    _ -> case fromJSON value :: Result Integer of
      Error failure -> fail failure
      Success number -> lift number
