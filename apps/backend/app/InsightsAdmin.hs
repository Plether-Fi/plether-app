module Main (main) where

import qualified Plether.Perps.Manifest as Manifest

import Data.Aeson (eitherDecodeStrict', encode)
import qualified Data.ByteString.Lazy.Char8 as LBS8
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Plether.AA.Kernel (KernelProfile)
import Plether.AA.KernelGateway (KernelTradingAccountProof (..), loadKernelGatewayConfig, resolveOwnedKernelTradingAccount)
import Plether.AA.Policy (OwnedTradingAccountFailure (..))
import Plether.Config (Config (..), loadConfig)
import Plether.Database (DbPool, newDbPool, withDb)
import Plether.Database.Insights
  ( FinalizationCanonicalityTarget (..)
  , ParticipantRow (..)
  , applyCompetitionParticipantWalletRemaps
  , ensureInsightsSchema
  , finalizeCompetition
  , listCompetitionParticipants
  , setParticipantEligibility
  , stageCompetitionParticipantWalletRemap
  , upsertCompetitionParticipant
  )
import Plether.Database.Schema (ensureTestnetFaucetSchema)
import qualified Plether.Database.Insights.Registration as RegistrationDb
import Plether.Insights.Competition
  ( CompetitionRules (..)
  , competitionRulesForSlug
  , participantEligibilityFromText
  )
import Plether.Insights.DivisionsKernelMigration
  ( KernelMigrationSummary (..)
  , MigrationExecutionMode (..)
  , runDivisionsKernelV4Migration
  )
import Plether.Insights.DivisionsMainnetSeed
  ( MainnetSeedExport (..)
  , MainnetSeedMode (..)
  , MainnetSeedSummary (..)
  , exportSepoliaMainnetSeed
  , runDivisionsMainnetSeedDefault
  )
import Plether.Insights.Registration.Config (RegistrationConfig)
import Plether.Insights.Registration.Rotation
  ( RegistrationEmailRotationResult (..)
  , registrationKeyReferencePreflight
  , registrationKeyReferenceTotal
  , rotateRegistrationEmails
  )
import Plether.Ethereum.Client (EthClient, RpcClientOptions (..), newClientWithOptions)
import Plether.Ethereum.Rpc (RpcBlock (..), ethGetBlockByNumber)
import qualified Plether.Legal.TermsAcceptance as LegalTerms
import Plether.Referrals
  ( ReferralCodeRecord (..)
  , assignPartnerCode
  , listReferralCodesAdmin
  , setPartnerCodeActive
  , sourceFromText
  , sourceToText
  )
import qualified Plether.Referrals as Referrals
import Plether.Utils.Address (isValidAddress)
import System.Environment (getArgs, lookupEnv)
import Text.Read (readMaybe)

main :: IO ()
main = do
  Manifest.requireDeployedRelease
  args <- getArgs
  eConfig <- loadConfig
  case eConfig of
    Left err -> failWith $ "Configuration error: " <> err
    Right cfg ->
      case cfgDatabaseUrl cfg of
        Nothing -> failWith "DATABASE_URL is required for plether-insights-admin"
        Just databaseUrl -> do
          pool <- newDbPool databaseUrl
          perpsClient <-
            newClientWithOptions $
              RpcClientOptions (cfgPerpsRpcUrl cfg) (cfgPerpsRpcAuthToken cfg) "insights-admin"
          withDb pool LegalTerms.ensureSchema
          withDb pool Referrals.ensureSchema
          withDb pool ensureTestnetFaucetSchema
          withDb pool $ \conn ->
            ensureInsightsSchema
              conn
              (cfgInsightsCompetitionRules cfg)
              (cfgPerpsChainId cfg)
              (cfgPerpsOrderRouter cfg)
              (cfgPerpsSettlementToken cfg)
              (cfgPerpsMarginClearinghouse cfg)
              (cfgPerpsAccountLens cfg)
              (cfgInsightsCompetitionReleaseManifest cfg)
          case cfgRegistrationConfig cfg of
            Just _ -> withDb pool RegistrationDb.ensureRegistrationSchema
            Nothing -> pure ()
          runCommand pool perpsClient cfg (cfgRegistrationConfig cfg) args

runCommand :: DbPool -> EthClient -> Config -> Maybe RegistrationConfig -> [String] -> IO ()
runCommand pool perpsClient cfg registrationConfig = \case
  ["register", rawSlug, rawTraderReference, rawWallet] ->
    withCompetitionSlug rawSlug $ \slug -> register pool slug rawTraderReference rawWallet Nothing
  ["register", rawSlug, rawTraderReference, rawWallet, rawAlias] ->
    withCompetitionSlug rawSlug $ \slug -> register pool slug rawTraderReference rawWallet $ Just rawAlias
  ["stage-wallet-remap", rawSlug, rawTraderReference, rawOldWallet, rawNewWallet] ->
    withCompetitionSlug rawSlug $ \slug -> stageWalletRemap pool slug rawTraderReference rawOldWallet rawNewWallet
  ["stage-trading-account-remap", rawSlug, rawTraderReference, rawOldWallet] ->
    withCompetitionSlug rawSlug $ \slug -> stageTradingAccountRemap pool perpsClient cfg slug rawTraderReference rawOldWallet
  ["apply-wallet-remaps", rawSlug, rawExpectedCount, rawAppliedBy] ->
    withCompetitionSlug rawSlug $ \slug -> applyWalletRemaps pool slug rawExpectedCount rawAppliedBy
  ["review", rawSlug, rawWallet, rawStatus, rawReviewer] ->
    withCompetitionSlug rawSlug $ \slug -> review pool slug rawWallet rawStatus rawReviewer Nothing
  ["review", rawSlug, rawWallet, rawStatus, rawReviewer, rawReason] ->
    withCompetitionSlug rawSlug $ \slug -> review pool slug rawWallet rawStatus rawReviewer $ Just rawReason
  ["list", rawSlug] ->
    withCompetitionSlug rawSlug $ \slug -> do
      rows <- withDb pool $ \conn -> listCompetitionParticipants conn slug
      mapM_ printParticipant rows
  ["finalize", rawSlug, rawReviewer] ->
    withCompetitionSlug rawSlug $ \slug -> finalize pool perpsClient slug rawReviewer
  ["registration-key-preflight", rawKeyVersion] ->
    registrationKeyPreflight pool registrationConfig rawKeyVersion
  ["rotate-registration-email-key", rawOldVersion, rawExpectedCount] ->
    rotateRegistrationEmailKey pool registrationConfig rawOldVersion rawExpectedCount
  ["divisions-kernel-v4-preflight"] ->
    divisionsKernelV4Preflight pool perpsClient cfg
  ["divisions-kernel-v4-migrate", rawExpectedLinks, rawExpectedAccounts, rawAppliedBy] ->
    divisionsKernelV4Migrate pool perpsClient cfg rawExpectedLinks rawExpectedAccounts rawAppliedBy
  ["divisions-export-mainnet-seed", rawTransferKey] ->
    divisionsExportMainnetSeed pool cfg rawTransferKey
  [ "divisions-seed-mainnet-preflight"
    , rawTransferKey
    , rawEncryptedLinks
    , rawBadgesUrl
    , rawExpectedLinksSha
    , rawExpectedBadgesSha
    ] ->
      divisionsSeedMainnetPreflight
        pool
        perpsClient
        cfg
        rawTransferKey
        rawEncryptedLinks
        rawBadgesUrl
        rawExpectedLinksSha
        rawExpectedBadgesSha
  [ "divisions-seed-mainnet-apply"
    , rawTransferKey
    , rawEncryptedLinks
    , rawBadgesUrl
    , rawExpectedLinksSha
    , rawExpectedBadgesSha
    , rawExpectedLinks
    , rawExpectedAccounts
    , rawAppliedBy
    ] ->
      divisionsSeedMainnetApply
        pool
        perpsClient
        cfg
        rawTransferKey
        rawEncryptedLinks
        rawBadgesUrl
        rawExpectedLinksSha
        rawExpectedBadgesSha
        rawExpectedLinks
        rawExpectedAccounts
        rawAppliedBy
  ["referral-assign-partner-code", rawCode, rawMode, rawAddress] ->
    referralAssignPartnerCode pool perpsClient cfg rawCode rawMode rawAddress Nothing
  ["referral-assign-partner-code", rawCode, rawMode, rawAddress, rawLabel] ->
    referralAssignPartnerCode pool perpsClient cfg rawCode rawMode rawAddress (Just rawLabel)
  ["referral-list-codes"] ->
    referralListCodes pool cfg Nothing Nothing
  ["referral-list-codes", rawSource] ->
    referralListCodes pool cfg (Just rawSource) Nothing
  ["referral-list-codes", rawSource, rawWallet] ->
    referralListCodes pool cfg (Just rawSource) (Just rawWallet)
  ["referral-set-code-active", rawCode, rawActive] ->
    referralSetCodeActive pool cfg rawCode rawActive
  _ -> failWith usage

registrationKeyPreflight :: DbPool -> Maybe RegistrationConfig -> String -> IO ()
registrationKeyPreflight pool maybeConfig rawKeyVersion = do
  _ <- requireRegistrationConfig maybeConfig
  let keyVersion = T.strip $ T.pack rawKeyVersion
  if T.null keyVersion || T.length keyVersion > 64
    then failWith "KEY_VERSION must be a non-empty identifier of at most 64 characters"
    else do
      counts <- registrationKeyReferencePreflight pool keyVersion
      printKeyReferenceCounts counts

rotateRegistrationEmailKey
  :: DbPool
  -> Maybe RegistrationConfig
  -> String
  -> String
  -> IO ()
rotateRegistrationEmailKey pool maybeConfig rawOldVersion rawExpectedCount = do
  registrationConfig <- requireRegistrationConfig maybeConfig
  expectedCount <-
    case readMaybe rawExpectedCount of
      Just count | count > 0 -> pure count
      _ -> failWith "EXPECTED_COUNT must be a positive exact preflight count"
  result <-
    rotateRegistrationEmails
      pool
      registrationConfig
      (T.strip $ T.pack rawOldVersion)
      expectedCount
  case result of
    Left err -> failWith $ T.unpack err
    Right rotationResult -> do
      putStrLn $ "rotated_emails=" <> show (rerrRotatedEmails rotationResult)
      printKeyReferenceCounts $ rerrOldKeyReferences rotationResult

requireRegistrationConfig :: Maybe RegistrationConfig -> IO RegistrationConfig
requireRegistrationConfig =
  maybe
    (failWith "INSIGHTS_REGISTRATION_PROVISIONED=true and its complete private configuration are required")
    pure

printKeyReferenceCounts :: RegistrationDb.RegistrationKeyReferenceCounts -> IO ()
printKeyReferenceCounts counts = do
  putStrLn $ "email_references=" <> show (RegistrationDb.rkrcEmail counts)
  putStrLn $ "x_user_id_references=" <> show (RegistrationDb.rkrcXUserId counts)
  putStrLn $ "x_access_references=" <> show (RegistrationDb.rkrcXAccess counts)
  putStrLn $ "csrf_references=" <> show (RegistrationDb.rkrcCsrf counts)
  putStrLn $ "pkce_references=" <> show (RegistrationDb.rkrcPkce counts)
  putStrLn $ "wallet_message_references=" <> show (RegistrationDb.rkrcWalletMessage counts)
  putStrLn $ "total_references=" <> show (registrationKeyReferenceTotal counts)

loadKernelProfileEnv :: IO KernelProfile
loadKernelProfileEnv = do
  mRaw <- lookupEnv "AA_KERNEL_PROFILE_JSON"
  case mRaw of
    Nothing -> failWith "AA_KERNEL_PROFILE_JSON is required for Divisions Kernel v4 migration"
    Just raw ->
      case eitherDecodeStrict' (TE.encodeUtf8 $ T.pack raw) of
        Left err -> failWith $ "Invalid AA_KERNEL_PROFILE_JSON: " <> err
        Right profile -> pure profile

divisionsKernelV4Preflight :: DbPool -> EthClient -> Config -> IO ()
divisionsKernelV4Preflight pool perpsClient cfg = do
  profile <- loadKernelProfileEnv
  result <- runDivisionsKernelV4Migration pool perpsClient profile (cfgPerpsChainId cfg) MigrationPreflight
  case result of
    Left err -> failWith $ T.unpack err
    Right summary -> printKernelMigrationSummary summary

divisionsKernelV4Migrate :: DbPool -> EthClient -> Config -> String -> String -> String -> IO ()
divisionsKernelV4Migrate pool perpsClient cfg rawExpectedLinks rawExpectedAccounts rawAppliedBy = do
  expectedLinks <-
    case readMaybe rawExpectedLinks of
      Just n | n >= 0 -> pure n
      _ -> failWith "EXPECTED_LINKS must be a non-negative integer from preflight"
  expectedAccounts <-
    case readMaybe rawExpectedAccounts of
      Just n | n >= 0 -> pure n
      _ -> failWith "EXPECTED_ACCOUNTS must be a non-negative integer from preflight"
  let appliedBy = T.strip $ T.pack rawAppliedBy
  if T.null appliedBy
    then failWith "APPLIED_BY must not be empty"
    else do
      profile <- loadKernelProfileEnv
      result <-
        runDivisionsKernelV4Migration
          pool
          perpsClient
          profile
          (cfgPerpsChainId cfg)
          (MigrationApply expectedLinks expectedAccounts appliedBy)
      case result of
        Left err -> failWith $ T.unpack err
        Right summary -> printKernelMigrationSummary summary

printKernelMigrationSummary :: KernelMigrationSummary -> IO ()
printKernelMigrationSummary KernelMigrationSummary {..} = do
  putStrLn $ "pinned_block=" <> show kmsBlockNumber
  putStrLn $ "total_links=" <> show kmsTotalLinks
  putStrLn $ "links_to_migrate=" <> show kmsLinksToMigrate
  putStrLn $ "links_legacy_backfill=" <> show kmsLinksLegacyBackfill
  putStrLn $ "links_already_kernel=" <> show kmsLinksAlreadyKernel
  putStrLn $ "prior_week_wallets=" <> show kmsPriorWeekWallets
  putStrLn $ "simple_accounts_mapped=" <> show kmsSimpleAccountsMapped
  putStrLn $ "canary_accounts_merged=" <> show kmsCanaryMerged
  putStrLn $ "unmapped_prior_wallets=" <> show kmsUnmappedPriorWallets
  putStrLn $ "week8_already_corrected=" <> show kmsWeek8AlreadyCorrected
  putStrLn $ "week8_republished=" <> show kmsWeek8Republished
  putStrLn $ "week8_active_count=" <> show kmsWeek8ActiveCount
  putStrLn $ "week8_active_tier_changes=" <> show kmsWeek8ActiveTierChanges
  putStrLn $ "week9_present=" <> show kmsWeek9Present
  putStrLn $ "week9_already_corrected=" <> show kmsWeek9AlreadyCorrected
  putStrLn $ "week9_republished=" <> show kmsWeek9Republished
  putStrLn $ "week9_active_tier_changes=" <> show kmsWeek9ActiveTierChanges
  putStrLn $ "dec6_reassigned_to_v22=" <> show kmsDec6ReassignedToV22

divisionsExportMainnetSeed :: DbPool -> Config -> String -> IO ()
divisionsExportMainnetSeed pool cfg rawTransferKey = do
  result <- exportSepoliaMainnetSeed pool (cfgPerpsChainId cfg) (T.pack rawTransferKey)
  case result of
    Left err -> failWith $ T.unpack err
    Right MainnetSeedExport {..} -> do
      putStrLn $ "links_count=" <> show mseLinksCount
      putStrLn $ "badges_count=" <> show mseBadgesCount
      putStrLn $ "links_sha256=" <> T.unpack mseLinksSha256
      putStrLn $ "badges_sha256=" <> T.unpack mseBadgesSha256
      putStrLn $ "encrypted_links_sha256=" <> T.unpack mseEncryptedLinksSha256
      let chunks = chunkText 1800 mseEncryptedLinksB64Url
      putStrLn $ "encrypted_links_chunks=" <> show (length chunks)
      mapM_
        (\(idx, chunk) -> putStrLn $ "encrypted_links_chunk_" <> show (idx :: Int) <> "=" <> T.unpack chunk)
        (zip [1 ..] chunks)
  where
    chunkText n txt
      | T.null txt = []
      | otherwise = let (h, t) = T.splitAt n txt in h : chunkText n t

divisionsSeedMainnetPreflight
  :: DbPool
  -> EthClient
  -> Config
  -> String
  -> String
  -> String
  -> String
  -> String
  -> IO ()
divisionsSeedMainnetPreflight pool perpsClient cfg rawTransferKey rawEncryptedLinks rawBadgesUrl rawExpectedLinksSha rawExpectedBadgesSha = do
  profile <- loadKernelProfileEnv
  result <-
    runDivisionsMainnetSeedDefault
      pool
      perpsClient
      profile
      (cfgPerpsChainId cfg)
      (T.pack rawTransferKey)
      (T.pack rawEncryptedLinks)
      (T.pack rawBadgesUrl)
      (T.pack rawExpectedLinksSha)
      (T.pack rawExpectedBadgesSha)
      SeedPreflight
  case result of
    Left err -> failWith $ T.unpack err
    Right summary -> printMainnetSeedSummary summary

divisionsSeedMainnetApply
  :: DbPool
  -> EthClient
  -> Config
  -> String
  -> String
  -> String
  -> String
  -> String
  -> String
  -> String
  -> String
  -> IO ()
divisionsSeedMainnetApply pool perpsClient cfg rawTransferKey rawEncryptedLinks rawBadgesUrl rawExpectedLinksSha rawExpectedBadgesSha rawExpectedLinks rawExpectedAccounts rawAppliedBy = do
  expectedLinks <-
    case readMaybe rawExpectedLinks of
      Just n | n >= 0 -> pure n
      _ -> failWith "EXPECTED_LINKS must be a non-negative integer from preflight"
  expectedAccounts <-
    case readMaybe rawExpectedAccounts of
      Just n | n >= 0 -> pure n
      _ -> failWith "EXPECTED_ACCOUNTS must be a non-negative integer from preflight"
  let appliedBy = T.strip $ T.pack rawAppliedBy
  if T.null appliedBy
    then failWith "APPLIED_BY must not be empty"
    else do
      profile <- loadKernelProfileEnv
      result <-
        runDivisionsMainnetSeedDefault
          pool
          perpsClient
          profile
          (cfgPerpsChainId cfg)
          (T.pack rawTransferKey)
          (T.pack rawEncryptedLinks)
          (T.pack rawBadgesUrl)
          (T.pack rawExpectedLinksSha)
          (T.pack rawExpectedBadgesSha)
          (SeedApply expectedLinks expectedAccounts appliedBy)
      case result of
        Left err -> failWith $ T.unpack err
        Right summary -> printMainnetSeedSummary summary

printMainnetSeedSummary :: MainnetSeedSummary -> IO ()
printMainnetSeedSummary MainnetSeedSummary {..} = do
  putStrLn $ "pinned_block=" <> show mssPinnedBlock
  putStrLn $ "baseline_block=" <> show mssBaselineBlock
  putStrLn $ "closing_block=" <> show mssClosingBlock
  putStrLn $ "links_total=" <> show mssLinksTotal
  putStrLn $ "links_inserted=" <> show mssLinksInserted
  putStrLn $ "links_already_present=" <> show mssLinksAlreadyPresent
  putStrLn $ "badges_count=" <> show mssBadgesCount
  putStrLn $ "publication_already_seeded=" <> show mssPublicationAlreadySeeded
  putStrLn $ "publication_seeded=" <> show mssPublicationSeeded
  putStrLn $ "links_sha256=" <> T.unpack mssLinksSha256
  putStrLn $ "badges_sha256=" <> T.unpack mssBadgesSha256

register :: DbPool -> T.Text -> String -> String -> Maybe String -> IO ()
register pool slug rawTraderReference rawWallet rawAlias = do
  let wallet = T.pack rawWallet
      traderReference = T.strip $ T.pack rawTraderReference
      alias = T.pack <$> rawAlias
  if T.null traderReference
    then failWith "TRADER_REFERENCE must be a non-empty opaque registration identifier"
    else if not $ isValidAddress wallet
    then failWith $ "Invalid Ethereum address: " <> rawWallet
    else do
      result <- withDb pool $ \conn ->
        upsertCompetitionParticipant
          conn
          slug
          traderReference
          wallet
          alias
      case result of
        Left err -> failWith $ T.unpack err
        Right () -> putStrLn $ "Registered " <> T.unpack (canonicalAddress wallet)

stageWalletRemap :: DbPool -> T.Text -> String -> String -> String -> IO ()
stageWalletRemap pool slug rawTraderReference rawOldWallet rawNewWallet = do
  let traderReference = T.strip $ T.pack rawTraderReference
      oldWallet = T.pack rawOldWallet
      newWallet = T.pack rawNewWallet
  if T.null traderReference
    then failWith "TRADER_REFERENCE must be a non-empty opaque registration identifier"
    else if not $ isValidAddress oldWallet
      then failWith "OLD_WALLET must be a valid Ethereum address"
      else if not $ isValidAddress newWallet
        then failWith "NEW_WALLET must be a valid Ethereum address"
        else do
          result <- withDb pool $ \conn ->
            stageCompetitionParticipantWalletRemap
              conn
              slug
              traderReference
              oldWallet
              newWallet
          case result of
            Left err -> failWith $ T.unpack err
            Right () -> putStrLn "Staged participant wallet remap"

stageTradingAccountRemap :: DbPool -> EthClient -> Config -> T.Text -> String -> String -> IO ()
stageTradingAccountRemap pool perpsClient cfg slug rawTraderReference rawOldWallet = do
  let traderReference = T.strip $ T.pack rawTraderReference
      oldWallet = T.pack rawOldWallet
  if T.null traderReference
    then failWith "TRADER_REFERENCE must be a non-empty opaque registration identifier"
    else if not $ isValidAddress oldWallet
      then failWith "OLD_WALLET must be a valid Ethereum address"
      else do
        kernelResult <- loadKernelGatewayConfig
        gateway <- case kernelResult of
          Left err -> failWith $ "Kernel AA configuration error: " <> T.unpack err
          Right Nothing -> failWith "Kernel AA configuration is required for stage-trading-account-remap"
          Right (Just gw) -> pure gw
        resolved <- resolveOwnedKernelTradingAccount gateway cfg perpsClient oldWallet
        case resolved of
          Left OwnerWalletIsContract -> failWith "Trading Account resolution failed: owner wallet is a contract"
          Left OwnedTradingAccountProofUnavailable -> failWith "Trading Account resolution failed: proof unavailable"
          Right proof -> do
            let newWallet = ktapAddress proof
            result <- withDb pool $ \conn ->
              stageCompetitionParticipantWalletRemap
                conn
                slug
                traderReference
                oldWallet
                newWallet
            case result of
              Left err -> failWith $ T.unpack err
              Right () -> putStrLn "Staged Trading Account remap"

applyWalletRemaps :: DbPool -> T.Text -> String -> String -> IO ()
applyWalletRemaps pool slug rawExpectedCount rawAppliedBy = do
  let appliedBy = T.strip $ T.pack rawAppliedBy
  case readMaybe rawExpectedCount of
    Nothing -> failWith "EXPECTED_COUNT must be a positive integer"
    Just expectedCount
      | expectedCount <= 0 -> failWith "EXPECTED_COUNT must be a positive integer"
      | T.null appliedBy -> failWith "APPLIED_BY must not be empty"
      | otherwise -> do
          result <- withDb pool $ \conn ->
            applyCompetitionParticipantWalletRemaps
              conn
              slug
              expectedCount
              appliedBy
          case result of
            Left err -> failWith $ T.unpack err
            Right () -> putStrLn $ "Applied " <> show expectedCount <> " participant wallet remaps"

review
  :: DbPool
  -> T.Text
  -> String
  -> String
  -> String
  -> Maybe String
  -> IO ()
review pool slug rawWallet rawStatus rawReviewer rawReason = do
  let wallet = T.pack rawWallet
      status = participantEligibilityFromText $ T.pack rawStatus
      reviewer = T.strip $ T.pack rawReviewer
      publicReason = normalizeOptionalText $ T.pack <$> rawReason
  if not $ isValidAddress wallet
    then failWith $ "Invalid Ethereum address: " <> rawWallet
    else if T.null reviewer
      then failWith "REVIEWER must not be empty"
    else case status of
      Nothing -> failWith "Status must be pending, eligible, under_review, or ineligible"
      Just parsedStatus -> do
        changed <-
          withDb pool $ \conn ->
            setParticipantEligibility
              conn
              slug
              wallet
              parsedStatus
              publicReason
              reviewer
        if changed
          then putStrLn $ "Updated review status for " <> T.unpack (T.toLower wallet)
          else failWith "Participant was not found, the competition is finalized, or an eligible review is blocked by integrity flags; run list for the private flag summary"

finalize :: DbPool -> EthClient -> T.Text -> String -> IO ()
finalize pool perpsClient slug rawReviewer = do
  let reviewer = T.strip $ T.pack rawReviewer
  if T.null reviewer
    then failWith "REVIEWER must not be empty"
    else do
      result <- withDb pool $ \conn ->
        finalizeCompetition conn slug reviewer $ verifyFinalizationCanonicality perpsClient
      case result of
        Left err -> failWith $ "Competition is not ready to finalize: " <> T.unpack err
        Right () -> putStrLn "Competition standings finalized"

verifyFinalizationCanonicality
  :: EthClient
  -> FinalizationCanonicalityTarget
  -> IO (Either T.Text ())
verifyFinalizationCanonicality client target =
  verifyBlocks
    [ ("start boundary", fctStartBlock target, fctStartBlockHash target)
    , ("baseline", fctBaselineBlock target, fctBaselineBlockHash target)
    , ("score cutoff", fctScoreCutoffBlock target, fctScoreCutoffBlockHash target)
    , ("indexer cursor", fctIndexerBlock target, fctIndexerBlockHash target)
    ]
  where
    verifyBlocks [] = verifyBlock "indexer cursor (stability recheck)" (fctIndexerBlock target) (fctIndexerBlockHash target)
    verifyBlocks ((label, blockNumber, expectedHash) : rest) =
      verifyBlock label blockNumber expectedHash >>= \case
        Left err -> pure $ Left err
        Right () -> verifyBlocks rest

    verifyBlock label blockNumber expectedHash = do
      result <- ethGetBlockByNumber client blockNumber
      pure $ case result of
        Left err -> Left $ label <> " RPC lookup failed: " <> T.pack (show err)
        Right block
          | T.toLower (rpcBlockHash block) /= T.toLower expectedHash ->
              Left $ label <> " block hash no longer matches the canonical chain"
          | otherwise -> Right ()

normalizeOptionalText :: Maybe T.Text -> Maybe T.Text
normalizeOptionalText value =
  case T.strip <$> value of
    Just normalized | not (T.null normalized) -> Just normalized
    _ -> Nothing

canonicalAddress :: T.Text -> T.Text
canonicalAddress value =
  let normalized = T.toLower $ T.strip value
   in if "0x" `T.isPrefixOf` normalized then normalized else "0x" <> normalized

printParticipant :: ParticipantRow -> IO ()
printParticipant ParticipantRow {..} =
  putStrLn $
    T.unpack iprWallet
      <> maybe "" (("\t" <>) . T.unpack) iprAlias
      <> "\t"
      <> T.unpack iprEligibilityStatus
      <> maybe "" (("\t" <>) . T.unpack) iprEligibilityReason
      <> "\tintegrity_flags="
      <> LBS8.unpack (encode iprIntegrityFlags)

withCompetitionSlug :: String -> (T.Text -> IO a) -> IO a
withCompetitionSlug rawSlug action =
  case competitionRulesForSlug $ T.pack rawSlug of
    Nothing -> failWith $ "Unknown versioned competition slug: " <> rawSlug
    Just rules -> action $ crSlug rules

failWith :: String -> IO a
failWith message = ioError $ userError message

referralAssignPartnerCode
  :: DbPool
  -> EthClient
  -> Config
  -> String
  -> String
  -> String
  -> Maybe String
  -> IO ()
referralAssignPartnerCode pool perpsClient cfg rawCode rawMode rawAddress mRawLabel = do
  let codeText = T.pack rawCode
      addrText = canonicalAddress $ T.pack rawAddress
      mLabelText = normalizeOptionalText (T.pack <$> mRawLabel)
  if not (isValidAddress addrText)
    then failWith $ "Wallet address is invalid: " <> rawAddress
    else do
      (mOwner, tradingAccount) <- case rawMode of
        "trading" -> pure (Nothing, addrText)
        "owner" -> do
          eGateway <- loadKernelGatewayConfig
          case eGateway of
            Left err -> failWith $ "Kernel gateway configuration error: " <> T.unpack err
            Right Nothing -> failWith "Kernel gateway is not configured; pass mode 'trading' with the Kernel Trading Account address instead."
            Right (Just kernel) -> do
              resolved <- resolveOwnedKernelTradingAccount kernel cfg perpsClient addrText
              case resolved of
                Left OwnerWalletIsContract ->
                  failWith "Owner wallet is a smart contract; pass mode 'trading' with the partner wallet address directly."
                Left OwnedTradingAccountProofUnavailable ->
                  failWith "Unable to verify Kernel Trading Account ownership from RPC right now."
                Right proof ->
                  pure (Just addrText, ktapAddress proof)
        _ -> failWith "MODE must be 'owner' or 'trading'."
      result <- withDb pool $ \conn ->
        assignPartnerCode conn (cfgPerpsChainId cfg) codeText mOwner tradingAccount mLabelText
      case result of
        Left err -> failWith $ T.unpack err
        Right ReferralCodeRecord {..} ->
          putStrLn $
            "Assigned partner referral code: code="
              <> T.unpack rcrCode
              <> " chain_id="
              <> show rcrChainId
              <> " trading_account="
              <> T.unpack rcrReferrerTradingAccount
              <> maybe "" ((" owner_wallet=" <>) . T.unpack) rcrReferrerOwnerWallet
              <> maybe "" ((" partner_label=" <>) . T.unpack) rcrPartnerLabel

referralListCodes :: DbPool -> Config -> Maybe String -> Maybe String -> IO ()
referralListCodes pool cfg mRawSource mRawWallet = do
  mSource <- case mRawSource of
    Nothing -> pure Nothing
    Just "all" -> pure Nothing
    Just raw ->
      case sourceFromText (T.pack raw) of
        Just src -> pure (Just src)
        Nothing -> failWith "SOURCE must be 'all', 'partner', or 'self_service'."
  let mWallet = fmap (canonicalAddress . T.pack) mRawWallet
  rows <- withDb pool $ \conn -> listReferralCodesAdmin conn (cfgPerpsChainId cfg) mSource mWallet
  mapM_ printRow rows
  where
    printRow (ReferralCodeRecord {..}, assignedCnt, pendingCnt) =
      putStrLn $
        T.unpack rcrCode
          <> "\tsource="
          <> T.unpack (sourceToText rcrSource)
          <> "\tactive="
          <> show rcrActive
          <> "\ttrading_account="
          <> T.unpack rcrReferrerTradingAccount
          <> maybe "" (("\tpartner_label=" <>) . T.unpack) rcrPartnerLabel
          <> "\tassigned="
          <> show assignedCnt
          <> "\tpending="
          <> show pendingCnt

referralSetCodeActive :: DbPool -> Config -> String -> String -> IO ()
referralSetCodeActive pool cfg rawCode rawActive = do
  isActive <- case rawActive of
    "true" -> pure True
    "false" -> pure False
    _ -> failWith "ACTIVE must be 'true' or 'false'."
  result <- withDb pool $ \conn -> setPartnerCodeActive conn (cfgPerpsChainId cfg) (T.pack rawCode) isActive
  case result of
    Left err -> failWith $ T.unpack err
    Right ReferralCodeRecord {..} ->
      putStrLn $
        "Updated partner referral code: code="
          <> T.unpack rcrCode
          <> " active="
          <> show rcrActive

usage :: String
usage =
  unlines
    [ "Usage:"
    , "  plether-insights-admin register COMPETITION_SLUG TRADER_REFERENCE WALLET [ALIAS]"
    , "  plether-insights-admin stage-wallet-remap COMPETITION_SLUG TRADER_REFERENCE OLD_WALLET NEW_WALLET"
    , "  plether-insights-admin stage-trading-account-remap COMPETITION_SLUG TRADER_REFERENCE OLD_WALLET"
    , "  plether-insights-admin apply-wallet-remaps COMPETITION_SLUG EXPECTED_COUNT APPLIED_BY"
    , "  plether-insights-admin review COMPETITION_SLUG WALLET STATUS REVIEWER [PUBLIC_REASON]"
    , "  plether-insights-admin finalize COMPETITION_SLUG REVIEWER"
    , "  plether-insights-admin list COMPETITION_SLUG"
    , "  plether-insights-admin registration-key-preflight KEY_VERSION"
    , "  plether-insights-admin rotate-registration-email-key OLD_VERSION EXPECTED_COUNT"
    , "  plether-insights-admin divisions-kernel-v4-preflight"
    , "  plether-insights-admin divisions-kernel-v4-migrate EXPECTED_LINKS EXPECTED_ACCOUNTS APPLIED_BY"
    , "  plether-insights-admin divisions-export-mainnet-seed TRANSFER_KEY_B64"
    , "  plether-insights-admin divisions-seed-mainnet-preflight TRANSFER_KEY_B64 ENCRYPTED_LINKS_B64 BADGES_URL EXPECTED_LINKS_SHA256 EXPECTED_BADGES_SHA256"
    , "  plether-insights-admin divisions-seed-mainnet-apply TRANSFER_KEY_B64 ENCRYPTED_LINKS_B64 BADGES_URL EXPECTED_LINKS_SHA256 EXPECTED_BADGES_SHA256 EXPECTED_LINKS EXPECTED_ACCOUNTS APPLIED_BY"
    , "  plether-insights-admin referral-assign-partner-code CODE (owner|trading) ADDRESS [PARTNER_LABEL]"
    , "  plether-insights-admin referral-list-codes [all|partner|self_service] [WALLET]"
    , "  plether-insights-admin referral-set-code-active CODE (true|false)"
    , ""
    , "TRADER_REFERENCE is private and is never printed by list. PUBLIC_REASON is exposed by the public API."
    ]
