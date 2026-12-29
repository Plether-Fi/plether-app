module Plether.Referrals.DatabaseSpec (referralsDatabaseSpec) where

import Control.Concurrent.Async (concurrently)
import Control.Exception (bracket)
import Control.Monad (void)
import Data.Aeson (encode, object, (.=))
import qualified Data.ByteString.Lazy as LBS
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (UTCTime, addUTCTime, getCurrentTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Database.PostgreSQL.Simple (Connection, Only (..), close, connectPostgreSQL, execute, execute_)
import Plether.Database (DbPool, destroyDbPool, newDbPool, withDb)
import Plether.Insights.Divisions (mainnetSeedWeekStart, mainnetV23OrderRouter)
import Plether.Insights.DivisionsLive (ensureDivisionsLiveSchemaForChain)
import Plether.Legal.TermsAcceptance
  ( TermsAcceptanceRecord (..)
  , TermsReferralContext (..)
  , VerifiedTermsAcceptance (..)
  , currentTermsVersion
  , getAcceptance
  )
import qualified Plether.Legal.TermsAcceptance as LegalTerms
import Plether.Referrals
  ( OwnerAccountResolution (..)
  , PendingVerificationSummary (..)
  , ReferralAttributionResult (..)
  , ReferralCodeGenerationError (..)
  , ReferralCodeRecord (..)
  , ReferralLeaderboardRow (..)
  , ReferralOverviewStats (..)
  , VerifiedCodeGenerationRequest (..)
  , WalletReferralsProfile (..)
  , WalletReferredBy (..)
  , assignPartnerCode
  , createOrGetSelfServiceCode
  , getRecentReferrals
  , getReferralLeaderboard
  , getReferralOverview
  , getWalletReferralsProfile
  , processPendingReferralVerifications
  , saveAcceptanceWithReferral
  , setPartnerCodeActive
  )
import qualified Plether.Referrals as Referrals
import Test.Hspec

referralsDatabaseSpec :: Text -> Spec
referralsDatabaseSpec databaseUrl =
  describe "Plether.Referrals PostgreSQL integration" $ do
    it "enforces Silver+ migrated mainnet seed eligibility, permanent retention after demotion, and partner codes without Silver" $
      withCleanReferralDb databaseUrl $ \pool -> do
        now <- getCurrentTime
        withDb pool $ \conn -> do
          -- Seed migrated mainnet Week 9 baseline (mainnetSeedWeekStart = 1796590800) with Silver + Bronze traders.
          seedDivisionsWeek conn 42161 mainnetSeedWeekStart mainnetV23OrderRouter [(silverTrading, "Silver"), (bronzeTrading, "Bronze")]

          -- Bronze trader is rejected for self-service code generation.
          bronzeRes <-
            createOrGetSelfServiceCode
              conn
              (mkGenReq 42161 bronzeOwner now)
              (OwnerResolutionVerified bronzeTrading)
          bronzeRes `shouldBe` Left (CodeGenTierRequired (Just "Bronze"))

          -- Silver trader (migrated mainnet badge) generates a permanent code.
          Right silverRec <-
            createOrGetSelfServiceCode
              conn
              (mkGenReq 42161 silverOwner now)
              (OwnerResolutionVerified silverTrading)
          rcrActive silverRec `shouldBe` True
          rcrEligibleTier silverRec `shouldBe` Just "Silver"

          -- Next week Silver trader demotes to Bronze -> previously generated code remains permanent!
          seedDivisionsWeek conn 42161 (mainnetSeedWeekStart + 604800) mainnetV23OrderRouter [(silverTrading, "Bronze"), (bronzeTrading, "Bronze")]
          Right sameSilverRec <-
            createOrGetSelfServiceCode
              conn
              (mkGenReq 42161 silverOwner now)
              (OwnerResolutionVerified silverTrading)
          rcrCode sameSilverRec `shouldBe` rcrCode silverRec

          -- Self-service code cannot be deactivated.
          deactSelf <- setPartnerCodeActive conn 42161 (rcrCode silverRec) False
          deactSelf `shouldSatisfy` isLeft

          -- Operator assigns custom partner code to a wallet WITHOUT Silver!
          Right partnerRec <-
            assignPartnerCode conn 42161 "partner-vip" (Just partnerOwner) partnerTrading (Just "VIP Partner")
          rcrCode partnerRec `shouldBe` "partner-vip"
          rcrPartnerLabel partnerRec `shouldBe` Just "VIP Partner"

          -- Partner code CAN be deactivated cleanly.
          Right pausedPartner <- setPartnerCodeActive conn 42161 "partner-vip" False
          rcrActive pausedPartner `shouldBe` False

    it "makes first-acceptance attribution strictly atomic under concurrent requests" $
      withCleanReferralDb databaseUrl $ \pool -> do
        now <- getCurrentTime
        Right partnerRec <-
          withDb pool $ \conn ->
            assignPartnerCode conn 42161 "atomic-ref" (Just partnerOwner) partnerTrading (Just "Atomic Partner")
        let directReq = mkVerifiedTerms raceOwner now Nothing
            referredReq = mkVerifiedTerms raceOwner now (Just $ TermsReferralContext 42161 (rcrCode partnerRec))
        ((recA, attrA), (recB, attrB)) <-
          concurrently
            (withDb pool $ \conn -> saveAcceptanceWithReferral conn 42161 directReq Nothing)
            (withDb pool $ \conn -> saveAcceptanceWithReferral conn 42161 referredReq (Just $ OwnerResolutionVerified raceTrading))
        -- Both return the exact same winning Terms record.
        tarSignedMessage recA `shouldBe` tarSignedMessage recB
        Just stored <- withDb pool $ \conn -> getAcceptance conn raceOwner currentTermsVersion
        profile <- withDb pool $ \conn -> getWalletReferralsProfile conn 42161 raceTrading 25 0
        -- Invariant: stored signed_message and referral_attributions ALWAYS agree!
        if T.isInfixOf "Referral Code: atomic-ref" (tarSignedMessage stored)
          then do
            wrpReferredBy profile `shouldSatisfy` (/= Nothing)
            rarStatus attrB `shouldBe` "assigned"
          else do
            wrpReferredBy profile `shouldBe` Nothing
            rarStatus attrA `shouldBe` "none"
            rarStatus attrB `shouldBe` "already_accepted"

    it "keeps pending referrals hidden until worker verifies as-of signup, and ignores unsigned aa_kernel_preparations" $
      withCleanReferralDb databaseUrl $ \pool -> do
        now <- getCurrentTime
        let beforeSignup = addUTCTime (-600) now
            afterSignup = addUTCTime 120 now
        withDb pool $ \conn -> do
          Right _ <- assignPartnerCode conn 42161 "partner-alpha" (Just partnerOwner) partnerTrading (Just "Alpha")

          -- Insert an unsigned aa_kernel_preparations row BEFORE signup -> MUST NOT disqualify!
          void $
            execute
              conn
              "INSERT INTO aa_kernel_preparations (deployment, chain_id, entry_point, preparation_id, sender, owner_address, nonce, client_key, mode, unsigned_operation, expires_at, created_at) \
              \VALUES ('kernel-mainnet-direct-v1', 42161, '0x433709009b8330fda32311df1c2afa402ed8d009', 'prep-1', ?, ?, 0, 'ck', 'sponsored', '{}'::jsonb, now() + interval '1 hour', ?)"
              (pendingTrading, pendingOwner, beforeSignup)

          -- Signup occurs during a transient RPC outage -> recorded as 'pending', NOT publicly visible.
          (_, attr) <-
            saveAcceptanceWithReferral
              conn
              42161
              (mkVerifiedTerms pendingOwner now (Just $ TermsReferralContext 42161 "partner-alpha"))
              (Just $ OwnerResolutionUnavailable "rpc timeout")
          rarStatus attr `shouldBe` "pending"

          -- Public wallet profile & overview MUST NOT include pending referrals.
          profBefore <- getWalletReferralsProfile conn 42161 pendingTrading 25 0
          wrpReferredBy profBefore `shouldBe` Nothing
          ovBefore <- getReferralOverview conn 42161
          rosTotalReferredWallets ovBefore `shouldBe` 0

          -- User places their first real trade AFTER signup before the worker runs!
          insertExecutedTrade conn 42161 pendingTrading afterSignup "evt-post-signup-1"

          -- Worker respects initial 30s retry backoff while next_retry_at is in the future.
          skippedSummary <-
            processPendingReferralVerifications
              conn
              42161
              (\_ -> pure $ OwnerResolutionVerified pendingTrading)
          pvsScanned skippedSummary `shouldBe` 0
          pvsAssigned skippedSummary `shouldBe` 0
          pvsRejected skippedSummary `shouldBe` 0

          -- Once backoff window elapses, worker checks eligibility strictly AS OF signup cutoff -> succeeds ('assigned')!
          void $
            execute
              conn
              "UPDATE referral_attributions SET next_retry_at = now() - interval '1 second' \
              \WHERE chain_id = 42161 AND referee_owner_wallet = ?"
              (Only pendingOwner)
          summary <-
            processPendingReferralVerifications
              conn
              42161
              (\_ -> pure $ OwnerResolutionVerified pendingTrading)
          pvsAssigned summary `shouldBe` 1
          pvsRejected summary `shouldBe` 0

          profAfter <- getWalletReferralsProfile conn 42161 pendingTrading 25 0
          fmap wrbCode (wrpReferredBy profAfter) `shouldBe` Just "partner-alpha"

          -- Existing user with prior executed trade BEFORE signup -> transitions to 'rejected'.
          insertExecutedTrade conn 42161 existingTrading beforeSignup "evt-pre-signup-1"
          (_, existingAttr) <-
            saveAcceptanceWithReferral
              conn
              42161
              (mkVerifiedTerms existingOwner now (Just $ TermsReferralContext 42161 "partner-alpha"))
              (Just $ OwnerResolutionVerified existingTrading)
          rarStatus existingAttr `shouldBe` "rejected"
          rarReason existingAttr `shouldBe` Just "existing_user"

    it "ranks referral leaderboard primarily by active referred traders over empty signups" $
      withCleanReferralDb databaseUrl $ \pool -> do
        now <- getCurrentTime
        let afterSignup = addUTCTime 60 now
        withDb pool $ \conn -> do
          Right _ <- assignPartnerCode conn 42161 "farm-ref" (Just bronzeOwner) bronzeTrading (Just "Farmer")
          Right _ <- assignPartnerCode conn 42161 "quality-ref" (Just silverOwner) silverTrading (Just "Quality")

          -- Farmer gets 2 empty-wallet signups (0 trades).
          _ <-
            saveAcceptanceWithReferral
              conn
              42161
              (mkVerifiedTerms farmReferee1Owner now (Just $ TermsReferralContext 42161 "farm-ref"))
              (Just $ OwnerResolutionVerified farmReferee1Trading)
          _ <-
            saveAcceptanceWithReferral
              conn
              42161
              (mkVerifiedTerms farmReferee2Owner now (Just $ TermsReferralContext 42161 "farm-ref"))
              (Just $ OwnerResolutionVerified farmReferee2Trading)

          -- Quality gets 1 signup who executes a real trade!
          _ <-
            saveAcceptanceWithReferral
              conn
              42161
              (mkVerifiedTerms qualityRefereeOwner now (Just $ TermsReferralContext 42161 "quality-ref"))
              (Just $ OwnerResolutionVerified qualityRefereeTrading)
          insertExecutedTrade conn 42161 qualityRefereeTrading afterSignup "evt-quality-1"

          (board, total) <- getReferralLeaderboard conn 42161 25 0 Nothing
          total `shouldBe` 2
          map rlrTradingAccount board `shouldBe` [silverTrading, bronzeTrading]
          map rlrActiveReferredCount board `shouldBe` [1, 0]
          map rlrReferredCount board `shouldBe` [1, 2]

          (recent, recentTotal) <- getRecentReferrals conn 42161 25 0
          recentTotal `shouldBe` 3
          length recent `shouldBe` 3

withCleanReferralDb :: Text -> (DbPool -> IO a) -> IO a
withCleanReferralDb databaseUrl action =
  bracket
    (connectPostgreSQL (TE.encodeUtf8 databaseUrl))
    close
    ( \conn -> do
        void $ execute_ conn "DROP TABLE IF EXISTS referral_attributions, referral_codes, referral_rate_limits CASCADE"
        void $ execute_ conn "DROP TABLE IF EXISTS legal_terms_acceptances CASCADE"
        LegalTerms.ensureSchema conn
        Referrals.ensureSchema conn
        ensureDivisionsLiveSchemaForChain 42161 conn
        ensureMinimalSupportTables conn
        bracket (newDbPool databaseUrl) destroyDbPool action
    )

ensureMinimalSupportTables :: Connection -> IO ()
ensureMinimalSupportTables conn = do
  void $
    execute_
      conn
      "CREATE TABLE IF NOT EXISTS aa_kernel_preparations (\
      \deployment TEXT NOT NULL, chain_id BIGINT NOT NULL, entry_point TEXT NOT NULL, \
      \preparation_id TEXT NOT NULL, sender TEXT NOT NULL, owner_address TEXT NOT NULL, \
      \nonce NUMERIC(78,0) NOT NULL, client_key TEXT NOT NULL, mode TEXT NOT NULL, \
      \unsigned_operation JSONB NOT NULL, expires_at TIMESTAMPTZ NOT NULL, \
      \created_at TIMESTAMPTZ NOT NULL DEFAULT now(), \
      \PRIMARY KEY (deployment, chain_id, entry_point, preparation_id))"
  void $
    execute_
      conn
      "CREATE TABLE IF NOT EXISTS perps_account_activity (\
      \id SERIAL PRIMARY KEY, chain_id BIGINT NOT NULL, release_router TEXT, \
      \contract_address TEXT, event_key TEXT NOT NULL UNIQUE, account TEXT NOT NULL, \
      \actor TEXT, activity_type TEXT NOT NULL, order_id BIGINT, side INTEGER, \
      \price NUMERIC, size_delta NUMERIC, amount_assets NUMERIC, pnl_assets NUMERIC, \
      \tx_hash TEXT NOT NULL, block_number BIGINT NOT NULL, block_hash TEXT NOT NULL, \
      \tx_index BIGINT NOT NULL, log_index BIGINT NOT NULL, timestamp BIGINT NOT NULL, \
      \data JSONB NOT NULL, created_at TIMESTAMP DEFAULT NOW())"
  void $ execute_ conn "TRUNCATE aa_kernel_preparations, perps_account_activity, divisions_publications, divisions_weeks CASCADE"

seedDivisionsWeek :: Connection -> Integer -> Integer -> Text -> [(Text, Text)] -> IO ()
seedDivisionsWeek conn chainId weekStart router standings = do
  let pubJson =
        object
          [ "version" .= (1 :: Int)
          , "standings"
              .= [ object ["address" .= addr, "tier" .= tier]
                 | (addr, tier) <- standings
                 ]
          ]
  void $
    execute
      conn
      "INSERT INTO divisions_weeks (chain_id, week_start, release_router, release_version, asset_symbol) \
      \VALUES (?, ?, ?, 'v2.3.0', 'USDG') ON CONFLICT DO NOTHING"
      (chainId, weekStart, router)
  void $
    execute
      conn
      "INSERT INTO divisions_publications (chain_id, release_router, week_start, closing_block, publication) \
      \VALUES (?, ?, ?, 1000, ?::jsonb) ON CONFLICT (chain_id, release_router, week_start) DO UPDATE SET publication = EXCLUDED.publication"
      (chainId, router, weekStart, TE.decodeUtf8 $ LBS.toStrict $ encode pubJson)

insertExecutedTrade :: Connection -> Integer -> Text -> UTCTime -> Text -> IO ()
insertExecutedTrade conn chainId account ts eventKey = do
  let tsEpoch :: Integer
      tsEpoch = floor (utcTimeToPOSIXSeconds ts)
  void $
    execute
      conn
      "INSERT INTO perps_account_activity \
      \  (chain_id, release_router, event_key, account, activity_type, size_delta, tx_hash, block_number, block_hash, tx_index, log_index, timestamp, data) \
      \VALUES (?, ?, ?, ?, 'Open', 1000000, '0xaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa', 1, '0xbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb', 0, 0, ?, '{}'::jsonb)"
      (chainId, mainnetV23OrderRouter, eventKey, account, tsEpoch)

mkGenReq :: Integer -> Text -> UTCTime -> VerifiedCodeGenerationRequest
mkGenReq chainId owner now =
  VerifiedCodeGenerationRequest
    { vcgrChainId = chainId
    , vcgrOwnerWallet = owner
    , vcgrSignedMessage = "signed-code-gen"
    , vcgrSignature = sampleSig
    , vcgrSignedAt = now
    }

mkVerifiedTerms :: Text -> UTCTime -> Maybe TermsReferralContext -> VerifiedTermsAcceptance
mkVerifiedTerms owner now mRef =
  VerifiedTermsAcceptance
    { vtaWalletAddress = owner
    , vtaTermsVersion = currentTermsVersion
    , vtaSignedMessage =
        case mRef of
          Nothing -> "direct terms message"
          Just (TermsReferralContext _ c) -> "referred terms message\nReferral Code: " <> c
    , vtaSignature = sampleSig
    , vtaSignedAt = now
    , vtaReferral = mRef
    }

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft (Right _) = False

sampleSig :: Text
sampleSig = "0x" <> T.replicate 130 "a"

silverOwner, silverTrading, bronzeOwner, bronzeTrading, partnerOwner, partnerTrading :: Text
silverOwner = "0x1000000000000000000000000000000000000001"
silverTrading = "0x2000000000000000000000000000000000000001"
bronzeOwner = "0x1000000000000000000000000000000000000002"
bronzeTrading = "0x2000000000000000000000000000000000000002"
partnerOwner = "0x1000000000000000000000000000000000000003"
partnerTrading = "0x2000000000000000000000000000000000000003"

raceOwner, raceTrading, pendingOwner, pendingTrading, existingOwner, existingTrading :: Text
raceOwner = "0x1000000000000000000000000000000000000004"
raceTrading = "0x2000000000000000000000000000000000000004"
pendingOwner = "0x1000000000000000000000000000000000000005"
pendingTrading = "0x2000000000000000000000000000000000000005"
existingOwner = "0x1000000000000000000000000000000000000006"
existingTrading = "0x2000000000000000000000000000000000000006"

farmReferee1Owner, farmReferee1Trading, farmReferee2Owner, farmReferee2Trading :: Text
farmReferee1Owner = "0x1000000000000000000000000000000000000007"
farmReferee1Trading = "0x2000000000000000000000000000000000000007"
farmReferee2Owner = "0x1000000000000000000000000000000000000008"
farmReferee2Trading = "0x2000000000000000000000000000000000000008"

qualityRefereeOwner, qualityRefereeTrading :: Text
qualityRefereeOwner = "0x1000000000000000000000000000000000000009"
qualityRefereeTrading = "0x2000000000000000000000000000000000000009"
