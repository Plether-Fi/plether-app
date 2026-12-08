module Main (main) where

import Control.Concurrent.Async (concurrently)
import Control.Exception (bracket, finally)
import Control.Monad (void)
import Data.Either (partitionEithers)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Database.PostgreSQL.Simple
  ( Connection
  , Only (..)
  , close
  , connectPostgreSQL
  , execute
  , execute_
  , query_
  )
import KernelOperationSpec (kernelOperationSpec)
import Plether.Database.AaRateLimit (ensureAaRateLimitSchema)
import Plether.Database.Schema (ensureTestnetFaucetSchema)
import qualified Plether.Database.TestnetFunding as Funding
import System.Environment (lookupEnv)
import System.Exit (die)
import Test.Hspec

main :: IO ()
main = do
  required <- (== Just "1") <$> lookupEnv "AA_INTEGRATION_REQUIRED"
  databaseUrl <- lookupEnv "AA_INTEGRATION_DATABASE_URL"
  case databaseUrl of
    Just value -> hspec $ do
      kernelOperationSpec $ withFixture $ T.pack value
      kernelFundingSpec $ T.pack value
    Nothing
      | required ->
          die
            "AA_INTEGRATION_DATABASE_URL is required when \
            \AA_INTEGRATION_REQUIRED=1"
      | otherwise ->
          putStrLn
            "Kernel AA integration test not requested. Set \
            \AA_INTEGRATION_DATABASE_URL to run it."

kernelFundingSpec :: Text -> Spec
kernelFundingSpec databaseUrl = describe "Kernel welcome funding PostgreSQL reservation" $ do
  it "allocates once for the program owner across concurrent differing beneficiaries" $
    withFixture databaseUrl $ \conn -> withPeerConnection databaseUrl $ \peer -> do
      ensureTestnetFaucetSchema conn
      Funding.ensureMarginFundingSchema conn
      let firstIntent = fundingClaim $ addressOf '1'
          secondIntent = (fundingClaim $ addressOf '2')
            { Funding.fcOwner = addressOf 'A'
            , Funding.fcToken = addressOf 'B'
            }
          program = "kernel-fresh"
      (firstOutcome, secondOutcome) <- concurrently
        (Funding.reserveKernelMarginFunding conn program firstIntent)
        (Funding.reserveKernelMarginFunding peer program secondIntent)
      case partitionEithers [firstOutcome, secondOutcome] of
        ([Funding.KernelFundingBindingChanged], [saved]) -> do
          Funding.getMarginFundingProgram conn (Funding.fcId saved) `shouldReturn` Just program
          fmap (fmap Funding.fcId) (Funding.nextMarginFundingForProgram conn $ Just program)
            `shouldReturn` Just (Funding.fcId saved)
          fmap (fmap Funding.fcId) (Funding.nextMarginFundingForProgram conn Nothing)
            `shouldReturn` Nothing
          fmap (fmap Funding.fcId) (Funding.reserveKernelMarginFunding conn program saved)
            `shouldReturn` Right (Funding.fcId saved)
          markerAddresses <- query_ conn "SELECT address FROM testnet_faucet_claims" :: IO [Only Text]
          markerAddresses `shouldBe` [Only $ Funding.fcAddress saved]
          -- A separate program and a separate beneficiary have their own allocation.
          fmap (fmap Funding.fcAddress) (Funding.reserveKernelMarginFunding conn "kernel-next" $ fundingClaim $ addressOf '3')
            `shouldReturn` Right (addressOf '3')
        _ -> expectationFailure "expected one allocation and one owner binding conflict"

  it "grants a fresh allocation per Core release settlement token under the same Kernel program" $
    withFixture databaseUrl $ \conn -> do
      ensureTestnetFaucetSchema conn
      Funding.ensureMarginFundingSchema conn
      let program = "kernel-sepolia-direct-v1"
          tradingAccount = addressOf '1'
          v21Claim = (fundingClaim tradingAccount)
            { Funding.fcToken = addressOf 'b'
            , Funding.fcClearinghouse = addressOf 'c'
            , Funding.fcRelease = "v2.1.0"
            }
          v22Claim = (fundingClaim tradingAccount)
            { Funding.fcToken = addressOf 'e'
            , Funding.fcClearinghouse = addressOf 'f'
            , Funding.fcRelease = "v2.2.0"
            }
      -- Simulate an existing pre-migration database with the legacy 3-column index
      -- and an already-funded v2.1.0 allocation for this owner.
      void $ execute_ conn "DROP INDEX testnet_margin_funding_kernel_owner_program"
      void $ execute_ conn
        "CREATE UNIQUE INDEX testnet_margin_funding_kernel_owner_program\
        \ ON testnet_margin_funding(chain_id, kernel_program, lower(owner_address))\
        \ WHERE kernel_program IS NOT NULL"
      Right prior <- Funding.reserveKernelMarginFunding conn program v21Claim
      -- Upgrading the schema replaces the 3-column index in place without losing prior claims.
      Funding.ensureMarginFundingSchema conn
      Funding.requireKernelMarginFundingSchema conn
      Right upgraded <- Funding.reserveKernelMarginFunding conn program v22Claim
      Funding.fcId upgraded `shouldNotBe` Funding.fcId prior
      Funding.fcToken upgraded `shouldBe` addressOf 'e'
      Funding.fcRelease upgraded `shouldBe` "v2.2.0"
      -- Re-requesting the new release returns the same allocation idempotently.
      fmap (fmap Funding.fcId) (Funding.reserveKernelMarginFunding conn program v22Claim)
        `shouldReturn` Right (Funding.fcId upgraded)
      -- Conflicting bindings within the same settlement token are still rejected.
      fmap (fmap Funding.fcId)
        (Funding.reserveKernelMarginFunding conn program v22Claim { Funding.fcClearinghouse = addressOf '9' })
        `shouldReturn` Left Funding.KernelFundingBindingChanged

  it "lets other allocations proceed while an ownership verification retry is cooling" $
    withFixture databaseUrl $ \conn -> do
      ensureTestnetFaucetSchema conn
      Funding.ensureMarginFundingSchema conn
      let program = "kernel-fresh"
          priorIntent = fundingClaim $ addressOf '1'
          laterIntent = (fundingClaim $ addressOf '2') { Funding.fcOwner = addressOf 'e' }
          nextClaimId = fmap (fmap Funding.fcId) $ Funding.nextMarginFundingForProgram conn (Just program)
      prior <- Funding.reserveKernelMarginFunding conn program priorIntent
      later <- Funding.reserveKernelMarginFunding conn program laterIntent
      case (prior, later) of
        (Right earlierClaim, Right laterClaim) -> do
          let earlierId = Funding.fcId earlierClaim
              laterId = Funding.fcId laterClaim
          void $ execute conn "UPDATE testnet_margin_funding SET created_at=NOW()-INTERVAL '1 minute' WHERE id=?::uuid"
            (Only earlierId)
          nextClaimId `shouldReturn` Just earlierId
          Funding.failMarginFunding conn earlierClaim "pending" "TRADING_ACCOUNT_VERIFICATION_UNAVAILABLE"
          Funding.failMarginFunding conn laterClaim "pending" "RPC_UNAVAILABLE"
          nextClaimId `shouldReturn` Just laterId
          void $ execute conn "UPDATE testnet_margin_funding SET updated_at=NOW()-INTERVAL '16 seconds' WHERE id=?::uuid"
            (Only earlierId)
          nextClaimId `shouldReturn` Just earlierId
        _ -> expectationFailure "expected two distinct owner allocations"

  it "keeps an existing wallet allocation exclusive and preserves legacy funding rows" $
    withFixture databaseUrl $ \conn -> do
      ensureTestnetFaucetSchema conn
      Funding.ensureMarginFundingSchema conn
      let walletAddress = addressOf '1'
          walletClaim = fundingClaim walletAddress
          legacyClaim = fundingClaim $ addressOf '2'
      void $ execute conn
        "INSERT INTO testnet_faucet_claims(address,token_address,amount,status) VALUES (?,?,?,'minted')"
        (walletAddress, Funding.fcToken walletClaim, Funding.fcAmount walletClaim)
      legacyBefore <- fmap (fmap Funding.fcId) $ Funding.reserveMarginFunding conn legacyClaim
      Funding.ensureMarginFundingSchema conn
      legacyAfter <- fmap (fmap Funding.fcId) $ Funding.reserveMarginFunding conn legacyClaim
      legacyAfter `shouldBe` legacyBefore
      case legacyAfter of
        Just identifier -> do
          Funding.getMarginFundingProgram conn identifier `shouldReturn` Nothing
          fmap (fmap Funding.fcId) (Funding.nextMarginFundingForProgram conn Nothing)
            `shouldReturn` Just identifier
        Nothing -> expectationFailure "expected a legacy direct margin claim"
      fmap (fmap Funding.fcId) (Funding.reserveKernelMarginFunding conn "kernel-fresh" walletClaim)
        `shouldReturn` Left Funding.KernelFundingAllocationExists
      fmap (fmap Funding.fcId) (Funding.reserveKernelMarginFunding conn "kernel-fresh" legacyClaim)
        `shouldReturn` Left Funding.KernelFundingAllocationExists

  where
    fundingClaim beneficiary = Funding.FundingClaim "" (addressOf 'a') beneficiary (addressOf 'b')
      421614 (addressOf 'c') (addressOf 'd') "release" 100_000_000_000 "mint" "pending" Nothing Nothing Nothing

withFixture :: Text -> (Connection -> IO a) -> IO a
withFixture databaseUrl action =
  bracket
    (connectPostgreSQL $ TE.encodeUtf8 databaseUrl)
    close
    (\conn -> do
      resetSchema conn
      action conn `finally` cleanupSchema conn
    )

withPeerConnection :: Text -> (Connection -> IO a) -> IO a
withPeerConnection databaseUrl =
  bracket
    (do
      conn <- connectPostgreSQL $ TE.encodeUtf8 databaseUrl
      void $ execute_ conn "SET search_path TO aa_integration_spec, public"
      pure conn
    )
    close

resetSchema :: Connection -> IO ()
resetSchema conn = do
  void $ execute_ conn "DROP SCHEMA IF EXISTS aa_integration_spec CASCADE"
  void $ execute_ conn "CREATE SCHEMA aa_integration_spec"
  void $ execute_ conn "SET search_path TO aa_integration_spec, public"
  ensureAaRateLimitSchema conn

cleanupSchema :: Connection -> IO ()
cleanupSchema conn = do
  void $ execute_ conn "SET search_path TO public"
  void $ execute_ conn "DROP SCHEMA IF EXISTS aa_integration_spec CASCADE"

addressOf :: Char -> Text
addressOf character = "0x" <> T.replicate 40 (T.singleton character)
