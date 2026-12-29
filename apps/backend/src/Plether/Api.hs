module Plether.Api
  ( app
  , appWithReleaseState
  , appWithKernelAa
  , corsMiddleware
  , corsMiddlewareWith
  , apiDefaultHandler
  , classifyUnhandledException
  , perpsReleaseMiddleware
  , handleBasketCurrentCandleAt
  ) where

import Control.Exception (IOException, SomeAsyncException, SomeException (..), displayException, evaluate, fromException, throwIO)
import Control.Monad (when)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (FromJSON (..), ToJSON, withObject, (.:), (.:?), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import Data.Int (Int64)
import Data.Either (isRight)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding
import Data.Text.Encoding.Error (lenientDecode)
import qualified Data.Text.Lazy as LT
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Typeable (typeOf)
import Data.Word (Word64)
import Database.PostgreSQL.Simple (SqlError (..))
import GHC.Clock (getMonotonicTimeNSec)
import Network.HTTP.Types.Header (hCacheControl, hPragma)
import Network.HTTP.Types.Status (Status, statusCode, status200, status400, status403, status404, status413, status422, status426, status429, status500, status503)
import Network.HTTP.Client (Manager)
import Network.Wai (Middleware, pathInfo, queryString, requestHeaders, requestMethod, responseLBS)
import Network.Wai.Handler.Warp (InvalidRequest (RequestHeaderFieldsTooLarge))
import Network.Wai.Middleware.Cors
  ( CorsResourcePolicy (..)
  , cors
  , simpleCorsResourcePolicy
  )
import Network.Wai.Middleware.Gzip
  ( GzipFiles (GzipCompress)
  , GzipSettings (..)
  , defaultGzipSettings
  , gzip
  )
import Plether.Cache
  ( AppCache (cacheBasketLatest, cachePerpsMarketStats, cachePrivyVerifier)
  , runSingleFlightCache
  )
import Plether.AA.Kernel (KernelProfile (kpDeployment, kpEntryPoint))
import Plether.AA.KernelGateway (KernelGatewayConfig (..), KernelSponsorshipConfig (kscEnabled), handleKernelAaRpc)
import Plether.AA.Policy (RateLimiter, constantTimeTextEq)
import Plether.Config (Config (..), perpsCandleRollupReadEnabled)
import Plether.Insights.Registration.Config (RegistrationConfig (..))
import Plether.Ethereum.Client (EthClient)
import Plether.Ethereum.PublicRpc (handlePublicRpc)
import Plether.Handlers.Protocol (getProtocolConfig, getProtocolStatus)
import qualified Plether.Perps.Manifest as Manifest
import Plether.Perps.Release
  ( perpsV2CalldataPolicy
  , perpsV2DeploymentBlock
  , perpsV2ManifestVersion
  , perpsV2PolicyEvaluator
  , perpsV2PositionProtectionBook
  , perpsV2PublicLens
  , validatePerpsV2ReleaseConfig
  )
import Plether.Handlers.Perps
  ( BasketHistoryFetch (..)
  , BasketHistoryTimings (..)
  , BasketCandleFetch (..)
  , BasketCandleTimings (..)
  , basketCandleServerTiming
  , basketCandleTimingMetrics
  , coverageLagSeconds
  , basketHistoryServerTiming
  , basketHistoryTimingMetrics
  , durationMilliseconds
  , getBasketHistoryTimed
  , getBasketCandlePageTimed
  , getBasketCurrentCandleTimedAt
  , isBoundedComponentHistoryRequest
  , getBasketLatest
  , getCachedLatestPythUpdate
  , getPythUpdate
  , getRevealPayload
  )
import Plether.Logging (field, logErrorEvery, logInfo, logInfoEvery, logWarn, logWarnEvery)
import Plether.RequestLogging (normalizeRouteSegments)
import Plether.Handlers.PerpsHistory
  ( getPerpsAccountActivity
  , getPerpsAccountOrders
  , getPerpsIndexerStatusResponse
  , getPerpsMarketStatsResponse
  , waitForPerpsOrderTerminal
  )
import Plether.Handlers.VaultPerformance
  ( getInsightsVaultAttributionHistory
  , getVaultPerformanceHistory
  , insightsAttributionPointCount
  )
import Plether.Handlers.ProtectionHistory (getProtectionHistory, getProtectionEvents, getProtectionExecution, parseProtectionCursor, validProtectionBook)
import Plether.Handlers.Quote
  ( getBurnQuote
  , getLeverageQuote
  , getMintQuote
  , getTradeQuote
  , getZapQuote
  )
import Plether.Handlers.User
  ( getUserAllowances
  , getUserBalances
  , getUserDashboard
  , getUserPositions
  )
import Plether.Handlers.History
  ( getHistory
  , getLeverageHistory
  , getLendingHistory
  )
import Plether.Handlers.Insights
  ( getCompetitionLeaderboardResponse
  , getCompetitionWalletResponse
  , getCurrentCompetitionResponse
  , getInsightsDataStatusResponse
  , getDivisionsTradersResponse
  , getDivisionsCurrentResponse
  , getDivisionsHistoryResponse
  , getDivisionsLiveResponse
  , getDivisionsLiveSummaryResponse
  , getDivisionsStatsResponse
  )
import Plether.Handlers.InsightsExecution
  ( getExecutionQualityResponse
  , getExecutionTradesResponse
  , getTransactionResponse
  , getTransactionTraceResponse
  , getKeeperDetailResponse
  , getKeepersActivityResponse
  , getKeepersStatusResponse
  , isValidTxHash
  )
import Plether.Handlers.InsightsLiquidity
  ( getLiquidityEfficiencyResponse
  , getLiquidityEpochResponse
  , getLiquidityForensicsResponse
  , getLiquiditySettlementsResponse
  , getLiquiditySolvencyResponse
  )
import Plether.Handlers.InsightsDegradedRisk
  ( getLiquidityDegradedRiskResponse
  )
import Plether.Handlers.InsightsEvents
import Plether.Handlers.InsightsFadRisk
  ( getMarketFadRiskResponse
  )
import Plether.Handlers.InsightsOracle
  ( getOracleFeedDetailResponse
  , getOracleHealthResponse
  , getOracleUpdateDetailResponse
  )
import Plether.Handlers.InsightsTreasury
  ( getTreasuryOverviewResponse
  )
import Plether.Handlers.InsightsProtocol
  ( getProtocolManifestResponse
  )
import Plether.Handlers.InsightsSponsored
  ( getSponsoredOperationsResponse
  , getSponsoredStatusResponse
  , getTradingAccountsOverviewResponse
  , getTradingAccountDetailResponse
  )
import Plether.Handlers.InsightsInfra
  ( getInfraStatusResponse
  , getOverviewResponse
  )
import Plether.Handlers.InsightsPositions
  ( getMarketExposureResponse
  , getWalletExposureResponse
  , getWalletPositionDetailResponse
  )
import Plether.Handlers.InsightsWallets
  ( getDivisionsWalletContextResponse
  , getWalletSummaryResponse
  )
import Plether.Handlers.InsightsRegistration
  ( registerInsightsRegistrationRoutes
  , verifyOwnedTradingAccountForDeployment
  )
import Plether.Handlers.DivisionsRegistration (DiscordConfig, discordPublicOrigin, registerDivisionsRegistrationRoutes)
import Plether.Handlers.LegalTerms (registerLegalTermsWithReferralsRoutes)
import Plether.Handlers.Referrals (registerReferralRoutes, resolveOwnerForReferrals)
import Plether.Handlers.PasskeyNames (registerPasskeyNameRoutes)
import Plether.Database (ChartDbBusy (..), DbPool)
import Plether.Database.ExecutionProgress (validExecutionVersion)
import Plether.Database.VaultActivity (VaultActivityDeployment (..))
import Plether.Handlers.VaultActivity
  ( getVaultAccountRequestIds
  , getVaultActivity
  )
import Plether.Handlers.TestnetFaucet
  ( claimTestnetFaucet
  )
import qualified Plether.Handlers.TestnetMarginFunding as MarginFunding
import Plether.Handlers.TestnetFaucetGuard
  ( FaucetClientId (..)
  , FaucetGuardFailure (..)
  , FaucetGuardFailureReason (..)
  , FaucetGuardState
  , authenticateFaucetRequest
  , checkFaucetRequest
  , checkFaucetStatusRequest
  , faucetGuardFailureReasonText
  , faucetQuotaScopeText
  )
import Plether.Types.History (HistoryParams (..))
import Plether.Types.Perps
  ( BasketHistoryParams (..)
  , isAlignedBasketCandleCursor
  , hasExactBasketCandleQueryKeys
  , isBasketCandleCursorWithinFutureBound
  , isCanonicalBasketCandleInterval
  , parseCanonicalPositiveInteger
  , parseBasketHistoryQueryParams
  )
import Plether.Types.VaultPerformance
  ( VaultPerformanceDeployment (..)
  , isCanonicalVaultPerformanceRequest
  )
import Plether.Types (ApiError)
import qualified Plether.Types.Error as E
import Plether.Utils.Address (isValidAddress)
import Web.Scotty
  ( ActionM
  , ErrorHandler
  , Handler (..)
  , ScottyException (..)
  , ScottyM
  , defaultHandler
  , get
  , header
  , jsonData
  , json
  , middleware
  , pathParam
  , post
  , queryParamMaybe
  , raw
  , request
  , setHeader
  , status
  )

-- | Inactive pins must not reach handlers, RPC, database writes, or sponsorship.
-- Spot protocol/user/quote/health endpoints remain available.
perpsReleaseMiddleware :: Bool -> Middleware
perpsReleaseMiddleware deployed application req respond
  | not deployed && isPerpsPath (pathInfo req) =
      respond $ responseLBS status503 [("Content-Type", "application/json"), ("Cache-Control", "no-store")]
        "{\"error\":{\"code\":\"PERPS_RELEASE_NOT_DEPLOYED\",\"message\":\"Perps release is prepared; deployment is required\"}}"
  | otherwise = application req respond
 where
  isPerpsPath ("api" : section : _) = section `elem` ["perps", "aa", "testnet", "insights", "divisions", "readiness"]
  isPerpsPath _ = False

data TestnetFaucetRequest = TestnetFaucetRequest (Maybe Text) Bool

data MarginFundingRequest = MarginFundingRequest Text Text
instance FromJSON MarginFundingRequest where
  parseJSON = withObject "MarginFundingRequest" $ \v -> do
    version <- v .: "version"
    when (version /= (1 :: Int) || any (not . (\key -> key == "version" || key == "owner" || key == "address")) (KM.keys v)) $
      fail "Unsupported direct margin funding request"
    MarginFundingRequest <$> v .: "owner" <*> v .: "address"

instance FromJSON TestnetFaucetRequest where
  parseJSON = withObject "TestnetFaucetRequest" $ \v -> do
    addressValue <- v .:? "address"
    confirmationMode <- v .:? "confirmationMode"
    let address = case addressValue of
          Just (Aeson.String value) -> Just value
          _ -> Nothing
        acceptsAsync = confirmationMode == Just (Aeson.String "async")
    pure $ TestnetFaucetRequest address acceptsAsync

app :: AppCache -> EthClient -> EthClient -> Config -> Maybe DbPool -> Manager -> RateLimiter -> FaucetGuardState -> IO Aeson.Value -> Maybe DiscordConfig -> ScottyM ()
app = appWithReleaseState Manifest.releaseIsDeployed

-- Deployment state is fixed by the production manifest. Historical scripted
-- deployments can exercise the same routes with their own explicit state.
appWithReleaseState :: Bool -> AppCache -> EthClient -> EthClient -> Config -> Maybe DbPool -> Manager -> RateLimiter -> FaucetGuardState -> IO Aeson.Value -> Maybe DiscordConfig -> ScottyM ()
appWithReleaseState deployed = appWithReleaseAndKernelAa deployed Nothing

appWithKernelAa :: Maybe KernelGatewayConfig -> AppCache -> EthClient -> EthClient -> Config -> Maybe DbPool -> Manager -> RateLimiter -> FaucetGuardState -> IO Aeson.Value -> Maybe DiscordConfig -> ScottyM ()
appWithKernelAa = appWithReleaseAndKernelAa Manifest.releaseIsDeployed

appWithReleaseAndKernelAa :: Bool -> Maybe KernelGatewayConfig -> AppCache -> EthClient -> EthClient -> Config -> Maybe DbPool -> Manager -> RateLimiter -> FaucetGuardState -> IO Aeson.Value -> Maybe DiscordConfig -> ScottyM ()
appWithReleaseAndKernelAa deployed kernelAa cache client perpsClient cfg mPool manager rpcLimiter faucetGuardState getReadiness discordConfig = do
  defaultHandler apiDefaultHandler
  middleware $ perpsReleaseMiddleware deployed
  post "/api/rpc" $ handlePublicRpc (cfgPerpsChainId cfg)
    (kgcOriginToken <$> kernelAa)
    perpsClient rpcLimiter
  get "/api/readiness" $ do
    supplied <- fmap LT.toStrict <$> header "X-Plether-AA-Proxy-Token"
    setHeader "Cache-Control" "no-store"
    case kernelAa of
      Just kernel | maybe False (constantTimeTextEq $ kgcOriginToken kernel) supplied ->
        liftIO getReadiness >>= json
      _ -> status status403 >> json (Aeson.object ["error" .= ("Forbidden" :: Text)])
  middleware $ corsMiddleware cfg discordConfig
  middleware $ gzip defaultGzipSettings {gzipFiles = GzipCompress}

  case mPool of
    Just pool ->
      registerLegalTermsWithReferralsRoutes
        pool
        (cfgPerpsChainId cfg)
        deployed
        (resolveOwnerForReferrals kernelAa cfg perpsClient)
    Nothing -> pure ()

  case if deployed then mPool else Nothing of
    Just pool -> do
      registerPasskeyNameRoutes (cachePrivyVerifier cache) pool manager
      let verifyTradingAccount = verifyOwnedTradingAccountForDeployment kernelAa cfg perpsClient
      registerInsightsRegistrationRoutes pool verifyTradingAccount cfg manager
      registerDivisionsRegistrationRoutes pool verifyTradingAccount cfg manager discordConfig
      registerReferralRoutes pool kernelAa cfg perpsClient
    Nothing -> pure ()

  get "/api/health" $ do
    status status200
    json ("{\"status\":\"ok\"}" :: Text)

  get "/api/aa/status" $ do
    let releaseConfigured =
          isRight $
            validatePerpsV2ReleaseConfig
              (cfgPerpsChainId cfg)
              (cfgPerpsOrderRouter cfg)
              (cfgPerpsOrderLifecycleBook cfg)
              (cfgPerpsCfdEngine cfg)
              (cfgPerpsMarginClearinghouse cfg)
              (cfgPerpsHousePool cfg)
              (cfgPerpsIndexerStartBlock cfg)
        sponsorshipEnabled = maybe False (maybe False kscEnabled . kgcSponsorship) kernelAa
        ethGasEnabled = maybe False kgcEthModeEnabled kernelAa
        kernelDeployment = fmap (kpDeployment . kgcProfile) kernelAa
        entryPoint = fmap (kpEntryPoint . kgcProfile) kernelAa
    status status200
    json $
      Aeson.object
        [ "manifestVersion" .= perpsV2ManifestVersion
        , "testnetMarginFundingEnabled" .= cfgTestnetMarginFundingEnabled cfg
        , "chainId" .= cfgPerpsChainId cfg
        , "deploymentBlock" .= perpsV2DeploymentBlock
        , "settlementToken" .= cfgPerpsSettlementToken cfg
        , "orderRouter" .= cfgPerpsOrderRouter cfg
        , "orderInterfaceVersion" .= (3 :: Int)
        , "orderLifecycleBook" .= cfgPerpsOrderLifecycleBook cfg
        , "cfdEngine" .= cfgPerpsCfdEngine cfg
        , "marginClearinghouse" .= cfgPerpsMarginClearinghouse cfg
        , "housePool" .= cfgPerpsHousePool cfg
        , "policyEvaluator" .= perpsV2PolicyEvaluator
        , "positionProtectionBook" .= perpsV2PositionProtectionBook
        , "perpsPublicLens" .= perpsV2PublicLens
        , "calldataPolicy" .= perpsV2CalldataPolicy
        -- A configured lifecycle book makes startup perform the coherent-block
        -- graph and runtime-code verification before the server can listen.
        , "bindingsVerified" .= releaseConfigured
        , "sponsorshipEnabled" .= sponsorshipEnabled
        , "ethGasEnabled" .= ethGasEnabled
        , "kernelDeployment" .= kernelDeployment
        , "entryPoint" .= entryPoint
        ]

  post "/api/testnet/margin-funding" $ do
    setHeader "Cache-Control" "no-store"
    accepted <- marginFundingGuard faucetGuardState cfg False
    when accepted $ do
      MarginFundingRequest owner address <- jsonData
      if not (isValidAddress owner && isValidAddress address) ||
          T.toLower owner == "0x0000000000000000000000000000000000000000" ||
          T.toLower address == "0x0000000000000000000000000000000000000000"
        then handleError $ E.invalidAddress "A nonzero owner and Trading Account are required."
        else case mPool of
          Just pool -> liftIO (MarginFunding.claimMarginFunding pool perpsClient cfg kernelAa owner address) >>= handleResult
          Nothing -> handleServiceUnavailable $ E.networkError "Test funding is unavailable."

  get "/api/testnet/margin-funding/:id" $ do
    setHeader "Cache-Control" "no-store"
    accepted <- marginFundingGuard faucetGuardState cfg True
    when accepted $ do
      identifier <- pathParam "id"
      case mPool of
        Just pool -> liftIO (MarginFunding.marginFundingStatus pool cfg kernelAa identifier) >>= handleResult
        Nothing -> handleServiceUnavailable $ E.networkError "Test funding is unavailable."

  post "/api/testnet/faucet" $ case kernelAa of
    Just _ -> do
      setHeader "Cache-Control" "no-store"
      handleError $ E.upgradeRequired "Use Trading Account welcome funding on this deployment."
    Nothing -> do
      suppliedToken <- fmap LT.toStrict <$> header "X-Plether-Faucet-Proxy-Token"
      suppliedClientIp <- fmap LT.toStrict <$> header "CF-Connecting-IP"
      case
          authenticateFaucetRequest
            (cfgFaucetGuardConfig cfg)
            suppliedToken
            suppliedClientIp
        of
        Left failure -> handleFaucetGuardFailure failure
        Right (guardConfig, clientId) -> do
          TestnetFaucetRequest maybeAddress acceptsAsync <- jsonData
          guardResult <-
            liftIO $
              checkFaucetRequest
                faucetGuardState
                guardConfig
                clientId
                acceptsAsync
          case guardResult of
            Left failure -> handleFaucetGuardFailure failure
            Right () -> do
              liftIO $ logFaucetGuardAccepted clientId
              case maybeAddress of
                Just addr
                  | isValidAddress addr ->
                      case mPool of
                        Just pool ->
                          liftIO (claimTestnetFaucet pool perpsClient cfg addr) >>= handleResult
                        Nothing ->
                          handleServiceUnavailable $
                            E.internalError "DATABASE_URL is not configured; testnet faucet is unavailable"
                Just addr -> handleError $ E.invalidAddress addr
                Nothing -> handleError $ E.invalidAddress "address is required"

  post "/api/aa/kernel/rpc" $ do
    setHeader "Cache-Control" "no-store"
    case kernelAa of
      Just kernel -> handleKernelAaRpc kernel cfg mPool perpsClient manager
      Nothing -> status status503 >> json (Aeson.object ["error" .= ("Kernel AA is unavailable" :: Text)])

  get "/api/protocol/status" $ do
    result <- liftIO $ getProtocolStatus cache client cfg mPool
    handleResult result

  get "/api/protocol/config" $ do
    result <- liftIO $ getProtocolConfig client perpsClient cfg
    handleResult result

  get "/api/user/:address/dashboard" $ do
    addr <- pathParam "address"
    if isValidAddress addr
      then do
        result <- liftIO $ getUserDashboard cache client cfg addr
        handleResult result
      else handleError $ E.invalidAddress addr

  get "/api/user/:address/balances" $ do
    addr <- pathParam "address"
    if isValidAddress addr
      then do
        result <- liftIO $ getUserBalances client cfg addr
        handleResult result
      else handleError $ E.invalidAddress addr

  get "/api/user/:address/positions" $ do
    addr <- pathParam "address"
    if isValidAddress addr
      then do
        result <- liftIO $ getUserPositions client cfg addr
        handleResult result
      else handleError $ E.invalidAddress addr

  get "/api/user/:address/allowances" $ do
    addr <- pathParam "address"
    if isValidAddress addr
      then do
        result <- liftIO $ getUserAllowances cache client cfg addr
        handleResult result
      else handleError $ E.invalidAddress addr

  get "/api/quotes/mint" $ do
    mAmount <- queryParamMaybe "amount"
    case mAmount >>= parseAmount of
      Just amount | amount > 0 -> do
        result <- liftIO $ getMintQuote client cfg amount
        handleResult result
      _ -> handleError $ E.invalidAmount "amount must be a positive integer"

  get "/api/quotes/burn" $ do
    mAmount <- queryParamMaybe "amount"
    case mAmount >>= parseAmount of
      Just amount | amount > 0 -> do
        result <- liftIO $ getBurnQuote client cfg amount
        handleResult result
      _ -> handleError $ E.invalidAmount "amount must be a positive integer"

  get "/api/quotes/zap" $ do
    mDirection <- queryParamMaybe "direction"
    mAmount <- queryParamMaybe "amount"
    case (mDirection, mAmount >>= parseAmount) of
      (Just dir, Just amount) | amount > 0 && (dir == "buy" || dir == "sell") -> do
        result <- liftIO $ getZapQuote client cfg dir amount
        handleResult result
      (Nothing, _) -> handleError $ E.invalidAmount "direction parameter required (buy or sell)"
      (_, Nothing) -> handleError $ E.invalidAmount "amount must be a positive integer"
      _ -> handleError $ E.invalidAmount "invalid parameters"

  get "/api/quotes/trade" $ do
    mFrom <- queryParamMaybe "from"
    mAmount <- queryParamMaybe "amount"
    case (mFrom, mAmount >>= parseAmount) of
      (Just from, Just amount) | amount > 0 && (from == "usdc" || from == "bear") -> do
        result <- liftIO $ getTradeQuote client cfg from amount
        handleResult result
      (Nothing, _) -> handleError $ E.invalidAmount "from parameter required (usdc or bear)"
      (_, Nothing) -> handleError $ E.invalidAmount "amount must be a positive integer"
      _ -> handleError $ E.invalidAmount "invalid parameters"

  get "/api/quotes/leverage" $ do
    mSide <- queryParamMaybe "side"
    mPrincipal <- queryParamMaybe "principal"
    mLeverage <- queryParamMaybe "leverage"
    case (mSide, mPrincipal >>= parseAmount, mLeverage >>= parseAmount) of
      (Just side, Just principal, Just leverage)
        | principal > 0 && leverage > 0 && (side == "bear" || side == "bull") -> do
            result <- liftIO $ getLeverageQuote client cfg side principal leverage
            handleResult result
      (Nothing, _, _) -> handleError $ E.invalidSide "side parameter required"
      (_, Nothing, _) -> handleError $ E.invalidAmount "principal must be a positive integer"
      (_, _, Nothing) -> handleError $ E.invalidAmount "leverage must be a positive integer"
      _ -> handleError $ E.invalidAmount "invalid parameters"

  get "/api/insights/v1/competitions/current" $
    case mPool of
      Just pool -> liftIO (getCurrentCompetitionResponse pool cfg) >>= handleResult
      Nothing -> insightsUnavailable

  get "/api/insights/v1/competitions/:slug/leaderboard" $ do
    slug <- pathParam "slug"
    mLimit <- queryParamMaybe "limit"
    mCursor <- queryParamMaybe "cursor"
    mSearch <- queryParamMaybe "search"
    case (traverse parseNonNegativeInt mLimit, traverse parseNonNegativeInt mCursor) of
      (Just parsedLimit, Just parsedCursor) ->
        case mPool of
          Just pool -> do
            result <-
              liftIO $
                getCompetitionLeaderboardResponse
                  pool
                  cfg
                  slug
                  mSearch
                  (maybe 50 id parsedLimit)
                  (maybe 0 id parsedCursor)
            handleResult result
          Nothing -> insightsUnavailable
      (Nothing, _) -> handleError $ E.invalidAmount "limit must be a non-negative integer"
      (_, Nothing) -> handleError $ E.invalidAmount "cursor must be a non-negative integer"

  get "/api/insights/v1/competitions/:slug/wallets/:address" $ do
    slug <- pathParam "slug"
    addr <- pathParam "address"
    mActivityLimit <- queryParamMaybe "activityLimit"
    case traverse parseNonNegativeInt mActivityLimit of
      Nothing -> handleError $ E.invalidAmount "activityLimit must be a non-negative integer"
      Just parsedLimit ->
        case mPool of
          Just pool -> do
            result <-
              liftIO $
                getCompetitionWalletResponse
                  pool
                  cfg
                  slug
                  addr
                  (maybe 100 id parsedLimit)
            handleResult result
          Nothing -> insightsUnavailable

  get "/api/insights/v1/status" $
    case mPool of
      Just pool -> liftIO (getInsightsDataStatusResponse pool cfg) >>= handleResult
      Nothing -> insightsUnavailable

  get "/api/insights/v1/divisions/traders" $
    case mPool of
      Just pool -> liftIO (getDivisionsTradersResponse pool cfg) >>= handleResult
      Nothing -> insightsUnavailable

  get "/api/insights/v1/divisions/current" $
    case mPool of
      Just pool -> liftIO (getDivisionsCurrentResponse pool cfg) >>= handleResult
      Nothing -> insightsUnavailable

  get "/api/insights/v1/divisions/history" $ do
    mWeek <- queryParamMaybe "week"
    case traverse parseNonNegativeInt mWeek of
      Nothing -> handleError $ E.invalidAmount "week must be a non-negative integer timestamp"
      Just week -> case mPool of
        Just pool -> liftIO (getDivisionsHistoryResponse pool cfg week) >>= handleResult
        Nothing -> insightsUnavailable

  get "/api/insights/v1/divisions/stats" $
    case mPool of
      Just pool -> liftIO (getDivisionsStatsResponse pool cfg) >>= handleResult
      Nothing -> insightsUnavailable

  get "/api/insights/v1/divisions/live" $
    case mPool of
      Just pool -> liftIO (getDivisionsLiveResponse pool cfg) >>= handleResult
      Nothing -> insightsUnavailable

  get "/api/insights/v1/divisions/live/summary" $
    case mPool of
      Just pool -> liftIO (getDivisionsLiveSummaryResponse pool cfg) >>= handleResult
      Nothing -> insightsUnavailable

  get "/api/insights/v1/divisions/wallets/:address" $ do
    addr <- pathParam "address"
    if not (isValidAddress addr)
      then handleError $ E.invalidAmount "address must be a valid 0x-prefixed 20-byte Ethereum address"
      else case mPool of
        Just pool -> liftIO (getDivisionsWalletContextResponse pool perpsClient cfg addr) >>= handleResult
        Nothing -> insightsUnavailable

  get "/api/insights/v1/liquidity/settlements" $
    case mPool of
      Just pool -> liftIO (getLiquiditySettlementsResponse pool cfg) >>= handleResult
      Nothing -> insightsUnavailable

  get "/api/insights/v1/liquidity/forensics" $
    case mPool of
      Just pool -> liftIO (getLiquidityForensicsResponse pool cfg) >>= handleResult
      Nothing -> insightsUnavailable

  get "/api/insights/v1/liquidity/efficiency" $
    case mPool of
      Just pool -> liftIO (getLiquidityEfficiencyResponse pool cfg) >>= handleResult
      Nothing -> insightsUnavailable

  get "/api/insights/v1/liquidity/solvency" $
    liftIO (getLiquiditySolvencyResponse perpsClient cfg) >>= handleResult

  get "/api/insights/v1/liquidity/degraded-risk" $
    case mPool of
      Just pool -> liftIO (getLiquidityDegradedRiskResponse pool perpsClient cfg) >>= handleResult
      Nothing -> insightsUnavailable

  get "/api/insights/v1/liquidity/attribution" $ do
    mRange <- queryParamMaybe "range"
    let requestedRange = maybe "7d" id mRange
    case insightsAttributionPointCount requestedRange of
      Nothing -> handleError $ E.invalidAmount "range must be one of 7d, 30d, or 90d"
      Just _ ->
        case mPool of
          Just pool -> do
            let deployment =
                  VaultPerformanceDeployment
                    { vpdChainId = cfgPerpsChainId cfg
                    , vpdHousePool = cfgVaultHistoryHousePoolAddress cfg
                    , vpdSeniorVault = cfgVaultHistorySeniorVaultAddress cfg
                    , vpdJuniorVault = cfgVaultHistoryJuniorVaultAddress cfg
                    }
            liftIO (getInsightsVaultAttributionHistory pool deployment requestedRange) >>= handleResult
          Nothing -> insightsUnavailable

  get "/api/insights/v1/liquidity/epochs/:epoch" $ do
    rawEpoch <- pathParam "epoch"
    case parseStrictUnsignedInteger rawEpoch of
      Nothing -> handleError $ E.invalidAmount "epoch must be a non-negative integer"
      Just epochNum ->
        case mPool of
          Just pool -> liftIO (getLiquidityEpochResponse pool cfg epochNum) >>= handleResult
          Nothing -> insightsUnavailable

  get "/api/insights/v1/execution/quality" $
    case mPool of
      Just pool -> liftIO (getExecutionQualityResponse pool cfg) >>= handleResult
      Nothing -> insightsUnavailable

  get "/api/insights/v1/execution/trades" $ do
    mLimit <- queryParamMaybe "limit"
    case traverse parseNonNegativeInt mLimit of
      Nothing -> handleError $ E.invalidAmount "limit must be a non-negative integer"
      Just parsedLimit ->
        case mPool of
          Just pool -> liftIO (getExecutionTradesResponse pool cfg (maybe 30 id parsedLimit)) >>= handleResult
          Nothing -> insightsUnavailable

  get "/api/insights/v1/tx/:txHash" $ do
    txHash <- pathParam "txHash"
    if not (isValidTxHash txHash)
      then handleError $ E.invalidAmount "txHash must be a 0x-prefixed 32-byte hex string"
      else case mPool of
        Just pool -> liftIO (getTransactionResponse pool perpsClient cfg txHash) >>= handleResult
        Nothing -> insightsUnavailable

  get "/api/insights/v1/tx/:txHash/trace" $ do
    txHash <- pathParam "txHash"
    if not (isValidTxHash txHash)
      then handleError $ E.invalidAmount "txHash must be a 0x-prefixed 32-byte hex string"
      else case mPool of
        Just pool -> liftIO (getTransactionTraceResponse pool perpsClient cfg txHash) >>= handleResult
        Nothing -> insightsUnavailable

  get "/api/insights/v1/keepers/status" $
    case mPool of
      Just pool -> liftIO (getKeepersStatusResponse pool perpsClient cfg) >>= handleResult
      Nothing -> insightsUnavailable

  get "/api/insights/v1/protocol/manifest" $
    liftIO (getProtocolManifestResponse mPool perpsClient cfg kernelAa) >>= handleResult

  get "/api/insights/v1/oracle/health" $
    case mPool of
      Just pool -> liftIO (getOracleHealthResponse pool perpsClient cfg) >>= handleResult
      Nothing -> insightsUnavailable

  get "/api/insights/v1/oracle/updates/:id" $ do
    updateId <- pathParam "id"
    case mPool of
      Just pool -> liftIO (getOracleUpdateDetailResponse pool perpsClient cfg updateId) >>= handleResult
      Nothing -> insightsUnavailable

  get "/api/insights/v1/oracle/feeds/:feedId" $ do
    feedIdParam <- pathParam "feedId"
    case mPool of
      Just pool -> liftIO (getOracleFeedDetailResponse pool perpsClient cfg feedIdParam) >>= handleResult
      Nothing -> insightsUnavailable

  get "/api/insights/v1/treasury/overview" $
    case mPool of
      Just pool -> liftIO (getTreasuryOverviewResponse pool perpsClient cfg kernelAa) >>= handleResult
      Nothing -> insightsUnavailable

  get "/api/insights/v1/trading-accounts/overview" $
    case mPool of
      Just pool ->
        liftIO (getTradingAccountsOverviewResponse pool perpsClient manager cfg kernelAa)
          >>= handleResult
      Nothing -> insightsUnavailable

  get "/api/insights/v1/trading-accounts/:address" $ do
    addr <- pathParam "address"
    if not (isValidAddress addr)
      then handleError $ E.invalidAddress addr
      else case mPool of
        Just pool ->
          liftIO (getTradingAccountDetailResponse pool perpsClient cfg kernelAa addr)
            >>= handleResult
        Nothing -> insightsUnavailable

  get "/api/insights/v1/sponsored/status" $
    case mPool of
      Just pool -> liftIO (getSponsoredStatusResponse pool perpsClient manager cfg kernelAa) >>= handleResult
      Nothing -> insightsUnavailable

  get "/api/insights/v1/sponsored/operations" $ do
    mLimit <- queryParamMaybe "limit"
    mStatus <- queryParamMaybe "status"
    mOp <- queryParamMaybe "op"
    case traverse parseNonNegativeInt mLimit of
      Nothing -> handleError $ E.invalidAmount "limit must be a non-negative integer"
      Just parsedLimit ->
        case mPool of
          Just pool ->
            liftIO (getSponsoredOperationsResponse pool cfg kernelAa (maybe 50 id parsedLimit) mStatus mOp) >>= handleResult
          Nothing -> insightsUnavailable

  get "/api/insights/v1/infra/status" $
    case mPool of
      Just pool -> liftIO (getInfraStatusResponse pool perpsClient manager cfg kernelAa) >>= handleResult
      Nothing -> insightsUnavailable

  get "/api/insights/v1/overview" $
    case mPool of
      Just pool -> liftIO (getOverviewResponse pool perpsClient manager cfg kernelAa) >>= handleResult
      Nothing -> insightsUnavailable

  get "/api/insights/v1/keepers/activity" $ do
    mLimit <- queryParamMaybe "limit"
    case traverse parseNonNegativeInt mLimit of
      Nothing -> handleError $ E.invalidAmount "limit must be a non-negative integer"
      Just parsedLimit ->
        case mPool of
          Just pool -> liftIO (getKeepersActivityResponse pool perpsClient cfg (maybe 50 id parsedLimit)) >>= handleResult
          Nothing -> insightsUnavailable

  get "/api/insights/v1/keepers/:address" $ do
    addr <- pathParam "address"
    mLimit <- queryParamMaybe "limit"
    if not (isValidAddress addr)
      then handleError $ E.invalidAddress addr
      else case traverse parseNonNegativeInt mLimit of
        Nothing -> handleError $ E.invalidAmount "limit must be a non-negative integer"
        Just parsedLimit ->
          case mPool of
            Just pool ->
              liftIO (getKeeperDetailResponse pool perpsClient cfg addr (maybe 50 id parsedLimit))
                >>= handleResult
            Nothing -> insightsUnavailable

  get "/api/insights/v1/wallets/:address/summary" $ do
    addr <- pathParam "address"
    mLimit <- queryParamMaybe "limit"
    if not (isValidAddress addr)
      then handleError $ E.invalidAddress addr
      else case traverse parseNonNegativeInt mLimit of
        Nothing -> handleError $ E.invalidAmount "limit must be a non-negative integer"
        Just parsedLimit ->
          case mPool of
            Just pool ->
              liftIO (getWalletSummaryResponse pool perpsClient cfg addr (maybe 50 id parsedLimit))
                >>= handleResult
            Nothing -> insightsUnavailable

  get "/api/insights/v1/market/exposure" $ do
    case mPool of
      Just pool ->
        liftIO (getMarketExposureResponse pool (Just perpsClient) cfg)
          >>= handleResult
      Nothing -> insightsUnavailable

  get "/api/insights/v1/market/fad-risk" $ do
    case mPool of
      Just pool ->
        liftIO (getMarketFadRiskResponse pool perpsClient cfg)
          >>= handleResult
      Nothing -> insightsUnavailable

  get "/api/insights/v1/protocol/events" $ do
    mCategory <- queryParamMaybe "category"
    mEvent <- queryParamMaybe "event"
    mContract <- queryParamMaybe "contract"
    mBeforeBlock <- queryParamMaybe "beforeBlock"
    mBeforeLog <- queryParamMaybe "beforeLog"
    mLimit <- queryParamMaybe "limit"
    case (traverse parseNonNegativeInt mLimit, traverse parseNonNegativeInteger mBeforeBlock, traverse parseNonNegativeInteger mBeforeLog) of
      (Just parsedLimit, Just parsedBeforeBlock, Just parsedBeforeLog) ->
        case mPool of
          Just pool ->
            liftIO
              ( getProtocolEventsResponse
                  pool
                  cfg
                  mCategory
                  mEvent
                  mContract
                  parsedBeforeBlock
                  parsedBeforeLog
                  (maybe 50 id parsedLimit)
              )
              >>= handleResult
          Nothing -> insightsUnavailable
      _ -> handleError $ E.invalidAmount "limit, beforeBlock, and beforeLog must be non-negative integers"

  get "/api/insights/v1/liquidity/events" $ do
    mTranche <- queryParamMaybe "tranche"
    mCategory <- queryParamMaybe "category"
    mBeforeBlock <- queryParamMaybe "beforeBlock"
    mBeforeLog <- queryParamMaybe "beforeLog"
    mLimit <- queryParamMaybe "limit"
    case (traverse parseNonNegativeInt mLimit, traverse parseNonNegativeInteger mBeforeBlock, traverse parseNonNegativeInteger mBeforeLog) of
      (Just parsedLimit, Just parsedBeforeBlock, Just parsedBeforeLog) ->
        case mPool of
          Just pool ->
            liftIO
              ( getLiquidityEventsResponse
                  pool
                  cfg
                  mTranche
                  mCategory
                  parsedBeforeBlock
                  parsedBeforeLog
                  (maybe 50 id parsedLimit)
              )
              >>= handleResult
          Nothing -> insightsUnavailable
      _ -> handleError $ E.invalidAmount "limit, beforeBlock, and beforeLog must be non-negative integers"

  get "/api/insights/v1/execution/events" $ do
    mCategory <- queryParamMaybe "category"
    mBeforeBlock <- queryParamMaybe "beforeBlock"
    mBeforeLog <- queryParamMaybe "beforeLog"
    mLimit <- queryParamMaybe "limit"
    case (traverse parseNonNegativeInt mLimit, traverse parseNonNegativeInteger mBeforeBlock, traverse parseNonNegativeInteger mBeforeLog) of
      (Just parsedLimit, Just parsedBeforeBlock, Just parsedBeforeLog) ->
        case mPool of
          Just pool ->
            liftIO
              ( getExecutionEventsResponse
                  pool
                  cfg
                  mCategory
                  parsedBeforeBlock
                  parsedBeforeLog
                  (maybe 50 id parsedLimit)
              )
              >>= handleResult
          Nothing -> insightsUnavailable
      _ -> handleError $ E.invalidAmount "limit, beforeBlock, and beforeLog must be non-negative integers"

  get "/api/insights/v1/wallets/:address/events" $ do
    addr <- pathParam "address"
    mSource <- queryParamMaybe "source"
    mBeforeBlock <- queryParamMaybe "beforeBlock"
    mBeforeLog <- queryParamMaybe "beforeLog"
    mLimit <- queryParamMaybe "limit"
    if not (isValidAddress addr)
      then handleError $ E.invalidAddress addr
      else case (traverse parseNonNegativeInt mLimit, traverse parseNonNegativeInteger mBeforeBlock, traverse parseNonNegativeInteger mBeforeLog) of
        (Just parsedLimit, Just parsedBeforeBlock, Just parsedBeforeLog) ->
          case mPool of
            Just pool ->
              liftIO
                ( getWalletEventsResponse
                    pool
                    cfg
                    addr
                    mSource
                    parsedBeforeBlock
                    parsedBeforeLog
                    (maybe 60 id parsedLimit)
                )
                >>= handleResult
            Nothing -> insightsUnavailable
        _ -> handleError $ E.invalidAmount "limit, beforeBlock, and beforeLog must be non-negative integers"

  get "/api/insights/v1/wallets/:address/exposure" $ do
    addr <- pathParam "address"
    if not (isValidAddress addr)
      then handleError $ E.invalidAddress addr
      else case mPool of
        Just pool ->
          liftIO (getWalletExposureResponse pool perpsClient cfg addr)
            >>= handleResult
        Nothing -> insightsUnavailable

  get "/api/insights/v1/wallets/:address/positions/:positionId" $ do
    addr <- pathParam "address"
    posId <- pathParam "positionId"
    if not (isValidAddress addr)
      then handleError $ E.invalidAddress addr
      else if T.null (T.strip posId) || T.length posId > 80
        then handleError $ E.invalidAmount "Invalid positionId"
        else case mPool of
          Just pool ->
            liftIO (getWalletPositionDetailResponse pool perpsClient cfg addr posId)
              >>= handleResult
          Nothing -> insightsUnavailable

  case mPool of
    Just pool -> do
      get "/api/user/:address/history" $ do
        addr <- pathParam "address"
        if isValidAddress addr
          then do
            params <- historyParams
            result <- liftIO $ getHistory pool client cfg addr params
            handleResult result
          else handleError $ E.invalidAddress addr

      get "/api/user/:address/history/leverage" $ do
        addr <- pathParam "address"
        if isValidAddress addr
          then do
            params <- historyParams
            result <- liftIO $ getLeverageHistory pool client cfg addr params
            handleResult result
          else handleError $ E.invalidAddress addr

      get "/api/user/:address/history/lending" $ do
        addr <- pathParam "address"
        if isValidAddress addr
          then do
            params <- historyParams
            result <- liftIO $ getLendingHistory pool client cfg addr params
            handleResult result
          else handleError $ E.invalidAddress addr

      get "/api/perps/accounts/:address/orders" $ do
        addr <- pathParam "address"
        if isValidAddress addr
          then do
            limit <- perpsHistoryLimit
            mCursor <- queryParamMaybe "cursor"
            mRouter <- queryParamMaybe "router"
            case (traverse parseHistoryCursor mCursor, validateRouterParam mRouter) of
              (Just cursor, Just router) -> do
                result <- liftIO $ getPerpsAccountOrders pool cfg router addr limit cursor
                handleResult result
              (Nothing, _) ->
                handleError $ E.invalidAmount "cursor must be blockNumber:tieBreaker"
              (_, Nothing) ->
                handleError $ E.invalidAddress $ maybe "" id mRouter
          else handleError $ E.invalidAddress addr

      get "/api/perps/accounts/:address/protections" $ do
        addr <- pathParam "address"
        limit <- perpsHistoryLimit
        mCursor <- queryParamMaybe "cursor"
        mBook <- queryParamMaybe "book"
        if not (isValidAddress addr) then handleError $ E.invalidAddress addr
        else if not (validProtectionBook mBook) then handleError $ E.invalidAmount "book must match the active v1.2.1 release"
        else case traverse parseProtectionCursor mCursor of
          Nothing -> handleError $ E.invalidAmount "cursor must be a positive protection ID"
          Just cursor -> liftIO (getProtectionHistory pool cfg addr limit cursor) >>= handleResult

      get "/api/perps/protections/:id/execution" $ do
        protectionId <- pathParam "id"
        mBook <- queryParamMaybe "book"
        setHeader "Cache-Control" "no-store"
        if not (validProtectionBook mBook) then handleError $ E.invalidAmount "book must match the active v1.2.1 release"
        else case parseProtectionCursor protectionId of
          Just pid -> liftIO (getProtectionExecution pool cfg pid) >>= handleResult
          Nothing -> handleError $ E.invalidAmount "id must be a positive uint64"

      get "/api/perps/protections/:id/events" $ do
        protectionId <- pathParam "id"
        limit <- perpsHistoryLimit
        mCursor <- queryParamMaybe "cursor"
        mBook <- queryParamMaybe "book"
        if not (validProtectionBook mBook) then handleError $ E.invalidAmount "book must match the active v1.2.1 release"
        else case (parseProtectionCursor protectionId, traverse parseHistoryCursor mCursor) of
          (Just pid, Just cursor) -> liftIO (getProtectionEvents pool cfg pid limit cursor) >>= handleResult
          _ -> handleError $ E.invalidAmount "id must be a positive uint64 and cursor must be blockNumber:logIndex"

      get "/api/perps/accounts/:address/activity" $ do
        addr <- pathParam "address"
        if isValidAddress addr
          then do
            limit <- perpsHistoryLimit
            mCursor <- queryParamMaybe "cursor"
            mRouter <- queryParamMaybe "router"
            case (traverse parseHistoryCursor mCursor, validateRouterParam mRouter) of
              (Just cursor, Just router) -> do
                result <- liftIO $ getPerpsAccountActivity pool cfg router addr limit cursor
                handleResult result
              (Nothing, _) ->
                handleError $ E.invalidAmount "cursor must be blockNumber:tieBreaker"
              (_, Nothing) ->
                handleError $ E.invalidAddress $ maybe "" id mRouter
          else handleError $ E.invalidAddress addr

      get "/api/perps/indexer/status" $ do
        result <- liftIO $ getPerpsIndexerStatusResponse pool cfg
        handleResult result

      get "/api/perps/orders/:orderId/wait" $ do
        setHeader "Cache-Control" "no-store"
        rawOrderId <- pathParam "orderId"
        mAccount <- queryParamMaybe "account"
        mRouter <- queryParamMaybe "router"
        mTimeoutSeconds <- queryParamMaybe "timeoutSeconds"
        afterExecution <- queryParamMaybe "afterExecution"
        case (parsePositiveInteger rawOrderId, traverse parsePositiveInt mTimeoutSeconds, validateRouterParam mRouter) of
          (Just orderId, Just timeoutSeconds, Just router)
            | not (maybe True validExecutionVersion afterExecution) ->
                handleError $ E.invalidAmount "afterExecution must be none or transactionHash:submitting/submitted"
            | maybe True isValidAddress mAccount -> do
                result <- liftIO $
                  waitForPerpsOrderTerminal pool cfg router orderId mAccount (maybe 60 id timeoutSeconds) afterExecution
                handleResult result
            | otherwise ->
                handleError $ E.invalidAddress $ maybe "" id mAccount
          (Nothing, _, _) ->
            handleError $ E.invalidAmount "orderId must be a positive integer"
          (_, Nothing, _) ->
            handleError $ E.invalidAmount "timeoutSeconds must be a positive integer"
          (_, _, Nothing) ->
            handleError $ E.invalidAddress $ maybe "" id mRouter
    Nothing -> pure ()

  get "/api/perps/market/stats" $ do
    queryKeys <- currentQueryKeys
    if not $ null queryKeys
      then handleError $ E.invalidAmount "market stats does not accept query parameters"
      else case mPool of
        Just pool -> do
          (_, result) <-
            liftIO $
              runSingleFlightCache
                (cachePerpsMarketStats cache)
                ()
                isRight
                (getPerpsMarketStatsResponse pool cfg)
          handleResult result
        Nothing ->
          handleServiceUnavailable $
            E.internalError "DATABASE_URL is not configured; perps market stats are unavailable"

  get "/api/perps/vaults/history" $ do
    queryKeys <- currentQueryKeys
    mRange <- queryParamMaybe "range"
    mInterval <- queryParamMaybe "interval"
    if not $ isCanonicalVaultPerformanceRequest queryKeys mRange mInterval
      then
        handleError $
          E.invalidAmount "vault history is restricted to range=7d or range=30d and interval=3600"
      else case mPool of
        Just pool -> do
          let deployment =
                VaultPerformanceDeployment
                  { vpdChainId = cfgPerpsChainId cfg
                  , vpdHousePool = cfgVaultHistoryHousePoolAddress cfg
                  , vpdSeniorVault = cfgVaultHistorySeniorVaultAddress cfg
                  , vpdJuniorVault = cfgVaultHistoryJuniorVaultAddress cfg
                  }
          result <- liftIO $ getVaultPerformanceHistory pool deployment (maybe "7d" id mRange)
          handleResult result
        Nothing ->
          handleServiceUnavailable $
            E.internalError "DATABASE_URL is not configured; vault performance history is unavailable"

  get "/api/perps/vaults/activity" $ do
    queryKeys <- currentQueryKeys
    if not $ null queryKeys
      then handleError $ E.invalidAmount "vault activity does not accept query parameters"
      else case mPool of
        Nothing ->
          handleServiceUnavailable $
            E.internalError "DATABASE_URL is not configured; vault activity is unavailable"
        Just pool -> do
          response <- liftIO $ getVaultActivity pool $ vaultActivityDeployment cfg
          case response of
            Just value -> handleResult $ Right value
            Nothing ->
              handleServiceUnavailable $
                E.internalError "Vault activity is backfilling confirmed Alchemy logs"

  get "/api/perps/vaults/:tranche/accounts/:address/request-ids" $ do
    tranche <- T.toLower <$> pathParam "tranche"
    account <- pathParam "address"
    queryKeys <- currentQueryKeys
    mLimit <- queryParamMaybe "limit"
    mCursor <- queryParamMaybe "cursor"
    let knownQuery = all (`elem` ["limit", "cursor"]) queryKeys
        uniqueQuery = countKey "limit" queryKeys <= 1 && countKey "cursor" queryKeys <= 1
        parsedLimit = maybe (Just 100) parseStrictPositiveInt mLimit
        parsedCursor = traverse parseStrictUnsignedInteger mCursor
    case (tranche `elem` ["senior", "junior"], isStrictVaultAccountAddress account, knownQuery && uniqueQuery, parsedLimit, parsedCursor, mPool) of
      (False, _, _, _, _, _) ->
        handleError $ E.invalidAmount "tranche must be senior or junior"
      (_, False, _, _, _, _) -> handleError $ E.invalidAddress account
      (_, _, False, _, _, _) ->
        handleError $ E.invalidAmount "only one limit and one cursor parameter are accepted"
      (_, _, _, Just limit, Just cursor, Just pool)
        | limit <= 250 -> do
            response <-
              liftIO $
                getVaultAccountRequestIds
                  pool
                  (vaultActivityDeployment cfg)
                  tranche
                  account
                  limit
                  cursor
            case response of
              Just value -> handleResult $ Right value
              Nothing ->
                handleServiceUnavailable $
                  E.internalError "Vault request discovery is backfilling confirmed Alchemy logs"
        | otherwise -> handleError $ E.invalidAmount "limit must be between 1 and 250"
      (_, _, _, Nothing, _, _) ->
        handleError $ E.invalidAmount "limit must be an unsigned integer between 1 and 250"
      (_, _, _, _, Nothing, _) ->
        handleError $ E.invalidAmount "cursor must be an unsigned request ID"
      (_, _, _, _, _, Nothing) ->
        handleServiceUnavailable $
          E.internalError "DATABASE_URL is not configured; vault request discovery is unavailable"

  get "/api/perps/basket/history" $ do
    handlerStartedAt <- liftIO getMonotonicTimeNSec
    parsedParams <- basketHistoryParams
    case parsedParams of
      Left reason -> handleError $ E.invalidAmount reason
      Right params
        | not $ isBoundedComponentHistoryRequest params ->
            handleError $
              E.invalidAmount "component history is restricted to range=24h and interval=3600"
        | otherwise -> case mPool of
            Just pool -> do
              result <- liftIO $ getBasketHistoryTimed pool cfg params
              case result of
                Left err -> handleError err
                Right fetch -> handleBasketHistoryResult handlerStartedAt params fetch
            Nothing ->
              handleServiceUnavailable $
                E.internalError "DATABASE_URL is not configured; perps basket history is unavailable"

  get "/api/perps/basket/candles" $ do
    handlerStartedAt <- liftIO getMonotonicTimeNSec
    queryKeys <- currentQueryKeys
    if not $ hasExactBasketCandleQueryKeys ["interval", "cursor"] queryKeys
      then
        handleError $
          E.invalidAmount "exactly one interval and one cursor query parameter are required"
      else do
        now <- floor <$> liftIO getPOSIXTime
        mInterval <- queryParamMaybe "interval"
        mCursor <- queryParamMaybe "cursor"
        case (mInterval >>= parseCanonicalPositiveInteger, mCursor >>= parseCanonicalPositiveInteger, mPool) of
          (Just interval, Just cursor, Just pool)
            | not (isCanonicalBasketCandleInterval interval) ->
                handleError $
                  E.invalidAmount
                    "interval must be one of 60, 180, 300, 900, 1800, 3600, or 86400"
            | not $
                perpsCandleRollupReadEnabled
                  (cfgPerpsCandleReadMode cfg)
                  (cfgPerpsCandleStrictCoverage cfg)
                  (cfgPerpsCandleReadIntervals cfg)
                  interval ->
                handleError $
                  E.notFound "Strict candle rollup reads are not enabled for this interval"
            | not (isAlignedBasketCandleCursor interval cursor) ->
                handleError $
                  E.invalidAmount
                    "cursor must be a positive Unix timestamp aligned to interval * 500"
            | not (isBasketCandleCursorWithinFutureBound now interval cursor) ->
                handleError $
                  E.invalidAmount "cursor is too far ahead of the backend clock"
            | otherwise -> do
                requireFresh <- requestForcesCandleRefresh
                result <-
                  liftIO $
                    getBasketCandlePageTimed cache pool cfg interval cursor requireFresh
                case result of
                  Left err -> handleError err
                  Right fetch ->
                    handleBasketCandleResult handlerStartedAt "historical" interval fetch
          (Nothing, _, _) ->
            handleError $ E.invalidAmount "interval must be a canonical positive integer"
          (_, Nothing, _) ->
            handleError $ E.invalidAmount "cursor must be a canonical positive integer"
          (_, _, Nothing) ->
            handleServiceUnavailable $
              E.internalError "DATABASE_URL is not configured; perps basket candles are unavailable"

  get "/api/perps/basket/candles/current" $ do
    validatedAt <- floor <$> liftIO getPOSIXTime
    handleBasketCurrentCandleAt cache cfg mPool validatedAt

  get "/api/perps/basket/latest" $ do
    queryKeys <- currentQueryKeys
    if not $ null queryKeys
      then handleError $ E.invalidAmount "basket latest does not accept query parameters"
      else case mPool of
        Just pool -> do
          (_, result) <-
            liftIO $
              runSingleFlightCache
                (cacheBasketLatest cache)
                ()
                isRight
                (getBasketLatest pool cfg)
          handleResult result
        Nothing ->
          handleServiceUnavailable $
            E.internalError "DATABASE_URL is not configured; perps basket latest is unavailable"

  get "/api/perps/orders/:orderId/reveal-payload" $ do
    rawOrderId <- pathParam "orderId"
    mMinPublishTime <- queryParamMaybe "minPublishTime"
    mMaxPublishTime <- queryParamMaybe "maxPublishTime"
    case (parsePositiveInteger rawOrderId, mMinPublishTime >>= parsePositiveInteger, mMaxPublishTime >>= parsePositiveInteger, mPool) of
      (Just orderId, Just minPublishTime, Just maxPublishTime, Just pool)
        | minPublishTime <= maxPublishTime -> do
            result <- liftIO $ getRevealPayload pool perpsClient cfg orderId minPublishTime maxPublishTime
            handleResult result
      (Nothing, _, _, _) ->
        handleError $ E.invalidAmount "orderId must be a positive integer"
      (_, Nothing, _, _) ->
        handleError $ E.invalidAmount "minPublishTime must be a positive integer"
      (_, _, Nothing, _) ->
        handleError $ E.invalidAmount "maxPublishTime must be a positive integer"
      (_, _, _, Nothing) ->
        handleServiceUnavailable $
          E.internalError "DATABASE_URL is not configured; reveal payload cache is unavailable"
      _ ->
        handleError $ E.invalidAmount "minPublishTime must be less than or equal to maxPublishTime"

  get "/api/perps/pyth/update" $ do
    mPublishTime <- queryParamMaybe "publishTime"
    case traverse parsePositiveInteger mPublishTime of
      Just mTs -> do
        result <- liftIO $ getPythUpdate cache manager perpsClient cfg mTs
        handleResult result
      Nothing ->
        handleError $ E.invalidAmount "publishTime must be a positive integer"

  get "/api/perps/pyth/cached-latest" $ do
    case mPool of
      Just pool -> do
        result <- liftIO $ getCachedLatestPythUpdate cache pool perpsClient cfg
        handleResult result
      Nothing ->
        handleServiceUnavailable $
          E.internalError "DATABASE_URL is not configured; cached Pyth updates are unavailable"

historyParams :: ActionM HistoryParams
historyParams = do
  mPage <- queryParamMaybe "page"
  mLimit <- queryParamMaybe "limit"
  mType <- queryParamMaybe "type"
  mSide <- queryParamMaybe "side"
  pure $ HistoryParams
    { hpPage = maybe 1 (max 1 . parseIntOr 1) mPage
    , hpLimit = maybe 20 (min 100 . max 1 . parseIntOr 20) mLimit
    , hpTxType = mType
    , hpSide = mSide
    , hpTxTypes = []
    }
  where
    parseIntOr :: Int -> Text -> Int
    parseIntOr def txt = maybe def id (readMaybeInt txt)

    readMaybeInt :: Text -> Maybe Int
    readMaybeInt txt =
      let stripped = T.strip txt
      in if T.all (\c -> c >= '0' && c <= '9') stripped && not (T.null stripped)
           then Just $ read $ T.unpack stripped
           else Nothing

perpsHistoryLimit :: ActionM Int
perpsHistoryLimit = do
  mLimit <- queryParamMaybe "limit"
  pure $ maybe 30 (min 100 . max 1 . parseIntOr 30) mLimit
  where
    parseIntOr :: Int -> Text -> Int
    parseIntOr def txt = maybe def id (readMaybeInt txt)

    readMaybeInt :: Text -> Maybe Int
    readMaybeInt txt =
      let stripped = T.strip txt
      in if T.all (\c -> c >= '0' && c <= '9') stripped && not (T.null stripped)
           then Just $ read $ T.unpack stripped
           else Nothing

basketHistoryParams :: ActionM (Either Text BasketHistoryParams)
basketHistoryParams = do
  queryKeys <- currentQueryKeys
  mRange <- queryParamMaybe "range"
  mInterval <- queryParamMaybe "interval"
  mIncludeComponents <- queryParamMaybe "includeComponents"
  pure $
    parseBasketHistoryQueryParams
      queryKeys
      mRange
      mInterval
      mIncludeComponents

handleResult :: (ToJSON a) => Either ApiError a -> ActionM ()
handleResult = \case
  Right response -> do
    setHeader "Content-Type" "application/json"
    status status200
    json response
  Left err -> handleError err

handleBasketHistoryResult :: Word64 -> BasketHistoryParams -> BasketHistoryFetch -> ActionM ()
handleBasketHistoryResult handlerStartedAt params fetch = do
  encodeStartedAt <- liftIO getMonotonicTimeNSec
  let body = Aeson.encode $ bhfResponse fetch
  -- Aeson and the history merge are lazy. Force this exact body before ending
  -- the stage so response encoding is not deferred into Warp's body streaming.
  bodyBytes <- liftIO $ evaluate $ LBS.length body
  encodeFinishedAt <- liftIO getMonotonicTimeNSec
  -- plether_app is core application time through a fully materialized response.
  -- The structured log flush and socket write happen after this measurement.
  let timings =
        BasketHistoryTimings
          { bhtBackendTotalNs = encodeFinishedAt - handlerStartedAt
          , bhtDbPoolWaitNs = bhfPoolWaitNs fetch
          , bhtSnapshotQueryNs = bhfSnapshotQueryNs fetch
          , bhtVolumeQueryNs = bhfVolumeQueryNs fetch
          , bhtResponseEncodeNs = encodeFinishedAt - encodeStartedAt
          }
  liftIO $ logBasketHistoryTimings params fetch bodyBytes timings
  setHeader "Content-Type" "application/json"
  setHeader "Server-Timing" $ LT.fromStrict $ basketHistoryServerTiming timings
  status status200
  raw body

-- | Serve the strict current-candle route with a caller-supplied backend clock
-- second. Production samples it once at route entry; the integration suite
-- fixes it at the publication-grace boundary so the response header and
-- validation outcome remain one testable invariant.
handleBasketCurrentCandleAt :: AppCache -> Config -> Maybe DbPool -> Integer -> ActionM ()
handleBasketCurrentCandleAt cache cfg mPool validatedAt = do
  handlerStartedAt <- liftIO getMonotonicTimeNSec
  queryKeys <- currentQueryKeys
  if not $ hasExactBasketCandleQueryKeys ["interval"] queryKeys
    then
      handleError $
        E.invalidAmount "exactly one interval query parameter is required"
    else do
      mInterval <- queryParamMaybe "interval"
      case (mInterval >>= parseCanonicalPositiveInteger, mPool) of
        (Just interval, Just pool)
          | not (isCanonicalBasketCandleInterval interval) ->
              handleError $
                E.invalidAmount
                  "interval must be one of 60, 180, 300, 900, 1800, 3600, or 86400"
          | not $
              perpsCandleRollupReadEnabled
                (cfgPerpsCandleReadMode cfg)
                (cfgPerpsCandleStrictCoverage cfg)
                (cfgPerpsCandleReadIntervals cfg)
                interval ->
              handleError $
                E.notFound "Strict candle rollup reads are not enabled for this interval"
          | otherwise -> do
              -- This is the exact integer wall-clock sample used by strict
              -- current-candle freshness validation. Set it before running
              -- the handler so both its 200 and 503 paths retain the same
              -- deterministic origin-clock evidence. The public Date header
              -- may be generated or replaced by an intermediary.
              setHeader "X-Plether-Candle-Validated-At" $ LT.pack $ show validatedAt
              requireFresh <- requestForcesCandleRefresh
              result <-
                liftIO $
                  getBasketCurrentCandleTimedAt
                    cache pool cfg validatedAt interval requireFresh
              case result of
                Left err -> handleError err
                Right fetch ->
                  handleBasketCandleResult handlerStartedAt "current" interval fetch
        (Nothing, _) ->
          handleError $ E.invalidAmount "interval must be a canonical positive integer"
        (_, Nothing) ->
          handleServiceUnavailable $
            E.internalError "DATABASE_URL is not configured; current perps basket candle is unavailable"

handleBasketCandleResult
  :: (ToJSON a)
  => Word64
  -> Text
  -> Integer
  -> BasketCandleFetch a
  -> ActionM ()
handleBasketCandleResult handlerStartedAt requestKind interval fetch = do
  encodeStartedAt <- liftIO getMonotonicTimeNSec
  let body = Aeson.encode $ bcfResponse fetch
  bodyBytes <- liftIO $ evaluate $ LBS.length body
  encodeFinishedAt <- liftIO getMonotonicTimeNSec
  let timings =
        BasketCandleTimings
          { bctBackendTotalNs = encodeFinishedAt - handlerStartedAt
          , bctDbPoolWaitNs = bcfPoolWaitNs fetch
          , bctQueryNs = bcfQueryNs fetch
          , bctSingleFlightWaitNs = bcfSingleFlightWaitNs fetch
          , bctResponseEncodeNs = encodeFinishedAt - encodeStartedAt
          }
  liftIO $ logBasketCandleTimings requestKind interval fetch bodyBytes timings
  -- A bounded stale backend value is useful to the current caller, but must
  -- not be promoted into a fresh shared edge-cache entry.
  when (bcfReadSource fetch == "rollup_stale_memory_cache") $
    setHeader "Cache-Control" "no-store"
  setHeader "Content-Type" "application/json"
  setHeader "Server-Timing" $ LT.fromStrict $ basketCandleServerTiming timings
  status status200
  raw body

logBasketCandleTimings
  :: Text
  -> Integer
  -> BasketCandleFetch a
  -> Int64
  -> BasketCandleTimings
  -> IO ()
logBasketCandleTimings requestKind interval fetch bodyBytes timings = do
  now <- floor <$> getPOSIXTime
  let finalizedThrough = bcfFinalizedThrough fetch
      -- A coarse interval's finalized watermark is intentionally bucket
      -- aligned, so its absolute age can approach the full interval without
      -- indicating ingestion lag. Alarm on delay beyond that expected bucket
      -- age instead of making daily candles permanently breach a five-minute
      -- threshold.
      lagSeconds = max 0 $ coverageLagSeconds now finalizedThrough - interval
  logInfoEvery
    10
    "perps_candle_request_timing"
    "Perps basket candle request completed"
    $ [ field "request_kind" requestKind
      , field "interval_seconds" interval
      , field "read_source" $ bcfReadSource fetch
      , field "rows" $ bcfRowCount fetch
      , field "dataset_generation" $ bcfDatasetGeneration fetch
      , field "response_bytes" bodyBytes
      , field "query_ms" $ durationMilliseconds $ bcfQueryNs fetch
      ]
        <> map
          (\(metric, duration) -> field (Key.fromText $ metric <> "_ms") $ durationMilliseconds duration)
          (basketCandleTimingMetrics timings)
  logInfoEvery
    60
    "perps_candle_coverage"
    "Perps candle rollup coverage observed"
    [ field "interval_seconds" interval
    , field "read_source" $ bcfReadSource fetch
    , field "coverage_available" $ maybe False (const True) finalizedThrough
    , field "lag_seconds" lagSeconds
    , field "dataset_generation" $ bcfDatasetGeneration fetch
    , field "complete" True
    ]

logBasketHistoryTimings
  :: BasketHistoryParams
  -> BasketHistoryFetch
  -> Int64
  -> BasketHistoryTimings
  -> IO ()
logBasketHistoryTimings params fetch bodyBytes timings =
  logInfoEvery
    10
    "perps_basket_history_timing"
    "Perps basket history request completed"
    $ [ field "range" $ bhpRange params
      , field "interval_seconds" $ bhpIntervalSeconds params
      , field "include_components" $ bhpIncludeComponents params
      , field "read_source" $ bhfReadSource fetch
      , field "snapshot_rows" $ bhfSnapshotRows fetch
      , field "volume_rows" $ bhfVolumeRows fetch
      , field "response_bytes" bodyBytes
      ]
        <> map
          (\(metric, duration) -> field (Key.fromText $ metric <> "_ms") $ durationMilliseconds duration)
          (basketHistoryTimingMetrics timings)

-- | Global Scotty exception handler. Preserves HTTP status semantics for
-- Scotty's own request/JSON parsing errors, maps PostgreSQL connectivity and
-- resource failures to structured 503 JSON responses, and ensures unexpected
-- synchronous exceptions never produce bare empty 500s or leak raw exception
-- text (hosts, SQL, or credentials).
apiDefaultHandler :: ErrorHandler IO
apiDefaultHandler = Handler $ \(err :: SomeException) ->
  case fromException err :: Maybe SomeAsyncException of
    Just _ -> liftIO $ throwIO err
    Nothing | Just (ChartDbBusy limit) <- fromException err -> do
      route <- normalizeRouteSegments . pathInfo <$> request
      liftIO $ logWarnEvery 10 "api_chart_db_limit_exceeded"
        "Chart database concurrency limit exceeded"
        [field "http_route" route, field "limit" limit]
      setHeader "Cache-Control" "no-store"
      setHeader "Retry-After" "1"
      handleServiceUnavailable $ E.mkError E.RateLimited "Server is temporarily overloaded; retry shortly"
    Nothing -> case fromException err :: Maybe ScottyException of
      Just scottyErr -> handleScottyException scottyErr
      Nothing -> do
        waiReq <- request
        let method = Data.Text.Encoding.decodeUtf8With lenientDecode $ requestMethod waiReq
            route = normalizeRouteSegments $ pathInfo waiReq
            (st, category, apiErr, mRetryAfter, mSqlState) = classifyUnhandledException err
            exType = exceptionTypeName err
        liftIO $
          logErrorEvery
            10
            ("api_unhandled_exception:" <> category)
            "API handler failed with an unhandled exception"
            ( [ field "http_method" method
              , field "http_route" route
              , field "http_status_code" (statusCode st)
              , field "error_category" category
              , field "exception_type" exType
              ]
                <> maybe [] (\code -> [field "sql_state" code]) mSqlState
            )
        setHeader "Cache-Control" "no-store"
        case mRetryAfter of
          Just retryAfter -> setHeader "Retry-After" (LT.fromStrict retryAfter)
          Nothing -> pure ()
        status st
        json apiErr

handleScottyException :: ScottyException -> ActionM ()
handleScottyException scottyErr = do
  setHeader "Cache-Control" "no-store"
  case scottyErr of
    RequestTooLarge ->
      status status413 >> json (E.invalidAmount "Request body is too large")
    MalformedJSON _ _ ->
      status status400 >> json (E.invalidAmount "Malformed JSON request body")
    FailedToParseJSON _ _ ->
      status status422 >> json (E.invalidAmount "Invalid JSON request body")
    PathParameterNotFound _ ->
      status status500 >> json (E.mkError E.InternalError "Internal server error")
    QueryParameterNotFound _ ->
      status status400 >> json (E.invalidAmount "Missing required query parameter")
    FormFieldNotFound _ ->
      status status400 >> json (E.invalidAmount "Missing required form field")
    FailedToParseParameter _ _ _ ->
      status status400 >> json (E.invalidAmount "Invalid request parameter")
    WarpRequestException RequestHeaderFieldsTooLarge ->
      status status413 >> json (E.invalidAmount "Request headers are too large")
    WarpRequestException _ ->
      status status400 >> json (E.invalidAmount "Malformed HTTP request")
    WaiRequestParseException _ ->
      status status413 >> json (E.invalidAmount "Request body is too large")
    ResourceTException _ ->
      status status500 >> json (E.mkError E.InternalError "Internal server error")

classifyUnhandledException :: SomeException -> (Status, Text, E.ApiError, Maybe Text, Maybe Text)
classifyUnhandledException err =
  case fromException err :: Maybe SqlError of
    Just sqlErr ->
      let stateText = Data.Text.Encoding.decodeUtf8With lenientDecode (sqlState sqlErr)
       in if isUnavailableSqlState stateText
            then
              ( status503
              , "database_unavailable"
              , E.mkError E.InternalError "Database temporarily unavailable; retry shortly"
              , Just "5"
              , Just stateText
              )
            else
              ( status500
              , "database_error"
              , E.mkError E.InternalError "Internal server error"
              , Nothing
              , Just stateText
              )
    Nothing ->
      case fromException err :: Maybe IOException of
        Just ioErr | isDatabaseUnavailableIoMessage (T.pack $ displayException ioErr) ->
          ( status503
          , "database_unavailable"
          , E.mkError E.InternalError "Database temporarily unavailable; retry shortly"
          , Just "5"
          , Nothing
          )
        _ ->
          ( status500
          , "internal_error"
          , E.mkError E.InternalError "Internal server error"
          , Nothing
          , Nothing
          )

isUnavailableSqlState :: Text -> Bool
isUnavailableSqlState stateText =
  any (`T.isPrefixOf` stateText) ["08", "28", "53", "57", "58"]

isDatabaseUnavailableIoMessage :: Text -> Bool
isDatabaseUnavailableIoMessage rawMessage =
  let lowered = T.toLower rawMessage
   in any
        (`T.isInfixOf` lowered)
        [ "libpq:"
        , "database backend pid unavailable"
        , "could not connect to server"
        , "connection to server at"
        , "server closed the connection unexpectedly"
        , "terminating connection due to administrator command"
        ]

exceptionTypeName :: SomeException -> Text
exceptionTypeName (SomeException inner) = T.pack $ show $ typeOf inner

handleError :: ApiError -> ActionM ()
handleError err = do
  setHeader "Content-Type" "application/json"
  status $
    case E.errCode err of
      E.RateLimited -> status429
      E.Forbidden -> status403
      E.UpgradeRequired -> status426
      E.RpcError -> status503
      E.NetworkError -> status503
      E.NotFound -> status404
      E.InternalError -> status500
      _ -> status400
  json err

marginFundingGuard :: FaucetGuardState -> Config -> Bool -> ActionM Bool
marginFundingGuard state cfg statusRead = do
  token <- fmap LT.toStrict <$> header "X-Plether-Faucet-Proxy-Token"
  ip <- fmap LT.toStrict <$> header "CF-Connecting-IP"
  case authenticateFaucetRequest (cfgFaucetGuardConfig cfg) token ip of
    Left failure -> handleFaucetGuardFailure failure >> pure False
    Right (config,client) -> do
      result <- liftIO $ if statusRead then checkFaucetStatusRequest state client
        else checkFaucetRequest state config client True
      case result of
        Left failure -> handleFaucetGuardFailure failure >> pure False
        Right () -> pure True

handleFaucetGuardFailure :: FaucetGuardFailure -> ActionM ()
handleFaucetGuardFailure failure = do
  liftIO $ logFaucetGuardRejected failure
  case fgfReason failure of
    FaucetConfirmationModeUnsupported ->
      handleError $
        E.upgradeRequired
          "Plether was updated. Refresh this page, then try the faucet again."
    FaucetClientQuotaExceeded -> handleQuotaFailure
    FaucetGlobalQuotaExceeded -> handleQuotaFailure
    _ ->
      handleError $
        E.forbidden "Faucet requests must use the official Plether app."
  where
    handleQuotaFailure = do
      case fgfRetryAfterSeconds failure of
        Just retryAfter -> setHeader "Retry-After" $ LT.pack $ show retryAfter
        Nothing -> pure ()
      handleError $ E.rateLimited

logFaucetGuardAccepted :: FaucetClientId -> IO ()
logFaucetGuardAccepted clientId =
  logInfo
    "testnet_faucet_guard"
    "Testnet faucet request passed the request guard"
    [ field "outcome" ("accepted" :: Text)
    , field "rejection_reason" ("none" :: Text)
    , field "client_id" $ unFaucetClientId clientId
    , field "quota_scope" ("both" :: Text)
    , field "retry_after_seconds" (Nothing :: Maybe Int)
    ]

logFaucetGuardRejected :: FaucetGuardFailure -> IO ()
logFaucetGuardRejected failure =
  logWarn
    "testnet_faucet_guard"
    "Testnet faucet request was rejected by the request guard"
    [ field "outcome" ("rejected" :: Text)
    , field "rejection_reason" $ faucetGuardFailureReasonText $ fgfReason failure
    , field "client_id" $ fmap unFaucetClientId $ fgfClientId failure
    , field "quota_scope" $ faucetQuotaScopeText $ fgfQuotaScope failure
    , field "retry_after_seconds" $ fgfRetryAfterSeconds failure
    ]

handleServiceUnavailable :: ApiError -> ActionM ()
handleServiceUnavailable err = do
  setHeader "Content-Type" "application/json"
  status status503
  json err

currentQueryKeys :: ActionM [Text]
currentQueryKeys = do
  req <- request
  pure $
    map
      (Data.Text.Encoding.decodeUtf8With lenientDecode . fst)
      (queryString req)

requestForcesCandleRefresh :: ActionM Bool
requestForcesCandleRefresh = do
  req <- request
  let headers = requestHeaders req
      contains directive name =
        maybe False
          (BS8.isInfixOf directive . BS8.map toLowerAscii)
          (lookup name headers)
  pure $
    contains "no-cache" hCacheControl
      || contains "no-store" hCacheControl
      || contains "max-age=0" hCacheControl
      || contains "no-cache" hPragma
  where
    toLowerAscii byte
      | byte >= 'A' && byte <= 'Z' = toEnum $ fromEnum byte + 32
      | otherwise = byte

parseAmount :: Text -> Maybe Integer
parseAmount txt =
  let stripped = T.strip txt
   in if T.all (\c -> c >= '0' && c <= '9') stripped && not (T.null stripped)
        then Just $ read $ T.unpack stripped
        else Nothing

parsePositiveInteger :: Text -> Maybe Integer
parsePositiveInteger txt = do
  value <- parseAmount txt
  if value > 0 then Just value else Nothing

parsePositiveInt :: Text -> Maybe Int
parsePositiveInt txt = do
  value <- parsePositiveInteger txt
  if value <= fromIntegral (maxBound :: Int)
    then Just $ fromInteger value
    else Nothing

parseNonNegativeInt :: Text -> Maybe Int
parseNonNegativeInt txt = do
  value <- parseAmount txt
  if value <= fromIntegral (maxBound :: Int)
    then Just $ fromInteger value
    else Nothing

parseNonNegativeInteger :: Text -> Maybe Integer
parseNonNegativeInteger = parseAmount

insightsUnavailable :: ActionM ()
insightsUnavailable =
  handleServiceUnavailable $
    E.internalError "DATABASE_URL is not configured; Plether Insights is unavailable"

parseHistoryCursor :: Text -> Maybe (Integer, Integer)
parseHistoryCursor txt =
  case T.splitOn ":" (T.strip txt) of
    [rawBlock, rawTieBreaker] -> do
      blockNumber <- parseAmount rawBlock
      tieBreaker <- parseAmount rawTieBreaker
      Just (blockNumber, tieBreaker)
    _ -> Nothing

validateRouterParam :: Maybe Text -> Maybe (Maybe Text)
validateRouterParam Nothing = Just Nothing
validateRouterParam (Just router)
  | isValidAddress router = Just $ Just router
  | otherwise = Nothing

countKey :: Text -> [Text] -> Int
countKey needle = length . filter (== needle)

isStrictVaultAccountAddress :: Text -> Bool
isStrictVaultAccountAddress value =
  T.length value == 42 && "0x" `T.isPrefixOf` value && isValidAddress value

parseStrictUnsignedInteger :: Text -> Maybe Integer
parseStrictUnsignedInteger value
  | not (T.null value) && T.all isAsciiDigit value = Just $ read $ T.unpack value
  | otherwise = Nothing
 where
  isAsciiDigit character = character >= '0' && character <= '9'

parseStrictPositiveInt :: Text -> Maybe Int
parseStrictPositiveInt value = do
  parsed <- parseStrictUnsignedInteger value
  if parsed > 0 && parsed <= fromIntegral (maxBound :: Int)
    then Just $ fromIntegral parsed
    else Nothing

vaultActivityDeployment :: Config -> VaultActivityDeployment
vaultActivityDeployment cfg =
  VaultActivityDeployment
    { vadChainId = cfgPerpsChainId cfg
    , vadHousePool = cfgVaultHistoryHousePoolAddress cfg
    , vadSeniorVault = cfgVaultHistorySeniorVaultAddress cfg
    , vadJuniorVault = cfgVaultHistoryJuniorVaultAddress cfg
    , vadDeploymentBlock = cfgVaultHistoryDeploymentBlock cfg
    }

corsMiddleware :: Config -> Maybe DiscordConfig -> Middleware
corsMiddleware cfg discordConfig =
  corsMiddlewareWith
    (cfgCorsOrigins cfg)
    (rcPublicOrigin <$> cfgRegistrationConfig cfg)
    (discordPublicOrigin <$> discordConfig)

corsMiddlewareWith :: [Text] -> Maybe Text -> Maybe Text -> Middleware
corsMiddlewareWith origins competitionOrigin divisionsOrigin = cors $ \waiRequest -> Just $
  case registrationOriginsForPath $ pathInfo waiRequest of
    Just allowedOrigins ->
      policy {corsOrigins = Just (allowedOrigins, True)}
    Nothing -> policy
  where
    policy =
      simpleCorsResourcePolicy
        { corsOrigins = Just (map encodeUtf8 origins, True)
        , corsMethods = ["GET", "POST", "OPTIONS"]
        , corsRequestHeaders = ["Content-Type", "Authorization", "X-Registration-CSRF"]
        , corsExposedHeaders = Just ["Server-Timing", "Retry-After"]
        }

    registrationOriginsForPath = \case
      "api" : "insights" : "v1" : "competitions" : _ : "registrations" : _ ->
        Just $ maybe [] (pure . encodeUtf8) competitionOrigin
      "api" : "insights" : "v1" : "divisions" : "registrations" : _ ->
        -- When Divisions registration is enabled, lock CORS strictly to its
        -- canonical origin. When disabled (e.g. archived Sepolia), fall back
        -- to normal CORS so the route reaches Scotty and cleanly returns 404.
        (\origin -> [encodeUtf8 origin]) <$> divisionsOrigin
      _ -> Nothing

    encodeUtf8 :: Text -> Data.ByteString.ByteString
    encodeUtf8 = Data.Text.Encoding.encodeUtf8
