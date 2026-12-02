{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Plether.Handlers.InsightsLiquidation
  ( LiquidationContractConfig (..)
  , LiveLiquidationPolicy (..)
  , DecodedLiquidationSlice (..)
  , DecodedReceiptEvent (..)
  , DecodedLiquidationReceipt (..)
  , LiquidationEventInput (..)
  , LiquidationTimingInfo (..)
  , LiquidationPositionContext (..)
  , LiquidationFeeShare (..)
  , LiquidationSettlementReconciliation (..)
  , LiquidationBatchContext (..)
  , LiquidationForensics (..)
  , OracleTickSample (..)
  , FirstBreachResolution (..)
  , defaultLiquidationContractConfig
  , marginUnlockedTopic
  , assetSeizedTopic
  , reservedSettlementTransferredTopic
  , carryRealizedTopic
  , claimantInflowAccountedTopic
  , decodeLiquidationReceipt
  , computeLiquidationThresholdRawPrice
  , selectFirstBreachingUpdate
  , buildLiquidationForensics
  , liquidationForensicsToJson
  , liquidationBatchSummaryToJson
  , getCachedLiquidationPolicy
  , fetchCachedLiquidationReceipt
  , fetchLiquidationOraclePayloads
  , fetchLiquidationPositionLifecycles
  , fetchFirstBreachingOracleUpdate
  , fetchLiquidationFirstBreach
  ) where

import Control.Applicative ((<|>))
import Control.Exception (SomeAsyncException, SomeException, fromException, throwIO, try)
import Control.Monad (forM)
import Data.Aeson (Value (..), object, (.=))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base16 as B16
import Data.List (find, nub, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (defaultTimeLocale, formatTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Database.PostgreSQL.Simple (Connection, query)
import Plether.Cache
  ( SingleFlightCache
  , newConcurrentRefreshingSingleFlightCache
  , newRefreshingSingleFlightCache
  , runSingleFlightCache
  )
import Plether.Ethereum.Abi (decodeUint256, encodeCall, keccak256)
import Plether.Ethereum.Client (EthClient)
import Plether.Ethereum.Contracts.Perps
  ( LiquidationBatchItem (..)
  , LiquidationBatchResult (..)
  , decodeLiquidationBatchItem
  , positionLiquidatedTopic
  )
import qualified Plether.Ethereum.Multicall as Multicall
import Plether.Ethereum.Rpc (RpcLog (..), TxReceipt (..), ethGetTransactionReceipt)
import Plether.Handlers.InsightsOracle
  ( PayloadDetailRow (..)
  , computeDisplayDeltaBps
  , fetchPayloadDetailRow
  )
import Plether.Handlers.InsightsPositions
  ( PositionActivityRow (..)
  , PositionLifecycle (..)
  , PositionStepEvent (..)
  , computeNotionalAssets
  , computeUnrealizedPnl
  , defaultMaintenanceMarginBps
  , fetchWalletPositionActivity
  , findLiquidationRawPrice
  , plDxyCapPrice
  , reconstructPositionLifecycles
  )
import Plether.Handlers.InsightsProtocol
  ( LiveEngineRiskParams (..)
  , decodeEngineRiskParams
  , decodeSingleUint
  )
import Plether.Handlers.InsightsTreasury
  ( decodeAddressWord
  , extractManifestTreasuryAddress
  )
import qualified Plether.Perps.Manifest as Manifest
import System.IO.Unsafe (unsafePerformIO)
import System.Timeout (timeout)

-- | Deployed contract addresses used to authenticate liquidation receipt logs.
data LiquidationContractConfig = LiquidationContractConfig
  { lccMarginClearinghouse :: Text
  , lccCfdEngine :: Text
  , lccHousePool :: Text
  , lccOrderRouter :: Text
  , lccSettlementToken :: Text
  , lccProtocolTreasury :: Maybe Text
  }
  deriving stock (Eq, Show)

defaultLiquidationContractConfig :: Maybe Text -> LiquidationContractConfig
defaultLiquidationContractConfig mLiveTreasury =
  LiquidationContractConfig
    { lccMarginClearinghouse = T.toLower Manifest.marginClearinghouseAddress
    , lccCfdEngine = T.toLower Manifest.cfdEngineAddress
    , lccHousePool = T.toLower Manifest.housePoolAddress
    , lccOrderRouter = T.toLower Manifest.orderRouterAddress
    , lccSettlementToken = T.toLower Manifest.settlementTokenAddress
    , lccProtocolTreasury =
        T.toLower <$> (mLiveTreasury <|> extractManifestTreasuryAddress Manifest.manifestValue)
    }

data LiveLiquidationPolicy = LiveLiquidationPolicy
  { llpMaintenanceMarginBps :: Maybe Integer
  , llpLiquidationChargeBps :: Maybe Integer
  , llpMinimumLiquidationChargeAssets :: Maybe Integer
  , llpKeeperShareBps :: Maybe Integer
  , llpProtocolShareBps :: Maybe Integer
  , llpLiquidationStalenessLimitSeconds :: Maybe Integer
  , llpAdverseConfidenceMultiplierBps :: Maybe Integer
  , llpProtocolTreasuryAddress :: Maybe Text
  }
  deriving stock (Eq, Show)

emptyLiquidationPolicy :: LiveLiquidationPolicy
emptyLiquidationPolicy =
  LiveLiquidationPolicy
    { llpMaintenanceMarginBps = Nothing
    , llpLiquidationChargeBps = Nothing
    , llpMinimumLiquidationChargeAssets = Nothing
    , llpKeeperShareBps = Nothing
    , llpProtocolShareBps = Nothing
    , llpLiquidationStalenessLimitSeconds = Nothing
    , llpAdverseConfidenceMultiplierBps = Nothing
    , llpProtocolTreasuryAddress =
        T.toLower <$> extractManifestTreasuryAddress Manifest.manifestValue
    }

data DecodedLiquidationSlice = DecodedLiquidationSlice
  { dlsAccount :: Text
  , dlsLogIndex :: Integer
  , dlsSide :: Int
  , dlsSize :: Integer
  , dlsPrice :: Integer
  , dlsKeeperBountyAssets :: Integer
  , dlsKeeperAddress :: Maybe Text
  , dlsActiveMarginUnlockedAssets :: Integer
  , dlsLiquidationReserveUnlockedAssets :: Integer
  , dlsOtherLockedMarginUnlockedAssets :: Integer
  , dlsCarryRealizedAssets :: Integer
  , dlsCarryFromFreeBalanceAssets :: Integer
  , dlsCarryFromMarginAssets :: Integer
  , dlsRemainingUnsettledCarryAssets :: Integer
  , dlsHousePoolSettlementSeizedAssets :: Integer
  , dlsProtocolFeeAssets :: Integer
  }
  deriving stock (Eq, Show)

data DecodedReceiptEvent = DecodedReceiptEvent
  { dreLogIndex :: Integer
  , dreBlockNumber :: Integer
  , dreContractAddress :: Text
  , dreEventName :: Text
  , dreAccount :: Maybe Text
  , dreData :: Value
  }
  deriving stock (Eq, Show)

data DecodedLiquidationReceipt = DecodedLiquidationReceipt
  { dlrSlicesByLogIndex :: Map.Map Integer DecodedLiquidationSlice
  , dlrBatchItems :: [LiquidationBatchItem]
  , dlrSupplementalEvents :: [DecodedReceiptEvent]
  }
  deriving stock (Eq, Show)

data LiquidationEventInput = LiquidationEventInput
  { leiAccount :: Text
  , leiSide :: Maybe Int
  , leiPrice :: Maybe Integer
  , leiSize :: Maybe Integer
  , leiKeeperBountyAssets :: Maybe Integer
  , leiTxHash :: Text
  , leiBlockNumber :: Integer
  , leiLogIndex :: Integer
  , leiTimestamp :: Integer
  , leiExecutorAddress :: Maybe Text
  }
  deriving stock (Eq, Show)

data OracleTickSample = OracleTickSample
  { otsId :: Integer
  , otsMinPublishTime :: Integer
  , otsMaxPublishTime :: Integer
  , otsBasketPrice :: Integer
  }
  deriving stock (Eq, Show)

data FirstBreachResolution = FirstBreachResolution
  { fbrUpdateId :: Integer
  , fbrMinPublishTime :: Integer
  , fbrMaxPublishTime :: Integer
  , fbrBasketPrice :: Integer
  , fbrTriggerKind :: Text
  , fbrBreachingUpdatesCount :: Int
  , fbrPriorSolventUpdateId :: Maybe Integer
  , fbrPriorSolventMaxPublishTime :: Maybe Integer
  , fbrPriorSolventBasketPrice :: Maybe Integer
  }
  deriving stock (Eq, Show)

data LiquidationTimingInfo = LiquidationTimingInfo
  { ltiPositionOpenedAt :: Maybe Integer
  , ltiPositionOpenBlock :: Maybe Integer
  , ltiPositionOpenTxHash :: Maybe Text
  , ltiPositionOpenOrderId :: Maybe Integer
  , ltiHoldDurationSeconds :: Maybe Integer
  , ltiHoldBlocks :: Maybe Integer
  , ltiFirstBreachOracleUpdateId :: Maybe Integer
  , ltiFirstBreachMinPublishTime :: Maybe Integer
  , ltiFirstBreachMaxPublishTime :: Maybe Integer
  , ltiFirstBreachBasketPrice :: Maybe Integer
  , ltiFirstBreachTriggerKind :: Maybe Text
  , ltiBreachToExecutionOracleSeconds :: Maybe Integer
  , ltiBreachToLiquidationSeconds :: Maybe Integer
  , ltiBreachingUpdatesCount :: Maybe Int
  , ltiPriorSolventOracleUpdateId :: Maybe Integer
  , ltiPriorSolventMaxPublishTime :: Maybe Integer
  , ltiPriorSolventBasketPrice :: Maybe Integer
  , ltiOracleUpdateId :: Maybe Integer
  , ltiOracleMinPublishTime :: Maybe Integer
  , ltiOracleMaxPublishTime :: Maybe Integer
  , ltiOracleFetchedAt :: Maybe Integer
  , ltiOracleSpreadSeconds :: Maybe Integer
  , ltiOracleBasketPrice :: Maybe Integer
  , ltiOracleToLiquidationSeconds :: Maybe Integer
  , ltiPublishToFetchSeconds :: Maybe Integer
  , ltiFetchToLiquidationSeconds :: Maybe Integer
  , ltiLiquidationStalenessLimitSeconds :: Maybe Integer
  , ltiStalenessBudgetUsedBps :: Maybe Int
  , ltiAdverseConfidenceDeltaRaw :: Maybe Integer
  , ltiAdverseConfidenceBps :: Maybe Double
  , ltiAdverseConfidenceMultiplierBps :: Maybe Integer
  }
  deriving stock (Eq, Show)

data LiquidationPositionContext = LiquidationPositionContext
  { lpcEntryPrice :: Maybe Integer
  , lpcEntryNotionalAssets :: Maybe Integer
  , lpcLiquidationNotionalAssets :: Maybe Integer
  , lpcLiquidationThresholdPrice :: Maybe Integer
  , lpcEntryMarginAssets :: Maybe Integer
  , lpcEntryLeverageX100 :: Maybe Integer
  , lpcPriceMoveBps :: Maybe Double
  , lpcMaintenanceMarginBps :: Maybe Integer
  , lpcMaintenanceMarginAssets :: Maybe Integer
  , lpcPreLiquidationEquityAssets :: Maybe Integer
  , lpcMaintenanceShortfallAssets :: Maybe Integer
  , lpcScaleInCount :: Int
  , lpcPartialCloseCount :: Int
  , lpcMarginAddCount :: Int
  }
  deriving stock (Eq, Show)

data LiquidationFeeShare = LiquidationFeeShare
  { lfsSource :: Text
  , lfsTotalChargeAssets :: Maybe Integer
  , lfsEffectiveChargeBps :: Maybe Double
  , lfsKeeperBountyAssets :: Integer
  , lfsLpFeeShareAssets :: Maybe Integer
  , lfsProtocolTreasuryFeeAssets :: Maybe Integer
  , lfsKeeperShareBps :: Maybe Int
  , lfsLpShareBps :: Maybe Int
  , lfsProtocolShareBps :: Maybe Int
  , lfsKeeperAddress :: Maybe Text
  , lfsProtocolTreasuryAddress :: Maybe Text
  , lfsHousePoolAddress :: Text
  , lfsPolicyLiquidationChargeBps :: Maybe Integer
  , lfsPolicyMinimumChargeAssets :: Maybe Integer
  , lfsPolicyKeeperShareBps :: Maybe Integer
  , lfsPolicyProtocolShareBps :: Maybe Integer
  , lfsPolicyLpShareBps :: Maybe Integer
  }
  deriving stock (Eq, Show)

data LiquidationSettlementReconciliation = LiquidationSettlementReconciliation
  { lsrReceiptAvailable :: Bool
  , lsrActiveMarginUnlockedAssets :: Maybe Integer
  , lsrLiquidationReserveUnlockedAssets :: Maybe Integer
  , lsrOtherLockedMarginUnlockedAssets :: Maybe Integer
  , lsrTotalMarginUnlockedAssets :: Maybe Integer
  , lsrCarryRealizedAssets :: Maybe Integer
  , lsrCarryFromFreeBalanceAssets :: Maybe Integer
  , lsrCarryFromMarginAssets :: Maybe Integer
  , lsrRemainingUnsettledCarryAssets :: Maybe Integer
  , lsrDirectionalPnlAssets :: Maybe Integer
  , lsrHousePoolTotalInflowAssets :: Maybe Integer
  , lsrVpiOrOtherClawbackAssets :: Maybe Integer
  , lsrBadDebtAssets :: Maybe Integer
  , lsrTotalDebitedAssets :: Maybe Integer
  , lsrNetAccountChangeAssets :: Maybe Integer
  , lsrReturnedToFreeBalanceAssets :: Maybe Integer
  , lsrFreeBalanceSeizedAssets :: Maybe Integer
  }
  deriving stock (Eq, Show)

data LiquidationBatchContext = LiquidationBatchContext
  { lbcIsBatch :: Bool
  , lbcBatchIndex :: Maybe Integer
  , lbcTotalItems :: Int
  , lbcLiquidatedCount :: Int
  , lbcSkippedSolventCount :: Int
  , lbcSkippedNoPositionCount :: Int
  , lbcFailedCount :: Int
  , lbcResult :: Maybe Text
  }
  deriving stock (Eq, Show)

data LiquidationForensics = LiquidationForensics
  { lfTiming :: LiquidationTimingInfo
  , lfPosition :: LiquidationPositionContext
  , lfFeeShare :: LiquidationFeeShare
  , lfSettlement :: LiquidationSettlementReconciliation
  , lfBatch :: Maybe LiquidationBatchContext
  }
  deriving stock (Eq, Show)

marginUnlockedTopic :: ByteString
marginUnlockedTopic = keccak256 (TE.encodeUtf8 "MarginUnlocked(address,uint8,uint256)")

assetSeizedTopic :: ByteString
assetSeizedTopic = keccak256 (TE.encodeUtf8 "AssetSeized(address,address,uint256,address)")

reservedSettlementTransferredTopic :: ByteString
reservedSettlementTransferredTopic =
  keccak256 (TE.encodeUtf8 "ReservedSettlementTransferred(address,address,uint256)")

carryRealizedTopic :: ByteString
carryRealizedTopic =
  keccak256 (TE.encodeUtf8 "CarryRealized(address,uint256,uint256,uint256,uint256)")

claimantInflowAccountedTopic :: ByteString
claimantInflowAccountedTopic =
  keccak256 (TE.encodeUtf8 "ClaimantInflowAccounted(address,uint8,uint8,uint256)")

{-# NOINLINE liquidationPolicyCache #-}
liquidationPolicyCache :: SingleFlightCache () LiveLiquidationPolicy
liquidationPolicyCache =
  unsafePerformIO (newRefreshingSingleFlightCache 1 (300 * 1000000000) (1800 * 1000000000))

{-# NOINLINE liquidationReceiptCache #-}
liquidationReceiptCache :: SingleFlightCache Text (Maybe TxReceipt)
liquidationReceiptCache =
  unsafePerformIO (newConcurrentRefreshingSingleFlightCache 256 (3600 * 1000000000) (7200 * 1000000000))

getCachedLiquidationPolicy :: EthClient -> IO LiveLiquidationPolicy
getCachedLiquidationPolicy client =
  snd
    <$> runSingleFlightCache
      liquidationPolicyCache
      ()
      (\p -> isJust (llpKeeperShareBps p) || isJust (llpLiquidationStalenessLimitSeconds p))
      (fetchLiveLiquidationPolicy client)

fetchLiveLiquidationPolicy :: EthClient -> IO LiveLiquidationPolicy
fetchLiveLiquidationPolicy client = do
  let engine = Manifest.cfdEngineAddress
      oracle = Manifest.pletherOracleAddress
      mk target sig =
        Multicall.Call
          { Multicall.callTarget = target
          , Multicall.callAllowFailure = True
          , Multicall.callCalldata = encodeCall sig []
          }
      calls =
        [ mk engine "riskParams()"
        , mk engine "protocolTreasury()"
        , mk oracle "liquidationStalenessLimit()"
        , mk oracle "adverseConfidenceMultiplierBps()"
        ]
      decBytes r = if Multicall.resultSuccess r then Just (Multicall.resultData r) else Nothing
  mRes <- timeout 2500000 (safeIo (Multicall.multicall client calls))
  pure $ case mRes of
    Just (Just (Right [rRisk, rTreasury, rLiqStale, rAdvConf])) ->
      let mRisk = decBytes rRisk >>= decodeEngineRiskParams
          mTreasury =
            T.toLower
              <$> ( (decBytes rTreasury >>= decodeAddressWord)
                      <|> extractManifestTreasuryAddress Manifest.manifestValue
                  )
       in LiveLiquidationPolicy
            { llpMaintenanceMarginBps = lerMaintenanceMarginBps <$> mRisk
            , llpLiquidationChargeBps = lerLiquidationChargeBps <$> mRisk
            , llpMinimumLiquidationChargeAssets = lerMinimumLiquidationChargeAssets <$> mRisk
            , llpKeeperShareBps = lerKeeperShareBps <$> mRisk
            , llpProtocolShareBps = lerProtocolShareBps <$> mRisk
            , llpLiquidationStalenessLimitSeconds = decBytes rLiqStale >>= decodeSingleUint
            , llpAdverseConfidenceMultiplierBps = decBytes rAdvConf >>= decodeSingleUint
            , llpProtocolTreasuryAddress = mTreasury
            }
    _ -> emptyLiquidationPolicy

fetchCachedLiquidationReceipt :: EthClient -> Text -> IO (Maybe TxReceipt)
fetchCachedLiquidationReceipt client rawTxHash =
  let txHash = T.toLower (T.strip rawTxHash)
   in snd
        <$> runSingleFlightCache
          liquidationReceiptCache
          txHash
          isJust
          ( do
              mRes <- timeout 2500000 (safeIo (ethGetTransactionReceipt client txHash))
              pure $ case mRes of
                Just (Just (Right (Just receipt))) -> Just receipt
                _ -> Nothing
          )

fetchLiquidationOraclePayloads :: Connection -> [Integer] -> IO (Map.Map Integer PayloadDetailRow)
fetchLiquidationOraclePayloads conn rawIds = do
  let uniqueIds = nub (filter (> 0) rawIds)
  pairs <-
    forM uniqueIds $ \pid -> do
      mRow <- fetchPayloadDetailRow conn (Just pid)
      pure (fmap (pid,) mRow)
  pure $ Map.fromList (catMaybes pairs)

fetchLiquidationPositionLifecycles
  :: Connection
  -> Integer
  -> Text
  -> [(Text, Integer, Integer, Text)]
  -- ^ (account, blockNumber, logIndex, txHash)
  -> IO (Map.Map (Text, Integer) PositionLifecycle)
fetchLiquidationPositionLifecycles conn chainId router targets = do
  let uniqueAccounts = nub [T.toLower acct | (acct, _, _, _) <- targets]
  rowsByAccount <-
    Map.fromList
      <$> forM uniqueAccounts (\acct -> do
            rows <- safeIo (fetchWalletPositionActivity conn chainId router acct)
            pure (acct, fromMaybe [] rows)
        )
  pure $
    Map.fromList
      [ ((txHash, logIdx), matched)
      | (acct, blk, logIdx, txHash) <- targets
      , let normAcct = T.toLower acct
            normTx = T.toLower txHash
            acctRows = Map.findWithDefault [] normAcct rowsByAccount
            scopedRows =
              filter
                (\r -> parBlockNumber r < blk || (parBlockNumber r == blk && parLogIndex r <= logIdx))
                acctRows
            lifecycles = reconstructPositionLifecycles 0 Nothing Nothing scopedRows
      , Just matched <-
          [ find
              ( \lc ->
                  plStatus lc == "liquidated"
                    && any
                      (\ev -> T.toLower (pseTxHash ev) == normTx && pseLogIndex ev == logIdx)
                      (plEvents lc)
              )
              lifecycles
          ]
      ]

-- | Decode all per-account liquidation accounting slices, batch items, and
-- supplemental protocol events from an on-chain transaction receipt.
decodeLiquidationReceipt
  :: LiquidationContractConfig
  -> Maybe Text
  -- ^ Optional tx sender / keeper hint
  -> TxReceipt
  -> DecodedLiquidationReceipt
decodeLiquidationReceipt cfg mExecutorHint receipt =
  let clearinghouse = T.toLower (lccMarginClearinghouse cfg)
      engine = T.toLower (lccCfdEngine cfg)
      housePool = T.toLower (lccHousePool cfg)
      router = T.toLower (lccOrderRouter cfg)
      token = T.toLower (lccSettlementToken cfg)
      mTreasury = T.toLower <$> lccProtocolTreasury cfg
      mExec = T.toLower <$> mExecutorHint
      orderedLogs = sortOn rpcLogIndex (receiptLogs receipt)

      liqLogs =
        [ (rpcLogIndex l, acct, side, sz, pr, bounty)
        | l <- orderedLogs
        , T.toLower (rpcLogAddress l) == engine
        , Just (acct, side, sz, pr, bounty) <- [decodePositionLiquidatedLog l]
        ]

      bounds = zip (-1 : map (\(idx, _, _, _, _, _) -> idx) liqLogs) liqLogs

      slices =
        [ decodeSlice
            clearinghouse
            engine
            housePool
            token
            mTreasury
            mExec
            prevIdx
            logIdx
            acct
            side
            sz
            pr
            bounty
            orderedLogs
        | (prevIdx, (logIdx, acct, side, sz, pr, bounty)) <- bounds
        ]

      batchItems =
        sortOn lbiIndex $
          mapMaybe
            ( \l ->
                if T.toLower (rpcLogAddress l) == router
                  then decodeLiquidationBatchItem l
                  else Nothing
            )
            orderedLogs

      supplemental =
        mapMaybe (decodeSupplementalReceiptEvent clearinghouse engine housePool router token) orderedLogs
   in DecodedLiquidationReceipt
        { dlrSlicesByLogIndex = Map.fromList [(dlsLogIndex s, s) | s <- slices]
        , dlrBatchItems = batchItems
        , dlrSupplementalEvents = supplemental
        }

decodeSlice
  :: Text
  -> Text
  -> Text
  -> Text
  -> Maybe Text
  -> Maybe Text
  -> Integer
  -> Integer
  -> Text
  -> Int
  -> Integer
  -> Integer
  -> Integer
  -> [RpcLog]
  -> DecodedLiquidationSlice
decodeSlice clearinghouse engine housePool token mTreasury mExec prevIdx logIdx acct side sz pr bounty allLogs =
  let windowLogs =
        [ l
        | l <- allLogs
        , rpcLogIndex l > prevIdx && rpcLogIndex l <= logIdx
        ]
      marginUnlocks =
        [ (bucket, amt)
        | l <- windowLogs
        , T.toLower (rpcLogAddress l) == clearinghouse
        , Just (uAcct, bucket, amt) <- [decodeMarginUnlockedLog l]
        , uAcct == acct
        ]
      activeUnlocked = sum [amt | (0, amt) <- marginUnlocks]
      liqResUnlocked = sum [amt | (3, amt) <- marginUnlocks]
      otherUnlocked = sum [amt | (b, amt) <- marginUnlocks, b /= 0 && b /= 3]

      carryRows =
        [ row
        | l <- windowLogs
        , T.toLower (rpcLogAddress l) == engine
        , Just (cAcct, row) <- [decodeCarryRealizedLog l]
        , cAcct == acct
        ]
      carryRealized = sum [r | (r, _, _, _) <- carryRows]
      carryFree = sum [f | (_, f, _, _) <- carryRows]
      carryMargin = sum [m | (_, _, m, _) <- carryRows]
      carryRemaining = sum [remAmt | (_, _, _, remAmt) <- carryRows]

      seizures =
        [ (amt, recipient)
        | l <- windowLogs
        , T.toLower (rpcLogAddress l) == clearinghouse
        , Just (sAcct, sAsset, amt, recipient) <- [decodeAssetSeizedLog l]
        , sAcct == acct && sAsset == token
        ]
      reservedTransfers =
        [ (recipient, amt)
        | l <- windowLogs
        , T.toLower (rpcLogAddress l) == clearinghouse
        , Just (rAcct, recipient, amt) <- [decodeReservedSettlementTransferredLog l]
        , rAcct == acct
        ]

      -- Identify keeper recipient from ReservedSettlementTransferred matching keeperBounty or tx.from.
      keeperTransferRecipient =
        case [r | (r, amt) <- reservedTransfers, bounty > 0 && amt == bounty, Just r /= mTreasury] of
          (r : _) -> Just r
          [] -> case [r | (r, _) <- reservedTransfers, Just r == mExec] of
            (r : _) -> Just r
            [] -> case [r | (r, amt) <- reservedTransfers, bounty > 0 && amt == bounty] of
              (r : _) -> Just r
              [] -> mExec

      -- HousePool settlement seizures exclude carry (which AssetSeized sends to CfdEngine first).
      hpSeizedFromAssets = sum [amt | (amt, recipAddr) <- seizures, recipAddr == housePool]
      hpSeizedFromReserved = sum [amt | (recipAddr, amt) <- reservedTransfers, recipAddr == housePool]
      hpSeized = hpSeizedFromAssets + hpSeizedFromReserved

      -- Protocol treasury fee share may arrive via AssetSeized or ReservedSettlementTransferred.
      -- Guard against double-counting if a testnet keeper address happens to equal protocolTreasury.
      protoSeized =
        case mTreasury of
          Nothing -> 0
          Just treasury ->
            let fromAssets = sum [amt | (amt, recipAddr) <- seizures, recipAddr == treasury]
                fromReserved =
                  if Just treasury == keeperTransferRecipient
                    then
                      -- If treasury is also the keeper, only excess beyond keeperBounty is protocol fee.
                      max 0 (sum [amt | (recipAddr, amt) <- reservedTransfers, recipAddr == treasury] - bounty)
                    else sum [amt | (recipAddr, amt) <- reservedTransfers, recipAddr == treasury]
             in fromAssets + fromReserved
   in DecodedLiquidationSlice
        { dlsAccount = acct
        , dlsLogIndex = logIdx
        , dlsSide = side
        , dlsSize = sz
        , dlsPrice = pr
        , dlsKeeperBountyAssets = bounty
        , dlsKeeperAddress = keeperTransferRecipient
        , dlsActiveMarginUnlockedAssets = activeUnlocked
        , dlsLiquidationReserveUnlockedAssets = liqResUnlocked
        , dlsOtherLockedMarginUnlockedAssets = otherUnlocked
        , dlsCarryRealizedAssets = carryRealized
        , dlsCarryFromFreeBalanceAssets = carryFree
        , dlsCarryFromMarginAssets = carryMargin
        , dlsRemainingUnsettledCarryAssets = carryRemaining
        , dlsHousePoolSettlementSeizedAssets = hpSeized
        , dlsProtocolFeeAssets = protoSeized
        }

decodePositionLiquidatedLog :: RpcLog -> Maybe (Text, Int, Integer, Integer, Integer)
decodePositionLiquidatedLog RpcLog {..} =
  case rpcLogTopics of
    (t0 : t1 : _)
      | t0 == positionLiquidatedTopic
          && BS.length t1 == 32
          && BS.length rpcLogData >= 128 ->
          Just
            ( decodeTopicAddress t1
            , fromInteger (wordAtBytes rpcLogData 0)
            , wordAtBytes rpcLogData 1
            , wordAtBytes rpcLogData 2
            , wordAtBytes rpcLogData 3
            )
    _ -> Nothing

decodeMarginUnlockedLog :: RpcLog -> Maybe (Text, Integer, Integer)
decodeMarginUnlockedLog RpcLog {..} =
  case rpcLogTopics of
    (t0 : t1 : t2 : _)
      | t0 == marginUnlockedTopic
          && BS.length t1 == 32
          && BS.length t2 == 32
          && BS.length rpcLogData >= 32 ->
          Just
            ( decodeTopicAddress t1
            , decodeUint256 t2
            , wordAtBytes rpcLogData 0
            )
    _ -> Nothing

decodeAssetSeizedLog :: RpcLog -> Maybe (Text, Text, Integer, Text)
decodeAssetSeizedLog RpcLog {..} =
  case rpcLogTopics of
    (t0 : t1 : t2 : _)
      | t0 == assetSeizedTopic
          && BS.length t1 == 32
          && BS.length t2 == 32
          && BS.length rpcLogData >= 64 ->
          Just
            ( decodeTopicAddress t1
            , decodeTopicAddress t2
            , wordAtBytes rpcLogData 0
            , decodeTopicAddress (BS.take 32 (BS.drop 32 rpcLogData))
            )
    _ -> Nothing

decodeReservedSettlementTransferredLog :: RpcLog -> Maybe (Text, Text, Integer)
decodeReservedSettlementTransferredLog RpcLog {..} =
  case rpcLogTopics of
    (t0 : t1 : t2 : _)
      | t0 == reservedSettlementTransferredTopic
          && BS.length t1 == 32
          && BS.length t2 == 32
          && BS.length rpcLogData >= 32 ->
          Just
            ( decodeTopicAddress t1
            , decodeTopicAddress t2
            , wordAtBytes rpcLogData 0
            )
    _ -> Nothing

decodeCarryRealizedLog :: RpcLog -> Maybe (Text, (Integer, Integer, Integer, Integer))
decodeCarryRealizedLog RpcLog {..} =
  case rpcLogTopics of
    (t0 : t1 : _)
      | t0 == carryRealizedTopic
          && BS.length t1 == 32
          && BS.length rpcLogData >= 128 ->
          Just
            ( decodeTopicAddress t1
            , ( wordAtBytes rpcLogData 0
              , wordAtBytes rpcLogData 1
              , wordAtBytes rpcLogData 2
              , wordAtBytes rpcLogData 3
              )
            )
    _ -> Nothing

decodeClaimantInflowAccountedLog :: RpcLog -> Maybe (Text, Integer, Integer, Integer)
decodeClaimantInflowAccountedLog RpcLog {..} =
  case rpcLogTopics of
    (t0 : t1 : _)
      | t0 == claimantInflowAccountedTopic
          && BS.length t1 == 32
          && BS.length rpcLogData >= 96 ->
          Just
            ( decodeTopicAddress t1
            , wordAtBytes rpcLogData 0
            , wordAtBytes rpcLogData 1
            , wordAtBytes rpcLogData 2
            )
    _ -> Nothing

marginBucketLabel :: Integer -> Text
marginBucketLabel 0 = "ActivePositionMargin"
marginBucketLabel 1 = "CommittedOrderMargin"
marginBucketLabel 2 = "ReservedSettlement"
marginBucketLabel 3 = "LiquidationReserve"
marginBucketLabel other = "Bucket_" <> T.pack (show other)

liquidationBatchResultLabel :: LiquidationBatchResult -> Text
liquidationBatchResultLabel LiquidationBatchLiquidated = "Liquidated"
liquidationBatchResultLabel LiquidationBatchSkippedNoPosition = "SkippedNoPosition"
liquidationBatchResultLabel LiquidationBatchSkippedSolvent = "SkippedSolvent"
liquidationBatchResultLabel LiquidationBatchFailed = "Failed"

decodeSupplementalReceiptEvent
  :: Text
  -> Text
  -> Text
  -> Text
  -> Text
  -> RpcLog
  -> Maybe DecodedReceiptEvent
decodeSupplementalReceiptEvent clearinghouse engine housePool router token l
  | addr == clearinghouse
  , Just (acct, bucket, amt) <- decodeMarginUnlockedLog l =
      Just
        DecodedReceiptEvent
          { dreLogIndex = rpcLogIndex l
          , dreBlockNumber = rpcLogBlockNumber l
          , dreContractAddress = addr
          , dreEventName = "MarginUnlocked"
          , dreAccount = Just acct
          , dreData =
              object
                [ "bucket" .= marginBucketLabel bucket
                , "bucketId" .= bucket
                , "amountAssets" .= show amt
                ]
          }
  | addr == clearinghouse
  , Just (acct, asset, amt, recipAddr) <- decodeAssetSeizedLog l
  , asset == token =
      Just
        DecodedReceiptEvent
          { dreLogIndex = rpcLogIndex l
          , dreBlockNumber = rpcLogBlockNumber l
          , dreContractAddress = addr
          , dreEventName = "AssetSeized"
          , dreAccount = Just acct
          , dreData =
              object
                [ "amountAssets" .= show amt
                , "recipient" .= recipAddr
                , "asset" .= asset
                ]
          }
  | addr == clearinghouse
  , Just (acct, recipAddr, amt) <- decodeReservedSettlementTransferredLog l =
      Just
        DecodedReceiptEvent
          { dreLogIndex = rpcLogIndex l
          , dreBlockNumber = rpcLogBlockNumber l
          , dreContractAddress = addr
          , dreEventName = "ReservedSettlementTransferred"
          , dreAccount = Just acct
          , dreData =
              object
                [ "amountAssets" .= show amt
                , "recipient" .= recipAddr
                ]
          }
  | addr == engine
  , Just (acct, (realized, freeConsumed, marginConsumed, remaining)) <- decodeCarryRealizedLog l =
      Just
        DecodedReceiptEvent
          { dreLogIndex = rpcLogIndex l
          , dreBlockNumber = rpcLogBlockNumber l
          , dreContractAddress = addr
          , dreEventName = "CarryRealized"
          , dreAccount = Just acct
          , dreData =
              object
                [ "realizedCarryAssets" .= show realized
                , "freeSettlementConsumedAssets" .= show freeConsumed
                , "marginConsumedAssets" .= show marginConsumed
                , "remainingUnsettledCarryAssets" .= show remaining
                ]
          }
  | addr == housePool
  , Just (caller, kindCode, cashMode, amt) <- decodeClaimantInflowAccountedLog l =
      Just
        DecodedReceiptEvent
          { dreLogIndex = rpcLogIndex l
          , dreBlockNumber = rpcLogBlockNumber l
          , dreContractAddress = addr
          , dreEventName = "ClaimantInflowAccounted"
          , dreAccount = Nothing
          , dreData =
              object
                [ "caller" .= caller
                , "kind" .= kindCode
                , "cashMode" .= cashMode
                , "amountAssets" .= show amt
                ]
          }
  | addr == router
  , Just item <- decodeLiquidationBatchItem l =
      Just
        DecodedReceiptEvent
          { dreLogIndex = rpcLogIndex l
          , dreBlockNumber = rpcLogBlockNumber l
          , dreContractAddress = addr
          , dreEventName = "LiquidationBatchItem"
          , dreAccount = Just (T.toLower (lbiAccount item))
          , dreData =
              object
                [ "index" .= lbiIndex item
                , "result" .= liquidationBatchResultLabel (lbiResult item)
                , "keeperBountyAssets" .= show (lbiKeeperBountyAssets item)
                ]
          }
  | otherwise = Nothing
  where
    addr = T.toLower (rpcLogAddress l)

-- | Compute the exact raw liquidation threshold price (1e8) right before
-- liquidation using post-carry active margin and live maintenanceMarginBps.
computeLiquidationThresholdRawPrice
  :: LiveLiquidationPolicy
  -> LiquidationEventInput
  -> Maybe PositionLifecycle
  -> Maybe DecodedLiquidationSlice
  -> Maybe Integer
computeLiquidationThresholdRawPrice policy ev mLifecycle mSlice = do
  side <- (dlsSide <$> mSlice) <|> leiSide ev <|> (plSide <$> mLifecycle)
  sz <- (dlsSize <$> mSlice) <|> leiSize ev
  entryCost <-
    case mLifecycle of
      Just lc | plEntryCostAssets lc > 0 -> Just (plEntryCostAssets lc)
      _ -> Nothing
  let postCarryMargin =
        case mSlice of
          Just slice ->
            max 0 (dlsActiveMarginUnlockedAssets slice - dlsCarryFromMarginAssets slice)
          Nothing -> maybe 0 plPeakMarginAssets mLifecycle
      maintBps = fromMaybe defaultMaintenanceMarginBps (llpMaintenanceMarginBps policy)
  findLiquidationRawPrice side sz entryCost postCarryMargin 0 maintBps

-- | Given oracle updates sorted newest-first up through the execution payload,
-- find the earliest update in the contiguous breaching streak leading into the
-- liquidation, plus the immediately preceding solvent update if present.
selectFirstBreachingUpdate
  :: Int
  -- ^ Position side (0 = long, 1 = short)
  -> Integer
  -- ^ Exact raw liquidation threshold price (1e8)
  -> PayloadDetailRow
  -- ^ Matched execution oracle payload
  -> [OracleTickSample]
  -- ^ Recent oracle payloads ordered (max_publish_time DESC, id DESC) up through exec payload
  -> Maybe FirstBreachResolution
selectFirstBreachingUpdate side thresholdRaw execPayload recentTicksDesc
  | side /= 0 && side /= 1 = Nothing
  | otherwise =
      let isBreach tick =
            if side == 0
              then otsBasketPrice tick >= thresholdRaw
              else otsBasketPrice tick <= thresholdRaw
          (breachStreakDesc, restDesc) = span isBreach recentTicksDesc
       in case reverse breachStreakDesc of
            (firstTick : _) ->
              let mPrior = listToMaybe restDesc
               in Just
                    FirstBreachResolution
                      { fbrUpdateId = otsId firstTick
                      , fbrMinPublishTime = otsMinPublishTime firstTick
                      , fbrMaxPublishTime = otsMaxPublishTime firstTick
                      , fbrBasketPrice = otsBasketPrice firstTick
                      , fbrTriggerKind = "basket_mark"
                      , fbrBreachingUpdatesCount = length breachStreakDesc
                      , fbrPriorSolventUpdateId = otsId <$> mPrior
                      , fbrPriorSolventMaxPublishTime = otsMaxPublishTime <$> mPrior
                      , fbrPriorSolventBasketPrice = otsBasketPrice <$> mPrior
                      }
            [] ->
              -- Neutral basket mark remained slightly inside the solvent band, so
              -- the liquidation crossed threshold via adverse confidence adjustment
              -- on the execution payload itself.
              let mPrior =
                    listToMaybe (filter (\t -> otsId t /= pdrId execPayload) recentTicksDesc)
               in Just
                    FirstBreachResolution
                      { fbrUpdateId = pdrId execPayload
                      , fbrMinPublishTime = pdrMinPublishTime execPayload
                      , fbrMaxPublishTime = pdrMaxPublishTime execPayload
                      , fbrBasketPrice = fromMaybe thresholdRaw (pdrBasketPrice execPayload)
                      , fbrTriggerKind = "adverse_confidence"
                      , fbrBreachingUpdatesCount = 1
                      , fbrPriorSolventUpdateId = otsId <$> mPrior
                      , fbrPriorSolventMaxPublishTime = otsMaxPublishTime <$> mPrior
                      , fbrPriorSolventBasketPrice = otsBasketPrice <$> mPrior
                      }

fetchFirstBreachingOracleUpdate
  :: Connection
  -> Int
  -> Integer
  -> PayloadDetailRow
  -> Maybe Integer
  -> IO (Maybe FirstBreachResolution)
fetchFirstBreachingOracleUpdate conn side thresholdRaw execPayload mOpenedAt = do
  let execMaxPub = pdrMaxPublishTime execPayload
      execId = pdrId execPayload
      windowStart = max (fromMaybe 0 mOpenedAt) (execMaxPub - 3600)
  mRows <-
    safeIo $
      query
        conn
        "SELECT id, min_publish_time, max_publish_time, basket_price \
        \FROM perps_pyth_update_payloads \
        \WHERE basket_price IS NOT NULL \
        \  AND max_publish_time >= ? \
        \  AND (max_publish_time, id) <= (?, ?) \
        \ORDER BY max_publish_time DESC, id DESC \
        \LIMIT 600"
        (windowStart, execMaxPub, execId)
        :: IO (Maybe [(Integer, Integer, Integer, Integer)])
  pure $ case mRows of
    Just rows ->
      let ticks = [OracleTickSample pid mn mx bp | (pid, mn, mx, bp) <- rows]
       in selectFirstBreachingUpdate side thresholdRaw execPayload ticks
    Nothing -> Nothing

fetchLiquidationFirstBreach
  :: Connection
  -> LiveLiquidationPolicy
  -> LiquidationEventInput
  -> Maybe PayloadDetailRow
  -> Maybe PositionLifecycle
  -> Maybe DecodedLiquidationSlice
  -> IO (Maybe FirstBreachResolution)
fetchLiquidationFirstBreach conn policy ev mPayload mLifecycle mSlice =
  case ( (dlsSide <$> mSlice) <|> leiSide ev <|> (plSide <$> mLifecycle)
       , computeLiquidationThresholdRawPrice policy ev mLifecycle mSlice
       , mPayload
       ) of
    (Just side, Just thresholdRaw, Just execPayload) ->
      fetchFirstBreachingOracleUpdate conn side thresholdRaw execPayload (plOpenedAt <$> mLifecycle)
    _ -> pure Nothing

-- | Assemble full liquidation timing, position, fee-share, and 6-decimal
-- settlement reconciliation forensics for a single liquidation event.
buildLiquidationForensics
  :: LiquidationContractConfig
  -> LiveLiquidationPolicy
  -> LiquidationEventInput
  -> Maybe PayloadDetailRow
  -> Maybe FirstBreachResolution
  -> Maybe PositionLifecycle
  -> Maybe DecodedLiquidationSlice
  -> [LiquidationBatchItem]
  -> LiquidationForensics
buildLiquidationForensics cfg policy ev mPayload mFirstBreach mLifecycle mSlice batchItems =
  let normAcct = T.toLower (leiAccount ev)
      mSide = (dlsSide <$> mSlice) <|> leiSide ev <|> (plSide <$> mLifecycle)
      mPrice = (dlsPrice <$> mSlice) <|> leiPrice ev
      mSize = (dlsSize <$> mSlice) <|> leiSize ev
      keeperBounty =
        fromMaybe 0 $
          (dlsKeeperBountyAssets <$> mSlice) <|> leiKeeperBountyAssets ev
      mLiqNotional = computeNotionalAssets <$> mSize <*> mPrice

      -- Position open & hold context from reconstructed lifecycle
      mOpenAt = plOpenedAt <$> mLifecycle
      mOpenBlock = plOpenBlock <$> mLifecycle
      mOpenTx = plOpenTxHash <$> mLifecycle
      mOpenOrderId = mLifecycle >>= plOpenOrderId
      mHoldSecs = (\openTs -> max 0 (leiTimestamp ev - openTs)) <$> mOpenAt
      mHoldBlks = (\openBlk -> max 0 (leiBlockNumber ev - openBlk)) <$> mOpenBlock
      mEntryPrice =
        case mLifecycle of
          Just lc | plEntryPrice lc > 0 -> Just (plEntryPrice lc)
          _ -> Nothing
      mPreStep =
        mLifecycle >>= \lc ->
          case reverse (filter (\step -> pseRawActivityType step /= "Liquidated") (plEvents lc)) of
            (prev : _) -> Just prev
            [] -> Nothing
      mEntryNotional =
        case (mLifecycle, mPreStep, mSize) of
          (Just lc, Just prev, Just sz)
            | pseResultingSize prev == sz && plEntryCostAssets lc > 0 -> Just (plEntryCostAssets lc)
          (Just lc, _, _)
            | plEntryCostAssets lc > 0 -> Just (plEntryCostAssets lc)
          _ -> computeNotionalAssets <$> mSize <*> mEntryPrice
      mDirectionalPnl = do
        side <- mSide
        sz <- mSize
        pr <- mPrice
        entryCost <- mEntryNotional
        pure (computeUnrealizedPnl side sz entryCost pr)
      mPriceMoveBps = do
        side <- mSide
        entryRaw <- mEntryPrice
        liqRaw <- mPrice
        dispDelta <- computeDisplayDeltaBps liqRaw entryRaw
        pure (if side == 0 then dispDelta else negate dispDelta)

      -- Oracle timing & staleness budget
      mOracleId = pdrId <$> mPayload
      mOracleMinPub = pdrMinPublishTime <$> mPayload
      mOracleMaxPub = pdrMaxPublishTime <$> mPayload
      mOracleFetched = pdrFetchedAt <$> mPayload
      mOracleSpread = (\mx mn -> max 0 (mx - mn)) <$> mOracleMaxPub <*> mOracleMinPub
      mOracleBasketPrice = mPayload >>= pdrBasketPrice
      mOracleToLiq = (\mx -> leiTimestamp ev - mx) <$> mOracleMaxPub
      (mPubToFetch, mFetchToLiq) =
        case (mOracleMaxPub, mOracleFetched) of
          (Just mx, Just ft)
            | ft >= mx && ft <= leiTimestamp ev ->
                (Just (ft - mx), Just (leiTimestamp ev - ft))
          _ -> (Nothing, Nothing)
      mLiqStaleLimit = llpLiquidationStalenessLimitSeconds policy
      mBudgetUsedBps =
        case (mOracleToLiq, mLiqStaleLimit) of
          (Just lag, Just lim) | lim > 0 ->
            Just (fromInteger (max 0 ((lag * 10000 + lim `div` 2) `div` lim)))
          _ -> Nothing
      mAdverseConfRaw = (\execRaw basketRaw -> abs (execRaw - basketRaw)) <$> mPrice <*> mOracleBasketPrice
      mAdverseConfBps = do
        deltaRaw <- mAdverseConfRaw
        basketRaw <- mOracleBasketPrice
        let basketDisp = plDxyCapPrice - min plDxyCapPrice (max 0 basketRaw)
        if basketDisp <= 0
          then Nothing
          else
            let hundredths = (deltaRaw * 1000000 + basketDisp `div` 2) `div` basketDisp
             in Just (fromInteger hundredths / 100.0)

      -- Policy shares
      mPolChargeBps = llpLiquidationChargeBps policy
      mPolMinCharge = llpMinimumLiquidationChargeAssets policy
      mPolKeeperBps = llpKeeperShareBps policy
      mPolProtoBps = llpProtocolShareBps policy
      mPolLpBps = (\k p -> max 0 (10000 - k - p)) <$> mPolKeeperBps <*> mPolProtoBps

      -- Fee share reconciliation (Keeper / HousePool LPs / Protocol Treasury)
      expectedLoss = maybe 0 (\pnl -> max 0 (negate pnl)) mDirectionalPnl
      (feeSource, mTotalCharge, mLpFee, mProtoFee) =
        case mSlice of
          Just slice ->
            let liqRes = dlsLiquidationReserveUnlockedAssets slice
                hpSeized = dlsHousePoolSettlementSeizedAssets slice
                protoObs = dlsProtocolFeeAssets slice
                policyMatchesReserve =
                  liqRes > 0
                    && maybe
                      False
                      (\kBps -> (liqRes * kBps) `div` 10000 == keeperBounty)
                      mPolKeeperBps
                    && maybe
                      (protoObs == 0)
                      (\pBps -> (liqRes * pBps) `div` 10000 == protoObs)
                      mPolProtoBps
                lpFromReserve = liqRes - keeperBounty - protoObs
             in if policyMatchesReserve && lpFromReserve >= 0 && lpFromReserve <= hpSeized
                  then ("receipt_verified", Just liqRes, Just lpFromReserve, Just protoObs)
                  else
                    if isJust mDirectionalPnl && hpSeized >= expectedLoss
                      then
                        let candLp = hpSeized - expectedLoss
                            candTotal = keeperBounty + protoObs + candLp
                            policyConsistent =
                              candTotal == 0
                                || maybe
                                  True
                                  (\kBps -> abs ((candTotal * kBps) `div` 10000 - keeperBounty) <= 1)
                                  mPolKeeperBps
                         in if policyConsistent
                              then ("receipt_reconciled", Just candTotal, Just candLp, Just protoObs)
                              else derivePolicyFeeShare keeperBounty (Just protoObs) (Just hpSeized) mPolKeeperBps mPolProtoBps
                      else
                        if keeperBounty == 0 && protoObs == 0 && liqRes == 0
                          then ("receipt_verified", Just 0, Just 0, Just 0)
                          else derivePolicyFeeShare keeperBounty (Just protoObs) (Just hpSeized) mPolKeeperBps mPolProtoBps
          Nothing ->
            derivePolicyFeeShare keeperBounty Nothing Nothing mPolKeeperBps mPolProtoBps

      (mKeeperShareBps, mProtoShareBps, mLpShareBps) =
        case (mTotalCharge, mProtoFee, mLpFee) of
          (Just tot, Just protoAmt, Just lpAmt) | tot > 0 ->
            let kBps = fromInteger ((keeperBounty * 10000 + tot `div` 2) `div` tot)
                pBps = fromInteger ((protoAmt * 10000 + tot `div` 2) `div` tot)
                lBps = max 0 (10000 - kBps - pBps)
             in if lpAmt == 0 && protoAmt == 0 && keeperBounty == tot
                  then (Just 10000, Just 0, Just 0)
                  else (Just kBps, Just pBps, Just lBps)
          _ -> (Nothing, Nothing, Nothing)

      mEffectiveChargeBps =
        case (mTotalCharge, mLiqNotional) of
          (Just tot, Just notl) | notl > 0 ->
            let hundredths = (tot * 1000000 + notl `div` 2) `div` notl
             in Just (fromInteger hundredths / 100.0)
          _ -> Nothing

      -- Collateral & 6-decimal settlement reconciliation
      (settlement, mPreLiqEquity) =
        case mSlice of
          Nothing ->
            ( LiquidationSettlementReconciliation
                { lsrReceiptAvailable = False
                , lsrActiveMarginUnlockedAssets = Nothing
                , lsrLiquidationReserveUnlockedAssets = Nothing
                , lsrOtherLockedMarginUnlockedAssets = Nothing
                , lsrTotalMarginUnlockedAssets = Nothing
                , lsrCarryRealizedAssets = Nothing
                , lsrCarryFromFreeBalanceAssets = Nothing
                , lsrCarryFromMarginAssets = Nothing
                , lsrRemainingUnsettledCarryAssets = Nothing
                , lsrDirectionalPnlAssets = mDirectionalPnl
                , lsrHousePoolTotalInflowAssets = Nothing
                , lsrVpiOrOtherClawbackAssets = Nothing
                , lsrBadDebtAssets = Nothing
                , lsrTotalDebitedAssets = Nothing
                , lsrNetAccountChangeAssets = Nothing
                , lsrReturnedToFreeBalanceAssets = Nothing
                , lsrFreeBalanceSeizedAssets = Nothing
                }
            , Nothing
            )
          Just slice ->
            let activeU = dlsActiveMarginUnlockedAssets slice
                liqResU = dlsLiquidationReserveUnlockedAssets slice
                otherU = dlsOtherLockedMarginUnlockedAssets slice
                totalU = activeU + liqResU + otherU
                carryR = dlsCarryRealizedAssets slice
                carryFree = dlsCarryFromFreeBalanceAssets slice
                carryMargin = dlsCarryFromMarginAssets slice
                carryRem = dlsRemainingUnsettledCarryAssets slice
                hpSeized = dlsHousePoolSettlementSeizedAssets slice
                protoObs = dlsProtocolFeeAssets slice
                totalDebited = carryR + hpSeized + keeperBounty + protoObs
                returnedFree = max 0 (totalU - totalDebited)
                freeSeized = max 0 (totalDebited - totalU)
                (mClawback, mBadDebt) =
                  case (mDirectionalPnl, mLpFee) of
                    (Just pnl, Just lpAmt) ->
                      let loss = max 0 (negate pnl)
                          residual = (hpSeized - lpAmt) - loss
                       in if residual > 0
                            then (Just residual, Just 0)
                            else
                              if residual < 0
                                then (Just 0, Just (negate residual))
                                else (Just 0, Just 0)
                    _ -> (Nothing, Nothing)
                mPreEq =
                  (\pnl -> activeU - carryMargin + pnl - fromMaybe 0 mClawback) <$> mDirectionalPnl
             in ( LiquidationSettlementReconciliation
                    { lsrReceiptAvailable = True
                    , lsrActiveMarginUnlockedAssets = Just activeU
                    , lsrLiquidationReserveUnlockedAssets = Just liqResU
                    , lsrOtherLockedMarginUnlockedAssets = Just otherU
                    , lsrTotalMarginUnlockedAssets = Just totalU
                    , lsrCarryRealizedAssets = Just carryR
                    , lsrCarryFromFreeBalanceAssets = Just carryFree
                    , lsrCarryFromMarginAssets = Just carryMargin
                    , lsrRemainingUnsettledCarryAssets = Just carryRem
                    , lsrDirectionalPnlAssets = mDirectionalPnl
                    , lsrHousePoolTotalInflowAssets = Just hpSeized
                    , lsrVpiOrOtherClawbackAssets = mClawback
                    , lsrBadDebtAssets = mBadDebt
                    , lsrTotalDebitedAssets = Just totalDebited
                    , lsrNetAccountChangeAssets = Just (negate totalDebited)
                    , lsrReturnedToFreeBalanceAssets = Just returnedFree
                    , lsrFreeBalanceSeizedAssets = Just freeSeized
                    }
                , mPreEq
                )

      mMaintBps = llpMaintenanceMarginBps policy
      mMaintAssets = (\notl bps -> (notl * bps) `div` 10000) <$> mLiqNotional <*> mMaintBps
      mMaintShortfall = (\mm eq -> max 0 (mm - eq)) <$> mMaintAssets <*> mPreLiqEquity
      mThresholdRawPrice = computeLiquidationThresholdRawPrice policy ev mLifecycle mSlice
      mBreachToExecOracle =
        (\execPub breachPub -> max 0 (execPub - breachPub))
          <$> mOracleMaxPub
          <*> (fbrMaxPublishTime <$> mFirstBreach)
      mBreachToLiq =
        (\breachPub -> max 0 (leiTimestamp ev - breachPub))
          <$> (fbrMaxPublishTime <$> mFirstBreach)

      mBatchCtx =
        if null batchItems
          then Nothing
          else
            let matchedItem =
                  find
                    (\item -> T.toLower (lbiAccount item) == normAcct && lbiResult item == LiquidationBatchLiquidated)
                    batchItems
                    <|> find (\item -> T.toLower (lbiAccount item) == normAcct) batchItems
                countRes target = length (filter (\item -> lbiResult item == target) batchItems)
             in Just
                  LiquidationBatchContext
                    { lbcIsBatch = True
                    , lbcBatchIndex = lbiIndex <$> matchedItem
                    , lbcTotalItems = length batchItems
                    , lbcLiquidatedCount = countRes LiquidationBatchLiquidated
                    , lbcSkippedSolventCount = countRes LiquidationBatchSkippedSolvent
                    , lbcSkippedNoPositionCount = countRes LiquidationBatchSkippedNoPosition
                    , lbcFailedCount = countRes LiquidationBatchFailed
                    , lbcResult = liquidationBatchResultLabel . lbiResult <$> matchedItem
                    }

      mKeeperAddr = (mSlice >>= dlsKeeperAddress) <|> (T.toLower <$> leiExecutorAddress ev)
      mTreasuryAddr = llpProtocolTreasuryAddress policy <|> lccProtocolTreasury cfg
   in LiquidationForensics
        { lfTiming =
            LiquidationTimingInfo
              { ltiPositionOpenedAt = mOpenAt
              , ltiPositionOpenBlock = mOpenBlock
              , ltiPositionOpenTxHash = mOpenTx
              , ltiPositionOpenOrderId = mOpenOrderId
              , ltiHoldDurationSeconds = mHoldSecs
              , ltiHoldBlocks = mHoldBlks
              , ltiFirstBreachOracleUpdateId = fbrUpdateId <$> mFirstBreach
              , ltiFirstBreachMinPublishTime = fbrMinPublishTime <$> mFirstBreach
              , ltiFirstBreachMaxPublishTime = fbrMaxPublishTime <$> mFirstBreach
              , ltiFirstBreachBasketPrice = fbrBasketPrice <$> mFirstBreach
              , ltiFirstBreachTriggerKind = fbrTriggerKind <$> mFirstBreach
              , ltiBreachToExecutionOracleSeconds = mBreachToExecOracle
              , ltiBreachToLiquidationSeconds = mBreachToLiq
              , ltiBreachingUpdatesCount = fbrBreachingUpdatesCount <$> mFirstBreach
              , ltiPriorSolventOracleUpdateId = mFirstBreach >>= fbrPriorSolventUpdateId
              , ltiPriorSolventMaxPublishTime = mFirstBreach >>= fbrPriorSolventMaxPublishTime
              , ltiPriorSolventBasketPrice = mFirstBreach >>= fbrPriorSolventBasketPrice
              , ltiOracleUpdateId = mOracleId
              , ltiOracleMinPublishTime = mOracleMinPub
              , ltiOracleMaxPublishTime = mOracleMaxPub
              , ltiOracleFetchedAt = mOracleFetched
              , ltiOracleSpreadSeconds = mOracleSpread
              , ltiOracleBasketPrice = mOracleBasketPrice
              , ltiOracleToLiquidationSeconds = mOracleToLiq
              , ltiPublishToFetchSeconds = mPubToFetch
              , ltiFetchToLiquidationSeconds = mFetchToLiq
              , ltiLiquidationStalenessLimitSeconds = mLiqStaleLimit
              , ltiStalenessBudgetUsedBps = mBudgetUsedBps
              , ltiAdverseConfidenceDeltaRaw = mAdverseConfRaw
              , ltiAdverseConfidenceBps = mAdverseConfBps
              , ltiAdverseConfidenceMultiplierBps = llpAdverseConfidenceMultiplierBps policy
              }
        , lfPosition =
            LiquidationPositionContext
              { lpcEntryPrice = mEntryPrice
              , lpcEntryNotionalAssets = mEntryNotional
              , lpcLiquidationNotionalAssets = mLiqNotional
              , lpcLiquidationThresholdPrice = mThresholdRawPrice
              , lpcEntryMarginAssets = plPeakMarginAssets <$> mLifecycle
              , lpcEntryLeverageX100 = plEntryLeverageX100 <$> mLifecycle
              , lpcPriceMoveBps = mPriceMoveBps
              , lpcMaintenanceMarginBps = mMaintBps
              , lpcMaintenanceMarginAssets = mMaintAssets
              , lpcPreLiquidationEquityAssets = mPreLiqEquity
              , lpcMaintenanceShortfallAssets = mMaintShortfall
              , lpcScaleInCount = maybe 0 plScaleInCount mLifecycle
              , lpcPartialCloseCount = maybe 0 plPartialCloseCount mLifecycle
              , lpcMarginAddCount = maybe 0 plMarginAddCount mLifecycle
              }
        , lfFeeShare =
            LiquidationFeeShare
              { lfsSource = feeSource
              , lfsTotalChargeAssets = mTotalCharge
              , lfsEffectiveChargeBps = mEffectiveChargeBps
              , lfsKeeperBountyAssets = keeperBounty
              , lfsLpFeeShareAssets = mLpFee
              , lfsProtocolTreasuryFeeAssets = mProtoFee
              , lfsKeeperShareBps = mKeeperShareBps
              , lfsLpShareBps = mLpShareBps
              , lfsProtocolShareBps = mProtoShareBps
              , lfsKeeperAddress = mKeeperAddr
              , lfsProtocolTreasuryAddress = mTreasuryAddr
              , lfsHousePoolAddress = T.toLower (lccHousePool cfg)
              , lfsPolicyLiquidationChargeBps = mPolChargeBps
              , lfsPolicyMinimumChargeAssets = mPolMinCharge
              , lfsPolicyKeeperShareBps = mPolKeeperBps
              , lfsPolicyProtocolShareBps = mPolProtoBps
              , lfsPolicyLpShareBps = mPolLpBps
              }
        , lfSettlement = settlement
        , lfBatch = mBatchCtx
        }

derivePolicyFeeShare
  :: Integer
  -> Maybe Integer
  -> Maybe Integer
  -> Maybe Integer
  -> Maybe Integer
  -> (Text, Maybe Integer, Maybe Integer, Maybe Integer)
derivePolicyFeeShare keeperBounty mProtoObserved mHpCap mPolKeeperBps mPolProtoBps =
  case mPolKeeperBps of
    Just kBps | kBps > 0 && keeperBounty > 0 ->
      let estTotalRaw = (keeperBounty * 10000 + kBps - 1) `div` kBps
          protoAmt =
            fromMaybe
              (maybe 0 (\pBps -> (estTotalRaw * pBps) `div` 10000) mPolProtoBps)
              mProtoObserved
          estLpRaw = max 0 (estTotalRaw - keeperBounty - protoAmt)
          estLp = maybe estLpRaw (min estLpRaw) mHpCap
          estTotal = keeperBounty + protoAmt + estLp
       in ("policy_derived", Just estTotal, Just estLp, Just protoAmt)
    _ -> ("unavailable", Nothing, Nothing, mProtoObserved)

liquidationForensicsToJson :: LiquidationForensics -> Value
liquidationForensicsToJson LiquidationForensics {..} =
  object
    [ "timing" .= timingToJson lfTiming
    , "position" .= positionToJson lfPosition
    , "feeShare" .= feeShareToJson lfFeeShare
    , "settlement" .= settlementToJson lfSettlement
    , "batch" .= (batchContextToJson <$> lfBatch)
    ]
  where
    timingToJson LiquidationTimingInfo {..} =
      object
        [ "positionOpenedAt" .= (isoTimestamp <$> ltiPositionOpenedAt)
        , "positionOpenBlock" .= (show <$> ltiPositionOpenBlock)
        , "positionOpenTxHash" .= ltiPositionOpenTxHash
        , "positionOpenOrderId" .= (show <$> ltiPositionOpenOrderId)
        , "holdDurationSeconds" .= ltiHoldDurationSeconds
        , "holdBlocks" .= ltiHoldBlocks
        , "firstBreachOracleUpdateId" .= (show <$> ltiFirstBreachOracleUpdateId)
        , "firstBreachMinPublishTime" .= (isoTimestamp <$> ltiFirstBreachMinPublishTime)
        , "firstBreachMaxPublishTime" .= (isoTimestamp <$> ltiFirstBreachMaxPublishTime)
        , "firstBreachBasketPrice" .= (show <$> ltiFirstBreachBasketPrice)
        , "firstBreachTriggerKind" .= ltiFirstBreachTriggerKind
        , "breachToExecutionOracleSeconds" .= ltiBreachToExecutionOracleSeconds
        , "breachToLiquidationSeconds" .= ltiBreachToLiquidationSeconds
        , "breachingUpdatesCount" .= ltiBreachingUpdatesCount
        , "priorSolventOracleUpdateId" .= (show <$> ltiPriorSolventOracleUpdateId)
        , "priorSolventMaxPublishTime" .= (isoTimestamp <$> ltiPriorSolventMaxPublishTime)
        , "priorSolventBasketPrice" .= (show <$> ltiPriorSolventBasketPrice)
        , "oracleUpdateId" .= (show <$> ltiOracleUpdateId)
        , "oracleMinPublishTime" .= (isoTimestamp <$> ltiOracleMinPublishTime)
        , "oracleMaxPublishTime" .= (isoTimestamp <$> ltiOracleMaxPublishTime)
        , "oracleFetchedAt" .= (isoTimestamp <$> ltiOracleFetchedAt)
        , "oracleSpreadSeconds" .= ltiOracleSpreadSeconds
        , "oracleBasketPrice" .= (show <$> ltiOracleBasketPrice)
        , "oracleToLiquidationSeconds" .= ltiOracleToLiquidationSeconds
        , "publishToFetchSeconds" .= ltiPublishToFetchSeconds
        , "fetchToLiquidationSeconds" .= ltiFetchToLiquidationSeconds
        , "liquidationStalenessLimitSeconds" .= ltiLiquidationStalenessLimitSeconds
        , "stalenessBudgetUsedBps" .= ltiStalenessBudgetUsedBps
        , "adverseConfidenceDeltaRaw" .= (show <$> ltiAdverseConfidenceDeltaRaw)
        , "adverseConfidenceBps" .= ltiAdverseConfidenceBps
        , "adverseConfidenceMultiplierBps" .= ltiAdverseConfidenceMultiplierBps
        ]

    positionToJson LiquidationPositionContext {..} =
      object
        [ "entryPrice" .= (show <$> lpcEntryPrice)
        , "entryNotionalAssets" .= (show <$> lpcEntryNotionalAssets)
        , "liquidationNotionalAssets" .= (show <$> lpcLiquidationNotionalAssets)
        , "liquidationThresholdPrice" .= (show <$> lpcLiquidationThresholdPrice)
        , "entryMarginAssets" .= (show <$> lpcEntryMarginAssets)
        , "entryLeverageX100" .= lpcEntryLeverageX100
        , "priceMoveBps" .= lpcPriceMoveBps
        , "maintenanceMarginBps" .= lpcMaintenanceMarginBps
        , "maintenanceMarginAssets" .= (show <$> lpcMaintenanceMarginAssets)
        , "preLiquidationEquityAssets" .= (show <$> lpcPreLiquidationEquityAssets)
        , "maintenanceShortfallAssets" .= (show <$> lpcMaintenanceShortfallAssets)
        , "scaleInCount" .= lpcScaleInCount
        , "partialCloseCount" .= lpcPartialCloseCount
        , "marginAddCount" .= lpcMarginAddCount
        ]

    feeShareToJson LiquidationFeeShare {..} =
      object
        [ "source" .= lfsSource
        , "totalChargeAssets" .= (show <$> lfsTotalChargeAssets)
        , "effectiveChargeBps" .= lfsEffectiveChargeBps
        , "keeperBountyAssets" .= show lfsKeeperBountyAssets
        , "lpFeeShareAssets" .= (show <$> lfsLpFeeShareAssets)
        , "protocolTreasuryFeeAssets" .= (show <$> lfsProtocolTreasuryFeeAssets)
        , "keeperShareBps" .= lfsKeeperShareBps
        , "lpShareBps" .= lfsLpShareBps
        , "protocolShareBps" .= lfsProtocolShareBps
        , "keeperAddress" .= lfsKeeperAddress
        , "protocolTreasuryAddress" .= lfsProtocolTreasuryAddress
        , "housePoolAddress" .= lfsHousePoolAddress
        , "policyLiquidationChargeBps" .= lfsPolicyLiquidationChargeBps
        , "policyMinimumChargeAssets" .= (show <$> lfsPolicyMinimumChargeAssets)
        , "policyKeeperShareBps" .= lfsPolicyKeeperShareBps
        , "policyProtocolShareBps" .= lfsPolicyProtocolShareBps
        , "policyLpShareBps" .= lfsPolicyLpShareBps
        ]

    settlementToJson LiquidationSettlementReconciliation {..} =
      object
        [ "receiptAvailable" .= lsrReceiptAvailable
        , "activeMarginUnlockedAssets" .= (show <$> lsrActiveMarginUnlockedAssets)
        , "liquidationReserveUnlockedAssets" .= (show <$> lsrLiquidationReserveUnlockedAssets)
        , "otherLockedMarginUnlockedAssets" .= (show <$> lsrOtherLockedMarginUnlockedAssets)
        , "totalMarginUnlockedAssets" .= (show <$> lsrTotalMarginUnlockedAssets)
        , "carryRealizedAssets" .= (show <$> lsrCarryRealizedAssets)
        , "carryFromFreeBalanceAssets" .= (show <$> lsrCarryFromFreeBalanceAssets)
        , "carryFromMarginAssets" .= (show <$> lsrCarryFromMarginAssets)
        , "remainingUnsettledCarryAssets" .= (show <$> lsrRemainingUnsettledCarryAssets)
        , "directionalPnlAssets" .= (show <$> lsrDirectionalPnlAssets)
        , "housePoolTotalInflowAssets" .= (show <$> lsrHousePoolTotalInflowAssets)
        , "vpiOrOtherClawbackAssets" .= (show <$> lsrVpiOrOtherClawbackAssets)
        , "badDebtAssets" .= (show <$> lsrBadDebtAssets)
        , "totalDebitedAssets" .= (show <$> lsrTotalDebitedAssets)
        , "netAccountChangeAssets" .= (show <$> lsrNetAccountChangeAssets)
        , "returnedToFreeBalanceAssets" .= (show <$> lsrReturnedToFreeBalanceAssets)
        , "freeBalanceSeizedAssets" .= (show <$> lsrFreeBalanceSeizedAssets)
        ]

    batchContextToJson LiquidationBatchContext {..} =
      object
        [ "isBatch" .= lbcIsBatch
        , "batchIndex" .= lbcBatchIndex
        , "totalItems" .= lbcTotalItems
        , "liquidatedCount" .= lbcLiquidatedCount
        , "skippedSolventCount" .= lbcSkippedSolventCount
        , "skippedNoPositionCount" .= lbcSkippedNoPositionCount
        , "failedCount" .= lbcFailedCount
        , "result" .= lbcResult
        ]

liquidationBatchSummaryToJson :: [LiquidationBatchItem] -> Maybe Value
liquidationBatchSummaryToJson [] = Nothing
liquidationBatchSummaryToJson items =
  let countRes target = length (filter (\item -> lbiResult item == target) items)
   in Just $
        object
          [ "totalItems" .= length items
          , "liquidatedCount" .= countRes LiquidationBatchLiquidated
          , "skippedSolventCount" .= countRes LiquidationBatchSkippedSolvent
          , "skippedNoPositionCount" .= countRes LiquidationBatchSkippedNoPosition
          , "failedCount" .= countRes LiquidationBatchFailed
          , "totalKeeperBountyAssets" .= show (sum (map lbiKeeperBountyAssets items))
          , "items"
              .= map
                ( \item ->
                    object
                      [ "index" .= lbiIndex item
                      , "account" .= T.toLower (lbiAccount item)
                      , "result" .= liquidationBatchResultLabel (lbiResult item)
                      , "keeperBountyAssets" .= show (lbiKeeperBountyAssets item)
                      ]
                )
                items
          ]

decodeTopicAddress :: ByteString -> Text
decodeTopicAddress word32 =
  "0x" <> T.toLower (TE.decodeUtf8 (B16.encode (BS.drop 12 (BS.take 32 word32))))

wordAtBytes :: ByteString -> Int -> Integer
wordAtBytes bytes idx = decodeUint256 (BS.take 32 (BS.drop (idx * 32) bytes))

isoTimestamp :: Integer -> Text
isoTimestamp = T.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" . posixSecondsToUTCTime . fromIntegral

safeIo :: IO a -> IO (Maybe a)
safeIo action = do
  res <- try action
  case res of
    Right val -> pure (Just val)
    Left (err :: SomeException) ->
      case fromException err :: Maybe SomeAsyncException of
        Just asyncEx -> throwIO asyncEx
        Nothing -> pure Nothing
