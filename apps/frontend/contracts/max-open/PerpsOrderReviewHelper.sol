// SPDX-License-Identifier: AGPL-3.0-only
pragma solidity 0.8.39;

import {FullPrecisionMath} from "./FullPrecisionMath.sol";
import {IPerpsMaxOpenLens} from "./PerpsMaxOpenQuoter.sol";
import {PerpsStandaloneOpenFunding} from "./PerpsStandaloneOpenFunding.sol";

interface IReviewOrderRouter {
    function engine() external view returns (address);
    function lifecycleBook() external view returns (address);
    function policyEvaluator() external view returns (address);
    function positionProtectionBook() external view returns (address);
    function maxExecutionWindowSeconds() external view returns (uint256);
    function openOrderExecutionBountyBps() external view returns (uint256);
    function minOpenOrderExecutionBountyAssets() external view returns (uint256);
    function maxOpenOrderExecutionBountyAssets() external view returns (uint256);
    function maxPendingOrders() external view returns (uint256);
    function positionProtectionTriggerBountyAssets() external view returns (uint256);
}

interface IReviewLifecycleBook {
    struct ClientIntent {
        uint64 orderId;
        bytes32 intentHash;
    }

    function ROUTER() external view returns (address);
    function ENGINE() external view returns (address);
    function CLEARINGHOUSE() external view returns (address);
    function HOUSE_POOL() external view returns (address);
    function INTENT_TYPEHASH() external view returns (bytes32);
    function currentExecutionConfigHash() external view returns (bytes32 configHash);
    function clientIntent(address account, bytes32 clientOrderId) external view returns (ClientIntent memory intent);
}

interface IReviewEngine {
    function clearinghouse() external view returns (address);
    function pool() external view returns (address);
    function lastMarkPrice() external view returns (uint256);
    function CAP_PRICE() external view returns (uint256);
    function minOpenSlippageToleranceBps() external view returns (uint256);
    function isFadWindow() external view returns (bool);
    function riskParams()
        external
        view
        returns (
            uint256 vpiFactor,
            uint256 maxSkewRatio,
            uint256 maintMarginBps,
            uint256 initMarginBps,
            uint256 fadMarginBps,
            uint256 baseCarryBps,
            uint256 minBountyAssets,
            uint256 bountyBps,
            uint256 keeperShareBps,
            uint256 protocolShareBps
        );
}

interface IReviewPublicLens {
    struct PositionView {
        bool exists;
        uint8 side;
        uint256 size;
        uint256 entryPrice;
        uint256 marginAssets;
        int256 unrealizedPnlAssets;
        uint256 maintenanceMarginAssets;
        bool liquidatable;
    }

    struct PendingOrderView {
        uint64 orderId;
        uint8 side;
        uint256 sizeDelta;
        int256 marginDeltaAssets;
        uint256 acceptablePrice;
        bool isReduceOnly;
        uint8 status;
    }

    function ENGINE() external view returns (address);
    function ORDER_ROUTER() external view returns (address);
    function HOUSE_POOL() external view returns (address);
    function getPosition(address account) external view returns (PositionView memory viewData);
    function getPendingOrders(address account) external view returns (PendingOrderView[] memory pending);
}

interface IReviewProtectionBook {
    struct PositionProtectionView {
        uint64 protectionId;
        uint64 parentOrderId;
        uint64 linkedOrderId;
        address account;
        uint8 side;
        uint256 size;
        uint256 takeProfitTriggerPrice;
        uint256 stopLossTriggerPrice;
        uint256 triggerBountyAssets;
        uint64 armedAt;
        uint64 armedBlock;
        uint256 triggerMarkPrice;
        uint64 triggerPublishTime;
        uint8 triggeredLeg;
        uint8 status;
    }

    function ROUTER() external view returns (address);
    function activePositionProtectionId(address account) external view returns (uint64 protectionId);
    function getPositionProtection(uint64 protectionId) external view returns (PositionProtectionView memory protection);
}

interface IReviewClearinghouse {
    function getFreeBuyingPowerAssets(address account) external view returns (uint256);
}

interface IReviewHousePool {
    function totalAssets() external view returns (uint256);
}

interface IReviewOracle {
    function getLatestPrice() external view returns (uint256 latestPrice);
}

struct ReviewExecutionBounds {
    uint64 submitBy;
    uint32 executionWindowSeconds;
    uint8 allowedExecutionModes;
    bytes32 expectedConfigHash;
    uint256 maxExecutionBountyAssets;
    uint256 maxExecutionNotionalAssets;
    uint256 maxGrossAccountDebitAssets;
    uint256 maxActionChargeAssets;
    uint256 maxExplicitFeesAssets;
    uint256 maxPostPositionSize;
    uint256 minPostSettlementBalanceAssets;
    uint256 minPostPositionEquityAssets;
    uint32 maxPostLeverageBps;
}

struct ReviewOrderRequestV3 {
    bytes32 clientOrderId;
    uint8 side;
    uint256 sizeDelta;
    uint256 marginDelta;
    uint256 targetPrice;
    bool isClose;
    ReviewExecutionBounds bounds;
}

struct ReviewCloseAssessment {
    uint256 postFreeSettlementAssets;
    uint256 safeMarginReleaseAssets;
    uint256 actionChargeFromReleasedMarginAssets;
    uint256 netReleasedMarginAssets;
    uint256 priceLossAssets;
    uint256 pricePnlClaimConsumedAssets;
    uint256 pricePnlPledgeConsumedAssets;
    uint256 priceLossWrittenOffAssets;
    uint256 actionChargeWithheldAssets;
    uint256 actionChargeWaivedAssets;
}

struct ReviewExecutionAssessment {
    uint8 mode;
    uint256 executionNotionalAssets;
    uint256 grossAccountDebitAssets;
    uint256 actionChargeAssessedAssets;
    uint256 actionChargeCollectedAssets;
    uint256 explicitFeesAssets;
    uint256 preSettlementBalanceAssets;
    uint256 postSettlementBalanceAssets;
    int256 realizedPnlAssets;
    int256 vpiAssets;
    uint256 carryAssets;
    uint256 executionFeeAssets;
    uint256 frozenSpreadAssets;
    uint256 preTraderClaimAssets;
    uint256 postTraderClaimAssets;
    uint256 postPositionSize;
    uint256 postPositionMarginAssets;
    int256 postPositionEquityAssets;
    uint256 postLeverageBps;
    ReviewCloseAssessment close;
}

interface IReviewPolicyEvaluator {
    struct PolicyOrder {
        address account;
        uint256 sizeDelta;
        uint256 marginDelta;
        uint256 targetPrice;
        uint64 commitTime;
        uint64 commitBlock;
        uint64 orderId;
        uint8 side;
        bool isClose;
    }

    function assessOrder(
        address engineAddress,
        PolicyOrder memory order,
        address executor,
        uint256 currentOraclePrice,
        uint256 poolDepthAssets,
        ReviewExecutionBounds memory bounds,
        uint256 executionBountyAssets
    ) external view returns (ReviewExecutionAssessment memory assessment);
}

interface IReviewClosePreview {
    struct CloseCommitment {
        uint256 carryCollectedAssets;
        uint256 carryOutstandingAssets;
        uint256 bountyFromFreeAssets;
        uint256 settlementBeforeAssets;
        uint256 settlementAfterAssets;
        uint256 freeSettlementAfterAssets;
    }

    struct ClosePreview {
        CloseCommitment commitment;
        uint256 commitmentCarryAssets;
        ReviewExecutionAssessment assessment;
        uint64 replayOrderId;
    }

    function previewClose(
        address engineAddress,
        address account,
        ReviewOrderRequestV3 memory request,
        address executor,
        uint256 executionPrice
    ) external view returns (ClosePreview memory preview);

    function previewClose(
        address engineAddress,
        IReviewPolicyEvaluator.PolicyOrder memory order,
        address executor,
        uint256 executionPrice,
        ReviewExecutionBounds memory bounds
    ) external view returns (ClosePreview memory preview);
}

/// @notice Deployless read-only helper that collapses V3 deployment binding
///         verification, context reads, 3-price open-margin search, and
///         adverse-price policy assessment into one atomic eth_call.
abstract contract PerpsOrderReviewHelperCore {
    uint256 internal constant SIZE_QUANTUM = 100e18;
    uint256 internal constant SIZE_TO_ASSETS_SCALE = 1e20;
    uint256 internal constant DEFAULT_MARK_PRICE = 100_000_000;
    uint8 internal constant EXEC_MODE_ALL = 7;

    error ReviewHelper__BindingMismatch(uint8 code, address expected, address actual);
    error ReviewHelper__InvalidIntentTypehash();
    error ReviewHelper__InvalidChainId();
    error ReviewHelper__CodeHashMismatch(uint8 code);
    error ReviewHelper__ConfigHashUnavailable();
    error ReviewHelper__ActiveProtectionExists(uint64 protectionId);
    error ReviewHelper__ActiveProtectionTriggered(uint64 protectionId);
    error ReviewHelper__ActiveProtectionPendingOrders(uint64 protectionId);
    error ReviewHelper__CloseNoOpenPosition();
    error ReviewHelper__CloseSideMismatch();
    error ReviewHelper__ActiveProtectionRequiresFullClose(uint64 protectionId);
    error ReviewHelper__PendingOrderLimitReached(uint256 count);
    error ReviewHelper__PriceUnavailable();
    error ReviewHelper__InvalidExecutionWindow();
    error ReviewHelper__ProtectedOpenHasPosition();
    error ReviewHelper__PositionConflict();
    error ReviewHelper__InsufficientMarginBudget();
    error ReviewHelper__OpenPreviewInvalid(uint8 reason);
    error ReviewHelper__OpenLeverageExceeded();
    error ReviewHelper__MaxSizeInvalid(uint8 reason);
    error ReviewHelper__MaxSizeZero();
    error ReviewHelper__CloseReplayExists(uint64 replayOrderId);
    error ReviewHelper__CloseInvalidMode();
    error ReviewHelper__CloseReviewChanged();
    error ReviewHelper__InvalidExecutionMode();
    error ReviewHelper__SearchLimitExceeded();
    error ReviewHelper__NoPositiveEquity();

    struct DeploymentConfig {
        uint256 expectedChainId;
        bytes32 intentTypehash;
        address orderRouter;
        address orderLifecycleBook;
        address cfdEngine;
        address marginClearinghouse;
        address housePool;
        address policyEvaluator;
        address positionProtectionBook;
        address perpsPublicLens;
        address cfdEngineLens;
        address pletherOracle;
        address closePreview;
        bytes32 closePreviewCodeHash;
        bytes32 protectionBookCodeHash;
        bytes32 orderRouterCodeHash;
        bytes32 orderLifecycleBookCodeHash;
    }

    struct OrderInput {
        address account;
        bytes32 clientOrderId;
        uint8 side;
        uint256 sizeDelta;
        uint256 marginDelta;
        uint256 slippageBps;
        bool unlimitedSlippage;
        bool targetPriceUp;
        bool isClose;
        bool hasProtection;
        bool maxSize;
        uint32 selectedMaxLeverageBps;
    }

    struct ReviewOutput {
        uint64 reviewedBlockNumber;
        uint64 reviewedBlockTimestamp;
        uint32 executionWindowSeconds;
        bytes32 expectedConfigHash;
        uint256 lastMarkPrice;
        uint256 capPrice;
        uint256 currentPrice;
        uint256 targetPrice;
        uint256 freeBuyingPowerAssets;
        uint256 protectionTriggerBountyAssets;
        uint64 cancelProtectionId;
        uint256 cancelProtectionTriggerBountyAssets;
        uint256 cancelProtectionTakeProfitTriggerPrice;
        uint256 cancelProtectionStopLossTriggerPrice;
        uint256 reviewedSizeDelta;
        uint256 reviewedMarginDelta;
        uint256 executionBountyAssets;
        uint256 commitmentCarryAssets;
        uint8 executionMode;
        ReviewExecutionBounds bounds;
        ReviewExecutionAssessment[] finalAssessments;
    }

    struct ContextState {
        uint64 blockNumber;
        uint64 blockTimestamp;
        uint32 executionWindowSeconds;
        bytes32 expectedConfigHash;
        uint256 openBountyBps;
        uint256 minimumOpenBounty;
        uint256 maximumOpenBounty;
        uint256 lastMarkPrice;
        uint256 capPrice;
        uint256 poolDepthAssets;
        uint256 currentPrice;
        uint256 freeBuyingPowerAssets;
        uint256 protectionTriggerBountyAssets;
        uint64 cancelProtectionId;
        uint256 cancelProtectionTriggerBountyAssets;
        uint256 cancelProtectionTakeProfitTriggerPrice;
        uint256 cancelProtectionStopLossTriggerPrice;
        uint256 minOpenSlippageToleranceBps;
        PerpsStandaloneOpenFunding.Policy standalonePolicy;
    }

    function _reviewOrder(DeploymentConfig memory cfg, OrderInput memory input)
        internal
        view
        returns (ReviewOutput memory output)
    {
        if (block.chainid != cfg.expectedChainId) revert ReviewHelper__InvalidChainId();
        _verifyBindings(cfg, input);
        ContextState memory ctx = _readContext(cfg, input);

        uint256 targetPrice = _targetPrice(ctx.currentPrice, input.slippageBps, input.unlimitedSlippage, input.targetPriceUp);

        if (input.isClose) {
            uint256[] memory closePrices = _assessmentPrices(ctx.currentPrice, targetPrice);
            return _reviewClose(cfg, ctx, input, targetPrice, closePrices);
        }

        uint256 refPrice = ctx.lastMarkPrice == 0 ? DEFAULT_MARK_PRICE : ctx.lastMarkPrice;
        if (refPrice > ctx.capPrice) refPrice = ctx.capPrice;

        // OrderRecoverySidecar.validateOpenToleranceBand anchors its minimum slippage
        // bound to cfdEngine.lastMarkPrice() (clamped to CAP_PRICE). When the caller's
        // slippage meets the on-chain minimum, keep targetPrice outside the band even
        // when pletherOracle.getLatestPrice() ticked favorably past lastMarkPrice.
        if (
            !input.unlimitedSlippage && ctx.minOpenSlippageToleranceBps != 0
                && input.slippageBps >= ctx.minOpenSlippageToleranceBps
        ) {
            (, uint256 bandLow, uint256 bandHigh) = PerpsStandaloneOpenFunding.commitToleranceBounds(
                refPrice, ctx.capPrice, ctx.minOpenSlippageToleranceBps
            );
            if (input.side == 0) {
                if (targetPrice > bandLow) targetPrice = bandLow;
            } else if (targetPrice < bandHigh) {
                targetPrice = bandHigh;
            }
        }

        uint256[] memory prices = _assessmentPrices(ctx.currentPrice, targetPrice);

        uint256 openBounty = input.maxSize
            ? ctx.maximumOpenBounty
            : _exactOpenBounty(input.sizeDelta, refPrice, ctx.openBountyBps, ctx.minimumOpenBounty, ctx.maximumOpenBounty);
        uint256 rewards = _reviewedBountyMaximum(openBounty) + ctx.protectionTriggerBountyAssets;
        if (ctx.freeBuyingPowerAssets <= rewards) revert ReviewHelper__InsufficientMarginBudget();
        uint256 marginBudget = ctx.freeBuyingPowerAssets - rewards;

        if (!input.maxSize) {
            uint256 maxMargin = 0;
            for (uint256 i; i < prices.length; i += 1) {
                IPerpsMaxOpenLens.OpenPreview memory preview = _quoteOpenMargin(
                    cfg.cfdEngineLens,
                    input.account,
                    input.side,
                    input.sizeDelta,
                    marginBudget,
                    prices[i],
                    uint256(input.selectedMaxLeverageBps),
                    ctx.standalonePolicy
                );
                if (!preview.valid) revert ReviewHelper__OpenPreviewInvalid(preview.invalidReason);
                if (
                    !_fitsOpenMargin(
                        preview, preview.executionPrice, uint256(input.selectedMaxLeverageBps), 0, ctx.standalonePolicy
                    )
                ) {
                    revert ReviewHelper__OpenLeverageExceeded();
                }
                if (preview.marginDeltaAssets > maxMargin) maxMargin = preview.marginDeltaAssets;
            }
            maxMargin = _applyCommitToleranceBandMargin(cfg, ctx, input, marginBudget, refPrice, prices, maxMargin);
            return _reviewOpenWithSizeAndMargin(cfg, ctx, input, input.sizeDelta, maxMargin, targetPrice, prices, false);
        }

        return _reviewMaxSizeOpen(cfg, ctx, input, marginBudget, refPrice, targetPrice, prices);
    }

    function _verifyBindings(DeploymentConfig memory cfg, OrderInput memory input) private view {
        IReviewOrderRouter router = IReviewOrderRouter(cfg.orderRouter);
        IReviewLifecycleBook lifecycle = IReviewLifecycleBook(cfg.orderLifecycleBook);
        IReviewEngine engine = IReviewEngine(cfg.cfdEngine);
        IReviewPublicLens lens = IReviewPublicLens(cfg.perpsPublicLens);
        IReviewProtectionBook protection = IReviewProtectionBook(cfg.positionProtectionBook);

        if (lifecycle.INTENT_TYPEHASH() != cfg.intentTypehash) revert ReviewHelper__InvalidIntentTypehash();
        _requireSame(1, cfg.cfdEngine, router.engine());
        _requireSame(2, cfg.orderLifecycleBook, router.lifecycleBook());
        _requireSame(3, cfg.policyEvaluator, router.policyEvaluator());
        _requireSame(4, cfg.positionProtectionBook, router.positionProtectionBook());
        _requireSame(5, cfg.orderRouter, lifecycle.ROUTER());
        _requireSame(6, cfg.cfdEngine, lifecycle.ENGINE());
        _requireSame(7, cfg.marginClearinghouse, lifecycle.CLEARINGHOUSE());
        _requireSame(8, cfg.housePool, lifecycle.HOUSE_POOL());
        _requireSame(9, cfg.marginClearinghouse, engine.clearinghouse());
        _requireSame(10, cfg.housePool, engine.pool());
        _requireSame(11, cfg.cfdEngine, lens.ENGINE());
        _requireSame(12, cfg.orderRouter, lens.ORDER_ROUTER());
        _requireSame(13, cfg.housePool, lens.HOUSE_POOL());
        _requireSame(14, cfg.orderRouter, protection.ROUTER());

        if (input.isClose) {
            if (cfg.closePreview == address(0) || cfg.closePreview == cfg.policyEvaluator) {
                revert ReviewHelper__CodeHashMismatch(1);
            }
            if (_codeHash(cfg.closePreview) != cfg.closePreviewCodeHash) revert ReviewHelper__CodeHashMismatch(1);
        }
        if (input.hasProtection) {
            _verifyProtectionCodeHashes(cfg);
        }
    }

    function _verifyProtectionCodeHashes(DeploymentConfig memory cfg) private view {
        if (_codeHash(cfg.positionProtectionBook) != cfg.protectionBookCodeHash) {
            revert ReviewHelper__CodeHashMismatch(2);
        }
        if (_codeHash(cfg.orderRouter) != cfg.orderRouterCodeHash) revert ReviewHelper__CodeHashMismatch(3);
        if (_codeHash(cfg.orderLifecycleBook) != cfg.orderLifecycleBookCodeHash) {
            revert ReviewHelper__CodeHashMismatch(4);
        }
    }

    function _readContext(DeploymentConfig memory cfg, OrderInput memory input)
        private
        view
        returns (ContextState memory ctx)
    {
        if (block.number > type(uint64).max) revert ReviewHelper__InvalidExecutionWindow();
        ctx.blockNumber = uint64(block.number);
        ctx.blockTimestamp = uint64(block.timestamp);

        IReviewOrderRouter router = IReviewOrderRouter(cfg.orderRouter);
        uint256 maxWindow = router.maxExecutionWindowSeconds();
        if (maxWindow == 0 || maxWindow > type(uint32).max) revert ReviewHelper__InvalidExecutionWindow();
        ctx.executionWindowSeconds = uint32(maxWindow);

        ctx.expectedConfigHash = IReviewLifecycleBook(cfg.orderLifecycleBook).currentExecutionConfigHash();
        if (ctx.expectedConfigHash == bytes32(0)) revert ReviewHelper__ConfigHashUnavailable();

        uint64 activeProtectionId = IReviewProtectionBook(cfg.positionProtectionBook).activePositionProtectionId(input.account);
        IReviewPublicLens.PendingOrderView[] memory pending = IReviewPublicLens(cfg.perpsPublicLens).getPendingOrders(input.account);
        if (activeProtectionId != 0) {
            if (!input.isClose) revert ReviewHelper__ActiveProtectionExists(activeProtectionId);
            _verifyProtectionCodeHashes(cfg);
            IReviewProtectionBook.PositionProtectionView memory activeProtection =
                IReviewProtectionBook(cfg.positionProtectionBook).getPositionProtection(activeProtectionId);
            if (activeProtection.protectionId != activeProtectionId || activeProtection.status != 2) {
                if (
                    activeProtection.protectionId == activeProtectionId
                        && (activeProtection.status == 3 || activeProtection.status == 8)
                ) {
                    revert ReviewHelper__ActiveProtectionTriggered(activeProtectionId);
                }
                revert ReviewHelper__ActiveProtectionExists(activeProtectionId);
            }
            if (pending.length > 0) revert ReviewHelper__ActiveProtectionPendingOrders(activeProtectionId);
            IReviewPublicLens.PositionView memory closePos = IReviewPublicLens(cfg.perpsPublicLens).getPosition(input.account);
            if (!closePos.exists) revert ReviewHelper__CloseNoOpenPosition();
            if (closePos.side != input.side) revert ReviewHelper__CloseSideMismatch();
            if (input.sizeDelta != closePos.size) revert ReviewHelper__ActiveProtectionRequiresFullClose(activeProtectionId);
            ctx.cancelProtectionId = activeProtectionId;
            ctx.cancelProtectionTriggerBountyAssets = activeProtection.triggerBountyAssets;
            ctx.cancelProtectionTakeProfitTriggerPrice = activeProtection.takeProfitTriggerPrice;
            ctx.cancelProtectionStopLossTriggerPrice = activeProtection.stopLossTriggerPrice;
        }

        uint256 maxPending = router.maxPendingOrders();
        if (pending.length >= maxPending) revert ReviewHelper__PendingOrderLimitReached(pending.length);

        ctx.currentPrice = IReviewOracle(cfg.pletherOracle).getLatestPrice();
        if (ctx.currentPrice == 0) revert ReviewHelper__PriceUnavailable();

        if (!input.isClose) {
            IReviewPublicLens.PositionView memory pos = IReviewPublicLens(cfg.perpsPublicLens).getPosition(input.account);
            if (pos.exists && input.hasProtection) revert ReviewHelper__ProtectedOpenHasPosition();
            if (pos.exists && pos.side != input.side) revert ReviewHelper__PositionConflict();
        }

        ctx.openBountyBps = router.openOrderExecutionBountyBps();
        ctx.minimumOpenBounty = router.minOpenOrderExecutionBountyAssets();
        ctx.maximumOpenBounty = router.maxOpenOrderExecutionBountyAssets();
        IReviewEngine engine = IReviewEngine(cfg.cfdEngine);
        ctx.lastMarkPrice = engine.lastMarkPrice();
        ctx.capPrice = engine.CAP_PRICE();
        ctx.poolDepthAssets = IReviewHousePool(cfg.housePool).totalAssets();
        ctx.freeBuyingPowerAssets = IReviewClearinghouse(cfg.marginClearinghouse).getFreeBuyingPowerAssets(input.account);
        if (input.hasProtection) {
            ctx.protectionTriggerBountyAssets = router.positionProtectionTriggerBountyAssets();
        }
        if (!input.isClose) {
            ctx.minOpenSlippageToleranceBps = engine.minOpenSlippageToleranceBps();
            (
                ,,
                uint256 maintMarginBps,
                uint256 initMarginBps,
                uint256 fadMarginBps,
                ,
                uint256 minBountyAssets,
                uint256 bountyBps,
                ,
            ) = engine.riskParams();
            ctx.standalonePolicy = PerpsStandaloneOpenFunding.Policy({
                initMarginBps: initMarginBps,
                activeMarginBps: engine.isFadWindow() ? fadMarginBps : maintMarginBps,
                minBountyAssets: minBountyAssets,
                bountyBps: bountyBps
            });
        }
    }

    function _reviewClose(
        DeploymentConfig memory cfg,
        ContextState memory ctx,
        OrderInput memory input,
        uint256 targetPrice,
        uint256[] memory prices
    ) private view returns (ReviewOutput memory output) {
        if (ctx.cancelProtectionId != 0) {
            IReviewLifecycleBook.ClientIntent memory existing =
                IReviewLifecycleBook(cfg.orderLifecycleBook).clientIntent(input.account, input.clientOrderId);
            if (existing.orderId != 0) revert ReviewHelper__CloseReplayExists(existing.orderId);
        }
        uint64 submitBy = ctx.blockTimestamp + 120;
        ReviewExecutionBounds memory permissive =
            _permissiveBounds(submitBy, ctx.executionWindowSeconds, ctx.expectedConfigHash, 0);
        IReviewClosePreview.ClosePreview memory initial =
            _previewClosePoint(cfg, ctx, input, targetPrice, permissive, prices[0]);
        uint256 carry = initial.commitmentCarryAssets;
        uint8 mode = initial.assessment.mode;

        ReviewExecutionBounds memory bounds =
            _relaxedBounds(submitBy, ctx.executionWindowSeconds, ctx.expectedConfigHash, 0, mode);
        ReviewExecutionAssessment[] memory finalAssessments = new ReviewExecutionAssessment[](prices.length);
        for (uint256 i; i < prices.length; i += 1) {
            IReviewClosePreview.ClosePreview memory preview =
                _previewClosePoint(cfg, ctx, input, targetPrice, bounds, prices[i]);
            if (preview.commitmentCarryAssets != carry) revert ReviewHelper__CloseReviewChanged();
            finalAssessments[i] = preview.assessment;
        }

        output.reviewedBlockNumber = ctx.blockNumber;
        output.reviewedBlockTimestamp = ctx.blockTimestamp;
        output.executionWindowSeconds = ctx.executionWindowSeconds;
        output.expectedConfigHash = ctx.expectedConfigHash;
        output.lastMarkPrice = ctx.lastMarkPrice;
        output.capPrice = ctx.capPrice;
        output.currentPrice = ctx.currentPrice;
        output.targetPrice = targetPrice;
        output.freeBuyingPowerAssets = ctx.freeBuyingPowerAssets;
        output.cancelProtectionId = ctx.cancelProtectionId;
        output.cancelProtectionTriggerBountyAssets = ctx.cancelProtectionTriggerBountyAssets;
        output.cancelProtectionTakeProfitTriggerPrice = ctx.cancelProtectionTakeProfitTriggerPrice;
        output.cancelProtectionStopLossTriggerPrice = ctx.cancelProtectionStopLossTriggerPrice;
        output.reviewedSizeDelta = input.sizeDelta;
        output.reviewedMarginDelta = 0;
        output.executionBountyAssets = 0;
        output.commitmentCarryAssets = carry;
        output.executionMode = mode;
        output.bounds = bounds;
        output.finalAssessments = finalAssessments;
    }

    function _previewClosePoint(
        DeploymentConfig memory cfg,
        ContextState memory ctx,
        OrderInput memory input,
        uint256 targetPrice,
        ReviewExecutionBounds memory bounds,
        uint256 price
    ) private view returns (IReviewClosePreview.ClosePreview memory preview) {
        IReviewClosePreview closePreview = IReviewClosePreview(cfg.closePreview);
        // When cancelling armed TP/SL atomically, the OrderRequest overload of
        // CfdClosePreview calls OrderRouterLiquidationBatchSidecar.previewCloseAdmission,
        // which enforces the standalone protection lock and reverts with
        // OrderRouter__ProtectionActive(). Use the PolicyOrder overload instead;
        // atomic protection ownership, status, full-size match, pending orders,
        // and client-intent freshness are verified above and in commit simulation.
        if (ctx.cancelProtectionId != 0) {
            preview = closePreview.previewClose(
                cfg.cfdEngine,
                IReviewPolicyEvaluator.PolicyOrder({
                    account: input.account,
                    sizeDelta: input.sizeDelta,
                    marginDelta: 0,
                    targetPrice: targetPrice,
                    commitTime: ctx.blockTimestamp,
                    commitBlock: ctx.blockNumber,
                    orderId: 0,
                    side: input.side,
                    isClose: true
                }),
                cfg.orderRouter,
                price,
                bounds
            );
        } else {
            preview = closePreview.previewClose(
                cfg.cfdEngine,
                input.account,
                ReviewOrderRequestV3({
                    clientOrderId: input.clientOrderId,
                    side: input.side,
                    sizeDelta: input.sizeDelta,
                    marginDelta: 0,
                    targetPrice: targetPrice,
                    isClose: true,
                    bounds: bounds
                }),
                cfg.orderRouter,
                price
            );
        }
        if (preview.replayOrderId != 0) revert ReviewHelper__CloseReplayExists(preview.replayOrderId);
        if (preview.assessment.mode < 1 || preview.assessment.mode > 3) revert ReviewHelper__CloseInvalidMode();
    }

    function _reviewOpenWithSizeAndMargin(
        DeploymentConfig memory cfg,
        ContextState memory ctx,
        OrderInput memory input,
        uint256 sizeDelta,
        uint256 initialMarginDelta,
        uint256 targetPrice,
        uint256[] memory prices,
        bool fixedMargin
    ) private view returns (ReviewOutput memory output) {
        uint64 submitBy = ctx.blockTimestamp + 120;
        uint256 refPrice = ctx.lastMarkPrice == 0 ? DEFAULT_MARK_PRICE : ctx.lastMarkPrice;
        if (refPrice > ctx.capPrice) refPrice = ctx.capPrice;
        uint256 bounty = _exactOpenBounty(sizeDelta, refPrice, ctx.openBountyBps, ctx.minimumOpenBounty, ctx.maximumOpenBounty);
        ReviewExecutionBounds memory permissive = _permissiveBounds(submitBy, ctx.executionWindowSeconds, ctx.expectedConfigHash, bounty);

        uint256 reviewedMargin = initialMarginDelta;
        ReviewExecutionAssessment[] memory assessments =
            _assessOpenAtPrices(cfg, ctx, input, sizeDelta, reviewedMargin, targetPrice, prices, permissive, bounty);

        for (uint256 attempt; !fixedMargin && attempt < 4; attempt += 1) {
            uint256 additional = _deriveAdditionalMargin(
                uint256(input.selectedMaxLeverageBps), reviewedMargin, assessments, prices, ctx.capPrice
            );
            if (additional == 0) break;
            int256[] memory prevEquities = new int256[](assessments.length);
            for (uint256 i; i < assessments.length; i += 1) prevEquities[i] = assessments[i].postPositionEquityAssets;
            reviewedMargin += additional;
            assessments = _assessOpenAtPrices(cfg, ctx, input, sizeDelta, reviewedMargin, targetPrice, prices, permissive, bounty);
            bool anyImproved;
            for (uint256 i; i < assessments.length; i += 1) {
                if (assessments[i].postPositionEquityAssets > prevEquities[i]) {
                    anyImproved = true;
                    break;
                }
            }
            if (!anyImproved) break;
        }

        uint8 mode = assessments[0].mode;
        return _finalizeOpenReview(cfg, ctx, input, sizeDelta, reviewedMargin, targetPrice, prices, submitBy, bounty, mode);
    }

    function _finalizeOpenReview(
        DeploymentConfig memory cfg,
        ContextState memory ctx,
        OrderInput memory input,
        uint256 sizeDelta,
        uint256 reviewedMargin,
        uint256 targetPrice,
        uint256[] memory prices,
        uint64 submitBy,
        uint256 bounty,
        uint8 mode
    ) private view returns (ReviewOutput memory output) {
        ReviewExecutionBounds memory bounds =
            _relaxedBounds(submitBy, ctx.executionWindowSeconds, ctx.expectedConfigHash, bounty, mode);
        ReviewExecutionAssessment[] memory finalAssessments =
            _assessOpenAtPrices(cfg, ctx, input, sizeDelta, reviewedMargin, targetPrice, prices, bounds, bounty);

        output.reviewedBlockNumber = ctx.blockNumber;
        output.reviewedBlockTimestamp = ctx.blockTimestamp;
        output.executionWindowSeconds = ctx.executionWindowSeconds;
        output.expectedConfigHash = ctx.expectedConfigHash;
        output.lastMarkPrice = ctx.lastMarkPrice;
        output.capPrice = ctx.capPrice;
        output.currentPrice = ctx.currentPrice;
        output.targetPrice = targetPrice;
        output.freeBuyingPowerAssets = ctx.freeBuyingPowerAssets;
        output.protectionTriggerBountyAssets = ctx.protectionTriggerBountyAssets;
        output.reviewedSizeDelta = sizeDelta;
        output.reviewedMarginDelta = reviewedMargin;
        output.executionBountyAssets = bounty;
        output.executionMode = mode;
        output.bounds = bounds;
        output.finalAssessments = finalAssessments;
    }

    function _assessOpenCandidatePermissive(
        DeploymentConfig memory cfg,
        ContextState memory ctx,
        OrderInput memory input,
        uint256 sizeDelta,
        uint256 marginDelta,
        uint256 targetPrice,
        uint256[] memory prices,
        uint64 submitBy,
        uint256 refPrice,
        uint256 maxLeverageBps
    ) private view returns (uint256 bounty, uint8 mode, uint256 worstLeverageBps) {
        bounty = _exactOpenBounty(sizeDelta, refPrice, ctx.openBountyBps, ctx.minimumOpenBounty, ctx.maximumOpenBounty);
        ReviewExecutionBounds memory permissive =
            _permissiveBounds(submitBy, ctx.executionWindowSeconds, ctx.expectedConfigHash, bounty);
        IReviewPolicyEvaluator.PolicyOrder memory order = IReviewPolicyEvaluator.PolicyOrder({
            account: input.account,
            sizeDelta: sizeDelta,
            marginDelta: marginDelta,
            targetPrice: targetPrice,
            commitTime: ctx.blockTimestamp,
            commitBlock: ctx.blockNumber,
            orderId: 0,
            side: input.side,
            isClose: false
        });
        IReviewPolicyEvaluator evaluator = IReviewPolicyEvaluator(cfg.policyEvaluator);

        // Probe the most adverse (target) price first so failing candidates
        // short-circuit without spending gas on the other sample prices.
        uint256 lastIdx = prices.length - 1;
        ReviewExecutionAssessment memory lastAssessment = evaluator.assessOrder(
            cfg.cfdEngine, order, cfg.orderRouter, prices[lastIdx], ctx.poolDepthAssets, permissive, bounty
        );
        worstLeverageBps = lastAssessment.postLeverageBps;
        if (lastIdx == 0) {
            mode = lastAssessment.mode;
            return (bounty, mode, worstLeverageBps);
        }
        if (worstLeverageBps > maxLeverageBps) {
            return (bounty, 0, worstLeverageBps);
        }
        for (uint256 i; i < lastIdx; i += 1) {
            ReviewExecutionAssessment memory a = evaluator.assessOrder(
                cfg.cfdEngine, order, cfg.orderRouter, prices[i], ctx.poolDepthAssets, permissive, bounty
            );
            if (i == 0) mode = a.mode;
            if (a.postLeverageBps > worstLeverageBps) {
                worstLeverageBps = a.postLeverageBps;
                if (worstLeverageBps > maxLeverageBps) return (bounty, mode, worstLeverageBps);
            }
        }
    }

    function _reviewMaxSizeOpen(
        DeploymentConfig memory cfg,
        ContextState memory ctx,
        OrderInput memory input,
        uint256 marginBudget,
        uint256 refPrice,
        uint256 targetPrice,
        uint256[] memory prices
    ) private view returns (ReviewOutput memory output) {
        IPerpsMaxOpenLens.MaxOpenQuote memory quote = _quoteMaxOpenWithMargin(
            cfg.cfdEngineLens,
            ctx,
            input.account,
            input.side,
            marginBudget,
            refPrice,
            targetPrice,
            uint256(input.selectedMaxLeverageBps)
        );
        if (!quote.preview.valid) {
            revert ReviewHelper__MaxSizeInvalid(quote.preview.invalidReason != 0 ? quote.preview.invalidReason : quote.limitingReason);
        }
        if (quote.maxSizeDelta == 0) revert ReviewHelper__MaxSizeZero();

        uint64 submitBy = ctx.blockTimestamp + 120;
        uint256 maxLev = uint256(input.selectedMaxLeverageBps);

        (uint256 topBounty, uint8 topMode, uint256 topLeverage) = _assessOpenCandidatePermissive(
            cfg, ctx, input, quote.maxSizeDelta, marginBudget, targetPrice, prices, submitBy, refPrice, maxLev
        );
        if (topLeverage <= maxLev) {
            return _finalizeOpenReview(
                cfg, ctx, input, quote.maxSizeDelta, marginBudget, targetPrice, prices, submitBy, topBounty, topMode
            );
        }

        uint256 lower;
        uint256 upper = (quote.maxSizeDelta + SIZE_QUANTUM - 1) / SIZE_QUANTUM;
        bool hasBest;
        uint256 bestSize;
        uint256 bestBounty;
        uint8 bestMode;

        // Use the observed leverage ratio to jump near the true feasible boundary
        // before binary searching, avoiding ~8-10 wasted iterations near zero.
        if (upper > 2 && topLeverage > maxLev && topLeverage < type(uint256).max) {
            uint256 probe = FullPrecisionMath.mulDiv(upper, maxLev * 98, topLeverage * 100);
            if (probe > 0 && probe < upper) {
                uint256 probeSize = probe * SIZE_QUANTUM;
                (uint256 pBounty, uint8 pMode, uint256 pLeverage) = _assessOpenCandidatePermissive(
                    cfg, ctx, input, probeSize, marginBudget, targetPrice, prices, submitBy, refPrice, maxLev
                );
                if (pLeverage <= maxLev) {
                    lower = probe;
                    bestSize = probeSize;
                    bestBounty = pBounty;
                    bestMode = pMode;
                    hasBest = true;
                } else {
                    upper = probe;
                }
            }
        }

        for (uint256 attempt; lower + 1 < upper; attempt += 1) {
            if (attempt >= 64) revert ReviewHelper__SearchLimitExceeded();
            uint256 midpoint = (lower + upper) / 2;
            uint256 candidateSize = midpoint * SIZE_QUANTUM;
            (uint256 candBounty, uint8 candMode, uint256 candLeverage) = _assessOpenCandidatePermissive(
                cfg, ctx, input, candidateSize, marginBudget, targetPrice, prices, submitBy, refPrice, maxLev
            );
            if (candLeverage <= maxLev) {
                lower = midpoint;
                bestSize = candidateSize;
                bestBounty = candBounty;
                bestMode = candMode;
                hasBest = true;
            } else {
                upper = midpoint;
            }
        }
        if (!hasBest) revert ReviewHelper__MaxSizeZero();
        return _finalizeOpenReview(
            cfg, ctx, input, bestSize, marginBudget, targetPrice, prices, submitBy, bestBounty, bestMode
        );
    }

    function _assessOpenAtPrices(
        DeploymentConfig memory cfg,
        ContextState memory ctx,
        OrderInput memory input,
        uint256 sizeDelta,
        uint256 marginDelta,
        uint256 targetPrice,
        uint256[] memory prices,
        ReviewExecutionBounds memory bounds,
        uint256 bounty
    ) private view returns (ReviewExecutionAssessment[] memory assessments) {
        assessments = new ReviewExecutionAssessment[](prices.length);
        IReviewPolicyEvaluator.PolicyOrder memory order = IReviewPolicyEvaluator.PolicyOrder({
            account: input.account,
            sizeDelta: sizeDelta,
            marginDelta: marginDelta,
            targetPrice: targetPrice,
            commitTime: ctx.blockTimestamp,
            commitBlock: ctx.blockNumber,
            orderId: 0,
            side: input.side,
            isClose: false
        });
        IReviewPolicyEvaluator evaluator = IReviewPolicyEvaluator(cfg.policyEvaluator);
        for (uint256 i; i < prices.length; i += 1) {
            assessments[i] = evaluator.assessOrder(
                cfg.cfdEngine, order, cfg.orderRouter, prices[i], ctx.poolDepthAssets, bounds, bounty
            );
        }
    }

    function _applyCommitToleranceBandMargin(
        DeploymentConfig memory cfg,
        ContextState memory ctx,
        OrderInput memory input,
        uint256 marginBudget,
        uint256 refPrice,
        uint256[] memory prices,
        uint256 maxMargin
    ) private view returns (uint256) {
        (uint256 clampedCommit, uint256 lowPrice, uint256 highPrice) = PerpsStandaloneOpenFunding.commitToleranceBounds(
            refPrice, ctx.capPrice, ctx.minOpenSlippageToleranceBps
        );
        uint256[3] memory extraPrices;
        uint256 extraCount;
        if (!_containsClampedPrice(prices, ctx.capPrice, highPrice)) {
            extraPrices[extraCount++] = highPrice;
        }
        if (clampedCommit != highPrice && !_containsClampedPrice(prices, ctx.capPrice, clampedCommit)) {
            extraPrices[extraCount++] = clampedCommit;
        }
        if (
            lowPrice != highPrice && lowPrice != clampedCommit
                && !_containsClampedPrice(prices, ctx.capPrice, lowPrice)
        ) {
            extraPrices[extraCount++] = lowPrice;
        }
        for (uint256 i; i < extraCount; i += 1) {
            // OrderRecoverySidecar validates the commit tolerance band with the web
            // relaxed maxPostLeverageBps (uint32.max), not the user's leverage slider.
            IPerpsMaxOpenLens.OpenPreview memory preview = _quoteOpenMargin(
                cfg.cfdEngineLens,
                input.account,
                input.side,
                input.sizeDelta,
                marginBudget,
                extraPrices[i],
                PerpsStandaloneOpenFunding.UINT32_MAX,
                ctx.standalonePolicy
            );
            if (!preview.valid) revert ReviewHelper__OpenPreviewInvalid(preview.invalidReason);
            if (
                !_fitsOpenMargin(
                    preview, preview.executionPrice, PerpsStandaloneOpenFunding.UINT32_MAX, 0, ctx.standalonePolicy
                )
            ) {
                revert ReviewHelper__OpenPreviewInvalid(PerpsStandaloneOpenFunding.INSUFFICIENT_INITIAL_MARGIN);
            }
            if (preview.marginDeltaAssets > maxMargin) maxMargin = preview.marginDeltaAssets;
        }
        return maxMargin;
    }

    function _containsClampedPrice(uint256[] memory prices, uint256 capPrice, uint256 candidate)
        private
        pure
        returns (bool)
    {
        for (uint256 i; i < prices.length; i += 1) {
            uint256 clamped = prices[i] < capPrice ? prices[i] : capPrice;
            if (clamped == candidate) return true;
        }
        return false;
    }

    function _quoteMaxOpenWithMargin(
        address lensAddress,
        ContextState memory ctx,
        address account,
        uint8 side,
        uint256 marginDelta,
        uint256 refPrice,
        uint256 targetPrice,
        uint256 maxLeverageBps
    ) private view returns (IPerpsMaxOpenLens.MaxOpenQuote memory quote) {
        IPerpsMaxOpenLens lens = IPerpsMaxOpenLens(lensAddress);
        quote = lens.quoteMaxOpen(account, side, marginDelta, ctx.currentPrice);
        if (quote.maxSizeDelta == 0 || !quote.preview.valid) return quote;

        uint256 price = ctx.currentPrice < ctx.capPrice ? ctx.currentPrice : ctx.capPrice;
        (uint256[4] memory extraPrices, uint256 extraCount) =
            _maxOpenStandalonePrices(price, refPrice, targetPrice, ctx.capPrice, ctx.minOpenSlippageToleranceBps);

        (bool initialTooSmall, bool initialWithinLev, bool initialWithinBand, uint8 initialBandFailureReason) =
            _evaluateMaxOpenCandidate(
                lens,
                account,
                side,
                quote.maxSizeDelta,
                marginDelta,
                price,
                maxLeverageBps,
                ctx.standalonePolicy,
                extraPrices,
                extraCount,
                quote.preview
            );
        if (!initialTooSmall && initialWithinLev && initialWithinBand) return quote;

        uint256 lower;
        uint256 upper = quote.maxSizeDelta / SIZE_QUANTUM;
        if (quote.maxSizeDelta % SIZE_QUANTUM != 0) upper += 1;
        uint256 bestSize;
        bool anyBandValid = !initialTooSmall && initialWithinBand;
        uint8 lastBandFailureReason = !initialTooSmall && !initialWithinBand ? initialBandFailureReason : 0;
        for (uint256 attempt; lower + 1 < upper; attempt += 1) {
            if (attempt >= 64) revert ReviewHelper__SearchLimitExceeded();
            uint256 midpoint = (lower + upper) / 2;
            uint256 sizeDelta = midpoint * SIZE_QUANTUM;
            IPerpsMaxOpenLens.OpenPreview memory preview =
                lens.previewOpen(account, side, sizeDelta, marginDelta, ctx.currentPrice);
            if (!preview.valid && preview.invalidReason == PerpsStandaloneOpenFunding.POSITION_TOO_SMALL) {
                lower = midpoint;
                continue;
            }
            (bool tooSmall, bool withinLev, bool withinBand, uint8 bandFailureReason) = _evaluateMaxOpenCandidate(
                lens,
                account,
                side,
                sizeDelta,
                marginDelta,
                price,
                maxLeverageBps,
                ctx.standalonePolicy,
                extraPrices,
                extraCount,
                preview
            );
            if (tooSmall) {
                lower = midpoint;
                continue;
            }
            if (withinBand) {
                anyBandValid = true;
            } else {
                lastBandFailureReason = bandFailureReason;
            }
            if (withinLev && withinBand) {
                lower = midpoint;
                bestSize = sizeDelta;
                quote.preview = preview;
            } else {
                upper = midpoint;
            }
        }
        quote.maxSizeDelta = bestSize;
        if (bestSize == 0 && !anyBandValid) {
            uint8 failureReason = lastBandFailureReason != 0
                ? lastBandFailureReason
                : PerpsStandaloneOpenFunding.INSUFFICIENT_INITIAL_MARGIN;
            quote.preview.valid = false;
            quote.preview.invalidReason = failureReason;
            quote.limitingReason = failureReason;
        }
    }

    function _maxOpenStandalonePrices(
        uint256 currentClamped,
        uint256 refPrice,
        uint256 targetPrice,
        uint256 capPrice,
        uint256 toleranceBps
    ) private pure returns (uint256[4] memory extraPrices, uint256 extraCount) {
        (uint256 clampedCommit, uint256 lowPrice, uint256 highPrice) =
            PerpsStandaloneOpenFunding.commitToleranceBounds(refPrice, capPrice, toleranceBps);
        uint256 clampedTarget = targetPrice == 0 ? 0 : (targetPrice < capPrice ? targetPrice : capPrice);
        uint256[4] memory candidates = [highPrice, clampedTarget, clampedCommit, lowPrice];
        for (uint256 i; i < 4; i += 1) {
            uint256 p = candidates[i];
            if (p == 0 || p == currentClamped) continue;
            bool seen;
            for (uint256 j; j < extraCount; j += 1) {
                if (extraPrices[j] == p) {
                    seen = true;
                    break;
                }
            }
            if (!seen) extraPrices[extraCount++] = p;
        }
    }

    function _evaluateMaxOpenCandidate(
        IPerpsMaxOpenLens lens,
        address account,
        uint8 side,
        uint256 sizeDelta,
        uint256 marginDelta,
        uint256 price,
        uint256 maxLeverageBps,
        PerpsStandaloneOpenFunding.Policy memory policy,
        uint256[4] memory extraPrices,
        uint256 extraCount,
        IPerpsMaxOpenLens.OpenPreview memory preview
    ) private view returns (bool tooSmall, bool withinLev, bool withinBand, uint8 bandFailureReason) {
        withinLev = _withinMaxOpenLeverage(preview, price, maxLeverageBps);
        withinBand = PerpsStandaloneOpenFunding.isFunded(
            preview.notionalAssets, preview.executionFeeAssets, preview.vpiAssets, marginDelta, policy
        );
        if (!withinBand) {
            return (false, withinLev, false, PerpsStandaloneOpenFunding.INSUFFICIENT_INITIAL_MARGIN);
        }

        for (uint256 i; i < extraCount; i += 1) {
            IPerpsMaxOpenLens.OpenPreview memory bandPreview =
                lens.previewOpen(account, side, sizeDelta, marginDelta, extraPrices[i]);
            if (!bandPreview.valid) {
                if (bandPreview.invalidReason == PerpsStandaloneOpenFunding.POSITION_TOO_SMALL) {
                    return (true, withinLev, false, 0);
                }
                if (PerpsStandaloneOpenFunding.isOpenMarginFailure(bandPreview.invalidReason)) {
                    return (false, withinLev, false, PerpsStandaloneOpenFunding.INSUFFICIENT_INITIAL_MARGIN);
                }
                if (PerpsStandaloneOpenFunding.isOpenSizeCapacityFailure(bandPreview.invalidReason)) {
                    return (false, withinLev, false, bandPreview.invalidReason);
                }
                revert ReviewHelper__OpenPreviewInvalid(bandPreview.invalidReason);
            }
            if (
                bandPreview.postEquityAssets <= 0
                    || !PerpsStandaloneOpenFunding.isFunded(
                        bandPreview.notionalAssets,
                        bandPreview.executionFeeAssets,
                        bandPreview.vpiAssets,
                        marginDelta,
                        policy
                    )
            ) {
                return (false, withinLev, false, PerpsStandaloneOpenFunding.INSUFFICIENT_INITIAL_MARGIN);
            }
        }
        return (false, withinLev, true, 0);
    }

    function _quoteOpenMargin(
        address lensAddress,
        address account,
        uint8 side,
        uint256 sizeDelta,
        uint256 marginBudget,
        uint256 oraclePrice,
        uint256 maxLeverageBps,
        PerpsStandaloneOpenFunding.Policy memory policy
    ) private view returns (IPerpsMaxOpenLens.OpenPreview memory best) {
        IPerpsMaxOpenLens lens = IPerpsMaxOpenLens(lensAddress);
        uint256 upper = marginBudget;
        best = lens.previewOpen(account, side, sizeDelta, upper, oraclePrice);
        if (!best.valid) return best;
        (bool fitsFloor, uint256 requiredFloor) = PerpsStandaloneOpenFunding.tryMinimumMarginAssets(
            best.notionalAssets, best.executionFeeAssets, best.vpiAssets, policy
        );
        if (!fitsFloor || upper < requiredFloor) {
            best.valid = false;
            best.invalidReason = PerpsStandaloneOpenFunding.INSUFFICIENT_INITIAL_MARGIN;
            return best;
        }
        uint256 price = best.executionPrice;
        if (!_fitsOpenMargin(best, price, maxLeverageBps, requiredFloor, policy)) return best;

        bool hasLower = requiredFloor > 0;
        uint256 lower = requiredFloor > 0 ? requiredFloor - 1 : 0;
        for (uint256 attempt; attempt < 64; attempt += 1) {
            if (!hasLower) {
                if (upper == 0) break;
            } else if (upper <= lower || upper - lower <= 1) {
                break;
            }
            uint256 notional = FullPrecisionMath.mulDiv(best.postSize, price, SIZE_TO_ASSETS_SCALE);
            uint256 requiredEquity = FullPrecisionMath.mulDiv(notional, 10_000, maxLeverageBps);
            if (mulmod(notional, 10_000, maxLeverageBps) != 0) requiredEquity += 1;
            uint256 surplus = uint256(best.postEquityAssets) - requiredEquity;
            if (surplus == 0) break;
            uint256 projected = upper > surplus ? upper - surplus : 0;
            if (projected < requiredFloor) projected = requiredFloor;
            uint256 candidate;
            if ((!hasLower || projected > lower) && projected < upper) {
                candidate = projected;
            } else if (!hasLower) {
                candidate = (upper - 1) / 2;
            } else {
                candidate = lower + (upper - lower) / 2;
            }
            IPerpsMaxOpenLens.OpenPreview memory preview =
                lens.previewOpen(account, side, sizeDelta, candidate, oraclePrice);
            if (_fitsOpenMargin(preview, price, maxLeverageBps, requiredFloor, policy)) {
                upper = candidate;
                best = preview;
            } else {
                if (!preview.valid && !PerpsStandaloneOpenFunding.isOpenMarginFailure(preview.invalidReason)) {
                    return preview;
                }
                hasLower = true;
                lower = candidate;
            }
        }
    }

    function _deriveAdditionalMargin(
        uint256 leverageBps,
        uint256 marginDelta,
        ReviewExecutionAssessment[] memory assessments,
        uint256[] memory prices,
        uint256 capPrice
    ) private pure returns (uint256 maxAdditional) {
        for (uint256 i; i < assessments.length; i += 1) {
            ReviewExecutionAssessment memory a = assessments[i];
            uint256 price = prices[i] > capPrice ? capPrice : prices[i];
            uint256 notional = FullPrecisionMath.mulDiv(a.postPositionSize, price, SIZE_TO_ASSETS_SCALE);
            uint256 requiredEquity = FullPrecisionMath.mulDiv(notional, 10_000, leverageBps);
            if (mulmod(notional, 10_000, leverageBps) != 0) requiredEquity += 1;
            if (a.postPositionEquityAssets >= int256(requiredEquity)) continue;
            uint256 deficit = uint256(int256(requiredEquity) - a.postPositionEquityAssets);
            uint256 positiveTradeCost = a.actionChargeCollectedAssets > a.carryAssets
                ? a.actionChargeCollectedAssets - a.carryAssets
                : 0;
            uint256 absorbed = positiveTradeCost > marginDelta ? positiveTradeCost - marginDelta : 0;
            uint256 needed = deficit + absorbed;
            if (needed > maxAdditional) maxAdditional = needed;
        }
    }

    function _withinMaxOpenLeverage(IPerpsMaxOpenLens.OpenPreview memory preview, uint256 price, uint256 maxLeverageBps)
        private
        pure
        returns (bool)
    {
        if (!preview.valid) revert ReviewHelper__OpenPreviewInvalid(preview.invalidReason);
        if (preview.postEquityAssets <= 0) revert ReviewHelper__NoPositiveEquity();
        uint256 notional = FullPrecisionMath.mulDiv(preview.postSize, price, SIZE_TO_ASSETS_SCALE);
        return FullPrecisionMath.productLessThanOrEqual(
            notional, 10_000, uint256(preview.postEquityAssets), maxLeverageBps
        );
    }

    function _fitsOpenMargin(
        IPerpsMaxOpenLens.OpenPreview memory preview,
        uint256 price,
        uint256 maxLeverageBps,
        uint256 requiredFloor,
        PerpsStandaloneOpenFunding.Policy memory policy
    ) private pure returns (bool) {
        if (!preview.valid || preview.postEquityAssets <= 0 || preview.marginDeltaAssets < requiredFloor) return false;
        if (
            !PerpsStandaloneOpenFunding.isFunded(
                preview.notionalAssets, preview.executionFeeAssets, preview.vpiAssets, preview.marginDeltaAssets, policy
            )
        ) {
            return false;
        }
        uint256 notional = FullPrecisionMath.mulDiv(preview.postSize, price, SIZE_TO_ASSETS_SCALE);
        return FullPrecisionMath.productLessThanOrEqual(
            notional, 10_000, uint256(preview.postEquityAssets), maxLeverageBps
        );
    }

    function _worstLeverageBps(ReviewExecutionAssessment[] memory assessments) private pure returns (uint256 worst) {
        for (uint256 i; i < assessments.length; i += 1) {
            if (assessments[i].postLeverageBps > worst) worst = assessments[i].postLeverageBps;
        }
    }

    function _exactOpenBounty(
        uint256 sizeDelta,
        uint256 refPrice,
        uint256 bps,
        uint256 minBounty,
        uint256 maxBounty
    ) private pure returns (uint256) {
        uint256 notional = FullPrecisionMath.mulDiv(sizeDelta, refPrice, SIZE_TO_ASSETS_SCALE);
        uint256 proportional = FullPrecisionMath.mulDiv(notional, bps, 10_000);
        if (proportional < minBounty) return minBounty;
        return proportional > maxBounty ? maxBounty : proportional;
    }

    function _reviewedBountyMaximum(uint256 quote) private pure returns (uint256) {
        if (quote == 0) return 0;
        uint256 pct = (quote + 99) / 100;
        return quote + (pct > 10 ? pct : 10);
    }

    function _targetPrice(uint256 oraclePrice, uint256 slippageBps, bool unlimitedSlippage, bool up)
        private
        pure
        returns (uint256)
    {
        if (unlimitedSlippage) return 0;
        if (up) return (oraclePrice * (10_000 + slippageBps) + 9_999) / 10_000;
        if (slippageBps >= 10_000) return 0;
        return (oraclePrice * (10_000 - slippageBps)) / 10_000;
    }

    function _assessmentPrices(uint256 currentPrice, uint256 targetPrice) private pure returns (uint256[] memory) {
        uint256 midpoint = currentPrice < targetPrice
            ? currentPrice + (targetPrice - currentPrice) / 2
            : targetPrice + (currentPrice - targetPrice) / 2;
        uint256 count = 1;
        bool includeMid = midpoint != currentPrice;
        if (includeMid) count += 1;
        bool includeTarget = targetPrice != currentPrice && targetPrice != midpoint;
        if (includeTarget) count += 1;
        uint256[] memory prices = new uint256[](count);
        uint256 idx;
        prices[idx++] = currentPrice;
        if (includeMid) prices[idx++] = midpoint;
        if (includeTarget) prices[idx++] = targetPrice;
        return prices;
    }

    function _permissiveBounds(uint64 submitBy, uint32 windowSeconds, bytes32 configHash, uint256 bounty)
        private
        pure
        returns (ReviewExecutionBounds memory)
    {
        return ReviewExecutionBounds({
            submitBy: submitBy,
            executionWindowSeconds: windowSeconds,
            allowedExecutionModes: EXEC_MODE_ALL,
            expectedConfigHash: configHash,
            maxExecutionBountyAssets: bounty,
            maxExecutionNotionalAssets: type(uint256).max,
            maxGrossAccountDebitAssets: type(uint256).max,
            maxActionChargeAssets: type(uint256).max,
            maxExplicitFeesAssets: type(uint256).max,
            maxPostPositionSize: type(uint256).max,
            minPostSettlementBalanceAssets: 0,
            minPostPositionEquityAssets: 0,
            maxPostLeverageBps: type(uint32).max
        });
    }

    function _relaxedBounds(uint64 submitBy, uint32 windowSeconds, bytes32 configHash, uint256 bounty, uint8 mode)
        private
        pure
        returns (ReviewExecutionBounds memory)
    {
        if (mode < 1 || mode > 3) revert ReviewHelper__InvalidExecutionMode();
        return ReviewExecutionBounds({
            submitBy: submitBy,
            executionWindowSeconds: windowSeconds,
            allowedExecutionModes: uint8(1 << (mode - 1)),
            expectedConfigHash: configHash,
            maxExecutionBountyAssets: _reviewedBountyMaximum(bounty),
            maxExecutionNotionalAssets: type(uint256).max,
            maxGrossAccountDebitAssets: type(uint256).max,
            maxActionChargeAssets: type(uint256).max,
            maxExplicitFeesAssets: type(uint256).max,
            maxPostPositionSize: type(uint256).max,
            minPostSettlementBalanceAssets: 0,
            minPostPositionEquityAssets: 0,
            maxPostLeverageBps: type(uint32).max
        });
    }

    function _requireSame(uint8 code, address expected, address actual) private pure {
        if (expected != actual) revert ReviewHelper__BindingMismatch(code, expected, actual);
    }

    function _codeHash(address target) private view returns (bytes32 hash) {
        uint256 size;
        assembly ("memory-safe") {
            size := extcodesize(target)
            hash := extcodehash(target)
        }
        if (size == 0) return bytes32(0);
    }
}

/// @notice Constructor-return deployless helper executed directly inside eth_call.
///         Returns abi.encode(ReviewOutput) from the constructor without depositing
///         runtime bytecode, avoiding ~3.2M CODEDEPOSIT gas per eth_call.
contract PerpsOrderReviewHelper is PerpsOrderReviewHelperCore {
    constructor(DeploymentConfig memory cfg, OrderInput memory input) {
        ReviewOutput memory output = _reviewOrder(cfg, input);
        bytes memory encoded = abi.encode(output);
        assembly ("memory-safe") {
            return(add(encoded, 32), mload(encoded))
        }
    }
}

/// @notice Callable wrapper used by Foundry unit tests and typed output ABI extraction.
contract PerpsOrderReviewHelperCallable is PerpsOrderReviewHelperCore {
    function reviewOrder(DeploymentConfig memory cfg, OrderInput memory input)
        external
        view
        returns (ReviewOutput memory)
    {
        return _reviewOrder(cfg, input);
    }
}
