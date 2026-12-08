// SPDX-License-Identifier: AGPL-3.0-only
pragma solidity 0.8.39;

import {FullPrecisionMath} from "./FullPrecisionMath.sol";
import {PerpsStandaloneOpenFunding} from "./PerpsStandaloneOpenFunding.sol";

/// @dev Mirrors the canonical v2.1.0 lens ABI. The artifact generator checks
///      both tuple layouts against the generated consumer ABI before compiling.
interface IPerpsMaxOpenLens {
    struct OpenPreview {
        bool valid;
        uint8 invalidReason;
        uint8 failureCategory;
        uint256 executionPrice;
        uint256 sizeDelta;
        uint256 notionalAssets;
        uint256 marginDeltaAssets;
        int256 vpiAssets;
        uint256 executionFeeAssets;
        int256 tradeCostAssets;
        uint256 poolRebatePayoutAssets;
        uint256 pendingCarryAssets;
        uint256 initialMarginRequirementAssets;
        uint256 maintenanceMarginAssets;
        uint256 postSize;
        uint256 postMarginAssets;
        uint256 postEntryPrice;
        int256 postVpiAccrued;
        int256 postUnrealizedPnlAssets;
        int256 postEquityAssets;
        uint256 postHealthBps;
        bool postLiquidatable;
        bool hasLiquidationPrice;
        uint256 liquidationPrice;
    }

    struct MaxOpenQuote {
        uint256 maxSizeDelta;
        OpenPreview preview;
        uint8 limitingReason;
        int256 postEligibleEquityAssets;
    }

    function quoteMaxOpen(address account, uint8 side, uint256 marginDelta, uint256 oraclePrice)
        external
        view
        returns (MaxOpenQuote memory quote);

    function previewOpen(address account, uint8 side, uint256 sizeDelta, uint256 marginDelta, uint256 oraclePrice)
        external
        view
        returns (OpenPreview memory preview);
}

interface IPerpsMaxOpenEngine {
    function CAP_PRICE() external view returns (uint256);
    function lastMarkPrice() external view returns (uint256);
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

interface IPerpsMaxOpenRouter {
    function maxOpenOrderExecutionBountyAssets() external view returns (uint256);
}

/// @notice A deployless read helper that applies selected leverage, Core v2.1.0
///         standalone open-order funding (OpenOrderFundingLib), and commit
///         tolerance-band checks using the deployed canonical planner. It never
///         signs or submits a transaction.
/// @dev All constituent reads share the same eth_call state. A preview below
///      the minimum position size raises the search floor. Other intermediate
///      planner failures still revert because validity may have disconnected
///      ranges. Router admission, oracle freshness, adverse-price review and
///      submission checks remain with the existing frontend preparation flow.
contract PerpsMaxOpenQuoter {
    uint256 internal constant SIZE_QUANTUM = 100e18;
    uint256 internal constant SIZE_TO_ASSETS_SCALE = 1e20;

    struct QuoteContext {
        IPerpsMaxOpenLens lens;
        address account;
        uint8 side;
        uint256 marginDelta;
        uint256 price;
        uint256 commitPrice;
        uint256 lowPrice;
        uint256 highPrice;
        uint256 maxLeverageBps;
        PerpsStandaloneOpenFunding.Policy policy;
    }

    struct OpenMarginQuery {
        IPerpsMaxOpenLens lens;
        address account;
        uint8 side;
        uint256 sizeDelta;
        uint256 marginBudget;
        uint256 oraclePrice;
        uint256 maxLeverageBps;
        PerpsStandaloneOpenFunding.Policy policy;
    }

    error PerpsMaxOpenQuoter__InvalidMaxLeverage();
    error PerpsMaxOpenQuoter__InvalidOpenMarginInput();
    error PerpsMaxOpenQuoter__InvalidPreview(uint8 reason);
    error PerpsMaxOpenQuoter__NoPositiveEquity();
    error PerpsMaxOpenQuoter__SearchLimitExceeded();

    /// @notice Finds a funded margin for an exact opening size within selected
    ///         leverage and Core v2.1.0 standalone open-order funding in one
    ///         atomic eth_call, preserving canonical planner diagnostics on
    ///         unfundable or non-collateral rejections.
    function quoteOpenMargin(
        address lensAddress,
        address engineAddress,
        address account,
        uint8 side,
        uint256 sizeDelta,
        uint256 marginBudget,
        uint256 oraclePrice,
        uint256 maxLeverageBps,
        bool includeCommitToleranceBand
    ) external view returns (IPerpsMaxOpenLens.OpenPreview memory best) {
        if (maxLeverageBps == 0) revert PerpsMaxOpenQuoter__InvalidMaxLeverage();
        if (sizeDelta == 0 || oraclePrice == 0 || side > 1) revert PerpsMaxOpenQuoter__InvalidOpenMarginInput();

        IPerpsMaxOpenEngine engineContract = IPerpsMaxOpenEngine(engineAddress);
        OpenMarginQuery memory q = OpenMarginQuery({
            lens: IPerpsMaxOpenLens(lensAddress),
            account: account,
            side: side,
            sizeDelta: sizeDelta,
            marginBudget: marginBudget,
            oraclePrice: oraclePrice,
            maxLeverageBps: maxLeverageBps,
            policy: _readPolicy(engineContract)
        });

        best = q.lens.previewOpen(q.account, q.side, q.sizeDelta, q.marginBudget, q.oraclePrice);
        if (!best.valid) return best;
        (bool fitsFloor, uint256 minimumMarginFloor) = PerpsStandaloneOpenFunding.tryMinimumMarginAssets(
            best.notionalAssets, best.executionFeeAssets, best.vpiAssets, q.policy
        );
        if (!fitsFloor || q.marginBudget < minimumMarginFloor) {
            best.valid = false;
            best.invalidReason = PerpsStandaloneOpenFunding.INSUFFICIENT_INITIAL_MARGIN;
            return best;
        }

        if (includeCommitToleranceBand) {
            (bool bandOk, uint8 bandReason, uint256 bandFloor) =
                _commitToleranceMarginFloor(q, engineContract, best.executionPrice, minimumMarginFloor);
            if (!bandOk) {
                best.valid = false;
                best.invalidReason = bandReason;
                return best;
            }
            minimumMarginFloor = bandFloor;
        }

        return _quoteOpenMarginAtPrice(q, q.oraclePrice, q.maxLeverageBps, minimumMarginFloor, true, best);
    }

    function _commitToleranceMarginFloor(
        OpenMarginQuery memory q,
        IPerpsMaxOpenEngine engineContract,
        uint256 executionPrice,
        uint256 minimumMarginFloor
    ) private view returns (bool ok, uint8 invalidReason, uint256 floor) {
        floor = minimumMarginFloor;
        uint256 capPrice = engineContract.CAP_PRICE();
        uint256 lastMark = engineContract.lastMarkPrice();
        uint256 commitPrice = lastMark == 0 ? q.oraclePrice : lastMark;
        (uint256 clampedCommit, uint256 lowPrice, uint256 highPrice) = PerpsStandaloneOpenFunding.commitToleranceBounds(
            commitPrice, capPrice, engineContract.minOpenSlippageToleranceBps()
        );
        uint256[3] memory extraPrices;
        uint256 extraCount;
        if (highPrice != q.oraclePrice && highPrice != executionPrice) {
            extraPrices[extraCount++] = highPrice;
        }
        if (clampedCommit != q.oraclePrice && clampedCommit != executionPrice && clampedCommit != highPrice) {
            extraPrices[extraCount++] = clampedCommit;
        }
        if (
            lowPrice != q.oraclePrice && lowPrice != executionPrice && lowPrice != highPrice
                && lowPrice != clampedCommit
        ) {
            extraPrices[extraCount++] = lowPrice;
        }
        IPerpsMaxOpenLens.OpenPreview memory emptyPreview;
        for (uint256 i; i < extraCount; i += 1) {
            IPerpsMaxOpenLens.OpenPreview memory bandPreview = _quoteOpenMarginAtPrice(
                q, extraPrices[i], PerpsStandaloneOpenFunding.UINT32_MAX, 0, false, emptyPreview
            );
            if (!bandPreview.valid) return (false, bandPreview.invalidReason, 0);
            if (
                !_fitsOpenMargin(
                    bandPreview, bandPreview.executionPrice, PerpsStandaloneOpenFunding.UINT32_MAX, 0, q.policy
                )
            ) {
                return (false, PerpsStandaloneOpenFunding.INSUFFICIENT_INITIAL_MARGIN, 0);
            }
            if (bandPreview.marginDeltaAssets > floor) floor = bandPreview.marginDeltaAssets;
        }
        return (true, 0, floor);
    }

    function _quoteOpenMarginAtPrice(
        OpenMarginQuery memory q,
        uint256 oraclePrice,
        uint256 maxLeverageBps,
        uint256 minimumMarginFloor,
        bool hasInitialBest,
        IPerpsMaxOpenLens.OpenPreview memory initialBest
    ) private view returns (IPerpsMaxOpenLens.OpenPreview memory best) {
        uint256 upper = q.marginBudget;
        best = hasInitialBest ? initialBest : q.lens.previewOpen(q.account, q.side, q.sizeDelta, upper, oraclePrice);
        if (!best.valid) return best;
        (bool fitsStandalone, uint256 standaloneMin) = PerpsStandaloneOpenFunding.tryMinimumMarginAssets(
            best.notionalAssets, best.executionFeeAssets, best.vpiAssets, q.policy
        );
        uint256 requiredFloor = minimumMarginFloor > standaloneMin ? minimumMarginFloor : standaloneMin;
        if (!fitsStandalone || upper < requiredFloor) {
            best.valid = false;
            best.invalidReason = PerpsStandaloneOpenFunding.INSUFFICIENT_INITIAL_MARGIN;
            return best;
        }
        uint256 price = best.executionPrice;
        if (!_fitsOpenMargin(best, price, maxLeverageBps, requiredFloor, q.policy)) return best;

        bool hasLower = requiredFloor > 0;
        uint256 lower = requiredFloor > 0 ? requiredFloor - 1 : 0;
        for (uint256 attempt; attempt < 64; attempt += 1) {
            if (!hasLower) {
                if (upper == 0) break;
            } else {
                if (upper <= lower || upper - lower <= 1) break;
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
                q.lens.previewOpen(q.account, q.side, q.sizeDelta, candidate, oraclePrice);
            if (_fitsOpenMargin(preview, price, maxLeverageBps, requiredFloor, q.policy)) {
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

    /// @notice Reserves open and protection rewards, then quotes an additional
    ///         position size using all remaining available margin.
    /// @dev Bounty and immutable cap are read inside this call, so even an
    ///      uncached frontend quote uses a single RPC with consistent state.
    function quoteAvailable(
        address lens,
        address engine,
        address router,
        address account,
        uint8 side,
        uint256 availableAssets,
        uint256 protectionRewardsAssets,
        uint256 oraclePrice,
        uint256 maxLeverageBps
    ) external view returns (uint256 marginDelta, IPerpsMaxOpenLens.MaxOpenQuote memory quote) {
        if (maxLeverageBps == 0) revert PerpsMaxOpenQuoter__InvalidMaxLeverage();
        uint256 bounty = IPerpsMaxOpenRouter(router).maxOpenOrderExecutionBountyAssets();
        // Saturating subtraction also preserves the bigint behavior when the
        // sum of both reward reservations would overflow a uint256.
        if (bounty >= availableAssets || protectionRewardsAssets >= availableAssets - bounty) return (0, quote);
        marginDelta = availableAssets - bounty - protectionRewardsAssets;
        quote = _quote(lens, engine, account, side, marginDelta, oraclePrice, maxLeverageBps);
    }

    /// @notice Quotes with a margin budget already determined by order review.
    /// @dev Keeps review-specific reward reservations and funding checks intact.
    function quoteWithMargin(
        address lens,
        address engine,
        address account,
        uint8 side,
        uint256 marginDelta,
        uint256 oraclePrice,
        uint256 maxLeverageBps
    ) external view returns (IPerpsMaxOpenLens.MaxOpenQuote memory quote) {
        if (maxLeverageBps == 0) revert PerpsMaxOpenQuoter__InvalidMaxLeverage();
        return _quote(lens, engine, account, side, marginDelta, oraclePrice, maxLeverageBps);
    }

    function _quote(
        address lensAddress,
        address engine,
        address account,
        uint8 side,
        uint256 marginDelta,
        uint256 oraclePrice,
        uint256 maxLeverageBps
    ) private view returns (IPerpsMaxOpenLens.MaxOpenQuote memory quote) {
        IPerpsMaxOpenLens lens = IPerpsMaxOpenLens(lensAddress);
        quote = lens.quoteMaxOpen(account, side, marginDelta, oraclePrice);
        if (quote.maxSizeDelta == 0 || !quote.preview.valid) return quote;

        QuoteContext memory ctx = _buildContext(lens, engine, account, side, marginDelta, oraclePrice, maxLeverageBps);
        (bool initialTooSmall, bool initialWithinLeverage, bool initialWithinBand, uint8 initialBandFailureReason) =
            _evaluateCandidate(ctx, quote.maxSizeDelta, quote.preview);
        if (!initialTooSmall && initialWithinLeverage && initialWithinBand) return quote;

        uint256 lower;
        uint256 upper = quote.maxSizeDelta / SIZE_QUANTUM;
        if (quote.maxSizeDelta % SIZE_QUANTUM != 0) upper += 1;
        uint256 bestSize;
        bool anyBandValid = !initialTooSmall && initialWithinBand;
        uint8 lastBandFailureReason = !initialTooSmall && !initialWithinBand ? initialBandFailureReason : 0;
        for (uint256 attempt; lower + 1 < upper; attempt += 1) {
            if (attempt >= 64) revert PerpsMaxOpenQuoter__SearchLimitExceeded();
            uint256 midpoint = (lower + upper) / 2;
            uint256 sizeDelta = midpoint * SIZE_QUANTUM;
            IPerpsMaxOpenLens.OpenPreview memory preview =
                lens.previewOpen(account, side, sizeDelta, marginDelta, oraclePrice);
            if (!preview.valid && preview.invalidReason == PerpsStandaloneOpenFunding.POSITION_TOO_SMALL) {
                // Post-trade notional increases with size for this side and price.
                // This candidate bounds the search without becoming a quote.
                lower = midpoint;
                continue;
            }
            (bool tooSmall, bool withinLeverage, bool withinBand, uint8 bandFailureReason) =
                _evaluateCandidate(ctx, sizeDelta, preview);
            if (tooSmall) {
                lower = midpoint;
                continue;
            }
            if (withinBand) {
                anyBandValid = true;
            } else {
                lastBandFailureReason = bandFailureReason;
            }
            if (withinLeverage && withinBand) {
                lower = midpoint;
                bestSize = sizeDelta;
                quote.preview = preview;
            } else {
                upper = midpoint;
            }
        }
        // If no lot fits, retain the original valid protocol preview when leverage
        // was the sole constraint; otherwise report the tolerance-band / standalone
        // rejection reason (e.g. SKEW_TOO_HIGH or INSUFFICIENT_INITIAL_MARGIN).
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

    function _readPolicy(IPerpsMaxOpenEngine engineContract)
        private
        view
        returns (PerpsStandaloneOpenFunding.Policy memory policy)
    {
        (
            ,,
            uint256 maintMarginBps,
            uint256 initMarginBps,
            uint256 fadMarginBps,
            ,
            uint256 minBountyAssets,
            uint256 bountyBps,
            ,
        ) = engineContract.riskParams();
        policy = PerpsStandaloneOpenFunding.Policy({
            initMarginBps: initMarginBps,
            activeMarginBps: engineContract.isFadWindow() ? fadMarginBps : maintMarginBps,
            minBountyAssets: minBountyAssets,
            bountyBps: bountyBps
        });
    }

    function _buildContext(
        IPerpsMaxOpenLens lens,
        address engine,
        address account,
        uint8 side,
        uint256 marginDelta,
        uint256 oraclePrice,
        uint256 maxLeverageBps
    ) private view returns (QuoteContext memory ctx) {
        IPerpsMaxOpenEngine engineContract = IPerpsMaxOpenEngine(engine);
        uint256 capPrice = engineContract.CAP_PRICE();
        uint256 price = oraclePrice < capPrice ? oraclePrice : capPrice;
        uint256 lastMark = engineContract.lastMarkPrice();
        uint256 rawCommit = lastMark == 0 ? price : lastMark;
        (uint256 clampedCommit, uint256 lowPrice, uint256 highPrice) = PerpsStandaloneOpenFunding.commitToleranceBounds(
            rawCommit, capPrice, engineContract.minOpenSlippageToleranceBps()
        );
        ctx = QuoteContext({
            lens: lens,
            account: account,
            side: side,
            marginDelta: marginDelta,
            price: price,
            commitPrice: clampedCommit,
            lowPrice: lowPrice,
            highPrice: highPrice,
            maxLeverageBps: maxLeverageBps,
            policy: _readPolicy(engineContract)
        });
    }

    function _evaluateCandidate(
        QuoteContext memory ctx,
        uint256 sizeDelta,
        IPerpsMaxOpenLens.OpenPreview memory preview
    ) private view returns (bool tooSmall, bool withinLeverage, bool withinBand, uint8 bandFailureReason) {
        withinLeverage = _withinLeverage(preview, ctx.price, ctx.maxLeverageBps);
        withinBand = PerpsStandaloneOpenFunding.isFunded(
            preview.notionalAssets, preview.executionFeeAssets, preview.vpiAssets, ctx.marginDelta, ctx.policy
        );
        if (!withinBand) {
            return (false, withinLeverage, false, PerpsStandaloneOpenFunding.INSUFFICIENT_INITIAL_MARGIN);
        }

        if (ctx.highPrice != ctx.price) {
            (bool bandTooSmall, bool bandOk, uint8 reason) = _checkCommitBandPrice(ctx, sizeDelta, ctx.highPrice);
            if (bandTooSmall) return (true, withinLeverage, false, 0);
            if (!bandOk) return (false, withinLeverage, false, reason);
        }
        if (ctx.commitPrice != ctx.price && ctx.commitPrice != ctx.highPrice) {
            (bool bandTooSmall, bool bandOk, uint8 reason) = _checkCommitBandPrice(ctx, sizeDelta, ctx.commitPrice);
            if (bandTooSmall) return (true, withinLeverage, false, 0);
            if (!bandOk) return (false, withinLeverage, false, reason);
        }
        if (ctx.lowPrice != ctx.price && ctx.lowPrice != ctx.highPrice && ctx.lowPrice != ctx.commitPrice) {
            (bool bandTooSmall, bool bandOk, uint8 reason) = _checkCommitBandPrice(ctx, sizeDelta, ctx.lowPrice);
            if (bandTooSmall) return (true, withinLeverage, false, 0);
            if (!bandOk) return (false, withinLeverage, false, reason);
        }
        return (false, withinLeverage, true, 0);
    }

    function _checkCommitBandPrice(QuoteContext memory ctx, uint256 sizeDelta, uint256 bandPrice)
        private
        view
        returns (bool tooSmall, bool ok, uint8 failureReason)
    {
        IPerpsMaxOpenLens.OpenPreview memory bandPreview =
            ctx.lens.previewOpen(ctx.account, ctx.side, sizeDelta, ctx.marginDelta, bandPrice);
        if (!bandPreview.valid) {
            if (bandPreview.invalidReason == PerpsStandaloneOpenFunding.POSITION_TOO_SMALL) return (true, false, 0);
            if (PerpsStandaloneOpenFunding.isOpenMarginFailure(bandPreview.invalidReason)) {
                return (false, false, PerpsStandaloneOpenFunding.INSUFFICIENT_INITIAL_MARGIN);
            }
            if (PerpsStandaloneOpenFunding.isOpenSizeCapacityFailure(bandPreview.invalidReason)) {
                return (false, false, bandPreview.invalidReason);
            }
            revert PerpsMaxOpenQuoter__InvalidPreview(bandPreview.invalidReason);
        }
        if (bandPreview.postEquityAssets <= 0) {
            return (false, false, PerpsStandaloneOpenFunding.INSUFFICIENT_INITIAL_MARGIN);
        }
        if (
            !PerpsStandaloneOpenFunding.isFunded(
                bandPreview.notionalAssets,
                bandPreview.executionFeeAssets,
                bandPreview.vpiAssets,
                ctx.marginDelta,
                ctx.policy
            )
        ) {
            return (false, false, PerpsStandaloneOpenFunding.INSUFFICIENT_INITIAL_MARGIN);
        }
        return (false, true, 0);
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

    function _withinLeverage(IPerpsMaxOpenLens.OpenPreview memory preview, uint256 price, uint256 maxLeverageBps)
        private
        pure
        returns (bool)
    {
        if (!preview.valid) revert PerpsMaxOpenQuoter__InvalidPreview(preview.invalidReason);
        if (preview.postEquityAssets <= 0) revert PerpsMaxOpenQuoter__NoPositiveEquity();
        uint256 notional = FullPrecisionMath.mulDiv(preview.postSize, price, SIZE_TO_ASSETS_SCALE);
        // ceil(notional*10000/equity) <= limit is equivalent to this product
        // comparison. Full-width products match JavaScript bigint rounding
        // without introducing uint256 intermediate overflows.
        return
            FullPrecisionMath.productLessThanOrEqual(
                notional, 10_000, uint256(preview.postEquityAssets), maxLeverageBps
            );
    }
}
