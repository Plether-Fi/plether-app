// SPDX-License-Identifier: AGPL-3.0-only
pragma solidity 0.8.39;

import {FullPrecisionMath} from "./FullPrecisionMath.sol";

/// @notice Pure Core v2.1.0 standalone open-order funding (OpenOrderFundingLib)
///         and commit tolerance-band (OrderRecoverySidecar.validateOpenToleranceBand)
///         helpers shared by deployless quoting and V3 order review helpers.
library PerpsStandaloneOpenFunding {
    uint256 internal constant BPS_DENOMINATOR = 10_000;
    uint256 internal constant UINT32_MAX = type(uint32).max;

    // CfdEnginePlanTypes.OpenRevertCode values on the pinned lens.
    uint8 internal constant POSITION_TOO_SMALL = 3;
    uint8 internal constant SKEW_TOO_HIGH = 4;
    uint8 internal constant MARGIN_DRAINED_BY_FEES = 5;
    uint8 internal constant INSUFFICIENT_INITIAL_MARGIN = 6;
    uint8 internal constant INSUFFICIENT_POOL_LIQUIDITY = 7;
    uint8 internal constant LIQUIDATION_RESERVE_UNFUNDED = 9;
    uint8 internal constant VPI_REBATE_RESERVE_UNFUNDED = 10;
    uint8 internal constant NUMERIC_OVERFLOW = 11;

    struct Policy {
        uint256 initMarginBps;
        uint256 activeMarginBps;
        uint256 minBountyAssets;
        uint256 bountyBps;
    }

    function isOpenMarginFailure(uint8 reason) internal pure returns (bool) {
        return reason == MARGIN_DRAINED_BY_FEES
            || reason == INSUFFICIENT_INITIAL_MARGIN
            || reason == LIQUIDATION_RESERVE_UNFUNDED
            || reason == VPI_REBATE_RESERVE_UNFUNDED;
    }

    function isOpenSizeCapacityFailure(uint8 reason) internal pure returns (bool) {
        return reason == SKEW_TOO_HIGH
            || reason == INSUFFICIENT_POOL_LIQUIDITY
            || reason == NUMERIC_OVERFLOW;
    }

    /// @notice Exact minimum marginDeltaAssets required for an opening order to pass
    ///         Core v2.1.0 OpenOrderFundingLib.validate on its own.
    ///         Returns `(false, 0)` if the mathematical requirement exceeds uint256.
    function tryMinimumMarginAssets(
        uint256 notionalAssets,
        uint256 executionFeeAssets,
        int256 vpiAssets,
        Policy memory policy
    ) internal pure returns (bool fitsUint256, uint256 minimum) {
        uint256 vpiCost = vpiAssets > 0 ? uint256(vpiAssets) : 0;
        if (vpiCost > type(uint256).max - executionFeeAssets) return (false, 0);
        uint256 costAssets = executionFeeAssets + vpiCost;

        uint256 scaledBounty = FullPrecisionMath.mulDiv(notionalAssets, policy.bountyBps, BPS_DENOMINATOR);
        uint256 reserveAssets = scaledBounty > policy.minBountyAssets ? scaledBounty : policy.minBountyAssets;
        if (reserveAssets > type(uint256).max - costAssets) return (false, 0);
        uint256 fixedAssets = costAssets + reserveAssets;

        uint256 scaledInitial = FullPrecisionMath.mulDiv(notionalAssets, policy.initMarginBps, BPS_DENOMINATOR);
        uint256 initialReq = scaledInitial > policy.minBountyAssets ? scaledInitial : policy.minBountyAssets;
        uint256 activeReq = FullPrecisionMath.mulDiv(notionalAssets, policy.activeMarginBps, BPS_DENOMINATOR);
        // OpenOrderFundingLib.validate rejects equityAssets <= initialReq || equityAssets <= activeReq.
        uint256 maxReq = initialReq > activeReq ? initialReq : activeReq;
        if (maxReq == type(uint256).max) return (false, 0);
        uint256 strictEquityFloor = maxReq + 1;

        uint256 minEquityForLeverage;
        if (notionalAssets > 0) {
            minEquityForLeverage = FullPrecisionMath.mulDiv(notionalAssets, BPS_DENOMINATOR, UINT32_MAX);
            if (mulmod(notionalAssets, BPS_DENOMINATOR, UINT32_MAX) != 0) minEquityForLeverage += 1;
        }
        uint256 requiredEquity = strictEquityFloor > minEquityForLeverage ? strictEquityFloor : minEquityForLeverage;
        if (requiredEquity > type(uint256).max - fixedAssets) return (false, 0);
        return (true, fixedAssets + requiredEquity);
    }

    /// @notice True iff `marginDelta` satisfies Core v2.1.0 OpenOrderFundingLib.validate.
    function isFunded(
        uint256 notionalAssets,
        uint256 executionFeeAssets,
        int256 vpiAssets,
        uint256 marginDelta,
        Policy memory policy
    ) internal pure returns (bool) {
        (bool fits, uint256 minimum) = tryMinimumMarginAssets(notionalAssets, executionFeeAssets, vpiAssets, policy);
        return fits && marginDelta >= minimum;
    }

    /// @notice Mirrors OrderRecoverySidecar.validateOpenToleranceBand price bounds.
    function commitToleranceBounds(uint256 commitPrice, uint256 capPrice, uint256 toleranceBps)
        internal
        pure
        returns (uint256 clampedCommit, uint256 lowPrice, uint256 highPrice)
    {
        clampedCommit = commitPrice < capPrice ? commitPrice : capPrice;
        lowPrice = clampedCommit;
        highPrice = clampedCommit;
        if (toleranceBps != 0) {
            lowPrice = toleranceBps >= BPS_DENOMINATOR
                ? 1
                : FullPrecisionMath.mulDiv(clampedCommit, BPS_DENOMINATOR - toleranceBps, BPS_DENOMINATOR);
            if (lowPrice == 0) lowPrice = 1;
            uint256 rawHigh = FullPrecisionMath.mulDiv(clampedCommit, BPS_DENOMINATOR + toleranceBps, BPS_DENOMINATOR);
            if (mulmod(clampedCommit, BPS_DENOMINATOR + toleranceBps, BPS_DENOMINATOR) != 0) rawHigh += 1;
            highPrice = rawHigh < capPrice ? rawHigh : capPrice;
        }
    }
}
