// SPDX-License-Identifier: AGPL-3.0-only
pragma solidity 0.8.39;

import {IPerpsMaxOpenLens, PerpsMaxOpenQuoter} from "../PerpsMaxOpenQuoter.sol";

interface Vm {
    function expectRevert(bytes calldata data) external;
    function expectRevert(bytes4 selector) external;
}

contract MockMaxOpenConfiguration {
    uint256 public CAP_PRICE = 200_000_000;
    uint256 public lastMarkPrice;
    uint256 public minOpenSlippageToleranceBps;
    bool public isFadWindow;
    uint256 public maxOpenOrderExecutionBountyAssets = 200_000;
    uint256 public maintMarginBps;
    uint256 public initMarginBps;
    uint256 public fadMarginBps;
    uint256 public minBountyAssets;
    uint256 public bountyBps;

    function setBounty(uint256 bounty) external {
        maxOpenOrderExecutionBountyAssets = bounty;
    }

    function setRiskPolicy(
        uint256 _maintMarginBps,
        uint256 _initMarginBps,
        uint256 _fadMarginBps,
        uint256 _minBountyAssets,
        uint256 _bountyBps,
        bool _isFadWindow
    ) external {
        maintMarginBps = _maintMarginBps;
        initMarginBps = _initMarginBps;
        fadMarginBps = _fadMarginBps;
        minBountyAssets = _minBountyAssets;
        bountyBps = _bountyBps;
        isFadWindow = _isFadWindow;
    }

    function setCommitBand(uint256 _lastMarkPrice, uint256 _toleranceBps) external {
        lastMarkPrice = _lastMarkPrice;
        minOpenSlippageToleranceBps = _toleranceBps;
    }

    function riskParams()
        external
        view
        returns (
            uint256,
            uint256,
            uint256,
            uint256,
            uint256,
            uint256,
            uint256,
            uint256,
            uint256,
            uint256
        )
    {
        return (0, 0, maintMarginBps, initMarginBps, fadMarginBps, 0, minBountyAssets, bountyBps, 0, 0);
    }
}

contract MockMaxOpenLens is IPerpsMaxOpenLens {
    error PlannerDependencyFailure();

    uint256 internal constant QUANTUM = 100e18;
    uint256 public maximum = 100 * QUANTUM;
    uint256 public existingSize;
    int256 public equity = 100e6;
    uint256 public feePerLot;
    uint256 public executionFeeBps;
    int256 public vpiPerLot;
    bool public populateNotional;
    uint256 public invalidSize;
    uint256 public minimumSize;
    uint256 public expectedPrice;
    bool public protocolInvalid;
    bool public dependencyFailure;
    bool public previewDependencyFailure;
    bool public fixedPostSize;
    uint256 public postSizeOverride;
    uint256 public bandCapacityPriceAbove;
    uint256 public bandCapacityMaxSize;
    uint8 public bandCapacityReason;

    function setBandCapacityLimit(uint256 priceAbove, uint256 maxSize, uint8 reason) external {
        bandCapacityPriceAbove = priceAbove;
        bandCapacityMaxSize = maxSize;
        bandCapacityReason = reason;
    }

    function configure(uint256 maxSize, uint256 existing, int256 baseEquity, uint256 fee) external {
        maximum = maxSize;
        existingSize = existing;
        equity = baseEquity;
        feePerLot = fee;
    }

    function setStandaloneEconomics(uint256 _executionFeeBps, int256 _vpiPerLot) external {
        populateNotional = true;
        executionFeeBps = _executionFeeBps;
        vpiPerLot = _vpiPerLot;
    }

    function setInvalidSize(uint256 size) external {
        invalidSize = size;
    }

    function setMinimumSize(uint256 size) external {
        minimumSize = size;
    }

    function setProtocolInvalid() external {
        protocolInvalid = true;
    }

    function setDependencyFailure(bool previewOnly) external {
        if (previewOnly) previewDependencyFailure = true;
        else dependencyFailure = true;
    }

    function setExpectedPrice(uint256 price) external {
        expectedPrice = price;
    }

    function setPostSizeOverride(uint256 size) external {
        fixedPostSize = true;
        postSizeOverride = size;
    }

    function quoteMaxOpen(address, uint8, uint256 marginDelta, uint256 oraclePrice)
        external
        view
        returns (MaxOpenQuote memory quote)
    {
        if (dependencyFailure) revert PlannerDependencyFailure();
        quote.maxSizeDelta = maximum;
        quote.preview = _preview(maximum == 0 ? QUANTUM : maximum, marginDelta, oraclePrice);
        quote.limitingReason = 9;
        if (maximum == 0 || protocolInvalid) {
            quote.preview.valid = false;
            quote.preview.invalidReason = 9;
        }
    }

    function previewOpen(address, uint8, uint256 sizeDelta, uint256 marginDelta, uint256 oraclePrice)
        external
        view
        returns (OpenPreview memory preview)
    {
        if (previewDependencyFailure) revert PlannerDependencyFailure();
        return _preview(sizeDelta, marginDelta, oraclePrice);
    }

    function _preview(uint256 size, uint256 margin, uint256 price) private view returns (OpenPreview memory preview) {
        if (expectedPrice != 0) require(price == expectedPrice, "Original oracle input must be preserved");
        if (bandCapacityReason != 0 && price > bandCapacityPriceAbove && size > bandCapacityMaxSize) {
            preview.invalidReason = bandCapacityReason;
            preview.valid = false;
            preview.sizeDelta = size;
            preview.marginDeltaAssets = margin;
            preview.executionPrice = price;
            return preview;
        }
        preview.invalidReason = size < minimumSize ? 3 : size == invalidSize ? 6 : 0;
        preview.valid = preview.invalidReason == 0;
        preview.sizeDelta = size;
        if (populateNotional) {
            uint256 lots = size / QUANTUM;
            preview.notionalAssets = lots * price;
            preview.executionFeeAssets = (preview.notionalAssets * executionFeeBps) / 10_000;
            preview.vpiAssets = int256(lots) * vpiPerLot;
        }
        preview.postSize = fixedPostSize ? postSizeOverride : size + existingSize;
        preview.marginDeltaAssets = margin;
        preview.postEquityAssets = equity - int256(size / QUANTUM * feePerLot);
        preview.executionPrice = price;
        preview.postHealthBps = 12345;
        preview.hasLiquidationPrice = true;
        preview.liquidationPrice = 180_000_000;
    }
}

contract PerpsMaxOpenQuoterTest {
    Vm private constant vm = Vm(address(uint160(uint256(keccak256("hevm cheat code")))));
    uint256 private constant Q = 100e18;
    PerpsMaxOpenQuoter private helper;
    MockMaxOpenLens private lens;
    MockMaxOpenConfiguration private config;

    function setUp() public {
        helper = new PerpsMaxOpenQuoter();
        lens = new MockMaxOpenLens();
        config = new MockMaxOpenConfiguration();
    }

    function quote(uint256 leverage) private view returns (IPerpsMaxOpenLens.MaxOpenQuote memory) {
        return helper.quoteWithMargin(address(lens), address(config), address(this), 0, 100e6, 80_000_000, leverage);
    }

    function test_ExactHighestLotAndCanonicalPreview() public view {
        IPerpsMaxOpenLens.MaxOpenQuote memory result = quote(100_000);
        require(result.maxSizeDelta == 12 * Q, "12 lots fit;13 exceed10x");
        require(result.preview.sizeDelta == 12 * Q && result.preview.postSize == 12 * Q, "Chosen preview must match");
        require(
            result.preview.postHealthBps == 12345 && result.preview.liquidationPrice == 180_000_000, "Keep full preview"
        );
        require(result.limitingReason == 9, "Preserve canonical limiting reason");
    }

    function test_ExistingExposureCountsAgainstLimit() public {
        lens.configure(100 * Q, 10 * Q, 100e6, 0);
        IPerpsMaxOpenLens.MaxOpenQuote memory result = quote(100_000);
        require(result.maxSizeDelta == 2 * Q && result.preview.postSize == 12 * Q, "Count existing ten lots");
    }

    function test_UsesPostTradeEquityAfterFees() public {
        lens.configure(50 * Q, 0, 100e6, 1e6);
        IPerpsMaxOpenLens.MaxOpenQuote memory result = quote(100_000);
        require(result.maxSizeDelta == 11 * Q, "Fees reduce maximum from12to11lots");
        require(result.preview.postEquityAssets == 89e6, "Use fee-adjusted equity");
    }

    function test_FractionalLeverageRoundsUp() public {
        lens.configure(2 * Q, 0, 80e6 - 1, 0);
        require(quote(10_000).maxSizeDelta == 0, "One lot is slightly above1x");
        lens.configure(2 * Q, 0, 80e6, 0);
        require(quote(10_000).maxSizeDelta == Q, "Exact1x lot is accepted");
    }

    function test_ProtocolMaximumAlreadyFitsDoesNotPreview() public {
        lens.configure(5 * Q, 0, 100e6, 0);
        lens.setDependencyFailure(true);
        require(quote(100_000).maxSizeDelta == 5 * Q, "Reuse protocol preview");
    }

    function test_ZeroCapacityPreservesDiagnostics() public {
        lens.configure(0, 0, 0, 0);
        IPerpsMaxOpenLens.MaxOpenQuote memory result = quote(100_000);
        require(result.maxSizeDelta == 0 && !result.preview.valid, "Preserve zero capacity");
        require(result.preview.invalidReason == 9 && result.preview.sizeDelta == Q, "Keep minimum-size diagnostic");
    }

    function test_InvalidProtocolPreviewIsPreserved() public {
        lens.setProtocolInvalid();
        IPerpsMaxOpenLens.MaxOpenQuote memory result = quote(100_000);
        require(
            result.maxSizeDelta == 100 * Q && !result.preview.valid && result.preview.invalidReason == 9, "Keep failure"
        );
    }

    function test_NoLeverageLotRetainsOriginalValidPreview() public view {
        IPerpsMaxOpenLens.MaxOpenQuote memory result = quote(1);
        require(result.maxSizeDelta == 0 && result.preview.valid, "Zero leverage capacity");
        require(result.preview.sizeDelta == 100 * Q, "Original protocol diagnostic is retained");
    }

    function test_SearchContinuesAboveMinimumPositionSize() public {
        lens.setMinimumSize(57 * Q);
        IPerpsMaxOpenLens.MaxOpenQuote memory result = quote(600_000);
        require(result.maxSizeDelta == 75 * Q, "75 lots is the highest executable size within leverage");
        require(result.preview.valid && result.preview.sizeDelta == 75 * Q, "Retain the executable preview");
    }

    function test_LeverageBelowMinimumPositionSizeReturnsZeroCapacity() public {
        lens.setMinimumSize(57 * Q);
        IPerpsMaxOpenLens.MaxOpenQuote memory result = quote(100_000);
        require(result.maxSizeDelta == 0 && result.preview.valid, "Minimum position exceeds allowed leverage");
    }

    function test_ReserveOpenAndProtectionRewards() public view {
        (uint256 margin, IPerpsMaxOpenLens.MaxOpenQuote memory result) = helper.quoteAvailable(
            address(lens), address(config), address(config), address(this), 0, 100_600_000, 400_000, 80_000_000, 100_000
        );
        require(margin == 100e6 && result.preview.marginDeltaAssets == 100e6, "Both rewards excluded from margin");
    }

    function test_ExhaustedRewardsReturnZeroWithoutLensRead() public view {
        (uint256 margin, IPerpsMaxOpenLens.MaxOpenQuote memory result) = helper.quoteAvailable(
            address(0), address(0), address(config), address(this), 0, 600_000, 400_000, 80_000_000, 100_000
        );
        require(margin == 0 && result.maxSizeDelta == 0, "No margin after exact reward reservation");
    }

    function test_RewardSumOverflowSaturatesToZero() public {
        config.setBounty(type(uint256).max - 1);
        (uint256 margin,) = helper.quoteAvailable(
            address(0), address(0), address(config), address(this), 0, type(uint256).max, 10, 80_000_000, 100_000
        );
        require(margin == 0, "Bigint reward sum saturates available balance");
    }

    function test_CapForLeverageKeepsOriginalOracleForPlanner() public {
        lens.setExpectedPrice(300_000_000);
        IPerpsMaxOpenLens.MaxOpenQuote memory result =
            helper.quoteWithMargin(address(lens), address(config), address(this), 0, 100e6, 300_000_000, 100_000);
        require(result.maxSizeDelta == 5 * Q, "Leverage uses capped200m price");
    }

    function test_InvalidIntermediatePlannerRangeFailsClosed() public {
        lens.setInvalidSize(50 * Q);
        vm.expectRevert(
            abi.encodeWithSelector(PerpsMaxOpenQuoter.PerpsMaxOpenQuoter__InvalidPreview.selector, uint8(6))
        );
        quote(100_000);
    }

    function test_QuoteDependencyFailurePropagates() public {
        lens.setDependencyFailure(false);
        vm.expectRevert(MockMaxOpenLens.PlannerDependencyFailure.selector);
        quote(100_000);
    }

    function test_PreviewDependencyFailurePropagates() public {
        lens.setDependencyFailure(true);
        vm.expectRevert(MockMaxOpenLens.PlannerDependencyFailure.selector);
        quote(100_000);
    }

    function test_NonpositiveEquityFailsClosed() public {
        lens.configure(100 * Q, 0, 0, 0);
        vm.expectRevert(PerpsMaxOpenQuoter.PerpsMaxOpenQuoter__NoPositiveEquity.selector);
        quote(100_000);
    }

    function test_ZeroLeverageFailsClosed() public {
        vm.expectRevert(PerpsMaxOpenQuoter.PerpsMaxOpenQuoter__InvalidMaxLeverage.selector);
        quote(0);
    }

    function test_SearchLimitRemainsExplicit() public {
        lens.configure(type(uint256).max, 0, 1, 0);
        vm.expectRevert(PerpsMaxOpenQuoter.PerpsMaxOpenQuoter__SearchLimitExceeded.selector);
        quote(1);
    }

    function test_ValidPreviewWithWideNotionalProduct() public {
        lens.configure(2 * Q, 0, type(int256).max, 0);
        lens.setPostSizeOverride(type(uint256).max);
        require(quote(1).maxSizeDelta == 2 * Q, "512-bit notional intermediate fits after scaling");
    }

    function test_LeverageProductsCanExceedUint256() public {
        lens.configure(2 * Q, 0, type(int256).max, 0);
        require(quote(type(uint256).max).maxSizeDelta == 2 * Q, "Full-width equity times limit comparison");
    }

    function testFuzz_BoundaryIsExecutableAndNextLotExceedsLeverage(uint8 existingLots, uint16 requestedBps) public {
        uint256 existing = uint256(existingLots) % 10;
        uint256 limit = 10_000 + uint256(requestedBps) % 90_000;
        lens.configure(100 * Q, existing * Q, 100e6, 100_000);
        IPerpsMaxOpenLens.MaxOpenQuote memory result = quote(limit);
        if (result.maxSizeDelta != 0) {
            uint256 notional = (result.maxSizeDelta / Q + existing) * 80e6;
            require(
                notional * 10_000 <= uint256(result.preview.postEquityAssets) * limit, "Chosen lot respects leverage"
            );
        }
        uint256 next = result.maxSizeDelta / Q + 1;
        require((next + existing) * 80e6 * 10_000 > (100e6 - next * 100_000) * limit, "Next lot violates limit");
    }

    function test_StandaloneOpenFundingCapsPositionIncreaseBelowLensMax() public {
        config.setRiskPolicy(10, 30, 200, 1e6, 10, false);
        lens.configure(7_188 * Q, 33_000 * Q, 106_000e6, 0);
        lens.setStandaloneEconomics(4, 3_634);

        uint256 marginBudget = 973_514_425;
        uint256 price = 93_808_834;
        IPerpsMaxOpenLens.MaxOpenQuote memory result =
            helper.quoteWithMargin(address(lens), address(config), address(this), 0, marginBudget, price, 330_000);
        require(result.maxSizeDelta > 0 && result.maxSizeDelta < 7_188 * Q, "Must cap increase by standalone funding");

        uint256 chosenNotional = (result.maxSizeDelta / Q) * price;
        uint256 chosenCost = (chosenNotional * 4) / 10_000 + (result.maxSizeDelta / Q) * 3_634;
        uint256 chosenReserve = (chosenNotional * 10) / 10_000;
        uint256 chosenIm = (chosenNotional * 30) / 10_000;
        require(marginBudget - chosenCost - chosenReserve > chosenIm, "Chosen lot must satisfy standalone IM");

        uint256 nextLots = result.maxSizeDelta / Q + 1;
        uint256 nextNotional = nextLots * price;
        uint256 nextCost = (nextNotional * 4) / 10_000 + nextLots * 3_634;
        uint256 nextReserve = (nextNotional * 10) / 10_000;
        uint256 nextIm = (nextNotional * 30) / 10_000;
        require(
            nextCost + nextReserve >= marginBudget || marginBudget - nextCost - nextReserve <= nextIm,
            "Next lot must exceed standalone IM"
        );
    }

    function test_StandaloneOpenFundingDoesNotCreditNegativeVpi() public {
        config.setRiskPolicy(10, 30, 200, 1e6, 10, false);
        lens.configure(500 * Q, 10_000 * Q, 50_000e6, 0);
        lens.setStandaloneEconomics(4, -50_000);

        IPerpsMaxOpenLens.MaxOpenQuote memory negativeVpi =
            helper.quoteWithMargin(address(lens), address(config), address(this), 0, 100e6, 100_000_000, 330_000);
        lens.setStandaloneEconomics(4, 0);
        IPerpsMaxOpenLens.MaxOpenQuote memory zeroVpi =
            helper.quoteWithMargin(address(lens), address(config), address(this), 0, 100e6, 100_000_000, 330_000);
        require(negativeVpi.maxSizeDelta == zeroVpi.maxSizeDelta, "Negative VPI must not expand standalone capacity");
    }

    function test_CommitToleranceBandHighPriceCapsStandaloneSize() public {
        config.setRiskPolicy(10, 30, 200, 1e6, 10, false);
        lens.configure(5_000 * Q, 33_000 * Q, 106_000e6, 0);
        lens.setStandaloneEconomics(4, 0);

        uint256 price = 93_808_834;
        uint256 marginBudget = 973_514_425;
        IPerpsMaxOpenLens.MaxOpenQuote memory withoutBand =
            helper.quoteWithMargin(address(lens), address(config), address(this), 0, marginBudget, price, 330_000);

        config.setCommitBand(price, 25);
        IPerpsMaxOpenLens.MaxOpenQuote memory withBand =
            helper.quoteWithMargin(address(lens), address(config), address(this), 0, marginBudget, price, 330_000);
        require(withBand.maxSizeDelta < withoutBand.maxSizeDelta, "25 bps tolerance band must trim max size");
    }

    function test_FadWindowAppliesFadMarginBpsToStandaloneFunding() public {
        config.setRiskPolicy(10, 30, 200, 1e6, 10, true);
        lens.configure(500 * Q, 10_000 * Q, 50_000e6, 0);
        lens.setStandaloneEconomics(4, 0);

        IPerpsMaxOpenLens.MaxOpenQuote memory result =
            helper.quoteWithMargin(address(lens), address(config), address(this), 0, 100e6, 100_000_000, 330_000);
        require(result.maxSizeDelta == 46 * Q, "FAD 200 bps must bound standalone capacity");
    }

    function test_ZeroStandaloneCapacityReportsInsufficientInitialMargin() public {
        config.setRiskPolicy(10, 30, 200, 1e6, 10, false);
        lens.configure(50 * Q, 10_000 * Q, 50_000e6, 0);
        lens.setStandaloneEconomics(4, 0);

        IPerpsMaxOpenLens.MaxOpenQuote memory result =
            helper.quoteWithMargin(address(lens), address(config), address(this), 0, 2e6, 100_000_000, 330_000);
        require(
            result.maxSizeDelta == 0 && !result.preview.valid && result.preview.invalidReason == 6
                && result.limitingReason == 6,
            "Unfunded standalone capacity must surface INSUFFICIENT_INITIAL_MARGIN"
        );
    }

    function test_CommitBandSkewLimitShrinksUpperBoundInsteadOfReverting() public {
        config.setRiskPolicy(10, 30, 200, 1e6, 10, false);
        uint256 price = 93_909_452;
        config.setCommitBand(price, 5);
        lens.configure(100 * Q, 0, 100_000e6, 0);
        lens.setStandaloneEconomics(4, 0);
        // At oraclePrice, 100 lots fit; at highPrice (+5 bps), > 80 lots hit SKEW_TOO_HIGH (4).
        lens.setBandCapacityLimit(price, 80 * Q, 4);

        // When leverage is binding well below the skew cap (e.g. 1x with 3,000 USDG equity),
        // search shrinks from the 100-lot skew ceiling instead of reverting on highPrice code 4.
        lens.configure(100 * Q, 0, 3_000e6, 0);
        IPerpsMaxOpenLens.MaxOpenQuote memory lowLev =
            helper.quoteWithMargin(address(lens), address(config), address(this), 0, 10_000e6, price, 10_000);
        require(lowLev.preview.valid && lowLev.maxSizeDelta == 31 * Q, "31 lots fit at 1x below 80-lot highPrice skew cap");

        // When skew at highPrice itself is the binding limit (high leverage), returns exact 80-lot ceiling.
        lens.configure(100 * Q, 0, 100_000e6, 0);
        IPerpsMaxOpenLens.MaxOpenQuote memory highLev =
            helper.quoteWithMargin(address(lens), address(config), address(this), 0, 100_000e6, price, 330_000);
        require(highLev.preview.valid && highLev.maxSizeDelta == 80 * Q, "Trimmed to exact highPrice skew cap");
    }

    function test_CommitBandPoolLiquidityLimitShrinksUpperBound() public {
        config.setRiskPolicy(10, 30, 200, 1e6, 10, false);
        uint256 price = 93_909_452;
        config.setCommitBand(price, 5);
        lens.configure(100 * Q, 0, 100_000e6, 0);
        lens.setStandaloneEconomics(4, 0);
        lens.setBandCapacityLimit(price, 45 * Q, 7);

        IPerpsMaxOpenLens.MaxOpenQuote memory result =
            helper.quoteWithMargin(address(lens), address(config), address(this), 0, 100_000e6, price, 330_000);
        require(result.preview.valid && result.maxSizeDelta == 45 * Q, "Trimmed to highPrice solvency cap");
    }

    function test_CommitBandZeroSkewCapacityPreservesSkewReason() public {
        config.setRiskPolicy(10, 30, 200, 1e6, 10, false);
        uint256 price = 93_909_452;
        config.setCommitBand(price, 5);
        lens.configure(20 * Q, 0, 100_000e6, 0);
        lens.setMinimumSize(11 * Q);
        lens.setStandaloneEconomics(4, 0);
        // Every lot >= minimumSize fails SKEW_TOO_HIGH (4) at highPrice.
        lens.setBandCapacityLimit(price, 10 * Q, 4);

        IPerpsMaxOpenLens.MaxOpenQuote memory result =
            helper.quoteWithMargin(address(lens), address(config), address(this), 0, 100_000e6, price, 330_000);
        require(
            result.maxSizeDelta == 0 && !result.preview.valid && result.preview.invalidReason == 4
                && result.limitingReason == 4,
            "Zero skew-band capacity must preserve SKEW_TOO_HIGH (4)"
        );
    }

    function test_CommitBandUnexpectedDegradedRejectionStillReverts() public {
        config.setRiskPolicy(10, 30, 200, 1e6, 10, false);
        uint256 price = 93_909_452;
        config.setCommitBand(price, 5);
        lens.configure(100 * Q, 0, 100_000e6, 0);
        lens.setStandaloneEconomics(4, 0);
        lens.setBandCapacityLimit(price, 80 * Q, 2);

        vm.expectRevert(
            abi.encodeWithSelector(PerpsMaxOpenQuoter.PerpsMaxOpenQuoter__InvalidPreview.selector, uint8(2))
        );
        helper.quoteWithMargin(address(lens), address(config), address(this), 0, 100_000e6, price, 330_000);
    }
}

contract MockOpenMarginLens is IPerpsMaxOpenLens {
    uint256 public existingSize;
    int256 public existingEquity;
    uint256 public highPriceThreshold;
    int256 public highPriceExistingEquity;
    uint256 public reserve = 10_000_000;
    uint256 public fee = 500_000;
    uint256 public feeBps;
    int256 public vpi;
    bool public populateStandalone;
    uint256 public cap = 200_000_000;
    uint8 public forcedInvalidReason;
    uint8 public intermediateInvalidReason;
    uint256 public intermediateInvalidBelow;

    function configure(uint256 existingSize_, int256 existingEquity_, uint256 reserve_, uint256 fee_, uint256 cap_)
        external
    {
        existingSize = existingSize_;
        existingEquity = existingEquity_;
        reserve = reserve_;
        fee = fee_;
        cap = cap_;
    }

    function setStandalone(uint256 feeBps_, int256 vpi_, uint256 highPriceThreshold_, int256 highPriceExistingEquity_)
        external
    {
        populateStandalone = true;
        feeBps = feeBps_;
        vpi = vpi_;
        highPriceThreshold = highPriceThreshold_;
        highPriceExistingEquity = highPriceExistingEquity_;
    }

    function setForcedInvalidReason(uint8 reason) external {
        forcedInvalidReason = reason;
    }

    function setIntermediateInvalid(uint256 below, uint8 reason) external {
        intermediateInvalidBelow = below;
        intermediateInvalidReason = reason;
    }

    function quoteMaxOpen(address, uint8, uint256, uint256) external pure returns (MaxOpenQuote memory) {
        revert("unused");
    }

    function previewOpen(address, uint8, uint256 sizeDelta, uint256 marginDelta, uint256 oraclePrice)
        external
        view
        returns (OpenPreview memory preview)
    {
        uint256 price = oraclePrice < cap ? oraclePrice : cap;
        preview.sizeDelta = sizeDelta;
        preview.marginDeltaAssets = marginDelta;
        preview.executionPrice = price;
        preview.postSize = sizeDelta + existingSize;
        if (forcedInvalidReason != 0) {
            preview.valid = false;
            preview.invalidReason = forcedInvalidReason;
            return preview;
        }
        if (intermediateInvalidReason != 0 && marginDelta < intermediateInvalidBelow) {
            preview.valid = false;
            preview.invalidReason = intermediateInvalidReason;
            return preview;
        }
        uint256 notional = (sizeDelta / 1e20) * price + ((sizeDelta % 1e20) * price) / 1e20;
        uint256 execFee = populateStandalone && feeBps > 0 ? (notional * feeBps) / 10_000 : fee;
        uint256 posVpi = vpi > 0 ? uint256(vpi) : 0;
        if (marginDelta < reserve + execFee + posVpi) {
            preview.valid = false;
            preview.invalidReason = 9;
            return preview;
        }
        preview.valid = true;
        if (populateStandalone) {
            preview.notionalAssets = notional;
            preview.executionFeeAssets = execFee;
            preview.vpiAssets = vpi;
        }
        int256 baseEquity =
            highPriceThreshold != 0 && price > highPriceThreshold ? highPriceExistingEquity : existingEquity;
        preview.postMarginAssets = marginDelta - reserve - execFee - posVpi;
        preview.postEquityAssets = baseEquity + int256(preview.postMarginAssets);
    }
}

contract PerpsOpenMarginQuoterTest {
    Vm private constant vm = Vm(address(uint160(uint256(keccak256("hevm cheat code")))));
    uint256 private constant Q = 100e18;
    PerpsMaxOpenQuoter private helper;
    MockOpenMarginLens private lens;
    MockMaxOpenConfiguration private config;

    function setUp() public {
        helper = new PerpsMaxOpenQuoter();
        lens = new MockOpenMarginLens();
        config = new MockMaxOpenConfiguration();
    }

    function test_OpenMarginFundsReservesAndFees() public view {
        IPerpsMaxOpenLens.OpenPreview memory preview = helper.quoteOpenMargin(
            address(lens), address(config), address(this), 0, 10 * Q, 500_000_000, 100_000_000, 100_000, false
        );
        require(preview.valid && preview.marginDeltaAssets == 110_500_000, "Exact funded margin");
    }

    function test_OpenMarginRequiresReserveEvenWhenExistingClaimsCoverLeverage() public {
        lens.configure(0, 1_000_000_000, 10_000_000, 500_000, 200_000_000);
        IPerpsMaxOpenLens.OpenPreview memory preview = helper.quoteOpenMargin(
            address(lens), address(config), address(this), 0, 10 * Q, 500_000_000, 100_000_000, 100_000, false
        );
        require(preview.valid && preview.marginDeltaAssets == 10_500_000, "Bisects down to exact reserve + fee");
    }

    function test_OpenMarginCountsExistingPositionSizeAndEquity() public {
        lens.configure(20 * Q, 150_000_000, 10_000_000, 500_000, 200_000_000);
        IPerpsMaxOpenLens.OpenPreview memory preview = helper.quoteOpenMargin(
            address(lens), address(config), address(this), 0, 10 * Q, 500_000_000, 100_000_000, 100_000, false
        );
        require(preview.valid && preview.marginDeltaAssets == 160_500_000, "Counts existing position");
    }

    function test_OpenMarginRoundsRequiredEquityUpwardWithCappedPrice() public {
        lens.configure(0, 0, 10_000_000, 500_000, 80_000_001);
        IPerpsMaxOpenLens.OpenPreview memory preview = helper.quoteOpenMargin(
            address(lens), address(config), address(this), 0, 10 * Q, 500_000_000, 100_000_000, 30_000, false
        );
        require(preview.valid && preview.marginDeltaAssets == 277_166_670, "Matches JS bigint ceil rounding");
    }

    function test_OpenMarginRetainsUnfundableDiagnostic() public view {
        IPerpsMaxOpenLens.OpenPreview memory preview = helper.quoteOpenMargin(
            address(lens), address(config), address(this), 0, 10 * Q, 1_000_000, 100_000_000, 100_000, false
        );
        require(!preview.valid && preview.invalidReason == 9 && preview.marginDeltaAssets == 1_000_000, "Keep failure");
    }

    function test_OpenMarginReturnsOverleveragedBudgetForCaller() public view {
        IPerpsMaxOpenLens.OpenPreview memory preview = helper.quoteOpenMargin(
            address(lens), address(config), address(this), 0, 10 * Q, 100_000_000, 100_000_000, 100_000, false
        );
        require(preview.valid && preview.marginDeltaAssets == 100_000_000, "Return upper budget");
    }

    function test_OpenMarginPreservesNonFundingRejection() public {
        lens.setForcedInvalidReason(4);
        IPerpsMaxOpenLens.OpenPreview memory preview = helper.quoteOpenMargin(
            address(lens), address(config), address(this), 0, 10 * Q, 500_000_000, 100_000_000, 100_000, false
        );
        require(!preview.valid && preview.invalidReason == 4, "Preserve non-funding rejection");
    }

    function test_OpenMarginReturnsIntermediateNonFundingRejection() public {
        lens.setIntermediateInvalid(200_000_000, 7);
        IPerpsMaxOpenLens.OpenPreview memory preview = helper.quoteOpenMargin(
            address(lens), address(config), address(this), 0, 10 * Q, 500_000_000, 100_000_000, 100_000, false
        );
        require(!preview.valid && preview.invalidReason == 7, "Return non-collateral intermediate rejection");
    }

    function test_OpenMarginRejectsZeroMarginBudgetUnderStandaloneFunding() public {
        lens.configure(0, 500_000_000, 0, 0, 200_000_000);
        IPerpsMaxOpenLens.OpenPreview memory preview = helper.quoteOpenMargin(
            address(lens), address(config), address(this), 0, 10 * Q, 0, 100_000_000, 100_000, false
        );
        require(!preview.valid && preview.invalidReason == 6, "Zero margin cannot pass standalone equity > 0");
    }

    function test_OpenMarginEnforcesStandaloneFundingOnPositionIncrease() public {
        config.setRiskPolicy(15, 30, 200, 1_000_000, 10, false);
        config.setCommitBand(93_808_834, 25);
        lens.configure(33_000 * Q, 106_054_920_000, 73_238_153, 29_831_209, 200_000_000);
        lens.setStandalone(0, 2_889_394, 0, 0);

        IPerpsMaxOpenLens.OpenPreview memory preview = helper.quoteOpenMargin(
            address(lens), address(config), address(this), 0, 795 * Q, 973_566_925, 93_808_834, 300_000, false
        );
        require(preview.valid && preview.marginDeltaAssets == 331_032_696, "Standalone floor on increase");
    }

    function test_OpenMarginCommitToleranceBandFundsHighPriceWithoutApplyingSlider() public {
        config.setRiskPolicy(15, 30, 200, 1_000_000, 10, false);
        config.setCommitBand(93_808_834, 25);
        lens.configure(33_000 * Q, 106_054_920_000, 73_238_153, 0, 200_000_000);
        lens.setStandalone(4, 2_889_394, 93_808_834, 98_465_000_000);

        IPerpsMaxOpenLens.OpenPreview memory preview = helper.quoteOpenMargin(
            address(lens), address(config), address(this), 0, 795 * Q, 973_566_925, 93_808_834, 300_000, true
        );
        uint256 highPrice = 94_043_357;
        uint256 highNotional = 795 * highPrice;
        uint256 expectedHighStandalone = (highNotional * 4) / 10_000 + 2_889_394 + (highNotional * 10) / 10_000
            + (highNotional * 30) / 10_000 + 1;
        require(preview.valid, "Band quote succeeds without enforcing slider at highPrice");
        require(preview.executionPrice == 93_808_834, "Rechecked preview stays at oraclePrice");
        require(preview.marginDeltaAssets == expectedHighStandalone, "Margin raised to highPrice standalone floor");
    }

    function test_OpenMarginDoesNotCreditNegativeVpiInStandaloneFloor() public {
        config.setRiskPolicy(15, 30, 200, 1_000_000, 10, false);
        lens.configure(20_000 * Q, 200_000_000_000, 1_000_000, 10_000_000, 200_000_000);
        lens.setStandalone(0, -5_000_000, 0, 0);

        IPerpsMaxOpenLens.OpenPreview memory preview = helper.quoteOpenMargin(
            address(lens), address(config), address(this), 0, 500 * Q, 500_000_000, 100_000_000, 330_000, false
        );
        require(preview.valid && preview.marginDeltaAssets == 210_000_001, "Negative VPI does not lower floor");
    }

    function test_OpenMarginAppliesFadMarginBpsDuringFadWindow() public {
        config.setRiskPolicy(15, 30, 200, 1_000_000, 10, true);
        lens.configure(20_000 * Q, 200_000_000_000, 1_000_000, 10_000_000, 200_000_000);
        lens.setStandalone(0, 0, 0, 0);

        IPerpsMaxOpenLens.OpenPreview memory preview = helper.quoteOpenMargin(
            address(lens), address(config), address(this), 0, 100 * Q, 500_000_000, 100_000_000, 330_000, false
        );
        require(preview.valid && preview.marginDeltaAssets == 220_000_001, "FAD 200 bps floor applied");
    }

    function test_OpenMarginReportsInsufficientInitialMarginBelowStandaloneFloor() public {
        config.setRiskPolicy(15, 30, 200, 1_000_000, 10, false);
        lens.configure(20_000 * Q, 200_000_000_000, 1_000_000, 10_000_000, 200_000_000);
        lens.setStandalone(0, 0, 0, 0);

        IPerpsMaxOpenLens.OpenPreview memory preview = helper.quoteOpenMargin(
            address(lens), address(config), address(this), 0, 500 * Q, 210_000_000, 100_000_000, 330_000, false
        );
        require(!preview.valid && preview.invalidReason == 6, "Below standalone floor reports code 6");
    }

    function test_OpenMarginRejectsInvalidInputs() public {
        vm.expectRevert(PerpsMaxOpenQuoter.PerpsMaxOpenQuoter__InvalidMaxLeverage.selector);
        helper.quoteOpenMargin(
            address(lens), address(config), address(this), 0, 10 * Q, 500_000_000, 100_000_000, 0, false
        );
        vm.expectRevert(PerpsMaxOpenQuoter.PerpsMaxOpenQuoter__InvalidOpenMarginInput.selector);
        helper.quoteOpenMargin(
            address(lens), address(config), address(this), 2, 10 * Q, 500_000_000, 100_000_000, 100_000, false
        );
        vm.expectRevert(PerpsMaxOpenQuoter.PerpsMaxOpenQuoter__InvalidOpenMarginInput.selector);
        helper.quoteOpenMargin(
            address(lens), address(config), address(this), 0, 0, 500_000_000, 100_000_000, 100_000, false
        );
        vm.expectRevert(PerpsMaxOpenQuoter.PerpsMaxOpenQuoter__InvalidOpenMarginInput.selector);
        helper.quoteOpenMargin(
            address(lens), address(config), address(this), 0, 10 * Q, 500_000_000, 0, 100_000, false
        );
    }

    function testFuzz_OpenMarginMinimalFundedMargin(uint16 reserveK, uint16 existingK, uint16 leverageBps) public {
        uint256 reserve = uint256(reserveK) * 1_000;
        int256 existingEq = int256(uint256(existingK) * 10_000);
        uint256 limit = 10_000 + uint256(leverageBps) % 200_000;
        lens.configure(0, existingEq, reserve, 500_000, 200_000_000);
        IPerpsMaxOpenLens.OpenPreview memory preview = helper.quoteOpenMargin(
            address(lens), address(config), address(this), 0, 10 * Q, 2_000_000_000, 100_000_000, limit, false
        );
        require(preview.valid, "Budget is large enough");
        uint256 notional = 1_000_000_000;
        require(notional * 10_000 <= uint256(preview.postEquityAssets) * limit, "Within leverage");
        if (preview.marginDeltaAssets > 1) {
            IPerpsMaxOpenLens.OpenPreview memory oneLess =
                lens.previewOpen(address(this), 0, 10 * Q, preview.marginDeltaAssets - 1, 100_000_000);
            bool oneLessFits = oneLess.valid && oneLess.postEquityAssets > 0
                && notional * 10_000 <= uint256(oneLess.postEquityAssets) * limit;
            require(!oneLessFits, "One unit less must not fit");
        }
    }
}
