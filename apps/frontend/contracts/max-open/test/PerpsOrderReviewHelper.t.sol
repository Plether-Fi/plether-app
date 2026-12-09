// SPDX-License-Identifier: AGPL-3.0-only
pragma solidity 0.8.39;

import {IPerpsMaxOpenLens} from "../PerpsMaxOpenQuoter.sol";
import {
    IReviewClosePreview,
    IReviewLifecycleBook,
    IReviewPolicyEvaluator,
    IReviewProtectionBook,
    IReviewPublicLens,
    PerpsOrderReviewHelper,
    PerpsOrderReviewHelperCallable,
    PerpsOrderReviewHelperCore,
    ReviewExecutionAssessment,
    ReviewExecutionBounds,
    ReviewOrderRequestV3
} from "../PerpsOrderReviewHelper.sol";

interface Vm {
    function expectRevert(bytes calldata data) external;
    function expectRevert(bytes4 selector) external;
    function chainId(uint256 newChainId) external;
    function roll(uint256 newBlockNumber) external;
    function warp(uint256 newTimestamp) external;
}

contract MockReviewRouter {
    address public engine;
    address public lifecycleBook;
    address public policyEvaluator;
    address public positionProtectionBook;
    uint256 public maxExecutionWindowSeconds = 60;
    uint256 public openOrderExecutionBountyBps = 1;
    uint256 public minOpenOrderExecutionBountyAssets = 10_000;
    uint256 public maxOpenOrderExecutionBountyAssets = 200_000;
    uint256 public maxPendingOrders = 8;
    uint256 public positionProtectionTriggerBountyAssets = 200_000;

    function wire(address engine_, address lifecycle_, address evaluator_, address protection_) external {
        engine = engine_;
        lifecycleBook = lifecycle_;
        policyEvaluator = evaluator_;
        positionProtectionBook = protection_;
    }

    function setEngine(address engine_) external {
        engine = engine_;
    }
}

contract MockReviewLifecycleBook {
    address public ROUTER;
    address public ENGINE;
    address public CLEARINGHOUSE;
    address public HOUSE_POOL;
    bytes32 public INTENT_TYPEHASH;
    bytes32 public currentExecutionConfigHash = bytes32(uint256(0x1111));
    uint64 public existingOrderId;

    function wire(address router_, address engine_, address clearinghouse_, address pool_, bytes32 typehash_) external {
        ROUTER = router_;
        ENGINE = engine_;
        CLEARINGHOUSE = clearinghouse_;
        HOUSE_POOL = pool_;
        INTENT_TYPEHASH = typehash_;
    }

    function setExistingOrderId(uint64 orderId_) external {
        existingOrderId = orderId_;
    }

    function clientIntent(address, bytes32) external view returns (IReviewLifecycleBook.ClientIntent memory intent) {
        intent.orderId = existingOrderId;
    }
}

contract MockReviewEngine {
    address public clearinghouse;
    address public pool;
    uint256 public lastMarkPrice = 100_000_000;
    uint256 public CAP_PRICE = 200_000_000;
    uint256 public minOpenSlippageToleranceBps;
    bool public isFadWindow;
    uint256 public maintMarginBps;
    uint256 public initMarginBps;
    uint256 public fadMarginBps;
    uint256 public minBountyAssets;
    uint256 public bountyBps;

    function wire(address clearinghouse_, address pool_) external {
        clearinghouse = clearinghouse_;
        pool = pool_;
    }

    function setMarkAndTolerance(uint256 lastMarkPrice_, uint256 toleranceBps_) external {
        lastMarkPrice = lastMarkPrice_;
        minOpenSlippageToleranceBps = toleranceBps_;
    }

    function setRiskPolicy(
        uint256 maintMarginBps_,
        uint256 initMarginBps_,
        uint256 fadMarginBps_,
        uint256 minBountyAssets_,
        uint256 bountyBps_,
        bool isFadWindow_
    ) external {
        maintMarginBps = maintMarginBps_;
        initMarginBps = initMarginBps_;
        fadMarginBps = fadMarginBps_;
        minBountyAssets = minBountyAssets_;
        bountyBps = bountyBps_;
        isFadWindow = isFadWindow_;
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

contract MockReviewPublicLens {
    address public ENGINE;
    address public ORDER_ROUTER;
    address public HOUSE_POOL;
    IReviewPublicLens.PositionView public pos;
    uint256 public pendingCount;

    function wire(address engine_, address router_, address pool_) external {
        ENGINE = engine_;
        ORDER_ROUTER = router_;
        HOUSE_POOL = pool_;
    }

    function setPosition(bool exists, uint8 side) external {
        pos.exists = exists;
        pos.side = side;
    }

    function setPosition(bool exists, uint8 side, uint256 size) external {
        pos.exists = exists;
        pos.side = side;
        pos.size = size;
    }

    function setPendingCount(uint256 count) external {
        pendingCount = count;
    }

    function getPosition(address) external view returns (IReviewPublicLens.PositionView memory) {
        return pos;
    }

    function getPendingOrders(address) external view returns (IReviewPublicLens.PendingOrderView[] memory pending) {
        pending = new IReviewPublicLens.PendingOrderView[](pendingCount);
    }
}

contract MockReviewProtectionBook {
    address public ROUTER;
    uint64 public activeId;
    IReviewProtectionBook.PositionProtectionView public protectionView;

    function wire(address router_) external {
        ROUTER = router_;
    }

    function setActiveId(uint64 id) external {
        activeId = id;
    }

    function setProtection(
        uint64 id,
        uint8 status,
        uint256 triggerBountyAssets,
        uint256 takeProfitTriggerPrice,
        uint256 stopLossTriggerPrice
    ) external {
        activeId = id;
        protectionView.protectionId = id;
        protectionView.status = status;
        protectionView.triggerBountyAssets = triggerBountyAssets;
        protectionView.takeProfitTriggerPrice = takeProfitTriggerPrice;
        protectionView.stopLossTriggerPrice = stopLossTriggerPrice;
    }

    function activePositionProtectionId(address) external view returns (uint64) {
        return activeId;
    }

    function getPositionProtection(uint64)
        external
        view
        returns (IReviewProtectionBook.PositionProtectionView memory)
    {
        return protectionView;
    }
}

contract MockReviewClearinghouse {
    uint256 public freeBuyingPower = 10_000_000_000;

    function setFreeBuyingPower(uint256 amount) external {
        freeBuyingPower = amount;
    }

    function getFreeBuyingPowerAssets(address) external view returns (uint256) {
        return freeBuyingPower;
    }
}

contract MockReviewHousePool {
    uint256 public totalAssets = 1_000_000_000_000;
}

contract MockReviewOracle {
    uint256 public latestPrice = 100_000_000;

    function setLatestPrice(uint256 price) external {
        latestPrice = price;
    }

    function getLatestPrice() external view returns (uint256) {
        return latestPrice;
    }
}

contract MockReviewEngineLens is IPerpsMaxOpenLens {
    uint256 public reserve = 1_200_000_000;
    uint256 public fee = 500_000;
    uint256 public maxSize = 5_000e18;
    uint256 public existingSize;
    int256 public existingEquity;
    uint256 public highPriceThreshold;
    int256 public highPriceExistingEquity;
    uint256 public feeBps;
    int256 public vpi;
    bool public populateStandalone;
    uint256 public bandCapacityPriceAbove;
    uint256 public bandCapacityMaxSize;
    uint8 public bandCapacityReason;

    function setBandCapacityLimit(uint256 priceAbove, uint256 maxSize_, uint8 reason) external {
        bandCapacityPriceAbove = priceAbove;
        bandCapacityMaxSize = maxSize_;
        bandCapacityReason = reason;
    }

    function configureStandalone(
        uint256 maxSize_,
        uint256 existingSize_,
        int256 existingEquity_,
        uint256 reserve_,
        uint256 fee_,
        uint256 feeBps_,
        int256 vpi_,
        uint256 highPriceThreshold_,
        int256 highPriceExistingEquity_
    ) external {
        maxSize = maxSize_;
        existingSize = existingSize_;
        existingEquity = existingEquity_;
        reserve = reserve_;
        fee = fee_;
        feeBps = feeBps_;
        vpi = vpi_;
        highPriceThreshold = highPriceThreshold_;
        highPriceExistingEquity = highPriceExistingEquity_;
        populateStandalone = true;
    }

    function quoteMaxOpen(address, uint8, uint256 marginDelta, uint256 oraclePrice)
        external
        view
        returns (MaxOpenQuote memory quote)
    {
        quote.maxSizeDelta = maxSize;
        quote.preview = _preview(maxSize, marginDelta, oraclePrice);
    }

    function previewOpen(address, uint8, uint256 sizeDelta, uint256 marginDelta, uint256 oraclePrice)
        external
        view
        returns (OpenPreview memory)
    {
        return _preview(sizeDelta, marginDelta, oraclePrice);
    }

    function _preview(uint256 sizeDelta, uint256 marginDelta, uint256 oraclePrice)
        private
        view
        returns (OpenPreview memory p)
    {
        p.sizeDelta = sizeDelta;
        p.marginDeltaAssets = marginDelta;
        p.executionPrice = oraclePrice;
        p.postSize = sizeDelta + existingSize;
        if (bandCapacityReason != 0 && oraclePrice > bandCapacityPriceAbove && sizeDelta > bandCapacityMaxSize) {
            p.valid = false;
            p.invalidReason = bandCapacityReason;
            return p;
        }
        uint256 notional = (sizeDelta / 1e20) * oraclePrice + ((sizeDelta % 1e20) * oraclePrice) / 1e20;
        uint256 execFee = populateStandalone && feeBps > 0 ? (notional * feeBps) / 10_000 : fee;
        uint256 posVpi = vpi > 0 ? uint256(vpi) : 0;
        if (marginDelta <= reserve + execFee + posVpi) {
            p.valid = false;
            p.invalidReason = 9;
            return p;
        }
        p.valid = true;
        if (populateStandalone) {
            p.notionalAssets = notional;
            p.executionFeeAssets = execFee;
            p.vpiAssets = vpi;
        }
        int256 baseEquity =
            highPriceThreshold != 0 && oraclePrice > highPriceThreshold ? highPriceExistingEquity : existingEquity;
        p.postMarginAssets = marginDelta - reserve - execFee - posVpi;
        p.postEquityAssets = baseEquity + int256(p.postMarginAssets);
    }
}

contract MockReviewEvaluator is IReviewPolicyEvaluator {
    uint256 public reserve = 1_200_000_000;
    uint256 public extraDrag = 500_000;
    uint256 public existingSize;
    int256 public existingEquity;

    function configure(uint256 existingSize_, int256 existingEquity_, uint256 reserve_, uint256 extraDrag_) external {
        existingSize = existingSize_;
        existingEquity = existingEquity_;
        reserve = reserve_;
        extraDrag = extraDrag_;
    }

    function assessOrder(
        address,
        PolicyOrder memory order,
        address,
        uint256 currentOraclePrice,
        uint256,
        ReviewExecutionBounds memory,
        uint256
    ) external view returns (ReviewExecutionAssessment memory a) {
        a.mode = 1;
        a.postPositionSize = order.sizeDelta + existingSize;
        a.postPositionMarginAssets = order.marginDelta;
        int256 eq = existingEquity + int256(order.marginDelta) - int256(reserve) - int256(extraDrag);
        a.postPositionEquityAssets = eq;
        uint256 notional = (a.postPositionSize / 1e20) * currentOraclePrice
            + ((a.postPositionSize % 1e20) * currentOraclePrice) / 1e20;
        a.executionNotionalAssets = notional;
        a.postLeverageBps = eq > 0 ? (notional * 10_000 + uint256(eq) - 1) / uint256(eq) : type(uint256).max;
    }
}

contract MockReviewClosePreview is IReviewClosePreview {
    error OrderRouter__ProtectionActive();

    address public protectionBook;
    uint64 public replayId;
    uint256 public carry = 123_456;

    function wire(address protectionBook_) external {
        protectionBook = protectionBook_;
    }

    function setReplayId(uint64 id) external {
        replayId = id;
    }

    function previewClose(address, address account, ReviewOrderRequestV3 memory req, address, uint256)
        external
        view
        returns (ClosePreview memory p)
    {
        if (protectionBook != address(0) && IReviewProtectionBook(protectionBook).activePositionProtectionId(account) != 0) {
            revert OrderRouter__ProtectionActive();
        }
        p.replayOrderId = replayId;
        p.commitmentCarryAssets = carry;
        p.assessment.mode = 1;
        p.assessment.postPositionSize = req.sizeDelta;
        p.assessment.postPositionEquityAssets = 100_000_000;
        p.assessment.postLeverageBps = 10_000;
    }

    function previewClose(
        address,
        IReviewPolicyEvaluator.PolicyOrder memory order,
        address,
        uint256,
        ReviewExecutionBounds memory
    ) external view returns (ClosePreview memory p) {
        require(order.isClose && order.marginDelta == 0 && order.orderId == 0, "Invalid PolicyOrder close");
        require(order.commitTime == uint64(block.timestamp) && order.commitBlock == uint64(block.number), "Commit stamp");
        p.commitmentCarryAssets = carry;
        p.assessment.mode = 1;
        p.assessment.postPositionSize = order.sizeDelta;
        p.assessment.postPositionEquityAssets = 100_000_000;
        p.assessment.postLeverageBps = 10_000;
    }
}

contract PerpsOrderReviewHelperTest {
    Vm private constant vm = Vm(address(uint160(uint256(keccak256("hevm cheat code")))));
    bytes32 private constant TYPEHASH = keccak256("PletherOrderIntentV3");

    PerpsOrderReviewHelperCallable private helper;
    MockReviewRouter private router;
    MockReviewLifecycleBook private lifecycle;
    MockReviewEngine private engine;
    MockReviewPublicLens private publicLens;
    MockReviewProtectionBook private protection;
    MockReviewClearinghouse private clearinghouse;
    MockReviewHousePool private pool;
    MockReviewOracle private oracle;
    MockReviewEngineLens private engineLens;
    MockReviewEvaluator private evaluator;
    MockReviewClosePreview private closePreview;

    function setUp() public {
        vm.chainId(421614);
        vm.roll(302_300_000);
        vm.warp(2_000_000_000);
        helper = new PerpsOrderReviewHelperCallable();
        router = new MockReviewRouter();
        lifecycle = new MockReviewLifecycleBook();
        engine = new MockReviewEngine();
        publicLens = new MockReviewPublicLens();
        protection = new MockReviewProtectionBook();
        clearinghouse = new MockReviewClearinghouse();
        pool = new MockReviewHousePool();
        oracle = new MockReviewOracle();
        engineLens = new MockReviewEngineLens();
        evaluator = new MockReviewEvaluator();
        closePreview = new MockReviewClosePreview();

        router.wire(address(engine), address(lifecycle), address(evaluator), address(protection));
        lifecycle.wire(address(router), address(engine), address(clearinghouse), address(pool), TYPEHASH);
        engine.wire(address(clearinghouse), address(pool));
        publicLens.wire(address(engine), address(router), address(pool));
        protection.wire(address(router));
        closePreview.wire(address(protection));
    }

    function _cfg() private view returns (PerpsOrderReviewHelperCore.DeploymentConfig memory) {
        return PerpsOrderReviewHelperCore.DeploymentConfig({
            expectedChainId: 421614,
            intentTypehash: TYPEHASH,
            orderRouter: address(router),
            orderLifecycleBook: address(lifecycle),
            cfdEngine: address(engine),
            marginClearinghouse: address(clearinghouse),
            housePool: address(pool),
            policyEvaluator: address(evaluator),
            positionProtectionBook: address(protection),
            perpsPublicLens: address(publicLens),
            cfdEngineLens: address(engineLens),
            pletherOracle: address(oracle),
            closePreview: address(closePreview),
            closePreviewCodeHash: address(closePreview).codehash,
            protectionBookCodeHash: address(protection).codehash,
            orderRouterCodeHash: address(router).codehash,
            orderLifecycleBookCodeHash: address(lifecycle).codehash
        });
    }

    function _openInput(bool maxSize, bool hasProtection) private view returns (PerpsOrderReviewHelperCore.OrderInput memory) {
        return PerpsOrderReviewHelperCore.OrderInput({
            account: address(this),
            clientOrderId: bytes32(uint256(0x33)),
            side: 1,
            sizeDelta: 5_000e18,
            marginDelta: 0,
            slippageBps: 10,
            unlimitedSlippage: false,
            targetPriceUp: true,
            isClose: false,
            hasProtection: hasProtection,
            maxSize: maxSize,
            selectedMaxLeverageBps: 50_000
        });
    }

    function test_ManualOpenQuotesReservesAndAdverseTargetPriceInOneCall() public view {
        PerpsOrderReviewHelperCore.ReviewOutput memory out = helper.reviewOrder(_cfg(), _openInput(false, false));
        require(out.reviewedBlockNumber == 302_300_000, "Block number");
        require(out.targetPrice == 100_100_000, "Short +0.1% target price");
        require(out.reviewedMarginDelta == 2_201_500_000, "Reserve + fee + adverse price margin");
        require(out.executionMode == 1 && out.bounds.allowedExecutionModes == 1, "Pinned live mode");
        require(out.finalAssessments.length == 3, "Three price points assessed");
    }

    function test_ProtectedOpenVerifiesCodeHashesAndReadsTriggerBounty() public view {
        PerpsOrderReviewHelperCore.ReviewOutput memory out = helper.reviewOrder(_cfg(), _openInput(false, true));
        require(out.protectionTriggerBountyAssets == 200_000, "Reads trigger bounty");
    }

    function test_MaxSizeOpenReturnsConstrainedSizeInOneCall() public view {
        PerpsOrderReviewHelperCore.ReviewOutput memory out = helper.reviewOrder(_cfg(), _openInput(true, false));
        require(out.reviewedSizeDelta == 5_000e18, "Fits within budget and 5x leverage");
        require(out.finalAssessments.length == 3, "Three price points assessed");
    }

    function test_CloseReviewReturnsCarryAndAssessments() public view {
        PerpsOrderReviewHelperCore.OrderInput memory input = _openInput(false, false);
        input.isClose = true;
        input.targetPriceUp = false;
        PerpsOrderReviewHelperCore.ReviewOutput memory out = helper.reviewOrder(_cfg(), input);
        require(out.commitmentCarryAssets == 123_456, "Reads close commitment carry");
        require(out.reviewedMarginDelta == 0 && out.executionBountyAssets == 0, "Zero margin/bounty on close");
        require(out.finalAssessments.length == 3, "Three close prices assessed");
    }

    function test_RejectsBindingMismatch() public {
        router.setEngine(address(0xdead));
        vm.expectRevert(
            abi.encodeWithSelector(
                PerpsOrderReviewHelperCore.ReviewHelper__BindingMismatch.selector, uint8(1), address(engine), address(0xdead)
            )
        );
        helper.reviewOrder(_cfg(), _openInput(false, false));
    }

    function test_RejectsOppositeSidePositionConflict() public {
        publicLens.setPosition(true, 0);
        vm.expectRevert(PerpsOrderReviewHelperCore.ReviewHelper__PositionConflict.selector);
        helper.reviewOrder(_cfg(), _openInput(false, false));
    }

    function test_RejectsActiveProtection() public {
        protection.setActiveId(42);
        vm.expectRevert(
            abi.encodeWithSelector(PerpsOrderReviewHelperCore.ReviewHelper__ActiveProtectionExists.selector, uint64(42))
        );
        helper.reviewOrder(_cfg(), _openInput(false, false));
    }

    function test_CloseWithArmedProtectionReturnsCancelProtectionFields() public {
        publicLens.setPosition(true, 1, 5_000e18);
        protection.setProtection(7, 2, 250_000, 90_000_000, 110_000_000);
        PerpsOrderReviewHelperCore.OrderInput memory input = _openInput(false, false);
        input.isClose = true;
        input.targetPriceUp = false;
        PerpsOrderReviewHelperCore.ReviewOutput memory out = helper.reviewOrder(_cfg(), input);
        require(out.cancelProtectionId == 7, "Cancel protection ID");
        require(out.cancelProtectionTriggerBountyAssets == 250_000, "Cancel protection bounty");
        require(out.cancelProtectionTakeProfitTriggerPrice == 90_000_000, "Cancel protection TP");
        require(out.cancelProtectionStopLossTriggerPrice == 110_000_000, "Cancel protection SL");
        require(out.commitmentCarryAssets == 123_456, "Reads close commitment carry");
        require(out.finalAssessments.length == 3, "Three close prices assessed");
    }

    function test_CloseWithArmedProtectionRejectsReplayClientIntent() public {
        publicLens.setPosition(true, 1, 5_000e18);
        protection.setProtection(7, 2, 250_000, 90_000_000, 110_000_000);
        lifecycle.setExistingOrderId(99);
        PerpsOrderReviewHelperCore.OrderInput memory input = _openInput(false, false);
        input.isClose = true;
        vm.expectRevert(
            abi.encodeWithSelector(PerpsOrderReviewHelperCore.ReviewHelper__CloseReplayExists.selector, uint64(99))
        );
        helper.reviewOrder(_cfg(), input);
    }

    function test_CloseWithArmedProtectionRejectsPartialClose() public {
        publicLens.setPosition(true, 1, 5_000e18);
        protection.setProtection(7, 2, 250_000, 90_000_000, 110_000_000);
        PerpsOrderReviewHelperCore.OrderInput memory input = _openInput(false, false);
        input.isClose = true;
        input.sizeDelta = 2_500e18;
        vm.expectRevert(
            abi.encodeWithSelector(
                PerpsOrderReviewHelperCore.ReviewHelper__ActiveProtectionRequiresFullClose.selector, uint64(7)
            )
        );
        helper.reviewOrder(_cfg(), input);
    }

    function test_CloseWithTriggeredOrLatchedProtectionReverts() public {
        publicLens.setPosition(true, 1, 5_000e18);
        protection.setProtection(7, 3, 250_000, 90_000_000, 110_000_000);
        PerpsOrderReviewHelperCore.OrderInput memory input = _openInput(false, false);
        input.isClose = true;
        vm.expectRevert(
            abi.encodeWithSelector(
                PerpsOrderReviewHelperCore.ReviewHelper__ActiveProtectionTriggered.selector, uint64(7)
            )
        );
        helper.reviewOrder(_cfg(), input);

        protection.setProtection(7, 8, 250_000, 90_000_000, 110_000_000);
        vm.expectRevert(
            abi.encodeWithSelector(
                PerpsOrderReviewHelperCore.ReviewHelper__ActiveProtectionTriggered.selector, uint64(7)
            )
        );
        helper.reviewOrder(_cfg(), input);
    }

    function test_CloseWithArmedProtectionAndPendingOrdersReverts() public {
        publicLens.setPosition(true, 1, 5_000e18);
        publicLens.setPendingCount(1);
        protection.setProtection(7, 2, 250_000, 90_000_000, 110_000_000);
        PerpsOrderReviewHelperCore.OrderInput memory input = _openInput(false, false);
        input.isClose = true;
        vm.expectRevert(
            abi.encodeWithSelector(
                PerpsOrderReviewHelperCore.ReviewHelper__ActiveProtectionPendingOrders.selector, uint64(7)
            )
        );
        helper.reviewOrder(_cfg(), input);
    }

    function test_CloseWithArmedProtectionVerifiesProtectionCodeHash() public {
        publicLens.setPosition(true, 1, 5_000e18);
        protection.setProtection(7, 2, 250_000, 90_000_000, 110_000_000);
        PerpsOrderReviewHelperCore.DeploymentConfig memory cfg = _cfg();
        cfg.protectionBookCodeHash = bytes32(uint256(0xbad));
        PerpsOrderReviewHelperCore.OrderInput memory input = _openInput(false, false);
        input.isClose = true;
        vm.expectRevert(
            abi.encodeWithSelector(PerpsOrderReviewHelperCore.ReviewHelper__CodeHashMismatch.selector, uint8(2))
        );
        helper.reviewOrder(cfg, input);
    }

    function test_RejectsCloseCodeHashMismatch() public {
        PerpsOrderReviewHelperCore.DeploymentConfig memory cfg = _cfg();
        cfg.closePreviewCodeHash = bytes32(uint256(0xbad));
        PerpsOrderReviewHelperCore.OrderInput memory input = _openInput(false, false);
        input.isClose = true;
        vm.expectRevert(
            abi.encodeWithSelector(PerpsOrderReviewHelperCore.ReviewHelper__CodeHashMismatch.selector, uint8(1))
        );
        helper.reviewOrder(cfg, input);
    }

    function test_RejectsCloseReplayOrder() public {
        closePreview.setReplayId(99);
        PerpsOrderReviewHelperCore.OrderInput memory input = _openInput(false, false);
        input.isClose = true;
        vm.expectRevert(
            abi.encodeWithSelector(PerpsOrderReviewHelperCore.ReviewHelper__CloseReplayExists.selector, uint64(99))
        );
        helper.reviewOrder(_cfg(), input);
    }

    function test_ConstructorReturnDeploylessEncodingMatchesCallable() public {
        PerpsOrderReviewHelperCore.DeploymentConfig memory cfg = _cfg();
        PerpsOrderReviewHelperCore.OrderInput memory input = _openInput(false, false);
        PerpsOrderReviewHelperCore.ReviewOutput memory expected = helper.reviewOrder(cfg, input);
        address deployed = address(new PerpsOrderReviewHelper(cfg, input));
        bytes memory raw = deployed.code;
        PerpsOrderReviewHelperCore.ReviewOutput memory decoded =
            abi.decode(raw, (PerpsOrderReviewHelperCore.ReviewOutput));
        require(decoded.reviewedBlockNumber == expected.reviewedBlockNumber, "Block parity");
        require(decoded.reviewedMarginDelta == expected.reviewedMarginDelta, "Margin parity");
        require(decoded.executionMode == expected.executionMode, "Mode parity");
        require(decoded.finalAssessments.length == expected.finalAssessments.length, "Assessments parity");
    }

    function test_ManualIncreaseFundsStandaloneOpenMarginAcrossCommitToleranceBand() public {
        uint256 existingSize = 3_300_000e18;
        uint256 sizeDelta = 79_500e18;
        uint256 currentPrice = 93_808_834;
        uint256 highPrice = 94_043_357;

        publicLens.setPosition(true, 0, existingSize);
        oracle.setLatestPrice(currentPrice);
        engine.setMarkAndTolerance(currentPrice, 25);
        engine.setRiskPolicy(15, 30, 200, 1_000_000, 10, false);
        clearinghouse.setFreeBuyingPower(973_566_925);
        engineLens.configureStandalone(
            7_188 * 100e18, existingSize, 106_054_920_000, 73_238_153, 0, 4, 2_889_394, currentPrice, 98_465_000_000
        );
        evaluator.configure(existingSize, 106_054_920_000, 73_238_153, 32_720_603);

        PerpsOrderReviewHelperCore.OrderInput memory input = _openInput(false, false);
        input.side = 0;
        input.sizeDelta = sizeDelta;
        input.slippageBps = 25;
        input.targetPriceUp = false;
        input.selectedMaxLeverageBps = 300_000;

        PerpsOrderReviewHelperCore.ReviewOutput memory out = helper.reviewOrder(_cfg(), input);
        uint256 highNotional = 795 * highPrice;
        uint256 expectedHighStandalone = (highNotional * 4) / 10_000 + 2_889_394 + (highNotional * 10) / 10_000
            + (highNotional * 30) / 10_000 + 1;
        require(out.reviewedMarginDelta == expectedHighStandalone, "Must fund highPrice standalone floor");
    }

    function test_ManualOpenAppliesFadMarginBpsDuringFadWindow() public {
        uint256 existingSize = 2_000_000e18;
        publicLens.setPosition(true, 0, existingSize);
        engine.setMarkAndTolerance(100_000_000, 0);
        engine.setRiskPolicy(15, 30, 200, 1_000_000, 10, true);
        clearinghouse.setFreeBuyingPower(500_000_000);
        engineLens.configureStandalone(500 * 100e18, existingSize, 200_000_000_000, 1_000_000, 10_000_000, 0, 0, 0, 0);
        evaluator.configure(existingSize, 200_000_000_000, 1_000_000, 10_000_000);

        PerpsOrderReviewHelperCore.OrderInput memory input = _openInput(false, false);
        input.side = 0;
        input.sizeDelta = 10_000e18;
        input.slippageBps = 0;
        input.targetPriceUp = false;
        input.selectedMaxLeverageBps = 330_000;

        PerpsOrderReviewHelperCore.ReviewOutput memory out = helper.reviewOrder(_cfg(), input);
        require(out.reviewedMarginDelta == 220_000_001, "FAD 200 bps floor applied");
    }

    function test_ManualOpenRevertsWithCode6WhenBudgetBelowStandaloneFloor() public {
        uint256 existingSize = 2_000_000e18;
        publicLens.setPosition(true, 0, existingSize);
        engine.setMarkAndTolerance(100_000_000, 0);
        engine.setRiskPolicy(15, 30, 200, 1_000_000, 10, false);
        clearinghouse.setFreeBuyingPower(210_000_000);
        engineLens.configureStandalone(500 * 100e18, existingSize, 200_000_000_000, 1_000_000, 10_000_000, 0, 0, 0, 0);
        evaluator.configure(existingSize, 200_000_000_000, 1_000_000, 10_000_000);

        PerpsOrderReviewHelperCore.OrderInput memory input = _openInput(false, false);
        input.side = 0;
        input.sizeDelta = 50_000e18;
        input.slippageBps = 0;
        input.targetPriceUp = false;
        input.selectedMaxLeverageBps = 330_000;

        vm.expectRevert(
            abi.encodeWithSelector(PerpsOrderReviewHelperCore.ReviewHelper__OpenPreviewInvalid.selector, uint8(6))
        );
        helper.reviewOrder(_cfg(), input);
    }

    function test_MaxSizeOpenCapsByStandaloneFundingAcrossToleranceBandAndTargetPrice() public {
        uint256 existingSize = 3_300_000e18;
        publicLens.setPosition(true, 1, existingSize);
        engine.setMarkAndTolerance(100_000_000, 25);
        engine.setRiskPolicy(15, 30, 200, 1_000_000, 10, false);
        clearinghouse.setFreeBuyingPower(100_202_000);
        engineLens.configureStandalone(500 * 100e18, existingSize, 200_000_000_000, 1_000_000, 0, 4, 0, 0, 0);
        evaluator.configure(existingSize, 200_000_000_000, 1_000_000, 0);

        PerpsOrderReviewHelperCore.OrderInput memory narrowInput = _openInput(true, false);
        narrowInput.side = 1;
        narrowInput.slippageBps = 25;
        narrowInput.targetPriceUp = true;
        narrowInput.selectedMaxLeverageBps = 330_000;
        PerpsOrderReviewHelperCore.ReviewOutput memory narrowOut = helper.reviewOrder(_cfg(), narrowInput);
        require(narrowOut.reviewedSizeDelta > 0 && narrowOut.reviewedSizeDelta < 500 * 100e18, "Capped by standalone");

        PerpsOrderReviewHelperCore.OrderInput memory wideInput = narrowInput;
        wideInput.slippageBps = 200; // +2% target price > +0.25% commit tolerance band
        PerpsOrderReviewHelperCore.ReviewOutput memory wideOut = helper.reviewOrder(_cfg(), wideInput);
        require(wideOut.reviewedSizeDelta < narrowOut.reviewedSizeDelta, "Higher Short target price trims Max size");
    }

    function test_OpenTargetPriceRespectsLastMarkToleranceBandWhenOracleTicksFavorably() public {
        engine.setMarkAndTolerance(100_000_000, 25);

        // Long: oracle ticked 10 ticks above lastMarkPrice; raw currentPrice - 25 bps would exceed lowPrice.
        oracle.setLatestPrice(100_000_010);
        PerpsOrderReviewHelperCore.OrderInput memory longInput = _openInput(false, false);
        longInput.side = 0;
        longInput.slippageBps = 25;
        longInput.targetPriceUp = false;
        PerpsOrderReviewHelperCore.ReviewOutput memory longOut = helper.reviewOrder(_cfg(), longInput);
        require(longOut.targetPrice == 99_750_000, "Long targetPrice clamped to lastMark lowPrice");

        // Short: oracle ticked 10 ticks below lastMarkPrice; raw currentPrice + 25 bps would fall below highPrice.
        oracle.setLatestPrice(99_999_990);
        PerpsOrderReviewHelperCore.OrderInput memory shortInput = _openInput(false, false);
        shortInput.side = 1;
        shortInput.slippageBps = 25;
        shortInput.targetPriceUp = true;
        PerpsOrderReviewHelperCore.ReviewOutput memory shortOut = helper.reviewOrder(_cfg(), shortInput);
        require(shortOut.targetPrice == 100_250_000, "Short targetPrice clamped to lastMark highPrice");

        // When oracle ticks adversely (Long oracle below lastMark), keep the wider currentPrice-derived target.
        oracle.setLatestPrice(99_900_000);
        PerpsOrderReviewHelperCore.ReviewOutput memory adverseLongOut = helper.reviewOrder(_cfg(), longInput);
        require(adverseLongOut.targetPrice == 99_650_250, "Adverse Long targetPrice stays anchored to currentPrice");

        // When caller passes slippage below minOpenSlippageToleranceBps, do not silently widen.
        oracle.setLatestPrice(100_000_010);
        longInput.slippageBps = 10;
        PerpsOrderReviewHelperCore.ReviewOutput memory tightLongOut = helper.reviewOrder(_cfg(), longInput);
        require(tightLongOut.targetPrice == 99_900_009, "Tight slippage below min is not silently widened");
    }

    function test_MaxSizeOpenShrinksWhenHighPriceHitsSkewCap() public {
        uint256 price = 100_000_000;
        oracle.setLatestPrice(price);
        engine.setMarkAndTolerance(price, 5);
        engine.setRiskPolicy(10, 30, 200, 1_000_000, 10, false);
        clearinghouse.setFreeBuyingPower(100_000_000_000);
        engineLens.configureStandalone(500 * 100e18, 0, 100_000_000_000, 1_000_000, 0, 4, 0, 0, 0);
        engineLens.setBandCapacityLimit(price, 320 * 100e18, 4);
        evaluator.configure(0, 100_000_000_000, 1_000_000, 0);

        PerpsOrderReviewHelperCore.OrderInput memory input = _openInput(true, false);
        input.side = 0;
        input.slippageBps = 50;
        input.targetPriceUp = false;
        input.selectedMaxLeverageBps = 330_000;

        PerpsOrderReviewHelperCore.ReviewOutput memory out = helper.reviewOrder(_cfg(), input);
        require(out.reviewedSizeDelta == 320 * 100e18, "Trimmed cleanly to highPrice skew cap");
    }

    function test_MaxSizeOpenRevertsWithMaxSizeInvalid4WhenNoLotFitsBandSkewCap() public {
        uint256 price = 100_000_000;
        oracle.setLatestPrice(price);
        engine.setMarkAndTolerance(price, 5);
        engine.setRiskPolicy(10, 30, 200, 1_000_000, 10, false);
        clearinghouse.setFreeBuyingPower(100_000_000_000);
        engineLens.configureStandalone(500 * 100e18, 0, 100_000_000_000, 1_000_000, 0, 4, 0, 0, 0);
        engineLens.setBandCapacityLimit(price, 0, 4);
        evaluator.configure(0, 100_000_000_000, 1_000_000, 0);

        PerpsOrderReviewHelperCore.OrderInput memory input = _openInput(true, false);
        input.side = 0;
        input.slippageBps = 50;
        input.targetPriceUp = false;
        input.selectedMaxLeverageBps = 330_000;

        vm.expectRevert(
            abi.encodeWithSelector(PerpsOrderReviewHelperCore.ReviewHelper__MaxSizeInvalid.selector, uint8(4))
        );
        helper.reviewOrder(_cfg(), input);
    }
}
