// SPDX-License-Identifier: AGPL-3.0-only
pragma solidity 0.8.39;

import {IPerpsMaxOpenLens} from "../PerpsMaxOpenQuoter.sol";
import {
    IReviewClosePreview,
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

    function wire(address router_, address engine_, address clearinghouse_, address pool_, bytes32 typehash_) external {
        ROUTER = router_;
        ENGINE = engine_;
        CLEARINGHOUSE = clearinghouse_;
        HOUSE_POOL = pool_;
        INTENT_TYPEHASH = typehash_;
    }
}

contract MockReviewEngine {
    address public clearinghouse;
    address public pool;
    uint256 public lastMarkPrice = 100_000_000;
    uint256 public CAP_PRICE = 200_000_000;

    function wire(address clearinghouse_, address pool_) external {
        clearinghouse = clearinghouse_;
        pool = pool_;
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

    function getLatestPrice() external view returns (uint256) {
        return latestPrice;
    }
}

contract MockReviewEngineLens is IPerpsMaxOpenLens {
    uint256 public reserve = 1_200_000_000;
    uint256 public fee = 500_000;
    uint256 public maxSize = 5_000e18;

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
        p.postSize = sizeDelta;
        if (marginDelta <= reserve + fee) {
            p.valid = false;
            p.invalidReason = 9;
            return p;
        }
        p.valid = true;
        p.postEquityAssets = int256(marginDelta - reserve - fee);
        p.postMarginAssets = marginDelta - reserve - fee;
    }
}

contract MockReviewEvaluator is IReviewPolicyEvaluator {
    uint256 public reserve = 1_200_000_000;
    uint256 public extraDrag = 500_000;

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
        a.postPositionSize = order.sizeDelta;
        a.postPositionMarginAssets = order.marginDelta;
        int256 eq = int256(order.marginDelta) - int256(reserve) - int256(extraDrag);
        a.postPositionEquityAssets = eq;
        uint256 notional = order.sizeDelta * currentOraclePrice / 1e20;
        a.executionNotionalAssets = notional;
        a.postLeverageBps = eq > 0 ? (notional * 10_000 + uint256(eq) - 1) / uint256(eq) : type(uint256).max;
    }
}

contract MockReviewClosePreview is IReviewClosePreview {
    uint64 public replayId;
    uint256 public carry = 123_456;

    function setReplayId(uint64 id) external {
        replayId = id;
    }

    function previewClose(address, address, ReviewOrderRequestV3 memory req, address, uint256)
        external
        view
        returns (ClosePreview memory p)
    {
        p.replayOrderId = replayId;
        p.commitmentCarryAssets = carry;
        p.assessment.mode = 1;
        p.assessment.postPositionSize = req.sizeDelta;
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
}
