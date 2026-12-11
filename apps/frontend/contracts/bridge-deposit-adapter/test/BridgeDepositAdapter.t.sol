// SPDX-License-Identifier: AGPL-3.0-only
pragma solidity 0.8.39;

import {BridgeDepositAdapter, IERC20Minimal, IMarginClearinghouse} from "../src/BridgeDepositAdapter.sol";

interface Vm {
    struct Log {
        bytes32[] topics;
        bytes data;
        address emitter;
    }

    function prank(address sender) external;
    function expectRevert(bytes4 selector) external;
    function expectRevert(bytes calldata revertData) external;
    function recordLogs() external;
    function getRecordedLogs() external returns (Log[] memory entries);
    function deal(address who, uint256 newBalance) external;
}

contract MockUsdg is IERC20Minimal {
    mapping(address => uint256) public override balanceOf;
    mapping(address => mapping(address => uint256)) public override allowance;
    bool public failApprove;
    bool public failTransferFrom;
    address public reenterTarget;
    address public reenterBeneficiary;

    event Transfer(address indexed from, address indexed to, uint256 value);
    event Approval(address indexed owner, address indexed spender, uint256 value);

    function mint(address to, uint256 amount) external {
        balanceOf[to] += amount;
        emit Transfer(address(0), to, amount);
    }

    function setFailApprove(bool value) external {
        failApprove = value;
    }

    function setFailTransferFrom(bool value) external {
        failTransferFrom = value;
    }

    function setReenter(address target, address beneficiary) external {
        reenterTarget = target;
        reenterBeneficiary = beneficiary;
    }

    function approve(address spender, uint256 value) external override returns (bool) {
        if (failApprove) return false;
        allowance[msg.sender][spender] = value;
        emit Approval(msg.sender, spender, value);
        return true;
    }

    function transfer(address to, uint256 value) external returns (bool) {
        require(balanceOf[msg.sender] >= value, "INSUFFICIENT_BALANCE");
        balanceOf[msg.sender] -= value;
        balanceOf[to] += value;
        emit Transfer(msg.sender, to, value);
        return true;
    }

    function transferFrom(address from, address to, uint256 value) external override returns (bool) {
        if (failTransferFrom) return false;
        uint256 currentAllowance = allowance[from][msg.sender];
        require(currentAllowance >= value, "INSUFFICIENT_ALLOWANCE");
        require(balanceOf[from] >= value, "INSUFFICIENT_BALANCE");
        if (currentAllowance != type(uint256).max) {
            allowance[from][msg.sender] = currentAllowance - value;
        }
        balanceOf[from] -= value;
        balanceOf[to] += value;
        emit Transfer(from, to, value);

        if (reenterTarget != address(0)) {
            address target = reenterTarget;
            address beneficiary = reenterBeneficiary;
            reenterTarget = address(0);
            BridgeDepositAdapter(target).deposit(beneficiary, 1);
        }
        return true;
    }
}

contract MockMarginClearinghouse is IMarginClearinghouse {
    address public immutable override settlementAsset;
    mapping(address => uint256) public marginBalance;
    bool public paused;
    uint256 public partialPullBps = 10_000;

    event Deposit(address indexed account, address indexed asset, uint256 amount);
    event DepositFor(address indexed payer, address indexed account, uint256 amount);

    error ClearinghousePaused();

    constructor(address asset_) {
        settlementAsset = asset_;
    }

    function setPaused(bool value) external {
        paused = value;
    }

    function setPartialPullBps(uint256 bps) external {
        partialPullBps = bps;
    }

    function depositFor(address account, uint256 amount) external override {
        if (paused) revert ClearinghousePaused();
        uint256 pullAmount = (amount * partialPullBps) / 10_000;
        require(IERC20Minimal(settlementAsset).transferFrom(msg.sender, address(this), pullAmount), "TRANSFER_FAILED");
        marginBalance[account] += pullAmount;
        // Emit Deposit and DepositFor consecutively after Transfer, matching Core v2.3.0
        // and backend DivisionsFunding.hs receipt-bound payer proof expectations.
        emit Deposit(account, settlementAsset, pullAmount);
        emit DepositFor(msg.sender, account, pullAmount);
    }
}

/// @notice Mimics LI.FI Executor + LibSwap.swap behavior:
///         holds actual swapped USDG, calls maxApproveERC20(adapter), then calls adapter.
contract MockLifiExecutor {
    function executeAdapterCall(
        address usdg,
        address adapter,
        bytes calldata callData
    ) external returns (bool ok, bytes memory ret) {
        IERC20Minimal(usdg).approve(adapter, type(uint256).max);
        (ok, ret) = adapter.call(callData);
    }
}

contract BridgeDepositAdapterTest {
    Vm private constant vm = Vm(address(uint160(uint256(keccak256("hevm cheat code")))));

    address private constant TRADING_ACCOUNT = address(0xa11ce00000000000000000000000000000000001);
    address private constant OWNER_EOA = address(0x0B0B000000000000000000000000000000000002);
    address private constant ATTACKER = address(0xbad0000000000000000000000000000000000003);

    MockUsdg private usdg;
    MockMarginClearinghouse private clearinghouse;
    BridgeDepositAdapter private adapter;
    MockLifiExecutor private executor;

    function setUp() public {
        usdg = new MockUsdg();
        clearinghouse = new MockMarginClearinghouse(address(usdg));
        adapter = new BridgeDepositAdapter(address(usdg), address(clearinghouse));
        executor = new MockLifiExecutor();
    }

    function testSelectorMatchesWorkerEncoding() public pure {
        // apps/frontend/public/_worker.js encodes deposit(address,uint256) with selector 0x47e7ef24.
        assert(BridgeDepositAdapter.deposit.selector == bytes4(0x47e7ef24));
    }

    function testConstructorRejectsInvalidArguments() public {
        vm.expectRevert(BridgeDepositAdapter.InvalidToken.selector);
        new BridgeDepositAdapter(address(0), address(clearinghouse));

        vm.expectRevert(BridgeDepositAdapter.InvalidToken.selector);
        new BridgeDepositAdapter(OWNER_EOA, address(clearinghouse));

        vm.expectRevert(BridgeDepositAdapter.InvalidClearinghouse.selector);
        new BridgeDepositAdapter(address(usdg), address(0));

        vm.expectRevert(BridgeDepositAdapter.InvalidClearinghouse.selector);
        new BridgeDepositAdapter(address(usdg), address(usdg));

        vm.expectRevert(BridgeDepositAdapter.InvalidClearinghouse.selector);
        new BridgeDepositAdapter(address(usdg), OWNER_EOA);

        MockUsdg otherToken = new MockUsdg();
        MockMarginClearinghouse mismatchedClearinghouse = new MockMarginClearinghouse(address(otherToken));
        vm.expectRevert(
            abi.encodeWithSelector(
                BridgeDepositAdapter.SettlementAssetMismatch.selector,
                address(usdg),
                address(otherToken)
            )
        );
        new BridgeDepositAdapter(address(usdg), address(mismatchedClearinghouse));
    }

    function testLifiExecutorApprovalFlowCreditsTradingAccountAndEmitsConsecutiveLogs() public {
        uint256 swappedAmount = 99_682_215; // 99.682215 USDG (variable swap output)
        usdg.mint(address(executor), swappedAmount);

        bytes memory callData = abi.encodeWithSelector(
            BridgeDepositAdapter.deposit.selector,
            TRADING_ACCOUNT,
            uint256(1)
        );

        vm.recordLogs();
        (bool ok, bytes memory ret) = executor.executeAdapterCall(address(usdg), address(adapter), callData);
        assert(ok);
        uint256 deposited = abi.decode(ret, (uint256));
        assert(deposited == swappedAmount);

        // Zero dust left in Executor or adapter; full amount credited to counterfactual Trading Account.
        assert(usdg.balanceOf(address(executor)) == 0);
        assert(usdg.balanceOf(address(adapter)) == 0);
        assert(usdg.balanceOf(address(clearinghouse)) == swappedAmount);
        assert(clearinghouse.marginBalance(TRADING_ACCOUNT) == swappedAmount);
        assert(usdg.allowance(address(adapter), address(clearinghouse)) == 0);

        // Verify DivisionsFunding.hs consecutive log invariant:
        // Transfer(adapter -> clearinghouse), Deposit(beneficiary, usdg, amount), DepositFor(adapter, beneficiary, amount)
        Vm.Log[] memory logs = vm.getRecordedLogs();
        bytes32 transferTopic = keccak256("Transfer(address,address,uint256)");
        bytes32 depositTopic = keccak256("Deposit(address,address,uint256)");
        bytes32 depositForTopic = keccak256("DepositFor(address,address,uint256)");

        bool foundConsecutiveTriple = false;
        for (uint256 i = 1; i + 1 < logs.length; ++i) {
            if (logs[i].emitter == address(clearinghouse) && logs[i].topics[0] == depositTopic) {
                Vm.Log memory prev = logs[i - 1];
                Vm.Log memory curr = logs[i];
                Vm.Log memory next = logs[i + 1];

                assert(prev.emitter == address(usdg));
                assert(prev.topics[0] == transferTopic);
                assert(prev.topics[1] == bytes32(uint256(uint160(address(adapter)))));
                assert(prev.topics[2] == bytes32(uint256(uint160(address(clearinghouse)))));
                assert(abi.decode(prev.data, (uint256)) == swappedAmount);

                assert(curr.topics[1] == bytes32(uint256(uint160(TRADING_ACCOUNT))));
                assert(curr.topics[2] == bytes32(uint256(uint160(address(usdg)))));
                assert(abi.decode(curr.data, (uint256)) == swappedAmount);

                assert(next.emitter == address(clearinghouse));
                assert(next.topics[0] == depositForTopic);
                assert(next.topics[1] == bytes32(uint256(uint160(address(adapter)))));
                assert(next.topics[2] == bytes32(uint256(uint160(TRADING_ACCOUNT))));
                assert(abi.decode(next.data, (uint256)) == swappedAmount);

                foundConsecutiveTriple = true;
                break;
            }
        }
        assert(foundConsecutiveTriple);
    }

    function testPushBasedRelayerFlowWithoutApproval() public {
        uint256 pushedAmount = 250_000_000;
        usdg.mint(address(adapter), pushedAmount);

        vm.prank(OWNER_EOA);
        uint256 deposited = adapter.deposit(TRADING_ACCOUNT, pushedAmount);
        assert(deposited == pushedAmount);
        assert(usdg.balanceOf(address(adapter)) == 0);
        assert(clearinghouse.marginBalance(TRADING_ACCOUNT) == pushedAmount);
    }

    function testExactCallerAllowanceOnlyPullsApprovedPortion() public {
        usdg.mint(OWNER_EOA, 500_000_000);
        vm.prank(OWNER_EOA);
        usdg.approve(address(adapter), 125_000_000);

        vm.prank(OWNER_EOA);
        uint256 deposited = adapter.deposit(TRADING_ACCOUNT, 125_000_000);
        assert(deposited == 125_000_000);
        assert(usdg.balanceOf(OWNER_EOA) == 375_000_000);
        assert(clearinghouse.marginBalance(TRADING_ACCOUNT) == 125_000_000);
    }

    function testAttackerCannotPullExecutorsResidualApproval() public {
        // Executor previously granted max allowance to adapter (as LibAsset.maxApproveERC20 does).
        usdg.mint(address(executor), 100_000_000);
        vm.prank(address(executor));
        usdg.approve(address(adapter), type(uint256).max);

        // Attacker calling adapter.deposit directly only checks attacker's own allowance (0) and reverts.
        vm.prank(ATTACKER);
        vm.expectRevert(
            abi.encodeWithSelector(BridgeDepositAdapter.InsufficientDepositAmount.selector, uint256(0), uint256(1))
        );
        adapter.deposit(ATTACKER, 1);

        // Executor funds remain untouched.
        assert(usdg.balanceOf(address(executor)) == 100_000_000);
        assert(clearinghouse.marginBalance(ATTACKER) == 0);
    }

    function testRevertsWhenBelowMinAmountSoReceiverCanFallback() public {
        uint256 swappedAmount = 99_000_000;
        uint256 minAmount = 99_500_000;
        usdg.mint(address(executor), swappedAmount);

        bytes memory callData = abi.encodeWithSelector(
            BridgeDepositAdapter.deposit.selector,
            TRADING_ACCOUNT,
            minAmount
        );
        (bool ok, bytes memory ret) = executor.executeAdapterCall(address(usdg), address(adapter), callData);
        assert(!ok);
        assert(
            keccak256(ret)
                == keccak256(
                    abi.encodeWithSelector(
                        BridgeDepositAdapter.InsufficientDepositAmount.selector,
                        swappedAmount,
                        minAmount
                    )
                )
        );
        // Executor still holds all USDG so LI.FI Receiver can safely forward to toFallbackAddress.
        assert(usdg.balanceOf(address(executor)) == swappedAmount);
        assert(usdg.balanceOf(address(adapter)) == 0);
    }

    function testRevertsWhenClearinghousePausedPreservingExecutorFunds() public {
        clearinghouse.setPaused(true);
        uint256 swappedAmount = 100_000_000;
        usdg.mint(address(executor), swappedAmount);

        bytes memory callData = abi.encodeWithSelector(
            BridgeDepositAdapter.deposit.selector,
            TRADING_ACCOUNT,
            uint256(1)
        );
        (bool ok, ) = executor.executeAdapterCall(address(usdg), address(adapter), callData);
        assert(!ok);
        assert(usdg.balanceOf(address(executor)) == swappedAmount);
        assert(usdg.balanceOf(address(adapter)) == 0);
        assert(clearinghouse.marginBalance(TRADING_ACCOUNT) == 0);
    }

    function testRejectsInvalidBeneficiariesAndZeroMinAmount() public {
        usdg.mint(address(adapter), 10_000_000);

        vm.expectRevert(BridgeDepositAdapter.InvalidBeneficiary.selector);
        adapter.deposit(address(0), 1);

        vm.expectRevert(BridgeDepositAdapter.InvalidBeneficiary.selector);
        adapter.deposit(address(adapter), 1);

        vm.expectRevert(BridgeDepositAdapter.InvalidBeneficiary.selector);
        adapter.deposit(address(usdg), 1);

        vm.expectRevert(BridgeDepositAdapter.InvalidBeneficiary.selector);
        adapter.deposit(address(clearinghouse), 1);

        vm.expectRevert(BridgeDepositAdapter.InvalidMinAmount.selector);
        adapter.deposit(TRADING_ACCOUNT, 0);
    }

    function testRejectsResidualBalanceAndReentrancyAndEthTransfers() public {
        // Residual balance guard if clearinghouse pulls less than deposited.
        clearinghouse.setPartialPullBps(9_000);
        usdg.mint(address(adapter), 100_000_000);
        vm.expectRevert(
            abi.encodeWithSelector(BridgeDepositAdapter.ResidualBalance.selector, uint256(10_000_000))
        );
        adapter.deposit(TRADING_ACCOUNT, 1);
        clearinghouse.setPartialPullBps(10_000);

        // Reentrancy guard.
        usdg.mint(OWNER_EOA, 50_000_000);
        vm.prank(OWNER_EOA);
        usdg.approve(address(adapter), 50_000_000);
        usdg.setReenter(address(adapter), TRADING_ACCOUNT);
        vm.prank(OWNER_EOA);
        vm.expectRevert(BridgeDepositAdapter.TokenTransferFromFailed.selector);
        adapter.deposit(TRADING_ACCOUNT, 1);

        // Native ETH rejection (no receive/fallback).
        vm.deal(OWNER_EOA, 1 ether);
        vm.prank(OWNER_EOA);
        (bool ethOk, ) = address(adapter).call{value: 0.1 ether}("");
        assert(!ethOk);
        assert(address(adapter).balance == 0);
    }

    function testFuzzVariableOutputAmounts(uint96 rawAmount, address beneficiary) public {
        if (rawAmount == 0) return;
        if (
            beneficiary == address(0)
                || beneficiary == address(adapter)
                || beneficiary == address(usdg)
                || beneficiary == address(clearinghouse)
        ) {
            return;
        }
        uint256 amount = uint256(rawAmount);
        usdg.mint(address(executor), amount);

        bytes memory callData = abi.encodeWithSelector(
            BridgeDepositAdapter.deposit.selector,
            beneficiary,
            uint256(1)
        );
        (bool ok, bytes memory ret) = executor.executeAdapterCall(address(usdg), address(adapter), callData);
        assert(ok);
        assert(abi.decode(ret, (uint256)) == amount);
        assert(usdg.balanceOf(address(executor)) == 0);
        assert(usdg.balanceOf(address(adapter)) == 0);
        assert(clearinghouse.marginBalance(beneficiary) == amount);
    }
}
