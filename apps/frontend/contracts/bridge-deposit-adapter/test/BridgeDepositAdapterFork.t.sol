// SPDX-License-Identifier: AGPL-3.0-only
pragma solidity 0.8.39;

import {BridgeDepositAdapter, IERC20Minimal, IMarginClearinghouse} from "../src/BridgeDepositAdapter.sol";

interface IForkVm {
    struct Log {
        bytes32[] topics;
        bytes data;
        address emitter;
    }

    function prank(address sender) external;
    function startPrank(address sender) external;
    function stopPrank() external;
    function record() external;
    function accesses(address target) external returns (bytes32[] memory reads, bytes32[] memory writes);
    function store(address target, bytes32 slot, bytes32 value) external;
    function recordLogs() external;
    function getRecordedLogs() external returns (Log[] memory entries);
}

interface IMarginClearinghouseLive is IMarginClearinghouse {
    function getAccountEquityAssets(address account) external view returns (uint256);
    function getFreeBuyingPowerAssets(address account) external view returns (uint256);
}

interface IERC20Transferable is IERC20Minimal {
    function transfer(address to, uint256 value) external returns (bool);
}

/// @title BridgeDepositAdapterForkTest
/// @notice Mainnet-fork integration tests against live Arbitrum One Paxos USDG and
///         Plether Core v2.3.0 MarginClearinghouse.
/// @dev Automatically no-ops when run offline without `--fork-url`.
///      Run against Arbitrum One:
///        forge test --root contracts/bridge-deposit-adapter \
///          --match-contract BridgeDepositAdapterForkTest \
///          --fork-url https://arb1.arbitrum.io/rpc -vvv
contract BridgeDepositAdapterForkTest {
    IForkVm private constant VM = IForkVm(address(uint160(uint256(keccak256("hevm cheat code")))));

    uint256 private constant ARBITRUM_ONE_CHAIN_ID = 42161;
    address private constant ARBITRUM_ONE_USDG = 0x004B506865409877C9fA29bfb1ebA929984B9bbC;
    bytes32 private constant ARBITRUM_ONE_USDG_CODEHASH =
        0x864cc9ad53b338b82da1f7cab85ab0b3d5c8861acb422b6fec63cf36234f36a6;
    address private constant ARBITRUM_ONE_MARGIN_CLEARINGHOUSE = 0x009Be4f9b826d0eF4D19975FB6c40b8b5A39AEF8;
    bytes32 private constant ARBITRUM_ONE_MARGIN_CLEARINGHOUSE_CODEHASH =
        0x2e7fea214a2d3bc3e8f19547b35768b4e01b8fa96146e8606d40ac0b62719c58;
    address private constant LIFI_ARBITRUM_EXECUTOR = 0x2dfaDAB8266483beD9Fd9A292Ce56596a2D1378D;
    bytes32 private constant DEPLOY_SALT = keccak256("plether.perps.BridgeDepositAdapter.v1.5");

    address private constant COUNTERFACTUAL_TRADING_ACCOUNT = 0xa11CE00000000000000000000000000000004216;

    function _isArbitrumOneFork() private view returns (bool) {
        return block.chainid == ARBITRUM_ONE_CHAIN_ID && ARBITRUM_ONE_USDG.code.length > 0;
    }

    function _deployForkAdapter() private returns (BridgeDepositAdapter) {
        return new BridgeDepositAdapter{salt: DEPLOY_SALT}(
            ARBITRUM_ONE_USDG,
            ARBITRUM_ONE_MARGIN_CLEARINGHOUSE
        );
    }

    /// @dev Discovers the live ERC-20 balance storage slot on the Arbitrum One USDG proxy
    ///      via Foundry's access-recording cheatcode and funds `recipient` with `amount`.
    function _dealLiveUsdg(address recipient, uint256 amount) private {
        IERC20Minimal usdg = IERC20Minimal(ARBITRUM_ONE_USDG);
        VM.record();
        uint256 before = usdg.balanceOf(recipient);
        (bytes32[] memory reads, ) = VM.accesses(ARBITRUM_ONE_USDG);
        assert(reads.length > 0);
        bytes32 balanceSlot = reads[reads.length - 1];
        VM.store(ARBITRUM_ONE_USDG, balanceSlot, bytes32(before + amount));
        assert(usdg.balanceOf(recipient) == before + amount);
    }

    function testForkPinnedCodeHashesAndDeterministicDeploy() public {
        if (!_isArbitrumOneFork()) return;

        assert(ARBITRUM_ONE_USDG.codehash == ARBITRUM_ONE_USDG_CODEHASH);
        assert(ARBITRUM_ONE_MARGIN_CLEARINGHOUSE.codehash == ARBITRUM_ONE_MARGIN_CLEARINGHOUSE_CODEHASH);
        assert(IMarginClearinghouse(ARBITRUM_ONE_MARGIN_CLEARINGHOUSE).settlementAsset() == ARBITRUM_ONE_USDG);

        BridgeDepositAdapter adapter = _deployForkAdapter();
        assert(address(adapter.USDG()) == ARBITRUM_ONE_USDG);
        assert(address(adapter.MARGIN_CLEARINGHOUSE()) == ARBITRUM_ONE_MARGIN_CLEARINGHOUSE);
    }

    function testForkLifiExecutorApprovalFlowCreditsLiveClearinghouseAndEmitsConsecutiveLogs() public {
        if (!_isArbitrumOneFork()) return;

        BridgeDepositAdapter adapter = _deployForkAdapter();
        IERC20Minimal usdg = IERC20Minimal(ARBITRUM_ONE_USDG);
        IMarginClearinghouseLive clearinghouse = IMarginClearinghouseLive(ARBITRUM_ONE_MARGIN_CLEARINGHOUSE);

        uint256 depositAmount = 100_000_000; // 100.00 USDG
        uint256 minFloor = 97_000_000; // 97% on-chain floor matching _worker.js
        uint256 equityBefore = clearinghouse.getAccountEquityAssets(COUNTERFACTUAL_TRADING_ACCOUNT);
        uint256 freeBefore = clearinghouse.getFreeBuyingPowerAssets(COUNTERFACTUAL_TRADING_ACCOUNT);

        _dealLiveUsdg(LIFI_ARBITRUM_EXECUTOR, depositAmount);

        VM.startPrank(LIFI_ARBITRUM_EXECUTOR);
        assert(usdg.approve(address(adapter), type(uint256).max));
        VM.recordLogs();
        uint256 deposited = adapter.deposit(COUNTERFACTUAL_TRADING_ACCOUNT, minFloor);
        VM.stopPrank();

        assert(deposited == depositAmount);
        assert(usdg.balanceOf(LIFI_ARBITRUM_EXECUTOR) == 0);
        assert(usdg.balanceOf(address(adapter)) == 0);
        assert(usdg.allowance(address(adapter), ARBITRUM_ONE_MARGIN_CLEARINGHOUSE) == 0);
        assert(clearinghouse.getAccountEquityAssets(COUNTERFACTUAL_TRADING_ACCOUNT) == equityBefore + depositAmount);
        assert(clearinghouse.getFreeBuyingPowerAssets(COUNTERFACTUAL_TRADING_ACCOUNT) == freeBefore + depositAmount);

        // Verify DivisionsFunding.hs consecutive event triple on live Arbitrum One contracts:
        // Transfer(adapter -> clearinghouse), Deposit(beneficiary, usdg, amount), DepositFor(adapter, beneficiary, amount)
        IForkVm.Log[] memory logs = VM.getRecordedLogs();
        bytes32 transferTopic = keccak256("Transfer(address,address,uint256)");
        bytes32 depositTopic = keccak256("Deposit(address,address,uint256)");
        bytes32 depositForTopic = keccak256("DepositFor(address,address,uint256)");

        bool foundTriple = false;
        for (uint256 i = 1; i + 1 < logs.length; ++i) {
            if (logs[i].emitter == ARBITRUM_ONE_MARGIN_CLEARINGHOUSE && logs[i].topics[0] == depositTopic) {
                IForkVm.Log memory prev = logs[i - 1];
                IForkVm.Log memory curr = logs[i];
                IForkVm.Log memory next = logs[i + 1];

                assert(prev.emitter == ARBITRUM_ONE_USDG);
                assert(prev.topics[0] == transferTopic);
                assert(prev.topics[1] == bytes32(uint256(uint160(address(adapter)))));
                assert(prev.topics[2] == bytes32(uint256(uint160(ARBITRUM_ONE_MARGIN_CLEARINGHOUSE))));
                assert(abi.decode(prev.data, (uint256)) == depositAmount);

                assert(curr.topics[1] == bytes32(uint256(uint160(COUNTERFACTUAL_TRADING_ACCOUNT))));
                assert(curr.topics[2] == bytes32(uint256(uint160(ARBITRUM_ONE_USDG))));
                assert(abi.decode(curr.data, (uint256)) == depositAmount);

                assert(next.emitter == ARBITRUM_ONE_MARGIN_CLEARINGHOUSE);
                assert(next.topics[0] == depositForTopic);
                assert(next.topics[1] == bytes32(uint256(uint160(address(adapter)))));
                assert(next.topics[2] == bytes32(uint256(uint160(COUNTERFACTUAL_TRADING_ACCOUNT))));
                assert(abi.decode(next.data, (uint256)) == depositAmount);

                foundTriple = true;
                break;
            }
        }
        assert(foundTriple);
    }

    function testForkPushFlowAndMinAmountFloorRevert() public {
        if (!_isArbitrumOneFork()) return;

        BridgeDepositAdapter adapter = _deployForkAdapter();
        IERC20Transferable usdg = IERC20Transferable(ARBITRUM_ONE_USDG);
        IMarginClearinghouseLive clearinghouse = IMarginClearinghouseLive(ARBITRUM_ONE_MARGIN_CLEARINGHOUSE);

        // 1. Push flow: relayer sends USDG straight to adapter, then calls deposit().
        uint256 pushAmount = 50_000_000;
        uint256 equityBefore = clearinghouse.getAccountEquityAssets(COUNTERFACTUAL_TRADING_ACCOUNT);
        _dealLiveUsdg(address(adapter), pushAmount);
        uint256 deposited = adapter.deposit(COUNTERFACTUAL_TRADING_ACCOUNT, 48_500_000);
        assert(deposited == pushAmount);
        assert(usdg.balanceOf(address(adapter)) == 0);
        assert(clearinghouse.getAccountEquityAssets(COUNTERFACTUAL_TRADING_ACCOUNT) == equityBefore + pushAmount);

        // 2. Slippage floor breach reverts cleanly, preserving executor funds for LI.FI Receiver fallback.
        uint256 shortAmount = 96_000_000;
        uint256 minFloor = 97_000_000;
        _dealLiveUsdg(LIFI_ARBITRUM_EXECUTOR, shortAmount);
        VM.startPrank(LIFI_ARBITRUM_EXECUTOR);
        assert(usdg.approve(address(adapter), type(uint256).max));
        (bool ok, bytes memory ret) = address(adapter).call(
            abi.encodeWithSelector(BridgeDepositAdapter.deposit.selector, COUNTERFACTUAL_TRADING_ACCOUNT, minFloor)
        );
        VM.stopPrank();

        assert(!ok);
        assert(
            keccak256(ret)
                == keccak256(
                    abi.encodeWithSelector(
                        BridgeDepositAdapter.InsufficientDepositAmount.selector,
                        shortAmount,
                        minFloor
                    )
                )
        );
        assert(usdg.balanceOf(LIFI_ARBITRUM_EXECUTOR) == shortAmount);
        assert(usdg.balanceOf(address(adapter)) == 0);
    }
}
