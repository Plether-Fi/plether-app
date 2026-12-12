// SPDX-License-Identifier: AGPL-3.0-only
pragma solidity 0.8.39;

import {BridgeDepositAdapter, IMarginClearinghouse} from "../src/BridgeDepositAdapter.sol";

interface Vm {
    function startBroadcast() external;
    function stopBroadcast() external;
}

/// @title DeployBridgeDepositAdapter
/// @notice Deterministic Arbitrum One deployment script for BridgeDepositAdapter.
/// @dev Guards chainId, pinned Paxos USDG & Core v2.3.0 MarginClearinghouse
///      runtime code hashes, and clearinghouse settlementAsset binding before
///      deploying via CREATE2.
///      Dry-run (from apps/frontend/contracts/bridge-deposit-adapter):
///        forge script script/DeployBridgeDepositAdapter.s.sol:DeployBridgeDepositAdapter \
///          --rpc-url "$ARBITRUM_ONE_RPC_URL"
///      Broadcast (explicit operator approval required):
///        forge script script/DeployBridgeDepositAdapter.s.sol:DeployBridgeDepositAdapter \
///          --rpc-url "$ARBITRUM_ONE_RPC_URL" --broadcast --verify
contract DeployBridgeDepositAdapter {
    Vm private constant VM = Vm(address(uint160(uint256(keccak256("hevm cheat code")))));

    uint256 public constant ARBITRUM_ONE_CHAIN_ID = 42161;
    address public constant ARBITRUM_ONE_USDG = 0x004B506865409877C9fA29bfb1ebA929984B9bbC;
    bytes32 public constant ARBITRUM_ONE_USDG_CODEHASH =
        0x864cc9ad53b338b82da1f7cab85ab0b3d5c8861acb422b6fec63cf36234f36a6;
    address public constant ARBITRUM_ONE_MARGIN_CLEARINGHOUSE = 0x009Be4f9b826d0eF4D19975FB6c40b8b5A39AEF8;
    bytes32 public constant ARBITRUM_ONE_MARGIN_CLEARINGHOUSE_CODEHASH =
        0x2e7fea214a2d3bc3e8f19547b35768b4e01b8fa96146e8606d40ac0b62719c58;
    bytes32 public constant DEPLOY_SALT = keccak256("plether.perps.BridgeDepositAdapter.v1.5");

    error WrongChain(uint256 actual, uint256 expected);
    error UnexpectedCodeHash(address target, bytes32 actual, bytes32 expected);
    error UnexpectedSettlementAsset(address actual, address expected);
    error DeploymentReadbackFailed();

    function run() external returns (BridgeDepositAdapter deployed) {
        if (block.chainid != ARBITRUM_ONE_CHAIN_ID) {
            revert WrongChain(block.chainid, ARBITRUM_ONE_CHAIN_ID);
        }
        bytes32 usdgHash = ARBITRUM_ONE_USDG.codehash;
        if (usdgHash != ARBITRUM_ONE_USDG_CODEHASH) {
            revert UnexpectedCodeHash(ARBITRUM_ONE_USDG, usdgHash, ARBITRUM_ONE_USDG_CODEHASH);
        }
        bytes32 chHash = ARBITRUM_ONE_MARGIN_CLEARINGHOUSE.codehash;
        if (chHash != ARBITRUM_ONE_MARGIN_CLEARINGHOUSE_CODEHASH) {
            revert UnexpectedCodeHash(
                ARBITRUM_ONE_MARGIN_CLEARINGHOUSE,
                chHash,
                ARBITRUM_ONE_MARGIN_CLEARINGHOUSE_CODEHASH
            );
        }
        address asset = IMarginClearinghouse(ARBITRUM_ONE_MARGIN_CLEARINGHOUSE).settlementAsset();
        if (asset != ARBITRUM_ONE_USDG) {
            revert UnexpectedSettlementAsset(asset, ARBITRUM_ONE_USDG);
        }

        VM.startBroadcast();
        deployed = new BridgeDepositAdapter{salt: DEPLOY_SALT}(
            ARBITRUM_ONE_USDG,
            ARBITRUM_ONE_MARGIN_CLEARINGHOUSE
        );
        VM.stopBroadcast();

        if (
            address(deployed.USDG()) != ARBITRUM_ONE_USDG
                || address(deployed.MARGIN_CLEARINGHOUSE()) != ARBITRUM_ONE_MARGIN_CLEARINGHOUSE
        ) {
            revert DeploymentReadbackFailed();
        }
    }
}
