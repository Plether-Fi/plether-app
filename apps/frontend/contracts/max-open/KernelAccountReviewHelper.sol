// SPDX-License-Identifier: AGPL-3.0-only
pragma solidity 0.8.39;

interface IKernelFactoryReview {
    struct Install {
        uint256 moduleType;
        address module;
        bytes moduleData;
        bytes internalData;
    }

    function getAddress(Install[] calldata initialPackages, uint256 nonce) external view returns (address);
    function UUPS() external view returns (address);
}

interface IKernelAccountReview {
    function root() external view returns (bytes21);
}

interface IKernelValidatorReview {
    function ecdsaValidatorStorage(address account) external view returns (address);
}

interface IKernelEntryPointReview {
    function getNonce(address sender, uint192 key) external view returns (uint256);
}

interface IKernelEngineReview {
    function positions(address account)
        external
        view
        returns (
            uint256 size,
            uint256 margin,
            uint256 entryPrice,
            uint256 maxProfitAssets,
            uint8 side,
            uint64 lastUpdateTime,
            int256 vpiAccrued
        );
}

interface IKernelProtectionBookReview {
    struct PositionProtection {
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

    function activePositionProtectionId(address account) external view returns (uint64 protectionId);
    function getPositionProtection(uint64 protectionId) external view returns (PositionProtection memory protection);
}

interface IKernelLifecycleBookReview {
    struct ClientIntent {
        uint64 orderId;
        bytes32 intentHash;
    }

    function clientIntent(address account, bytes32 clientOrderId) external view returns (ClientIntent memory intent);
}

interface IKernelOrderRouterReview {
    function maxExecutionWindowSeconds() external view returns (uint256);
}

/// @notice Deployless read-only helper that collapses Kernel Trading Account
///         verification, root nonce read, and reviewed action state reads into
///         one atomic eth_call. Storage slots (implementation/beacon) are read
///         in parallel at the same block via eth_getStorageAt.
contract KernelAccountReviewHelper {
    error KernelReview__ProfileMismatch();
    error KernelReview__UnsupportedOwner();
    error KernelReview__AccountRuntimeMismatch();
    error KernelReview__AccountStateMismatch();
    error KernelReview__ClientIntentAlreadyCommitted();

    struct KernelProfileInput {
        uint256 chainId;
        address entryPoint;
        address factory;
        address implementation;
        address validator;
        address ownerAddress;
        address expectedAddress;
        bytes32 entryPointCodeHash;
        bytes32 factoryCodeHash;
        bytes32 implementationCodeHash;
        bytes32 validatorCodeHash;
        bytes32 accountCodeHash;
    }

    struct ActionStateInput {
        bool readState;
        bool tracksPosition;
        bool hasClientOrderId;
        bytes32 clientOrderId;
        address cfdEngine;
        address positionProtectionBook;
        address orderLifecycleBook;
        address orderRouter;
    }

    struct PositionTuple {
        uint256 size;
        uint256 margin;
        uint256 entryPrice;
        uint256 maxProfitAssets;
        uint8 side;
        uint64 lastUpdateTime;
        int256 vpiAccrued;
    }

    struct KernelReviewResult {
        address accountAddress;
        bool deployed;
        uint256 expectedNonce;
        uint256 maxExecutionWindowSeconds;
        bool hasPosition;
        PositionTuple position;
        uint64 activeProtectionId;
        bool hasProtection;
        IKernelProtectionBookReview.PositionProtection protection;
        bool hasIntent;
        IKernelLifecycleBookReview.ClientIntent intent;
    }

    function verifyAndRead(KernelProfileInput calldata profile, ActionStateInput calldata state)
        external
        view
        returns (KernelReviewResult memory result)
    {
        if (block.chainid != profile.chainId) revert KernelReview__ProfileMismatch();
        if (IKernelFactoryReview(profile.factory).UUPS() != profile.implementation) {
            revert KernelReview__ProfileMismatch();
        }
        if (
            _codeHash(profile.entryPoint) != profile.entryPointCodeHash
                || _codeHash(profile.factory) != profile.factoryCodeHash
                || _codeHash(profile.implementation) != profile.implementationCodeHash
                || _codeHash(profile.validator) != profile.validatorCodeHash
        ) {
            revert KernelReview__ProfileMismatch();
        }

        IKernelFactoryReview.Install[] memory install = new IKernelFactoryReview.Install[](1);
        install[0] = IKernelFactoryReview.Install({
            moduleType: 1,
            module: profile.validator,
            moduleData: abi.encodePacked(profile.ownerAddress),
            internalData: ""
        });
        address derived = IKernelFactoryReview(profile.factory).getAddress(install, 0);
        if (
            derived == address(0) || derived == profile.ownerAddress
                || (profile.expectedAddress != address(0) && derived != profile.expectedAddress)
        ) {
            revert KernelReview__ProfileMismatch();
        }

        if (!_isAllowedOwnerCode(profile.ownerAddress)) revert KernelReview__UnsupportedOwner();

        result.accountAddress = derived;
        bytes32 accountHash = _codeHash(derived);
        if (accountHash != bytes32(0)) {
            if (accountHash != profile.accountCodeHash) revert KernelReview__AccountRuntimeMismatch();
            bytes21 expectedRoot = bytes21(abi.encodePacked(bytes1(0x01), profile.validator));
            if (
                IKernelAccountReview(derived).root() != expectedRoot
                    || IKernelValidatorReview(profile.validator).ecdsaValidatorStorage(derived) != profile.ownerAddress
            ) {
                revert KernelReview__AccountStateMismatch();
            }
            result.deployed = true;
        }

        result.expectedNonce = IKernelEntryPointReview(profile.entryPoint).getNonce(derived, 0);
        if (state.orderRouter != address(0)) {
            result.maxExecutionWindowSeconds = IKernelOrderRouterReview(state.orderRouter).maxExecutionWindowSeconds();
        }

        if (state.readState) {
            if (state.tracksPosition) {
                result.hasPosition = true;
                (
                    uint256 size,
                    uint256 margin,
                    uint256 entryPrice,
                    uint256 maxProfitAssets,
                    uint8 side,
                    uint64 lastUpdateTime,
                    int256 vpiAccrued
                ) = IKernelEngineReview(state.cfdEngine).positions(derived);
                result.position = PositionTuple(size, margin, entryPrice, maxProfitAssets, side, lastUpdateTime, vpiAccrued);
                uint64 protectionId = IKernelProtectionBookReview(state.positionProtectionBook).activePositionProtectionId(derived);
                result.activeProtectionId = protectionId;
                if (protectionId != 0) {
                    result.hasProtection = true;
                    result.protection = IKernelProtectionBookReview(state.positionProtectionBook).getPositionProtection(protectionId);
                }
            }
            if (state.hasClientOrderId) {
                result.hasIntent = true;
                result.intent = IKernelLifecycleBookReview(state.orderLifecycleBook).clientIntent(derived, state.clientOrderId);
                if (result.intent.orderId != 0) revert KernelReview__ClientIntentAlreadyCommitted();
            }
        }
    }

    function _isAllowedOwnerCode(address target) private view returns (bool allowed) {
        assembly ("memory-safe") {
            let size := extcodesize(target)
            switch size
            case 0 {
                allowed := 1
            }
            case 23 {
                mstore(0x00, 0)
                extcodecopy(target, 0x00, 0, 23)
                let word := mload(0x00)
                let prefix := shr(232, word)
                let delegate := and(shr(72, word), 0xffffffffffffffffffffffffffffffffffffffff)
                allowed := and(eq(prefix, 0xef0100), iszero(iszero(delegate)))
            }
        }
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
