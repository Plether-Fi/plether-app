// SPDX-License-Identifier: MIT
pragma solidity 0.8.39;

struct PackedUserOperation {
    address sender;
    uint256 nonce;
    bytes initCode;
    bytes callData;
    bytes32 accountGasLimits;
    uint256 preVerificationGas;
    bytes32 gasFees;
    bytes paymasterAndData;
    bytes signature;
}

struct Execution {
    address target;
    uint256 value;
    bytes callData;
}

/// @dev Minimal non-empty contract representing the pinned ECDSA root validator in local V3 order tests.
contract LocalKernelValidator {
    function marker() external pure returns (uint256) {
        return 1;
    }
}

/// @dev Minimal ERC-4337 v0.9 + ERC-7579 account supporting Kernel v4 single/batch execute(bytes32,bytes).
contract LocalKernelAccount {
    bytes32 private constant SINGLE_ATOMIC_MODE = bytes32(0);
    bytes32 private constant BATCH_ATOMIC_MODE = bytes32(uint256(1) << 248);

    address public immutable entryPoint;
    address public immutable owner;

    constructor(address entryPoint_, address owner_) {
        entryPoint = entryPoint_;
        owner = owner_;
    }

    receive() external payable {}

    function validateUserOp(
        PackedUserOperation calldata userOp,
        bytes32 userOpHash,
        uint256 missingAccountFunds
    ) external returns (uint256 validationData) {
        require(msg.sender == entryPoint, "only entryPoint");
        if (missingAccountFunds > 0) {
            (bool paid,) = payable(msg.sender).call{value: missingAccountFunds}("");
            require(paid, "prefund failed");
        }
        if (userOp.signature.length != 65) return 1;
        bytes32 r;
        bytes32 s;
        uint8 v;
        bytes memory sig = userOp.signature;
        assembly {
            r := mload(add(sig, 32))
            s := mload(add(sig, 64))
            v := byte(0, mload(add(sig, 96)))
        }
        address recovered = ecrecover(userOpHash, v, r, s);
        return recovered == owner && recovered != address(0) ? 0 : 1;
    }

    function execute(bytes32 mode, bytes calldata executionData) external payable {
        require(msg.sender == entryPoint || msg.sender == owner, "only entryPoint or owner");
        if (mode == SINGLE_ATOMIC_MODE) {
            require(executionData.length >= 52, "short single execution");
            address target = address(bytes20(executionData[0:20]));
            uint256 value = uint256(bytes32(executionData[20:52]));
            bytes calldata data = executionData[52:];
            _call(target, value, data);
        } else if (mode == BATCH_ATOMIC_MODE) {
            Execution[] memory batch = abi.decode(executionData, (Execution[]));
            for (uint256 i = 0; i < batch.length; i++) {
                _call(batch[i].target, batch[i].value, batch[i].callData);
            }
        } else {
            revert("unsupported execution mode");
        }
    }

    function _call(address target, uint256 value, bytes memory data) internal {
        (bool ok, bytes memory ret) = target.call{value: value}(data);
        if (!ok) {
            assembly {
                revert(add(ret, 32), mload(ret))
            }
        }
    }
}

/// @dev Minimal Kernel v4 factory profile satisfying PletherKernelVerifyingPaymaster.UUPS() check.
contract LocalKernelFactory {
    // solhint-disable-next-line immutable-vars-naming
    address public immutable UUPS;

    constructor(address implementation_) {
        UUPS = implementation_;
    }
}
