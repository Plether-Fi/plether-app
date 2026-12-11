// SPDX-License-Identifier: AGPL-3.0-only
pragma solidity 0.8.39;

interface IKernelGatewayFactory {
    struct Install {
        uint256 moduleType;
        address module;
        bytes moduleData;
        bytes internalData;
    }

    function UUPS() external view returns (address);
    function getAddress(Install[] calldata initialPackages, uint256 nonce) external view returns (address);
}

interface IKernelGatewayAccount {
    function root() external view returns (bytes21);
}

interface IKernelGatewayValidator {
    function ecdsaValidatorStorage(address account) external view returns (address);
}

interface IKernelGatewayEntryPoint {
    function getNonce(address sender, uint192 key) external view returns (uint256);
    function balanceOf(address account) external view returns (uint256);
}

interface IKernelGatewayPaymaster {
    function entryPoint() external view returns (address);
    function accountFactory() external view returns (address);
    function accountImplementation() external view returns (address);
    function rootValidator() external view returns (address);
    function sponsorSigner() external view returns (address);
    function entryPointCodeHash() external view returns (bytes32);
    function accountFactoryCodeHash() external view returns (bytes32);
    function accountImplementationCodeHash() external view returns (bytes32);
    function rootValidatorCodeHash() external view returns (bytes32);
    function approvedAccountCodeHash() external view returns (bytes32);
    function policyId() external view returns (bytes32);
    function paused() external view returns (bool);
    function maxSponsoredCost() external view returns (uint256);
    function MAX_VALIDITY_WINDOW() external view returns (uint256);
}

/// @notice Shared logic for the backend Kernel gateway's single-RTT dual-provider
///         attestation. Uses only static ABI input and output structs and returns
///         deterministic typed status codes (rather than reverting) so two
///         independent RPC providers produce byte-identical responses.
abstract contract KernelGatewayAttestationHelperCore {
    uint8 internal constant ACCOUNT_OK = 0;
    uint8 internal constant ACCOUNT_CHAIN_MISMATCH = 1;
    uint8 internal constant ACCOUNT_PERPS_TARGET_MISMATCH = 2;
    uint8 internal constant ACCOUNT_KERNEL_STACK_MISMATCH = 3;
    uint8 internal constant ACCOUNT_DEPLOYED_WITH_FACTORY = 4;
    uint8 internal constant ACCOUNT_RUNTIME_MISMATCH = 5;
    uint8 internal constant ACCOUNT_ROOT_MISMATCH = 6;
    uint8 internal constant ACCOUNT_REPLAY_OWNER_MISMATCH = 7;
    uint8 internal constant ACCOUNT_OWNER_INVALID = 8;
    uint8 internal constant ACCOUNT_OWNER_HAS_CODE = 9;
    uint8 internal constant ACCOUNT_FACTORY_DERIVATION_MISMATCH = 10;
    uint8 internal constant ACCOUNT_NONCE_UNAVAILABLE = 11;
    uint8 internal constant ACCOUNT_FUNDS_UNAVAILABLE = 12;

    uint8 internal constant SPONSOR_SKIPPED = 0;
    uint8 internal constant SPONSOR_OK = 1;
    uint8 internal constant SPONSOR_CODEHASH_MISMATCH = 2;
    uint8 internal constant SPONSOR_PIN_MISMATCH = 3;
    uint8 internal constant SPONSOR_PAUSED = 4;
    uint8 internal constant SPONSOR_STATE_INVALID = 5;

    struct KernelStackInput {
        uint256 expectedChainId;
        address entryPoint;
        bytes32 entryPointCodeHash;
        address factory;
        bytes32 factoryCodeHash;
        address implementation;
        bytes32 implementationCodeHash;
        address validator;
        bytes32 validatorCodeHash;
        bytes32 accountCodeHash;
    }

    struct PerpsTargetsInput {
        address settlementToken;
        bytes32 settlementTokenCodeHash;
        address marginClearinghouse;
        bytes32 marginClearinghouseCodeHash;
        address orderRouter;
        bytes32 orderRouterCodeHash;
        address cfdEngine;
        bytes32 cfdEngineCodeHash;
        address positionProtectionBook;
        bytes32 positionProtectionBookCodeHash;
    }

    struct AccountQueryInput {
        bool checkAccount;
        address sender;
        address factoryOwner;
        bool allowDeployedFactory;
        bool readNonce;
        bool readFunds;
    }

    struct SponsorQueryInput {
        bool checkSponsor;
        address paymaster;
        bytes32 paymasterCodeHash;
        address paymasterSigner;
        bytes32 paymasterPolicyId;
    }

    struct AttestationOutput {
        uint8 accountStatus;
        address owner;
        bool deployed;
        uint256 nonce;
        uint256 accountDeposit;
        uint256 accountBalance;
        uint8 sponsorStatus;
        uint256 paymasterPaused;
        uint256 paymasterMaxCost;
        uint256 paymasterMaxValidity;
        uint256 paymasterDeposit;
    }

    function _attest(
        KernelStackInput memory stack,
        PerpsTargetsInput memory targets,
        AccountQueryInput memory query,
        SponsorQueryInput memory sponsor
    ) internal view returns (AttestationOutput memory out) {
        if (!_verifyPerpsTargets(targets)) {
            out.accountStatus = ACCOUNT_PERPS_TARGET_MISMATCH;
            return out;
        }
        if (block.chainid != stack.expectedChainId) {
            out.accountStatus = ACCOUNT_CHAIN_MISMATCH;
            return out;
        }
        if (!_verifyKernelStack(stack)) {
            out.accountStatus = ACCOUNT_KERNEL_STACK_MISMATCH;
            return out;
        }

        if (query.checkAccount) {
            uint8 accountCheck = _verifyAccount(stack, query, out);
            if (accountCheck != ACCOUNT_OK) {
                out.accountStatus = accountCheck;
                return out;
            }

            if (query.readNonce) {
                (bool nonceOk, uint256 nonceVal) = _staticUint256(
                    stack.entryPoint,
                    abi.encodeCall(IKernelGatewayEntryPoint.getNonce, (query.sender, 0))
                );
                if (!nonceOk) {
                    out.accountStatus = ACCOUNT_NONCE_UNAVAILABLE;
                    return out;
                }
                out.nonce = nonceVal;
            }

            if (query.readFunds) {
                (bool depOk, uint256 depVal) = _staticUint256(
                    stack.entryPoint,
                    abi.encodeCall(IKernelGatewayEntryPoint.balanceOf, (query.sender))
                );
                if (!depOk) {
                    out.accountStatus = ACCOUNT_FUNDS_UNAVAILABLE;
                    return out;
                }
                out.accountDeposit = depVal;
                out.accountBalance = query.sender.balance;
            }
        }

        if (sponsor.checkSponsor) {
            _verifySponsor(stack, sponsor, out);
        }
    }

    function _verifyPerpsTargets(PerpsTargetsInput memory targets) private view returns (bool) {
        return _matchesCodeHash(targets.settlementToken, targets.settlementTokenCodeHash)
            && _matchesCodeHash(targets.marginClearinghouse, targets.marginClearinghouseCodeHash)
            && _matchesCodeHash(targets.orderRouter, targets.orderRouterCodeHash)
            && _matchesCodeHash(targets.cfdEngine, targets.cfdEngineCodeHash)
            && _matchesCodeHash(targets.positionProtectionBook, targets.positionProtectionBookCodeHash);
    }

    function _verifyKernelStack(KernelStackInput memory stack) private view returns (bool) {
        if (
            !_matchesCodeHash(stack.entryPoint, stack.entryPointCodeHash)
                || !_matchesCodeHash(stack.factory, stack.factoryCodeHash)
                || !_matchesCodeHash(stack.implementation, stack.implementationCodeHash)
                || !_matchesCodeHash(stack.validator, stack.validatorCodeHash)
        ) {
            return false;
        }
        (bool ok, address impl) =
            _staticAddress(stack.factory, abi.encodeCall(IKernelGatewayFactory.UUPS, ()));
        return ok && impl == stack.implementation;
    }

    function _verifyAccount(
        KernelStackInput memory stack,
        AccountQueryInput memory query,
        AttestationOutput memory out
    ) private view returns (uint8) {
        if (query.sender == address(0)) return ACCOUNT_OWNER_INVALID;

        uint256 senderSize = _codeSize(query.sender);
        address resolvedOwner;
        bool isDeployed;

        if (query.factoryOwner != address(0)) {
            if (senderSize == 0) {
                resolvedOwner = query.factoryOwner;
                isDeployed = false;
            } else if (query.allowDeployedFactory) {
                (uint8 liveStatus, address liveOwner) = _verifyLiveAccount(stack, query.sender);
                if (liveStatus != ACCOUNT_OK) return liveStatus;
                if (liveOwner != query.factoryOwner) return ACCOUNT_REPLAY_OWNER_MISMATCH;
                resolvedOwner = liveOwner;
                isDeployed = true;
            } else {
                return ACCOUNT_DEPLOYED_WITH_FACTORY;
            }
        } else {
            if (senderSize == 0) return ACCOUNT_RUNTIME_MISMATCH;
            (uint8 liveStatus, address liveOwner) = _verifyLiveAccount(stack, query.sender);
            if (liveStatus != ACCOUNT_OK) return liveStatus;
            resolvedOwner = liveOwner;
            isDeployed = true;
        }

        if (!_isAllowedOwnerCode(resolvedOwner)) return ACCOUNT_OWNER_HAS_CODE;

        IKernelGatewayFactory.Install[] memory install = new IKernelGatewayFactory.Install[](1);
        install[0] = IKernelGatewayFactory.Install({
            moduleType: 1,
            module: stack.validator,
            moduleData: abi.encodePacked(resolvedOwner),
            internalData: ""
        });
        (bool derivedOk, address derived) =
            _staticAddress(stack.factory, abi.encodeCall(IKernelGatewayFactory.getAddress, (install, 0)));
        if (!derivedOk || derived != query.sender) return ACCOUNT_FACTORY_DERIVATION_MISMATCH;

        out.owner = resolvedOwner;
        out.deployed = isDeployed;
        return ACCOUNT_OK;
    }

    function _verifyLiveAccount(KernelStackInput memory stack, address sender)
        private
        view
        returns (uint8, address)
    {
        if (!_matchesCodeHash(sender, stack.accountCodeHash)) {
            return (ACCOUNT_RUNTIME_MISMATCH, address(0));
        }

        (bool rootOk, bytes32 rootWord) =
            _staticWord(sender, abi.encodeCall(IKernelGatewayAccount.root, ()));
        bytes32 expectedRoot = bytes32(bytes21(abi.encodePacked(bytes1(0x01), stack.validator)));
        if (!rootOk || rootWord != expectedRoot) {
            return (ACCOUNT_ROOT_MISMATCH, address(0));
        }

        (bool ownerOk, address liveOwner) = _staticAddress(
            stack.validator,
            abi.encodeCall(IKernelGatewayValidator.ecdsaValidatorStorage, (sender))
        );
        if (!ownerOk || liveOwner == address(0)) {
            return (ACCOUNT_OWNER_INVALID, address(0));
        }

        return (ACCOUNT_OK, liveOwner);
    }

    function _verifySponsor(
        KernelStackInput memory stack,
        SponsorQueryInput memory sponsor,
        AttestationOutput memory out
    ) private view {
        if (!_matchesCodeHash(sponsor.paymaster, sponsor.paymasterCodeHash)) {
            out.sponsorStatus = SPONSOR_CODEHASH_MISMATCH;
            return;
        }

        if (
            !_expectAddress(sponsor.paymaster, abi.encodeCall(IKernelGatewayPaymaster.entryPoint, ()), stack.entryPoint)
                || !_expectAddress(
                    sponsor.paymaster, abi.encodeCall(IKernelGatewayPaymaster.accountFactory, ()), stack.factory
                )
                || !_expectAddress(
                    sponsor.paymaster,
                    abi.encodeCall(IKernelGatewayPaymaster.accountImplementation, ()),
                    stack.implementation
                )
                || !_expectAddress(
                    sponsor.paymaster, abi.encodeCall(IKernelGatewayPaymaster.rootValidator, ()), stack.validator
                )
                || !_expectAddress(
                    sponsor.paymaster, abi.encodeCall(IKernelGatewayPaymaster.sponsorSigner, ()), sponsor.paymasterSigner
                )
                || !_expectWord(
                    sponsor.paymaster,
                    abi.encodeCall(IKernelGatewayPaymaster.entryPointCodeHash, ()),
                    stack.entryPointCodeHash
                )
                || !_expectWord(
                    sponsor.paymaster,
                    abi.encodeCall(IKernelGatewayPaymaster.accountFactoryCodeHash, ()),
                    stack.factoryCodeHash
                )
                || !_expectWord(
                    sponsor.paymaster,
                    abi.encodeCall(IKernelGatewayPaymaster.accountImplementationCodeHash, ()),
                    stack.implementationCodeHash
                )
                || !_expectWord(
                    sponsor.paymaster,
                    abi.encodeCall(IKernelGatewayPaymaster.rootValidatorCodeHash, ()),
                    stack.validatorCodeHash
                )
                || !_expectWord(
                    sponsor.paymaster,
                    abi.encodeCall(IKernelGatewayPaymaster.approvedAccountCodeHash, ()),
                    stack.accountCodeHash
                )
                || !_expectWord(
                    sponsor.paymaster, abi.encodeCall(IKernelGatewayPaymaster.policyId, ()), sponsor.paymasterPolicyId
                )
        ) {
            out.sponsorStatus = SPONSOR_PIN_MISMATCH;
            return;
        }

        // Preserve exact error precedence: report PAYMASTER_PAUSED before
        // checking spending caps, validity window, or EntryPoint deposit.
        (bool pausedOk, uint256 pausedVal) =
            _staticUint256(sponsor.paymaster, abi.encodeCall(IKernelGatewayPaymaster.paused, ()));
        if (!pausedOk) {
            out.sponsorStatus = SPONSOR_STATE_INVALID;
            return;
        }
        out.paymasterPaused = pausedVal;
        if (pausedVal != 0) {
            out.sponsorStatus = SPONSOR_PAUSED;
            return;
        }

        (bool maxCostOk, uint256 maxCostVal) =
            _staticUint256(sponsor.paymaster, abi.encodeCall(IKernelGatewayPaymaster.maxSponsoredCost, ()));
        (bool maxValidityOk, uint256 maxValidityVal) =
            _staticUint256(sponsor.paymaster, abi.encodeCall(IKernelGatewayPaymaster.MAX_VALIDITY_WINDOW, ()));
        (bool depositOk, uint256 depositVal) = _staticUint256(
            stack.entryPoint,
            abi.encodeCall(IKernelGatewayEntryPoint.balanceOf, (sponsor.paymaster))
        );
        if (!maxCostOk || !maxValidityOk || !depositOk) {
            out.sponsorStatus = SPONSOR_STATE_INVALID;
            return;
        }

        out.paymasterMaxCost = maxCostVal;
        out.paymasterMaxValidity = maxValidityVal;
        out.paymasterDeposit = depositVal;
        out.sponsorStatus = SPONSOR_OK;
    }

    function _expectAddress(address target, bytes memory data, address expected) private view returns (bool) {
        (bool ok, address actual) = _staticAddress(target, data);
        return ok && actual == expected;
    }

    function _expectWord(address target, bytes memory data, bytes32 expected) private view returns (bool) {
        (bool ok, bytes32 actual) = _staticWord(target, data);
        return ok && actual == expected;
    }

    function _staticWord(address target, bytes memory data) private view returns (bool, bytes32) {
        (bool ok, bytes memory ret) = target.staticcall(data);
        if (!ok || ret.length != 32) return (false, bytes32(0));
        bytes32 word;
        assembly ("memory-safe") {
            word := mload(add(ret, 32))
        }
        return (true, word);
    }

    function _staticUint256(address target, bytes memory data) private view returns (bool, uint256) {
        (bool ok, bytes32 word) = _staticWord(target, data);
        return (ok, uint256(word));
    }

    function _staticAddress(address target, bytes memory data) private view returns (bool, address) {
        (bool ok, bytes32 word) = _staticWord(target, data);
        if (!ok || (uint256(word) >> 160) != 0) return (false, address(0));
        return (true, address(uint160(uint256(word))));
    }

    function _codeSize(address target) private view returns (uint256 size) {
        assembly ("memory-safe") {
            size := extcodesize(target)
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

    function _matchesCodeHash(address target, bytes32 expectedHash) private view returns (bool) {
        uint256 size;
        bytes32 hash;
        assembly ("memory-safe") {
            size := extcodesize(target)
            hash := extcodehash(target)
        }
        return size != 0 && hash == expectedHash;
    }
}

/// @notice Constructor-return deployless helper executed directly inside eth_call.
///         Encodes AttestationOutput as 11 flat 32-byte words without depositing
///         runtime bytecode.
contract KernelGatewayAttestationHelper is KernelGatewayAttestationHelperCore {
    constructor(
        KernelStackInput memory stack,
        PerpsTargetsInput memory targets,
        AccountQueryInput memory query,
        SponsorQueryInput memory sponsor
    ) {
        AttestationOutput memory output = _attest(stack, targets, query, sponsor);
        bytes memory encoded = abi.encode(output);
        assembly ("memory-safe") {
            return(add(encoded, 32), mload(encoded))
        }
    }
}

/// @notice Callable wrapper used by Foundry unit tests.
contract KernelGatewayAttestationHelperCallable is KernelGatewayAttestationHelperCore {
    function attest(
        KernelStackInput memory stack,
        PerpsTargetsInput memory targets,
        AccountQueryInput memory query,
        SponsorQueryInput memory sponsor
    ) external view returns (AttestationOutput memory) {
        return _attest(stack, targets, query, sponsor);
    }
}
