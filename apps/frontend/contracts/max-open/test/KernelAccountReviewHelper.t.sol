// SPDX-License-Identifier: AGPL-3.0-only
pragma solidity 0.8.39;

import {
    IKernelFactoryReview,
    IKernelLifecycleBookReview,
    IKernelProtectionBookReview,
    KernelAccountReviewHelper
} from "../KernelAccountReviewHelper.sol";

interface Vm {
    function expectRevert(bytes4 selector) external;
    function chainId(uint256 newChainId) external;
    function etch(address target, bytes calldata newRuntimeBytecode) external;
}

contract MockKernelImpl {}

contract MockKernelValidator {
    mapping(address => address) public ecdsaValidatorStorage;

    function setOwner(address account, address owner) external {
        ecdsaValidatorStorage[account] = owner;
    }
}

contract MockKernelAccount {
    bytes21 public root;

    constructor(address validator) {
        root = bytes21(abi.encodePacked(bytes1(0x01), validator));
    }
}

contract MockKernelFactory {
    address public UUPS;
    address public derived;

    constructor(address impl_) {
        UUPS = impl_;
    }

    function setDerived(address account_) external {
        derived = account_;
    }

    function getAddress(IKernelFactoryReview.Install[] calldata, uint256) external view returns (address) {
        return derived;
    }
}

contract MockKernelEntryPoint {
    uint256 public nonce = 7;

    function getNonce(address, uint192) external view returns (uint256) {
        return nonce;
    }
}

contract MockKernelPerpsState {
    uint64 public activeProtectionId;
    uint64 public intentOrderId;
    uint256 public maxExecutionWindowSeconds = 60;

    function setActiveProtectionId(uint64 id) external {
        activeProtectionId = id;
    }

    function setIntentOrderId(uint64 id) external {
        intentOrderId = id;
    }

    function positions(address) external pure returns (uint256, uint256, uint256, uint256, uint8, uint64, int256) {
        return (100e18, 20e6, 100_000_000, 100e6, 0, 1_700_000_000, -5_000);
    }

    function activePositionProtectionId(address) external view returns (uint64) {
        return activeProtectionId;
    }

    function getPositionProtection(uint64 id) external pure returns (IKernelProtectionBookReview.PositionProtection memory p) {
        p.protectionId = id;
        p.status = 1;
    }

    function clientIntent(address, bytes32) external view returns (IKernelLifecycleBookReview.ClientIntent memory i) {
        i.orderId = intentOrderId;
    }
}

contract KernelAccountReviewHelperTest {
    Vm private constant vm = Vm(address(uint160(uint256(keccak256("hevm cheat code")))));
    address private constant OWNER = address(0x1234567890123456789012345678901234567890);

    KernelAccountReviewHelper private helper;
    MockKernelImpl private impl;
    MockKernelValidator private validator;
    MockKernelAccount private account;
    MockKernelFactory private factory;
    MockKernelEntryPoint private entryPoint;
    MockKernelPerpsState private perpsState;

    function setUp() public {
        vm.chainId(421614);
        helper = new KernelAccountReviewHelper();
        impl = new MockKernelImpl();
        validator = new MockKernelValidator();
        account = new MockKernelAccount(address(validator));
        factory = new MockKernelFactory(address(impl));
        factory.setDerived(address(account));
        validator.setOwner(address(account), OWNER);
        entryPoint = new MockKernelEntryPoint();
        perpsState = new MockKernelPerpsState();
    }

    function _profile(address expected) private view returns (KernelAccountReviewHelper.KernelProfileInput memory) {
        return KernelAccountReviewHelper.KernelProfileInput({
            chainId: 421614,
            entryPoint: address(entryPoint),
            factory: address(factory),
            implementation: address(impl),
            validator: address(validator),
            ownerAddress: OWNER,
            expectedAddress: expected,
            entryPointCodeHash: address(entryPoint).codehash,
            factoryCodeHash: address(factory).codehash,
            implementationCodeHash: address(impl).codehash,
            validatorCodeHash: address(validator).codehash,
            accountCodeHash: address(account).codehash
        });
    }

    function _state() private view returns (KernelAccountReviewHelper.ActionStateInput memory) {
        return KernelAccountReviewHelper.ActionStateInput({
            readState: true,
            tracksPosition: true,
            hasClientOrderId: true,
            clientOrderId: bytes32(uint256(0x99)),
            cfdEngine: address(perpsState),
            positionProtectionBook: address(perpsState),
            orderLifecycleBook: address(perpsState),
            orderRouter: address(perpsState)
        });
    }

    function test_VerifiesDeployedKernelAccountNonceAndStateInOneCall() public view {
        KernelAccountReviewHelper.KernelReviewResult memory res = helper.verifyAndRead(_profile(address(account)), _state());
        require(res.accountAddress == address(account) && res.deployed, "Deployed Kernel account");
        require(res.expectedNonce == 7, "Reads root nonce");
        require(res.maxExecutionWindowSeconds == 60, "Reads router window");
        require(res.hasPosition && res.position.size == 100e18 && res.position.vpiAccrued == -5_000, "Reads position");
        require(res.hasIntent && res.intent.orderId == 0, "Checks unused client intent");
    }

    function test_HandlesCounterfactualAccount() public {
        address counterfactual = address(0x5555555555555555555555555555555555555555);
        factory.setDerived(counterfactual);
        KernelAccountReviewHelper.KernelReviewResult memory res = helper.verifyAndRead(_profile(counterfactual), _state());
        require(res.accountAddress == counterfactual && !res.deployed, "Counterfactual account");
        require(res.expectedNonce == 7, "Reads nonce");
    }

    function test_AllowsEip7702DelegatedOwner() public {
        vm.etch(OWNER, hex"ef01001111111111111111111111111111111111111111");
        KernelAccountReviewHelper.KernelReviewResult memory res = helper.verifyAndRead(_profile(address(account)), _state());
        require(res.accountAddress == address(account) && res.deployed, "Allows canonical EIP-7702 owner");
    }

    function test_RejectsContractAndMalformedDelegatedOwners() public {
        KernelAccountReviewHelper.KernelProfileInput memory prof = _profile(address(account));
        prof.ownerAddress = address(this);
        vm.expectRevert(KernelAccountReviewHelper.KernelReview__UnsupportedOwner.selector);
        helper.verifyAndRead(prof, _state());

        // 23-byte non-EIP-7702 contract bytecode (wrong prefix)
        vm.etch(OWNER, hex"60006000f3111111111111111111111111111111111111");
        vm.expectRevert(KernelAccountReviewHelper.KernelReview__UnsupportedOwner.selector);
        helper.verifyAndRead(_profile(address(account)), _state());

        // 22-byte contract bytecode
        vm.etch(OWNER, hex"60006000f31111111111111111111111111111111111");
        vm.expectRevert(KernelAccountReviewHelper.KernelReview__UnsupportedOwner.selector);
        helper.verifyAndRead(_profile(address(account)), _state());

        // 24-byte contract bytecode
        vm.etch(OWNER, hex"60006000f311111111111111111111111111111111111100");
        vm.expectRevert(KernelAccountReviewHelper.KernelReview__UnsupportedOwner.selector);
        helper.verifyAndRead(_profile(address(account)), _state());
    }

    function test_RejectsAlreadyCommittedClientIntent() public {
        perpsState.setIntentOrderId(12);
        vm.expectRevert(KernelAccountReviewHelper.KernelReview__ClientIntentAlreadyCommitted.selector);
        helper.verifyAndRead(_profile(address(account)), _state());
    }

    function test_ReadsActiveProtectionDetails() public {
        perpsState.setActiveProtectionId(5);
        KernelAccountReviewHelper.KernelReviewResult memory res = helper.verifyAndRead(_profile(address(account)), _state());
        require(res.activeProtectionId == 5 && res.hasProtection && res.protection.protectionId == 5, "Reads protection");
    }
}
