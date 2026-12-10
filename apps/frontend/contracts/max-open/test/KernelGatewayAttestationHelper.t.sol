// SPDX-License-Identifier: AGPL-3.0-only
pragma solidity 0.8.39;

import {
    IKernelGatewayFactory,
    KernelGatewayAttestationHelper,
    KernelGatewayAttestationHelperCallable,
    KernelGatewayAttestationHelperCore
} from "../KernelGatewayAttestationHelper.sol";

interface Vm {
    function chainId(uint256 newChainId) external;
    function deal(address who, uint256 newBalance) external;
    function etch(address target, bytes calldata newRuntimeBytecode) external;
}

contract MockGatewayTarget {}

contract MockGatewayImpl {}

contract MockGatewayValidator {
    mapping(address => address) public ecdsaValidatorStorage;

    function setOwner(address account, address owner) external {
        ecdsaValidatorStorage[account] = owner;
    }
}

contract MockGatewayAccount {
    bytes21 public root;

    constructor(address validator) {
        root = bytes21(abi.encodePacked(bytes1(0x01), validator));
    }

    function setRoot(bytes21 nextRoot) external {
        root = nextRoot;
    }
}

contract MockGatewayFactory {
    address public UUPS;
    address public derived;

    constructor(address impl_) {
        UUPS = impl_;
    }

    function setUUPS(address impl_) external {
        UUPS = impl_;
    }

    function setDerived(address account_) external {
        derived = account_;
    }

    function getAddress(IKernelGatewayFactory.Install[] calldata, uint256) external view returns (address) {
        return derived;
    }
}

contract MockGatewayEntryPoint {
    mapping(address => uint256) public nonces;
    mapping(address => uint256) public balances;

    function setNonce(address account, uint256 value) external {
        nonces[account] = value;
    }

    function setBalance(address account, uint256 value) external {
        balances[account] = value;
    }

    function getNonce(address sender, uint192) external view returns (uint256) {
        return nonces[sender];
    }

    function balanceOf(address account) external view returns (uint256) {
        return balances[account];
    }
}

contract MockGatewayPaymaster {
    address public entryPoint;
    address public accountFactory;
    address public accountImplementation;
    address public rootValidator;
    address public sponsorSigner;
    bytes32 public entryPointCodeHash;
    bytes32 public accountFactoryCodeHash;
    bytes32 public accountImplementationCodeHash;
    bytes32 public rootValidatorCodeHash;
    bytes32 public approvedAccountCodeHash;
    bytes32 public policyId;
    bool public paused;
    uint256 public maxSponsoredCost;
    uint256 public MAX_VALIDITY_WINDOW;
    bool public revertMaxSponsoredCost;

    constructor(
        address entryPoint_,
        address factory_,
        address implementation_,
        address validator_,
        address signer_,
        bytes32 accountCodeHash_,
        bytes32 policyId_
    ) {
        entryPoint = entryPoint_;
        accountFactory = factory_;
        accountImplementation = implementation_;
        rootValidator = validator_;
        sponsorSigner = signer_;
        entryPointCodeHash = entryPoint_.codehash;
        accountFactoryCodeHash = factory_.codehash;
        accountImplementationCodeHash = implementation_.codehash;
        rootValidatorCodeHash = validator_.codehash;
        approvedAccountCodeHash = accountCodeHash_;
        policyId = policyId_;
        maxSponsoredCost = 10_000_000_000_000_000;
        MAX_VALIDITY_WINDOW = 330;
    }

    function setPaused(bool value) external {
        paused = value;
    }

    function setPolicyId(bytes32 value) external {
        policyId = value;
    }

    function setRevertMaxSponsoredCost(bool value) external {
        revertMaxSponsoredCost = value;
    }

    function setSponsorSigner(address value) external {
        sponsorSigner = value;
    }

    fallback() external {
        revert();
    }
}

contract BrokenCostPaymaster {
    address public entryPoint;
    address public accountFactory;
    address public accountImplementation;
    address public rootValidator;
    address public sponsorSigner;
    bytes32 public entryPointCodeHash;
    bytes32 public accountFactoryCodeHash;
    bytes32 public accountImplementationCodeHash;
    bytes32 public rootValidatorCodeHash;
    bytes32 public approvedAccountCodeHash;
    bytes32 public policyId;
    bool public paused;
    uint256 public MAX_VALIDITY_WINDOW = 330;

    constructor(
        address entryPoint_,
        address factory_,
        address implementation_,
        address validator_,
        address signer_,
        bytes32 accountCodeHash_,
        bytes32 policyId_,
        bool paused_
    ) {
        entryPoint = entryPoint_;
        accountFactory = factory_;
        accountImplementation = implementation_;
        rootValidator = validator_;
        sponsorSigner = signer_;
        entryPointCodeHash = entryPoint_.codehash;
        accountFactoryCodeHash = factory_.codehash;
        accountImplementationCodeHash = implementation_.codehash;
        rootValidatorCodeHash = validator_.codehash;
        approvedAccountCodeHash = accountCodeHash_;
        policyId = policyId_;
        paused = paused_;
    }

    function maxSponsoredCost() external pure returns (uint256) {
        assembly {
            return(0, 0)
        }
    }
}

contract KernelGatewayAttestationHelperTest {
    Vm private constant vm = Vm(address(uint160(uint256(keccak256("hevm cheat code")))));
    address private constant OWNER = address(0x1234567890123456789012345678901234567890);
    address private constant SIGNER = address(0xaAaAaAaaAaAaAaaAaAAAAAAAAaaaAaAaAaaAaaAa);
    bytes32 private constant POLICY_ID = keccak256("plether-kernel-test-policy");

    KernelGatewayAttestationHelperCallable private helper;
    MockGatewayTarget private token;
    MockGatewayTarget private clearinghouse;
    MockGatewayTarget private router;
    MockGatewayTarget private engine;
    MockGatewayTarget private protectionBook;
    MockGatewayImpl private impl;
    MockGatewayValidator private validator;
    MockGatewayAccount private account;
    MockGatewayFactory private factory;
    MockGatewayEntryPoint private entryPoint;
    MockGatewayPaymaster private paymaster;

    function setUp() public {
        vm.chainId(421614);
        helper = new KernelGatewayAttestationHelperCallable();
        token = new MockGatewayTarget();
        clearinghouse = new MockGatewayTarget();
        router = new MockGatewayTarget();
        engine = new MockGatewayTarget();
        protectionBook = new MockGatewayTarget();
        impl = new MockGatewayImpl();
        validator = new MockGatewayValidator();
        account = new MockGatewayAccount(address(validator));
        factory = new MockGatewayFactory(address(impl));
        factory.setDerived(address(account));
        validator.setOwner(address(account), OWNER);
        entryPoint = new MockGatewayEntryPoint();
        entryPoint.setNonce(address(account), 7);
        entryPoint.setBalance(address(account), 12345);
        paymaster = new MockGatewayPaymaster(
            address(entryPoint),
            address(factory),
            address(impl),
            address(validator),
            SIGNER,
            address(account).codehash,
            POLICY_ID
        );
        entryPoint.setBalance(address(paymaster), 500_000_000_000_000_000);
        vm.deal(address(account), 99999);
    }

    function _stack() private view returns (KernelGatewayAttestationHelperCore.KernelStackInput memory) {
        return KernelGatewayAttestationHelperCore.KernelStackInput({
            expectedChainId: 421614,
            entryPoint: address(entryPoint),
            entryPointCodeHash: address(entryPoint).codehash,
            factory: address(factory),
            factoryCodeHash: address(factory).codehash,
            implementation: address(impl),
            implementationCodeHash: address(impl).codehash,
            validator: address(validator),
            validatorCodeHash: address(validator).codehash,
            accountCodeHash: address(account).codehash
        });
    }

    function _targets() private view returns (KernelGatewayAttestationHelperCore.PerpsTargetsInput memory) {
        return KernelGatewayAttestationHelperCore.PerpsTargetsInput({
            settlementToken: address(token),
            settlementTokenCodeHash: address(token).codehash,
            marginClearinghouse: address(clearinghouse),
            marginClearinghouseCodeHash: address(clearinghouse).codehash,
            orderRouter: address(router),
            orderRouterCodeHash: address(router).codehash,
            cfdEngine: address(engine),
            cfdEngineCodeHash: address(engine).codehash,
            positionProtectionBook: address(protectionBook),
            positionProtectionBookCodeHash: address(protectionBook).codehash
        });
    }

    function _query(address sender, address factoryOwner, bool allowDeployed, bool readNonce, bool readFunds)
        private
        pure
        returns (KernelGatewayAttestationHelperCore.AccountQueryInput memory)
    {
        return KernelGatewayAttestationHelperCore.AccountQueryInput({
            checkAccount: true,
            sender: sender,
            factoryOwner: factoryOwner,
            allowDeployedFactory: allowDeployed,
            readNonce: readNonce,
            readFunds: readFunds
        });
    }

    function _manifestQuery()
        private
        pure
        returns (KernelGatewayAttestationHelperCore.AccountQueryInput memory)
    {
        return KernelGatewayAttestationHelperCore.AccountQueryInput({
            checkAccount: false,
            sender: address(0),
            factoryOwner: address(0),
            allowDeployedFactory: false,
            readNonce: false,
            readFunds: false
        });
    }

    function _sponsor(bool checkSponsor)
        private
        view
        returns (KernelGatewayAttestationHelperCore.SponsorQueryInput memory)
    {
        return KernelGatewayAttestationHelperCore.SponsorQueryInput({
            checkSponsor: checkSponsor,
            paymaster: address(paymaster),
            paymasterCodeHash: address(paymaster).codehash,
            paymasterSigner: SIGNER,
            paymasterPolicyId: POLICY_ID
        });
    }

    function test_VerifiesDeployedAccountNonceFundsAndPaymasterInOneCall() public view {
        KernelGatewayAttestationHelperCore.AttestationOutput memory out =
            helper.attest(_stack(), _targets(), _query(address(account), address(0), false, true, true), _sponsor(true));
        require(out.accountStatus == 0, "account ok");
        require(out.owner == OWNER, "owner matches");
        require(out.deployed, "deployed");
        require(out.nonce == 7, "nonce matches");
        require(out.accountDeposit == 12345, "deposit matches");
        require(out.accountBalance == 99999, "balance matches");
        require(out.sponsorStatus == 1, "sponsor ok");
        require(out.paymasterPaused == 0, "unpaused");
        require(out.paymasterMaxCost == 10_000_000_000_000_000, "max cost");
        require(out.paymasterMaxValidity == 330, "max validity");
        require(out.paymasterDeposit == 500_000_000_000_000_000, "paymaster deposit");
    }

    function test_DeploylessConstructorReturnsExact352ByteStaticEncoding() public {
        KernelGatewayAttestationHelperCore.KernelStackInput memory stack = _stack();
        KernelGatewayAttestationHelperCore.PerpsTargetsInput memory targets = _targets();
        KernelGatewayAttestationHelperCore.AccountQueryInput memory query =
            _query(address(account), address(0), false, true, true);
        KernelGatewayAttestationHelperCore.SponsorQueryInput memory sponsor = _sponsor(true);

        // Verify constructor args are 31 flat 32-byte words (992 bytes) with no dynamic offsets.
        bytes memory args = abi.encode(stack, targets, query, sponsor);
        require(args.length == 31 * 32, "31 static words");

        address deployed = address(new KernelGatewayAttestationHelper(stack, targets, query, sponsor));
        bytes memory raw = deployed.code;
        require(raw.length == 11 * 32, "11 static output words");

        KernelGatewayAttestationHelperCore.AttestationOutput memory decoded =
            abi.decode(raw, (KernelGatewayAttestationHelperCore.AttestationOutput));
        require(decoded.accountStatus == 0 && decoded.owner == OWNER && decoded.deployed, "decoded account");
        require(decoded.nonce == 7 && decoded.accountDeposit == 12345 && decoded.accountBalance == 99999, "decoded reads");
        require(decoded.sponsorStatus == 1 && decoded.paymasterDeposit == 500_000_000_000_000_000, "decoded sponsor");
    }

    function test_HandlesCounterfactualAndReplaySemantics() public {
        address counterfactual = address(0x5555555555555555555555555555555555555555);
        factory.setDerived(counterfactual);
        entryPoint.setNonce(counterfactual, 0);

        KernelGatewayAttestationHelperCore.AttestationOutput memory cf =
            helper.attest(_stack(), _targets(), _query(counterfactual, OWNER, false, true, false), _sponsor(false));
        require(cf.accountStatus == 0 && cf.owner == OWNER && !cf.deployed && cf.nonce == 0, "counterfactual ok");
        require(cf.sponsorStatus == 0, "sponsor skipped");

        // Fresh factory data rejected on deployed account
        factory.setDerived(address(account));
        KernelGatewayAttestationHelperCore.AttestationOutput memory rejected =
            helper.attest(_stack(), _targets(), _query(address(account), OWNER, false, true, false), _sponsor(false));
        require(rejected.accountStatus == 4, "deployed with factory rejected");

        // Replay factory data allowed on deployed account when owner matches
        KernelGatewayAttestationHelperCore.AttestationOutput memory replayOk =
            helper.attest(_stack(), _targets(), _query(address(account), OWNER, true, false, false), _sponsor(false));
        require(replayOk.accountStatus == 0 && replayOk.owner == OWNER && replayOk.deployed, "replay ok");

        // Replay factory data rejected when owner mismatches
        address otherOwner = address(0x9999999999999999999999999999999999999999);
        KernelGatewayAttestationHelperCore.AttestationOutput memory replayBad =
            helper.attest(_stack(), _targets(), _query(address(account), otherOwner, true, false, false), _sponsor(false));
        require(replayBad.accountStatus == 7, "replay owner mismatch");
    }

    function test_AllowsEip7702DelegatedOwnerAndRejectsContractOrMalformedOwners() public {
        vm.etch(OWNER, hex"ef01001111111111111111111111111111111111111111");
        KernelGatewayAttestationHelperCore.AttestationOutput memory delegatedOk =
            helper.attest(_stack(), _targets(), _query(address(account), address(0), false, true, false), _sponsor(false));
        require(delegatedOk.accountStatus == 0 && delegatedOk.owner == OWNER, "canonical EIP-7702 owner allowed");

        // 23-byte non-EIP-7702 contract bytecode (wrong prefix)
        vm.etch(OWNER, hex"60006000f3111111111111111111111111111111111111");
        require(
            helper.attest(_stack(), _targets(), _query(address(account), address(0), false, true, false), _sponsor(false))
                .accountStatus == 9,
            "23-byte contract rejected"
        );

        // 22-byte contract bytecode
        vm.etch(OWNER, hex"60006000f31111111111111111111111111111111111");
        require(
            helper.attest(_stack(), _targets(), _query(address(account), address(0), false, true, false), _sponsor(false))
                .accountStatus == 9,
            "22-byte contract rejected"
        );

        // 24-byte contract bytecode
        vm.etch(OWNER, hex"60006000f311111111111111111111111111111111111100");
        require(
            helper.attest(_stack(), _targets(), _query(address(account), address(0), false, true, false), _sponsor(false))
                .accountStatus == 9,
            "24-byte contract rejected"
        );

        // Regular smart-contract wallet bytecode
        vm.etch(OWNER, hex"60006000f3");
        require(
            helper.attest(_stack(), _targets(), _query(address(account), address(0), false, true, false), _sponsor(false))
                .accountStatus == 9,
            "contract owner rejected"
        );
    }

    function test_RejectsMismatchedTargetsStackRootAndDerivation() public {
        KernelGatewayAttestationHelperCore.PerpsTargetsInput memory badTargets = _targets();
        badTargets.orderRouterCodeHash = bytes32(uint256(1));
        require(
            helper.attest(_stack(), badTargets, _query(address(account), address(0), false, true, false), _sponsor(false))
                .accountStatus == 2,
            "perps target mismatch"
        );

        KernelGatewayAttestationHelperCore.KernelStackInput memory badChain = _stack();
        badChain.expectedChainId = 1;
        require(
            helper.attest(badChain, _targets(), _query(address(account), address(0), false, true, false), _sponsor(false))
                .accountStatus == 1,
            "chain mismatch"
        );

        KernelGatewayAttestationHelperCore.KernelStackInput memory badStack = _stack();
        badStack.factoryCodeHash = bytes32(uint256(2));
        require(
            helper.attest(badStack, _targets(), _query(address(account), address(0), false, true, false), _sponsor(false))
                .accountStatus == 3,
            "kernel stack mismatch"
        );

        account.setRoot(bytes21(0));
        require(
            helper.attest(_stack(), _targets(), _query(address(account), address(0), false, true, false), _sponsor(false))
                .accountStatus == 6,
            "root mismatch"
        );

        account.setRoot(bytes21(abi.encodePacked(bytes1(0x01), address(validator))));
        factory.setDerived(address(0xdead));
        require(
            helper.attest(_stack(), _targets(), _query(address(account), address(0), false, true, false), _sponsor(false))
                .accountStatus == 10,
            "factory derivation mismatch"
        );
    }

    function test_PaymasterErrorsPreserveAccountAndPausedPrecedence() public {
        // Codehash mismatch
        KernelGatewayAttestationHelperCore.SponsorQueryInput memory badHash = _sponsor(true);
        badHash.paymasterCodeHash = bytes32(uint256(99));
        KernelGatewayAttestationHelperCore.AttestationOutput memory outHash =
            helper.attest(_stack(), _targets(), _query(address(account), address(0), false, true, false), badHash);
        require(outHash.accountStatus == 0 && outHash.owner == OWNER, "account still returned");
        require(outHash.sponsorStatus == 2, "paymaster codehash mismatch");

        // Pin mismatch
        paymaster.setPolicyId(bytes32(uint256(77)));
        KernelGatewayAttestationHelperCore.AttestationOutput memory outPin =
            helper.attest(_stack(), _targets(), _query(address(account), address(0), false, true, false), _sponsor(true));
        require(outPin.accountStatus == 0 && outPin.sponsorStatus == 3, "paymaster pin mismatch");

        // Paused precedence even when maxSponsoredCost returns empty bytes
        BrokenCostPaymaster pausedBroken = new BrokenCostPaymaster(
            address(entryPoint),
            address(factory),
            address(impl),
            address(validator),
            SIGNER,
            address(account).codehash,
            POLICY_ID,
            true
        );
        KernelGatewayAttestationHelperCore.SponsorQueryInput memory pausedSponsor = KernelGatewayAttestationHelperCore.SponsorQueryInput({
            checkSponsor: true,
            paymaster: address(pausedBroken),
            paymasterCodeHash: address(pausedBroken).codehash,
            paymasterSigner: SIGNER,
            paymasterPolicyId: POLICY_ID
        });
        KernelGatewayAttestationHelperCore.AttestationOutput memory outPaused =
            helper.attest(_stack(), _targets(), _query(address(account), address(0), false, true, false), pausedSponsor);
        require(outPaused.accountStatus == 0 && outPaused.sponsorStatus == 4 && outPaused.paymasterPaused == 1, "paused takes precedence");

        // Unpaused broken maxSponsoredCost returns SPONSOR_STATE_INVALID
        BrokenCostPaymaster unpausedBroken = new BrokenCostPaymaster(
            address(entryPoint),
            address(factory),
            address(impl),
            address(validator),
            SIGNER,
            address(account).codehash,
            POLICY_ID,
            false
        );
        KernelGatewayAttestationHelperCore.SponsorQueryInput memory brokenSponsor = KernelGatewayAttestationHelperCore.SponsorQueryInput({
            checkSponsor: true,
            paymaster: address(unpausedBroken),
            paymasterCodeHash: address(unpausedBroken).codehash,
            paymasterSigner: SIGNER,
            paymasterPolicyId: POLICY_ID
        });
        KernelGatewayAttestationHelperCore.AttestationOutput memory outBroken =
            helper.attest(_stack(), _targets(), _query(address(account), address(0), false, true, false), brokenSponsor);
        require(outBroken.accountStatus == 0 && outBroken.sponsorStatus == 5, "invalid paymaster state");
    }

    function test_ManifestModeSkipsAccountAndChecksStackTargetsAndSponsorIndependently() public {
        KernelGatewayAttestationHelperCore.AttestationOutput memory ok =
            helper.attest(_stack(), _targets(), _manifestQuery(), _sponsor(true));
        require(ok.accountStatus == 0, "manifest stack/targets ok");
        require(ok.owner == address(0) && !ok.deployed && ok.nonce == 0, "account skipped");
        require(ok.accountDeposit == 0 && ok.accountBalance == 0, "funds skipped");
        require(ok.sponsorStatus == 1, "manifest sponsor ok");
        require(ok.paymasterPaused == 0 && ok.paymasterMaxCost == 10_000_000_000_000_000, "manifest paymaster state");
        require(ok.paymasterMaxValidity == 330 && ok.paymasterDeposit == 500_000_000_000_000_000, "manifest paymaster deposit");

        // Deployless constructor path works identically in manifest mode.
        address deployed = address(new KernelGatewayAttestationHelper(_stack(), _targets(), _manifestQuery(), _sponsor(true)));
        bytes memory raw = deployed.code;
        require(raw.length == 11 * 32, "manifest 11 output words");
        KernelGatewayAttestationHelperCore.AttestationOutput memory decoded =
            abi.decode(raw, (KernelGatewayAttestationHelperCore.AttestationOutput));
        require(decoded.accountStatus == 0 && decoded.owner == address(0) && decoded.sponsorStatus == 1, "decoded manifest");

        // Sponsor failure leaves accountStatus == 0 so eth readiness stays independent of sponsorship.
        paymaster.setPaused(true);
        KernelGatewayAttestationHelperCore.AttestationOutput memory paused =
            helper.attest(_stack(), _targets(), _manifestQuery(), _sponsor(true));
        require(paused.accountStatus == 0 && paused.sponsorStatus == 4 && paused.paymasterPaused == 1, "paused sponsor keeps stack ok");
        paymaster.setPaused(false);

        // Stack/target/chain failures fail closed before sponsor checks.
        KernelGatewayAttestationHelperCore.PerpsTargetsInput memory badTargets = _targets();
        badTargets.cfdEngineCodeHash = bytes32(uint256(5));
        KernelGatewayAttestationHelperCore.AttestationOutput memory targetFail =
            helper.attest(_stack(), badTargets, _manifestQuery(), _sponsor(true));
        require(targetFail.accountStatus == 2 && targetFail.sponsorStatus == 0, "target mismatch skips sponsor");

        // Explicit checkAccount=true still rejects address(0) sender.
        KernelGatewayAttestationHelperCore.AttestationOutput memory zeroSender =
            helper.attest(_stack(), _targets(), _query(address(0), address(0), false, false, false), _sponsor(false));
        require(zeroSender.accountStatus == 8, "checkAccount=true rejects zero sender");
    }
}
