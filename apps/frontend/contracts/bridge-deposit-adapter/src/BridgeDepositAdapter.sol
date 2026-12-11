// SPDX-License-Identifier: AGPL-3.0-only
pragma solidity 0.8.39;

interface IERC20Minimal {
    function balanceOf(address account) external view returns (uint256);
    function allowance(address owner, address spender) external view returns (uint256);
    function approve(address spender, uint256 value) external returns (bool);
    function transferFrom(address from, address to, uint256 value) external returns (bool);
}

interface IMarginClearinghouse {
    function settlementAsset() external view returns (address);
    function depositFor(address account, uint256 amount) external;
}

/// @title BridgeDepositAdapter
/// @notice Immutable, stateless, zero-custody adapter that forwards dynamically
///         received Arbitrum USDG directly into Plether's MarginClearinghouse via
///         `depositFor(beneficiary, amount)` inside a single cross-chain or
///         same-chain LI.FI `contractCalls` execution.
/// @dev Designed to work with both approval-based executors (LI.FI `Executor` /
///      `LibSwap`, which calls `maxApproveERC20` then invokes `callTo`) and
///      push-based relayers that transfer USDG directly to this contract before
///      calling `deposit`. Never holds idle balances, has no owner/admin, and
///      rejects native ETH transfers.
contract BridgeDepositAdapter {
    uint256 private constant UNLOCKED = 1;
    uint256 private constant LOCKED = 2;

    IERC20Minimal public immutable USDG;
    IMarginClearinghouse public immutable MARGIN_CLEARINGHOUSE;

    uint256 private _lock = UNLOCKED;

    event BridgeMarginDeposited(address indexed caller, address indexed beneficiary, uint256 amount);

    error InvalidToken();
    error InvalidClearinghouse();
    error SettlementAssetMismatch(address expected, address actual);
    error InvalidBeneficiary();
    error InvalidMinAmount();
    error InsufficientDepositAmount(uint256 actual, uint256 minAmount);
    error TokenTransferFromFailed();
    error TokenApproveFailed();
    error ResidualBalance(uint256 remaining);
    error Reentrancy();

    modifier nonReentrant() {
        _nonReentrantBefore();
        _;
        _nonReentrantAfter();
    }

    function _nonReentrantBefore() private {
        if (_lock != UNLOCKED) revert Reentrancy();
        _lock = LOCKED;
    }

    function _nonReentrantAfter() private {
        _lock = UNLOCKED;
    }

    constructor(address usdg_, address marginClearinghouse_) {
        if (usdg_ == address(0) || usdg_.code.length == 0) revert InvalidToken();
        if (
            marginClearinghouse_ == address(0)
                || marginClearinghouse_ == usdg_
                || marginClearinghouse_.code.length == 0
        ) {
            revert InvalidClearinghouse();
        }
        address clearinghouseAsset = IMarginClearinghouse(marginClearinghouse_).settlementAsset();
        if (clearinghouseAsset != usdg_) {
            revert SettlementAssetMismatch(usdg_, clearinghouseAsset);
        }
        USDG = IERC20Minimal(usdg_);
        MARGIN_CLEARINGHOUSE = IMarginClearinghouse(marginClearinghouse_);
    }

    /// @notice Pulls any approved USDG balance from `msg.sender` plus any USDG
    ///         already held by this adapter, then deposits the full amount into
    ///         Plether's MarginClearinghouse for `beneficiary`.
    /// @param beneficiary Plether Margin Account (Kernel Trading Account) to credit.
    ///                    Works for both deployed and counterfactual Kernel accounts.
    /// @param minAmount Minimum USDG atoms required (must be >= 1). Reverts cleanly
    ///                  if unmet so LI.FI's Receiver refunds to `toFallbackAddress`.
    /// @return deposited Exact USDG atoms deposited into `MARGIN_CLEARINGHOUSE`.
    function deposit(address beneficiary, uint256 minAmount) external nonReentrant returns (uint256 deposited) {
        if (
            beneficiary == address(0)
                || beneficiary == address(this)
                || beneficiary == address(USDG)
                || beneficiary == address(MARGIN_CLEARINGHOUSE)
        ) {
            revert InvalidBeneficiary();
        }
        if (minAmount == 0) revert InvalidMinAmount();

        address usdg = address(USDG);
        uint256 callerAllowance = USDG.allowance(msg.sender, address(this));
        if (callerAllowance != 0) {
            uint256 callerBalance = USDG.balanceOf(msg.sender);
            uint256 pullAmount = callerAllowance < callerBalance ? callerAllowance : callerBalance;
            if (pullAmount != 0) {
                _safeTransferFrom(usdg, msg.sender, address(this), pullAmount);
            }
        }

        deposited = USDG.balanceOf(address(this));
        if (deposited < minAmount) revert InsufficientDepositAmount(deposited, minAmount);

        address clearinghouse = address(MARGIN_CLEARINGHOUSE);
        if (USDG.allowance(address(this), clearinghouse) != 0) {
            _safeApprove(usdg, clearinghouse, 0);
        }
        _safeApprove(usdg, clearinghouse, deposited);

        MARGIN_CLEARINGHOUSE.depositFor(beneficiary, deposited);

        uint256 remaining = USDG.balanceOf(address(this));
        if (remaining != 0) revert ResidualBalance(remaining);
        if (USDG.allowance(address(this), clearinghouse) != 0) {
            _safeApprove(usdg, clearinghouse, 0);
        }

        emit BridgeMarginDeposited(msg.sender, beneficiary, deposited);
    }

    function _safeTransferFrom(address token, address from, address to, uint256 amount) private {
        (bool ok, bytes memory ret) = token.call(
            abi.encodeWithSelector(IERC20Minimal.transferFrom.selector, from, to, amount)
        );
        if (!ok || (ret.length != 0 && !abi.decode(ret, (bool)))) {
            revert TokenTransferFromFailed();
        }
    }

    function _safeApprove(address token, address spender, uint256 amount) private {
        (bool ok, bytes memory ret) = token.call(
            abi.encodeWithSelector(IERC20Minimal.approve.selector, spender, amount)
        );
        if (!ok || (ret.length != 0 && !abi.decode(ret, (bool)))) {
            revert TokenApproveFailed();
        }
    }
}
