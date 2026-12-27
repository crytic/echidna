// SPDX-License-Identifier: MIT
pragma solidity ^0.8.0;

contract Echo {
    function echo(uint256 x) external pure returns (uint256) {
        return x;
    }
}

contract VerificationPanics {
    Echo private target;

    // Without IS_TEST this is an ordinary function, not a deployment hook.
    function setUp() public {
        target = new Echo();
    }

    function prove_target(uint256 x) public view {
        assert(target.echo(x) != x);
    }

    // A successful overload cannot make the call to the unset target valid.
    function prove_target() public pure {}

    function prove_rounding(uint256 up, uint256 down) public pure {
        require(up <= down);
        assert(up - down <= 1);
    }

    function prove_increment(uint8 x) public pure {
        assert(x + 1 > x);
    }

    function prove_division(uint256 x) public pure {
        assert(1 / x <= 1);
    }

    function prove_modulo(uint256 x) public pure {
        assert(1 % x < x);
    }

    function prove_guarded(uint8 x) public pure {
        require(x < type(uint8).max);
        assert(x + 1 > x);
    }
}
