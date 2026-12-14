// SPDX-License-Identifier: MIT
pragma solidity >=0.6.9;

contract NativeDedup {
    function noop() public {}
    function echidna_after_call() public pure returns (bool) { return false; }
}

contract FoundryDedup {
    bool public constant IS_TEST = true;

    // Returning successfully violates testFail even though the state is unchanged.
    function testFail_noop() public pure {}
}
