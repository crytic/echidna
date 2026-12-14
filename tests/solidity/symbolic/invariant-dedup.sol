// SPDX-License-Identifier: MIT
pragma solidity >=0.6.9;

// Run NativeDedup in property mode and FoundryDedup in verification mode.
// Both must report a failure. Use the same sender and deployer so that noop()
// returns to the initial state key, including its account nonce information.
// Echidna config (YAML):
//   workers: 0
//   disableSlither: true
//   symExec: true
//   symExecSeqLen: 2
//   sender: ["0x10000"]
//   deployer: "0x10000"
//   maxValue: 0
//   maxTimeDelay: 0
//   maxBlockDelay: 0

contract NativeDedup {
    function noop() public {}
    function echidna_after_call() public pure returns (bool) { return false; }
}

contract FoundryDedup {
    bool public constant IS_TEST = true;

    // Returning successfully violates testFail even though the state is unchanged.
    function testFail_noop() public pure {}
}
