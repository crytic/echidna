// SPDX-License-Identifier: MIT
pragma solidity >=0.6.9;

contract ImmutableReader {
    uint256 private immutable marker;
    constructor(uint256 value) public { marker = value; }
    function read() public view returns (uint256) {
        return marker;
    }
}

contract StatefulChecks {
    ImmutableReader private reader = new ImmutableReader(123);
    function readMarker() public { x = reader.read(); }

    bool private ready;
    bool private flag;
    uint256 private x;
    uint256 private timestamp;
    uint256 private number;
    address private writer;
    address private origin;
    uint256 private preparedTimestamp;
    uint256 private preparedNumber;

    function prepare() public {
        ready = true;
        preparedTimestamp = block.timestamp;
        preparedNumber = block.number;
    }
    function enable() public { flag = true; }

    function set(uint256 value) public {
        require(ready && value < 100);
        x = value;
        timestamp = block.timestamp;
        number = block.number;
        writer = msg.sender;
        origin = tx.origin;
    }

    function echidna_value() public view returns (bool) { return x != 42; }
    function echidna_noarg() public view returns (bool) { return !flag; }

    function echidna_reverts() public view returns (bool) {
        require(x != 43);
        return true;
    }

    function echidna_revert_expected() public view returns (bool) {
        require(x == 44);
        return true;
    }

    function echidna_context() public view returns (bool) {
        return timestamp == block.timestamp && number == block.number
            && msg.sender == address(0xcafe) && tx.origin == address(0xcafe)
            && writer == origin;
    }

    function echidna_delay() public view returns (bool) {
        return x != 47 || timestamp == preparedTimestamp || number == preparedNumber;
    }

    function echidna_loop() public view returns (bool) {
        if (x == 45) { while (true) {} }
        return true;
    }

    function check_sender() public view {
        assert(x != 46 || msg.sender == writer);
    }
}
