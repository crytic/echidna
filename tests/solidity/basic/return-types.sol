contract NoOutput {
    function value() external pure {}
}

contract TwoOutputs {
    function value() external pure returns (uint256, bool) {
        return (42, true);
    }
}
