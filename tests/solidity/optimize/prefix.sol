contract PrefixOptimization {
    int256 private score;

    function step(uint256 key) public {
        if (score == 1) score = key == 42 ? int256(3) : int256(2);
        else score = key == 123456789 ? int256(1) : int256(0);
    }

    function echidna_score() public view returns (int256) {
        return score;
    }
}
