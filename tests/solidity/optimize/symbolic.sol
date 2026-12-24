contract SymbolicOptimization {
    int256 private score = -10;

    function step(uint256 key) public {
        if (score == -10 && key == 41) score = -3;
        else if (score == -3 && key == 42) score = 7;
    }

    function echidna_score() public view returns (int256) {
        return score;
    }

    function echidna_negative() public view returns (int256) {
        require(score < 0);
        return score;
    }
}
