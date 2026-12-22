contract OptimizationPaths {
    uint256 private choice;

    function set(uint256 x) public {
        choice = x;
    }

    function echidna_score() public view returns (int256) {
        if (choice == 1) return -3;
        if (choice == 2) return 2;
        if (choice == 3) return 3;
        if (choice == 4) return 4;
        if (choice == 5) return 5;
        if (choice == 6) return 6;
        if (choice == 7) return 7;
        if (choice == 8) return 8;
        if (choice == 9) return 9;
        if (choice == 10) return 10;
        if (choice == 11) return 11;
        if (choice == 12) return 12;
        return -10;
    }
}
