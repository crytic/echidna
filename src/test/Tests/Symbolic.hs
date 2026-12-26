module Tests.Symbolic (symbolicTests) where

import Data.IORef (readIORef)
import Test.Tasty (TestTree, testGroup)

import Common (testContract', testContractNamed, solcV, solved, solvedByWorker, passed, verified, proven, solvedLen)
import Echidna.Types (ExecException(..))
import Echidna.Types.Config (Env(..))
import Echidna.Types.Test (EchidnaTest(..), TestState(..), getAssertionSignature, isSuccessful, isVerified)
import Echidna.Types.Worker (WorkerType(..))
import Tests.FoundryVerification (foundryVerificationTests)
import Tests.Invariant (invariantTests)
import Tests.Keccak (keccakTests)
import Tests.StatefulSymbolic (statefulSymbolicTests)
import Tests.SymbolicContext (symbolicContextTests, symbolicNoCallTests)

symbolicTests :: TestTree
symbolicTests = testGroup "Symbolic tests" $
  map (\conf ->
    testContract' "symbolic/verify.sol" (Just "VulnerableContract") (Just (>= solcV (0,6,9))) (Just conf) True SymbolicWorker
      [ ("simple passed", solved "simple")
      , ("array passed", solved "array")
      , ("negative passed", solved "negative")
      , ("close passed", solved "close")
      , ("far not verified", verified "far")
      , ("correct not verified", verified "correct")
      ]
  ) ["symbolic/verify.yaml", "symbolic/verify.bitwuzla.yaml"]
  ++ [ testContract' "symbolic/verify-property.sol" (Just "PropertyVerifyTest") (Just (>= solcV (0,6,9)))
         (Just "symbolic/verify-property.yaml") True SymbolicWorker
         [ ("property falsified after one call", solvedLen 1 "echidna_x_is_not_ten")
         , ("unreachable value stays open", passed "echidna_x_is_not_one")
         , ("even value falsifies property", solved "echidna_y_below_40")
         , ("timestamp-dependent property falsified", solved "echidna_locked_before_1000")
         ]
     , testContract' "symbolic/verify-assertion-noarg.sol" (Just "AssertionNoArgTest") (Just (>= solcV (0,6,9)))
         (Just "symbolic/verify-assertion-noarg.yaml") True SymbolicWorker
         [ ("assertion falsified after two calls", solvedLen 2 "check_x_not_ten")
         , ("second assertion falsified", solved "check_y_below_100")
         , ("unreachable assertion stays open", passed "check_x_not_one")
         ]
     , testContract' "symbolic/verification-panics.sol" (Just "VerificationPanics") (Just (>= solcV (0,8,0)))
         (Just "symbolic/verify.bitwuzla.yaml") True SymbolicWorker
         [ ("subtraction panics before the assertion", solved "prove_rounding")
         , ("addition overflow is replayed", solved "prove_increment")
         , ("division by zero is replayed", solved "prove_division")
         , ("modulo by zero is replayed", solved "prove_modulo")
         , ("ordinary require still restricts inputs", proven "prove_guarded")
         , ("uninitialized target cannot be verified via a successful overload", \(env, _) -> do
              tests <- traverse readIORef env.testRefs
              let named sig = filter ((== sig) . getAssertionSignature) tests
              pure $ case (named "prove_target(uint256)", named "prove_target()") of
                ([t@EchidnaTest{state = Failed (NoSuccessfulCall "prove_target(uint256)")}], [ok]) ->
                  not (isSuccessful [t]) && isVerified ok
                _ -> False)
         ]
     , testContract' "symbolic/motiv.sol" (Just "Motiv") (Just (>= solcV (0,6,9)))
         (Just "symbolic/motiv.yaml") False SymbolicWorker
         [ ("h falsified by the symbolic worker", solvedByWorker 1 "h")
         , ("three-call counterexample", solvedLen 3 "h")
         ]
     ]
  ++ ([
    -- dynamic (bytes) calldata: hevm concretizes it up to maxDynSize (128 bytes),
    -- so the symbolic worker can solve it. Run under bitwuzla only.
    testContract' "symbolic/verify.sol" (Just "VulnerableContract") (Just (>= solcV (0,6,9))) (Just "symbolic/verify.bitwuzla.yaml") True SymbolicWorker
      [ ("dynamic passed", solved "dynamic") ]
    -- This test is commented out because it requires a specific setup where both the FuzzWorker and SymbolicWorker are used.
    -- If you run the symbolic worker alone, it will hang indefinitely.
    --, testContract' "symbolic/explore.sol" Nothing Nothing (Just "symbolic/explore.yaml") True SymbolicWorker
    --  [ ("f passed", solved "f")
    --]
  ] :: [TestTree])
  ++ map arithmeticTest ["symbolic/verify.yaml", "symbolic/verify.bitwuzla.yaml"]
  ++ map arithmeticAbstractionTest ["symbolic/verify.yaml", "symbolic/verify.bitwuzla.yaml"]
  ++ map calldataLimitTest ["symbolic/verify.bitwuzla.yaml", "symbolic/calldata-limit.yaml"]
  ++ [keccakTests, statefulSymbolicTests, invariantTests, symbolicContextTests, symbolicNoCallTests, foundryVerificationTests]
  where
    calldataLimitTest conf =
      testContractNamed ("symbolic/calldata-limit.sol (" ++ conf ++ ")")
        "symbolic/calldata-limit.sol" (Just "CalldataLimit") (Just (>= solcV (0,6,9))) (Just conf) True SymbolicWorker
        [ ("oversized calldata is an error, not a proof", \(env, _) -> do
            tests <- traverse readIORef env.testRefs
            pure $ not (isSuccessful tests) && case tests of
              [EchidnaTest{state = Failed (SymbolicCalldataTooLarge "checkTooLarge(uint256[128])" 4100 4096)}] -> True
              _ -> False)
        ]

    arithmeticTest conf =
      testContractNamed ("symbolic/arithmetic.sol (" ++ conf ++ ")")
        "symbolic/arithmetic.sol" (Just "Arithmetic") Nothing (Just conf) True SymbolicWorker
        [ ("division/multiplication bound proved", proven "divMulBound")
        , ("remainder bound proved", proven "modBound")
        , ("spurious multiplication counterexample rejected", proven "mulRefinement")
        , ("division counterexample reproduced", solved "divCounterexample")
        , ("multiplication counterexample reproduced", solved "mulCounterexample")
        ]

    arithmeticAbstractionTest conf =
      testContractNamed ("symbolic/arithmetic-abstraction.sol (" ++ conf ++ ")")
        "symbolic/arithmetic-abstraction.sol" (Just "ArithmeticAbstraction") Nothing (Just conf) True SymbolicWorker
        [ ("multiplication monotonicity proved", proven "mulMonotone") ]
