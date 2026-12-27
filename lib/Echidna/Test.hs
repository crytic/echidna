{-# LANGUAGE GADTs #-}

module Echidna.Test where

import Control.Monad.Catch (MonadThrow)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.Reader.Class (MonadReader, asks)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Map qualified as Map
import Data.Maybe (maybeToList)
import Data.Text (Text)
import Data.Text qualified as T
import Prelude hiding (Word)
import System.Mem.StableName (makeStableName)

import EVM.ABI (AbiValue(..), AbiType(..), encodeAbiValue, decodeAbiValue)
import EVM.Dapp (DappInfo)
import EVM.Solidity (Method(..), Mutability(..), SolcContract(..))
import EVM.Types hiding (Env)

import Echidna.ABI
import Echidna.Events (Events, decodeRevert, extractEvents, hasEventNamed, prepareEventQuery)
import Echidna.Exec
import Echidna.SymExec.Symbolic (forceBuf)
import Echidna.Types.Config
import Echidna.Types.Signature (FunctionName, SolSignature)
import Echidna.Types.Test
import Echidna.Types.Tx (Tx, TxConf(..), basicTx, TxResult(..), getResult)

--- | Possible responses to a call to an Echidna test: @true@, @false@, @REVERT@, and ???.
data CallRes = ResFalse | ResTrue | ResRevert | ResOther
  deriving (Eq, Show)

--- | Given a 'VMResult', classify it assuming it was the result of a call to an Echidna test.
classifyRes :: VMResult Concrete -> CallRes
classifyRes (VMSuccess b)
  | forceBuf b == encodeAbiValue (AbiBool True)  = ResTrue
  | forceBuf b == encodeAbiValue (AbiBool False) = ResFalse
  | otherwise                                    = ResOther
classifyRes Reversion = ResRevert
classifyRes _         = ResOther

getResultFromVM :: VM Concrete -> TxResult
getResultFromVM vm =
  case vm.result of
    Just r -> getResult r
    Nothing -> error "getResultFromVM failed"

createTest :: TestType -> EchidnaTest
createTest m = EchidnaTest Open m v [] Stop Nothing Nothing
  where v = case m of
              PropertyTest _ _     -> BoolValue True
              OptimizationTest _ _ -> IntValue minBound
              _                    -> NoValue

validateTestModeError :: String
validateTestModeError =
  "Invalid test mode (should be property, assertion, foundry, optimization, overflow, exploration or verification)"

validateTestMode :: String -> TestMode
validateTestMode s = case s of
  "property"     -> s
  "assertion"    -> s
  "foundry"      -> s
  "exploration"  -> s
  "overflow"     -> s
  "optimization" -> s
  "verification" -> s
  _              -> error validateTestModeError

isAssertionMode :: TestMode -> Bool
isAssertionMode "assertion" = True
isAssertionMode _           = False

isVerificationMode :: TestMode -> Bool
isVerificationMode "verification" = True
isVerificationMode _              = False

isExplorationMode :: TestMode -> Bool
isExplorationMode "exploration" = True
isExplorationMode _             = False

isPropertyMode :: TestMode -> Bool
isPropertyMode "property" = True
isPropertyMode _          = False

isFoundryMode :: TestMode -> Bool
isFoundryMode "foundry" = True
isFoundryMode _          = False

-- | Verification retains the Foundry conventions of IS_TEST harnesses, just
-- as deployment already uses that marker to run setUp().
isFoundryVerification :: TestMode -> SolcContract -> Bool
isFoundryVerification mode contract = isVerificationMode mode
  && any (\m -> m.name == "IS_TEST" && null m.inputs) (Map.elems contract.abiMap)

-- | Single-call verification defaults to named tests. Bounded searches also
-- include state-changing handlers, including ones without arguments. Explicit
-- targets may include other helpers, but setup is never a campaign action.
isFoundryVerificationMethod :: Int -> [Text] -> Method -> Bool
isFoundryVerificationMethod depth targets method = method.name `notElem` ["setUp", "IS_TEST"]
  && (isFoundryTestName method.name || isFoundryInvariantName method.name
      || isFoundrySymbolicName method.name
      || method.name `elem` targets || method.methodSignature `elem` targets
      || (depth > 1 && method.mutability `notElem` [Pure, View]))

isOptimizationMode :: TestMode -> Bool
isOptimizationMode "optimization" = True
isOptimizationMode _               = False

-- The following predicates classify function names following the Foundry
-- naming conventions, mirroring @TestFunctionKind::classify@:
-- https://github.com/foundry-rs/foundry/blob/master/crates/common/src/traits.rs

-- | @test*@ functions are tests: unit tests when they take no arguments,
-- fuzz tests when they do.
isFoundryTestName :: Text -> Bool
isFoundryTestName = T.isPrefixOf "test"

-- | @testFail*@ functions are tests that are expected to revert, so their
-- outcome is inverted with respect to a plain @test*@ function.
isFoundryTestFailName :: Text -> Bool
isFoundryTestFailName = T.isPrefixOf "testFail"

-- | @invariant*@ and @statefulFuzz*@ functions are stateful (invariant) tests,
-- checked after each transaction of a randomized sequence.
isFoundryInvariantName :: Text -> Bool
isFoundryInvariantName n = T.isPrefixOf "invariant" n || T.isPrefixOf "statefulFuzz" n

-- | @check*@ and @prove*@ functions are symbolic test entry points.
isFoundrySymbolicName :: Text -> Bool
isFoundrySymbolicName n = T.isPrefixOf "check" n || T.isPrefixOf "prove" n

createTests
  :: TestMode
  -> Bool
  -> [Text]
  -> Int
  -> Addr
  -> [SolSignature]
  -> [EchidnaTest]
createTests m td ts seqLen r ss = case m of
  "exploration" ->
    [createTest Exploration]
  "overflow" ->
    [createTest (CallTest "Integer (over/under)flow" checkOverflowTest)]
  "property" ->
    map (\t -> createTest (PropertyTest t r)) ts
  "optimization" ->
    map (\t -> createTest (OptimizationTest t r)) ts
  "assertion" ->
    map (\s -> createTest (assertionTest False s r))
        (filter (/= fallback) ss) ++ [createTest (CallTest "AssertionFailed(..)" checkAssertionTest)]
  "verification" ->
    map (\s -> createTest (assertionTest False s r)) (filter (/= fallback) ss)
  -- In foundry mode, seqLen distinguishes fuzz tests (seqLen == 1) from
  -- invariant tests (seqLen > 1), which determines how functions are filtered.
  -- "check" and "prove" functions are symbolic entry points, but this is a
  -- fuzzing campaign, so they are tested as regular fuzz tests here.
  "foundry" ->
    if seqLen == 1 then
      map (\s -> createTest (assertionTest True s r))
        (filter (\(n, xs) -> (isFoundryTestName n || isFoundrySymbolicName n)
                             && not (null xs)) ss)
    else
      map (\s -> createTest (assertionTest True s r))
          (filter (\(n, xs) -> isFoundryInvariantName n
                               || isFoundrySymbolicName n
                               || not (null xs)) ss)
  _ -> error validateTestModeError
  ++ (if td then [sdt, sdat] else [])
  where
  sdt = createTest (CallTest "Target contract is not self-destructed" $ checkSelfDestructedTarget r)
  sdat = createTest (CallTest "No contract can be self-destructed" checkAnySelfDestructed)

  {-
updateOpenTest
  :: EchidnaTest
  -> [Tx]
  -> (TestValue, VM Concrete, TxResult)
  -> EchidnaTest
updateOpenTest test txs (BoolValue False, vm, r) =
  test { Test.state = Large 0, reproducer = txs, vm = Just vm, result = r }
updateOpenTest test _   (BoolValue True, _, _) =
  test
updateOpenTest test txs (IntValue v', vm, r) =
  if v' > v then
    test { reproducer = txs
         , value = IntValue v'
         , vm = Just vm
         , result = r }
  else
    test
  where
    v = case test.value of
          IntValue x -> x
          _          -> error "Invalid type of value for optimization"
updateOpenTest _ _ _ = error "Invalid type of test"
-}

-- | Given a 'SolTest', evaluate it and see if it currently passes.
checkETest
  :: (MonadIO m, MonadReader Env m, MonadThrow m)
  => EchidnaTest
  -> VM Concrete
  -> m (TestValue, VM Concrete)
checkETest test vm = case test.testType of
  Exploration -> pure (BoolValue True, vm) -- These values are never used
  PropertyTest n a -> checkProperty vm n a
  OptimizationTest n a -> checkOptimization vm n a
  AssertionTest{foundry, sig, addr, sel} ->
    if foundry then checkFoundryAssertion vm (fst sig) sel addr
               else checkStatefulAssertion vm sel addr
  CallTest _ f -> checkCall vm f

-- | Bind the ABI once for a sequence. Workers reread each test reference
-- after every call. A replacement callback must use its own implementation,
-- even when it has the same display name.
prepareTestChecks
  :: (MonadIO m, MonadReader Env m, MonadThrow m)
  => DappInfo -> TestType -> IO (EchidnaTest -> VM Concrete -> m (TestValue, VM Concrete))
prepareTestChecks dapp =
  let eventFailure = prepareAssertionEvents dapp
      checkCurrent test vm = case test.testType of
        AssertionTest{foundry = False, sel, addr} -> pure $ checkStatefulWith eventFailure vm sel addr
        _ -> checkETest test vm
      prepare original@(CallTest _ f) = do
        key <- makeStableName original
        let bound = f dapp
            check test vm = case test.testType of
              current@CallTest{} -> do
                actual <- liftIO $ makeStableName current
                if actual == key then pure (bound vm, vm) else checkETest test vm
              _ -> checkCurrent test vm
        pure check
      prepare _ = pure checkCurrent
  in prepare

-- | Given a property test, evaluate it and see if it currently passes.
checkProperty
  :: (MonadIO m, MonadReader Env m, MonadThrow m)
  => VM Concrete
  -> Text
  -> Addr
  -> m (TestValue, VM Concrete)
checkProperty vm f a = do
  case vm.result of
    Just (VMSuccess _) -> do
      TestConf{classifier, testSender} <- asks (.cfg.testConf)
      vm' <- runTx vm f testSender a
      pure (BoolValue (classifier f vm'), vm')
    _ -> pure (BoolValue True, vm) -- These values are never used

runTx
  :: (MonadIO m, MonadReader Env m, MonadThrow m)
  => VM Concrete
  -> Text
  -> (Addr -> Addr)
  -> Addr
  -> m (VM Concrete)
runTx vm f s a = do
  -- Our test is a regular user-defined test, we exec it and check the result
  g <- asks (.cfg.txConf.propGas)
  (_, vm') <- execTx vm $ basicTx f [] (s a) a g (0, 0)
  pure vm'

--- | Extract a test value from an execution.
getIntFromResult :: Maybe (VMResult Concrete) -> TestValue
getIntFromResult (Just (VMSuccess b)) =
  let bs = forceBuf b
  in case decodeAbiValue (AbiIntType 256) $ LBS.fromStrict bs of
    AbiInt 256 n -> IntValue n
    _ -> error ("invalid decode of int256: " ++ show bs)
getIntFromResult _ = IntValue minBound

-- | Given a property test, evaluate it and see if it currently passes.
checkOptimization
  :: (MonadIO m, MonadReader Env m, MonadThrow m)
  => VM Concrete
  -> Text
  -> Addr
  -> m (TestValue, VM Concrete)
checkOptimization vm f a = do
  TestConf _ s <- asks (.cfg.testConf)
  vm' <- runTx vm f s a
  pure (getIntFromResult vm'.result, vm')

checkStatefulAssertion
  :: (MonadReader Env m, MonadThrow m)
  => VM Concrete
  -> BS.ByteString -- ^ selector of the function under test
  -> Addr
  -> m (TestValue, VM Concrete)
checkStatefulAssertion vm sel addr = do
  dapp <- asks (.dapp)
  pure $ checkStatefulWith (\v -> hasEventNamed "AssertionFailed" dapp v || hasPanic "1" dapp v) vm sel addr

-- | Keep the two ABI queries outside a worker's transaction loop. The
-- built-in panic revert remains observable for ABIs without panic events.
prepareAssertionEvents :: DappInfo -> VM Concrete -> Bool
prepareAssertionEvents dapp =
  let asserted = prepareEventQuery "AssertionFailed" dapp
      panicked = prepareEventQuery "Panic" dapp
  in \vm -> asserted vm || checkPanicEvent "1"
       (if panicked vm then extractEvents False dapp vm else maybeToList (decodeRevert False vm))

checkStatefulWith :: (VM Concrete -> Bool) -> VM Concrete -> BS.ByteString -> Addr -> (TestValue, VM Concrete)
checkStatefulWith eventFailure vm sel addr =
  let
    -- Whether the last transaction called the function under test.
    isCorrectFn = BS.isPrefixOf sel (forceBuf vm.state.callEnv.calldata)
    -- Whether the last transaction executed a function on the contract `addr`.
    isCorrectAddr = LitAddr addr == vm.state.callEnv.codeContract
    isCorrectTarget = isCorrectFn && isCorrectAddr
    -- Whether the last transaction executed opcode 0xfe, meaning an assertion failure.
    isAssertionFailure = case vm.result of
      Just (VMFailure (UnrecognizedOpcode 0xfe)) -> True
      Just (VMFailure (Revert (ConcreteBuf msg))) -> "assertion failed" `BS.isPrefixOf` BS.drop txtOffset msg
      _ -> False
    txtOffset = 4+32+32 -- selector + offset + length
    -- Test always passes if it doesn't target the last executed contract and function.
    -- Otherwise it passes if it doesn't cause an assertion failure.
    isFailure = isCorrectTarget && (eventFailure vm || isAssertionFailure)
  in (BoolValue (not isFailure), vm)

checkFoundryAssertion
  :: (MonadReader Env m, MonadThrow m)
  => VM Concrete
  -> FunctionName -- ^ name of the function under test
  -> BS.ByteString -- ^ selector of the function under test
  -> Addr
  -> m (TestValue, VM Concrete)
checkFoundryAssertion vm name sel addr = do
  let
    -- Whether the last transaction has any value
    hasValue = vm.state.callEnv.callvalue /= Lit 0
    -- Whether the last transaction called the function under test.
    isCorrectFn = BS.isPrefixOf sel (forceBuf vm.state.callEnv.calldata)
    isAssertionFailure = maybe False (isFoundryFailure name) vm.result
    isCorrectAddr = LitAddr addr == vm.state.callEnv.codeContract
    isCorrectTarget = isCorrectFn && isCorrectAddr
    isFailure = not hasValue && (isCorrectTarget && isAssertionFailure)
  pure (BoolValue (not isFailure), vm)

-- | Shared by concrete replay and symbolic verification. Ordinary handler
-- reverts are discarded; named tests treat reverts as failures. testFail
-- reverses success/failure, while assume(false) always discards the input.
isFoundryFailure :: FunctionName -> VMResult t -> Bool
isFoundryFailure _ (VMFailure AssumeCheatFailed) = False
isFoundryFailure name (VMSuccess _) = isFoundryTestFailName name
isFoundryFailure name (VMFailure err)
  | isFoundryTestFailName name = False
  | otherwise = case err of
      Revert _ -> isFoundryTestName name || isFoundryInvariantName name || isFoundrySymbolicName name
      _ -> True
isFoundryFailure _ _ = False

checkCall
  :: (MonadReader Env m, MonadThrow m)
  => VM Concrete
  -> (DappInfo -> VM Concrete -> TestValue)
  -> m (TestValue, VM Concrete)
checkCall vm f = do
  dappInfo <- asks (.dapp)
  pure (f dappInfo vm, vm)

checkAssertionTest :: DappInfo -> VM Concrete -> TestValue
checkAssertionTest dapp =
  let emitted = prepareEventQuery "AssertionFailed" dapp
  in BoolValue . not . emitted

checkSelfDestructedTarget :: Addr -> DappInfo -> VM Concrete -> TestValue
checkSelfDestructedTarget addr _ vm =
  let selfdestructs' = vm.tx.subState.selfdestructs
  in BoolValue $ LitAddr addr `notElem` selfdestructs'

checkAnySelfDestructed :: DappInfo -> VM Concrete -> TestValue
checkAnySelfDestructed _ vm =
  BoolValue $ null vm.tx.subState.selfdestructs

checkPanicEvent :: T.Text -> Events -> Bool
checkPanicEvent n = any (T.isPrefixOf ("Panic(" <> n <> ")"))

-- | Whether the last transaction reverted with @Panic(n)@. Only renders the
-- events if the contract declares a Panic event of its own, which
-- 'checkPanicEvent' would match too.
hasPanic :: T.Text -> DappInfo -> VM Concrete -> Bool
hasPanic n dappInfo vm = checkPanicEvent n events
  where
  events
    | hasEventNamed "Panic" dappInfo vm = extractEvents False dappInfo vm
    | otherwise = maybeToList (decodeRevert False vm)

checkOverflowTest :: DappInfo -> VM Concrete-> TestValue
checkOverflowTest dappInfo vm =
  BoolValue $ not (hasPanic "17" dappInfo vm)

-- | Reproduce a test saving VM snapshot after every transaction
reproduceTest
  :: (MonadIO m, MonadThrow m, MonadReader Env m)
  => VM Concrete -- ^ Initial VM
  -> EchidnaTest
  -> m ([(Tx, VM Concrete)], VM Concrete)
reproduceTest vm0 test = do
  let txs = test.reproducer
  (results, vm) <- go vm0 [] txs
  (_, vm') <- checkETest test vm
  pure (results, vm')
  where
    go vm executedSoFar toExecute =
      case toExecute of
        [] -> pure ([], vm)
        tx:remainingTxs -> do
          (_, vm') <- execTx vm tx
          (remaining, _) <- go vm' (tx:executedSoFar) remainingTxs
          pure ((tx, vm') : remaining, vm')
