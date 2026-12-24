{-# LANGUAGE GADTs #-}

-- | Adapt hevm's invariant transitions to native Echidna properties,
-- optimization objectives and assertions.
module Echidna.SymExec.Invariant
  ( checkProperty
  , SymbolicSearch(..)
  , exploreSearch
  , exploreSearchWithProgress
  , invariantSearch
  , searchMethods
  , searchName
  , searchDepth
  , selectedTarget
  , selectedMethod
  ) where

import Control.Monad (forM, void, when)
import Data.DoubleWord (Int256)
import Data.Functor ((<&>))
import Data.Map qualified as Map
import Data.Maybe (maybeToList)
import Data.Set qualified as Set
import Data.Text qualified as T

import EVM (symbolify)
import EVM.ABI (Sig(..), selector)
import EVM.Effects (App)
import EVM.Expr qualified
import EVM.Fetch qualified as Fetch
import EVM.Format (formatPartialDetailed)
import EVM.Invariant qualified as Inv
import EVM.Invariant.Driver qualified as Driver
import EVM.Solidity (Method(..), Mutability(..), SolcContract(..))
import EVM.Solvers (SolverGroup)
import EVM.SymExec (Postcondition, VeriOpts(..), subModel)
import EVM.Traversals (foldExpr)
import EVM.Types (Expr(..), Prop(..), VMResult(..), VMType(..), EType(End))
import EVM.Types qualified (CallEnvironment(..), FrameState(..), VM(..))

import Echidna.ABI (encodeSigWithName)
import Echidna.SymExec.Common (PartialsLogs, TxOrError(..), checkAssertions, checkFoundry, senderConstraints)
import Echidna.Test
  ( CallRes(ResRevert), classifyRes, isFoundryMode, isFoundryVerification
  , isFoundryVerificationMethod, isOptimizationMode, isPropertyMode, isVerificationMode )
import Echidna.Types.Campaign (CampaignConf(..))
import Echidna.Types.Config (EConfig(..))
import Echidna.Types.Solidity (Filter(..), SolConf(..))
import Echidna.Types.Test (EchidnaTest(..), TestConf(..), TestType(..), TestValue(..), isOpen)
import Echidna.Types.Tx (Tx(..), TxCall(NoCall), TxConf(..), basicTx)
import Echidna.Types.Tx qualified as Tx

-- A stateful search shares one hevm frontier across all targets and checks.
data SymbolicSearch
  = SingleMethod Method
  | InvariantSearch [Method] [(TestType, TestValue)]
  | BoundedVerification Bool [Method] -- ^ Whether to use Foundry failure semantics.

searchMethods :: SymbolicSearch -> [Method]
searchMethods (SingleMethod method) = [method]
searchMethods (InvariantSearch methods _) = methods
searchMethods (BoundedVerification _ methods) = methods

searchName :: SymbolicSearch -> T.Text
searchName (SingleMethod method) = method.methodSignature
searchName (InvariantSearch methods checks) = label <> T.intercalate ", " (map (.methodSignature) methods)
  where
    label = case checks of
      (OptimizationTest{}, _):_ -> "optimization over "
      _ -> "invariants over "
searchName (BoundedVerification foundry methods) =
  (if foundry then "bounded Foundry tests over " else "bounded assertions over ")
    <> T.intercalate ", " (map (.methodSignature) methods)

searchDepth :: EConfig -> SymbolicSearch -> Int
searchDepth _ SingleMethod{} = 1
searchDepth conf _ = conf.campaignConf.symExecSeqLen

selectedTarget :: [T.Text] -> Method -> Bool
selectedTarget targets method = not ("_no_symexec" `T.isInfixOf` method.name)
  && (null targets || method.name `elem` targets || method.methodSignature `elem` targets)

selectedMethod :: EConfig -> SolcContract -> Method -> Bool
selectedMethod conf contract method = selectedTarget conf.campaignConf.symExecTargets method
  && not (conf.solConf.prefix `T.isPrefixOf` method.name)
  && (not (isFoundryVerification conf.solConf.testMode contract)
      || isFoundryVerificationMethod conf.campaignConf.symExecSeqLen conf.campaignConf.symExecTargets method)
  && case conf.solConf.methodFilter of
    Whitelist names -> sig `elem` names
    Blacklist names -> sig `notElem` names
  where sig = encodeSigWithName contract.contractName (method.name, map snd method.inputs)

-- | Native properties use state-changing transitions and isolated checks.
-- Bounded verification checks assertions in every call, including view/pure
-- methods and no-argument methods needed to reach an assertion.
invariantSearch :: EConfig -> SolcContract -> [EchidnaTest] -> Maybe SymbolicSearch
invariantSearch conf contract tests
  | isVerificationMode conf.solConf.testMode =
      if foundry || conf.campaignConf.symExecSeqLen > 1
        then Just $ BoundedVerification foundry targets
        else Nothing
  | null checks = Nothing
  | otherwise = Just $ InvariantSearch methods checks
  where
    foundry = isFoundryVerification conf.solConf.testMode contract
    checks = [(t.testType, t.value) | t <- tests, isOpen t, eligible t.testType, t.value /= IntValue maxBound]
    eligible (PropertyTest name _) = not ("_no_symexec" `T.isInfixOf` name)
    eligible (OptimizationTest name _) = not ("_no_symexec" `T.isInfixOf` name)
    eligible AssertionTest{foundry = False, sig = (name, [])} = not ("_no_symexec" `T.isInfixOf` name)
    eligible _ = False
    targets = [m | m <- Map.elems contract.abiMap, selectedMethod conf contract m]
    methods = [m | m <- targets, m.mutability `notElem` [Pure, View]]

exploreSearch :: App m =>
  SymbolicSearch -> EVM.Types.VM Concrete -> EConfig -> VeriOpts -> SolverGroup -> Fetch.RpcInfo -> Fetch.Session -> m ([TxOrError], PartialsLogs)
exploreSearch = exploreSearchWithProgress (const $ pure ())

exploreSearchWithProgress :: App m =>
  (Driver.ExplorationEvent -> IO ()) -> SymbolicSearch -> EVM.Types.VM Concrete -> EConfig -> VeriOpts -> SolverGroup -> Fetch.RpcInfo -> Fetch.Session -> m ([TxOrError], PartialsLogs)
exploreSearchWithProgress progress search vm conf =
  exploreStatefulMethods progress foundry methods tests (searchDepth conf search) vm conf
  where
    foundry = isFoundryMode conf.solConf.testMode || case search of
      BoundedVerification enabled _ -> enabled
      _ -> False
    (methods, tests) = case search of
      SingleMethod method -> ([method], [])
      InvariantSearch ms ts -> (ms, ts)
      BoundedVerification _ ms -> (ms, [])

-- hevm owns transaction setup, context bounds, value transfers and model
-- materialization for both single calls and sequences. Echidna supplies test
-- semantics and replays returned transactions through its campaign executor.
exploreStatefulMethods :: App m =>
  (Driver.ExplorationEvent -> IO ()) -> Bool -> [Method] -> [(TestType, TestValue)] -> Int -> EVM.Types.VM Concrete -> EConfig -> VeriOpts -> SolverGroup -> Fetch.RpcInfo -> Fetch.Session -> m ([TxOrError], PartialsLogs)
exploreStatefulMethods progress foundry methods tests depth vm conf veriOpts solvers rpcInfo session = do
  exploration <- Driver.newExplorationWithProgress options progress (symbolify vm)
  -- Assertion-only searches check the transitions themselves; the failing
  -- call counts toward the bound and needs no separate property check.
  when (null tests) $
    void $ Driver.exploreLevel solvers fetcher veriOpts.iterConf exploration depth
  checked <- forM tests $ \(test, value) -> do
    result <- Driver.searchInvariant solvers fetcher veriOpts exploration
      (1, depth) (statefulCall conf test value)
    let candidates = case test of
          OptimizationTest{} -> result.counterexamples
          _ -> maybeToList result.counterexample
    txs <- forM candidates $ \c -> do
      let check = case test of AssertionTest {} -> [c.call]; _ -> []
          score = case (test, candidates) of
            (OptimizationTest{}, _:_:_) -> (test,) <$> modelScore c
            _ -> Nothing
      replay score c.model (c.state.calls <> check)
    pure (txs <> errors result.issues, partials result.partials)
  (_, transitions) <- Driver.explorationStatus exploration
  failures <- forM transitions.probes $ \probe -> replay Nothing probe.cex probe.state.calls
  pure $ (failures <> errors transitions.issues, partials transitions.partials) <> mconcat checked
  where
    fetcher = Fetch.oracle solvers (Just session) rpcInfo
    targets = [Inv.Target (LitAddr conf.solConf.contractAddr) "" (Sig m.name (map snd m.inputs)) | m <- methods]
    post initial result
      | foundry = EVM.Expr.simplifyProp $ foldr PAnd (PBool True)
          [ POr (PNeg $ EVM.Expr.peq (selectorWord initial.state.callEnv.calldata)
              (selectorWord $ ConcreteBuf $ selector method.methodSignature))
              (checkFoundry method.name initial result)
          | method <- methods ]
      | isOptimizationMode conf.solConf.testMode = PBool True
      | not (null tests) && isPropertyMode conf.solConf.testMode = PBool True
      | otherwise = checkAssertions [0x1] initial result
    selectorWord = EVM.Expr.readBytes 4 (Lit 0)
    calls = (Inv.defaultCallConfig conf.txConf.txGas)
      { Inv.maxTimeDelay = Just conf.txConf.maxTimeDelay
      , Inv.maxBlockDelay = Just conf.txConf.maxBlockDelay
      , Inv.callerIsOrigin = True
      , Inv.maxValue = if foundry then 0 else conf.txConf.maxValue
      , Inv.valueTransfer = Inv.MintValue
      , Inv.allowNoCalls = not foundry
      }
    options = Driver.ExplorationConfig
      { Driver.targets = targets
      , Driver.senders = Inv.OneOf $ Set.toList conf.solConf.sender
      , Driver.callConfig = calls
      , Driver.postcondition = post
      -- Transition postconditions run before pruning. Separate invariant checks
      -- start at depth one, so pruning a return to the unchecked initial state
      -- could lose the first eligible call on which a property fails.
      , Driver.pruneStates = null tests
      }
    errors = map (SMTErrorFromResult . T.unpack)
    partials :: [Expr End] -> PartialsLogs
    partials leaves = [formatPartialDetailed Nothing Map.empty p | Partial _ _ p <- leaves]
    replay score model sequenceCalls = Driver.concretizeCalls vm.block model sequenceCalls <&> \case
      Left err -> SMTErrorFromResult err
      Right concrete -> TxFromResult (map transaction concrete) score
    transaction = \case
      call@Driver.ConcreteNoCall{} -> Tx NoCall 0 0 0 0 0 call.delay
      call@Driver.ConcreteCall{} ->
        let Sig name _ = call.sig
        in (basicTx name call.arguments call.caller call.target conf.txConf.txGas call.delay) { Tx.value = call.value }

statefulCall :: EConfig -> TestType -> TestValue -> Driver.Check
statefulCall conf test value = case test of
  -- The concrete executor checks native properties only after a real call;
  -- NoCall advances context but leaves the VM without a transaction result.
  PropertyTest name addr -> call name addr (LitAddr $ conf.testConf.testSender addr) []
    conf.txConf.propGas (checkProperty conf.solConf.prefix name) False
  OptimizationTest name addr | IntValue best <- value ->
    call name addr (LitAddr $ conf.testConf.testSender addr) []
      conf.txConf.propGas (checkOptimization best) True
  AssertionTest{sig = (name, []), addr} -> call name addr caller
    (senderConstraints caller conf.solConf.sender) conf.txConf.txGas (checkAssertions [0x1]) True
  _ -> error "unsupported symbolic stateful test"
  where
    caller = SymAddr "test_caller"
    call name addr sender constraints gas = Driver.Check (Inv.Target (LitAddr addr) "" (Sig name []))
      sender (Just sender) gas (ConcreteBuf (selector $ name <> "()"), constraints)

-- Ranking is optional. Bound the tree walk before substituting a model into
-- a shared expression, and leave large or unresolved scores for replay.
modelScore :: Driver.Counterexample -> Maybe Int256
modelScore c = case c.leaf of
  Success _ _ buf _ -> case EVM.Expr.readWord (Lit 0) buf of
    Lit n -> Just (fromIntegral n)
    word | null (drop 512 (foldExpr (const [()]) [] word))
         , Right value <- subModel c.model word -> fromIntegral <$> EVM.Expr.maybeLitWordSimp value
    _ -> Nothing
  _ -> Nothing

-- A counterexample is a successful int256 result strictly above the current best.
checkOptimization :: Int256 -> Postcondition
checkOptimization best _ = \case
  Success _ _ buf _ ->
    PImpl (PEq (EVM.Expr.bufLength buf) (Lit 32))
      (PEq (EVM.Expr.sgt (EVM.Expr.readWord (Lit 0) buf) (Lit (fromIntegral best))) (Lit 0))
  _ -> PBool True

-- Match the normal property classifier, including echidna_revert_* properties.
checkProperty :: T.Text -> T.Text -> Postcondition
checkProperty prefix name _ = \case
  Success _ _ buf _
    | expectsRevert -> PBool False
    | otherwise -> PAnd (PEq (EVM.Expr.bufLength buf) (Lit 32)) (PEq (EVM.Expr.readWord (Lit 0) buf) (Lit 1))
  Failure _ _ err -> PBool $ expectsRevert && classifyRes (VMFailure err) == ResRevert
  _ -> PBool True
  where expectsRevert = (prefix <> "revert_") `T.isPrefixOf` name
