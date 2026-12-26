{-# LANGUAGE GADTs #-}

-- | Adapt hevm's invariant transitions to native Echidna properties and
-- assertions, including bounded verification and concrete counterexample replay.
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
import Data.Functor ((<&>))
import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import EVM (symbolify)
import EVM.ABI (Sig(..), callSig, selector)
import EVM.Effects (App)
import EVM.Expr qualified
import EVM.Fetch qualified as Fetch
import EVM.Format (formatPartialDetailed)
import EVM.Invariant qualified as Inv
import EVM.Invariant.Driver qualified as Driver
import EVM.Keccak.Preimages qualified as Preimages
import EVM.Solidity (Method(..), Mutability(..), SolcContract(..))
import EVM.Solvers (SolverGroup, checkSatWithProps)
import EVM.SymExec (IterConfig, Postcondition, VeriOpts(..))
import EVM.Types (Block, EType(End), Expr(..), ProofResult(..), Prop(..), SMTCex, VMResult(..), VMType(..))
import EVM.Types qualified (CallEnvironment(..), FrameState(..), VM(..))

import Echidna.ABI (encodeSigWithName)
import Echidna.SymExec.Common (PartialsLogs, TxOrError(..), checkAssertions, checkFoundry, senderConstraints)
import Echidna.Test
  ( CallRes(ResRevert), classifyRes, isFoundryEntryPoint, isFoundryMode, isFoundryTestFailName, isFoundryVerification
  , isFoundryVerificationMethod, isPropertyMode, isVerificationMode )
import Echidna.Types (Gas)
import Echidna.Types.Campaign (CampaignConf(..))
import Echidna.Types.Config (EConfig(..))
import Echidna.Types.Solidity (Filter(..), SolConf(..))
import Echidna.Types.Test (EchidnaTest(..), TestConf(..), TestType(..), isOpen)
import Echidna.Types.Tx (Tx(..), TxCall(NoCall), TxConf(..), basicTx)
import Echidna.Types.Tx qualified as Tx

-- A stateful search shares one hevm frontier across all targets and checks.
data SymbolicSearch
  = SingleMethod Method
  | InvariantSearch [Method] [TestType]
  | BoundedVerification Bool [Method] -- ^ Whether to use Foundry failure semantics.

searchMethods :: SymbolicSearch -> [Method]
searchMethods (SingleMethod method) = [method]
searchMethods (InvariantSearch methods _) = methods
searchMethods (BoundedVerification _ methods) = methods

searchTests :: SymbolicSearch -> [TestType]
searchTests (InvariantSearch _ tests) = tests
searchTests _ = []

searchName :: SymbolicSearch -> T.Text
searchName (SingleMethod method) = method.methodSignature
searchName (InvariantSearch methods _) = "invariants over " <> T.intercalate ", " (map (.methodSignature) methods)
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
    checks = [t.testType | t <- tests, isOpen t, eligible t.testType]
    eligible (PropertyTest name _) = not ("_no_symexec" `T.isInfixOf` name)
    eligible AssertionTest{foundry = False, sig = (name, [])} = not ("_no_symexec" `T.isInfixOf` name)
    eligible _ = False
    targets = [m | m <- Map.elems contract.abiMap, selectedMethod conf contract m]
    methods = [m | m <- targets, m.mutability `notElem` [Pure, View]]

type SearchResult = ([TxOrError], PartialsLogs)

exploreSearch :: App m =>
  SymbolicSearch -> EVM.Types.VM Concrete -> EConfig -> VeriOpts -> SolverGroup -> Fetch.RpcInfo -> Fetch.Session -> m SearchResult
exploreSearch = exploreSearchWithProgress (const $ pure ())

-- | Share one hevm exploration across the invariant checks and the check for
-- successful calls. Assertion-only searches check the transitions themselves.
exploreSearchWithProgress :: App m =>
  (Driver.ExplorationEvent -> IO ()) -> SymbolicSearch -> EVM.Types.VM Concrete -> EConfig ->
  VeriOpts -> SolverGroup -> Fetch.RpcInfo -> Fetch.Session -> m SearchResult
exploreSearchWithProgress progress search vm conf veriOpts solvers rpcInfo session = do
  let fetcher = Fetch.oracle solvers (Just session) rpcInfo
      replay = replayCalls vm.block conf.txConf.txGas
      depth = searchDepth conf search
      tests = searchTests search
      foundry = isFoundryMode conf.solConf.testMode || case search of
        BoundedVerification enabled _ -> enabled
        _ -> False
      options = explorationConfig conf search foundry
  exploration <- Driver.newExplorationWithProgress options progress (symbolify vm)
  let level = Driver.exploreLevel solvers fetcher veriOpts.iterConf exploration
  when (null tests) $ void $ level depth
  checked <- forM tests $ \test -> do
    result <- Driver.searchInvariant solvers fetcher veriOpts exploration (1, depth) (statefulCall conf test)
    invariantResult replay test result
  (_, transitions) <- Driver.explorationStatus exploration
  failures <- forM transitions.probes $ \probe -> replay probe.cex probe.state.calls
  diagnostics <- if isVerificationMode conf.solConf.testMode && null transitions.issues && null transitions.partials
    then do
      let pending = completionTargets foundry options.targets transitions.probes
          retry = retryCall solvers fetcher veriOpts.iterConf options
      checkCompletions solvers retry pending depth level
    else pure []
  pure $ searchResult (failures <> diagnostics) transitions.issues transitions.partials <> mconcat checked

explorationConfig :: EConfig -> SymbolicSearch -> Bool -> Driver.ExplorationConfig
explorationConfig conf search foundry = Driver.ExplorationConfig
  { Driver.targets = [Inv.Target (LitAddr conf.solConf.contractAddr) "" (Sig m.name (map snd m.inputs)) | m <- methods]
  , Driver.senders = Inv.OneOf $ Set.toList conf.solConf.sender
  , Driver.callConfig = (Inv.defaultCallConfig conf.txConf.txGas)
      { Inv.maxTimeDelay = Just conf.txConf.maxTimeDelay
      , Inv.maxBlockDelay = Just conf.txConf.maxBlockDelay
      , Inv.callerIsOrigin = True
      , Inv.maxValue = if foundry then 0 else conf.txConf.maxValue
      , Inv.valueTransfer = Inv.MintValue
      , Inv.allowNoCalls = not foundry
      }
  , Driver.postcondition = post
  -- Invariants need the first return to the initial state. Single-call
  -- verification needs successful calls even when they leave state unchanged.
  , Driver.pruneStates = not hasChecks && not (isVerificationMode mode && searchDepth conf search == 1)
  }
  where
    methods = searchMethods search
    hasChecks = not (null (searchTests search))
    mode = conf.solConf.testMode
    post
      | foundry = foundryPostcondition methods
      | hasChecks && isPropertyMode mode = \_ _ -> PBool True
      | otherwise = checkAssertions mode

-- Each Foundry entry point has its own revert semantics. Only apply the
-- postcondition for the selector that was called.
foundryPostcondition :: [Method] -> Postcondition
foundryPostcondition methods initial result = EVM.Expr.simplifyProp $ foldr PAnd (PBool True)
  [ POr (PNeg $ EVM.Expr.peq called (selectorWord $ ConcreteBuf $ selector method.methodSignature))
      (checkFoundry method.name initial result)
  | method <- methods ]
  where
    called = selectorWord initial.state.callEnv.calldata
    selectorWord = EVM.Expr.readBytes 4 (Lit 0)

-- A wait or a successful call to another overload cannot witness completion.
lastCall :: Inv.InvState -> Maybe T.Text
lastCall st = case reverse st.calls of
  Inv.Call{target}:_ -> Just (callSig target.sig)
  _ -> Nothing

completionTargets :: Bool -> [Inv.Target] -> [Inv.Probe] -> [Inv.Target]
completionTargets foundry targets probes =
  [t | t <- targets, needsSuccess t.sig, Set.notMember (callSig t.sig) failed]
  where
    failed = Set.fromList [sig | probe <- probes, Just sig <- [lastCall probe.state]]
    needsSuccess (Sig name _) = not foundry || (isFoundryEntryPoint name && not (isFoundryTestFailName name))

-- | Look for a feasible return for each target, starting with the shortest
-- sequences. If pruning removed its successors, retry just that call from
-- cached prefixes within the bound.
checkCompletions :: App m =>
  SolverGroup -> (Inv.Target -> Inv.InvState -> m Inv.Transition) ->
  [Inv.Target] -> Int -> (Int -> m [Inv.InvState]) -> m [TxOrError]
checkCompletions solvers retry targets depth level = do
  levels <- mapM level [0..depth]
  let completed = Map.fromListWith (++)
        [(sig, [st]) | st <- concat (reverse levels), Just sig <- [lastCall st]]
      prefixes = if depth > 1 then concat (take depth levels) else []
  fmap concat $ forM targets $ \target ->
    witness target (Map.findWithDefault [] (callSig target.sig) completed) prefixes
  where
    -- hevm also retains successors when its branch solver times out.
    -- Confirm feasibility before accepting one as evidence of completion.
    witness target (st:rest) prefixes = do
      let props = st.vm.constraints <> Preimages.recordedProps st.vm.keccakPreImgs
      checkSatWithProps solvers props >>= \case
        Cex _ -> pure []
        Qed -> witness target rest prefixes
        Unknown reason -> pure [SMTErrorFromResult reason]
        Error reason -> pure [SMTErrorFromResult reason]
    witness target [] (st:rest) = do
      result <- retry target st
      if null result.partials && null result.issues
        then witness target result.states rest
        else pure [SMTErrorFromResult $ "Incomplete search for a successful call to " <> T.unpack (callSig target.sig)]
    witness target [] [] = pure [VacuousResult (callSig target.sig)]

retryCall :: App m =>
  SolverGroup -> Fetch.Fetcher Symbolic m -> IterConfig -> Driver.ExplorationConfig ->
  Inv.Target -> Inv.InvState -> m Inv.Transition
retryCall solvers fetcher iterConf options target =
  Inv.nextStatesWith solvers (\_ _ -> PBool True) fetcher iterConf
    options.callConfig { Inv.allowNoCalls = False } options.senders [target] Nothing

type Replay m = SMTCex -> [Inv.Call] -> m TxOrError

invariantResult :: Monad m => Replay m -> TestType -> Driver.CheckResult -> m SearchResult
invariantResult replay test result = do
  txs <- case result.counterexample of
    Nothing -> pure []
    Just c -> do
      -- Assertion calls are part of the reproducer. Echidna checks boolean
      -- properties separately after replaying the transaction sequence.
      let check = case test of AssertionTest {} -> [c.call]; _ -> []
      pure <$> replay c.model (c.state.calls <> check)
  pure $ searchResult txs result.issues result.partials

searchResult :: [TxOrError] -> [T.Text] -> [Expr End] -> SearchResult
searchResult txs issues leaves =
  ( txs <> map (SMTErrorFromResult . T.unpack) issues
  , [formatPartialDetailed Nothing Map.empty p | Partial _ _ p <- leaves]
  )

replayCalls :: App m => Block -> Gas -> Replay m
replayCalls block gas model calls = Driver.concretizeCalls block model calls <&> \case
  Left err -> SMTErrorFromResult err
  Right concrete -> TxFromResult (map toTx concrete)
  where
    toTx call@Driver.ConcreteNoCall{} = Tx NoCall 0 0 0 0 0 call.delay
    toTx call@Driver.ConcreteCall{} =
      let Sig name _ = call.sig
      in (basicTx name call.arguments call.caller call.target gas call.delay) { Tx.value = call.value }

statefulCall :: EConfig -> TestType -> Driver.Check
statefulCall conf test = case test of
  -- The concrete executor checks native properties only after a real call;
  -- NoCall advances context but leaves the VM without a transaction result.
  PropertyTest name addr -> call name addr (LitAddr $ conf.testConf.testSender addr) []
    conf.txConf.propGas (checkProperty conf.solConf.prefix name) False
  AssertionTest{sig = (name, []), addr} -> call name addr caller
    (senderConstraints caller conf.solConf.sender) conf.txConf.txGas (checkAssertions conf.solConf.testMode) True
  _ -> error "unsupported symbolic stateful test"
  where
    caller = SymAddr "test_caller"
    call name addr sender constraints gas = Driver.Check (Inv.Target (LitAddr addr) "" (Sig name []))
      sender (Just sender) gas (ConcreteBuf (selector $ name <> "()"), constraints)

-- Match the normal property classifier, including echidna_revert_* properties.
checkProperty :: T.Text -> T.Text -> Postcondition
checkProperty prefix name _ = \case
  Success _ _ buf _
    | expectsRevert -> PBool False
    | otherwise -> PAnd (PEq (EVM.Expr.bufLength buf) (Lit 32)) (PEq (EVM.Expr.readWord (Lit 0) buf) (Lit 1))
  Failure _ _ err -> PBool $ expectsRevert && classifyRes (VMFailure err) == ResRevert
  _ -> PBool True
  where expectsRevert = (prefix <> "revert_") `T.isPrefixOf` name
