{-# LANGUAGE GADTs #-}
{-# LANGUAGE DataKinds #-}

module Echidna.Worker.Symbolic (runSymWorker) where

import Control.Concurrent (takeMVar)
import Control.Monad (forM_, unless, void, when)
import Control.Monad.Catch (MonadThrow)
import Control.Monad.Random.Strict (evalRandT, getRandomR)
import Control.Monad.Reader (MonadReader, asks, liftIO)
import Control.Monad.State.Strict (MonadIO, StateT, evalStateT, get, modify', put, runStateT)
import Control.Monad.Trans (lift)
import Data.Foldable (foldlM)
import Data.IORef (readIORef)
import Data.List (sortOn)
import Data.List.NonEmpty qualified as NEList
import Data.Map qualified as Map
import Data.Ord (Down(..))
import Data.Set qualified as Set
import Data.Text (Text, unpack)
import System.Random (mkStdGen)
import UnliftIO.STM (atomically, dupTChan)

import EVM.Dapp (DappInfo(..))
import EVM.Solidity (Method(..), SolcContract(..))
import EVM.Types hiding (Env, Frame(state), Gas)

import Echidna.ABI
import Echidna.Exec (execTx)
import Echidna.Orphans.Rand ()
import Echidna.Shrink (isShrinkable, shrinkWorkerTests)
import Echidna.Solidity (chooseContract)
import Echidna.SymExec.Calldata (calldataSizeError)
import Echidna.SymExec.Common (TxOrError(..), extractErrors, extractTxs)
import Echidna.SymExec.Exploration (SearchMode(..), getRandomTargetMethod, getTargetMethodFromTx, isSuitableToVerifyMethod, runSearch)
import Echidna.SymExec.Invariant (SymbolicSearch(..), invariantSearch, searchMethods, searchName)
import Echidna.Test
import Echidna.Test.State (closeOptimizationTests, findFailedTests, setAssertionTestState)
import Echidna.Types.Campaign
import Echidna.Types.Config
import Echidna.Types.Random (rElem)
import Echidna.Types.Solidity (SolConf(..))
import Echidna.Types.Test
import Echidna.Types.Tx (Tx(..), TxCall(SolCall))
import Echidna.Types.Worker
import Echidna.Worker (listenerLoop, pushWorkerEvent)
import Echidna.Worker.Sequence (callseq)

runSymWorker
  :: (MonadIO m, MonadThrow m, MonadReader Env m)
  => StateT WorkerState m ()
  -- ^ Callback to run after each state update (for instrumentation)
  -> m () -- ^ Called after subscribing to campaign events
  -> VM Concrete -- ^ Initial VM state
  -> GenDict -- ^ Generation dictionary
  -> Int     -- ^ Worker id starting from 0
  -> [(FilePath, [Tx])] -- ^ Initial corpus
  -> Maybe Text -- ^ Specified contract name
  -> m (WorkerStopReason, WorkerState)
runSymWorker callback onReady vm dict workerId initialCorpus name = do
  cfg <- asks (.cfg)
  let nworkers = getNFuzzWorkers cfg.campaignConf -- getNFuzzWorkers, NOT getNWorkers
  eventQueue <- asks (.eventQueue)
  chan <- liftIO $ atomically $ dupTChan eventQueue
  onReady

  flip runStateT initialState $
    flip evalRandT (mkStdGen effectiveSeed) $ do
      forM_ initialCorpus $ \(_, txs) -> explorePrefix True txs
      if isOptimizationMode cfg.solConf.testMode then do
        explorePrefix False []
        evalStateT (listenerLoop optimizationEvent chan nworkers) (take recentLimit $ map snd initialCorpus)
        closeOptimizationTests workerId
        shrinkLoop cfg.campaignConf.shrinkLimit
        pure SymbolicExplorationDone
      else if isVerificationMode cfg.solConf.testMode || nworkers == 0 then do
        verifyMethods -- No arguments, everything is in this environment
        unless (isVerificationMode cfg.solConf.testMode) $ shrinkAndRandomlyExplore [] 0
        pure $ if isVerificationMode cfg.solConf.testMode then SymbolicVerificationDone else SymbolicExplorationDone
      else do
        lift callback
        listenerLoop listenerFunc chan nworkers
        pure SymbolicExplorationDone

  where

  effectiveSeed = dict.defSeed + workerId
  initialState =
    initialWorkerState { workerId
                       , genDict = dict { defSeed = effectiveSeed }
                       }

  selectedContract = do
    contracts <- asks (.dapp.solcByName)
    chooseContract (Map.elems contracts) name

  readTests = asks (.testRefs) >>= liftIO . traverse readIORef
  explorationRounds = 10 :: Int
  recentLimit = 10

  -- Replay even the empty prefix to establish the deployed objective values.
  explorePrefix replaying txs = do
    (start, _) <- callseq vm txs replaying
    conf <- asks (.cfg)
    if isOptimizationMode conf.solConf.testMode
      then optimize (Just start) txs
      else symexecTx (Nothing, start, txs)

  optimize end txs = do
    conf <- asks (.cfg)
    contract <- selectedContract
    let improve budget start cut rest = do
          before <- readTests
          forM_ (invariantSearch conf contract before) $ \search -> do
            symbolicSearch Explore search start (take cut txs)
            after <- readTests
            -- Reserve one search for each remaining prefix.
            if budget - 1 > length rest && map (.value) after /= map (.value) before
              then improve (budget - 1) start cut rest
              else visit (budget - 1) start cut rest

        -- Reconstruct live prefixes in one forward pass. The fuzzer has
        -- already checked their scores. Saved sequences also have an end VM.
        visit _ _ _ [] = pure ()
        visit budget current pos (cut:rest) = do
          next <- case (rest, end) of
            ([], Just final) -> pure final
            _ -> foldlM (\v tx -> snd <$> execTx v tx) current (take (cut - pos) (drop pos txs))
          improve budget next cut rest

    -- Always try the full sequence and the state before its last call.
    -- For longer sequences sample once in each half of the remaining prefix.
    let n = length txs
    cuts <- if n <= 4 then pure [min 1 n .. n] else do
      let mid = (n - 2) `div` 2
      early <- getRandomR (1, mid)
      late <- getRandomR (mid + 1, n - 2)
      pure [early, late, n - 1, n]
    visit explorationRounds vm 0 cuts

  -- Fuzzer replay, coverage and score events can carry the same sequence.
  -- Keep a bounded list of inputs without retaining their VMs.
  exploreRecent txs = do
    recent <- get
    unless (null txs || txs `elem` recent) $ do
      put $ take recentLimit (txs : recent)
      lift $ optimize Nothing txs

  -- Extending the symbolic worker's own results would bypass symExecSeqLen.
  optimizationEvent (_, WorkerEvent _ FuzzWorker (NewCoverage {transactions})) =
    exploreRecent transactions
  optimizationEvent (_, WorkerEvent _ FuzzWorker (TestOptimized test)) = do
    tests <- lift readTests
    let current t = t.testType == test.testType && t.value == test.value
    when (any current tests) $ exploreRecent test.reproducer
  optimizationEvent _ = pure ()

  -- We could pattern match on workerType here to ignore WorkerEvents from SymbolicWorkers,
  -- but it may be useful to symexec on top of symexec results to produce multi-transaction
  -- chains where each transaction results in new coverage.
  listenerFunc (_, WorkerEvent _ _ (NewCoverage {transactions})) = do
    void $ callseq vm transactions False
    symexecTxs False transactions
    shrinkAndRandomlyExplore transactions explorationRounds
  listenerFunc _ = pure ()

  shrinkAndRandomlyExplore _ 0 = do
    tests <- readTests
    CampaignConf{shrinkLimit} <- asks (.cfg.campaignConf)
    when (any (isShrinkable shrinkLimit workerId) tests) $ shrinkLoop shrinkLimit
    shrinkWorkerTests workerId vm

  shrinkAndRandomlyExplore txs n = do
    tests <- readTests
    CampaignConf{stopOnFail, shrinkLimit} <- asks (.cfg.campaignConf)
    if stopOnFail && any isConclusiveFailure tests then
      lift callback -- >> pure FastFailed
    else if any (isShrinkable shrinkLimit workerId) tests then do
      shrinkLoop shrinkLimit
      shrinkAndRandomlyExplore txs n
    else do
      symexecTxs False txs
      shrinkAndRandomlyExplore txs (n - 1)

  shrinkLoop n | n <= 0 = return ()
  shrinkLoop n = do
    lift callback
    shrinkWorkerTests workerId vm
    shrinkLoop (n - 1)

  symexecTxs onlyRandom txs = mapM_ symexecTx =<< txsToTxAndVmsSym onlyRandom txs

  -- | Turn a list of transactions into inputs for symexecTx:
  -- (list of txns we're on top of)
  txsToTxAndVmsSym _ [] = pure [(Nothing, vm, [])]
  txsToTxAndVmsSym False txs = do
    -- Separate the last tx, which should be the one increasing coverage
    let (itxs, ltx) = (init txs, last txs)
    ivm <- foldlM (\vm' tx -> snd <$> execTx vm' tx) vm itxs
    -- Split the sequence randomly and select any next transaction
    i <- if length txs == 1 then pure 0 else rElem $ NEList.fromList [1 .. length txs - 1]
    let rtxs = take i txs
    rvm <- foldlM (\vm' tx -> snd <$> execTx vm' tx) vm rtxs
    cfg <- asks (.cfg)
    let targets = cfg.campaignConf.symExecTargets
    if null targets
    then pure [(Just ltx, ivm, itxs), (Nothing, rvm, rtxs)]
    else pure [(Nothing, rvm, rtxs)]

  txsToTxAndVmsSym True txs = do
    -- Split the sequence randomly and select any next transaction
    i <- if length txs == 1 then pure 0 else rElem $ NEList.fromList [1 .. length txs - 1]
    let rtxs = take i txs
    rvm <- foldlM (\vm' tx -> snd <$> execTx vm' tx) vm rtxs
    pure [(Nothing, rvm, rtxs)]

  symexecTx (tx, vm', txsBase) = do
    conf <- asks (.cfg)
    contract <- selectedContract
    tests <- readTests
    case invariantSearch conf contract tests of
      Just search -> symbolicSearch Explore search vm' txsBase
      Nothing -> do
        failedTests <- findFailedTests
        let failedTestSignatures = map getAssertionSignature (filter isAssertionTest failedTests)
        method <- case tx of
          Nothing -> getRandomTargetMethod contract conf.campaignConf.symExecTargets failedTestSignatures
          Just t -> getTargetMethodFromTx t contract failedTestSignatures
        forM_ method $ \m -> symbolicSearch Explore (SingleMethod m) vm' txsBase

  verifyMethods = do
    contract <- selectedContract
    let allMethods = contract.abiMap
    conf <- asks (.cfg)
    tests <- readTests
    let shared = invariantSearch conf contract tests
        searched = maybe [] searchMethods shared
    forM_ shared $ \search -> symbolicSearch Verify search vm []
    let sharedVerification = case shared of
          Just BoundedVerification{} -> True
          _ -> False
    unless sharedVerification $
      forM_ allMethods $ \method -> unless (method `elem` searched) $ do
        suitable <- isSuitableToVerifyMethod contract method conf.campaignConf.symExecTargets
        if suitable
          then symbolicSearch Verify (SingleMethod method) vm []
          else pushWorkerEvent $ SymExecLog ("Skipping " <> unpack method.methodSignature)

  symbolicSearch mode search initialVm prefix = do
    conf <- asks (.cfg)
    let sizeErrors = [(method, err) | mode == Verify, isVerificationMode conf.solConf.testMode
                                   , method <- searchMethods search
                                   , Just err <- [calldataSizeError method]]
    if null sizeErrors
      then runSymbolicSearch mode search initialVm prefix
      else forM_ sizeErrors $ \(method, err) -> do
        setAssertionTestState (Failed err) (unpack method.methodSignature)
        pushWorkerEvent $ SymExecError (show err)

  -- Try higher model scores first. Keep lower candidates until replay
  -- confirms a better score, and always try unranked symbolic returns.
  replayOptimizations prefix results = do
    let ranked = sortOn (Down . fmap snd . fst) [(score, txs) | TxFromResult txs score <- results]
        replay acc@(seen, tests) (score, txs)
          | Just (test, n) <- score, any (\t -> t.testType == test && t.value >= IntValue n) tests = pure acc
          | Set.member txs seen = pure acc
          | otherwise = do
              void $ callseq vm (prefix <> txs) False
              (Set.insert txs seen,) <$> readTests
    before <- readTests
    void $ foldlM replay (Set.empty, before) ranked

  runSymbolicSearch mode search initialVm prefix = do
    conf <- asks (.cfg)
    lift callback
    (threadId, symTxsChan) <- runSearch mode search initialVm

    modify' (\ws -> ws { runningThreads = [threadId] })
    lift callback

    (symTxs, partials) <- liftIO $ takeMVar symTxsChan
    let optimizing = isOptimizationMode conf.solConf.testMode
        txs = extractTxs symTxs
        errors = extractErrors symTxs

    modify' (\ws -> ws { runningThreads = [] })
    lift callback
    -- Replay from the deployment state so coverage and failures retain the
    -- concrete prefix as well as the symbolic suffix.
    if optimizing then replayOptimizations prefix symTxs else do
      newCoverage <- or <$> mapM (\symTx -> snd <$> callseq vm (prefix <> symTx) False) txs
      when (mode == Explore && not newCoverage) $
        pushWorkerEvent $ SymExecLog "Symbolic execution finished with no new coverage."
    let label = unpack (searchName search)
        incomplete = not (null errors) || not (null partials)
        -- A solver counterexample prevents verification even if concrete
        -- replay did not reproduce it. Conservatively exclude all overloads.
        counterexampleNames = [methodName | calls <- txs, tx <- take 1 (reverse calls), SolCall (methodName, _) <- [tx.call]]
    when (mode == Verify && isVerificationMode conf.solConf.testMode) $
      case search of
        SingleMethod method -> when (null txs || incomplete) $
          setAssertionTestState (if incomplete then Passed else Unsolvable 1) (unpack method.methodSignature)
        BoundedVerification _ methods -> unless incomplete $
          forM_ methods $ \method -> unless (method.name `elem` counterexampleNames) $
            setAssertionTestState (Unsolvable conf.campaignConf.symExecSeqLen) (unpack method.methodSignature)
        InvariantSearch {} -> pure ()

    forM_ errors $ \err -> pushWorkerEvent $ SymExecError ("Error solving " <> label <> ": " <> err)
    forM_ partials $ \partialLog -> pushWorkerEvent $ SymExecError ("Partial path while checking " <> label <> ": " <> unpack partialLog)
    let scope = case search of
          BoundedVerification {} -> " (up to " <> show conf.campaignConf.symExecSeqLen <> " transactions)"
          _ -> ""
    pushWorkerEvent $ SymExecLog ("Symbolic execution finished checking " <> label <> scope)
