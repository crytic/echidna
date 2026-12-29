{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE GADTs #-}

module Echidna.Exec
  ( execTx
  , execTxWithCov
  , initialVM
  , pattern Reversion
  ) where

import Control.Concurrent.MVar (readMVar)
import Control.Monad (when, forM_)
import Control.Monad.Catch (MonadThrow(..))
import Control.Monad.Reader (MonadReader, ask, asks)
import Control.Monad.ST (ST, stToIO, RealWorld)
import Control.Monad.State.Strict (MonadState(get, put), execState, runStateT, MonadIO(liftIO), gets, modify', execStateT)
import Data.Bits
import Data.ByteString qualified as BS
import Data.IORef (readIORef, newIORef, writeIORef)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe, fromJust)
import Data.Text qualified as T
import Data.Vector qualified as V
import Data.Vector.Storable qualified as VS
import Data.Vector.Unboxed.Mutable qualified as VMut
import Optics.Core
import Optics.State.Operators
import System.Environment (lookupEnv, getEnvironment)
import System.Process qualified as P

import EVM (bytecode, replaceCodeOfSelf, loadContract, exec1, clearTStorages, currentContract)
import EVM.ABI
import EVM.Dapp (DappInfo)
import EVM.Effects (defaultConfig)
import EVM.Exec (exec, vmForEthrunCreation)
import EVM.Fetch qualified
import EVM.Format (hexText, showTraceTree)
import EVM.Types hiding (Env, Gas)

import Echidna.Events (emptyEvents)
import Echidna.Onchain (safeFetchContractFrom, safeFetchSlotFrom)
import Echidna.Onchain.Prefetch (prefetchSlots)
import Echidna.SourceMapping (lookupUsingCodehashOrInsert)
import Echidna.SymExec.Symbolic (forceBuf)
import Echidna.Transaction
import Echidna.Types (ExecException(..), fromEVM, emptyAccount)
import Echidna.Types.Campaign (CampaignConf(..))
import Echidna.Types.Config (Env(..), EConfig(..), UIConf(..), OperationMode(..), OutputFormat(Text))
import Echidna.Types.Coverage (CoverageInfo)
import Echidna.Types.Solidity (SolConf(..))
import Echidna.Types.Tx (TxCall(..), Tx(call, dst, delay), TxResult(..), initialTimestamp, initialBlockNumber, getResult)
import Echidna.Utility (getTimestamp, timePrefix)

-- | Broad categories of execution failures: reversions, illegal operations, and ???.
data ErrorClass = RevertE | IllegalE | UnknownE

-- | Given an execution error, classify it. Mostly useful for nice @pattern@s ('Reversion', 'Illegal').
classifyError :: EvmError -> ErrorClass
classifyError = \case
  OutOfGas _ _         -> RevertE
  Revert _             -> RevertE
  UnrecognizedOpcode _ -> RevertE
  StackLimitExceeded   -> RevertE
  StackUnderrun        -> IllegalE
  BadJumpDestination   -> IllegalE
  IllegalOverflow      -> RevertE
  AssumeCheatFailed    -> RevertE
  _                    -> UnknownE

-- | Extracts the 'Query' if there is one.
getQuery :: VMResult Concrete -> Maybe (Query Concrete)
getQuery (HandleEffect (Query q)) = Just q
getQuery _ = Nothing

-- | Matches execution errors that just cause a reversion.
pattern Reversion :: VMResult Concrete
pattern Reversion <- VMFailure (classifyError -> RevertE)

-- | Matches execution errors caused by illegal behavior.
pattern Illegal :: VMResult Concrete
pattern Illegal <- VMFailure (classifyError -> IllegalE)

-- | Given an execution error, throw the appropriate exception.
-- Also optionally takes a DappInfo and VM, which are used to show the stack trace.
vmExcept :: MonadThrow m => Maybe (DappInfo, VM Concrete) -> EvmError -> m ()
vmExcept traceInfo e =
  let trace = uncurry showTraceTree <$> traceInfo
  in throwM $
    case VMFailure e of {Illegal -> IllegalExec e; _ -> UnknownFailure e trace}

execTxWith
  :: (MonadIO m, MonadState (VM Concrete) m, MonadReader Env m, MonadThrow m)
  => m (VMResult Concrete)
  -> Tx
  -> m (VMResult Concrete)
execTxWith executeTx tx = do
  vm <- get
  if hasSelfdestructed vm tx.dst then
    pure $ VMFailure (Revert (ConcreteBuf ""))
  else do
    config <- asks (.cfg)
    when (not config.allEvents) $ #traces .= emptyEvents
    vmBeforeTx <- get
    selectors <- asks (.functionSelectors)
    setupTx selectors tx
    case tx.call of
      NoCall -> pure $ VMSuccess (ConcreteBuf "")
      _ -> do
        vmResult <- runFully vmBeforeTx 0
        handleErrorsAndConstruction vmResult vmBeforeTx
        fromEVM clearTStorages
        pure vmResult
  where
  runFully vmBeforeTx !fetched = do
    config <- asks (.cfg)
    -- TODO: Is the latest block a good default? It makes fuzzing hard to reproduce. Rethink this.
    let resume = runFully vmBeforeTx fetched
        rpcBlock = maybe EVM.Fetch.Latest (EVM.Fetch.BlockNumber . fromIntegral) config.rpcBlock

    vmResult <- executeTx
    -- For queries, we halt execution because the VM needs some additional
    -- information from the outside. We provide this information and resume
    -- the execution by recursively calling `runFully`.
    case getQuery vmResult of
      -- A previously unknown contract is required
      Just q@(PleaseFetchContract addr _ continuation) -> do
        --logMsg $ "INFO: Performing RPC: " <> show q
        case config.rpcUrl of
          Just rpcUrl -> do
            session <- asks (.fetchSession)
            ret <- liftIO $ safeFetchContractFrom session rpcBlock rpcUrl addr
            case ret of
              EVM.Fetch.FetchSuccess contract _ -> do
                fromEVM (continuation contract)
              EVM.Fetch.FetchFailure _ -> do
                fromEVM (continuation emptyAccount)
              EVM.Fetch.FetchError e -> do
                error $ "ERROR: Failed to fetch contract: " <> show q <> " " <> T.unpack e
          Nothing -> do
            --logMsg $ "ERROR: Requested RPC but it is not configured: " <> show q
            -- TODO: How should we fail here? RPC is not configured but VM
            -- wants to fetch
            fromEVM (continuation emptyAccount)
        resume

      -- Only speculate on a fourth cache miss. Short transactions and
      -- replays served by the cache should never make a speculative RPC.
      Just q@(PleaseFetchSlot addr slot continuation) -> case config.rpcUrl of
        Nothing -> fromEVM (continuation 0) >> resume
        Just rpcUrl -> do
          env <- ask
          let session = env.fetchSession
          attempt <- if config.rpcPrefetch && fetched == (3 :: Int)
            then liftIO $ Map.notMember (addr, slot) . (.slotCache) <$> readMVar session.sharedCache
            else pure False
          when attempt $ liftIO (prefetchSlots env rpcBlock rpcUrl vmBeforeTx tx) >>= \case
            Nothing -> logMsg "Slot prefetch failed. Fetching slots individually."
            Just 0 -> pure ()
            Just n -> logMsg $ "Prefetched " <> show n <> " slots"
          (value, fresh) <- liftIO (safeFetchSlotFrom session rpcBlock rpcUrl addr slot) >>= \case
            EVM.Fetch.FetchSuccess value status -> pure (value, status == EVM.Fetch.Fresh)
            EVM.Fetch.FetchFailure _ -> pure (0, False)
            EVM.Fetch.FetchError e ->
              error $ "ERROR: Failed to fetch slot: " <> show q <> " " <> T.unpack e
          when fresh $ logMsg $ "Fetched new slot: " <> show q
          fromEVM (continuation value)
          runFully vmBeforeTx (if fresh || attempt then fetched + 1 else fetched)

      -- Execute a FFI call
      Just (PleaseDoFFI (cmd : args) envs continuation) -> do
        existingEnv <- liftIO getEnvironment
        let mergedEnv = Map.toList $ Map.union envs $ Map.fromList existingEnv
        let process = (P.proc cmd args) { P.env = Just mergedEnv }
        (_, stdout, _) <- liftIO $ P.readCreateProcessWithExitCode process ""
        let encodedResponse = encodeAbiValue $
              AbiTuple (V.fromList [AbiBytesDynamic . hexText . T.strip . T.pack $ stdout])
        fromEVM (continuation encodedResponse)
        resume

      Just (PleaseReadEnv var continuation) -> do
        value <- liftIO $ lookupEnv var
        fromEVM (continuation $ fromMaybe "" value)
        resume

      -- No queries to answer, the tx is fully executed and the result is final
      _ -> pure vmResult

  -- | Handles reverts, failures and contract creations that might be the result
  -- (`vmResult`) of executing transaction `tx`.
  handleErrorsAndConstruction vmResult vmBeforeTx = case (vmResult, tx.call) of
    (Reversion, _) -> do
      tracesBeforeVMReset <- gets (.traces)
      codeContractBeforeVMReset <- gets (.state.callEnv.codeContract)
      calldataBeforeVMReset <- gets (.state.callEnv.calldata)
      callvalueBeforeVMReset <- gets (.state.callEnv.callvalue)
      burnedGas <- gets (.burned)
      -- If a transaction reverts reset VM to state before the transaction.
      put vmBeforeTx
      -- Re-apply the time/block advancement from the transaction's delay.
      -- Time doesn't go backwards on revert, only EVM state does.
      #block %= \b -> advanceBlock b tx.delay
      -- Undo reset of some of the VM state.
      -- Otherwise we'd lose all information about the reverted transaction like
      -- contract address, calldata, result and traces.
      #result ?= vmResult
      #state % #callEnv % #calldata .= calldataBeforeVMReset
      #state % #callEnv % #callvalue .= callvalueBeforeVMReset
      #traces .= tracesBeforeVMReset
      #state % #callEnv % #codeContract .= codeContractBeforeVMReset
      #burned .= burnedGas
    (VMFailure x, _) -> do
      dapp <- asks (.dapp)
      vm <- get
      vmExcept (Just (dapp, vm)) x
    (VMSuccess (ConcreteBuf bytecode'), SolCreate _) -> do
      -- Handle contract creation.
      #env % #contracts % at (LitAddr tx.dst) % _Just % #code .= InitCode mempty mempty
      fromEVM $ replaceCodeOfSelf (RuntimeCode (ConcreteRuntimeCode bytecode'))
      modify' $ execState $ loadContract (LitAddr tx.dst)
    _ -> pure ()

logMsg :: (MonadIO m, MonadReader Env m) => String -> m ()
logMsg msg = do
  cfg <- asks (.cfg)
  operationMode <- asks (.cfg.uiConf.operationMode)
  when (operationMode == NonInteractive Text && not cfg.solConf.quiet) $ liftIO $ do
    time <- timePrefix <$> getTimestamp
    putStrLn $ time <> msg

-- | Execute a transaction "as normal".
execTx
  :: (MonadIO m, MonadReader Env m, MonadThrow m)
  => VM Concrete
  -> Tx
  -> m (VMResult Concrete, VM Concrete)
execTx vm tx = runStateT (execTxWith (fromEVM (exec defaultConfig)) tx) vm

-- | A type alias for the context we carry while executing instructions
type CoverageContext = (Bool, Maybe (VMut.IOVector CoverageInfo, Int))

-- | Coverage data reused while the executing code is unchanged.
data CoverageCache = CoverageCache
  { code    :: ContractCode
    -- ^ Equal code shares coverage across contract addresses.
  , opIxMap :: VS.Vector Int
  , covVec  :: Maybe (VMut.IOVector CoverageInfo)
  }

-- | Execute a transaction, logging coverage at every step.
execTxWithCov
  :: (MonadIO m, MonadState (VM Concrete) m, MonadReader Env m, MonadThrow m)
  => Tx
  -> m (VMResult Concrete, Bool)
execTxWithCov tx = do
  env <- ask

  covContextRef <- liftIO $ newIORef (False, Nothing)

  r <- execTxWith (execCov env covContextRef) tx

  (grew, lastLoc) <- liftIO $ readIORef covContextRef

  -- Update the last valid location with the transaction result
  grew' <- liftIO $ case lastLoc of
    Just (vec, pc) -> do
      let txResultBit = fromEnum $ getResult r
      VMut.read vec pc >>= \case
        (opIx, depths, txResults) | not (txResults `testBit` txResultBit) -> do
          VMut.write vec pc (opIx, depths, txResults `setBit` txResultBit)
          pure True -- we count this as new coverage
        _ -> pure False
    _ -> pure False

  pure (r, grew || grew')
  where
    -- the same as EVM.exec but collects coverage, will stop on a query
    execCov env covContextRef = do
      vm <- get
      -- Preserve coverage state across VM queries.
      ctx <- liftIO $ readIORef covContextRef
      (r, vm', ctx') <- liftIO $ loop Nothing ctx vm
      liftIO $ writeIORef covContextRef ctx'
      put vm'
      pure r
      where
      -- | Repeatedly exec a step and add coverage until we have an end result
      loop
        :: Maybe CoverageCache -> CoverageContext -> VM Concrete
        -> IO (VMResult Concrete, VM Concrete, CoverageContext)
      loop cache !ctx !vm = case vm.result of
        Nothing -> do
          (cache', ctx') <- addCoverage env cache ctx vm
          vm' <- stepVM vm
          loop (Just cache') ctx' vm'
        Just r -> pure (r, vm, ctx)

      -- | Execute one instruction on the EVM
      stepVM :: VM Concrete -> IO (VM Concrete)
      stepVM = stToIO . execStateT (exec1 defaultConfig)

-- | Add current location to the CoverageMap
addCoverage
  :: Env -> Maybe CoverageCache -> CoverageContext -> VM Concrete
  -> IO (CoverageCache, CoverageContext)
addCoverage env cache ctx@(grew, _) !vm = do
  cache'@CoverageCache{opIxMap, covVec} <- case cache of
    -- Keep this code object to make the next equality check cheap.
    Just c | c.code == vm.state.code ->
      pure CoverageCache { code = vm.state.code
                         , opIxMap = c.opIxMap
                         , covVec = c.covVec
                         }
    _ -> lookupCoverage env vm

  ctx' <- case covVec of
    Nothing -> pure ctx
    Just vec -> do
      let pc = vm.state.pc
          depth = length vm.frames
      -- TODO: no-op when pc is out-of-bounds. This shouldn't happen but
      -- we observed this in some real-world scenarios. This is likely a
      -- bug in another place, investigate.
      -- ... this should be fixed now, since we use `codeContract` instead
      -- of `contract` for everything; it may be safe to remove this check.
      if pc >= VMut.length vec then pure ctx else
        VMut.read vec pc >>= \case
          (_, depths, results) | depth < 64 && not (depths `testBit` depth) -> do
            let opIx = fromMaybe 0 $ opIxMap VS.!? pc
            VMut.write vec pc (opIx, depths `setBit` depth, results `setBit` fromEnum Stop)
            pure (True, Just (vec, pc))
          _ ->
            pure (grew, Just (vec, pc))

  pure (cache', ctx')

lookupCoverage :: Env -> VM Concrete -> IO CoverageCache
lookupCoverage env vm = do
  let contract = fromMaybe (error "no contract information on coverage") $ currentContract vm
      covRef = case contract.code of
        InitCode _ _ -> env.coverageRefInit
        _ -> env.coverageRefRuntime

  maybeCovVec <- lookupUsingCodehashOrInsert env.codehashMap contract env.dapp covRef $ do
    let
      size = case contract.code of
        InitCode b _ -> BS.length b
        _ -> BS.length . forceBuf . fromJust . view bytecode $ contract
    if size == 0 then pure Nothing else do
      -- IO for making a new vec
      vec <- VMut.new size
      -- We use -1 for opIx to indicate that the location was not covered
      forM_ [0..size-1] $ \i -> VMut.write vec i (-1, 0, 0)
      pure $ Just vec

  pure CoverageCache { code = vm.state.code
                     , opIxMap = contract.opIxMap
                     , covVec = maybeCovVec
                     }

initialVM :: EConfig -> ST RealWorld (VM Concrete)
initialVM cfg = do
  vm <- vmForEthrunCreation mempty
  -- Symbolic execution needs hashes from deployment and earlier concrete
  -- transactions, including replays of transactions found by the solver.
  let !allowFFI = cfg.solConf.allowFFI
      !recordKeccakPreImgs = cfg.campaignConf.symExec
  pure $ vm & #block % #timestamp .~ Lit initialTimestamp
            & #block % #number .~ Lit initialBlockNumber
            & #env % #contracts .~ mempty -- fixes weird nonce issues
            & #config % #allowFFI .~ allowFFI
            & #config % #recordKeccakPreImgs .~ recordKeccakPreImgs
