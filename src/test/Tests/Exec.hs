{-# LANGUAGE GADTs #-}

module Tests.Exec (execTests) where

import Control.Monad (forM_)
import Control.Monad.Reader (runReaderT)
import Control.Monad.ST (stToIO)
import Control.Monad.State.Strict (gets, runStateT)
import Data.Map.Strict qualified as Map
import Data.Word (Word64)
import Optics.Core (set, (%))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

import EVM (exec1, initialContract)
import EVM.Assembler (assembleBytes)
import EVM.Effects (defaultConfig)
import EVM.Types hiding (Env)

import Common (testConfig)
import Echidna (mkEnv)
import Echidna.Exec (execTx, execTxWithCov, initialVM)
import Echidna.Transaction (setupTx, txGasCost)
import Echidna.Types (fromEVM)
import Echidna.Types.Config (Env(..))
import Echidna.Types.Tx (Tx(..), TxCall(..))
import Echidna.Types.World (World(..))

execTests :: TestTree
execTests = testGroup "Predecoded execution"
  [ testCase "reuse code across calls and replacements at the same address" $ do
      env <- newEnv
      forM_ [1, 2, 1] $ \n -> check env (program n OpReturn) 100_000 >>= \case
        VMSuccess (ConcreteBuf output) -> word output @?= n + 7
        r -> assertFailure (show r)
  , testCase "revert after a write and a log" $ do
      env <- newEnv
      check env (program 1 OpRevert) 100_000 >>= \case
        VMFailure (Revert (ConcreteBuf output)) -> word output @?= 8
        r -> assertFailure (show r)
  , testCase "out of gas during arithmetic, storage and logging" $ do
      env <- newEnv
      forM_ [4, 9, 5_000, 22_500] $ \gas -> do
        result <- check env (program 1 OpReturn) gas
        case result of
          VMFailure OutOfGas{} -> pure ()
          _ -> assertFailure $ "Expected out of gas with budget " <> show gas <> ", got " <> show result
  ]
  where
    newEnv = mkEnv testConfig mempty [] (World mempty mempty Nothing [] [] mempty) Nothing
    push = OpPush . Lit
    program n exit = [ push 3, push 4, OpAdd, push n, OpAdd
                     , OpDup 1, push 0, OpSstore, push 0, OpMstore
                     , push 32, push 0, OpLog 0, push 32, push 0, exit ]

-- Compare both users of the campaign cache to hevm stepping one instruction
-- at a time. Give each run the same gas budget after intrinsic gas.
check :: Env -> [Op] -> Word64 -> IO (VMResult Concrete)
check env ops budget = do
  vm <- stToIO $ initialVM testConfig
  let dst = 0x12345
      -- SSTORE on an external contract queries the original value first,
      -- so both paths must also resume correctly after a slot query.
      contract = set #external True $ initialContract (RuntimeCode (ConcreteRuntimeCode (assembleBytes ops)))
      start = set (#env % #contracts) (Map.singleton (LitAddr dst) contract) vm
      gas = txGasCost vm.block.schedule False mempty + budget
      tx = Tx { call = SolCalldata mempty, src = 0x10000, dst, gas, gasprice = 0, value = 0, delay = (0, 0) }
  (expected, ref) <- runStateT (setupTx env.functionSelectors tx >> fromEVM step) start
  ((covered, _), withCov) <- runReaderT (runStateT (execTxWithCov tx) start) env
  (plain, withoutCov) <- runReaderT (execTx start tx) env
  forM_ [(covered, withCov), (plain, withoutCov)] $ \(result, end) -> do
    show result @?= show expected
    end.burned @?= ref.burned
    assertBool "different traces" (end.traces == ref.traces)
    -- Echidna rolls the VM back to its snapshot on failure.
    let final = case expected of
          VMSuccess _ -> ref
          _ -> start
    assertBool "different accounts" (end.env.contracts == final.env.contracts)
    (end.logs, end.tx.subState) @?= (final.logs, final.tx.subState)
    state end @?= state final
  pure expected
  where
    step :: EVM Concrete (VMResult Concrete)
    step = gets (.result) >>= \case
      Nothing -> exec1 defaultConfig >> step
      Just (HandleEffect (Query (PleaseFetchSlot _ _ resume))) -> resume 0 >> step
      Just result -> pure result
    state vm = (vm.state.pc, vm.state.gas, vm.state.stack, vm.state.memorySize, vm.state.returndata)
