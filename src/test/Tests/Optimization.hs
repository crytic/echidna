module Tests.Optimization (optimizationTests) where

import Control.Monad (forM_)
import Data.IORef (newIORef, readIORef)
import Data.Set qualified as Set
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

import EVM.ABI (AbiValue(..))

import Common (optimized, runContract, testConfig, testContract)
import Echidna (prepareContract)
import Echidna.Agent (runAgent, runAgentWithReady)
import Echidna.Solidity (compileContracts)
import Echidna.Types.Agent (Agent(..))
import Echidna.Types.Campaign (CampaignConf(..), WorkerState(..), initialWorkerState)
import Echidna.Types.Config (EConfig(..), Env(..), OperationMode(..), OutputFormat(None), UIConf(..))
import Echidna.Types.Solidity (SolConf(..))
import Echidna.Types.Test (EchidnaTest(..), TestState(Large), TestType(..), TestValue(..))
import Echidna.Types.Tx (Tx(..), TxCall(..), TxConf(..), basicTx)
import Echidna.Types.Worker (CampaignEvent(..), WorkerEvent(..), WorkerStopReason(..), WorkerType(..))
import Echidna.Worker (pushCampaignEvent)

optimizationTests :: TestTree
optimizationTests = testGroup "Optimization-based Integration Testing"
  [ 
    testContract "optimize/linear.sol"   (Just "optimize/config.yaml")
      [ ("Max value found in echidna_opt_linear",  optimized "echidna_opt_linear" 4000)
      ],
    testContract "optimize/zero.sol"   (Just "optimize/config.yaml")
      [ ("Max value found in echidna_opt_zero",  optimized "echidna_opt_zero" 0)
      ],
    symbolic 0 1 (-3) [41],
    symbolic 0 2 7 [41, 42],
    symbolic 1 2 7 [41, 42],
    testCase "symbolic optimization replays the highest of twelve paths first" $ do
      (env, worker) <- runContract "optimize/paths.sol" Nothing (config 0 1) SymbolicWorker
      tests <- traverse readIORef env.testRefs
      [(t.value, map (.call) t.reproducer) | t <- tests]
        @?= [(IntValue 12, [SolCall ("set", [AbiUInt 256 12])])]
      worker.ncalls @?= 1,
    testCase "symbolic optimization can replace a suffix after an intermediate score" $ do
      let cfg = config 1 1
      (vm, env, dict) <- loadPrefix cfg
      ref <- newIORef initialWorkerState
      let worker = SymbolicAgent 1 vm dict [] Nothing ref
          publish event = pushCampaignEvent env (WorkerEvent 0 FuzzWorker event)
          ready = do
            publish NewCoverage { points = 1, numCodehashes = 1, corpusSize = 1
                                , transactions = map (step cfg) [123456789, 0, 0] }
            publish (WorkerStopped TestLimitReached)
      _ <- runAgentWithReady ready worker env
      [result] <- traverse readIORef env.testRefs
      result.value @?= IntValue 3
      map (.call) result.reproducer @?= [SolCall ("step", [AbiUInt 256 k]) | k <- [123456789, 42]],
    testCase "optimization reuses a saved best sequence without coverage" $ do
      let base = config 1 1
          cfg = base { campaignConf = base.campaignConf { symExec = False, seqLen = 2, shrinkLimit = 0 } }
      (vm, env, dict) <- loadPrefix cfg
      ref <- newIORef initialWorkerState
      let seed = step cfg 123456789
      _ <- runAgent (FuzzerAgent 0 vm dict [("best", [seed])] 33 ref) env
      [result] <- traverse readIORef env.testRefs
      assertBool "the saved call was extended" (result.value >= IntValue 2)
      take 1 result.reproducer @?= [seed]
      readIORef env.corpusRef >>= (@?= Set.empty)
      worker <- readIORef ref
      worker.ncalls @?= 33
  ]
  where
    loadPrefix cfg = do
      let files = pure "optimize/prefix.sol"
      build <- compileContracts cfg.solConf files
      prepareContract cfg files build Nothing 1

    step cfg key = basicTx "step" [AbiUInt 256 key] (Set.findMin cfg.solConf.sender)
      cfg.solConf.contractAddr cfg.txConf.txGas (0, 0)

    config workers depth = testConfig
      { solConf = testConfig.solConf { testMode = "optimization", disableSlither = True }
      , campaignConf = testConfig.campaignConf
          { symExec = True, workers = Just workers, symExecSeqLen = depth, symExecMaxExplore = 32
          , knownCoverage = Nothing, testLimit = 1, seqLen = 1, shrinkLimit = 5, seed = Just 1 }
      , txConf = testConfig.txConf { maxValue = 0, maxTimeDelay = 0, maxBlockDelay = 0 }
      , uiConf = testConfig.uiConf { operationMode = NonInteractive None }
      }

    symbolic workers depth best keys =
      testCase ("symbolic optimization, workers=" <> show workers <> ", depth=" <> show depth) $ do
        let cfg = config workers depth
        (env, _) <- runContract "optimize/symbolic.sol" Nothing cfg SymbolicWorker
        tests <- traverse readIORef env.testRefs
        map (.state) tests @?= replicate 2 (Large cfg.campaignConf.shrinkLimit)
        forM_ [("echidna_score", best, keys), ("echidna_negative", -3, [41])] $ \(name, value, inputs) ->
          [(t.value, map (.call) t.reproducer) | t <- tests, OptimizationTest n _ <- [t.testType], n == name]
            @?= [(IntValue value, [SolCall ("step", [AbiUInt 256 key]) | key <- inputs])]
