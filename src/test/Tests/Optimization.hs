module Tests.Optimization (optimizationTests) where

import Control.Monad (forM_)
import Data.IORef (readIORef)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

import EVM.ABI (AbiValue(..))

import Common (optimized, runContract, testConfig, testContract)
import Echidna.Types.Campaign (CampaignConf(..))
import Echidna.Types.Config (EConfig(..), Env(..), OperationMode(..), OutputFormat(None), UIConf(..))
import Echidna.Types.Solidity (SolConf(..))
import Echidna.Types.Test (EchidnaTest(..), TestState(Large), TestType(..), TestValue(..))
import Echidna.Types.Tx (Tx(..), TxCall(..), TxConf(..))
import Echidna.Types.Worker (WorkerType(SymbolicWorker))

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
    symbolic 1 2 7 [41, 42]
  ]
  where
    symbolic workers depth best keys =
      testCase ("symbolic optimization, workers=" <> show workers <> ", depth=" <> show depth) $ do
        let cfg = testConfig
              { solConf = testConfig.solConf { testMode = "optimization", disableSlither = True }
              , campaignConf = testConfig.campaignConf
                  { symExec = True, workers = Just workers, symExecSeqLen = depth
                  , knownCoverage = Nothing, testLimit = 1, seqLen = 1, shrinkLimit = 5, seed = Just 1 }
              , txConf = testConfig.txConf { maxValue = 0, maxTimeDelay = 0, maxBlockDelay = 0 }
              , uiConf = testConfig.uiConf { operationMode = NonInteractive None }
              }
        (env, _) <- runContract "optimize/symbolic.sol" Nothing cfg SymbolicWorker
        tests <- traverse readIORef env.testRefs
        map (.state) tests @?= replicate 2 (Large cfg.campaignConf.shrinkLimit)
        forM_ [("echidna_score", best, keys), ("echidna_negative", -3, [41])] $ \(name, value, inputs) ->
          [(t.value, map (.call) t.reproducer) | t <- tests, OptimizationTest n _ <- [t.testType], n == name]
            @?= [(IntValue value, [SolCall ("step", [AbiUInt 256 key]) | key <- inputs])]
