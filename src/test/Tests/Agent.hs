module Tests.Agent (agentTests) where

import Data.IORef (newIORef, readIORef)
import Data.List.NonEmpty (NonEmpty(..))
import Data.Set qualified as Set
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

import EVM.ABI (AbiValue(..))

import Common (loadSolTests, solcV, testConfig, withSolcVersion)
import Echidna.ABI (emptyDict)
import Echidna.Agent (runShrinkOnlyPass)
import Echidna.Solidity (compileContracts)
import Echidna.Test (createTest)
import Echidna.Types.Agent (Agent(..))
import Echidna.Types.Campaign (CampaignConf(..), WorkerState(..), initialWorkerState)
import Echidna.Types.Config (EConfig(..), Env(..))
import Echidna.Types.Solidity (SolConf(..))
import Echidna.Types.Test (EchidnaTest(..), TestState(..), TestType(..), TestValue(..))
import Echidna.Types.Tx (TxConf(..), basicTx)
import Echidna.Types.Worker (WorkerStopReason(..))

agentTests :: TestTree
agentTests = testGroup "Agent tests"
  [ testCase "shrink-only pass preserves the reporting worker state" $
      withSolcVersion (Just (>= solcV (0, 6, 9))) $ do
        -- One shrink attempt is enough: the pass must run, shrink the
        -- falsified test once, and then stop on its zero test limit.
        let cfg = testConfig
              { solConf = testConfig.solConf { disableSlither = True }
              , campaignConf = testConfig.campaignConf { shrinkLimit = 1 }
              }
        build <- compileContracts cfg.solConf ("basic/flags.sol" :| [])
        (vm, env, _) <- loadSolTests cfg build (Just "Test")

        -- A property falsified by worker 0, still needing shrinking, with
        -- the two-call reproducer from basic/flags.sol.
        let sender = Set.elemAt 0 cfg.solConf.sender
            tx name = basicTx name [AbiInt 256 0] sender
                        cfg.solConf.contractAddr cfg.txConf.txGas (0, 0)
            test = (createTest (PropertyTest "echidna_sometimesfalse"
                                  cfg.solConf.contractAddr))
                     { state = Large 0
                     , value = BoolValue False
                     , reproducer = [tx "set0", tx "set1"]
                     , workerId = Just 0
                     }
        testRef <- newIORef test

        -- The reporting state of a worker that already did work before
        -- timing out, as the UI would read it for the final report.
        reportingRef <- newIORef initialWorkerState
          { ncalls = 12345
          , ncallseqs = 678
          , totalGas = 999999
          , newCoverage = True
          }
        let agent = FuzzerAgent { fuzzerId = 0
                                , initialVm = vm
                                , initialDict = emptyDict
                                , initialCorpus = []
                                , testLimit = 0
                                , stateRef = reportingRef
                                }

        reason <- runShrinkOnlyPass agent env { testRefs = [testRef] }

        assertBool "shrink-only pass stops on its zero test limit" $
          case reason of
            TestLimitReached -> True
            _                -> False

        -- The shrink actually happened: one attempt was recorded.
        shrunk <- readIORef testRef
        assertBool "falsified test was shrunk once" $
          case shrunk.state of
            Large 1 -> True
            _       -> False

        -- Regression test for #1601: the pass starts from a fresh worker
        -- state and publishes it immediately, so publishing through the
        -- reporting reference would reset every counter below to zero.
        reported <- readIORef reportingRef
        reported.ncalls @?= 12345
        reported.ncallseqs @?= 678
        reported.totalGas @?= 999999
        reported.newCoverage @?= True
  ]
