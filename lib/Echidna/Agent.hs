module Echidna.Agent (runAgent, runAgentWithReady, runShrinkOnlyPass) where

import Control.Monad.Reader (runReaderT)
import Control.Monad.State.Strict (get)
import Control.Monad.Trans (liftIO)
import Data.IORef (newIORef, writeIORef)

import Echidna.Types.Agent
import Echidna.Types.Campaign (initialWorkerState)
import Echidna.Types.Config (Env)
import Echidna.Types.Worker (CampaignEvent(..), WorkerEvent(..), WorkerStopReason)
import Echidna.Worker (pushCampaignEvent)
import Echidna.Worker.Fuzz (runFuzzWorker)
import Echidna.Worker.Symbolic (runSymWorker)

-- | Run an agent to completion and report why it stopped.
--
-- The reason is returned rather than pushed as a 'WorkerStopped' event: an
-- agent killed by the campaign timeout never reaches its own last line, so only
-- the caller knows the real reason and it must emit that event itself, exactly
-- once per worker. Listeners count 'WorkerStopped' events to decide when the
-- campaign is over, so a second one retires a worker that is still running.
runAgent :: Agent -> Env -> IO WorkerStopReason
runAgent = runAgentWithReady (pure ())

-- | Run an agent, calling the supplied action once it is ready for external
-- commands. Fuzzing workers become ready after replaying their initial corpus
-- and subscribing to the inter-worker bus; symbolic workers become ready after
-- subscribing to campaign events.
runAgentWithReady :: IO () -> Agent -> Env -> IO WorkerStopReason
runAgentWithReady onReady agent env = do
  let workerId = workerIdOf agent
      stateRef = stateRefOf agent
      -- Publish the worker state so the UI can read it
      callback = get >>= liftIO . writeIORef stateRef

  pushCampaignEvent env $ WorkerEvent workerId (workerTypeOf agent)
    (Log ("Starting " ++ agentName agent ++ " " ++ show workerId))

  (reason, finalState) <- flip runReaderT env $ case agent of
    FuzzerAgent{initialVm, initialDict, initialCorpus, testLimit} ->
      runFuzzWorker callback (liftIO onReady)
        initialVm initialDict workerId initialCorpus testLimit
    SymbolicAgent{initialVm, initialDict, initialCorpus, contractName} ->
      runSymWorker callback (liftIO onReady) initialVm initialDict workerId initialCorpus contractName

  -- The callback publishes as the worker goes, but not from every exit path
  -- (verification mode never runs it), so publish the final state here too.
  writeIORef stateRef finalState
  pure reason

-- | Run the shrink-only pass a fuzz worker performs after a campaign timeout
-- (see github.com/crytic/echidna/issues/839). The agent is run with a zero
-- test limit and no initial corpus, so it only shrinks tests that still need
-- it.
--
-- The pass publishes through a throwaway state reference of its own, never
-- the reporting reference carried by the agent. 'runFuzzWorker' starts from
-- a fresh 'initialWorkerState' and publishes it immediately, so reusing the
-- reporting reference would reset the accumulated call and gas counters to
-- zero in the final report (#1601). Shrinking itself does not read the
-- worker state, and findings, corpus and coverage live on 'Env' references,
-- so nothing is lost by discarding this pass's state.
runShrinkOnlyPass :: Agent -> Env -> IO WorkerStopReason
runShrinkOnlyPass FuzzerAgent{fuzzerId, initialVm, initialDict} env = do
  shrinkStateRef <- newIORef initialWorkerState
  runAgent FuzzerAgent { fuzzerId
                       , initialVm
                       , initialDict
                       , initialCorpus = []
                       , testLimit = 0
                       , stateRef = shrinkStateRef
                       } env
runShrinkOnlyPass agent env = runAgent agent env
