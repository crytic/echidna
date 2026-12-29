{-# LANGUAGE GADTs #-}

module Tests.Slots (slotsTests) where

import Control.Concurrent.MVar (modifyMVar_)
import Control.Monad (when)
import Control.Monad.Reader (runReaderT)
import Control.Monad.ST (stToIO)
import Data.Aeson
import Data.Aeson.Types (parseEither, parseMaybe)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Network.HTTP.Types (hContentType, status200)
import Network.Wai (Application, responseLBS, strictRequestBody)
import Network.Wai.Handler.Warp (testWithApplication)
import Optics.Core (set, (%))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

import EVM (initialContract)
import EVM.Assembler (assembleBytes)
import EVM.Fetch qualified as Fetch
import EVM.Types hiding (Env)

import Common (testConfig)
import Echidna (mkEnv)
import Echidna.Exec (execTx, initialVM)
import Echidna.Types.Config (EConfig(..), Env(..))
import Echidna.Types.Tx (Tx(..), TxCall(..))
import Echidna.Types.World (World(..))

data Scenario = Normal | Warm | Modified | Unsupported | Incomplete | Truncated | Ignored deriving Eq

slotsTests :: TestTree
slotsTests = testGroup "On-chain slots"
  [ testCase "prefetch is opt-in" $ do
      testConfig.rpcPrefetch @?= False
      check Normal False call [("eth_getStorageAt", 100)]
  , testCase "three misses followed by cache hits skip prefetch" $
      check Warm True call [("eth_getStorageAt", 3)]
  , testCase "batch reads during a call" $ check Normal True call batch
  , testCase "batch reads during deployment" $ check Normal True (SolCreate forward) batch
  , testCase "campaign writes stay out of the chain cache" $ check Modified True call batch
  , testCase "missing hints fall back to individual reads" $
      check Incomplete True call (counts 4)
  , testCase "unsupported access lists fall back" $
      check Unsupported True call [("eth_getStorageAt", 100), ("eth_createAccessList", 1)]
  , testCase "reject a truncated final word" $ check Truncated True call (counts 100)
  , testCase "reject a reply with the wrong header" $ check Ignored True call (counts 100)
  ]
  where
    call = SolCalldata mempty
    counts n = [("eth_getStorageAt", n), ("eth_createAccessList", 1), ("eth_call", 1)]
    batch = counts 3

-- A local contract calls a remote one that sums 100 consecutive storage slots.
-- Run the same transaction twice from the original VM to exercise the shared cache.
check :: Scenario -> Bool -> TxCall -> [(Text, Int)] -> IO ()
check node enabled call expected = do
  vm <- stToIO $ initialVM testConfig
  env <- mkEnv testConfig mempty [] (World mempty mempty Nothing [] [] mempty) Nothing
  requests <- newIORef mempty
  when (node == Warm) $ modifyMVar_ env.fetchSession.sharedCache $ \cache ->
    pure cache { Fetch.slotCache = Map.fromList [((target, k), k+1) | k <- [0..96]] }
  let count method = atomicModifyIORef' requests $ \m -> (Map.insertWith (+) method 1 m, ())
      local = [(LitAddr caller, contract forward mempty) | SolCalldata _ <- [call]]
  testWithApplication (pure (rpc node env vm count)) $ \port -> do
    let url = "http://127.0.0.1:" <> T.pack (show port)
        cfg = testConfig { rpcUrl = Just url, rpcBlock = Just 1, rpcPrefetch = enabled }
        run storage total = do
          let remote = set #external True (contract sumSlots storage)
              start = set (#env % #contracts) (Map.fromList ((LitAddr target, remote) : local)) vm
          (result, _) <- runReaderT (execTx start (transaction caller call)) env { cfg }
          case result of
            VMSuccess (ConcreteBuf output) -> word output @?= total
            _ -> assertFailure (show result)
    if node == Modified then run (Map.singleton 0 1000) 6049 else run mempty 5050
    run mempty 5050
    readIORef requests >>= (@?= Map.fromList expected)

-- Simulate both RPC methods in hevm so tests exercise the actual overrides
-- and generated reader, without a public endpoint or a Solidity compiler.
rpc :: Scenario -> Env -> VM Concrete -> (Text -> IO ()) -> Application
rpc node env vm count request respond = do
  body <- strictRequestBody request
  let parser = withObject "request" $ \o -> (,) <$> o .: "method" <*> o .: "params"
  (method, params) <- either assertFailure pure $ eitherDecode body >>= parseEither parser
  count method
  reply <- case (method, params) of
    ("eth_getStorageAt", [_, slot, "0x1"]) -> pure $ do
      key <- parseMaybe parseJSON slot
      toJSON <$> Map.lookup key chain
    ("eth_createAccessList", [tx, "0x1", changes]) | node /= Unsupported -> do
      (result, end) <- simulate tx changes
      when (node == Modified) $ case result of
        VMSuccess (ConcreteBuf output) -> word output @?= 6049
        _ -> assertFailure (show result)
      let keys = [k | (LitAddr addr, k) <- Set.toList end.tx.subState.accessedStorageKeys,
                       addr == target, node /= Incomplete || k /= 0]
      pure $ Just $ object ["accessList" .= [object ["address" .= target, "storageKeys" .= keys]]]
    ("eth_call", [tx, "0x1", changes]) -> do
      (result, _) <- simulate tx changes
      pure $ case result of
        VMSuccess (ConcreteBuf bytes) -> Just . toJSON . ByteStringS $ case node of
          Truncated -> BS.take (BS.length bytes - 1) bytes
          Ignored -> BS.replicate 32 0 <> BS.drop 32 bytes
          _ -> bytes
        _ -> Nothing
    _ -> pure Nothing
  let unsupported = object ["code" .= (-32601 :: Int), "message" .= ("not supported" :: Text)]
  respond . responseLBS status200 [(hContentType, "application/json")] . encode $ object
    ["jsonrpc" .= ("2.0" :: Text), "id" .= (1 :: Int), maybe ("error" .= unsupported) ("result" .=) reply]
  where
    chain = Map.fromList [(k, k+1) | k <- [0..99]]
    simulate tx changes = do
      let parseCall = withObject "transaction" $ \o -> (,) <$> o .: "to" <*> o .:? "data" .!= ByteStringS mempty
      (to, ByteStringS bytes) <- either assertFailure pure $ parseEither parseCall tx
      accounts <- either assertFailure pure $ parseEither parseJSON changes
      let field :: FromJSON a => Addr -> Key -> Maybe a
          field addr key = Map.lookup addr accounts >>= parseMaybe (withObject "override" (.: key))
          code addr fallback = maybe fallback bssToBs (field addr "code")
          storage = Map.union (fromMaybe mempty (field target "stateDiff")) chain
          contracts = Map.fromList [(LitAddr caller, contract (code caller mempty) mempty)
                                   ,(LitAddr target, contract (code target sumSlots) storage)]
      runReaderT (execTx (set (#env % #contracts) contracts vm) (transaction to (SolCalldata bytes))) env

contract :: ByteString -> Map.Map W256 W256 -> Contract
contract code slots = set #storage (ConcreteStore slots) $
  initialContract (RuntimeCode (ConcreteRuntimeCode code))

transaction :: Addr -> TxCall -> Tx
transaction dst call = Tx { call, src = 0x10000, dst, gas = 10_000_000, gasprice = 0, value = 0, delay = (0, 0) }

caller, target :: Addr
caller = 0xca11e4
target = 0xa5ced

forward, sumSlots :: ByteString
forward = assembleBytes
  [ push 32, push 0, push 0, push 0, push (fromIntegral target), OpGas, OpStaticcall, OpPop
  , push 32, push 0, OpReturn ]
sumSlots = assembleBytes $
  [push 0] <> concat [[push k, OpSload, OpAdd] | k <- [99,98..0]] <>
  [push 0, OpMstore, push 32, push 0, OpReturn]

push :: W256 -> Op
push = OpPush . Lit
