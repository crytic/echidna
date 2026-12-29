{-# LANGUAGE GADTs #-}

-- | Use an access list as a hint. Only reads of the original chain state
-- populate the shared cache. The VM still asks for every slot it needs.
module Echidna.Onchain.Prefetch (prefetchSlots) where

import Control.Concurrent.MVar (modifyMVar_, readMVar)
import Control.Monad (unless, when)
import Control.Monad.Except (ExceptT(..), liftEither, runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (Value(String), object, parseJSON, toJSON, withObject, (.:), (.=))
import Data.Aeson.Types (Parser, parseEither)
import Data.Bifunctor (first)
import Data.ByteString qualified as BS
import Data.IORef (atomicModifyIORef', readIORef)
import Data.List.Split (chunksOf)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Optics.Core (view)
import UnliftIO.Exception (tryAny)

import EVM (bytecode, cheatCode)
import EVM.Assembler (assembleBytes)
import EVM.Fetch qualified as Fetch
import EVM.Types hiding (Env)

import Echidna.ABI (abiCalldataCached)
import Echidna.SymExec.Symbolic (forceAddr, forceBuf)
import Echidna.Types.Config (Env(..))
import Echidna.Types.Tx (Tx(..), TxCall(..))

-- | Return the number of slots requested, or Nothing on failure. Stop after
-- five consecutive failures, e.g. if the node does not support overrides.
prefetchSlots :: Env -> Fetch.BlockNumber -> Text -> VM Concrete -> Tx -> IO (Maybe Int)
prefetchSlots env block url vm tx = do
  failures <- readIORef env.prefetchFailures
  pinned <- case block of
    Fetch.BlockNumber n -> pure (Just n)
    Fetch.Latest -> readMVar env.fetchSession.latestBlockNum
  case pinned of
    Just n | failures < 5 -> do
      result <- tryAny $ runExceptT (loadSlots env n url vm tx)
      atomicModifyIORef' env.prefetchFailures $ \count -> case result of
        Right (Right loaded) -> (0, Just loaded)
        _ -> (count + 1, Nothing)
    _ -> pure (Just 0)

loadSlots :: Env -> W256 -> Text -> VM Concrete -> Tx -> ExceptT Text IO Int
loadSlots env block url vm tx = do
  cache <- liftIO $ readMVar session.sharedCache
  hints <- request "eth_createAccessList" [transaction, quantity block, overrides cache vm tx] accessList
  when (all Set.null hints) $ throwError "empty access list"
  -- Another worker may have filled the cache while the node was simulating.
  current <- liftIO $ readMVar session.sharedCache
  -- Bound the work a speculative response can induce. A single slot is
  -- just as cheap to read normally if the VM actually needs it.
  let batches = take 8
        [ (addr, keys)
        | (addr, slots) <- Map.toList hints
        , addr > 0x3ff, addr /= forceAddr cheatCode
        , maybe True (.external) (Map.lookup (LitAddr addr) vm.env.contracts)
        , keys <- chunksOf 512 [k | k <- Set.toList slots, Map.notMember (addr, k) current.slotCache]
        , length keys > 1
        ]
  mapM_ readSlots batches
  pure $ sum (map (length . snd) batches)
  where
    session = env.fetchSession
    request :: Text -> [Value] -> (Value -> Parser a) -> ExceptT Text IO a
    request method params parser = do
      let body = object ["jsonrpc" .= ("2.0" :: Text), "id" .= (1 :: Int), "method" .= method, "params" .= params]
      response <- ExceptT $ Fetch.fetchWithSession url session.sess body
      liftEither $ first T.pack (parseEither parser response)

    transaction = object
      [ "from" .= tx.src, "to" .= tx.dst, "value" .= quantity tx.value
      , "gas" .= quantity (min 30_000_000 (2 * fromIntegral tx.gas))
      , "data" .= ByteStringS (case tx.call of
          SolCall call -> abiCalldataCached env.functionSelectors call
          SolCalldata bytes -> bytes
          _ -> mempty)
      ]

    readSlots (addr, keys) = do
      -- Override only the code here. In particular, never replay the campaign's
      -- storage changes into a read whose result will outlive the transaction.
      let code = Map.singleton addr (object ["code" .= slotReader keys])
      ByteStringS raw <- request "eth_call"
        [object ["to" .= addr], quantity block, toJSON code] parseJSON
      let (header, bytes) = BS.splitAt 32 raw
      unless (header == word256Bytes (fromIntegral addr) && BS.length bytes == 32 * length keys) $
        throwError "invalid storage response"
      let !values = Map.fromList [((addr, k), word (BS.take 32 (BS.drop offset bytes)))
                                 | (k, offset) <- zip keys [0,32..]]
      liftIO $ modifyMVar_ session.sharedCache $ \c ->
        pure c { Fetch.slotCache = Map.union c.slotCache values }

accessList :: Value -> Parser (Map.Map Addr (Set.Set W256))
accessList = withObject "access list" $ \o -> do
  accounts <- o .: "accessList"
  Map.fromListWith Set.union <$> traverse account accounts
  where
    account = withObject "account" $ \a -> (,) <$> a .: "address" <*> a .: "storageKeys"

-- RPC quantities have no leading zeroes, unlike storage keys and values.
quantity :: W256 -> Value
quantity = String . T.pack . show

-- | Approximate the state at the start of the transaction. A constructor
-- runs as code at its assigned address. Stub cheatcodes with zero results.
overrides :: Fetch.FetchCache -> VM Concrete -> Tx -> Value
overrides cache vm tx = toJSON $ Map.unions
  [ Map.singleton (forceAddr cheatCode) (object ["code" .= noCheatcodes])
  , case tx.call of
      SolCreate code -> Map.singleton tx.dst (object ["code" .= ByteStringS code])
      _ -> Map.empty
  , Map.fromList [(addr, object fields)
                 | (LitAddr addr, contract) <- Map.toList vm.env.contracts
                 , addr > 0x3ff
                 , let fields = changes addr contract, not (null fields)]
  , Map.singleton tx.src (object ["balance" .= quantity funds])
  ]
  where
    noCheatcodes = ByteStringS $ assembleBytes [OpPush (Lit 256), OpReturndatasize, OpReturn]
    funds = max tx.value 100_000_000_000_000_000_000
    changes addr contract = balance <> code <> storage
      where
        fetched = Map.lookup addr cache.contractCache
        balance = case contract.balance of
          Lit b | addr == tx.src -> ["balance" .= quantity (max b funds)]
                | Just b /= ((.balance) <$> fetched) -> ["balance" .= quantity b]
          _ -> []
        runtime = ByteStringS $ maybe mempty forceBuf (view bytecode contract)
        code = ["code" .= runtime | Just runtime /= ((.code) <$> fetched)]
        storage = case contract.storage of
          ConcreteStore slots
            | not contract.external -> ["state" .= slots]
            | otherwise ->
                let changed = Map.filterWithKey (\k v -> Map.lookup (addr,k) cache.slotCache /= Just v) slots
                in ["stateDiff" .= changed | not (Map.null changed)]
          _ -> []

-- | Return the address followed by one word per slot. The header catches
-- nodes ignoring the override. 512 reads fit in 20 KiB even for full keys.
-- The call has no data, so CALLDATASIZE pushes zero even before Shanghai.
slotReader :: [W256] -> ByteStringS
slotReader slots = ByteStringS $ assembleBytes $
  [OpAddress, push 0, OpMstore] <>
  concat [ [push key, OpSload, push offset, OpMstore] | (key, offset) <- zip slots [32,64..] ] <>
  [push (32 * fromIntegral (length slots + 1)), push 0, OpReturn]
  where
    push 0 = OpCalldatasize
    push n = OpPush (Lit n)
