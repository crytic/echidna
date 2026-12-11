{-# LANGUAGE GADTs #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DerivingStrategies #-}

module Echidna.Types.Tx where

import Control.Applicative ((<|>))
import Control.DeepSeq (NFData(..))
import Data.Aeson (FromJSON, ToJSON, parseJSON, toJSON, object, withObject, (.=), (.:), (.:?))
import Data.Aeson.TH (deriveJSON, defaultOptions)
import Data.Aeson.Types (Parser)
import Data.ByteString (ByteString)
import Data.DoubleWord (Word256, Word128, Int256, Int128, Word160)
import Data.Hashable (Hashable(..))
import Data.Map.Strict (Map)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Vector (Vector, toList)
import Data.Word (Word64)
import GHC.Generics (Generic)
import Prelude hiding (Word)

import EVM.ABI (encodeAbiValue, AbiValue(..), AbiType)
import EVM.Types

import Echidna.Orphans.JSON ()
import Echidna.SymExec.Symbolic (forceBuf)
import Echidna.Types.Signature (SolCall)

-- | A transaction call is either a @CREATE@, a fully instrumented 'SolCall', or
-- an abstract call consisting only of calldata.
data TxCall
  = SolCreate   !ByteString
  | SolCall     !SolCall
  | SolCalldata !ByteString
  | NoCall
  deriving (Show, Ord, Eq, Generic)
$(deriveJSON defaultOptions ''TxCall)

maxGasPerBlock :: Word64
maxGasPerBlock = 12500000 -- https://cointelegraph.com/news/ethereum-miners-vote-to-increase-gas-limit-causing-community-debate

unlimitedGasPerBlock :: Word64
unlimitedGasPerBlock = 0xffffffff

defaultTimeDelay :: W256
defaultTimeDelay = 604800

defaultBlockDelay :: W256
defaultBlockDelay = 60480

initialTimestamp :: W256
initialTimestamp = 1524785992 -- Thu Apr 26 23:39:52 UTC 2018

initialBlockNumber :: W256
initialBlockNumber = 4370000  -- Initial byzantium block

-- | Inputs consumed by hevm's test cheatcodes from this point in a sequence.
data CheatcodeInputs = CheatcodeInputs
  { storageSlots :: Map Addr (Map W256 W256)
  , randomWords :: Map Int W256
  } deriving stock (Eq, Ord, Show, Generic)
    deriving anyclass (Hashable, NFData, FromJSON, ToJSON)

-- | A transaction is either a @CREATE@ or a regular call with an origin, destination, and value.
-- Note: I currently don't model nonces or signatures here.
data Tx = Tx
  { call  :: !TxCall       -- ^ Call
  , src   :: !Addr         -- ^ Origin
  , dst   :: !Addr         -- ^ Destination
  , gas   :: !Word64       -- ^ Gas
  , gasprice :: !W256      -- ^ Gas price
  , value :: !W256         -- ^ Value
  , delay :: !(W256, W256) -- ^ (Time, # of blocks since last call)
  , cheatcodeInputs :: !(Maybe CheatcodeInputs)
  } deriving (Eq, Ord, Show, Generic)

instance Hashable a => Hashable (Vector a) where
  hashWithSalt s v = s `hashWithSalt` toList v

deriving instance Hashable Tx
deriving instance Hashable TxCall
deriving instance Hashable AbiValue
deriving instance Hashable AbiType
deriving anyclass instance Hashable Addr
deriving anyclass instance Hashable W256
instance Hashable FunctionSelector where
  hashWithSalt s = hashWithSalt s . (.unFunctionSelector)

deriving instance NFData Tx
deriving instance NFData TxCall
deriving instance NFData AbiValue
deriving instance NFData Word256
deriving instance NFData Word128
deriving instance NFData Int256
deriving instance NFData Int128
deriving instance NFData Word160
deriving instance NFData AbiType
deriving anyclass instance NFData Addr
deriving anyclass instance NFData W256
instance NFData FunctionSelector where
  rnf (FunctionSelector w) = rnf w

instance ToJSON Tx where
  toJSON Tx{..} = object $
    [ "call" .= call
    , "src" .= src
    , "dst" .= dst
    , "gas" .= gas
    , "gasprice" .= gasprice
    , "value" .= value
    , "delay" .= delay
    ] <> maybe [] (\inputs -> ["cheatcodeInputs" .= inputs]) cheatcodeInputs

instance FromJSON Tx where
  -- For compatibility we try to parse the old corpus format. Will be removed
  -- in the next major release.
  parseJSON = withObject "Tx" $ \o -> legacyParseTx o <|> parseTx o
    where
    parseTx o =
      Tx <$> o .: "call"
         <*> o .: "src"
         <*> o .: "dst"
         <*> o .: "gas"
         <*> o .: "gasprice"
         <*> o .: "value"
         <*> o .: "delay"
         <*> o .:? "cheatcodeInputs"
    legacyParseTx o =
      Tx <$> o .: "_call"
         <*> o .: "_src"
         <*> o .: "_dst"
         -- We changed gas to Word64, keep compatible with already existing
         -- corpuses that still store gas as a hex string
         <*> (fromIntegral <$> (o .: "_gas'" :: Parser W256))
         <*> o .: "_gasprice'"
         <*> o .: "_value"
         <*> o .: "_delay"
         <*> pure Nothing

basicTx :: Text         -- | Function name
        -> [AbiValue]   -- | Function args
        -> Addr         -- | Sender
        -> Addr         -- | Destination contract
        -> Word64       -- | Gas limit
        -> (W256, W256) -- | Block increment
        -> Tx
basicTx f a s d g = basicTxWithValue f a s d g 0

basicTxWithValue
  :: Text         -- ^ Function name
  -> [AbiValue]   -- ^ Function args
  -> Addr         -- ^ Sender
  -> Addr         -- ^ Destination contract
  -> Word64       -- ^ Gas limit
  -> W256         -- ^ Value
  -> (W256, W256) -- ^ Block increment
  -> Tx
basicTxWithValue f a s d g v dt = Tx (SolCall (f, a)) s d g 0 v dt Nothing

createTx
  :: ByteString   -- ^ Constructor bytecode
  -> Addr         -- ^ Creator
  -> Addr         -- ^ Destination address
  -> Word64       -- ^ Gas limit
  -> (W256, W256) -- ^ Block increment
  -> Tx
createTx bc s d g = createTxWithValue bc s d g 0

createTxWithValue
  :: ByteString   -- ^ Constructor bytecode
  -> Addr         -- ^ Creator
  -> Addr         -- ^ Destination address
  -> Word64       -- ^ Gas limit
  -> W256         -- ^ Value
  -> (W256, W256) -- ^ Block increment
  -> Tx
createTxWithValue bc s d g v dt = Tx (SolCreate bc) s d g 0 v dt Nothing

data TxResult
  = ReturnTrue
  | ReturnFalse
  | Stop
  | ErrorBalanceTooLow
  | ErrorUnrecognizedOpcode
  | ErrorSelfDestruction
  | ErrorStackUnderrun
  | ErrorBadJumpDestination
  | ErrorRevert
  | ErrorOutOfGas
  | ErrorBadCheatCode
  | ErrorStackLimitExceeded
  | ErrorIllegalOverflow
  | ErrorQuery
  | ErrorStateChangeWhileStatic
  | ErrorInvalidFormat
  | ErrorInvalidMemoryAccess
  | ErrorCallDepthLimitReached
  | ErrorMaxCodeSizeExceeded
  | ErrorMaxInitCodeSizeExceeded
  | ErrorPrecompileFailure
  | ErrorDeadPath
  | ErrorWhiffNotUnique
  | ErrorSMTTimeout
  | ErrorFFI
  | ErrorNonceOverflow
  | ErrorReturnDataOutOfBounds
  | ErrorNonexistentFork
  | ErrorNonexistentPrecompile
  | ErrorAssumeCheatFailed
  deriving (Eq, Ord, Show, Enum)
$(deriveJSON defaultOptions ''TxResult)

data TxConf = TxConf
  { propGas       :: Word64
  -- ^ Gas to use evaluating echidna properties
  , txGas         :: Word64
  -- ^ Gas to use in generated transactions
  , maxGasprice   :: W256
  -- ^ Maximum gasprice to be checked for a transaction
  , maxTimeDelay  :: W256
  -- ^ Maximum time delay between transactions (seconds)
  , maxBlockDelay :: W256
  -- ^ Maximum block delay between transactions
  , maxValue      :: W256
  -- ^ Maximum value to use in transactions
  }

hasReverted :: VM Concrete -> Bool
hasReverted vm = let r = vm.result in
  case r of
    (Just (VMSuccess _)) -> False
    _                    -> True

isUselessNoCall :: Tx -> Bool
isUselessNoCall tx = tx.call == NoCall && tx.delay == (0, 0) && isNothing tx.cheatcodeInputs

catNoCalls :: [Tx] -> [Tx]
catNoCalls [] = []
catNoCalls [tx] = [tx]
catNoCalls (tx1:tx2:xs) =
    case (tx1.call, tx2.call) of
      (NoCall, NoCall) | isNothing tx2.cheatcodeInputs -> catNoCalls (nc:xs)
      _                -> tx1 : catNoCalls (tx2:xs)
  where nc = tx1 { delay = (fst tx1.delay + fst tx2.delay, snd tx1.delay + snd tx2.delay) }

-- | Transform a VMResult into a more hash-friendly sum type
getResult :: VMResult Concrete -> TxResult
getResult = \case
  VMSuccess b | forceBuf b == encodeAbiValue (AbiBool True)  -> ReturnTrue
              | forceBuf b == encodeAbiValue (AbiBool False) -> ReturnFalse
              | otherwise                                    -> Stop

  HandleEffect (Query _)                  -> ErrorQuery

  VMFailure (BalanceTooLow _ _)           -> ErrorBalanceTooLow
  VMFailure (UnrecognizedOpcode _)        -> ErrorUnrecognizedOpcode
  VMFailure SelfDestruction               -> ErrorSelfDestruction
  VMFailure StackUnderrun                 -> ErrorStackUnderrun
  VMFailure BadJumpDestination            -> ErrorBadJumpDestination
  VMFailure (Revert _)                    -> ErrorRevert
  VMFailure (OutOfGas _ _)                -> ErrorOutOfGas
  VMFailure (BadCheatCode _ _)            -> ErrorBadCheatCode
  VMFailure StackLimitExceeded            -> ErrorStackLimitExceeded
  VMFailure IllegalOverflow               -> ErrorIllegalOverflow
  VMFailure StateChangeWhileStatic        -> ErrorStateChangeWhileStatic
  VMFailure InvalidFormat                 -> ErrorInvalidFormat
  VMFailure InvalidMemoryAccess           -> ErrorInvalidMemoryAccess
  VMFailure CallDepthLimitReached         -> ErrorCallDepthLimitReached
  VMFailure (MaxCodeSizeExceeded _ _)     -> ErrorMaxCodeSizeExceeded
  VMFailure (MaxInitCodeSizeExceeded _ _) -> ErrorMaxInitCodeSizeExceeded
  VMFailure PrecompileFailure             -> ErrorPrecompileFailure
  VMFailure NonceOverflow                 -> ErrorNonceOverflow
  VMFailure ReturnDataOutOfBounds         -> ErrorReturnDataOutOfBounds
  VMFailure (NonexistentFork _)           -> ErrorNonexistentFork
  VMFailure (NonexistentPrecompile _)     -> ErrorNonexistentPrecompile
  VMFailure AssumeCheatFailed             -> ErrorAssumeCheatFailed

makeSingleTx :: Addr -> Addr -> W256 -> TxCall -> [Tx]
makeSingleTx a d v (SolCall c) = [Tx (SolCall c) a d maxGasPerBlock 0 v (0, 0) Nothing]
makeSingleTx _ _ _ _           = error "invalid usage of makeSingleTx"
