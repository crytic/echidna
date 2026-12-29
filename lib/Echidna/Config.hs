module Echidna.Config where

import Control.Applicative ((<|>))
import Control.Monad.State (StateT(..), runStateT, modify')
import Control.Monad.Trans (lift)
import Data.Aeson
import Data.Aeson.KeyMap (keys)
import Data.Bool (bool)
import Data.ByteString qualified as BS
import Data.Functor ((<&>))
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (isPrefixOf)
import Data.Word (Word16)
import Data.Yaml qualified as Y

import EVM (isPrecompileAddr')
import EVM.Solvers (Solver(..))
import EVM.Types (Addr, VM(..), W256)

import Echidna.Mutator.Corpus (defaultMutationConsts)
import Echidna.Test
import Echidna.Types.Campaign
import Echidna.Types.Config
import Echidna.Types.Coverage (CoverageFileType(..))
import Echidna.Types.Solidity
import Echidna.Types.Test (TestConf(..))
import Echidna.Types.Tx (TxConf(TxConf), maxGasPerBlock, defaultTimeDelay, defaultBlockDelay)

-- | Verification uses one symbolic worker and the configured symbolic
-- transaction bound (one by default). This is applied when parsing a
-- config file; the CLI applies it again after its own overrides, since the
-- test mode can also be selected with @--test-mode@.
adjustForVerificationMode :: EConfig -> EConfig
adjustForVerificationMode cfg
  | isVerificationMode cfg.solConf.testMode =
      cfg { campaignConf = cfg.campaignConf
              { workers = Just 0
              , seqLen = cfg.campaignConf.symExecSeqLen
              , symExec = True
              }
          }
  | otherwise = cfg

instance FromJSON EConfig where
  -- retrieve the config from the key usage annotated parse
  parseJSON x = (.econfig) <$> parseJSON @EConfigWithUsage x

instance FromJSON EConfigWithUsage where
  -- this runs the parser in a StateT monad which keeps track of the keys
  -- utilized by the config parser
  -- we can then compare the set difference between the keys found in the config
  -- file and the keys used by the parser to compute which keys were set in the
  -- config and not used and which keys were unset in the config and defaulted
  parseJSON o = do
    let v' = case o of
               Object v -> v
               _        -> mempty
    (c, ks) <- runStateT (parser v') $ Set.fromList []
    let found = Set.fromList (keys v')
    pure $ EConfigWithUsage (adjustForVerificationMode c)
                            (found `Set.difference` ks)
                            (ks `Set.difference` found)
    -- this parser runs in StateT and comes equipped with the following
    -- equivalent unary operators:
    -- x .:? k (Parser) <==> x ..:? k (StateT)
    -- x .!= v (Parser) <==> x ..!= v (StateT)
    -- tl;dr use an extra initial . to lift into the StateT parser
    where
    parser v =
      EConfig <$> campaignConfParser
              <*> pure names
              <*> solConfParser
              <*> testConfParser
              <*> txConfParser
              <*> (UIConf <$> v ..:? "timeout" <*> formatParser)
              <*> v ..:? "allEvents" ..!= False
              <*> v ..:? "rpcUrl"
              <*> v ..:? "rpcBlock"
              <*> v ..:? "rpcPrefetch" ..!= False
              <*> v ..:? "etherscanApiKey"
              <*> v ..:? "projectName"
              <*> v ..:? "disableOnchainSources" ..!= False
      where
      useKey k = modify' $ Set.insert k
      x ..:? k = useKey k >> lift (x .:? k)
      x ..!= y = fromMaybe y <$> x
      -- Parse as unbounded Integer and see if it fits into W256
      getWord256 k def = do
        value :: Integer <- fromMaybe (fromIntegral (def :: W256)) <$> v ..:? k
        if value > fromIntegral (maxBound :: W256) then
          fail $ show k <> ": value does not fit in 256 bits"
        else
          pure $ fromIntegral value
      rejectPrecompileAddress field addr
        | isPrecompileAddr' addr =
          fail $ field <> ": address " <> show addr <> " is reserved for an EVM precompile"
        | otherwise = pure addr
      rejectPrecompileDeployments field =
        traverse $ \(addr, target) -> do
          addr' <- rejectPrecompileAddress field addr
          pure (addr', target)

      txConfParser = TxConf
        <$> v ..:? "propMaxGas" ..!= maxGasPerBlock
        <*> v ..:? "testMaxGas" ..!= maxGasPerBlock
        <*> getWord256 "maxGasprice" 0
        <*> getWord256 "maxTimeDelay" defaultTimeDelay
        <*> getWord256 "maxBlockDelay" defaultBlockDelay
        <*> getWord256 "maxValue" 100000000000000000000 -- 100 eth

      testConfParser = do
        psender <- v ..:? "psender" ..!= defaultPsender
        fprefix <- v ..:? "prefix"  ..!= "echidna_"
        let goal fname = if (fprefix <> "revert_") `isPrefixOf` fname then ResRevert else ResTrue
            classify fname vm = maybe ResOther classifyRes vm.result == goal fname
        pure $ TestConf classify (const psender)

      campaignConfParser = CampaignConf
        <$> v ..:? "testLimit" ..!= defaultTestLimit
        <*> v ..:? "stopOnFail" ..!= False
        <*> v ..:? "seqLen" ..!= defaultSequenceLength
        <*> v ..:? "shrinkLimit" ..!= defaultShrinkLimit
        <*> (v ..:? "coverage" <&> \case Just False -> Nothing;  _ -> Just mempty)
        <*> v ..:? "seed"
        <*> v ..:? "dictFreq" ..!= 0.40
        <*> v ..:? "corpusDir" ..!= Nothing
        <*> v ..:? "coverageDir" ..!= Nothing
        <*> v ..:? "mutConsts" ..!= defaultMutationConsts
        <*> v ..:? "coverageFormats" ..!= [Txt,Html,Lcov]
        <*> v ..:? "coverageExcludes" ..!= []
        <*> v ..:? "workers"
        <*> (v ..:? "server" >>= traverse parseServerPort)
        <*> v ..:? "symExec"            ..!= False
        <*> smtSolver
        <*> v ..:? "symExecTargets"     ..!= []
        <*> v ..:? "symExecTimeout"     ..!= defaultSymExecTimeout
        <*> v ..:? "symExecNSolvers"    ..!= defaultSymExecNWorkers
        <*> v ..:? "symExecMaxIters"    ..!= defaultSymExecMaxIters
        <*> v ..:? "symExecAskSMTIters" ..!= defaultSymExecAskSMTIters
        <*> v ..:? "symExecMaxExplore"  ..!= defaultSymExecMaxExplore
        <*> v ..:? "symExecSolverMemory" ..!= defaultSymExecSolverMemory
        <*> (v ..:? "symExecSeqLen" ..!= 1 >>= \n ->
              if n > 0 then pure n else fail "symExecSeqLen must be positive")
        where
        smtSolver = v ..:? "symExecSMTSolver" >>= \case
          Just ("z3" :: String)  -> pure Z3
          Just "cvc5"            -> pure CVC5
          Just "bitwuzla"        -> pure Bitwuzla
          Just s                 -> fail $ "Unrecognized SMT solver: " <> s
          Nothing                -> pure Bitwuzla

      solConfParser = SolConf
        <$> (v ..:? "contractAddr"    ..!= defaultContractAddr >>= rejectPrecompileAddress "contractAddr")
        <*> v ..:? "deployer"        ..!= defaultDeployerAddr
        <*> v ..:? "sender"          ..!= Set.fromList [0x10000, 0x20000, defaultDeployerAddr]
        <*> v ..:? "balanceAddr"     ..!= 0xffffffff
        <*> v ..:? "balanceContract" ..!= 0
        <*> v ..:? "codeSize"        ..!= 0xffffffff
        <*> v ..:? "prefix"          ..!= "echidna_"
        <*> v ..:? "disableSlither"  ..!= False
        <*> v ..:? "cryticArgs"      ..!= []
        <*> v ..:? "solcArgs"        ..!= ""
        <*> v ..:? "solcLibs"        ..!= []
        <*> v ..:? "quiet"           ..!= False
        <*> (v ..:? "deployContracts" ..!= [] >>= rejectPrecompileDeployments "deployContracts")
        <*> (v ..:? "deployBytecodes" ..!= [] >>= rejectPrecompileDeployments "deployBytecodes")
        <*> ((<|>) <$> v ..:? "allContracts"
                   -- TODO: keep compatible with the old name for a while
                   <*> lift (v .:? "multi-abi")) ..!= False
        <*> mode
        <*> v ..:? "testDestruction" ..!= False
        <*> v ..:? "allowFFI"        ..!= False
        <*> fnFilter
        <*> v ..:? "excludeViewPure" ..!= False
        where
        mode = v ..:? "testMode" >>= \case
          Just s  -> pure $ validateTestMode s
          Nothing -> pure "property"
        fnFilter = bool Whitelist Blacklist <$> v ..:? "filterBlacklist" ..!= True
                                            <*> v ..:? "filterFunctions" ..!= []

      names :: Names
      names Sender = (" from: " ++) . show
      names _      = const ""

      formatParser = fromMaybe Interactive <$> (v ..:? "format" >>= \case
        Just ("text" :: String) -> pure . Just . NonInteractive $ Text
        Just "json"             -> pure . Just . NonInteractive $ JSON
        Just "none"             -> pure . Just . NonInteractive $ None
        Nothing -> pure Nothing
        _ -> fail "Unrecognized format type (should be text, json, or none)")

-- | Default address for the property test sender.
defaultPsender :: Addr
defaultPsender = 0x10000

-- | Validate before narrowing to Word16, since 'read' can wrap out-of-range ports.
parseServerPort :: MonadFail m => Integer -> m Word16
parseServerPort port
  | port >= 1 && port <= 65535 = pure (fromInteger port)
  | otherwise = fail "MCP server port must be between 1 and 65535"

-- | The default config used by Echidna (see the 'FromJSON' instance for values used).
defaultConfig :: EConfig
defaultConfig = either (error "Config parser got messed up :(") id $ Y.decodeEither' ""

-- | Try to parse an Echidna config file, throw an error if we can't.
parseConfig :: FilePath -> IO EConfigWithUsage
parseConfig f = BS.readFile f >>= Y.decodeThrow

-- | Validate the configuration after applying command-line overrides.
validateConfig :: EConfig -> Either String ()
validateConfig config =
  case (config.campaignConf.seed, config.uiConf.maxTime) of
    (Just _, Just _) -> Left "Cannot use seed with timeout: timeout makes runs non-deterministic. Use testLimit (--test-limit) instead."
    _ -> Right ()
