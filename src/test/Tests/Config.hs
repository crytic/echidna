module Tests.Config (configTests) where

import Control.Monad (forM_, void)
import Data.Either (isLeft, isRight)
import Data.Function ((&))
import Data.Maybe (isJust, isNothing)
import Data.Yaml qualified as Y
import Optics.Core (sans)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, assertBool, assertEqual, assertFailure)

import Echidna.Config (defaultConfig, parseConfig, validateConfig)
import Echidna.Types.Campaign (CampaignConf(..))
import Echidna.Types.Config (EConfigWithUsage(..), EConfig(..))
import Echidna.Types.Tx (TxConf(..))

configTests :: TestTree
configTests = testGroup "Configuration tests" $
  [ testCase file . void $ parseConfig file | file <- files ] ++
  [ testCase "parse \"coverage: true\"" $ do
      config <- (.econfig) <$> parseConfig "coverage/test.yaml"
      assertBool "" $ isJust config.campaignConf.knownCoverage
  , testCase "coverage enabled by default" $
      assertBool "" $ isJust defaultConfig.campaignConf.knownCoverage
  , testCase "parse corpusDir" $ do
      config <- (.econfig) <$> parseConfig "research/bran_bar.yaml"
      assertBool "" $ config.campaignConf.corpusDir == Just "corpus"
  , testCase "parse coverageDir" $ do
      config <- (.econfig) <$> parseConfig "basic/coverage-test.yaml"
      assertBool "" $ config.campaignConf.coverageDir == Just "coverage-reports"
  , testCase "corpusDir and coverageDir independent" $ do
      config <- (.econfig) <$> parseConfig "basic/coverage-test.yaml"
      assertBool "corpusDir should be set" $ config.campaignConf.corpusDir == Just "corpus-data"
      assertBool "coverageDir should be set" $ config.campaignConf.coverageDir == Just "coverage-reports"
  , testCase "coverageDir fallback to corpusDir" $ do
      config <- (.econfig) <$> parseConfig "basic/corpus-fallback-test.yaml"
      assertBool "corpusDir should be set" $ config.campaignConf.corpusDir == Just "test-corpus"
      assertBool "coverageDir should not be set" $ isNothing (config.campaignConf.coverageDir)
  , testCase "corpusDir defaults to Nothing" $
      assertBool "" $ isNothing (defaultConfig.campaignConf.corpusDir)
  , testCase "coverageDir defaults to Nothing" $
      assertBool "" $ isNothing (defaultConfig.campaignConf.coverageDir)
  , testCase "MCP server accepts both port boundaries and null" $
      forM_ [("server: 1", Just 1), ("server: 65535", Just 65535), ("server: null", Nothing)] $
        \(yaml, expected) -> case Y.decodeEither' yaml of
          Right (cfg :: EConfig) -> assertEqual (show yaml) expected cfg.campaignConf.serverPort
          Left e -> assertFailure $ show e
  , testCase "MCP server rejects invalid ports before narrowing to Word16" $
      forM_ ["server: -1", "server: 0", "server: 65536", "server: 65537"] $ \yaml ->
        assertBool (show yaml) $ isLeft (Y.decodeEither' @EConfig yaml)
  , testCase "default.yaml" $ do
      EConfigWithUsage _ bad unset <- parseConfig "basic/default.yaml"
      assertBool ("unused options: " ++ show bad) $ null bad
      let unset' = unset & sans "seed"
      assertBool ("unset options: " ++ show unset') $ null unset'
  , testCase "W256 decoding" $ do
      let maxW256  = "0xffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff"
          overW256 = "0xffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff0"
      case Y.decodeEither' ("maxGasprice: " <> maxW256) of
        Right (c :: EConfigWithUsage) | c.econfig.txConf.maxGasprice == maxBound -> pure ()
        Right _ -> assertFailure "wrong value decoded"
        Left e -> assertFailure $ "unexpected decoding error: " <> show e
      case Y.decodeEither' ("maxGasprice: " <> overW256) of
        Right (_ :: EConfigWithUsage) -> assertFailure "should not decode"
        Left _ -> pure ()
  , testCase "reject precompile deployment addresses" $ do
      let shouldReject config =
            case Y.decodeEither' config of
              Right (_ :: EConfigWithUsage) -> assertFailure "should not decode"
              Left _ -> pure ()
          shouldAccept config =
            case Y.decodeEither' config of
              Right (_ :: EConfigWithUsage) -> pure ()
              Left e -> assertFailure $ "unexpected decoding error: " <> show e
      shouldReject "contractAddr: \"0x1\""
      shouldReject "contractAddr: \"0x11\""
      shouldReject "deployContracts: [[\"0x100\", \"A\"]]"
      shouldReject "deployBytecodes: [[\"0xa\", \"00\"]]"
      shouldAccept "contractAddr: \"0x12\"\ndeployContracts: [[\"0x12\", \"A\"]]\ndeployBytecodes: [[\"0x101\", \"00\"]]"
  , testCase "verification mode configures symbolic execution" $
      case Y.decodeEither' "testMode: verification" of
        Right (config :: EConfig) -> do
          assertBool "verification mode should use no fuzz workers" $
            config.campaignConf.workers == Just 0
          assertBool "verification mode should use one transaction" $
            config.campaignConf.seqLen == 1
          assertBool "verification mode should enable symbolic execution" $
            config.campaignConf.symExec
        Left e -> assertFailure $ "unexpected decoding error: " <> show e
  , testCase "verification mode honors the symbolic transaction bound" $
      case Y.decodeEither' "testMode: verification\nsymExecSeqLen: 3\nseqLen: 100\nworkers: 4\nsymExec: false" of
        Right (config :: EConfig) -> do
          assertEqual "no fuzz workers" (Just 0) config.campaignConf.workers
          assertEqual "transaction bound" 3 config.campaignConf.seqLen
          assertEqual "symbolic execution enabled" True config.campaignConf.symExec
        Left e -> assertFailure $ "unexpected decoding error: " <> show e
  , testGroup "seed and timeout validation"
      [ testCase name $
          case Y.decodeEither' yaml of
            Left e -> assertFailure $ "unexpected decoding error: " <> show e
            Right config -> assertEqual "configuration validity" valid $ isRight (validateConfig config)
      | (name, yaml, valid) <-
          [ ("default configuration", "", True)
          , ("seed with test limit", "seed: 1\ntestLimit: 20000", True)
          , ("timeout without seed", "timeout: 4", True)
          , ("seed with null timeout", "seed: 0\ntimeout: null", True)
          , ("timeout with null seed", "seed: null\ntimeout: 4", True)
          , ("seed with timeout", "seed: 1\ntimeout: 4", False)
          , ("zero seed with timeout", "seed: 0\ntimeout: 4", False)
          , ("seed with zero timeout", "seed: 1\ntimeout: 0", False)
          , ("seed with timeout and test limit", "seed: 1\ntimeout: 4\ntestLimit: 20000", False)
          ]
      ]
  ]
  where files = ["basic/config.yaml", "basic/default.yaml", "basic/coverage-test.yaml", "basic/corpus-fallback-test.yaml"]
