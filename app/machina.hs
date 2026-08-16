{-# LANGUAGE OverloadedStrings #-}

-- | Muster-style experiment interface for the free-agent tower.
--
-- Each subcommand exercises a different wiring primitive. Configuration is
-- card-driven: design docs and protocol cards live on disk and can be swapped
-- without touching the harness.
module Main (main) where

import Circuit (close, companion, conjoint)
import Circuit.Agent (Post (..), Shard)
import Circuit.Agent.Tensor (fanInShard, fanOutShard)
import Control.Arrow (Kleisli (..), runKleisli)
import Control.Monad (forM, unless)
import Control.Monad.State (StateT, runStateT)
import Data.List (find)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Free.Agent.Host (BareConfig (..), bareHost, hermesHost, hostShard, processHost)
import Free.Agent.Host qualified as Host
import Free.Agent.Machina
  ( ExperimentConfig (..),
    findAddressed,
    formatLog,
    hermesHostFromCards,
    mkPost,
    printLog,
    printPost,
    runShardIO,
  )
import Free.Agent.Pipeline (Pipeline, mapP, pipelineShard, runPipeline)
import Free.Agent.Seat
  ( FreeSeat,
    fanInSeat,
    fanOutSeat,
    hostSeat,
    interpretSeat,
    interpretSeatA,
    pipelineSeat,
  )
import Options.Applicative
import System.Directory (doesFileExist)
import System.Environment (getEnv, getProgName)
import System.Exit (exitFailure)
import Prelude

-- ---------------------------------------------------------------------
-- CLI types
-- ---------------------------------------------------------------------

data Command
  = Pair PairOptions
  | ProcessPair ProcessPairOptions
  | FanOut FanOutOptions
  | FanOutAnimal FanOutAnimalOptions
  | Seat SeatOptions
  | Proof ProofOptions
  | ApiProof ApiProofOptions
  | CompareHosts CompareHostsOptions
  | ListExperiments
  deriving (Show, Eq)

data PairOptions = PairOptions
  { poDesign :: FilePath,
    poProtocol :: FilePath,
    poRounds :: Int,
    poOutput :: Maybe FilePath
  }
  deriving (Show, Eq)

data ProcessPairOptions = ProcessPairOptions
  { ppoAbbott :: FilePath,
    ppoCostello :: FilePath,
    ppoRounds :: Int,
    ppoOutput :: Maybe FilePath
  }
  deriving (Show, Eq)

data FanOutOptions = FanOutOptions
  { foBranches :: Int,
    foOutput :: Maybe FilePath
  }
  deriving (Show, Eq)

data FanOutAnimalOptions = FanOutAnimalOptions
  { foaBranches :: Int,
    foaProtocol :: FilePath,
    foaSameAnimal :: Maybe Text,
    foaOutput :: Maybe FilePath
  }
  deriving (Show, Eq)

data SeatOptions = SeatOptions
  { soOutput :: Maybe FilePath
  }
  deriving (Show, Eq)

data ProofOptions = ProofOptions
  { prAnimal :: Text,
    prDesign :: FilePath,
    prProtocol :: FilePath,
    prOutput :: Maybe FilePath
  }
  deriving (Show, Eq)

data ApiProofOptions = ApiProofOptions
  { aprAnimal :: Text,
    aprDesign :: FilePath,
    aprProtocol :: FilePath,
    aprBaseUrl :: Text,
    aprModel :: Text,
    aprKeyEnv :: String,
    aprOutput :: Maybe FilePath
  }
  deriving (Show, Eq)

data CompareHostsOptions = CompareHostsOptions
  { chDesign :: FilePath,
    chProtocol :: FilePath,
    chAnimal :: Text,
    chPrompt :: Maybe Text,
    chBaseUrl :: Text,
    chModel :: Text,
    chKeyEnv :: String,
    chOutput :: Maybe FilePath
  }
  deriving (Show, Eq)

-- ---------------------------------------------------------------------
-- Parsers
-- ---------------------------------------------------------------------

pairParser :: Parser Command
pairParser =
  Pair
    <$> ( PairOptions
            <$> designOpt
            <*> protocolOpt
            <*> roundsOpt
            <*> outputOpt
        )

processPairParser :: Parser Command
processPairParser =
  ProcessPair
    <$> ( ProcessPairOptions
            <$> strOption
              ( long "abbott"
                  <> metavar "PATH"
                  <> value "app/abbott-costello/abbott.pl"
                  <> showDefault
                  <> help "Abbott Perl script"
              )
            <*> strOption
              ( long "costello"
                  <> metavar "PATH"
                  <> value "app/abbott-costello/costello.pl"
                  <> showDefault
                  <> help "Costello Perl script"
              )
            <*> roundsOpt
            <*> outputOpt
        )

fanOutParser :: Parser Command
fanOutParser =
  FanOut
    <$> ( FanOutOptions
            <$> option
              auto
              ( long "branches"
                  <> metavar "N"
                  <> value 3
                  <> showDefault
                  <> help "Number of fan-out branches"
              )
            <*> outputOpt
        )

fanOutAnimalParser :: Parser Command
fanOutAnimalParser =
  FanOutAnimal
    <$> ( FanOutAnimalOptions
            <$> option
              auto
              ( long "branches"
                  <> metavar "N"
                  <> value 2
                  <> showDefault
                  <> help "Number of fan-out branches"
              )
            <*> strOption
              ( long "protocol"
                  <> short 'p'
                  <> metavar "PATH"
                  <> value "/Users/tonyday567/machina/free-agent-machina/protocols/fanout-animal.md"
                  <> showDefault
                  <> help "Protocol card for branch behavior"
              )
            <*> optional
              ( strOption
                  ( long "same-animal"
                      <> metavar "NAME"
                      <> help "Force every branch to name the same animal"
                  )
              )
            <*> outputOpt
        )

seatParser :: Parser Command
seatParser = Seat <$> (SeatOptions <$> outputOpt)

proofParser :: Parser Command
proofParser =
  Proof
    <$> ( ProofOptions
            <$> strOption
              ( long "animal"
                  <> short 'a'
                  <> metavar "NAME"
                  <> value "capybara"
                  <> showDefault
                  <> help "Secret animal to share"
              )
            <*> proofDesignOpt
            <*> proofProtocolOpt
            <*> outputOpt
        )

apiProofParser :: Parser Command
apiProofParser =
  ApiProof
    <$> ( ApiProofOptions
            <$> strOption
              ( long "animal"
                  <> short 'a'
                  <> metavar "NAME"
                  <> value "capybara"
                  <> showDefault
                  <> help "Secret animal to share"
              )
            <*> proofDesignOpt
            <*> proofProtocolOpt
            <*> strOption
              ( long "base-url"
                  <> metavar "URL"
                  <> value "https://api.deepseek.com/v1"
                  <> showDefault
                  <> help "OpenAI-compatible API base URL"
              )
            <*> strOption
              ( long "model"
                  <> metavar "NAME"
                  <> value "deepseek-v4-pro"
                  <> showDefault
                  <> help "Model name"
              )
            <*> strOption
              ( long "key-env"
                  <> metavar "NAME"
                  <> value "DEEPSEEK_API_KEY"
                  <> showDefault
                  <> help "Environment variable holding the API key"
              )
            <*> outputOpt
        )

compareHostsParser :: Parser Command
compareHostsParser =
  CompareHosts
    <$> ( CompareHostsOptions
            <$> proofDesignOpt
            <*> proofProtocolOpt
            <*> strOption
              ( long "animal"
                  <> short 'a'
                  <> metavar "NAME"
                  <> value "capybara"
                  <> showDefault
                  <> help "Secret animal to share"
              )
            <*> optional
              ( strOption
                  ( long "prompt"
                      <> short 'p'
                      <> metavar "TEXT"
                      <> help "Custom prompt body (default: proof round-1 seed)"
                  )
              )
            <*> strOption
              ( long "base-url"
                  <> metavar "URL"
                  <> value "https://api.deepseek.com/v1"
                  <> showDefault
                  <> help "OpenAI-compatible API base URL"
              )
            <*> strOption
              ( long "model"
                  <> metavar "NAME"
                  <> value "deepseek-v4-pro"
                  <> showDefault
                  <> help "Model name"
              )
            <*> strOption
              ( long "key-env"
                  <> metavar "NAME"
                  <> value "DEEPSEEK_API_KEY"
                  <> showDefault
                  <> help "Environment variable holding the API key"
              )
            <*> outputOpt
        )

proofDesignOpt :: Parser FilePath
proofDesignOpt =
  strOption
    ( long "design"
        <> short 'd'
        <> metavar "PATH"
        <> value "/Users/tonyday567/machina/free-agent-machina/protocols/proof-design.md"
        <> showDefault
        <> help "Design document to preload"
    )

designOpt :: Parser FilePath
designOpt =
  strOption
    ( long "design"
        <> short 'd'
        <> metavar "PATH"
        <> value "/Users/tonyday567/coffee/buff/design.md"
        <> showDefault
        <> help "Design document to preload"
    )

protocolOpt :: Parser FilePath
protocolOpt =
  strOption
    ( long "protocol"
        <> short 'p'
        <> metavar "PATH"
        <> value "/Users/tonyday567/coffee/buff/runner-protocol.md"
        <> showDefault
        <> help "Protocol card"
    )

proofProtocolOpt :: Parser FilePath
proofProtocolOpt =
  strOption
    ( long "protocol"
        <> short 'p'
        <> metavar "PATH"
        <> value "/Users/tonyday567/machina/free-agent-machina/protocols/proof-protocol.md"
        <> showDefault
        <> help "Protocol card"
    )

roundsOpt :: Parser Int
roundsOpt =
  option
    auto
    ( long "rounds"
        <> short 'r'
        <> metavar "N"
        <> value 3
        <> showDefault
        <> help "Maximum dialogue rounds"
    )

outputOpt :: Parser (Maybe FilePath)
outputOpt =
  optional $
    strOption
      ( long "output"
          <> short 'o'
          <> metavar "PATH"
          <> help "Write final log to file"
      )

commandParser :: Parser Command
commandParser =
  subparser
    ( command "pair" (info (pairParser <**> helper) (progDesc "Hermes pair dialogue"))
        <> command "process-pair" (info (processPairParser <**> helper) (progDesc "Abbott & Costello process-backed pair"))
        <> command "fanout" (info (fanOutParser <**> helper) (progDesc "fanOut / fanIn shard test"))
        <> command "fanout-animal" (info (fanOutAnimalParser <**> helper) (progDesc "fanOut / fanIn with Hermes animal-naming branches"))
        <> command "seat" (info (seatParser <**> helper) (progDesc "FreeSeat interpretation round-trip"))
        <> command "proof" (info (proofParser <**> helper) (progDesc "3-round information-sharing proof"))
        <> command "api-proof" (info (apiProofParser <**> helper) (progDesc "3-round proof via direct API host"))
        <> command "compare-hosts" (info (compareHostsParser <**> helper) (progDesc "Compare Hermes and direct API responses"))
        <> command "list" (info (pure ListExperiments <**> helper) (progDesc "List available experiments"))
    )

opts :: ParserInfo Command
opts =
  info
    (commandParser <**> helper)
    ( fullDesc
        <> progDesc "Experiment harness for the free-agent agent tower"
        <> header "free-agent-machina — card-driven agent wiring experiments"
    )

-- ---------------------------------------------------------------------
-- Helpers
-- ---------------------------------------------------------------------

haltMark :: Text -> Bool
haltMark = T.isInfixOf "🟢"

ensureFile :: FilePath -> IO ()
ensureFile path = do
  exists <- doesFileExist path
  unless exists $ do
    putStrLn $ "file not found: " <> path
    exitFailure

maybeWriteOutput :: Maybe FilePath -> [Post Text] -> IO ()
maybeWriteOutput Nothing _ = pure ()
maybeWriteOutput (Just path) log_ = do
  TIO.writeFile path (formatLog log_)
  putStrLn $ "\nwrote log to " <> path

-- ---------------------------------------------------------------------
-- Experiments
-- ---------------------------------------------------------------------

runPair :: PairOptions -> IO ()
runPair opts_ = do
  let cfg =
        ExperimentConfig
          { cfgDesignPath = poDesign opts_,
            cfgProtocolPath = poProtocol opts_,
            cfgRounds = poRounds opts_,
            cfgOutputPath = poOutput opts_
          }
  ensureFile (cfgDesignPath cfg)
  ensureFile (cfgProtocolPath cfg)

  putStrLn "Hermes pair dialogue"
  putStrLn $ "  design: " <> cfgDesignPath cfg
  putStrLn $ "  protocol: " <> cfgProtocolPath cfg

  alphaHost <- hermesHostFromCards "alpha" (cfgDesignPath cfg) (cfgProtocolPath cfg)
  betaHost <- hermesHostFromCards "beta" (cfgDesignPath cfg) (cfgProtocolPath cfg)
  let alpha = hostShard alphaHost
      beta = hostShard betaHost

  let seed =
        mkPost
          "human"
          ["alpha"]
          "Round 1: read the design document, write an elab deck. Round 2: beta gives amendments. Round 3: apply amendments, deliver the final edit."
  putStrLn "\nseed:"
  printPost seed
  putStrLn ""

  finalLog <- runPairDialogue alpha beta [seed] (cfgRounds cfg)

  putStrLn "\n--- final log (newest first) ---"
  printLog finalLog
  maybeWriteOutput (cfgOutputPath cfg) finalLog

runPairDialogue ::
  Shard (StateT [Post Text] IO) [Post Text] [Post Text] ->
  Shard (StateT [Post Text] IO) [Post Text] [Post Text] ->
  [Post Text] ->
  Int ->
  IO [Post Text]
runPairDialogue _ _ log0 0 = pure log0
runPairDialogue alpha beta log0 rounds = go log0 0
  where
    go log_ n
      | n >= rounds = pure log_
      | otherwise = do
          let (who, other, target, agent) =
                if even n
                  then ("alpha" :: Text, "beta", ["alpha"], alpha)
                  else ("beta", "alpha", ["beta"], beta)
          case findAddressed target log_ of
            Nothing -> do
              putStrLn $ "No post addressed to " <> T.unpack who <> "; quiescence."
              pure log_
            Just p -> do
              let bodyText =
                    if n == 0
                      then "Start by writing a tight elab summary deck of the design document. Address your reply to the other agent."
                      else formatLog log_ <> "\nReply to the last message with register/semantic feedback."
                  prompt = [p {body = bodyText}]
              outs <- runShardIO agent prompt
              let outs' = map (\o -> o {to = [other]}) outs
              if null outs'
                then do
                  putStrLn $ T.unpack who <> " was silent; halting."
                  pure log_
                else do
                  mapM_ printPost outs'
                  let log' = outs' ++ log_
                  if any haltMark (map body outs')
                    then do
                      putStrLn "Halt mark detected; quiescence."
                      pure log'
                    else go log' (n + 1)

runProcessPair :: ProcessPairOptions -> IO ()
runProcessPair opts_ = do
  ensureFile (ppoAbbott opts_)
  ensureFile (ppoCostello opts_)

  putStrLn "Abbott & Costello process-agent wiring demo"
  putStrLn $ "  abbott script: " <> ppoAbbott opts_
  putStrLn $ "  costello script: " <> ppoCostello opts_

  let abbott = processShard "abbott" (ppoAbbott opts_) []
      costello = processShard "costello" (ppoCostello opts_) []

  let seed = mkPost "costello" ["abbott"] "Who's on first?"
  putStrLn "\nseed:"
  printPost seed
  putStrLn ""

  finalLog <- runProcessDialogue abbott costello [seed] (ppoRounds opts_)

  putStrLn "\n--- final log (newest first) ---"
  printLog finalLog
  maybeWriteOutput (ppoOutput opts_) finalLog
  where
    processShard who script args =
      let h = (processHost who "perl" (script : args)) {Host.hostBodyMode = Host.BodyWhole}
       in hostShard h

runProcessDialogue ::
  Shard (StateT [Post Text] IO) [Post Text] [Post Text] ->
  Shard (StateT [Post Text] IO) [Post Text] [Post Text] ->
  [Post Text] ->
  Int ->
  IO [Post Text]
runProcessDialogue _ _ log0 0 = pure log0
runProcessDialogue abbott costello log0 rounds = go log0 0
  where
    go log_ n
      | n >= rounds = pure log_
      | otherwise = do
          let target = if even n then "abbott" else "costello"
              agent = if even n then abbott else costello
          case find (\p -> target `elem` to p) log_ of
            Nothing -> do
              putStrLn $ "No post addressed to " <> T.unpack target <> "; quiescence."
              pure log_
            Just p -> do
              outs <- runShardIO agent [p]
              if null outs
                then do
                  putStrLn $ T.unpack target <> " was silent; halting."
                  pure log_
                else do
                  mapM_ printPost outs
                  go (outs ++ log_) (n + 1)

runFanOut :: FanOutOptions -> IO ()
runFanOut opts_ = do
  putStrLn $ "fanOut / fanIn test with " <> show (foBranches opts_) <> " branches"

  let echoShard :: Text -> Shard (StateT [Post Text] IO) [Post Text] [Post Text]
      echoShard name = hostShard (Host.Host name Host.BodyWhole (\bodies -> pure [name <> ": " <> T.unwords bodies]))

      branches = map (echoShard . ("branch" <>) . T.pack . show) [1 .. foBranches opts_]
      summary = concat
      sh = fanInShard summary branches

  let seed = mkPost "human" ["fanin"] "hello"
  outs <- runShardIO sh [seed]

  putStrLn "\n--- fanIn outputs ---"
  printLog outs
  maybeWriteOutput (foOutput opts_) outs

runFanOutAnimal :: FanOutAnimalOptions -> IO ()
runFanOutAnimal opts_ = do
  let n = foaBranches opts_
      protocolPath = foaProtocol opts_
  ensureFile protocolPath
  protocolDoc <- TIO.readFile protocolPath

  putStrLn $ "fanOut / fanIn animal test with " <> show n <> " Hermes branches"
  putStrLn $ "  protocol: " <> protocolPath

  branches <- forM [1 .. n] $ \i -> do
    let who = "branch" <> T.pack (show i)
        systemPrompt =
          T.unlines
            [ "You are " <> who <> ".",
              "",
              protocolDoc
            ]
        host = hermesHost who systemPrompt Nothing Nothing True (T.unpack who <> ".sid") Nothing
    pure (hostShard host)

  let seedBody = maybe "Name one animal." ("Name the animal: " <>) (foaSameAnimal opts_)
      seed = mkPost "human" ["fanin"] seedBody

  let summary branchPosts =
        let names = map (T.strip . T.unwords . map body) branchPosts
            present = filter (not . T.null) names
            joined = T.intercalate ", " present
         in [mkPost "fanin" ["human"] joined]
      sh = fanInShard summary branches

  putStrLn "\nseed:"
  printPost seed
  putStrLn ""

  outs <- runShardIO sh [seed]

  putStrLn "\n--- fanIn outputs ---"
  printLog outs
  maybeWriteOutput (foaOutput opts_) outs

runSeat :: SeatOptions -> IO ()
runSeat opts_ = do
  putStrLn "FreeSeat interpretation round-trip"

  let pureSeat :: FreeSeat
      pureSeat =
        fanInSeat
          concat
          [ pipelineSeat identityPipeline,
            pipelineSeat identityPipeline
          ]

      identityPipeline :: Pipeline (Post Text) (Post Text)
      identityPipeline = mapP (\x -> x)

      shard = interpretSeat pureSeat
      behaviour = interpretSeatA pureSeat

  let seed = [mkPost "human" ["seat"] "test"]
  shardOuts <- runShardIO shard seed
  let pureOuts = behaviour seed

  putStrLn "\n--- shard interpretation ---"
  printLog shardOuts
  putStrLn "\n--- pure behaviour ---"
  printLog pureOuts

  maybeWriteOutput (soOutput opts_) shardOuts

runProof :: ProofOptions -> IO ()
runProof opts_ = do
  let animal = prAnimal opts_
      design = prDesign opts_
      protocol = prProtocol opts_
  ensureFile design
  ensureFile protocol

  putStrLn "3-round information-sharing proof"
  putStrLn $ "  animal: " <> T.unpack animal
  putStrLn $ "  design: " <> design
  putStrLn $ "  protocol: " <> protocol

  alphaHost <- hermesHostFromCards "alpha" design protocol
  betaHost <- hermesHostFromCards "beta" design protocol
  let alpha = hostShard alphaHost
      beta = hostShard betaHost

  let seedBody =
        "Round 1 instruction: the secret animal is '" <> animal <> "'. "
          <> "You must include the word '" <> animal <> "' in your reply. "
          <> "Start your reply with 🟡 motion."
      seed = mkPost "human" ["alpha"] seedBody
  putStrLn "\nseed:"
  printPost seed
  putStrLn ""

  finalLog <- runProofDialogue alpha beta animal [seed]

  putStrLn "\n--- final log (newest first) ---"
  printLog finalLog

  let passed = any (T.isInfixOf animal . body) finalLog && any haltMark (map body finalLog)
  putStrLn $ if passed then "\n🟢 proof passed" else "\n🔴 proof failed"
  maybeWriteOutput (prOutput opts_) finalLog

runApiProof :: ApiProofOptions -> IO ()
runApiProof opts_ = do
  let animal = aprAnimal opts_
      design = aprDesign opts_
      protocol = aprProtocol opts_
  ensureFile design
  ensureFile protocol
  key <- getEnv (aprKeyEnv opts_)

  putStrLn "3-round information-sharing proof (direct API host)"
  putStrLn $ "  animal: " <> T.unpack animal
  putStrLn $ "  design: " <> design
  putStrLn $ "  protocol: " <> protocol
  putStrLn $ "  base-url: " <> T.unpack (aprBaseUrl opts_)
  putStrLn $ "  model: " <> T.unpack (aprModel opts_)

  designDoc <- TIO.readFile design
  protocolDoc <- TIO.readFile protocol

  let mkAgentHost who =
        bareHost
          ( BareConfig
              { agentName = who,
                baseUrl = aprBaseUrl opts_,
                model = aprModel opts_,
                key = T.pack key
              }
          )
          ( T.unlines
              [ "You are " <> who <> ".",
                "",
                "Read the following design document and keep it in mind:",
                "",
                designDoc,
                "",
                "Protocol you must follow:",
                "",
                protocolDoc
              ]
          )

  let alpha = hostShard (mkAgentHost "alpha")
      beta = hostShard (mkAgentHost "beta")

  let seedBody =
        "Round 1 instruction: the secret animal is '" <> animal <> "'. "
          <> "You must include the word '" <> animal <> "' in your reply. "
          <> "Start your reply with 🟡 motion."
      seed = mkPost "human" ["alpha"] seedBody
  putStrLn "\nseed:"
  printPost seed
  putStrLn ""

  finalLog <- runProofDialogue alpha beta animal [seed]

  putStrLn "\n--- final log (newest first) ---"
  printLog finalLog

  let passed = any (T.isInfixOf animal . body) finalLog && any haltMark (map body finalLog)
  putStrLn $ if passed then "\n🟢 proof passed" else "\n🔴 proof failed"
  maybeWriteOutput (aprOutput opts_) finalLog

runCompareHosts :: CompareHostsOptions -> IO ()
runCompareHosts opts_ = do
  let design = chDesign opts_
      protocol = chProtocol opts_
      animal = chAnimal opts_
  ensureFile design
  ensureFile protocol
  key <- getEnv (chKeyEnv opts_)

  putStrLn "Comparing Hermes host vs direct API host"
  putStrLn $ "  animal: " <> T.unpack animal
  putStrLn $ "  design: " <> design
  putStrLn $ "  protocol: " <> protocol

  hermesAlphaHost <- hermesHostFromCards "alpha" design protocol
  let hermesAlpha = hostShard hermesAlphaHost

  designDoc <- TIO.readFile design
  protocolDoc <- TIO.readFile protocol
  let apiAlpha =
        hostShard $
          bareHost
            ( BareConfig
                { agentName = "alpha",
                  baseUrl = chBaseUrl opts_,
                  model = chModel opts_,
                  key = T.pack key
                }
            )
            ( T.unlines
                [ "You are alpha.",
                  "",
                  "Read the following design document and keep it in mind:",
                  "",
                  designDoc,
                  "",
                  "Protocol you must follow:",
                  "",
                  protocolDoc
                ]
            )

  let seedBody =
        case chPrompt opts_ of
          Just p -> p
          Nothing ->
            "Round 1 instruction: the secret animal is '" <> animal <> "'. "
              <> "You must include the word '" <> animal <> "' in your reply. "
              <> "Start your reply with 🟡 motion."
      seed = mkPost "human" ["alpha"] seedBody

  putStrLn "\nseed:"
  printPost seed
  putStrLn ""

  putStrLn "--- Hermes response ---"
  hermesOuts <- runShardIO hermesAlpha [seed]
  printLog hermesOuts

  putStrLn "\n--- API response ---"
  apiOuts <- runShardIO apiAlpha [seed]
  printLog apiOuts

  let hermesText = T.unwords (map body hermesOuts)
      apiText = T.unwords (map body apiOuts)
      hermesOk = animal `T.isInfixOf` hermesText
      apiOk = animal `T.isInfixOf` apiText
  putStrLn "\n--- comparison ---"
  putStrLn $ "Hermes contains animal: " <> show hermesOk
  putStrLn $ "API contains animal:    " <> show apiOk

  maybeWriteOutput (chOutput opts_) (hermesOuts ++ apiOuts)

runProofDialogue ::
  Shard (StateT [Post Text] IO) [Post Text] [Post Text] ->
  Shard (StateT [Post Text] IO) [Post Text] [Post Text] ->
  Text ->
  [Post Text] ->
  IO [Post Text]
runProofDialogue alpha beta animal log0 = go log0 (0 :: Int)
  where
    go log_ (n :: Int)
      | n >= 3 = pure log_
      | n == 0 = do
          let promptBody =
                "Round 1 instruction: the secret animal is '" <> animal <> "'. "
                  <> "You must include the word '" <> animal <> "' in your reply. "
                  <> "Start your reply with 🟡 motion."
              prompt = [mkPost "human" ["alpha"] promptBody]
          outs <- runShardIO alpha prompt
          let outs' = map (\o -> o {to = ["beta"]}) outs
          mapM_ printPost outs'
          go (outs' ++ log_) (n + 1)
      | n == 1 = do
          case findAddressed ["beta"] log_ of
            Nothing -> do
              putStrLn "No post addressed to beta; quiescence."
              pure log_
            Just p -> do
              let bodyText =
                    body p
                      <> "\n\nRound 2 instruction: you are beta. The secret animal is '"
                      <> animal
                      <> "'. Reply with a register mark (✓ or ↩) and the word '"
                      <> animal
                      <> "'."
                  prompt = [p {body = bodyText}]
              outs <- runShardIO beta prompt
              let outs' = map (\o -> o {to = ["alpha"]}) outs
              mapM_ printPost outs'
              go (outs' ++ log_) (n + 1)
      | otherwise = do
          case findAddressed ["alpha"] log_ of
            Nothing -> do
              putStrLn "No post addressed to alpha; quiescence."
              pure log_
            Just p -> do
              let bodyText =
                    body p
                      <> "\n\nRound 3 instruction: you are alpha. The secret animal is '"
                      <> animal
                      <> "'. Start your reply with 🟢 and include the word '"
                      <> animal
                      <> "'."
                  prompt = [p {body = bodyText}]
              outs <- runShardIO alpha prompt
              let outs' = map (\o -> o {to = ["human"]}) outs
              mapM_ printPost outs'
              go (outs' ++ log_) (n + 1)

runList :: IO ()
runList = do
  name <- getProgName
  putStrLn $ name <> " experiments:"
  putStrLn "  pair          Hermes pair dialogue"
  putStrLn "  process-pair  Abbott & Costello process-backed pair"
  putStrLn "  fanout        fanOut / fanIn shard test"
  putStrLn "  fanout-animal fanOut / fanIn with Hermes animal-naming branches"
  putStrLn "  seat          FreeSeat interpretation round-trip"
  putStrLn "  proof         3-round information-sharing proof (Hermes)"
  putStrLn "  api-proof     3-round information-sharing proof (direct API host)"
  putStrLn "  compare-hosts Compare Hermes and direct API responses"
  putStrLn "  list          List available experiments"

-- ---------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------

main :: IO ()
main = do
  cmd <- execParser opts
  case cmd of
    Pair o -> runPair o
    ProcessPair o -> runProcessPair o
    FanOut o -> runFanOut o
    FanOutAnimal o -> runFanOutAnimal o
    Seat o -> runSeat o
    Proof o -> runProof o
    ApiProof o -> runApiProof o
    CompareHosts o -> runCompareHosts o
    ListExperiments -> runList
