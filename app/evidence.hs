{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Native-artifact replay and opt-in backend capture. Replay is provider-free.
module Main (main) where

import Circuit.Category (K (..))
import Circuit.Channel (Step (..))
import Circuit.Parser.Json (decodeJson, encodeJson)
import Circuit.Post (OPost (..), Post (..), closePost)
import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, bracket, displayException, finally, try)
import Control.Monad (forM_, unless)
import Data.Foldable (traverse_)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Data.Text.IO qualified as TIO
import Data.Time (UTCTime, diffUTCTime, getCurrentTime)
import Free.Agent.Machina.Evidence
import FreeAgent.Backend
import FreeAgent.Backend.Acp (AcpConfig (..), defaultAcpConfig)
import FreeAgent.Backend.Gateway (GatewayConfig (..), defaultGatewayConfig)
import FreeAgent.Bus (BusPost, Stamper, encodePost)
import FreeAgent.Bus.Log (commitPost, commitPosts, loadLog)
import FreeAgent.Bus.State (loadBusState, readCursorMaybe)
import FreeAgent.Cli.Config (BackendTag (..), defaultBackendTag)
import FreeAgent.Protocol.Conversion (attemptStarted, convertEvent, derivedReplies, hermesPrompt, kimiPrompt, renderMail)
import Numeric.Natural (Natural)
import Options.Applicative
import System.Directory (createDirectoryIfMissing)
import System.Environment (lookupEnv)
import System.Exit (exitFailure)
import System.FilePath (makeRelative, (</>))
import System.IO (IOMode (WriteMode), withFile)
import System.Process (ProcessHandle, StdStream (UseHandle), createProcess, interruptProcessGroupOf, proc, terminateProcess, waitForProcess)
import System.Process qualified as Process
import System.Timeout (timeout)

data BackendChoice = Default | BareCli | Hermes | Kimi | Dsh | Command | Llm | Gateway | Acp | DshAcp
  deriving (Show, Eq)

data Options = Options
  { optRoot :: FilePath,
    optHome :: FilePath,
    optChoice :: BackendChoice,
    optDshPatch :: Maybe FilePath,
    optDshModelPatch :: Maybe FilePath,
    optDshHome :: Maybe FilePath,
    optGatewayBaseUrl :: Maybe String,
    optFreeAgent :: FilePath,
    optLive :: Bool,
    optGatewayEvidence :: [FilePath],
    optHermesEvidence :: Maybe FilePath,
    optHermesSession :: Maybe Text,
    optKimiEvidence :: Maybe FilePath,
    optAcpEvidence :: [FilePath],
    optDshSession :: Maybe FilePath,
    optDshBusLog :: Maybe FilePath,
    optDirectEvidence :: Maybe FilePath,
    optDirectProbe :: Maybe String
  }

main :: IO ()
main = do
  options <- execParser (info (optionsParser <**> helper) (fullDesc <> progDesc "Replay native artifacts or capture one bounded backend exercise"))
  case optDirectProbe options of
    Just url -> withCapture options (runDirectProbe options url)
    Nothing
      | replaySelected options -> runReplay options
      | not (optLive options) -> putStrLn "No provider contacted. Select replay inputs, a loopback --direct-probe, or explicitly supply --live." >> exitFailure
      | otherwise -> withCapture options (runExercise options)

withCapture :: Options -> IO () -> IO ()
withCapture options operation = do
  let root = optRoot options
  createDirectoryIfMissing True root
  result <- try @SomeException operation
  case result of
    Left err -> do
      TIO.writeFile (root </> "error.txt") (T.pack (displayException err))
      putStrLn ("Evidence operation failed; artifacts retained at " <> root)
      exitFailure
    Right () -> putStrLn ("Evidence retained at " <> root)

optionsParser :: Parser Options
optionsParser =
  Options
    <$> strOption (long "root" <> metavar "DIR" <> value "evidence-capture" <> help "new backend-specific capture directory")
    <*> strOption (long "home" <> metavar "DIR" <> value "." <> help "disposable coffee home and ACP working directory")
    <*> option choiceReader (long "backend" <> metavar "NAME" <> value Command <> help "default|default-cli|hermes|kimi|dsh|command|llm|gateway|acp|dsh-acp")
    <*> optional (strOption (long "dsh-patch" <> metavar "FILE"))
    <*> optional (strOption (long "dsh-model-patch" <> metavar "FILE"))
    <*> optional (strOption (long "dsh-home" <> metavar "DIR"))
    <*> optional (strOption (long "gateway-base-url" <> metavar "URL" <> help "Hermes Gateway base URL (default: http://127.0.0.1:8642/p/pit)"))
    <*> strOption (long "free-agent" <> metavar "PATH" <> value "free-agent" <> help "free-agent executable for the bare CLI witness")
    <*> switch (long "live" <> help "authorise this bounded provider/process exercise")
    <*> many (strOption (long "gateway" <> metavar "FILE" <> help "replay canonical Gateway SSE event lines; repeatable"))
    <*> optional (strOption (long "hermes-db" <> metavar "DB" <> help "read Hermes state.db through sqlite3 immutable mode"))
    <*> optional (T.pack <$> strOption (long "hermes-session" <> metavar "ID" <> help "restrict Hermes database reading to one session"))
    <*> optional (strOption (long "kimi" <> metavar "FILE" <> help "replay Kimi wire.jsonl"))
    <*> many (strOption (long "acp" <> metavar "FILE" <> help "replay nested ACP JSON-RPC transcript; repeatable"))
    <*> optional (strOption (long "dsh-session" <> metavar "FILE" <> help "replay a DSH native session log (v4 JSONL, optionally zstd-compressed)"))
    <*> optional (strOption (long "dsh-bus-log" <> metavar "FILE" <> help "replay a bus log.jsonl alongside DSH native/ACP evidence"))
    <*> optional (strOption (long "direct-response" <> metavar "FILE" <> help "replay an OpenAI-compatible JSON response"))
    <*> optional (strOption (long "direct-probe" <> metavar "URL" <> help "send one direct request to an explicit loopback base URL"))

replaySelected :: Options -> Bool
replaySelected options =
  not (null (optGatewayEvidence options))
    || isJust (optHermesEvidence options)
    || isJust (optKimiEvidence options)
    || not (null (optAcpEvidence options))
    || isJust (optDshSession options)
    || isJust (optDirectEvidence options)

runReplay :: Options -> IO ()
runReplay options = do
  gateway <- mapM (replayOne readGatewaySse gatewayReport) (optGatewayEvidence options)
  database <- traverse (replayOne (`readHermesDb` optHermesSession options) hermesReport) (optHermesEvidence options)
  traverse_ (replayOne readKimiWire kimiReport) (optKimiEvidence options)
  acpFrames <- mapM (replayOne readAcpFrames acpReport) (optAcpEvidence options)
  dsh <- traverse (replayOne readDshSessionLog dshReport) (optDshSession options)
  busPosts <- traverse (replayOne readDshBusPosts (\posts -> "bus log\nposts = " <> T.pack (show (length posts)))) (optDshBusLog options)
  traverse_ (replayOne readDirectResponse directReport) (optDirectEvidence options)
  case (dsh, busPosts) of
    (Just session, Just posts) -> TIO.putStrLn (dshCrossReport (dshCrossReference session (concat acpFrames) posts))
    _ -> pure ()
  case (concat gateway, database) of
    (events, Just db) | not (null events) -> do
      stream <- orExit (concat <$> traverse gatewayMessages events)
      let native = filter ((`elem` ["assistant", "tool"]) . messageRole) (hermesMessages db)
      TIO.putStrLn (hermesComparisonReport (compareHermesMessages stream native))
    _ -> pure ()

replayOne :: (FilePath -> IO (Either Text a)) -> (a -> Text) -> FilePath -> IO a
replayOne reader report path = do
  decoded <- reader path >>= orExit
  TIO.putStrLn ("artifact = " <> T.pack path)
  TIO.putStrLn (report decoded)
  pure decoded

orExit :: Either Text a -> IO a
orExit = either (\why -> TIO.putStrLn why >> exitFailure) pure

choiceReader :: ReadM BackendChoice
choiceReader = eitherReader $ \case
  "default" -> Right Default
  "default-cli" -> Right BareCli
  "hermes" -> Right Hermes
  "kimi" -> Right Kimi
  "dsh" -> Right Dsh
  "command" -> Right Command
  "llm" -> Right Llm
  "gateway" -> Right Gateway
  "acp" -> Right Acp
  "dsh-acp" -> Right DshAcp
  other -> Left ("unknown backend: " <> other)

promptOne, promptTwo :: Text
promptOne = "read and follow readme.md and give me a fitcheck."
promptTwo = "surface any discrepancies, paradox, contradictions and surprises in the readings so far. provide this in elab deck format."

runExercise :: Options -> IO ()
runExercise options
  | optChoice options == BareCli = runBareCli options
  | otherwise = runBackendExercise options

runBackendExercise :: Options -> IO ()
runBackendExercise options = do
  let root = optRoot options
      choice = optChoice options
      agentName = choiceMailbox choice
  prepared <- prepareBackend options agentName
  case prepared of
    Left why -> TIO.writeFile (root </> "blocked.txt") why
    Right backend -> bracket (openBackend backend) closeSession $ \session -> do
      TIO.writeFile (root </> "capabilities.txt") (T.pack (show (sessionCapabilities session)) <> "\n")
      TIO.writeFile (root </> "manifest.txt") $
        T.unlines
          [ "backend = " <> choiceName choice,
            "agent = " <> agentName,
            "home = " <> T.pack (optHome options),
            "prompt-one = " <> promptOne,
            "prompt-two = " <> promptTwo,
            "agency = " <> if choice == Command then "unsupported: echo has no file-tool loop" else "native harness only; no tool claims inferred"
          ]
      forM_ (optGatewayBaseUrl options) $ \url ->
        TIO.appendFile (root </> "manifest.txt") ("gateway-base-url = " <> T.pack url <> "\n")
      committed <- loadLog root
      (next, first) <- runPrompt session root committed agentName 1 Nothing promptOne
      if first
        then voidSecond session root next agentName
        else TIO.writeFile (root </> "prompt-2-skipped.txt") "first turn did not complete; no retry and no second provider call\n"
  where
    voidSecond session root committed agentName = do
      _ <- runPrompt session root committed agentName 2 (Just 0) promptTwo
      pure ()

runBareCli :: Options -> IO ()
runBareCli options = do
  let root = optRoot options
      mailbox = choiceMailbox BareCli
  withFile (root </> "seat-stdout.log") WriteMode $ \stdoutHandle ->
    withFile (root </> "seat-stderr.log") WriteMode $ \stderrHandle -> do
      let recipe =
            ( proc
                (optFreeAgent options)
                ["--root", root, "--name", T.unpack mailbox]
            )
              { Process.cwd = Just (optHome options),
                Process.std_out = UseHandle stdoutHandle,
                Process.std_err = UseHandle stderrHandle,
                Process.create_group = True
              }
      (_, _, _, handle) <- createProcess recipe
      flip finally (stopSeat root handle) $ do
        TIO.writeFile (root </> "manifest.txt") $
          T.unlines
            [ "backend = bare free-agent executable",
              "default tag = " <> T.pack (show defaultBackendTag),
              "executable = " <> T.pack (optFreeAgent options),
              "agent = " <> mailbox,
              "home = " <> T.pack (optHome options),
              "prompt-one = " <> promptOne,
              "prompt-two = " <> promptTwo
            ]
        threadDelay 1_000_000
        committed <- loadLog root
        (next, (_, first)) <- runK (step (commitPost root)) (committed, OPost ["runner"] [mailbox] [] promptOne)
        TIO.writeFile (root </> "prompt-1.txt") (hermesPrompt mailbox [first])
        awaitSettlement root mailbox 1
        (_, (_, second)) <- runK (step (commitPost root)) (next, OPost ["runner"] [mailbox] [node first] promptTwo)
        TIO.writeFile (root </> "prompt-2.txt") (hermesPrompt mailbox [second])
        awaitSettlement root mailbox 3

stopSeat :: FilePath -> ProcessHandle -> IO ()
stopSeat root handle = do
  interruptProcessGroupOf handle
  exited <- timeout 10_000_000 (waitForProcess handle)
  code <- case exited of
    Just code -> pure code
    Nothing -> terminateProcess handle >> waitForProcess handle
  TIO.writeFile (root </> "process-exit.txt") (T.pack (show code) <> "\n")

awaitSettlement :: FilePath -> Text -> Natural -> IO ()
awaitSettlement root mailbox expected = do
  settled <- timeout 600_000_000 loop
  case settled of
    Nothing -> do
      TIO.writeFile (root </> "timeout.txt") ("600 seconds waiting for cursor " <> T.pack (show expected) <> "\n")
      ioError (userError "bare CLI turn deadline")
    Just () -> pure ()
  where
    loop = do
      loaded <- loadBusState root
      case loaded of
        Right state | readCursorMaybe state mailbox >= Just expected -> pure ()
        _ -> threadDelay 200_000 >> loop

prepareBackend :: Options -> Text -> IO (Either Text Backend)
prepareBackend options agentName = case optChoice options of
  BareCli -> pure (Left "default-cli uses the executable witness, not a direct Backend session\n")
  Default
    | defaultBackendTag == HermesTag -> pure (Right hermes)
    | otherwise -> pure (Left "bare default no longer selects Hermes; capture stopped before substitution\n")
  Hermes -> pure (Right hermes)
  Kimi -> pure (Right (kimiBackend Nothing Nothing sessionFile))
  Dsh -> withPatch $ \patch -> dshBackend Nothing patch (optDshModelPatch options) sessionFile
  Command -> pure (Right (commandBackend "/bin/echo" []))
  Llm -> do
    key <- lookupEnv "DEEPSEEK_API_KEY"
    pure $ case key of
      Nothing -> Left "DEEPSEEK_API_KEY is unset; direct HTTP was not attempted\n"
      Just secret -> Right (directHttpBackend (defaultBareConfig {agentName = agentName, key = T.pack secret}) "")
  Gateway -> do
    key <- lookupEnv "API_SERVER_KEY"
    pure $ case key of
      Nothing -> Left "API_SERVER_KEY is unset; Gateway was not attempted\n"
      Just _ ->
        let config =
              defaultGatewayConfig
                { gwBaseUrl = maybe (gwBaseUrl defaultGatewayConfig) T.pack (optGatewayBaseUrl options),
                  gwCwd = optHome options
                }
         in Right (gatewayBackend config (nameFrame agentName))
  Acp ->
    pure $
      Right
        ( acpBackend
            defaultAcpConfig
              { acpWorkDir = optHome options,
                acpTranscript = Just (optRoot options </> "acp-transcript.jsonl")
              }
            600_000_000
            (nameFrame agentName)
        )
  DshAcp -> case (optDshPatch options, optDshHome options) of
    (Just patch, Just dshHome) ->
      pure $
        Right
          ( dshAcpBackend
              (Just (nameFrame agentName))
              patch
              (optDshModelPatch options)
              (optHome options)
              dshHome
              sessionFile
          )
    _ -> pure (Left "dsh-acp requires --dsh-patch and --dsh-home; no substitute was selected\n")
  where
    sessionFile = optRoot options </> "session.sid"
    hermes = hermesBackend Nothing Nothing Nothing False sessionFile
    withPatch constructor = case optDshPatch options of
      Nothing -> pure (Left "dsh requires --dsh-patch; no substitute was selected\n")
      Just patch -> pure (Right (constructor patch))

nameFrame :: Text -> Text
nameFrame agentName = "Your name on the free-agent bus is " <> agentName <> ".\n\n"

choiceMailbox :: BackendChoice -> Text
choiceMailbox = \case
  Default -> "quartz"
  BareCli -> "quartz"
  Hermes -> "topaz"
  Kimi -> "cinder"
  Dsh -> "jasper"
  Command -> "pebble"
  Llm -> "onyx"
  Gateway -> "saffron"
  Acp -> "willow"
  DshAcp -> "sumac"

choiceName :: BackendChoice -> Text
choiceName = \case
  Default -> "default"
  BareCli -> "default-cli"
  Hermes -> "hermes"
  Kimi -> "kimi"
  Dsh -> "dsh"
  Command -> "command"
  Llm -> "llm"
  Gateway -> "gateway"
  Acp -> "acp"
  DshAcp -> "dsh-acp"

runPrompt :: Session -> FilePath -> Stamper UTCTime -> Text -> Int -> Maybe Natural -> Text -> IO (Stamper UTCTime, Bool)
runPrompt session root committed agentName number parent content = do
  let directory = root </> ("prompt-" <> show number)
  createDirectoryIfMissing True directory
  (next, (_, input)) <- runK (step (commitPost root)) (committed, OPost ["runner"] [agentName] (maybe [] pure parent) content)
  TIO.writeFile (directory </> "input.json") (decodeUtf8 (encodeJson (encodePost input)) <> "\n")
  let rendered = case backendKind (sessionCapabilities session) of
        HermesBackend -> hermesPrompt agentName [input]
        KimiBackend -> kimiPrompt [input]
        _ -> renderMail [input]
  TIO.writeFile (directory </> "prompt.txt") rendered
  TIO.writeFile (directory </> "events.jsonl") ""
  started <- getCurrentTime
  accepted <- case sessionStartupFailure session of
    Just _ -> pure (Right ())
    Nothing -> sendSession session (BackendRequest rendered AutomaticSession)
  case accepted of
    Left err -> do
      TIO.writeFile (directory </> "send-error.txt") (T.pack (show err) <> "\n")
      pure (next, False)
    Right () -> do
      (startedLog, _) <- runK (step (commitPost root)) (next, attemptStarted agentName [node input])
      settled <- timeout 600_000_000 (drain session root startedLog agentName input directory)
      finished <- getCurrentTime
      TIO.writeFile (directory </> "elapsed.txt") (T.pack (show (realToFrac (diffUTCTime finished started) :: Double)) <> " seconds\n")
      case settled of
        Nothing -> do
          TIO.writeFile (directory </> "timeout.txt") "600 second turn deadline\n"
          _ <- cancelSession session
          pure (startedLog, False)
        Just (final, outcome) -> do
          artifacts <- writeOutcomeArtifacts root (makeRelative root directory) outcome
          let metadata = transcriptRecord (fromIntegral (node input)) started finished (Just 1) outcome artifacts
          TIO.writeFile (directory </> "outcome.txt") (encodeTranscriptLine metadata <> "\n")
          pure (final, case outcome of Completed _ -> True; _ -> False)

drain :: Session -> FilePath -> Stamper UTCTime -> Text -> BusPost -> FilePath -> IO (Stamper UTCTime, BackendOutcome)
drain session root committed agentName input directory = go committed (0 :: Natural) []
  where
    go current index native = do
      event <- nextEvent session
      let open = convertEvent agentName [node input] event
      forM_ (zip [index ..] open) $ \(eventId, eventPost) ->
        TIO.appendFile (directory </> "events.jsonl") (decodeUtf8 (encodeJson (encodePost (closePost eventId eventPost))) <> "\n")
      (next, ()) <- runK (step (commitPosts root)) (current, open)
      case event of
        Output output -> do
          let channel = outputChannel output
          TIO.writeFile (directory </> ("output-" <> show index <> "-" <> show channel <> ".txt")) (outputText output)
          go next (index + 1) (native <> open)
        Settled outcome -> do
          let events = native <> open
          (final, ()) <- runK (step (commitPosts root)) (next, derivedReplies events)
          pure (final, outcome)

runDirectProbe :: Options -> String -> IO ()
runDirectProbe options url = do
  unless (loopback url) $ ioError (userError "direct probe is restricted to an explicit loopback URL")
  let root = optRoot options
      config = defaultBareConfig {baseUrl = T.pack url, model = "local-tool-probe"}
  bracket (openBackend (directHttpBackend config "")) closeSession $ \session -> do
    started <- getCurrentTime
    events <- case sessionStartupFailure session of
      Just outcome -> pure [Settled outcome]
      Nothing -> do
        accepted <- sendSession session (BackendRequest "Call the evidence tool, then report its result." FreshSession)
        case accepted of
          Left err -> ioError (userError ("loopback direct request refused: " <> show err))
          Right () -> do
            drained <- timeout 10_000_000 (drainDirect session [])
            case drained of
              Nothing -> ioError (userError "loopback direct request exceeded ten seconds")
              Just values -> pure values
    ended <- getCurrentTime
    forM_ (zip [0 :: Int ..] events) $ \(index, event) -> case event of
      Output output -> TIO.writeFile (root </> ("output-" <> show index <> ".txt")) (outputText output)
      Settled _ -> pure ()
    let terminal = last [outcome | Settled outcome <- events]
    artifacts <- writeOutcomeArtifacts root "" terminal
    TIO.writeFile (root </> "outcome.txt") (encodeTranscriptLine (transcriptRecord 0 started ended Nothing terminal artifacts) <> "\n")
    TIO.putStrLn ("terminal = " <> directOutcomeName terminal)
    case outcomeEvidence terminal of
      Nothing -> pure ()
      Just _ -> do
        let rawPath = root </> "raw-output.txt"
        response <- readDirectResponse rawPath >>= orExit
        TIO.putStrLn (directReport response)
  where
    loopback address = any (`prefixOf` address) ["http://127.0.0.1:", "http://localhost:"]
    prefixOf prefix address = take (length prefix) address == prefix

drainDirect :: Session -> [BackendEvent] -> IO [BackendEvent]
drainDirect session events = do
  event <- nextEvent session
  case event of
    Output _ -> drainDirect session (event : events)
    Settled _ -> pure (reverse (event : events))

directOutcomeName :: BackendOutcome -> Text
directOutcomeName = \case
  Completed _ -> "completed"
  Cancelled _ -> "cancelled"
  Failed kind why _ -> "failed: " <> T.pack (show kind) <> ": " <> why
  Stale why _ -> "stale: " <> why
  Exhausted why _ -> "exhausted: " <> why
  Interrupted why _ -> "interrupted: " <> why
  Ceiling why _ -> "ceiling: " <> why
  Unavailable why -> "unavailable: " <> why
