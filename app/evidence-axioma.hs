{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Main (main) where

import Control.Exception (catch)
import Data.ByteString qualified as BS
import Data.Maybe (listToMaybe)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Data.Text.IO qualified as TIO
import Data.Time (getCurrentTime)
import Free.Agent.Machina.Evidence
import FreeAgent.Backend (BackendEvidence (..), BackendOutcome (..))
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory, removePathForcibly)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.Process (callProcess)

check :: T.Text -> Bool -> IO ()
check name verdict =
  if verdict
    then TIO.putStrLn ("PASS " <> name)
    else TIO.putStrLn ("FAIL " <> name) >> exitFailure

main :: IO ()
main = do
  temporary <- getTemporaryDirectory
  let root = temporary </> "free-agent-evidence-axioma"
  removePathForcibly root `catch` \(_ :: IOError) -> pure ()
  createDirectoryIfMissing True root
  artifactWitness root
  gateway <- gatewayWitness root
  databaseWitness root gateway
  kimiWitness root
  acpWitness root
  directWitness root
  removePathForcibly root
  TIO.putStrLn "all evidence oracles green"

artifactWitness :: FilePath -> IO ()
artifactWitness root = do
  let raw = "quote \" slash \\ newline\nλ {\"json\":true}\n"
      usage = "tokens λ\n\"usage\""
      outcome = Completed (BackendEvidence Nothing Nothing raw Nothing (Just usage) Nothing)
  started <- getCurrentTime
  artifacts <- writeOutcomeArtifacts root "attempt-1" outcome
  ended <- getCurrentTime
  rawBytes <- BS.readFile (root </> "attempt-1" </> "raw-output.txt")
  usageBytes <- BS.readFile (root </> "attempt-1" </> "usage.txt")
  let metadata = encodeTranscriptLine (transcriptRecord 7 started ended (Just 1) outcome artifacts)
  check "native artifacts preserve exact UTF-8" (rawBytes == encodeUtf8 raw && usageBytes == encodeUtf8 usage)
  check "transcript metadata carries bounded references" $
    T.isInfixOf "\"path\":\"attempt-1/raw-output.txt\"" metadata
      && not (T.isInfixOf "evidenceRawOutput" metadata)
      && not (T.isInfixOf "Completed (BackendEvidence" metadata)
      && not (T.isInfixOf "quote \" slash" metadata)

gatewayWitness :: FilePath -> IO [HermesMessage]
gatewayWitness root = do
  let path = root </> "gateway.txt"
  TIO.writeFile path $
    T.unlines
      [ "run.started {\"session_id\":\"session-a\",\"run_id\":\"run-a\"}",
        "tool.failed {\"tool_name\":\"read_file\"}",
        "approval.request {\"request_id\":\"approval-a\"}",
        "assistant.delta {\"delta\":\"two\"}",
        "assistant.completed {\"content\":\"two\"}",
        "run.completed {\"session_id\":\"session-a\",\"messages\":[{\"role\":\"assistant\",\"content\":\"same\",\"reasoning\":\"r\",\"reasoning_content\":\"r\"},{\"role\":\"tool\",\"content\":\"stream\",\"tool_name\":\"read_file\"}],\"usage\":{\"input_tokens\":3,\"output_tokens\":2}}"
      ]
  events <- readGatewaySse path >>= orFail
  messages <- orFail (concat <$> traverse gatewayMessages events)
  let report = gatewayReport events
  check "gateway retains native failures approvals deltas and usage" $
    length events == 6
      && length messages == 2
      && T.isInfixOf "tool.failed=1" report
      && T.isInfixOf "approval-a" report
      && T.isInfixOf "delta_characters = 3" report
      && T.isInfixOf "\"input_tokens\":3" report
  pure messages

databaseWitness :: FilePath -> [HermesMessage] -> IO ()
databaseWitness root stream = do
  let path = root </> "state.db"
      schema =
        "CREATE TABLE messages (id INTEGER PRIMARY KEY, session_id TEXT, role TEXT, content TEXT, reasoning TEXT, reasoning_content TEXT, tool_name TEXT, tool_call_id TEXT);"
          <> "CREATE TABLE sessions (id TEXT PRIMARY KEY, model TEXT, input_tokens INTEGER, output_tokens INTEGER, api_call_count INTEGER);"
          <> "CREATE TABLE session_model_usage (session_id TEXT, model TEXT, input_tokens INTEGER, output_tokens INTEGER, api_call_count INTEGER);"
          <> "INSERT INTO messages VALUES (1,'session-a','assistant','same','r','r',NULL,NULL),(2,'session-a','tool','database',NULL,NULL,'read_file',NULL);"
          <> "INSERT INTO sessions VALUES ('session-a','local-model',3,2,1);"
          <> "INSERT INTO session_model_usage VALUES ('session-a','local-model',3,2,1);"
  callProcess "sqlite3" [path, schema]
  database <- readHermesDb path (Just "session-a") >>= orFail
  let comparison = compareHermesMessages stream (hermesMessages database)
      report = hermesReport database
  check "immutable sqlite reader exposes native rows and sessions" $
    length (hermesMessages database) == 2
      && length (hermesSessions database) == 1
      && length (hermesUsage database) == 1
      && T.isInfixOf "local-model" report
  check "stream/database comparison identifies the changed native row" $
    comparisonExactRows comparison == 1 && comparisonMismatchRows comparison == [1]

kimiWitness :: FilePath -> IO ()
kimiWitness root = do
  let path = root </> "wire.jsonl"
  TIO.writeFile path $
    T.unlines
      [ "{\"type\":\"permission.set_mode\",\"mode\":\"auto\",\"time\":1}",
        "{\"type\":\"turn.prompt\",\"turnId\":0,\"time\":2}",
        "{\"type\":\"context.append_loop_event\",\"event\":{\"type\":\"tool.result\",\"result\":{\"isError\":true}}}",
        "{\"type\":\"usage.record\",\"model\":\"local-model\",\"usage\":{\"output\":4}}",
        "{\"type\":\"turn.ended\",\"reason\":\"completed\",\"durationMs\":9}"
      ]
  events <- readKimiWire path >>= orFail
  let report = kimiReport events
  check "kimi wire retains permission tool failure turn and per-step usage" $
    length events == 5
      && T.isInfixOf "permission_modes = auto" report
      && T.isInfixOf "tool_failures = 1" report
      && T.isInfixOf "completed (9 ms)" report
      && T.isInfixOf "\"output\":4" report

acpWitness :: FilePath -> IO ()
acpWitness root = do
  let path = root </> "acp.jsonl"
  TIO.writeFile path $
    T.unlines
      [ "{\"ts\":\"one\",\"dir\":\"recv\",\"raw\":\"{\\\"jsonrpc\\\":\\\"2.0\\\",\\\"method\\\":\\\"fs/read_text_file\\\",\\\"params\\\":{\\\"path\\\":\\\"readme.md\\\"}}\"}",
        "{\"ts\":\"two\",\"dir\":\"recv\",\"raw\":\"{\\\"jsonrpc\\\":\\\"2.0\\\",\\\"method\\\":\\\"session/update\\\",\\\"params\\\":{\\\"update\\\":{\\\"sessionUpdate\\\":\\\"agent_thought_chunk\\\",\\\"content\\\":{\\\"text\\\":\\\"think\\\"}}}}\"}",
        "{\"ts\":\"three\",\"dir\":\"recv\",\"raw\":\"{\\\"jsonrpc\\\":\\\"2.0\\\",\\\"error\\\":{\\\"code\\\":-32000,\\\"message\\\":\\\"bad\\\"}}\"}"
      ]
  frames <- readAcpFrames path >>= orFail
  let report = acpReport frames
  check "ACP reader separates reverse calls streamed thought and errors" $
    length frames == 3
      && (acpMethod =<< listToMaybe frames) == Just "fs/read_text_file"
      && (acpUpdateKind =<< listToMaybe (drop 1 frames)) == Just "agent_thought_chunk"
      && T.isInfixOf "fs/read_text_file=1" report
      && T.isInfixOf "thought_chunks = 1 / 5 characters" report
      && T.isInfixOf "errors = 1" report

directWitness :: FilePath -> IO ()
directWitness root = do
  let path = root </> "direct.json"
  TIO.writeFile path "{\"choices\":[{\"finish_reason\":\"tool_calls\",\"message\":{\"content\":null,\"tool_calls\":[{\"function\":{\"name\":\"read_evidence\"}}]}}],\"usage\":{\"total_tokens\":18}}"
  response <- readDirectResponse path >>= orFail
  check "direct response exposes a tool call without requiring content" $
    length (directToolCalls response) == 1
      && T.isInfixOf "tool_calls = read_evidence" (directReport response)
      && T.isInfixOf "content_characters = null" (directReport response)

orFail :: Either T.Text a -> IO a
orFail = either (\why -> TIO.putStrLn why >> exitFailure) pure
