{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Main (main) where

import Control.Exception (catch)
import Data.Aeson (eitherDecodeStrict)
import Data.ByteString qualified as BS
import Data.Maybe (isNothing, listToMaybe)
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
  dshWitness root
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

dshWitness :: FilePath -> IO ()
dshWitness root = do
  let plainPath = root </> "dsh-session.jsonl"
      compressedPath = root </> "dsh-session.jsonl.zstd"
      sessionLines =
        [ "{\"type\":\"session\",\"version\":4,\"id\":\"sess-oracle\",\"createdAt\":1797030258781,\"cwd\":\"/tmp/oracle-home\",\"isSeeded\":false,\"delegationDepth\":0}",
          "{\"type\":\"permission/preset\",\"seq\":0,\"time\":1,\"data\":{\"preset\":\"workspace-write\"}}",
          "{\"type\":\"turn/start\",\"seq\":1,\"time\":2,\"data\":{\"turn\":1}}",
          "{\"type\":\"step/start\",\"seq\":2,\"time\":3,\"data\":{\"turn\":1,\"step\":1}}",
          "{\"type\":\"request/header\",\"seq\":3,\"time\":4,\"data\":{\"header\":{\"config\":{\"provider\":\"ollama\",\"model\":\"gemma4-house\",\"maxTokens\":4096,\"reasoningEffort\":\"high\"}},\"reason\":\"initial\"}}",
          "{\"type\":\"request/context\",\"seq\":4,\"time\":5,\"data\":{\"provider\":\"ollama\",\"model\":\"gemma4-house\",\"contextWindow\":16384}}",
          "{\"type\":\"assistant/attempt\",\"seq\":5,\"time\":6,\"data\":{\"turn\":1,\"step\":1,\"stream\":[{\"type\":\"chunk\",\"time\":6,\"chunk\":{\"type\":\"usage\",\"usage\":{\"inputTokens\":100,\"outputTokens\":20,\"cacheReadTokens\":30,\"cacheWriteTokens\":10,\"totalTokens\":160}}},{\"type\":\"chunk\",\"time\":7,\"chunk\":{\"type\":\"finish\",\"reason\":{\"kind\":\"error\",\"failure\":{\"message\":\"boom\",\"code\":\"TEST_ERROR\"}}}}]}}",
          "{\"type\":\"assistant/message\",\"seq\":6,\"time\":8,\"surfaceOp\":\"append\",\"data\":{\"turn\":1,\"step\":1,\"message\":{\"role\":\"assistant\",\"content\":[{\"type\":\"text\",\"text\":\"ok\"}],\"source\":{\"provider\":\"ollama\",\"model\":\"gemma4-house\",\"kind\":\"model\"},\"id\":\"m1\"},\"stream\":[{\"type\":\"chunk\",\"time\":8,\"chunk\":{\"type\":\"usage\",\"usage\":{\"inputTokens\":200,\"outputTokens\":40,\"cacheReadTokens\":5,\"cacheWriteTokens\":0,\"totalTokens\":245}}},{\"type\":\"chunk\",\"time\":9,\"chunk\":{\"type\":\"finish\",\"reason\":{\"kind\":\"stop\"}}}],\"usage\":{\"inputTokens\":200,\"outputTokens\":40,\"cacheReadTokens\":5,\"cacheWriteTokens\":0,\"totalTokens\":245}}}",
          "{\"type\":\"step/end\",\"seq\":7,\"time\":10,\"data\":{\"turn\":1,\"step\":1}}",
          "{\"type\":\"compaction/start\",\"seq\":8,\"time\":11,\"data\":{\"compactionId\":\"c1\",\"turn\":1}}",
          "{\"type\":\"compaction/summary\",\"seq\":9,\"time\":12,\"data\":{\"compactionId\":\"c1\",\"turn\":1,\"summary\":[{\"type\":\"text\",\"text\":\"summary\"}],\"shadowedRange\":{\"start\":5,\"end\":6},\"shadowedSeqs\":[5,6],\"shadowedTokenCount\":300,\"provider\":\"ollama\",\"model\":\"gemma4-house\",\"usage\":{\"inputTokens\":50,\"outputTokens\":10,\"cacheReadTokens\":2,\"cacheWriteTokens\":0,\"totalTokens\":62}}}",
          "{\"type\":\"compaction/end\",\"seq\":10,\"time\":13,\"data\":{\"compactionId\":\"c1\",\"turn\":1}}",
          "{\"type\":\"compaction/prune\",\"seq\":11,\"time\":14,\"data\":{\"shadowedRange\":{\"start\":5,\"end\":5},\"shadowedSeqs\":[5],\"shadowedTokenCount\":10}}",
          "{\"type\":\"user/message\",\"seq\":12,\"time\":15,\"surfaceOp\":{\"op\":\"replace\",\"startSeq\":5,\"endSeq\":6},\"data\":{\"role\":\"user\",\"content\":[{\"type\":\"text\",\"text\":\"checkpoint\"}],\"source\":{\"kind\":\"user\"},\"id\":\"u2\"}}",
          "{\"type\":\"turn/end\",\"seq\":13,\"time\":16,\"data\":{\"turn\":1,\"reason\":{\"kind\":\"completed\"}}}"
        ]
  TIO.writeFile plainPath (T.unlines sessionLines)
  plain <- readDshSessionLog plainPath >>= orFail
  callProcess "zstd" ["-q", "-f", plainPath, "-o", compressedPath]
  compressed <- readDshSessionLog compressedPath >>= orFail
  check "DSH native reader preserves v4 header, sequence, and native event shapes" $
    dshHeaderId (dshHeader plain) == "sess-oracle"
      && dshHeaderVersion (dshHeader plain) == 4
      && dshHeaderCreatedAt (dshHeader plain) == 1797030258781
      && dshHeaderCwd (dshHeader plain) == Just "/tmp/oracle-home"
      && length (dshEvents plain) == 14
      && map dshEventType (dshEvents plain) == ["permission/preset", "turn/start", "step/start", "request/header", "request/context", "assistant/attempt", "assistant/message", "step/end", "compaction/start", "compaction/summary", "compaction/end", "compaction/prune", "user/message", "turn/end"]
      && maybe False (\event -> textAt ["preset"] (dshEventData event) == Just "workspace-write") (listToMaybe (dshEvents plain))
  check "DSH native zstd path decodes the same events" $
    dshHeader compressed == dshHeader plain && dshEvents compressed == dshEvents plain
  let attempts = dshAttempts plain
      occupancy = dshOccupancy plain
      compactions = dshCompactions plain
  check "DSH per-attempt usage extracts stream and data usage plus failures" $ case attempts of
    (attempt0 : attempt1 : _) ->
      dshAttemptEventType attempt0 == "assistant/attempt"
        && dshAttemptUsageSource attempt0 == Just "stream.usage"
        && fmap usageTuple (dshAttemptUsage attempt0) == Just (100, 20, Just 160, Just 30, Just 10)
        && dshAttemptFinishKind attempt0 == Just "error"
        && dshAttemptFailureCode attempt0 == Just "TEST_ERROR"
        && dshAttemptFailureMessage attempt0 == Just "boom"
        && dshAttemptEventType attempt1 == "assistant/message"
        && dshAttemptUsageSource attempt1 == Just "data.usage"
        && fmap usageTuple (dshAttemptUsage attempt1) == Just (200, 40, Just 245, Just 5, Just 0)
        && dshAttemptFinishKind attempt1 == Just "stop"
    _ -> False
  check "DSH occupancy uses latest usage pressure and request/context denominator" $
    dshOccUsageEventType occupancy == Just "assistant/message"
      && dshOccUsageSeq occupancy == Just 6
      && dshOccPressureTokens occupancy == Just 205
      && dshOccContextWindow occupancy == Just 16384
      && dshOccRoute occupancy == Just "ollama/gemma4-house"
  check "DSH compaction events expose lifecycle, shadow span, tokens, summary and usage" $ case compactions of
    (start : summary : _ : prune : _) ->
      length compactions == 4
        && map dshCompType compactions == ["compaction/start", "compaction/summary", "compaction/end", "compaction/prune"]
        && dshCompId start == Just "c1"
        && dshCompShadowedRange summary == Just (5, 6)
        && dshCompShadowedSeqs summary == [5, 6]
        && dshCompShadowedTokenCount summary == Just 300
        && dshCompSummaryText summary == Just "summary"
        && dshCompProvider summary == Just "ollama"
        && dshCompModel summary == Just "gemma4-house"
        && fmap dshUsageTotalTokens (dshCompUsage summary) == Just (Just 62)
        && dshCompShadowedTokenCount prune == Just 10
        && dshSurfaceReplacements plain == [(12, 5, 6)]
    _ -> False
  check "DSH native report prints attempts, occupancy, and compactions" $
    T.isInfixOf "attempt = seq=5; type=assistant/attempt" (dshReport plain)
      && T.isInfixOf "usage_source=stream.usage" (dshReport plain)
      && T.isInfixOf "pressure_tokens=205; context_window=16384" (dshReport plain)
      && T.isInfixOf "compaction = seq=9; type=compaction/summary" (dshReport plain)
      && T.isInfixOf "shadowed_tokens=300" (dshReport plain)

  let failedLines =
        [ "{\"type\":\"session\",\"version\":4,\"id\":\"sess-failed\",\"createdAt\":1797030258781,\"cwd\":\"/tmp/failed-home\",\"isSeeded\":false,\"delegationDepth\":0}",
          "{\"type\":\"turn/start\",\"seq\":0,\"time\":1,\"data\":{\"turn\":1}}",
          "{\"type\":\"step/start\",\"seq\":1,\"time\":2,\"data\":{\"turn\":1,\"step\":1}}",
          "{\"type\":\"request/header\",\"seq\":2,\"time\":3,\"data\":{\"header\":{\"config\":{\"provider\":\"deepseek-official\",\"model\":\"deepseek-v4-flash\",\"maxTokens\":256000,\"reasoningEffort\":\"high\"}},\"reason\":\"initial\"}}",
          "{\"type\":\"request/context\",\"seq\":3,\"time\":4,\"data\":{\"provider\":\"deepseek-official\",\"model\":\"deepseek-v4-flash\",\"contextWindow\":1000000}}",
          "{\"type\":\"assistant/attempt\",\"seq\":4,\"time\":5,\"data\":{\"turn\":1,\"step\":1,\"stream\":[{\"type\":\"chunk\",\"time\":5,\"chunk\":{\"type\":\"finish\",\"reason\":{\"kind\":\"error\",\"failure\":{\"message\":\"boom\",\"code\":\"MISSING_CREDENTIAL\"}}}}]}}",
          "{\"type\":\"step/end\",\"seq\":5,\"time\":6,\"data\":{\"turn\":1,\"step\":1}}",
          "{\"type\":\"turn/end\",\"seq\":6,\"time\":7,\"data\":{\"turn\":1,\"reason\":{\"kind\":\"error\",\"error\":{\"message\":\"boom\",\"code\":\"MISSING_CREDENTIAL\"}}}}"
        ]
      failedPath = root </> "dsh-failed-session.jsonl"
      busPath = root </> "dsh-bus-log.jsonl"
      busLines =
        [ "{\"ts\":\"2026-12-11T23:04:18\",\"id\":0,\"from\":[\"runner\"],\"to\":[\"sumac\"],\"edge\":[],\"post\":\"read\"}",
          "{\"ts\":\"2026-12-11T23:04:18\",\"id\":1,\"from\":[\"sumac\"],\"to\":[\"started\"],\"edge\":[0],\"post\":\"\"}",
          "{\"ts\":\"2026-12-11T23:04:19\",\"id\":2,\"from\":[\"sumac\"],\"to\":[\"failed\"],\"edge\":[0],\"post\":\"Failed ProtocolFailure \\\"boom\\\" (session sess-failed)\"}"
        ]
      frames =
        [ AcpFrame
            "one"
            "send"
            (jsonValue "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"session/prompt\",\"params\":{\"sessionId\":\"sess-failed\"}}"),
          AcpFrame
            "two"
            "recv"
            (jsonValue "{\"jsonrpc\":\"2.0\",\"id\":2,\"result\":{\"sessionId\":\"sess-failed\",\"configOptions\":[{\"id\":\"model\",\"currentValue\":\"[\\\"deepseek-official\\\",\\\"deepseek-v4-flash\\\"]\",\"options\":[{\"group\":\"ollama\",\"options\":[{\"value\":\"[\\\"ollama\\\",\\\"gemma4-house\\\"]\"}]}]}]}}"),
          AcpFrame
            "three"
            "recv"
            (jsonValue "{\"jsonrpc\":\"2.0\",\"id\":3,\"error\":{\"code\":-32603,\"message\":\"Internal error: turn failed: boom\"}}")
        ]
  TIO.writeFile failedPath (T.unlines failedLines)
  TIO.writeFile busPath (T.unlines busLines)
  failed <- readDshSessionLog failedPath >>= orFail
  posts <- readDshBusPosts busPath >>= orFail
  let cross = dshCrossReference failed frames posts
      report = dshCrossReport cross
  check "DSH/ACP/bus cross-reference links session id, route, errors and empty reply state" $
    dshCrossNativeSession cross == "sess-failed"
      && dshCrossAcpSessions cross == ["sess-failed"]
      && dshCrossSessionIdsAgree cross
      && dshCrossNativeRoute cross == Just "deepseek-official/deepseek-v4-flash"
      && any (T.isInfixOf "deepseek-official") (dshCrossAcpConfigCurrent cross)
      && dshCrossNativeFailures cross == ["MISSING_CREDENTIAL: boom"]
      && dshCrossAcpErrors cross == ["-32603: Internal error: turn failed: boom"]
      && dshCrossBusFailureIds cross == [2]
      && dshCrossErrorAgreement cross
      && dshCrossNativeReplies cross == 0
      && dshCrossNativeToolCalls cross == 0
      && dshCrossNativeUsageSamples cross == 0
      && dshCrossNativeCompactions cross == 0
      && dshCrossAcpUpdates cross == 0
      && dshOccContextWindow (dshCrossOccupancy cross) == Just 1000000
      && isNothing (dshOccPressureTokens (dshCrossOccupancy cross))
  check "DSH cross report states the failed-session picture" $
    T.isInfixOf "session_ids_agree = true" report
      && T.isInfixOf "native_route = deepseek-official/deepseek-v4-flash" report
      && T.isInfixOf "error_agreement = true" report
      && T.isInfixOf "failed before model output" report
      && T.isInfixOf "no reply, usage sample, compaction, or tool call recorded" report
  where
    usageTuple usage = (dshUsageInputTokens usage, dshUsageOutputTokens usage, dshUsageTotalTokens usage, dshUsageCacheReadTokens usage, dshUsageCacheWriteTokens usage)
    jsonValue text = case eitherDecodeStrict (encodeUtf8 text) of
      Left why -> error ("dshWitness: bad JSON fixture: " <> why)
      Right value -> value

orFail :: Either T.Text a -> IO a
orFail = either (\why -> TIO.putStrLn why >> exitFailure) pure
