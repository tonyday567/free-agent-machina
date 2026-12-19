{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Free.Agent.Machina.Evidence
  ( EvidenceArtifact (..),
    EvidenceArtifacts (..),
    TranscriptOutcome (..),
    TranscriptRecord (..),
    outcomeEvidence,
    writeOutcomeArtifacts,
    transcriptRecord,
    encodeTranscriptLine,
    GatewayEvent (..),
    readGatewaySse,
    gatewayMessages,
    gatewayReport,
    HermesMessage (..),
    HermesSession (..),
    HermesUsage (..),
    HermesDatabase (..),
    readHermesDb,
    HermesComparison (..),
    compareHermesMessages,
    hermesComparisonReport,
    hermesReport,
    KimiEvent (..),
    readKimiWire,
    kimiReport,
    AcpFrame (..),
    readAcpFrames,
    acpMethod,
    acpUpdateKind,
    acpReport,
    DirectResponse (..),
    readDirectResponse,
    directToolCalls,
    directReport,
    DshSessionLog (..),
    DshSessionHeader (..),
    DshSessionEvent (..),
    DshTokenUsage (..),
    DshAttempt (..),
    DshOccupancy (..),
    DshCompaction (..),
    DshBusPost (..),
    DshCrossReference (..),
    parseDshSessionLog,
    readDshSessionLog,
    dshAttempts,
    dshOccupancy,
    dshCompactions,
    dshSurfaceReplacements,
    dshReport,
    readDshBusPosts,
    dshCrossReference,
    dshCrossReport,
    valueAt,
    textAt,
    tally,
  )
where

import Control.Exception (IOException, displayException, evaluate, try)
import Control.Monad (forM)
import Data.Aeson (FromJSON (..), Result (..), Value (..), eitherDecodeStrict, encode, fromJSON, withObject, (.:), (.:?))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Char (chr, ord)
import Data.Foldable (toList)
import Data.Int (Int64)
import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8, decodeUtf8With, encodeUtf8)
import Data.Text.Encoding.Error (lenientDecode)
import Data.Time.Clock (UTCTime, diffUTCTime)
import FreeAgent.Backend (BackendEvidence (..), BackendOutcome (..))
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hClose)
import System.Process (CreateProcess (..), StdStream (CreatePipe), createProcess, proc, readProcessWithExitCode, waitForProcess)

-- Native capture artifacts -----------------------------------------------------

data EvidenceArtifact = EvidenceArtifact
  { artifactPath :: Text,
    artifactBytes :: Int
  }
  deriving (Eq, Show)

data EvidenceArtifacts = EvidenceArtifacts
  { artifactsRaw :: EvidenceArtifact,
    artifactsUsage :: Maybe EvidenceArtifact
  }
  deriving (Eq, Show)

data TranscriptOutcome = TranscriptSettled | TranscriptCancelled | TranscriptFailed
  deriving (Eq, Show)

data TranscriptRecord = TranscriptRecord
  { trStamp :: Int,
    trTimestamp :: UTCTime,
    trExitCode :: Int,
    trElapsedMs :: Int,
    trOutcome :: TranscriptOutcome,
    trAttempt :: Maybe Int,
    trSessionId :: Maybe Text,
    trRawArtifact :: Maybe EvidenceArtifact,
    trUsageArtifact :: Maybe EvidenceArtifact
  }
  deriving (Eq, Show)

outcomeEvidence :: BackendOutcome -> Maybe BackendEvidence
outcomeEvidence = \case
  Completed evidence -> Just evidence
  Cancelled evidence -> Just evidence
  Failed _ _ evidence -> Just evidence
  Stale _ evidence -> Just evidence
  Exhausted _ evidence -> Just evidence
  Interrupted _ evidence -> Just evidence
  Ceiling _ evidence -> Just evidence
  Unavailable _ -> Nothing

writeOutcomeArtifacts :: FilePath -> FilePath -> BackendOutcome -> IO (Maybe EvidenceArtifacts)
writeOutcomeArtifacts root relative outcome =
  forM (outcomeEvidence outcome) $ \evidence -> do
    let directory = root </> relative
    createDirectoryIfMissing True directory
    raw <- writeArtifact "raw-output.txt" (evidenceRawOutput evidence)
    usage <- traverse (writeArtifact "usage.txt") (evidenceUsage evidence)
    pure (EvidenceArtifacts raw usage)
  where
    writeArtifact name content = do
      let bytes = encodeUtf8 content
          path = root </> relative </> name
          reference = if null relative then name else relative </> name
      BS.writeFile path bytes
      pure (EvidenceArtifact (T.pack reference) (BS.length bytes))

transcriptRecord :: Int -> UTCTime -> UTCTime -> Maybe Int -> BackendOutcome -> Maybe EvidenceArtifacts -> TranscriptRecord
transcriptRecord postId started ended attempt outcome artifacts =
  TranscriptRecord
    { trStamp = postId,
      trTimestamp = started,
      trExitCode = fromMaybe fallbackExit (evidence >>= evidenceExitCode),
      trElapsedMs = floor (realToFrac (diffUTCTime ended started) * (1000 :: Double)),
      trOutcome = transcriptOutcome,
      trAttempt = attempt,
      trSessionId = evidence >>= evidenceSessionId,
      trRawArtifact = artifactsRaw <$> artifacts,
      trUsageArtifact = artifacts >>= artifactsUsage
    }
  where
    evidence = outcomeEvidence outcome
    transcriptOutcome = case outcome of
      Completed _ -> TranscriptSettled
      Cancelled _ -> TranscriptCancelled
      Interrupted _ _ -> TranscriptCancelled
      _ -> TranscriptFailed
    fallbackExit = case outcome of
      Completed _ -> 0
      Cancelled _ -> 130
      Interrupted _ _ -> 130
      _ -> 1

encodeTranscriptLine :: TranscriptRecord -> Text
encodeTranscriptLine r =
  "{"
    <> kv "post_id" (T.pack (show (trStamp r)))
    <> ","
    <> kv "ts" ("\"" <> escapeText (T.pack (show (trTimestamp r))) <> "\"")
    <> ","
    <> kv "exit_code" (T.pack (show (trExitCode r)))
    <> ","
    <> kv "elapsed_ms" (T.pack (show (trElapsedMs r)))
    <> ","
    <> kv
      "outcome"
      ( case trOutcome r of
          TranscriptSettled -> "\"settled\""
          TranscriptCancelled -> "\"cancelled\""
          TranscriptFailed -> "\"failed\""
      )
    <> ","
    <> kv "attempt" (maybe "null" (T.pack . show) (trAttempt r))
    <> ","
    <> kv "session_id" (maybe "null" (\t -> "\"" <> escapeText t <> "\"") (trSessionId r))
    <> ","
    <> kv "raw_artifact" (maybe "null" encodeArtifact (trRawArtifact r))
    <> ","
    <> kv "usage_artifact" (maybe "null" encodeArtifact (trUsageArtifact r))
    <> "}"
  where
    kv k v = "\"" <> k <> "\":" <> v
    encodeArtifact artifact =
      "{\"path\":\"" <> escapeText (artifactPath artifact) <> "\",\"bytes\":" <> T.pack (show (artifactBytes artifact)) <> "}"

escapeText :: Text -> Text
escapeText = T.concatMap escChar
  where
    escChar c
      | c == '\\' = "\\\\"
      | c == '\"' = "\\\""
      | c == '\n' = "\\n"
      | c == '\r' = "\\r"
      | c == '\t' = "\\t"
      | c < '\x20' = "\\u" <> T.justifyRight 4 '0' (T.pack (showHex (fromEnum c) ""))
      | otherwise = T.singleton c
    showHex n s = case n `divMod` 16 of
      (0, d) -> hexDigit d : s
      (q, d) -> showHex q (hexDigit d : s)
    hexDigit d
      | d < 10 = chr (ord '0' + d - 10)
      | otherwise = chr (ord 'a' + d - 10)

-- Shared JSON access -----------------------------------------------------------

valueAt :: [Text] -> Value -> Maybe Value
valueAt path value = foldl step (Just value) path
  where
    step (Just (Object fields)) key = KeyMap.lookup (Key.fromText key) fields
    step _ _ = Nothing

textAt :: [Text] -> Value -> Maybe Text
textAt path value = case valueAt path value of
  Just (String text) -> Just text
  _ -> Nothing

tally :: (Ord key) => (a -> key) -> [a] -> [(key, Int)]
tally key values = Map.toDescList (Map.fromListWith (+) [(key value, 1 :: Int) | value <- values])

tallyText :: (key -> Text) -> [(key, Int)] -> Text
tallyText render = T.intercalate ", " . map (\(key, count) -> render key <> "=" <> T.pack (show count))

showJson :: Value -> Text
showJson = decodeUtf8 . BL.toStrict . encode

arrayAt :: [Text] -> Value -> [Value]
arrayAt path value = case valueAt path value of
  Just (Array values) -> toList values
  _ -> []

boolAt :: [Text] -> Value -> Maybe Bool
boolAt path value = case valueAt path value of
  Just (Bool bool) -> Just bool
  _ -> Nothing

readJsonLines :: (Int -> Value -> Either Text a) -> FilePath -> IO (Either Text [a])
readJsonLines parse path = do
  bytes <- BS.readFile path
  pure $ traverse decodeLine (zip [1 ..] (filter (not . BS.null) (BS.split 10 bytes)))
  where
    decodeLine (number, line) = case eitherDecodeStrict line of
      Left why -> Left (T.pack path <> ":" <> T.pack (show (number :: Int)) <> ": " <> T.pack why)
      Right value -> parse number value

-- Gateway SSE and Hermes state -------------------------------------------------

data GatewayEvent = GatewayEvent
  { gatewayName :: Text,
    gatewayPayload :: Value
  }
  deriving (Eq, Show)

readGatewaySse :: FilePath -> IO (Either Text [GatewayEvent])
readGatewaySse path = do
  bytes <- BS.readFile path
  pure $ traverse decodeLine (zip [1 ..] (filter (not . T.null) (T.lines (decodeUtf8 bytes))))
  where
    decodeLine (number, line) =
      let (name, rest) = T.break (== ' ') line
       in if T.null name || T.null rest
            then Left (T.pack path <> ":" <> T.pack (show (number :: Int)) <> ": expected event name and JSON payload")
            else case eitherDecodeStrict (encodeUtf8 (T.drop 1 rest)) of
              Left why -> Left (T.pack path <> ":" <> T.pack (show number) <> ": " <> T.pack why)
              Right payload -> Right (GatewayEvent name payload)

data HermesMessage = HermesMessage
  { messageSession :: Maybe Text,
    messageRole :: Text,
    messageContent :: Maybe Text,
    messageReasoning :: Maybe Text,
    messageReasoningContent :: Maybe Text,
    messageToolName :: Maybe Text,
    messageToolCallId :: Maybe Text
  }
  deriving (Eq, Show)

instance FromJSON HermesMessage where
  parseJSON = withObject "Hermes message" $ \object ->
    HermesMessage
      <$> object .:? "session_id"
      <*> object .: "role"
      <*> object .:? "content"
      <*> object .:? "reasoning"
      <*> object .:? "reasoning_content"
      <*> object .:? "tool_name"
      <*> object .:? "tool_call_id"

data HermesSession = HermesSession
  { sessionId :: Text,
    sessionModel :: Maybe Text,
    sessionInputTokens :: Int,
    sessionOutputTokens :: Int,
    sessionApiCalls :: Int
  }
  deriving (Eq, Show)

instance FromJSON HermesSession where
  parseJSON = withObject "Hermes session" $ \object ->
    HermesSession
      <$> object .: "id"
      <*> object .:? "model"
      <*> object .: "input_tokens"
      <*> object .: "output_tokens"
      <*> object .: "api_call_count"

data HermesUsage = HermesUsage
  { usageSession :: Text,
    usageModel :: Text,
    usageInputTokens :: Int,
    usageOutputTokens :: Int,
    usageApiCalls :: Int
  }
  deriving (Eq, Show)

instance FromJSON HermesUsage where
  parseJSON = withObject "Hermes model usage" $ \object ->
    HermesUsage
      <$> object .: "session_id"
      <*> object .: "model"
      <*> object .: "input_tokens"
      <*> object .: "output_tokens"
      <*> object .: "api_call_count"

data HermesDatabase = HermesDatabase
  { hermesMessages :: [HermesMessage],
    hermesSessions :: [HermesSession],
    hermesUsage :: [HermesUsage]
  }
  deriving (Eq, Show)

readHermesDb :: FilePath -> Maybe Text -> IO (Either Text HermesDatabase)
readHermesDb path selected = do
  messages <- sqliteJson path (messageQuery <> sessionRestriction <> " ORDER BY id;") :: IO (Either Text [HermesMessage])
  case messages of
    Left why -> pure (Left why)
    Right rows -> do
      sessions <- sqliteJson path (sessionQuery <> idRestriction <> ";") :: IO (Either Text [HermesSession])
      case sessions of
        Left why -> pure (Left why)
        Right sessionRows -> do
          usage <- sqliteJson path (usageQuery <> sessionRestriction <> ";") :: IO (Either Text [HermesUsage])
          pure (HermesDatabase rows sessionRows <$> usage)
  where
    sessionRestriction = restriction "session_id"
    idRestriction = restriction "id"
    restriction column = maybe "" (\session -> " WHERE " <> column <> " = '" <> T.unpack (T.replace "'" "''" session) <> "'") selected
    messageQuery = "SELECT session_id, role, content, reasoning, reasoning_content, tool_name, tool_call_id FROM messages"
    sessionQuery = "SELECT id, model, input_tokens, output_tokens, api_call_count FROM sessions"
    usageQuery = "SELECT session_id, model, input_tokens, output_tokens, api_call_count FROM session_model_usage"

sqliteJson :: (FromJSON a) => FilePath -> String -> IO (Either Text a)
sqliteJson path query = do
  result <- try (readProcessWithExitCode "sqlite3" ["-json", "file:" <> path <> "?immutable=1", query] "")
  pure $ case result of
    Left err -> Left (T.pack (displayException (err :: IOException)))
    Right (ExitFailure code, _, err) -> Left ("sqlite3 exited " <> T.pack (show code) <> ": " <> T.pack err)
    Right (ExitSuccess, output, _) ->
      let bytes = encodeUtf8 (if null output then "[]" else T.pack output)
       in case eitherDecodeStrict bytes of
            Left why -> Left (T.pack path <> ": sqlite JSON decode: " <> T.pack why)
            Right value -> Right value

gatewayMessages :: GatewayEvent -> Either Text [HermesMessage]
gatewayMessages event
  | gatewayName event /= "run.completed" = Right []
  | otherwise = case valueAt ["messages"] (gatewayPayload event) of
      Nothing -> Right []
      Just value -> case fromJSON value of
        Error why -> Left ("run.completed messages: " <> T.pack why)
        Success messages ->
          let session = textAt ["session_id"] (gatewayPayload event)
           in Right [message {messageSession = messageSession message <|> session} | message <- messages]

data HermesComparison = HermesComparison
  { comparisonStreamRows :: Int,
    comparisonDatabaseRows :: Int,
    comparisonExactRows :: Int,
    comparisonMismatchRows :: [Int]
  }
  deriving (Eq, Show)

compareHermesMessages :: [HermesMessage] -> [HermesMessage] -> HermesComparison
compareHermesMessages stream database =
  HermesComparison
    { comparisonStreamRows = length stream,
      comparisonDatabaseRows = length database,
      comparisonExactRows = length (filter id matches),
      comparisonMismatchRows = [index | (index, match) <- zip [0 ..] matches, not match] <> extra
    }
  where
    comparable message = (messageRole message, messageContent message, messageReasoning message, messageReasoningContent message)
    pairs = zip (map comparable stream) (map comparable database)
    matches = map (uncurry (==)) pairs
    extra
      | length stream == length database = []
      | otherwise = [min (length stream) (length database) .. max (length stream) (length database) - 1]

hermesComparisonReport :: HermesComparison -> Text
hermesComparisonReport comparison =
  T.unlines
    [ "hermes stream/database comparison",
      "stream_rows = " <> T.pack (show (comparisonStreamRows comparison)),
      "database_rows = " <> T.pack (show (comparisonDatabaseRows comparison)),
      "exact_rows = " <> T.pack (show (comparisonExactRows comparison)),
      "mismatch_rows = " <> maybe "none" (T.intercalate "," . map (T.pack . show)) (nonEmpty (comparisonMismatchRows comparison))
    ]

hermesReport :: HermesDatabase -> Text
hermesReport database =
  T.unlines
    [ "hermes database",
      "messages = " <> T.pack (show (length (hermesMessages database))),
      "roles = " <> tallyText id (tally messageRole (hermesMessages database)),
      "reasoning_duplicates = " <> T.pack (show (length [() | message <- hermesMessages database, Just reason <- [messageReasoning message], Just reason == messageReasoningContent message])),
      T.unlines (map sessionLine (hermesSessions database)),
      T.unlines (map usageLine (hermesUsage database))
    ]
  where
    sessionLine session =
      "session = "
        <> sessionId session
        <> "; model = "
        <> fromMaybe "unknown" (sessionModel session)
        <> "; input = "
        <> T.pack (show (sessionInputTokens session))
        <> "; output = "
        <> T.pack (show (sessionOutputTokens session))
        <> "; api_calls = "
        <> T.pack (show (sessionApiCalls session))
    usageLine usage =
      "usage = "
        <> usageModel usage
        <> "; input = "
        <> T.pack (show (usageInputTokens usage))
        <> "; output = "
        <> T.pack (show (usageOutputTokens usage))
        <> "; api_calls = "
        <> T.pack (show (usageApiCalls usage))

gatewayReport :: [GatewayEvent] -> Text
gatewayReport events =
  T.unlines
    [ "gateway stream",
      "events = " <> T.pack (show (length events)),
      "event_counts = " <> tallyText id (tally gatewayName events),
      "sessions = " <> names ["session_id"],
      "runs = " <> names ["run_id"],
      "delta_characters = " <> T.pack (show (sum [T.length text | GatewayEvent "assistant.delta" payload <- events, Just text <- [textAt ["delta"] payload]])),
      "reply_characters = " <> T.pack (show (sum [T.length text | GatewayEvent "assistant.completed" payload <- events, Just text <- [textAt ["content"] payload]])),
      "tools_started = " <> tallyText id (tally toolName [payload | GatewayEvent "tool.started" payload <- events]),
      "tools_failed = " <> tallyText id (tally toolName [payload | GatewayEvent "tool.failed" payload <- events]),
      "approval_requests = " <> T.intercalate "," [fromMaybe "unknown" (textAt ["request_id"] payload) | GatewayEvent "approval.request" payload <- events],
      "usage = " <> T.intercalate "; " [showJson usage | GatewayEvent "run.completed" payload <- events, Just usage <- [valueAt ["usage"] payload]]
    ]
  where
    names path = T.intercalate "," (nub [text | GatewayEvent _ payload <- events, Just text <- [textAt path payload]])
    toolName payload = fromMaybe "unknown" (textAt ["tool_name"] payload)

-- Kimi wire -------------------------------------------------------------------

data KimiEvent = KimiEvent
  { kimiType :: Text,
    kimiTime :: Maybe Int64,
    kimiPayload :: Value
  }
  deriving (Eq, Show)

readKimiWire :: FilePath -> IO (Either Text [KimiEvent])
readKimiWire = readJsonLines $ \number value -> case (valueAt ["type"] value, valueAt ["time"] value) of
  (Just (String kind), time) ->
    Right
      KimiEvent
        { kimiType = kind,
          kimiTime = case time of
            Just (Number stamp) -> Just (floor stamp)
            _ -> Nothing,
          kimiPayload = value
        }
  _ -> Left ("Kimi record " <> T.pack (show number) <> " has no event type")

kimiReport :: [KimiEvent] -> Text
kimiReport events =
  T.unlines
    [ "kimi wire",
      "events = " <> T.pack (show (length events)),
      "event_counts = " <> tallyText id (tally kimiType events),
      "models = " <> T.intercalate "," (nub [model | event <- events, kimiType event == "profile.bind", Just model <- [textAt ["modelAlias"] (kimiPayload event)]]),
      "permission_modes = " <> T.intercalate "," [mode | event <- events, kimiType event == "permission.set_mode", Just mode <- [textAt ["mode"] (kimiPayload event)]],
      "turns_started = " <> T.pack (show (length [() | event <- events, kimiType event == "turn.prompt"])),
      "turns_ended = " <> T.intercalate "; " [fromMaybe "unknown" (textAt ["reason"] payload) <> " (" <> maybe "unknown" (T.pack . show) (valueAt ["durationMs"] payload >>= asNumber) <> " ms)" | event <- events, kimiType event == "turn.ended", let payload = kimiPayload event],
      "loop_events = " <> tallyText id (tally loopKind [payload | event <- events, kimiType event == "context.append_loop_event", let payload = kimiPayload event]),
      "tool_failures = " <> T.pack (show (length [() | event <- events, kimiType event == "context.append_loop_event", textAt ["event", "type"] (kimiPayload event) == Just "tool.result", boolAt ["event", "result", "isError"] (kimiPayload event) == Just True])),
      "usage = " <> T.intercalate "; " [fromMaybe "unknown" (textAt ["model"] payload) <> " " <> showJson usage | event <- events, kimiType event == "usage.record", let payload = kimiPayload event, Just usage <- [valueAt ["usage"] payload]]
    ]
  where
    loopKind payload = fromMaybe "unknown" (textAt ["event", "type"] payload)
    asNumber (Number value) = Just (floor value :: Int)
    asNumber _ = Nothing

-- ACP JSON-RPC ----------------------------------------------------------------

data AcpFrame = AcpFrame
  { acpTimestamp :: Text,
    acpDirection :: Text,
    acpPayload :: Value
  }
  deriving (Eq, Show)

readAcpFrames :: FilePath -> IO (Either Text [AcpFrame])
readAcpFrames = readJsonLines parse
  where
    parse number value = case (textAt ["ts"] value, textAt ["dir"] value, textAt ["raw"] value) of
      (Just stamp, Just direction, Just raw) -> case eitherDecodeStrict (encodeUtf8 raw) of
        Left why -> Left ("ACP frame " <> T.pack (show number) <> " nested JSON: " <> T.pack why)
        Right payload -> Right (AcpFrame stamp direction payload)
      _ -> Left ("ACP frame " <> T.pack (show number) <> " lacks ts, dir, or raw")

acpMethod :: AcpFrame -> Maybe Text
acpMethod frame = textAt ["method"] (acpPayload frame)

acpUpdateKind :: AcpFrame -> Maybe Text
acpUpdateKind frame = textAt ["params", "update", "sessionUpdate"] (acpPayload frame)

acpReport :: [AcpFrame] -> Text
acpReport frames =
  T.unlines
    [ "acp json-rpc",
      "frames = " <> T.pack (show (length frames)),
      "directions = " <> tallyText id (tally acpDirection frames),
      "methods = " <> tallyText id (tally (fromMaybe "response" . acpMethod) frames),
      "updates = " <> tallyText id (tally (fromMaybe "not-an-update" . acpUpdateKind) frames),
      "sessions = " <> T.intercalate "," (nub (mapMaybe session frames)),
      "configuration = " <> T.intercalate "; " (mapMaybe configuration frames),
      "thought_chunks = " <> chunkStats "agent_thought_chunk",
      "reply_chunks = " <> chunkStats "agent_message_chunk",
      "reverse_calls = " <> tallyText id (tally (fromMaybe "unknown" . acpMethod) [frame | frame <- frames, acpDirection frame == "recv", acpMethod frame `elem` map Just ["fs/read_text_file", "fs/write_text_file", "session/request_permission"]]),
      "errors = " <> T.pack (show (length errors)),
      "error_codes = " <> tallyText id (tally errorCode errors),
      "first_error = " <> maybe "none" (T.take 240 . showJson) (safeHead errors),
      "stop_reasons = " <> T.intercalate "," [reason | frame <- frames, Just reason <- [textAt ["result", "stopReason"] (acpPayload frame)]]
    ]
  where
    errors = [err | frame <- frames, Just err <- [valueAt ["error"] (acpPayload frame)]]
    errorCode err = maybe "unknown" (T.pack . show) (valueAt ["code"] err >>= asInt)
    asInt (Number value) = Just (floor value :: Int)
    asInt _ = Nothing
    session frame = textAt ["result", "sessionId"] (acpPayload frame) <|> textAt ["params", "sessionId"] (acpPayload frame)
    configuration frame =
      case arrayAt ["result", "configOptions"] (acpPayload frame) of
        [] -> Nothing
        options -> Just $ T.intercalate ", " [fromMaybe "unknown" (textAt ["id"] option) <> "=" <> maybe "null" showJson (valueAt ["currentValue"] option) | option <- options]
    chunkStats kind =
      let chunks = [text | frame <- frames, acpUpdateKind frame == Just kind, Just text <- [textAt ["params", "update", "content", "text"] (acpPayload frame)]]
       in T.pack (show (length chunks)) <> " / " <> T.pack (show (sum (map T.length chunks))) <> " characters"

-- DSH native session logs -----------------------------------------------------

-- Native DSH SessionEvent types are kept verbatim in 'dshEventType'; event
-- payloads remain lossless JSON in 'dshEventData' / 'dshEventRaw'. Nothing is
-- renamed into a bus vocabulary.

data DshSessionLog = DshSessionLog
  { dshHeader :: DshSessionHeader,
    dshEvents :: [DshSessionEvent]
  }
  deriving (Eq, Show)

data DshSessionHeader = DshSessionHeader
  { dshHeaderRaw :: Value,
    dshHeaderVersion :: Int,
    dshHeaderId :: Text,
    dshHeaderCreatedAt :: Int64,
    dshHeaderCwd :: Maybe Text,
    dshHeaderIsSeeded :: Maybe Bool,
    dshHeaderDelegationDepth :: Maybe Int
  }
  deriving (Eq, Show)

data DshSessionEvent = DshSessionEvent
  { dshEventType :: Text,
    dshEventSeq :: Int64,
    dshEventTime :: Int64,
    dshEventData :: Value,
    dshEventSurfaceOp :: Maybe Value,
    dshEventSourceEventSeqs :: Maybe Value,
    dshEventIgnorable :: Maybe Bool,
    dshEventRaw :: Value
  }
  deriving (Eq, Show)

data DshTokenUsage = DshTokenUsage
  { dshUsageInputTokens :: Int64,
    dshUsageOutputTokens :: Int64,
    dshUsageTotalTokens :: Maybe Int64,
    dshUsageCacheReadTokens :: Maybe Int64,
    dshUsageCacheWriteTokens :: Maybe Int64,
    dshUsageReasoningTokens :: Maybe Int64
  }
  deriving (Eq, Show)

data DshAttempt = DshAttempt
  { dshAttemptEventType :: Text,
    dshAttemptSeq :: Int64,
    dshAttemptTime :: Int64,
    dshAttemptTurn :: Maybe Int,
    dshAttemptStep :: Maybe Int,
    dshAttemptUsage :: Maybe DshTokenUsage,
    dshAttemptUsageSource :: Maybe Text,
    dshAttemptFinishKind :: Maybe Text,
    dshAttemptFailureCode :: Maybe Text,
    dshAttemptFailureMessage :: Maybe Text
  }
  deriving (Eq, Show)

data DshOccupancy = DshOccupancy
  { dshOccUsageEventType :: Maybe Text,
    dshOccUsageSeq :: Maybe Int64,
    dshOccUsage :: Maybe DshTokenUsage,
    dshOccPressureTokens :: Maybe Int64,
    dshOccContextWindow :: Maybe Int64,
    dshOccRoute :: Maybe Text
  }
  deriving (Eq, Show)

data DshCompaction = DshCompaction
  { dshCompType :: Text,
    dshCompSeq :: Int64,
    dshCompTime :: Int64,
    dshCompId :: Maybe Text,
    dshCompTurn :: Maybe Int,
    dshCompShadowedRange :: Maybe (Int64, Int64),
    dshCompShadowedSeqs :: [Int64],
    dshCompShadowedTokenCount :: Maybe Int64,
    dshCompSummaryText :: Maybe Text,
    dshCompProvider :: Maybe Text,
    dshCompModel :: Maybe Text,
    dshCompUsage :: Maybe DshTokenUsage,
    dshCompError :: Maybe Text,
    dshCompData :: Value
  }
  deriving (Eq, Show)

data DshBusPost = DshBusPost
  { dshBusPostId :: Maybe Int64,
    dshBusPostTimestamp :: Maybe Text,
    dshBusPostFrom :: [Text],
    dshBusPostTo :: [Text],
    dshBusPostEdge :: [Int64],
    dshBusPostText :: Text,
    dshBusPostRaw :: Value
  }
  deriving (Eq, Show)

data DshCrossReference = DshCrossReference
  { dshCrossNativeSession :: Text,
    dshCrossAcpSessions :: [Text],
    dshCrossSessionIdsAgree :: Bool,
    dshCrossNativeRoute :: Maybe Text,
    dshCrossAcpConfigCurrent :: [Text],
    dshCrossAcpErrors :: [Text],
    dshCrossNativeFailures :: [Text],
    dshCrossBusPostCount :: Int,
    dshCrossBusFailurePosts :: [DshBusPost],
    dshCrossBusFailureIds :: [Int64],
    dshCrossErrorAgreement :: Bool,
    dshCrossNativeReplies :: Int,
    dshCrossNativeToolCalls :: Int,
    dshCrossNativeUsageSamples :: Int,
    dshCrossNativeCompactions :: Int,
    dshCrossAcpUpdates :: Int,
    dshCrossOccupancy :: DshOccupancy
  }
  deriving (Eq, Show)

readDshSessionLog :: FilePath -> IO (Either Text DshSessionLog)
readDshSessionLog path = do
  bytes <- BS.readFile path
  let zstdMagic = BS.pack [0x28, 0xb5, 0x2f, 0xfd]
      compressed = ".zstd" `T.isSuffixOf` T.pack path || zstdMagic `BS.isPrefixOf` bytes
  raw <- if compressed then decompressDshZstd path else pure (Right bytes)
  pure (raw >>= parseDshSessionLog path)

decompressDshZstd :: FilePath -> IO (Either Text BS.ByteString)
decompressDshZstd path = do
  homebrew <- doesFileExist "/opt/homebrew/bin/zstd"
  let command = if homebrew then "/opt/homebrew/bin/zstd" else "zstd"
  readBytesProcess command ["-dc", path]

readBytesProcess :: FilePath -> [String] -> IO (Either Text BS.ByteString)
readBytesProcess command arguments = do
  result <-
    try @IOException $ do
      (_, Just stdoutHandle, Just stderrHandle, handle) <-
        createProcess (proc command arguments) {std_out = CreatePipe, std_err = CreatePipe}
      output <- BS.hGetContents stdoutHandle
      errors <- BS.hGetContents stderrHandle
      hClose stdoutHandle
      hClose stderrHandle
      exitCode <- waitForProcess handle
      _ <- evaluate (BS.length output)
      _ <- evaluate (BS.length errors)
      pure (exitCode, output, errors)
  pure $ case result of
    Left err -> Left (T.pack (displayException err))
    Right (ExitSuccess, output, _) -> Right output
    Right (ExitFailure code, _, errors) ->
      Left ("zstd exited " <> T.pack (show code) <> ": " <> decodeUtf8With lenientDecode errors)

parseDshSessionLog :: FilePath -> BS.ByteString -> Either Text DshSessionLog
parseDshSessionLog path bytes =
  case filter (not . BS.null) (BS.split 10 bytes) of
    [] -> Left (T.pack path <> ": empty DSH session log")
    (headerLine : eventLines) -> do
      headerValue <- decodeLine (1 :: Int) headerLine
      header <- parseHeader (1 :: Int) headerValue
      events <- traverse (\(number, line) -> decodeLine number line >>= parseEvent number) (zip [(2 :: Int) ..] eventLines)
      pure (DshSessionLog header events)
  where
    decodeLine number line = case eitherDecodeStrict line of
      Left why -> Left (T.pack path <> ":" <> T.pack (show number) <> ": " <> T.pack why)
      Right value -> Right value
    parseHeader number value = case (textAt ["type"] value, valueAt ["version"] value >>= jsonInt, textAt ["id"] value, valueAt ["createdAt"] value >>= jsonInt64) of
      (Just "session", Just version, Just ident, Just createdAt) ->
        Right
          DshSessionHeader
            { dshHeaderRaw = value,
              dshHeaderVersion = version,
              dshHeaderId = ident,
              dshHeaderCreatedAt = createdAt,
              dshHeaderCwd = textAt ["cwd"] value,
              dshHeaderIsSeeded = boolAt ["isSeeded"] value,
              dshHeaderDelegationDepth = valueAt ["delegationDepth"] value >>= jsonInt
            }
      _ -> Left (T.pack path <> ":" <> T.pack (show number) <> ": expected DSH session v4 header")
    parseEvent number value = case (textAt ["type"] value, valueAt ["seq"] value >>= jsonInt64, valueAt ["time"] value >>= jsonInt64, valueAt ["data"] value) of
      (Just kind, Just eventSeq, Just time, Just payload) ->
        if eventSeq /= fromIntegral (number - 2)
          then Left (T.pack path <> ":" <> T.pack (show number) <> ": expected seq " <> T.pack (show (number - 2)) <> ", got " <> T.pack (show eventSeq))
          else
            Right
              DshSessionEvent
                { dshEventType = kind,
                  dshEventSeq = eventSeq,
                  dshEventTime = time,
                  dshEventData = payload,
                  dshEventSurfaceOp = valueAt ["surfaceOp"] value,
                  dshEventSourceEventSeqs = valueAt ["sourceEventSeqs"] value,
                  dshEventIgnorable = boolAt ["ignorable"] value,
                  dshEventRaw = value
                }
      _ -> Left (T.pack path <> ":" <> T.pack (show number) <> ": DSH event lacks type, seq, time, or data")

parseDshTokenUsage :: Value -> Maybe DshTokenUsage
parseDshTokenUsage value = do
  inputTokens <- valueAt ["inputTokens"] value >>= jsonInt64
  outputTokens <- valueAt ["outputTokens"] value >>= jsonInt64
  pure
    DshTokenUsage
      { dshUsageInputTokens = inputTokens,
        dshUsageOutputTokens = outputTokens,
        dshUsageTotalTokens = valueAt ["totalTokens"] value >>= jsonInt64,
        dshUsageCacheReadTokens = valueAt ["cacheReadTokens"] value >>= jsonInt64,
        dshUsageCacheWriteTokens = valueAt ["cacheWriteTokens"] value >>= jsonInt64,
        dshUsageReasoningTokens = valueAt ["reasoningTokens"] value >>= jsonInt64
      }

dshAttempts :: DshSessionLog -> [DshAttempt]
dshAttempts session = mapMaybe attempt (dshEvents session)
  where
    attempt event
      | dshEventType event `notElem` ["assistant/message", "assistant/attempt"] = Nothing
      | otherwise =
          let payload = dshEventData event
              (usage, usageSource) = attemptUsage event
              (finishKind, failureCode, failureMessage) = attemptFinish payload
           in Just
                DshAttempt
                  { dshAttemptEventType = dshEventType event,
                    dshAttemptSeq = dshEventSeq event,
                    dshAttemptTime = dshEventTime event,
                    dshAttemptTurn = valueAt ["turn"] payload >>= jsonInt,
                    dshAttemptStep = valueAt ["step"] payload >>= jsonInt,
                    dshAttemptUsage = usage,
                    dshAttemptUsageSource = usageSource,
                    dshAttemptFinishKind = finishKind,
                    dshAttemptFailureCode = failureCode,
                    dshAttemptFailureMessage = failureMessage
                  }
    attemptUsage event =
      let payload = dshEventData event
          topUsage = if dshEventType event == "assistant/message" then valueAt ["usage"] payload >>= parseDshTokenUsage else Nothing
       in case topUsage of
            Just usage -> (Just usage, Just "data.usage")
            Nothing -> streamUsage payload
    streamUsage payload =
      let usageChunks =
            [ usage
            | record <- arrayAt ["stream"] payload,
              textAt ["chunk", "type"] record == Just "usage",
              Just usage <- [valueAt ["chunk", "usage"] record >>= parseDshTokenUsage]
            ]
       in case safeLast usageChunks of
            Just usage -> (Just usage, Just "stream.usage")
            Nothing -> (Nothing, Nothing)
    attemptFinish payload =
      let finishes = [record | record <- arrayAt ["stream"] payload, textAt ["chunk", "type"] record == Just "finish"]
       in case safeLast finishes of
            Nothing -> (Nothing, Nothing, Nothing)
            Just record ->
              ( textAt ["chunk", "reason", "kind"] record,
                textAt ["chunk", "reason", "failure", "code"] record,
                textAt ["chunk", "reason", "failure", "message"] record
              )

dshOccupancy :: DshSessionLog -> DshOccupancy
dshOccupancy session =
  let latest = safeLast [(attempt, usage) | attempt <- dshAttempts session, Just usage <- [dshAttemptUsage attempt]]
      latestUsage = fmap snd latest
      pressure = fmap (\usage -> dshUsageInputTokens usage + fromMaybe 0 (dshUsageCacheReadTokens usage) + fromMaybe 0 (dshUsageCacheWriteTokens usage)) latestUsage
      latestContext = safeLast [event | event <- dshEvents session, dshEventType event == "request/context"]
      contextWindow = latestContext >>= \event -> valueAt ["contextWindow"] (dshEventData event) >>= jsonInt64
   in DshOccupancy
        { dshOccUsageEventType = fmap (dshAttemptEventType . fst) latest,
          dshOccUsageSeq = fmap (dshAttemptSeq . fst) latest,
          dshOccUsage = latestUsage,
          dshOccPressureTokens = pressure,
          dshOccContextWindow = contextWindow,
          dshOccRoute = dshRoute session
        }

dshRoute :: DshSessionLog -> Maybe Text
dshRoute session =
  case safeLast [event | event <- dshEvents session, dshEventType event == "request/context"] of
    Just event -> routePair (textAt ["provider"] (dshEventData event)) (textAt ["model"] (dshEventData event))
    Nothing ->
      case safeLast [event | event <- dshEvents session, dshEventType event == "request/header"] of
        Just event ->
          routePair
            (textAt ["header", "config", "provider"] (dshEventData event))
            (textAt ["header", "config", "model"] (dshEventData event))
        Nothing -> Nothing
  where
    routePair (Just provider) (Just model) = Just (provider <> "/" <> model)
    routePair _ _ = Nothing

dshCompactions :: DshSessionLog -> [DshCompaction]
dshCompactions session = mapMaybe compaction (dshEvents session)
  where
    compaction event
      | dshEventType event `notElem` ["compaction/start", "compaction/summary", "compaction/end", "compaction/prune"] = Nothing
      | otherwise =
          let payload = dshEventData event
              summaryBlocks = arrayAt ["summary"] payload
              summaryText =
                if null summaryBlocks
                  then Nothing
                  else Just (T.concat [text | block <- summaryBlocks, textAt ["type"] block == Just "text", Just text <- [textAt ["text"] block]])
              range = do
                object <- valueAt ["shadowedRange"] payload
                start <- valueAt ["start"] object >>= jsonInt64
                end <- valueAt ["end"] object >>= jsonInt64
                pure (start, end)
           in Just
                DshCompaction
                  { dshCompType = dshEventType event,
                    dshCompSeq = dshEventSeq event,
                    dshCompTime = dshEventTime event,
                    dshCompId = textAt ["compactionId"] payload,
                    dshCompTurn = valueAt ["turn"] payload >>= jsonInt,
                    dshCompShadowedRange = range,
                    dshCompShadowedSeqs = mapMaybe jsonInt64 (arrayAt ["shadowedSeqs"] payload),
                    dshCompShadowedTokenCount = valueAt ["shadowedTokenCount"] payload >>= jsonInt64,
                    dshCompSummaryText = summaryText,
                    dshCompProvider = textAt ["provider"] payload,
                    dshCompModel = textAt ["model"] payload,
                    dshCompUsage = valueAt ["usage"] payload >>= parseDshTokenUsage,
                    dshCompError = textAt ["error"] payload,
                    dshCompData = payload
                  }

dshSurfaceReplacements :: DshSessionLog -> [(Int64, Int64, Int64)]
dshSurfaceReplacements session = mapMaybe replacement (dshEvents session)
  where
    replacement event = do
      surfaceOp <- dshEventSurfaceOp event
      if valueAt ["op"] surfaceOp == Just (String "replace")
        then do
          start <- valueAt ["startSeq"] surfaceOp >>= jsonInt64
          end <- valueAt ["endSeq"] surfaceOp >>= jsonInt64
          pure (dshEventSeq event, start, end)
        else Nothing

dshReport :: DshSessionLog -> Text
dshReport session =
  T.unlines $
    [ "dsh native session log",
      "session = " <> dshHeaderId (dshHeader session),
      "version = " <> T.pack (show (dshHeaderVersion (dshHeader session))),
      "createdAt = " <> T.pack (show (dshHeaderCreatedAt (dshHeader session))),
      "cwd = " <> fromMaybe "none" (dshHeaderCwd (dshHeader session)),
      "events = " <> T.pack (show (length (dshEvents session))),
      "event_counts = " <> tallyText id (tally dshEventType (dshEvents session)),
      "route = " <> fromMaybe "none" (dshRoute session),
      "attempts = " <> T.pack (show (length (dshAttempts session)))
    ]
      <> map attemptLine (dshAttempts session)
      <> [ "occupancy = " <> dshOccupancyLine (dshOccupancy session),
           "surface_replacements = " <> T.intercalate "," [seqText eventSeq <> ":" <> T.pack (show start) <> "-" <> T.pack (show end) | (eventSeq, start, end) <- dshSurfaceReplacements session],
           "compactions = " <> T.pack (show (length (dshCompactions session)))
         ]
      <> map compactionLine (dshCompactions session)
  where
    seqText = T.pack . show
    attemptLine attempt =
      "attempt = seq="
        <> seqText (dshAttemptSeq attempt)
        <> "; type="
        <> dshAttemptEventType attempt
        <> "; turn="
        <> maybeText (dshAttemptTurn attempt)
        <> "; step="
        <> maybeText (dshAttemptStep attempt)
        <> "; usage="
        <> maybe "none" dshUsageLine (dshAttemptUsage attempt)
        <> "; usage_source="
        <> fromMaybe "none" (dshAttemptUsageSource attempt)
        <> "; finish="
        <> fromMaybe "none" (dshAttemptFinishKind attempt)
        <> "; failure="
        <> fromMaybe "none" (dshAttemptFailureLine attempt)
    compactionLine compaction =
      "compaction = seq="
        <> seqText (dshCompSeq compaction)
        <> "; type="
        <> dshCompType compaction
        <> "; id="
        <> fromMaybe "none" (dshCompId compaction)
        <> "; shadowed_tokens="
        <> maybe "none" seqText (dshCompShadowedTokenCount compaction)
        <> "; shadowed_range="
        <> maybe "none" (\(start, end) -> seqText start <> "-" <> seqText end) (dshCompShadowedRange compaction)
        <> "; provider="
        <> fromMaybe "none" (dshCompProvider compaction)
        <> "; model="
        <> fromMaybe "none" (dshCompModel compaction)
        <> "; usage="
        <> maybe "none" dshUsageLine (dshCompUsage compaction)
        <> "; error="
        <> fromMaybe "none" (dshCompError compaction)
        <> "; summary_chars="
        <> maybe "none" (T.pack . show . T.length) (dshCompSummaryText compaction)

dshOccupancyLine :: DshOccupancy -> Text
dshOccupancyLine occupancy =
  "usage_event="
    <> fromMaybe "none" (dshOccUsageEventType occupancy)
    <> "; usage_seq="
    <> maybe "none" (T.pack . show) (dshOccUsageSeq occupancy)
    <> "; pressure_tokens="
    <> maybe "none" (T.pack . show) (dshOccPressureTokens occupancy)
    <> "; context_window="
    <> maybe "none" (T.pack . show) (dshOccContextWindow occupancy)
    <> "; route="
    <> fromMaybe "none" (dshOccRoute occupancy)

dshUsageLine :: DshTokenUsage -> Text
dshUsageLine usage =
  "input="
    <> T.pack (show (dshUsageInputTokens usage))
    <> " output="
    <> T.pack (show (dshUsageOutputTokens usage))
    <> " total="
    <> maybe "none" (T.pack . show) (dshUsageTotalTokens usage)
    <> " cache_read="
    <> maybe "none" (T.pack . show) (dshUsageCacheReadTokens usage)
    <> " cache_write="
    <> maybe "none" (T.pack . show) (dshUsageCacheWriteTokens usage)
    <> " reasoning="
    <> maybe "none" (T.pack . show) (dshUsageReasoningTokens usage)

dshAttemptFailureLine :: DshAttempt -> Maybe Text
dshAttemptFailureLine attempt = case (dshAttemptFailureCode attempt, dshAttemptFailureMessage attempt) of
  (Nothing, Nothing) -> Nothing
  (code, message) -> Just (fromMaybe "unknown" code <> ": " <> fromMaybe "unknown" message)

-- Bus failure posts -------------------------------------------------------------

readDshBusPosts :: FilePath -> IO (Either Text [DshBusPost])
readDshBusPosts = readJsonLines parseBusPost

parseBusPost :: Int -> Value -> Either Text DshBusPost
parseBusPost number value = case textAt ["post"] value of
  Nothing -> Left ("bus post " <> T.pack (show number) <> " lacks post text")
  Just body ->
    Right
      DshBusPost
        { dshBusPostId = valueAt ["id"] value >>= jsonInt64,
          dshBusPostTimestamp = textAt ["ts"] value,
          dshBusPostFrom = textListAt ["from"] value,
          dshBusPostTo = textListAt ["to"] value,
          dshBusPostEdge = mapMaybe jsonInt64 (arrayAt ["edge"] value),
          dshBusPostText = body,
          dshBusPostRaw = value
        }

textListAt :: [Text] -> Value -> [Text]
textListAt path value = case valueAt path value of
  Just (String text) -> [text]
  Just (Array values) -> [text | String text <- toList values]
  _ -> []

busPostLooksFailed :: DshBusPost -> Bool
busPostLooksFailed post =
  any ((== "failed") . T.toLower) (dshBusPostTo post)
    || "Failed " `T.isInfixOf` dshBusPostText post
    || "ProtocolFailure" `T.isInfixOf` dshBusPostText post

-- ACP / native / bus cross-reference --------------------------------------------

dshCrossReference :: DshSessionLog -> [AcpFrame] -> [DshBusPost] -> DshCrossReference
dshCrossReference session frames posts =
  let nativeId = dshHeaderId (dshHeader session)
      acpSessions = nub [sessionId | frame <- frames, Just sessionId <- [frameSession frame]]
      acpConfig = mapMaybe frameConfiguration frames
      acpErrors = mapMaybe errorLine [err | frame <- frames, Just err <- [valueAt ["error"] (acpPayload frame)]]
      acpMessages = [message | frame <- frames, Just err <- [valueAt ["error"] (acpPayload frame)], Just message <- [textAt ["message"] err]]
      nativeFailureLines = mapMaybe dshAttemptFailureLine (dshAttempts session)
      nativeFailureMessages = [message | attempt <- dshAttempts session, Just message <- [dshAttemptFailureMessage attempt]]
      busFailures = filter busPostLooksFailed posts
      busTexts = map dshBusPostText busFailures
      normalized = T.filter (`notElem` ['\\', '"'])
      agreedErrors = not (null nativeFailureMessages) && all (\message -> any ((normalized message `T.isInfixOf`) . normalized) acpMessages && any ((normalized message `T.isInfixOf`) . normalized) busTexts) nativeFailureMessages
      idsAgree = nativeId `elem` acpSessions && not (null busFailures) && all (T.isInfixOf nativeId . dshBusPostText) busFailures
   in DshCrossReference
        { dshCrossNativeSession = nativeId,
          dshCrossAcpSessions = acpSessions,
          dshCrossSessionIdsAgree = idsAgree,
          dshCrossNativeRoute = dshRoute session,
          dshCrossAcpConfigCurrent = acpConfig,
          dshCrossAcpErrors = acpErrors,
          dshCrossNativeFailures = nativeFailureLines,
          dshCrossBusPostCount = length posts,
          dshCrossBusFailurePosts = busFailures,
          dshCrossBusFailureIds = mapMaybe dshBusPostId busFailures,
          dshCrossErrorAgreement = agreedErrors,
          dshCrossNativeReplies = length [() | event <- dshEvents session, dshEventType event == "assistant/message"],
          dshCrossNativeToolCalls = length [() | event <- dshEvents session, dshEventType event == "tool/call"],
          dshCrossNativeUsageSamples = length [() | attempt <- dshAttempts session, Just _ <- [dshAttemptUsage attempt]],
          dshCrossNativeCompactions = length (dshCompactions session),
          dshCrossAcpUpdates = length [() | frame <- frames, Just _ <- [acpUpdateKind frame]],
          dshCrossOccupancy = dshOccupancy session
        }
  where
    frameSession frame = textAt ["result", "sessionId"] (acpPayload frame) <|> textAt ["params", "sessionId"] (acpPayload frame)
    frameConfiguration frame = case arrayAt ["result", "configOptions"] (acpPayload frame) of
      [] -> Nothing
      options -> Just (T.intercalate ", " [fromMaybe "unknown" (textAt ["id"] option) <> "=" <> maybe "null" showJson (valueAt ["currentValue"] option) | option <- options])
    errorLine err = Just (maybe "unknown" (T.pack . show) (valueAt ["code"] err >>= jsonInt64) <> ": " <> fromMaybe "unknown" (textAt ["message"] err))

dshCrossReport :: DshCrossReference -> Text
dshCrossReport reference =
  T.unlines
    [ "dsh native / ACP / bus cross-reference",
      "native_session = " <> dshCrossNativeSession reference,
      "acp_sessions = " <> joinOrNone (dshCrossAcpSessions reference),
      "session_ids_agree = " <> boolText (dshCrossSessionIdsAgree reference),
      "native_route = " <> fromMaybe "none" (dshCrossNativeRoute reference),
      "acp_configuration = " <> joinOrNone (dshCrossAcpConfigCurrent reference),
      "acp_updates = " <> T.pack (show (dshCrossAcpUpdates reference)),
      "native_attempt_failures = " <> joinOrNone (dshCrossNativeFailures reference),
      "acp_errors = " <> joinOrNone (dshCrossAcpErrors reference),
      "bus_posts = " <> T.pack (show (dshCrossBusPostCount reference)),
      "bus_failure_posts = " <> T.pack (show (length (dshCrossBusFailurePosts reference))),
      "bus_failure_ids = " <> T.intercalate "," (map (T.pack . show) (dshCrossBusFailureIds reference)),
      "error_agreement = " <> boolText (dshCrossErrorAgreement reference),
      "native_replies = " <> T.pack (show (dshCrossNativeReplies reference)),
      "native_tool_calls = " <> T.pack (show (dshCrossNativeToolCalls reference)),
      "native_usage_samples = " <> T.pack (show (dshCrossNativeUsageSamples reference)),
      "native_compactions = " <> T.pack (show (dshCrossNativeCompactions reference)),
      "occupancy = " <> dshOccupancyLine (dshCrossOccupancy reference),
      "verdict = " <> verdict reference
    ]
  where
    verdict ref
      | dshCrossNativeReplies ref == 0 && not (null (dshCrossNativeFailures ref)) =
          "failed before model output; native attempt failure agrees with ACP and bus posts="
            <> boolText (dshCrossErrorAgreement ref)
            <> "; no reply, usage sample, compaction, or tool call recorded"
      | otherwise =
          "session recorded replies="
            <> T.pack (show (dshCrossNativeReplies ref))
            <> "; usage samples="
            <> T.pack (show (dshCrossNativeUsageSamples ref))
            <> "; compactions="
            <> T.pack (show (dshCrossNativeCompactions ref))

joinOrNone :: [Text] -> Text
joinOrNone [] = "none"
joinOrNone values = T.intercalate "; " values

boolText :: Bool -> Text
boolText True = "true"
boolText False = "false"

jsonInt64 :: Value -> Maybe Int64
jsonInt64 (Number value) = Just (floor value)
jsonInt64 _ = Nothing

jsonInt :: Value -> Maybe Int
jsonInt value = fromIntegral <$> jsonInt64 value

maybeText :: (Show a) => Maybe a -> Text
maybeText = maybe "none" (T.pack . show)

safeLast :: [a] -> Maybe a
safeLast [] = Nothing
safeLast [value] = Just value
safeLast (_ : values) = safeLast values

-- OpenAI-compatible direct responses ------------------------------------------

newtype DirectResponse = DirectResponse {directPayload :: Value}
  deriving (Eq, Show)

readDirectResponse :: FilePath -> IO (Either Text DirectResponse)
readDirectResponse path = do
  bytes <- BS.readFile path
  pure $ case eitherDecodeStrict bytes of
    Left why -> Left (T.pack path <> ": " <> T.pack why)
    Right value -> Right (DirectResponse value)

directToolCalls :: DirectResponse -> [Value]
directToolCalls (DirectResponse payload) =
  [call | choice <- arrayAt ["choices"] payload, call <- arrayAt ["message", "tool_calls"] choice]

directReport :: DirectResponse -> Text
directReport response@(DirectResponse payload) =
  T.unlines
    [ "direct endpoint response",
      "choices = " <> T.pack (show (length (arrayAt ["choices"] payload))),
      "finish_reasons = " <> T.intercalate "," [fromMaybe "null" (textAt ["finish_reason"] choice) | choice <- arrayAt ["choices"] payload],
      "content_characters = " <> T.intercalate "," [maybe "null" (T.pack . show . T.length) (textAt ["message", "content"] choice) | choice <- arrayAt ["choices"] payload],
      "tool_calls = " <> T.intercalate "," [fromMaybe "unknown" (textAt ["function", "name"] call) | call <- directToolCalls response],
      "usage = " <> maybe "none" showJson (valueAt ["usage"] payload)
    ]

nonEmpty :: [a] -> Maybe [a]
nonEmpty [] = Nothing
nonEmpty values = Just values

safeHead :: [a] -> Maybe a
safeHead [] = Nothing
safeHead (value : _) = Just value

(<|>) :: Maybe a -> Maybe a -> Maybe a
Just value <|> _ = Just value
Nothing <|> other = other
