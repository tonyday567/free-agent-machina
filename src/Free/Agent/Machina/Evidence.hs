{-# LANGUAGE OverloadedStrings #-}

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
    valueAt,
    textAt,
    tally,
  )
where

import Control.Exception (IOException, displayException, try)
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
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Data.Time.Clock (UTCTime, diffUTCTime)
import FreeAgent.Backend (BackendEvidence (..), BackendOutcome (..))
import System.Directory (createDirectoryIfMissing)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)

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
