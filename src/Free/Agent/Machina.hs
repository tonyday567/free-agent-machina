{-# LANGUAGE OverloadedStrings #-}

-- | Common utilities and experiment runners for the free-agent machina harness.
module Free.Agent.Machina
  ( -- * Experiment configuration
    ExperimentConfig (..),

    -- * Hermes host helpers
    hermesHostBatch,
    hermesHostFromCards,

    -- * Running an agent
    printPost,
    printLog,
    formatLog,
    mkPost,
    findAddressed,

    -- * Fan-in / fan-out
    fanIn,
    fanOut,
  )
where

import Free.Agent.Agent (Agent, ioAgent, runAgent)
import Circuit.Post (Post (..), PostId)
import Circuit.Post qualified as Post
import Data.IORef (atomicModifyIORef', newIORef)
import Data.List (find)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Free.Agent.Cli (cliDeliverTo)
import Free.Agent.Delivery (TurnResult (..), awaitTurn)
import Free.Agent.Host (BodyMode (..), Host (..), hermesCli)

-- | Shared configuration for card-driven experiments.
data ExperimentConfig = ExperimentConfig
  { -- | Design document to preload into the host.
    cfgDesignPath :: FilePath,
    -- | Protocol card the agents must follow.
    cfgProtocolPath :: FilePath,
    -- | Maximum dialogue rounds.
    cfgRounds :: Int,
    -- | Optional file to write the final log to.
    cfgOutputPath :: Maybe FilePath
  }
  deriving (Show, Eq)

-- | Build a Hermes 'Host' with local turn ids and a per-session transcript.
hermesHostBatch ::
  Text ->
  Text ->
  Maybe Text ->
  Maybe Text ->
  Bool ->
  FilePath ->
  Maybe FilePath ->
  IO Host
hermesHostBatch name systemPrompt model provider yolo sessionFile mTranscript = do
  nextPostId <- newIORef 0
  let transcriptPath = fromMaybe (sessionFile <> ".transcript.jsonl") mTranscript
      cli = hermesCli model provider Nothing yolo sessionFile
  pure
    Host
      { hostName = name,
        hostBodyMode = BodyWhole,
        hostRun = \bodies -> do
          postId <- atomicModifyIORef' nextPostId (\n -> (n + 1, n + 1))
          let userMessage = T.unlines bodies
              prompt = systemPrompt <> "\n\nUser messages:\n" <> userMessage
          turn <- cliDeliverTo cli transcriptPath postId prompt
          awaitTurn turn >>= \case
            TurnResponse response -> pure [response]
            TurnCancelled -> ioError (userError "Hermes turn cancelled")
      }

-- | Build a Hermes 'Host' from identity, design card, and protocol card.
hermesHostFromCards ::
  -- | Host name / identity.
  Text ->
  -- | Design card file path.
  FilePath ->
  -- | Protocol card file path.
  FilePath ->
  IO Host
hermesHostFromCards who designPath protocolPath = do
  designDoc <- TIO.readFile designPath
  protocolDoc <- TIO.readFile protocolPath
  let systemPrompt =
        T.unlines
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
      sessionFile = T.unpack who <> ".sid"
  hermesHostBatch who systemPrompt Nothing Nothing True sessionFile Nothing

-- | Pretty-print one post.
printPost :: Post Text Text -> IO ()
printPost p =
  putStrLn $
    T.unpack (from p)
      <> " -> "
      <> T.unpack (T.intercalate "," (to p))
      <> ": "
      <> T.unpack (body p)

-- | Pretty-print a log, newest first.
printLog :: [Post Text Text] -> IO ()
printLog = mapM_ printPost

-- | Format a log as text, newest first.
formatLog :: [Post Text Text] -> Text
formatLog =
  T.unlines
    . map
      ( \p ->
          from p <> " -> " <> T.intercalate "," (to p) <> ": " <> body p
      )
    . reverse

-- | Helper to construct a post.
mkPost :: Text -> [Text] -> Text -> Post Text Text
mkPost = Post.mkPost

-- | Find the first post addressed to one of the given names.
findAddressed :: [Text] -> [Post Text Text] -> Maybe (Post Text Text)
findAddressed names log_ = find (\p -> any (\n -> n `elem` to p) names) log_

-- The fan-in / fan-out agent combinators used by the wiring experiments
-- lived in @Circuit.Agent.Tensor@; the substrate folded that module into
-- 'Circuit.Agent' (wave X) without carrying them.  They are reinstated
-- here with their original semantics: every branch runs in isolation on
-- the same input batch (private scratch state), and only branch emits
-- rejoin the main stream.

-- | Fan-out: every branch agent runs in isolation on the same input batch
-- (its own birth and drain), and the emits are concatenated in branch order.
fanOut ::
  [Agent [Post Text Text]] ->
  Agent [Post Text Text]
fanOut shs =
  ioAgent (\s -> concat <$> traverse (`runAgent` s) shs)

-- | Fan-in: fan-out, then collapse the collected branch outputs with the
-- supplied summary function.
fanIn ::
  ([[Post Text Text]] -> [Post Text Text]) ->
  [Agent [Post Text Text]] ->
  Agent [Post Text Text]
fanIn summary shs =
  ioAgent (\s -> summary <$> traverse (`runAgent` s) shs)
