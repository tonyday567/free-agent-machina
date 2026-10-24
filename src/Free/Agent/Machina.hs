{-# LANGUAGE OverloadedStrings #-}

-- | Common utilities and experiment runners for the free-agent machina harness.
module Free.Agent.Machina
  ( -- * Experiment configuration
    ExperimentConfig (..),

    -- * Hermes host helpers
    hermesHostFromCards,

    -- * Running shards
    runShardIO,
    printPost,
    printLog,
    formatLog,
    mkPost,
    findAddressed,

    -- * Shard combinators
    fanInShard,
    fanOutShard,
  )
where

import Circuit.Agent (AgentShard, Post (..), PostId, closeShardIO, ioShard)
import Circuit.Category (K (..))
import Circuit.Machine (Poles (..), Step (..), close)
import Data.List (find)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Free.Agent.Host (Host, hermesHostBatch)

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

-- | Build a Hermes 'Host' from identity, design card, and protocol card.
--
-- This is a concrete wiring; 'Free.Agent.Host.hermesHostBatch' itself knows
-- nothing about cards.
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
  pure (hermesHostBatch who systemPrompt Nothing Nothing True sessionFile Nothing)

-- | Close a same-type 'AgentShard' once, threading an empty log buffer.
runShardIO :: AgentShard [Post Text] [Post Text] -> [Post Text] -> IO [Post Text]
runShardIO sh ins =
  fst <$> closeShardIO sh ins []

-- | Pretty-print one post.
printPost :: Post Text -> IO ()
printPost p =
  putStrLn $
    T.unpack (from p)
      <> " -> "
      <> T.unpack (T.intercalate "," (to p))
      <> ": "
      <> T.unpack (body p)

-- | Pretty-print a log, newest first.
printLog :: [Post Text] -> IO ()
printLog = mapM_ printPost

-- | Format a log as text, newest first.
formatLog :: [Post Text] -> Text
formatLog =
  T.unlines
    . map
      ( \p ->
          from p <> " -> " <> T.intercalate "," (to p) <> ": " <> body p
      )
    . reverse

-- | Helper to construct a post.
mkPost :: Text -> [Text] -> Text -> Post Text
mkPost from_ to_ body_ = Post from_ to_ [] body_

-- | Find the first post addressed to one of the given names.
findAddressed :: [Text] -> [Post Text] -> Maybe (Post Text)
findAddressed names log_ = find (\p -> any (\n -> n `elem` to p) names) log_

-- The fan-in / fan-out shard combinators used by the wiring experiments
-- lived in @Circuit.Agent.Tensor@; the substrate folded that module into
-- 'Circuit.Agent' (wave X) without carrying them.  They are reinstated
-- here with their original semantics: every branch runs in isolation on
-- the same input batch (private scratch state), and only branch emits
-- rejoin the main stream.

-- | Run a child shard in isolation on the given input, discarding its
-- residual state.
runSubShard :: AgentShard [Post Text] [Post Text] -> [Post Text] -> IO [Post Text]
runSubShard sh xs = do
  let thread = close sh
  (_, ys) <- runK (step thread) ([], xs)
  pure ys

-- | Fan-out shard: every sub-shard sees the same input; emits are
-- concatenated in branch order.
fanOutShard ::
  [AgentShard [Post Text] [Post Text]] ->
  AgentShard [Post Text] [Post Text]
fanOutShard shs =
  ioShard (\s -> concat <$> traverse (`runSubShard` s) shs)

-- | Fan-in shard: fan-out, then collapse the collected branch outputs with
-- the supplied summary function.
fanInShard ::
  ([[Post Text]] -> [Post Text]) ->
  [AgentShard [Post Text] [Post Text]] ->
  AgentShard [Post Text] [Post Text]
fanInShard summary shs =
  ioShard (\s -> summary <$> traverse (`runSubShard` s) shs)
