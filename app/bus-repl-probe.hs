{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- | Wire a hermes --cli process to the bus. Post prompts, read replies.
--
-- Mark-framed ports: hermes's @❯@ prompt is the boundary grammar
-- ('hermesMarks'), each emit blocks on one complete frame.  No polling, no
-- drain loops — deadlines around blocking reads only.
module Main where

import Circuit.Agent (Name, Post (..), mkPost)
import Circuit.Agent.Framing (Stamped, stamped, unframeStored)
import Circuit.Agent.StdPorts (ProcConfig (..), StdPorts (..), defaultProcConfig, hermesMarks, openStdPorts)
import Circuit.Ends (Ends (..), HasDual (..), In (..), Out (..))
import Circuit.Layer (run)
import Control.Arrow (Kleisli (..), runKleisli)
import Control.Monad (void)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Data.Text.IO qualified as TIO
import Free.Agent.Bus (Bus, closeBus, openBus, scribeIO)
import System.Directory (createDirectoryIfMissing, removePathForcibly)
import System.FilePath ((</>))
import System.Timeout (timeout)

main :: IO ()
main = do
  let root = "/tmp/bus-hermes-probe"
      agentName = "hermes" :: Name

  removePathForcibly root
  createDirectoryIfMissing True root

  bus <- openBus @Text root
  let replCfg =
        defaultProcConfig
          { procCommand = "hermes",
            procArgs = ["--cli"],
            procWorkingDir = "/Users/tonyday567/coffee",
            procMarks = hermesMarks
          }

  putStrLn "spawning hermes..."
  pp <- runKleisli (run (openStdPorts encodeUtf8 decodeUtf8 replCfg)) ()

  -- Startup banner: one blocking frame (up to the first ❯), deadline 60s.
  putStrLn "waiting for first prompt..."
  mStart <- timeout 60_000_000 (emitOne pp)
  case mStart of
    Nothing -> putStrLn "startup deadline expired — no prompt"
    Just t -> TIO.putStrLn ("banner frame: " <> T.take 120 (T.strip t))

  turn bus pp agentName "what is the capital of France? one word."
  turn bus pp agentName "what is 7 * 13?"

  stdClose pp
  closeBus bus

  -- Log.
  content <- TIO.readFile (root </> "log.jsonl")
  let posts = mapMaybe (unframeStored @Text) (T.lines content)
  putStrLn "\n--- bus log ---"
  mapM_ printPost posts

  putStrLn "done"

-- | One turn: scribe the prompt, commit it, block on the reply frame,
-- scribe the reply.  Trailing frames (redraws, late chunks) are collected
-- under a short idle deadline.
turn :: Bus Text -> StdPorts Text Text Text -> Name -> Text -> IO ()
turn bus pp agentName cmd = do
  TIO.putStrLn ("human: " <> cmd)
  runKleisli (commit (stdIn pp) outU) cmd
  void $ scribeIO bus (mkPost "human" [agentName] cmd)
  mResp <- timeout 90_000_000 (emitOne pp)
  case mResp of
    Nothing -> putStrLn "deadline expired mid-turn"
    Just first -> do
      rest <- drainRest
      let clean = T.strip (T.intercalate "\n" (first : rest))
      TIO.putStrLn ("hermes: " <> T.take 200 clean)
      void $ scribeIO bus (mkPost agentName ["human"] clean)
  where
    drainRest = go []
      where
        go acc = do
          m <- timeout 2_000_000 (emitOne pp)
          case m of
            Nothing -> pure (reverse acc)
            Just t -> go (t : acc)
    outU = companion (open :: Ends (Kleisli IO) () ())

emitOne :: StdPorts Text Text c -> IO Text
emitOne pp = runKleisli (emit (stdOut pp) inU) ()
  where
    Ends inU _ = open

printPost :: Stamped Text -> IO ()
printPost s =
  TIO.putStrLn $ from (stamped s) <> ": " <> T.strip (T.take 150 (body (stamped s)))
