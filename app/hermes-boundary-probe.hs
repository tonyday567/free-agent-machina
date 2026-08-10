{-# LANGUAGE OverloadedStrings #-}

-- | Capture hermes's raw @❯@-frames around one turn.
--
-- The first framing assumption — @❯@ means "ready for input" — fails
-- against the live TUI: hermes redraws the prompt (and its separator /
-- status decorations) while it is still thinking, so a @❯@ mark fires
-- early.  This probe captures every @❯@-terminated frame for a fixed
-- window after one prompt, printing each with escapes visible, so a
-- usable ready-only signature can be identified (or ruled out).
module Main (main) where

import Circuit.Agent.StdPorts
  ( ProcConfig (..),
    StdPorts (..),
    defaultProcConfig,
    hermesMarks,
    openStdPorts,
  )
import Circuit.Ends (Ends (..), HasUnit (..), commit, emit, open)
import Circuit.Layer (run)
import Control.Arrow (Kleisli (..), runKleisli)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Data.Time (UTCTime, diffUTCTime, getCurrentTime)
import System.Environment (getArgs)
import System.Timeout (timeout)
import Prelude

main :: IO ()
main = do
  args <- getArgs
  let (cmd, cmdArgs) = case args of
        [] -> ("hermes", ["--cli"])
        (c : as) -> (c, as)
      cfg =
        defaultProcConfig
          { procCommand = cmd,
            procArgs = cmdArgs,
            procWorkingDir = "/Users/tonyday567/coffee",
            procMarks = hermesMarks
          }

  putStrLn $ "spawning: " <> cmd <> " " <> unwords cmdArgs
  pp <- runKleisli (run (openStdPorts encodeUtf8 decodeUtf8 cfg)) ()

  putStrLn "waiting for first prompt (60s deadline)..."
  mStart <- timeout 60_000_000 (emitOne pp)
  case mStart of
    Nothing -> putStrLn "<no prompt>"
    Just t -> printFrame 0 t

  putStrLn "--- sending 'hello' ---"
  commitOne pp "hello"

  -- Capture every frame for 25 seconds.
  start <- getCurrentTime
  capture pp start 1

  stdClose pp
  putStrLn "--- done ---"

capture :: StdPorts Text Text c -> UTCTime -> Int -> IO ()
capture pp start n = do
  now <- getCurrentTime
  let left = 25_000_000 - round (realToFrac (diffUTCTime now start) * 1e6 :: Double)
  if left <= 0
    then pure ()
    else do
      m <- timeout left (emitOne pp)
      case m of
        Nothing -> pure ()
        Just t -> do
          printFrame n t
          capture pp start (n + 1)

printFrame :: Int -> Text -> IO ()
printFrame n t = do
  TIO.putStrLn ("\n=== frame " <> T.pack (show n) <> " (len " <> T.pack (show (T.length t)) <> ") ===")
  print t
  TIO.putStrLn "=== end ==="

emitOne :: StdPorts Text Text c -> IO Text
emitOne pp = runKleisli (emit (stdOut pp) inU) ()
  where
    Ends inU _ = open

commitOne :: StdPorts Text Text c -> Text -> IO ()
commitOne pp t = runKleisli (commit (stdIn pp) outU) t
  where
    Ends _ outU = open
