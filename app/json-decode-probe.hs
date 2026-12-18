{-# LANGUAGE OverloadedStrings #-}

-- | Probe: decode free-agent bus log JSONL using Circuit.Parser.Json.
--
-- Reads one JSON object per line, calls 'decodeJson' on each, and reports
-- success/failure counts per file plus the shape of any failing lines.
module Main (main) where

import Circuit.Parser.Json (decodeJson)
import Control.Monad (unless, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BSC
import Data.Text (Text)
import Data.Text qualified as T
import System.Environment (getArgs)
import Prelude

main :: IO ()
main = do
  args <- getArgs
  let files =
        if null args
          then
            [ "/Users/tonyday567/.config/free-agent/log.jsonl",
              "/Users/tonyday567/pit/bus/log.jsonl.swarm-backup"
            ]
          else args
  mapM_ probeFile files

probeFile :: FilePath -> IO ()
probeFile fp = do
  putStrLn ("\n=== " <> fp <> " ===")
  raw <- BS.readFile fp
  let ls = BSC.lines raw
      nonBlank = filter (not . BS.null) ls
      results = map (\l -> (l, decodeJson l)) nonBlank
      (oks, bads) = foldr step ([], []) results
      step (l, Right _) (os, bs) = (l : os, bs)
      step (l, Left e) (os, bs) = (os, (l, e) : bs)
  putStrLn ("  total lines: " <> show (length nonBlank))
  putStrLn ("  decoded ok:  " <> show (length oks))
  putStrLn ("  failed:      " <> show (length bads))
  unless (null bads) $ do
    putStrLn "\n  failures:"
    mapM_ (printBad . fst) (take 10 bads)
    when (length bads > 10) $
      putStrLn ("  ... and " <> show (length bads - 10) <> " more")

printBad :: ByteString -> IO ()
printBad bs = do
  let preview = BSC.take 120 bs
  putStrLn ("    " <> BSC.unpack preview)
