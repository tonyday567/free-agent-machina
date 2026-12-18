{-# LANGUAGE OverloadedStrings #-}

-- | Process-backed agents conversing over addressed, ancestry-linked posts.
module Main (main) where

import Circuit.Post (Post (..), closePost, deliversTo, replyAll)
import Control.Exception (bracket)
import Control.Monad (unless)
import Data.List (find)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import FreeAgent.Backend
import FreeAgent.Bus (BusPost)
import Numeric.Natural (Natural)
import Options.Applicative
import System.Directory (doesFileExist)
import System.Exit (exitFailure)
import System.Timeout (timeout)

newtype Command = ProcessPair ProcessPairOptions
  deriving (Show, Eq)

data ProcessPairOptions = ProcessPairOptions
  { ppoAbbott :: FilePath,
    ppoCostello :: FilePath,
    ppoRounds :: Int,
    ppoOutput :: Maybe FilePath
  }
  deriving (Show, Eq)

processPairParser :: Parser Command
processPairParser =
  ProcessPair
    <$> ( ProcessPairOptions
            <$> strOption
              ( long "abbott"
                  <> metavar "PATH"
                  <> value "app/abbott-costello/abbott.pl"
                  <> showDefault
                  <> help "Abbott Perl script"
              )
            <*> strOption
              ( long "costello"
                  <> metavar "PATH"
                  <> value "app/abbott-costello/costello.pl"
                  <> showDefault
                  <> help "Costello Perl script"
              )
            <*> option
              auto
              ( long "rounds"
                  <> short 'r'
                  <> metavar "N"
                  <> value 3
                  <> showDefault
                  <> help "Maximum dialogue rounds"
              )
            <*> optional
              ( strOption
                  ( long "output"
                      <> short 'o'
                      <> metavar "PATH"
                      <> help "Write final log to file"
                  )
              )
        )

commandParser :: Parser Command
commandParser =
  subparser
    ( command
        "process-pair"
        (info (processPairParser <**> helper) (progDesc "Abbott & Costello process-backed pair"))
    )

opts :: ParserInfo Command
opts =
  info
    (commandParser <**> helper)
    ( fullDesc
        <> progDesc "Process-backed agent smoke tests"
        <> header "free-agent-machina — process wiring smoke test"
    )

main :: IO ()
main = do
  ProcessPair options <- execParser opts
  ensureFile (ppoAbbott options)
  ensureFile (ppoCostello options)
  putStrLn "Abbott & Costello process-agent wiring demo"
  putStrLn $ "  abbott script: " <> ppoAbbott options
  putStrLn $ "  costello script: " <> ppoCostello options
  withProcess (ppoAbbott options) $ \abbott ->
    withProcess (ppoCostello options) $ \costello -> do
      let seed = Post ["costello"] ["abbott"] 0 [] "Who's on first?"
      putStrLn "\nseed:"
      printPost seed
      putStrLn ""
      finalLog <- runDialogue abbott costello 1 (ppoRounds options) [seed]
      putStrLn "\n--- final log (newest first) ---"
      printLog finalLog
      maybeWriteOutput (ppoOutput options) finalLog

withProcess :: FilePath -> (Session -> IO a) -> IO a
withProcess script = bracket (openBackend (commandBackend "perl" [script])) closeSession

runDialogue :: Session -> Session -> Natural -> Int -> [BusPost] -> IO [BusPost]
runDialogue abbott costello firstNode rounds = go firstNode 0
  where
    go _ n log_
      | n >= rounds = pure log_
    go nextNode n log_ = do
      let (target, session) = if even n then ("abbott", abbott) else ("costello", costello)
      case find (\p -> deliversTo p [target]) log_ of
        Nothing -> do
          putStrLn $ "No post addressed to " <> T.unpack target <> "; quiescence."
          pure log_
        Just input -> do
          events <- runRequest session (post input)
          let response = T.intercalate "\n" [text | Output (BackendOutput ReplyOutput text) <- events]
              output = closePost nextNode (replyAll [target] [input] response)
          printPost output
          go (nextNode + 1) (n + 1) (output : log_)

runRequest :: Session -> Text -> IO [BackendEvent]
runRequest session input = do
  accepted <- sendSession session (defaultRequest input)
  case accepted of
    Left err -> ioError (userError ("backend rejected input: " <> show err))
    Right () -> drain []
  where
    drain events =
      timeout 10_000_000 (nextEvent session) >>= \case
        Nothing -> ioError (userError "process turn exceeded 10 seconds")
        Just (Output output) -> drain (Output output : events)
        Just (Settled (Completed _)) -> pure (reverse events)
        Just (Settled outcome) -> ioError (userError ("process turn failed: " <> show outcome))

printPost :: BusPost -> IO ()
printPost p =
  TIO.putStrLn $
    T.intercalate "," (from p)
      <> " -> "
      <> T.intercalate "," (to p)
      <> ": "
      <> post p

printLog :: [BusPost] -> IO ()
printLog = mapM_ printPost

formatLog :: [BusPost] -> Text
formatLog =
  T.unlines
    . map
      ( \p ->
          T.intercalate "," (from p)
            <> " -> "
            <> T.intercalate "," (to p)
            <> ": "
            <> post p
      )
    . reverse

ensureFile :: FilePath -> IO ()
ensureFile path = do
  exists <- doesFileExist path
  unless exists $ do
    putStrLn $ "file not found: " <> path
    exitFailure

maybeWriteOutput :: Maybe FilePath -> [BusPost] -> IO ()
maybeWriteOutput Nothing _ = pure ()
maybeWriteOutput (Just path) log_ = do
  TIO.writeFile path (formatLog log_)
  putStrLn $ "\nwrote log to " <> path
