{-# LANGUAGE OverloadedStrings #-}

-- | Operational oracles for 'Free.Agent.Cli'.
--
-- The pure/data oracles live in 'circuits-agent' ('circuits-agent-axioma').
-- This executable checks the live-CLI machinery against fake binaries whose
-- behaviour is fully known.
module Main (main) where

import Circuit.Agent (runAgent)
import Circuit.Agent.Query (queryBody)
import Circuit.Post (Post (..), mkPost, replyTo)
import Control.Monad (when)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Free.Agent.Cli
  ( Cli (..),
    StderrPolicy (..),
    cliDeliverTo,
    kimiCli,
    parseSessionId,
  )
import Free.Agent.Delivery (TurnResult (..), awaitTurn)
import System.Directory
  ( createDirectoryIfMissing,
    doesFileExist,
    getPermissions,
    getTemporaryDirectory,
    removeFile,
    setOwnerExecutable,
    setPermissions,
  )
import System.Environment (getEnv, setEnv, unsetEnv)
import System.Exit (ExitCode (..), exitFailure)
import System.FilePath ((</>))

assert :: String -> Bool -> IO ()
assert msg ok =
  if ok
    then putStrLn ("  PASS " ++ msg)
    else do
      putStrLn ("  FAIL " ++ msg)
      exitFailure

p1 :: Post Text Text
p1 = mkPost "tony" ["kimi"] "hello"

queryDelivery :: Cli -> FilePath -> Text -> IO Text
queryDelivery cli dir prompt = do
  result <- cliDeliverTo cli (dir </> "transcript.jsonl") 1 prompt >>= awaitTurn
  pure $ case result of
    TurnResponse response -> response
    TurnCancelled -> ""

-- | Fake CLI whose behaviour is fully known:
--
-- - rejects @--resume@ when FAIL_RESUME=1 (stale-session simulation)
-- - prints a fixed session id
-- - echoes argv and stdin verbatim
fakeScript :: String
fakeScript =
  unlines
    [ "#!/bin/sh",
      "if [ \"$1\" = \"--resume\" ] && [ \"$FAIL_RESUME\" = \"1\" ]; then",
      "  echo \"No session found matching $2\"",
      "  exit 1",
      "fi",
      "echo \"session_id: fake-42\"",
      "echo \"argv:$*\"",
      "printf 'stdin:'",
      "cat"
    ]

-- | Recipe for the fake CLI: prompt on stdin, resume id as @--resume sid@.
fakeCli :: FilePath -> FilePath -> Cli
fakeCli script sessionFile =
  Cli
    { cliCommand = "/bin/sh",
      cliArgv = \_ mSid -> [script] <> maybe [] (\sid -> ["--resume", T.unpack sid]) mSid,
      cliStdin = T.unpack,
      cliSessionFile = sessionFile,
      cliSessionId = parseSessionId,
      cliStale = \code out ->
        code /= ExitSuccess || "No session found matching" `T.isInfixOf` out,
      cliExhausted = \_ _ -> False,
      cliScrub = id,
      cliStderr = StderrMerge,
      cliStderrTee = Nothing,
      cliSessionReport = Nothing
    }

-- | Canned @kimi@ binary: emits the exact shapes kimiCli scrapes and
-- scrubs — reply lines, a plain-text resume hint, and (with FAIL_RESUME=1)
-- a stale-session error.  Fully known behaviour = exact oracle.
fakeKimiScript :: String
fakeKimiScript =
  unlines
    [ "#!/bin/sh",
      "PROMPT=\"\"; SID=\"\"",
      "while [ $# -gt 0 ]; do",
      "  case \"$1\" in",
      "    -p) PROMPT=\"$2\"; shift 2;;",
      "    -r) SID=\"$2\"; shift 2;;",
      "    *) shift;;",
      "  esac",
      "done",
      "if [ -n \"$SID\" ] && [ \"$FAIL_RESUME\" = \"1\" ]; then",
      "  echo \"error: failed to run prompt: Session \\\"$SID\\\" not found.\"",
      "  exit 0",
      "fi",
      "if [ -n \"$SID\" ]; then",
      "  echo \"kimi resumed as $SID\"",
      "else",
      "  echo \"kimi fresh\"",
      "fi",
      "echo \"kimi heard: $PROMPT\"",
      "echo \"To resume this session: kimi -r session_fake-kimi\""
    ]

-- | Write an executable script and put its directory first on PATH.
installFake :: FilePath -> String -> IO ()
installFake path contents = do
  TIO.writeFile path (T.pack contents)
  perms <- getPermissions path
  setPermissions path (setOwnerExecutable True perms)

-- | Remove a file if present (session files persist between runs).
wipe :: FilePath -> IO ()
wipe f = do
  e <- doesFileExist f
  when e (removeFile f)

main :: IO ()
main = do
  putStrLn "cliQuery against fake CLI (process oracle)"
  tmp <- getTemporaryDirectory
  let dir = tmp </> "free-agent-cli-axioma"
      script = dir </> "fake-agent.sh"
      sessionFile = dir </> "session"
  createDirectoryIfMissing True dir
  TIO.writeFile script (T.pack fakeScript)
  wipe sessionFile
  let cli = fakeCli script sessionFile

  unsetEnv "FAIL_RESUME"
  out1 <- queryDelivery cli dir "hello\nworld"
  assert
    "multi-line prompt survives stdin verbatim"
    ("stdin:hello\nworld" `T.isInfixOf` out1)
  assert "session id scraped" ("session_id: fake-42" `T.isInfixOf` out1)
  stored <- TIO.readFile sessionFile
  assert "session id persisted" (T.strip stored == "fake-42")

  out2 <- queryDelivery cli dir "again"
  assert
    "second call resumes with stored id"
    ("argv:--resume fake-42" `T.isInfixOf` out2)

  putStrLn "stale session falls back to fresh"
  writeFile sessionFile "stale-99"
  setEnv "FAIL_RESUME" "1"
  out3 <- queryDelivery cli dir "third"
  unsetEnv "FAIL_RESUME"
  assert
    "stale --resume rejected, fresh retry succeeded"
    ("session_id: fake-42" `T.isInfixOf` out3)
  assert
    "fresh call carried no --resume"
    (not ("--resume" `T.isInfixOf` out3))
  stored3 <- TIO.readFile sessionFile
  assert "new session id persisted" (T.strip stored3 == "fake-42")

  putStrLn "kimiCli recipe against canned kimi binary"
  let fakebin = dir </> "fakebin"
      kimiSf = dir </> "kimi-session"
  createDirectoryIfMissing True fakebin
  installFake (fakebin </> "kimi") fakeKimiScript
  oldPath <- getEnv "PATH"
  setEnv "PATH" (fakebin <> ":" <> oldPath)
  wipe kimiSf

  unsetEnv "FAIL_RESUME"
  let kcli = kimiCli Nothing Nothing kimiSf
  k1 <- queryDelivery kcli dir "hello kimi"
  assert
    "kimi fresh reply scrubbed of resume hint"
    (k1 == "kimi fresh\nkimi heard: hello kimi")
  kstored <- TIO.readFile kimiSf
  assert "kimi session id persisted" (T.strip kstored == "session_fake-kimi")
  k2 <- queryDelivery kcli dir "again"
  assert
    "kimi resume passes stored id"
    (k2 == "kimi resumed as session_fake-kimi\nkimi heard: again")
  writeFile kimiSf "session_old"
  setEnv "FAIL_RESUME" "1"
  k3 <- queryDelivery kcli dir "third"
  unsetEnv "FAIL_RESUME"
  assert
    "kimi stale session falls back to fresh"
    ("kimi fresh" `T.isInfixOf` k3)
  kstored3 <- TIO.readFile kimiSf
  assert "kimi new session id persisted" (T.strip kstored3 == "session_fake-kimi")

  setEnv "PATH" oldPath

  putStrLn "cliBody (live seat shape)"
  csh <- queryBody "fake" (queryDelivery cli dir)
  r4 <- runAgent csh [p1]
  assert
    "cli reply is addressed to the last sender"
    ( case r4 of
        [rp] -> from rp == "fake" && to rp == ["tony", "kimi"] && "stdin:hello" `T.isInfixOf` body rp
        _ -> False
    )

  putStrLn "all cli oracles green"
