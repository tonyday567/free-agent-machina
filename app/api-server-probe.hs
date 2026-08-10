{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Probe the hermes gateway api_server (port 8642): session + SSE turns.
--
-- The mark machine at HTTP level: SSE events are framed by the blank-line
-- mark (@"\n\n"@ — 'splitFrame' again), and the event names are the halt
-- alphabet — @run.completed@ \/ @done@ decide the turn by content.  No
-- TUI, no ANSI, no quiet inference: the protocol posts its own marks.
--
-- Reads the Bearer key from @$API_SERVER_KEY@ (the api_server's own env
-- convention).
module Main (main) where

import Circuit.Agent.StdPorts (ProcMarks (..), splitFrame)
import Control.Monad (unless)
import Data.Aeson (Value (..), eitherDecodeStrict, encode, object, (.=))
import Data.Aeson.Key qualified as K
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BSC
import Data.ByteString.Lazy qualified as BL
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Data.Text.IO qualified as TIO
import Network.HTTP.Client
import Network.HTTP.Types (RequestHeaders)
import System.Environment (getEnv)
import Prelude

base :: String
base = "http://127.0.0.1:8642"

-- | The SSE level-0 grammar: the blank line ends an event frame.
sseMarks :: ProcMarks
sseMarks = ProcMarks ["\n\n"]

main :: IO ()
main = do
  key <- BSC.pack <$> getEnv "API_SERVER_KEY"
  mgr <- newManager defaultManagerSettings {managerResponseTimeout = responseTimeoutNone}
  sid <- createSession mgr key
  TIO.putStrLn ("session: " <> sid)
  turn mgr key sid "what is the capital of France? one word."
  turn mgr key sid "what is 7 * 13?"

createSession :: Manager -> BS.ByteString -> IO Text
createSession mgr key = do
  req0 <- parseRequest (base <> "/api/sessions")
  let req =
        req0
          { method = "POST",
            requestHeaders = hdrs key,
            requestBody = RequestBodyLBS (encode (object ["cwd" .= ("/Users/tonyday567/coffee" :: Text)]))
          }
  resp <- httpLbs req mgr
  case eitherDecodeStrict (BL.toStrict (responseBody resp)) of
    Left e -> error ("createSession: " <> e)
    Right v -> pure (textAt ["session", "id"] v)

-- | One turn: POST chat/stream, then read SSE frames until the @done@ mark.
turn :: Manager -> BS.ByteString -> Text -> Text -> IO ()
turn mgr key sid msg = do
  TIO.putStrLn ("\nhuman: " <> msg)
  req0 <- parseRequest (base <> "/api/sessions/" <> T.unpack sid <> "/chat/stream")
  let req =
        req0
          { method = "POST",
            requestHeaders = hdrs key,
            requestBody = RequestBodyLBS (encode (object ["message" .= msg]))
          }
  withResponse req mgr $ \resp -> pump (responseBody resp) BS.empty
  where
    pump body buf = do
      chunk <- brRead body
      unless (BS.null chunk) $ do
        let (frames, rest) = peel (buf <> chunk)
        stop <- handle frames
        unless stop (pump body rest)

    peel buf = case splitFrame sseMarks buf of
      Nothing -> ([], buf)
      Just (f, rest) ->
        let (fs, rest') = peel rest
         in (f : fs, rest')

    handle frames = do
      let evs = mapMaybe parseEvent frames
      mapM_ showEvent evs
      pure (any ((== "done") . fst) evs)

    showEvent (ev, dat) = case ev of
      "assistant.delta" ->
        TIO.putStr (textAt ["delta"] dat)
      "assistant.completed" -> do
        TIO.putStrLn ""
        TIO.putStrLn ("hermes (completed): " <> textAt ["content"] dat)
      "run.completed" ->
        TIO.putStrLn ("usage: " <> textAt ["usage", "total_tokens"] dat <> " tokens")
      _ -> TIO.putStrLn ("[" <> ev <> "]")

-- | Parse one SSE frame (@event: x\\ndata: y@) into name and decoded JSON.
parseEvent :: BS.ByteString -> Maybe (Text, Value)
parseEvent f = do
  let ls = BSC.lines f
  ev <- listToMaybe' [BSC.drop 6 l | l <- ls, "event:" `BS.isPrefixOf` l]
  dat <- listToMaybe' [BSC.drop 5 l | l <- ls, "data:" `BS.isPrefixOf` l]
  v <- either (const Nothing) Just (eitherDecodeStrict (BSC.dropWhile (== ' ') dat))
  pure (decodeUtf8 (BSC.dropWhile (== ' ') ev), v)

hdrs :: BS.ByteString -> RequestHeaders
hdrs key = [("Authorization", "Bearer " <> key), ("Content-Type", "application/json")]

textAt :: [Text] -> Value -> Text
textAt path v = go path v
  where
    go [] (String t) = t
    go [] v' = T.pack (show v')
    go (p : ps) (Object o) = maybe "" (go ps) (KM.lookup (K.fromText p) o)
    go _ _ = ""

listToMaybe' :: [a] -> Maybe a
listToMaybe' [] = Nothing
listToMaybe' (x : _) = Just x
