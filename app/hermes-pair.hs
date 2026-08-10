{-# LANGUAGE OverloadedStrings #-}

-- | Two real Hermes agents wired through a shared addressed log.
--
-- Each agent is a 'Shard (StateT [Post Text] IO) [Post Text] [Post Text]' backed by
-- @hermes chat -q@.  Context is carried explicitly in the post body.
module Main (main) where

import Circuit.Agent (Post (..), Shard, close, companion, conjoint)
import Control.Arrow (Kleisli (..), runKleisli)
import Control.Monad (unless)
import Control.Monad.State (StateT, runStateT)
import Data.List (find)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Free.Agent.Host (hostShard)
import Free.Agent.Machina (hermesHostFromCards)
import System.Directory (doesFileExist)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import Prelude

mkPost :: Text -> [Text] -> Text -> Post Text
mkPost f t b = Post f t [] b

runShardIO :: Shard (StateT [Post Text] IO) [Post Text] [Post Text] -> [Post Text] -> IO [Post Text]
runShardIO sh ins =
  fst <$> runStateT (runKleisli (close (conjoint sh) (companion sh)) ins) []

-- | Build a shard after reading the design and protocol files.
agentShard :: Text -> FilePath -> FilePath -> IO (Shard (StateT [Post Text] IO) [Post Text] [Post Text])
agentShard who designPath protocolPath = do
  host_ <- hermesHostFromCards who designPath protocolPath
  pure (hostShard host_)

-- | Collapse multi-post output into a single post with joined body.
collapse :: [Post Text] -> [Post Text]
collapse [] = []
collapse ps@(p : _) = [p {body = T.intercalate "\n" (map body ps)}]

printPost :: Post Text -> IO ()
printPost p = do
  putStrLn $ T.unpack (from p) <> " -> " <> T.unpack (T.intercalate "," (to p)) <> ":"
  TIO.putStrLn (body p)
  putStrLn ""

haltMark :: Text -> Bool
haltMark = T.isInfixOf "🟢"

runDialogue ::
  Shard (StateT [Post Text] IO) [Post Text] [Post Text] ->
  Shard (StateT [Post Text] IO) [Post Text] [Post Text] ->
  Int ->
  IO [Post Text]
runDialogue alpha beta rounds = go [] 0
  where
    go log n
      | n >= rounds = pure log
      | n == 0 = do
          outs <- runShardIO alpha [mkPost "human" ["alpha"] "Write an elab deck of the design document. Start with 🟡 design-review."]
          let post = collapse (map (\o -> o {to = ["beta"]}) outs)
          mapM_ printPost post
          go (post ++ log) 1
      | otherwise = do
          let (who, other, target) =
                if odd n
                  then ("beta" :: Text, "alpha", ["beta"])
                  else ("alpha", "beta", ["alpha"])
          case find (\p -> any (`elem` to p) target) log of
            Nothing -> do
              putStrLn $ "No post addressed to " <> T.unpack who <> "; quiescence."
              pure log
            Just _ -> do
              let bodyText =
                    T.intercalate "\n\n" (map renderPost log)
                      <> "\n\n"
                      <> ( if n == 1
                            then "You are beta. Review the deck above. Use ↩ for each amendment, ✓ for sections that pass."
                            else "You are alpha. Apply all ↩ amendments from beta. Deliver the final edited card. Start with 🟢 design-review."
                         )
              let agent' = if n == 1 then beta else alpha
              outs <- runShardIO agent' [mkPost "human" [who] bodyText]
              let post = collapse (map (\o -> o {to = [other]}) outs)
              if null post
                then do
                  putStrLn $ T.unpack who <> " was silent; halting."
                  pure log
                else do
                  mapM_ printPost post
                  let log' = post ++ log
                  if any haltMark (map body post)
                    then do
                      putStrLn "Halt mark detected; quiescence."
                      pure log'
                    else go log' (n + 1)

    renderPost p = from p <> " -> " <> T.intercalate "," (to p) <> ":\n" <> body p

main :: IO ()
main = do
  args <- getArgs
  (designPath, protocolPath) <- case args of
    [d, p] -> pure (d, p)
    [d] -> pure (d, "/Users/tonyday567/coffee/buff/runner-protocol.md")
    _ -> pure ("/Users/tonyday567/coffee/buff/design.md", "/Users/tonyday567/coffee/buff/runner-protocol.md")

  designExists <- doesFileExist designPath
  unless designExists $ do
    putStrLn $ "design file not found: " <> designPath
    exitFailure

  protocolExists <- doesFileExist protocolPath
  unless protocolExists $ do
    putStrLn $ "protocol file not found: " <> protocolPath
    exitFailure

  putStrLn "Hermes pair wiring demo"
  putStrLn $ "  design: " <> designPath
  putStrLn $ "  protocol: " <> protocolPath

  alpha <- agentShard "alpha" designPath protocolPath
  beta <- agentShard "beta" designPath protocolPath

  putStrLn "\n--- round 1: alpha writes deck ---\n"

  finalLog <- runDialogue alpha beta 3

  putStrLn "\n=== done ==="
