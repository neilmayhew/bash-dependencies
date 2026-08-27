module Main (main) where

import Control.Monad (forM_, unless, when)
import System.Environment (getArgs)
import System.Exit (die)

import qualified Data.Set as Set

import Analysis

main :: IO ()
main = do
  args <- getArgs
  when (null args) $ do
    die "Usage: bash-dependencies <script.sh> [<script2.sh> ...]"

  -- Analyse all files, accumulating a combined view (so that functions
  -- defined in one file are known when checking calls in another).
  analyses <- mapM analyseFile args
  let combined    = mconcat (map snd analyses)
      externals   = externalCommands combined
      dynCount    = dynamicCallCount combined

  -- Per-file summary
  forM_ analyses $ \(path, a) -> do
    putStrLn $ "=== " <> path <> " ==="
    let fns = Set.toAscList (definedFunctions a)
    unless (null fns) $ do
      putStrLn "  Functions defined:"
      mapM_ (\f -> putStrLn $ "    " <> f) fns

  putStrLn ""
  putStrLn "=== External commands (combined, builtins and defined functions excluded) ==="
  if Set.null externals
    then putStrLn "  (none)"
    else mapM_ (\c -> putStrLn $ "  " <> c) (Set.toAscList externals)

  putStrLn ""
  putStrLn $ "Dynamic (unresolvable) call sites: " <> show dynCount
  putStrLn "(These require manual review or runtime testing.)"

analyseFile :: FilePath -> IO (FilePath, Analysis)
analyseFile path = do
  src <- readFile path
  case analyse path src of
    Left err -> do
      die $ "Parse error in " <> path <> ": " <> err
    Right analysis -> do
      return (path, analysis)
