{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE RecordWildCards #-}

import Control.Monad (unless, when)
import Data.Foldable (for_)
import Data.Traversable (for)
import Options.Applicative
import System.Exit (die)
import System.IO (stderr)
import Text.Pretty.Simple (pHPrint)

import qualified Data.Set as Set
import qualified System.Console.Terminal.Size as TS

import Analysis

data Options = Options
  { optScripts :: [String]
  , optDumpASTs :: Bool
  }
  deriving (Show)

main :: IO ()
main = do
  cols <- maybe 100 TS.width <$> TS.size

  Options {..} <-
    customExecParser
      (prefs $ columns cols)
      ( info
          ( helper <*> do
              optDumpASTs <-
                switch $
                  help "Dump the parsed ASTs"
                    <> short 'd'
                    <> long "dump-ASTs"
              optScripts <-
                some . strArgument $
                  help "Scripts to be analysed"
                    <> metavar "FILE ..."
              pure Options {..}
          )
          (fullDesc <> header "Analyse the dependencies of bash scripts")
      )

  -- Analyse all files, accumulating a combined view (so that functions
  -- defined in one file are known when checking calls in another).
  analyses <- for optScripts $ \path -> do
    src <- readFile path
    when optDumpASTs $ do
      pHPrint stderr $ parse path src
    case analyse path src of
      Left err -> do
        die $ "Parse error in " <> path <> ": " <> err
      Right analysis -> do
        return (path, analysis)

  -- Per-file summary
  for_ analyses $ \(path, a) -> do
    putStrLn $ "=== " <> path <> " ==="
    let fns = Set.toAscList (definedFunctions a)
    unless (null fns) $ do
      putStrLn "  Functions defined:"
      mapM_ (\f -> putStrLn $ "    " <> f) fns

  let combined  = mconcat (map snd analyses)
      externals = externalCommands combined
      dynamics  = dynamicCommands  combined

  putStrLn ""
  putStrLn "=== External commands (combined, builtins and defined functions excluded) ==="
  if Set.null externals
    then putStrLn "  (none)"
    else mapM_ (\c -> putStrLn $ "  " <> c) (Set.toAscList externals)

  putStrLn ""
  putStrLn "=== Dynamic (unresolvable) call sites ==="
  if Set.null externals
    then putStrLn "  (none)"
    else do
      putStrLn "(These require manual review or runtime testing.)"
      mapM_ (\c -> putStrLn $ "  " <> c) (Set.toAscList dynamics)
