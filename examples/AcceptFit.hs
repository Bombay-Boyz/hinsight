-- |
-- Module      : Main
-- Description : Tutorial 2: put GHC's best fit into a typed hole, in memory.
module Main (main) where

import Data.Map.Strict qualified as M
import Data.Maybe (listToMaybe)
import Data.Text.IO qualified as TIO
import Example.Setup (die', fileOrDie, libDirOrDie, orDie)
import HInsight
import HInsight.Error (renderDomainError)
import HInsight.Ghc.Session (ghcInsight)
import System.Environment (getArgs)

main :: IO ()
main =
  getArgs >>= \case
    [path] -> fillFirstHole path
    _ -> die' "usage: example-accept-fit FILE.hs"

fillFirstHole :: FilePath -> IO ()
fillFirstHole path = do
  dir <- libDirOrDie
  file <- fileOrDie path
  analysis <- analyseFile (ghcInsight dir) file >>= orDie renderError
  hole <- maybe (die' "the file has no typed hole") pure (listToMaybe (analysisHoles analysis))
  fit <- maybe (die' "GHC found no fit for the hole") pure (listToMaybe (holeFits hole))
  edit <- orDie renderDomainError (acceptFit file hole fit)
  edits <- orDie renderDomainError (mkEditSet [edit])
  original <- TIO.readFile path
  changed <- orDie renderEditError (applyEditSet (const (Just original)) edits)
  maybe (die' "the edit gave no text") TIO.putStr (M.lookup file changed)
