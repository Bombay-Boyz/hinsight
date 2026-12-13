-- |
-- Module      : Main
-- Description : Tutorial 1: analyse one file and read what GHC says about it.
module Main (main) where

import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Example.Setup (die', fileOrDie, libDirOrDie, orDie)
import HInsight
import HInsight.Ghc.Session (ghcInsight)
import System.Environment (getArgs)

main :: IO ()
main =
  getArgs >>= \case
    [path] -> analyse path
    _ -> die' "usage: example-first-analysis FILE.hs"

analyse :: FilePath -> IO ()
analyse path = do
  dir <- libDirOrDie
  file <- fileOrDie path
  result <- analyseFile (ghcInsight dir) file
  analysis <- orDie renderError result
  TIO.putStr (summary analysis)

-- | The counts first, then each type mismatch in full.
summary :: Analysis -> Text
summary a =
  T.unlines
    ( [ "type mismatches: " <> count (analysisMismatches a),
        "typed holes: " <> count (analysisHoles a),
        "other diagnostics GHC gave that hinsight does not explain: " <> T.pack (show (analysisUnexplained a))
      ]
        <> map renderExplanation (analysisMismatches a)
    )
  where
    count :: [b] -> Text
    count = T.pack . show . length
