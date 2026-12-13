-- |
-- Module      : Main
-- Description : Tutorial 5: code that consumes analyses, tested with no GHC at all.
module Main (main) where

import Data.Functor.Identity (Identity (..))
import Data.Text.IO qualified as TIO
import Example.Setup (fileOrDie)
import HInsight

-- | How many diagnostics a file has that hinsight shows or counts. It depends
-- on the 'Insight' handle, not on GHC, so it works over any monad.
problems :: (Monad m) => Insight m -> SourceFile -> m (Either InsightError Int)
problems insight file = fmap total <$> analyseFile insight file
  where
    total :: Analysis -> Int
    total a = length (analysisMismatches a) + length (analysisHoles a) + analysisUnexplained a

-- | An analysis that finds nothing but two unexplained diagnostics.
canned :: Insight Identity
canned = Insight {analyseFile = \_ -> Identity (Right emptyAnalysis {analysisUnexplained = 2})}

main :: IO ()
main = do
  file <- fileOrDie "Example.hs"
  TIO.putStrLn (either renderError (const "ok") (runIdentity (problems canned file)))
  print (runIdentity (problems canned file) == Right 2)
