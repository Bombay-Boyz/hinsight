-- |
-- Module      : HInsight.Limit
-- Description : A time limit on every call of a handle.
--
-- Analysing a file that uses Template Haskell runs the file's code, and that
-- code may never return. 'withinSeconds' gives a handle a limit: a call that
-- has not finished by then gives 'TimedOut' and stops.
--
-- The limit counts from the call, so time spent waiting for another session
-- (see "HInsight.Ghc.Gate") counts. It ends a splice that waits or computes
-- in Haskell. It cannot end code stuck in a foreign call, and GHC may be left
-- part-way through loading, so after a 'TimedOut' a caller that needs to be
-- sure runs the next analysis in a new process.
module HInsight.Limit
  ( Limited (..),
  )
where

import Control.Exception (evaluate)
import Data.Maybe (fromMaybe)
import HInsight.Analysis (Insight (..))
import HInsight.Deep (Deep (..))
import HInsight.Error (InsightError (..), SessionError (..))
import HInsight.Refactor.Handle (Refactor (..))
import System.Timeout (timeout)

-- | A handle whose every call can be given a time limit.
class Limited h where
  -- | The same handle, each of whose calls stops after this many seconds
  -- (at least one) with @Left (SessionFailure (TimedOut seconds))@.
  withinSeconds :: Int -> h IO -> h IO

instance Limited Insight where
  withinSeconds secs h = Insight {analyseFile = bound secs . analyseFile h}

instance Limited Deep where
  withinSeconds secs h =
    Deep
      { chainsFor = \view file -> bound secs (chainsFor h view file),
        splicesFor = bound secs . splicesFor h,
        coreOf = \request file -> bound secs (coreOf h request file)
      }

instance Limited Refactor where
  withinSeconds secs h =
    Refactor
      { extractFunction = \file sp name -> bound secs (extractFunction h file sp name),
        moveDefinition = \from to ident rest -> bound secs (moveDefinition h from to ident rest),
        changeType = \file ident ty rest -> bound secs (changeType h file ident ty rest)
      }

bound :: Int -> IO (Either InsightError a) -> IO (Either InsightError a)
bound secs act = do
  let seconds = max 1 secs
  finished <- timeout (seconds * 1000000) (act >>= evaluate)
  pure (fromMaybe (Left (SessionFailure (TimedOut seconds))) finished)
