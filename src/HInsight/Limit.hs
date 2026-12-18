-- |
-- Module      : HInsight.Limit
-- Description : A time limit on every call of a handle.
--
-- Analysing a file that uses Template Haskell runs the file's code, and that
-- code may never return. 'withinSeconds' gives a handle a limit: a call that
-- has not finished by then gives 'TimedOut'. The splices run in GHC's external
-- interpreter, a process of its own, which is stopped with the call; a splice
-- that waits, or loops without allocating, is stopped alike.
--
-- The limit counts from the call. It cannot make GHC itself faster: it bounds
-- how long the caller waits, and the session's thread is told to stop in the
-- background.
module HInsight.Limit
  ( Limited (..),
  )
where

import Control.Concurrent (forkIO, killThread)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, evaluate, throwIO, try)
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

-- | The call runs in a thread of its own, so that the limit holds even if GHC
-- catches the exception that would stop it: when the limit passes the caller
-- is answered at once, and the thread is told to stop in the background.
bound :: Int -> IO (Either InsightError a) -> IO (Either InsightError a)
bound secs act = do
  let seconds = max 1 secs
  box <- newEmptyMVar
  worker <- forkIO (try (act >>= evaluate) >>= putMVar box)
  finished <- timeout (seconds * 1000000) (takeMVar box)
  case finished of
    Just (Right result) -> pure result
    Just (Left failure) -> throwIO (failure :: SomeException)
    Nothing -> do
      _ <- forkIO (killThread worker)
      pure (Left (SessionFailure (TimedOut seconds)))
