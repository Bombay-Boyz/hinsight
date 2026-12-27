-- |
-- Module      : Stress.Pool
-- Description : Run jobs concurrently, at most N at a time, keeping their order.
module Stress.Pool (runPool) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (MVar, newEmptyMVar, newMVar, putMVar, readMVar, withMVar)
import Control.Concurrent.QSem (QSem, newQSem, signalQSem, waitQSem)
import Control.Exception (SomeException, bracket_, throwIO, try)

-- | Run the action on every item, with at most @jobs@ running at once. The
-- results come back in the order of the items. @onDone@ is called, one call
-- at a time, with each result as it finishes.
runPool :: Int -> (b -> IO ()) -> (a -> IO b) -> [a] -> IO [b]
runPool jobs onDone act items = do
  sem <- newQSem (max 1 jobs)
  lock <- newMVar ()
  slots <- mapM (spawn sem lock onDone act) items
  mapM (\slot -> readMVar slot >>= either throwIO pure) slots

spawn :: QSem -> MVar () -> (b -> IO ()) -> (a -> IO b) -> a -> IO (MVar (Either SomeException b))
spawn sem lock onDone act item = do
  slot <- newEmptyMVar
  _ <- forkIO $ do
    r <- bracket_ (waitQSem sem) (signalQSem sem) (try (act item))
    either (const (pure ())) (\b -> withMVar lock (\() -> onDone b)) r
    putMVar slot r
  pure slot
