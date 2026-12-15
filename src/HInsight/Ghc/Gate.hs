-- |
-- Module      : HInsight.Ghc.Gate
-- Description : The one place that lets a single GHC session run at a time.
--
-- GHC's runtime linker, which loads compiled code for Template Haskell
-- splices and for Core inspection, holds one table for the whole process.
-- Two sessions loading the same module at once corrupt it and abort the
-- process. Every session therefore runs through 'exclusively', which
-- admits one at a time and releases on any exit, including an exception.
module HInsight.Ghc.Gate
  ( exclusively,
  )
where

import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import System.IO.Unsafe (unsafePerformIO)

-- | The process-wide lock. It exists once: the runtime linker it guards does.
gate :: MVar ()
gate = unsafePerformIO (newMVar ())
{-# NOINLINE gate #-}

-- | Run an action while no other session in this process is running.
-- Not re-entrant: an action must not call 'exclusively' again.
exclusively :: IO a -> IO a
exclusively = withMVar gate . const
