module Concurrency where

import Control.Concurrent
import Control.Concurrent.MVar
import Control.Concurrent.STM
import Control.Exception (bracket_, finally)
import Control.Monad (forM_, replicateM_, void)

-- A small bank: transfers between TVars, a worker pool, a shutdown signal.
type Account = TVar Int

transfer :: Account -> Account -> Int -> STM Bool
transfer from to amount = do
  balance <- readTVar from
  if balance < amount
    then pure False
    else do
      writeTVar from (balance - amount)
      modifyTVar' to (+ amount)
      pure True

workers :: Int -> IO a -> IO [a]
workers n act = do
  boxes <- mapM (const newEmptyMVar) [1 .. n]
  forM_ boxes $ \box -> forkIO (act >>= putMVar box)
  mapM takeMVar boxes

pool :: IO Int
pool = do
  a <- newTVarIO 1000
  b <- newTVarIO 0
  _ <- workers 8 (replicateM_ 100 (atomically (transfer a b 1)))
  (+) <$> readTVarIO a <*> readTVarIO b

channel :: IO [Int]
channel = do
  ch <- newChan
  done <- newEmptyMVar
  void (forkIO (mapM_ (writeChan ch) [1 .. 10] `finally` putMVar done ()))
  takeMVar done
  mapM (const (readChan ch)) [1 .. 10 :: Int]

guarded :: MVar () -> IO a -> IO a
guarded lock = bracket_ (takeMVar lock) (putMVar lock ())

-- The mistakes below are the ones people make with these types.
inTransaction :: Account -> STM Int
inTransaction acc = do
  n <- readTVar acc
  putStrLn "never inside STM"
  pure n

lockIsNotAnInt :: MVar Int -> Int
lockIsNotAnInt box = takeMVar box + 1
