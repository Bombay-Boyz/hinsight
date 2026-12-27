{-# LANGUAGE RankNTypes #-}
module RankN where

applyAll :: (forall a. a -> a) -> (Int, Bool) -> (Int, Bool)
applyAll f (i, b) = (f i, f b)

escape :: (forall s. [s] -> Int) -> Int
escape f = f "abc"

bad :: Int
bad = applyAll (+ 1) (1, True) `seq` 0
